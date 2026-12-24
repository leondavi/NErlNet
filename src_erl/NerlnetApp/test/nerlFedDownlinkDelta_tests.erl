%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the downlink delta codec (compression.downlink
%%% delta_int8): the server sends the int8 change of its downlink reference R
%%% and applies the same reconstruction, so every in-sync client holds R bit for
%%% bit. Covers the payload step (exactness, error feedback, byte reduction),
%%% and simulated collaborations of real coordinators (nerlFedServer) and
%%% clients (nerlFedClient) exchanging messages through the test process:
%%% lost fl_global messages (resync), late joins, client sampling with every
%%% participation.unselected policy, mismatched bases and a hierarchical
%%% aggregator between the root server and its children.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedDownlinkDelta_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(N, 600).           % model size: 3 int8 chunks
-define(QUIET_MS, 20).        % no message for this long: the simulation is quiet
-define(PUMP_MAX_MS, 30000).  % longest wait for the clients to be idle (deadlines included)
-define(DEADLINE_MS, 1000).

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

t(L) -> nerlFedTensor:from_list(L, float).

noise(Seed, Scale) ->
  S0 = rand:seed_s(exsss, Seed),
  {L, _} = lists:mapfoldl(fun(_, S) -> {U, S1} = rand:uniform_s(S), {Scale * (U - 0.5), S1} end, S0, lists:seq(1, ?N)),
  t(L).

max_abs(A, B) -> lists:max([abs(X - Y) || {X, Y} <- lists:zip(nerlFedTensor:to_list(A), nerlFedTensor:to_list(B))]).

collab(Overrides) ->
  Entry = maps:merge(#{<<"name">> => <<"fedDl">>, <<"token">> => <<"tok">>,
                       <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>, <<"b">>, <<"c">>]},
                       <<"round">> => #{<<"local_steps">> => 1},
                       <<"compression">> => #{<<"downlink">> => <<"delta_int8">>},
                       <<"participation">> => #{<<"deadline_ms">> => ?DEADLINE_MS}}, Overrides),
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

%%% ------------------------------------------------------------------
%%% Payload step
%%% ------------------------------------------------------------------

payload_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun step_is_exact_and_error_feedback_bounds_drift/0, fun based_payload_helpers/0,
    fun config_accepts_downlink_delta_int8/0, fun step_is_exact_on_the_native_backend/0]}.

%% R follows the server trajectory within one quantization step after any
%% number of rounds (error feedback), the receiver rebuilds R bit for bit, and
%% the delta is about 4x smaller than the float32 model
step_is_exact_and_error_feedback_bounds_drift() ->
  G0 = noise({1, 2, 3}, 2.0),
  {Last, _, _, _} =
    lists:foldl(fun(K, {G, R, ClientR, E}) ->
                  G1 = nerlFedTensor:add(G, noise({K, 7, 7}, 0.02)),
                  {Payload, R1, E1} = nerlFedPayload:downlink_delta(G1, R, E),
                  Based = nerlFedPayload:based(K - 1, Payload),
                  ClientR1 = nerlFedPayload:unpack(Based, ClientR, float),
                  ?assertEqual(element(1, R1), element(1, ClientR1)),             % bit for bit
                  ?assert(max_abs(G1, R1) < 0.02 / 127 * 2),                     % one step, no drift
                  Target = case E of undefined -> G1; _ -> nerlFedTensor:add(G1, E) end,
                  ?assert(max_abs(nerlFedTensor:add(R1, E1), Target) < 1.0e-6), % R' + E' = G + E
                  Full = nerlFedPayload:bytes(nerlFedPayload:pack(G1, undefined, none, false)),
                  ?assert(Full / nerlFedPayload:bytes(Based) > 3.8),
                  {G1, R1, ClientR1, E1}
                end, {G0, G0, G0, undefined}, lists:seq(1, 30)),
  ?assertEqual(?N, length(nerlFedTensor:to_list(Last))).

%% the same with the native kernels when the NIF is loaded (sender and receiver
%% decode with the same backend)
step_is_exact_on_the_native_backend() ->
  nerlFedTensor:set_backend(auto),
  try
    case nerlFedTensor:backend() of
      nif -> step_is_exact_and_error_feedback_bounds_drift();
      erlang -> ok
    end
  after
    nerlFedTensor:set_backend(erlang)
  end.

based_payload_helpers() ->
  P = nerlFedPayload:pack(t([1.0, 2.0]), t([0.0, 0.0]), delta_int8, true),
  B = nerlFedPayload:based(4, P),
  ?assertEqual(4, nerlFedPayload:base_version(B)),
  ?assertEqual(none, nerlFedPayload:base_version(P)),
  ?assertEqual(none, nerlFedPayload:base_version(garbage)),
  ?assertEqual(delta, nerlFedPayload:kind(B)),
  ?assertEqual(nerlFedPayload:bytes(P), nerlFedPayload:bytes(B)),
  ?assertEqual(none, nerlFedPayload:downlink_full_codec(delta_int8)),
  ?assertEqual(float16, nerlFedPayload:downlink_full_codec(float16)),
  %% a zero change (identical models) is a zero delta
  {Z, R, _} = nerlFedPayload:downlink_delta(t([1.0, 2.0]), t([1.0, 2.0]), undefined),
  ?assertEqual([1.0, 2.0], nerlFedTensor:to_list(R)),
  ?assertEqual([1.0, 2.0], nerlFedTensor:to_list(nerlFedPayload:unpack(Z, t([1.0, 2.0]), float))).

config_accepts_downlink_delta_int8() ->
  ?assertMatch(#{compression := #{downlink := delta_int8}}, collab(#{})),
  ?assertMatch(#{compression := #{downlink := none}},
               collab(#{<<"compression">> => #{}})),
  ?assertThrow(_, collab(#{<<"compression">> => #{<<"downlink">> => <<"topk">>}})).

%%% ------------------------------------------------------------------
%%% Simulated collaborations
%%% ------------------------------------------------------------------
%%% Every message of a coordinator or a client arrives in the test process and
%%% is routed by pump/1: to a coordinator (deliver) or to a client
%%% (nerlFedClient:on_message, raised errors ignored like the worker does).
%%% Sim = #{servers => #{Name => Pid}, clients => #{Name => #fl_client{}},
%%%         drop => [{Client, fl_global, MaxVersion}] (the client's global models up to
%%%                  MaxVersion are lost),
%%%         reports => [Record], resyncs => integer()}

sim_test_() ->
  {foreach, fun() -> nerlFedTensor:set_backend(erlang), logger:set_primary_config(level, none),
                     flush_mailbox(), ets:new(dl_models, [named_table, public]) end,
   fun(_) -> ets:delete(dl_models), nerlFedTensor:set_backend(auto), logger:set_primary_config(level, notice) end,
   [{timeout, 120, fun exact_with_lost_messages_and_late_join/0},
    {timeout, 30, fun mismatched_base_gets_full_model/0},
    {timeout, 120, fun unselected_policies_stay_exact/0},
    {timeout, 60, fun hierarchical_tiers_stay_exact/0},
    {timeout, 30, fun aggregator_checks_the_parent_delta_base/0},
    {timeout, 120, fun close_to_the_uncompressed_run/0}]}.

server_env(Name) ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {msg, To, Msg}, ok end,
    report => fun(R) -> Me ! {report, Name, R}, ok end}.

client_env(Name) ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {msg, To, Msg}, ok end,
    get => fun() -> ets:lookup_element(dl_models, Name, 2) end,
    set => fun(W) -> ets:insert(dl_models, {Name, W}), ets:insert(dl_models, {{set, Name}, W}), ok end}.

start_server(Name, Collab, Clients, Extra) ->
  {ok, Pid} = nerlFedServer:start_link(maps:merge(#{name => Name, collab => Collab, clients => Clients,
                                                    initial_global => noise({9, 9, 9}, 1.0), env => server_env(Name)},
                                                  Extra)),
  nerlFedServer:phase_start(Pid),
  Pid.

new_sim(Servers) -> #{servers => Servers, clients => #{}, drop => [], reports => [], resyncs => 0}.

add_client(Name, Server, Collab, Sim = #{clients := Cs}) ->
  ets:insert(dl_models, {Name, t(lists:duplicate(?N, 0.0))}),
  C = nerlFedClient:join(nerlFedClient:new(Name, Collab, Server, #{}), client_env(Name)),
  pump(Sim#{clients := Cs#{Name => C}}).

%% route messages until the clients Names (all: every client) wait for nothing
%% (no unanswered update or join) and no message is in flight; a round that
%% waits for a missing client closes on its deadline meanwhile
pump(Sim) -> pump(Sim, all).
pump(Sim, Names) -> pump(Sim, Names, erlang:monotonic_time(millisecond) + ?PUMP_MAX_MS).
pump(Sim, Names, Until) ->
  receive
    {msg, To, Msg} -> pump(route(To, Msg, Sim), Names, Until);
    {report, Name, R} -> pump(Sim#{reports := [{Name, R} | maps:get(reports, Sim)]}, Names, Until)
  after ?QUIET_MS ->
    case idle(Names, Sim) orelse erlang:monotonic_time(millisecond) > Until of
      true -> Sim;
      false -> pump(Sim, Names, Until)
    end
  end.

idle(all, Sim = #{clients := Cs}) -> idle(maps:keys(Cs), Sim);
idle(Names, #{clients := Cs}) -> lists:all(fun(N) -> (maps:get(N, Cs))#fl_client.awaiting =:= none end, Names).

flush_mailbox() ->
  receive _ -> flush_mailbox()
  after 0 -> ok
  end.

route(To, Msg, Sim = #{servers := Servers, clients := Cs, drop := Drop}) ->
  Tag = element(1, Msg),
  Sim1 = case Tag of
           ?FL_RESYNC -> Sim#{resyncs := maps:get(resyncs, Sim) + 1};
           _ -> Sim
         end,
  Lost = [D || D = {T, ?FL_GLOBAL, MaxVersion} <- Drop, T =:= To, Tag =:= ?FL_GLOBAL, element(4, Msg) =< MaxVersion],
  case {maps:find(To, Servers), Lost =/= []} of
    {_, true} -> Sim1;
    {{ok, Pid}, false} -> nerlFedServer:deliver(Pid, Msg), Sim1;
    {error, false} ->
      C = maps:get(To, Cs),
      C1 = try nerlFedClient:on_message(Msg, C, client_env(To)) of
             {C2 = #fl_client{base = {Bin, _}, steps = 0}, _Directive} when C2#fl_client.version > C#fl_client.version ->
               %% a new global model (no local progress kept): the client set exactly its new base
               ?assertEqual(Bin, element(1, ets:lookup_element(dl_models, {set, To}, 2))),
               C2;
             {C2, _Directive} -> C2
           catch error:{nerlfed_payload, _} -> C
           end,
      Sim1#{clients := Cs#{To => C1}}
  end.

%% every client that can train runs one local step (local_steps = 1: an update,
%% routed by the caller's pump);
%% the step is seeded by the version it trains from (runs compare version by version)
train_all(_Round, Sim = #{clients := Cs}) ->
  Cs1 = maps:map(fun(Name, C) ->
                   case C#fl_client.joined andalso C#fl_client.awaiting =:= none andalso C#fl_client.selected of
                     true ->
                       Env = client_env(Name),
                       W = (maps:get(get, Env))(),
                       Step = noise({C#fl_client.version, erlang:phash2(Name), 1}, 0.1),
                       (maps:get(set, Env))(nerlFedTensor:add(W, Step)),
                       {C1, _} = nerlFedClient:on_batch(C, #{n => 10, loss => 0.5}, Env),
                       C1;
                     false -> C
                   end
                 end, Cs),
  Sim#{clients := Cs1}.

global(Pid) -> nerlFedServer:get_global(Pid).

%% every client of Server that holds the server's version holds its model bit
%% for bit (its base: the model it set when the global model came and trains
%% from); returns how many do
assert_exact(Pid, Names, #{clients := Cs}) ->
  {V, {GBin, _}} = global(Pid),
  InSync = [N || N <- Names, maps:is_key(N, Cs), (maps:get(N, Cs))#fl_client.version =:= V],
  [?assertEqual({N, GBin}, {N, element(1, (maps:get(N, Cs))#fl_client.base)}) || N <- InSync],
  length(InSync).

reports(Name, #{reports := Rs}) -> lists:reverse([R || {N, R} <- Rs, N =:= Name]).

%% Rounds with a late join and a lost fl_global: the client that misses a model
%% then gets a delta of a base it does not hold, requests the full model
%% (fl_resync) and is exact again; in-sync rounds cost about a quarter of the
%% float32 downlink. Only the rounds without b depend on the deadline (they
%% are repeated until one closed without b, whatever the machine load).
exact_with_lost_messages_and_late_join() ->
  Collab = collab(#{<<"participation">> => #{<<"deadline_ms">> => ?DEADLINE_MS}}),
  Ws = start_server(ws, Collab, [a, b, c], #{}),
  S0 = add_client(b, ws, Collab, add_client(a, ws, Collab, new_sim(#{ws => Ws}))),
  Rounds = fun(Sim, Rs) -> lists:foldl(fun(R, S) ->
                                         S1 = pump(train_all(R, S)),
                                         assert_exact(Ws, [a, b, c], S1),
                                         S1
                                       end, Sim, Rs) end,
  S1 = Rounds(add_client(c, ws, Collab, Rounds(S0, [1, 2, 3])), [4, 5]),   % c joins late
  ?assertEqual(3, assert_exact(Ws, [a, b, c], S1)),
  %% b misses the next model (every copy: the deadline skips re-send it) and
  %% waits for it; a and c train on
  {V0, _} = global(Ws),
  S2 = pump(train_all(6, S1#{drop := [{b, ?FL_GLOBAL, V0 + 1}]}), [a, c]),
  S3 = resync_rounds(Ws, S2, 20),
  ?assert(maps:get(resyncs, S3) >= 1),
  S4 = Rounds(S3, [7, 8, 9]),
  ?assertEqual(3, assert_exact(Ws, [a, b, c], S4)),
  Rs = reports(ws, S4),
  Delta = [R || R = #{downlink_full := 0, skipped := false} <- Rs],
  ?assert(length(Delta) >= 5),
  ?assert(lists:any(fun(#{downlink_full := F}) -> F > 0 end, Rs) orelse maps:get(resyncs, S4) >= 1),
  %% in-sync rounds: every receiver got the int8 delta (n bytes + a float32 scale per 256)
  DeltaBytes = ?N + 4 * ((?N + 255) div 256),
  [?assertEqual(0, maps:get(bytes_down, R) rem DeltaBytes) || R <- Delta],
  Full = nerlFedPayload:bytes(nerlFedPayload:pack(element(2, global(Ws)), undefined, none, false)),
  ?assert(Full / DeltaBytes > 3.9),
  nerlFedServer:stop(Ws).

%% a and c train until a round closed without b (deadline) and b resynced
resync_rounds(_Ws, S, 0) -> S;
resync_rounds(Ws, S = #{clients := Cs}, Tries) ->
  case maps:get(resyncs, S) >= 1 andalso (maps:get(b, Cs))#fl_client.awaiting =:= none of
    true -> S;
    false ->
      S1 = pump(train_all(0, S), [a, c]),
      assert_exact(Ws, [a, b, c], S1),
      resync_rounds(Ws, pump(S1, [b], erlang:monotonic_time(millisecond) + 2 * ?DEADLINE_MS), Tries - 1)
  end.

%% a delta of a base the client does not hold is not applied: the client asks
%% for the full model and the server answers with it (float32, self contained)
mismatched_base_gets_full_model() ->
  Collab = collab(#{}),
  C0 = nerlFedClient:new(a, Collab, ws, #{}),
  ets:insert(dl_models, {a, t(lists:duplicate(?N, 0.0))}),
  Env = client_env(a),
  C1 = nerlFedClient:join(C0, Env),
  receive {msg, ws, {?FL_JOIN, _, a, _}} -> ok after 1000 -> error(no_join) end,
  Base = noise({4, 4, 4}, 1.0),
  {C2, _} = nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, 1, 3, {full, Base}, #{round => 3}}, C1, Env),
  Delta = nerlFedPayload:based(2, nerlFedPayload:pack(nerlFedTensor:add(Base, noise({5, 5, 5}, 0.1)), Base, delta_int8, true)),
  {C3, continue} = nerlFedClient:on_message({?FL_GLOBAL, 1, 3, 4, Delta}, C2, Env),
  ?assertEqual(C2, C3),                                                   % nothing applied
  ?assertEqual(element(1, Base), element(1, ets:lookup_element(dl_models, a, 2))),
  receive {msg, ws, {?FL_RESYNC, 1, a, 3}} -> ok after 1000 -> error(no_resync) end,
  %% the same delta on the right base is applied
  Good = setelement(2, Delta, 3),
  {C4, _} = nerlFedClient:on_message({?FL_GLOBAL, 1, 3, 4, Good}, C2, Env),
  ?assertEqual(4, C4#fl_client.version),
  %% a based payload never decodes on another base (decode_global raises)
  ?assertError({nerlfed_payload, {base_mismatch, 2, 3}},
               nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, 1, 4, Delta, #{}}, C1#fl_client{version = 3}, Env)),
  %% the server answers fl_resync with the full model
  Ws = start_server(ws, Collab, [a, b, c], #{}),
  S = add_client(a, ws, Collab, new_sim(#{ws => Ws})),
  nerlFedServer:deliver(Ws, {?FL_RESYNC, 0, a, -1}),
  {V, G} = global(Ws),
  receive {msg, a, {?FL_GLOBAL, _, _, V, {full, G}}} -> ok after 1000 -> error(no_full_model) end,
  nerlFedServer:deliver(Ws, {?FL_RESYNC, 0, stranger, -1}),
  receive {msg, stranger, _} -> error(unexpected) after 100 -> ok end,
  _ = S,
  nerlFedServer:stop(Ws).

%% client sampling (fraction 0.5): unselected clients still receive every
%% global model (they are active) and stay exact under every unselected policy
unselected_policies_stay_exact() ->
  lists:foreach(
    fun(Policy) ->
      Collab = collab(#{<<"participation">> => #{<<"deadline_ms">> => 0, <<"fraction">> => 0.5,
                                                 <<"unselected">> => atom_to_binary(Policy)}}),
      Ws = start_server(ws, Collab, [a, b, c], #{}),
      S0 = lists:foldl(fun(N, S) -> add_client(N, ws, Collab, S) end, new_sim(#{ws => Ws}), [a, b, c]),
      S1 = lists:foldl(fun(R, S) ->
                         S2 = pump(train_all(R, S)),
                         assert_exact(Ws, [a, b, c], S2),
                         S2
                       end, S0, lists:seq(1, 6)),
      {V, _} = global(Ws),
      ?assert(V >= 4),
      ?assertEqual(3, assert_exact(Ws, [a, b, c], S1)),
      nerlFedServer:stop(Ws),
      ets:delete_all_objects(dl_models),
      flush_mailbox()
    end, ?COLLAB_UNSELECTED_POLICIES).

%% root ws <- aggregator ag <- clients a, b: the aggregator decodes the root's
%% deltas on the parent model it holds and re-encodes for its children; the
%% children hold the aggregator's model bit for bit, the aggregator's model
%% stays within one quantization step of the root's (no drift over rounds)
hierarchical_tiers_stay_exact() ->
  Collab = collab(#{<<"participation">> => #{<<"deadline_ms">> => 0}}),
  Ws = start_server(ws, Collab, [ag], #{}),
  Ag = start_server(ag, Collab, [a, b], #{parent => ws}),
  S0 = add_client(b, ag, Collab, add_client(a, ag, Collab, new_sim(#{ws => Ws, ag => Ag}))),
  S1 = lists:foldl(fun(R, S) ->
                     Sa = pump(train_all(R, S)),
                     ?assertEqual(2, assert_exact(Ag, [a, b], Sa)),
                     {_, Root} = global(Ws),
                     {_, Agg} = global(Ag),
                     ?assert(max_abs(Root, Agg) < 0.002),          % one int8 step per tier, no drift
                     Sa
                   end, S0, lists:seq(1, 8)),
  {V, _} = global(Ws),
  ?assert(V >= 7),
  ?assert(length([R || R = #{downlink_full := 0} <- reports(ws, S1)]) >= 6),
  nerlFedServer:stop(Ag),
  nerlFedServer:stop(Ws).

%% an aggregator decodes a root delta on the root model of its base version;
%% a delta of another base is ignored and the full model is requested
aggregator_checks_the_parent_delta_base() ->
  Collab = collab(#{<<"participation">> => #{<<"deadline_ms">> => 0}}),
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {msg, To, Msg}, ok end, report => fun(_) -> ok end},
  {ok, Ag} = nerlFedServer:start_link(#{name => ag, collab => Collab, clients => [a], parent => p,
                                        initial_global => t([0.0, 0.0]), env => Env}),
  nerlFedServer:phase_start(Ag),
  nerlFedServer:deliver(Ag, {?FL_JOIN, "tok", a, #{}}),
  receive {msg, p, {?FL_JOIN, _, ag, _}} -> ok after 1000 -> error(no_parent_join) end,
  P3 = t([1.0, 2.0]),
  nerlFedServer:deliver(Ag, {?FL_JOIN_ACK, "tok", p, 9, 3, {full, P3}, #{round => 3}}),
  AV = receive {msg, a, {?FL_JOIN_ACK, _, ag, _Sid, V0, _, _}} -> V0 after 1000 -> error(no_child_ack) end,
  %% a newer root model as a delta of version 2 (not held): ignored, resync asked
  {D4, P4, _} = nerlFedPayload:downlink_delta(t([1.5, 2.5]), P3, undefined),
  nerlFedServer:deliver(Ag, {?FL_GLOBAL, 9, 3, 4, nerlFedPayload:based(2, D4)}),
  receive {msg, p, {?FL_RESYNC, 9, ag, 3}} -> ok after 1000 -> error(no_resync) end,
  ?assertMatch({AV, _}, global(Ag)),
  %% the same delta of version 3 (held): adopted, bit for bit the root's model
  nerlFedServer:deliver(Ag, {?FL_GLOBAL, 9, 3, 4, nerlFedPayload:based(3, D4)}),
  {AV1, G} = global(Ag),
  ?assert(AV1 > AV),
  ?assertEqual(element(1, P4), element(1, G)),
  nerlFedServer:stop(Ag).

until_version(Ws, V, S, Tries) when Tries > 0 ->
  case global(Ws) of
    {V, _} -> S;
    _ -> until_version(Ws, V, pump(train_all(0, S)), Tries - 1)
  end.

%% the same rounds with downlink none and delta_int8 end on nearly the same model
close_to_the_uncompressed_run() ->
  Run = fun(Downlink) ->
          %% no deadline: every round aggregates the three clients (no timing dependence)
          Collab = collab(#{<<"compression">> => #{<<"downlink">> => Downlink},
                            <<"participation">> => #{<<"deadline_ms">> => 0}}),
          Ws = start_server(ws, Collab, [a, b, c], #{}),
          S0 = lists:foldl(fun(N, S) -> add_client(N, ws, Collab, S) end, new_sim(#{ws => Ws}), [a, b, c]),
          S1 = until_version(Ws, 10, S0, 40),
          {V, G} = global(Ws),
          Bytes = lists:sum([maps:get(bytes_down, R) || R <- reports(ws, S1)]),
          nerlFedServer:stop(Ws),
          ets:delete_all_objects(dl_models),
          flush_mailbox(),
          {V, G, Bytes}
        end,
  {V1, G1, B1} = Run(<<"none">>),
  {V2, G2, B2} = Run(<<"delta_int8">>),
  ?assertEqual(V1, V2),
  ?assert(max_abs(G1, G2) < 0.01),
  ?assert(B1 / B2 > 3.5).
