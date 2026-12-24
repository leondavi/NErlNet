%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc participation.unselected - what a client that is not sampled for a
%%% round (participation.fraction < 1) does with its batches:
%%%   train   (default) trains; the next global model replaces that work
%%%   idle    waits (fl_sync) and buffers up to buffer_batches, trained once sampled
%%%   discard waits and drops them
%%%   rebase  trains and keeps the work: w = global + (w_now - w_base), sent once sampled
%%% Also: round.weighting label_counts is an alias of num_samples.
%%% Client protocol unit tests and an integration test with real workerGeneric
%%% processes (mock backend) and a real nerlFedServer.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedUnselected_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(SID, 9).
-define(QUIET_MS, 40).
-define(PUMP_DEADLINE_MS, 20000).

entry(Unselected, Fraction) ->
  #{<<"name">> => <<"fedU">>, <<"token">> => <<"tok">>,
    <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>, <<"w2">>]},
    <<"round">> => #{<<"local_steps">> => 2, <<"buffer_batches">> => 16},
    <<"participation">> => #{<<"fraction">> => Fraction, <<"deadline_ms">> => 0, <<"unselected">> => Unselected}}.

collab(Unselected) -> collab(Unselected, 0.5).
collab(Unselected, Fraction) ->
  [C] = nerlFedConfig:parse_collaborations([entry(Unselected, Fraction)], #{}),
  C.

%%% ---- configuration ----------------------------------------------------------

config_test_() ->
  {setup, fun() -> logger:set_primary_config(level, none) end, fun(_) -> logger:set_primary_config(level, notice) end,
   [fun config_values/0, fun label_counts_alias/0]}.

config_values() ->
  [Default] = nerlFedConfig:parse_collaborations([maps:remove(<<"participation">>, entry(<<"idle">>, 0.5))], #{}),
  ?assertEqual(train, maps:get(unselected, maps:get(participation, Default))),
  [?assertEqual(P, maps:get(unselected, maps:get(participation, collab(atom_to_binary(P))))) || P <- [train, idle, rebase, discard]],
  ?assertEqual(idle, maps:get(unselected, nerlFedConfig:client_cfg(collab(<<"idle">>)))),
  ?assertThrow({nerlfed_config_error, _}, collab(<<"sleep">>)),
  %% every client is sampled with fraction 1.0: the option has no effect (warning)
  [C1] = nerlFedConfig:from_dc(dc(entry(<<"idle">>, 1.0))),
  ?assertMatch([_], [W || W <- maps:get(warnings, C1), string:find(W, "participation.unselected") =/= nomatch]),
  [C2] = nerlFedConfig:from_dc(dc(entry(<<"idle">>, 0.5))),
  ?assertEqual([], [W || W <- maps:get(warnings, C2), string:find(W, "participation.unselected") =/= nomatch]).

label_counts_alias() ->
  E = entry(<<"train">>, 1.0),
  [C] = nerlFedConfig:parse_collaborations([E#{<<"round">> => #{<<"weighting">> => <<"label_counts">>}}], #{}),
  ?assertEqual(num_samples, maps:get(weighting, maps:get(round, C))).

dc(Entry) ->
  #{<<"workers">> => [#{<<"name">> => W, <<"model_sha">> => <<"m">>} || W <- [<<"ws">>, <<"w1">>, <<"w2">>]],
    <<"model_sha">> => #{<<"m">> => #{<<"distributedSystemType">> => <<"0">>}},
    <<"collaborations">> => [Entry]}.

%%% ---- client protocol ----------------------------------------------------------

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> get(model) end,
    set => fun(W) -> put(model, W), ok end}.

t(L) -> nerlFedTensor:from_list(L, float).
model() -> nerlFedTensor:to_list(get(model)).

sent() ->
  receive {to, _To, Msg} -> [Msg | sent()]
  after 0 -> []
  end.

%% joined with client sampling: not selected until an fl_round_start
joined(Unselected) ->
  put(model, t([5.0, 5.0])),
  Collab = collab(Unselected),
  C1 = nerlFedClient:join(nerlFedClient:new(w1, Collab, ws, #{}), env()),
  _ = sent(),
  Cfg = maps:merge(nerlFedConfig:client_cfg(Collab), #{round => 0, version => 0}),
  nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, ?SID, 0, {full, t([0.0, 0.0])}, Cfg}, C1, env()).

round_start(Round) -> {?FL_ROUND_START, ?SID, Round, 0, #{selected => true}}.
global(Round, Version, Values) -> {?FL_GLOBAL, ?SID, Round, Version, {full, t(Values)}}.

client_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun train_default/0, fun idle_waits_until_sampled/0, fun discard_drops/0, fun rebase_keeps_work/0]}.

%% default: a client that is not sampled trains; the next global model replaces it
train_default() ->
  {C, resume} = joined(<<"train">>),
  ?assertNot(nerlFedClient:is_idle(C)),
  ?assertEqual({buffer, 16}, nerlFedClient:wait_policy(C)),
  put(model, t([1.0, 1.0])),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1}, env()),
  {C2, continue} = nerlFedClient:on_batch(C1, #{n => 1}, env()),   % not sampled: no update
  [] = sent(),
  {C3, continue} = nerlFedClient:on_message(global(0, 1, [10.0, 10.0]), C2, env()),
  ?assertEqual([10.0, 10.0], model()),
  ?assertEqual(0, C3#fl_client.steps).

idle_waits_until_sampled() ->
  {C, sync} = joined(<<"idle">>),                                 % waits for its round
  ?assert(nerlFedClient:is_idle(C)),
  ?assertEqual({buffer, 16}, nerlFedClient:wait_policy(C)),         % batches kept meanwhile
  {C1, resume} = nerlFedClient:on_message(round_start(0), C, env()),
  ?assertNot(nerlFedClient:is_idle(C1)),
  {C2, continue} = nerlFedClient:on_batch(C1, #{n => 1}, env()),
  {C3, sync} = nerlFedClient:on_batch(C2, #{n => 1}, env()),        % update sent, waits for the model
  [{?FL_UPDATE, ?SID, 0, 0, w1, _, _}] = sent(),
  %% not sampled for the next round: keeps waiting after the global model
  {C4, sync} = nerlFedClient:on_message(global(0, 1, [3.0, 3.0]), C3, env()),
  ?assertEqual([3.0, 3.0], model()),
  ?assert(nerlFedClient:is_idle(C4)),
  %% sampled for round 2 (the start may come first): trains again
  {C5, resume} = nerlFedClient:on_message(round_start(2), C4, env()),
  ?assertNot(nerlFedClient:is_idle(C5)).

discard_drops() ->
  {C, sync} = joined(<<"discard">>),
  ?assert(nerlFedClient:is_idle(C)),
  ?assertEqual({block, 0}, nerlFedClient:wait_policy(C)),
  {C1, resume} = nerlFedClient:on_message(round_start(0), C, env()),
  ?assertEqual({buffer, 16}, nerlFedClient:wait_policy(C1)).        % on_wait while sampled

%% rebase: two batches move the model from the global [0, 0] to [1, 2] while
%% not sampled; the next global [10, 10] keeps them: [11, 12], and the batches
%% count in the client's next update
rebase_keeps_work() ->
  {C, resume} = joined(<<"rebase">>),
  ?assertNot(nerlFedClient:is_idle(C)),
  put(model, t([1.0, 2.0])),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 3}, env()),
  {C2, continue} = nerlFedClient:on_batch(C1, #{n => 3}, env()),
  [] = sent(),
  {C3, continue} = nerlFedClient:on_message(global(0, 1, [10.0, 10.0]), C2, env()),
  ?assertEqual([11.0, 12.0], model()),
  ?assertEqual({2, 6}, {C3#fl_client.steps, C3#fl_client.samples}),
  {C4, continue} = nerlFedClient:on_message(round_start(1), C3, env()),
  {_C5, sync} = nerlFedClient:on_batch(C4, #{n => 3}, env()),
  [{?FL_UPDATE, ?SID, 1, 1, w1, _, #{n := 9, steps := 3}}] = sent().

%%% ---- workers + coordinator ------------------------------------------------------

worker_args(ModelId, Init, Target) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, nerlFedMockBackend},
   "0", "none", "none", #{"init" => Init, "target" => Target}}.

start_worker(Name, ModelId, Init, Target, Collab) ->
  Stats = stats:generate_workers_stats_ets(),
  Pid = workerGeneric:start_link({Name, worker_args(ModelId, Init, Target), fun workerFederatedClient:controller/2,
                                  {client, #{server => ws}, Collab, Name}, self(), Stats, self()}),
  {Pid, Stats}.

pump(Server, Workers) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, _From, ws, {msg_with_event, fl, Msg}}} ->
      note_final(Msg),
      nerlFedServer:deliver(Server, Msg), pump(Server, Workers);
    {to, To, Msg} ->
      note_global(To, Msg),
      gen_statem:cast(maps:get(To, Workers), {fl, Msg}), pump(Server, Workers);
    {'$gen_cast', _ClientCast} -> pump(Server, Workers);
    {report, R} -> put(reports, [R | get_reports()]), pump(Server, Workers)
  after ?QUIET_MS -> ok
  end.

get_reports() -> case get(reports) of undefined -> []; L -> L end.

%% the round of each client's final update, and the last global model the
%% server sent to each client: {Round, Version, Weights}
note_final({?FL_UPDATE, _Sid, Round, _Version, Client, _Payload, #{final := true}}) ->
  put({final_round, Client}, Round);
note_final(_Msg) -> ok.

note_global(To, {?FL_GLOBAL, _Sid, Round, Version, {full, NT}}) ->
  put({last_global, To}, {Round, Version, nerlFedTensor:to_list(NT)});
note_global(_To, _Msg) -> ok.

%% {Version, Weights} of the global model that answered the client's final update
final_global(Client) ->
  {Round, Version, Weights} = get({last_global, Client}),
  ?assertEqual({Client, get({final_round, Client})}, {Client, Round}),
  {Version, Weights}.

pump_until(Server, Workers, Cond) ->
  pump_until(Server, Workers, Cond, erlang:monotonic_time(millisecond) + ?PUMP_DEADLINE_MS).
pump_until(Server, Workers, Cond, Deadline) ->
  pump(Server, Workers),
  case Cond() of
    true -> ok;
    false ->
      case erlang:monotonic_time(millisecond) >= Deadline of
        true -> error({condition_not_reached, nerlFedServer:status(Server)});
        false -> pump_until(Server, Workers, Cond, Deadline)
      end
  end.

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
state(Pid) -> element(1, sys:get_state(Pid)).
counter(Stats, Key) -> try ets:lookup_element(Stats, Key, 2) catch error:badarg -> 0 end.

worker_test_() ->
  {setup,
   fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start(), logger:set_primary_config(level, none) end,
   fun(_) -> nerlFedTensor:set_backend(auto), logger:set_primary_config(level, notice) end,
   [{timeout, 60, fun() -> workers_run(Policy, First) end} || Policy <- [idle, discard], First <- [w1, w2]]}.

%% 2 clients, one sampled per round: the phase ends (final sync of both), with
%% idle every batch is trained (buffered while not sampled), with discard the
%% batches that arrive while not sampled are dropped.
%% First is the client that joins first: it alone forms round 0, and the
%% seeded sampling picks the cohorts of the later rounds, so the join order
%% decides how far each client gets before its stream ends. Both orders run.
%% With w1 first (idle) w1 trains its 6 batches in rounds 0, 2, 3, sends its
%% final update in round 4 and leaves, while w2 still has 4 buffered batches
%% for rounds 5 and 6: final sync gives each client the model of the round
%% its final update closed, the last client to finish ends on the server's
%% final model.
workers_run(Policy, First) ->
  put(reports, []),
  [erase({K, C}) || K <- [last_global, final_round], C <- [w1, w2]],
  Collab = collab(atom_to_binary(Policy)),
  Me = self(),
  nerlFedMockNif:new_model(ws_model, [0.0, 0.0]),
  {ok, Server} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [w1, w2],
                                            initial_global => nerlFedMockNif:get_weights_nif(ws_model),
                                            env => #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
                                                     report => fun(R) -> Me ! {report, R}, ok end}}),
  M1 = list_to_atom("u1_" ++ atom_to_list(Policy)), M2 = list_to_atom("u2_" ++ atom_to_list(Policy)),
  {W1, S1} = start_worker(w1, M1, [5.0, 5.0], [2.0, 0.0], Collab),
  {W2, S2} = start_worker(w2, M2, [-5.0, 1.0], [0.0, 4.0], Collab),
  Workers = #{w1 => W1, w2 => W2},
  [gen_statem:cast(W, {training}) || W <- [W1, W2]],
  [Later] = [W || {C, W} <- maps:to_list(Workers), C =/= First],
  gen_statem:cast(maps:get(First, Workers), {start_stream, s1}),
  pump_until(Server, Workers, fun() -> maps:get(active, nerlFedServer:status(Server)) =:= [First] end),
  gen_statem:cast(Later, {start_stream, s1}),
  pump_until(Server, Workers, fun() -> maps:get(active, nerlFedServer:status(Server)) =:= [w1, w2] end),
  lists:foreach(fun(I) -> [gen_statem:cast(W, batch(I)) || W <- [W1, W2]], pump(Server, Workers) end, lists:seq(1, 6)),
  [gen_statem:cast(W, {end_stream, s1}) || W <- [W1, W2]],
  pump_until(Server, Workers,
             fun() -> maps:get(state, nerlFedServer:status(Server)) =:= registering
                        andalso state(W1) =:= train andalso state(W2) =:= train end),
  {FinalVersion, FinalNT} = nerlFedServer:get_global(Server),
  Final = nerlFedTensor:to_list(FinalNT),
  %% final sync of both: each client holds the global model that answered its
  %% final update (nothing is trained after it) ...
  {V1, G1} = final_global(w1),
  {V2, G2} = final_global(w2),
  ?assertEqual(G1, nerlFedMockNif:values(M1)),
  ?assertEqual(G2, nerlFedMockNif:values(M2)),
  %% ... and the client that finished last holds the server's final model
  ?assertEqual(FinalVersion, max(V1, V2)),
  [?assertEqual(Final, G) || {V, G} <- [{V1, G1}, {V2, G2}], V =:= FinalVersion],
  %% one client per round
  ?assert(lists:all(fun(#{participants := P}) -> length(P) =< 1 end, get_reports())),
  Trained = counter(S1, batches_received_train) + counter(S2, batches_received_train),
  Dropped = counter(S1, batches_dropped_train) + counter(S2, batches_dropped_train),
  case Policy of
    idle -> ?assertEqual({12, 0}, {Trained, Dropped});
    discard -> ?assert(Dropped > 0), ?assertEqual(12, Trained + Dropped)
  end,
  [gen_statem:cast(W, {idle}) || W <- [W1, W2]],
  pump_until(Server, Workers, fun() -> state(W1) =:= idle andalso state(W2) =:= idle end),
  nerlFedServer:stop(Server).
