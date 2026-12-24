%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of asynchronous buffered aggregation (round.mode
%%% buffered, FedBuff): configuration (golden vectors shared with Python and
%%% nerl_model), staleness weights, the buffered coordinator driven with a
%%% mock transport in deterministic message orders (buffer full, staleness
%%% weights, stale drop, server learning rate, server optimizers, merged
%%% updates, final flush, client drop, phase end, deadline, liveness,
%%% malformed updates, central DP, compression), the buffered client
%%% protocol and end to end convergence against synchronous FedAvg.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedBuffer_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(TIMEOUT, 1000).
-define(SID, 7).

%%% ------------------------------------------------------------------
%%% Configuration
%%% ------------------------------------------------------------------

err(Fun) ->
  try Fun(), no_error
  catch throw:{nerlfed_config_error, Msg} -> Msg
  end.

golden_test() ->
  logger:set_primary_config(level, none),
  Root = filename:dirname(filename:dirname(filename:dirname(filename:dirname(filename:absname(?FILE))))),
  {ok, Bin} = file:read_file(filename:join(Root, "src_erl/NerlnetApp/test/data/collab/round_mode_golden.json")),
  #{<<"cases">> := Cases} = jsx:decode(Bin, [return_maps]),
  ?assert(length(Cases) >= 20),
  [golden_case(Case) || Case <- Cases],
  logger:set_primary_config(level, notice).

golden_case(Case) ->
  Paradigm = maps:get(<<"paradigm">>, Case, <<"federated">>),
  Roles = case Paradigm of
            <<"hierarchical">> -> #{<<"server">> => <<"ws">>, <<"aggregators">> => #{<<"agg">> => [<<"w1">>, <<"w2">>]}};
            <<"gossip">> -> #{<<"peers">> => [<<"w1">>, <<"w2">>]};
            _ -> #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>, <<"w2">>]}
          end,
  Entry = maps:merge(#{<<"name">> => <<"fedB">>, <<"paradigm">> => Paradigm, <<"roles">> => Roles},
                     maps:with([<<"strategy">>, <<"round">>, <<"participation">>], Case)),
  Parse = fun() -> nerlFedConfig:parse_collaborations([Entry], #{}) end,
  case maps:get(<<"error">>, Case) of
    null ->
      [C] = Parse(),
      [?assertEqual({Case, json_value(V)}, {Case, maps:get(binary_to_atom(K), maps:get(round, C))})
       || {K, V} <- maps:to_list(maps:get(<<"normalized">>, Case, #{}))],
      [?assertEqual({Case, V}, {Case, maps:get(binary_to_atom(K), maps:get(params, maps:get(strategy, C)))})
       || {K, V} <- maps:to_list(maps:get(<<"normalized_params">>, Case, #{}))],
      Warnings = maps:get(warnings, C),
      [?assert(lists:member(binary_to_list(W), Warnings)) || W <- [maps:get(<<"warning">>, Case, <<>>)], W =/= <<>>],
      [?assertNot(lists:member(binary_to_list(W), Warnings)) || W <- [maps:get(<<"no_warning">>, Case, <<>>)], W =/= <<>>];
    Message ->
      ?assertEqual({Case, "collaboration fedB: " ++ binary_to_list(Message)}, {Case, err(Parse)})
  end.

json_value(V) when is_binary(V) -> binary_to_atom(V);
json_value(V) -> V.

client_cfg_test() ->
  Cfg = nerlFedConfig:client_cfg(collab(#{<<"participation">> => #{<<"fraction">> => 0.5, <<"deadline_ms">> => 0}})),
  ?assertMatch(#{round_mode := buffered, sampling := false}, Cfg),
  [Sync] = nerlFedConfig:parse_collaborations([#{<<"name">> => <<"s">>, <<"participation">> => #{<<"fraction">> => 0.5},
                                                 <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>]}}], #{}),
  ?assertMatch(#{round_mode := sync, sampling := true}, nerlFedConfig:client_cfg(Sync)).

%% legacy collaborations (no round.mode key) stay synchronous
legacy_is_sync_test() ->
  ?assertEqual(undefined, nerlFedBuffer:new(#{round => #{local_steps => 5}, strategy => #{name => fedavg, params => #{}}})).

staleness_weight_test() ->
  W = fun nerlFedBuffer:staleness_weight/4,
  ?assertEqual(1.0, W(constant, 0.5, 4, 100)),
  ?assertEqual(1.0, W(polynomial, 0.5, 4, 0)),
  ?assert(abs(W(polynomial, 0.5, 4, 3) - 0.5) < 1.0e-12),           % (1 + 3)^-0.5
  ?assert(abs(W(polynomial, 1.0, 4, 1) - 0.5) < 1.0e-12),
  ?assertEqual(1.0, W(hinge, 10.0, 4, 4)),
  ?assert(abs(W(hinge, 10.0, 4, 5) - 1 / 11) < 1.0e-12),            % 1 / (1 + 10 (5 - 4))
  ?assertEqual(1.0, W(polynomial, 0.0, 4, 50)).

%%% ------------------------------------------------------------------
%%% Coordinator helpers (mock transport, as nerlFedServer_tests)
%%% ------------------------------------------------------------------

collab(Overrides) -> collab(Overrides, #{}).
collab(Overrides, RoundOverrides) ->
  Round = maps:merge(#{<<"mode">> => <<"buffered">>, <<"buffer_size">> => 2, <<"staleness_weighting">> => <<"constant">>},
                     RoundOverrides),
  Entry = maps:merge(#{<<"name">> => <<"fedBuf">>, <<"token">> => <<"tok">>,
                       <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>, <<"b">>, <<"c">>]},
                       <<"round">> => Round,
                       <<"participation">> => #{<<"deadline_ms">> => 0}}, Overrides),
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    multicast => fun(Tos, Msg) -> [Me ! {to, T, Msg} || T <- Tos], ok end,
    report => fun(R) -> Me ! {report, R}, ok end,
    commit => fun(_G) -> ok end,
    busy => fun() -> Me ! busy, ok end,
    done => fun() -> Me ! done, ok end}.

start(Collab) -> start(Collab, [0.0, 0.0]).
start(Collab, Init) ->
  nerlFedTensor:set_backend(erlang),
  {ok, Pid} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [a, b, c],
                                         initial_global => t(Init), env => env()}),
  Pid.

t(L) -> nerlFedTensor:from_list(L, float).

recv(To, Tag) ->
  receive
    {to, To, Msg} when element(1, Msg) =:= Tag -> Msg
  after ?TIMEOUT -> error({no_message, To, Tag})
  end.

recv_report() ->
  receive {report, R} -> R
  after ?TIMEOUT -> error(no_report)
  end.

no_message(To) ->
  receive {to, To, Msg} -> error({unexpected, To, Msg})
  after 50 -> ok
  end.

flush() ->
  receive _ -> flush()
  after 0 -> ok
  end.

join(Pid, Client) ->
  nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", Client, #{}}),
  {?FL_JOIN_ACK, "tok", ws, Sid, _V, _P, _Cfg} = recv(Client, ?FL_JOIN_ACK),
  Sid.

%% a delta update trained from global version Base
delta(Pid, Sid, Base, Client, Values, N) -> delta(Pid, Sid, Base, Client, Values, N, false).
delta(Pid, Sid, Base, Client, Values, N, Final) ->
  send_update(Pid, Sid, Base, Client, {delta, t(Values)}, N, Final).

send_update(Pid, Sid, Base, Client, Payload, N, Final) ->
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, Base, Client, Payload, #{n => N, steps => 1, final => Final, loss => 0.5}}).

values({?FL_GLOBAL, _Sid, _R, _V, Payload}) -> nerlFedTensor:to_list(nerlFedPayload:unpack(Payload, undefined, float)).
version({?FL_GLOBAL, _Sid, _R, V, _Payload}) -> V.

close(A, B) -> close(A, B, 1.0e-5).
close(A, B, Eps) ->
  ?assertEqual(length(A), length(B)),
  lists:foreach(fun({X, Y}) -> ?assert(abs(X - Y) < Eps) end, lists:zip(A, B)).

state(Pid) -> maps:get(state, nerlFedServer:status(Pid)).

%%% ------------------------------------------------------------------
%%% Coordinator tests
%%% ------------------------------------------------------------------

server_test_() ->
  {foreach, fun() -> flush(), logger:set_primary_config(level, none) end,
   fun(_) -> logger:set_primary_config(level, notice), nerlFedTensor:set_backend(auto) end,
   [fun buffer_full_aggregates/0, fun staleness_weighted/0, fun stale_update_dropped/0,
    fun server_learning_rate/0, fun server_optimizer/0, fun fast_client_merged/0,
    fun final_updates_flush/0, fun client_drop_shrinks_buffer/0, fun phase_end_flushes/0,
    fun deadline_aggregates_partial_buffer/0, fun silent_client_removed/0,
    fun malformed_updates_rejected/0, fun central_dp_fixed_denominator/0, fun compressed_deltas/0,
    fun stale_final_ends_participation/0, fun rejected_final_ends_participation/0,
    fun last_stale_final_ends_the_phase/0]}.

%% K = 2 of 3 clients: the second update aggregates, the new model goes to the
%% two contributors only, the report is a buffered record
buffer_full_aggregates() ->
  Pid = start(collab(#{})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  ?assertEqual(collecting, state(Pid)),
  delta(Pid, Sid, 0, a, [1.0, 1.0], 10),
  no_message(a),
  delta(Pid, Sid, 0, b, [3.0, 5.0], 30),
  GA = recv(a, ?FL_GLOBAL), GB = recv(b, ?FL_GLOBAL),
  ?assertEqual(GA, GB),
  ?assertEqual(1, version(GA)),
  close([2.5, 4.0], values(GA)),                         % (10 [1,1] + 30 [3,5]) / 40
  no_message(c),
  R = recv_report(),
  ?assertMatch(#{round := 0, version := 1, participants := [a, b], stragglers := [], samples := 40,
                 mode := buffered, buffer_size := 2, buffered_updates := 2, staleness_max := 0,
                 dropped_stale := 0, closed_by := buffer_full, skipped := false}, R),
  ?assertEqual(0.0, maps:get(staleness_mean, R)),
  ?assertEqual(collecting, state(Pid)),
  nerlFedServer:stop(Pid).

%% polynomial alpha 1: an update one version old weighs 1/2 (not renormalized)
staleness_weighted() ->
  Pid = start(collab(#{}, #{<<"staleness_weighting">> => <<"polynomial">>, <<"staleness_alpha">> => 1})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [1.0, 1.0], 10),
  delta(Pid, Sid, 0, b, [3.0, 5.0], 30),
  recv(a, ?FL_GLOBAL), recv(b, ?FL_GLOBAL), recv_report(),
  delta(Pid, Sid, 0, c, [4.0, 4.0], 10),                 % trained from version 0: staleness 1
  delta(Pid, Sid, 1, a, [2.0, 0.0], 10),
  G = recv(c, ?FL_GLOBAL),
  ?assertEqual(G, recv(a, ?FL_GLOBAL)),
  %% n_avg = 15 over the 4 updates, K' = 2: (10/15 * 0.5 [4,4] + 10/15 [2,0]) / 2
  close([2.5 + 4 / 3, 4.0 + 2 / 3], values(G)),
  R = recv_report(),
  ?assertMatch(#{version := 2, round := 1, participants := [a, c], staleness_max := 1}, R),
  ?assertEqual(0.5, maps:get(staleness_mean, R)),
  nerlFedServer:stop(Pid).

%% max_staleness 0: an update of an older version is dropped, the sender gets
%% the current model and the next report counts it
stale_update_dropped() ->
  Pid = start(collab(#{}, #{<<"max_staleness">> => 0})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [1.0, 1.0], 1),
  delta(Pid, Sid, 0, b, [1.0, 1.0], 1),
  recv(a, ?FL_GLOBAL), recv(b, ?FL_GLOBAL), recv_report(),
  delta(Pid, Sid, 0, c, [100.0, 100.0], 1),
  Gc = recv(c, ?FL_GLOBAL),
  ?assertEqual(1, version(Gc)),
  close([1.0, 1.0], values(Gc)),
  ?assertEqual([], maps:get(reported, nerlFedServer:status(Pid))),
  delta(Pid, Sid, 1, a, [1.0, 0.0], 1),
  delta(Pid, Sid, 1, b, [1.0, 0.0], 1),
  close([2.0, 1.0], values(recv(a, ?FL_GLOBAL))),        % c's update never counted
  ?assertMatch(#{dropped_stale := 1, buffered_updates := 2}, recv_report()),
  nerlFedServer:stop(Pid).

%% FedAvg server learning rate eta: w = g + eta * Delta
server_learning_rate() ->
  Pid = start(collab(#{<<"strategy">> => #{<<"name">> => <<"fedavg">>, <<"params">> => #{<<"server_lr">> => 0.5}}}), [1.0, 1.0]),
  Sid = join(Pid, a), join(Pid, b),
  delta(Pid, Sid, 0, a, [2.0, 2.0], 1),
  delta(Pid, Sid, 0, b, [4.0, 4.0], 1),
  close([2.5, 2.5], values(recv(a, ?FL_GLOBAL))),       % 1 + 0.5 * 3
  nerlFedServer:stop(Pid).

%% server optimizers apply their step to the pseudo gradient Delta
server_optimizer() ->
  Pid = start(collab(#{<<"strategy">> => #{<<"name">> => <<"fedavgm">>,
                                           <<"params">> => #{<<"server_lr">> => 2.0, <<"momentum">> => 0.0}}})),
  Sid = join(Pid, a), join(Pid, b),
  delta(Pid, Sid, 0, a, [2.0, 2.0], 1),
  delta(Pid, Sid, 0, b, [4.0, 4.0], 1),
  close([6.0, 6.0], values(recv(a, ?FL_GLOBAL))),       % 0 + 2 * 3
  R = recv_report(),
  ?assert(abs(maps:get(pseudo_gradient_norm, R) - math:sqrt(18.0)) < 1.0e-6),
  ?assertEqual(fedavgm, maps:get(strategy, R)),
  nerlFedServer:stop(Pid).

%% a fast client sends twice before the buffer is full: its deltas add up and
%% it counts once towards K
fast_client_merged() ->
  Pid = start(collab(#{})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [1.0, 0.0], 1),
  delta(Pid, Sid, 0, a, [1.0, 0.0], 1),
  no_message(a),
  ?assertEqual([a], maps:get(reported, nerlFedServer:status(Pid))),
  delta(Pid, Sid, 0, b, [0.0, 2.0], 2),
  %% n_avg = 4/3, K' = 2: every update contributes n_i / n_avg: (0.75 [1,0] + 0.75 [1,0] + 1.5 [0,2]) / 2
  close([0.75, 1.5], values(recv(a, ?FL_GLOBAL))),
  ?assertMatch(#{participants := [a, b], samples := 4, buffered_updates := 3}, recv_report()),
  nerlFedServer:stop(Pid).

%% every active client sent its final update: the buffer is flushed below K,
%% the finishing clients get the same model and leave
final_updates_flush() ->
  Pid = start(collab(#{}, #{<<"buffer_size">> => 3})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, Sid, c, stream_end}),
  delta(Pid, Sid, 0, a, [2.0, 2.0], 1, true),
  no_message(a),                                         % b still trains
  delta(Pid, Sid, 0, b, [4.0, 4.0], 1, true),
  GA = recv(a, ?FL_GLOBAL),
  ?assertEqual(GA, recv(b, ?FL_GLOBAL)),
  close([3.0, 3.0], values(GA)),
  ?assertMatch(#{closed_by := complete}, recv_report()),
  ?assertEqual(registering, state(Pid)),
  receive done -> ok after ?TIMEOUT -> error(not_done) end,
  nerlFedServer:stop(Pid).

%% K = 2 but only one client left: its update aggregates on its own
client_drop_shrinks_buffer() ->
  Pid = start(collab(#{})),
  Sid = join(Pid, a), join(Pid, b),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, Sid, b, phase_end}),
  delta(Pid, Sid, 0, a, [2.0, 4.0], 1),
  close([2.0, 4.0], values(recv(a, ?FL_GLOBAL))),
  no_message(b),
  nerlFedServer:stop(Pid).

%% phase end flushes a partial buffer and resets the clients
phase_end_flushes() ->
  Pid = start(collab(#{})),
  Sid = join(Pid, a), join(Pid, b),
  delta(Pid, Sid, 0, a, [2.0, 4.0], 1),
  nerlFedServer:phase_end(Pid),
  close([1.0, 2.0], values(recv(a, ?FL_GLOBAL))),        % one update of K' = 2: half a step
  no_message(b),
  ?assertMatch(#{closed_by := phase_end, version := 1, participants := [a]}, recv_report()),
  ?assertEqual(registering, state(Pid)),
  nerlFedServer:stop(Pid).

%% a buffer open for deadline_ms aggregates with >= min_clients clients
deadline_aggregates_partial_buffer() ->
  Pid = start(collab(#{<<"participation">> => #{<<"deadline_ms">> => 60, <<"min_clients">> => 1}}, #{<<"buffer_size">> => 3})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [3.0, 3.0], 1),
  close([1.0, 1.0], values(recv(a, ?FL_GLOBAL))),        % one update of K' = 3
  ?assertMatch(#{closed_by := deadline}, recv_report()),
  no_message(b),
  ?assertEqual(collecting, state(Pid)),
  nerlFedServer:stop(Pid).

%% a client that never sends is removed after ?FL_MAX_MISSED_ROUNDS deadlines,
%% so it does not keep the coordinator busy; its next update brings it back
silent_client_removed() ->
  Pid = start(collab(#{<<"participation">> => #{<<"deadline_ms">> => 20}})),
  Sid = join(Pid, a),
  receive busy -> ok after ?TIMEOUT -> error(not_busy) end,
  receive done -> ok after ?TIMEOUT -> error(not_done) end,
  ?assertEqual(registering, state(Pid)),
  delta(Pid, Sid, 0, a, [1.0, 1.0], 1),
  recv(a, ?FL_GLOBAL),                                   % back (stale answer), a buffer opens
  ?assertEqual(collecting, state(Pid)),
  nerlFedServer:stop(Pid).

%% malformed updates are answered with the current model and change nothing
malformed_updates_rejected() ->
  Pid = start(collab(#{})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [1.0, 1.0], 1),
  delta(Pid, Sid, 0, b, [1.0, 1.0], 1),
  recv(a, ?FL_GLOBAL), recv(b, ?FL_GLOBAL), recv_report(),
  %% a full model of an older version (the server keeps no old models)
  send_update(Pid, Sid, 0, c, {full, t([9.0, 9.0])}, 1, false),
  ?assertEqual(1, version(recv(c, ?FL_GLOBAL))),
  %% a newer version than the server's
  delta(Pid, Sid, 5, c, [9.0, 9.0], 1),
  recv(c, ?FL_GLOBAL),
  %% other dims
  delta(Pid, Sid, 1, c, [9.0, 9.0, 9.0], 1),
  recv(c, ?FL_GLOBAL),
  ?assertEqual([], maps:get(reported, nerlFedServer:status(Pid))),
  %% a full model of the current version is its delta from the global model
  send_update(Pid, Sid, 1, a, {full, t([2.0, 3.0])}, 1, false),
  delta(Pid, Sid, 1, b, [1.0, 0.0], 1),
  close([2.0, 2.0], values(recv(a, ?FL_GLOBAL))),        % 1 + ([1, 2] + [1, 0]) / 2
  ?assert(is_process_alive(Pid)),
  nerlFedServer:stop(Pid).

%% central DP: clipped deltas, uniform weights, fixed denominator max(updates, K)
central_dp_fixed_denominator() ->
  Pid = start(collab(#{<<"privacy">> => #{<<"mode">> => <<"central">>, <<"clip_norm">> => 1.0, <<"noise_multiplier">> => 0.0}},
                     #{<<"buffer_size">> => 3})),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [3.0, 4.0], 100),                % norm 5 -> [0.6, 0.8]
  delta(Pid, Sid, 0, b, [0.0, 0.5], 1),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, Sid, c, stream_end}),
  %% a and b are the active clients and both reported: K = min(3, 2), denominator max(2, 3)
  close([0.2, 1.3 / 3], values(recv(a, ?FL_GLOBAL))),
  nerlFedServer:stop(Pid).

%% compressed uplink deltas (int8, top-k) are decoded into the buffer
compressed_deltas() ->
  Pid = start(collab(#{})),
  Sid = join(Pid, a), join(Pid, b),
  Base = t([0.0, 0.0]),
  Int8 = nerlFedPayload:pack(t([1.0, 2.0]), Base, delta_int8, true),
  {TopK, _} = nerlFedPayload:pack(t([0.0, 4.0]), Base, topk, true, #{ratio => 0.5, error_feedback => false}),
  send_update(Pid, Sid, 0, a, Int8, 1, false),
  send_update(Pid, Sid, 0, b, TopK, 1, false),
  close([0.5, 3.0], values(recv(a, ?FL_GLOBAL)), 0.02),
  ?assert(maps:get(bytes_up, recv_report()) < 16),
  nerlFedServer:stop(Pid).

%% two versions with every client: a and b aggregate (version 1), c leaves
two_clients_at_version_1(Collab) ->
  Pid = start(Collab),
  Sid = join(Pid, a), join(Pid, b), join(Pid, c),
  delta(Pid, Sid, 0, a, [1.0, 1.0], 1),
  delta(Pid, Sid, 0, b, [1.0, 1.0], 1),
  recv(a, ?FL_GLOBAL), recv(b, ?FL_GLOBAL), recv_report(),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, Sid, c, stream_end}),
  {Pid, Sid}.

%% a final update dropped as too stale still ends the client's participation:
%% with deadline_ms 0 nothing else would, and the other final update must be
%% flushed (complete) instead of waiting for it
stale_final_ends_participation() ->
  {Pid, Sid} = two_clients_at_version_1(collab(#{}, #{<<"max_staleness">> => 0})),
  delta(Pid, Sid, 1, a, [2.0, 2.0], 1, true),
  no_message(a),                                         % b still counts as training
  delta(Pid, Sid, 0, b, [9.0, 9.0], 1, true),            % one version old: dropped
  ?assertEqual(1, version(recv(b, ?FL_GLOBAL))),          % b gets the current model and leaves
  GA = recv(a, ?FL_GLOBAL),
  ?assertEqual(2, version(GA)),
  close([3.0, 3.0], values(GA)),                         % [1, 1] + [2, 2] / K', K' = 1 (a is the only active client); b's update never counted
  ?assertMatch(#{closed_by := complete, participants := [a]}, recv_report()),
  ?assertEqual(registering, state(Pid)),
  ?assertEqual([], maps:get(active, nerlFedServer:status(Pid))),
  receive done -> ok after ?TIMEOUT -> error(not_done) end,
  nerlFedServer:stop(Pid).

%% likewise for a final update rejected as malformed (a newer version than the server's)
rejected_final_ends_participation() ->
  {Pid, Sid} = two_clients_at_version_1(collab(#{})),
  delta(Pid, Sid, 1, a, [2.0, 2.0], 1, true),
  no_message(a),
  delta(Pid, Sid, 7, b, [9.0, 9.0], 1, true),
  ?assertEqual(1, version(recv(b, ?FL_GLOBAL))),
  ?assertEqual(2, version(recv(a, ?FL_GLOBAL))),
  ?assertMatch(#{closed_by := complete, participants := [a]}, recv_report()),
  ?assertEqual(registering, state(Pid)),
  receive done -> ok after ?TIMEOUT -> error(not_done) end,
  nerlFedServer:stop(Pid).

%% the last active client's final update is dropped (empty buffer): the phase can end
last_stale_final_ends_the_phase() ->
  {Pid, Sid} = two_clients_at_version_1(collab(#{}, #{<<"max_staleness">> => 0})),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, Sid, a, stream_end}),
  delta(Pid, Sid, 0, b, [9.0, 9.0], 1, true),
  ?assertEqual(1, version(recv(b, ?FL_GLOBAL))),
  receive done -> ok after ?TIMEOUT -> error(not_done) end,
  ?assertEqual(registering, state(Pid)),
  no_message(a),
  nerlFedServer:stop(Pid).

%%% ------------------------------------------------------------------
%%% Client protocol
%%% ------------------------------------------------------------------

client_env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> get(model) end,
    set => fun(W) -> put(model, W), ok end}.

sent() ->
  receive {to, _To, Msg} -> [Msg | sent()]
  after 0 -> []
  end.

model() -> nerlFedTensor:to_list(get(model)).

client_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang), flush() end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun client_sends_deltas_and_keeps_training/0]}.

client_sends_deltas_and_keeps_training() ->
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"fedC">>, <<"token">> => <<"tok">>,
                  <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>, <<"b">>]},
                  <<"round">> => #{<<"local_steps">> => 2, <<"mode">> => <<"buffered">>}}], #{}),
  Env = client_env(),
  put(model, t([0.0, 0.0])),
  C1 = nerlFedClient:join(nerlFedClient:new(a, Collab, ws, #{}), Env),
  [{?FL_JOIN, _, a, _}] = sent(),
  {C2, resume} = nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, ?SID, 0, {full, t([0.0, 0.0])},
                                           (nerlFedConfig:client_cfg(Collab))#{round => 0, version => 0}}, C1, Env),
  %% local_steps batches: a delta from the global model, no waiting
  put(model, t([1.0, 1.0])),
  {C3, continue} = nerlFedClient:on_batch(C2, #{n => 4}, Env),
  {C4, continue} = nerlFedClient:on_batch(C3, #{n => 4}, Env),
  [{?FL_UPDATE, ?SID, 0, 0, a, {delta, D1}, #{n := 8, final := false}}] = sent(),
  ?assertEqual([1.0, 1.0], nerlFedTensor:to_list(D1)),
  ?assertNot(nerlFedClient:is_waiting(C4)),
  %% the next update is a delta from the last one sent (still version 0)
  put(model, t([1.5, 1.0])),
  {C5, continue} = nerlFedClient:on_batch(C4, #{n => 4}, Env),
  {C6, continue} = nerlFedClient:on_batch(C5, #{n => 4}, Env),
  [{?FL_UPDATE, ?SID, 0, 0, a, {delta, D2}, _}] = sent(),
  ?assertEqual([0.5, 0.0], nerlFedTensor:to_list(D2)),
  %% one more batch, then a newer global model: w = global + (w_now - w_last_sent)
  put(model, t([2.0, 2.0])),
  {C7, continue} = nerlFedClient:on_batch(C6, #{n => 4}, Env),
  {C8, continue} = nerlFedClient:on_message({?FL_GLOBAL, ?SID, 0, 1, {full, t([10.0, 10.0])}}, C7, Env),
  ?assertEqual([10.5, 11.0], model()),
  ?assertMatch(#fl_client{version = 1, round = 1, steps = 1, samples = 4}, C8),
  ?assertEqual([10.0, 10.0], nerlFedTensor:to_list(C8#fl_client.base)),
  %% an old or repeated model changes nothing
  {C8, continue} = nerlFedClient:on_message({?FL_GLOBAL, ?SID, 0, 1, {full, t([0.0, 0.0])}}, C8, Env),
  ?assertEqual([10.5, 11.0], model()),
  %% the next update: a delta from the new global model with the kept samples
  put(model, t([11.0, 11.0])),
  {C9, continue} = nerlFedClient:on_batch(C8, #{n => 4}, Env),
  [{?FL_UPDATE, ?SID, 1, 1, a, {delta, D3}, #{n := 8, steps := 2}}] = sent(),
  ?assertEqual([1.0, 1.0], nerlFedTensor:to_list(D3)),
  %% the stream ends: the final update waits for the final model
  put(model, t([11.5, 11.0])),
  {C10, sync} = nerlFedClient:on_stream_end(C9, Env),
  [{?FL_UPDATE, ?SID, 1, 1, a, {delta, D4}, #{final := true}}] = sent(),
  ?assertEqual([0.5, 0.0], nerlFedTensor:to_list(D4)),
  ?assert(nerlFedClient:is_waiting(C10)),
  {C11, resume} = nerlFedClient:on_message({?FL_GLOBAL, ?SID, 1, 2, {full, t([20.0, 20.0])}}, C10, Env),
  ?assertEqual([20.0, 20.0], model()),
  ?assertNot(nerlFedClient:is_waiting(C11)).

%%% ------------------------------------------------------------------
%%% End to end: buffered vs synchronous FedAvg (in-memory network, models
%%% in nerlFedMockNif; client i minimizes 1/2 ||w - t_i||^2)
%%% ------------------------------------------------------------------

-define(LR, 0.3).

env_server() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    multicast => fun(Tos, Msg) -> [Me ! {to, T, Msg} || T <- Tos], ok end,
    report => fun(R) -> Me ! {report, R}, ok end}.

env_client(Name) ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> nerlFedMockNif:get_weights_nif(Name) end,
    set => fun(W) -> {B, T} = W, ok = nerlFedMockNif:set_weights_nif(Name, B, T) end}.

%% deliver every queued message until the network is idle (deterministic: a
%% status call returns after the server handled every message cast to it, and
%% what it sent meanwhile is already in this mailbox); returns {Clients, Reports}
pump(Srv, Clients, Reports) ->
  _ = nerlFedServer:status(Srv),
  case drain(Srv, Clients, Reports, false) of
    {Cs, Rs, true} -> pump(Srv, Cs, Rs);
    {Cs, Rs, false} -> {Cs, Rs}
  end.

drain(Srv, Clients, Reports, Moved) ->
  receive
    {to, ws, Msg} -> nerlFedServer:deliver(Srv, Msg), drain(Srv, Clients, Reports, true);
    {to, To, Msg} ->
      {C1, _Directive} = nerlFedClient:on_message(Msg, maps:get(To, Clients), env_client(To)),
      drain(Srv, maps:put(To, C1, Clients), Reports, true);
    {report, R} -> drain(Srv, Clients, [R | Reports], Moved)
  after 0 -> {Clients, Reports, Moved}
  end.

-define(TARGETS, #{c1 => [1.0, -2.0, 0.5], c2 => [3.0, 0.0, -1.0], c3 => [-1.0, 4.0, 2.0]}).
-define(SIZES, #{c1 => 10, c2 => 30, c3 => 60}).

%% Ticks: every client trains one batch per tick, except that c3 trains every
%% other tick (a slow client, so updates arrive at different times). Returns
%% {distance of the global model to the optimum per report, reports}.
e2e_run(RoundJson, Extra, Ticks) -> e2e_run(RoundJson, Extra, Ticks, true).
e2e_run(RoundJson, Extra, Ticks, Slow) ->
  Targets = ?TARGETS,
  Sizes = ?SIZES,
  [nerlFedMockNif:new_model(C, [0.0, 0.0, 0.0]) || C <- [c1, c2, c3, ws]],
  [Collab] = nerlFedConfig:parse_collaborations(
               [maps:merge(#{<<"name">> => <<"conv">>,
                             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"c1">>, <<"c2">>, <<"c3">>]},
                             <<"round">> => RoundJson,
                             <<"participation">> => #{<<"deadline_ms">> => 0}}, Extra)], #{}),
  {ok, Srv} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [c1, c2, c3],
                                         initial_global => nerlFedMockNif:get_weights_nif(ws), env => env_server()}),
  Joined = maps:from_list([{C, nerlFedClient:join(nerlFedClient:new(C, Collab, ws, #{}), env_client(C))} || C <- [c1, c2, c3]]),
  {Clients1, _} = pump(Srv, Joined, []),
  {_, Reports} =
    lists:foldl(fun(Tick, {Cs, Rs}) ->
                  Trained = maps:map(fun(Name, C) ->
                                       case (Slow andalso Name =:= c3 andalso Tick rem 2 =:= 1) orelse nerlFedClient:is_waiting(C) of
                                         true -> C;
                                         false ->
                                           nerlFedMockNif:train_quadratic(Name, maps:get(Name, Targets), ?LR),
                                           element(1, nerlFedClient:on_batch(C, #{n => maps:get(Name, Sizes), loss => 0.0},
                                                                             env_client(Name)))
                                       end
                                     end, Cs),
                  {Cs1, Rs1} = pump(Srv, Trained, Rs),
                  {Cs1, Rs1}
                end, {Clients1, []}, lists:seq(1, Ticks)),
  {_, Global} = nerlFedServer:get_global(Srv),
  nerlFedServer:stop(Srv),
  {nerlFedTensor:to_list(Global), lists:reverse(Reports)}.

optimum() ->
  Total = lists:sum(maps:values(?SIZES)),
  [lists:sum([maps:get(K, ?SIZES) * lists:nth(I, T) || {K, T} <- maps:to_list(?TARGETS)]) / Total || I <- lists:seq(1, 3)].

dist(A, B) -> math:sqrt(lists:sum([(X - Y) * (X - Y) || {X, Y} <- lists:zip(A, B)])).

e2e_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start(), flush(), logger:set_primary_config(level, none) end,
   fun(_) -> logger:set_primary_config(level, notice), nerlFedTensor:set_backend(auto) end,
   [{timeout, 120, fun buffered_converges_like_sync/0},
    {timeout, 120, fun buffered_with_compression_and_local_dp/0}]}.

%% c3 trains every other tick. Synchronous rounds wait for it; the buffer does
%% not (more model versions, stale updates). It converges near the optimum,
%% biased towards the clients that train more often (c3 trains half as many
%% samples and its updates are staler) - the price of not waiting
buffered_converges_like_sync() ->
  Start = dist([0.0, 0.0, 0.0], optimum()),
  {SyncGlobal, SyncReports} = e2e_run(#{<<"local_steps">> => 3}, #{}, 240),
  {BufGlobal, BufReports} = e2e_run(#{<<"local_steps">> => 3, <<"mode">> => <<"buffered">>, <<"buffer_size">> => 2}, #{}, 240),
  SyncDist = dist(SyncGlobal, optimum()),
  BufDist = dist(BufGlobal, optimum()),
  ?debugFmt("distance to the optimum: start ~.4f, sync ~.4f (~p rounds), buffered ~.4f (~p aggregations, mean staleness ~.3f)",
            [Start, SyncDist, length(SyncReports), BufDist, length(BufReports),
             lists:sum([maps:get(staleness_mean, R) || R <- BufReports]) / length(BufReports)]),
  ?assert(SyncDist < 0.05 * Start),
  ?assert(BufDist < 0.4 * Start),
  ?assert(length(BufReports) > length(SyncReports)),
  ?assert(lists:any(fun(R) -> maps:get(staleness_max, R) > 0 end, BufReports)),
  [?assertEqual(buffered, maps:get(mode, R)) || R <- BufReports],
  %% a buffer of every client at the same speed is synchronous FedAvg
  {AllK, _} = e2e_run(#{<<"local_steps">> => 3, <<"mode">> => <<"buffered">>, <<"buffer_size">> => 3}, #{}, 240, false),
  close(optimum(), AllK, 1.0e-3).

buffered_with_compression_and_local_dp() ->
  {Global, Reports} = e2e_run(#{<<"local_steps">> => 3, <<"mode">> => <<"buffered">>, <<"staleness_weighting">> => <<"hinge">>,
                                <<"staleness_alpha">> => 1, <<"staleness_hinge">> => 1},
                              #{<<"compression">> => #{<<"uplink">> => <<"int8_stochastic">>},
                                <<"privacy">> => #{<<"mode">> => <<"local">>, <<"clip_norm">> => 100.0, <<"noise_multiplier">> => 0.0}},
                              240),
  ?assert(dist(Global, optimum()) < 0.25 * dist([0.0, 0.0, 0.0], optimum())),
  ?assert(length(Reports) > 10).
