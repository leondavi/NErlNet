%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the round coordinator (nerlFedServer) driven with a
%%% mock transport: every message the server sends arrives in the test
%%% process mailbox as {to, Client, Msg}; reports as {report, Record}.
%%% Covers joins (initial broadcast), FedAvg rounds, duplicates, stale
%%% updates, client drop mid-round, deadline skip / partial aggregation,
%%% final sync, per phase reset, token checks and client sampling.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedServer_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(TIMEOUT, 1000).

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

collab(Overrides) ->
  Entry = maps:merge(#{<<"name">> => <<"fedT">>, <<"token">> => <<"tok">>,
                       <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>, <<"b">>, <<"c">>]},
                       <<"participation">> => #{<<"deadline_ms">> => 0}}, Overrides),
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    multicast => fun(Tos, Msg) -> [Me ! {to, T, Msg} || T <- Tos], ok end,
    report => fun(R) -> Me ! {report, R}, ok end,
    commit => fun(G) -> Me ! {commit, G}, ok end}.

start(Collab) -> start(Collab, [0.0, 0.0]).
start(Collab, Init) -> start(Collab, Init, #{}).
start(Collab, Init, Extra) ->
  nerlFedTensor:set_backend(erlang),
  {ok, Pid} = nerlFedServer:start_link(maps:merge(#{name => ws, collab => Collab, clients => [a, b, c],
                                                    initial_global => nerlFedTensor:from_list(Init, float), env => env()},
                                                  Extra)),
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
  recv(Client, ?FL_JOIN_ACK).

update(Pid, Sid, Round, Version, Client, Values, N) -> update(Pid, Sid, Round, Version, Client, Values, N, false).
update(Pid, Sid, Round, Version, Client, Values, N, Final) ->
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, Round, Version, Client, {full, t(Values)}, #{n => N, steps => 1, final => Final}}).

values({?FL_GLOBAL, _Sid, _R, _V, Payload}) -> nerlFedTensor:to_list(nerlFedPayload:unpack(Payload, undefined, float)).

state(Pid) -> maps:get(state, nerlFedServer:status(Pid)).

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

server_test_() ->
  {foreach, fun() -> flush() end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun join_broadcasts_initial_model/0, fun fedavg_round/0, fun duplicate_and_stale/0,
    fun client_drop_mid_round/0, fun deadline_skip/0, fun deadline_partial/0, fun final_sync/0,
    fun phase_reset/0, fun token_and_membership/0, fun sampling_round_start/0, fun delta_and_compression/0,
    fun removed_straggler_reopens_round/0, fun aggregator_parent_timeout/0,
    fun leave_before_join_ack/0, fun bad_updates_do_not_kill_the_coordinator/0,
    fun central_dp_fixed_denominator_streaming/0, fun central_dp_fixed_denominator_batch/0,
    fun aggregator_phase_end_then_start_while_awaiting_parent/0,
    fun aggregator_adopts_parent_model_mid_round/0]}.

join_broadcasts_initial_model() ->
  Pid = start(collab(#{}), [1.0, 2.0]),
  {?FL_JOIN_ACK, "tok", ws, Sid, 0, Payload, Cfg} = join(Pid, a),
  ?assert(is_integer(Sid)),
  ?assertEqual([1.0, 2.0], nerlFedTensor:to_list(nerlFedPayload:unpack(Payload, undefined, float))),
  ?assertMatch(#{round := 0, local_steps := 50, on_wait := buffer, final_sync := true}, Cfg),
  ?assertEqual(collecting, state(Pid)),
  nerlFedServer:stop(Pid).

fedavg_round() ->
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  update(Pid, Sid, 0, 0, a, [1.0, 1.0], 10),
  no_message(a),                                   % b still pending
  update(Pid, Sid, 0, 0, b, [3.0, 5.0], 30),
  GA = recv(a, ?FL_GLOBAL), GB = recv(b, ?FL_GLOBAL),
  ?assertEqual(GA, GB),
  {?FL_GLOBAL, Sid, 0, 1, _} = GA,
  ?assertEqual([2.5, 4.0], values(GA)),            % (10*1+30*3)/40, (10*1+30*5)/40
  receive {commit, C} -> ?assertEqual([2.5, 4.0], nerlFedTensor:to_list(C)) after ?TIMEOUT -> error(no_commit) end,
  R = recv_report(),
  ?assertMatch(#{round := 0, version := 1, participants := [a, b], stragglers := [], samples := 40, skipped := false}, R),
  ?assert(maps:get(bytes_up, R) > 0),
  ?assert(maps:get(bytes_down, R) > 0),
  ?assertMatch(#{a := _, b := _}, maps:get(update_norms, R)),
  ?assertMatch(#{state := collecting, round := 1, version := 1}, nerlFedServer:status(Pid)),
  nerlFedServer:stop(Pid).

duplicate_and_stale() ->
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  update(Pid, Sid, 0, 0, a, [1.0, 1.0], 1),
  update(Pid, Sid, 0, 0, a, [9.0, 9.0], 1),        % duplicate {Sid, 0, a}: ignored
  update(Pid, Sid, 0, 0, b, [3.0, 3.0], 1),
  ?assertEqual([2.0, 2.0], values(recv(a, ?FL_GLOBAL))),
  recv(b, ?FL_GLOBAL),
  %% stale update of round 0 while round 1 is open: sender gets the current model
  update(Pid, Sid, 0, 0, a, [7.0, 7.0], 1),
  Stale = recv(a, ?FL_GLOBAL),
  ?assertMatch({?FL_GLOBAL, Sid, 0, 1, _}, Stale),
  ?assertEqual([2.0, 2.0], values(Stale)),
  %% update of another session: also answered with the current model
  update(Pid, Sid + 1, 1, 1, b, [7.0, 7.0], 1),
  recv(b, ?FL_GLOBAL),
  ?assertEqual([], maps:get(reported, nerlFedServer:status(Pid))),
  nerlFedServer:stop(Pid).

client_drop_mid_round() ->
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b), join(Pid, c),
  update(Pid, Sid, 0, 0, a, [2.0, 2.0], 1),
  update(Pid, Sid, 0, 0, b, [4.0, 4.0], 1),
  no_message(a),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, Sid, c, crashed}),
  ?assertEqual([3.0, 3.0], values(recv(a, ?FL_GLOBAL))),
  recv(b, ?FL_GLOBAL),
  no_message(c),                                   % c left: not part of the broadcast
  ?assertEqual([a, b], maps:get(cohort, nerlFedServer:status(Pid))),
  nerlFedServer:stop(Pid).

deadline_skip() ->
  Pid = start(collab(#{<<"participation">> => #{<<"deadline_ms">> => 60, <<"min_clients">> => 2}})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  update(Pid, Sid, 0, 0, a, [5.0, 5.0], 1),
  %% only 1 of min 2 updates when the deadline fires: round skipped, same version re-sent
  GA = recv(a, ?FL_GLOBAL), GB = recv(b, ?FL_GLOBAL),
  ?assertMatch({?FL_GLOBAL, Sid, 0, 0, _}, GA),
  ?assertEqual([0.0, 0.0], values(GB)),
  R = recv_report(),
  ?assertMatch(#{skipped := true, round := 0, stragglers := [b]}, R),
  ?assertMatch(#{round := 1, version := 0}, nerlFedServer:status(Pid)),
  nerlFedServer:stop(Pid).

deadline_partial() ->
  Pid = start(collab(#{<<"participation">> => #{<<"deadline_ms">> => 60, <<"min_clients">> => 1}})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  update(Pid, Sid, 0, 0, a, [5.0, 5.0], 1),
  ?assertEqual([5.0, 5.0], values(recv(b, ?FL_GLOBAL))),   % the straggler is unblocked too
  ?assertMatch(#{skipped := false, participants := [a], stragglers := [b]}, recv_report()),
  %% the straggler's late update of round 0 is stale
  update(Pid, Sid, 0, 0, b, [1.0, 1.0], 1),
  ?assertMatch({?FL_GLOBAL, Sid, 0, 1, _}, recv(b, ?FL_GLOBAL)),
  nerlFedServer:stop(Pid).

final_sync() ->
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  update(Pid, Sid, 0, 0, a, [2.0, 2.0], 1, true),  % a ends its stream
  update(Pid, Sid, 0, 0, b, [4.0, 4.0], 1),
  ?assertEqual([3.0, 3.0], values(recv(a, ?FL_GLOBAL))),   % a gets the final model
  recv(b, ?FL_GLOBAL),
  ?assertMatch(#{cohort := [b], active := [b]}, nerlFedServer:status(Pid)),
  %% round 1 only waits for b
  update(Pid, Sid, 1, 1, b, [6.0, 6.0], 1, true),
  ?assertEqual([6.0, 6.0], values(recv(b, ?FL_GLOBAL))),
  no_message(a),
  ?assertEqual(registering, state(Pid)),
  nerlFedServer:stop(Pid).

phase_reset() ->
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  update(Pid, Sid, 0, 0, a, [2.0, 2.0], 1),
  %% phase ends while b never reported: the round closes with what it has
  nerlFedServer:phase_end(Pid),
  ?assertEqual([2.0, 2.0], values(recv(a, ?FL_GLOBAL))),
  recv(b, ?FL_GLOBAL),
  ?assertMatch(#{state := registering, active := [], cohort := [], reported := []}, nerlFedServer:status(Pid)),
  %% next phase: clients join again and rounds continue from the current model
  {?FL_JOIN_ACK, _, _, Sid, 1, P, Cfg} = join(Pid, b),
  ?assertEqual([2.0, 2.0], nerlFedTensor:to_list(nerlFedPayload:unpack(P, undefined, float))),
  ?assertEqual(1, maps:get(round, Cfg)),
  update(Pid, Sid, 1, 1, b, [8.0, 8.0], 1),
  ?assertEqual([8.0, 8.0], values(recv(b, ?FL_GLOBAL))),
  nerlFedServer:stop(Pid).

token_and_membership() ->
  Pid = start(collab(#{})),
  nerlFedServer:deliver(Pid, {?FL_JOIN, "bad", a, #{}}),
  no_message(a),
  nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", stranger, #{}}),
  no_message(stranger),
  ?assertEqual(registering, state(Pid)),
  nerlFedServer:stop(Pid).

sampling_round_start() ->
  Pid = start(collab(#{<<"participation">> => #{<<"fraction">> => 0.5, <<"deadline_ms">> => 0}})),
  {_, _, _, _Sid, _, _, Cfg} = join(Pid, a),
  ?assert(maps:get(sampling, Cfg)),
  %% the first round opened with a alone: a is selected
  ?assertMatch({?FL_ROUND_START, _, 0, 0, #{selected := true}}, recv(a, ?FL_ROUND_START)),
  join(Pid, b), join(Pid, c),
  ?assertEqual([a], maps:get(cohort, nerlFedServer:status(Pid))),   % late joiners wait for the next round
  nerlFedServer:stop(Pid).

delta_and_compression() ->
  Collab = collab(#{<<"compression">> => #{<<"downlink">> => <<"float16">>, <<"delta">> => true}}),
  Pid = start(Collab, [1.0, 1.0]),
  {_, _, _, Sid, _, {quant, float16, _}, _} = join(Pid, a),
  Base = t([1.0, 1.0]),
  P = nerlFedPayload:pack(t([3.0, 0.0]), Base, int8, true),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, a, P, #{n => 1}}),
  [X, Y] = values(recv(a, ?FL_GLOBAL)),
  ?assert(abs(X - 3.0) < 0.05 andalso abs(Y) < 0.05),
  %% a delta against an older base cannot be rebuilt: answered as stale
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 1, 0, a, nerlFedPayload:pack(t([5.0, 5.0]), Base, none, true), #{n => 1}}),
  ?assertMatch({?FL_GLOBAL, Sid, 0, 1, _}, recv(a, ?FL_GLOBAL)),
  nerlFedServer:stop(Pid).

%% Every client misses ?FL_MAX_MISSED_ROUNDS deadlines (e.g. local training
%% slower than the deadline): all of them are removed and the server goes back
%% to registering. A removed client that is still alive must be able to come
%% back with its next update - a round has to be opened for it, otherwise each
%% of its updates is answered as stale forever and nothing is ever aggregated.
removed_straggler_reopens_round() ->
  Pid = start(collab(#{<<"participation">> => #{<<"deadline_ms">> => 30, <<"min_clients">> => 1}})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  [recv(a, ?FL_GLOBAL) || _ <- lists:seq(1, ?FL_MAX_MISSED_ROUNDS)],   % skipped rounds re-send the model
  ?assertMatch(#{state := registering, active := []}, nerlFedServer:status(Pid)),
  Round = maps:get(round, nerlFedServer:status(Pid)),
  %% a's late update: answered with the current model, a is active again
  update(Pid, Sid, Round - 1, 0, a, [9.0, 9.0], 1),
  {?FL_GLOBAL, Sid, R0, 0, _} = recv(a, ?FL_GLOBAL),
  ?assertMatch(#{state := collecting, active := [a], round := Round}, nerlFedServer:status(Pid)),
  %% a continues from the round it was told (R0 + 1): the update is aggregated
  update(Pid, Sid, R0 + 1, 0, a, [4.0, 4.0], 1),
  G = recv(a, ?FL_GLOBAL),
  ?assertMatch({?FL_GLOBAL, Sid, Round, 1, _}, G),
  ?assertEqual([4.0, 4.0], values(G)),
  nerlFedServer:stop(Pid).

%% Hierarchical aggregator: the children aggregate was sent to the parent and
%% the parent fl_global is lost. The aggregator must not wait forever in
%% awaiting_parent (children updates are postponed there and its phase never
%% ends): after the parent's client sync timeout the round is skipped, the
%% children get the current model and the next round opens. A late fl_global
%% of the parent is still adopted.
aggregator_parent_timeout() ->
  nerlFedTensor:set_backend(erlang),
  {ok, Pid} = nerlFedServer:start_link(#{name => ag, collab => collab(#{}), clients => [a, b, c], parent => p,
                                         initial_global => t([0.0, 0.0]), env => env()}),
  nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, "tok", ag, #{role := aggregator}} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(Pid, {?FL_JOIN_ACK, "tok", p, 99, 0, {full, t([0.0, 0.0])}, #{round => 0, sync_timeout_ms => 100}}),
  {_, _, _, Sid, _, _, _} = recv(a, ?FL_JOIN_ACK),
  update(Pid, Sid, 0, 1, a, [2.0, 2.0], 1),
  {?FL_UPDATE, 99, 0, 0, ag, _, _} = recv(p, ?FL_UPDATE),
  ?assertEqual(awaiting_parent, state(Pid)),
  %% no answer from the parent: the child is not left waiting
  G = recv(a, ?FL_GLOBAL),
  ?assertMatch({?FL_GLOBAL, Sid, 0, 1, _}, G),
  ?assertMatch(#{round := 0, skipped := true}, last_report()),
  ?assertMatch(#{state := collecting, round := 1}, nerlFedServer:status(Pid)),
  %% the late parent model is adopted
  nerlFedServer:deliver(Pid, {?FL_GLOBAL, 99, 0, 1, {full, t([5.0, 5.0])}}),
  ?assertEqual({2, t([5.0, 5.0])}, nerlFedServer:get_global(Pid)),
  nerlFedServer:stop(Pid).

last_report() ->
  receive {report, R} -> last_report(R)
  after ?TIMEOUT -> error(no_report)
  end.
last_report(R) ->
  receive {report, R1} -> last_report(R1)
  after 0 -> R
  end.

%% A client that leaves before it got its fl_join_ack has no session id
%% (fl_leave with Sid undefined): the server must still drop it from the round.
leave_before_join_ack() ->
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  nerlFedServer:deliver(Pid, {?FL_LEAVE, undefined, b, stream_end}),
  update(Pid, Sid, 0, 0, a, [4.0, 4.0], 1),
  ?assertEqual([4.0, 4.0], values(recv(a, ?FL_GLOBAL))),
  ?assertMatch(#{active := [a]}, nerlFedServer:status(Pid)),
  nerlFedServer:stop(Pid).

%% A malformed update (other model size, unknown payload, non-numeric meta,
%% non-tuple message) is rejected: the sender gets the current model (stale)
%% and the round coordinator stays alive and keeps aggregating the valid updates.
bad_updates_do_not_kill_the_coordinator() ->
  process_flag(trap_exit, true),
  Pid = start(collab(#{})),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  BadUpdates = [{full, t([1.0, 2.0, 3.0])},                          % 3 values, model has 2
                {delta, t([1.0])},                                   % delta of another size
                {unknown_codec, <<1, 2, 3>>},                         % not a payload
                {quant, int8, {delta, {<<0:32>>, <<1, 2, 3>>, {1, 3, 1}, 8}}}],
  lists:foreach(fun(Payload) ->
                  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, a, Payload, #{n => 1}}),
                  {?FL_GLOBAL, Sid, _, 0, _} = recv(a, ?FL_GLOBAL)  % stale: current model re-sent
                end, BadUpdates),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, a, {full, t([1.0, 1.0])}, #{n => not_a_number}}),
  {?FL_GLOBAL, Sid, _, 0, _} = recv(a, ?FL_GLOBAL),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, a, {full, t([1.0, 1.0])}, not_a_map}),
  nerlFedServer:deliver(Pid, {fl, not_a_tuple}),
  gen_statem:cast(Pid, {fl, not_a_tuple}),
  ?assertMatch(#{state := collecting, round := 0, reported := []}, nerlFedServer:status(Pid)),
  %% the round still completes with valid updates
  update(Pid, Sid, 0, 0, a, [1.0, 1.0], 1),
  update(Pid, Sid, 0, 0, b, [3.0, 3.0], 1),
  ?assertEqual([2.0, 2.0], values(recv(a, ?FL_GLOBAL))),
  receive {'EXIT', Pid, Reason} -> error({coordinator_died, Reason}) after 0 -> ok end,
  nerlFedServer:stop(Pid),
  process_flag(trap_exit, false).

%% Central DP (DP-FedAvg): clipped deltas are averaged with a fixed
%% denominator, the round cohort size, also when the deadline closes the round
%% with fewer updates (the noise is calibrated for that denominator).
central_dp_fixed_denominator(Extra) ->
  Collab = collab(#{<<"participation">> => #{<<"deadline_ms">> => 60, <<"min_clients">> => 1},
                    <<"privacy">> => #{<<"mode">> => <<"central">>, <<"clip_norm">> => 1.0, <<"noise_multiplier">> => 0.0}}),
  Pid = start(Collab, [0.0, 0.0], Extra),
  {_, _, _, Sid, _, _, _} = join(Pid, a),
  join(Pid, b),
  join(Pid, c),
  update(Pid, Sid, 0, 0, a, [2.0, 0.0], 5),    % clipped to [1, 0]
  update(Pid, Sid, 0, 0, b, [0.0, 1.0], 50),   % norm 1: unchanged
  %% c never reports: the deadline closes the round with 2 of the 3 cohort updates
  G = values(recv(a, ?FL_GLOBAL)),
  [?assert(abs(X - Y) < 1.0e-6) || {X, Y} <- lists:zip(G, [1.0 / 3, 1.0 / 3])],
  nerlFedServer:stop(Pid).

central_dp_fixed_denominator_streaming() -> central_dp_fixed_denominator(#{streaming => true}).
central_dp_fixed_denominator_batch() -> central_dp_fixed_denominator(#{streaming => false}).

%% Aggregator: the training phase ends while it waits for the parent model and
%% the next training phase starts before that model arrives. The phase end
%% must still happen (leave the parent, reset the children), not be cancelled
%% by the phase start.
aggregator_phase_end_then_start_while_awaiting_parent() ->
  nerlFedTensor:set_backend(erlang),
  {ok, Pid} = nerlFedServer:start_link(#{name => ag, collab => collab(#{}), clients => [a, b, c], parent => p,
                                         initial_global => t([0.0, 0.0]), env => env()}),
  nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, "tok", ag, _} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(Pid, {?FL_JOIN_ACK, "tok", p, 99, 0, {full, t([0.0, 0.0])}, #{round => 0, sync_timeout_ms => 5000}}),
  {_, _, _, Sid, _, _, _} = recv(a, ?FL_JOIN_ACK),
  update(Pid, Sid, 0, 1, a, [2.0, 2.0], 1),
  {?FL_UPDATE, 99, 0, 0, ag, _, _} = recv(p, ?FL_UPDATE),
  ?assertEqual(awaiting_parent, state(Pid)),
  nerlFedServer:phase_end(Pid),
  nerlFedServer:phase_start(Pid),
  nerlFedServer:deliver(Pid, {?FL_GLOBAL, 99, 0, 1, {full, t([5.0, 5.0])}}),
  ?assertMatch({?FL_LEAVE, 99, ag, phase_end}, recv(p, ?FL_LEAVE)),
  ?assertMatch(#{state := registering, active := []}, nerlFedServer:status(Pid)),
  ?assertEqual({2, t([5.0, 5.0])}, nerlFedServer:get_global(Pid)),   % the parent model is still adopted
  nerlFedServer:stop(Pid).

%% Aggregator: the parent moves on (newer fl_global) while the children round
%% is open. The deltas already received refer to the model the round started
%% with; streaming and batch aggregation must both rebuild them on that base.
aggregator_adopts_parent_model_mid_round() ->
  Run = fun(Streaming) ->
          flush(),
          {ok, Pid} = nerlFedServer:start_link(#{name => ag, collab => collab(#{}), clients => [a, b, c], parent => p,
                                                 initial_global => t([0.0, 0.0]), env => env(), streaming => Streaming}),
          nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", a, #{}}),
          {?FL_JOIN, "tok", ag, _} = recv(p, ?FL_JOIN),
          nerlFedServer:deliver(Pid, {?FL_JOIN_ACK, "tok", p, 99, 0, {full, t([0.0, 0.0])}, #{round => 0, sync_timeout_ms => 5000}}),
          {_, _, _, Sid, V, _, _} = recv(a, ?FL_JOIN_ACK),
          {_, _, _, Sid, V, _, _} = join(Pid, b),
          nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, V, a, {delta, t([1.0, 1.0])}, #{n => 1}}),
          nerlFedServer:deliver(Pid, {?FL_GLOBAL, 99, 0, 1, {full, t([5.0, 5.0])}}),   % parent moved on
          update(Pid, Sid, 0, V, b, [3.0, 3.0], 1),                                     % full model: accepted
          {?FL_UPDATE, 99, _, _, ag, Payload, _} = recv(p, ?FL_UPDATE),
          nerlFedServer:stop(Pid),
          nerlFedTensor:to_list(nerlFedPayload:unpack(Payload, t([5.0, 5.0]), float))
        end,
  ?assertEqual([2.0, 2.0], Run(false)),     % mean of 0 + [1, 1] and [3, 3]
  ?assertEqual([2.0, 2.0], Run(true)).
