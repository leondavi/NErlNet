%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of WP6 stage D: flow control credits (K12) of the source
%%% sending policies, batchMulti casting over the frame wire, and the K7
%%% dispatch of the new actions (credit, batchMulti, lossFunctionBatch).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFlowControl_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([dispatch/3]).

-define(T, nerlTransport_tests).

%%% ------------------------------------------------------------------
%%% Credits
%%% ------------------------------------------------------------------
transmitter_ets(Mode, WaitMs, Credits) ->
  Tx = ets:new(tx, [set, public]),
  CreditsEts = ets:new(credits, [set, public]),
  StatsEts = stats:generate_stats_ets(),
  [ets:insert(CreditsEts, {C, N}) || {C, N} <- Credits],
  ets:insert(Tx, {flow_control, Mode, #{enabled => Mode =/= off, initialCredits => 1, creditBatch => 1,
                                        creditWaitMs => WaitMs}, CreditsEts, StatsEts}),
  {Tx, CreditsEts, StatsEts}.

stat(StatsEts, Key) ->
  case ets:lookup(StatsEts, Key) of
    [{_, V}] -> V;
    [] -> 0
  end.

credits_off_test() ->
  {Tx, _, _} = transmitter_ets(off, 0, []),
  ?assert(sourceSendingPolicies:take_credit(Tx, c1)).

credits_wait_test() ->
  %% the credit below arrives after 20 ms of a WaitMs wait: scale the wait
  %% so a loaded machine still delivers it before the deadline
  WaitMs = round(60 * slack()),
  {Tx, CreditsEts, StatsEts} = transmitter_ets(wait, WaitMs, [{c1, 2}]),
  ?assert(sourceSendingPolicies:take_credit(Tx, c1)),
  ?assert(sourceSendingPolicies:take_credit(Tx, c1)),
  ?assertEqual([{c1, 0}], ets:lookup(CreditsEts, c1)),
  %% no credit: the CSV source waits, then sends anyway (credit_timeouts)
  T0 = erlang:monotonic_time(millisecond),
  ?assert(sourceSendingPolicies:take_credit(Tx, c1)),
  ?assert(erlang:monotonic_time(millisecond) - T0 >= WaitMs - 5),
  ?assertEqual(1, stat(StatsEts, credit_timeouts)),
  ?assertEqual([{c1, 0}], ets:lookup(CreditsEts, c1)),
  %% a credit arriving while waiting releases the batch at once
  spawn(fun() -> timer:sleep(20), ets:update_counter(CreditsEts, c1, 3) end),
  T1 = erlang:monotonic_time(millisecond),
  ?assert(sourceSendingPolicies:take_credit(Tx, c1)),
  ?assert(erlang:monotonic_time(millisecond) - T1 < 20 + 35 * slack()),
  ?assertEqual(1, stat(StatsEts, credit_timeouts)),
  ?assertEqual([{c1, 2}], ets:lookup(CreditsEts, c1)).

credits_drop_test() ->
  {Tx, CreditsEts, StatsEts} = transmitter_ets(drop, 1000, [{c1, 1}]),
  ?assert(sourceSendingPolicies:take_credit(Tx, c1)),
  ?assertNot(sourceSendingPolicies:take_credit(Tx, c1)),
  ?assertNot(sourceSendingPolicies:take_credit(Tx, c2)), % unknown client: no credit
  ?assertEqual(2, stat(StatsEts, batches_dropped_no_credit)),
  ?assertEqual([{c1, 0}], ets:lookup(CreditsEts, c1)).

%%% ------------------------------------------------------------------
%%% K7 dispatch of the new actions
%%% ------------------------------------------------------------------
dispatch_new_actions_test() ->
  Self = self(),
  flush_mailbox(), % messages left by earlier test modules in this process
  ok = clientStateHandler:dispatch(batchMulti, <<"b">>, [Self]),
  ?assertEqual({'$gen_cast', {sample_multi, <<"b">>}}, receive M1 -> M1 after 100 -> none end),
  ok = castingHandler:dispatch(credit, <<"c">>, [Self]),
  ?assertEqual({'$gen_cast', {credit, <<"c">>}}, receive M2 -> M2 after 100 -> none end),
  ok = actionHandler:dispatch(lossFunctionBatch, <<"l">>, [lossFunctionBatch, Self]),
  ?assertEqual({'$gen_cast', {lossFunctionBatch, <<"l">>}}, receive M3 -> M3 after 100 -> none end).

%%% ------------------------------------------------------------------
%%% batchMulti: one message per batch for all workers of a casting source
%%% ------------------------------------------------------------------
batch_multi_test_() ->
  {setup, fun ?T:setup/0, fun ?T:cleanup/1,
   fun(_) -> [{timeout, 30, fun batch_multi/0}] end}.

batch_multi() ->
  ?T:configure(#{<<"wire">> => <<"frame">>}),
  ?T:flush(),
  %% a frame endpoint standing for the router: every frame is handed to this test
  Listener = {?MODULE, rtr},
  {ok, _} = cowboy:start_clear(Listener, [{port, 0}],
                               #{env => #{dispatch => cowboy_router:compile(
                                   [{'_', [{"/nerlFrame", nerlFrameHandler,
                                            #{entity => undefined, actions => #{}, default => {?MODULE, self()}}}]}])}}),
  Port = ranch:get_port(Listener),
  {Tx, CreditsEts, _StatsEts} = transmitter_ets(drop, 0, [{c1, 5}, {c2, 0}]),
  ets:insert(Tx, [{my_router, {"127.0.0.1", Port}}, {my_name, s1}, {batch_multi, true}, {batches_skipped, 0}]),
  Pairs = [{c1, "w1"}, {c1, "w2"}, {c2, "w3"}],
  Batch = {<<1, 2, 3, 4>>, float},
  ok = sourceSendingPolicies:prepare_and_send(Tx, 1, Batch, 7, Pairs),
  receive
    {multi, <<"batchMulti">>, Payload} ->
      %% c2 has no credit (stream source drops its pair)
      ?assertEqual({s1, [{c1, "w1"}, {c1, "w2"}], 7, Batch}, binary_to_term(Payload))
  after 5000 -> error(no_batch_multi)
  end,
  receive {multi, _, _} -> error(more_than_one_message) after 300 -> ok end,
  ?assertEqual(1, ets:lookup_element(Tx, batches_skipped, 2)),
  ?assertEqual([{c1, 3}], ets:lookup(CreditsEts, c1)),
  cowboy:stop_listener(Listener).

%% default dispatch of the test endpoint
dispatch(Action, Payload, Pid) ->
  Pid ! {multi, Action, Payload},
  ok.

%% Timing margin multiplier for loaded or shared machines (CI sets
%% NERLNET_TIMING_TOLERANCE=2); strict floors are never relaxed.
slack() ->
  case catch list_to_float(os:getenv("NERLNET_TIMING_TOLERANCE", "1.0")) of
    F when is_float(F), F >= 1.0 -> F;
    _ -> case catch list_to_integer(os:getenv("NERLNET_TIMING_TOLERANCE", "1")) of
           I when is_integer(I), I >= 1 -> float(I);
           _ -> 1.0
         end
  end.

flush_mailbox() ->
  receive _ -> flush_mailbox() after 0 -> ok end.
