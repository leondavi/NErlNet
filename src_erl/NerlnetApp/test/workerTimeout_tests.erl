%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the per batch NIF timeout of workerGeneric
%%% (nerlnetSettings workerBatchTimeoutMs).
%%%
%%% This module is also the worker backend: it delegates to the mock backend
%%% (nerlFedMockBackend) but can hang a train / predict call (no result is
%%% cast back, like a stuck NIF). The test process plays the client statem.
%%% Checks: timeout -> nif_timeouts, pending end of stream handled, degraded
%%% mode drops batches (batches_dropped_degraded, backend not called), the late
%%% result (stale BatchID) -> late_nif_results and normal operation again, in
%%% train and predict; workerBatchTimeoutMs 0 disables the timeout.
%%% Also checks that worker processes never crash on unexpected input (no
%%% throw in OTP callbacks) and that w2wCom delivers event messages directly
%%% instead of storing them in its inbox.
%%% @end
%%%-------------------------------------------------------------------
-module(workerTimeout_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% backend interface (see nerlFedMockBackend)
-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3]).

-define(CTRL, worker_timeout_tests_ctrl). % backend control table (hang flag, call counter)
-define(SETTINGS_ETS, nerlnet_data).
-define(TIMEOUT_MS, 100).
-define(WAIT_MS, 1000).

%%% ------------------------------------------------------------------
%%% Backend
%%% ------------------------------------------------------------------

new_nerlworker_nif(ModelId, Type, Args, TrainParams) -> nerlFedMockBackend:new_nerlworker_nif(ModelId, Type, Args, TrainParams).
start_train_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_train_negotiator(ModelId, WorkerPid).
start_predict_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_predict_negotiator(ModelId, WorkerPid).
stop_train_negotiator() -> nerlFedMockBackend:stop_train_negotiator().
stop_predict_negotiator() -> nerlFedMockBackend:stop_predict_negotiator().
get_weights_nif(ModelId) -> nerlFedMockBackend:get_weights_nif(ModelId).
set_weights_nif(ModelId, Bin, Type) -> nerlFedMockBackend:set_weights_nif(ModelId, Bin, Type).

call_to_train(ModelId, Tensor, BatchID, SourceName) ->
  backend_call(fun() -> nerlFedMockBackend:call_to_train(ModelId, Tensor, BatchID, SourceName) end).
call_to_predict(ModelId, Tensor, BatchID, SourceName) ->
  backend_call(fun() -> nerlFedMockBackend:call_to_predict(ModelId, Tensor, BatchID, SourceName) end).

backend_call(Answer) ->
  ets:update_counter(?CTRL, calls, 1),
  case ets:lookup_element(?CTRL, hang, 2) of
    true -> ok;          % stuck backend: no result
    false -> Answer()
  end.

%%% ------------------------------------------------------------------
%%% Fixture: control table + stored settings, owned by a long lived process
%%% ------------------------------------------------------------------

setup(TimeoutMs) ->
  undefined = ets:whereis(?SETTINGS_ETS),
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{hang, false}, {calls, 0}]),
                  ets:new(?SETTINGS_ETS, [named_table, public, set]),
                  nerlSettings:store(#{workerBatchTimeoutMs => TimeoutMs}),
                  Parent ! ready,
                  receive stop -> ok end
                end),
  receive ready -> ok end,
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start(),
  Owner.

cleanup(Owner) ->
  Ref = monitor(process, Owner),
  Owner ! stop,
  receive {'DOWN', Ref, process, Owner, _} -> ok end,
  nerlFedTensor:set_backend(auto).

timeout_test_() ->
  {setup, fun() -> setup(?TIMEOUT_MS) end, fun cleanup/1,
   [{timeout, 30, fun train_timeout/0}, {timeout, 30, fun predict_timeout/0}]}.

disabled_test_() ->
  {setup, fun() -> setup(0) end, fun cleanup/1,
   [{timeout, 30, fun timeout_disabled/0}, {timeout, 30, fun unexpected_messages/0}]}.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

worker_args(ModelId) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, ?MODULE},
   "0", "none", "none", #{"init" => [0.0, 0.0], "target" => [1.0, 1.0]}}.

start_worker(Name, ModelId) ->
  Stats = stats:generate_workers_stats_ets(),
  Pid = workerGeneric:start_link({Name, worker_args(ModelId), fun workerNN:controller/2, none, self(), Stats, self()}),
  unlink(Pid),
  {Pid, Stats}.

stop_worker(Pid) -> gen_statem:stop(Pid).

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
hang(Flag) -> ets:insert(?CTRL, {hang, Flag}).
calls() -> ets:lookup_element(?CTRL, calls, 2).
stat(Stats, Key) -> ets:lookup_element(Stats, Key, 2).
state(Pid) -> element(1, sys:get_state(Pid)).

%% next client cast with the given tag (other casts are skipped)
client_cast(Tag) ->
  receive
    {'$gen_cast', Msg} when element(1, Msg) =:= Tag -> Msg;
    {'$gen_cast', _Other} -> client_cast(Tag)
  after ?WAIT_MS -> error({no_client_cast, Tag})
  end.

no_client_cast(Tag) ->
  receive
    {'$gen_cast', Msg} when element(1, Msg) =:= Tag -> error({unexpected_client_cast, Msg});
    {'$gen_cast', _Other} -> no_client_cast(Tag)
  after 50 -> ok
  end.

wait_state(Pid, Expected) -> wait_state(Pid, Expected, 50).
wait_state(Pid, Expected, 0) -> ?assertEqual(Expected, state(Pid));
wait_state(Pid, Expected, N) ->
  case state(Pid) of
    Expected -> ok;
    _ -> timer:sleep(10), wait_state(Pid, Expected, N - 1)
  end.

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

train_timeout() ->
  {W, Stats} = start_worker(wt1, wt_model1),
  ?assertEqual(0, stat(Stats, nif_timeouts)),            % robustness counters are reported from the start
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, {start_stream, s1}),
  %% a normal batch
  gen_statem:cast(W, batch(0)),
  {loss, wt1, s1, _, _, _, 0, _} = client_cast(loss),
  %% stuck backend: the batch times out, the end of stream received meanwhile is handled
  hang(true),
  gen_statem:cast(W, batch(1)),
  gen_statem:cast(W, {end_stream, s1}),
  ?assertEqual(wait, state(W)),
  {stream_ended, {wt1, s1}} = client_cast(stream_ended),
  wait_state(W, train),
  ?assertEqual(1, stat(Stats, nif_timeouts)),
  %% degraded: batches are dropped without calling the backend
  Calls = calls(),
  hang(false),
  gen_statem:cast(W, batch(2)),
  gen_statem:cast(W, batch(3)),
  ?assertEqual(train, state(W)),
  ?assertEqual(Calls, calls()),
  ?assertEqual(2, stat(Stats, batches_dropped_degraded)),
  no_client_cast(loss),
  %% the late result of batch 1 is counted, discarded and ends degraded mode
  gen_statem:cast(W, {loss, nerlFedTensor:from_list([0.5], float), 1.0, 1, s1}),
  ?assertEqual(train, state(W)),
  ?assertEqual(1, stat(Stats, late_nif_results)),
  no_client_cast(loss),
  gen_statem:cast(W, batch(4)),
  {loss, wt1, s1, _, _, _, 4, _} = client_cast(loss),
  ?assertEqual(Calls + 1, calls()),
  ?assertEqual(1, stat(Stats, nif_timeouts)),
  ?assertEqual(0, stat(Stats, bad_messages)),
  stop_worker(W).

predict_timeout() ->
  {W, Stats} = start_worker(wt2, wt_model2),
  gen_statem:cast(W, {predict}),
  hang(true),
  gen_statem:cast(W, batch(10)),
  ?assertEqual(wait, state(W)),
  timer:sleep(?TIMEOUT_MS),
  wait_state(W, predict),
  ?assertEqual(1, stat(Stats, nif_timeouts)),
  hang(false),
  gen_statem:cast(W, batch(11)),
  ?assertEqual(predict, state(W)),                       % (also waits for the cast)
  ?assertEqual(1, stat(Stats, batches_dropped_degraded)),
  %% a late prediction (also the backend error form) clears degraded mode
  gen_statem:cast(W, {predictRes, error, error, 0.0, 10, s1}),
  ?assertEqual(predict, state(W)),
  ?assertEqual(1, stat(Stats, late_nif_results)),
  no_client_cast(predictRes),
  gen_statem:cast(W, batch(12)),
  {predictRes, wt2, s1, _, _, _, 12, _} = client_cast(predictRes),
  ?assertEqual(predict, state(W)),
  %% a result nobody waits for (no timed out batch) is counted too, never crashes
  gen_statem:cast(W, {loss, nan, 0.0, 99, s9}),
  gen_statem:cast(W, {idle}),
  wait_state(W, idle),
  gen_statem:cast(W, {predictRes, error, error, 0.0, 98, s9}),
  ?assertEqual(idle, state(W)),
  ?assertEqual(3, stat(Stats, late_nif_results)),
  stop_worker(W).

timeout_disabled() ->
  {W, Stats} = start_worker(wt3, wt_model3),
  gen_statem:cast(W, {training}),
  hang(true),
  gen_statem:cast(W, batch(1)),
  timer:sleep(3 * ?TIMEOUT_MS),
  ?assertEqual(wait, state(W)),                          % 0 = no timeout: still waiting
  ?assertEqual(0, stat(Stats, nif_timeouts)),
  hang(false),
  gen_statem:cast(W, {loss, nerlFedTensor:from_list([0.5], float), 1.0, 1, s1}),
  {loss, wt3, s1, _, _, _, 1, _} = client_cast(loss),
  wait_state(W, train),
  ?assertEqual(0, stat(Stats, late_nif_results)),
  stop_worker(W).

%% unexpected casts / infos in every state are logged and counted, never crash
unexpected_messages() ->
  {W, Stats} = start_worker(wt4, wt_model4),
  Garbage = [{no_such_message}, {sample}, {set_weights}],
  [gen_statem:cast(W, G) || G <- Garbage],                % idle
  W ! {unexpected_info, 1},
  gen_statem:cast(W, {training}),
  [gen_statem:cast(W, G) || G <- Garbage],                % train
  gen_statem:cast(W, {idle}),
  gen_statem:cast(W, {predict}),
  [gen_statem:cast(W, G) || G <- [{no_such_message}, {set_weights}]], % predict
  ?assertEqual(predict, state(W)),
  ?assert(is_process_alive(W)),
  ?assert(stat(Stats, bad_messages) >= 4),
  stop_worker(W).

%% w2wCom: events go straight to the worker / fl handler (inbox untouched),
%% misrouted or unknown requests are answered with errors, never crash
w2w_inbox_and_errors_test() ->
  W2W = w2wCom:start_link({wt_w2w, self()}),
  unlink(W2W),
  gen_server:cast(W2W, {update_gen_worker_pid, self()}),
  Empty = fun() -> {ok, E} = gen_server:call(W2W, {is_inbox_empty}), E end,
  {ok, end_stream} = gen_server:call(W2W, {worker_to_worker_msg, w9, wt_w2w, {msg_with_event, end_stream, s1}}),
  receive {'$gen_cast', {end_stream, s1}} -> ok after ?WAIT_MS -> error(no_end_stream) end,
  {ok, fl} = gen_server:call(W2W, {worker_to_worker_msg, w9, wt_w2w, {msg_with_event, fl, {fl_join, "t", w9, #{}}}}),
  receive {'$gen_cast', {fl, {fl_join, "t", w9, #{}}}} -> ok after ?WAIT_MS -> error(no_fl) end,
  ?assert(Empty()),
  %% plain data messages are stored until read
  {ok, _} = gen_server:call(W2W, {worker_to_worker_msg, w9, wt_w2w, hello}),
  ?assertNot(Empty()),
  ?assertEqual([{w9, hello}], queue:to_list(w2wCom:get_all_messages(W2W))),
  ?assert(Empty()),
  %% errors are replies
  ?assertEqual({error, wrong_worker}, gen_server:call(W2W, {worker_to_worker_msg, w9, other_worker, hello})),
  ?assertEqual({error, unknown_call}, gen_server:call(W2W, {no_such_call})),
  {ok, bogus} = gen_server:call(W2W, {worker_to_worker_msg, w9, wt_w2w, {msg_with_event, bogus, x}}),
  gen_server:cast(W2W, {no_such_cast}),
  W2W ! no_such_info,
  ?assert(Empty()),
  ?assert(is_process_alive(W2W)),
  gen_server:stop(W2W).

%% the legacy inbox is bounded: nothing in the tree drains it, so plain data
%% messages would grow it forever; the oldest are dropped and counted
w2w_inbox_bounded_test() ->
  W2W = w2wCom:start_link({wt_w2w_bounded, self()}),
  unlink(W2W),
  Stats = ets:new(w2w_stats, [set, public]),
  w2wCom:set_stats_ets(W2W, Stats),
  Max = 1000,  % ?W2WCOM_INBOX_MAX_MESSAGES
  [{ok, _} = gen_server:call(W2W, {worker_to_worker_msg, w9, wt_w2w_bounded, I}) || I <- lists:seq(1, Max + 5)],
  Inbox = queue:to_list(w2wCom:get_all_messages(W2W)),
  ?assertEqual(Max, length(Inbox)),
  ?assertEqual({w9, 6}, hd(Inbox)),                 % the 5 oldest were dropped
  ?assertEqual({w9, Max + 5}, lists:last(Inbox)),
  ?assertEqual([{w2w_inbox_dropped, 5}], ets:lookup(Stats, w2w_inbox_dropped)),
  gen_server:stop(W2W),
  ets:delete(Stats).
