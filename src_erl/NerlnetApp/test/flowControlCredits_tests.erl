%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the flow control credit loop between a client and its
%%% workers (nerlnetSettings flowControl):
%%% - the client counts a batch for the credits of its source when the worker
%%%   is done with it (loss, prediction, batch_done), never on reception;
%%% - a worker drops a batch it cannot keep and tells its client (batch_done);
%%% - with flow control enabled a worker without a controller policy buffers up
%%%   to initialCredits batches that arrive during a backend call, in train and
%%%   in predict, and processes them in order afterwards.
%%%
%%% This module is the worker backend: it delegates to nerlFedMockBackend but
%%% can hold a train / predict call (no result is cast back until the test
%%% sends it), like a NIF that is still running. The test process plays the
%%% client statem.
%%% @end
%%%-------------------------------------------------------------------
-module(flowControlCredits_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% backend interface (see nerlFedMockBackend)
-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3]).

-define(CTRL, flow_control_credits_tests_ctrl).
-define(SETTINGS_ETS, nerlnet_data).
-define(WAIT_MS, 1000).
-define(CREDITS, 3).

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
  backend_call(BatchID, fun() -> nerlFedMockBackend:call_to_train(ModelId, Tensor, BatchID, SourceName) end).
call_to_predict(ModelId, Tensor, BatchID, SourceName) ->
  backend_call(BatchID, fun() -> nerlFedMockBackend:call_to_predict(ModelId, Tensor, BatchID, SourceName) end).

%% every call is recorded; a held backend answers nothing (the test sends the result)
backend_call(BatchID, Answer) ->
  ets:insert(?CTRL, {calls, ets:lookup_element(?CTRL, calls, 2) ++ [BatchID]}),
  case ets:lookup_element(?CTRL, hold, 2) of
    true -> ok;
    false -> Answer()
  end.

%%% ------------------------------------------------------------------
%%% Fixture: control table + stored settings, owned by a long lived process
%%% ------------------------------------------------------------------

setup(FlowControl) ->
  undefined = ets:whereis(?SETTINGS_ETS),
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{hold, false}, {calls, []}]),
                  ets:new(?SETTINGS_ETS, [named_table, public, set]),
                  nerlSettings:store(#{workerBatchTimeoutMs => 0, flowControl => FlowControl}),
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

flow_control(Enabled) ->
  #{enabled => Enabled, initialCredits => ?CREDITS, creditBatch => 4, creditWaitMs => 5000}.

worker_enabled_test_() ->
  {setup, fun() -> setup(flow_control(true)) end, fun cleanup/1,
   [{timeout, 30, fun train_buffers_up_to_credits/0}, {timeout, 30, fun predict_buffers_up_to_credits/0}]}.

worker_disabled_test_() ->
  {setup, fun() -> setup(flow_control(false)) end, fun cleanup/1,
   [{timeout, 30, fun disabled_drops_and_reports/0}]}.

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

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
hold(Flag) -> ets:insert(?CTRL, {hold, Flag}).
calls() -> ets:lookup_element(?CTRL, calls, 2).
stat(Stats, Key) -> ets:lookup_element(Stats, Key, 2).
state(Pid) -> element(1, sys:get_state(Pid)).

%% client casts with the given tag, in order, until none arrives for 100 ms
client_casts(Tag) ->
  receive
    {'$gen_cast', Msg} when element(1, Msg) =:= Tag -> [Msg | client_casts(Tag)];
    {'$gen_cast', _Other} -> client_casts(Tag)
  after 100 -> []
  end.

flush() -> receive {'$gen_cast', _} -> flush() after 0 -> ok end.

wait_state(Pid, Expected) -> wait_state(Pid, Expected, 100).
wait_state(Pid, Expected, 0) -> ?assertEqual(Expected, state(Pid));
wait_state(Pid, Expected, N) ->
  case state(Pid) of
    Expected -> ok;
    _ -> timer:sleep(10), wait_state(Pid, Expected, N - 1)
  end.

loss(BatchID) -> {loss, nerlFedTensor:from_list([0.5], float), 1.0, BatchID, s1}.

%%% ------------------------------------------------------------------
%%% Worker tests
%%% ------------------------------------------------------------------

%% one batch in the backend, ?CREDITS buffered, the next one dropped (batch_done)
train_buffers_up_to_credits() ->
  {W, Stats} = start_worker(fc1, fc_model1),
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, {start_stream, s1}),
  flush(),
  hold(true),
  [gen_statem:cast(W, batch(I)) || I <- lists:seq(0, ?CREDITS + 1)],
  ?assertEqual(wait, state(W)),
  ?assertEqual([{batch_done, s1}], client_casts(batch_done)),        % batch ?CREDITS + 1
  ?assertEqual(?CREDITS, stat(Stats, batches_buffered)),
  ?assertEqual(1, stat(Stats, batches_dropped_train)),
  %% the backend finishes batch 0: the buffered batches are trained in order
  hold(false),
  gen_statem:cast(W, loss(0)),
  Losses = [BatchID || {loss, fc1, s1, _, _, _, BatchID, _} <- client_casts(loss)],
  ?assertEqual(lists:seq(0, ?CREDITS), Losses),
  ?assertEqual(lists:seq(0, ?CREDITS), calls()),
  wait_state(W, train),
  gen_statem:stop(W).

%% prediction batches arriving during a backend call are buffered too
predict_buffers_up_to_credits() ->
  ets:insert(?CTRL, {calls, []}),
  {W, Stats} = start_worker(fc2, fc_model2),
  gen_statem:cast(W, {predict}),
  flush(),
  hold(true),
  [gen_statem:cast(W, batch(I)) || I <- lists:seq(10, 10 + ?CREDITS)],
  ?assertEqual(wait, state(W)),
  ?assertEqual([], client_casts(batch_done)),
  hold(false),
  {Bin, Type} = nerlFedMockNif:get_weights_nif(fc_model2),
  gen_statem:cast(W, {predictRes, Bin, Type, 1.0, 10, s1}),
  Preds = [BatchID || {predictRes, fc2, s1, _, _, _, BatchID, _} <- client_casts(predictRes)],
  ?assertEqual(lists:seq(10, 10 + ?CREDITS), Preds),
  ?assertEqual(0, stat(Stats, batches_dropped_predict)),
  wait_state(W, predict),
  %% a failed prediction is reported to the client as done (its credit comes back)
  hold(true),
  gen_statem:cast(W, batch(20)),
  gen_statem:cast(W, {predictRes, error, error, 0.0, 20, s1}),
  ?assertEqual([{batch_done, s1}], client_casts(batch_done)),
  ?assertEqual(1, stat(Stats, batches_dropped_predict)),
  hold(false),
  gen_statem:stop(W).

%% without flow control (default on_wait block) a batch during a backend call is
%% dropped and reported, in train and in predict
disabled_drops_and_reports() ->
  {W, Stats} = start_worker(fc3, fc_model3),
  gen_statem:cast(W, {training}),
  flush(),
  hold(true),
  gen_statem:cast(W, batch(0)),
  gen_statem:cast(W, batch(1)),
  ?assertEqual([{batch_done, s1}], client_casts(batch_done)),
  ?assertEqual(0, stat(Stats, batches_buffered)),
  ?assertEqual(1, stat(Stats, batches_dropped_train)),
  hold(false),
  gen_statem:cast(W, loss(0)),
  ?assertMatch([{loss, fc3, s1, _, _, _, 0, _}], client_casts(loss)),
  wait_state(W, train),
  %% an empty batch is done at once
  gen_statem:cast(W, {sample, s1, 2, {<<>>, float}}),
  ?assertEqual([{batch_done, s1}], client_casts(batch_done)),
  gen_statem:stop(W).

%%% ------------------------------------------------------------------
%%% Client: batches count for the credits when the worker is done
%%% ------------------------------------------------------------------

client_state(Ets) -> {client_statem_state, c1, Ets, undefined, []}.

client_setup() ->
  put(client_stats_ets, stats:generate_stats_ets()),
  put(performance_stats_ets, stats:generate_performance_stats_ets()),
  %% a large creditBatch: the test reads the count, no credit message is sent
  put(flow_control, #{enabled => true, creditBatch => 1000}),
  erase({consumed, s1}),
  Workers = ets:new(workers_ets, [set]),
  ets:insert(Workers, {w1, {self(), args}}),
  Ets = ets:new(client_data, [set, public]),
  ets:insert(Ets, [{workers_ets, Workers}, {active_workers_streams, []}, {myName, c1}]),
  put(workers_ets, Workers),
  put(client_data, Ets),
  Ets.

consumed() -> get({consumed, s1}).

client_counts_when_done_test() ->
  Ets = client_setup(),
  %% reception: delivered to the worker, not counted
  clientStatem:training(cast, {sample, term_to_binary({s1, c1, w1, 7, <<1>>})}, client_state(Ets)),
  clientStatem:training(cast, {sample_multi, term_to_binary({s1, [{c1, w1}], 8, <<1>>})}, client_state(Ets)),
  ?assertEqual(undefined, consumed()),
  %% the worker trained a batch
  clientStatem:training(cast, {loss, w1, s1, nerlFedTensor:from_list([0.5], float), 1.0, none, 7, 0}, client_state(Ets)),
  ?assertEqual(1, consumed()),
  %% the worker dropped a batch (any state)
  ?assertMatch({keep_state, _}, clientStatem:training(cast, {batch_done, s1}, client_state(Ets))),
  ?assertMatch({keep_state, _}, clientStatem:predict(cast, {batch_done, s1}, client_state(Ets))),
  ?assertEqual(3, consumed()),
  ?assertEqual(0, stats:get_bad_messages(get(client_stats_ets))),
  erase(loss_buffer),
  case erase(loss_flush_timer) of undefined -> ok; T -> erlang:cancel_timer(T) end,
  receive {'$gen_cast', _} -> ok after 0 -> ok end.

client_flow_control_off_test() ->
  Ets = client_setup(),
  put(flow_control, #{enabled => false}),
  clientStatem:training(cast, {batch_done, s1}, client_state(Ets)),
  ?assertEqual(undefined, consumed()).
