%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the per batch NIF time statistics of workerGeneric:
%%% acc_time_training / acc_time_prediction (sum of the NIF times of the
%%% batches, microseconds) and average_time_training / average_time_prediction
%%% (that sum over the batches received in the phase). A diverged (nan loss)
%%% batch and a failed prediction took NIF time too and are counted.
%%%
%%% This module is the worker backend: it answers every train / predict call
%%% with the NIF time stored in the control table. The test process plays the
%%% client statem.
%%% @end
%%%-------------------------------------------------------------------
-module(workerBatchTimeStats_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% backend interface (see nerlFedMockBackend)
-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3]).

-define(CTRL, worker_batch_time_stats_tests_ctrl). % backend control table: {time, Us}, {fail, Bool}
-define(SETTINGS_ETS, nerlnet_data).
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

call_to_train(_ModelId, _Tensor, BatchID, SourceName) ->
  Loss = case ets:lookup_element(?CTRL, fail, 2) of
           true -> nan;
           false -> nerlFedTensor:from_list([0.5], float)
         end,
  gen_statem:cast(self(), {loss, Loss, ets:lookup_element(?CTRL, time, 2), BatchID, SourceName}),
  ok.

call_to_predict(ModelId, _Tensor, BatchID, SourceName) ->
  Time = ets:lookup_element(?CTRL, time, 2),
  case ets:lookup_element(?CTRL, fail, 2) of
    true -> gen_statem:cast(self(), {predictRes, error, error, Time, BatchID, SourceName});
    false ->
      {Bin, Type} = nerlFedMockNif:get_weights_nif(ModelId),
      gen_statem:cast(self(), {predictRes, Bin, Type, Time, BatchID, SourceName})
  end,
  ok.

%%% ------------------------------------------------------------------
%%% Fixture
%%% ------------------------------------------------------------------

setup() ->
  undefined = ets:whereis(?SETTINGS_ETS),
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{time, 0}, {fail, false}]),
                  ets:new(?SETTINGS_ETS, [named_table, public, set]),
                  nerlSettings:store(#{workerBatchTimeoutMs => 0}),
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

batch_time_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   [{timeout, 30, fun train_times/0}, {timeout, 30, fun predict_times/0}]}.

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
stat(Stats, Key) -> ets:lookup_element(Stats, Key, 2).
nif_time(Us, Fail) -> ets:insert(?CTRL, [{time, Us}, {fail, Fail}]).

client_cast(Tag) ->
  receive
    {'$gen_cast', Msg} when element(1, Msg) =:= Tag -> Msg;
    {'$gen_cast', _Other} -> client_cast(Tag)
  after ?WAIT_MS -> error({no_client_cast, Tag})
  end.

%% the worker handled every cast sent so far and the results the backend cast back meanwhile
sync(Pid) -> _ = sys:get_state(Pid), _ = sys:get_state(Pid), ok.

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

train_times() ->
  {W, Stats} = start_worker(wbt1, wbt_model1),
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, {start_stream, s1}),
  nif_time(1000.0, false),
  gen_statem:cast(W, batch(0)),
  {loss, wbt1, s1, _, 1000.0, _, 0, _} = client_cast(loss),
  nif_time(3000.0, false),
  gen_statem:cast(W, batch(1)),
  {loss, wbt1, s1, _, 3000.0, _, 1, _} = client_cast(loss),
  nif_time(2000.0, true), % diverged batch: nan loss, the NIF still ran
  gen_statem:cast(W, batch(2)),
  {loss, wbt1, s1, nan, 2000.0, _, 2, _} = client_cast(loss),
  sync(W),
  ?assertEqual(3, stat(Stats, batches_received_train)),
  ?assertEqual(6000, stat(Stats, acc_time_training)),
  ?assertEqual(2000.0, stat(Stats, average_time_training)),
  ?assertEqual(0, stat(Stats, acc_time_prediction)),
  ?assertEqual(0, stat(Stats, average_time_prediction)),
  gen_statem:stop(W).

predict_times() ->
  {W, Stats} = start_worker(wbt2, wbt_model2),
  gen_statem:cast(W, {predict}),
  nif_time(500.0, false),
  gen_statem:cast(W, batch(10)),
  {predictRes, wbt2, s1, _, 500.0, _, 10, _} = client_cast(predictRes),
  nif_time(1500.0, true), % failed prediction: dropped, the NIF time is counted
  gen_statem:cast(W, batch(11)),
  sync(W),
  ?assertEqual(2, stat(Stats, batches_received_predict)),
  ?assertEqual(2000, stat(Stats, acc_time_prediction)),
  ?assertEqual(1000.0, stat(Stats, average_time_prediction)),
  ?assertEqual(0, stat(Stats, acc_time_training)),
  gen_statem:stop(W).
