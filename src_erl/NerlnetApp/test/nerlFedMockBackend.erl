%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Test double of a worker backend NIF module (same interface as
%%% nerlTorchNIF / nerlOnnxNIF) for workerGeneric integration tests:
%%% training a batch is one gradient step of 1/2 ||w - target||^2 (the
%%% target comes from the train param "target"); results are cast back to
%%% the worker exactly like the real negotiators do.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedMockBackend).
-author("David Leon").

-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3, train_accuracy_nif/1]).

-define(LR, 0.5).

new_nerlworker_nif(ModelId, _DistributedSystemType, _DistributedSystemArgs, TrainParams) ->
  nerlFedMockNif:start(),
  Init = maps:get("init", TrainParams, [0.0, 0.0]),
  nerlFedMockNif:new_model(ModelId, Init),
  put({mock_target, ModelId}, maps:get("target", TrainParams, [0.0, 0.0])),
  put({mock_accuracy, ModelId}, maps:get("accuracy", TrainParams, undefined)),
  ok.

start_train_negotiator(_ModelId, _WorkerPid) -> ok.
start_predict_negotiator(_ModelId, _WorkerPid) -> ok.
stop_train_negotiator() -> ok.
stop_predict_negotiator() -> ok.

%% runs in the worker process: answer with a loss cast, like the train negotiator
call_to_train(ModelId, {_Bin, _Type}, BatchID, SourceName) ->
  Target = get({mock_target, ModelId}),
  nerlFedMockNif:train_quadratic(ModelId, Target, ?LR),
  Loss = nerlFedTensor:from_list([0.5], float),
  gen_statem:cast(self(), {loss, Loss, 1.0, BatchID, SourceName}),
  ok.

call_to_predict(ModelId, {_Bin, _Type}, BatchID, SourceName) ->
  {Bin, Type} = nerlFedMockNif:get_weights_nif(ModelId),
  gen_statem:cast(self(), {predictRes, Bin, Type, 1.0, BatchID, SourceName}),
  ok.

get_weights_nif(ModelId) -> nerlFedMockNif:get_weights_nif(ModelId).
set_weights_nif(ModelId, Bin, Type) -> nerlFedMockNif:set_weights_nif(ModelId, Bin, Type).

%% accuracy of the last trained batch: the train param "accuracy" (undefined without it,
%% like a regression model); every call is counted in the mock table ({accuracy_calls, ModelId})
train_accuracy_nif(ModelId) ->
  nerlFedMockNif:count(accuracy_calls, ModelId),
  get({mock_accuracy, ModelId}).
