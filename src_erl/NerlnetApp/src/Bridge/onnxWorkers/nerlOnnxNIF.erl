%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlOnnxNIF - Erlang side of the ONNX Runtime workers bridge (libnerlnet_onnx.so).
%%%
%%% Implements the worker NIF API of every Nerlnet worker backend (same contract
%%% as nerlTorchNIF), so workerGeneric and the federated workers use ONNX workers
%%% through nif_call/2 unchanged. Model heavy NIFs run on dirty CPU schedulers and
%%% return their results directly; the train / predict negotiators turn those
%%% results into the worker's {loss, ...} / {predictRes, ...} casts. Errors never
%%% crash the VM: NIFs return {error, Reason} (and badarg for malformed terms).
%%%
%%% Inference-only workers (ONNX Runtime builds without the Training API, or no
%%% onnx_training_artifacts) answer train_nif/3 with
%%%   {error, ?ONNX_INFERENCE_ONLY_MSG}
%%% which the train negotiator reports as a nan loss.
%%%
%%% NerlTensor helpers (encode / decode / conversion / sum / scale) delegate to
%%% the backend independent nerlTensorNIF. See src_cpp/onnxBridge/README.md.
%%%-------------------------------------------------------------------
-module(nerlOnnxNIF).
-author("David Leon").

-include_lib("kernel/include/logger.hrl").
-include("onnxDefs.hrl").

-export([init/0, nif_preload/0, get_active_models_ids_list/0]).
-export([train_nif/3, predict_nif/3, update_nerlworker_train_params_nif/6, call_to_train/4, call_to_predict/4]).
-export([get_weights_nif/1, set_weights_nif/3, train_accuracy_nif/1, get_param_count_nif/1, call_to_get_weights/1, call_to_set_weights/2]).
-export([save_model_nif/2, get_model_info_nif/1, get_onnx_info_nif/0, inspect_model_nif/1, printTensor/2]).
-export([is_inference_only_error/1]).

-on_load(init/0).

% nerlworker nif methods
-export([new_nerlworker_nif/4, remove_nerlworker_nif/1, test_nerlworker_nif/4, get_distributed_system_train_labels_count_nif/1]).

% negotiators for train and predict
-export([start_train_negotiator/2, stop_train_negotiator/0, start_predict_negotiator/2, stop_predict_negotiator/0]).
-export([train_negotiator/4, predict_negotiator/4]).

% NerlTensor helpers (delegated to nerlTensorNIF, same exports as nerlTorchNIF)
-export([encode_nif/2, decode_nif/2, nerltensor_binary_decode/2, nerltensor_encode/5, nerltensor_conversion/2]).
-export([nerltensor_sum_nif/3, nerltensor_scalar_multiplication_nif/3]).
-export([get_all_binary_types/0, get_all_nerltensor_list_types/0, erl_type_conversion/1]).

%%% ------------------------------------------------------------------
%%% Loading
%%% ------------------------------------------------------------------

%% home/0, build_dir/0, ... (local functions: usable inside -on_load)
-include("../../nerl_paths.hrl").

%% Library: build_dir() of nerl_paths.hrl ($NERLNET_BUILD_DIR, else
%% <home> ++ ($NERL_BUILD_TYPE | "/build/release")) ++ libnerlnet_onnx.so
init() ->
      LibName = get_env_or_default(?NERLONNX_LIB_ENV, ?NERLONNX_LIB),
      case build_dir() of
            {ok, Dir} -> load_library(filename:join(Dir, LibName));
            {error, Reason} ->
                  ?LOG_ERROR("[nerlOnnxNIF] ONNX Runtime NIF not loaded: ~ts", [Reason]),
                  erlang:error({failed_to_load_onnx_nif, nerlnet_home_not_found, Reason})
      end.

load_library(NerlLibPath) ->
      % No io:format during -on_load (IO may not be ready in releases); logger queues safely.
      case catch erlang:load_nif(NerlLibPath, 0) of
            ok ->
                  ?LOG_INFO("[nerlOnnxNIF] Loaded ONNX Runtime NIF from ~ts", [NerlLibPath]),
                  ok;
            {error, Reason} ->
                  ?LOG_ERROR("[nerlOnnxNIF] Failed to load ONNX Runtime NIF from ~ts reason: ~p", [NerlLibPath, Reason]),
                  erlang:error({failed_to_load_onnx_nif, NerlLibPath, Reason});
            {'EXIT', Reason} ->
                  ?LOG_ERROR("[nerlOnnxNIF] ONNX Runtime NIF loader crashed for ~ts reason: ~p", [NerlLibPath, Reason]),
                  erlang:error({failed_to_load_onnx_nif, NerlLibPath, Reason})
      end.

get_env_or_default(Key, Default) ->
      case os:getenv(Key) of
            false -> Default;
            "" -> Default;
            Value -> Value
      end.

%% make sure nif can be loaded (activates on_load)
nif_preload() -> done.

%%% ------------------------------------------------------------------
%%% NIF stubs (replaced by libnerlnet_onnx.so)
%%% ------------------------------------------------------------------

%% Returns a list of active models ids
get_active_models_ids_list() ->
      exit(nif_library_not_loaded).

%% {nerlnif, LossBinary, float, TimeUs} | {nerlnif, nan, TimeUs} | {error, Reason}
train_nif(_ModelID, _DataTensor, _Type) ->
      exit(nif_library_not_loaded).

%% {nerlnif, PredBinary, PredType, TimeUs} | {error, Reason}
predict_nif(_ModelID, _BatchTensor, _Type) ->
      exit(nif_library_not_loaded).

%% Strings (or binaries); "" keeps the current value. lr / epochs apply; optimizer
%% and loss are fixed by the training artifacts (ignored with a warning). -> ok | {error, Reason}
update_nerlworker_train_params_nif(_ModelID, _LearningRate, _Epochs, _OptimizerType, _OptimizerArgs, _LossMethod) ->
      exit(nif_library_not_loaded).

%% Flat float32 weights -> {Binary, float} | {error, Reason}
%% training workers: checkpoint parameters; inference workers: floating initializers (graph order)
get_weights_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% Inverse of get_weights_nif/1, any float NerlTensor type -> ok | {error, Reason}
set_weights_nif(_ModelID, _Weights, _Type) ->
      exit(nif_library_not_loaded).

%% Accuracy of the forward pass of the last reported train loss (classification;
%% the federated global_accuracy) -> float() | undefined | {error, Reason}
train_accuracy_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% Number of trainable parameters (inference workers: weights count) -> integer() | {error, Reason}
get_param_count_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% Writes the current model (current weights) as an inference .onnx file -> ok | {error, Reason}
save_model_nif(_ModelID, _Path) ->
      exit(nif_library_not_loaded).

%% #{kind, execution_provider, model_path, model_dtype, fp16_variant, trainable, input_name, input_type,
%%   input_shape, output_name, output_type, output_shape, opset, ir_version, producer, param_count, weights_count}
get_model_info_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% #{version, api_version, providers, training_api, training_compiled}
get_onnx_info_nif() ->
      exit(nif_library_not_loaded).

%% #{ir_version, opset, producer, inputs, outputs, initializers, weights_count} of an .onnx file
inspect_model_nif(_Path) ->
      exit(nif_library_not_loaded).

%% Logs the dims and values of a NerlTensor -> ok
printTensor(_Binary, _Type) ->
      exit(nif_library_not_loaded).

%% True for the train_nif/3 reply of inference-only workers.
is_inference_only_error({error, ?ONNX_INFERENCE_ONLY_MSG}) -> true;
is_inference_only_error(_) -> false.

%%% ------------------------------------------------------------------
%%% Train / predict negotiators
%%% ------------------------------------------------------------------

% Train Negotiator process - handles train requests without spawning a process per batch.
% Spawned once per phase by the worker statem. The (dirty) train NIF runs here, so the
% worker statem stays responsive; the result is cast back as {loss, ...}.
start_train_negotiator(ModelID, WorkerPid) ->
      put(?ONNX_TRAIN_NEGOTIATOR_KEY, spawn_negotiator(fun() -> nerlOnnxNIF:train_negotiator(ModelID, WorkerPid, none, none) end, WorkerPid)).

stop_train_negotiator() ->
      stop_negotiator(?ONNX_TRAIN_NEGOTIATOR_KEY, ?ONNX_STOP_TRAIN_MSG).

train_negotiator(ModelID, WorkerPid, _LastBatchID, _LastSourceName) ->
      receive
            {start_train, SourceName, BatchID, ModelID, DataTensor, Type} ->
                  Result = guarded_nif(fun() -> train_nif(ModelID, DataTensor, Type) end),
                  gen_statem:cast(WorkerPid, train_result_to_loss(ModelID, Result, BatchID, SourceName)),
                  train_negotiator(ModelID, WorkerPid, BatchID, SourceName);
            {nerlnif_stop_train} ->
                  ok;
            {'DOWN', _Ref, process, WorkerPid, Reason} ->
                  % worker gone without stopping its negotiators. A crash leaves the model and its
                  % optimizer / accelerator memory without an owner: free them now instead of at the
                  % deployment's teardown (ModelIDs are never reused). A teardown (shutdown, killed)
                  % frees every model itself (nerlnetInitiator:release_native_models)
                  case Reason of
                        normal -> ok;
                        shutdown -> ok;
                        {shutdown, _} -> ok;
                        killed -> ok;
                        _ -> _ = (catch remove_nerlworker_nif(ModelID)), ok
                  end
      end.

train_result_to_loss(_ModelID, {?ONNX_NIF_RESULT_TAG, nan, TrainTime}, BatchID, SourceName) ->
      {loss, nan, TrainTime, BatchID, SourceName};
train_result_to_loss(_ModelID, {?ONNX_NIF_RESULT_TAG, LossTensor, LossTensorType, TrainTime}, BatchID, SourceName) -> % TrainTime in microseconds
      {loss, {LossTensor, LossTensorType}, TrainTime, BatchID, SourceName};
train_result_to_loss(ModelID, Error, BatchID, SourceName) ->
      log_train_error(ModelID, Error, BatchID, SourceName),
      {loss, ?ONNX_TRAIN_ERROR_LOSS, ?ONNX_ERROR_TIME_US, BatchID, SourceName}.

%% Inference-only workers fail every batch the same way: log it once per model.
log_train_error(ModelID, Error, BatchID, SourceName) ->
      case is_inference_only_error(Error) of
            true ->
                  Key = {?MODULE, inference_only_logged, ModelID},
                  case get(Key) of
                        true -> ok;
                        _ ->
                              put(Key, true),
                              ?LOG_ERROR("[nerlOnnxNIF] model ~p cannot train: ~ts", [ModelID, ?ONNX_INFERENCE_ONLY_MSG])
                  end;
            false ->
                  ?LOG_ERROR("[nerlOnnxNIF] train failed model ~p batch ~p source ~p: ~p", [ModelID, BatchID, SourceName, Error])
      end.

call_to_train(ModelID, {DataTensor, Type}, BatchID, SourceName) ->
      TrainNegotiatorPID = get(?ONNX_TRAIN_NEGOTIATOR_KEY),
      TrainNegotiatorPID ! {start_train, SourceName, BatchID, ModelID, DataTensor, Type},
      ok.

% Predict Negotiator process - same pattern as the train negotiator, casts {predictRes, ...}.
start_predict_negotiator(ModelID, WorkerPid) ->
      put(?ONNX_PREDICT_NEGOTIATOR_KEY, spawn_negotiator(fun() -> nerlOnnxNIF:predict_negotiator(ModelID, WorkerPid, none, none) end, WorkerPid)).

stop_predict_negotiator() ->
      stop_negotiator(?ONNX_PREDICT_NEGOTIATOR_KEY, ?ONNX_STOP_PREDICT_MSG).

predict_negotiator(ModelID, WorkerPid, _LastBatchID, _LastSourceName) ->
      receive
            {start_predict, SourceName, BatchID, ModelID, DataTensor, Type} ->
                  Result = guarded_nif(fun() -> predict_nif(ModelID, DataTensor, Type) end),
                  gen_statem:cast(WorkerPid, predict_result_to_msg(ModelID, Result, BatchID, SourceName)),
                  predict_negotiator(ModelID, WorkerPid, BatchID, SourceName);
            {nerlnif_stop_predict} ->
                  ok;
            {'DOWN', _Ref, process, WorkerPid, _Reason} ->
                  ok % worker gone without stopping its negotiators (killed): do not leak
      end.

predict_result_to_msg(_ModelID, {?ONNX_NIF_RESULT_TAG, PredNerlTensor, PredNerlTensorType, TimeNif}, BatchID, SourceName) ->
      {predictRes, PredNerlTensor, PredNerlTensorType, TimeNif, BatchID, SourceName};
predict_result_to_msg(ModelID, Error, BatchID, SourceName) ->
      ?LOG_ERROR("[nerlOnnxNIF] predict failed model ~p batch ~p source ~p: ~p", [ModelID, BatchID, SourceName, Error]),
      {predictRes, ?ONNX_PREDICT_ERROR, ?ONNX_PREDICT_ERROR, ?ONNX_ERROR_TIME_US, BatchID, SourceName}.

call_to_predict(ModelID, {BatchTensor, Type}, BatchID, SourceName) ->
      PredictNegotiatorPID = get(?ONNX_PREDICT_NEGOTIATOR_KEY),
      PredictNegotiatorPID ! {start_predict, SourceName, BatchID, ModelID, BatchTensor, Type},
      ok.

%% Negotiators monitor (not link) their worker: they end with it even when it is
%% killed without terminate, and a negotiator crash never takes the worker down.
spawn_negotiator(Loop, WorkerPid) ->
      spawn(fun() -> erlang:monitor(process, WorkerPid), Loop() end).

%% A NIF that raises (badarg on a malformed term, library not loaded) must not
%% kill the negotiator: the worker would never get this batch's result (nor any
%% later one) and would stay in degraded mode after workerBatchTimeoutMs.
%% The exception becomes an {error, Reason} result (nan loss / failed predict).
guarded_nif(Fun) ->
      try Fun()
      catch Class:Reason -> {error, {Class, Reason}}
      end.

stop_negotiator(Key, StopMsg) ->
      case get(Key) of
            Pid when is_pid(Pid) -> Pid ! StopMsg;
            _ -> ok
      end,
      put(Key, undefined),
      ok.

%%% ------------------------------------------------------------------
%%% Federated learning
%%% ------------------------------------------------------------------

%% Returns {WeightsBinary, float}. Raises {onnx_get_weights_failed, ModelID, Reason} on failure.
call_to_get_weights(ModelID) ->
      case get_weights_nif(ModelID) of
            {Weights, Type} when is_binary(Weights), is_atom(Type) -> {Weights, Type};
            Error ->
                  ?LOG_ERROR("[nerlOnnxNIF] get weights failed model ~p: ~p", [ModelID, Error]),
                  erlang:error({onnx_get_weights_failed, ModelID, Error})
      end.

%% Returns ok | {error, Reason} (logged).
call_to_set_weights(ModelID, {WeightsNerlTensor, Type}) when is_binary(WeightsNerlTensor), is_atom(Type) ->
      case set_weights_nif(ModelID, WeightsNerlTensor, Type) of
            ok -> ok;
            Error ->
                  ?LOG_ERROR("[nerlOnnxNIF] set weights failed model ~p: ~p", [ModelID, Error]),
                  Error
      end;
call_to_set_weights(ModelID, Other) ->
      ?LOG_ERROR("[nerlOnnxNIF] set weights model ~p: expected {Binary, Type}, got ~p", [ModelID, Other]),
      {error, {bad_weights, Other}}.

%%% ------------------------------------------------------------------
%%% NerlTensor helpers (nerlTensorNIF)
%%% ------------------------------------------------------------------

% Input: [X, Y, Z | Data] and the binary type. Output: {Binary, BinaryType}
encode_nif(XYZList, BinaryType) -> nerlTensorNIF:encode_nif(XYZList, BinaryType).
% Input: Binary and its type. Output: {[X, Y, Z | Data], erl_float | erl_int}
decode_nif(Binary, BinaryType) -> nerlTensorNIF:decode_nif(Binary, BinaryType).
nerltensor_binary_decode(Binary, Type) when is_binary(Binary), is_atom(Type) -> decode_nif(Binary, Type).
nerltensor_sum_nif(BinaryA, BinaryB, Type) -> nerlTensorNIF:sum_nif(BinaryA, BinaryB, Type).
nerltensor_scalar_multiplication_nif(Binary, Type, Scalar) -> nerlTensorNIF:scalar_multiplication_nif(Binary, Type, Scalar).

get_all_binary_types() -> ?ONNX_BINARY_FLOAT_TYPES ++ ?ONNX_BINARY_INT_TYPES.
get_all_nerltensor_list_types() -> ?ONNX_LIST_TYPES.

%% return {Binary, BinaryType} (or the list form for erl_float / erl_int)
nerltensor_encode(X, Y, Z, List, Type) when is_number(X), is_number(Y), is_number(Z), is_list(List), is_atom(Type) ->
      case trunc(X * Y * Z) == length(List) of
            true -> ok;
            false -> throw({encode_failure, dims_mismatch, {X, Y, Z}, length(List)})
      end,
      case Type of
            erl_float -> {[X, Y, Z] ++ List, erl_float};
            erl_int -> {[X, Y, Z] ++ List, erl_int};
            _ -> encode_nif([X, Y, Z] ++ List, Type)
      end.

% Binary NerlTensor <-> Erlang list form
nerltensor_conversion({NerlTensor, Type}, ResType) ->
      ListTypes = get_all_nerltensor_list_types(),
      case {lists:member(Type, ListTypes), lists:member(ResType, ListTypes)} of
            {true, false} ->
                  ok = check_type_pair(Type, ResType),
                  encode_nif(NerlTensor, ResType);
            {false, true} when is_binary(NerlTensor) ->
                  ok = check_type_pair(ResType, Type),
                  decode_nif(NerlTensor, Type);
            _ -> throw({invalid_types_combination, Type, ResType})
      end.

check_type_pair(ErlType, BinType) ->
      case erl_type_conversion(BinType) of
            ErlType -> ok;
            _ -> throw({invalid_types_combination, ErlType, BinType})
      end.

%% BinType (float, double, float16 ...) -> erl_float | erl_int
erl_type_conversion(BinType) ->
      case {lists:member(BinType, ?ONNX_BINARY_FLOAT_TYPES), lists:member(BinType, ?ONNX_BINARY_INT_TYPES)} of
            {true, _} -> erl_float;
            {_, true} -> erl_int;
            _ -> throw({unsupported_nerltensor_type, BinType})
      end.

%%% ------------------------------------------------------------------
%%% NerlWorker NIF methods
%%% ------------------------------------------------------------------

%% TrainParams: map of string keys/values (src_cpp/onnxBridge/README.md) -> ok | {error, Reason}
new_nerlworker_nif(_ModelId, _DistributedSystemType, _DistributedSystemArgs, _TrainParams) ->
      exit(nif_library_not_loaded).

remove_nerlworker_nif(_ModelId) ->
      exit(nif_library_not_loaded).

%% Builds and validates a worker without registering it -> ok | {error, Reason}
test_nerlworker_nif(_ModelId, _DistributedSystemType, _DistributedSystemArgs, _TrainParams) ->
      exit(nif_library_not_loaded).

%  input -  unsigned long modelId
%  output - {NerlTensor, float}: per class label counts of the last trained batch
%  (distributed system type FedClientWeightedAvgClassification)
get_distributed_system_train_labels_count_nif(_ModelId) ->
      exit(nif_library_not_loaded).
