%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlTorchNIF - Erlang side of the libtorch workers bridge (libnerlnet_torch.so).
%%%
%%% The worker NIF API below is the contract of every Nerlnet worker backend
%%% (the ONNX Runtime bridge implements the same functions), so workerGeneric and
%%% the federated workers use any backend through nif_call/2. Model heavy NIFs run on dirty CPU
%%% schedulers and return their results directly; the train / predict
%%% negotiators turn those results into the worker's {loss, ...} / {predictRes, ...}
%%% casts. Errors never crash the VM: NIFs return {error, Reason} (and badarg
%%% for malformed terms). See src_cpp/torchBridge/Readme.md.
%%%-------------------------------------------------------------------
-module(nerlTorchNIF).
-author("David Leon").

-include_lib("kernel/include/logger.hrl").
-include("torchDefs.hrl").

-export([init/0, nif_preload/0, get_active_models_ids_list/0]).
-export([train_nif/3, predict_nif/3, update_nerlworker_train_params_nif/6, call_to_train/4, call_to_predict/4]).
-export([get_weights_nif/1, set_weights_nif/3, set_fedprox_anchor_nif/3, train_accuracy_nif/1, get_param_count_nif/1, call_to_get_weights/1, call_to_set_weights/2]).
-export([save_model_nif/2, load_model_nif/2, get_model_info_nif/1, get_torch_info_nif/0, printTensor/2]).
-export([decode_nif/2, nerltensor_binary_decode/2]).
-export([encode_nif/2, nerltensor_encode/5, nerltensor_conversion/2, get_all_binary_types/0, get_all_nerltensor_list_types/0]).
-export([erl_type_conversion/1]).

-on_load(init/0).

% validation
-export([validate_nerltensor_erl/1]).

% math of nerltensors
-export([nerltensor_sum_nif/3]).
-export([nerltensor_scalar_multiplication_nif/3, nerltensor_scalar_multiplication_erl/2]).

% nerlworker nif methods
-export([new_nerlworker_nif/4, remove_nerlworker_nif/1, test_nerlworker_nif/4, get_distributed_system_train_labels_count_nif/1]).

% negotiators for train and predict
-export([start_train_negotiator/2, stop_train_negotiator/0, start_predict_negotiator/2, stop_predict_negotiator/0]).
-export([train_negotiator/4, predict_negotiator/4]).

%%% ------------------------------------------------------------------
%%% Loading
%%% ------------------------------------------------------------------

%% home/0, build_dir/0, ... (local functions: usable inside -on_load)
-include("../../nerl_paths.hrl").

%% Library: build_dir() of nerl_paths.hrl ($NERLNET_BUILD_DIR, else
%% <home> ++ ($NERL_BUILD_TYPE | "/build/release")) ++ libnerlnet_torch.so
init() ->
      LibName = get_env_or_default(?NERLTORCH_LIB_ENV, ?NERLTORCH_LIB),
      case build_dir() of
            {ok, Dir} -> load_library(filename:join(Dir, LibName));
            {error, Reason} ->
                  ?LOG_ERROR("[nerlTorchNIF] Torch NIF not loaded: ~ts", [Reason]),
                  erlang:error({failed_to_load_torch_nif, nerlnet_home_not_found, Reason})
      end.

load_library(NerlLibPath) ->
      % No io:format during -on_load (IO may not be ready in releases); logger queues safely.
      case catch erlang:load_nif(NerlLibPath, 0) of
            ok ->
                  ?LOG_INFO("[nerlTorchNIF] Loaded Torch NIF from ~ts", [NerlLibPath]),
                  ok;
            {error, Reason} ->
                  ?LOG_ERROR("[nerlTorchNIF] Failed to load Torch NIF from ~ts reason: ~p", [NerlLibPath, Reason]),
                  erlang:error({failed_to_load_torch_nif, NerlLibPath, Reason});
            {'EXIT', Reason} ->
                  ?LOG_ERROR("[nerlTorchNIF] Torch NIF loader crashed for ~ts reason: ~p", [NerlLibPath, Reason]),
                  erlang:error({failed_to_load_torch_nif, NerlLibPath, Reason})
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
%%% NIF stubs (replaced by libnerlnet_torch.so)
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

%% Strings (or binaries); "" keeps the current value. -> ok | {error, Reason}
update_nerlworker_train_params_nif(_ModelID, _LearningRate, _Epochs, _OptimizerType, _OptimizerArgs, _LossMethod) ->
      exit(nif_library_not_loaded).

%% Flat float32 weights (parameters, then floating point buffers) -> {Binary, float} | {error, Reason}
get_weights_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% Inverse of get_weights_nif/1, any float NerlTensor type -> ok | {error, Reason}
set_weights_nif(_ModelID, _Weights, _Type) ->
      exit(nif_library_not_loaded).

%% FedProx anchor (the global model of the proximal term) from a get_weights_nif/1
%% layout NerlTensor; the model is unchanged (set_weights_nif/3 anchors too) -> ok | {error, Reason}
set_fedprox_anchor_nif(_ModelID, _Weights, _Type) ->
      exit(nif_library_not_loaded).

%% Accuracy of the forward pass of the last reported train loss (classification;
%% the federated global_accuracy) -> float() | undefined | {error, Reason}
train_accuracy_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% Number of trainable parameters -> integer() | {error, Reason}
get_param_count_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% Checkpoints: TorchScript archive (pt_path models) or torch::save archive (spec models)
save_model_nif(_ModelID, _Path) ->
      exit(nif_library_not_loaded).
load_model_nif(_ModelID, _Path) ->
      exit(nif_library_not_loaded).

%% #{kind, device, dtype, model_dtype, optimizer, loss, param_count, weights_count, layers, output_shape}
get_model_info_nif(_ModelID) ->
      exit(nif_library_not_loaded).

%% #{version, cuda, cuda_devices, mps, num_threads, num_interop_threads}
get_torch_info_nif() ->
      exit(nif_library_not_loaded).

%% Logs the dims and values of a NerlTensor -> ok
printTensor(_Binary, _Type) ->
      exit(nif_library_not_loaded).

%%% ------------------------------------------------------------------
%%% Train / predict negotiators
%%% ------------------------------------------------------------------

% Train Negotiator process - handles train requests without spawning a process per batch.
% Spawned once per phase by the worker statem. The (dirty) train NIF runs here, so the
% worker statem stays responsive; the result is cast back as {loss, ...}.
start_train_negotiator(ModelID, WorkerPid) ->
      put(nerlnif_train_negotiator_pid, spawn_negotiator(fun() -> nerlTorchNIF:train_negotiator(ModelID, WorkerPid, none, none) end, WorkerPid)).

stop_train_negotiator() ->
      stop_negotiator(nerlnif_train_negotiator_pid, {nerlnif_stop_train}).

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

train_result_to_loss(_ModelID, {?TORCH_NIF_RESULT_TAG, nan, TrainTime}, BatchID, SourceName) ->
      {loss, nan, TrainTime, BatchID, SourceName};
train_result_to_loss(_ModelID, {?TORCH_NIF_RESULT_TAG, LossTensor, LossTensorType, TrainTime}, BatchID, SourceName) -> % TrainTime in microseconds
      {loss, {LossTensor, LossTensorType}, TrainTime, BatchID, SourceName};
train_result_to_loss(ModelID, Error, BatchID, SourceName) ->
      ?LOG_ERROR("[nerlTorchNIF] train failed model ~p batch ~p source ~p: ~p", [ModelID, BatchID, SourceName, Error]),
      {loss, ?TORCH_TRAIN_ERROR_LOSS, ?TORCH_ERROR_TIME_US, BatchID, SourceName}.

call_to_train(ModelID, {DataTensor, Type}, BatchID, SourceName) ->
      TrainNegotiatorPID = get(nerlnif_train_negotiator_pid),
      TrainNegotiatorPID ! {start_train, SourceName, BatchID, ModelID, DataTensor, Type},
      ok.

% Predict Negotiator process - same pattern as the train negotiator, casts {predictRes, ...}.
start_predict_negotiator(ModelID, WorkerPid) ->
      put(nerlnif_predict_negotiator_pid, spawn_negotiator(fun() -> nerlTorchNIF:predict_negotiator(ModelID, WorkerPid, none, none) end, WorkerPid)).

stop_predict_negotiator() ->
      stop_negotiator(nerlnif_predict_negotiator_pid, {nerlnif_stop_predict}).

%% idempotent: a negotiator that never started (or already stopped) is skipped
%% (worker terminate stops both negotiators whatever the phase was)
stop_negotiator(Key, StopMsg) ->
      case get(Key) of
            Pid when is_pid(Pid) -> Pid ! StopMsg;
            _ -> ok
      end,
      put(Key, undefined),
      ok.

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

predict_result_to_msg(_ModelID, {?TORCH_NIF_RESULT_TAG, PredNerlTensor, PredNerlTensorType, TimeNif}, BatchID, SourceName) ->
      {predictRes, PredNerlTensor, PredNerlTensorType, TimeNif, BatchID, SourceName};
predict_result_to_msg(ModelID, Error, BatchID, SourceName) ->
      ?LOG_ERROR("[nerlTorchNIF] predict failed model ~p batch ~p source ~p: ~p", [ModelID, BatchID, SourceName, Error]),
      {predictRes, ?TORCH_PREDICT_ERROR, ?TORCH_PREDICT_ERROR, ?TORCH_ERROR_TIME_US, BatchID, SourceName}.

call_to_predict(ModelID, {BatchTensor, Type}, BatchID, SourceName) ->
      PredictNegotiatorPID = get(nerlnif_predict_negotiator_pid),
      PredictNegotiatorPID ! {start_predict, SourceName, BatchID, ModelID, BatchTensor, Type},
      ok.

%%% ------------------------------------------------------------------
%%% Federated learning
%%% ------------------------------------------------------------------

%% Returns {WeightsBinary, float}. Raises {torch_get_weights_failed, ModelID, Reason} on failure.
call_to_get_weights(ModelID) ->
      case get_weights_nif(ModelID) of
            {Weights, Type} when is_binary(Weights), is_atom(Type) -> {Weights, Type};
            Error ->
                  ?LOG_ERROR("[nerlTorchNIF] get weights failed model ~p: ~p", [ModelID, Error]),
                  erlang:error({torch_get_weights_failed, ModelID, Error})
      end.

%% Returns ok | {error, Reason} (logged).
call_to_set_weights(ModelID, {WeightsNerlTensor, Type}) when is_binary(WeightsNerlTensor), is_atom(Type) ->
      case set_weights_nif(ModelID, WeightsNerlTensor, Type) of
            ok -> ok;
            Error ->
                  ?LOG_ERROR("[nerlTorchNIF] set weights failed model ~p: ~p", [ModelID, Error]),
                  Error
      end;
call_to_set_weights(ModelID, Other) ->
      ?LOG_ERROR("[nerlTorchNIF] set weights model ~p: expected {Binary, Type}, got ~p", [ModelID, Other]),
      {error, {bad_weights, Other}}.

%%% ------------------------------------------------------------------
%%% NerlTensor helpers
%%% ------------------------------------------------------------------

validate_nerltensor_erl(NerlTensorErl) when is_list(NerlTensorErl) ->
      {[X,Y,Z], NerlTensorRest} = lists:split(?NUMOF_DIMS, NerlTensorErl),
      TensorExpectedLength = trunc(X*Y*Z),
      TensorExpectedLength == length(NerlTensorRest).

%% return {Binary, BinaryType}
nerltensor_encode(X,Y,Z,List,Type) when is_number(X) and is_number(Y) and
                                        is_number(Z) and is_list(List) and is_atom(Type)->
      TensorExpectedLength = trunc(X*Y*Z),
      if
            TensorExpectedLength /= length(List) ->
                  throw(nerl:string_format("encode failure due to incorrect dimension declaring X*Y*Z not equal to tensor data length! ~p ",[{{X,Y,Z}, List}]));
            true -> ok
      end,
      case Type of
            erl_float -> {[X,Y,Z] ++ List, erl_float}; % Make sure list of float
            erl_int -> {[X,Y,Z] ++ List, erl_int}; % make sure list of integers
            _COMPRESSED_TYPE -> encode_nif([X,Y,Z] ++ List, Type) % returns {Binary, Type}
      end.

% Input: [X, Y, Z | Data] and the binary type (any of get_all_binary_types/0)
% Output: {Binary, BinaryType}; malformed input raises badarg
encode_nif(_XYZ_LIST_FORM, _BinaryType) ->
      exit(nif_library_not_loaded).

% Input: Binary and its type
% Output: {List, ListType} (ListType is erl_float | erl_int); malformed input raises badarg
decode_nif(_Binary, _BinaryType) ->
      exit(nif_library_not_loaded).

% Element-wise sum, any binary type -> {Binary, Type}
nerltensor_sum_nif(_BinaryA, _BinaryB, _Mutual_Binary_Type) ->
      exit(nif_library_not_loaded).

% Element-wise scaling, any binary type -> {Binary, Type}
nerltensor_scalar_multiplication_nif(_NerlTensorBinary, _BinaryType, _ScalarValue) ->
      exit(nif_library_not_loaded).

nerltensor_binary_decode(Binary, Type) when erlang:is_binary(Binary) and erlang:is_atom(Type) ->
      decode_nif(Binary, Type).

% All binary types the torch NIFs accept (legacy + compact quantized types)
get_all_binary_types() -> ?TORCH_BINARY_FLOAT_TYPES ++ ?TORCH_BINARY_INT_TYPES.
get_all_nerltensor_list_types() -> ?LIST_GROUP_NERLTENSOR_TYPE.

% nerltensor_conversion:
% Type is Binary then: Binary (Compressed Form) --> Erlang List
% Type is list then: Erlang List --> Binary
nerltensor_conversion({NerlTensor, Type}, ResType) ->
      TypeListGroup = lists:member(Type, get_all_nerltensor_list_types()),
      ResTypeListGroup = lists:member(ResType, get_all_nerltensor_list_types()),
      {Operation, ErlType, BinType} =
            case {TypeListGroup, ResTypeListGroup} of
                  {true, false} -> {encode, Type, ResType};
                  {false, true} -> {decode, ResType, Type};
                  _ -> throw("invalid types combination")
            end,
      BinTypeInteger = lists:member(BinType, ?TORCH_BINARY_INT_TYPES),
      BinTypeFloat = lists:member(BinType, ?TORCH_BINARY_FLOAT_TYPES),
      case ErlType of
            erl_float when BinTypeFloat -> ok;
            erl_int when BinTypeInteger -> ok;
            _ -> throw("invalid types combination")
      end,
      case Operation of
            encode ->
                  case validate_nerltensor_erl(NerlTensor) of
                        true -> encode_nif(NerlTensor, BinType);
                        false -> throw(nerl:string_format("encode failure: X*Y*Z does not match the tensor data length ~p", [lists:sublist(NerlTensor, ?NUMOF_DIMS)]))
                  end;
            decode when is_binary(NerlTensor) -> decode_nif(NerlTensor, BinType);
            decode -> throw("Given non-binary NerlTensor for decoding!")
      end.

%% get BinType (float, double, float16 ...) -> ErlType (erl_float / erl_int)
erl_type_conversion(BinType) ->
      case lists:member(BinType, ?TORCH_BINARY_FLOAT_TYPES) of
            true -> erl_float;
            false ->
                  case lists:member(BinType, ?TORCH_BINARY_INT_TYPES) of
                        true -> erl_int;
                        false -> throw({unsupported_nerltensor_type, BinType})
                  end
      end.

nerltensor_scalar_multiplication_erl({NerlTensorErl, Type}, ScalarValue) ->
      case lists:member(Type, get_all_nerltensor_list_types()) of
            true ->
                  Dims = lists:sublist(NerlTensorErl, 1, ?NUMOF_DIMS),
                  NerlTensorErl_NODIMS = lists:sublist(NerlTensorErl, ?NUMOF_DIMS + 1, length(NerlTensorErl) - ?NUMOF_DIMS),
                  Dims ++ lists:map(fun(X) -> X * ScalarValue end, NerlTensorErl_NODIMS);
            false -> throw("Bad Type")
      end.

%%% ------------------------------------------------------------------
%%% NerlWorker NIF methods
%%% ------------------------------------------------------------------

%% TrainParams: map of string keys/values (see Readme.md) -> ok | {error, Reason}
new_nerlworker_nif(_ModelId, _DistributedSystemType, _DistributedSystemArgs, _TrainParams) ->
      exit(nif_library_not_loaded).

remove_nerlworker_nif(_ModelId) ->
      exit(nif_library_not_loaded).

%% Builds and validates (shape check) a worker without registering it -> ok | {error, Reason}
test_nerlworker_nif(_ModelId, _DistributedSystemType, _DistributedSystemArgs, _TrainParams) ->
      exit(nif_library_not_loaded).

%  input -  unsigned long modelId
%  output - {NerlTensor, float}: per class label counts of the last trained batch
%  (distributed system type FedClientWeightedAvgClassification)
get_distributed_system_train_labels_count_nif(_ModelId) ->
      exit(nif_library_not_loaded).

%% Negotiators monitor (not link) their worker: they end with it even when it is
%% killed without terminate, and a negotiator crash never takes the worker down.
spawn_negotiator(Loop, WorkerPid) ->
      spawn(fun() -> erlang:monitor(process, WorkerPid), Loop() end).

%% NIF calls inside the negotiators never kill them: an exception (e.g. badarg for a
%% malformed tensor) becomes an error result, which the worker receives as an error
%% loss / prediction instead of waiting for a batch that never completes.
guarded_nif(Fun) ->
      try Fun()
      catch Class:Reason -> {error, {Class, Reason}}
      end.
