%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlNIF - DEPRECATED compatibility facade.
%%%
%%% The OpenNN workers bridge (libnerlnet_onn.so) was removed in Nerlnet 1.7.0.
%%% Workers run on libtorch (nerlTorchNIF) or ONNX Runtime (nerlOnnxNIF); legacy
%%% OpenNN style worker definitions are converted to libtorch by nerlLegacyModel.
%%%
%%% This module keeps the old NerlTensor helpers working by delegating to the
%%% backend independent nerlTensorNIF / nerlTensor modules (no native library of
%%% its own). Worker NIF functions return {error, opennn_removed}.
%%% Use nerlTensorNIF / nerlTensor directly in new code.
%%%-------------------------------------------------------------------
-module(nerlNIF).
-author("David Leon").

-include("../nerlTensor.hrl").

-define(OPENNN_REMOVED, {error, opennn_removed}).

%% NerlTensor helpers (delegated)
-export([encode_nif/2, decode_nif/2, nerltensor_binary_decode/2, nerltensor_encode/5, nerltensor_conversion/2]).
-export([get_all_binary_types/0, get_all_nerltensor_list_types/0, erl_type_conversion/1, validate_nerltensor_erl/1]).
-export([nerltensor_sum_nif/3, nerltensor_scalar_multiplication_nif/3, nerltensor_scalar_multiplication_erl/2]).
-export([nif_preload/0]).

%% removed OpenNN worker API (always {error, opennn_removed})
-export([new_nerlworker_nif/14, test_nerlworker_nif/14, remove_nerlworker_nif/1, train_nif/3, predict_nif/3]).
-export([update_nerlworker_train_params_nif/6, get_weights_nif/1, set_weights_nif/3, get_param_count_nif/1]).
-export([call_to_get_weights/1, call_to_set_weights/2, get_distributed_system_train_labels_count_nif/1]).
-export([get_active_models_ids_list/0]).

nif_preload() -> nerlTensorNIF:nif_preload().

%%% ------------------------------------------------------------------
%%% NerlTensor helpers
%%% ------------------------------------------------------------------

%% [X,Y,Z|Data], BinaryType -> {Binary, BinaryType}
encode_nif(XYZListForm, BinaryType) -> nerlTensorNIF:encode_nif(XYZListForm, BinaryType).

%% Binary, BinaryType -> {[X,Y,Z|Data], erl_float | erl_int}
decode_nif(Binary, BinaryType) -> nerlTensorNIF:decode_nif(Binary, BinaryType).

nerltensor_binary_decode(Binary, BinaryType) -> nerlTensorNIF:decode_nif(Binary, BinaryType).

%% X, Y, Z, Data, Type -> {[X,Y,Z|Data], erl_float | erl_int} for list types, else {Binary, Type}
nerltensor_encode(X, Y, Z, List, Type) when is_number(X), is_number(Y), is_number(Z), is_list(List), is_atom(Type) ->
    case trunc(X * Y * Z) =:= length(List) of
        true -> ok;
        false -> throw(nerl:string_format("encode failure due to incorrect dimension declaring X*Y*Z not equal to tensor data length! ~p ",
                                          [{{X, Y, Z}, List}]))
    end,
    case Type of
        erl_float -> {[X, Y, Z] ++ List, erl_float};
        erl_int -> {[X, Y, Z] ++ List, erl_int};
        _BinaryType -> nerlTensorNIF:encode_nif([X, Y, Z] ++ List, Type)
    end.

nerltensor_conversion(NerlTensorWithType, ResType) -> nerlTensor:nerltensor_conversion(NerlTensorWithType, ResType).
get_all_binary_types() -> nerlTensor:get_all_binary_types().
get_all_nerltensor_list_types() -> ?LIST_GROUP_NERLTENSOR_TYPE.
erl_type_conversion(BinType) -> nerlTensor:erl_type_conversion(BinType).
validate_nerltensor_erl(NerlTensorErl) -> nerlTensor:validate_nerltensor_erl(NerlTensorErl).

nerltensor_sum_nif(BinaryA, BinaryB, MutualBinaryType) -> nerlTensorNIF:sum_nif(BinaryA, BinaryB, MutualBinaryType).

nerltensor_scalar_multiplication_nif(Binary, BinaryType, Scalar) -> nerlTensorNIF:scalar_multiplication_nif(Binary, BinaryType, Scalar).

nerltensor_scalar_multiplication_erl({NerlTensorErl, Type}, ScalarValue) ->
    case lists:member(Type, ?LIST_GROUP_NERLTENSOR_TYPE) of
        true ->
            {Dims, Data} = lists:split(?NUMOF_DIMS, NerlTensorErl),
            Dims ++ [X * ScalarValue || X <- Data];
        false -> throw("Bad Type")
    end.

%%% ------------------------------------------------------------------
%%% Removed OpenNN worker API
%%% ------------------------------------------------------------------

new_nerlworker_nif(_ModelId, _ModelType, _ModelArgs, _LayersSizes, _LayersTypes, _LayersFunctions, _LearningRate, _Epochs,
                   _OptimizerType, _OptimizerArgs, _LossMethod, _LossArgs, _DistributedSystemType, _DistributedSystemArgs) ->
    ?OPENNN_REMOVED.
test_nerlworker_nif(_ModelId, _ModelType, _ModelArgs, _LayersSizes, _LayersTypes, _LayersFunctions, _LearningRate, _Epochs,
                    _OptimizerType, _OptimizerArgs, _LossMethod, _LossArgs, _DistributedSystemType, _DistributedSystemArgs) ->
    ?OPENNN_REMOVED.
remove_nerlworker_nif(_ModelId) -> ?OPENNN_REMOVED.
train_nif(_ModelId, _DataTensor, _Type) -> ?OPENNN_REMOVED.
predict_nif(_ModelId, _BatchTensor, _Type) -> ?OPENNN_REMOVED.
update_nerlworker_train_params_nif(_ModelId, _LearningRate, _Epochs, _OptimizerType, _OptimizerArgs, _LossMethod) -> ?OPENNN_REMOVED.
get_weights_nif(_ModelId) -> ?OPENNN_REMOVED.
set_weights_nif(_ModelId, _Weights, _Type) -> ?OPENNN_REMOVED.
get_param_count_nif(_ModelId) -> ?OPENNN_REMOVED.
call_to_get_weights(_ModelId) -> ?OPENNN_REMOVED.
call_to_set_weights(_ModelId, _WeightsWithType) -> ?OPENNN_REMOVED.
get_distributed_system_train_labels_count_nif(_ModelId) -> ?OPENNN_REMOVED.
get_active_models_ids_list() -> [].
