%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Backend independent access to the weights of a worker model.
%%% The backend module (nerlTorchNIF for libtorch, nerlOnnxNIF for ONNX Runtime,
%%% or a test mock) is the worker's nif_module:
%%%   get_weights_nif(ModelId) -> {Binary, Type} | {error, Reason}
%%%   set_weights_nif(ModelId, Binary, Type) -> ok | {error, Reason}
%%%   train_accuracy_nif(ModelId) -> float() | undefined | {error, Reason}   (optional)
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedModel).
-author("David Leon").

-include("nerlFed.hrl").

-export([get_weights/2, set_weights/3, labels_count/2, train_accuracy/2]).

%% @doc Current weights of a model as a NerlTensor.
-spec get_weights(module(), term()) -> nerlFedTensor:nerltensor().
get_weights(Module, ModelId) ->
  case Module:get_weights_nif(ModelId) of
    {Bin, Type} when is_binary(Bin), is_atom(Type) -> {Bin, Type};
    Other -> erlang:error({nerlfed_model, {get_weights_failed, Module, ModelId, Other}})
  end.

%% @doc Replace the weights of a model.
-spec set_weights(module(), term(), nerlFedTensor:nerltensor()) -> ok.
set_weights(Module, ModelId, {Bin, Type}) ->
  case Module:set_weights_nif(ModelId, Bin, Type) of
    ok -> ok;
    Other -> erlang:error({nerlfed_model, {set_weights_failed, Module, ModelId, Other}})
  end.

%% @doc Per class training label counts if the backend reports them, else undefined
%% (used by the label_counts weighting).
-spec labels_count(module(), term()) -> [non_neg_integer()] | undefined.
labels_count(Module, ModelId) ->
  case erlang:function_exported(Module, get_distributed_system_train_labels_count_nif, 1) of
    false -> undefined;
    true ->
      try Module:get_distributed_system_train_labels_count_nif(ModelId) of
        Counts when is_list(Counts) -> [round(C) || C <- Counts, is_number(C)];
        {Bin, Type} when is_binary(Bin), is_atom(Type) -> [round(C) || C <- nerlFedTensor:to_list({Bin, Type})];
        _ -> undefined
      catch _:_ -> undefined
      end
  end.

%% @doc Accuracy of the forward pass of the last trained batch, in [0, 1], when the
%% backend reports it (classification), else undefined: a backend without the NIF,
%% a native library built before it (nif_library_not_loaded), an error or a value
%% out of range.
-spec train_accuracy(module(), term()) -> float() | undefined.
train_accuracy(Module, ModelId) ->
  case erlang:function_exported(Module, train_accuracy_nif, 1) of
    false -> undefined;
    true ->
      try Module:train_accuracy_nif(ModelId) of
        A when is_number(A), A >= 0, A =< 1 -> float(A);
        _ -> undefined
      catch _:_ -> undefined
      end
  end.
