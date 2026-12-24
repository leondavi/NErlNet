%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Test double of a worker backend (nerlNIF / nerlTorchNIF): keeps model
%%% weights in a public ETS table keyed by ModelId and implements the weights
%%% API used by collaborative learning, plus a quadratic "training" step
%%% (gradient of 1/2 ||w - target||^2) for convergence tests.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedMockNif).
-author("David Leon").

-export([start/0, new_model/2, get_weights_nif/1, set_weights_nif/3, train_quadratic/3, values/1, count/2, counted/2]).

-define(TABLE, nerl_fed_mock_models).

%% @doc Create the model table (idempotent, owned by a long lived process).
start() ->
  case ets:whereis(?TABLE) of
    undefined ->
      Parent = self(),
      spawn(fun() ->
              ets:new(?TABLE, [named_table, public, set]),
              Parent ! table_ready,
              receive stop -> ok end
            end),
      receive table_ready -> ok end;
    _ -> ok
  end.

%% @doc New model initialized with a list of values (stored as float NerlTensor).
new_model(ModelId, Values) ->
  ets:insert(?TABLE, {ModelId, nerlFedTensor:from_list(Values, float)}),
  ok.

get_weights_nif(ModelId) ->
  case ets:lookup(?TABLE, ModelId) of
    [{_, W}] -> W;
    [] -> {error, no_model}
  end.

set_weights_nif(ModelId, Bin, Type) ->
  ets:insert(?TABLE, {ModelId, nerlFedTensor:convert({Bin, Type}, float)}),
  ok.

%% @doc One gradient step of 1/2 ||w - Target||^2: w <- w - Lr * (w - Target).
train_quadratic(ModelId, Target, Lr) ->
  W = nerlFedTensor:to_list(get_weights_nif(ModelId)),
  New = [X - Lr * (X - T) || {X, T} <- lists:zip(W, Target)],
  new_model(ModelId, New).

values(ModelId) -> nerlFedTensor:to_list(get_weights_nif(ModelId)).

%% @doc Counts an event of a model (e.g. backend calls) in the shared table.
count(Event, ModelId) ->
  ets:update_counter(?TABLE, {Event, ModelId}, 1, {{Event, ModelId}, 0}),
  ok.

%% @doc Times count(Event, ModelId) was called.
counted(Event, ModelId) ->
  case ets:lookup(?TABLE, {Event, ModelId}) of
    [{_, N}] -> N;
    [] -> 0
  end.
