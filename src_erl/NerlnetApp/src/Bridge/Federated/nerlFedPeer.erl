%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Gossip / decentralized SGD peer (paradigm "gossip"): a distributed
%%% behaviour controller for workerGeneric. There is no server: every
%%% topology.mix_every_steps local batches a peer
%%%   1. sends its current weights to its neighbours  {fl_gossip, Token, Peer, Step, Payload}
%%%   2. mixes its model with the latest model received from each neighbour,
%%%      x_i <- w_ii x_i + sum_j w_ij x_j  (Metropolis-Hastings weights, doubly
%%%      stochastic - see nerlFedConfig:metropolis_weights/2); the weight of a
%%%      neighbour that sent nothing since the last mix stays with the peer.
%%% Mixing is asynchronous (no barrier), so slow peers never block fast ones
%%% (Lian et al. 2017, D-PSGD; Koloskova et al. 2020).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedPeer).
-author("David Leon").

-export([controller/2, mix/3]).

-include("../../nerl_tools.hrl").
-include("../Common/workerDefinitions.hrl").
-include("nerlFed.hrl").

-define(PEER_KEY, nerl_fed_peer).

controller(FuncName, {GenWorkerEts, WorkerData}) ->
  case FuncName of
    init       -> init(GenWorkerEts, WorkerData);
    post_train -> post_train(GenWorkerEts);
    pre_idle   -> pre_idle(WorkerData);
    fl         -> fl(GenWorkerEts, WorkerData);
    _Other     -> ok
  end.

%% WorkerData = {peer, #{neighbours, weights}, Collab, WorkerName}
init(_GenWorkerEts, {peer, #{neighbours := Neighbours, weights := Weights}, Collab, WorkerName}) ->
  put(?PEER_KEY, #{name => WorkerName,
                   token => maps:get(token, Collab),
                   neighbours => Neighbours,
                   weights => Weights,
                   mix_every => maps:get(mix_every_steps, maps:get(topology, Collab)),
                   uplink => maps:get(uplink, maps:get(compression, Collab)),
                   steps => 0,
                   latest => #{}}),
  ?LOG_INFO("~p is a gossip peer of ~s, neighbours ~p", [WorkerName, maps:get(name, Collab), Neighbours]),
  ok.

post_train(GenWorkerEts) ->
  P = #{steps := Steps, mix_every := Every} = get(?PEER_KEY),
  Steps1 = Steps + 1,
  case Steps1 rem Every of
    0 ->
      {Module, ModelId} = model(GenWorkerEts),
      Own = nerlFedModel:get_weights(Module, ModelId),
      send_to_neighbours(GenWorkerEts, P, Steps1, Own),
      Mixed = mix(Own, maps:get(latest, P), maps:get(weights, P)),
      nerlFedModel:set_weights(Module, ModelId, Mixed),
      put(?PEER_KEY, P#{steps => Steps1, latest => #{}});
    _ ->
      put(?PEER_KEY, P#{steps => Steps1})
  end,
  train.

pre_idle(train) ->
  put(?PEER_KEY, (get(?PEER_KEY))#{latest => #{}, steps => 0}),
  ok;
pre_idle(_Data) -> ok.

%% a neighbour model: kept until the next mix (models are applied between batches)
fl(GenWorkerEts, {?FL_GOSSIP, Token, Peer, _Step, Payload}) ->
  P = #{token := MyToken, neighbours := Neighbours, latest := Latest} = get(?PEER_KEY),
  case Token =:= MyToken andalso lists:member(Peer, Neighbours) of
    true ->
      {Module, ModelId} = model(GenWorkerEts),
      {Type, Dims} = model_shape(Module, ModelId),
      %% remote input: a payload that does not unpack to a model of this peer's
      %% dims is ignored (mixed in, it would raise and end the worker)
      try
        sparse_dims(Payload, Dims),
        Model = nerlFedPayload:unpack(Payload, undefined, Type),
        case nerlFedTensor:dims(Model) of
          Dims -> Model;
          Other -> erlang:error({dims_mismatch, Other, Dims})
        end
      of
        Accepted -> put(?PEER_KEY, P#{latest => maps:put(Peer, Accepted, Latest)})
      catch Class:Reason ->
        ?LOG_WARNING("gossip peer ~p ignored a malformed model from ~p: ~p:~P", [maps:get(name, P), Peer, Class, Reason, 10])
      end;
    false ->
      ?LOG_WARNING("gossip peer ~p ignored a model from ~p", [maps:get(name, P), Peer])
  end,
  ok;
fl(_GenWorkerEts, _Msg) -> ok.

%% @doc Metropolis mixing: Own * (w_self + weights of silent neighbours) + sum_j w_j * X_j.
-spec mix(nerlFedTensor:nerltensor(), #{atom() => nerlFedTensor:nerltensor()}, #{atom() => float()}) -> nerlFedTensor:nerltensor().
mix(Own = {_, Type}, Received, Weights) ->
  Neighbours = [{Peer, W} || {Peer, W} <- maps:to_list(Weights), maps:is_key(Peer, Received)],
  SelfWeight = 1.0 - lists:sum([W || {_, W} <- Neighbours]),
  nerlFedTensor:weighted_sum([Own | [maps:get(Peer, Received) || {Peer, _} <- Neighbours]],
                             [SelfWeight | [W || {_, W} <- Neighbours]], Type).

%%%===================================================================
%%% Internal
%%%===================================================================

send_to_neighbours(GenWorkerEts, #{name := Name, token := Token, neighbours := Neighbours, uplink := Codec}, Step, Own) ->
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  StatsEts = ets:lookup_element(GenWorkerEts, worker_stats_ets, ?ETS_KEYVAL_VAL_IDX),
  Payload = nerlFedPayload:pack(Own, undefined, Codec, false),
  w2wCom:multicast_fl(ClientPid, StatsEts, Name, Neighbours, {?FL_GOSSIP, Token, Name, Step, Payload}).

model(GenWorkerEts) ->
  {ets:lookup_element(GenWorkerEts, nif_module, ?ETS_KEYVAL_VAL_IDX),
   ets:lookup_element(GenWorkerEts, model_id, ?ETS_KEYVAL_VAL_IDX)}.

%% {weights type, dims} of the model (cached): a neighbour model must match them
model_shape(Module, ModelId) ->
  case get(nerl_fed_peer_shape) of
    undefined ->
      Weights = {_, Type} = nerlFedModel:get_weights(Module, ModelId),
      Shape = {Type, nerlFedTensor:dims(Weights)},
      put(nerl_fed_peer_shape, Shape),
      Shape;
    Shape -> Shape
  end.

%% a sparse payload is densified to the dims it declares: they must be the model's
sparse_dims({quant, sparse, {_Kind, {_Idx, _Vals, Dims}}}, Dims) -> ok;
sparse_dims({quant, sparse, {_Kind, {_Idx, _Vals, Other}}}, Dims) -> erlang:error({sparse_dims_mismatch, Other, Dims});
sparse_dims(_Payload, _Dims) -> ok.
