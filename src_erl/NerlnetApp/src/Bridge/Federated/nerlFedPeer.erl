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
%%%
%%% Every mix is reported to the apiServer (/gossipMix, through the client):
%%% the neighbours mixed and the consensus distance ||x_i - mean_j x_j||, the
%%% L2 distance between the peer's model before the mix and the average of
%%% the neighbour models it mixed (null when no neighbour model arrived).
%%%
%%% Final consensus (topology.final_consensus "average"): when the last data
%%% stream of a peer ends, the peer runs R synchronous Metropolis rounds with
%%% its neighbours ({fl_gossip_consensus, Token, Peer, Round, Payload}), then
%%% the first peer of roles.peers (the leader) floods its model
%%% ({fl_gossip_agree, Token, Leader, Sender, Payload}, lossless) so every peer
%%% ends the phase with the same model. x^R - avg = (W - J/n)^R (x^0 - avg), so
%%% R is the smallest number of rounds with ||(W - J/n)^R||_F < consensus_tol
%%% (at most consensus_max_rounds), computed by every peer from the shared
%%% topology: the disagreement of the peers shrinks by consensus_tol before the
%%% leader's model is adopted. A peer whose streams have ended (or that got no
%%% data) joins the consensus when the first consensus message reaches it; a
%%% peer with data holds a virtual stream on its client from its first stream
%%% until the consensus ends, so the phase ends after it. A neighbour that sends
%%% nothing for consensus_timeout_ms is mixed without (its weight stays with
%%% the peer) and no longer waited for.
%%%
%%% A late peer (its data ends after its neighbours finished the consensus
%%% without it: the leader's model is already there when its consensus starts)
%%% also adopts the leader's model, so every peer still ends identical; its
%%% final record says so (late: true, late_batches: the batches it trained
%%% after the leader's model arrived, whose training is discarded) and a
%%% warning names it. agreed: true means "ended on the leader's model"; only
%%% peers with late: false took part in the averaging rounds.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedPeer).
-author("David Leon").

-export([controller/2, mix/3, consensus_distance/2, consensus_rounds/3]).

-include("../../nerl_tools.hrl").
-include("../Common/workerDefinitions.hrl").
-include("nerlFed.hrl").

-define(PEER_KEY, nerl_fed_peer).
-define(SHAPE_KEY, nerl_fed_peer_shape).
-define(CONSENSUS_TIMER, consensus).

controller(FuncName, {GenWorkerEts, WorkerData}) ->
  case FuncName of
    init         -> init(GenWorkerEts, WorkerData);
    post_idle    -> post_idle(WorkerData);
    post_train   -> post_train(GenWorkerEts);
    pre_idle     -> pre_idle(GenWorkerEts, WorkerData);
    start_stream -> start_stream(GenWorkerEts, WorkerData);
    end_stream   -> end_stream(GenWorkerEts, WorkerData);
    fl           -> fl(GenWorkerEts, WorkerData);
    fl_timeout   -> fl_timeout(GenWorkerEts, WorkerData);
    _Other       -> ok
  end.

%% WorkerData = {peer, #{neighbours, weights}, Collab, WorkerName}
init(_GenWorkerEts, {peer, #{neighbours := Neighbours, weights := Weights}, Collab, WorkerName}) ->
  Topo = maps:get(topology, Collab),
  put(?PEER_KEY, reset_consensus(#{name => WorkerName,
                                   token => maps:get(token, Collab),
                                   collab => Collab,
                                   neighbours => Neighbours,
                                   weights => Weights,
                                   mix_every => maps:get(mix_every_steps, Topo),
                                   uplink => maps:get(uplink, maps:get(compression, Collab)),
                                   final_consensus => maps:get(final_consensus, Topo, ?FL_DEFAULT_FINAL_CONSENSUS),
                                   steps => 0,
                                   mixes => 0,
                                   busy => false,
                                   latest => #{}})),
  ?LOG_INFO("~p is a gossip peer of ~s, neighbours ~p", [WorkerName, maps:get(name, Collab), Neighbours]),
  ok.

%% a new training phase: a consensus left over from the previous phase is dropped
post_idle(train) ->
  P = get(?PEER_KEY),
  put(?PEER_KEY, reset_consensus(P#{latest => #{}, steps => 0})),   % a pending timer becomes stale
  ok;
post_idle(_Phase) -> ok.

post_train(GenWorkerEts) ->
  P = #{steps := Steps, mix_every := Every} = count_late_batch(get(?PEER_KEY)),
  Steps1 = Steps + 1,
  case Steps1 rem Every =:= 0 andalso maps:get(cstate, P) =:= idle of
    true ->
      {Module, ModelId} = model(GenWorkerEts),
      Own = nerlFedModel:get_weights(Module, ModelId),
      send_to_neighbours(GenWorkerEts, P, Steps1, Own),
      Latest = maps:get(latest, P),
      Mixed = mix(Own, Latest, maps:get(weights, P)),
      nerlFedModel:set_weights(Module, ModelId, Mixed),
      Mixes = maps:get(mixes, P) + 1,
      report(GenWorkerEts, P, #{kind => mix, step => Steps1, mix => Mixes,
                                mixed => lists:sort(maps:keys(Latest)),
                                consensus_distance => consensus_distance(Own, maps:values(Latest))}),
      put(?PEER_KEY, P#{steps => Steps1, mixes => Mixes, latest => #{}});
    false ->
      put(?PEER_KEY, P#{steps => Steps1})
  end,
  train.

%% leaving a training phase: the asynchronous state is reset; a consensus still
%% running (this peer answers its neighbours after its own data ended) continues,
%% the virtual stream of this peer is released
pre_idle(GenWorkerEts, train) ->
  P = get(?PEER_KEY),
  put(?PEER_KEY, release(GenWorkerEts, P#{latest => #{}, steps => 0})),
  ok;
pre_idle(_GenWorkerEts, _Data) -> ok.

%% the first data stream of a training phase: with a final consensus the peer
%% holds a virtual stream on its client until the consensus ends
start_stream(GenWorkerEts, [_SourceName, train]) ->
  P = get(?PEER_KEY),
  case maps:get(final_consensus, P) =:= average andalso not maps:get(busy, P) andalso maps:get(cstate, P) =:= idle of
    true ->
      client_cast(GenWorkerEts, {start_stream, {worker, maps:get(name, P), stream_target(P)}}),
      put(?PEER_KEY, P#{busy => true});
    false -> ok
  end,
  ok;
start_stream(_GenWorkerEts, _Data) -> ok.

%% the last data stream ended: the final consensus starts (the worker waits for it)
end_stream(GenWorkerEts, [_SourceName, ModelPhase]) when ModelPhase =/= predict ->
  P = get(?PEER_KEY),
  ActiveStreams = ets:lookup_element(GenWorkerEts, active_streams, ?ETS_KEYVAL_VAL_IDX),
  case maps:get(final_consensus, P) =:= average andalso ActiveStreams =:= [] andalso maps:get(cstate, P) =:= idle of
    true -> start_consensus(GenWorkerEts, P#{blocking => true});
    false -> ok
  end;
end_stream(_GenWorkerEts, _Data) -> ok.

%% a neighbour model: kept until the next mix (models are applied between batches)
fl(GenWorkerEts, {?FL_GOSSIP, Token, Peer, _Step, Payload}) ->
  P = #{latest := Latest} = get(?PEER_KEY),
  case from_neighbour(P, Token, Peer) of
    true ->
      case accept_model(GenWorkerEts, P, Peer, Payload) of
        {ok, Model} -> put(?PEER_KEY, P#{latest => maps:put(Peer, Model, Latest)});
        error -> ok
      end;
    false ->
      ?LOG_WARNING("gossip peer ~p ignored a model from ~p", [maps:get(name, P), Peer])
  end,
  ok;
%% a consensus round model of a neighbour (stored by round: a neighbour may be one round ahead)
fl(GenWorkerEts, {?FL_GOSSIP_CONSENSUS, Token, Peer, Round, Payload}) when is_integer(Round), Round >= 1 ->
  P = get(?PEER_KEY),
  %% a model of a round this peer already mixed (it arrived after a timeout advanced the round) is
  %% never read again: dropped before decoding instead of kept in the inbox until the consensus ends
  case from_neighbour(P, Token, Peer) andalso maps:get(final_consensus, P) =:= average andalso
         maps:get(cstate, P) =/= done andalso not past_round(P, Round) andalso accept_model(GenWorkerEts, P, Peer, Payload) of
    {ok, Model} ->
      Inbox = maps:get(inbox, P),
      P1 = P#{inbox => Inbox#{Round => maps:put(Peer, Model, maps:get(Round, Inbox, #{}))}},
      case maps:get(cstate, P1) of
        %% joins the consensus of its neighbours once its own data has ended (or it had
        %% none); not in a prediction phase (the training phase is over)
        idle ->
          case ets:lookup_element(GenWorkerEts, active_streams, ?ETS_KEYVAL_VAL_IDX) =:= [] andalso get(phase) =/= predict of
            true -> start_consensus(GenWorkerEts, P1#{blocking => false});
            false -> put(?PEER_KEY, P1), ok
          end;
        _ -> advance(GenWorkerEts, P1)
      end;
    _ -> ok
  end;
%% the leader's model: adopted and forwarded to the neighbours that did not send it
fl(GenWorkerEts, {?FL_GOSSIP_AGREE, Token, Leader, Sender, Payload}) ->
  P = get(?PEER_KEY),
  case from_neighbour(P, Token, Sender) andalso Leader =:= leader(P) andalso maps:get(final_consensus, P) =:= average andalso
         maps:get(cstate, P) =/= done andalso maps:get(agree, P) =:= undefined andalso
         accept_model(GenWorkerEts, P, Sender, Payload) of
    {ok, Model} -> advance(GenWorkerEts, P#{agree => {Sender, Model}});
    _ -> ok
  end;
fl(_GenWorkerEts, _Msg) -> ok.

fl_timeout(GenWorkerEts, {fl_timer, ?CONSENSUS_TIMER, Ref}) ->
  P = get(?PEER_KEY),
  case maps:get(timer, P) of
    Ref ->
      case maps:get(cstate, P) of
        {round, K} ->
          Missing = maps:get(neighbours, P) -- maps:keys(maps:get(K, maps:get(inbox, P), #{})),
          ?LOG_WARNING("gossip peer ~p: no consensus round ~p model from ~p in time, mixing without",
                       [maps:get(name, P), K, Missing]),
          advance(GenWorkerEts, P#{timer => undefined, absent => lists:usort(maps:get(absent, P) ++ Missing),
                                   timeouts => maps:get(timeouts, P) + 1, force => true});
        agree ->
          ?LOG_WARNING("gossip peer ~p: the model of the leader ~p did not arrive in time, keeping its own",
                       [maps:get(name, P), leader(P)]),
          finish(GenWorkerEts, P#{timer => undefined, timeouts => maps:get(timeouts, P) + 1}, false);
        _ -> ok
      end;
    _ -> ok % stale timer
  end;
fl_timeout(_GenWorkerEts, _Timer) -> ok.

%% @doc Metropolis mixing: Own * (w_self + weights of silent neighbours) + sum_j w_j * X_j.
-spec mix(nerlFedTensor:nerltensor(), #{atom() => nerlFedTensor:nerltensor()}, #{atom() => float()}) -> nerlFedTensor:nerltensor().
mix(Own = {_, Type}, Received, Weights) ->
  Neighbours = [{Peer, W} || {Peer, W} <- maps:to_list(Weights), maps:is_key(Peer, Received)],
  SelfWeight = 1.0 - lists:sum([W || {_, W} <- Neighbours]),
  nerlFedTensor:weighted_sum([Own | [maps:get(Peer, Received) || {Peer, _} <- Neighbours]],
                             [SelfWeight | [W || {_, W} <- Neighbours]], Type).

%% @doc Consensus distance of a peer: ||x_i - mean_j x_j|| (L2) between its model
%% and the average of the neighbour models; null without neighbour models.
-spec consensus_distance(nerlFedTensor:nerltensor(), [nerlFedTensor:nerltensor()]) -> float() | null.
consensus_distance(_Own, []) -> null;
consensus_distance(Own = {_, Type}, Models) ->
  N = length(Models),
  Mean = nerlFedTensor:weighted_sum(Models, lists:duplicate(N, 1.0 / N), Type),
  float(nerlFedTensor:distance(Own, Mean)).

%% @doc Synchronous Metropolis rounds of the final consensus of a gossip
%% collaboration: the smallest R with ||(W - J/n)^R||_F < Tol, at most MaxRounds
%% (W: the Metropolis matrix of the topology, J/n: exact averaging). Every
%% peer computes the same R from the shared configuration (cached per node).
-spec consensus_rounds(map(), float(), pos_integer()) -> pos_integer().
consensus_rounds(Collab = #{roles := #{peers := Peers}, topology := Topo}, Tol, MaxRounds) ->
  Key = {?MODULE, consensus_rounds, erlang:phash2({Peers, maps:with([graph, degree, connections], Topo), Tol, MaxRounds})},
  case persistent_term:get(Key, undefined) of
    undefined ->
      R = rounds_for(deviation_matrix(Peers, Collab), Tol, MaxRounds),
      persistent_term:put(Key, R),
      R;
    R -> R
  end.

%%%===================================================================
%%% Final consensus
%%%===================================================================

reset_consensus(P) ->
  P#{cstate => idle, inbox => #{}, agree => undefined, absent => [], timeouts => 0, timer => undefined,
     rounds => undefined, blocking => false, force => false, distances => [], late => false, late_batches => 0}.

start_consensus(GenWorkerEts, P0) ->
  Collab = maps:get(collab, P0),
  %% the neighbours already finished without this peer: the leader's model is here
  Late = maps:get(agree, P0) =/= undefined,
  Topo = maps:get(topology, Collab),
  Rounds = consensus_rounds(Collab, maps:get(consensus_tol, Topo, ?FL_DEFAULT_CONSENSUS_TOL),
                            maps:get(consensus_max_rounds, Topo, ?FL_DEFAULT_CONSENSUS_MAX_ROUNDS)),
  ?LOG_INFO("gossip peer ~p starts the final consensus (~p rounds, leader ~p)", [maps:get(name, P0), Rounds, leader(P0)]),
  P = P0#{rounds => Rounds, latest => #{}, late => Late},
  begin_round(GenWorkerEts, P, 1).

%% a batch trained after the leader's model of a final consensus arrived (this
%% peer's data had not ended yet): its training is discarded when the model is adopted
count_late_batch(P = #{cstate := idle, agree := {_, _}}) -> P#{late_batches => maps:get(late_batches, P) + 1};
count_late_batch(P) -> P.

%% sends this peer's model of round K (the model after K - 1 mixes) and waits for its neighbours'
begin_round(GenWorkerEts, P, K) ->
  {Module, ModelId} = model(GenWorkerEts),
  Own = nerlFedModel:get_weights(Module, ModelId),
  #{name := Name, token := Token, neighbours := Neighbours, uplink := Codec} = P,
  %% the uplink codec of the gossip messages (the agree step is lossless)
  Payload = nerlFedPayload:pack(Own, undefined, Codec, false),
  multicast(GenWorkerEts, P, Neighbours, {?FL_GOSSIP_CONSENSUS, Token, Name, K, Payload}),
  advance(GenWorkerEts, arm_timer(P#{cstate => {round, K}, force => false})).

%% true for a consensus round this peer has already mixed (all of them once it waits for the leader)
past_round(#{cstate := {round, K}}, Round) -> Round < K;
past_round(#{cstate := agree}, _Round) -> true;
past_round(_P, _Round) -> false.

%% makes every step whose messages are there: mixes complete rounds, adopts the
%% leader's model; returns the worker directive (fl_sync while a blocking peer waits)
advance(GenWorkerEts, P = #{cstate := {round, K}}) ->
  Inbox = maps:get(inbox, P),
  Received = maps:get(K, Inbox, #{}),
  Waiting = (maps:get(neighbours, P) -- maps:get(absent, P)) -- maps:keys(Received),
  case Waiting =:= [] orelse maps:get(force, P) of
    false -> wait(P);
    true ->
      {Module, ModelId} = model(GenWorkerEts),
      Own = nerlFedModel:get_weights(Module, ModelId),
      %% models of neighbours that timed out but arrived anyway are mixed in too
      nerlFedModel:set_weights(Module, ModelId, mix(Own, Received, maps:get(weights, P))),
      Distance = consensus_distance(Own, maps:values(Received)),
      report(GenWorkerEts, P, #{kind => consensus, round => K, rounds => maps:get(rounds, P),
                                mixed => lists:sort(maps:keys(Received)), consensus_distance => Distance}),
      P1 = P#{inbox => maps:remove(K, Inbox), distances => [Distance | maps:get(distances, P)]},
      case K < maps:get(rounds, P) of
        true -> begin_round(GenWorkerEts, P1, K + 1);
        false -> agree_step(GenWorkerEts, P1)
      end
  end;
advance(GenWorkerEts, P = #{cstate := agree, agree := {Sender, Model}}) ->
  {Module, ModelId} = model(GenWorkerEts),
  nerlFedModel:set_weights(Module, ModelId, Model),
  forward_agree(GenWorkerEts, P, maps:get(neighbours, P) -- [Sender], Model),
  finish(GenWorkerEts, P, true);
advance(_GenWorkerEts, P) ->
  wait(P).   % idle (stored for later), agree without the leader's model yet

%% after the last round: the leader floods its model, the others wait for it
agree_step(GenWorkerEts, P) ->
  case leader(P) =:= maps:get(name, P) of
    true ->
      {Module, ModelId} = model(GenWorkerEts),
      forward_agree(GenWorkerEts, P, maps:get(neighbours, P), nerlFedModel:get_weights(Module, ModelId)),
      finish(GenWorkerEts, P, true);
    false -> advance(GenWorkerEts, arm_timer(P#{cstate => agree}))
  end.

forward_agree(_GenWorkerEts, _P, [], _Model) -> ok;
forward_agree(GenWorkerEts, P = #{name := Name, token := Token}, To, Model) ->
  multicast(GenWorkerEts, P, To, {?FL_GOSSIP_AGREE, Token, leader(P), Name, nerlFedPayload:pack(Model, undefined, none, false)}).

finish(GenWorkerEts, P, Agreed) ->
  Late = maps:get(late, P),
  case Late of
    true -> ?LOG_WARNING("gossip peer ~p ended its data after its neighbours finished the final consensus: it adopts "
                         "the leader's model and discards the training of ~p batches after that model arrived",
                         [maps:get(name, P), maps:get(late_batches, P)]);
    false -> ok
  end,
  report(GenWorkerEts, P, #{kind => final, rounds => maps:get(rounds, P), agreed => Agreed, leader => leader(P),
                            timeouts => maps:get(timeouts, P), late => Late, late_batches => maps:get(late_batches, P),
                            consensus_distance => case maps:get(distances, P) of [D | _] -> D; [] -> null end}),
  ?LOG_INFO("gossip peer ~p ended the final consensus (agreed: ~p)", [maps:get(name, P), Agreed]),
  P1 = release(GenWorkerEts, P#{cstate => done, inbox => #{}, agree => undefined, timer => undefined}),
  put(?PEER_KEY, P1),
  case maps:get(blocking, P) of
    true -> resume;
    false -> ok
  end.

wait(P = #{blocking := true}) -> put(?PEER_KEY, P), ?WORKER_STATE_FL_SYNC;
wait(P) -> put(?PEER_KEY, P), ok.

%% the virtual stream of this peer ends (the client may end the phase)
release(GenWorkerEts, P = #{busy := true}) ->
  client_cast(GenWorkerEts, {stream_ended, {maps:get(name, P), stream_target(P)}}),
  P#{busy => false};
release(_GenWorkerEts, P) -> P.

leader(#{collab := Collab, name := Name}) ->
  case maps:get(roles, Collab, #{}) of
    #{peers := [First | _]} -> First;
    _ -> Name
  end.

arm_timer(P) ->
  Ref = make_ref(),
  Topo = maps:get(topology, maps:get(collab, P)),
  erlang:send_after(maps:get(consensus_timeout_ms, Topo, ?FL_DEFAULT_CONSENSUS_TIMEOUT_MS), self(),
                    ?FL_TIMER_MSG(?CONSENSUS_TIMER, Ref)),
  P#{timer => Ref}.

%% W - J/n of the peers' Metropolis weights (rows in roles.peers order)
deviation_matrix(Peers, Collab) ->
  N = length(Peers),
  Inv = 1.0 / N,
  [begin
     Ws = nerlFedConfig:metropolis_weights(I, Collab),
     [maps:get(J, Ws, 0.0) - Inv || J <- Peers]
   end || I <- Peers].

%% smallest R in [1, Max] with ||M^R||_F < Tol (Max when none): powers of two by
%% squaring, then a binary search below the first power that is small enough
rounds_for(M, Tol, Max) ->
  case frobenius(M) < Tol of
    true -> 1;
    false -> doubling(M, 1, [{1, M}], Tol, Max)
  end.

doubling(_Pow, E, _Pows, _Tol, Max) when E >= Max -> Max;
doubling(Pow, E, Pows, Tol, Max) ->
  Sq = matmul(Pow, Pow),
  E2 = 2 * E,
  case frobenius(Sq) < Tol of
    true -> min(Max, search(Pow, E, tl_powers(Pows), Tol));
    false -> doubling(Sq, E2, [{E2, Sq} | Pows], Tol, Max)
  end.

%% the powers below the current one, largest first
tl_powers([_Current | Lower]) -> Lower.

%% A = M^Lo with ||A||_F >= Tol and ||M^(2 Lo)||_F < Tol: adds the lower powers
%% that keep the norm >= Tol; the answer is one round more
search(_A, Lo, [], _Tol) -> Lo + 1;
search(A, Lo, [{E, Pow} | Lower], Tol) ->
  B = matmul(A, Pow),
  case frobenius(B) >= Tol of
    true -> search(B, Lo + E, Lower, Tol);
    false -> search(A, Lo, Lower, Tol)
  end.

matmul(A, B) ->
  Bt = transpose(B),
  [[dot(Row, Col) || Col <- Bt] || Row <- A].

transpose([[] | _]) -> [];
transpose(M) -> [[H || [H | _] <- M] | transpose([T || [_ | T] <- M])].

dot(Xs, Ys) -> dot(Xs, Ys, 0.0).
dot([X | Xs], [Y | Ys], Acc) -> dot(Xs, Ys, Acc + X * Y);
dot([], [], Acc) -> Acc.

frobenius(M) -> math:sqrt(lists:sum([X * X || Row <- M, X <- Row])).

%%%===================================================================
%%% Internal
%%%===================================================================

from_neighbour(#{token := MyToken, neighbours := Neighbours}, Token, Peer) ->
  Token =:= MyToken andalso lists:member(Peer, Neighbours).

%% remote input: a payload that does not unpack to a model of this peer's dims
%% is ignored (mixed in, it would raise and end the worker)
accept_model(GenWorkerEts, P, Peer, Payload) ->
  {Module, ModelId} = model(GenWorkerEts),
  {Type, Dims} = model_shape(Module, ModelId),
  try
    sparse_dims(Payload, Dims),
    Model = nerlFedPayload:unpack(Payload, undefined, Type),
    case nerlFedTensor:dims(Model) of
      Dims -> Model;
      Other -> erlang:error({dims_mismatch, Other, Dims})
    end
  of
    Accepted -> {ok, Accepted}
  catch Class:Reason ->
    ?LOG_WARNING("gossip peer ~p ignored a malformed model from ~p: ~p:~P", [maps:get(name, P), Peer, Class, Reason, 10]),
    error
  end.

send_to_neighbours(GenWorkerEts, P = #{name := Name, token := Token, neighbours := Neighbours, uplink := Codec}, Step, Own) ->
  Payload = nerlFedPayload:pack(Own, undefined, Codec, false),
  multicast(GenWorkerEts, P, Neighbours, {?FL_GOSSIP, Token, Name, Step, Payload}).

multicast(GenWorkerEts, #{name := Name}, To, Msg) ->
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  StatsEts = ets:lookup_element(GenWorkerEts, worker_stats_ets, ?ETS_KEYVAL_VAL_IDX),
  w2wCom:multicast_fl(ClientPid, StatsEts, Name, To, Msg).

client_cast(GenWorkerEts, Msg) ->
  gen_statem:cast(ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX), Msg).

stream_target(#{collab := Collab}) -> {collaboration, list_to_atom(maps:get(name, Collab))}.

%% per mix record -> apiServer (/gossipMix) through the client
report(GenWorkerEts, P = #{name := Name, neighbours := Neighbours, collab := Collab}, Fields) ->
  %% a mix / consensus round names the neighbours mixed and the silent ones (not a final record)
  MixFields = case maps:find(mixed, Fields) of
                {ok, Mixed} -> #{num_mixed => length(Mixed), silent => Neighbours -- Mixed};
                error -> #{}
              end,
  Record = maps:merge(maps:merge(#{collaboration => list_to_binary(maps:get(name, Collab)),
                                   peer => Name,
                                   t_us => erlang:system_time(microsecond),
                                   neighbours => Neighbours,
                                   final_consensus => maps:get(final_consensus, P)},
                                 MixFields),
                      Fields),
  client_cast(GenWorkerEts, {fl_gossip_report, Record}).

model(GenWorkerEts) ->
  {ets:lookup_element(GenWorkerEts, nif_module, ?ETS_KEYVAL_VAL_IDX),
   ets:lookup_element(GenWorkerEts, model_id, ?ETS_KEYVAL_VAL_IDX)}.

%% {weights type, dims} of the model (cached): a neighbour model must match them
model_shape(Module, ModelId) ->
  case get(?SHAPE_KEY) of
    undefined ->
      Weights = {_, Type} = nerlFedModel:get_weights(Module, ModelId),
      Shape = {Type, nerlFedTensor:dims(Weights)},
      put(?SHAPE_KEY, Shape),
      Shape;
    Shape -> Shape
  end.

%% a sparse payload is densified to the dims it declares: they must be the model's
sparse_dims({quant, sparse, {_Kind, {_Idx, _Vals, Dims}}}, Dims) -> ok;
sparse_dims({quant, sparse, {_Kind, {_Idx, _Vals, Other}}}, Dims) -> erlang:error({sparse_dims_mismatch, Other, Dims});
sparse_dims(_Payload, _Dims) -> ok.
