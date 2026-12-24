%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Asynchronous buffered aggregation (FedBuff, Nguyen et al. 2022) with
%%% staleness weighting: the server side buffer of a federated collaboration
%%% with round.mode buffered (pure functions, owned by nerlFedServer).
%%%
%%% Clients never wait for a round: they send the delta of what they learned
%%% since their last update every local_steps batches, computed from the
%%% newest global model they hold (its version is the update's base version).
%%% The server adds every delta to a double precision accumulator as it
%%% arrives and aggregates as soon as the buffer holds updates of K distinct
%%% clients (K = min(round.buffer_size, active clients)):
%%%
%%%   s_i   = version - base_version_i                     (staleness)
%%%   Delta = 1/K' * sum_i (n_i / n_avg) * w(s_i) * delta_i
%%%   Mean  = global + eta * Delta
%%%
%%% K' = min(K, active clients) and n_avg = the mean sample weight of every
%%% update accepted so far: each update contributes in proportion to the
%%% samples it trained, whichever buffer it lands in, so a client that trains
%%% more samples (faster data) weighs more, like in FedAvg. With
%%% round.weighting uniform (n_i = 1) this is FedBuff's (1/K) sum_i w(s_i) delta_i.
%%%
%%% Mean goes through the strategy's aggregate_mean/4: FedAvg / FedProx take
%%% it as the new model (eta = strategy.params.server_lr, default 1.0, the
%%% FedBuff server learning rate); FedAvgM / FedAdam / FedYogi / FedAdagrad
%%% apply their server optimizer to the pseudo gradient Delta (eta = 1, their
%%% own server_lr scales the step). Like FedBuff, the staleness weights are
%%% not renormalized: stale updates move the model less, and a buffer flushed
%%% with fewer than K' updates makes a proportionally smaller step.
%%%
%%% Staleness weights w(s) (round.staleness_weighting, alpha, hinge b):
%%%   constant     1
%%%   polynomial   (1 + s)^-alpha                           (default, alpha 0.5)
%%%   hinge        1 when s =< b, else 1 / (1 + alpha (s - b))
%%% An update with s > round.max_staleness is dropped (counted, the sender
%%% gets the current model). An update of a newer version than the server's,
%%% a payload that does not decode to a delta of the model's dims, or a full
%%% model of an older version (the server keeps no old models) raises: the
%%% coordinator rejects it like any malformed update.
%%%
%%% Central differential privacy: every delta is clipped to clip_norm, the
%%% updates are weighted uniformly (times their staleness weight <= 1) with
%%% the fixed denominator max(updates, K), and N(0, (z C / denominator)^2) is
%%% added to Delta before eta scales it (sensitivity C / denominator).
%%%
%%% A client whose update is already buffered may send another one (a fast
%%% client): its deltas add up (each relative to the previous one sent), the
%%% buffer entry of the client is merged (merge/2) and K counts it once.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedBuffer).
-author("David Leon").

-include("nerlFed.hrl").

-export([new/1, add/5, ready/3, aggregate/5, reset/1, merge/2, staleness_weight/4, buffer_size/1]).

-record(fbuf, {
  k,                       % round.buffer_size
  max_staleness,           % updates older than this many versions are dropped
  weighting,               % staleness weighting: constant | polynomial | hinge
  alpha,                   % polynomial exponent / hinge slope
  hinge,                   % hinge threshold b
  sample_weighting,        % round.weighting (num_samples | uniform | label_counts)
  privacy,                 % #{mode, clip_norm, noise_multiplier}
  eta = 1.0,               % server learning rate applied to Delta
  acc,                     % nerlFedTensor accumulator (double) | undefined (created on the first add)
  seen_w = 0.0,            % sum of the sample weights of the accepted updates that trained samples
  seen = 0,                % their number (n_avg = seen_w / seen)
  count = 0,               % buffered updates (merged ones included)
  staleness_sum = 0,
  staleness_max = 0,
  dropped_stale = 0        % updates dropped as too stale since the last aggregation
}).

-opaque buffer() :: #fbuf{}.
-export_type([buffer/0]).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc Buffer of a normalized collaboration with round.mode buffered,
%% undefined in sync mode (the coordinator runs synchronous rounds).
-spec new(map()) -> buffer() | undefined.
new(#{round := Round = #{mode := buffered}, strategy := #{name := Strategy, params := Params}} = Collab) ->
  Eta = case Strategy of
          S when S =:= fedavg; S =:= fedprox -> float(maps:get(server_lr, Params, ?FL_DEFAULT_SERVER_LR));
          _ -> 1.0  % server optimizers: their own server_lr scales the step
        end,
  #fbuf{k = maps:get(buffer_size, Round, ?FL_DEFAULT_BUFFER_SIZE),
        max_staleness = maps:get(max_staleness, Round, ?FL_DEFAULT_MAX_STALENESS),
        weighting = maps:get(staleness_weighting, Round, ?FL_DEFAULT_STALENESS_WEIGHTING),
        alpha = float(maps:get(staleness_alpha, Round, ?FL_DEFAULT_STALENESS_ALPHA)),
        hinge = maps:get(staleness_hinge, Round, ?FL_DEFAULT_STALENESS_HINGE),
        sample_weighting = maps:get(weighting, Round, ?FL_DEFAULT_WEIGHTING),
        privacy = maps:get(privacy, Collab, #{mode => none}),
        eta = Eta};
new(_Collab) -> undefined.

%% @doc round.buffer_size (K).
-spec buffer_size(buffer()) -> pos_integer().
buffer_size(#fbuf{k = K}) -> K.

%% @doc Add an update (metadata U, payload from the network) to the buffer.
%% Version and Global are the server's current version and model.
%% Returns {ok, Buffer, Norm, Staleness} (Norm = L2 norm of the delta, before
%% clipping) or {stale, Staleness, Buffer} (dropped, counted). Raises on a
%% malformed update (see the module doc); the buffer is then unchanged.
-spec add(buffer(), #fl_update{}, tuple(), non_neg_integer(), nerlFedTensor:nerltensor()) ->
  {ok, buffer(), float(), non_neg_integer()} | {stale, non_neg_integer(), buffer()}.
add(B = #fbuf{}, U = #fl_update{base_version = BaseVersion}, Payload, Version, Global) ->
  (is_integer(BaseVersion) andalso BaseVersion >= 0 andalso BaseVersion =< Version) orelse
    erlang:error({nerlfed_buffer, {bad_base_version, BaseVersion, Version}}),
  Staleness = Version - BaseVersion,
  case Staleness > B#fbuf.max_staleness of
    true -> {stale, Staleness, B#fbuf{dropped_stale = B#fbuf.dropped_stale + 1}};
    false ->
      Delta = delta(Payload, BaseVersion, Version, Global),
      %% non-finite values raise here (native library) before they reach the accumulator
      Norm = nerlFedTensor:l2_norm(Delta),
      is_float(Norm) orelse erlang:error({nerlfed_buffer, {bad_norm, Norm}}),
      SW = staleness_weight(B#fbuf.weighting, B#fbuf.alpha, B#fbuf.hinge, Staleness),
      {Content, SampleW} =
        case central(B) of
          true ->
            {Clipped, _} = nerlFedPrivacy:clip(Delta, maps:get(clip_norm, B#fbuf.privacy)),
            {Clipped, 1.0};
          false ->
            [Raw] = nerlFedStrategy:update_weights([U], B#fbuf.sample_weighting),
            {Delta, max(Raw, ?FL_ACC_MIN_WEIGHT)}
        end,
      Acc0 = case B#fbuf.acc of
               undefined -> nerlFedTensor:acc_new(nerlFedTensor:dims(Global), double);
               A -> A
             end,
      {Acc, _} = nerlFedTensor:acc_add(Acc0, Content, SampleW * SW),
      %% an update without samples (a final update right after the last one) adds
      %% nothing and does not lower n_avg
      Trained = case SampleW > ?FL_ACC_MIN_WEIGHT of true -> 1; false -> 0 end,
      {ok, B#fbuf{acc = Acc, seen_w = B#fbuf.seen_w + Trained * SampleW, seen = B#fbuf.seen + Trained, count = B#fbuf.count + 1,
                  staleness_sum = B#fbuf.staleness_sum + Staleness,
                  staleness_max = max(B#fbuf.staleness_max, Staleness)}, Norm, Staleness}
  end.

%% @doc true when the buffer holds updates of enough distinct clients:
%% min(buffer_size, active clients) (a buffer larger than the number of
%% clients still aggregates once every active client reported).
-spec ready(buffer(), non_neg_integer(), non_neg_integer()) -> boolean().
ready(#fbuf{k = K}, BufferedClients, ActiveClients) ->
  BufferedClients > 0 andalso BufferedClients >= min(K, max(ActiveClients, 1)).

%% @doc Aggregate the buffer. Updates = the buffered #fl_update{} entries (one
%% per client, sorted); Ctx holds active_clients (K' = min(K, active clients)). Returns {ok, NewGlobal, Buffer, Strategy, Info} with an
%% emptied buffer, or {skip, Reason, Buffer, Strategy}. Info holds the strategy
%% details plus mode, buffer_size, buffered_updates, staleness_mean,
%% staleness_max and dropped_stale.
-spec aggregate(buffer(), [#fl_update{}], nerlFedTensor:nerltensor(), term(), map()) ->
  {ok, nerlFedTensor:nerltensor(), buffer(), term(), map()} | {skip, term(), buffer(), term()}.
aggregate(B = #fbuf{count = 0}, _Updates, _Global, Strategy, _Ctx) -> {skip, no_updates, B, Strategy};
aggregate(B = #fbuf{acc = Acc, count = Count, k = K, privacy = Privacy}, Updates, Global, Strategy, Ctx) ->
  Target = min(K, max(1, maps:get(active_clients, Ctx, K))),
  Delta = case central(B) of
            true ->
              Den = max(Count, K),
              %% secret noise seed (nerlFedPrivacy): the clipped average plus N(0, (z C / Den)^2)
              nerlFedPrivacy:central_noise(nerlFedTensor:acc_result(Acc, 1.0 / Den), Privacy, Den, nerlFedPrivacy:noise_seed());
            false -> nerlFedTensor:acc_result(Acc, 1.0 / (Target * n_avg(B)))
          end,
  Mean = nerlFedTensor:axpby(nerlFedTensor:convert(Global, double), Delta, 1.0, B#fbuf.eta),
  %% the noise is in Mean already: the strategy must not add central noise again
  Ctx1 = Ctx#{privacy => #{mode => none}, expected_clients => K},
  Stats = #{mode => buffered, buffer_size => K, buffered_updates => Count,
            staleness_mean => B#fbuf.staleness_sum / Count, staleness_max => B#fbuf.staleness_max,
            dropped_stale => B#fbuf.dropped_stale},
  case nerlFedStrategy:aggregate_mean(Updates, Mean, Global, Strategy, Ctx1) of
    {ok, NewGlobal, S1, Info} -> {ok, NewGlobal, reset(B), S1, maps:merge(Info, Stats)};
    {skip, Reason, S1} -> {skip, Reason, reset(B), S1}
  end.

%% @doc Empty buffer (the native accumulator keeps its memory).
-spec reset(buffer()) -> buffer().
reset(B = #fbuf{acc = Acc}) ->
  B#fbuf{acc = case Acc of undefined -> undefined; _ -> nerlFedTensor:acc_reset(Acc) end,
         count = 0, staleness_sum = 0, staleness_max = 0, dropped_stale = 0}.

%% @doc Buffer entry of a client that sent another update before the buffer
%% was aggregated: samples, steps and bytes add up, the latest loss and the
%% first global model loss are kept, the oldest base version (largest
%% staleness) and the largest update norm are reported.
-spec merge(#fl_update{}, #fl_update{}) -> #fl_update{}.
merge(Old = #fl_update{}, New = #fl_update{}) ->
  New#fl_update{n = Old#fl_update.n + New#fl_update.n,
                steps = Old#fl_update.steps + New#fl_update.steps,
                bytes = Old#fl_update.bytes + New#fl_update.bytes,
                loss = first_defined(New#fl_update.loss, Old#fl_update.loss),
                global_loss = first_defined(Old#fl_update.global_loss, New#fl_update.global_loss),
                final = Old#fl_update.final orelse New#fl_update.final,
                base_version = min(Old#fl_update.base_version, New#fl_update.base_version),
                norm = max_norm(Old#fl_update.norm, New#fl_update.norm)}.

%% @doc Staleness weight w(s) of an update s versions old.
-spec staleness_weight(constant | polynomial | hinge, float(), non_neg_integer(), non_neg_integer()) -> float().
staleness_weight(constant, _Alpha, _Hinge, _S) -> 1.0;
staleness_weight(polynomial, Alpha, _Hinge, S) -> math:pow(1.0 + S, -Alpha);
staleness_weight(hinge, _Alpha, Hinge, S) when S =< Hinge -> 1.0;
staleness_weight(hinge, Alpha, Hinge, S) -> 1.0 / (1.0 + Alpha * (S - Hinge)).

%%%===================================================================
%%% Internal
%%%===================================================================

%% mean sample weight of the updates that trained samples (none yet: every
%% update weighs the minimum weight, so they count equally)
n_avg(#fbuf{seen = 0}) -> ?FL_ACC_MIN_WEIGHT;
n_avg(#fbuf{seen = Seen, seen_w = SeenW}) -> SeenW / Seen.

central(#fbuf{privacy = #{mode := central}}) -> true;
central(_B) -> false.

%% the update's delta in double precision. Deltas refer to the model the
%% client last sent from (its base, any version up to the current one); a full
%% model can only be turned into a delta against the current global model.
delta(Payload, BaseVersion, Version, Global) ->
  case nerlFedPayload:kind(Payload) of
    delta -> ok;
    full when BaseVersion =:= Version -> ok;
    Kind -> erlang:error({nerlfed_buffer, {payload_needs_base_model, Kind, BaseVersion, Version}})
  end,
  G = nerlFedTensor:convert(Global, double),
  Weights = nerlFedPayload:unpack(Payload, G, double, Global),
  nerlFedTensor:dims(Weights) =:= nerlFedTensor:dims(Global) orelse
    erlang:error({nerlfed_buffer, {dims_mismatch, nerlFedTensor:dims(Weights), nerlFedTensor:dims(Global)}}),
  nerlFedTensor:sub(Weights, G).

first_defined(undefined, B) -> B;
first_defined(A, _B) -> A.

max_norm(A, B) when is_number(A), is_number(B) -> max(A, B);
max_norm(A, _B) when is_number(A) -> A;
max_norm(_A, B) -> B.
