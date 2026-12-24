%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Aggregation strategy behaviour and dispatcher.
%%%
%%% A strategy module implements:
%%%   init(Params, Ctx) -> State
%%%   aggregate(Updates, Global, State, Ctx) ->
%%%       {ok, NewGlobal, NewState, Info} | {skip, Reason, NewState}
%%% and optionally:
%%%   aggregate_mean(Mean, Global, State, Ctx) ->
%%%       {ok, NewGlobal, NewState, Info} | {skip, Reason, NewState}
%%%       (linear strategies: the new model only depends on the weighted mean of
%%%       the client models, so the server aggregates by streaming - every update
%%%       is added to an accumulator when it arrives, memory O(model))
%%%   configure_round(Round, Available, State) -> {Selected, NewState}
%%%   client_update(Weights, Base, Cfg, Ctx) -> Weights      (client side hook)
%%%   on_global(Global, State, Ctx) -> NewState              (after commit)
%%%
%%% Updates are #fl_update{} records with reconstructed full weights.
%%% Ctx = #{round, weighting, privacy, seed, fraction, expected_clients, type}.
%%% The dispatcher adds what is common to every strategy: update weights
%%% (num_samples | uniform | label_counts), central differential privacy
%%% (clip before, noise after) and per client update norms (observability).
%%% Central DP: linear strategies (aggregate_mean/4) get the mean of the
%%% clipped models with a fixed denominator, max(updates, expected_clients),
%%% the denominator the noise is calibrated for; robust strategies get the
%%% clipped updates (uniform weighting).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedStrategy).
-author("David Leon").

-include("nerlFed.hrl").

-callback init(Params :: map(), Ctx :: map()) -> State :: term().
-callback aggregate(Updates :: [#fl_update{}], Global :: nerlFedTensor:nerltensor(), State :: term(), Ctx :: map()) ->
  {ok, nerlFedTensor:nerltensor(), term(), map()} | {skip, term(), term()}.
-callback configure_round(Round :: non_neg_integer(), Available :: [atom()], State :: term()) -> {[atom()], term()}.
-callback client_update(Weights :: nerlFedTensor:nerltensor(), Base :: nerlFedTensor:nerltensor(), Cfg :: map(), Ctx :: map()) ->
  nerlFedTensor:nerltensor().
-callback on_global(Global :: nerlFedTensor:nerltensor(), State :: term(), Ctx :: map()) -> term().
-callback aggregate_mean(Mean :: nerlFedTensor:nerltensor(), Global :: nerlFedTensor:nerltensor(), State :: term(), Ctx :: map()) ->
  {ok, nerlFedTensor:nerltensor(), term(), map()} | {skip, term(), term()}.
-optional_callbacks([configure_round/3, client_update/4, on_global/3, aggregate_mean/4]).

-export([module_for/1, new/2, aggregate/4, configure_round/4, on_global/3]).
-export([streaming/1, aggregate_mean/5]).
-export([update_weights/2, normalized_weights/2, weighted_average/3, sample/4]).

-record(strategy, {name, module, state, params = #{}}).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc Module implementing a strategy name.
-spec module_for(atom()) -> module().
module_for(fedavg) -> nerlFedStratAvg;
module_for(fedprox) -> nerlFedStratAvg; % proximal term is applied by the clients (train param)
module_for(fedavgm) -> nerlFedStratOpt;
module_for(fedadam) -> nerlFedStratOpt;
module_for(fedyogi) -> nerlFedStratOpt;
module_for(fedadagrad) -> nerlFedStratOpt;
module_for(median) -> nerlFedStratRobust;
module_for(trimmed_mean) -> nerlFedStratRobust;
module_for(krum) -> nerlFedStratRobust;
module_for(multi_krum) -> nerlFedStratRobust;
module_for(Other) -> erlang:error({nerlfed_strategy, {unknown, Other}}).

%% @doc New strategy instance from the collaboration strategy section #{name, params}.
-spec new(map(), map()) -> #strategy{}.
new(#{name := Name, params := Params}, Ctx) ->
  Mod = module_for(Name),
  #strategy{name = Name, module = Mod, params = Params, state = Mod:init(Params#{strategy => Name}, Ctx)}.

%% @doc Aggregate a round. Returns {ok, NewGlobal, Strategy, Info} | {skip, Reason, Strategy}.
%% Info always holds update_norms => #{Client => float()} and strategy => Name.
aggregate([], _Global, S = #strategy{}, _Ctx) -> {skip, no_updates, S};
aggregate(Updates, Global = {_, Type}, S = #strategy{module = Mod, state = St}, Ctx) ->
  Privacy = maps:get(privacy, Ctx, #{mode => none}),
  Typed = [U#fl_update{weights = nerlFedTensor:convert(W, Type)} || U = #fl_update{weights = W} <- Updates],
  {Prepared, Norms, Ctx1} =
    case maps:get(mode, Privacy, none) of
      central ->
        C = maps:get(clip_norm, Privacy),
        Clipped = [begin
                     {CW, N} = nerlFedPrivacy:clip_update(W, Global, C),
                     {U#fl_update{weights = CW}, {Cl, N}}
                   end || U = #fl_update{client = Cl, weights = W} <- Typed],
        {[U || {U, _} <- Clipped], maps:from_list([N || {_, N} <- Clipped]), Ctx#{weighting => uniform}};
      _ ->
        %% the coordinator measured every update norm when it accepted it
        {Typed, maps:from_list([{Cl, case N of
                                       _ when is_float(N) -> N;
                                       _ -> nerlFedTensor:distance(W, Global)
                                     end} || #fl_update{client = Cl, weights = W, norm = N} <- Typed]), Ctx}
    end,
  Result = case maps:get(mode, Privacy, none) =:= central andalso streaming(S) of
             true ->
               %% fixed denominator (DP-FedAvg): sum of the clipped deltas / max(updates, cohort)
               Mean = nerlFedPrivacy:fixed_denominator_mean([W || #fl_update{weights = W} <- Prepared], Global,
                                                            maps:get(expected_clients, Ctx, 1)),
               Mod:aggregate_mean(Mean, Global, St, Ctx1);
             false -> Mod:aggregate(Prepared, Global, St, Ctx1)
           end,
  finish(Result, length(Prepared), Norms, Type, S, Ctx).

%% @doc true when the strategy aggregates by streaming (aggregate_mean/4).
-spec streaming(#strategy{}) -> boolean().
streaming(#strategy{module = Mod}) ->
  _ = code:ensure_loaded(Mod),
  erlang:function_exported(Mod, aggregate_mean, 4).

%% @doc Aggregate a round from the streamed weighted mean of the client models.
%% Updates carry no weights (#fl_update.norm holds the update norm); with central
%% differential privacy the server clipped every update before adding it and
%% weighted them uniformly. Same results as aggregate/4.
aggregate_mean([], _Mean, _Global, S = #strategy{}, _Ctx) -> {skip, no_updates, S};
aggregate_mean(Updates, Mean, Global = {_, Type}, S = #strategy{module = Mod, state = St}, Ctx) ->
  Norms = maps:from_list([{Cl, norm_value(N)} || #fl_update{client = Cl, norm = N} <- Updates]),
  finish(Mod:aggregate_mean(Mean, Global, St, Ctx), length(Updates), Norms, Type, S, Ctx).

norm_value(N) when is_number(N) -> float(N);
norm_value(_) -> 0.0.

%% central noise, conversion to the model type and the common Info keys
finish({ok, NewGlobal0, St1, Info}, NumUpdates, Norms, Type, S = #strategy{name = Name}, Ctx) ->
  Privacy = maps:get(privacy, Ctx, #{mode => none}),
  Denominator = max(NumUpdates, maps:get(expected_clients, Ctx, 1)),
  %% secret noise seed: the collaboration seed and the round are in the experiment configuration
  NewGlobal = nerlFedPrivacy:central_noise(NewGlobal0, Privacy, Denominator, nerlFedPrivacy:noise_seed()),
  {ok, nerlFedTensor:convert(NewGlobal, Type), S#strategy{state = St1},
   maps:merge(#{update_norms => Norms, strategy => Name}, Info)};
finish({skip, Reason, St1}, _NumUpdates, _Norms, _Type, S, _Ctx) ->
  {skip, Reason, S#strategy{state = St1}}.

%% @doc Choose the participants of a round among Available clients.
configure_round(S = #strategy{module = Mod, state = St}, Round, Available, Ctx) ->
  case erlang:function_exported(Mod, configure_round, 3) of
    true ->
      {Sel, St1} = Mod:configure_round(Round, Available, St),
      {Sel, S#strategy{state = St1}};
    false ->
      {sample(Available, maps:get(fraction, Ctx, 1.0), maps:get(seed, Ctx, ?FL_DEFAULT_SEED), Round), S}
  end.

%% @doc Notify the strategy that a global model was committed.
on_global(S = #strategy{module = Mod, state = St}, Global, Ctx) ->
  case erlang:function_exported(Mod, on_global, 3) of
    true -> S#strategy{state = Mod:on_global(Global, St, Ctx)};
    false -> S
  end.

%%%===================================================================
%%% Helpers for strategy implementations
%%%===================================================================

%% @doc Raw (not normalized) weight of each update according to the weighting mode.
-spec update_weights([#fl_update{}], atom()) -> [float()].
update_weights(Updates, uniform) -> [1.0 || _ <- Updates];
update_weights(Updates, label_counts) ->
  [case U#fl_update.label_counts of
     Counts when is_list(Counts), Counts =/= [] -> float(max(lists:sum(Counts), 0));
     _ -> float(max(U#fl_update.n, 0))
   end || U <- Updates];
update_weights(Updates, _NumSamples) -> [float(max(N, 0)) || #fl_update{n = N} <- Updates].

%% @doc Weights normalized to sum 1 (uniform when all raw weights are 0).
-spec normalized_weights([#fl_update{}], atom()) -> [float()].
normalized_weights(Updates, Weighting) ->
  Raw = update_weights(Updates, Weighting),
  case lists:sum(Raw) of
    Total when Total > 0 -> [W / Total || W <- Raw];
    _ -> [1.0 / length(Updates) || _ <- Updates]
  end.

%% @doc Weighted average of the update weights (result in Type).
-spec weighted_average([#fl_update{}], atom(), atom()) -> nerlFedTensor:nerltensor().
weighted_average(Updates, Weighting, Type) ->
  nerlFedTensor:weighted_sum([W || #fl_update{weights = W} <- Updates], normalized_weights(Updates, Weighting), Type).

%% @doc Deterministic client sampling: ceil(Fraction * |Available|) clients
%% chosen with a per round seed (all clients when Fraction >= 1).
-spec sample([atom()], float(), integer(), non_neg_integer()) -> [atom()].
sample(Available, Fraction, _Seed, _Round) when Fraction >= 1.0 -> lists:sort(Available);
sample([], _Fraction, _Seed, _Round) -> [];
sample(Available, Fraction, Seed, Round) ->
  K = max(1, ceil(Fraction * length(Available))),
  S0 = rand:seed_s(exsss, {Seed, Round, 16#9E3779B9}),
  {Keyed, _} = lists:mapfoldl(fun(C, S) -> {R, S1} = rand:uniform_s(S), {{R, C}, S1} end, S0, lists:sort(Available)),
  lists:sort([C || {_, C} <- lists:sublist(lists:sort(Keyed), K)]).
