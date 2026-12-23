%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% FedAvg (McMahan et al. 2017): the new global model is the weighted mean
%%% of the client models, w = sum_i (n_i / sum_j n_j) * w_i.
%%% Weighting: num_samples (default) | uniform | label_counts.
%%% Also used for FedProx (Li et al. 2020): the proximal term mu/2 ||w - w_g||^2
%%% is applied by the clients during local training (train param fedprox_mu),
%%% server aggregation is FedAvg.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedStratAvg).
-author("David Leon").
-behaviour(nerlFedStrategy).

-include("nerlFed.hrl").

-export([init/2, aggregate/4, aggregate_mean/4]).

init(_Params, _Ctx) -> #{}.

aggregate(Updates, {_, Type}, State, Ctx) ->
  Weighting = maps:get(weighting, Ctx, ?FL_DEFAULT_WEIGHTING),
  {ok, nerlFedStrategy:weighted_average(Updates, Weighting, Type), State, #{}}.

%% streaming aggregation: the weighted mean is the new global model
aggregate_mean(Mean, {_, Type}, State, _Ctx) ->
  {ok, nerlFedTensor:convert(Mean, Type), State, #{}}.
