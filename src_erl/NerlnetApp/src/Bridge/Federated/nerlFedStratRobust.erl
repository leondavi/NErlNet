%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Byzantine robust aggregation (client weighting is ignored - every update
%%% counts once, which is what the robustness guarantees assume):
%%%
%%%   median        coordinate-wise median (Yin et al. 2018)
%%%   trimmed_mean  coordinate-wise mean without the floor(beta*N) smallest and
%%%                 largest values per coordinate; params: beta (default 0.1)
%%%   krum          the update with the smallest sum of squared distances to its
%%%                 N-f-2 nearest updates (Blanchard et al. 2017); params: f
%%%   multi_krum    mean of the m best Krum scores; params: f, m (default N-f)
%%%
%%% When there are too few updates for the requested f (N <= 2f+2), Krum falls
%%% back to the coordinate-wise median and reports it in Info (fallback).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedStratRobust).
-author("David Leon").
-behaviour(nerlFedStrategy).

-include("nerlFed.hrl").

-export([init/2, aggregate/4, krum_scores/2]).

init(Params, _Ctx) ->
  #{kind => maps:get(strategy, Params),
    beta => float(maps:get(beta, Params, ?FL_DEFAULT_TRIM_BETA)),
    f => maps:get(f, Params, ?FL_DEFAULT_KRUM_F),
    m => maps:get(m, Params, undefined)}.

aggregate(Updates, {_, Type}, S = #{kind := median}, _Ctx) ->
  {ok, nerlFedTensor:convert(nerlFedTensor:coord_median(weights(Updates)), Type), S, #{}};
aggregate(Updates, {_, Type}, S = #{kind := trimmed_mean, beta := Beta}, _Ctx) ->
  N = length(Updates),
  K = min(trunc(Beta * N), (N - 1) div 2),
  {ok, nerlFedTensor:convert(nerlFedTensor:trimmed_mean(weights(Updates), K), Type), S, #{trimmed_per_side => K}};
aggregate(Updates, Global, S = #{kind := Kind, f := F, m := M}, Ctx) when Kind =:= krum; Kind =:= multi_krum ->
  N = length(Updates),
  case N > 2 * F + 2 of
    false ->
      {ok, NewGlobal, _, Info} = aggregate(Updates, Global, S#{kind => median}, Ctx),
      {ok, NewGlobal, S, Info#{fallback => median}};
    true ->
      Scores = krum_scores(weights(Updates), F),
      Ranked = lists:sort(lists:zip(Scores, Updates)),
      Keep = case Kind of
               krum -> 1;
               multi_krum -> max(1, min(N, case M of undefined -> N - F; _ -> M end))
             end,
      Selected = [U || {_, U} <- lists:sublist(Ranked, Keep)],
      {_, Type} = Global,
      {ok, nerlFedStrategy:weighted_average(Selected, uniform, Type), S,
       #{selected => [C || #fl_update{client = C} <- Selected]}}
  end.

%% @doc Krum score of every tensor: sum of squared distances to its N-F-2 nearest.
-spec krum_scores([nerlFedTensor:nerltensor()], non_neg_integer()) -> [float()].
krum_scores(Tensors, F) ->
  Dist = nerlFedTensor:pairwise_sq_dist(Tensors),
  Closest = length(Tensors) - F - 2,
  [begin
     Others = [D || {J, D} <- lists:zip(lists:seq(1, length(Row)), Row), J =/= I],
     lists:sum(lists:sublist(lists:sort(Others), Closest))
   end || {I, Row} <- lists:zip(lists:seq(1, length(Dist)), Dist)].

weights(Updates) -> [W || #fl_update{weights = W} <- Updates].
