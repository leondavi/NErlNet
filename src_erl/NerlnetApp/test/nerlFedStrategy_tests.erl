%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the aggregation strategies: weighted FedAvg against a
%%% reference, robust aggregators with Byzantine clients, server optimizers
%%% (FedAvgM / FedAdam / FedYogi / FedAdagrad steps), central DP and sampling.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedStrategy_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(EPS, 1.0e-5).

t(L) -> nerlFedTensor:from_list(L, double).
v(T) -> nerlFedTensor:to_list(T).
upd(Client, L, N) -> #fl_update{client = Client, n = N, weights = t(L)}.

close(A, B) -> close(A, B, ?EPS).
close(A, B, Eps) ->
  ?assertEqual(length(A), length(B)),
  lists:foreach(fun({X, Y}) -> ?assert(abs(X - Y) =< Eps) end, lists:zip(A, B)).

run(Name, Params, Updates, Global, Ctx) ->
  S = nerlFedStrategy:new(#{name => Name, params => Params}, #{}),
  {ok, G, S1, Info} = nerlFedStrategy:aggregate(Updates, Global, S, Ctx),
  {v(G), S1, Info}.

setup() -> nerlFedTensor:set_backend(erlang).

strategies_test_() ->
  {setup, fun setup/0, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun fedavg_weighted/0, fun fedavg_uniform_and_labels/0, fun median_byzantine/0, fun trimmed_mean_byzantine/0,
    fun krum_byzantine/0, fun multi_krum/0, fun krum_fallback/0, fun fedavgm_steps/0, fun fedadam_step/0,
    fun fedyogi_adagrad_steps/0, fun central_dp_clips/0, fun central_dp_fixed_denominator/0, fun sampling/0, fun update_norms/0]}.

fedavg_weighted() ->
  Us = [upd(a, [1.0, 2.0], 10), upd(b, [3.0, 4.0], 30), upd(c, [5.0, -6.0], 60)],
  %% reference: sum n_i w_i / sum n_i
  Ref = [(10 * 1 + 30 * 3 + 60 * 5) / 100, (10 * 2 + 30 * 4 + 60 * -6) / 100],
  {G, _, Info} = run(fedavg, #{}, Us, t([0.0, 0.0]), #{weighting => num_samples}),
  close(Ref, G),
  ?assertEqual(fedavg, maps:get(strategy, Info)),
  %% fedprox aggregates as FedAvg
  {G2, _, _} = run(fedprox, #{}, Us, t([0.0, 0.0]), #{weighting => num_samples}),
  close(Ref, G2).

fedavg_uniform_and_labels() ->
  Us = [(upd(a, [1.0], 10))#fl_update{label_counts = [1, 1]}, (upd(b, [4.0], 90))#fl_update{label_counts = [5, 1]}],
  {G, _, _} = run(fedavg, #{}, Us, t([0.0]), #{weighting => uniform}),
  close([2.5], G),
  {GL, _, _} = run(fedavg, #{}, Us, t([0.0]), #{weighting => label_counts}),
  close([(2 * 1 + 6 * 4) / 8], GL),
  %% all clients reporting 0 samples falls back to uniform
  {G0, _, _} = run(fedavg, #{}, [upd(a, [1.0], 0), upd(b, [3.0], 0)], t([0.0]), #{weighting => num_samples}),
  close([2.0], G0).

honest() -> [upd(h1, [1.0, 1.0], 1), upd(h2, [1.1, 0.9], 1), upd(h3, [0.9, 1.1], 1), upd(h4, [1.05, 0.95], 1)].
byzantine() -> [upd(z1, [1000.0, -1000.0], 1000), upd(z2, [-500.0, 800.0], 1000)].

median_byzantine() ->
  {G, _, _} = run(median, #{}, honest() ++ byzantine(), t([0.0, 0.0]), #{}),
  [?assert(abs(X - 1.0) < 0.2) || X <- G].

trimmed_mean_byzantine() ->
  {G, _, Info} = run(trimmed_mean, #{beta => 0.34}, honest() ++ byzantine(), t([0.0, 0.0]), #{}),
  ?assertEqual(2, maps:get(trimmed_per_side, Info)),
  [?assert(abs(X - 1.0) < 0.2) || X <- G].

krum_byzantine() ->
  {G, _, Info} = run(krum, #{f => 2}, honest() ++ [upd(h5, [1.0, 1.02], 1)] ++ byzantine(), t([0.0, 0.0]), #{}),
  [Sel] = maps:get(selected, Info),
  ?assertNotEqual(nomatch, string:find(atom_to_list(Sel), "h")),
  [?assert(abs(X - 1.0) < 0.2) || X <- G].

multi_krum() ->
  {G, _, Info} = run(multi_krum, #{f => 2, m => 3}, honest() ++ [upd(h5, [1.0, 1.0], 1)] ++ byzantine(), t([0.0, 0.0]), #{}),
  ?assertEqual(3, length(maps:get(selected, Info))),
  [?assert(lists:member(C, [h1, h2, h3, h4, h5])) || C <- maps:get(selected, Info)],
  [?assert(abs(X - 1.0) < 0.2) || X <- G].

krum_fallback() ->
  {_G, _, Info} = run(krum, #{f => 2}, [upd(a, [1.0], 1), upd(b, [2.0], 1)], t([0.0]), #{}),
  ?assertEqual(median, maps:get(fallback, Info)).

fedavgm_steps() ->
  Us = [upd(a, [2.0], 1)],
  S0 = nerlFedStrategy:new(#{name => fedavgm, params => #{server_lr => 1.0, momentum => 0.5}}, #{}),
  {ok, G1, S1, _} = nerlFedStrategy:aggregate(Us, t([0.0]), S0, #{}),
  close([2.0], v(G1)),                          % m = 2, w = 0 + 2
  {ok, G2, _, _} = nerlFedStrategy:aggregate([upd(a, [3.0], 1)], G1, S1, #{}),
  close([2.0 + 0.5 * 2.0 + 1.0], v(G2)).        % m = 0.5*2 + 1 = 2, w = 2 + 2

fedadam_step() ->
  Eta = 0.1, B1 = 0.9, B2 = 0.99, Tau = 0.001,
  Params = #{server_lr => Eta, beta1 => B1, beta2 => B2, tau => Tau},
  Global = [0.5, -1.0], Avg = [1.0, -3.0],
  {G, S1, Info} = run(fedadam, Params, [upd(a, Avg, 1)], t(Global), #{}),
  Ref = [W + Eta * ((1 - B1) * D) / (math:sqrt(B2 * Tau * Tau + (1 - B2) * D * D) + Tau)
         || {W, D} <- lists:zip(Global, [A - W0 || {A, W0} <- lists:zip(Avg, Global)])],
  close(Ref, G),
  ?assert(maps:get(pseudo_gradient_norm, Info) > 0),
  %% a second identical step keeps moving in the same direction
  {ok, G2, _, _} = nerlFedStrategy:aggregate([upd(a, Avg, 1)], t(G), S1, #{}),
  [?assert(X2 > X1) || {X1, X2} <- [{hd(G), hd(v(G2))}]].

fedyogi_adagrad_steps() ->
  Eta = 0.1, B1 = 0.9, B2 = 0.99, Tau = 0.001,
  Params = #{server_lr => Eta, beta1 => B1, beta2 => B2, tau => Tau},
  D = 2.0, V0 = Tau * Tau,
  {[GY], _, _} = run(fedyogi, Params, [upd(a, [D], 1)], t([0.0]), #{}),
  VY = V0 - (1 - B2) * D * D * sign(V0 - D * D),
  close([Eta * (1 - B1) * D / (math:sqrt(VY) + Tau)], [GY]),
  {[GA], _, _} = run(fedadagrad, Params, [upd(a, [D], 1)], t([0.0]), #{}),
  close([Eta * (1 - B1) * D / (math:sqrt(V0 + D * D) + Tau)], [GA]).

sign(X) when X > 0 -> 1.0;
sign(X) when X < 0 -> -1.0;
sign(_) -> 0.0.

central_dp_clips() ->
  Privacy = #{mode => central, clip_norm => 1.0, noise_multiplier => 0.0},
  Us = [upd(a, [10.0, 0.0], 1), upd(b, [0.0, 0.5], 99)],
  {G, _, Info} = run(fedavg, #{}, Us, t([0.0, 0.0]), #{privacy => Privacy, weighting => num_samples}),
  %% a is clipped to norm 1 and weighting becomes uniform
  close([0.5, 0.25], G),
  close([10.0], [maps:get(a, maps:get(update_norms, Info))]),
  %% with noise the result is perturbed; the noise is drawn from a secret random
  %% seed, so the same round / collaboration seed (both public in the experiment
  %% configuration) never reproduces it
  Noisy = Privacy#{noise_multiplier => 1.0},
  {N1, _, _} = run(fedavg, #{}, Us, t([0.0, 0.0]), #{privacy => Noisy, round => 3, seed => 1}),
  {N2, _, _} = run(fedavg, #{}, Us, t([0.0, 0.0]), #{privacy => Noisy, round => 3, seed => 1}),
  ?assertNotEqual(N1, N2),
  ?assertNotEqual(G, N1),
  Public = nerlFedTensor:gaussian_noise(t([0.0, 0.0]), 1.0 / 2, nerlFedPrivacy:seed(1, 3, server)),
  ?assertNotEqual(N1, v(nerlFedTensor:add(t(G), Public))).

%% the clipped deltas are averaged with a fixed denominator: the round cohort
%% (expected_clients), not the number of updates that arrived
central_dp_fixed_denominator() ->
  Privacy = #{mode => central, clip_norm => 1.0, noise_multiplier => 0.0},
  Us = [upd(a, [1.0, 0.0], 1), upd(b, [0.0, 1.0], 1)],
  Ctx = #{privacy => Privacy, expected_clients => 4},
  {G, _, _} = run(fedavg, #{}, Us, t([1.0, 1.0]), Ctx),
  close([0.75, 0.75], G),                       % 1 + (0 - 1) / 4: deltas [0,-1] and [-1,0], denominator 4
  %% linear server optimizers see the same (fixed denominator) mean
  {GM, _, _} = run(fedavgm, #{server_lr => 1.0, momentum => 0.0}, Us, t([1.0, 1.0]), Ctx),
  close(G, GM),
  %% more updates than expected: the denominator is the number of updates
  {G2, _, _} = run(fedavg, #{}, Us, t([0.0, 0.0]), #{privacy => Privacy, expected_clients => 1}),
  close([0.5, 0.5], G2).

sampling() ->
  All = [c1, c2, c3, c4, c5, c6, c7, c8, c9, c10],
  ?assertEqual(lists:sort(All), nerlFedStrategy:sample(All, 1.0, 7, 0)),
  S = nerlFedStrategy:sample(All, 0.3, 7, 4),
  ?assertEqual(3, length(S)),
  ?assertEqual(S, nerlFedStrategy:sample(All, 0.3, 7, 4)),
  ?assert(lists:all(fun(C) -> lists:member(C, All) end, S)),
  Rounds = [nerlFedStrategy:sample(All, 0.3, 7, R) || R <- lists:seq(1, 10)],
  ?assert(length(lists:usort(Rounds)) > 1),
  ?assertEqual([c1], nerlFedStrategy:sample([c1], 0.1, 7, 0)).

update_norms() ->
  {_, _, Info} = run(fedavg, #{}, [upd(a, [3.0, 4.0], 1)], t([0.0, 0.0]), #{}),
  close([5.0], [maps:get(a, maps:get(update_norms, Info))]).
