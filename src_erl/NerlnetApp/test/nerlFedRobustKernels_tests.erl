%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the column blocked robust kernels of nerlFedTensor
%%% (coord_median, trimmed_mean, pairwise_sq_dist):
%%%   - the pure Erlang kernels equal a decode-everything reference bit for bit
%%%     (models larger than one block, every tensor type, odd and even N, every K);
%%%   - when libnerltensor_nif is loadable (NERLNET_BUILD_DIR) the NIF equals the
%%%     Erlang kernels (float and double results and every Krum distance bit for
%%%     bit; integer and 16 bit results within their rounding step);
%%%   - non finite updates (rejected by nerlFedServer before aggregation; this is
%%%     the safety net): the NIF keeps +-Inf in the order statistics, NaN does not
%%%     crash and gives the same result on every call, a non finite Krum distance
%%%     raises {nerltensor_error, _}.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedRobustKernels_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(TYPES, [float, double, int32, int16, float16, bfloat16, uint8, int8]).
-define(ERL_BLOCK, 4096). % nerlFedTensor block size: the shapes below cross it

nif_available() ->
  nerlFedTensor:set_backend(auto),
  nerlFedTensor:backend() =:= nif.

with_backend(B, Fun) ->
  nerlFedTensor:set_backend(B),
  try Fun() after nerlFedTensor:set_backend(auto) end.

%%%===================================================================
%%% Inputs
%%%===================================================================

%% N tensors of W values with ties and signed zeros, deterministic per Seed.
tensors(Type, N, W, Seed) ->
  S0 = rand:seed_s(exsss, {Seed, 17, 29}),
  Scale = case lists:member(Type, [int32, int16, uint8, int8]) of true -> 40.0; false -> 1.0 end,
  {Ts, _} = lists:mapfoldl(fun(_, S) ->
                               {Vals, S1} = lists:mapfoldl(fun(_, Sx) -> value(Sx, Scale) end, S, lists:seq(1, W)),
                               {nerlFedTensor:from_list(Vals, {1, W, 1}, Type), S1}
                           end, S0, lists:seq(1, N)),
  Ts.

value(S, Scale) ->
  {P, S1} = rand:uniform_s(100, S),
  if
    P =< 10 -> {0.5, S1};
    P =< 13 -> {-0.0, S1};
    true -> {G, S2} = rand:normal_s(S1), {G * Scale, S2}
  end.

%%%===================================================================
%%% Reference: the previous decode-everything Erlang kernels
%%%===================================================================

ref_coordinate(Ts = [{_, Type} | _], F) ->
  Cols = transpose([nerlFedTensor:to_list(T) || T <- Ts]),
  nerlFedTensor:from_list([F(C) || C <- Cols], nerlFedTensor:dims(hd(Ts)), Type).

ref_median(Col) ->
  S = lists:sort(Col),
  N = length(S),
  case N rem 2 of
    1 -> lists:nth(N div 2 + 1, S);
    0 -> (lists:nth(N div 2, S) + lists:nth(N div 2 + 1, S)) / 2
  end.

ref_trimmed(K) ->
  fun(Col) ->
      Kept = lists:sublist(lists:nthtail(K, lists:sort(Col)), length(Col) - 2 * K),
      lists:sum(Kept) / length(Kept)
  end.

ref_pairwise(Ts) ->
  Vals = [nerlFedTensor:to_list(T) || T <- Ts],
  [[lists:sum(lists:zipwith(fun(X, Y) -> (X - Y) * (X - Y) end, A, B)) || B <- Vals] || A <- Vals].

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%%%===================================================================
%%% Tests
%%%===================================================================

erlang_blocked_equals_reference_test_() ->
  {timeout, 300,
   fun() ->
       with_backend(erlang, fun() ->
         [check_reference(Type, N, W) || Type <- ?TYPES, N <- [1, 2, 3, 4, 7], W <- [1, 5, ?ERL_BLOCK + 3]],
         [check_reference(Type, N, 2 * ?ERL_BLOCK + 1) || Type <- [float, int8], N <- [5, 6]]
       end)
   end}.

check_reference(Type, N, W) ->
  Ts = tensors(Type, N, W, N * 1000 + W),
  ?assertEqual(ref_coordinate(Ts, fun ref_median/1), nerlFedTensor:coord_median(Ts)),
  [?assertEqual(ref_coordinate(Ts, ref_trimmed(K)), nerlFedTensor:trimmed_mean(Ts, K)) || K <- lists:seq(0, (N - 1) div 2)],
  ?assertEqual(ref_pairwise(Ts), nerlFedTensor:pairwise_sq_dist(Ts)).

nif_equals_erlang_test_() ->
  case nif_available() of
    false -> [];
    true ->
      {timeout, 300,
       fun() ->
           [check_nif_vs_erlang(Type, N, W) || Type <- ?TYPES, N <- [1, 2, 3, 5, 8, 9], W <- [3, ?ERL_BLOCK + 3]],
           check_nif_vs_erlang(double, 33, 1000)
       end}
  end.

check_nif_vs_erlang(Type, N, W) ->
  Ts = tensors(Type, N, W, N * 7919 + W),
  Run = fun(B) ->
            with_backend(B, fun() ->
                              {nerlFedTensor:coord_median(Ts),
                               [nerlFedTensor:trimmed_mean(Ts, K) || K <- lists:seq(0, (N - 1) div 2)],
                               nerlFedTensor:pairwise_sq_dist(Ts)}
                            end)
        end,
  {MedN, TrimN, DistN} = Run(nif),
  {MedE, TrimE, DistE} = Run(erlang),
  ?assertEqual(DistE, DistN), % same decoded values, same additions in the same order
  same_tensor(Type, MedE, MedN),
  lists:foreach(fun({E, Nf}) -> same_tensor(Type, E, Nf) end, lists:zip(TrimE, TrimN)).

%% float / double: identical binaries. The integer and 16 bit encoders round
%% halves differently (Erlang: away from zero, native: to even), so there the
%% values may differ by one rounding step.
same_tensor(Type, A, B) when Type =:= float; Type =:= double -> ?assertEqual(A, B);
same_tensor(Type, A, B) ->
  ?assertEqual(nerlFedTensor:dims(A), nerlFedTensor:dims(B)),
  Tol = fun(X) -> case Type of
                    bfloat16 -> abs(X) / 128 + 1.0e-30;
                    float16 -> abs(X) / 1024 + 6.0e-8;
                    _ -> 1.0
                  end
        end,
  lists:foreach(fun({X, Y}) -> ?assert(abs(X - Y) =< Tol(X)) end,
                lists:zip(nerlFedTensor:to_list(A), nerlFedTensor:to_list(B))).

mixed_types_and_edges_test_() ->
  [{atom_to_list(B), fun() -> with_backend(B, fun mixed_types_and_edges/0) end} || B <- backends()].

backends() ->
  case nif_available() of
    true -> [erlang, nif];
    false -> [erlang]
  end.

mixed_types_and_edges() ->
  F = nerlFedTensor:from_list([1.0, 10.0, -3.0], float),
  D = nerlFedTensor:from_list([2.0, 20.0, -2.0], double),
  H = nerlFedTensor:from_list([3.0, 30.0, -1.0], float16),
  I = nerlFedTensor:from_list([4.0, 40.0, 0.0], int32),
  Mixed = [F, D, H, I],
  Same = [nerlFedTensor:convert(T, float) || T <- Mixed],
  %% mixed types are converted to the first one
  ?assertEqual(nerlFedTensor:coord_median(Same), nerlFedTensor:coord_median(Mixed)),
  ?assertEqual({float, [2.5, 25.0, -1.5]}, {element(2, nerlFedTensor:coord_median(Mixed)), nerlFedTensor:to_list(nerlFedTensor:coord_median(Mixed))}),
  ?assertEqual(nerlFedTensor:trimmed_mean(Same, 1), nerlFedTensor:trimmed_mean(Mixed, 1)),
  ?assertEqual(nerlFedTensor:pairwise_sq_dist(Same), nerlFedTensor:pairwise_sq_dist(Mixed)),
  ?assertEqual(math:sqrt(lists:nth(2, hd(nerlFedTensor:pairwise_sq_dist(Same)))), nerlFedTensor:distance(F, D)),
  %% K edge cases: K = 0 is the plain mean, the largest K of an odd N is the median
  Odd = Same ++ [nerlFedTensor:from_list([100.0, -100.0, 50.0], float)],
  ?assertEqual([22.0, 0.0, 8.8], [round(V * 10) / 10 || V <- nerlFedTensor:to_list(nerlFedTensor:trimmed_mean(Odd, 0))]),
  ?assertEqual(nerlFedTensor:coord_median(Odd), nerlFedTensor:trimmed_mean(Odd, 2)),
  ?assertEqual(nerlFedTensor:coord_median(Same), nerlFedTensor:trimmed_mean(Same, 1)), % even N: the two middle values
  ?assertError(function_clause, nerlFedTensor:trimmed_mean(Same, 2)),                 % 2K >= N
  %% one update: every kernel returns it, distance matrix [[0.0]]
  ?assertEqual(F, nerlFedTensor:coord_median([F])),
  ?assertEqual(F, nerlFedTensor:trimmed_mean([F], 0)),
  ?assertEqual([[0.0]], nerlFedTensor:pairwise_sq_dist([F])),
  %% dims must match
  G = nerlFedTensor:from_list([1.0, 2.0], float),
  ?assertError(_, nerlFedTensor:coord_median([F, G])),
  ?assertError(_, nerlFedTensor:pairwise_sq_dist([F, G])).

%% NIF only: the Erlang decoder reads non finite values as 0.0.
non_finite_nif_test_() ->
  case nif_available() of
    false -> [];
    true -> fun() -> with_backend(nif, fun non_finite/0) end
  end.

non_finite() ->
  Inf = <<16#7F800000:32/little>>,
  NInf = <<16#FF800000:32/little>>,
  NaN = <<16#7FC00000:32/little>>,
  T = fun(Elems) -> {<<1.0:32/float-little, (float(length(Elems))):32/float-little, 1.0:32/float-little,
                       (iolist_to_binary(Elems))/binary>>, float}
      end,
  One = <<1.0:32/float-little>>, Two = <<2.0:32/float-little>>, Three = <<3.0:32/float-little>>,
  %% +-Inf take part in the order statistics like any other value
  ?assertEqual(T([One, Two]), nerlFedTensor:coord_median([T([Inf, One]), T([One, Two]), T([NInf, Three])])),
  ?assertEqual(T([Two]), nerlFedTensor:trimmed_mean([T([Inf]), T([One]), T([Two]), T([Three]), T([NInf])], 1)),
  ?assertEqual(T([Inf]), nerlFedTensor:coord_median([T([Inf]), T([Inf]), T([One])])),
  %% an Erlang float cannot hold Inf / NaN: a non finite distance raises
  ?assertError({nerltensor_error, _}, nerlFedTensor:pairwise_sq_dist([T([Inf]), T([One])])),
  %% NaN: no crash, same answer every time (ordering of NaN is not defined)
  WithNaN = [T([NaN, One]), T([One, NaN]), T([Two, Two]), T([Three, Inf])],
  R1 = {nerlFedTensor:coord_median(WithNaN), nerlFedTensor:trimmed_mean(WithNaN, 1)},
  R2 = {nerlFedTensor:coord_median(WithNaN), nerlFedTensor:trimmed_mean(WithNaN, 1)},
  ?assertEqual(R1, R2),
  ?assertError({nerltensor_error, _}, nerlFedTensor:pairwise_sq_dist(WithNaN)).
