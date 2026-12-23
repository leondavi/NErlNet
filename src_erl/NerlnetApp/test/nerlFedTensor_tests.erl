%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlFedTensor and nerlFedPayload. Every test runs with
%%% the pure Erlang backend; when libnerltensor_nif is loadable (set
%%% NERLNET_BUILD_DIR to its directory) the same tests run with the NIF too.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedTensor_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(EPS, 1.0e-6).

backends() ->
  nerlFedTensor:set_backend(auto),
  case nerlFedTensor:backend() of
    nif -> [erlang, nif];
    erlang -> [erlang]
  end.

%% run every case with every available backend
tensor_test_() ->
  Cases = [fun roundtrip_all_types/0, fun weighted_sum_case/0, fun arithmetic_case/0,
           fun statistics_case/0, fun int8_case/0, fun noise_case/0, fun payload_case/0],
  [{atom_to_list(B), {setup, fun() -> nerlFedTensor:set_backend(B) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
                      [Case || Case <- Cases]}} || B <- backends()].

close(A, B) -> close(A, B, ?EPS).
close(A, B, Eps) ->
  ?assertEqual(length(A), length(B)),
  lists:foreach(fun({X, Y}) -> ?assert(abs(X - Y) =< Eps) end, lists:zip(A, B)).

roundtrip_all_types() ->
  Vals = [1.0, -2.0, 3.0, 0.5, -0.25, 100.0],
  [begin
     T = nerlFedTensor:from_list(Vals, {2, 3, 1}, Type),
     ?assertEqual({2, 3, 1}, nerlFedTensor:dims(T)),
     ?assertEqual(6, nerlFedTensor:num_elements(T)),
     close(Vals, nerlFedTensor:to_list(T))
   end || Type <- [float, double, float16, bfloat16]],
  close([1.0, -2.0, 3.0, 1.0, 0.0, 100.0], nerlFedTensor:to_list(nerlFedTensor:from_list(Vals, int32))), % round half away from zero
  close([1.0, 0.0, 3.0, 1.0, 0.0, 100.0], nerlFedTensor:to_list(nerlFedTensor:from_list(Vals, uint8))), % saturates at 0
  %% conversion keeps values (float16 is exact for these values)
  F = nerlFedTensor:from_list(Vals, float),
  close(Vals, nerlFedTensor:to_list(nerlFedTensor:convert(nerlFedTensor:convert(F, float16), float))).

weighted_sum_case() ->
  A = nerlFedTensor:from_list([1.0, 2.0, 3.0], float),
  B = nerlFedTensor:from_list([3.0, 6.0, 9.0], float),
  close([2.5, 5.0, 7.5], nerlFedTensor:to_list(nerlFedTensor:weighted_sum([A, B], [0.25, 0.75], float))),
  {_, double} = nerlFedTensor:weighted_sum([A, B], [1, 1], double),
  %% mixed types are converted to the first type
  B16 = nerlFedTensor:convert(B, float16),
  close([4.0, 8.0, 12.0], nerlFedTensor:to_list(nerlFedTensor:weighted_sum([A, B16], [1.0, 1.0], float))).

arithmetic_case() ->
  A = nerlFedTensor:from_list([1.0, -4.0, 9.0], double),
  B = nerlFedTensor:from_list([2.0, 2.0, 0.0], double),
  close([3.0, -2.0, 9.0], nerlFedTensor:to_list(nerlFedTensor:add(A, B))),
  close([-1.0, -6.0, 9.0], nerlFedTensor:to_list(nerlFedTensor:sub(A, B))),
  close([2.0, -8.0, 0.0], nerlFedTensor:to_list(nerlFedTensor:mul(A, B))),
  close([0.5, -2.0, 0.0], nerlFedTensor:to_list(nerlFedTensor:divide(A, B))),
  close([4.0, -6.0, 18.0], nerlFedTensor:to_list(nerlFedTensor:axpby(A, B, 2.0, 1.0))),
  close([1.0, 0.0, 3.0], nerlFedTensor:to_list(nerlFedTensor:map1(sqrt, A, 0))),
  close([1.0, -1.0, 1.0], nerlFedTensor:to_list(nerlFedTensor:map1(sign, A, 0))),
  close([1.0, -2.0, 2.0], nerlFedTensor:to_list(nerlFedTensor:map1(clip_value, A, 2.0))),
  close([0.0, 0.0, 0.0], nerlFedTensor:to_list(nerlFedTensor:zeros_like(A))),
  ?assert(abs(nerlFedTensor:l2_norm(A) - math:sqrt(98.0)) < ?EPS).

statistics_case() ->
  Ts = [nerlFedTensor:from_list(V, float) || V <- [[1.0, 10.0], [2.0, 20.0], [3.0, 30.0], [1000.0, -1000.0]]],
  close([2.5, 15.0], nerlFedTensor:to_list(nerlFedTensor:coord_median(Ts))),
  close([2.5, 15.0], nerlFedTensor:to_list(nerlFedTensor:trimmed_mean(Ts, 1))),
  D = nerlFedTensor:pairwise_sq_dist(lists:sublist(Ts, 2)),
  close([0.0, 101.0], hd(D)),
  close([101.0, 0.0], lists:nth(2, D)).

int8_case() ->
  Vals = [math:sin(I / 7) * 3 || I <- lists:seq(1, 600)],
  T = nerlFedTensor:from_list(Vals, float),
  {Scales, Data, Dims} = nerlFedTensor:quantize_int8(T, 256),
  ?assertEqual(3 * 4, byte_size(Scales)),
  ?assertEqual(600, byte_size(Data)),
  Back = nerlFedTensor:to_list(nerlFedTensor:dequantize_int8(Scales, Data, 256, Dims, float)),
  MaxScale = lists:max([S || <<S:32/float-little>> <= Scales]),
  close(Vals, Back, MaxScale / 2 + 1.0e-6).

noise_case() ->
  T = nerlFedTensor:from_list(lists:duplicate(2000, 0.0), double),
  N1 = nerlFedTensor:to_list(nerlFedTensor:gaussian_noise(T, 2.0, 11)),
  N2 = nerlFedTensor:to_list(nerlFedTensor:gaussian_noise(T, 2.0, 11)),
  N3 = nerlFedTensor:to_list(nerlFedTensor:gaussian_noise(T, 2.0, 12)),
  ?assertEqual(N1, N2),
  ?assertNotEqual(N1, N3),
  Mean = lists:sum(N1) / 2000,
  Std = math:sqrt(lists:sum([(X - Mean) * (X - Mean) || X <- N1]) / 2000),
  ?assert(abs(Mean) < 0.2),
  ?assert(abs(Std - 2.0) < 0.2),
  ?assertEqual(T, nerlFedTensor:gaussian_noise(T, 0.0, 1)).

payload_case() ->
  Base = nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], float),
  W = nerlFedTensor:from_list([1.5, 1.0, 3.25, 8.0], float),
  [begin
     P = nerlFedPayload:pack(W, Base, Codec, Delta),
     Back = nerlFedPayload:unpack(P, Base, float),
     ?assertEqual(case Delta of true -> delta; false -> full end, nerlFedPayload:kind(P)),
     close(nerlFedTensor:to_list(W), nerlFedTensor:to_list(Back), 0.05),
     ?assert(nerlFedPayload:bytes(P) > 0)
   end || Codec <- [none, float16, bfloat16, int8], Delta <- [true, false]],
  %% compression reduces the payload
  ?assert(nerlFedPayload:bytes(nerlFedPayload:pack(W, Base, float16, false)) <
          nerlFedPayload:bytes(nerlFedPayload:pack(W, Base, none, false))).
