%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Tensor math used by collaborative learning (aggregation, server
%%% optimizers, robust statistics, privacy and compression).
%%%
%%% All functions take and return NerlTensors {Binary, Type} (model weights).
%%% The native nerlTensorNIF (dirty CPU NIFs, double accumulation) is used
%%% when it is loaded; otherwise an equivalent pure Erlang implementation
%%% runs (used by unit tests and as a safety net on hosts without the NIF).
%%% Both implementations accumulate in double precision.
%%%
%%% Update compression (wire formats shared with the NIF):
%%%   int8   {ScalesBin, DataBin, Dims}  float32 scale per chunk + raw int8
%%%   sparse {IdxBin, ValBin, Dims}      uint32 LE ascending indices + float32 LE values
%%% Seeded codecs (stochastic int8, rand-k) consume the xoshiro256** stream
%%% exactly like the native code, so both backends give identical results.
%%%
%%% Streaming weighted sum (accumulator): acc_new/2 then acc_add*/3 return
%%% {Acc, L2NormOfInput}. The NIF accumulator is a mutable resource (the
%%% returned Acc is the same reference); the Erlang one is a plain term.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedTensor).
-author("David Leon").

-include("nerlFed.hrl").

%% backend selection
-export([backend/0, set_backend/1]).
%% construction / conversion
-export([from_list/2, from_list/3, to_list/1, dims/1, num_elements/1, type/1, convert/2, zeros_like/1, fill_like/2]).
%% arithmetic
-export([weighted_sum/3, axpby/4, add/2, sub/2, mul/2, divide/2, scale/2, map1/3, map2/3]).
%% statistics
-export([l2_norm/1, distance/2, pairwise_sq_dist/1, coord_median/1, trimmed_mean/2]).
%% privacy / compression
-export([gaussian_noise/3, quantize_int8/2, dequantize_int8/5, wire_bytes/1]).
%% update compression codecs
-export([quantize_int8_stochastic/3, delta_int8/4, topk/2, randk/3, sparse_to_dense/2, ef_compress/5, sparse_k/2]).
%% streaming weighted sum
-export([acc_new/2, acc_add/3, acc_add_int8/3, acc_add_sparse/3, acc_result/2, acc_reset/1, acc_count/1]).
%% seeded random stream (xoshiro256**, mirror of the native generator)
-export([xoshiro_seed/1, xoshiro_next/1, xoshiro_uniform/1, xoshiro_below/2]).

-define(BACKEND_KEY, {?MODULE, backend}).
-define(CODEC_BACKEND_KEY, {?MODULE, codec_backend}).
-define(MASK64, 16#FFFFFFFFFFFFFFFF).
-define(TWO_POW_MINUS_53, 1.1102230246251565e-16).
-define(LEGACY_TYPES, [float, double, int32, int16]).

-type nerltensor() :: {binary(), atom()}.
-type int8_block() :: {binary(), binary(), {pos_integer(), pos_integer(), pos_integer()}}.
-type sparse() :: {binary(), binary(), {pos_integer(), pos_integer(), pos_integer()}}.
-type accumulator() :: {nerl_acc, nif, reference()} | {nerl_acc, erlang, tuple(), atom(), [float()], non_neg_integer()}.
-export_type([nerltensor/0, int8_block/0, sparse/0, accumulator/0]).

%%%===================================================================
%%% Backend
%%%===================================================================

%% @doc nif | erlang - detected once (the native library must export the
%% collaborative learning operations).
-spec backend() -> nif | erlang.
backend() ->
  case persistent_term:get(?BACKEND_KEY, undefined) of
    undefined ->
      B = detect_backend(),
      persistent_term:put(?BACKEND_KEY, B),
      B;
    B -> B
  end.

%% @doc Force a backend (auto re-detects). Used by tests.
-spec set_backend(nif | erlang | auto) -> ok.
set_backend(auto) -> persistent_term:erase(?BACKEND_KEY), persistent_term:erase(?CODEC_BACKEND_KEY), ok;
set_backend(B) when B =:= nif; B =:= erlang ->
  persistent_term:put(?BACKEND_KEY, B),
  persistent_term:put(?CODEC_BACKEND_KEY, B),
  ok.

%% nif | erlang for the compression codecs and the accumulator: an older native
%% library without them keeps the NIF for the other operations.
codec_backend() ->
  case persistent_term:get(?CODEC_BACKEND_KEY, undefined) of
    undefined ->
      B = case backend() of
            nif -> detect_codec_backend();
            erlang -> erlang
          end,
      persistent_term:put(?CODEC_BACKEND_KEY, B),
      B;
    B -> B
  end.

detect_codec_backend() ->
  try
    {Probe, float} = nerlTensorNIF:encode_nif([1.0, 2.0, 1.0, 2.0, -3.0], float),
    {_, _, {1, 2, 1}} = nerlTensorNIF:topk_nif(Probe, float, 1),
    Acc = nerlTensorNIF:acc_new_nif({1, 2, 1}, double),
    0 = nerlTensorNIF:acc_count_nif(Acc),
    nif
  catch _:_ -> erlang
  end.

detect_backend() ->
  try
    {module, nerlTensorNIF} = code:ensure_loaded(nerlTensorNIF),
    {Probe, float} = nerlTensorNIF:encode_nif([1.0, 1.0, 1.0, 2.0], float),
    {_, float} = nerlTensorNIF:weighted_sum_nif([Probe], float, [1.0], float),
    nif
  catch _:_ -> erlang
  end.

%%%===================================================================
%%% Construction / conversion
%%%===================================================================

%% @doc Build a 1 x N x 1 tensor (or explicit dims) from a list of numbers.
-spec from_list([number()], atom()) -> nerltensor().
from_list(Values, Type) -> from_list(Values, {1, length(Values), 1}, Type).
from_list(Values, {X, Y, Z}, Type) -> erl_encode({X, Y, Z}, [float(V) || V <- Values], Type).

%% @doc Element values (doubles) of a tensor, dims excluded.
-spec to_list(nerltensor()) -> [float()].
to_list(T) -> element(2, erl_decode(T)).

-spec dims(nerltensor()) -> {pos_integer(), pos_integer(), pos_integer()}.
dims(T) -> element(1, erl_decode_dims(T)).

-spec num_elements(nerltensor()) -> non_neg_integer().
num_elements(T) ->
  {{X, Y, Z}, _} = erl_decode_dims(T),
  X * Y * Z.

-spec type(nerltensor()) -> atom().
type({_Bin, Type}) -> Type.

%% @doc Re-encode into another type (quantize / dequantize).
-spec convert(nerltensor(), atom()) -> nerltensor().
convert({Bin, Type}, Type) -> {Bin, Type};
convert(T = {Bin, From}, To) ->
  case backend() of
    nif -> nerlTensorNIF:convert_nif(Bin, From, To);
    erlang -> {Dims, Vals} = erl_decode(T), erl_encode(Dims, Vals, To)
  end.

zeros_like(T) -> fill_like(T, 0.0).
fill_like(T, Value) -> map1(fill, T, Value).

%%%===================================================================
%%% Arithmetic
%%%===================================================================

%% @doc sum_i W_i * T_i (equal dims), result in OutType.
-spec weighted_sum([nerltensor()], [number()], atom()) -> nerltensor().
weighted_sum([], _Ws, _OutType) -> erlang:error({nerlfed_tensor, empty_list});
weighted_sum(Ts = [{_, Type} | _], Ws, OutType) when length(Ts) =:= length(Ws) ->
  Same = [convert(T, Type) || T <- Ts],
  case backend() of
    nif -> nerlTensorNIF:weighted_sum_nif([B || {B, _} <- Same], Type, [float(W) || W <- Ws], OutType);
    erlang ->
      Decoded = [erl_decode(T) || T <- Same],
      Dims = same_dims(Decoded),
      Weighted = [[W * V || V <- Vals] || {{_, Vals}, W} <- lists:zip(Decoded, Ws)],
      erl_encode(Dims, sum_lists(Weighted), OutType)
  end.

%% @doc A * X + B * Y (result in the type of X).
-spec axpby(nerltensor(), nerltensor(), number(), number()) -> nerltensor().
axpby(X = {BinX, Type}, Y, A, B) ->
  {BinY, Type} = convert(Y, Type),
  case backend() of
    nif -> nerlTensorNIF:axpby_nif(BinX, BinY, Type, float(A), float(B));
    erlang -> erl_zip(X, {BinY, Type}, fun(U, V) -> A * U + B * V end)
  end.

add(A, B) -> map2(add, A, B).
sub(A, B) -> map2(sub, A, B).
mul(A, B) -> map2(mul, A, B).
divide(A, B) -> map2('div', A, B).
scale(T, S) -> axpby(T, T, S, 0.0).

%% @doc Element-wise binary op: add | sub | mul | div | max | min (div by 0 -> 0).
-spec map2(atom(), nerltensor(), nerltensor()) -> nerltensor().
map2(Op, A = {BinA, Type}, B) ->
  {BinB, Type} = convert(B, Type),
  case backend() of
    nif -> nerlTensorNIF:map2_nif(Op, BinA, BinB, Type);
    erlang -> erl_zip(A, {BinB, Type}, map2_fun(Op))
  end.

%% @doc Element-wise unary op: sqrt | square | abs | sign | add_scalar | clip_value | fill.
-spec map1(atom(), nerltensor(), number()) -> nerltensor().
map1(Op, T = {Bin, Type}, Arg) ->
  case backend() of
    nif -> nerlTensorNIF:map1_nif(Op, Bin, Type, float(Arg));
    erlang ->
      {Dims, Vals} = erl_decode(T),
      F = map1_fun(Op, float(Arg)),
      erl_encode(Dims, [F(V) || V <- Vals], Type)
  end.

%%%===================================================================
%%% Statistics
%%%===================================================================

-spec l2_norm(nerltensor()) -> float().
l2_norm(T = {Bin, Type}) ->
  case backend() of
    nif -> nerlTensorNIF:l2_norm_nif(Bin, Type);
    erlang -> math:sqrt(lists:sum([V * V || V <- to_list(T)]))
  end.

%% @doc L2 distance ||A - B|| (equal dims) without building A - B (update norms).
-spec distance(nerltensor(), nerltensor()) -> float().
distance(A, B) ->
  [[_, SqDist] | _] = pairwise_sq_dist([A, B]),
  math:sqrt(SqDist).

%% @doc Symmetric matrix of squared L2 distances (Krum).
-spec pairwise_sq_dist([nerltensor()]) -> [[float()]].
pairwise_sq_dist([]) -> [];
pairwise_sq_dist(Ts = [{_, Type} | _]) ->
  Same = [convert(T, Type) || T <- Ts],
  case backend() of
    nif -> nerlTensorNIF:pairwise_sq_dist_nif([B || {B, _} <- Same], Type);
    erlang -> erl_pairwise_sq_dist(Same)
  end.

%% @doc Coordinate-wise median (even count: mean of the two middle values).
-spec coord_median([nerltensor()]) -> nerltensor().
coord_median(Ts = [{_, Type} | _]) ->
  Same = [convert(T, Type) || T <- Ts],
  case backend() of
    nif -> nerlTensorNIF:coord_median_nif([B || {B, _} <- Same], Type);
    erlang -> erl_coordinate(Same, fun median/1)
  end.

%% @doc Coordinate-wise mean after dropping the K smallest and K largest values.
-spec trimmed_mean([nerltensor()], non_neg_integer()) -> nerltensor().
trimmed_mean(Ts = [{_, Type} | _], K) when 2 * K < length(Ts) ->
  Same = [convert(T, Type) || T <- Ts],
  case backend() of
    nif -> nerlTensorNIF:trimmed_mean_nif([B || {B, _} <- Same], Type, K);
    erlang ->
      N = length(Ts),
      erl_coordinate(Same, fun(Col) ->
                              Kept = lists:sublist(lists:nthtail(K, lists:sort(Col)), N - 2 * K),
                              lists:sum(Kept) / length(Kept)
                            end)
  end.

%%%===================================================================
%%% Privacy / compression
%%%===================================================================

%% @doc T + N(0, Sigma^2), deterministic per Seed.
-spec gaussian_noise(nerltensor(), number(), integer()) -> nerltensor().
gaussian_noise(T, Sigma, _Seed) when Sigma == 0 -> T;
gaussian_noise(T = {Bin, Type}, Sigma, Seed) ->
  case backend() of
    nif -> nerlTensorNIF:gaussian_noise_nif(Bin, Type, float(Sigma), Seed);
    erlang ->
      {Dims, Vals} = erl_decode(T),
      S0 = rand:seed_s(exsss, {Seed, Seed bxor 16#5DEECE66D, 16#2545F491}),
      {Noisy, _} = lists:mapfoldl(fun(V, S) -> {G, S1} = rand:normal_s(S), {V + Sigma * G, S1} end, S0, Vals),
      erl_encode(Dims, Noisy, Type)
  end.

%% @doc Symmetric per chunk int8 quantization -> {ScalesBin(float32), Int8Bin, Dims}.
-spec quantize_int8(nerltensor(), pos_integer()) -> {binary(), binary(), tuple()}.
quantize_int8(T = {Bin, Type}, Chunk) ->
  case backend() of
    nif -> nerlTensorNIF:quantize_int8_nif(Bin, Type, Chunk);
    erlang ->
      {Dims, Vals} = erl_decode(T),
      Chunks = chunks(Vals, Chunk),
      Scales = [begin M = lists:max([abs(V) || V <- C]), S32 = f32(M / 127.0), S32 end || C <- Chunks],
      Data = << <<(q8(V, S)):8/signed>> || {C, S} <- lists:zip(Chunks, Scales), V <- C >>,
      {<< <<S:32/float-little>> || S <- Scales >>, Data, Dims}
  end.

%% @doc Inverse of quantize_int8/2.
-spec dequantize_int8(binary(), binary(), pos_integer(), tuple(), atom()) -> nerltensor().
dequantize_int8(ScalesBin, DataBin, Chunk, Dims, OutType) ->
  case backend() of
    nif -> nerlTensorNIF:dequantize_int8_nif(ScalesBin, DataBin, Chunk, Dims, OutType);
    erlang ->
      Scales = [S || <<S:32/float-little>> <= ScalesBin],
      Qs = [Q || <<Q:8/signed>> <= DataBin],
      Vals = lists:append([[Q * S || Q <- C] || {C, S} <- lists:zip(chunks(Qs, Chunk), Scales)]),
      erl_encode(Dims, Vals, OutType)
  end.

%% @doc Bytes of a payload / tensor on the wire (statistics).
-spec wire_bytes(term()) -> non_neg_integer().
wire_bytes({Bin, Type}) when is_binary(Bin), is_atom(Type) -> byte_size(Bin);
wire_bytes({ScalesBin, DataBin, _Dims}) when is_binary(ScalesBin), is_binary(DataBin) -> byte_size(ScalesBin) + byte_size(DataBin);
wire_bytes(Term) -> erlang:external_size(Term).

%%%===================================================================
%%% Update compression codecs
%%%===================================================================

%% @doc Per chunk int8 with unbiased stochastic rounding (q = floor(x / s + u),
%% u ~ U[0, 1) drawn per element from xoshiro256**(Seed)) -> {ScalesBin, Int8Bin, Dims}.
%% Same layout and scales as quantize_int8/2 (decoded by dequantize_int8/5).
-spec quantize_int8_stochastic(nerltensor(), pos_integer(), integer()) -> int8_block().
quantize_int8_stochastic(T = {Bin, Type}, Chunk, Seed) ->
  case codec_backend() of
    nif -> nerlTensorNIF:quantize_int8_stochastic_nif(Bin, Type, Chunk, Seed);
    erlang ->
      {Dims, Vals} = erl_decode(T),
      erl_quantize_chunks(Dims, Vals, Chunk, {stochastic, Seed})
  end.

%% @doc Per chunk int8 of W - Base (equal dims and type) without materializing
%% the difference. Rounding = nearest | Seed (stochastic rounding).
-spec delta_int8(nerltensor(), nerltensor(), pos_integer(), nearest | integer()) -> int8_block().
delta_int8(W = {BinW, Type}, Base, Chunk, Rounding) ->
  {BinB, Type} = convert(Base, Type),
  case codec_backend() of
    nif -> nerlTensorNIF:delta_int8_nif(BinW, BinB, Type, Chunk, Rounding);
    erlang ->
      {DimsW, VW} = erl_decode(W),
      {DimsB, VB} = erl_decode({BinB, Type}),
      DimsW =:= DimsB orelse erlang:error({nerlfed_tensor, {dims_mismatch, DimsW, DimsB}}),
      Mode = case Rounding of
               nearest -> nearest;
               Seed when is_integer(Seed) -> {stochastic, Seed}
             end,
      erl_quantize_chunks(DimsW, lists:zipwith(fun(A, B) -> A - B end, VW, VB), Chunk, Mode)
  end.

%% @doc The K coordinates with the largest |x| (ties: lowest index first)
%% -> {IdxBin, ValBin, Dims}. K is capped at the number of elements.
-spec topk(nerltensor(), non_neg_integer()) -> sparse().
topk(T = {Bin, Type}, K) ->
  case codec_backend() of
    nif -> nerlTensorNIF:topk_nif(Bin, Type, K);
    erlang ->
      {Dims, Vals} = erl_decode(T),
      erl_sparse(Dims, erl_topk_select(Vals, K))
  end.

%% @doc K distinct coordinates chosen uniformly (Floyd's algorithm over
%% xoshiro256**(Seed)) -> {IdxBin, ValBin, Dims}. Values are not rescaled.
-spec randk(nerltensor(), non_neg_integer(), integer()) -> sparse().
randk(T = {Bin, Type}, K, Seed) ->
  case codec_backend() of
    nif -> nerlTensorNIF:randk_nif(Bin, Type, K, Seed);
    erlang ->
      {Dims, Vals} = erl_decode(T),
      erl_sparse(Dims, erl_gather(Vals, erl_floyd(length(Vals), K, Seed)))
  end.

%% @doc Dense tensor of OutType from a sparse update (zeros elsewhere, duplicates summed).
-spec sparse_to_dense(sparse(), atom()) -> nerltensor().
sparse_to_dense({IdxBin, ValBin, Dims}, OutType) ->
  case codec_backend() of
    nif -> nerlTensorNIF:sparse_to_dense_nif(IdxBin, ValBin, Dims, OutType);
    erlang ->
      {X, Y, Z} = Dims,
      N = X * Y * Z,
      Arr = lists:foldl(fun({I, V}, A) -> array:set(I, array:get(I, A) + V, A) end,
                        array:new(N, [{default, 0.0}, fixed]), erl_sparse_pairs(IdxBin, ValBin, N)),
      erl_encode(Dims, array:to_list(Arr), OutType)
  end.

%% @doc Error feedback compression: C = Delta + Residual (undefined = zeros),
%% send Method(C, K) and keep NewResidual = C - sent (type of Delta).
%% Method = topk | randk. Returns {Sparse, NewResidual}.
-spec ef_compress(nerltensor(), nerltensor() | undefined, topk | randk, non_neg_integer(), integer()) -> {sparse(), nerltensor()}.
ef_compress(D = {BinD, Type}, Residual, Method, K, Seed) when Method =:= topk; Method =:= randk ->
  ResBin = case Residual of
             undefined -> undefined;
             _ -> element(1, convert(Residual, Type))
           end,
  case codec_backend() of
    nif -> nerlTensorNIF:ef_compress_nif(BinD, ResBin, Type, Method, K, Seed);
    erlang ->
      {Dims, VD} = erl_decode(D),
      C = case ResBin of
            undefined -> VD;
            _ ->
              {DimsR, VR} = erl_decode({ResBin, Type}),
              DimsR =:= Dims orelse erlang:error({nerlfed_tensor, {dims_mismatch, Dims, DimsR}}),
              lists:zipwith(fun(A, B) -> A + B end, VD, VR)
          end,
      Picked = case Method of
                 topk -> erl_topk_select(C, K);
                 randk -> erl_gather(C, erl_floyd(length(C), K, Seed))
               end,
      Sent = maps:from_list([{I, f32(V)} || {I, V} <- Picked]),
      {NewRes, _} = lists:mapfoldl(fun(V, I) -> {V - maps:get(I, Sent, 0.0), I + 1} end, 0, C),
      {erl_sparse(Dims, Picked), erl_encode(Dims, NewRes, Type)}
  end.

%% @doc Coordinates sent for a sparsification ratio: max(1, ceil(Ratio * N)) capped at N.
-spec sparse_k(non_neg_integer(), number()) -> non_neg_integer().
sparse_k(N, Ratio) when Ratio > 0, Ratio =< 1 -> min(N, max(1, ceil(Ratio * N))).

%%%===================================================================
%%% Streaming weighted sum (accumulator)
%%%===================================================================

%% @doc Accumulator of zeros with Dims; results are encoded in OutType.
-spec acc_new({pos_integer(), pos_integer(), pos_integer()}, atom()) -> accumulator().
acc_new(Dims = {X, Y, Z}, OutType) ->
  case codec_backend() of
    nif -> {nerl_acc, nif, nerlTensorNIF:acc_new_nif(Dims, OutType)};
    erlang -> {nerl_acc, erlang, Dims, OutType, lists:duplicate(X * Y * Z, 0.0), 0}
  end.

%% @doc Sum += W * T. Returns {Acc, ||T||}.
-spec acc_add(accumulator(), nerltensor(), number()) -> {accumulator(), float()}.
acc_add(Acc = {nerl_acc, nif, Ref}, {Bin, Type}, W) ->
  {Acc, nerlTensorNIF:acc_add_nif(Ref, Bin, Type, float(W))};
acc_add({nerl_acc, erlang, Dims, OutType, Sum, Count}, T, W) ->
  {TDims, Vals} = erl_decode(T),
  TDims =:= Dims orelse erlang:error({nerlfed_tensor, {dims_mismatch, Dims, TDims}}),
  {{nerl_acc, erlang, Dims, OutType, lists:zipwith(fun(S, V) -> S + W * V end, Sum, Vals), Count + 1}, norm(Vals)}.

%% @doc Sum += W * dequantize(Block). Block = {ScalesBin, Int8Bin, Dims, Chunk}. Returns {Acc, ||Block||}.
-spec acc_add_int8(accumulator(), tuple(), number()) -> {accumulator(), float()}.
acc_add_int8(Acc = {nerl_acc, nif, Ref}, {Scales, Data, _Dims, Chunk}, W) ->
  {Acc, nerlTensorNIF:acc_add_int8_nif(Ref, Scales, Data, Chunk, float(W))};
acc_add_int8(Acc = {nerl_acc, erlang, Dims, _OutType, _Sum, _Count}, {Scales, Data, Dims, Chunk}, W) ->
  acc_add(Acc, dequantize_int8(Scales, Data, Chunk, Dims, double), W);
acc_add_int8({nerl_acc, erlang, Dims, _, _, _}, {_, _, BlockDims, _}, _W) ->
  erlang:error({nerlfed_tensor, {dims_mismatch, Dims, BlockDims}}).

%% @doc Sum[I] += W * V for a sparse update {IdxBin, ValBin, Dims}. Returns {Acc, ||V||}.
-spec acc_add_sparse(accumulator(), sparse(), number()) -> {accumulator(), float()}.
acc_add_sparse(Acc = {nerl_acc, nif, Ref}, {IdxBin, ValBin, _Dims}, W) ->
  {Acc, nerlTensorNIF:acc_add_sparse_nif(Ref, IdxBin, ValBin, float(W))};
acc_add_sparse({nerl_acc, erlang, Dims = {X, Y, Z}, OutType, Sum, Count}, {IdxBin, ValBin, _}, W) ->
  Pairs = erl_sparse_pairs(IdxBin, ValBin, X * Y * Z),
  Arr = lists:foldl(fun({I, V}, A) -> array:set(I, array:get(I, A) + W * V, A) end, array:from_list(Sum), Pairs),
  {{nerl_acc, erlang, Dims, OutType, array:to_list(Arr), Count + 1}, norm([V || {_, V} <- Pairs])}.

%% @doc Scale * Sum encoded in the output type of the accumulator.
-spec acc_result(accumulator(), number()) -> nerltensor().
acc_result({nerl_acc, nif, Ref}, Scale) -> nerlTensorNIF:acc_result_nif(Ref, float(Scale));
acc_result({nerl_acc, erlang, Dims, OutType, Sum, _Count}, Scale) -> erl_encode(Dims, [Scale * S || S <- Sum], OutType).

%% @doc Sum = 0 (the native accumulator reuses its memory).
-spec acc_reset(accumulator()) -> accumulator().
acc_reset(Acc = {nerl_acc, nif, Ref}) -> ok = nerlTensorNIF:acc_reset_nif(Ref), Acc;
acc_reset({nerl_acc, erlang, Dims = {X, Y, Z}, OutType, _Sum, _Count}) ->
  {nerl_acc, erlang, Dims, OutType, lists:duplicate(X * Y * Z, 0.0), 0}.

%% @doc Number of adds since the last reset.
-spec acc_count(accumulator()) -> non_neg_integer().
acc_count({nerl_acc, nif, Ref}) -> nerlTensorNIF:acc_count_nif(Ref);
acc_count({nerl_acc, erlang, _Dims, _OutType, _Sum, Count}) -> Count.

%%%===================================================================
%%% xoshiro256** (Blackman & Vigna) seeded with splitmix64 - the exact
%%% stream of src_cpp/nerltensor/NerlTensorCompression.cpp
%%%===================================================================

%% @doc Generator state of a seed (negative seeds are taken modulo 2^64, like the NIF).
-spec xoshiro_seed(integer()) -> {non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer()}.
xoshiro_seed(Seed) ->
  {A, S1} = splitmix64(Seed band ?MASK64),
  {B, S2} = splitmix64(S1),
  {C, S3} = splitmix64(S2),
  {D, _} = splitmix64(S3),
  {A, B, C, D}.

%% @doc {Next 64 bit output, State}.
xoshiro_next({S0, S1, S2, S3}) ->
  Result = (rotl64((S1 * 5) band ?MASK64, 7) * 9) band ?MASK64,
  T = (S1 bsl 17) band ?MASK64,
  S2a = S2 bxor S0,
  S3a = S3 bxor S1,
  S1a = S1 bxor S2a,
  S0a = S0 bxor S3a,
  {Result, {S0a, S1a, S2a bxor T, rotl64(S3a, 45)}}.

%% @doc {U in [0, 1), State}: (next >> 11) * 2^-53.
xoshiro_uniform(State) ->
  {X, State1} = xoshiro_next(State),
  {(X bsr 11) * ?TWO_POW_MINUS_53, State1}.

%% @doc {R in [0, Bound), State}: ((next >> 32) * Bound) >> 32 (Bound =< 2^32).
xoshiro_below(Bound, State) ->
  {X, State1} = xoshiro_next(State),
  {((X bsr 32) * Bound) bsr 32, State1}.

splitmix64(State) ->
  S = (State + 16#9E3779B97F4A7C15) band ?MASK64,
  Z1 = ((S bxor (S bsr 30)) * 16#BF58476D1CE4E5B9) band ?MASK64,
  Z2 = ((Z1 bxor (Z1 bsr 27)) * 16#94D049BB133111EB) band ?MASK64,
  {Z2 bxor (Z2 bsr 31), S}.

rotl64(X, K) -> ((X bsl K) bor (X bsr (64 - K))) band ?MASK64.

%%%===================================================================
%%% Pure Erlang codec (same layouts as src_cpp/nerltensor/NerlTensorCodec.h)
%%%===================================================================

erl_decode_dims({Bin, Type}) ->
  case lists:member(Type, ?LEGACY_TYPES) of
    true ->
      Size = elem_size(Type),
      <<XB:Size/binary, YB:Size/binary, ZB:Size/binary, Data/binary>> = Bin,
      {{dim(dec(XB, Type)), dim(dec(YB, Type)), dim(dec(ZB, Type))}, Data};
    false ->
      <<X:32/unsigned-little, Y:32/unsigned-little, Z:32/unsigned-little, Data/binary>> = Bin,
      {{X, Y, Z}, Data}
  end.

erl_decode(T = {_Bin, Type}) ->
  {Dims, Data} = erl_decode_data(T),
  Size = elem_size(Type),
  {Dims, [dec(E, Type) || <<E:Size/binary>> <= Data]}.

%% {Dims, DataBinary} with the data size checked against the dims.
erl_decode_data(T = {_Bin, Type}) ->
  {Dims = {X, Y, Z}, Data} = erl_decode_dims(T),
  byte_size(Data) =:= X * Y * Z * elem_size(Type) orelse erlang:error({nerlfed_tensor, {bad_size, Dims, byte_size(Data)}}),
  {Dims, Data}.

erl_encode(Dims = {X, Y, Z}, Vals, Type) ->
  length(Vals) =:= X * Y * Z orelse erlang:error({nerlfed_tensor, {bad_length, Dims, length(Vals)}}),
  {<<(erl_header(Dims, Type))/binary, << <<(enc(V, Type))/binary>> || V <- Vals >>/binary>>, Type}.

erl_header({X, Y, Z}, Type) ->
  case lists:member(Type, ?LEGACY_TYPES) of
    true -> << <<(enc(float(D), Type))/binary>> || D <- [X, Y, Z] >>;
    false -> <<X:32/unsigned-little, Y:32/unsigned-little, Z:32/unsigned-little>>
  end.

elem_size(double) -> 8;
elem_size(float) -> 4;
elem_size(int32) -> 4;
elem_size(int16) -> 2;
elem_size(float16) -> 2;
elem_size(bfloat16) -> 2;
elem_size(uint8) -> 1;
elem_size(int8) -> 1;
elem_size(Other) -> erlang:error({nerlfed_tensor, {unsupported_type, Other}}).

%% non finite values (NaN / Inf) do not match Erlang float segments: decode as 0.0
dec(<<V:64/float-little>>, double) -> V;
dec(<<V:32/float-little>>, float) -> V;
dec(<<V:32/signed-little>>, int32) -> float(V);
dec(<<V:16/signed-little>>, int16) -> float(V);
dec(<<V:16/float-little>>, float16) -> V;
dec(<<B:16/unsigned-little>>, bfloat16) ->
  case <<(B bsl 16):32/unsigned-little>> of
    <<V:32/float-little>> -> V;
    _ -> 0.0
  end;
dec(<<V:8/unsigned>>, uint8) -> float(V);
dec(<<V:8/signed>>, int8) -> float(V);
dec(_, _) -> 0.0.

enc(V, double) -> <<V:64/float-little>>;
enc(V, float) -> <<(clamp(V, 3.4028234663852886e38)):32/float-little>>;
enc(V, int32) -> <<(sat(V, -2147483648, 2147483647)):32/signed-little>>;
enc(V, int16) -> <<(sat(V, -32768, 32767)):16/signed-little>>;
enc(V, float16) -> <<(clamp(V, 65504.0)):16/float-little>>;
enc(V, bfloat16) ->
  <<Bits:32/unsigned-little>> = <<(clamp(V, 3.3895313892515355e38)):32/float-little>>,
  Rounded = (Bits + 16#7FFF + ((Bits bsr 16) band 1)) bsr 16, % round to nearest even
  <<(Rounded band 16#FFFF):16/unsigned-little>>;
enc(V, uint8) -> <<(sat(V, 0, 255)):8/unsigned>>;
enc(V, int8) -> <<(sat(V, -128, 127)):8/signed>>.

clamp(V, Max) -> max(-Max, min(Max, float(V))).
sat(V, Lo, Hi) -> max(Lo, min(Hi, round(V))).
dim(D) -> round(D).

f32(V) -> <<F:32/float-little>> = <<(float(V)):32/float-little>>, F.

q8(_V, S) when S == 0 -> 0;
q8(V, S) -> max(-127, min(127, round(V / S))).

%% ---- compression helpers (pure Erlang backend) ----------------------------------

%% per chunk int8: Mode = nearest | {stochastic, Seed} (one draw per element, in order)
erl_quantize_chunks(Dims, Vals, Chunk, Mode) ->
  Chunks = chunks(Vals, Chunk),
  Scales = [f32(lists:max([0.0 | [abs(V) || V <- C]]) / 127.0) || C <- Chunks],
  Rng0 = case Mode of
           nearest -> undefined;
           {stochastic, Seed} -> xoshiro_seed(Seed)
         end,
  {QChunks, _} = lists:mapfoldl(fun({C, S}, Rng) -> lists:mapfoldl(fun(V, R) -> q8_mode(V, S, R) end, Rng, C) end,
                                Rng0, lists:zip(Chunks, Scales)),
  {<< <<Sc:32/float-little>> || Sc <- Scales >>, << <<Q:8/signed>> || C <- QChunks, Q <- C >>, Dims}.

q8_mode(V, S, undefined) -> {q8(V, S), undefined};
q8_mode(V, S, Rng) ->
  {U, Rng1} = xoshiro_uniform(Rng),
  Q = case S == 0 of
        true -> 0;
        false -> max(-127, min(127, trunc(math:floor(V / S + U))))
      end,
  {Q, Rng1}.

%% [{Index, Value}] of the K largest |V| (ties: lowest index), sorted by index
erl_topk_select(Vals, K) ->
  Indexed = lists:zip(lists:seq(0, length(Vals) - 1), Vals),
  Ranked = lists:sort([{-abs(V), I, V} || {I, V} <- Indexed]),
  lists:sort([{I, V} || {_, I, V} <- lists:sublist(Ranked, min(K, length(Vals)))]).

%% Floyd's sampling of K distinct indices of [0, N), sorted (same stream as the NIF)
erl_floyd(N, K0, Seed) ->
  K = min(K0, N),
  {Picked, _} = lists:foldl(fun(J, {Set, Rng}) ->
                              {R, Rng1} = xoshiro_below(J + 1, Rng),
                              Pick = case maps:is_key(R, Set) of
                                       true -> J;
                                       false -> R
                                     end,
                              {Set#{Pick => true}, Rng1}
                            end, {#{}, xoshiro_seed(Seed)}, lists:seq(N - K, N - 1)),
  lists:sort(maps:keys(Picked)).

erl_gather(Vals, Indices) ->
  Tuple = list_to_tuple(Vals),
  [{I, element(I + 1, Tuple)} || I <- Indices].

erl_sparse(Dims, Pairs) ->
  {<< <<I:32/unsigned-little>> || {I, _} <- Pairs >>, << <<(enc(V, float))/binary>> || {_, V} <- Pairs >>, Dims}.

erl_sparse_pairs(IdxBin, ValBin, N) ->
  byte_size(IdxBin) rem 4 =:= 0 andalso byte_size(IdxBin) =:= byte_size(ValBin)
    orelse erlang:error({nerlfed_tensor, bad_sparse_lengths}),
  Idx = [I || <<I:32/unsigned-little>> <= IdxBin],
  [I < N orelse erlang:error({nerlfed_tensor, {sparse_index_out_of_range, I}}) || I <- Idx],
  lists:zip(Idx, [dec(V, float) || <<V:4/binary>> <= ValBin]).

norm(Vals) -> math:sqrt(lists:sum([V * V || V <- Vals])).

same_dims([{Dims, _} | Rest]) ->
  [D =:= Dims orelse erlang:error({nerlfed_tensor, {dims_mismatch, Dims, D}}) || {D, _} <- Rest],
  Dims.

sum_lists([L]) -> L;
sum_lists([L1, L2 | Rest]) -> sum_lists([lists:zipwith(fun(A, B) -> A + B end, L1, L2) | Rest]).

erl_zip(A = {_, Type}, B, F) ->
  {DimsA, VA} = erl_decode(A),
  {DimsB, VB} = erl_decode(B),
  DimsA =:= DimsB orelse erlang:error({nerlfed_tensor, {dims_mismatch, DimsA, DimsB}}),
  erl_encode(DimsA, lists:zipwith(F, VA, VB), Type).

%% Robust kernels (slow reference path when the NIF is not loaded), column
%% blocked like the native ones: ?ERL_BLOCK coordinates of every tensor are
%% decoded at a time, so the intermediate lists are O(N x block) instead of N
%% decoded copies of the model plus their transpose. Per coordinate the values
%% are reduced exactly as with everything decoded.
-define(ERL_BLOCK, 4096).

%% F(Column) for every coordinate -> tensor of the inputs' type and dims.
erl_coordinate(Ts = [{_, Type} | _], F) ->
  {Dims, Datas} = erl_block_inputs(Ts),
  Blocks = erl_fold_blocks(Datas, Type,
                           fun(Rows, Acc) -> [<< <<(enc(F(Col), Type))/binary>> || Col <- transpose(Rows) >> | Acc] end, []),
  {iolist_to_binary([erl_header(Dims, Type) | lists:reverse(Blocks)]), Type}.

%% Symmetric matrix of Σ (A - B)², each pair summed in coordinate order.
erl_pairwise_sq_dist(Ts = [{_, Type} | _]) ->
  {_Dims, Datas} = erl_block_inputs(Ts),
  N = length(Datas),
  Pairs = [{I, J} || I <- lists:seq(1, N), J <- lists:seq(I + 1, N)],
  Sums = erl_fold_blocks(Datas, Type,
                         fun(Rows, Acc) ->
                             R = list_to_tuple(Rows),
                             [sq_dist(element(I, R), element(J, R), S) || {{I, J}, S} <- lists:zip(Pairs, Acc)]
                         end, [0 || _ <- Pairs]),
  M = maps:from_list(lists:zip(Pairs, Sums)),
  [[pair_dist(I, J, M) || J <- lists:seq(1, N)] || I <- lists:seq(1, N)].

pair_dist(I, I, _M) -> 0.0;
pair_dist(I, J, M) when I < J -> maps:get({I, J}, M);
pair_dist(I, J, M) -> maps:get({J, I}, M).

%% {Dims, [DataBinary]}: every tensor checked, all with the same dims.
erl_block_inputs(Ts) ->
  Decoded = [erl_decode_data(T) || T <- Ts],
  {same_dims(Decoded), [D || {_, D} <- Decoded]}.

%% Fun(Rows, Acc) over consecutive blocks of ?ERL_BLOCK coordinates, Rows = the
%% decoded values of the block, one list per tensor.
erl_fold_blocks(Datas = [D | _], Type, Fun, Acc0) ->
  Size = elem_size(Type),
  erl_fold_blocks(Datas, Type, Size, 0, byte_size(D) div Size, Fun, Acc0).

erl_fold_blocks(_Datas, _Type, _Size, Off, N, _Fun, Acc) when Off >= N -> Acc;
erl_fold_blocks(Datas, Type, Size, Off, N, Fun, Acc) ->
  Count = min(?ERL_BLOCK, N - Off),
  Rows = [[dec(E, Type) || <<E:Size/binary>> <= binary:part(D, Off * Size, Count * Size)] || D <- Datas],
  erl_fold_blocks(Datas, Type, Size, Off + Count, N, Fun, Fun(Rows, Acc)).

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

median(Col) ->
  S = lists:sort(Col),
  N = length(S),
  case N rem 2 of
    1 -> lists:nth(N div 2 + 1, S);
    0 -> (lists:nth(N div 2, S) + lists:nth(N div 2 + 1, S)) / 2
  end.

%% Acc + Σ (X - Y)² in list order (the same additions as lists:sum over the whole tensors)
sq_dist([X | Xs], [Y | Ys], Acc) -> D = X - Y, sq_dist(Xs, Ys, Acc + D * D);
sq_dist([], [], Acc) -> Acc.

chunks([], _N) -> [];
chunks(L, N) when length(L) =< N -> [L];
chunks(L, N) -> {H, T} = lists:split(N, L), [H | chunks(T, N)].

map2_fun(add) -> fun(A, B) -> A + B end;
map2_fun(sub) -> fun(A, B) -> A - B end;
map2_fun(mul) -> fun(A, B) -> A * B end;
map2_fun('div') -> fun(_A, B) when B == 0 -> 0.0; (A, B) -> A / B end;
map2_fun(max) -> fun(A, B) -> max(A, B) end;
map2_fun(min) -> fun(A, B) -> min(A, B) end.

map1_fun(sqrt, _) -> fun(V) -> math:sqrt(max(V, 0.0)) end;
map1_fun(square, _) -> fun(V) -> V * V end;
map1_fun(abs, _) -> fun(V) -> abs(V) end;
map1_fun(sign, _) -> fun(V) when V > 0 -> 1.0; (V) when V < 0 -> -1.0; (_) -> 0.0 end;
map1_fun(add_scalar, A) -> fun(V) -> V + A end;
map1_fun(clip_value, A) -> fun(V) -> max(-A, min(A, V)) end;
map1_fun(fill, A) -> fun(_) -> A end.
