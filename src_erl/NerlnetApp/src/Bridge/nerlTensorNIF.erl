%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% Nerlnet - backend independent NerlTensor operations (libnerltensor_nif.so)
%%%
%%% Always built, so conversions, federated averaging, quantization and update
%%% compression are available with libtorch workers, ONNX workers or both.
%%% A NerlTensor is {Binary, Type}; see src_cpp/nerltensor/NerlTensorCodec.h.
%%%
%%% Quantization example (FP32 sensor data sent as FP16):
%%%   {Bin16, float16} = nerlTensorNIF:convert(Bin32, float, float16)
%%%-------------------------------------------------------------------
-module(nerlTensorNIF).
-author("David Leon").

-include("nerlTensorNIF.hrl").

-export([init/0, nif_preload/0, is_loaded/0]).
-export([encode_nif/2, decode_nif/2, convert_nif/3, sum_nif/3, scalar_multiplication_nif/3, dims_nif/2, types_nif/0]).
-export([weighted_sum_nif/4, axpby_nif/5, map2_nif/4, map1_nif/4, l2_norm_nif/2, pairwise_sq_dist_nif/2]).
-export([coord_median_nif/2, trimmed_mean_nif/3, gaussian_noise_nif/4, quantize_int8_nif/3, dequantize_int8_nif/5]).
-export([quantize_int8_stochastic_nif/4, delta_int8_nif/5, topk_nif/3, randk_nif/4, sparse_to_dense_nif/4, ef_compress_nif/6]).
-export([acc_new_nif/2, acc_add_nif/4, acc_add_int8_nif/5, acc_add_sparse_nif/4, acc_result_nif/1, acc_result_nif/2,
         acc_reset_nif/1, acc_count_nif/1]).
-export([convert/3, quantize/2, dequantize/2, average/1, payload_bytes/2]).

-on_load(init/0).

%% home/0, build_dir/0, ... (local functions: usable inside -on_load)
-include("../nerl_paths.hrl").

%% Library: build_dir() of nerl_paths.hrl ($NERLNET_BUILD_DIR, else <home>/build/release)
init() ->
    case build_dir() of
        {ok, Dir} -> erlang:load_nif(filename:join(Dir, ?NERLTENSOR_NIF_LIB), 0);
        {error, Reason} -> {error, {nerltensor_nif_not_loaded, Reason}}
    end.

nif_preload() -> done.

%% true when the native library is available (used to choose fallbacks).
is_loaded() ->
    try types_nif() of
        Types when is_list(Types) -> true
    catch
        _:_ -> false
    end.

%%% ------------------------------------------------------------------
%%% NIFs
%%% ------------------------------------------------------------------

%% [X, Y, Z | Data] -> {Binary, Type}
encode_nif(_XYZList, _Type) -> exit(nif_library_not_loaded).
%% {Binary, Type} -> {[X, Y, Z | Data], erl_float | erl_int}
decode_nif(_Binary, _Type) -> exit(nif_library_not_loaded).
%% Re-encode into another type (quantize / dequantize) -> {Binary, ToType}
convert_nif(_Binary, _FromType, _ToType) -> exit(nif_library_not_loaded).
%% Element-wise sum of two tensors with equal type and dims -> {Binary, Type}
sum_nif(_BinaryA, _BinaryB, _Type) -> exit(nif_library_not_loaded).
%% Element-wise multiplication by a scalar -> {Binary, Type}
scalar_multiplication_nif(_Binary, _Type, _Scalar) -> exit(nif_library_not_loaded).
%% {X, Y, Z} of a tensor (validates the binary size)
dims_nif(_Binary, _Type) -> exit(nif_library_not_loaded).
%% All supported binary types
types_nif() -> exit(nif_library_not_loaded).

%%% Federated learning operations (math in double; all tensors share Type and dims)

%% Weighted sum Σ W_i * X_i of equal-dims tensors (same non-empty list lengths) -> {Binary, OutType}
weighted_sum_nif(_Binaries, _Type, _Weights, _OutType) -> exit(nif_library_not_loaded).
%% A * X + B * Y -> {Binary, Type}
axpby_nif(_BinaryX, _BinaryY, _Type, _A, _B) -> exit(nif_library_not_loaded).
%% Element-wise Op in add | sub | mul | div | max | min (div by 0 -> 0.0) -> {Binary, Type}
map2_nif(_Op, _BinaryA, _BinaryB, _Type) -> exit(nif_library_not_loaded).
%% Element-wise Op in sqrt | square | abs | sign | add_scalar | clip_value | fill (Arg used by the last three) -> {Binary, Type}
map1_nif(_Op, _Binary, _Type, _Arg) -> exit(nif_library_not_loaded).
%% L2 norm sqrt(Σ x²) -> float()
l2_norm_nif(_Binary, _Type) -> exit(nif_library_not_loaded).
%% Robust kernels below are column blocked: extra memory O(N x block + N²), never a
%% double copy of every update.
%% Symmetric matrix of squared L2 distances between tensors (Krum) -> [[float()]]
%% (no fused multiply-add: same distances on every platform; a non finite distance raises)
pairwise_sq_dist_nif(_Binaries, _Type) -> exit(nif_library_not_loaded).
%% Coordinate-wise median (even count: mean of the two middle values) -> {Binary, Type}
coord_median_nif(_Binaries, _Type) -> exit(nif_library_not_loaded).
%% Coordinate-wise mean without the TrimK smallest and TrimK largest values (2*TrimK < length) -> {Binary, Type}
trimmed_mean_nif(_Binaries, _Type, _TrimK) -> exit(nif_library_not_loaded).
%% X + N(0, Sigma²), deterministic per Seed on every platform -> {Binary, Type}
gaussian_noise_nif(_Binary, _Type, _Sigma, _Seed) -> exit(nif_library_not_loaded).
%% Symmetric per-chunk int8 quantization -> {ScalesBin (float32 LE per chunk), DataBin (raw int8), {X, Y, Z}}
quantize_int8_nif(_Binary, _Type, _ChunkSize) -> exit(nif_library_not_loaded).
%% Inverse of quantize_int8_nif -> {Binary, OutType}
dequantize_int8_nif(_ScalesBin, _DataBin, _ChunkSize, _Dims, _OutType) -> exit(nif_library_not_loaded).

%%% Update compression (src_cpp/nerltensor/NerlTensorCompression.h). Seeded
%%% functions use xoshiro256** (splitmix64 seeding): nerlFedTensor reproduces
%%% them bit for bit in Erlang.

%% Per-chunk int8 with unbiased stochastic rounding -> {ScalesBin, DataBin, {X, Y, Z}} (dequantize_int8_nif decodes it)
quantize_int8_stochastic_nif(_Binary, _Type, _ChunkSize, _Seed) -> exit(nif_library_not_loaded).
%% Per-chunk int8 of W - Base without materializing the difference; Rounding = nearest | Seed (stochastic)
delta_int8_nif(_BinaryW, _BinaryBase, _Type, _ChunkSize, _Rounding) -> exit(nif_library_not_loaded).
%% K largest |x| (ties: lowest index) -> {IdxBin (uint32 LE, ascending), ValBin (float32 LE), {X, Y, Z}}
topk_nif(_Binary, _Type, _K) -> exit(nif_library_not_loaded).
%% K distinct seeded random coordinates (Floyd) -> {IdxBin, ValBin, {X, Y, Z}}
randk_nif(_Binary, _Type, _K, _Seed) -> exit(nif_library_not_loaded).
%% Inverse of topk_nif / randk_nif (duplicates are summed) -> {Binary, OutType}
sparse_to_dense_nif(_IdxBin, _ValBin, _Dims, _OutType) -> exit(nif_library_not_loaded).
%% Error feedback: compress Delta + Residual (undefined = zeros) with Method topk | randk
%% -> {{IdxBin, ValBin, {X, Y, Z}}, {NewResidualBin, Type}}
ef_compress_nif(_DeltaBin, _ResidualBin, _Type, _Method, _K, _Seed) -> exit(nif_library_not_loaded).

%%% Streaming weighted sum (mutex guarded resource, double accumulation, memory O(model))

%% New accumulator of zeros with dims {X, Y, Z}; results are encoded in OutType -> Ref
acc_new_nif(_Dims, _OutType) -> exit(nif_library_not_loaded).
%% Sum += W * X -> L2 norm of X (float)
acc_add_nif(_Ref, _Binary, _Type, _W) -> exit(nif_library_not_loaded).
%% Sum += W * dequantize(int8 block) -> L2 norm of the dequantized block
acc_add_int8_nif(_Ref, _ScalesBin, _DataBin, _ChunkSize, _W) -> exit(nif_library_not_loaded).
%% Sum[Idx] += W * Val -> L2 norm of the values
acc_add_sparse_nif(_Ref, _IdxBin, _ValBin, _W) -> exit(nif_library_not_loaded).
%% Sum (or Scale * Sum) -> {Binary, OutType}
acc_result_nif(_Ref) -> exit(nif_library_not_loaded).
acc_result_nif(_Ref, _Scale) -> exit(nif_library_not_loaded).
%% Sum = 0 -> ok
acc_reset_nif(_Ref) -> exit(nif_library_not_loaded).
%% Number of adds since the last reset
acc_count_nif(_Ref) -> exit(nif_library_not_loaded).

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

convert({Binary, FromType}, ToType) when FromType =:= ToType -> {Binary, ToType};
convert({Binary, FromType}, ToType) -> convert_nif(Binary, FromType, ToType).
convert(Binary, FromType, ToType) -> convert({Binary, FromType}, ToType).

%% Lower the precision of a tensor for transmission (e.g. float -> float16).
quantize(NerlTensor, WireType) -> convert(NerlTensor, WireType).
%% Back to a compute type (e.g. float16 -> float).
dequantize(NerlTensor, ComputeType) -> convert(NerlTensor, ComputeType).

%% Element-wise mean of a non-empty list of tensors with the same type and dims
%% (federated averaging). Accumulates in double precision to limit rounding.
average([{_Bin, Type} | _] = Tensors) ->
    N = length(Tensors),
    Doubles = [convert(T, double) || T <- Tensors],
    {SumBin, double} = lists:foldl(fun({Bin, double}, {Acc, double}) -> sum_nif(Acc, Bin, double) end,
                                   hd(Doubles), tl(Doubles)),
    {MeanBin, double} = scalar_multiplication_nif(SumBin, double, 1.0 / N),
    convert({MeanBin, double}, Type).

%% Bytes a tensor occupies on the wire (for communication statistics).
payload_bytes(Binary, _Type) when is_binary(Binary) -> byte_size(Binary).
