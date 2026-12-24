/*****************************************************
 * nerlTensorNIF (libnerltensor_nif.so)
 *
 * Backend independent NerlTensor operations for Erlang: always built, so
 * tensor conversion, federated averaging, quantization and update compression
 * work with libtorch workers, ONNX Runtime workers or both.
 *
 *   encode_nif(List, Type)                    -> {Binary, Type}
 *       List = [X, Y, Z | Data] (numbers)
 *   decode_nif(Binary, Type)                  -> {[X, Y, Z | Data], ListType}
 *       ListType = erl_float | erl_int
 *   convert_nif(Binary, FromType, ToType)     -> {Binary, ToType}   quantize/dequantize
 *   sum_nif(BinA, BinB, Type)                 -> {Binary, Type}
 *   scalar_multiplication_nif(Bin, Type, S)   -> {Binary, Type}
 *   dims_nif(Binary, Type)                    -> {X, Y, Z}
 *   types_nif()                               -> [atom()]
 *
 * Federated learning operations (math in double, inputs share type and dims):
 *   weighted_sum_nif(Bins, Type, Weights, OutType)       -> {Binary, OutType}   Σ w_i * x_i
 *   axpby_nif(BinX, BinY, Type, A, B)                    -> {Binary, Type}      A*x + B*y
 *   map2_nif(Op, BinA, BinB, Type)                       -> {Binary, Type}
 *       Op = add | sub | mul | div | max | min           (div by 0 -> 0.0)
 *   map1_nif(Op, Bin, Type, Arg)                         -> {Binary, Type}
 *       Op = sqrt | square | abs | sign | add_scalar | clip_value | fill
 *   l2_norm_nif(Bin, Type)                               -> float()
 *   pairwise_sq_dist_nif(Bins, Type)                     -> [[float()]]         Krum distances
 *   coord_median_nif(Bins, Type)                         -> {Binary, Type}
 *   trimmed_mean_nif(Bins, Type, TrimK)                  -> {Binary, Type}
 *       column blocked: extra memory O(N * block + N²), no double copy of the updates
 *   gaussian_noise_nif(Bin, Type, Sigma, Seed)           -> {Binary, Type}      deterministic per seed
 *   quantize_int8_nif(Bin, Type, ChunkSize)              -> {ScalesBin, DataBin, {X, Y, Z}}
 *   dequantize_int8_nif(ScalesBin, DataBin, ChunkSize, {X, Y, Z}, OutType) -> {Binary, OutType}
 *       ScalesBin = little endian float32 per chunk, DataBin = raw int8 values
 *
 * Update compression (see NerlTensorCompression.h):
 *   quantize_int8_stochastic_nif(Bin, Type, ChunkSize, Seed)   -> {ScalesBin, DataBin, {X, Y, Z}}   unbiased rounding
 *   delta_int8_nif(BinW, BinBase, Type, ChunkSize, Rounding)   -> {ScalesBin, DataBin, {X, Y, Z}}   int8 of W - Base
 *       Rounding = nearest | Seed (integer, stochastic rounding)
 *   topk_nif(Bin, Type, K)                                     -> {IdxBin, ValBin, {X, Y, Z}}
 *   randk_nif(Bin, Type, K, Seed)                              -> {IdxBin, ValBin, {X, Y, Z}}
 *       IdxBin = uint32 LE ascending indices, ValBin = float32 LE values
 *   sparse_to_dense_nif(IdxBin, ValBin, {X, Y, Z}, OutType)    -> {Binary, OutType}
 *   ef_compress_nif(DeltaBin, ResidualBin | undefined, Type, Method, K, Seed)
 *                                                              -> {{IdxBin, ValBin, {X, Y, Z}}, {ResidualBin, Type}}
 *       Method = topk | randk (error feedback: residual = what was not sent)
 *
 * Streaming weighted sum (accumulator resource, mutex guarded, memory O(model)):
 *   acc_new_nif({X, Y, Z}, OutType)                            -> Ref
 *   acc_add_nif(Ref, Bin, Type, W)                             -> float()   L2 norm of the input
 *   acc_add_int8_nif(Ref, ScalesBin, DataBin, ChunkSize, W)    -> float()
 *   acc_add_sparse_nif(Ref, IdxBin, ValBin, W)                 -> float()
 *   acc_result_nif(Ref) / acc_result_nif(Ref, Scale)           -> {Binary, OutType}  Scale * Σ W_i * X_i
 *   acc_reset_nif(Ref)                                         -> ok
 *   acc_count_nif(Ref)                                         -> integer()  adds since the last reset
 *
 * Malformed input raises badarg; codec errors raise {nerltensor_error, Msg}.
 *****************************************************/
#include <erl_nif.h>

#include <cmath>
#include <cstring>
#include <string>
#include <vector>

#include "NerlTensorCodec.h"
#include "NerlTensorCompression.h"

using namespace nerltensor;

namespace
{

ERL_NIF_TERM make_atom(ErlNifEnv *env, const char *name)
{
    ERL_NIF_TERM atom;
    if (enif_make_existing_atom(env, name, &atom, ERL_NIF_LATIN1)) return atom;
    return enif_make_atom(env, name);
}

bool get_type(ErlNifEnv *env, ERL_NIF_TERM term, NerlTensorType &out)
{
    char buf[32];
    if (!enif_get_atom(env, term, buf, sizeof(buf), ERL_NIF_LATIN1)) return false;
    return tensor_type_from_string(buf, out);
}

ERL_NIF_TERM make_bin(ErlNifEnv *env, const std::vector<unsigned char> &data)
{
    ERL_NIF_TERM term;
    unsigned char *dst = enif_make_new_binary(env, data.size(), &term);
    if (!data.empty()) std::memcpy(dst, data.data(), data.size());
    return term;
}

ERL_NIF_TERM make_tensor(ErlNifEnv *env, const std::vector<unsigned char> &data, NerlTensorType t)
{
    return enif_make_tuple2(env, make_bin(env, data), make_atom(env, tensor_type_name(t)));
}

ERL_NIF_TERM raise(ErlNifEnv *env, const std::string &msg)
{
    ERL_NIF_TERM reason;
    unsigned char *dst = enif_make_new_binary(env, msg.size(), &reason);
    std::memcpy(dst, msg.data(), msg.size());
    return enif_raise_exception(env, enif_make_tuple2(env, make_atom(env, "nerltensor_error"), reason));
}

template <typename F>
ERL_NIF_TERM guarded(ErlNifEnv *env, F &&body)
{
    try
    {
        return body();
    }
    catch (const CodecError &e)
    {
        return raise(env, e.what());
    }
    catch (const std::exception &e)
    {
        return raise(env, e.what());
    }
    catch (...)
    {
        return raise(env, "unknown C++ exception");
    }
}

bool get_number(ErlNifEnv *env, ERL_NIF_TERM term, double &out)
{
    if (enif_get_double(env, term, &out)) return true;
    ErlNifSInt64 i;
    if (enif_get_int64(env, term, &i))
    {
        out = static_cast<double>(i);
        return true;
    }
    return false;
}

// [binary()] -> views into the (immutable, env owned) binaries. Rejects empty lists.
bool get_binary_list(ErlNifEnv *env, ERL_NIF_TERM list, std::vector<TensorView> &out)
{
    unsigned len = 0;
    if (!enif_get_list_length(env, list, &len) || len == 0) return false;
    out.clear();
    out.reserve(len);
    ERL_NIF_TERM head, tail = list;
    while (enif_get_list_cell(env, tail, &head, &tail))
    {
        ErlNifBinary bin;
        if (!enif_inspect_binary(env, head, &bin)) return false;
        out.push_back(TensorView{bin.data, bin.size});
    }
    return true;
}

// [number()] -> doubles. Rejects empty lists.
bool get_number_list(ErlNifEnv *env, ERL_NIF_TERM list, std::vector<double> &out)
{
    unsigned len = 0;
    if (!enif_get_list_length(env, list, &len) || len == 0) return false;
    out.clear();
    out.reserve(len);
    ERL_NIF_TERM head, tail = list;
    while (enif_get_list_cell(env, tail, &head, &tail))
    {
        double v;
        if (!get_number(env, head, v)) return false;
        out.push_back(v);
    }
    return true;
}

// Positive integer (chunk sizes).
bool get_pos_size(ErlNifEnv *env, ERL_NIF_TERM term, size_t &out)
{
    ErlNifUInt64 v;
    if (!enif_get_uint64(env, term, &v) || v == 0) return false;
    out = static_cast<size_t>(v);
    return true;
}

// Any integer that fits 64 bits (negative seeds are reinterpreted as unsigned).
bool get_seed(ErlNifEnv *env, ERL_NIF_TERM term, uint64_t &out)
{
    ErlNifUInt64 u;
    if (enif_get_uint64(env, term, &u))
    {
        out = static_cast<uint64_t>(u);
        return true;
    }
    ErlNifSInt64 i;
    if (enif_get_int64(env, term, &i))
    {
        out = static_cast<uint64_t>(i);
        return true;
    }
    return false;
}

// {X, Y, Z} of positive integers.
bool get_dims_tuple(ErlNifEnv *env, ERL_NIF_TERM term, uint32_t dims[NERLTENSOR_DIMS])
{
    int arity = 0;
    const ERL_NIF_TERM *items;
    if (!enif_get_tuple(env, term, &arity, &items) || arity != NERLTENSOR_DIMS) return false;
    for (int i = 0; i < NERLTENSOR_DIMS; i++)
    {
        unsigned v;
        if (!enif_get_uint(env, items[i], &v) || v == 0) return false;
        dims[i] = static_cast<uint32_t>(v);
    }
    return true;
}

bool get_op_name(ErlNifEnv *env, ERL_NIF_TERM term, std::string &out)
{
    char buf[32];
    if (!enif_get_atom(env, term, buf, sizeof(buf), ERL_NIF_LATIN1)) return false;
    out = buf;
    return true;
}

ERL_NIF_TERM encode_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        NerlTensorType t;
        unsigned len = 0;
        if (!get_type(env, argv[1], t) || !enif_get_list_length(env, argv[0], &len) || len < NERLTENSOR_DIMS)
            return enif_make_badarg(env);
        std::vector<double> all(len);
        ERL_NIF_TERM head, tail = argv[0];
        for (unsigned i = 0; i < len; i++)
        {
            enif_get_list_cell(env, tail, &head, &tail);
            if (!get_number(env, head, all[i])) return enif_make_badarg(env);
        }
        uint32_t dims[NERLTENSOR_DIMS];
        for (int i = 0; i < NERLTENSOR_DIMS; i++)
        {
            // range check first: casting a double above UINT32_MAX to uint32_t is undefined behaviour
            if (!(all[i] >= 1.0 && all[i] <= 4294967295.0) || all[i] != std::floor(all[i])) return enif_make_badarg(env);
            dims[i] = static_cast<uint32_t>(all[i]);
        }
        std::vector<double> values(all.begin() + NERLTENSOR_DIMS, all.end());
        return make_tensor(env, encode(values, dims, t), t);
    });
}

ERL_NIF_TERM decode_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        NerlTensorType t;
        ErlNifBinary bin;
        if (!enif_inspect_binary(env, argv[0], &bin) || !get_type(env, argv[1], t)) return enif_make_badarg(env);
        Decoded d = decode(bin.data, bin.size, t);
        const bool is_float = tensor_type_is_float(t);
        std::vector<ERL_NIF_TERM> items;
        items.reserve(NERLTENSOR_DIMS + d.values.size());
        for (int i = 0; i < NERLTENSOR_DIMS; i++)
            items.push_back(is_float ? enif_make_double(env, d.dims[i]) : enif_make_int64(env, d.dims[i]));
        for (double v : d.values)
            items.push_back(is_float ? enif_make_double(env, v) : enif_make_int64(env, static_cast<ErlNifSInt64>(v)));
        ERL_NIF_TERM list = enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
        return enif_make_tuple2(env, list, make_atom(env, is_float ? "erl_float" : "erl_int"));
    });
}

ERL_NIF_TERM convert_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        NerlTensorType from, to;
        ErlNifBinary bin;
        if (!enif_inspect_binary(env, argv[0], &bin) || !get_type(env, argv[1], from) || !get_type(env, argv[2], to))
            return enif_make_badarg(env);
        return make_tensor(env, convert(bin.data, bin.size, from, to), to);
    });
}

ERL_NIF_TERM sum_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        NerlTensorType t;
        ErlNifBinary a, b;
        if (!enif_inspect_binary(env, argv[0], &a) || !enif_inspect_binary(env, argv[1], &b) || !get_type(env, argv[2], t))
            return enif_make_badarg(env);
        return make_tensor(env, sum(a.data, a.size, b.data, b.size, t), t);
    });
}

ERL_NIF_TERM scalar_multiplication_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        NerlTensorType t;
        ErlNifBinary a;
        double s;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t) || !get_number(env, argv[2], s))
            return enif_make_badarg(env);
        return make_tensor(env, scale(a.data, a.size, s, t), t);
    });
}

ERL_NIF_TERM dims_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        NerlTensorType t;
        ErlNifBinary a;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t)) return enif_make_badarg(env);
        uint32_t dims[NERLTENSOR_DIMS];
        read_dims(a.data, a.size, t, dims);
        return enif_make_tuple3(env, enif_make_uint(env, dims[0]), enif_make_uint(env, dims[1]), enif_make_uint(env, dims[2]));
    });
}

// ---------------------------------------------------------------------------
// Federated learning operations
// ---------------------------------------------------------------------------

// weighted_sum_nif(Bins, Type, Weights, OutType) -> {Binary, OutType}
ERL_NIF_TERM weighted_sum_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::vector<TensorView> bins;
        std::vector<double> weights;
        NerlTensorType t, out_t;
        if (!get_binary_list(env, argv[0], bins) || !get_type(env, argv[1], t) || !get_number_list(env, argv[2], weights) ||
            !get_type(env, argv[3], out_t) || bins.size() != weights.size())
            return enif_make_badarg(env);
        return make_tensor(env, weighted_sum(bins, t, weights, out_t), out_t);
    });
}

// axpby_nif(BinX, BinY, Type, A, B) -> {Binary, Type}
ERL_NIF_TERM axpby_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary x, y;
        NerlTensorType t;
        double a, b;
        if (!enif_inspect_binary(env, argv[0], &x) || !enif_inspect_binary(env, argv[1], &y) || !get_type(env, argv[2], t) ||
            !get_number(env, argv[3], a) || !get_number(env, argv[4], b))
            return enif_make_badarg(env);
        return make_tensor(env, axpby(x.data, x.size, y.data, y.size, t, a, b), t);
    });
}

// map2_nif(Op, BinA, BinB, Type) -> {Binary, Type}
ERL_NIF_TERM map2_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::string op_name;
        Map2Op op;
        ErlNifBinary a, b;
        NerlTensorType t;
        if (!get_op_name(env, argv[0], op_name) || !map2_op_from_string(op_name, op) || !enif_inspect_binary(env, argv[1], &a) ||
            !enif_inspect_binary(env, argv[2], &b) || !get_type(env, argv[3], t))
            return enif_make_badarg(env);
        return make_tensor(env, map2(op, a.data, a.size, b.data, b.size, t), t);
    });
}

// map1_nif(Op, Bin, Type, Arg) -> {Binary, Type}
ERL_NIF_TERM map1_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::string op_name;
        Map1Op op;
        ErlNifBinary a;
        NerlTensorType t;
        double arg;
        if (!get_op_name(env, argv[0], op_name) || !map1_op_from_string(op_name, op) || !enif_inspect_binary(env, argv[1], &a) ||
            !get_type(env, argv[2], t) || !get_number(env, argv[3], arg))
            return enif_make_badarg(env);
        return make_tensor(env, map1(op, a.data, a.size, t, arg), t);
    });
}

// l2_norm_nif(Bin, Type) -> float()
ERL_NIF_TERM l2_norm_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary a;
        NerlTensorType t;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t)) return enif_make_badarg(env);
        return enif_make_double(env, l2_norm(a.data, a.size, t));
    });
}

// pairwise_sq_dist_nif(Bins, Type) -> [[float()]]
ERL_NIF_TERM pairwise_sq_dist_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::vector<TensorView> bins;
        NerlTensorType t;
        if (!get_binary_list(env, argv[0], bins) || !get_type(env, argv[1], t)) return enif_make_badarg(env);
        const std::vector<std::vector<double>> dist = pairwise_sq_dist(bins, t);
        // an Erlang float cannot be NaN or Inf (enif_make_double would return a badarg marker)
        for (const auto &row : dist)
            for (double v : row)
                if (!std::isfinite(v)) return raise(env, "nerltensor pairwise_sq_dist: non-finite distance (NaN or Inf in an update)");
        std::vector<ERL_NIF_TERM> rows;
        rows.reserve(dist.size());
        std::vector<ERL_NIF_TERM> cells;
        for (const auto &row : dist)
        {
            cells.clear();
            for (double v : row) cells.push_back(enif_make_double(env, v));
            rows.push_back(enif_make_list_from_array(env, cells.data(), static_cast<unsigned>(cells.size())));
        }
        return enif_make_list_from_array(env, rows.data(), static_cast<unsigned>(rows.size()));
    });
}

// coord_median_nif(Bins, Type) -> {Binary, Type}
ERL_NIF_TERM coord_median_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::vector<TensorView> bins;
        NerlTensorType t;
        if (!get_binary_list(env, argv[0], bins) || !get_type(env, argv[1], t)) return enif_make_badarg(env);
        // the result has the type and dims of the inputs: written straight into the Erlang binary
        ERL_NIF_TERM out;
        unsigned char *dst = enif_make_new_binary(env, bins[0].len, &out);
        coord_median_into(bins, t, dst, bins[0].len);
        return enif_make_tuple2(env, out, make_atom(env, tensor_type_name(t)));
    });
}

// trimmed_mean_nif(Bins, Type, TrimK) -> {Binary, Type}
ERL_NIF_TERM trimmed_mean_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::vector<TensorView> bins;
        NerlTensorType t;
        ErlNifUInt64 trim_k;
        if (!get_binary_list(env, argv[0], bins) || !get_type(env, argv[1], t) || !enif_get_uint64(env, argv[2], &trim_k))
            return enif_make_badarg(env);
        ERL_NIF_TERM out;
        unsigned char *dst = enif_make_new_binary(env, bins[0].len, &out);
        trimmed_mean_into(bins, t, static_cast<size_t>(trim_k), dst, bins[0].len);
        return enif_make_tuple2(env, out, make_atom(env, tensor_type_name(t)));
    });
}

// gaussian_noise_nif(Bin, Type, Sigma, Seed) -> {Binary, Type}
ERL_NIF_TERM gaussian_noise_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary a;
        NerlTensorType t;
        double sigma;
        uint64_t seed;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t) || !get_number(env, argv[2], sigma) ||
            !get_seed(env, argv[3], seed))
            return enif_make_badarg(env);
        return make_tensor(env, gaussian_noise(a.data, a.size, t, sigma, seed), t);
    });
}

// quantize_int8_nif(Bin, Type, ChunkSize) -> {ScalesBin, DataBin, {X, Y, Z}}
ERL_NIF_TERM quantize_int8_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary a;
        NerlTensorType t;
        size_t chunk;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t) || !get_pos_size(env, argv[2], chunk))
            return enif_make_badarg(env);
        const Int8Quantized q = quantize_int8(a.data, a.size, t, chunk);
        ERL_NIF_TERM dims = enif_make_tuple3(env, enif_make_uint(env, q.dims[0]), enif_make_uint(env, q.dims[1]),
                                             enif_make_uint(env, q.dims[2]));
        return enif_make_tuple3(env, make_bin(env, q.scales), make_bin(env, q.data), dims);
    });
}

// dequantize_int8_nif(ScalesBin, DataBin, ChunkSize, {X, Y, Z}, OutType) -> {Binary, OutType}
ERL_NIF_TERM dequantize_int8_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary scales, data;
        size_t chunk;
        uint32_t dims[NERLTENSOR_DIMS];
        NerlTensorType out_t;
        if (!enif_inspect_binary(env, argv[0], &scales) || !enif_inspect_binary(env, argv[1], &data) ||
            !get_pos_size(env, argv[2], chunk) || !get_dims_tuple(env, argv[3], dims) || !get_type(env, argv[4], out_t))
            return enif_make_badarg(env);
        return make_tensor(env, dequantize_int8(scales.data, scales.size, data.data, data.size, chunk, dims, out_t), out_t);
    });
}

// ---------------------------------------------------------------------------
// Update compression
// ---------------------------------------------------------------------------

ERL_NIF_TERM make_dims(ErlNifEnv *env, const uint32_t dims[NERLTENSOR_DIMS])
{
    return enif_make_tuple3(env, enif_make_uint(env, dims[0]), enif_make_uint(env, dims[1]), enif_make_uint(env, dims[2]));
}

ERL_NIF_TERM make_int8(ErlNifEnv *env, const Int8Quantized &q)
{
    return enif_make_tuple3(env, make_bin(env, q.scales), make_bin(env, q.data), make_dims(env, q.dims));
}

ERL_NIF_TERM make_sparse(ErlNifEnv *env, const SparseTensor &s)
{
    return enif_make_tuple3(env, make_bin(env, s.indices), make_bin(env, s.values), make_dims(env, s.dims));
}

// Non negative integer (K may be 0: empty selection).
bool get_size(ErlNifEnv *env, ERL_NIF_TERM term, size_t &out)
{
    ErlNifUInt64 v;
    if (!enif_get_uint64(env, term, &v)) return false;
    out = static_cast<size_t>(v);
    return true;
}

// quantize_int8_stochastic_nif(Bin, Type, ChunkSize, Seed) -> {ScalesBin, DataBin, {X, Y, Z}}
ERL_NIF_TERM quantize_int8_stochastic_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary a;
        NerlTensorType t;
        size_t chunk;
        uint64_t seed;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t) || !get_pos_size(env, argv[2], chunk) ||
            !get_seed(env, argv[3], seed))
            return enif_make_badarg(env);
        return make_int8(env, quantize_int8_stochastic(a.data, a.size, t, chunk, seed));
    });
}

// delta_int8_nif(BinW, BinBase, Type, ChunkSize, nearest | Seed) -> {ScalesBin, DataBin, {X, Y, Z}}
ERL_NIF_TERM delta_int8_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary w, b;
        NerlTensorType t;
        size_t chunk;
        uint64_t seed = 0;
        std::string rounding;
        bool stochastic = true;
        if (get_op_name(env, argv[4], rounding))
        {
            if (rounding != "nearest") return enif_make_badarg(env);
            stochastic = false;
        }
        else if (!get_seed(env, argv[4], seed))
            return enif_make_badarg(env);
        if (!enif_inspect_binary(env, argv[0], &w) || !enif_inspect_binary(env, argv[1], &b) || !get_type(env, argv[2], t) ||
            !get_pos_size(env, argv[3], chunk))
            return enif_make_badarg(env);
        return make_int8(env, delta_int8(w.data, w.size, b.data, b.size, t, chunk, stochastic, seed));
    });
}

// topk_nif(Bin, Type, K) -> {IdxBin, ValBin, {X, Y, Z}}
ERL_NIF_TERM topk_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary a;
        NerlTensorType t;
        size_t k;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t) || !get_size(env, argv[2], k))
            return enif_make_badarg(env);
        return make_sparse(env, topk(a.data, a.size, t, k));
    });
}

// randk_nif(Bin, Type, K, Seed) -> {IdxBin, ValBin, {X, Y, Z}}
ERL_NIF_TERM randk_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary a;
        NerlTensorType t;
        size_t k;
        uint64_t seed;
        if (!enif_inspect_binary(env, argv[0], &a) || !get_type(env, argv[1], t) || !get_size(env, argv[2], k) ||
            !get_seed(env, argv[3], seed))
            return enif_make_badarg(env);
        return make_sparse(env, randk(a.data, a.size, t, k, seed));
    });
}

// sparse_to_dense_nif(IdxBin, ValBin, {X, Y, Z}, OutType) -> {Binary, OutType}
ERL_NIF_TERM sparse_to_dense_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary idx, vals;
        uint32_t dims[NERLTENSOR_DIMS];
        NerlTensorType out_t;
        if (!enif_inspect_binary(env, argv[0], &idx) || !enif_inspect_binary(env, argv[1], &vals) || !get_dims_tuple(env, argv[2], dims) ||
            !get_type(env, argv[3], out_t))
            return enif_make_badarg(env);
        return make_tensor(env, sparse_to_dense(idx.data, idx.size, vals.data, vals.size, dims, out_t), out_t);
    });
}

// ef_compress_nif(DeltaBin, ResidualBin | undefined, Type, Method, K, Seed) -> {{IdxBin, ValBin, Dims}, {ResidualBin, Type}}
ERL_NIF_TERM ef_compress_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary delta, residual;
        bool has_residual = false;
        NerlTensorType t;
        std::string method_name;
        SparseMethod method;
        size_t k;
        uint64_t seed;
        if (enif_inspect_binary(env, argv[1], &residual))
            has_residual = true;
        else if (!enif_is_atom(env, argv[1]))
            return enif_make_badarg(env);
        if (!enif_inspect_binary(env, argv[0], &delta) || !get_type(env, argv[2], t) || !get_op_name(env, argv[3], method_name) ||
            !sparse_method_from_string(method_name, method) || !get_size(env, argv[4], k) || !get_seed(env, argv[5], seed))
            return enif_make_badarg(env);
        const ErrorFeedbackResult r = ef_compress(delta.data, delta.size, has_residual ? residual.data : nullptr,
                                                  has_residual ? residual.size : 0, t, method, k, seed);
        return enif_make_tuple2(env, make_sparse(env, r.compressed), make_tensor(env, r.residual, t));
    });
}

// ---------------------------------------------------------------------------
// Accumulator resource
// ---------------------------------------------------------------------------

ErlNifResourceType *g_acc_resource = nullptr;

struct AccResource
{
    Accumulator *acc;
    ErlNifMutex *mutex;
};

struct AccLock
{
    explicit AccLock(ErlNifMutex *m) : m_(m) { enif_mutex_lock(m_); }
    ~AccLock() { enif_mutex_unlock(m_); }
    AccLock(const AccLock &) = delete;
    AccLock &operator=(const AccLock &) = delete;

private:
    ErlNifMutex *m_;
};

void acc_destructor(ErlNifEnv *, void *obj)
{
    auto *r = static_cast<AccResource *>(obj);
    delete r->acc;
    r->acc = nullptr;
    if (r->mutex) enif_mutex_destroy(r->mutex);
    r->mutex = nullptr;
}

bool get_acc(ErlNifEnv *env, ERL_NIF_TERM term, AccResource *&out)
{
    void *obj = nullptr;
    if (!enif_get_resource(env, term, g_acc_resource, &obj)) return false;
    out = static_cast<AccResource *>(obj);
    return out->acc != nullptr && out->mutex != nullptr;
}

// acc_new_nif({X, Y, Z}, OutType) -> Ref
ERL_NIF_TERM acc_new_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        uint32_t dims[NERLTENSOR_DIMS];
        NerlTensorType out_t;
        if (!get_dims_tuple(env, argv[0], dims) || !get_type(env, argv[1], out_t)) return enif_make_badarg(env);
        auto *acc = new Accumulator(dims, out_t); // throws before the resource exists
        ErlNifMutex *mutex = enif_mutex_create(const_cast<char *>("nerltensor_accumulator"));
        if (mutex == nullptr)
        {
            delete acc;
            return raise(env, "cannot create accumulator mutex");
        }
        auto *r = static_cast<AccResource *>(enif_alloc_resource(g_acc_resource, sizeof(AccResource)));
        r->acc = acc;
        r->mutex = mutex;
        ERL_NIF_TERM term = enif_make_resource(env, r);
        enif_release_resource(r); // the term owns it now
        return term;
    });
}

// acc_add_nif(Ref, Bin, Type, W) -> L2 norm of Bin
ERL_NIF_TERM acc_add_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        AccResource *r;
        ErlNifBinary a;
        NerlTensorType t;
        double w;
        if (!get_acc(env, argv[0], r) || !enif_inspect_binary(env, argv[1], &a) || !get_type(env, argv[2], t) || !get_number(env, argv[3], w))
            return enif_make_badarg(env);
        AccLock lock(r->mutex);
        return enif_make_double(env, r->acc->add(a.data, a.size, t, w));
    });
}

// acc_add_int8_nif(Ref, ScalesBin, DataBin, ChunkSize, W) -> L2 norm of the dequantized block
ERL_NIF_TERM acc_add_int8_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        AccResource *r;
        ErlNifBinary scales, data;
        size_t chunk;
        double w;
        if (!get_acc(env, argv[0], r) || !enif_inspect_binary(env, argv[1], &scales) || !enif_inspect_binary(env, argv[2], &data) ||
            !get_pos_size(env, argv[3], chunk) || !get_number(env, argv[4], w))
            return enif_make_badarg(env);
        AccLock lock(r->mutex);
        return enif_make_double(env, r->acc->add_int8(scales.data, scales.size, data.data, data.size, chunk, w));
    });
}

// acc_add_sparse_nif(Ref, IdxBin, ValBin, W) -> L2 norm of the sparse values
ERL_NIF_TERM acc_add_sparse_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        AccResource *r;
        ErlNifBinary idx, vals;
        double w;
        if (!get_acc(env, argv[0], r) || !enif_inspect_binary(env, argv[1], &idx) || !enif_inspect_binary(env, argv[2], &vals) ||
            !get_number(env, argv[3], w))
            return enif_make_badarg(env);
        AccLock lock(r->mutex);
        return enif_make_double(env, r->acc->add_sparse(idx.data, idx.size, vals.data, vals.size, w));
    });
}

// acc_result_nif(Ref [, Scale]) -> {Binary, OutType}
ERL_NIF_TERM acc_result_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        AccResource *r;
        double scale = 1.0;
        if (!get_acc(env, argv[0], r) || (argc > 1 && !get_number(env, argv[1], scale))) return enif_make_badarg(env);
        AccLock lock(r->mutex);
        return make_tensor(env, r->acc->result(scale), r->acc->out_type());
    });
}

// acc_reset_nif(Ref) -> ok
ERL_NIF_TERM acc_reset_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        AccResource *r;
        if (!get_acc(env, argv[0], r)) return enif_make_badarg(env);
        AccLock lock(r->mutex);
        r->acc->reset();
        return make_atom(env, "ok");
    });
}

// acc_count_nif(Ref) -> number of adds since the last reset
ERL_NIF_TERM acc_count_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    AccResource *r;
    if (!get_acc(env, argv[0], r)) return enif_make_badarg(env);
    AccLock lock(r->mutex);
    return enif_make_uint64(env, r->acc->count());
}

ERL_NIF_TERM types_nif(ErlNifEnv *env, int, const ERL_NIF_TERM[])
{
    std::vector<ERL_NIF_TERM> names;
    for (const auto &n : all_tensor_type_names()) names.push_back(make_atom(env, n.c_str()));
    return enif_make_list_from_array(env, names.data(), static_cast<unsigned>(names.size()));
}

// Tensors can be large (model weights): run conversions on dirty CPU schedulers.
ErlNifFunc nif_funcs[] = {
    {"encode_nif", 2, encode_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"decode_nif", 2, decode_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"convert_nif", 3, convert_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"sum_nif", 3, sum_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"scalar_multiplication_nif", 3, scalar_multiplication_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"weighted_sum_nif", 4, weighted_sum_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"axpby_nif", 5, axpby_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"map2_nif", 4, map2_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"map1_nif", 4, map1_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"l2_norm_nif", 2, l2_norm_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"pairwise_sq_dist_nif", 2, pairwise_sq_dist_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"coord_median_nif", 2, coord_median_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"trimmed_mean_nif", 3, trimmed_mean_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"gaussian_noise_nif", 4, gaussian_noise_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"quantize_int8_nif", 3, quantize_int8_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"dequantize_int8_nif", 5, dequantize_int8_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"quantize_int8_stochastic_nif", 4, quantize_int8_stochastic_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"delta_int8_nif", 5, delta_int8_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"topk_nif", 3, topk_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"randk_nif", 4, randk_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"sparse_to_dense_nif", 4, sparse_to_dense_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"ef_compress_nif", 6, ef_compress_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_new_nif", 2, acc_new_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_add_nif", 4, acc_add_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_add_int8_nif", 5, acc_add_int8_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_add_sparse_nif", 4, acc_add_sparse_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_result_nif", 1, acc_result_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_result_nif", 2, acc_result_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_reset_nif", 1, acc_reset_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"acc_count_nif", 1, acc_count_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"dims_nif", 2, dims_nif, 0},
    {"types_nif", 0, types_nif, 0},
};

bool open_resources(ErlNifEnv *env)
{
    g_acc_resource = enif_open_resource_type(env, nullptr, "nerltensor_accumulator", acc_destructor,
                                             static_cast<ErlNifResourceFlags>(ERL_NIF_RT_CREATE | ERL_NIF_RT_TAKEOVER), nullptr);
    return g_acc_resource != nullptr;
}

int load(ErlNifEnv *env, void **, ERL_NIF_TERM) { return open_resources(env) ? 0 : 1; }

int upgrade(ErlNifEnv *env, void **, void **, ERL_NIF_TERM) { return open_resources(env) ? 0 : 1; }

} // namespace

ERL_NIF_INIT(nerlTensorNIF, nif_funcs, load, NULL, upgrade, NULL)
