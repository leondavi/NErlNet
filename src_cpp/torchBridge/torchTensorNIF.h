/*****************************************************
 * Authors: David Leon
 *
 * torchTensorNIF - NerlTensor operations exported by nerlTorchNIF.
 *
 *   encode_nif([X, Y, Z | Data], Type)            -> {Binary, Type}
 *   decode_nif(Binary, Type)                      -> {[X, Y, Z | Data], erl_float | erl_int}
 *   nerltensor_sum_nif(BinA, BinB, Type)          -> {Binary, Type}
 *   nerltensor_scalar_multiplication_nif(Bin, Type, Scalar) -> {Binary, Type}
 *   printTensor(Binary, Type)                     -> ok   (logs dims and leading values)
 *
 * Every NerlTensor type is supported (float, double, int32, int16, float16,
 * bfloat16, uint8, int8) through the shared nerltensorCodec, so the same
 * federated averaging code works for quantized weights. Malformed input -> badarg.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cmath>
#include <sstream>
#include <vector>

#include <Logger.h>

#include "TorchTensorCodec.h"
#include "torchNifUtils.h"

namespace nerlnet::torchbridge::nif
{

namespace detail
{
inline ERL_NIF_TERM make_tensor_tuple(ErlNifEnv *env, const std::vector<unsigned char> &data, ERL_NIF_TERM type_term)
{
    ERL_NIF_TERM bin = make_binary(env, data.size(), [&](unsigned char *dst) {
        if (!data.empty()) std::memcpy(dst, data.data(), data.size());
    });
    return enif_make_tuple2(env, bin, type_term);
}

/// Runs a codec operation, mapping malformed tensors to badarg.
template <typename Op>
inline auto codec_or_badarg(Op &&op) -> decltype(op())
{
    try
    {
        return op();
    }
    catch (const nerltensor::CodecError &)
    {
        throw nifpp::badarg();
    }
}
} // namespace detail

static ERL_NIF_TERM encode_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_LIST, ARG_TYPE };
    return guard(env, "encode_nif", [&]() -> ERL_NIF_TERM {
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        unsigned len = 0;
        if (!enif_get_list_length(env, argv[ARG_LIST], &len) || len < nerltensor::NERLTENSOR_DIMS) throw nifpp::badarg();
        std::vector<double> values;
        values.reserve(len);
        ERL_NIF_TERM head, tail = argv[ARG_LIST];
        while (enif_get_list_cell(env, tail, &head, &tail)) values.push_back(get_number(env, head));

        uint32_t dims[nerltensor::NERLTENSOR_DIMS];
        size_t expected = 1;
        for (int i = 0; i < nerltensor::NERLTENSOR_DIMS; i++)
        {
            if (values[i] < 1.0 || std::floor(values[i]) != values[i] || values[i] > 4294967295.0) throw nifpp::badarg();
            dims[i] = static_cast<uint32_t>(values[i]);
            expected *= dims[i];
        }
        if (expected != values.size() - nerltensor::NERLTENSOR_DIMS) throw nifpp::badarg();
        values.erase(values.begin(), values.begin() + nerltensor::NERLTENSOR_DIMS);
        const auto data = detail::codec_or_badarg([&] { return nerltensor::encode(values, dims, type); });
        return detail::make_tensor_tuple(env, data, argv[ARG_TYPE]);
    });
}

static ERL_NIF_TERM decode_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_BINARY, ARG_TYPE };
    return guard(env, "decode_nif", [&]() -> ERL_NIF_TERM {
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        const ErlNifBinary bin = get_binary(env, argv[ARG_BINARY]);
        const nerltensor::Decoded decoded = detail::codec_or_badarg([&] { return nerltensor::decode(bin.data, bin.size, type); });
        const bool is_float = nerltensor::tensor_type_is_float(type);
        std::vector<ERL_NIF_TERM> items;
        items.reserve(decoded.values.size() + nerltensor::NERLTENSOR_DIMS);
        for (uint32_t d : decoded.dims) items.push_back(is_float ? enif_make_double(env, d) : enif_make_int64(env, d));
        for (double v : decoded.values)
        {
            items.push_back(is_float ? enif_make_double(env, v) : enif_make_int64(env, static_cast<ErlNifSInt64>(v)));
        }
        ERL_NIF_TERM list = enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
        return enif_make_tuple2(env, list, make_atom(env, is_float ? "erl_float" : "erl_int"));
    });
}

static ERL_NIF_TERM nerltensor_sum_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_BINARY_A, ARG_BINARY_B, ARG_TYPE };
    return guard(env, "nerltensor_sum_nif", [&]() -> ERL_NIF_TERM {
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        const ErlNifBinary a = get_binary(env, argv[ARG_BINARY_A]);
        const ErlNifBinary b = get_binary(env, argv[ARG_BINARY_B]);
        const auto data = detail::codec_or_badarg([&] { return nerltensor::sum(a.data, a.size, b.data, b.size, type); });
        return detail::make_tensor_tuple(env, data, argv[ARG_TYPE]);
    });
}

static ERL_NIF_TERM nerltensor_scalar_multiplication_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_BINARY, ARG_TYPE, ARG_SCALAR };
    return guard(env, "nerltensor_scalar_multiplication_nif", [&]() -> ERL_NIF_TERM {
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        const ErlNifBinary bin = get_binary(env, argv[ARG_BINARY]);
        const double scalar = get_number(env, argv[ARG_SCALAR]);
        const auto data = detail::codec_or_badarg([&] { return nerltensor::scale(bin.data, bin.size, scalar, type); });
        return detail::make_tensor_tuple(env, data, argv[ARG_TYPE]);
    });
}

static ERL_NIF_TERM print_tensor_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_BINARY, ARG_TYPE };
    return guard(env, "printTensor", [&]() -> ERL_NIF_TERM {
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        const ErlNifBinary bin = get_binary(env, argv[ARG_BINARY]);
        const DecodedNerlTensor decoded = decode_nerltensor(bin.data, bin.size, type);
        std::ostringstream oss;
        oss << "NerlTensor<" << nerltensor::tensor_type_name(type) << "> dims [" << decoded.dims[0] << ", " << decoded.dims[1]
            << ", " << decoded.dims[2] << "]\n"
            << decoded.tensor.to(torch::kFloat);
        LogInfo << oss.str() << std::endl;
        return make_ok(env);
    });
}

} // namespace nerlnet::torchbridge::nif
