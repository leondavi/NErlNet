/*****************************************************
 * Authors: David Leon
 *
 * onnxNifUtils - Erlang term helpers and the exception barrier of the ONNX NIFs.
 *
 * Argument conventions (same as the torch NIFs):
 *   - a malformed term (wrong Erlang type)      -> error:badarg
 *   - a well formed but invalid request         -> {error, <<"Message">>}
 *     (unknown model id, bad tensor, shape mismatch, ONNX Runtime error ...)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstdio>
#include <cstring>
#include <string>
#include <utility>
#include <vector>

#include <nifpp.h>
#include <onnxruntime_cxx_api.h>

#include "../common/nifGuard.h"
#include "onnxDefinitions.h"

namespace nerlnet::onnxbridge::nif
{

/// nif_guard: no C++ exception (Ort::Exception included) ever reaches the VM.
template <typename Body>
inline ERL_NIF_TERM guard(ErlNifEnv *env, const char *nif_name, Body &&body) noexcept
{
    return nerlnet::nif_guard(env, nif_name, std::forward<Body>(body));
}

inline ERL_NIF_TERM make_atom(ErlNifEnv *env, const char *name)
{
    ERL_NIF_TERM atom;
    if (enif_make_existing_atom(env, name, &atom, ERL_NIF_LATIN1)) return atom;
    return enif_make_atom(env, name);
}

inline ERL_NIF_TERM make_ok(ErlNifEnv *env) { return make_atom(env, "ok"); }
inline ERL_NIF_TERM make_bool(ErlNifEnv *env, bool value) { return make_atom(env, value ? "true" : "false"); }

inline ERL_NIF_TERM make_binary(ErlNifEnv *env, const std::string &text)
{
    ERL_NIF_TERM term;
    unsigned char *dst = enif_make_new_binary(env, text.size(), &term);
    if (!text.empty()) std::memcpy(dst, text.data(), text.size());
    return term;
}

/// Allocates a binary of size bytes and lets writer fill it.
template <typename Writer>
inline ERL_NIF_TERM make_binary(ErlNifEnv *env, size_t size, Writer &&writer)
{
    ERL_NIF_TERM term;
    unsigned char *dst = enif_make_new_binary(env, size, &term);
    if (!dst) throw std::runtime_error("out of memory allocating a binary of " + std::to_string(size) + " bytes");
    writer(dst);
    return term;
}

inline unsigned long get_model_id(ErlNifEnv *env, ERL_NIF_TERM term)
{
    unsigned long id;
    if (!enif_get_ulong(env, term, &id)) throw nifpp::badarg();
    return id;
}

inline ErlNifBinary get_binary(ErlNifEnv *env, ERL_NIF_TERM term)
{
    ErlNifBinary bin;
    if (!enif_inspect_binary(env, term, &bin)) throw nifpp::badarg();
    return bin;
}

/// NerlTensor type atom (float, double, int32, int16, float16, bfloat16, uint8, int8); unknown atoms -> badarg.
inline NerlTensorType get_tensor_type(ErlNifEnv *env, ERL_NIF_TERM term)
{
    char name[32];
    if (!enif_get_atom(env, term, name, sizeof(name), ERL_NIF_LATIN1)) throw nifpp::badarg();
    NerlTensorType type;
    if (!nerltensor::tensor_type_from_string(name, type)) throw nifpp::badarg();
    return type;
}

/// String form of a binary, char list / iolist, atom, integer or float term.
inline std::string term_to_string(ErlNifEnv *env, ERL_NIF_TERM term)
{
    ErlNifBinary bin;
    if (enif_is_binary(env, term) || enif_is_list(env, term))
    {
        if (enif_inspect_iolist_as_binary(env, term, &bin)) return std::string(reinterpret_cast<const char *>(bin.data), bin.size);
        throw nifpp::badarg();
    }
    unsigned len;
    if (enif_get_atom_length(env, term, &len, ERL_NIF_LATIN1))
    {
        std::string atom(len + 1, '\0');
        enif_get_atom(env, term, atom.data(), len + 1, ERL_NIF_LATIN1);
        atom.resize(len);
        return atom;
    }
    ErlNifSInt64 i;
    if (enif_get_int64(env, term, &i)) return std::to_string(i);
    double d;
    if (enif_get_double(env, term, &d))
    {
        char buf[32];
        std::snprintf(buf, sizeof(buf), "%.17g", d);
        return buf;
    }
    throw nifpp::badarg();
}

/// Train params: a map (or proplist) of string-like keys and values.
inline TrainParamsMap get_params_map(ErlNifEnv *env, ERL_NIF_TERM term)
{
    TrainParamsMap params;
    if (enif_is_map(env, term))
    {
        ErlNifMapIterator it;
        if (!enif_map_iterator_create(env, term, &it, ERL_NIF_MAP_ITERATOR_FIRST)) throw nifpp::badarg();
        ERL_NIF_TERM key, value;
        try
        {
            while (enif_map_iterator_get_pair(env, &it, &key, &value))
            {
                params[term_to_string(env, key)] = term_to_string(env, value);
                enif_map_iterator_next(env, &it);
            }
        }
        catch (...)
        {
            enif_map_iterator_destroy(env, &it);
            throw;
        }
        enif_map_iterator_destroy(env, &it);
        return params;
    }
    ERL_NIF_TERM head, tail = term;
    if (!enif_is_list(env, term)) throw nifpp::badarg();
    while (enif_get_list_cell(env, tail, &head, &tail))
    {
        int arity;
        const ERL_NIF_TERM *pair;
        if (!enif_get_tuple(env, head, &arity, &pair) || arity != 2) throw nifpp::badarg();
        params[term_to_string(env, pair[0])] = term_to_string(env, pair[1]);
    }
    return params;
}

inline ERL_NIF_TERM make_map(ErlNifEnv *env, const std::vector<std::pair<const char *, ERL_NIF_TERM>> &entries)
{
    std::vector<ERL_NIF_TERM> keys, values;
    for (const auto &e : entries)
    {
        keys.push_back(make_atom(env, e.first));
        values.push_back(e.second);
    }
    ERL_NIF_TERM map;
    if (!enif_make_map_from_arrays(env, keys.data(), values.data(), keys.size(), &map)) throw std::runtime_error("duplicate map keys");
    return map;
}

inline ERL_NIF_TERM make_shape_list(ErlNifEnv *env, const Shape &shape)
{
    std::vector<ERL_NIF_TERM> items;
    for (int64_t d : shape) items.push_back(enif_make_int64(env, d));
    return enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
}

inline ERL_NIF_TERM make_string_list(ErlNifEnv *env, const std::vector<std::string> &items)
{
    std::vector<ERL_NIF_TERM> terms;
    for (const auto &s : items) terms.push_back(make_binary(env, s));
    return enif_make_list_from_array(env, terms.data(), static_cast<unsigned>(terms.size()));
}

} // namespace nerlnet::onnxbridge::nif
