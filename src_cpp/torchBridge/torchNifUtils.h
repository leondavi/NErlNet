/*****************************************************
 * Authors: David Leon
 *
 * torchNifUtils - Erlang term helpers and the exception barrier of the torch NIFs.
 *
 * Argument conventions of the torch NIFs:
 *   - a malformed term (wrong Erlang type)      -> error:badarg
 *   - a well formed but invalid request         -> {error, <<"Message">>}
 *     (unknown model id, bad tensor, shape mismatch, libtorch error ...)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstdio>
#include <cstring>
#include <string>

#include <nifpp.h>

#include "../common/nifGuard.h"
#include "TorchTrainConfig.h"

namespace nerlnet::torchbridge::nif
{

/// nif_guard + libtorch errors reported without their C++ backtrace.
template <typename Body>
inline ERL_NIF_TERM guard(ErlNifEnv *env, const char *nif_name, Body &&body) noexcept
{
    return nerlnet::nif_guard(env, nif_name, [&]() -> ERL_NIF_TERM {
        try
        {
            return body();
        }
        catch (const c10::Error &e)
        {
            throw std::runtime_error(e.what_without_backtrace());
        }
    });
}

inline ERL_NIF_TERM make_atom(ErlNifEnv *env, const char *name)
{
    ERL_NIF_TERM atom;
    if (enif_make_existing_atom(env, name, &atom, ERL_NIF_LATIN1)) return atom;
    return enif_make_atom(env, name);
}

inline ERL_NIF_TERM make_ok(ErlNifEnv *env) { return make_atom(env, "ok"); }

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

/// NerlTensor type atom (float, double, int32, int16, float16, bfloat16, uint8, int8).
inline NerlTensorType get_tensor_type(ErlNifEnv *env, ERL_NIF_TERM term)
{
    char name[32];
    if (!enif_get_atom(env, term, name, sizeof(name), ERL_NIF_LATIN1)) throw nifpp::badarg();
    return nerltensor_type_from_name(name);
}

inline double get_number(ErlNifEnv *env, ERL_NIF_TERM term)
{
    double d;
    if (enif_get_double(env, term, &d)) return d;
    ErlNifSInt64 i;
    if (enif_get_int64(env, term, &i)) return static_cast<double>(i);
    throw nifpp::badarg();
}

/// String form of a binary, char list / iolist, atom, integer or float term.
inline std::string term_to_string(ErlNifEnv *env, ERL_NIF_TERM term)
{
    ErlNifBinary bin;
    if (enif_is_binary(env, term) || enif_is_list(env, term))
    {
        if (enif_inspect_iolist_as_binary(env, term, &bin))
            return std::string(reinterpret_cast<const char *>(bin.data), bin.size);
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

} // namespace nerlnet::torchbridge::nif
