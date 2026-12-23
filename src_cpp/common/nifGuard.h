/*****************************************************
 * Authors: David Leon
 *
 * nif_guard - exception barrier for NIF bodies.
 * A C++ exception must never unwind into the BEAM (it aborts the VM), so every
 * NIF body runs inside nif_guard:
 *   nifpp::badarg           -> enif_make_badarg   (raises error:badarg in Erlang)
 *   std::invalid_argument   -> {error, Message}   (caller error, e.g. bad model id / sizes)
 *   std::exception          -> {error, Message}
 *   anything else           -> {error, <<"unknown exception">>}
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <exception>
#include <string>

#include <nifpp.h>
#include <Logger.h>

namespace nerlnet
{

#define NERLNIF_ERROR_ATOM_STR "error"

/// Builds {error, <<Message>>} in env.
inline ERL_NIF_TERM make_nif_error(ErlNifEnv *env, const std::string &message)
{
    ErlNifBinary bin;
    if (!enif_alloc_binary(message.size(), &bin))
    {
        return enif_make_tuple2(env, enif_make_atom(env, NERLNIF_ERROR_ATOM_STR), enif_make_atom(env, "out_of_memory"));
    }
    std::copy(message.begin(), message.end(), bin.data);
    return enif_make_tuple2(env, enif_make_atom(env, NERLNIF_ERROR_ATOM_STR), enif_make_binary(env, &bin));
}

/**
 * Runs body() and converts any exception into an Erlang term (see file header).
 * nif_name is used for logging only.
 */
template <typename Body>
inline ERL_NIF_TERM nif_guard(ErlNifEnv *env, const char *nif_name, Body &&body) noexcept
{
    try
    {
        return body();
    }
    catch (const nifpp::badarg &)
    {
        return enif_make_badarg(env);
    }
    catch (const std::exception &ex)
    {
        LogError << "[NERLNIF] " << nif_name << ": " << ex.what() << std::endl;
        return make_nif_error(env, std::string(nif_name) + ": " + ex.what());
    }
    catch (...)
    {
        LogError << "[NERLNIF] " << nif_name << ": unknown exception" << std::endl;
        return make_nif_error(env, std::string(nif_name) + ": unknown exception");
    }
}

} // namespace nerlnet
