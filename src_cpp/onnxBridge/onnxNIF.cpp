/*****************************************************
 * Authors: David Leon
 *
 * onnxNIF - entry point of libnerlnet_onnx.so (Erlang module nerlOnnxNIF).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "onnxNIF.h"

#include "OnnxRuntimeEnv.h"

namespace
{

int load(ErlNifEnv *, void **, ERL_NIF_TERM)
{
    try
    {
        nerlnet::onnxbridge::configure_onnx_runtime();
        return 0;
    }
    catch (...)
    {
        return 1; // load_nif returns {error, {load_failed, ...}}
    }
}

int upgrade(ErlNifEnv *, void **, void **, ERL_NIF_TERM)
{
    return 0;
}

} // namespace

ERL_NIF_INIT(nerlOnnxNIF, nerlnet::onnxbridge::nif::nif_funcs, load, nullptr, upgrade, nullptr)
