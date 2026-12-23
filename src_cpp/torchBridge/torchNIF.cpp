/*****************************************************
 * Authors: David Leon
 *
 * torchNIF - entry point of libnerlnet_torch.so (Erlang module nerlTorchNIF).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "torchNIF.h"

#include "TorchDevice.h"

namespace
{

int load(ErlNifEnv *, void **, ERL_NIF_TERM)
{
    try
    {
        nerlnet::torchbridge::configure_torch_runtime();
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

ERL_NIF_INIT(nerlTorchNIF, nerlnet::torchbridge::nif::nif_funcs, load, nullptr, upgrade, nullptr)
