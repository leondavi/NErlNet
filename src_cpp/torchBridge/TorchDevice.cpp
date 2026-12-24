/*****************************************************
 * Authors: David Leon
 *
 * TorchDevice - implementation (see TorchDevice.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchDevice.h"

#include <algorithm>
#include <cstdlib>
#include <mutex>

#include <Logger.h>
#include <torch/version.h>

#if __has_include(<torch/mps.h>)
#include <torch/mps.h>
#define NERL_TORCH_MPS_API 1
#endif

namespace nerlnet::torchbridge
{

bool cuda_available()
{
    return torch::cuda::is_available();
}

int64_t cuda_device_count()
{
    return static_cast<int64_t>(torch::cuda::device_count());
}

bool mps_available()
{
#ifdef NERL_TORCH_MPS_API
    return torch::mps::is_available();
#else
    return false;
#endif
}

torch::Device resolve_device(const std::string &spec)
{
    if (spec.empty() || spec == "cpu")
    {
        return torch::kCPU;
    }
    if (spec == "auto")
    {
        if (cuda_available()) return torch::Device(torch::kCUDA, 0);
        if (mps_available()) return torch::Device(torch::kMPS);
        return torch::kCPU;
    }
    if (spec == "mps")
    {
        if (!mps_available())
        {
            throw TorchBridgeError("device 'mps' requested but Metal (MPS) is not available "
                                   "(macOS arm64 with an MPS build of libtorch is required)");
        }
        return torch::Device(torch::kMPS);
    }
    if (spec.rfind("cuda", 0) == 0)
    {
        if (!cuda_available())
        {
            throw TorchBridgeError("device '" + spec + "' requested but CUDA is not available "
                                   "(install a CUDA build: ./NerlnetInstall.sh --torch cu121)");
        }
        torch::Device device(spec);
        if (device.has_index() && device.index() >= cuda_device_count())
        {
            throw TorchBridgeError("device '" + spec + "' requested but only " + std::to_string(cuda_device_count()) +
                                   " CUDA device(s) exist");
        }
        return device.has_index() ? device : torch::Device(torch::kCUDA, 0);
    }
    throw TorchBridgeError("unsupported device '" + spec + "' (auto|cpu|cuda|cuda:N|mps)");
}

std::string torch_version()
{
    return TORCH_VERSION;
}

namespace
{
int g_default_threads = 0;     // libtorch intra-op default of this process (set once at NIF load)
int g_env_threads = 0;         // NERLTORCH_NUM_THREADS (0 = unset)
} // namespace

int default_intra_op_threads(std::size_t workers_in_process)
{
    if (g_env_threads > 0) return g_env_threads;
    const int base = g_default_threads > 0 ? g_default_threads : 1;
    const int workers = static_cast<int>(std::max<std::size_t>(1, workers_in_process));
    return std::max(1, base / workers);
}

void configure_torch_runtime()
{
    static std::once_flag once;
    std::call_once(once, [] {
        int interop = 1;
        if (const char *env = std::getenv("NERLTORCH_INTEROP_THREADS"))
        {
            interop = std::max(1, std::atoi(env));
        }
        try
        {
            at::set_num_interop_threads(interop); // allowed once, before any inter-op work
        }
        catch (const std::exception &e)
        {
            LogWarning << "[torchBridge] could not set inter-op threads: " << e.what() << std::endl;
        }
        if (const char *env = std::getenv("NERLTORCH_NUM_THREADS"))
        {
            const int threads = std::atoi(env);
            if (threads > 0)
            {
                at::set_num_threads(threads);
                g_env_threads = threads;
            }
        }
        g_default_threads = at::get_num_threads();
    });
}

} // namespace nerlnet::torchbridge
