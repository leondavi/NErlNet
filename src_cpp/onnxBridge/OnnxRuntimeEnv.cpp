/*****************************************************
 * Authors: David Leon
 *
 * OnnxRuntimeEnv - implementation (see OnnxRuntimeEnv.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxRuntimeEnv.h"

#include <algorithm>
#include <atomic>
#include <cstdlib>

#include <Logger.h>

namespace nerlnet::onnxbridge
{

namespace
{

std::atomic<bool> g_process_exiting{false};
Ort::Env *g_env = nullptr;

/**
 * Runs at process exit (std::atexit), before ONNX Runtime's own static objects are destroyed.
 *
 * ONNX Runtime keeps its environment in a library static (OrtEnv::p_instance_, a
 * std::unique_ptr). If the Env is still alive when the process exits, that static is
 * destroyed by __cxa_finalize *after* the function-local mutex guarding ORT's default
 * logger (constructed later, so destroyed earlier): ~LoggingManager then locks a destroyed
 * mutex and libc++ aborts with "mutex lock failed: Invalid argument" (seen with ONNX
 * Runtime 1.22, e.g. on halt() of the BEAM). Releasing our (only) Env reference here -
 * registered right after the Env is created, hence run before that mutex is destroyed -
 * destroys the environment while everything it uses is still alive. Workers destroyed
 * later during exit leak their sessions instead of releasing them (process_exiting()).
 */
void release_env_at_exit()
{
    g_process_exiting.store(true);
    Ort::Env *env = g_env;
    g_env = nullptr;
    delete env;
}

Ort::Env *create_env()
{
    auto *env = new Ort::Env(ORT_LOGGING_LEVEL_WARNING, "nerlnet_onnx");
    g_env = env;
    std::atexit(release_env_at_exit);
    return env;
}

} // namespace

Ort::Env &ort_env()
{
    static Ort::Env *env = create_env(); // thread safe one-time initialization
    if (g_process_exiting.load() || !g_env) throw OnnxBridgeError("the process is exiting: ONNX Runtime is shut down");
    return *env;
}

bool process_exiting()
{
    return g_process_exiting.load();
}

std::string ort_version()
{
    return Ort::GetVersionString();
}

const std::vector<std::string> &available_providers()
{
    static const std::vector<std::string> providers = Ort::GetAvailableProviders();
    return providers;
}

bool provider_available(const std::string &name)
{
    const auto &providers = available_providers();
    return std::find(providers.begin(), providers.end(), name) != providers.end();
}

bool training_api_runtime_available()
{
    return Ort::GetApi().GetTrainingApi(ORT_API_VERSION) != nullptr;
}

bool training_api_available()
{
    return NERL_ONNX_TRAINING != 0 && training_api_runtime_available();
}

void configure_onnx_runtime()
{
    (void)ort_env();
    std::string eps;
    for (const auto &p : available_providers()) eps += (eps.empty() ? "" : ", ") + p;
    LogInfo << "[onnxBridge] ONNX Runtime " << ort_version() << " (API " << ORT_API_VERSION << "), providers: " << eps
            << ", training API: " << (training_api_available() ? "yes" : "no") << std::endl;
}

} // namespace nerlnet::onnxbridge
