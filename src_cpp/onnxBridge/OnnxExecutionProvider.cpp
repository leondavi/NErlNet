/*****************************************************
 * Authors: David Leon
 *
 * OnnxExecutionProvider - implementation (see OnnxExecutionProvider.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxExecutionProvider.h"

#include <string>
#include <unordered_map>

#include <Logger.h>

#include "OnnxRuntimeEnv.h"

// The official macOS packages ship the legacy CoreML factory header; it is the
// only way to register CoreML on ONNX Runtime < 1.20.
#if defined(__has_include)
#if __has_include(<coreml_provider_factory.h>)
#include <coreml_provider_factory.h>
#define NERL_ONNX_HAS_COREML_FACTORY 1
#endif
#endif
#ifndef NERL_ONNX_HAS_COREML_FACTORY
#define NERL_ONNX_HAS_COREML_FACTORY 0
#endif

namespace nerlnet::onnxbridge
{
namespace
{

void append_coreml(Ort::SessionOptions &options)
{
    try
    {
        // ONNX Runtime >= 1.20: generic registration with provider options.
        const std::unordered_map<std::string, std::string> coreml_options = {{"ModelFormat", "MLProgram"},
                                                                             {"MLComputeUnits", "ALL"}};
        options.AppendExecutionProvider("CoreML", coreml_options);
        return;
    }
    catch (const Ort::Exception &)
    {
#if NERL_ONNX_HAS_COREML_FACTORY
        Ort::ThrowOnError(OrtSessionOptionsAppendExecutionProvider_CoreML(options, 0));
        return;
#else
        throw;
#endif
    }
}

void append_cuda(Ort::SessionOptions &options, int device_id)
{
    const OrtApi &api = Ort::GetApi();
    OrtCUDAProviderOptionsV2 *cuda = nullptr;
    Ort::ThrowOnError(api.CreateCUDAProviderOptions(&cuda));
    try
    {
        const std::string device = std::to_string(device_id);
        const char *keys[] = {"device_id"};
        const char *values[] = {device.c_str()};
        Ort::ThrowOnError(api.UpdateCUDAProviderOptions(cuda, keys, values, 1));
        options.AppendExecutionProvider_CUDA_V2(*cuda);
    }
    catch (...)
    {
        api.ReleaseCUDAProviderOptions(cuda);
        throw;
    }
    api.ReleaseCUDAProviderOptions(cuda);
}

void append_tensorrt(Ort::SessionOptions &options, int device_id)
{
    const OrtApi &api = Ort::GetApi();
    OrtTensorRTProviderOptionsV2 *trt = nullptr;
    Ort::ThrowOnError(api.CreateTensorRTProviderOptions(&trt));
    try
    {
        const std::string device = std::to_string(device_id);
        const char *keys[] = {"device_id"};
        const char *values[] = {device.c_str()};
        Ort::ThrowOnError(api.UpdateTensorRTProviderOptions(trt, keys, values, 1));
        options.AppendExecutionProvider_TensorRT_V2(*trt);
    }
    catch (...)
    {
        api.ReleaseTensorRTProviderOptions(trt);
        throw;
    }
    api.ReleaseTensorRTProviderOptions(trt);
}

const char *ep_full_name(ExecutionProviderKind kind)
{
    switch (kind)
    {
        case ExecutionProviderKind::CoreML: return EP_COREML;
        case ExecutionProviderKind::Cuda: return EP_CUDA;
        case ExecutionProviderKind::TensorRT: return EP_TENSORRT;
        default: return EP_CPU;
    }
}

GraphOptimizationLevel ort_level(GraphOptimization level)
{
    switch (level)
    {
        case GraphOptimization::Disabled: return ORT_DISABLE_ALL;
        case GraphOptimization::Basic: return ORT_ENABLE_BASIC;
        case GraphOptimization::Extended: return ORT_ENABLE_EXTENDED;
        case GraphOptimization::All: return ORT_ENABLE_ALL;
    }
    return ORT_ENABLE_ALL;
}

} // namespace

ExecutionProviderKind resolve_auto_provider()
{
#if defined(__APPLE__)
    if (provider_available(EP_COREML)) return ExecutionProviderKind::CoreML;
#endif
    if (provider_available(EP_CUDA)) return ExecutionProviderKind::Cuda;
    return ExecutionProviderKind::Cpu;
}

Ort::SessionOptions make_session_options(const OnnxTrainConfig &config, bool cpu_only, std::string &selected)
{
    Ort::SessionOptions options;
    if (config.intra_op_threads > 0) options.SetIntraOpNumThreads(config.intra_op_threads);
    if (config.inter_op_threads > 0)
    {
        options.SetInterOpNumThreads(config.inter_op_threads);
        if (config.inter_op_threads > 1) options.SetExecutionMode(ExecutionMode::ORT_PARALLEL);
    }
    options.SetGraphOptimizationLevel(ort_level(config.graph_optimization));
    selected = "cpu";
    if (cpu_only) return options;

    ExecutionProviderKind kind = config.execution_provider;
    const bool automatic = kind == ExecutionProviderKind::Auto;
    if (automatic) kind = resolve_auto_provider();
    if (kind == ExecutionProviderKind::Cpu) return options;

    if (!provider_available(ep_full_name(kind)))
    {
        LogWarning << "[onnxBridge] execution provider '" << execution_provider_name(kind)
                   << "' is not available in this ONNX Runtime build - using cpu" << std::endl;
        return options;
    }
    try
    {
        switch (kind)
        {
            case ExecutionProviderKind::CoreML: append_coreml(options); break;
            case ExecutionProviderKind::Cuda: append_cuda(options, config.device_id); break;
            case ExecutionProviderKind::TensorRT:
                append_tensorrt(options, config.device_id);
                if (provider_available(EP_CUDA)) append_cuda(options, config.device_id); // TensorRT fallback
                break;
            default: break;
        }
        selected = execution_provider_name(kind);
    }
    catch (const std::exception &e)
    {
        LogWarning << "[onnxBridge] could not register execution provider '" << execution_provider_name(kind) << "' (" << e.what()
                   << ") - using cpu" << std::endl;
        // Options may hold a partially registered EP: start over on CPU.
        return make_session_options(config, true, selected);
    }
    return options;
}

} // namespace nerlnet::onnxbridge
