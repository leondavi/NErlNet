/*****************************************************
 * Authors: David Leon
 *
 * OnnxExecutionProvider - execution provider (EP) selection and session options.
 *
 * Selection (train param execution_provider):
 *   auto      CoreML on macOS, else CUDA, else CPU - whatever this ONNX Runtime
 *             build provides (Ort::GetAvailableProviders())
 *   cpu       CPU only
 *   coreml    Apple CoreML (Neural Engine / GPU / CPU)
 *   cuda      NVIDIA CUDA (device_id)
 *   tensorrt  NVIDIA TensorRT, CUDA registered as its fallback
 *
 * A requested EP that is not compiled into the library, or that fails to
 * register, falls back to CPU with a warning (the worker keeps working). Nodes
 * an accelerator cannot run are assigned to CPU by ONNX Runtime itself.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <string>

#include <onnxruntime_cxx_api.h>

#include "OnnxTrainConfig.h"

namespace nerlnet::onnxbridge
{

/// Session options for a worker: threads, graph optimization and, unless
/// cpu_only, the requested EP. `selected` receives the EP actually registered
/// ("cpu", "coreml", "cuda" or "tensorrt").
Ort::SessionOptions make_session_options(const OnnxTrainConfig &config, bool cpu_only, std::string &selected);

/// The EP `auto` resolves to on this machine.
ExecutionProviderKind resolve_auto_provider();

} // namespace nerlnet::onnxbridge
