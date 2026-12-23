/*****************************************************
 * Authors: David Leon
 *
 * OnnxRuntimeEnv - process wide ONNX Runtime state and capabilities.
 *
 *   ort_env()                 the single Ort::Env of the process (created on first
 *                             use, released by an atexit handler before ONNX Runtime's
 *                             own statics are destroyed - see OnnxRuntimeEnv.cpp)
 *   process_exiting()         true once that handler ran: objects destroyed afterwards
 *                             (workers in static registries) must leak ORT objects
 *   ort_version()             e.g. "1.22.2"
 *   available_providers()     e.g. {"CoreMLExecutionProvider", "CPUExecutionProvider"}
 *   provider_available(name)  membership test (full EP name)
 *   training_api_available()  the library was built with the Training API
 *                             (OrtApi::GetTrainingApi() != nullptr) and this bridge
 *                             was compiled against onnxruntime_training_cxx_api.h
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <string>
#include <vector>

#include <onnxruntime_cxx_api.h>

#include "onnxDefinitions.h"

namespace nerlnet::onnxbridge
{

inline constexpr const char *EP_CPU = "CPUExecutionProvider";
inline constexpr const char *EP_COREML = "CoreMLExecutionProvider";
inline constexpr const char *EP_CUDA = "CUDAExecutionProvider";
inline constexpr const char *EP_TENSORRT = "TensorrtExecutionProvider";

Ort::Env &ort_env();
bool process_exiting();
std::string ort_version();
const std::vector<std::string> &available_providers();
bool provider_available(const std::string &name);

/// The ORT library exposes the Training API (runtime check).
bool training_api_runtime_available();
/// Training API usable: compiled in (NERL_ONNX_TRAINING) and available at runtime.
bool training_api_available();

/// Called from the NIF load callback: creates the Env and checks the API version.
void configure_onnx_runtime();

} // namespace nerlnet::onnxbridge
