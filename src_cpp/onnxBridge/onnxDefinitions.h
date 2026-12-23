/*****************************************************
 * Authors: David Leon
 *
 * onnxDefinitions - shared types, errors and train_params keys of the ONNX
 * Runtime workers bridge (libnerlnet_onnx.so, Erlang module nerlOnnxNIF).
 *
 * See README.md in this directory for the DC model format.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstdint>
#include <map>
#include <stdexcept>
#include <string>
#include <vector>

#include <NerlTensorCodec.h>

// Training API: defined by CMake when the ONNX Runtime package ships
// onnxruntime_training_cxx_api.h (official "onnxruntime-training-*" builds).
#ifndef NERL_ONNX_TRAINING
#define NERL_ONNX_TRAINING 0
#endif

namespace nerlnet::onnxbridge
{

using NerlTensorType = nerltensor::NerlTensorType;
using TrainParamsMap = std::map<std::string, std::string>;
using Shape = std::vector<int64_t>;

/// A caller error (bad config, bad tensor, unsupported request). Reported to
/// Erlang as {error, <<"nif_name: message">>} by the NIF guard.
class OnnxBridgeError : public std::runtime_error
{
public:
    using std::runtime_error::runtime_error;
};

/// Message returned by train_nif when the worker cannot train.
inline constexpr const char *INFERENCE_ONLY_MSG =
    "onnx worker is inference-only: provide onnx_training_artifacts with an ORT training build or use infraType torch";

/// Infrastructure code of ONNX workers in the DC json ("infraType": "onnx" | "3").
inline constexpr int ONNX_INFRA_TYPE_CODE = 3;

/// train_params keys (string -> string map built by the Erlang client).
namespace param
{
// model files (shipped to the device like torch's pt_path)
inline constexpr const char *MODEL_PATH = "model_path";           // onnx_path
inline constexpr const char *MODEL_FP16_PATH = "model_fp16_path"; // onnx_fp16_path (optional half precision variant)
inline constexpr const char *TRAINING_MODEL = "training_model";   // onnx_training_artifacts.training_model
inline constexpr const char *EVAL_MODEL = "eval_model";
inline constexpr const char *OPTIMIZER_MODEL = "optimizer_model";
inline constexpr const char *CHECKPOINT = "checkpoint";
// execution
inline constexpr const char *EXECUTION_PROVIDER = "execution_provider"; // auto|cpu|coreml|cuda|tensorrt
inline constexpr const char *DEVICE_ID = "device_id";                   // CUDA / TensorRT device
inline constexpr const char *INTRA_OP_THREADS = "intra_op_threads";
inline constexpr const char *INTER_OP_THREADS = "inter_op_threads";
inline constexpr const char *GRAPH_OPTIMIZATION = "graph_optimization"; // all|extended|basic|disabled
// io
inline constexpr const char *INPUT_NAME = "input_name";
inline constexpr const char *OUTPUT_NAME = "output_name";
inline constexpr const char *INPUT_SHAPE = "input_tensor_shape"; // batch first, e.g. [50, 5]
inline constexpr const char *LABELS_SHAPE = "labels_shape";
inline constexpr const char *LABELS_OFFSET = "labels_offset";
inline constexpr const char *LABELS_DTYPE = "labels_dtype";     // auto|float32|int64|int32
inline constexpr const char *MODEL_DTYPE = "model_dtype";       // auto|float32|float16|match_input
inline constexpr const char *INPUT_SCALE = "input_scale";       // integer inputs are multiplied by it
inline constexpr const char *OUTPUT_TYPE = "output_type";       // float (default) | double | float16 | bfloat16
// training
inline constexpr const char *LEARNING_RATE = "lr";
inline constexpr const char *EPOCHS = "epochs";
inline constexpr const char *BATCH_SIZE = "batch_size";
// federated learning
inline constexpr const char *FL_TRAINABLE_ONLY = "fl_trainable_only"; // training sessions: exchange trainable params only
} // namespace param

} // namespace nerlnet::onnxbridge
