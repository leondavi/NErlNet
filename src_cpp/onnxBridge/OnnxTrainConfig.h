/*****************************************************
 * Authors: David Leon
 *
 * OnnxTrainConfig - typed, validated view of an ONNX worker's train_params.
 *
 * train_params arrive as a string -> string map (keys in onnxDefinitions.h
 * param::). Every value is validated at worker creation so a bad config fails
 * early with a message naming the key, never at the first batch.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <optional>
#include <string>

#include "onnxDefinitions.h"

namespace nerlnet::onnxbridge
{

enum class ExecutionProviderKind
{
    Auto,     // CoreML on macOS, CUDA when available, else CPU
    Cpu,
    CoreML,
    Cuda,
    TensorRT  // TensorRT with CUDA fallback
};

enum class GraphOptimization
{
    Disabled,
    Basic,
    Extended,
    All
};

/// Which model variant / input element type the worker feeds (quantized inputs).
enum class ModelDtypePolicy
{
    Auto,       // feed the model's declared input type (inputs converted as needed)
    Float32,    // use the float32 model (model_path)
    Float16,    // use the float16 model variant (model_fp16_path, or a model_path declaring float16)
    MatchInput  // float16 / bfloat16 batches -> float16 variant when available, else the float32 model
};

/// Element type of the labels fed to a training model.
enum class LabelsDtype
{
    Auto,    // read from the training model's declared labels input
    Float32,
    Int64,   // class indices (one-hot label rows are converted with argmax)
    Int32
};

struct TrainingArtifacts
{
    std::string training_model;
    std::string eval_model;      // optional
    std::string optimizer_model;
    std::string checkpoint;

    bool any() const { return !training_model.empty() || !optimizer_model.empty() || !checkpoint.empty() || !eval_model.empty(); }
    bool complete() const { return !training_model.empty() && !optimizer_model.empty() && !checkpoint.empty(); }
};

struct OnnxTrainConfig
{
    // models
    std::string model_path;      // inference model (.onnx)
    std::string model_fp16_path; // optional float16 variant
    TrainingArtifacts artifacts; // on-device training (ORT training builds)

    // execution
    ExecutionProviderKind execution_provider{ExecutionProviderKind::Auto};
    int device_id{0};
    int intra_op_threads{0}; // 0 = ONNX Runtime default
    int inter_op_threads{0};
    GraphOptimization graph_optimization{GraphOptimization::All};

    // io
    std::string input_name;   // empty = first model input
    std::string output_name;  // empty = first model output
    Shape input_shape;        // [batch, d1, ...] (empty = taken from the model)
    Shape labels_shape;       // [batch, l1, ...]
    std::string labels_offset{"default"};
    LabelsDtype labels_dtype{LabelsDtype::Auto};
    ModelDtypePolicy model_dtype{ModelDtypePolicy::Auto};
    double input_scale{1.0};
    NerlTensorType output_type{NerlTensorType::Float};

    // training
    double learning_rate{1e-3};
    bool learning_rate_set{false}; // false: keep the optimizer model's learning rate
    int64_t epochs{1};
    int64_t batch_size{0}; // mini-batch inside a Nerlnet batch, 0 = whole batch

    // federated learning
    bool fl_trainable_only{true};
};

/// Parses and validates train_params. Throws OnnxBridgeError naming the bad key.
OnnxTrainConfig parse_train_config(const TrainParamsMap &params);

/// Integers of a shape value: "[50, 5]", "50x5", "50,1,28,28".
Shape parse_shape_value(const std::string &key, const std::string &text);

std::string execution_provider_name(ExecutionProviderKind kind);
std::string graph_optimization_name(GraphOptimization level);
std::string model_dtype_policy_name(ModelDtypePolicy policy);
std::string labels_dtype_name(LabelsDtype dtype);

} // namespace nerlnet::onnxbridge
