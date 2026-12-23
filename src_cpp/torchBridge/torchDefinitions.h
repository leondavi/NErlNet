/*****************************************************
 * Authors: David Leon
 *
 * torchBridge - shared definitions of the libtorch workers bridge.
 *
 *   - type aliases used across the bridge
 *   - NerlTensor wire type <-> torch dtype mapping (nerltensorCodec types)
 *   - train_params keys understood by NerlWorkerTorch (see Readme.md)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <stdexcept>
#include <string>

#include <torch/torch.h>

#include "NerlTensorCodec.h"

namespace nerlnet::torchbridge
{

using TorchTensor = torch::Tensor;
using NerlTensorType = nerltensor::NerlTensorType;

/// Thrown for invalid user input (model spec, train params, tensors, model ids).
/// NIFs report it to Erlang as {error, Message}.
class TorchBridgeError : public std::invalid_argument
{
public:
    using std::invalid_argument::invalid_argument;
};

// ---------------------------------------------------------------------------
// train_params keys (DC model entry "train_params" + system keys added by the client)
// ---------------------------------------------------------------------------
namespace param
{
constexpr const char *MODEL_PATH = "model_path";               // TorchScript file (pt_path)
constexpr const char *MODEL_SPEC = "model_spec";               // layer-spec DSL (torch_model_spec)
constexpr const char *LEARNING_RATE = "lr";
constexpr const char *LEARNING_RATE_ALT = "learning_rate";
constexpr const char *EPOCHS = "epochs";
constexpr const char *OPTIMIZER = "optimizer";
constexpr const char *OPTIMIZER_ALT = "optim";
constexpr const char *OPTIMIZER_ARGS = "optimizer_args";       // "momentum=0.9,weight_decay=1e-4"
constexpr const char *MOMENTUM = "momentum";
constexpr const char *WEIGHT_DECAY = "weight_decay";
constexpr const char *BETAS = "betas";                         // "0.9x0.999" or "0.9,0.999"
constexpr const char *EPS = "eps";
constexpr const char *NESTEROV = "nesterov";
constexpr const char *LOSS = "loss";
constexpr const char *LOSS_ALT = "loss_method";
constexpr const char *HUBER_DELTA = "huber_delta";
constexpr const char *GRAD_CLIP = "grad_clip";                 // max global L2 norm, 0 = off
constexpr const char *BATCH_SIZE = "batch_size";               // mini-batch inside a Nerlnet batch
constexpr const char *SHUFFLE = "shuffle";
constexpr const char *INPUT_SHAPE = "input_tensor_shape";      // [batch, d1, d2, ...]
constexpr const char *LABELS_SHAPE = "labels_shape";           // [batch, l1, ...]
constexpr const char *LABELS_OFFSET = "labels_offset";         // "default" = right after the inputs
constexpr const char *W_INIT_RAND = "w_init_rand";
constexpr const char *SEED = "seed";
constexpr const char *DEVICE = "device";                       // auto|cpu|cuda|cuda:N|mps
constexpr const char *NUM_THREADS = "num_threads";
constexpr const char *MODEL_DTYPE = "model_dtype";             // auto|float32|float16|bfloat16|match_input
constexpr const char *INPUT_SCALE = "input_scale";             // multiply integer inputs, e.g. 1/255
constexpr const char *OUTPUT_TYPE = "output_type";             // NerlTensor type of predictions
constexpr const char *FL_INCLUDE_BUFFERS = "fl_include_buffers"; // include BatchNorm stats in weights
constexpr const char *FL_RESET_OPTIMIZER = "fl_reset_optimizer"; // reset optimizer state on set_weights
constexpr const char *FEDPROX_MU = "fedprox_mu";               // FedProx proximal coefficient (federated clients)
constexpr const char *MAX_GRAD_NORM = "max_grad_norm";         // alias of grad_clip
constexpr const char *GRAD_ACCUM_STEPS = "grad_accum_steps";   // micro-batches per optimizer update
constexpr const char *LABEL_SMOOTHING = "label_smoothing";     // cross_entropy
constexpr const char *CLASS_WEIGHTS = "class_weights";         // cross_entropy / nll, "1.0x2.0x1.0"
constexpr const char *INIT = "init";                           // weight init of linear / conv layers
constexpr const char *LR_SCHEDULER = "lr_scheduler";           // none|step|multistep|exponential|cosine|...
constexpr const char *LR_SCHEDULER_ARGS = "lr_scheduler_args"; // "step_size=10,gamma=0.5"
constexpr const char *LR_SCHEDULER_STEP = "lr_scheduler_step"; // batch | epoch
constexpr const char *WARMUP_STEPS = "warmup_steps";           // linear warm up in front of any schedule
} // namespace param

// ---------------------------------------------------------------------------
// dtype mapping
// ---------------------------------------------------------------------------

/// torch dtype holding the elements of a NerlTensor of type t (exact, no conversion).
inline c10::ScalarType torch_dtype_of(NerlTensorType t)
{
    switch (t)
    {
        case NerlTensorType::Float: return torch::kFloat;
        case NerlTensorType::Double: return torch::kDouble;
        case NerlTensorType::Int32: return torch::kInt;
        case NerlTensorType::Int16: return torch::kShort;
        case NerlTensorType::Float16: return torch::kHalf;
        case NerlTensorType::BFloat16: return torch::kBFloat16;
        case NerlTensorType::UInt8: return torch::kByte;
        case NerlTensorType::Int8: return torch::kChar;
    }
    throw TorchBridgeError("unknown NerlTensor type");
}

/// NerlTensor type that stores a torch dtype exactly. Throws for unsupported dtypes.
inline NerlTensorType nerltensor_type_of(c10::ScalarType dtype)
{
    switch (dtype)
    {
        case torch::kFloat: return NerlTensorType::Float;
        case torch::kDouble: return NerlTensorType::Double;
        case torch::kInt: return NerlTensorType::Int32;
        case torch::kShort: return NerlTensorType::Int16;
        case torch::kHalf: return NerlTensorType::Float16;
        case torch::kBFloat16: return NerlTensorType::BFloat16;
        case torch::kByte: return NerlTensorType::UInt8;
        case torch::kChar: return NerlTensorType::Int8;
        default: break;
    }
    throw TorchBridgeError(std::string("dtype ") + c10::toString(dtype) + " has no NerlTensor representation");
}

/// Parses a NerlTensor type name (float, double, int32, int16, float16, bfloat16, uint8, int8).
inline NerlTensorType nerltensor_type_from_name(const std::string &name)
{
    NerlTensorType t;
    if (!nerltensor::tensor_type_from_string(name, t))
    {
        throw TorchBridgeError("unsupported NerlTensor type '" + name +
                               "' (float|double|int32|int16|float16|bfloat16|uint8|int8)");
    }
    return t;
}

inline bool is_half_precision(c10::ScalarType dtype)
{
    return dtype == torch::kHalf || dtype == torch::kBFloat16;
}

} // namespace nerlnet::torchbridge
