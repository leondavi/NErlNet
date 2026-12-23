/*****************************************************
 * Authors: David Leon
 *
 * TorchModel - one interface over the two kinds of torch worker models:
 *
 *   SpecTorchModel    built from a layer-spec DSL ("torch_model_spec" -> TorchModelBuilder)
 *   ScriptTorchModel  a TorchScript file exported from Python ("pt_path", torch.jit.save)
 *
 * NerlWorkerTorch only talks to this interface (forward, parameters, device /
 * dtype moves, checkpoints), so training, federated weights exchange and
 * quantization behave the same for both kinds.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "TorchTrainConfig.h"

namespace nerlnet::torchbridge
{

using NamedTensors = std::vector<std::pair<std::string, TorchTensor>>;

class TorchModel
{
public:
    virtual ~TorchModel() = default;

    virtual TorchTensor forward(const TorchTensor &input) = 0;

    /// Trainable parameters in a deterministic order (registration order, recursive).
    virtual NamedTensors named_parameters() const = 0;
    /// Buffers (e.g. BatchNorm running statistics) in a deterministic order.
    virtual NamedTensors named_buffers() const = 0;

    virtual void set_training(bool training) = 0;
    /// Moves parameters and buffers (in place, tensor handles stay valid).
    virtual void to(const torch::Device &device, c10::ScalarType dtype) = 0;

    /// Checkpoint: TorchScript archive (script models) or torch::save archive (spec models).
    virtual void save(const std::string &path) = 0;
    /// Loads parameters / buffers from a checkpoint written by save() (names must match).
    virtual void load(const std::string &path) = 0;

    virtual std::string kind() const = 0; // "spec" | "torchscript"
    virtual size_t num_layers() const = 0;

    /// Weights of linear / bilinear / convolution layers (targets of the "init" train param).
    virtual std::vector<TorchTensor> layer_weights() const = 0;

    /// Re-initializes parameters N(0, 0.02) (w_init_rand for pre-trained TorchScript files).
    void randomize_parameters();

    /// Initializes layer_weights() with a scheme (biases keep their initialization). No-op for Default.
    void apply_weight_init(WeightInit init);
};

/// Builds a model from a layer-spec DSL. Throws ModelSpecError.
std::unique_ptr<TorchModel> make_spec_model(const std::string &spec);

/// Loads a TorchScript file. Throws TorchBridgeError with the file path and reason.
std::unique_ptr<TorchModel> load_script_model(const std::string &path);

/**
 * Forwards a zero batch {batch, sample_shape...} (eval mode, no grad) and returns the
 * output shape. For spec models a failure names the failing layer. Throws ModelSpecError.
 */
std::vector<int64_t> dry_run_model(TorchModel &model, const std::vector<int64_t> &sample_shape, int64_t batch = 2);

} // namespace nerlnet::torchbridge
