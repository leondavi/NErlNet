/*****************************************************
 * Authors: David Leon
 *
 * TorchModelBuilder - builds a torch::nn::Sequential from a layer-spec DSL
 * (TorchModelSpec) so that torch workers need no TorchScript file.
 *
 * Every layer of the DSL is validated: unknown layer names, unknown / missing
 * keys and bad values throw ModelSpecError naming the layer, its index and its
 * position in the spec. dry_run() forwards a sample through the model layer by
 * layer and reports the first failing layer.
 *
 * The supported layers and their keys are listed in src_cpp/torchBridge/Readme.md
 * (and by supported_layers()). Layer modules are named "0", "1", ... like
 * PyTorch's nn.Sequential, so parameter names match a Python state_dict.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <string>
#include <vector>

#include "TorchModelSpec.h"

namespace nerlnet::torchbridge
{

/// Description of a supported layer: its name and the keys it accepts.
struct LayerSignature
{
    std::string name;
    std::vector<std::string> keys;
};

struct SpecModel
{
    torch::nn::Sequential sequential{nullptr};
    std::vector<LayerSpec> layers; // layers[i] built sequential[i]
};

/// Parses and builds a spec. Throws ModelSpecError.
SpecModel build_spec_model(const std::string &spec);

/// Builds already parsed layers. Throws ModelSpecError.
torch::nn::Sequential build_sequential(const std::vector<LayerSpec> &layers);

/**
 * Forwards a zero batch of shape {batch, sample_shape...} (eval mode, no grad)
 * through the model layer by layer. Returns the output shape (batch included).
 * Throws ModelSpecError naming the first layer that fails and its input shape.
 */
std::vector<int64_t> dry_run(SpecModel &model, const std::vector<int64_t> &sample_shape, int64_t batch = 2);

/// All layers of the DSL (name + accepted keys).
const std::vector<LayerSignature> &supported_layers();

} // namespace nerlnet::torchbridge
