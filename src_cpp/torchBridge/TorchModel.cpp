/*****************************************************
 * Authors: David Leon
 *
 * TorchModel - implementation (see TorchModel.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchModel.h"

#include <fstream>
#include <map>

#include <torch/script.h>

#include "TorchModelBuilder.h"

namespace nerlnet::torchbridge
{
namespace
{

std::string torch_message(const std::exception &e)
{
    const auto *c10_error = dynamic_cast<const c10::Error *>(&e);
    return c10_error ? c10_error->what_without_backtrace() : e.what();
}

/// Pairs every dst tensor with the src tensor of the same name; throws when one is
/// missing or has another shape (before anything is copied).
std::vector<std::pair<TorchTensor, TorchTensor>> match_by_name(const NamedTensors &dst, const NamedTensors &src,
                                                               const std::string &what, const std::string &path)
{
    std::map<std::string, TorchTensor> source(src.begin(), src.end());
    std::vector<std::pair<TorchTensor, TorchTensor>> pairs;
    pairs.reserve(dst.size());
    for (const auto &entry : dst)
    {
        auto it = source.find(entry.first);
        if (it == source.end())
        {
            throw TorchBridgeError("checkpoint " + path + " has no " + what + " '" + entry.first + "'");
        }
        if (it->second.sizes() != entry.second.sizes())
        {
            throw TorchBridgeError("checkpoint " + path + ": " + what + " '" + entry.first + "' has shape " +
                                   c10::str(it->second.sizes()) + ", model expects " + c10::str(entry.second.sizes()));
        }
        pairs.emplace_back(entry.second, it->second);
    }
    return pairs;
}

/// Copies the parameters and buffers of a loaded checkpoint into the model. Every
/// tensor is checked first: a checkpoint that does not fit leaves the model untouched
/// (a failed check half way through the copy would leave it half overwritten).
void copy_checkpoint(const NamedTensors &dst_params, const NamedTensors &src_params, const NamedTensors &dst_buffers,
                     const NamedTensors &src_buffers, const std::string &path)
{
    auto pairs = match_by_name(dst_params, src_params, "parameter", path);
    auto buffer_pairs = match_by_name(dst_buffers, src_buffers, "buffer", path);
    pairs.insert(pairs.end(), buffer_pairs.begin(), buffer_pairs.end());
    torch::NoGradGuard no_grad;
    for (auto &pair : pairs) pair.first.copy_(pair.second);
}

// ---------------------------------------------------------------------------
// Spec model (torch::nn::Sequential built from the DSL)
// ---------------------------------------------------------------------------
class SpecTorchModel : public TorchModel
{
public:
    explicit SpecTorchModel(SpecModel model) : _model(std::move(model)) {}

    TorchTensor forward(const TorchTensor &input) override { return _model.sequential->forward(input); }

    NamedTensors named_parameters() const override
    {
        NamedTensors out;
        for (const auto &item : _model.sequential->named_parameters(/*recurse=*/true))
            out.emplace_back(item.key(), item.value());
        return out;
    }

    NamedTensors named_buffers() const override
    {
        NamedTensors out;
        for (const auto &item : _model.sequential->named_buffers(/*recurse=*/true))
            out.emplace_back(item.key(), item.value());
        return out;
    }

    void set_training(bool training) override { _model.sequential->train(training); }

    void to(const torch::Device &device, c10::ScalarType dtype) override
    {
        // nn::Module::to(dtype) would also cast integer buffers (BatchNorm num_batches_tracked):
        // move everything, then cast floating point tensors only (as PyTorch's Module.to does).
        _model.sequential->to(device);
        torch::NoGradGuard no_grad;
        auto cast = [dtype](TorchTensor tensor) {
            if (tensor.is_floating_point() && tensor.scalar_type() != dtype)
            {
                tensor.set_data(tensor.to(dtype));
                if (tensor.grad().defined()) tensor.mutable_grad() = TorchTensor(); // stale dtype
            }
        };
        for (auto &p : _model.sequential->parameters(/*recurse=*/true)) cast(p);
        for (auto &b : _model.sequential->buffers(/*recurse=*/true)) cast(b);
    }

    void save(const std::string &path) override { torch::save(_model.sequential, path); }

    void load(const std::string &path) override
    {
        // Load into a fresh copy first so a bad checkpoint leaves the model untouched.
        torch::nn::Sequential loaded = build_sequential(_model.layers);
        torch::load(loaded, path);
        NamedTensors src_params, src_buffers;
        for (const auto &item : loaded->named_parameters(true)) src_params.emplace_back(item.key(), item.value());
        for (const auto &item : loaded->named_buffers(true)) src_buffers.emplace_back(item.key(), item.value());
        copy_checkpoint(named_parameters(), src_params, named_buffers(), src_buffers, path);
    }

    std::vector<TorchTensor> layer_weights() const override
    {
        std::vector<TorchTensor> weights;
        for (const auto &module : _model.sequential->modules(/*include_self=*/false))
        {
            const torch::nn::Module *m = module.get();
            if (auto *l = dynamic_cast<const torch::nn::LinearImpl *>(m)) weights.push_back(l->weight);
            else if (auto *b = dynamic_cast<const torch::nn::BilinearImpl *>(m)) weights.push_back(b->weight);
            else if (auto *c1 = dynamic_cast<const torch::nn::Conv1dImpl *>(m)) weights.push_back(c1->weight);
            else if (auto *c2 = dynamic_cast<const torch::nn::Conv2dImpl *>(m)) weights.push_back(c2->weight);
            else if (auto *c3 = dynamic_cast<const torch::nn::Conv3dImpl *>(m)) weights.push_back(c3->weight);
            else if (auto *t1 = dynamic_cast<const torch::nn::ConvTranspose1dImpl *>(m)) weights.push_back(t1->weight);
            else if (auto *t2 = dynamic_cast<const torch::nn::ConvTranspose2dImpl *>(m)) weights.push_back(t2->weight);
        }
        return weights;
    }

    std::string kind() const override { return "spec"; }
    size_t num_layers() const override { return _model.layers.size(); }

    SpecModel &spec() { return _model; }

private:
    SpecModel _model;
};

// ---------------------------------------------------------------------------
// TorchScript model
// ---------------------------------------------------------------------------
class ScriptTorchModel : public TorchModel
{
public:
    explicit ScriptTorchModel(torch::jit::script::Module module) : _module(std::move(module)) {}

    TorchTensor forward(const TorchTensor &input) override
    {
        std::vector<torch::jit::IValue> inputs{input};
        torch::jit::IValue output = _module.forward(inputs);
        if (output.isTensor()) return output.toTensor();
        if (output.isTuple() && !output.toTuple()->elements().empty() && output.toTuple()->elements()[0].isTensor())
        {
            return output.toTuple()->elements()[0].toTensor(); // e.g. (logits, hidden) -> logits
        }
        throw TorchBridgeError("TorchScript model returned " + output.tagKind() + " instead of a tensor");
    }

    NamedTensors named_parameters() const override
    {
        NamedTensors out;
        for (const auto &item : _module.named_parameters(/*recurse=*/true)) out.emplace_back(item.name, item.value);
        return out;
    }

    NamedTensors named_buffers() const override
    {
        NamedTensors out;
        for (const auto &item : _module.named_buffers(/*recurse=*/true)) out.emplace_back(item.name, item.value);
        return out;
    }

    void set_training(bool training) override { _module.train(training); }

    void to(const torch::Device &device, c10::ScalarType dtype) override { _module.to(device, dtype); }

    void save(const std::string &path) override { _module.save(path); }

    void load(const std::string &path) override
    {
        torch::jit::script::Module loaded = torch::jit::load(path, torch::kCPU);
        NamedTensors src_params, src_buffers;
        for (const auto &item : loaded.named_parameters(true)) src_params.emplace_back(item.name, item.value);
        for (const auto &item : loaded.named_buffers(true)) src_buffers.emplace_back(item.name, item.value);
        copy_checkpoint(named_parameters(), src_params, named_buffers(), src_buffers, path);
    }

    std::vector<TorchTensor> layer_weights() const override
    {
        // No module types in TorchScript: matrices / kernels named "*weight" outside norm and embedding layers.
        std::vector<TorchTensor> weights;
        for (const auto &item : _module.named_parameters(/*recurse=*/true))
        {
            const std::string &name = item.name;
            const bool is_weight = name.size() >= 6 && name.compare(name.size() - 6, 6, "weight") == 0;
            if (is_weight && item.value.dim() >= 2 && name.find("norm") == std::string::npos && name.find("embed") == std::string::npos)
            {
                weights.push_back(item.value);
            }
        }
        return weights;
    }

    std::string kind() const override { return "torchscript"; }
    size_t num_layers() const override
    {
        size_t n = 0;
        for (const auto &child : _module.children())
        {
            (void)child;
            n++;
        }
        return n;
    }

private:
    torch::jit::script::Module _module;
};

} // namespace

void TorchModel::randomize_parameters()
{
    torch::NoGradGuard no_grad;
    for (auto &entry : named_parameters())
    {
        entry.second.normal_(0.0, 0.02);
    }
}

void TorchModel::apply_weight_init(WeightInit init)
{
    if (init == WeightInit::Default) return;
    torch::NoGradGuard no_grad;
    for (TorchTensor w : layer_weights())
    {
        switch (init)
        {
            case WeightInit::XavierUniform: torch::nn::init::xavier_uniform_(w); break;
            case WeightInit::XavierNormal: torch::nn::init::xavier_normal_(w); break;
            case WeightInit::KaimingUniform: torch::nn::init::kaiming_uniform_(w, 0.0, torch::kFanIn, torch::kReLU); break;
            case WeightInit::KaimingNormal: torch::nn::init::kaiming_normal_(w, 0.0, torch::kFanIn, torch::kReLU); break;
            case WeightInit::Orthogonal: torch::nn::init::orthogonal_(w); break;
            case WeightInit::Zeros: torch::nn::init::zeros_(w); break;
            case WeightInit::Default: break;
        }
    }
}

std::unique_ptr<TorchModel> make_spec_model(const std::string &spec)
{
    return std::make_unique<SpecTorchModel>(build_spec_model(spec));
}

std::unique_ptr<TorchModel> load_script_model(const std::string &path)
{
    if (!std::ifstream(path).good())
    {
        throw TorchBridgeError("TorchScript model file '" + path + "' does not exist or is not readable");
    }
    try
    {
        return std::make_unique<ScriptTorchModel>(torch::jit::load(path, torch::kCPU));
    }
    catch (const std::exception &e)
    {
        throw TorchBridgeError("failed to load TorchScript model '" + path + "': " + torch_message(e));
    }
}

std::vector<int64_t> dry_run_model(TorchModel &model, const std::vector<int64_t> &sample_shape, int64_t batch)
{
    if (auto *spec = dynamic_cast<SpecTorchModel *>(&model))
    {
        return dry_run(spec->spec(), sample_shape, batch);
    }
    std::vector<int64_t> shape = {batch};
    shape.insert(shape.end(), sample_shape.begin(), sample_shape.end());
    const auto params = model.named_parameters();
    auto options = torch::TensorOptions().dtype(torch::kFloat);
    if (!params.empty())
    {
        options = options.dtype(params.front().second.scalar_type()).device(params.front().second.device());
    }
    torch::NoGradGuard no_grad;
    model.set_training(false);
    try
    {
        return model.forward(torch::zeros(shape, options)).sizes().vec();
    }
    catch (const std::exception &e)
    {
        throw ModelSpecError("TorchScript model shape check failed with input shape " + c10::str(c10::IntArrayRef(shape)) +
                             ": " + torch_message(e));
    }
}

} // namespace nerlnet::torchbridge
