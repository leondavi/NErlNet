/*****************************************************
 * Authors: David Leon
 *
 * TorchOptim - implementation (see TorchOptim.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchOptim.h"

#include "TorchOptimizersExtra.h"

#include <algorithm>
#include <sstream>

namespace nerlnet::torchbridge
{
namespace
{

constexpr double kHalfMinEps = 1e-4;

std::string shapes(const TorchTensor &prediction, const TorchTensor &labels)
{
    std::ostringstream oss;
    oss << "prediction " << prediction.sizes() << " vs labels " << labels.sizes();
    return oss.str();
}

/// Prediction reshaped to the labels' shape (element counts must match).
TorchTensor align_to_labels(const TorchTensor &prediction, const TorchTensor &labels, const std::string &loss)
{
    if (prediction.sizes() == labels.sizes()) return prediction;
    if (prediction.numel() != labels.numel())
    {
        throw TorchBridgeError("loss '" + loss + "': element count mismatch, " + shapes(prediction, labels) +
                               " (check labels_shape / the model output)");
    }
    return prediction.reshape(labels.sizes());
}

/// (N, C) logits/log-probs and the labels as int64 class indices of shape (N).
TorchTensor class_indices(const TorchTensor &prediction, const TorchTensor &labels, const std::string &loss)
{
    const int64_t n = prediction.size(0);
    if (labels.numel() == n) return labels.reshape({n}).round().to(torch::kLong);
    if (labels.numel() == prediction.numel()) return labels.reshape(prediction.sizes()).argmax(1);
    throw TorchBridgeError("loss '" + loss + "': labels must hold a class index or a one-hot row per sample, " +
                           shapes(prediction, labels));
}

} // namespace

std::unique_ptr<torch::optim::Optimizer> make_optimizer(const TorchTrainConfig &c, const std::vector<TorchTensor> &params,
                                                        bool half_precision_params)
{
    if (params.empty())
    {
        throw TorchBridgeError("the model has no trainable parameters");
    }
    const auto &o = c.optim;
    const std::string &name = c.optimizer;
    const double lr = c.learning_rate;
    const double wd = o.weight_decay.value_or(name == "adamw" ? 1e-2 : 0.0); // PyTorch's AdamW default
    // eps defaults of torch.optim; raised for float16 parameters (1e-8 underflows to 0)
    const double default_eps = name == "adagrad" ? 1e-10 : (name == "adadelta" ? 1e-6 : 1e-8);
    const double eps = half_precision_params ? std::max(o.eps.value_or(default_eps), kHalfMinEps) : o.eps.value_or(default_eps);
    const double beta1 = o.beta1.value_or(0.9);
    const double beta2 = o.beta2.value_or(name == "lion" ? 0.99 : 0.999);

    if (name == "sgd")
    {
        auto opts = torch::optim::SGDOptions(lr).momentum(o.momentum.value_or(0.9)).dampening(o.dampening).weight_decay(wd).nesterov(o.nesterov);
        return std::make_unique<torch::optim::SGD>(params, opts);
    }
    if (name == "adam")
    {
        auto opts = torch::optim::AdamOptions(lr).betas({beta1, beta2}).eps(eps).weight_decay(wd).amsgrad(o.amsgrad);
        return std::make_unique<torch::optim::Adam>(params, opts);
    }
    if (name == "adamw")
    {
        auto opts = torch::optim::AdamWOptions(lr).betas({beta1, beta2}).eps(eps).weight_decay(wd).amsgrad(o.amsgrad);
        return std::make_unique<torch::optim::AdamW>(params, opts);
    }
    if (name == "rmsprop")
    {
        auto opts = torch::optim::RMSpropOptions(lr).alpha(o.alpha).eps(eps).weight_decay(wd).momentum(o.momentum.value_or(0.0)).centered(o.centered);
        return std::make_unique<torch::optim::RMSprop>(params, opts);
    }
    if (name == "adagrad")
    {
        auto opts = torch::optim::AdagradOptions(lr).lr_decay(o.lr_decay).weight_decay(wd).initial_accumulator_value(o.initial_accumulator_value).eps(eps);
        return std::make_unique<torch::optim::Adagrad>(params, opts);
    }
    if (name == "lbfgs")
    {
        auto opts = torch::optim::LBFGSOptions(lr).max_iter(o.max_iter).history_size(o.history_size);
        if (o.line_search_fn == "strong_wolfe") opts.line_search_fn("strong_wolfe");
        return std::make_unique<torch::optim::LBFGS>(params, opts);
    }
    ExtraOptimizerOptions extra(lr);
    extra.beta1(beta1).beta2(beta2).eps(eps).weight_decay(wd).momentum_decay(o.momentum_decay);
    extra.decoupled_weight_decay(o.decoupled_weight_decay).rho(o.rho);
    if (name == "adamax") return std::make_unique<Adamax>(params, extra);
    if (name == "nadam") return std::make_unique<NAdam>(params, extra);
    if (name == "radam") return std::make_unique<RAdam>(params, extra);
    if (name == "adadelta") return std::make_unique<Adadelta>(params, extra);
    if (name == "lion") return std::make_unique<Lion>(params, extra);
    throw TorchBridgeError("unsupported optimizer '" + name + "'");
}

bool optimizer_needs_closure(const std::string &optimizer)
{
    return optimizer == "lbfgs";
}

double get_learning_rate(const torch::optim::Optimizer &optimizer)
{
    return optimizer.param_groups().empty() ? 0.0 : optimizer.param_groups().front().options().get_lr();
}

void set_learning_rate(torch::optim::Optimizer &optimizer, double learning_rate)
{
    for (auto &group : optimizer.param_groups())
    {
        group.options().set_lr(learning_rate);
    }
}

TorchTensor compute_loss(const TorchTrainConfig &c, const TorchTensor &prediction_in, const TorchTensor &labels_in)
{
    namespace F = torch::nn::functional;
    const TorchTensor prediction = prediction_in.to(torch::kFloat);
    const TorchTensor labels = labels_in.to(torch::kFloat);
    const std::string &loss = c.loss;

    if (loss == "mse") return F::mse_loss(align_to_labels(prediction, labels, loss), labels);
    if (loss == "l1") return F::l1_loss(align_to_labels(prediction, labels, loss), labels);
    if (loss == "smooth_l1") return F::smooth_l1_loss(align_to_labels(prediction, labels, loss), labels);
    if (loss == "huber")
    {
        return F::huber_loss(align_to_labels(prediction, labels, loss), labels, F::HuberLossFuncOptions().delta(c.huber_delta));
    }
    if (loss == "bce")
    {
        return F::binary_cross_entropy(align_to_labels(prediction, labels, loss).clamp(1e-7, 1.0 - 1e-7), labels);
    }
    if (loss == "bce_logits") return F::binary_cross_entropy_with_logits(align_to_labels(prediction, labels, loss), labels);

    if (prediction.dim() < 2)
    {
        throw TorchBridgeError("loss '" + loss + "' expects a (batch, classes) prediction, got " + c10::str(prediction.sizes()));
    }
    const TorchTensor scores = prediction.dim() == 2 ? prediction : prediction.reshape({prediction.size(0), -1});
    TorchTensor weight;
    if (!c.class_weights.empty())
    {
        if (static_cast<int64_t>(c.class_weights.size()) != scores.size(1))
        {
            throw TorchBridgeError("class_weights has " + std::to_string(c.class_weights.size()) + " values but the model predicts " +
                                   std::to_string(scores.size(1)) + " classes");
        }
        weight = torch::tensor(c.class_weights, torch::TensorOptions().dtype(torch::kFloat)).to(scores.device());
    }
    if (loss == "cross_entropy")
    {
        auto options = F::CrossEntropyFuncOptions().label_smoothing(c.label_smoothing);
        if (weight.defined()) options.weight(weight);
        if (labels.numel() == scores.numel())
        {
            return F::cross_entropy(scores, labels.reshape(scores.sizes()), options); // one-hot / probabilities
        }
        return F::cross_entropy(scores, class_indices(scores, labels, loss), options);
    }
    if (loss == "nll")
    {
        auto options = F::NLLLossFuncOptions();
        if (weight.defined()) options.weight(weight);
        return F::nll_loss(scores, class_indices(scores, labels, loss), options);
    }
    if (loss == "kl_div")
    {
        return F::kl_div(scores, align_to_labels(labels, scores, loss), F::KLDivFuncOptions().reduction(torch::kBatchMean));
    }
    throw TorchBridgeError("unsupported loss '" + loss + "'");
}

} // namespace nerlnet::torchbridge
