/*****************************************************
 * Authors: David Leon
 *
 * TorchOptimizersExtra - optimizers that libtorch's C++ API does not ship,
 * implemented as torch::optim::Optimizer subclasses with PyTorch semantics
 * (single tensor, non-foreach code path of torch.optim, maximize = False):
 *
 *   Adamax    torch.optim.Adamax     lr, betas, eps, weight_decay
 *   NAdam     torch.optim.NAdam      lr, betas, eps, weight_decay, momentum_decay, decoupled_weight_decay
 *   RAdam     torch.optim.RAdam      lr, betas, eps, weight_decay, decoupled_weight_decay
 *   Adadelta  torch.optim.Adadelta   lr, rho, eps, weight_decay
 *   Lion      Chen et al. 2023, "Symbolic Discovery of Optimization Algorithms"
 *             lr, betas, weight_decay (decoupled)
 *
 * All of them share one options type (ExtraOptimizerOptions) and one per
 * parameter state type, so the learning rate is read / written through the
 * standard OptimizerOptions::get_lr / set_lr (LR schedulers work unchanged).
 * The state is not serialized: Nerlnet checkpoints hold model weights only.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <vector>

#include <torch/torch.h>

namespace nerlnet::torchbridge
{

/// Hyper-parameters of the extra optimizers (each optimizer reads the ones it uses).
struct ExtraOptimizerOptions : public torch::optim::OptimizerCloneableOptions<ExtraOptimizerOptions>
{
    explicit ExtraOptimizerOptions(double lr = 1e-3) : lr_(lr) {}

    TORCH_ARG(double, lr) = 1e-3;
    TORCH_ARG(double, beta1) = 0.9;
    TORCH_ARG(double, beta2) = 0.999;
    TORCH_ARG(double, eps) = 1e-8;
    TORCH_ARG(double, weight_decay) = 0.0;
    TORCH_ARG(double, momentum_decay) = 4e-3;       // NAdam
    TORCH_ARG(bool, decoupled_weight_decay) = false; // NAdam / RAdam (AdamW style)
    TORCH_ARG(double, rho) = 0.9;                    // Adadelta

public:
    double get_lr() const override { return lr(); }
    void set_lr(const double lr) override { this->lr(lr); }
};

/// Per parameter state: a step counter, up to two moment buffers and NAdam's mu product.
struct ExtraOptimizerState : public torch::optim::OptimizerCloneableParamState<ExtraOptimizerState>
{
    TORCH_ARG(int64_t, step) = 0;
    TORCH_ARG(torch::Tensor, buffer1);  // exp_avg / square_avg
    TORCH_ARG(torch::Tensor, buffer2);  // exp_avg_sq / exp_inf / acc_delta
    TORCH_ARG(double, mu_product) = 1.0; // NAdam
};

/// Shared plumbing: parameter loop, lazy state creation, closure handling.
class ExtraOptimizer : public torch::optim::Optimizer
{
public:
    ExtraOptimizer(std::vector<torch::Tensor> params, const ExtraOptimizerOptions &defaults)
        : torch::optim::Optimizer({torch::optim::OptimizerParamGroup(std::move(params))},
                                  std::make_unique<ExtraOptimizerOptions>(defaults))
    {
    }

    torch::Tensor step(LossClosure closure = nullptr) override;

protected:
    /// Updates one parameter in place (called under NoGradGuard, grad defined).
    virtual void update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state,
                        const ExtraOptimizerOptions &options) = 0;
};

class Adamax : public ExtraOptimizer
{
public:
    using ExtraOptimizer::ExtraOptimizer;

protected:
    void update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state, const ExtraOptimizerOptions &o) override;
};

class NAdam : public ExtraOptimizer
{
public:
    using ExtraOptimizer::ExtraOptimizer;

protected:
    void update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state, const ExtraOptimizerOptions &o) override;
};

class RAdam : public ExtraOptimizer
{
public:
    using ExtraOptimizer::ExtraOptimizer;

protected:
    void update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state, const ExtraOptimizerOptions &o) override;
};

class Adadelta : public ExtraOptimizer
{
public:
    using ExtraOptimizer::ExtraOptimizer;

protected:
    void update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state, const ExtraOptimizerOptions &o) override;
};

class Lion : public ExtraOptimizer
{
public:
    using ExtraOptimizer::ExtraOptimizer;

protected:
    void update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state, const ExtraOptimizerOptions &o) override;
};

} // namespace nerlnet::torchbridge
