/*****************************************************
 * Authors: David Leon
 *
 * TorchOptimizersExtra - implementation (see TorchOptimizersExtra.h)
 *
 * Every update follows the single tensor code path of the matching
 * torch.optim class line by line, so results equal PyTorch's up to rounding
 * (verified against reference values in tests/optimizer_reference_data.h).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchOptimizersExtra.h"

#include <cmath>
#include <memory>

namespace nerlnet::torchbridge
{

torch::Tensor ExtraOptimizer::step(LossClosure closure)
{
    torch::Tensor loss;
    if (closure)
    {
        torch::AutoGradMode enable_grad(true);
        loss = closure();
    }
    torch::NoGradGuard no_grad;
    for (auto &group : param_groups_)
    {
        const auto &options = static_cast<const ExtraOptimizerOptions &>(group.options());
        for (auto &param : group.params())
        {
            if (!param.grad().defined()) continue;
            auto &slot = state_[param.unsafeGetTensorImpl()];
            if (!slot)
            {
                slot = std::make_unique<ExtraOptimizerState>();
            }
            update(param, param.grad(), static_cast<ExtraOptimizerState &>(*slot), options);
        }
    }
    return loss;
}

// torch.optim.Adamax (_single_tensor_adamax)
void Adamax::update(torch::Tensor &param, const torch::Tensor &grad_in, ExtraOptimizerState &state, const ExtraOptimizerOptions &o)
{
    if (state.step() == 0)
    {
        state.buffer1(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_avg
        state.buffer2(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_inf
    }
    state.step(state.step() + 1);
    torch::Tensor grad = o.weight_decay() != 0.0 ? grad_in.add(param, o.weight_decay()) : grad_in;
    torch::Tensor exp_avg = state.buffer1(), exp_inf = state.buffer2();
    exp_avg.lerp_(grad, 1.0 - o.beta1());
    const torch::Tensor norm_buf = torch::cat({exp_inf.mul_(o.beta2()).unsqueeze(0), grad.abs().add_(o.eps()).unsqueeze_(0)}, 0);
    exp_inf.copy_(std::get<0>(norm_buf.max(0, /*keepdim=*/false)));
    const double bias_correction = 1.0 - std::pow(o.beta1(), static_cast<double>(state.step()));
    param.addcdiv_(exp_avg, exp_inf, -o.lr() / bias_correction);
}

// torch.optim.NAdam (_single_tensor_nadam)
void NAdam::update(torch::Tensor &param, const torch::Tensor &grad_in, ExtraOptimizerState &state, const ExtraOptimizerOptions &o)
{
    if (state.step() == 0)
    {
        state.buffer1(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_avg
        state.buffer2(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_avg_sq
        state.mu_product(1.0);
    }
    state.step(state.step() + 1);
    const double step = static_cast<double>(state.step());
    const double bias_correction2 = 1.0 - std::pow(o.beta2(), step);
    torch::Tensor grad = grad_in;
    if (o.weight_decay() != 0.0)
    {
        if (o.decoupled_weight_decay())
            param.mul_(1.0 - o.lr() * o.weight_decay());
        else
            grad = grad.add(param, o.weight_decay());
    }
    const double mu = o.beta1() * (1.0 - 0.5 * std::pow(0.96, step * o.momentum_decay()));
    const double mu_next = o.beta1() * (1.0 - 0.5 * std::pow(0.96, (step + 1.0) * o.momentum_decay()));
    state.mu_product(state.mu_product() * mu);
    const double mu_product = state.mu_product();
    const double mu_product_next = mu_product * mu_next;

    torch::Tensor exp_avg = state.buffer1(), exp_avg_sq = state.buffer2();
    exp_avg.lerp_(grad, 1.0 - o.beta1());
    exp_avg_sq.mul_(o.beta2()).addcmul_(grad, grad, 1.0 - o.beta2());
    const torch::Tensor denom = exp_avg_sq.div(bias_correction2).sqrt().add_(o.eps());
    param.addcdiv_(grad, denom, -o.lr() * (1.0 - mu) / (1.0 - mu_product));
    param.addcdiv_(exp_avg, denom, -o.lr() * mu_next / (1.0 - mu_product_next));
}

// torch.optim.RAdam (_single_tensor_radam)
void RAdam::update(torch::Tensor &param, const torch::Tensor &grad_in, ExtraOptimizerState &state, const ExtraOptimizerOptions &o)
{
    if (state.step() == 0)
    {
        state.buffer1(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_avg
        state.buffer2(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_avg_sq
    }
    state.step(state.step() + 1);
    const double step = static_cast<double>(state.step());
    torch::Tensor grad = grad_in;
    if (o.weight_decay() != 0.0)
    {
        if (o.decoupled_weight_decay())
            param.mul_(1.0 - o.lr() * o.weight_decay());
        else
            grad = grad.add(param, o.weight_decay());
    }
    torch::Tensor exp_avg = state.buffer1(), exp_avg_sq = state.buffer2();
    exp_avg.lerp_(grad, 1.0 - o.beta1());
    exp_avg_sq.mul_(o.beta2()).addcmul_(grad, grad, 1.0 - o.beta2());

    const double bias_correction1 = 1.0 - std::pow(o.beta1(), step);
    const double bias_correction2 = 1.0 - std::pow(o.beta2(), step);
    const torch::Tensor bias_corrected_exp_avg = exp_avg / bias_correction1;
    const double rho_inf = 2.0 / (1.0 - o.beta2()) - 1.0;
    const double rho_t = rho_inf - 2.0 * step * std::pow(o.beta2(), step) / bias_correction2;
    if (rho_t > 5.0)
    {
        // variance is tractable: rectified adaptive step
        const double rect = std::sqrt((rho_t - 4.0) * (rho_t - 2.0) * rho_inf / ((rho_inf - 4.0) * (rho_inf - 2.0) * rho_t));
        const torch::Tensor adaptive_lr = std::sqrt(bias_correction2) / exp_avg_sq.sqrt().add_(o.eps());
        param.add_(bias_corrected_exp_avg * o.lr() * adaptive_lr * rect, -1.0);
    }
    else
    {
        param.add_(bias_corrected_exp_avg * o.lr(), -1.0); // SGD with momentum in the first steps
    }
}

// torch.optim.Adadelta (_single_tensor_adadelta)
void Adadelta::update(torch::Tensor &param, const torch::Tensor &grad_in, ExtraOptimizerState &state, const ExtraOptimizerOptions &o)
{
    if (state.step() == 0)
    {
        state.buffer1(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // square_avg
        state.buffer2(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // acc_delta
    }
    state.step(state.step() + 1);
    torch::Tensor grad = o.weight_decay() != 0.0 ? grad_in.add(param, o.weight_decay()) : grad_in;
    torch::Tensor square_avg = state.buffer1(), acc_delta = state.buffer2();
    square_avg.mul_(o.rho()).addcmul_(grad, grad, 1.0 - o.rho());
    const torch::Tensor std = square_avg.add(o.eps()).sqrt_();
    torch::Tensor delta = acc_delta.add(o.eps()).sqrt_();
    delta.div_(std).mul_(grad);
    acc_delta.mul_(o.rho()).addcmul_(delta, delta, 1.0 - o.rho());
    param.add_(delta, -o.lr());
}

// Lion: sign of an interpolated momentum, decoupled weight decay
void Lion::update(torch::Tensor &param, const torch::Tensor &grad, ExtraOptimizerState &state, const ExtraOptimizerOptions &o)
{
    if (state.step() == 0)
    {
        state.buffer1(torch::zeros_like(param, torch::MemoryFormat::Preserve)); // exp_avg
    }
    state.step(state.step() + 1);
    torch::Tensor exp_avg = state.buffer1();
    if (o.weight_decay() != 0.0) param.mul_(1.0 - o.lr() * o.weight_decay());
    const torch::Tensor update = exp_avg.mul(o.beta1()).add_(grad, 1.0 - o.beta1());
    param.add_(update.sign_(), -o.lr());
    exp_avg.mul_(o.beta2()).add_(grad, 1.0 - o.beta2());
}

} // namespace nerlnet::torchbridge
