/*****************************************************
 * Authors: David Leon
 *
 * TorchOptim - optimizer factory and loss functions of torch workers.
 *
 *   optimizers: sgd | adam | adamw | rmsprop | adagrad | lbfgs (libtorch) and
 *               adamax | nadam | radam | adadelta | lion (TorchOptimizersExtra.h),
 *               hyper-parameters in TorchTrainConfig::Optim (PyTorch defaults)
 *   losses:     mse | l1 | smooth_l1 | huber | cross_entropy | bce | bce_logits | nll | kl_div
 *               (cross_entropy: label_smoothing, class_weights; nll: class_weights)
 *
 * Losses are always computed in float32 (numerically safe for half precision
 * models) and adapt the label layout to the loss (see compute_loss).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <vector>

#include "TorchTrainConfig.h"

namespace nerlnet::torchbridge
{

/**
 * Builds the configured optimizer over params.
 * half_precision_params: the parameters are float16 - eps is raised to >= 1e-4
 * (1e-8 underflows to 0 in float16 and Adam would divide by zero).
 */
std::unique_ptr<torch::optim::Optimizer> make_optimizer(const TorchTrainConfig &config, const std::vector<TorchTensor> &params,
                                                        bool half_precision_params);

/// lbfgs re-evaluates the loss: step() needs a closure.
bool optimizer_needs_closure(const std::string &optimizer);

/// Learning rate of the first param group.
double get_learning_rate(const torch::optim::Optimizer &optimizer);

/// Updates the learning rate of every param group.
void set_learning_rate(torch::optim::Optimizer &optimizer, double learning_rate);

/**
 * Loss of prediction vs labels (float32 result, scalar).
 *  - regression / bce losses: the prediction is reshaped to the labels' shape when the
 *    element counts match
 *  - cross_entropy: labels with one value per sample are class indices, labels with one
 *    value per class are one-hot / class probabilities
 *  - nll: expects log-probabilities; one-hot labels are converted to indices (argmax)
 *  - kl_div: expects log-probabilities and target probabilities (batchmean)
 * Throws TorchBridgeError on incompatible shapes.
 */
TorchTensor compute_loss(const TorchTrainConfig &config, const TorchTensor &prediction, const TorchTensor &labels);

} // namespace nerlnet::torchbridge
