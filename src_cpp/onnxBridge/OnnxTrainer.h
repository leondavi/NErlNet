/*****************************************************
 * Authors: David Leon
 *
 * OnnxTrainer - on-device training with the ONNX Runtime Training API.
 *
 * Built from the four training artifacts produced offline by
 * onnxruntime.training.artifacts.generate_artifacts (see
 * src_py/onnxTools/generate_training_artifacts.py):
 *   training_model   forward + loss + gradients   inputs: (features, labels) -> loss
 *   eval_model       forward + loss (optional; needed to export an inference model)
 *   optimizer_model  optimizer graph (AdamW / SGD), learning rate in the checkpoint
 *   checkpoint       parameters and optimizer state
 *
 * Per batch: TrainStep -> OptimizerStep -> LazyResetGrad (a non finite loss
 * skips the optimizer step). Weights for federated learning are the
 * checkpoint's parameters as one float32 buffer (ToBuffer / FromBuffer).
 *
 * The Training API exists only in ONNX Runtime training builds (the official
 * "onnxruntime-training-*" packages, published up to 1.19.2 for Linux x64 /
 * aarch64 and Windows). This bridge compiles the trainer when the package has
 * onnxruntime_training_cxx_api.h (NERL_ONNX_TRAINING=1); otherwise, or when the
 * loaded library returns no training API, constructing an OnnxTrainer throws
 * OnnxBridgeError and the worker is inference-only.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <string>
#include <vector>

#include "OnnxModelProto.h"
#include "OnnxTrainConfig.h"

namespace nerlnet::onnxbridge
{

class OnnxTrainer
{
public:
    explicit OnnxTrainer(const OnnxTrainConfig &config);
    ~OnnxTrainer();
    OnnxTrainer(const OnnxTrainer &) = delete;
    OnnxTrainer &operator=(const OnnxTrainer &) = delete;

    /// Declared features / labels inputs of the training model (element type, dims).
    const OnnxValueInfo &features_input() const;
    const OnnxValueInfo &labels_input() const;
    const std::string &execution_provider() const;

    /**
     * One optimization step on a mini-batch. Buffers hold elements of the
     * declared input types. Returns the loss; when it is not finite the
     * optimizer step is skipped (gradients reset) and finite is set to false.
     * predictions (optional): filled with the training model's second output
     * as float32 (the model outputs of the same forward pass, present when the
     * artifacts were generated with the predictions as an additional output),
     * left empty when the training model only outputs the loss.
     */
    float train_step(const void *features, const Shape &features_shape, const void *labels, const Shape &labels_shape, bool &finite,
                     std::vector<float> *predictions = nullptr, Shape *predictions_shape = nullptr);

    void set_learning_rate(double lr);
    double learning_rate() const;

    /// Parameters as one float32 vector (trainable only unless fl_trainable_only=false).
    std::vector<float> get_weights();
    void set_weights(const float *values, size_t n);
    size_t weights_count();
    size_t param_count(); // trainable parameter elements

    /// Writes an inference model with the current parameters (needs eval_model).
    void export_inference_model(const std::string &path, const std::vector<std::string> &output_names);
    bool can_export() const;

private:
    struct Impl;
    std::unique_ptr<Impl> _impl;
};

} // namespace nerlnet::onnxbridge
