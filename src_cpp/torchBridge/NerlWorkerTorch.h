/*****************************************************
 * Authors: David Leon
 *
 * NerlWorkerTorch - a Nerlnet worker backed by libtorch.
 *
 * Owns the model (layer-spec DSL or TorchScript, see TorchModel.h), its
 * optimizer and the batch layout, and implements the worker operations used by
 * the NIFs: train / predict a NerlTensor batch, federated weights exchange
 * (flat float32 vector), checkpoints and runtime train params updates.
 *
 * Batch layout: a Nerlnet batch is a matrix with one sample per row,
 * [inputs | labels] (labels at labels_offset). input_tensor_shape and
 * labels_shape are batch first ([batch, d1, ...]); every sample is reshaped to
 * them before the forward pass (train and predict alike).
 *
 * Quantized inputs: batches may arrive in any NerlTensor type (float16,
 * bfloat16, uint8, int8, ...). Integer inputs are converted to float32 and
 * scaled by input_scale; the model dtype follows the model_dtype policy
 * (TorchTrainConfig.h). Losses are computed in float32.
 *
 * Training: local epochs over every received batch, optional mini-batches,
 * gradient accumulation across calls (grad_accum_steps), gradient clipping,
 * a learning rate schedule (TorchLrScheduler) and closure based optimizers
 * (lbfgs). set_weights / load_model drop accumulated gradients; the optimizer
 * state is reset on load_model, on set_weights for lbfgs or fl_reset_optimizer.
 *
 * FedProx (fedprox_mu > 0): set_weights is how a federated client receives the
 * global model of a round, so it snapshots the trainable parameters (model
 * dtype / device). Every optimizer update then adds the gradient of
 * mu/2 ||w - w_global||^2, mu (w - w_global), before clipping; closure
 * optimizers also see the term in the loss they minimize. Reported losses are
 * the task loss. Without a snapshot (no global model yet, or after
 * load_model) training is plain.
 *
 * Thread safety: every public operation locks the worker (NIFs of the same
 * worker may run concurrently on different dirty schedulers).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <vector>

#include "../common/nerlWorker.h"
#include "TorchLrScheduler.h"
#include "TorchModel.h"
#include "TorchTrainConfig.h"

namespace nerlnet::torchbridge
{

class NerlWorkerTorch : public NerlWorker
{
public:
    struct TrainResult
    {
        float loss{0.0F};
        bool finite{true}; // false: loss was NaN / inf, the optimizer step was skipped
    };

    struct Info
    {
        std::string kind;   // spec | torchscript
        std::string device; // e.g. "cpu", "mps", "cuda:0"
        std::string dtype;  // model parameters dtype
        std::string model_dtype_policy;
        std::string optimizer;
        std::string loss;
        double lr{0.0};               // learning rate of the next optimizer update
        std::string lr_scheduler;
        double fedprox_mu{0.0};       // FedProx proximal coefficient (0 = off)
        int64_t optimizer_steps{0};   // optimizer updates since creation
        int64_t scheduler_steps{0};
        int64_t param_count{0};
        int64_t weights_count{0}; // get_weights() length (params + exchanged buffers)
        size_t layers{0};
        std::vector<int64_t> output_shape; // dry run output, batch dim included (empty if unknown)
    };

    NerlWorkerTorch(int distributed_system_type, std::string distributed_system_args_str, TrainParamsMap train_params);
    ~NerlWorkerTorch() override = default;

    /// Trains on a batch ([samples, inputs | labels], any NerlTensor dtype) for `epochs` local passes.
    TrainResult train_batch(const TorchTensor &batch);

    /// Predicts a batch (rows of inputs, or inputs | labels). Returns a CPU tensor (N, out...).
    TorchTensor predict_batch(const TorchTensor &batch);

    /// NerlTensor type of predictions for inputs of type input_type (output_type or float / double).
    NerlTensorType prediction_type(NerlTensorType input_type) const;

    /// Flat float32 CPU vector: parameters in named_parameters order, then floating buffers.
    TorchTensor get_weights();
    /// Inverse of get_weights (any floating dtype). Throws TorchBridgeError on a size mismatch / non finite values.
    void set_weights(const TorchTensor &flat);
    /// FedProx anchor (w_global of the proximal term) from a flat weights vector (get_weights
    /// layout), without changing the model: a federated client that keeps local work on top
    /// of the received global model (w = global + progress) anchors at the global model.
    /// No-op without fedprox_mu. Throws TorchBridgeError on a size mismatch / non finite values.
    void set_fedprox_anchor(const TorchTensor &flat);
    /// Current value of the proximal term mu/2 ||w - w_global||^2 (0 without an anchor).
    double proximal_term();
    /// Accuracy of the forward pass whose loss the last train_batch returned (trainAccuracy.h:
    /// argmax classification, binary for bce / bce_logits); empty for regression, before the
    /// first batch and after a non finite loss.
    std::optional<double> last_train_accuracy();
    /// Number of trainable parameter elements.
    int64_t param_count();
    /// Length of get_weights().
    int64_t weights_count();

    /// Merges train params (lr, epochs, optimizer, optimizer_args, loss, device, ...) and applies them.
    void update_train_params(const TrainParamsMap &updates);

    void save_model(const std::string &path);
    void load_model(const std::string &path);

    Info info();

    /// Per class label counts of the last trained batch (weighted federated averaging).
    std::shared_ptr<std::vector<int>> get_distributed_system_train_labels_count() override;

private:
    struct BatchLayout
    {
        std::vector<int64_t> input_shape;  // batch first
        std::vector<int64_t> label_shape;  // batch first
        int64_t input_span{0};             // elements per sample
        int64_t label_span{0};
        int64_t labels_offset{0};
        int64_t sample_span{0};            // row width of a training batch
        bool valid{false};
    };

    void build_model();
    void init_layout();
    void rebuild_optimizer();
    void rebuild_scheduler();
    void apply_scheduled_lr();
    void after_optimizer_step(const TorchTensor &loss);
    void apply_threads() const;
    void set_mode(bool training);
    c10::ScalarType target_model_dtype(c10::ScalarType input_dtype) const;
    void ensure_model_dtype(c10::ScalarType dtype);
    TorchTensor prepare_inputs(const TorchTensor &raw, int64_t samples);
    TorchTensor prediction_features(const TorchTensor &batch, int64_t &samples) const;
    std::vector<TorchTensor> weight_tensors() const;
    int64_t count_params() const;
    void record_label_counts(const TorchTensor &labels);
    void snapshot_global();
    double add_proximal_gradient(bool with_value = false);
    TorchTensor checked_flat_weights(const TorchTensor &flat_in, const char *what) const;
    static std::vector<int64_t> with_batch(const std::vector<int64_t> &shape, int64_t batch);

    std::mutex _mutex;
    TrainParamsMap _train_params;
    TorchTrainConfig _config;
    std::unique_ptr<TorchModel> _model;
    std::unique_ptr<torch::optim::Optimizer> _optimizer;
    std::unique_ptr<LrScheduler> _scheduler;
    int64_t _accum_count{0};     // micro-batches accumulated since the last optimizer update
    int64_t _optimizer_steps{0};
    torch::Device _device{torch::kCPU};
    c10::ScalarType _model_dtype{torch::kFloat};
    bool _training_mode{true};
    BatchLayout _layout;
    std::vector<int64_t> _output_shape; // dry run output (batch dim included)
    std::vector<float> _label_counts;
    std::vector<TorchTensor> _global_params; // FedProx: trainable parameters at the last set_weights
    TorchTensor _last_output; // predictions / labels of the forward pass of the last reported loss
    TorchTensor _last_labels; // (owned copies, undefined after a non finite loss): last_train_accuracy
};

} // namespace nerlnet::torchbridge
