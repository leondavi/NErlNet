/*****************************************************
 * Authors: David Leon
 *
 * TorchTrainConfig - typed, validated view of a torch worker's train_params.
 *
 * train_params arrive from the distributed config as a string -> string map
 * (see torchDefinitions.h param:: keys and Readme.md). Parsing validates every
 * value up front so a bad config fails at worker creation with a clear message,
 * not at the first batch.
 *
 * Legacy Nerlnet numeric codes are accepted for optimizer / loss (the codes of
 * OptimizerEnum / LossMethodEnum in worker_definitions_ag.h).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <string>
#include <vector>

#include "torchDefinitions.h"

namespace nerlnet::torchbridge
{

using TrainParamsMap = std::map<std::string, std::string>;

/// Dtype policy of the model parameters (quantized inputs, see Readme.md).
enum class ModelDtypePolicy
{
    Auto,       // float32 on CPU; half precision on CUDA / MPS when the input is half precision
    Float32,
    Float16,
    BFloat16,
    MatchInput  // follow the input: float16 / bfloat16 inputs -> model in that dtype, else float32
};

/// Weight initialization of linear / convolution layers ("init").
enum class WeightInit
{
    Default, // libtorch defaults (Kaiming uniform, as PyTorch)
    XavierUniform,
    XavierNormal,
    KaimingUniform,
    KaimingNormal,
    Orthogonal,
    Zeros
};

struct TorchTrainConfig
{
    /// Hyper-parameters of every optimizer; unset values take the optimizer's PyTorch default.
    struct Optim
    {
        std::optional<double> momentum;       // sgd 0.9 (Nerlnet default), rmsprop 0
        std::optional<double> weight_decay;   // adamw 0.01, others 0
        std::optional<double> beta1, beta2;   // adam* / nadam / radam / adamax (0.9, 0.999), lion (0.9, 0.99)
        std::optional<double> eps;            // 1e-8; adagrad 1e-10; adadelta 1e-6
        double dampening{0.0};                // sgd
        bool nesterov{false};                 // sgd
        bool amsgrad{false};                  // adam / adamw
        double alpha{0.99};                   // rmsprop smoothing constant
        bool centered{false};                 // rmsprop
        double lr_decay{0.0};                 // adagrad
        double initial_accumulator_value{0.0}; // adagrad
        int64_t history_size{100};            // lbfgs
        int64_t max_iter{20};                 // lbfgs iterations per step
        std::string line_search_fn{"none"};   // lbfgs: none | strong_wolfe
        double momentum_decay{4e-3};          // nadam
        bool decoupled_weight_decay{false};   // nadam / radam
        double rho{0.9};                      // adadelta
    };

    /// Learning rate schedule (TorchLrScheduler.h).
    struct Schedule
    {
        std::string name{"none"};  // none|step|multistep|exponential|cosine|cosine_warm_restarts|onecycle|plateau|linear_warmup
        bool per_epoch{false};     // lr_scheduler_step: batch (optimizer update) | epoch (local epoch)
        int64_t warmup_steps{0};
        int64_t step_size{0};      // step
        std::optional<double> gamma; // step / multistep 0.1, exponential 0.95
        std::vector<int64_t> milestones; // multistep
        int64_t t_max{0};          // cosine
        double eta_min{0.0};       // cosine / cosine_warm_restarts
        int64_t t_0{0};            // cosine_warm_restarts
        int64_t t_mult{1};
        std::optional<double> max_lr; // onecycle (default lr)
        int64_t total_steps{0};
        double pct_start{0.3};
        double div_factor{25.0};
        double final_div_factor{1e4};
        double factor{0.1};        // plateau
        int64_t patience{10};
        double threshold{1e-4};
        double min_lr{0.0};
    };

    // model
    std::string model_path;          // TorchScript file
    std::string model_spec;          // layer-spec DSL (takes precedence over model_path)

    // optimization
    double learning_rate{1e-3};
    int64_t epochs{1};               // local passes over every received batch
    std::string optimizer{"adam"};   // sgd|adam|adamw|rmsprop|adagrad|lbfgs|adamax|nadam|radam|adadelta|lion
    Optim optim;
    Schedule schedule;
    std::string loss{"mse"};         // mse | l1 | smooth_l1 | huber | cross_entropy | bce | bce_logits | nll | kl_div
    double huber_delta{1.0};
    double label_smoothing{0.0};     // cross_entropy
    std::vector<double> class_weights; // cross_entropy / nll (empty = uniform)
    double grad_clip{0.0};           // max global grad L2 norm, 0 = off (alias max_grad_norm)
    int64_t grad_accum_steps{1};     // micro-batches accumulated per optimizer update
    int64_t batch_size{0};           // mini-batch size inside a Nerlnet batch, 0 = whole batch
    bool shuffle{false};             // shuffle samples before mini-batching

    // data layout
    std::vector<int64_t> input_shape;  // [batch, d1, ...]
    std::vector<int64_t> labels_shape; // [batch, l1, ...]
    std::string labels_offset{"default"};

    // initialization
    bool w_init_rand{false};
    std::optional<int64_t> seed;
    WeightInit init{WeightInit::Default};

    // execution
    std::string device{"cpu"};       // auto | cpu | cuda | cuda:N | mps
    int64_t num_threads{0};          // 0 = libtorch default
    ModelDtypePolicy model_dtype{ModelDtypePolicy::Auto};
    double input_scale{1.0};         // applied to integer (uint8 / int8 / int16 / int32) inputs
    std::optional<NerlTensorType> output_type; // predictions wire type (default float, double for double inputs)
    bool fl_include_buffers{true};   // weights exchange includes floating point buffers
    bool fl_reset_optimizer{false};  // reset the optimizer state on set_weights (lbfgs always resets)
    double fedprox_mu{0.0};          // FedProx: + mu/2 ||w - w_global||^2 per local step, w_global = last set_weights (0 = off)
};

/// Parses and validates train_params. Throws TorchBridgeError naming the bad key.
TorchTrainConfig parse_train_config(const TrainParamsMap &params);

/// Applies "key=value" pairs of optimizer_args ("momentum=0.9,weight_decay=1e-4,betas=0.9x0.999").
void apply_optimizer_args(TorchTrainConfig &config, const std::string &optimizer_args);

/// Applies "key=value" pairs of lr_scheduler_args ("step_size=10,gamma=0.5").
void apply_scheduler_args(TorchTrainConfig &config, const std::string &scheduler_args);

/// Canonical optimizer / loss name (accepts aliases and legacy numeric codes). Throws TorchBridgeError.
std::string canonical_optimizer_name(const std::string &value);
std::string canonical_loss_name(const std::string &value);

std::string model_dtype_policy_name(ModelDtypePolicy policy);
std::string weight_init_name(WeightInit init);

/// True for train params that configure the optimizer / the lr schedule (runtime updates).
bool is_optimizer_param(const std::string &key);
bool is_scheduler_param(const std::string &key);

/// Integers of a shape value: "[50, 5]", "50x5", "50,1,28,28".
std::vector<int64_t> parse_shape_value(const std::string &text);

} // namespace nerlnet::torchbridge
