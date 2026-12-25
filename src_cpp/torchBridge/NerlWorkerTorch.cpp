/*****************************************************
 * Authors: David Leon
 *
 * NerlWorkerTorch - implementation (see NerlWorkerTorch.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "NerlWorkerTorch.h"

#include <algorithm>
#include <numeric>
#include <sstream>

#include <Logger.h>

#include "TorchDevice.h"
#include "../common/bridgeController.h"
#include "../common/trainAccuracy.h"
#include "TorchOptim.h"

namespace nerlnet::torchbridge
{
namespace
{

/// Serializes seeded model construction (torch::manual_seed is process wide).
std::mutex g_build_mutex;

int64_t product(const std::vector<int64_t> &dims, size_t from)
{
    int64_t total = 1;
    for (size_t i = from; i < dims.size(); i++) total *= dims[i];
    return total;
}

std::string shape_str(const std::vector<int64_t> &shape)
{
    std::ostringstream oss;
    oss << c10::IntArrayRef(shape);
    return oss.str();
}

std::string device_str(const torch::Device &device)
{
    return device.str();
}

constexpr int kWeightedAvgClientType = 3; // WORKER_DISTRIBUTED_SYSTEM_TYPE_FEDCLIENTWEIGHTEDAVGCLASSIFICATION
constexpr int kWeightedAvgServerType = 4;

} // namespace

// ---------------------------------------------------------------------------
// Construction
// ---------------------------------------------------------------------------

NerlWorkerTorch::NerlWorkerTorch(int distributed_system_type, std::string distributed_system_args_str, TrainParamsMap train_params)
    : NerlWorker(distributed_system_type, std::move(distributed_system_args_str), train_params),
      _train_params(std::move(train_params)),
      _config(parse_train_config(_train_params))
{
    _device = resolve_device(_config.device);
    build_model();
    init_layout();
    rebuild_scheduler();
    rebuild_optimizer();
    LogInfo << "[torchBridge] worker ready: " << _model->kind() << " model, " << _model->num_layers() << " layers, "
            << count_params() << " params on " << device_str(_device) << " (" << c10::toString(_model_dtype)
            << "), optimizer=" << _config.optimizer << " loss=" << _config.loss << std::endl;
}

void NerlWorkerTorch::build_model()
{
    {
        std::lock_guard<std::mutex> lock(g_build_mutex);
        if (_config.seed)
        {
            torch::manual_seed(static_cast<uint64_t>(*_config.seed)); // identical init across federated workers
        }
        if (!_config.model_spec.empty())
        {
            _model = make_spec_model(_config.model_spec);
        }
        else if (!_config.model_path.empty())
        {
            _model = load_script_model(_config.model_path);
            if (_config.w_init_rand)
            {
                _model->randomize_parameters();
            }
        }
        else
        {
            throw TorchBridgeError("torch worker needs a model: set torch_model_spec (layer-spec DSL, train param "
                                   "'model_spec') or pt_path (TorchScript file, train param 'model_path')");
        }
        _model->apply_weight_init(_config.init); // seeded as well
    }

    switch (_config.model_dtype)
    {
        case ModelDtypePolicy::Float16: _model_dtype = torch::kHalf; break;
        case ModelDtypePolicy::BFloat16: _model_dtype = torch::kBFloat16; break;
        default: _model_dtype = torch::kFloat; break;
    }
    _model->to(_device, _model_dtype);

    // Shape check: catches spec / input_tensor_shape mismatches at creation, naming the failing layer.
    if (!_config.input_shape.empty())
    {
        const std::vector<int64_t> sample_shape(_config.input_shape.begin() + 1, _config.input_shape.end());
        _output_shape = dry_run_model(*_model, sample_shape.empty() ? std::vector<int64_t>{1} : sample_shape);
    }
    _model->set_training(true);
    _training_mode = true;
}

void NerlWorkerTorch::init_layout()
{
    _layout = BatchLayout{};
    if (_config.input_shape.empty())
    {
        LogWarning << "[torchBridge] train param input_tensor_shape is missing: the model is not shape checked and "
                      "train batches cannot be split into inputs / labels" << std::endl;
        return;
    }
    for (int64_t d : _config.input_shape)
    {
        if (d <= 0) throw TorchBridgeError("input_tensor_shape " + shape_str(_config.input_shape) + " must hold positive sizes");
    }
    _layout.input_shape = _config.input_shape;
    _layout.input_span = product(_layout.input_shape, 1);

    if (!_config.labels_shape.empty())
    {
        _layout.label_shape = _config.labels_shape;
    }
    else if (!_output_shape.empty())
    {
        // Labels default to one value per model output (one-hot / regression targets).
        _layout.label_shape = _output_shape;
        LogInfo << "[torchBridge] labels_shape inferred from the model output: " << shape_str(_output_shape) << std::endl;
    }
    for (int64_t d : _layout.label_shape)
    {
        if (d <= 0) throw TorchBridgeError("labels_shape " + shape_str(_layout.label_shape) + " must hold positive sizes");
    }
    _layout.label_span = _layout.label_shape.empty() ? 0 : product(_layout.label_shape, 1);

    const std::string offset = _config.labels_offset;
    if (offset.empty() || offset == "default")
    {
        _layout.labels_offset = _layout.input_span;
    }
    else
    {
        try
        {
            _layout.labels_offset = std::stoll(offset);
        }
        catch (const std::exception &)
        {
            throw TorchBridgeError("train param 'labels_offset' must be an integer or 'default', got '" + offset + "'");
        }
        if (_layout.labels_offset < 0) throw TorchBridgeError("train param 'labels_offset' must be >= 0");
    }
    _layout.sample_span = std::max(_layout.input_span, _layout.labels_offset + _layout.label_span);
    _layout.valid = _layout.label_span > 0;
}

void NerlWorkerTorch::rebuild_optimizer()
{
    std::vector<TorchTensor> params;
    for (auto &entry : _model->named_parameters())
    {
        if (entry.second.requires_grad()) params.push_back(entry.second);
    }
    _optimizer = make_optimizer(_config, params, _model_dtype == torch::kHalf);
    _accum_count = 0;
    apply_scheduled_lr();
}

void NerlWorkerTorch::rebuild_scheduler()
{
    _scheduler = std::make_unique<LrScheduler>(_config);
    if (_optimizer)
    {
        set_learning_rate(*_optimizer, _config.learning_rate);
        apply_scheduled_lr();
    }
}

void NerlWorkerTorch::apply_scheduled_lr()
{
    if (_optimizer && _scheduler && _scheduler->active())
    {
        set_learning_rate(*_optimizer, _scheduler->current_lr());
    }
}

void NerlWorkerTorch::after_optimizer_step(const TorchTensor &loss)
{
    _optimizer_steps++;
    if (_scheduler->active() && !_config.schedule.per_epoch)
    {
        _scheduler->step(_scheduler->name() == "plateau" ? loss.item<double>() : 0.0);
        apply_scheduled_lr(); // the optimizer always holds the lr of its next update
    }
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

void NerlWorkerTorch::apply_threads() const
{
    // OpenMP builds keep the thread count per OS thread: set it on the calling dirty scheduler,
    // also for workers without num_threads (the dirty scheduler may have run another worker).
    std::vector<unsigned long> ids;
    if (_config.num_threads <= 0) nerlnet::BridgeController::GetInstance().get_models_ids_list(ids);
    const int threads = _config.num_threads > 0 ? static_cast<int>(_config.num_threads) : default_intra_op_threads(ids.size());
    if (at::get_num_threads() != threads) at::set_num_threads(threads);
}

void NerlWorkerTorch::set_mode(bool training)
{
    if (_training_mode != training)
    {
        _model->set_training(training);
        _training_mode = training;
    }
}

c10::ScalarType NerlWorkerTorch::target_model_dtype(c10::ScalarType input_dtype) const
{
    switch (_config.model_dtype)
    {
        case ModelDtypePolicy::Float32: return torch::kFloat;
        case ModelDtypePolicy::Float16: return torch::kHalf;
        case ModelDtypePolicy::BFloat16: return torch::kBFloat16;
        case ModelDtypePolicy::MatchInput: return is_half_precision(input_dtype) ? input_dtype : torch::kFloat;
        case ModelDtypePolicy::Auto:
            if (!_device.is_cpu() && is_half_precision(input_dtype))
            {
                return _device.is_mps() ? torch::kHalf : input_dtype;
            }
            return torch::kFloat;
    }
    return torch::kFloat;
}

void NerlWorkerTorch::ensure_model_dtype(c10::ScalarType dtype)
{
    if (dtype == _model_dtype) return;
    LogInfo << "[torchBridge] model dtype " << c10::toString(_model_dtype) << " -> " << c10::toString(dtype)
            << " (model_dtype=" << model_dtype_policy_name(_config.model_dtype) << "), optimizer state reset" << std::endl;
    _model->to(_device, dtype);
    _model_dtype = dtype;
    rebuild_optimizer();
}

std::vector<int64_t> NerlWorkerTorch::with_batch(const std::vector<int64_t> &shape, int64_t batch)
{
    if (shape.size() <= 1)
    {
        return {batch, 1}; // [batch] -> one value per sample
    }
    std::vector<int64_t> out = shape;
    out[0] = batch;
    return out;
}

TorchTensor NerlWorkerTorch::prepare_inputs(const TorchTensor &raw, int64_t samples)
{
    TorchTensor x = raw;
    if (!_layout.input_shape.empty())
    {
        x = x.reshape(with_batch(_layout.input_shape, samples));
    }
    const c10::ScalarType input_dtype = x.scalar_type();
    if (!x.is_floating_point())
    {
        x = x.to(torch::kFloat);
        if (_config.input_scale != 1.0) x = x * _config.input_scale;
    }
    ensure_model_dtype(target_model_dtype(input_dtype));
    const bool async = _device.is_cuda(); // CPU memory is pageable: async copies only pay off on CUDA
    return x.to(_device, _model_dtype, /*non_blocking=*/async);
}

TorchTensor NerlWorkerTorch::prediction_features(const TorchTensor &batch, int64_t &samples) const
{
    const int64_t rows = batch.size(0);
    const int64_t numel = batch.numel();
    if (_layout.input_span <= 0)
    {
        samples = rows;
        return batch; // no layout: forward the batch as decoded
    }
    const TorchTensor flat = batch.reshape({numel});
    const int64_t per_row = rows > 0 ? numel / rows : 0;
    if (per_row == _layout.input_span || (per_row != _layout.sample_span && numel % _layout.input_span == 0))
    {
        samples = numel / _layout.input_span; // rows of inputs only
        return flat;
    }
    if (_layout.sample_span > 0 && numel % _layout.sample_span == 0)
    {
        samples = numel / _layout.sample_span; // rows of inputs | labels: drop the labels
        return flat.reshape({samples, _layout.sample_span}).narrow(1, 0, _layout.input_span);
    }
    std::ostringstream oss;
    oss << "predict batch with " << numel << " elements (shape " << batch.sizes() << ") does not match input_tensor_shape "
        << shape_str(_layout.input_shape) << " (" << _layout.input_span << " values per sample)";
    throw TorchBridgeError(oss.str());
}

std::vector<TorchTensor> NerlWorkerTorch::weight_tensors() const
{
    std::vector<TorchTensor> tensors;
    for (auto &entry : _model->named_parameters()) tensors.push_back(entry.second);
    if (_config.fl_include_buffers)
    {
        for (auto &entry : _model->named_buffers())
        {
            if (entry.second.is_floating_point()) tensors.push_back(entry.second); // skip num_batches_tracked
        }
    }
    return tensors;
}

void NerlWorkerTorch::record_label_counts(const TorchTensor &labels)
{
    const int ds_type = get_distributed_system_type();
    if (ds_type != kWeightedAvgClientType && ds_type != kWeightedAvgServerType) return;
    torch::NoGradGuard no_grad;
    TorchTensor counts;
    if (labels.dim() >= 2 && labels.size(1) > 1)
    {
        counts = labels.reshape({labels.size(0), -1}).sum(0); // one-hot rows
    }
    else
    {
        const int64_t classes = _output_shape.size() >= 2 ? _output_shape[1] : 0;
        counts = torch::bincount(labels.reshape({-1}).round().to(torch::kLong).cpu(), {}, classes).to(torch::kFloat);
    }
    counts = counts.to(torch::kCPU, torch::kFloat).contiguous();
    _label_counts.assign(counts.data_ptr<float>(), counts.data_ptr<float>() + counts.numel());
}

// ---------------------------------------------------------------------------
// FedProx
// ---------------------------------------------------------------------------

/// Snapshot of the trainable parameters: the global model of the round (set_weights).
void NerlWorkerTorch::snapshot_global()
{
    _global_params.clear();
    if (_config.fedprox_mu <= 0.0) return;
    torch::NoGradGuard no_grad;
    for (auto &entry : _model->named_parameters())
    {
        if (entry.second.requires_grad()) _global_params.push_back(entry.second.detach().clone());
    }
}

/// Adds mu (w - w_global) to the gradients of the trainable parameters, the gradient of
/// mu/2 ||w - w_global||^2. With_value: returns that term's value (one device sync), else 0.
double NerlWorkerTorch::add_proximal_gradient(bool with_value)
{
    const double mu = _config.fedprox_mu;
    if (mu <= 0.0 || _global_params.empty()) return 0.0;
    torch::NoGradGuard no_grad;
    size_t i = 0;
    TorchTensor squared;
    for (auto &entry : _model->named_parameters())
    {
        TorchTensor &w = entry.second;
        if (!w.requires_grad()) continue;
        if (i == _global_params.size()) break;
        TorchTensor &global = _global_params[i++];
        if (global.device() != w.device() || global.scalar_type() != w.scalar_type())
        {
            global = global.to(w.device(), w.scalar_type()); // the model moved (model_dtype / device) since the snapshot
        }
        const TorchTensor diff = w.detach() - global;
        if (w.grad().defined())
            w.mutable_grad().add_(diff, mu);
        else
            w.mutable_grad() = diff * mu;
        if (with_value)
        {
            const TorchTensor sq = diff.to(torch::kFloat).pow(2).sum();
            squared = squared.defined() ? squared + sq : sq;
        }
    }
    return squared.defined() ? 0.5 * mu * squared.item<double>() : 0.0;
}

// ---------------------------------------------------------------------------
// Train / predict
// ---------------------------------------------------------------------------

NerlWorkerTorch::TrainResult NerlWorkerTorch::train_batch(const TorchTensor &batch)
{
    std::lock_guard<std::mutex> lock(_mutex);
    if (!_layout.valid)
    {
        throw TorchBridgeError("cannot train: train params must define input_tensor_shape (and labels_shape, "
                               "unless it can be inferred from the model output)");
    }
    apply_threads();

    const int64_t numel = batch.numel();
    if (numel % _layout.sample_span != 0)
    {
        std::ostringstream oss;
        oss << "train batch with " << numel << " elements (shape " << batch.sizes() << ") is not a whole number of samples of "
            << _layout.sample_span << " values (inputs " << _layout.input_span << " + labels " << _layout.label_span
            << " at offset " << _layout.labels_offset << ")";
        throw TorchBridgeError(oss.str());
    }
    const int64_t samples = numel / _layout.sample_span;
    const TorchTensor rows = batch.reshape({samples, _layout.sample_span}); // view, no copy
    const TorchTensor inputs = prepare_inputs(rows.narrow(1, 0, _layout.input_span), samples);
    TorchTensor labels = rows.narrow(1, _layout.labels_offset, _layout.label_span).reshape(with_batch(_layout.label_shape, samples));
    labels = labels.to(_device, torch::kFloat);
    record_label_counts(labels);

    set_mode(true);
    std::vector<TorchTensor> params; // clipped parameters
    if (_config.grad_clip > 0.0)
    {
        for (auto &entry : _model->named_parameters())
        {
            if (entry.second.requires_grad()) params.push_back(entry.second);
        }
    }
    const bool closure_mode = optimizer_needs_closure(_config.optimizer); // lbfgs re-evaluates the loss
    const int64_t accum = closure_mode ? 1 : _config.grad_accum_steps;

    const int64_t mini = (_config.batch_size > 0) ? std::min(_config.batch_size, samples) : samples;
    TorchTensor last_loss;
    _last_output = TorchTensor();
    _last_labels = TorchTensor();
    // _last_labels may view the caller's batch buffer (zero-copy NIF binary, freed after this call): it
    // is cloned on success below; when a mini-batch throws (c10::Error, out of memory) the guard drops
    // both, so last_train_accuracy() never reads the freed buffer
    struct LastBatchGuard
    {
        NerlWorkerTorch &worker;
        bool committed = false;
        ~LastBatchGuard()
        {
            if (!committed) worker._last_output = worker._last_labels = TorchTensor();
        }
    } last_batch_guard{*this};
    for (int64_t epoch = 0; epoch < _config.epochs; epoch++)
    {
        const TorchTensor order = _config.shuffle ? torch::randperm(samples, torch::TensorOptions().dtype(torch::kLong).device(_device))
                                                  : TorchTensor();
        for (int64_t start = 0; start < samples; start += mini)
        {
            const int64_t len = std::min(mini, samples - start);
            TorchTensor x = inputs, y = labels;
            if (order.defined())
            {
                const TorchTensor idx = order.narrow(0, start, len);
                x = inputs.index_select(0, idx);
                y = labels.index_select(0, idx);
            }
            else if (len != samples)
            {
                x = inputs.narrow(0, start, len);
                y = labels.narrow(0, start, len);
            }

            if (closure_mode)
            {
                apply_scheduled_lr();
                TorchTensor task_loss; // first evaluation, without the FedProx term
                TorchTensor task_output;
                const TorchTensor loss = _optimizer->step([&]() -> TorchTensor {
                    _optimizer->zero_grad();
                    const TorchTensor output = _model->forward(x);
                    TorchTensor closure_loss = compute_loss(_config, output, y);
                    closure_loss.backward();
                    if (!task_loss.defined())
                    {
                        task_loss = closure_loss.detach();
                        task_output = output.detach();
                    }
                    const double prox = add_proximal_gradient(true); // the line search minimizes loss + proximal term
                    if (_config.grad_clip > 0.0) torch::nn::utils::clip_grad_norm_(params, _config.grad_clip);
                    return prox > 0.0 ? closure_loss.detach() + prox : closure_loss;
                });
                if (!torch::isfinite(loss).item<bool>())
                {
                    _last_output = _last_labels = TorchTensor();
                    return TrainResult{loss.item<float>(), false};
                }
                last_loss = task_loss.defined() ? task_loss : loss.detach();
                _last_output = task_output;
                _last_labels = y;
                after_optimizer_step(last_loss);
                continue;
            }

            if (_accum_count == 0) _optimizer->zero_grad(); // a new accumulation window
            const TorchTensor output = _model->forward(x);
            const TorchTensor loss = compute_loss(_config, output, y);
            if (!torch::isfinite(loss).item<bool>())
            {
                // Drop the window: a NaN / inf step would corrupt the weights.
                _optimizer->zero_grad();
                _accum_count = 0;
                _last_output = _last_labels = TorchTensor();
                return TrainResult{loss.item<float>(), false};
            }
            (accum > 1 ? loss / static_cast<double>(accum) : loss).backward();
            last_loss = loss.detach();
            _last_output = output.detach();
            _last_labels = y;
            if (++_accum_count < accum) continue; // keep accumulating (also across received batches)
            apply_scheduled_lr();
            add_proximal_gradient();
            if (_config.grad_clip > 0.0) torch::nn::utils::clip_grad_norm_(params, _config.grad_clip);
            _optimizer->step();
            _accum_count = 0;
            after_optimizer_step(last_loss);
        }
        if (_scheduler->active() && _config.schedule.per_epoch)
        {
            _scheduler->step(last_loss.item<double>());
            apply_scheduled_lr();
        }
    }
    // the labels may view the caller's batch buffer (zero-copy NIF binary, valid for this call only)
    if (_last_labels.defined()) _last_labels = _last_labels.clone();
    last_batch_guard.committed = true;
    return TrainResult{last_loss.item<float>(), true};
}

std::optional<double> NerlWorkerTorch::last_train_accuracy()
{
    std::lock_guard<std::mutex> lock(_mutex);
    if (!_last_output.defined() || !_last_labels.defined() || _last_output.dim() == 0) return std::nullopt;
    const int64_t samples = _last_output.size(0);
    if (samples <= 0 || _last_labels.numel() % samples != 0) return std::nullopt;
    torch::NoGradGuard no_grad;
    const TorchTensor pred = _last_output.reshape({samples, -1}).to(torch::kCPU, torch::kFloat).contiguous();
    const TorchTensor labels = _last_labels.reshape({samples, -1}).to(torch::kCPU, torch::kFloat).contiguous();
    return train_accuracy(pred.data_ptr<float>(), samples, pred.size(1), labels.data_ptr<float>(), labels.size(1),
                          accuracy_mode_for_loss(_config.loss));
}

TorchTensor NerlWorkerTorch::predict_batch(const TorchTensor &batch)
{
    std::lock_guard<std::mutex> lock(_mutex);
    apply_threads();
    int64_t samples = 0;
    const TorchTensor features = prediction_features(batch, samples);
    const TorchTensor x = prepare_inputs(features, samples); // dtype / device moves happen outside inference mode
    set_mode(false);
    c10::InferenceMode inference;
    return _model->forward(x).to(torch::kCPU).contiguous();
}

NerlTensorType NerlWorkerTorch::prediction_type(NerlTensorType input_type) const
{
    if (_config.output_type) return *_config.output_type;
    return input_type == NerlTensorType::Double ? NerlTensorType::Double : NerlTensorType::Float;
}

// ---------------------------------------------------------------------------
// Federated learning: weights exchange
// ---------------------------------------------------------------------------

TorchTensor NerlWorkerTorch::get_weights()
{
    std::lock_guard<std::mutex> lock(_mutex);
    torch::NoGradGuard no_grad;
    std::vector<TorchTensor> parts;
    for (const auto &t : weight_tensors())
    {
        parts.push_back(t.detach().reshape({-1}).to(torch::kCPU, torch::kFloat));
    }
    if (parts.empty()) return torch::empty({0}, torch::kFloat);
    return torch::cat(parts).contiguous();
}

/// A flat weights vector (get_weights layout) checked against the model: floating point,
/// one value per weight, finite.
TorchTensor NerlWorkerTorch::checked_flat_weights(const TorchTensor &flat_in, const char *what) const
{
    if (!flat_in.is_floating_point())
    {
        throw TorchBridgeError(std::string(what) + ": weights must be a floating point tensor, got " + std::string(c10::toString(flat_in.scalar_type())));
    }
    const TorchTensor flat = flat_in.reshape({-1});
    int64_t expected = 0;
    for (const auto &t : weight_tensors()) expected += t.numel();
    if (flat.numel() != expected)
    {
        throw TorchBridgeError(std::string(what) + ": expected " + std::to_string(expected) + " values (model weights), got " +
                               std::to_string(flat.numel()));
    }
    if (!torch::isfinite(flat).all().item<bool>())
    {
        throw TorchBridgeError(std::string(what) + ": weights contain NaN or inf values, model left unchanged");
    }
    return flat;
}

void NerlWorkerTorch::set_weights(const TorchTensor &flat_in)
{
    std::lock_guard<std::mutex> lock(_mutex);
    const TorchTensor flat = checked_flat_weights(flat_in, "set_weights");
    const std::vector<TorchTensor> tensors = weight_tensors();
    torch::NoGradGuard no_grad;
    int64_t offset = 0;
    for (const auto &t : tensors)
    {
        const int64_t n = t.numel();
        t.copy_(flat.narrow(0, offset, n).view(t.sizes()));
        offset += n;
    }
    snapshot_global(); // FedProx: the global model of the round
    // Gradients accumulated for the old weights are meaningless now; lbfgs' curvature history too.
    if (_config.fl_reset_optimizer || optimizer_needs_closure(_config.optimizer))
    {
        rebuild_optimizer();
    }
    else
    {
        _optimizer->zero_grad();
        _accum_count = 0;
    }
}

void NerlWorkerTorch::set_fedprox_anchor(const TorchTensor &flat_in)
{
    std::lock_guard<std::mutex> lock(_mutex);
    const TorchTensor flat = checked_flat_weights(flat_in, "set_fedprox_anchor");
    if (_config.fedprox_mu <= 0.0) return;
    // the parameters lead the flat layout (named_parameters order); the anchor holds the
    // trainable ones, in the model's dtype / device (like snapshot_global)
    std::vector<TorchTensor> anchor;
    torch::NoGradGuard no_grad;
    int64_t offset = 0;
    for (auto &entry : _model->named_parameters())
    {
        const TorchTensor &w = entry.second;
        const int64_t n = w.numel();
        if (w.requires_grad())
        {
            anchor.push_back(flat.narrow(0, offset, n).view(w.sizes()).to(w.device(), w.scalar_type()).clone());
        }
        offset += n;
    }
    _global_params = std::move(anchor);
}

double NerlWorkerTorch::proximal_term()
{
    std::lock_guard<std::mutex> lock(_mutex);
    const double mu = _config.fedprox_mu;
    if (mu <= 0.0 || _global_params.empty()) return 0.0;
    torch::NoGradGuard no_grad;
    double squared = 0.0;
    size_t i = 0;
    for (auto &entry : _model->named_parameters())
    {
        const TorchTensor &w = entry.second;
        if (!w.requires_grad()) continue;
        if (i == _global_params.size()) break;
        const TorchTensor global = _global_params[i++].to(w.device(), w.scalar_type());
        squared += (w.detach() - global).to(torch::kDouble).pow(2).sum().item<double>();
    }
    return 0.5 * mu * squared;
}

int64_t NerlWorkerTorch::param_count()
{
    std::lock_guard<std::mutex> lock(_mutex);
    return count_params();
}

int64_t NerlWorkerTorch::count_params() const
{
    int64_t total = 0;
    for (auto &entry : _model->named_parameters()) total += entry.second.numel();
    return total;
}

int64_t NerlWorkerTorch::weights_count()
{
    std::lock_guard<std::mutex> lock(_mutex);
    int64_t total = 0;
    for (const auto &t : weight_tensors()) total += t.numel();
    return total;
}

// ---------------------------------------------------------------------------
// Runtime configuration / checkpoints
// ---------------------------------------------------------------------------

void NerlWorkerTorch::update_train_params(const TrainParamsMap &updates)
{
    std::lock_guard<std::mutex> lock(_mutex);
    TrainParamsMap merged = _train_params;
    for (const auto &entry : updates) merged[entry.first] = entry.second;
    TorchTrainConfig next = parse_train_config(merged); // validates before anything changes

    if (next.model_spec != _config.model_spec || next.model_path != _config.model_path)
    {
        throw TorchBridgeError("update_train_params cannot replace the model (model_spec / model_path); create a new worker");
    }
    const torch::Device next_device = resolve_device(next.device);
    bool optimizer_changed = false, scheduler_changed = false;
    for (const auto &entry : updates)
    {
        optimizer_changed = optimizer_changed || is_optimizer_param(entry.first);
        scheduler_changed = scheduler_changed || is_scheduler_param(entry.first);
    }
    const bool layout_changed = next.input_shape != _config.input_shape || next.labels_shape != _config.labels_shape ||
                                next.labels_offset != _config.labels_offset;
    const bool device_changed = next_device != _device;

    _train_params = std::move(merged);
    _config = std::move(next);
    if (device_changed)
    {
        _device = next_device;
        _model->to(_device, _model_dtype);
    }
    if (layout_changed) init_layout();
    if (scheduler_changed) rebuild_scheduler(); // a new schedule starts from its step 0
    if (optimizer_changed || device_changed) rebuild_optimizer();
    LogInfo << "[torchBridge] train params updated: lr=" << _config.learning_rate << " epochs=" << _config.epochs
            << " optimizer=" << _config.optimizer << " lr_scheduler=" << _config.schedule.name << " loss=" << _config.loss
            << " device=" << device_str(_device) << std::endl;
}

void NerlWorkerTorch::save_model(const std::string &path)
{
    std::lock_guard<std::mutex> lock(_mutex);
    _model->save(path);
}

void NerlWorkerTorch::load_model(const std::string &path)
{
    std::lock_guard<std::mutex> lock(_mutex);
    _model->load(path);
    _global_params.clear(); // the FedProx snapshot belonged to the previous weights
    rebuild_optimizer(); // optimizer state belonged to the previous weights
}

NerlWorkerTorch::Info NerlWorkerTorch::info()
{
    std::lock_guard<std::mutex> lock(_mutex);
    Info i;
    i.kind = _model->kind();
    i.device = device_str(_device);
    i.dtype = c10::toString(_model_dtype);
    i.model_dtype_policy = model_dtype_policy_name(_config.model_dtype);
    i.optimizer = _config.optimizer;
    i.loss = _config.loss;
    i.lr = get_learning_rate(*_optimizer);
    i.lr_scheduler = _config.schedule.name;
    i.fedprox_mu = _config.fedprox_mu;
    i.optimizer_steps = _optimizer_steps;
    i.scheduler_steps = _scheduler->steps();
    i.param_count = count_params();
    for (const auto &t : weight_tensors()) i.weights_count += t.numel();
    i.layers = _model->num_layers();
    i.output_shape = _output_shape;
    return i;
}

std::shared_ptr<std::vector<int>> NerlWorkerTorch::get_distributed_system_train_labels_count()
{
    std::lock_guard<std::mutex> lock(_mutex);
    auto counts = std::make_shared<std::vector<int>>();
    counts->reserve(_label_counts.size());
    for (float c : _label_counts) counts->push_back(static_cast<int>(std::lround(c)));
    return counts;
}

} // namespace nerlnet::torchbridge
