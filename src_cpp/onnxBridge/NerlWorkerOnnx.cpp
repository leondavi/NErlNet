/*****************************************************
 * Authors: David Leon
 *
 * NerlWorkerOnnx - implementation (see NerlWorkerOnnx.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "NerlWorkerOnnx.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <sstream>

#include <Logger.h>

#include "../common/trainAccuracy.h"
#include "OnnxRuntimeEnv.h"
#include "OnnxTempDir.h"

namespace nerlnet::onnxbridge
{
namespace
{

constexpr int kWeightedAvgClientType = 3; // WORKER_DISTRIBUTED_SYSTEM_TYPE_FEDCLIENTWEIGHTEDAVGCLASSIFICATION
constexpr int kWeightedAvgServerType = 4;

std::string shape_str(const Shape &shape)
{
    std::ostringstream oss;
    oss << "[";
    for (size_t i = 0; i < shape.size(); i++) oss << (i ? ", " : "") << shape[i];
    oss << "]";
    return oss.str();
}

int64_t product(const Shape &dims)
{
    int64_t total = 1;
    for (int64_t d : dims) total *= d;
    return total;
}

/// Dims after the batch dim when all of them are fixed, else empty.
Shape fixed_sample_dims(const Shape &declared)
{
    if (declared.size() < 2) return {};
    Shape sample(declared.begin() + 1, declared.end());
    for (int64_t d : sample)
    {
        if (d <= 0) return {};
    }
    return sample;
}

bool is_integer_dtype(int32_t t)
{
    return !onnx_dtype_is_floating(t) && t != onnx_dtype::UNDEFINED;
}

} // namespace

// ---------------------------------------------------------------------------
// Construction
// ---------------------------------------------------------------------------

NerlWorkerOnnx::NerlWorkerOnnx(int distributed_system_type, std::string distributed_system_args_str, TrainParamsMap train_params)
    : NerlWorker(distributed_system_type, std::move(distributed_system_args_str), train_params),
      _train_params(std::move(train_params)),
      _config(parse_train_config(_train_params))
{
    if (!_config.model_path.empty()) _model = std::make_unique<OnnxSession>(_config.model_path, _config);

    if (_config.artifacts.complete())
    {
        if (!training_api_available())
        {
            _training_disabled_reason = NERL_ONNX_TRAINING ? "the loaded ONNX Runtime library has no Training API"
                                                           : "this build was compiled without the ONNX Runtime Training API";
            if (!_model)
            {
                throw OnnxBridgeError(std::string(INFERENCE_ONLY_MSG) + " (" + _training_disabled_reason +
                                      "; set onnx_path to run inference)");
            }
            LogWarning << "[onnxBridge] onnx_training_artifacts ignored: " << _training_disabled_reason
                       << " - the worker is inference-only" << std::endl;
        }
        else
        {
            if (!_model && _config.output_name.empty())
            {
                throw OnnxBridgeError("training-only onnx worker needs output_name (or onnx_path) to export its inference model");
            }
            _trainer = std::make_unique<OnnxTrainer>(_config);
            _inference_stale = !_model; // no inference model yet: export one on the first predict
        }
    }
    init_layout();
    LogInfo << "[onnxBridge] worker ready: " << (_trainer ? "training" : "inference") << " model"
            << (_model ? " '" + _model->origin() + "'" : std::string()) << " on "
            << (_trainer ? _trainer->execution_provider() : _model->execution_provider()) << ", input span " << _layout.input_span
            << ", labels " << _layout.label_span << std::endl;
}

NerlWorkerOnnx::~NerlWorkerOnnx()
{
    if (process_exiting())
    {
        // The ONNX Runtime environment is already gone (exit handler): releasing sessions now
        // would touch freed ORT state. The OS reclaims the memory.
        (void)_model.release();
        (void)_model_fp16.release();
        (void)_trainer.release();
    }
}

void NerlWorkerOnnx::init_layout()
{
    _layout = BatchLayout{};
    // Inputs: input_tensor_shape, else the fixed dims of the declared model input.
    if (!_config.input_shape.empty())
    {
        _layout.sample_shape = Shape(_config.input_shape.begin() + 1, _config.input_shape.end());
        if (_layout.sample_shape.empty()) _layout.sample_shape = {1};
    }
    else if (_model)
    {
        _layout.sample_shape = fixed_sample_dims(_model->input().dims);
    }
    else if (_trainer)
    {
        _layout.sample_shape = fixed_sample_dims(_trainer->features_input().dims);
    }
    _layout.input_span = _layout.sample_shape.empty() ? 0 : product(_layout.sample_shape);

    // Labels: labels_shape, else the training labels input, else the model output.
    if (!_config.labels_shape.empty())
    {
        _layout.label_sample_shape = Shape(_config.labels_shape.begin() + 1, _config.labels_shape.end());
        if (_layout.label_sample_shape.empty()) _layout.label_sample_shape = {1};
    }
    else if (_trainer && _trainer->labels_input().dims.size() == 1)
    {
        _layout.label_sample_shape = {1}; // class index per sample
    }
    else if (_trainer)
    {
        _layout.label_sample_shape = fixed_sample_dims(_trainer->labels_input().dims);
    }
    else if (_model)
    {
        _layout.label_sample_shape = fixed_sample_dims(_model->output().dims);
    }
    _layout.label_span = _layout.label_sample_shape.empty() ? 0 : product(_layout.label_sample_shape);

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
            throw OnnxBridgeError("train param 'labels_offset' must be an integer or 'default', got '" + offset + "'");
        }
        if (_layout.labels_offset < 0) throw OnnxBridgeError("train param 'labels_offset' must be >= 0");
    }
    _layout.sample_span = std::max(_layout.input_span, _layout.labels_offset + _layout.label_span);
    _layout.valid = _layout.input_span > 0 && _layout.label_span > 0;
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

std::vector<unsigned char> NerlWorkerOnnx::gather(const NerlTensorView &batch, int64_t samples, int64_t row_span, int64_t offset,
                                                  int64_t span, int32_t dst_type) const
{
    const size_t src_esize = nerltensor::tensor_type_size(batch.type);
    const size_t dst_esize = onnx_dtype_size(dst_type);
    std::vector<unsigned char> out(static_cast<size_t>(samples * span) * dst_esize);
    if (row_span == span && offset == 0)
    {
        convert_elements(batch.data, batch.type, out.size() / dst_esize, dst_type, _config.input_scale, out.data());
        return out;
    }
    for (int64_t s = 0; s < samples; s++)
    {
        convert_elements(batch.data + static_cast<size_t>(s * row_span + offset) * src_esize, batch.type, static_cast<size_t>(span),
                         dst_type, _config.input_scale, out.data() + static_cast<size_t>(s * span) * dst_esize);
    }
    return out;
}

std::vector<unsigned char> NerlWorkerOnnx::gather_labels(const NerlTensorView &batch, int64_t samples, const OnnxValueInfo &declared,
                                                         Shape &labels_shape)
{
    int32_t type = declared.elem_type;
    if (type == onnx_dtype::UNDEFINED)
    {
        switch (_config.labels_dtype)
        {
            case LabelsDtype::Int64: type = onnx_dtype::INT64; break;
            case LabelsDtype::Int32: type = onnx_dtype::INT32; break;
            default: type = onnx_dtype::FLOAT; break;
        }
    }
    if (!is_integer_dtype(type))
    {
        labels_shape = {samples};
        labels_shape.insert(labels_shape.end(), _layout.label_sample_shape.begin(), _layout.label_sample_shape.end());
        if (declared.dims.size() == 1 && _layout.label_span == 1) labels_shape = {samples};
        // Labels are values, never scaled.
        std::vector<unsigned char> out(static_cast<size_t>(samples * _layout.label_span) * onnx_dtype_size(type));
        const size_t src_esize = nerltensor::tensor_type_size(batch.type);
        const size_t dst_esize = onnx_dtype_size(type);
        for (int64_t s = 0; s < samples; s++)
        {
            convert_elements(batch.data + static_cast<size_t>(s * _layout.sample_span + _layout.labels_offset) * src_esize, batch.type,
                             static_cast<size_t>(_layout.label_span), type, 1.0,
                             out.data() + static_cast<size_t>(s * _layout.label_span) * dst_esize);
        }
        return out;
    }
    // Integer labels = class indices: one-hot rows -> argmax, single values -> rounded.
    std::vector<float> row(static_cast<size_t>(_layout.label_span));
    std::vector<float> classes(static_cast<size_t>(samples));
    const size_t src_esize = nerltensor::tensor_type_size(batch.type);
    for (int64_t s = 0; s < samples; s++)
    {
        convert_elements(batch.data + static_cast<size_t>(s * _layout.sample_span + _layout.labels_offset) * src_esize, batch.type,
                         row.size(), onnx_dtype::FLOAT, 1.0, reinterpret_cast<unsigned char *>(row.data()));
        classes[static_cast<size_t>(s)] =
            row.size() == 1 ? row[0] : static_cast<float>(std::max_element(row.begin(), row.end()) - row.begin());
    }
    labels_shape = {samples};
    std::vector<unsigned char> out(classes.size() * onnx_dtype_size(type));
    convert_elements(reinterpret_cast<const unsigned char *>(classes.data()), NerlTensorType::Float, classes.size(), type, 1.0, out.data());
    return out;
}

void NerlWorkerOnnx::record_label_counts(const NerlTensorView &batch, int64_t samples)
{
    const int ds_type = get_distributed_system_type();
    if (ds_type != kWeightedAvgClientType && ds_type != kWeightedAvgServerType) return;
    std::vector<float> row(static_cast<size_t>(_layout.label_span));
    const size_t src_esize = nerltensor::tensor_type_size(batch.type);
    std::vector<float> counts;
    if (_layout.label_span > 1) counts.assign(row.size(), 0.0F);
    for (int64_t s = 0; s < samples; s++)
    {
        convert_elements(batch.data + static_cast<size_t>(s * _layout.sample_span + _layout.labels_offset) * src_esize, batch.type,
                         row.size(), onnx_dtype::FLOAT, 1.0, reinterpret_cast<unsigned char *>(row.data()));
        if (row.size() > 1)
        {
            for (size_t i = 0; i < row.size(); i++) counts[i] += row[i]; // one-hot rows
        }
        else if (row[0] >= 0.0F && row[0] < 1e6F)
        {
            const auto cls = static_cast<size_t>(std::lround(row[0]));
            if (cls >= counts.size()) counts.resize(cls + 1, 0.0F);
            counts[cls] += 1.0F;
        }
    }
    _label_counts = std::move(counts);
}

OnnxSession &NerlWorkerOnnx::select_session(NerlTensorType input_type)
{
    const bool half_input = input_type == NerlTensorType::Float16 || input_type == NerlTensorType::BFloat16;
    const bool want_fp16 = _config.model_dtype == ModelDtypePolicy::Float16 ||
                           (_config.model_dtype == ModelDtypePolicy::MatchInput && half_input);
    if (want_fp16 && !_config.model_fp16_path.empty() && _fp16_variant_usable)
    {
        if (!_model_fp16)
        {
            _model_fp16 = std::make_unique<OnnxSession>(_config.model_fp16_path, _config);
            if (_model && _model_fp16->weights_count() != _model->weights_count())
            {
                LogWarning << "[onnxBridge] float16 variant has a different number of weights than the float32 model" << std::endl;
            }
            LogInfo << "[onnxBridge] using the float16 model variant '" << _config.model_fp16_path << "' (model_dtype="
                    << model_dtype_policy_name(_config.model_dtype) << ")" << std::endl;
        }
        return *_model_fp16;
    }
    if (!_model) throw OnnxBridgeError("no inference model available (set onnx_path)");
    return *_model;
}

void NerlWorkerOnnx::refresh_inference_model()
{
    if (!_trainer || !_inference_stale) return;
    if (!_trainer->can_export())
    {
        throw OnnxBridgeError("predict after training needs onnx_training_artifacts.eval_model to export the trained model");
    }
    const std::string output = !_config.output_name.empty() ? _config.output_name : _model->output().name;
    const std::string path = private_temp_file(".onnx"); // private 0700 directory (OnnxTempDir.h)
    std::vector<unsigned char> bytes;
    try
    {
        _trainer->export_inference_model(path, {output});
        bytes = read_file_bytes(path);
    }
    catch (...)
    {
        std::remove(path.c_str());
        throw;
    }
    std::remove(path.c_str());
    const std::string origin = _model ? _model->origin() : _config.artifacts.eval_model;
    _model = std::make_unique<OnnxSession>(std::move(bytes), origin + " (trained)", _config);
    _model_fp16.reset();
    _fp16_variant_usable = false; // the float16 variant does not hold the trained weights
    _inference_stale = false;
}

// ---------------------------------------------------------------------------
// Train / predict
// ---------------------------------------------------------------------------

NerlWorkerOnnx::TrainResult NerlWorkerOnnx::train_batch(const NerlTensorView &batch)
{
    std::lock_guard<std::mutex> lock(_mutex);
    if (!_trainer)
    {
        throw OnnxBridgeError(_training_disabled_reason.empty() ? INFERENCE_ONLY_MSG
                                                                : std::string(INFERENCE_ONLY_MSG) + " (" + _training_disabled_reason + ")");
    }
    if (!_layout.valid)
    {
        throw OnnxBridgeError("cannot train: set input_tensor_shape and labels_shape (they cannot be inferred from the training model)");
    }
    const auto numel = static_cast<int64_t>(batch.num_elements);
    if (numel % _layout.sample_span != 0)
    {
        std::ostringstream oss;
        oss << "train batch with " << numel << " elements is not a whole number of samples of " << _layout.sample_span
            << " values (inputs " << _layout.input_span << " + labels " << _layout.label_span << " at offset " << _layout.labels_offset
            << ")";
        throw OnnxBridgeError(oss.str());
    }
    const int64_t samples = numel / _layout.sample_span;
    const OnnxValueInfo &features = _trainer->features_input();
    const int32_t x_type = features.elem_type == onnx_dtype::UNDEFINED ? onnx_dtype::FLOAT : features.elem_type;
    const std::vector<unsigned char> x = gather(batch, samples, _layout.sample_span, 0, _layout.input_span, x_type);
    Shape y_shape;
    const std::vector<unsigned char> y = gather_labels(batch, samples, _trainer->labels_input(), y_shape);
    record_label_counts(batch, samples);

    const int64_t mini = (_config.batch_size > 0) ? std::min(_config.batch_size, samples) : samples;
    const size_t x_row = static_cast<size_t>(_layout.input_span) * onnx_dtype_size(x_type);
    const size_t y_row = y.size() / static_cast<size_t>(samples);
    TrainResult result;
    _last_accuracy.reset();
    std::vector<float> predictions;
    Shape predictions_shape;
    for (int64_t epoch = 0; epoch < _config.epochs; epoch++)
    {
        for (int64_t start = 0; start < samples; start += mini)
        {
            const int64_t len = std::min(mini, samples - start);
            Shape xs = {len};
            xs.insert(xs.end(), _layout.sample_shape.begin(), _layout.sample_shape.end());
            Shape ys = y_shape;
            ys[0] = len;
            bool finite = true;
            const bool last_step = epoch + 1 == _config.epochs && start + len >= samples; // its loss is reported
            result.loss = _trainer->train_step(x.data() + static_cast<size_t>(start) * x_row, xs, y.data() + static_cast<size_t>(start) * y_row,
                                               ys, finite, last_step ? &predictions : nullptr, &predictions_shape);
            _inference_stale = true;
            if (!finite)
            {
                result.finite = false;
                return result;
            }
            if (last_step) _last_accuracy = step_accuracy(batch, start, len, predictions);
        }
    }
    return result;
}

std::optional<double> NerlWorkerOnnx::step_accuracy(const NerlTensorView &batch, int64_t start, int64_t len,
                                                    const std::vector<float> &predictions) const
{
    if (predictions.empty() || len <= 0 || predictions.size() % static_cast<size_t>(len) != 0) return std::nullopt;
    // the labels of the mini-batch as values (float32, never scaled): class indices or one-hot rows
    std::vector<float> labels(static_cast<size_t>(len * _layout.label_span));
    const size_t src_esize = nerltensor::tensor_type_size(batch.type);
    for (int64_t s = 0; s < len; s++)
    {
        convert_elements(batch.data + static_cast<size_t>((start + s) * _layout.sample_span + _layout.labels_offset) * src_esize,
                         batch.type, static_cast<size_t>(_layout.label_span), onnx_dtype::FLOAT, 1.0,
                         reinterpret_cast<unsigned char *>(labels.data() + static_cast<size_t>(s * _layout.label_span)));
    }
    const auto pred_cols = static_cast<int64_t>(predictions.size() / static_cast<size_t>(len));
    return train_accuracy(predictions.data(), len, pred_cols, labels.data(), _layout.label_span, AccuracyMode::Argmax);
}

std::optional<double> NerlWorkerOnnx::last_train_accuracy()
{
    std::lock_guard<std::mutex> lock(_mutex);
    return _last_accuracy;
}

OnnxRunResult NerlWorkerOnnx::predict_batch(const NerlTensorView &batch)
{
    std::lock_guard<std::mutex> lock(_mutex);
    refresh_inference_model();
    OnnxSession &session = select_session(batch.type);
    const int32_t in_type = session.input().elem_type;

    const auto numel = static_cast<int64_t>(batch.num_elements);
    const auto rows = static_cast<int64_t>(batch.rows());
    int64_t span = _layout.input_span;
    Shape sample_shape = _layout.sample_shape;
    if (span <= 0)
    {
        // No layout: every row is one sample of the model's per-sample size.
        span = rows > 0 ? numel / rows : numel;
        sample_shape = {span};
    }
    const int64_t per_row = rows > 0 ? numel / rows : 0;
    int64_t samples = 0, row_span = span;
    if (per_row == span || (per_row != _layout.sample_span && numel % span == 0))
    {
        samples = numel / span; // rows of inputs only
    }
    else if (_layout.sample_span > span && per_row == _layout.sample_span)
    {
        samples = rows; // rows of inputs | labels: drop the labels
        row_span = _layout.sample_span;
    }
    else
    {
        std::ostringstream oss;
        oss << "predict batch with " << numel << " elements (shape " << shape_str(batch.shape()) << ") does not match the model input "
            << shape_str(sample_shape) << " (" << span << " values per sample)";
        throw OnnxBridgeError(oss.str());
    }

    Shape shape = {samples};
    shape.insert(shape.end(), sample_shape.begin(), sample_shape.end());
    const bool scaled = _config.input_scale != 1.0 && !nerltensor::tensor_type_is_float(batch.type) && onnx_dtype_is_floating(in_type);
    if (row_span == span && onnx_type_of(batch.type) == in_type && !scaled)
    {
        return session.run(batch.data, shape); // zero copy: the NerlTensor binary feeds the model directly
    }
    const std::vector<unsigned char> x = gather(batch, samples, row_span, 0, span, in_type);
    return session.run(x.data(), shape);
}

// ---------------------------------------------------------------------------
// Federated learning
// ---------------------------------------------------------------------------

std::vector<float> NerlWorkerOnnx::get_weights()
{
    std::lock_guard<std::mutex> lock(_mutex);
    if (_trainer) return _trainer->get_weights();
    return _model->get_weights();
}

void NerlWorkerOnnx::set_weights(const std::vector<float> &values)
{
    std::lock_guard<std::mutex> lock(_mutex);
    if (_trainer)
    {
        _trainer->set_weights(values.data(), values.size());
        _inference_stale = true;
        return;
    }
    _model->set_weights(values.data(), values.size());
    if (_model_fp16)
    {
        if (_model_fp16->weights_count() == values.size())
        {
            _model_fp16->set_weights(values.data(), values.size());
        }
        else
        {
            _model_fp16.reset();
            _fp16_variant_usable = false;
            LogWarning << "[onnxBridge] float16 variant disabled: its weights do not match the federated weights" << std::endl;
        }
    }
    else if (!_config.model_fp16_path.empty())
    {
        _fp16_variant_usable = false; // would load stale weights from disk
    }
}

int64_t NerlWorkerOnnx::param_count()
{
    std::lock_guard<std::mutex> lock(_mutex);
    return static_cast<int64_t>(_trainer ? _trainer->param_count() : _model->weights_count());
}

int64_t NerlWorkerOnnx::weights_count()
{
    std::lock_guard<std::mutex> lock(_mutex);
    return static_cast<int64_t>(_trainer ? _trainer->weights_count() : _model->weights_count());
}

std::shared_ptr<std::vector<int>> NerlWorkerOnnx::get_distributed_system_train_labels_count()
{
    std::lock_guard<std::mutex> lock(_mutex);
    auto counts = std::make_shared<std::vector<int>>();
    for (float c : _label_counts) counts->push_back(static_cast<int>(std::lround(c)));
    return counts;
}

// ---------------------------------------------------------------------------
// Runtime updates / checkpoints / introspection
// ---------------------------------------------------------------------------

void NerlWorkerOnnx::update_train_params(const TrainParamsMap &updates)
{
    std::lock_guard<std::mutex> lock(_mutex);
    TrainParamsMap merged = _train_params;
    for (const auto &entry : updates)
    {
        if (entry.first == "optimizer" || entry.first == "optimizer_args" || entry.first == "loss")
        {
            LogWarning << "[onnxBridge] train param '" << entry.first << "' is fixed by the ONNX training artifacts - ignored" << std::endl;
            continue;
        }
        merged[entry.first] = entry.second;
    }
    OnnxTrainConfig updated = parse_train_config(merged); // validates before applying
    if (_trainer && updated.learning_rate_set) _trainer->set_learning_rate(updated.learning_rate);
    _config.learning_rate = updated.learning_rate;
    _config.learning_rate_set = updated.learning_rate_set;
    _config.epochs = updated.epochs;
    _config.batch_size = updated.batch_size;
    _train_params = std::move(merged);
}

void NerlWorkerOnnx::save_model(const std::string &path)
{
    std::lock_guard<std::mutex> lock(_mutex);
    if (_trainer)
    {
        const std::string output = !_config.output_name.empty() ? _config.output_name : _model->output().name;
        _trainer->export_inference_model(path, {output});
        return;
    }
    _model->save(path);
}

NerlWorkerOnnx::Info NerlWorkerOnnx::info()
{
    std::lock_guard<std::mutex> lock(_mutex);
    Info i;
    i.kind = _trainer ? "training" : "inference";
    i.trainable = _trainer != nullptr;
    i.model_dtype_policy = model_dtype_policy_name(_config.model_dtype);
    i.fp16_variant = !_config.model_fp16_path.empty() && _fp16_variant_usable;
    i.model_path = _config.model_path;
    if (_model)
    {
        const OnnxModelInfo &graph = _model->model_info();
        i.execution_provider = _model->execution_provider();
        i.input_name = _model->input().name;
        i.input_type = onnx_dtype_name(_model->input().elem_type);
        i.input_shape = _model->input().dims;
        i.output_name = _model->output().name;
        i.output_type = onnx_dtype_name(_model->output().elem_type);
        i.output_shape = _model->output().dims;
        i.opset = graph.default_opset();
        i.ir_version = graph.ir_version;
        i.producer = graph.producer_name + (graph.producer_version.empty() ? "" : " " + graph.producer_version);
    }
    if (_trainer)
    {
        i.execution_provider = _trainer->execution_provider();
        i.weights_count = static_cast<int64_t>(_trainer->weights_count());
        i.param_count = static_cast<int64_t>(_trainer->param_count());
    }
    else
    {
        i.weights_count = static_cast<int64_t>(_model->weights_count());
        i.param_count = i.weights_count;
    }
    return i;
}

} // namespace nerlnet::onnxbridge
