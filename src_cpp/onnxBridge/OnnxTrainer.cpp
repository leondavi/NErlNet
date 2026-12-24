/*****************************************************
 * Authors: David Leon
 *
 * OnnxTrainer - implementation (see OnnxTrainer.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#if NERL_ONNX_TRAINING
#include "onnxTrainingApi.h" // first: see the header
#endif

#include "OnnxTrainer.h"

#include <cmath>
#include <optional>

#include <Logger.h>

#include "OnnxExecutionProvider.h"
#include "OnnxRuntimeEnv.h"
#include "OnnxTensorCodec.h"

namespace nerlnet::onnxbridge
{

#if NERL_ONNX_TRAINING

struct OnnxTrainer::Impl
{
    OnnxTrainConfig config;
    Ort::CheckpointState checkpoint;
    std::unique_ptr<Ort::TrainingSession> session;
    Ort::MemoryInfo cpu{Ort::MemoryInfo::CreateCpu(OrtArenaAllocator, OrtMemTypeDefault)};
    OnnxValueInfo features;
    OnnxValueInfo labels;
    std::string execution_provider;
    bool trainable_only{true};

    explicit Impl(const OnnxTrainConfig &c)
        : config(c), checkpoint(Ort::CheckpointState::LoadCheckpoint(c.artifacts.checkpoint)), trainable_only(c.fl_trainable_only)
    {
        const std::optional<std::string> eval =
            c.artifacts.eval_model.empty() ? std::nullopt : std::optional<std::string>(c.artifacts.eval_model);
        auto create = [&](bool cpu_only) {
            Ort::SessionOptions options = make_session_options(config, cpu_only, execution_provider);
            session = std::make_unique<Ort::TrainingSession>(ort_env(), options, checkpoint, c.artifacts.training_model, eval,
                                                             std::optional<std::string>(c.artifacts.optimizer_model));
        };
        try
        {
            create(false);
        }
        catch (const Ort::Exception &e)
        {
            if (execution_provider == "cpu") throw;
            LogWarning << "[onnxBridge] training session on '" << execution_provider << "' failed (" << e.what() << ") - retrying on cpu"
                       << std::endl;
            create(true);
        }
        describe_inputs();
        if (c.learning_rate_set) session->SetLearningRate(static_cast<float>(c.learning_rate));
    }

    void describe_inputs()
    {
        // Element types / dims come from the training model graph (the training API does not expose them).
        const OnnxModelInfo graph = read_onnx_model(config.artifacts.training_model, false);
        const std::vector<std::string> names = session->InputNames(true);
        if (names.size() != 2)
        {
            throw OnnxBridgeError("training model must have exactly 2 user inputs (features, labels), it has " +
                                  std::to_string(names.size()));
        }
        size_t features_idx = 0;
        if (!config.input_name.empty())
        {
            if (names[0] == config.input_name)
                features_idx = 0;
            else if (names[1] == config.input_name)
                features_idx = 1;
            else
                throw OnnxBridgeError("training model has no input named '" + config.input_name + "'");
        }
        auto find = [&](const std::string &name) -> OnnxValueInfo {
            for (const auto &input : graph.inputs)
            {
                if (input.name == name) return input;
            }
            throw OnnxBridgeError("training model input '" + name + "' is not declared in the graph");
        };
        features = find(names[features_idx]);
        labels = find(names[1 - features_idx]);
    }
};

OnnxTrainer::OnnxTrainer(const OnnxTrainConfig &config)
{
    if (!training_api_runtime_available())
    {
        throw OnnxBridgeError("the loaded ONNX Runtime library has no Training API (not a training build)");
    }
    try
    {
        _impl = std::make_unique<Impl>(config);
    }
    catch (const Ort::Exception &e)
    {
        throw OnnxBridgeError(std::string("cannot create the ONNX training session: ") + e.what());
    }
    LogInfo << "[onnxBridge] training session ready (" << _impl->execution_provider << "), lr=" << learning_rate()
            << ", trainable params=" << param_count() << std::endl;
}

OnnxTrainer::~OnnxTrainer() = default;

const OnnxValueInfo &OnnxTrainer::features_input() const { return _impl->features; }
const OnnxValueInfo &OnnxTrainer::labels_input() const { return _impl->labels; }
const std::string &OnnxTrainer::execution_provider() const { return _impl->execution_provider; }

float OnnxTrainer::train_step(const void *features, const Shape &features_shape, const void *labels, const Shape &labels_shape, bool &finite,
                              std::vector<float> *predictions, Shape *predictions_shape)
{
    auto make = [&](const void *data, const Shape &shape, int32_t type) {
        size_t n = 1;
        for (int64_t d : shape) n *= static_cast<size_t>(d);
        return Ort::Value::CreateTensor(_impl->cpu, const_cast<void *>(data), n * onnx_dtype_size(type), shape.data(), shape.size(),
                                        static_cast<ONNXTensorElementDataType>(type));
    };
    std::vector<Ort::Value> inputs;
    const bool features_first = _impl->session->InputNames(true)[0] == _impl->features.name;
    Ort::Value x = make(features, features_shape, _impl->features.elem_type);
    Ort::Value y = make(labels, labels_shape, _impl->labels.elem_type);
    if (features_first)
    {
        inputs.push_back(std::move(x));
        inputs.push_back(std::move(y));
    }
    else
    {
        inputs.push_back(std::move(y));
        inputs.push_back(std::move(x));
    }
    try
    {
        std::vector<Ort::Value> outputs = _impl->session->TrainStep(inputs);
        Shape loss_shape;
        const std::vector<float> loss = tensor_to_floats(outputs.at(0), loss_shape);
        const float value = loss.empty() ? NAN : loss[0];
        finite = std::isfinite(value);
        if (predictions != nullptr)
        {
            predictions->clear();
            Shape shape;
            if (finite && outputs.size() >= 2) *predictions = tensor_to_floats(outputs[1], shape); // before the optimizer step
            if (predictions_shape != nullptr) *predictions_shape = shape;
        }
        if (finite) _impl->session->OptimizerStep();
        _impl->session->LazyResetGrad();
        return value;
    }
    catch (const Ort::Exception &e)
    {
        throw OnnxBridgeError(std::string("train step failed: ") + e.what());
    }
}

void OnnxTrainer::set_learning_rate(double lr) { _impl->session->SetLearningRate(static_cast<float>(lr)); }
double OnnxTrainer::learning_rate() const { return _impl->session->GetLearningRate(); }

std::vector<float> OnnxTrainer::get_weights()
{
    Ort::Value buffer = _impl->session->ToBuffer(_impl->trainable_only);
    Shape shape;
    return tensor_to_floats(buffer, shape);
}

size_t OnnxTrainer::weights_count()
{
    return _impl->session->ToBuffer(_impl->trainable_only).GetTensorTypeAndShapeInfo().GetElementCount();
}

size_t OnnxTrainer::param_count()
{
    return _impl->session->ToBuffer(true).GetTensorTypeAndShapeInfo().GetElementCount();
}

void OnnxTrainer::set_weights(const float *values, size_t n)
{
    const size_t expected = weights_count();
    if (n != expected)
    {
        throw OnnxBridgeError("set_weights: got " + std::to_string(n) + " values, the training session has " + std::to_string(expected) +
                              (_impl->trainable_only ? " trainable" : "") + " parameter elements");
    }
    for (size_t i = 0; i < n; i++)
    {
        if (!std::isfinite(values[i])) throw OnnxBridgeError("set_weights: value " + std::to_string(i) + " is not finite");
    }
    const Shape shape = {static_cast<int64_t>(n)};
    Ort::Value buffer = Ort::Value::CreateTensor<float>(_impl->cpu, const_cast<float *>(values), n, shape.data(), shape.size());
    try
    {
        _impl->session->FromBuffer(buffer);
    }
    catch (const Ort::Exception &e)
    {
        throw OnnxBridgeError(std::string("set_weights failed: ") + e.what());
    }
}

bool OnnxTrainer::can_export() const { return !_impl->config.artifacts.eval_model.empty(); }

void OnnxTrainer::export_inference_model(const std::string &path, const std::vector<std::string> &output_names)
{
    if (!can_export()) throw OnnxBridgeError("exporting an inference model needs onnx_training_artifacts.eval_model");
    try
    {
        _impl->session->ExportModelForInferencing(path, output_names);
    }
    catch (const Ort::Exception &e)
    {
        throw OnnxBridgeError(std::string("exporting the inference model failed: ") + e.what());
    }
}

#else // !NERL_ONNX_TRAINING

struct OnnxTrainer::Impl
{
};

OnnxTrainer::OnnxTrainer(const OnnxTrainConfig &)
{
    throw OnnxBridgeError("this Nerlnet build was compiled against an ONNX Runtime without the Training API "
                          "(install a training build: ./NerlnetInstall.sh --onnx --onnx-training)");
}

OnnxTrainer::~OnnxTrainer() = default;

namespace
{
[[noreturn]] void no_training()
{
    throw OnnxBridgeError("ONNX Runtime training is not available in this build");
}
const OnnxValueInfo &no_info()
{
    no_training();
}
} // namespace

const OnnxValueInfo &OnnxTrainer::features_input() const { return no_info(); }
const OnnxValueInfo &OnnxTrainer::labels_input() const { return no_info(); }
const std::string &OnnxTrainer::execution_provider() const { no_training(); }
float OnnxTrainer::train_step(const void *, const Shape &, const void *, const Shape &, bool &, std::vector<float> *, Shape *) { no_training(); }
void OnnxTrainer::set_learning_rate(double) { no_training(); }
double OnnxTrainer::learning_rate() const { no_training(); }
std::vector<float> OnnxTrainer::get_weights() { no_training(); }
void OnnxTrainer::set_weights(const float *, size_t) { no_training(); }
size_t OnnxTrainer::weights_count() { no_training(); }
size_t OnnxTrainer::param_count() { no_training(); }
void OnnxTrainer::export_inference_model(const std::string &, const std::vector<std::string> &) { no_training(); }
bool OnnxTrainer::can_export() const { return false; }

#endif

} // namespace nerlnet::onnxbridge
