/*****************************************************
 * Authors: David Leon
 *
 * OnnxTrainConfig - implementation (see OnnxTrainConfig.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxTrainConfig.h"

#include <algorithm>
#include <cctype>
#include <cmath>
#include <initializer_list>

namespace nerlnet::onnxbridge
{
namespace
{

std::string trim(const std::string &s)
{
    size_t b = 0, e = s.size();
    while (b < e && std::isspace(static_cast<unsigned char>(s[b]))) b++;
    while (e > b && std::isspace(static_cast<unsigned char>(s[e - 1]))) e--;
    return s.substr(b, e - b);
}

std::string lower_trim(const std::string &s)
{
    std::string r = trim(s);
    std::transform(r.begin(), r.end(), r.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return r;
}

/// Reads train params with key aliases; blank and "none"/"undefined" values count as missing.
class ParamReader
{
public:
    explicit ParamReader(const TrainParamsMap &params) : _params(params) {}

    std::optional<std::string> text(std::initializer_list<const char *> keys)
    {
        for (const char *key : keys)
        {
            auto it = _params.find(key);
            if (it == _params.end()) continue;
            const std::string v = lower_trim(it->second);
            if (v.empty() || v == "none" || v == "undefined" || v == "null") continue;
            _key = key;
            return trim(it->second);
        }
        return std::nullopt;
    }

    const std::string &key() const { return _key; }

    double real(std::initializer_list<const char *> keys, double fallback)
    {
        auto v = text(keys);
        return v ? to_real(_key, *v) : fallback;
    }

    int64_t integer(std::initializer_list<const char *> keys, int64_t fallback)
    {
        auto v = text(keys);
        return v ? to_integer(_key, *v) : fallback;
    }

    bool flag(std::initializer_list<const char *> keys, bool fallback)
    {
        auto v = text(keys);
        if (!v) return fallback;
        const std::string t = lower_trim(*v);
        if (t == "1" || t == "true" || t == "yes" || t == "on") return true;
        if (t == "0" || t == "false" || t == "no" || t == "off") return false;
        throw OnnxBridgeError("train param '" + _key + "' must be true/false, got '" + *v + "'");
    }

    static double to_real(const std::string &key, const std::string &value)
    {
        const std::string t = lower_trim(value);
        const size_t slash = t.find('/');
        if (slash != std::string::npos) // fractions such as "1/255" (input_scale)
        {
            const double num = to_real(key, t.substr(0, slash)), den = to_real(key, t.substr(slash + 1));
            if (den == 0.0) throw OnnxBridgeError("train param '" + key + "': division by zero in '" + value + "'");
            return num / den;
        }
        size_t used = 0;
        double v = 0;
        try
        {
            v = std::stod(t, &used);
        }
        catch (const std::exception &)
        {
            used = 0;
        }
        if (used == 0 || used != t.size() || !std::isfinite(v))
        {
            throw OnnxBridgeError("train param '" + key + "' must be a number, got '" + value + "'");
        }
        return v;
    }

    static int64_t to_integer(const std::string &key, const std::string &value)
    {
        const double v = to_real(key, value);
        if (std::floor(v) != v) throw OnnxBridgeError("train param '" + key + "' must be an integer, got '" + value + "'");
        return static_cast<int64_t>(v);
    }

private:
    const TrainParamsMap &_params;
    std::string _key; // key of the last successful lookup
};

ExecutionProviderKind parse_execution_provider(const std::string &value)
{
    const std::string v = lower_trim(value);
    if (v == "auto") return ExecutionProviderKind::Auto;
    if (v == "cpu") return ExecutionProviderKind::Cpu;
    if (v == "coreml" || v == "ane" || v == "mps") return ExecutionProviderKind::CoreML;
    if (v == "cuda" || v == "gpu") return ExecutionProviderKind::Cuda;
    if (v == "tensorrt" || v == "trt") return ExecutionProviderKind::TensorRT;
    throw OnnxBridgeError("train param 'execution_provider' must be auto|cpu|coreml|cuda|tensorrt, got '" + value + "'");
}

GraphOptimization parse_graph_optimization(const std::string &value)
{
    const std::string v = lower_trim(value);
    if (v == "all" || v == "99") return GraphOptimization::All;
    if (v == "extended" || v == "2") return GraphOptimization::Extended;
    if (v == "basic" || v == "1") return GraphOptimization::Basic;
    if (v == "disabled" || v == "disable" || v == "none" || v == "0") return GraphOptimization::Disabled;
    throw OnnxBridgeError("train param 'graph_optimization' must be all|extended|basic|disabled, got '" + value + "'");
}

ModelDtypePolicy parse_model_dtype(const std::string &value)
{
    const std::string v = lower_trim(value);
    if (v == "auto") return ModelDtypePolicy::Auto;
    if (v == "float32" || v == "float" || v == "fp32") return ModelDtypePolicy::Float32;
    if (v == "float16" || v == "half" || v == "fp16") return ModelDtypePolicy::Float16;
    if (v == "match_input" || v == "match") return ModelDtypePolicy::MatchInput;
    throw OnnxBridgeError("train param 'model_dtype' must be auto|float32|float16|match_input, got '" + value + "'");
}

LabelsDtype parse_labels_dtype(const std::string &value)
{
    const std::string v = lower_trim(value);
    if (v == "auto") return LabelsDtype::Auto;
    if (v == "float32" || v == "float" || v == "fp32") return LabelsDtype::Float32;
    if (v == "int64" || v == "long") return LabelsDtype::Int64;
    if (v == "int32" || v == "int") return LabelsDtype::Int32;
    throw OnnxBridgeError("train param 'labels_dtype' must be auto|float32|int64|int32, got '" + value + "'");
}

NerlTensorType parse_output_type(const std::string &value)
{
    NerlTensorType t;
    if (!nerltensor::tensor_type_from_string(lower_trim(value), t) || !nerltensor::tensor_type_is_float(t))
    {
        throw OnnxBridgeError("train param 'output_type' must be float|double|float16|bfloat16, got '" + value + "'");
    }
    return t;
}

int checked_threads(ParamReader &reader, std::initializer_list<const char *> keys)
{
    const int64_t v = reader.integer(keys, 0);
    if (v < 0 || v > 1024) throw OnnxBridgeError("train param '" + reader.key() + "' must be in [0, 1024]");
    return static_cast<int>(v);
}

} // namespace

Shape parse_shape_value(const std::string &key, const std::string &text)
{
    Shape dims;
    std::string token;
    auto flush = [&]() {
        if (!token.empty())
        {
            dims.push_back(ParamReader::to_integer(key, token));
            token.clear();
        }
    };
    for (char ch : text)
    {
        if (std::isdigit(static_cast<unsigned char>(ch)) || ch == '-' || ch == '.')
            token.push_back(ch);
        else
            flush();
    }
    flush();
    for (int64_t d : dims)
    {
        if (d <= 0) throw OnnxBridgeError("train param '" + key + "' must hold positive sizes, got '" + text + "'");
    }
    return dims;
}

OnnxTrainConfig parse_train_config(const TrainParamsMap &params)
{
    ParamReader r(params);
    OnnxTrainConfig c;

    if (auto v = r.text({param::MODEL_PATH, "onnx_path"})) c.model_path = *v;
    if (auto v = r.text({param::MODEL_FP16_PATH, "onnx_fp16_path"})) c.model_fp16_path = *v;
    if (auto v = r.text({param::TRAINING_MODEL, "onnx_training_model"})) c.artifacts.training_model = *v;
    if (auto v = r.text({param::EVAL_MODEL, "onnx_eval_model"})) c.artifacts.eval_model = *v;
    if (auto v = r.text({param::OPTIMIZER_MODEL, "onnx_optimizer_model"})) c.artifacts.optimizer_model = *v;
    if (auto v = r.text({param::CHECKPOINT, "onnx_checkpoint"})) c.artifacts.checkpoint = *v;
    if (c.artifacts.any() && !c.artifacts.complete())
    {
        throw OnnxBridgeError("onnx_training_artifacts needs training_model, optimizer_model and checkpoint (eval_model is optional)");
    }
    if (c.model_path.empty() && !c.artifacts.complete())
    {
        throw OnnxBridgeError("onnx worker needs a model: set onnx_path (train param 'model_path') or onnx_training_artifacts");
    }

    if (auto v = r.text({param::EXECUTION_PROVIDER, "device"})) c.execution_provider = parse_execution_provider(*v);
    const int64_t device_id = r.integer({param::DEVICE_ID}, 0);
    if (device_id < 0 || device_id > 64) throw OnnxBridgeError("train param 'device_id' must be in [0, 64]");
    c.device_id = static_cast<int>(device_id);
    c.intra_op_threads = checked_threads(r, {param::INTRA_OP_THREADS, "num_threads"});
    c.inter_op_threads = checked_threads(r, {param::INTER_OP_THREADS});
    if (auto v = r.text({param::GRAPH_OPTIMIZATION})) c.graph_optimization = parse_graph_optimization(*v);

    if (auto v = r.text({param::INPUT_NAME})) c.input_name = *v;
    if (auto v = r.text({param::OUTPUT_NAME})) c.output_name = *v;
    if (auto v = r.text({param::INPUT_SHAPE})) c.input_shape = parse_shape_value(param::INPUT_SHAPE, *v);
    if (auto v = r.text({param::LABELS_SHAPE})) c.labels_shape = parse_shape_value(param::LABELS_SHAPE, *v);
    if (auto v = r.text({param::LABELS_OFFSET})) c.labels_offset = lower_trim(*v);
    if (auto v = r.text({param::LABELS_DTYPE})) c.labels_dtype = parse_labels_dtype(*v);
    if (auto v = r.text({param::MODEL_DTYPE})) c.model_dtype = parse_model_dtype(*v);
    c.input_scale = r.real({param::INPUT_SCALE}, 1.0);
    if (c.input_scale <= 0.0) throw OnnxBridgeError("train param 'input_scale' must be > 0");
    if (auto v = r.text({param::OUTPUT_TYPE})) c.output_type = parse_output_type(*v);

    if (auto v = r.text({param::LEARNING_RATE, "learning_rate"}))
    {
        c.learning_rate = ParamReader::to_real(r.key(), *v);
        c.learning_rate_set = true;
        if (c.learning_rate <= 0.0) throw OnnxBridgeError("train param 'lr' must be > 0");
    }
    c.epochs = r.integer({param::EPOCHS}, 1);
    if (c.epochs < 1) throw OnnxBridgeError("train param 'epochs' must be >= 1");
    c.batch_size = r.integer({param::BATCH_SIZE}, 0);
    if (c.batch_size < 0) throw OnnxBridgeError("train param 'batch_size' must be >= 0");
    c.fl_trainable_only = r.flag({param::FL_TRAINABLE_ONLY}, true);
    return c;
}

std::string execution_provider_name(ExecutionProviderKind kind)
{
    switch (kind)
    {
        case ExecutionProviderKind::Auto: return "auto";
        case ExecutionProviderKind::Cpu: return "cpu";
        case ExecutionProviderKind::CoreML: return "coreml";
        case ExecutionProviderKind::Cuda: return "cuda";
        case ExecutionProviderKind::TensorRT: return "tensorrt";
    }
    return "auto";
}

std::string graph_optimization_name(GraphOptimization level)
{
    switch (level)
    {
        case GraphOptimization::Disabled: return "disabled";
        case GraphOptimization::Basic: return "basic";
        case GraphOptimization::Extended: return "extended";
        case GraphOptimization::All: return "all";
    }
    return "all";
}

std::string model_dtype_policy_name(ModelDtypePolicy policy)
{
    switch (policy)
    {
        case ModelDtypePolicy::Auto: return "auto";
        case ModelDtypePolicy::Float32: return "float32";
        case ModelDtypePolicy::Float16: return "float16";
        case ModelDtypePolicy::MatchInput: return "match_input";
    }
    return "auto";
}

std::string labels_dtype_name(LabelsDtype dtype)
{
    switch (dtype)
    {
        case LabelsDtype::Auto: return "auto";
        case LabelsDtype::Float32: return "float32";
        case LabelsDtype::Int64: return "int64";
        case LabelsDtype::Int32: return "int32";
    }
    return "auto";
}

} // namespace nerlnet::onnxbridge
