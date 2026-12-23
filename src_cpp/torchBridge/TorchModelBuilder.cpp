/*****************************************************
 * Authors: David Leon
 *
 * TorchModelBuilder - implementation (see TorchModelBuilder.h)
 *
 * The DSL is table driven: kLayerTable maps a layer name to the keys it
 * accepts and a factory that builds the module from validated arguments
 * (LayerArgs). Adding a layer = adding one table row (+ Readme.md entry).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchModelBuilder.h"

#include <algorithm>
#include <cctype>
#include <functional>
#include <limits>
#include <set>
#include <sstream>
#include <unordered_map>

#include "TorchLayers.h"

namespace nerlnet::torchbridge
{
namespace
{

std::string join(const std::vector<std::string> &items, const char *sep = ", ")
{
    std::string out;
    for (size_t i = 0; i < items.size(); i++)
    {
        if (i) out += sep;
        out += items[i];
    }
    return out;
}

std::string lower(std::string s)
{
    for (char &c : s) c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
    return s;
}

/**
 * Typed, validated access to the arguments of one layer.
 * Construction rejects keys the layer does not accept; getters throw
 * ModelSpecError with the layer position on missing / malformed values.
 */
class LayerArgs
{
public:
    LayerArgs(const LayerSpec &layer, const std::vector<std::string> &allowed) : _layer(layer)
    {
        for (const auto &arg : layer.args)
        {
            if (std::find(allowed.begin(), allowed.end(), arg.first) == allowed.end())
            {
                fail("unknown key '" + arg.first + "'" +
                     (allowed.empty() ? std::string(" (this layer takes no keys)") : " (allowed: " + join(allowed) + ")"));
            }
        }
    }

    bool has(const std::string &key) const { return _layer.args.count(key) > 0; }

    int64_t integer(const std::string &key) const { return parse_integer(key, required(key)); }
    int64_t integer(const std::string &key, int64_t fallback) const
    {
        return has(key) ? parse_integer(key, _layer.args.at(key)) : fallback;
    }

    /// Strictly positive integer (sizes, kernels, heads ...).
    int64_t positive(const std::string &key) const { return check_positive(key, integer(key)); }
    int64_t positive(const std::string &key, int64_t fallback) const { return check_positive(key, integer(key, fallback)); }

    int64_t non_negative(const std::string &key, int64_t fallback) const
    {
        const int64_t v = integer(key, fallback);
        if (v < 0) fail("key '" + key + "' must be >= 0, got " + std::to_string(v));
        return v;
    }

    double real(const std::string &key, double fallback) const
    {
        if (!has(key)) return fallback;
        const std::string &text = _layer.args.at(key);
        size_t used = 0;
        double v = 0;
        try
        {
            v = std::stod(text, &used);
        }
        catch (const std::exception &)
        {
            used = 0;
        }
        if (used != text.size() || !std::isfinite(v)) fail("key '" + key + "' must be a number, got '" + text + "'");
        return v;
    }

    /// Probability in [0, 1) (dropout rates).
    double probability(const std::string &key, double fallback) const
    {
        const double p = real(key, fallback);
        if (p < 0.0 || p >= 1.0) fail("key '" + key + "' must be in [0, 1), got " + std::to_string(p));
        return p;
    }

    bool flag(const std::string &key, bool fallback) const
    {
        if (!has(key)) return fallback;
        const std::string v = lower(_layer.args.at(key));
        if (v == "1" || v == "true" || v == "yes" || v == "on") return true;
        if (v == "0" || v == "false" || v == "no" || v == "off") return false;
        fail("key '" + key + "' must be 0/1 (or true/false), got '" + _layer.args.at(key) + "'");
    }

    std::string choice(const std::string &key, const std::string &fallback, const std::vector<std::string> &choices) const
    {
        const std::string v = has(key) ? lower(_layer.args.at(key)) : fallback;
        if (std::find(choices.begin(), choices.end(), v) == choices.end())
        {
            fail("key '" + key + "' must be one of " + join(choices, "|") + ", got '" + v + "'");
        }
        return v;
    }

    std::vector<int64_t> shape(const std::string &key) const
    {
        return parse_int_list(required(key), _layer.where() + ": key '" + key + "'");
    }

    std::vector<int64_t> positive_shape(const std::string &key) const
    {
        std::vector<int64_t> dims = shape(key);
        for (int64_t d : dims)
        {
            if (d <= 0) fail("key '" + key + "' must contain positive sizes, got '" + _layer.args.at(key) + "'");
        }
        return dims;
    }

    [[noreturn]] void fail(const std::string &message) const
    {
        throw ModelSpecError("model_spec: " + _layer.where() + ": " + message);
    }

private:
    const std::string &required(const std::string &key) const
    {
        auto it = _layer.args.find(key);
        if (it == _layer.args.end()) fail("missing required key '" + key + "'");
        return it->second;
    }

    int64_t parse_integer(const std::string &key, const std::string &text) const
    {
        size_t used = 0;
        long long v = 0;
        try
        {
            v = std::stoll(text, &used);
        }
        catch (const std::exception &)
        {
            used = 0;
        }
        if (used != text.size()) fail("key '" + key + "' must be an integer, got '" + text + "'");
        return static_cast<int64_t>(v);
    }

    int64_t check_positive(const std::string &key, int64_t v) const
    {
        if (v <= 0) fail("key '" + key + "' must be > 0, got " + std::to_string(v));
        return v;
    }

    const LayerSpec &_layer;
};

using AnyModule = torch::nn::AnyModule;
using Factory = std::function<AnyModule(const LayerArgs &)>;

struct LayerDef
{
    std::vector<std::string> keys;
    Factory make;
};

/// Wraps a stateless tensor function as a module.
AnyModule functional(std::function<TorchTensor(TorchTensor)> fn)
{
    return AnyModule(torch::nn::Functional(std::move(fn)));
}

// ---- convolution / pooling helpers (1d / 2d / 3d share their keys) ----

const std::vector<std::string> kConvKeys = {"in", "out", "k", "stride", "padding", "dilation", "groups", "bias"};
const std::vector<std::string> kConvTransposeKeys = {"in", "out", "k", "stride", "padding", "output_padding", "groups", "bias", "dilation"};
const std::vector<std::string> kPoolKeys = {"k", "stride", "padding"};
const std::vector<std::string> kRecurrentKeys = {"in", "hidden", "layers", "bidirectional", "dropout", "out"};

/**
 * Spatial argument of a D-dimensional layer (kernel, stride, padding ...): one value
 * broadcast to every dim ("3") or one value per dim ("3x5"), as NerlDesigner emits.
 * min_value: 1 for sizes, 0 for paddings.
 */
template <size_t D>
torch::ExpandingArray<D> spatial(const LayerArgs &a, const std::string &key, const torch::ExpandingArray<D> &fallback, int64_t min_value)
{
    if (!a.has(key)) return fallback;
    const std::vector<int64_t> values = a.shape(key);
    if (values.size() != 1 && values.size() != D)
    {
        a.fail("key '" + key + "' must hold 1 or " + std::to_string(D) + " values, got " + std::to_string(values.size()));
    }
    for (int64_t v : values)
    {
        if (v < min_value) a.fail("key '" + key + "' must be >= " + std::to_string(min_value) + ", got " + std::to_string(v));
    }
    if (values.size() == 1) return torch::ExpandingArray<D>(values[0]);
    return torch::ExpandingArray<D>(c10::IntArrayRef(values));
}

template <size_t D>
torch::ExpandingArray<D> required_spatial(const LayerArgs &a, const std::string &key)
{
    a.shape(key); // throws "missing required key" when absent
    return spatial<D>(a, key, torch::ExpandingArray<D>(1), 1);
}

template <size_t D, typename Module, typename Options>
AnyModule make_conv(const LayerArgs &a)
{
    const int64_t in = a.positive("in"), out = a.positive("out"), groups = a.positive("groups", 1);
    if (in % groups != 0 || out % groups != 0) a.fail("in and out must be divisible by groups");
    Options options(in, out, required_spatial<D>(a, "k"));
    options.stride(spatial<D>(a, "stride", 1, 1)).padding(spatial<D>(a, "padding", 0, 0)).dilation(spatial<D>(a, "dilation", 1, 1));
    options.groups(groups).bias(a.flag("bias", true));
    return AnyModule(Module(options));
}

template <size_t D, typename Module, typename Options>
AnyModule make_conv_transpose(const LayerArgs &a)
{
    Options options(a.positive("in"), a.positive("out"), required_spatial<D>(a, "k"));
    options.stride(spatial<D>(a, "stride", 1, 1)).padding(spatial<D>(a, "padding", 0, 0));
    options.output_padding(spatial<D>(a, "output_padding", 0, 0)).groups(a.positive("groups", 1));
    options.bias(a.flag("bias", true)).dilation(spatial<D>(a, "dilation", 1, 1));
    // forward(input, output_size = {}) cannot be type-erased by AnyModule: wrap it.
    return AnyModule(std::make_shared<SingleInputImpl<Module>>(Module(options)));
}

template <size_t D, typename Module, typename Options>
AnyModule make_pool(const LayerArgs &a)
{
    const torch::ExpandingArray<D> k = required_spatial<D>(a, "k");
    Options options(k);
    options.stride(spatial<D>(a, "stride", k, 1)).padding(spatial<D>(a, "padding", 0, 0));
    return AnyModule(Module(options));
}

template <size_t D, typename Module, typename Options>
AnyModule make_adaptive_pool(const LayerArgs &a)
{
    const torch::ExpandingArray<D> out = required_spatial<D>(a, "out");
    const std::vector<int64_t> sizes(out->begin(), out->end()); // 2d options take ExpandingArrayWithOptionalElem
    return AnyModule(Module(Options(sizes)));
}

AnyModule make_recurrent(const LayerArgs &a, RecurrentKind kind)
{
    RecurrentOptions o;
    o.kind = kind;
    o.input_size = a.positive("in");
    o.hidden_size = a.positive("hidden");
    o.num_layers = a.positive("layers", 1);
    o.bidirectional = a.flag("bidirectional", false);
    o.dropout = a.probability("dropout", 0.0);
    o.return_sequence = a.choice("out", "seq", {"seq", "last"}) == "seq";
    if (kind == RecurrentKind::RNN)
    {
        o.tanh_nonlinearity = a.choice("nonlinearity", "tanh", {"tanh", "relu"}) == "tanh";
    }
    return AnyModule(RecurrentLayer(o));
}

/// method key of scaling / unscaling (image_minmax only exists for scaling).
ScalingMethod scaling_method(const LayerArgs &a, const std::string &fallback, bool scaling)
{
    const std::vector<std::string> choices = scaling ? std::vector<std::string>{"none", "minmax", "meanstd", "std", "log", "image_minmax"}
                                                     : std::vector<std::string>{"none", "minmax", "meanstd", "std", "log"};
    static const std::unordered_map<std::string, ScalingMethod> methods = {
        {"none", ScalingMethod::None}, {"minmax", ScalingMethod::MinMax}, {"meanstd", ScalingMethod::MeanStd},
        {"std", ScalingMethod::Std},   {"log", ScalingMethod::Log},       {"image_minmax", ScalingMethod::ImageMinMax}};
    return methods.at(a.choice("method", fallback, choices));
}

/// The DSL: layer name -> accepted keys + factory.
const std::unordered_map<std::string, LayerDef> &layer_table()
{
    namespace nn = torch::nn;
    static const std::unordered_map<std::string, LayerDef> table = {
        // ---------------- dense ----------------
        {"linear", {{"in", "out", "bias"}, [](const LayerArgs &a) {
             return AnyModule(nn::Linear(nn::LinearOptions(a.positive("in"), a.positive("out")).bias(a.flag("bias", true))));
         }}},
        {"bilinear", {{"in1", "in2", "out"}, [](const LayerArgs &a) {
             return AnyModule(SplitBilinear(a.positive("in1"), a.positive("in2"), a.positive("out")));
         }}},
        // ---------------- convolution ----------------
        {"conv1d", {kConvKeys, make_conv<1, nn::Conv1d, nn::Conv1dOptions>}},
        {"conv2d", {kConvKeys, make_conv<2, nn::Conv2d, nn::Conv2dOptions>}},
        {"conv3d", {kConvKeys, make_conv<3, nn::Conv3d, nn::Conv3dOptions>}},
        {"conv_transpose1d", {kConvTransposeKeys, make_conv_transpose<1, nn::ConvTranspose1d, nn::ConvTranspose1dOptions>}},
        {"conv_transpose2d", {kConvTransposeKeys, make_conv_transpose<2, nn::ConvTranspose2d, nn::ConvTranspose2dOptions>}},
        // ---------------- pooling ----------------
        {"maxpool1d", {kPoolKeys, make_pool<1, nn::MaxPool1d, nn::MaxPool1dOptions>}},
        {"maxpool2d", {kPoolKeys, make_pool<2, nn::MaxPool2d, nn::MaxPool2dOptions>}},
        {"maxpool3d", {kPoolKeys, make_pool<3, nn::MaxPool3d, nn::MaxPool3dOptions>}},
        {"avgpool1d", {kPoolKeys, make_pool<1, nn::AvgPool1d, nn::AvgPool1dOptions>}},
        {"avgpool2d", {kPoolKeys, make_pool<2, nn::AvgPool2d, nn::AvgPool2dOptions>}},
        {"avgpool3d", {kPoolKeys, make_pool<3, nn::AvgPool3d, nn::AvgPool3dOptions>}},
        {"adaptive_avgpool1d", {{"out"}, make_adaptive_pool<1, nn::AdaptiveAvgPool1d, nn::AdaptiveAvgPool1dOptions>}},
        {"adaptive_avgpool2d", {{"out"}, make_adaptive_pool<2, nn::AdaptiveAvgPool2d, nn::AdaptiveAvgPool2dOptions>}},
        {"adaptive_maxpool1d", {{"out"}, make_adaptive_pool<1, nn::AdaptiveMaxPool1d, nn::AdaptiveMaxPool1dOptions>}},
        {"adaptive_maxpool2d", {{"out"}, make_adaptive_pool<2, nn::AdaptiveMaxPool2d, nn::AdaptiveMaxPool2dOptions>}},
        // ---------------- normalization ----------------
        {"batchnorm1d", {{"features", "eps", "momentum"}, [](const LayerArgs &a) {
             return AnyModule(nn::BatchNorm1d(nn::BatchNorm1dOptions(a.positive("features")).eps(a.real("eps", 1e-5)).momentum(a.real("momentum", 0.1))));
         }}},
        {"batchnorm2d", {{"features", "eps", "momentum"}, [](const LayerArgs &a) {
             return AnyModule(nn::BatchNorm2d(nn::BatchNorm2dOptions(a.positive("features")).eps(a.real("eps", 1e-5)).momentum(a.real("momentum", 0.1))));
         }}},
        {"batchnorm3d", {{"features", "eps", "momentum"}, [](const LayerArgs &a) {
             return AnyModule(nn::BatchNorm3d(nn::BatchNorm3dOptions(a.positive("features")).eps(a.real("eps", 1e-5)).momentum(a.real("momentum", 0.1))));
         }}},
        {"layernorm", {{"shape", "eps"}, [](const LayerArgs &a) {
             return AnyModule(nn::LayerNorm(nn::LayerNormOptions(a.positive_shape("shape")).eps(a.real("eps", 1e-5))));
         }}},
        {"groupnorm", {{"groups", "channels", "eps"}, [](const LayerArgs &a) {
             const int64_t groups = a.positive("groups"), channels = a.positive("channels");
             if (channels % groups != 0) a.fail("channels must be divisible by groups");
             return AnyModule(nn::GroupNorm(nn::GroupNormOptions(groups, channels).eps(a.real("eps", 1e-5))));
         }}},
        {"instancenorm1d", {{"features", "eps", "affine"}, [](const LayerArgs &a) {
             return AnyModule(nn::InstanceNorm1d(nn::InstanceNorm1dOptions(a.positive("features")).eps(a.real("eps", 1e-5)).affine(a.flag("affine", false))));
         }}},
        {"instancenorm2d", {{"features", "eps", "affine"}, [](const LayerArgs &a) {
             return AnyModule(nn::InstanceNorm2d(nn::InstanceNorm2dOptions(a.positive("features")).eps(a.real("eps", 1e-5)).affine(a.flag("affine", false))));
         }}},
        // ---------------- regularization ----------------
        {"dropout", {{"p"}, [](const LayerArgs &a) { return AnyModule(nn::Dropout(a.probability("p", 0.5))); }}},
        {"dropout2d", {{"p"}, [](const LayerArgs &a) { return AnyModule(nn::Dropout2d(a.probability("p", 0.5))); }}},
        {"alpha_dropout", {{"p"}, [](const LayerArgs &a) { return AnyModule(nn::AlphaDropout(a.probability("p", 0.5))); }}},
        // ---------------- shape ----------------
        {"flatten", {{"start", "end"}, [](const LayerArgs &a) {
             return AnyModule(nn::Flatten(nn::FlattenOptions().start_dim(a.integer("start", 1)).end_dim(a.integer("end", -1))));
         }}},
        {"unflatten", {{"dim", "shape"}, [](const LayerArgs &a) {
             return AnyModule(nn::Unflatten(nn::UnflattenOptions(a.integer("dim"), a.shape("shape"))));
         }}},
        {"reshape", {{"shape"}, [](const LayerArgs &a) {
             const auto shape = a.shape("shape");
             if (std::count(shape.begin(), shape.end(), int64_t(-1)) > 1) a.fail("only one -1 is allowed in 'shape'");
             return AnyModule(Reshape(shape));
         }}},
        {"permute", {{"dims"}, [](const LayerArgs &a) {
             auto dims = a.shape("dims");
             std::vector<int64_t> sorted = dims;
             std::sort(sorted.begin(), sorted.end());
             for (size_t i = 0; i < sorted.size(); i++)
             {
                 if (sorted[i] != static_cast<int64_t>(i)) a.fail("'dims' must be a permutation of 0..rank-1 (batch dim included), e.g. 0x2x1");
             }
             return AnyModule(Permute(dims));
         }}},
        // ---------------- embedding ----------------
        {"embedding", {{"num", "dim", "padding_idx"}, [](const LayerArgs &a) {
             const int64_t num = a.positive("num"), padding_idx = a.integer("padding_idx", -1);
             if (padding_idx >= num) a.fail("padding_idx must be < num");
             return AnyModule(TokenEmbedding(num, a.positive("dim"), padding_idx));
         }}},
        // ---------------- recurrent ----------------
        {"lstm", {kRecurrentKeys, [](const LayerArgs &a) { return make_recurrent(a, RecurrentKind::LSTM); }}},
        {"gru", {kRecurrentKeys, [](const LayerArgs &a) { return make_recurrent(a, RecurrentKind::GRU); }}},
        {"rnn", {{"in", "hidden", "layers", "bidirectional", "dropout", "out", "nonlinearity"},
                 [](const LayerArgs &a) { return make_recurrent(a, RecurrentKind::RNN); }}},
        // ---------------- attention / transformer ----------------
        {"multihead_attention", {{"dim", "heads", "dropout"}, [](const LayerArgs &a) {
             const int64_t dim = a.positive("dim"), heads = a.positive("heads");
             if (dim % heads != 0) a.fail("dim must be divisible by heads");
             return AnyModule(SelfAttention(dim, heads, a.probability("dropout", 0.0)));
         }}},
        {"positional_encoding", {{"dim", "max_len", "dropout"}, [](const LayerArgs &a) {
             return AnyModule(PositionalEncoding(a.positive("dim"), a.positive("max_len", 5000), a.probability("dropout", 0.0)));
         }}},
        {"transformer_encoder", {{"d_model", "nhead", "ff", "layers", "dropout", "activation", "norm_first"}, [](const LayerArgs &a) {
             TransformerBlockOptions o;
             o.d_model = a.positive("d_model");
             o.nhead = a.positive("nhead");
             if (o.d_model % o.nhead != 0) a.fail("d_model must be divisible by nhead");
             o.dim_feedforward = a.positive("ff", 2048);
             o.dropout = a.probability("dropout", 0.1);
             o.gelu = a.choice("activation", "relu", {"relu", "gelu"}) == "gelu";
             o.norm_first = a.flag("norm_first", false);
             return AnyModule(TransformerEncoderStack(o, a.positive("layers", 1)));
         }}},
        {"seq_pool", {{"mode", "dim"}, [](const LayerArgs &a) {
             static const std::unordered_map<std::string, SeqPoolMode> modes = {
                 {"mean", SeqPoolMode::Mean}, {"max", SeqPoolMode::Max}, {"last", SeqPoolMode::Last},
                 {"first", SeqPoolMode::First}, {"sum", SeqPoolMode::Sum}};
             return AnyModule(SeqPool(modes.at(a.choice("mode", "mean", {"mean", "max", "last", "first", "sum"})), a.integer("dim", 1)));
         }}},
        // ---------------- legacy (OpenNN style) layers ----------------
        {"scaling", {{"method", "min", "max"}, [](const LayerArgs &a) {
             const double lo = a.real("min", -1.0), hi = a.real("max", 1.0);
             if (lo >= hi) a.fail("min must be < max");
             return AnyModule(Scaling(scaling_method(a, "minmax", true), lo, hi));
         }}},
        {"unscaling", {{"method", "min", "max", "mean", "std", "min_range", "max_range"}, [](const LayerArgs &a) {
             UnscalingStats stats;
             auto optional = [&](const char *key) { return a.has(key) ? std::optional<double>(a.real(key, 0.0)) : std::nullopt; };
             stats.min = optional("min");
             stats.max = optional("max");
             stats.mean = optional("mean");
             stats.std = optional("std");
             stats.min_range = a.real("min_range", -1.0);
             stats.max_range = a.real("max_range", 1.0);
             if (stats.min_range >= stats.max_range) a.fail("min_range must be < max_range");
             return AnyModule(Unscaling(scaling_method(a, "minmax", false), stats));
         }}},
        {"bounding", {{"min", "max"}, [](const LayerArgs &a) {
             const std::optional<double> lo = a.has("min") ? std::optional<double>(a.real("min", 0.0)) : std::nullopt;
             const std::optional<double> hi = a.has("max") ? std::optional<double>(a.real("max", 0.0)) : std::nullopt;
             if (lo && hi && *lo > *hi) a.fail("min must be <= max");
             return AnyModule(Bounding(lo, hi));
         }}},
        // ---------------- activations ----------------
        {"relu", {{}, [](const LayerArgs &) { return AnyModule(nn::ReLU()); }}},
        {"relu6", {{}, [](const LayerArgs &) { return AnyModule(nn::ReLU6()); }}},
        {"leaky_relu", {{"slope"}, [](const LayerArgs &a) {
             return AnyModule(nn::LeakyReLU(nn::LeakyReLUOptions().negative_slope(a.real("slope", 0.01))));
         }}},
        {"prelu", {{"params"}, [](const LayerArgs &a) {
             return AnyModule(nn::PReLU(nn::PReLUOptions().num_parameters(a.positive("params", 1))));
         }}},
        {"elu", {{"alpha"}, [](const LayerArgs &a) { return AnyModule(nn::ELU(nn::ELUOptions().alpha(a.real("alpha", 1.0)))); }}},
        {"selu", {{}, [](const LayerArgs &) { return AnyModule(nn::SELU()); }}},
        {"celu", {{"alpha"}, [](const LayerArgs &a) { return AnyModule(nn::CELU(nn::CELUOptions().alpha(a.real("alpha", 1.0)))); }}},
        {"gelu", {{"approx"}, [](const LayerArgs &a) {
             return AnyModule(nn::GELU(nn::GELUOptions().approximate(a.choice("approx", "none", {"none", "tanh"}))));
         }}},
        {"silu", {{}, [](const LayerArgs &) { return AnyModule(nn::SiLU()); }}},
        {"mish", {{}, [](const LayerArgs &) { return AnyModule(nn::Mish()); }}},
        {"sigmoid", {{}, [](const LayerArgs &) { return AnyModule(nn::Sigmoid()); }}},
        {"tanh", {{}, [](const LayerArgs &) { return AnyModule(nn::Tanh()); }}},
        {"hardtanh", {{"min", "max"}, [](const LayerArgs &a) {
             const double lo = a.real("min", -1.0), hi = a.real("max", 1.0);
             if (lo >= hi) a.fail("min must be < max");
             return AnyModule(nn::Hardtanh(nn::HardtanhOptions().min_val(lo).max_val(hi)));
         }}},
        {"hardswish", {{}, [](const LayerArgs &) { return functional([](TorchTensor x) { return torch::hardswish(x); }); }}},
        {"hardsigmoid", {{}, [](const LayerArgs &) { return functional([](TorchTensor x) { return torch::hardsigmoid(x); }); }}},
        {"softplus", {{"beta"}, [](const LayerArgs &a) {
             return AnyModule(nn::Softplus(nn::SoftplusOptions().beta(a.real("beta", 1.0))));
         }}},
        {"softsign", {{}, [](const LayerArgs &) { return AnyModule(nn::Softsign()); }}},
        {"tanhshrink", {{}, [](const LayerArgs &) { return AnyModule(nn::Tanhshrink()); }}},
        {"softmax", {{"dim"}, [](const LayerArgs &a) { return AnyModule(nn::Softmax(nn::SoftmaxOptions(a.integer("dim", 1)))); }}},
        {"log_softmax", {{"dim"}, [](const LayerArgs &a) {
             return AnyModule(nn::LogSoftmax(nn::LogSoftmaxOptions(a.integer("dim", 1))));
         }}},
        {"identity", {{}, [](const LayerArgs &) { return AnyModule(nn::Identity()); }}},
    };
    return table;
}

/// Closest known layer name (for "did you mean" hints): smallest edit distance.
std::string closest_layer_name(const std::string &name)
{
    std::string best;
    size_t best_distance = std::numeric_limits<size_t>::max();
    for (const auto &entry : layer_table())
    {
        const std::string &candidate = entry.first;
        std::vector<size_t> prev(candidate.size() + 1), cur(candidate.size() + 1);
        for (size_t j = 0; j <= candidate.size(); j++) prev[j] = j;
        for (size_t i = 1; i <= name.size(); i++)
        {
            cur[0] = i;
            for (size_t j = 1; j <= candidate.size(); j++)
            {
                const size_t cost = name[i - 1] == candidate[j - 1] ? 0 : 1;
                cur[j] = std::min({prev[j] + 1, cur[j - 1] + 1, prev[j - 1] + cost});
            }
            std::swap(prev, cur);
        }
        if (prev[candidate.size()] < best_distance)
        {
            best_distance = prev[candidate.size()];
            best = candidate;
        }
    }
    return best_distance <= 3 ? best : std::string();
}

std::string shape_str(c10::IntArrayRef sizes)
{
    std::ostringstream oss;
    oss << sizes;
    return oss.str();
}

} // namespace

torch::nn::Sequential build_sequential(const std::vector<LayerSpec> &layers)
{
    torch::nn::Sequential sequential;
    for (const LayerSpec &layer : layers)
    {
        auto it = layer_table().find(layer.name);
        if (it == layer_table().end())
        {
            const std::string hint = closest_layer_name(layer.name);
            throw ModelSpecError("model_spec: " + layer.where() + ": unknown layer '" + layer.name + "'" +
                                 (hint.empty() ? std::string() : " (did you mean '" + hint + "'?)") +
                                 " - see src_cpp/torchBridge/Readme.md for the supported layers");
        }
        const LayerArgs args(layer, it->second.keys);
        AnyModule module;
        try
        {
            module = it->second.make(args);
        }
        catch (const ModelSpecError &)
        {
            throw;
        }
        catch (const c10::Error &e)
        {
            args.fail(e.what_without_backtrace());
        }
        catch (const std::exception &e)
        {
            args.fail(e.what());
        }
        sequential->push_back(std::to_string(layer.index), std::move(module));
    }
    return sequential;
}

SpecModel build_spec_model(const std::string &spec)
{
    SpecModel model;
    model.layers = parse_model_spec(spec);
    model.sequential = build_sequential(model.layers);
    return model;
}

std::vector<int64_t> dry_run(SpecModel &model, const std::vector<int64_t> &sample_shape, int64_t batch)
{
    std::vector<int64_t> shape = {batch};
    shape.insert(shape.end(), sample_shape.begin(), sample_shape.end());

    const bool was_training = model.sequential->is_training();
    model.sequential->eval();
    torch::NoGradGuard no_grad;

    // Same dtype / device as the parameters (a fresh model is float32 on the CPU).
    torch::TensorOptions options = torch::TensorOptions().dtype(torch::kFloat);
    const auto params = model.sequential->parameters();
    if (!params.empty())
    {
        options = options.dtype(params.front().scalar_type()).device(params.front().device());
    }

    TorchTensor x = torch::zeros(shape, options);
    size_t index = 0;
    for (auto &module : *model.sequential)
    {
        const std::string input_shape = shape_str(x.sizes());
        try
        {
            x = module.forward<TorchTensor>(x);
        }
        catch (const std::exception &e)
        {
            model.sequential->train(was_training);
            const auto *c10_error = dynamic_cast<const c10::Error *>(&e);
            const std::string reason = c10_error ? c10_error->what_without_backtrace() : e.what();
            throw ModelSpecError("model_spec: shape check failed at " + model.layers.at(index).where() + " with input shape " +
                                 input_shape + ": " + reason);
        }
        index++;
    }
    model.sequential->train(was_training);
    return x.sizes().vec();
}

const std::vector<LayerSignature> &supported_layers()
{
    static const std::vector<LayerSignature> signatures = [] {
        std::vector<LayerSignature> out;
        for (const auto &entry : layer_table())
        {
            out.push_back({entry.first, entry.second.keys});
        }
        std::sort(out.begin(), out.end(), [](const LayerSignature &a, const LayerSignature &b) { return a.name < b.name; });
        return out;
    }();
    return signatures;
}

} // namespace nerlnet::torchbridge
