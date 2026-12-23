/*****************************************************
 * Authors: David Leon
 *
 * TorchLayers - implementation (see TorchLayers.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchLayers.h"

#include <cmath>
#include <sstream>

namespace nerlnet::torchbridge
{

// ---------------------------------------------------------------------------
// Shape layers
// ---------------------------------------------------------------------------

TorchTensor ReshapeImpl::forward(const TorchTensor &x)
{
    std::vector<int64_t> shape;
    shape.reserve(_shape.size() + 1);
    shape.push_back(x.size(0));
    shape.insert(shape.end(), _shape.begin(), _shape.end());
    return x.reshape(shape);
}

TorchTensor PermuteImpl::forward(const TorchTensor &x)
{
    if (static_cast<int64_t>(_dims.size()) != x.dim())
    {
        std::ostringstream oss;
        oss << "permute: dims " << c10::IntArrayRef(_dims) << " do not match input rank " << x.dim()
            << " (input shape " << x.sizes() << ", dims include the batch dim)";
        throw TorchBridgeError(oss.str());
    }
    return x.permute(_dims);
}

// ---------------------------------------------------------------------------
// Embedding / bilinear
// ---------------------------------------------------------------------------

TokenEmbeddingImpl::TokenEmbeddingImpl(int64_t num, int64_t dim, int64_t padding_idx)
{
    auto options = torch::nn::EmbeddingOptions(num, dim);
    if (padding_idx >= 0)
    {
        options.padding_idx(padding_idx);
    }
    _embedding = register_module("embedding", torch::nn::Embedding(options));
}

TorchTensor TokenEmbeddingImpl::forward(const TorchTensor &x)
{
    const TorchTensor ids = x.is_floating_point() ? x.round().to(torch::kLong) : x.to(torch::kLong);
    return _embedding->forward(ids);
}

SplitBilinearImpl::SplitBilinearImpl(int64_t in1, int64_t in2, int64_t out) : _in1(in1), _in2(in2)
{
    _bilinear = register_module("bilinear", torch::nn::Bilinear(in1, in2, out));
}

TorchTensor SplitBilinearImpl::forward(const TorchTensor &x)
{
    const int64_t features = x.size(-1);
    if (features == _in1 + _in2)
    {
        return _bilinear->forward(x.narrow(-1, 0, _in1), x.narrow(-1, _in1, _in2));
    }
    if (_in1 == _in2 && features == _in1)
    {
        return _bilinear->forward(x, x);
    }
    std::ostringstream oss;
    oss << "bilinear: last input dim is " << features << ", expected in1+in2=" << (_in1 + _in2)
        << (_in1 == _in2 ? " or in1=" + std::to_string(_in1) : std::string());
    throw TorchBridgeError(oss.str());
}

// ---------------------------------------------------------------------------
// Recurrent layers
// ---------------------------------------------------------------------------

RecurrentLayerImpl::RecurrentLayerImpl(const RecurrentOptions &options) : _options(options)
{
    switch (options.kind)
    {
        case RecurrentKind::LSTM:
            _lstm = register_module("lstm", torch::nn::LSTM(torch::nn::LSTMOptions(options.input_size, options.hidden_size)
                                                                .num_layers(options.num_layers)
                                                                .bidirectional(options.bidirectional)
                                                                .dropout(options.dropout)
                                                                .batch_first(true)));
            break;
        case RecurrentKind::GRU:
            _gru = register_module("gru", torch::nn::GRU(torch::nn::GRUOptions(options.input_size, options.hidden_size)
                                                             .num_layers(options.num_layers)
                                                             .bidirectional(options.bidirectional)
                                                             .dropout(options.dropout)
                                                             .batch_first(true)));
            break;
        case RecurrentKind::RNN:
        {
            auto rnn_options = torch::nn::RNNOptions(options.input_size, options.hidden_size)
                                   .num_layers(options.num_layers)
                                   .bidirectional(options.bidirectional)
                                   .dropout(options.dropout)
                                   .batch_first(true);
            if (options.tanh_nonlinearity)
                rnn_options.nonlinearity(torch::kTanh);
            else
                rnn_options.nonlinearity(torch::kReLU);
            _rnn = register_module("rnn", torch::nn::RNN(rnn_options));
            break;
        }
    }
}

TorchTensor RecurrentLayerImpl::last_hidden(const TorchTensor &h_n) const
{
    // h_n: (num_layers * D, N, H) -> final layer, both directions concatenated: (N, H * D)
    if (_options.bidirectional)
    {
        return torch::cat({h_n[h_n.size(0) - 2], h_n[h_n.size(0) - 1]}, /*dim=*/1);
    }
    return h_n[h_n.size(0) - 1];
}

TorchTensor RecurrentLayerImpl::forward(const TorchTensor &x)
{
    TorchTensor input = x;
    if (input.dim() == 2)
    {
        if (input.size(1) == _options.input_size)
            input = input.unsqueeze(1); // (N, F) -> one time step (N, 1, F)
        else if (_options.input_size == 1)
            input = input.unsqueeze(-1); // (N, S) -> sequence of scalars (N, S, 1)
    }
    if (input.dim() != 3 || input.size(2) != _options.input_size)
    {
        std::ostringstream oss;
        oss << "recurrent layer expects (batch, seq, " << _options.input_size << ") input, got " << x.sizes()
            << " (use reshape(shape=SxF) before it)";
        throw TorchBridgeError(oss.str());
    }

    TorchTensor output, h_n;
    switch (_options.kind)
    {
        case RecurrentKind::LSTM:
        {
            auto result = _lstm->forward(input);
            output = std::get<0>(result);
            h_n = std::get<0>(std::get<1>(result));
            break;
        }
        case RecurrentKind::GRU:
            std::tie(output, h_n) = _gru->forward(input);
            break;
        case RecurrentKind::RNN:
            std::tie(output, h_n) = _rnn->forward(input);
            break;
    }
    return _options.return_sequence ? output : last_hidden(h_n);
}

// ---------------------------------------------------------------------------
// Attention / transformer
// ---------------------------------------------------------------------------

namespace
{
/// Batch first self-attention on top of libtorch's sequence first MultiheadAttention.
TorchTensor self_attend(torch::nn::MultiheadAttention &attention, const TorchTensor &x)
{
    const bool unbatched_seq = x.dim() == 2; // (N, E): sequence of length 1
    TorchTensor seq_first = unbatched_seq ? x.unsqueeze(0) : x.transpose(0, 1);
    TorchTensor out = std::get<0>(attention->forward(seq_first, seq_first, seq_first, /*key_padding_mask=*/{},
                                                     /*need_weights=*/false));
    return unbatched_seq ? out.squeeze(0) : out.transpose(0, 1);
}
} // namespace

SelfAttentionImpl::SelfAttentionImpl(int64_t dim, int64_t heads, double dropout)
{
    _attention = register_module("attention",
                                 torch::nn::MultiheadAttention(torch::nn::MultiheadAttentionOptions(dim, heads).dropout(dropout)));
}

TorchTensor SelfAttentionImpl::forward(const TorchTensor &x)
{
    return self_attend(_attention, x);
}

PositionalEncodingImpl::PositionalEncodingImpl(int64_t dim, int64_t max_len, double dropout) : _dim(dim), _max_len(max_len)
{
    _dropout = register_module("dropout", torch::nn::Dropout(dropout));
}

TorchTensor PositionalEncodingImpl::table(int64_t length, const torch::TensorOptions &options)
{
    // An inference-mode tensor cannot take part in autograd: rebuild it when training follows inference.
    const bool stale = !_cache.defined() || _cache.device() != options.device() ||
                       _cache.scalar_type() != options.dtype().toScalarType() ||
                       (_cache.is_inference() && !c10::InferenceMode::is_enabled());
    if (stale)
    {
        torch::NoGradGuard no_grad;
        TorchTensor position = torch::arange(_max_len, torch::kFloat).unsqueeze(1);
        TorchTensor div_term = torch::exp(torch::arange(0, _dim, 2, torch::kFloat) * (-std::log(10000.0) / _dim));
        TorchTensor pe = torch::zeros({_max_len, _dim}, torch::kFloat);
        pe.index_put_({torch::indexing::Slice(), torch::indexing::Slice(0, torch::indexing::None, 2)}, torch::sin(position * div_term));
        TorchTensor cos_part = torch::cos(position * div_term);
        pe.index_put_({torch::indexing::Slice(), torch::indexing::Slice(1, torch::indexing::None, 2)},
                      cos_part.narrow(1, 0, _dim / 2));
        _cache = pe.to(options);
    }
    return _cache.narrow(0, 0, length);
}

TorchTensor PositionalEncodingImpl::forward(const TorchTensor &x)
{
    if (x.dim() != 3 || x.size(2) != _dim)
    {
        std::ostringstream oss;
        oss << "positional_encoding expects (batch, seq, " << _dim << ") input, got " << x.sizes();
        throw TorchBridgeError(oss.str());
    }
    if (x.size(1) > _max_len)
    {
        throw TorchBridgeError("positional_encoding: sequence length " + std::to_string(x.size(1)) +
                               " exceeds max_len " + std::to_string(_max_len));
    }
    return _dropout->forward(x + table(x.size(1), x.options()).unsqueeze(0));
}

TransformerBlockImpl::TransformerBlockImpl(const TransformerBlockOptions &options) : _options(options)
{
    _attention = register_module("self_attn", torch::nn::MultiheadAttention(
                                                  torch::nn::MultiheadAttentionOptions(options.d_model, options.nhead).dropout(options.dropout)));
    _linear1 = register_module("linear1", torch::nn::Linear(options.d_model, options.dim_feedforward));
    _linear2 = register_module("linear2", torch::nn::Linear(options.dim_feedforward, options.d_model));
    _norm1 = register_module("norm1", torch::nn::LayerNorm(torch::nn::LayerNormOptions({options.d_model})));
    _norm2 = register_module("norm2", torch::nn::LayerNorm(torch::nn::LayerNormOptions({options.d_model})));
    _dropout = register_module("dropout", torch::nn::Dropout(options.dropout));
    _dropout1 = register_module("dropout1", torch::nn::Dropout(options.dropout));
    _dropout2 = register_module("dropout2", torch::nn::Dropout(options.dropout));
}

TorchTensor TransformerBlockImpl::self_attention_block(const TorchTensor &x)
{
    return _dropout1->forward(self_attend(_attention, x));
}

TorchTensor TransformerBlockImpl::feed_forward_block(const TorchTensor &x)
{
    TorchTensor hidden = _linear1->forward(x);
    hidden = _options.gelu ? torch::gelu(hidden) : torch::relu(hidden);
    return _dropout2->forward(_linear2->forward(_dropout->forward(hidden)));
}

TorchTensor TransformerBlockImpl::forward(const TorchTensor &x)
{
    if (x.size(-1) != _options.d_model)
    {
        std::ostringstream oss;
        oss << "transformer_encoder expects (batch, seq, " << _options.d_model << ") input, got " << x.sizes();
        throw TorchBridgeError(oss.str());
    }
    if (_options.norm_first)
    {
        TorchTensor y = x + self_attention_block(_norm1->forward(x));
        return y + feed_forward_block(_norm2->forward(y));
    }
    TorchTensor y = _norm1->forward(x + self_attention_block(x));
    return _norm2->forward(y + feed_forward_block(y));
}

TransformerEncoderStackImpl::TransformerEncoderStackImpl(const TransformerBlockOptions &options, int64_t num_layers)
{
    for (int64_t i = 0; i < num_layers; i++)
    {
        _blocks.push_back(register_module("layers_" + std::to_string(i), TransformerBlock(options)));
    }
    if (options.norm_first)
    {
        _final_norm = register_module("norm", torch::nn::LayerNorm(torch::nn::LayerNormOptions({options.d_model})));
    }
}

TorchTensor TransformerEncoderStackImpl::forward(const TorchTensor &x)
{
    TorchTensor y = x;
    for (auto &block : _blocks)
    {
        y = block->forward(y);
    }
    return _final_norm ? _final_norm->forward(y) : y;
}

// ---------------------------------------------------------------------------
// Sequence pooling
// ---------------------------------------------------------------------------

TorchTensor SeqPoolImpl::forward(const TorchTensor &x)
{
    if (_dim >= x.dim() || _dim < -x.dim())
    {
        std::ostringstream oss;
        oss << "seq_pool: dim " << _dim << " out of range for input shape " << x.sizes();
        throw TorchBridgeError(oss.str());
    }
    switch (_mode)
    {
        case SeqPoolMode::Mean: return x.mean(_dim);
        case SeqPoolMode::Max: return std::get<0>(x.max(_dim));
        case SeqPoolMode::Sum: return x.sum(_dim);
        case SeqPoolMode::First: return x.select(_dim, 0);
        case SeqPoolMode::Last: return x.select(_dim, x.size(_dim) - 1);
    }
    return x;
}

// ---------------------------------------------------------------------------
// Legacy (OpenNN style) layers
// ---------------------------------------------------------------------------

namespace
{
constexpr double kScalingEps = 1e-8;
}

TorchTensor ScalingImpl::forward(const TorchTensor &x)
{
    switch (_method)
    {
        case ScalingMethod::None: return x;
        case ScalingMethod::ImageMinMax: return x / 255.0;
        default: break;
    }
    // statistics per feature over the batch dim; a batch of one sample has no spread
    const TorchTensor stats_input = x.dim() == 0 ? x.reshape({1}) : x;
    switch (_method)
    {
        case ScalingMethod::MinMax:
        {
            const TorchTensor lo = std::get<0>(stats_input.min(0, true));
            const TorchTensor hi = std::get<0>(stats_input.max(0, true));
            return (x - lo) / (hi - lo).clamp_min(kScalingEps) * (_max_range - _min_range) + _min_range;
        }
        case ScalingMethod::MeanStd:
        {
            const TorchTensor mean = stats_input.mean(0, true);
            const TorchTensor std = stats_input.std(0, /*unbiased=*/false, true);
            return (x - mean) / std.clamp_min(kScalingEps);
        }
        case ScalingMethod::Std:
            return x / stats_input.std(0, /*unbiased=*/false, true).clamp_min(kScalingEps);
        case ScalingMethod::Log:
            return torch::log1p((x - std::get<0>(stats_input.min(0, true))).clamp_min(0.0));
        default:
            return x;
    }
}

bool UnscalingImpl::is_identity() const
{
    switch (_method)
    {
        case ScalingMethod::MinMax: return !(_stats.min && _stats.max);
        case ScalingMethod::MeanStd: return !(_stats.mean && _stats.std);
        case ScalingMethod::Std: return !_stats.std;
        case ScalingMethod::Log: return !_stats.min;
        default: return true;
    }
}

TorchTensor UnscalingImpl::forward(const TorchTensor &x)
{
    if (is_identity()) return x;
    switch (_method)
    {
        case ScalingMethod::MinMax:
            return (x - _stats.min_range) / (_stats.max_range - _stats.min_range) * (*_stats.max - *_stats.min) + *_stats.min;
        case ScalingMethod::MeanStd: return x * *_stats.std + *_stats.mean;
        case ScalingMethod::Std: return x * *_stats.std;
        case ScalingMethod::Log: return torch::expm1(x) + *_stats.min;
        default: return x;
    }
}

} // namespace nerlnet::torchbridge
