/*****************************************************
 * Authors: David Leon
 *
 * TorchLayers - custom torch::nn modules used by the layer-spec DSL.
 *
 * Every module here has forward(Tensor) -> Tensor so it can be stored in a
 * torch::nn::Sequential. They wrap libtorch layers whose native interface does
 * not fit a sequential model (tuples, multiple inputs, sequence-first layout)
 * and add the shape helpers of the DSL. All sequence modules are batch first:
 * (N, S, E).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <optional>
#include <string>
#include <vector>

#include "torchDefinitions.h"

namespace nerlnet::torchbridge
{

// ---------------------------------------------------------------------------
// Shape layers
// ---------------------------------------------------------------------------

/// reshape(shape): x.reshape({N, shape...}) - the batch dim is kept.
class ReshapeImpl : public torch::nn::Module
{
public:
    explicit ReshapeImpl(std::vector<int64_t> shape) : _shape(std::move(shape)) {}
    TorchTensor forward(const TorchTensor &x);

private:
    std::vector<int64_t> _shape;
};
TORCH_MODULE(Reshape);

/// permute(dims): x.permute(dims) - dims include the batch dim (e.g. 0x2x1).
class PermuteImpl : public torch::nn::Module
{
public:
    explicit PermuteImpl(std::vector<int64_t> dims) : _dims(std::move(dims)) {}
    TorchTensor forward(const TorchTensor &x);

private:
    std::vector<int64_t> _dims;
};
TORCH_MODULE(Permute);

/**
 * Single input adapter for libtorch layers whose forward() takes optional extra
 * arguments that torch::nn::AnyModule cannot default (e.g. ConvTranspose output_size).
 */
template <typename Layer>
class SingleInputImpl : public torch::nn::Module
{
public:
    explicit SingleInputImpl(Layer layer) : _layer(register_module("layer", std::move(layer))) {}
    TorchTensor forward(const TorchTensor &x) { return _layer->forward(x); }

private:
    Layer _layer;
};

// ---------------------------------------------------------------------------
// Embedding / bilinear
// ---------------------------------------------------------------------------

/// embedding(num, dim, padding_idx): float token ids (as streamed by sources) are rounded to int64.
class TokenEmbeddingImpl : public torch::nn::Module
{
public:
    TokenEmbeddingImpl(int64_t num, int64_t dim, int64_t padding_idx);
    TorchTensor forward(const TorchTensor &x);

private:
    torch::nn::Embedding _embedding{nullptr};
};
TORCH_MODULE(TokenEmbedding);

/**
 * bilinear(in1, in2, out): y = x1^T A x2 + b.
 * The last dim of x holds [x1 | x2] (in1 + in2 features); when in1 == in2 and the
 * last dim is in1, x is used for both operands.
 */
class SplitBilinearImpl : public torch::nn::Module
{
public:
    SplitBilinearImpl(int64_t in1, int64_t in2, int64_t out);
    TorchTensor forward(const TorchTensor &x);

private:
    int64_t _in1, _in2;
    torch::nn::Bilinear _bilinear{nullptr};
};
TORCH_MODULE(SplitBilinear);

// ---------------------------------------------------------------------------
// Recurrent layers
// ---------------------------------------------------------------------------

enum class RecurrentKind { LSTM, GRU, RNN };

struct RecurrentOptions
{
    RecurrentKind kind{RecurrentKind::LSTM};
    int64_t input_size{0};
    int64_t hidden_size{0};
    int64_t num_layers{1};
    bool bidirectional{false};
    double dropout{0.0};
    bool return_sequence{true};   // out=seq -> (N, S, H*D); out=last -> (N, H*D)
    bool tanh_nonlinearity{true}; // rnn only: tanh | relu
};

/**
 * lstm / gru / rnn (batch first). Input (N, S, F); a 2-D input (N, F) is treated as
 * one time step when F == in, or as a sequence of scalars when in == 1.
 * out=last returns the last layer's final hidden state (both directions concatenated).
 */
class RecurrentLayerImpl : public torch::nn::Module
{
public:
    explicit RecurrentLayerImpl(const RecurrentOptions &options);
    TorchTensor forward(const TorchTensor &x);

private:
    TorchTensor last_hidden(const TorchTensor &h_n) const;

    RecurrentOptions _options;
    torch::nn::LSTM _lstm{nullptr};
    torch::nn::GRU _gru{nullptr};
    torch::nn::RNN _rnn{nullptr};
};
TORCH_MODULE(RecurrentLayer);

// ---------------------------------------------------------------------------
// Attention / transformer
// ---------------------------------------------------------------------------

/// multihead_attention(dim, heads, dropout): batch first self-attention, (N, S, E) -> (N, S, E).
class SelfAttentionImpl : public torch::nn::Module
{
public:
    SelfAttentionImpl(int64_t dim, int64_t heads, double dropout);
    TorchTensor forward(const TorchTensor &x);

private:
    torch::nn::MultiheadAttention _attention{nullptr};
};
TORCH_MODULE(SelfAttention);

/// positional_encoding(dim, max_len, dropout): adds the sinusoidal encoding to (N, S, E).
/// The table is not a parameter/buffer (it is not trained nor exchanged in federated learning).
class PositionalEncodingImpl : public torch::nn::Module
{
public:
    PositionalEncodingImpl(int64_t dim, int64_t max_len, double dropout);
    TorchTensor forward(const TorchTensor &x);

private:
    TorchTensor table(int64_t length, const torch::TensorOptions &options);

    int64_t _dim, _max_len;
    torch::nn::Dropout _dropout{nullptr};
    TorchTensor _cache; // [max_len, dim] on the last used device / dtype
};
TORCH_MODULE(PositionalEncoding);

struct TransformerBlockOptions
{
    int64_t d_model{0};
    int64_t nhead{1};
    int64_t dim_feedforward{2048};
    double dropout{0.1};
    bool gelu{false};       // activation: relu | gelu
    bool norm_first{false}; // pre-norm (true) or post-norm (false, PyTorch default)
};

/// One transformer encoder layer (batch first), equivalent to torch.nn.TransformerEncoderLayer.
class TransformerBlockImpl : public torch::nn::Module
{
public:
    explicit TransformerBlockImpl(const TransformerBlockOptions &options);
    TorchTensor forward(const TorchTensor &x);

private:
    TorchTensor self_attention_block(const TorchTensor &x);
    TorchTensor feed_forward_block(const TorchTensor &x);

    TransformerBlockOptions _options;
    torch::nn::MultiheadAttention _attention{nullptr};
    torch::nn::Linear _linear1{nullptr}, _linear2{nullptr};
    torch::nn::LayerNorm _norm1{nullptr}, _norm2{nullptr};
    torch::nn::Dropout _dropout{nullptr}, _dropout1{nullptr}, _dropout2{nullptr};
};
TORCH_MODULE(TransformerBlock);

/// transformer_encoder(d_model, nhead, ff, layers, dropout, activation, norm_first): stack of blocks.
/// With norm_first a final LayerNorm is applied (as in pre-norm transformers).
class TransformerEncoderStackImpl : public torch::nn::Module
{
public:
    TransformerEncoderStackImpl(const TransformerBlockOptions &options, int64_t num_layers);
    TorchTensor forward(const TorchTensor &x);

private:
    std::vector<TransformerBlock> _blocks;
    torch::nn::LayerNorm _final_norm{nullptr};
};
TORCH_MODULE(TransformerEncoderStack);

// ---------------------------------------------------------------------------
// Sequence pooling
// ---------------------------------------------------------------------------

enum class SeqPoolMode { Mean, Max, Last, First, Sum };

/// seq_pool(mode, dim): reduces the sequence dim, e.g. (N, S, E) -> (N, E).
class SeqPoolImpl : public torch::nn::Module
{
public:
    SeqPoolImpl(SeqPoolMode mode, int64_t dim) : _mode(mode), _dim(dim) {}
    TorchTensor forward(const TorchTensor &x);

private:
    SeqPoolMode _mode;
    int64_t _dim;
};
TORCH_MODULE(SeqPool);

// ---------------------------------------------------------------------------
// Legacy (OpenNN style) layers - targets of the legacy worker converter
// ---------------------------------------------------------------------------

enum class ScalingMethod { None, MinMax, MeanStd, Std, Log, ImageMinMax };

/**
 * scaling(method, min, max): per-batch input normalization computed from the batch
 * itself, per feature over the batch dim (dim 0), like OpenNN's scaling layer:
 *   minmax       -> [min, max] (default [-1, 1])     meanstd -> (x - mean) / std
 *   std          -> x / std                          log     -> log(1 + x - batch_min)
 *   image_minmax -> x / 255                          none    -> x
 * No parameters (nothing is trained or exchanged in federated learning).
 */
class ScalingImpl : public torch::nn::Module
{
public:
    ScalingImpl(ScalingMethod method, double min_range, double max_range)
        : _method(method), _min_range(min_range), _max_range(max_range) {}
    TorchTensor forward(const TorchTensor &x);

private:
    ScalingMethod _method;
    double _min_range, _max_range;
};
TORCH_MODULE(Scaling);

struct UnscalingStats
{
    std::optional<double> min, max, mean, std; // dataset statistics of the targets
    double min_range{-1.0}, max_range{1.0};     // range produced by the matching scaling
};

/**
 * unscaling(method, min, max, mean, std): maps outputs back to target units with
 * configured statistics (a fixed affine / exp map, train and predict alike):
 *   minmax  needs min, max  -> (x - min_range) / (max_range - min_range) * (max - min) + min
 *   meanstd needs mean, std -> x * std + mean
 *   std     needs std       -> x * std
 *   log     needs min       -> exp(x) - 1 + min
 * Without the statistics of its method the layer is the identity.
 */
class UnscalingImpl : public torch::nn::Module
{
public:
    UnscalingImpl(ScalingMethod method, UnscalingStats stats) : _method(method), _stats(stats) {}
    TorchTensor forward(const TorchTensor &x);
    bool is_identity() const;

private:
    ScalingMethod _method;
    UnscalingStats _stats;
};
TORCH_MODULE(Unscaling);

/// bounding(min, max): clamps the values (either bound optional).
class BoundingImpl : public torch::nn::Module
{
public:
    BoundingImpl(std::optional<double> min, std::optional<double> max) : _min(min), _max(max) {}
    TorchTensor forward(const TorchTensor &x) { return torch::clamp(x, _min, _max); }

private:
    std::optional<double> _min, _max;
};
TORCH_MODULE(Bounding);

} // namespace nerlnet::torchbridge
