/*****************************************************
 * NerlTensor compression codecs and streaming aggregation
 * (collaborative learning update compression, no Erlang deps)
 *
 *   quantize_int8_stochastic  per-chunk int8 with unbiased stochastic rounding
 *   delta_int8                fused (w - base) -> per-chunk int8 (nearest or stochastic)
 *   topk / randk              sparsification: K largest |x| / K seeded random coordinates
 *   sparse_to_dense           inverse of topk / randk
 *   ef_compress               fused error feedback: compress(delta + residual) and
 *                             the new residual (what was not transmitted)
 *   Accumulator               Σ w_i * x_i in double, memory O(model): accepts dense
 *                             tensors, int8 blocks and sparse updates
 *
 * Wire formats (all little endian):
 *   int8   ScalesBin float32 per chunk + DataBin raw int8 (see quantize_int8)
 *   sparse IndicesBin uint32 per coordinate (ascending) + ValuesBin float32
 *
 * Random streams: xoshiro256** seeded with splitmix64. The generator and the way
 * it is consumed are fully specified below, so the pure Erlang fallback
 * (nerlFedTensor) produces bit identical results for the same seed.
 *****************************************************/
#pragma once

#include "NerlTensorCodec.h"

namespace nerltensor
{

// xoshiro256** 1.0 (Blackman & Vigna), state filled by splitmix64(seed).
class Xoshiro256ss
{
public:
    explicit Xoshiro256ss(uint64_t seed);
    uint64_t next();
    // [0, 1): (next() >> 11) * 2^-53
    double uniform();
    // [0, bound): ((next() >> 32) * bound) >> 32, bound <= 2^32
    uint64_t below(uint64_t bound);

private:
    uint64_t s_[4];
};

// --- int8 ----------------------------------------------------------------------
// Same layout and scales as quantize_int8 (scale = max|x| / 127 as float32), but
//   q = floor(x / scale + u),  u ~ U[0, 1)  (one draw per element, in order)
// so E[q * scale] = x (unbiased). q is clamped to [-127, 127].
Int8Quantized quantize_int8_stochastic(const unsigned char *a, size_t alen, NerlTensorType t, size_t chunk_size, uint64_t seed);

// Per-chunk int8 of (w - base) computed in double without materializing the
// difference. stochastic = false rounds to nearest (like quantize_int8).
Int8Quantized delta_int8(const unsigned char *w, size_t wlen, const unsigned char *base, size_t blen, NerlTensorType t,
                         size_t chunk_size, bool stochastic, uint64_t seed);

// --- sparse ----------------------------------------------------------------------
struct SparseTensor
{
    uint32_t dims[NERLTENSOR_DIMS]{0, 0, 0};
    std::vector<unsigned char> indices; // uint32 LE, ascending, distinct
    std::vector<unsigned char> values;  // float32 LE
    size_t nnz() const { return indices.size() / sizeof(uint32_t); }
};

// K coordinates with the largest |x| (ties: lowest index first); k is capped at
// the number of elements. Non-finite values raise CodecError.
SparseTensor topk(const unsigned char *a, size_t alen, NerlTensorType t, size_t k);

// K distinct coordinates chosen uniformly with Floyd's algorithm:
//   for j in [n-k, n): r = below(j + 1); pick r, or j when r was already picked
// then sorted ascending. Values are not rescaled (use with error feedback).
SparseTensor randk(const unsigned char *a, size_t alen, NerlTensorType t, size_t k, uint64_t seed);

// Dense tensor (zeros elsewhere) of type out_t. Duplicate indices are summed.
std::vector<unsigned char> sparse_to_dense(const unsigned char *indices, size_t indices_len, const unsigned char *values,
                                           size_t values_len, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType out_t);

// max(1, ceil(ratio * n)) capped at n (ratio in (0, 1]).
size_t sparse_k(size_t n, double ratio);

enum class SparseMethod
{
    TopK,
    RandK
};
bool sparse_method_from_string(const std::string &name, SparseMethod &out) noexcept; // topk | randk

// Error feedback (Seide et al. 2014; Karimireddy et al. 2019, EF-SGD):
//   c = delta + residual           (residual = nullptr: zeros)
//   compressed = method(c, k)      (values sent as float32)
//   new residual = c - dense(compressed), encoded in t
// residual_new + dense(compressed) == delta + residual (up to float32 rounding).
struct ErrorFeedbackResult
{
    SparseTensor compressed;
    std::vector<unsigned char> residual;
};
ErrorFeedbackResult ef_compress(const unsigned char *delta, size_t dlen, const unsigned char *residual, size_t rlen, NerlTensorType t,
                                SparseMethod method, size_t k, uint64_t seed);

// --- streaming weighted sum ----------------------------------------------------------
// Σ w_i * x_i accumulated in double. Every add validates the input against the
// accumulator dims and returns the L2 norm of the (unweighted) input, so the
// caller gets update norms without decoding the update twice.
// Not thread safe: the NIF guards each instance with a mutex.
class Accumulator
{
public:
    Accumulator(const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType out_t);
    double add(const unsigned char *bin, size_t len, NerlTensorType t, double w);
    double add_int8(const unsigned char *scales, size_t scales_len, const unsigned char *data, size_t data_len, size_t chunk_size,
                    double w);
    double add_sparse(const unsigned char *indices, size_t indices_len, const unsigned char *values, size_t values_len, double w);
    // scale * Σ w_i * x_i encoded in the output type
    std::vector<unsigned char> result(double scale) const;
    void reset();
    size_t size() const { return sum_.size(); }
    uint64_t count() const { return count_; }
    NerlTensorType out_type() const { return out_t_; }

private:
    uint32_t dims_[NERLTENSOR_DIMS];
    NerlTensorType out_t_;
    std::vector<double> sum_;
    uint64_t count_ = 0;
};

} // namespace nerltensor
