/*****************************************************
 * NerlTensor compression codecs and streaming aggregation
 * implementation (see NerlTensorCompression.h)
 *****************************************************/
#include "NerlTensorCompression.h"

#include <algorithm>
#include <cmath>
#include <limits>

namespace nerltensor
{

// ---------------------------------------------------------------------------
// Random stream
// ---------------------------------------------------------------------------
static uint64_t splitmix64(uint64_t &state)
{
    uint64_t z = (state += 0x9E3779B97F4A7C15ULL);
    z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ULL;
    z = (z ^ (z >> 27)) * 0x94D049BB133111EBULL;
    return z ^ (z >> 31);
}

static inline uint64_t rotl(uint64_t x, int k) { return (x << k) | (x >> (64 - k)); }

Xoshiro256ss::Xoshiro256ss(uint64_t seed)
{
    uint64_t sm = seed;
    for (auto &w : s_) w = splitmix64(sm);
}

uint64_t Xoshiro256ss::next()
{
    const uint64_t result = rotl(s_[1] * 5, 7) * 9;
    const uint64_t t = s_[1] << 17;
    s_[2] ^= s_[0];
    s_[3] ^= s_[1];
    s_[1] ^= s_[2];
    s_[0] ^= s_[3];
    s_[2] ^= t;
    s_[3] = rotl(s_[3], 45);
    return result;
}

double Xoshiro256ss::uniform() { return static_cast<double>(next() >> 11) * (1.0 / 9007199254740992.0); } // 2^-53

uint64_t Xoshiro256ss::below(uint64_t bound) { return ((next() >> 32) * bound) >> 32; }

// ---------------------------------------------------------------------------
// Input helpers
// ---------------------------------------------------------------------------
namespace
{

// A validated tensor: dims, first data byte and number of elements.
struct TensorIn
{
    uint32_t dims[NERLTENSOR_DIMS]{0, 0, 0};
    const unsigned char *data = nullptr;
    size_t n = 0;
};

TensorIn tensor_in(const unsigned char *bin, size_t len, NerlTensorType t)
{
    TensorIn r;
    read_dims(bin, len, t, r.dims);
    r.data = bin + nerltensor_header_size(t);
    r.n = checked_num_elements(r.dims); // read_dims already validated the product
    return r;
}

bool same_dims(const uint32_t a[NERLTENSOR_DIMS], const uint32_t b[NERLTENSOR_DIMS])
{
    return a[0] == b[0] && a[1] == b[1] && a[2] == b[2];
}

// Element loaders, one type per element type so that the hot loops are
// instantiated (and vectorized) per type instead of switching per element.
struct LoadFloat { double operator()(const unsigned char *d, size_t i) const { return load_le<float>(d + 4 * i); } };
struct LoadDouble { double operator()(const unsigned char *d, size_t i) const { return load_le<double>(d + 8 * i); } };
struct LoadInt32 { double operator()(const unsigned char *d, size_t i) const { return load_le<int32_t>(d + 4 * i); } };
struct LoadInt16 { double operator()(const unsigned char *d, size_t i) const { return load_le<int16_t>(d + 2 * i); } };
struct LoadHalf { double operator()(const unsigned char *d, size_t i) const { return half_to_float(load_le<uint16_t>(d + 2 * i)); } };
struct LoadBFloat16 { double operator()(const unsigned char *d, size_t i) const { return bfloat16_to_float(load_le<uint16_t>(d + 2 * i)); } };
struct LoadUInt8 { double operator()(const unsigned char *d, size_t i) const { return d[i]; } };
struct LoadInt8 { double operator()(const unsigned char *d, size_t i) const { return static_cast<int8_t>(d[i]); } };

template <typename F>
auto with_loader(NerlTensorType t, F &&f) -> decltype(f(LoadFloat{}))
{
    switch (t)
    {
        case NerlTensorType::Float: return f(LoadFloat{});
        case NerlTensorType::Double: return f(LoadDouble{});
        case NerlTensorType::Int32: return f(LoadInt32{});
        case NerlTensorType::Int16: return f(LoadInt16{});
        case NerlTensorType::Float16: return f(LoadHalf{});
        case NerlTensorType::BFloat16: return f(LoadBFloat16{});
        case NerlTensorType::UInt8: return f(LoadUInt8{});
        case NerlTensorType::Int8: return f(LoadInt8{});
    }
    return f(LoadFloat{});
}

void require_finite(double v, size_t i, const char *op)
{
    if (!std::isfinite(v)) throw CodecError(std::string("nerltensor ") + op + ": non-finite value at index " + std::to_string(i));
}

// Per-chunk symmetric int8 quantization of get(i), i in [0, n).
// rng == nullptr: round to nearest; otherwise stochastic rounding with one
// uniform draw per element (also for all-zero chunks, keeping the stream in step).
template <typename Get>
Int8Quantized quantize_chunks(size_t n, const uint32_t dims[NERLTENSOR_DIMS], size_t chunk_size, Get &&get, Xoshiro256ss *rng,
                              const char *op)
{
    const size_t chunks = int8_num_chunks(n, chunk_size);
    Int8Quantized q;
    std::memcpy(q.dims, dims, sizeof(q.dims));
    q.scales.resize(chunks * sizeof(float));
    q.data.resize(n);
    for (size_t c = 0; c < chunks; c++)
    {
        const size_t begin = c * chunk_size;
        const size_t end = std::min(n, begin + chunk_size);
        double max_abs = 0.0;
        for (size_t i = begin; i < end; i++)
        {
            const double v = get(i);
            require_finite(v, i, op);
            max_abs = std::max(max_abs, std::fabs(v));
        }
        // quantize against the float32 scale that is transmitted, so the receiver
        // reconstructs exactly q * scale
        const float scale = static_cast<float>(max_abs / 127.0);
        store_le<float>(q.scales.data() + c * sizeof(float), scale);
        const double s = scale;
        if (rng == nullptr)
        {
            for (size_t i = begin; i < end; i++)
            {
                double v = (scale > 0.0f) ? std::nearbyint(get(i) / s) : 0.0;
                v = std::min(127.0, std::max(-127.0, v));
                q.data[i] = static_cast<unsigned char>(static_cast<int8_t>(v));
            }
        }
        else
        {
            for (size_t i = begin; i < end; i++)
            {
                const double u = rng->uniform();
                double v = (scale > 0.0f) ? std::floor(get(i) / s + u) : 0.0;
                v = std::min(127.0, std::max(-127.0, v));
                q.data[i] = static_cast<unsigned char>(static_cast<int8_t>(v));
            }
        }
    }
    return q;
}

// Radix selection of the k-th largest magnitude. U is the unsigned integer of
// the float type (uint32_t for float32, uint64_t for double): for finite
// non-negative IEEE values the order of the bit patterns is the order of the
// values, so the threshold is found 16 bits at a time with histograms - the
// first pass over every element, the next ones over the narrowing candidates.
// bits_of(i) returns the magnitude bits (sign cleared). Returns the threshold
// bits and how many elements equal to it are selected (lowest indices first).
template <typename U, typename BitsOf>
void radix_select(size_t n, size_t k, U inf_bits, BitsOf &&bits_of, U &threshold, size_t &ties)
{
    constexpr int kBits = static_cast<int>(sizeof(U) * 8);
    std::vector<size_t> hist(1u << 16);
    std::vector<uint32_t> candidates;
    bool all = true; // candidates = every element (first pass)
    size_t above = 0; // elements known to be greater than the threshold
    U prefix = 0;     // threshold bits selected so far
    for (int shift = kBits - 16; shift >= 0; shift -= 16)
    {
        std::fill(hist.begin(), hist.end(), 0);
        if (all)
        {
            for (size_t i = 0; i < n; i++)
            {
                const U b = bits_of(i);
                if (b >= inf_bits) throw CodecError("nerltensor topk: non-finite value at index " + std::to_string(i));
                hist[static_cast<uint32_t>(b >> shift) & 0xFFFFu]++;
            }
        }
        else
        {
            for (uint32_t i : candidates) hist[static_cast<uint32_t>(bits_of(i) >> shift) & 0xFFFFu]++;
        }
        uint32_t selected = 0;
        for (uint32_t bucket = (1u << 16); bucket-- > 0;)
        {
            if (above + hist[bucket] >= k)
            {
                selected = bucket;
                break;
            }
            above += hist[bucket];
        }
        prefix |= static_cast<U>(selected) << shift;
        if (shift == 0) break;
        const U mask = static_cast<U>(~static_cast<U>(0)) << shift;
        std::vector<uint32_t> next;
        if (all)
        {
            for (size_t i = 0; i < n; i++)
                if ((bits_of(i) & mask) == prefix) next.push_back(static_cast<uint32_t>(i));
            all = false;
        }
        else
        {
            for (uint32_t i : candidates)
                if ((bits_of(i) & mask) == prefix) next.push_back(i);
        }
        candidates.swap(next);
    }
    threshold = prefix;
    ties = k - above;
}

// Top-k of value_of(i) (double) with magnitude bits bits_of(i), i in [0, n):
// coordinates with the largest |x|, ties broken by the lowest index, values
// sent as float32.
template <typename U, typename BitsOf, typename ValueOf>
SparseTensor select_topk(size_t n, const uint32_t dims[NERLTENSOR_DIMS], size_t k, U inf_bits, BitsOf &&bits_of, ValueOf &&value_of)
{
    if (n > std::numeric_limits<uint32_t>::max()) throw CodecError("nerltensor topk: more than 2^32-1 elements");
    k = std::min(k, n);
    SparseTensor s;
    std::memcpy(s.dims, dims, sizeof(s.dims));
    s.indices.resize(k * sizeof(uint32_t));
    s.values.resize(k * sizeof(float));
    if (k == 0) return s;
    U threshold = 0;
    size_t ties = 0;
    radix_select<U>(n, k, inf_bits, bits_of, threshold, ties);
    size_t out = 0;
    for (size_t i = 0; i < n && out < k; i++)
    {
        const U b = bits_of(i);
        bool take = b > threshold;
        if (!take && b == threshold && ties > 0)
        {
            ties--;
            take = true;
        }
        if (take)
        {
            store_le<uint32_t>(s.indices.data() + out * sizeof(uint32_t), static_cast<uint32_t>(i));
            store_le<float>(s.values.data() + out * sizeof(float), static_cast<float>(value_of(i)));
            out++;
        }
    }
    if (out != k) throw CodecError("nerltensor topk: internal selection error");
    return s;
}

constexpr uint32_t kFloatInfBits = 0x7F800000u;
constexpr uint64_t kDoubleInfBits = 0x7FF0000000000000ULL;

// top-k over a vector of doubles
SparseTensor topk_doubles(const std::vector<double> &v, const uint32_t dims[NERLTENSOR_DIMS], size_t k)
{
    return select_topk<uint64_t>(
        v.size(), dims, k, kDoubleInfBits,
        [&](size_t i) {
            uint64_t b;
            std::memcpy(&b, &v[i], sizeof(b));
            return b & 0x7FFFFFFFFFFFFFFFULL;
        },
        [&](size_t i) { return v[i]; });
}

// Floyd's sampling of k distinct coordinates of [0, n), sorted.
std::vector<uint32_t> floyd_sample(size_t n, size_t k, uint64_t seed)
{
    if (n > std::numeric_limits<uint32_t>::max()) throw CodecError("nerltensor randk: more than 2^32-1 elements");
    k = std::min(k, n);
    Xoshiro256ss rng(seed);
    std::vector<bool> seen(n, false);
    std::vector<uint32_t> picks;
    picks.reserve(k);
    for (uint64_t j = n - k; j < n; j++)
    {
        uint64_t r = rng.below(j + 1);
        if (seen[r]) r = j;
        seen[r] = true;
        picks.push_back(static_cast<uint32_t>(r));
    }
    std::sort(picks.begin(), picks.end());
    return picks;
}

template <typename Get>
SparseTensor gather(const std::vector<uint32_t> &picks, const uint32_t dims[NERLTENSOR_DIMS], Get &&get, const char *op)
{
    SparseTensor s;
    std::memcpy(s.dims, dims, sizeof(s.dims));
    s.indices.resize(picks.size() * sizeof(uint32_t));
    s.values.resize(picks.size() * sizeof(float));
    for (size_t j = 0; j < picks.size(); j++)
    {
        const double v = get(picks[j]);
        require_finite(v, picks[j], op);
        store_le<uint32_t>(s.indices.data() + j * sizeof(uint32_t), picks[j]);
        store_le<float>(s.values.data() + j * sizeof(float), static_cast<float>(v));
    }
    return s;
}

// Validates a sparse pair; returns the number of coordinates.
size_t sparse_count(size_t indices_len, size_t values_len, size_t n, const unsigned char *indices, const char *op)
{
    if (indices_len % sizeof(uint32_t) != 0 || values_len % sizeof(float) != 0 || indices_len / 4 != values_len / 4)
        throw CodecError(std::string("nerltensor ") + op + ": indices (uint32) and values (float32) must have the same length");
    const size_t nnz = indices_len / sizeof(uint32_t);
    for (size_t j = 0; j < nnz; j++)
        if (load_le<uint32_t>(indices + j * sizeof(uint32_t)) >= n)
            throw CodecError(std::string("nerltensor ") + op + ": index out of range at position " + std::to_string(j));
    return nnz;
}

void validate_int8_block(size_t n, size_t scales_len, size_t data_len, size_t chunk_size, const char *op)
{
    if (data_len != n)
        throw CodecError(std::string("nerltensor ") + op + ": int8 data has " + std::to_string(data_len) + " values, expected " +
                         std::to_string(n));
    const size_t chunks = int8_num_chunks(n, chunk_size);
    if (scales_len != chunks * sizeof(float))
        throw CodecError(std::string("nerltensor ") + op + ": expected " + std::to_string(chunks) + " float32 scales, got " +
                         std::to_string(scales_len) + " bytes");
}

} // namespace

// ---------------------------------------------------------------------------
// int8
// ---------------------------------------------------------------------------
Int8Quantized quantize_int8(const unsigned char *a, size_t alen, NerlTensorType t, size_t chunk_size)
{
    const TensorIn x = tensor_in(a, alen, t);
    int8_num_chunks(x.n, chunk_size); // validates chunk_size
    return with_loader(t, [&](auto load) {
        return quantize_chunks(x.n, x.dims, chunk_size, [&](size_t i) { return load(x.data, i); }, nullptr, "quantize_int8");
    });
}

Int8Quantized quantize_int8_stochastic(const unsigned char *a, size_t alen, NerlTensorType t, size_t chunk_size, uint64_t seed)
{
    const TensorIn x = tensor_in(a, alen, t);
    int8_num_chunks(x.n, chunk_size);
    Xoshiro256ss rng(seed);
    return with_loader(t, [&](auto load) {
        return quantize_chunks(x.n, x.dims, chunk_size, [&](size_t i) { return load(x.data, i); }, &rng, "quantize_int8_stochastic");
    });
}

Int8Quantized delta_int8(const unsigned char *w, size_t wlen, const unsigned char *base, size_t blen, NerlTensorType t,
                         size_t chunk_size, bool stochastic, uint64_t seed)
{
    const TensorIn x = tensor_in(w, wlen, t);
    const TensorIn b = tensor_in(base, blen, t);
    if (!same_dims(x.dims, b.dims)) throw CodecError("nerltensor delta_int8: dims mismatch");
    int8_num_chunks(x.n, chunk_size);
    Xoshiro256ss rng(seed);
    return with_loader(t, [&](auto load) {
        return quantize_chunks(x.n, x.dims, chunk_size, [&](size_t i) { return load(x.data, i) - load(b.data, i); },
                               stochastic ? &rng : nullptr, "delta_int8");
    });
}

// ---------------------------------------------------------------------------
// sparse
// ---------------------------------------------------------------------------
SparseTensor topk(const unsigned char *a, size_t alen, NerlTensorType t, size_t k)
{
    const TensorIn x = tensor_in(a, alen, t);
    if (t == NerlTensorType::Float)
        return select_topk<uint32_t>(
            x.n, x.dims, k, kFloatInfBits, [&](size_t i) { return load_le<uint32_t>(x.data + 4 * i) & 0x7FFFFFFFu; },
            [&](size_t i) -> double { return load_le<float>(x.data + 4 * i); });
    std::vector<double> v(x.n);
    with_loader(t, [&](auto load) {
        for (size_t i = 0; i < x.n; i++) v[i] = load(x.data, i);
        return 0;
    });
    return topk_doubles(v, x.dims, k);
}

SparseTensor randk(const unsigned char *a, size_t alen, NerlTensorType t, size_t k, uint64_t seed)
{
    const TensorIn x = tensor_in(a, alen, t);
    const std::vector<uint32_t> picks = floyd_sample(x.n, k, seed);
    return with_loader(t, [&](auto load) { return gather(picks, x.dims, [&](size_t i) { return load(x.data, i); }, "randk"); });
}

std::vector<unsigned char> sparse_to_dense(const unsigned char *indices, size_t indices_len, const unsigned char *values,
                                           size_t values_len, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType out_t)
{
    for (int i = 0; i < NERLTENSOR_DIMS; i++)
        if (dims[i] == 0) throw CodecError("nerltensor sparse_to_dense: dimension " + std::to_string(i) + " is zero");
    const size_t n = checked_num_elements(dims);
    const size_t nnz = sparse_count(indices_len, values_len, n, indices, "sparse_to_dense");
    std::vector<double> dense(n, 0.0);
    for (size_t j = 0; j < nnz; j++)
        dense[load_le<uint32_t>(indices + 4 * j)] += load_le<float>(values + 4 * j);
    return encode(dense, dims, out_t);
}

size_t sparse_k(size_t n, double ratio)
{
    if (!(ratio > 0.0) || ratio > 1.0) throw CodecError("nerltensor sparse ratio must be in (0, 1]");
    const size_t k = static_cast<size_t>(std::ceil(ratio * static_cast<double>(n)));
    return std::min(n, std::max<size_t>(1, k));
}

bool sparse_method_from_string(const std::string &name, SparseMethod &out) noexcept
{
    if (name == "topk") { out = SparseMethod::TopK; return true; }
    if (name == "randk") { out = SparseMethod::RandK; return true; }
    return false;
}

ErrorFeedbackResult ef_compress(const unsigned char *delta, size_t dlen, const unsigned char *residual, size_t rlen, NerlTensorType t,
                                SparseMethod method, size_t k, uint64_t seed)
{
    const TensorIn d = tensor_in(delta, dlen, t);
    std::vector<double> c(d.n);
    with_loader(t, [&](auto load) {
        for (size_t i = 0; i < d.n; i++) c[i] = load(d.data, i);
        if (residual != nullptr)
        {
            const TensorIn r = tensor_in(residual, rlen, t);
            if (!same_dims(d.dims, r.dims)) throw CodecError("nerltensor ef_compress: residual dims mismatch");
            for (size_t i = 0; i < d.n; i++) c[i] += load(r.data, i);
        }
        return 0;
    });
    ErrorFeedbackResult res;
    res.compressed = (method == SparseMethod::TopK) ? topk_doubles(c, d.dims, k)
                                                    : gather(floyd_sample(d.n, k, seed), d.dims, [&](size_t i) { return c[i]; }, "ef_compress");
    // what was transmitted leaves the residual (float32 rounding stays in it)
    const size_t nnz = res.compressed.nnz();
    for (size_t j = 0; j < nnz; j++)
    {
        const uint32_t i = load_le<uint32_t>(res.compressed.indices.data() + 4 * j);
        c[i] -= static_cast<double>(load_le<float>(res.compressed.values.data() + 4 * j));
    }
    res.residual = encode(c, d.dims, t);
    return res;
}

// ---------------------------------------------------------------------------
// Accumulator
// ---------------------------------------------------------------------------
Accumulator::Accumulator(const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType out_t) : out_t_(out_t)
{
    for (int i = 0; i < NERLTENSOR_DIMS; i++)
    {
        if (dims[i] == 0) throw CodecError("nerltensor accumulator: dimension " + std::to_string(i) + " is zero");
        dims_[i] = dims[i];
    }
    sum_.assign(checked_num_elements(dims), 0.0);
}

double Accumulator::add(const unsigned char *bin, size_t len, NerlTensorType t, double w)
{
    if (!std::isfinite(w)) throw CodecError("nerltensor accumulator: weight must be finite");
    const TensorIn x = tensor_in(bin, len, t);
    if (!same_dims(x.dims, dims_)) throw CodecError("nerltensor accumulator: dims mismatch");
    // validate first (a non-finite value must not poison the sum), then add
    const double sq = with_loader(t, [&](auto load) {
        double acc = 0.0;
        for (size_t i = 0; i < x.n; i++)
        {
            const double v = load(x.data, i);
            acc += v * v;
        }
        return acc;
    });
    if (!std::isfinite(sq)) throw CodecError("nerltensor accumulator: non-finite input");
    with_loader(t, [&](auto load) {
        double *s = sum_.data();
        for (size_t i = 0; i < x.n; i++) s[i] += w * load(x.data, i);
        return 0;
    });
    count_++;
    return std::sqrt(sq);
}

double Accumulator::add_int8(const unsigned char *scales, size_t scales_len, const unsigned char *data, size_t data_len,
                             size_t chunk_size, double w)
{
    if (!std::isfinite(w)) throw CodecError("nerltensor accumulator: weight must be finite");
    validate_int8_block(sum_.size(), scales_len, data_len, chunk_size, "accumulator add_int8");
    const size_t chunks = scales_len / sizeof(float);
    for (size_t c = 0; c < chunks; c++)
        if (!std::isfinite(load_le<float>(scales + c * sizeof(float)))) throw CodecError("nerltensor accumulator: non-finite int8 scale");
    double sq = 0.0;
    double *s = sum_.data();
    for (size_t c = 0; c < chunks; c++)
    {
        const double scale = load_le<float>(scales + c * sizeof(float));
        const size_t begin = c * chunk_size;
        const size_t end = std::min(data_len, begin + chunk_size);
        const double ws = w * scale;
        double csq = 0.0;
        for (size_t i = begin; i < end; i++)
        {
            const double q = static_cast<int8_t>(data[i]);
            s[i] += ws * q;
            csq += q * q;
        }
        sq += csq * scale * scale;
    }
    count_++;
    return std::sqrt(sq);
}

double Accumulator::add_sparse(const unsigned char *indices, size_t indices_len, const unsigned char *values, size_t values_len, double w)
{
    if (!std::isfinite(w)) throw CodecError("nerltensor accumulator: weight must be finite");
    const size_t nnz = sparse_count(indices_len, values_len, sum_.size(), indices, "accumulator add_sparse");
    double sq = 0.0;
    for (size_t j = 0; j < nnz; j++)
    {
        const double v = load_le<float>(values + 4 * j);
        sq += v * v;
    }
    if (!std::isfinite(sq)) throw CodecError("nerltensor accumulator: non-finite sparse value");
    for (size_t j = 0; j < nnz; j++)
        sum_[load_le<uint32_t>(indices + 4 * j)] += w * static_cast<double>(load_le<float>(values + 4 * j));
    count_++;
    return std::sqrt(sq);
}

std::vector<unsigned char> Accumulator::result(double scale) const
{
    if (!std::isfinite(scale)) throw CodecError("nerltensor accumulator: scale must be finite");
    std::vector<double> out(sum_.size());
    for (size_t i = 0; i < sum_.size(); i++) out[i] = sum_[i] * scale;
    return encode(out, dims_, out_t_);
}

void Accumulator::reset()
{
    std::fill(sum_.begin(), sum_.end(), 0.0);
    count_ = 0;
}

} // namespace nerltensor
