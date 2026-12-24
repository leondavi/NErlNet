/*****************************************************
 * NerlTensor robust aggregation kernels (see NerlTensorCodec.h):
 * pairwise_sq_dist (Krum / Multi-Krum), coord_median, trimmed_mean.
 *
 * Built with -ffp-contract=off (CMakeLists.txt): no fused multiply-add, so the
 * Krum distances are the same on every compiler and platform (and equal to the
 * pure Erlang fallback, which never fuses).
 *****************************************************/
#include "NerlTensorCodec.h"

#include <algorithm>
#include <string>
#include <vector>

namespace nerltensor
{

// Column blocked: the inputs stay in their encoded type and are read `block`
// coordinates at a time into an N x block double buffer, so the extra memory is
// O(N * block + N²) (plus the result) instead of a double copy of every update
// (N * W * 8 bytes). Per coordinate the values are visited in the same order and
// reduced with the same operations as an all-decoded implementation, so the
// results are bit identical to it (NaN and Inf included).
size_t robust_block_cols(size_t num_tensors)
{
    // ~64 KiB of doubles per block: stays in L1/L2 next to the input streams, also on
    // small ARM boards (measured: no faster with larger blocks on an M-series host)
    constexpr size_t kBlockDoubles = 8192;
    constexpr size_t kMinBlock = 64;
    return std::max(kMinBlock, kBlockDoubles / std::max<size_t>(num_tensors, 1));
}

namespace
{
bool same_dims(const uint32_t a[NERLTENSOR_DIMS], const uint32_t b[NERLTENSOR_DIMS])
{
    return a[0] == b[0] && a[1] == b[1] && a[2] == b[2];
}

// Validates every tensor (header, size, equal dims) and returns the shared dims.
// Same checks and messages, in the same order, as decoding them one by one.
size_t validate_same_dims(const std::vector<TensorView> &tensors, NerlTensorType t, const char *op, uint32_t dims[NERLTENSOR_DIMS])
{
    if (tensors.empty()) throw CodecError(std::string("nerltensor ") + op + ": empty tensor list");
    read_dims(tensors[0].bin, tensors[0].len, t, dims);
    for (size_t k = 1; k < tensors.size(); k++)
    {
        uint32_t d[NERLTENSOR_DIMS];
        read_dims(tensors[k].bin, tensors[k].len, t, d);
        if (!same_dims(dims, d)) throw CodecError(std::string("nerltensor ") + op + ": dims mismatch");
    }
    return static_cast<size_t>(dims[0]) * dims[1] * dims[2];
}

template <typename T>
void load_column_as(const unsigned char *src, size_t count, double *dst, size_t stride)
{
    for (size_t j = 0; j < count; j++) dst[j * stride] = static_cast<double>(load_le<T>(src + j * sizeof(T)));
}

// dst[j * stride] = element j of `src` (encoded data of type t), j < count.
// Same value conversion as read_element.
void load_column(const unsigned char *src, NerlTensorType t, size_t count, double *dst, size_t stride)
{
    switch (t)
    {
        case NerlTensorType::Float: load_column_as<float>(src, count, dst, stride); return;
        case NerlTensorType::Double: load_column_as<double>(src, count, dst, stride); return;
        case NerlTensorType::Int32: load_column_as<int32_t>(src, count, dst, stride); return;
        case NerlTensorType::Int16: load_column_as<int16_t>(src, count, dst, stride); return;
        case NerlTensorType::UInt8: load_column_as<uint8_t>(src, count, dst, stride); return;
        case NerlTensorType::Int8: load_column_as<int8_t>(src, count, dst, stride); return;
        case NerlTensorType::Float16:
            for (size_t j = 0; j < count; j++) dst[j * stride] = half_to_float(load_le<uint16_t>(src + 2 * j));
            return;
        case NerlTensorType::BFloat16:
            for (size_t j = 0; j < count; j++) dst[j * stride] = bfloat16_to_float(load_le<uint16_t>(src + 2 * j));
            return;
    }
}

// out = header + reduce(column) for every coordinate, columns gathered block by block.
// reduce(double *values, size_t n) may reorder the n values of its column.
template <typename Reduce>
void reduce_columns(const std::vector<TensorView> &tensors, NerlTensorType t, const char *op, size_t block_cols, unsigned char *out,
                    size_t out_len, Reduce &&reduce)
{
    uint32_t dims[NERLTENSOR_DIMS];
    const size_t w = validate_same_dims(tensors, t, op, dims);
    if (out_len != nerltensor_binary_size(t, w))
        throw CodecError(std::string("nerltensor ") + op + ": output buffer of " + std::to_string(out_len) + " bytes, expected " +
                         std::to_string(nerltensor_binary_size(t, w)));
    const size_t n = tensors.size();
    const size_t es = tensor_type_size(t);
    const size_t hdr = nerltensor_header_size(t);
    const size_t block = std::min(w, block_cols ? block_cols : robust_block_cols(n));
    std::vector<double> columns(n * block); // column j of the block: columns[j * n .. j * n + n)
    std::vector<double> result(block);
    write_nerltensor_header(out, dims, t);
    for (size_t begin = 0; begin < w; begin += block)
    {
        const size_t count = std::min(block, w - begin);
        for (size_t k = 0; k < n; k++) load_column(tensors[k].bin + hdr + begin * es, t, count, columns.data() + k, n);
        for (size_t j = 0; j < count; j++) result[j] = reduce(columns.data() + j * n, n);
        encode_values(result.data(), count, t, out + hdr + begin * es);
    }
}

double median_of(double *v, size_t n)
{
    const size_t mid = n / 2;
    std::nth_element(v, v + mid, v + n);
    const double upper = v[mid];
    if (n % 2 == 1) return upper;
    // after nth_element every value left of mid is <= upper: the lower middle is their max
    const double lower = *std::max_element(v, v + mid);
    return 0.5 * (lower + upper);
}

void check_trim(size_t num_tensors, size_t trim_k)
{
    if (num_tensors == 0) throw CodecError("nerltensor trimmed_mean: empty tensor list");
    if (trim_k > (num_tensors - 1) / 2) // 2 * trim_k >= N, written without overflow
        throw CodecError("nerltensor trimmed_mean: 2 * trim_k (trim_k = " + std::to_string(trim_k) +
                         ") must be smaller than the number of tensors (" + std::to_string(num_tensors) + ")");
}

std::vector<unsigned char> robust_output(const std::vector<TensorView> &tensors)
{
    // the result has the type and dims of the inputs, so the size of the first one
    // (validated by the kernel, a malformed size throws before anything is written)
    return std::vector<unsigned char>(tensors.empty() ? 0 : tensors[0].len);
}
} // namespace

std::vector<std::vector<double>> pairwise_sq_dist(const std::vector<TensorView> &tensors, NerlTensorType t, size_t block_cols)
{
    uint32_t dims[NERLTENSOR_DIMS];
    const size_t w = validate_same_dims(tensors, t, "pairwise_sq_dist", dims);
    const size_t n = tensors.size();
    const size_t es = tensor_type_size(t);
    const size_t hdr = nerltensor_header_size(t);
    const size_t block = std::min(w, block_cols ? block_cols : robust_block_cols(n));
    std::vector<double> rows(n * block); // tensor k of the block: rows[k * block .. k * block + count)
    std::vector<double> acc(n * n, 0.0); // acc[i * n + j], i < j
    for (size_t begin = 0; begin < w; begin += block)
    {
        const size_t count = std::min(block, w - begin);
        for (size_t k = 0; k < n; k++) load_column(tensors[k].bin + hdr + begin * es, t, count, rows.data() + k * block, 1);
        for (size_t i = 0; i < n; i++)
        {
            const double *x = rows.data() + i * block;
            size_t j = i + 1;
            // four pairs at a time: independent accumulators, each one still adds its
            // squared differences in coordinate order (bit identical to one pair at a time)
            for (; j + 4 <= n; j += 4)
            {
                const double *y0 = rows.data() + j * block, *y1 = y0 + block, *y2 = y1 + block, *y3 = y2 + block;
                double a0 = acc[i * n + j], a1 = acc[i * n + j + 1], a2 = acc[i * n + j + 2], a3 = acc[i * n + j + 3];
                for (size_t e = 0; e < count; e++)
                {
                    const double d0 = x[e] - y0[e], d1 = x[e] - y1[e], d2 = x[e] - y2[e], d3 = x[e] - y3[e];
                    a0 += d0 * d0;
                    a1 += d1 * d1;
                    a2 += d2 * d2;
                    a3 += d3 * d3;
                }
                acc[i * n + j] = a0;
                acc[i * n + j + 1] = a1;
                acc[i * n + j + 2] = a2;
                acc[i * n + j + 3] = a3;
            }
            for (; j < n; j++)
            {
                const double *y = rows.data() + j * block;
                double a = acc[i * n + j];
                for (size_t e = 0; e < count; e++)
                {
                    const double diff = x[e] - y[e];
                    a += diff * diff;
                }
                acc[i * n + j] = a;
            }
        }
    }
    std::vector<std::vector<double>> out(n, std::vector<double>(n, 0.0));
    for (size_t i = 0; i < n; i++)
        for (size_t j = i + 1; j < n; j++) out[i][j] = out[j][i] = acc[i * n + j];
    return out;
}

void coord_median_into(const std::vector<TensorView> &tensors, NerlTensorType t, unsigned char *out, size_t out_len, size_t block_cols)
{
    reduce_columns(tensors, t, "coord_median", block_cols, out, out_len, median_of);
}

std::vector<unsigned char> coord_median(const std::vector<TensorView> &tensors, NerlTensorType t, size_t block_cols)
{
    std::vector<unsigned char> out = robust_output(tensors);
    coord_median_into(tensors, t, out.data(), out.size(), block_cols);
    return out;
}

void trimmed_mean_into(const std::vector<TensorView> &tensors, NerlTensorType t, size_t trim_k, unsigned char *out, size_t out_len,
                       size_t block_cols)
{
    check_trim(tensors.size(), trim_k);
    const double kept = static_cast<double>(tensors.size() - 2 * trim_k);
    reduce_columns(tensors, t, "trimmed_mean", block_cols, out, out_len, [trim_k, kept](double *v, size_t n) {
        std::sort(v, v + n);
        double acc = 0.0;
        for (size_t k = trim_k; k < n - trim_k; k++) acc += v[k];
        return acc / kept;
    });
}

std::vector<unsigned char> trimmed_mean(const std::vector<TensorView> &tensors, NerlTensorType t, size_t trim_k, size_t block_cols)
{
    std::vector<unsigned char> out = robust_output(tensors);
    trimmed_mean_into(tensors, t, trim_k, out.data(), out.size(), block_cols);
    return out;
}

} // namespace nerltensor
