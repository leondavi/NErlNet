/*****************************************************
 * NerlTensor codec - backend independent (no Erlang, libtorch or ONNX Runtime deps)
 *
 * A NerlTensor travels between Nerlnet entities as {Binary, TypeAtom}.
 *
 * Layouts (all little endian):
 *   Legacy  types float | double | int32 | int16
 *           [X, Y, Z, d0, d1, ...]  dims stored as 3 elements of the type itself
 *   Compact types float16 | bfloat16 | uint8 | int8   (quantized wire formats)
 *           [X:u32, Y:u32, Z:u32, d0, d1, ...]
 *           (a 16 bit float cannot hold large dims exactly, e.g. 224*224*3)
 *
 * Used by: libsource_nif (sources), libnerltensor_nif (Erlang tensor ops,
 * quantization), libnerlnet_torch (decoding compact inputs).
 *****************************************************/
#pragma once

#include <cstddef>
#include <cstdint>
#include <cstring>
#include <stdexcept>
#include <string>
#include <vector>

namespace nerltensor
{

class CodecError : public std::runtime_error
{
public:
    using std::runtime_error::runtime_error;
};

enum class NerlTensorType
{
    Float,
    Double,
    Int32,
    Int16,
    Float16,
    BFloat16,
    UInt8,
    Int8
};

constexpr int NERLTENSOR_DIMS = 3;

NerlTensorType tensor_type_from_string(const std::string &name); // throws CodecError
bool tensor_type_from_string(const std::string &name, NerlTensorType &out) noexcept;
const char *tensor_type_name(NerlTensorType t);
size_t tensor_type_size(NerlTensorType t);       // element size in bytes
bool tensor_type_is_compact(NerlTensorType t);   // uint32 dims header
bool tensor_type_is_float(NerlTensorType t);     // float list type (erl_float) vs erl_int
size_t nerltensor_header_size(NerlTensorType t); // bytes before the data
size_t nerltensor_binary_size(NerlTensorType t, size_t num_elements);
// dims[0] * dims[1] * dims[2], throwing CodecError when the product (or its size in bytes
// for the widest element type) does not fit in size_t. Every dims product computed from
// untrusted input (binary headers, Erlang dims tuples) must go through this function:
// a wrapped product would pass the size check while the dims describe a far larger tensor.
size_t checked_num_elements(const uint32_t dims[NERLTENSOR_DIMS]);
std::vector<std::string> all_tensor_type_names();

// IEEE 754 binary16 / bfloat16 conversions (round to nearest even).
uint16_t float_to_half(float f);
float half_to_float(uint16_t h);
uint16_t float_to_bfloat16(float f);
float bfloat16_to_float(uint16_t b);

template <typename T>
inline void store_le(unsigned char *dst, T value)
{
    // Nerlnet hosts (x86_64, aarch64, armv7) are little endian.
    std::memcpy(dst, &value, sizeof(T));
}

template <typename T>
inline T load_le(const unsigned char *src)
{
    T v;
    std::memcpy(&v, src, sizeof(T));
    return v;
}

// --- encoding ---------------------------------------------------------------
// Encode num_samples x sample_size values (Z = 1) as a NerlTensor of type t.
// `out` must hold nerltensor_binary_size(t, num_samples*sample_size) bytes.
// Integer targets round to nearest and saturate.
void encode_nerltensor(const float *samples, size_t num_samples, size_t sample_size, NerlTensorType t, unsigned char *out);
void encode_nerltensor(const double *samples, size_t num_samples, size_t sample_size, NerlTensorType t, unsigned char *out);

// General encoder with explicit dims.
std::vector<unsigned char> encode(const std::vector<double> &values, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType t);
// The two parts of encode(), for writing a tensor piece by piece into a buffer of
// nerltensor_binary_size(t, n) bytes: the header (nerltensor_header_size(t) bytes)
// and `count` values of the data section (same rounding / saturation as encode).
void write_nerltensor_header(unsigned char *out, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType t);
void encode_values(const double *values, size_t count, NerlTensorType t, unsigned char *data);

// --- decoding ---------------------------------------------------------------
struct Decoded
{
    uint32_t dims[NERLTENSOR_DIMS]{0, 0, 0};
    std::vector<double> values;
    size_t num_elements() const { return values.size(); }
};

// Reads and validates dims (positive integers, size matches the binary).
// Throws CodecError on malformed input.
void read_dims(const unsigned char *bin, size_t len, NerlTensorType t, uint32_t dims[NERLTENSOR_DIMS]);
Decoded decode(const unsigned char *bin, size_t len, NerlTensorType t);
// Decode data only (no dims) into floats, e.g. to feed a model.
void decode_to_float(const unsigned char *bin, size_t len, NerlTensorType t, std::vector<float> &out, uint32_t dims[NERLTENSOR_DIMS]);

// --- operations ---------------------------------------------------------------
// Re-encode a tensor into another type (quantize / dequantize).
std::vector<unsigned char> convert(const unsigned char *bin, size_t len, NerlTensorType from, NerlTensorType to);
// Element-wise a + b (same type and dims), result in the same type.
std::vector<unsigned char> sum(const unsigned char *a, size_t alen, const unsigned char *b, size_t blen, NerlTensorType t);
// Element-wise a * scalar.
std::vector<unsigned char> scale(const unsigned char *a, size_t alen, double scalar, NerlTensorType t);

// --- federated learning operations ---------------------------------------------
// Building blocks for aggregation rules (FedAvg, FedProx, FedAdam/Yogi, Krum,
// coordinate median, trimmed mean), differential privacy and update compression.
// All math is accumulated in double. Every input tensor is validated (header,
// size, equal dims across operands); violations throw CodecError. Unless stated
// otherwise the result has the dims of the inputs and is encoded in type t.

// A read-only view of an encoded NerlTensor binary.
struct TensorView
{
    const unsigned char *bin = nullptr;
    size_t len = 0;
};

// Σ weights[i] * tensors[i], result encoded in out_t.
// tensors and weights must have the same, non-zero, length.
std::vector<unsigned char> weighted_sum(const std::vector<TensorView> &tensors, NerlTensorType t, const std::vector<double> &weights,
                                        NerlTensorType out_t);

// a * x + b * y (element-wise).
std::vector<unsigned char> axpby(const unsigned char *x, size_t xlen, const unsigned char *y, size_t ylen, NerlTensorType t, double a,
                                 double b);

// Element-wise binary operations: a (op) b.  Div by zero yields 0.
enum class Map2Op
{
    Add,
    Sub,
    Mul,
    Div,
    Max,
    Min
};
bool map2_op_from_string(const std::string &name, Map2Op &out) noexcept; // add|sub|mul|div|max|min
std::vector<unsigned char> map2(Map2Op op, const unsigned char *a, size_t alen, const unsigned char *b, size_t blen, NerlTensorType t);

// Element-wise unary operations, `arg` is used by AddScalar, ClipValue and Fill:
//   Sqrt      sqrt(max(x, 0))        Square    x * x
//   Abs       |x|                    Sign      -1 | 0 | 1
//   AddScalar x + arg                ClipValue clamp(x, -arg, arg)  (arg >= 0)
//   Fill      arg (every element)
enum class Map1Op
{
    Sqrt,
    Square,
    Abs,
    Sign,
    AddScalar,
    ClipValue,
    Fill
};
bool map1_op_from_string(const std::string &name, Map1Op &out) noexcept; // sqrt|square|abs|sign|add_scalar|clip_value|fill
std::vector<unsigned char> map1(Map1Op op, const unsigned char *a, size_t alen, NerlTensorType t, double arg);

// sqrt(Σ x²)
double l2_norm(const unsigned char *a, size_t alen, NerlTensorType t);

// Robust aggregation kernels (Krum distances, coordinate median, trimmed mean).
// Column blocked: inputs are read in their own type, block_cols coordinates of
// every tensor at a time, so the extra memory is O(N * block_cols + N²) plus the
// result, never a double copy of every update. block_cols = 0 picks
// robust_block_cols(N) (about 64 KiB of doubles); results do not depend on it.
size_t robust_block_cols(size_t num_tensors);

// Symmetric N x N matrix of squared L2 distances ||t_i - t_j||² (Krum / Multi-Krum),
// accumulated in double in coordinate order.
std::vector<std::vector<double>> pairwise_sq_dist(const std::vector<TensorView> &tensors, NerlTensorType t, size_t block_cols = 0);

// Coordinate-wise median (even count: mean of the two middle values).
std::vector<unsigned char> coord_median(const std::vector<TensorView> &tensors, NerlTensorType t, size_t block_cols = 0);

// Coordinate-wise mean after dropping the trim_k smallest and trim_k largest
// values of each coordinate. Requires 2 * trim_k < tensors.size().
std::vector<unsigned char> trimmed_mean(const std::vector<TensorView> &tensors, NerlTensorType t, size_t trim_k, size_t block_cols = 0);

// Same results written into a caller buffer (e.g. an Erlang binary): out_len must
// be the binary size of the inputs (they share type and dims), else CodecError.
void coord_median_into(const std::vector<TensorView> &tensors, NerlTensorType t, unsigned char *out, size_t out_len, size_t block_cols = 0);
void trimmed_mean_into(const std::vector<TensorView> &tensors, NerlTensorType t, size_t trim_k, unsigned char *out, size_t out_len,
                       size_t block_cols = 0);

// x + N(0, sigma²) per element (differential privacy). Deterministic for a given
// seed on every platform: std::mt19937_64 (fully specified by the standard) with
// a hand written Box-Muller transform. sigma must be finite and >= 0.
std::vector<unsigned char> gaussian_noise(const unsigned char *a, size_t alen, NerlTensorType t, double sigma, uint64_t seed);

// Symmetric per-chunk int8 quantization (update compression).
// For each run of chunk_size consecutive elements (the last chunk may be shorter):
//   scale = max|x| / 127 (0 when the chunk is all zeros), q = round(x / scale) in [-127, 127]
struct Int8Quantized
{
    uint32_t dims[NERLTENSOR_DIMS]{0, 0, 0};
    std::vector<unsigned char> scales; // little endian float32, one per chunk
    std::vector<unsigned char> data;   // raw int8 values, no header
};
size_t int8_num_chunks(size_t num_elements, size_t chunk_size);
Int8Quantized quantize_int8(const unsigned char *a, size_t alen, NerlTensorType t, size_t chunk_size);
// Inverse of quantize_int8: x = q * scale, encoded in out_t with the given dims.
std::vector<unsigned char> dequantize_int8(const unsigned char *scales, size_t scales_len, const unsigned char *data, size_t data_len,
                                           size_t chunk_size, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType out_t);

} // namespace nerltensor
