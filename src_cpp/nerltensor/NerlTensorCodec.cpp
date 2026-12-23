/*****************************************************
 * NerlTensor codec - implementation (see NerlTensorCodec.h)
 *****************************************************/
#include "NerlTensorCodec.h"

#include <algorithm>
#include <cctype>
#include <cmath>
#include <limits>
#include <random>
#include <type_traits>

namespace nerltensor
{

static std::string lower_trim(const std::string &s)
{
    size_t b = 0, e = s.size();
    while (b < e && std::isspace(static_cast<unsigned char>(s[b]))) b++;
    while (e > b && std::isspace(static_cast<unsigned char>(s[e - 1]))) e--;
    std::string r = s.substr(b, e - b);
    std::transform(r.begin(), r.end(), r.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return r;
}

NerlTensorType tensor_type_from_string(const std::string &name)
{
    std::string n = lower_trim(name);
    if (n == "float" || n == "float32") return NerlTensorType::Float;
    if (n == "double" || n == "float64") return NerlTensorType::Double;
    if (n == "int32") return NerlTensorType::Int32;
    if (n == "int16") return NerlTensorType::Int16;
    if (n == "float16" || n == "half" || n == "fp16") return NerlTensorType::Float16;
    if (n == "bfloat16" || n == "bf16") return NerlTensorType::BFloat16;
    if (n == "uint8") return NerlTensorType::UInt8;
    if (n == "int8") return NerlTensorType::Int8;
    throw CodecError("unsupported nerltensor type '" + name +
                      "' (float|double|int32|int16|float16|bfloat16|uint8|int8)");
}

const char *tensor_type_name(NerlTensorType t)
{
    switch (t)
    {
        case NerlTensorType::Float: return "float";
        case NerlTensorType::Double: return "double";
        case NerlTensorType::Int32: return "int32";
        case NerlTensorType::Int16: return "int16";
        case NerlTensorType::Float16: return "float16";
        case NerlTensorType::BFloat16: return "bfloat16";
        case NerlTensorType::UInt8: return "uint8";
        case NerlTensorType::Int8: return "int8";
    }
    return "float";
}

size_t tensor_type_size(NerlTensorType t)
{
    switch (t)
    {
        case NerlTensorType::Float: return 4;
        case NerlTensorType::Double: return 8;
        case NerlTensorType::Int32: return 4;
        case NerlTensorType::Int16: return 2;
        case NerlTensorType::Float16: return 2;
        case NerlTensorType::BFloat16: return 2;
        case NerlTensorType::UInt8: return 1;
        case NerlTensorType::Int8: return 1;
    }
    return 4;
}

bool tensor_type_is_compact(NerlTensorType t)
{
    return t == NerlTensorType::Float16 || t == NerlTensorType::BFloat16 || t == NerlTensorType::UInt8 ||
           t == NerlTensorType::Int8;
}

size_t nerltensor_header_size(NerlTensorType t)
{
    return tensor_type_is_compact(t) ? 3 * sizeof(uint32_t) : 3 * tensor_type_size(t);
}

size_t nerltensor_binary_size(NerlTensorType t, size_t num_elements)
{
    return nerltensor_header_size(t) + num_elements * tensor_type_size(t);
}

size_t checked_num_elements(const uint32_t dims[NERLTENSOR_DIMS])
{
    // largest element is 8 bytes and the largest header 24 bytes: keep the byte size representable too
    constexpr size_t kMaxElements = (std::numeric_limits<size_t>::max() - 3 * sizeof(double)) / sizeof(double);
    size_t n = 1;
    for (int i = 0; i < NERLTENSOR_DIMS; i++)
    {
        if (dims[i] != 0 && n > kMaxElements / dims[i])
            throw CodecError("nerltensor dims " + std::to_string(dims[0]) + "x" + std::to_string(dims[1]) + "x" +
                             std::to_string(dims[2]) + " overflow the element count");
        n *= dims[i];
    }
    return n;
}

// ---------------------------------------------------------------------------
// Half precision helpers
// ---------------------------------------------------------------------------
uint16_t float_to_half(float f)
{
    uint32_t x;
    std::memcpy(&x, &f, 4);
    const uint32_t sign = (x >> 16) & 0x8000u;
    const uint32_t exp = (x >> 23) & 0xFFu;
    uint32_t mant = x & 0x7FFFFFu;
    if (exp == 0xFF) return static_cast<uint16_t>(sign | 0x7C00u | (mant ? 0x200u : 0)); // inf / nan
    int32_t e = static_cast<int32_t>(exp) - 127 + 15;
    if (e >= 0x1F) return static_cast<uint16_t>(sign | 0x7C00u); // overflow -> inf
    if (e <= 0)
    {
        if (e < -10) return static_cast<uint16_t>(sign); // underflow -> signed zero
        mant |= 0x800000u;                                // subnormal
        const uint32_t shift = static_cast<uint32_t>(14 - e);
        uint32_t half_mant = mant >> shift;
        const uint32_t rem = mant & ((1u << shift) - 1);
        const uint32_t halfway = 1u << (shift - 1);
        if (rem > halfway || (rem == halfway && (half_mant & 1u))) half_mant++;
        return static_cast<uint16_t>(sign | half_mant);
    }
    uint32_t half = sign | (static_cast<uint32_t>(e) << 10) | (mant >> 13);
    const uint32_t rem = mant & 0x1FFFu;
    if (rem > 0x1000u || (rem == 0x1000u && (half & 1u))) half++; // may carry into exponent: correct
    return static_cast<uint16_t>(half);
}

float half_to_float(uint16_t h)
{
    const uint32_t sign = (static_cast<uint32_t>(h) & 0x8000u) << 16;
    uint32_t exp = (h >> 10) & 0x1Fu;
    uint32_t mant = h & 0x3FFu;
    uint32_t x;
    if (exp == 0)
    {
        if (mant == 0) x = sign;
        else
        {
            exp = 127 - 15 + 1;
            while ((mant & 0x400u) == 0) { mant <<= 1; exp--; }
            mant &= 0x3FFu;
            x = sign | (exp << 23) | (mant << 13);
        }
    }
    else if (exp == 0x1F) x = sign | 0x7F800000u | (mant << 13);
    else x = sign | ((exp - 15 + 127) << 23) | (mant << 13);
    float f;
    std::memcpy(&f, &x, 4);
    return f;
}

uint16_t float_to_bfloat16(float f)
{
    uint32_t x;
    std::memcpy(&x, &f, 4);
    if ((x & 0x7F800000u) == 0x7F800000u && (x & 0x7FFFFFu)) return static_cast<uint16_t>((x >> 16) | 0x40u); // nan
    x += 0x7FFFu + ((x >> 16) & 1u); // round to nearest even
    return static_cast<uint16_t>(x >> 16);
}

float bfloat16_to_float(uint16_t b)
{
    uint32_t x = static_cast<uint32_t>(b) << 16;
    float f;
    std::memcpy(&f, &x, 4);
    return f;
}

// ---------------------------------------------------------------------------
// Encoding
// ---------------------------------------------------------------------------
template <typename T, typename Src>
static void encode_legacy(const Src *samples, size_t n, size_t sample_size, unsigned char *out)
{
    store_le<T>(out, static_cast<T>(n));
    store_le<T>(out + sizeof(T), static_cast<T>(sample_size));
    store_le<T>(out + 2 * sizeof(T), static_cast<T>(1));
    T *dst = reinterpret_cast<T *>(out + 3 * sizeof(T));
    const size_t total = n * sample_size;
    if constexpr (std::is_same<T, Src>::value)
    {
        std::memcpy(dst, samples, total * sizeof(T));
    }
    else if constexpr (std::is_integral<T>::value)
    {
        for (size_t i = 0; i < total; i++)
        {
            double v = std::nearbyint(static_cast<double>(samples[i]));
            if (std::isnan(v)) v = 0.0; // a NaN cast to an integer type is undefined behaviour
            v = std::min<double>(std::max<double>(v, std::numeric_limits<T>::min()), std::numeric_limits<T>::max());
            dst[i] = static_cast<T>(v);
        }
    }
    else
    {
        for (size_t i = 0; i < total; i++) dst[i] = static_cast<T>(samples[i]);
    }
}

static void write_compact_dims(unsigned char *out, size_t n, size_t sample_size)
{
    store_le<uint32_t>(out, static_cast<uint32_t>(n));
    store_le<uint32_t>(out + 4, static_cast<uint32_t>(sample_size));
    store_le<uint32_t>(out + 8, 1u);
}

template <typename Src>
static void encode_any(const Src *samples, size_t n, size_t sample_size, NerlTensorType t, unsigned char *out)
{
    const size_t total = n * sample_size;
    switch (t)
    {
        case NerlTensorType::Float: encode_legacy<float>(samples, n, sample_size, out); return;
        case NerlTensorType::Double: encode_legacy<double>(samples, n, sample_size, out); return;
        case NerlTensorType::Int32: encode_legacy<int32_t>(samples, n, sample_size, out); return;
        case NerlTensorType::Int16: encode_legacy<int16_t>(samples, n, sample_size, out); return;
        default: break;
    }
    write_compact_dims(out, n, sample_size);
    unsigned char *data = out + 12;
    for (size_t i = 0; i < total; i++)
    {
        double v = static_cast<double>(samples[i]);
        // NaN -> 0 for the integer types (std::min/max would turn it into -128 for int8);
        // same rule as the legacy integer types and the Python codec (nerltensor_codec.py)
        if (std::isnan(v) && (t == NerlTensorType::UInt8 || t == NerlTensorType::Int8)) v = 0.0;
        switch (t)
        {
            case NerlTensorType::Float16: store_le<uint16_t>(data + 2 * i, float_to_half(static_cast<float>(v))); break;
            case NerlTensorType::BFloat16: store_le<uint16_t>(data + 2 * i, float_to_bfloat16(static_cast<float>(v))); break;
            case NerlTensorType::UInt8: data[i] = static_cast<uint8_t>(std::min(255.0, std::max(0.0, std::nearbyint(v)))); break;
            case NerlTensorType::Int8:
                data[i] = static_cast<unsigned char>(static_cast<int8_t>(std::min(127.0, std::max(-128.0, std::nearbyint(v)))));
                break;
            default: break;
        }
    }
}

void encode_nerltensor(const float *samples, size_t num_samples, size_t sample_size, NerlTensorType t, unsigned char *out)
{
    encode_any(samples, num_samples, sample_size, t, out);
}

void encode_nerltensor(const double *samples, size_t num_samples, size_t sample_size, NerlTensorType t, unsigned char *out)
{
    encode_any(samples, num_samples, sample_size, t, out);
}


bool tensor_type_from_string(const std::string &name, NerlTensorType &out) noexcept
{
    try
    {
        out = tensor_type_from_string(name);
        return true;
    }
    catch (...)
    {
        return false;
    }
}

bool tensor_type_is_float(NerlTensorType t)
{
    return t == NerlTensorType::Float || t == NerlTensorType::Double || t == NerlTensorType::Float16 ||
           t == NerlTensorType::BFloat16;
}

std::vector<std::string> all_tensor_type_names()
{
    return {"float", "double", "int32", "int16", "float16", "bfloat16", "uint8", "int8"};
}

std::vector<unsigned char> encode(const std::vector<double> &values, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType t)
{
    const size_t n = checked_num_elements(dims);
    if (n != values.size()) throw CodecError("dims do not match number of values");
    std::vector<unsigned char> out(nerltensor_binary_size(t, n));
    // encode as X x (Y*Z) then patch the real dims into the header
    encode_any(values.data(), dims[0], static_cast<size_t>(dims[1]) * dims[2], t, out.data());
    switch (t)
    {
        case NerlTensorType::Float: store_le<float>(out.data() + 4, static_cast<float>(dims[1])); store_le<float>(out.data() + 8, static_cast<float>(dims[2])); break;
        case NerlTensorType::Double: store_le<double>(out.data() + 8, dims[1]); store_le<double>(out.data() + 16, dims[2]); break;
        case NerlTensorType::Int32: store_le<int32_t>(out.data() + 4, static_cast<int32_t>(dims[1])); store_le<int32_t>(out.data() + 8, static_cast<int32_t>(dims[2])); break;
        case NerlTensorType::Int16: store_le<int16_t>(out.data() + 2, static_cast<int16_t>(dims[1])); store_le<int16_t>(out.data() + 4, static_cast<int16_t>(dims[2])); break;
        default: store_le<uint32_t>(out.data() + 4, dims[1]); store_le<uint32_t>(out.data() + 8, dims[2]); break;
    }
    return out;
}

// ---------------------------------------------------------------------------
// Decoding
// ---------------------------------------------------------------------------
static double read_element(const unsigned char *p, NerlTensorType t)
{
    switch (t)
    {
        case NerlTensorType::Float: return load_le<float>(p);
        case NerlTensorType::Double: return load_le<double>(p);
        case NerlTensorType::Int32: return load_le<int32_t>(p);
        case NerlTensorType::Int16: return load_le<int16_t>(p);
        case NerlTensorType::Float16: return half_to_float(load_le<uint16_t>(p));
        case NerlTensorType::BFloat16: return bfloat16_to_float(load_le<uint16_t>(p));
        case NerlTensorType::UInt8: return *p;
        case NerlTensorType::Int8: return static_cast<int8_t>(*p);
    }
    return 0;
}

void read_dims(const unsigned char *bin, size_t len, NerlTensorType t, uint32_t dims[NERLTENSOR_DIMS])
{
    const size_t hdr = nerltensor_header_size(t);
    if (len < hdr) throw CodecError("nerltensor binary shorter than its header");
    for (int i = 0; i < NERLTENSOR_DIMS; i++)
    {
        if (tensor_type_is_compact(t))
        {
            dims[i] = load_le<uint32_t>(bin + 4 * i);
        }
        else
        {
            const double d = read_element(bin + i * tensor_type_size(t), t);
            if (!(d >= 1.0) || d != std::floor(d) || d > 4294967295.0)
                throw CodecError("nerltensor dimension " + std::to_string(i) + " is not a positive integer");
            dims[i] = static_cast<uint32_t>(d);
        }
        if (dims[i] == 0) throw CodecError("nerltensor dimension " + std::to_string(i) + " is zero");
    }
    const size_t n = checked_num_elements(dims); // throws instead of wrapping around
    if ((len - hdr) / tensor_type_size(t) != n || (len - hdr) % tensor_type_size(t) != 0)
        throw CodecError("nerltensor binary size " + std::to_string(len) + " does not match dims " + std::to_string(dims[0]) +
                         "x" + std::to_string(dims[1]) + "x" + std::to_string(dims[2]) + " of type " + tensor_type_name(t));
}

Decoded decode(const unsigned char *bin, size_t len, NerlTensorType t)
{
    Decoded d;
    read_dims(bin, len, t, d.dims);
    const size_t n = static_cast<size_t>(d.dims[0]) * d.dims[1] * d.dims[2];
    const size_t es = tensor_type_size(t);
    const unsigned char *data = bin + nerltensor_header_size(t);
    d.values.resize(n);
    for (size_t i = 0; i < n; i++) d.values[i] = read_element(data + i * es, t);
    return d;
}

void decode_to_float(const unsigned char *bin, size_t len, NerlTensorType t, std::vector<float> &out, uint32_t dims[NERLTENSOR_DIMS])
{
    read_dims(bin, len, t, dims);
    const size_t n = static_cast<size_t>(dims[0]) * dims[1] * dims[2];
    const size_t es = tensor_type_size(t);
    const unsigned char *data = bin + nerltensor_header_size(t);
    out.resize(n);
    if (t == NerlTensorType::Float)
    {
        std::memcpy(out.data(), data, n * 4);
        return;
    }
    for (size_t i = 0; i < n; i++) out[i] = static_cast<float>(read_element(data + i * es, t));
}

// ---------------------------------------------------------------------------
// Operations
// ---------------------------------------------------------------------------
std::vector<unsigned char> convert(const unsigned char *bin, size_t len, NerlTensorType from, NerlTensorType to)
{
    Decoded d = decode(bin, len, from);
    return encode(d.values, d.dims, to);
}

std::vector<unsigned char> sum(const unsigned char *a, size_t alen, const unsigned char *b, size_t blen, NerlTensorType t)
{
    Decoded da = decode(a, alen, t);
    Decoded db = decode(b, blen, t);
    if (da.dims[0] != db.dims[0] || da.dims[1] != db.dims[1] || da.dims[2] != db.dims[2])
        throw CodecError("nerltensor sum: dims mismatch");
    for (size_t i = 0; i < da.values.size(); i++) da.values[i] += db.values[i];
    return encode(da.values, da.dims, t);
}

std::vector<unsigned char> scale(const unsigned char *a, size_t alen, double scalar, NerlTensorType t)
{
    Decoded d = decode(a, alen, t);
    for (auto &v : d.values) v *= scalar;
    return encode(d.values, d.dims, t);
}

// ---------------------------------------------------------------------------
// Federated learning operations
// ---------------------------------------------------------------------------
static bool same_dims(const uint32_t a[NERLTENSOR_DIMS], const uint32_t b[NERLTENSOR_DIMS])
{
    return a[0] == b[0] && a[1] == b[1] && a[2] == b[2];
}

static void require_same_dims(const Decoded &a, const Decoded &b, const char *op)
{
    if (!same_dims(a.dims, b.dims)) throw CodecError(std::string("nerltensor ") + op + ": dims mismatch");
}

// Decode a non-empty list of tensors that must all share the same dims.
static std::vector<Decoded> decode_all(const std::vector<TensorView> &tensors, NerlTensorType t, const char *op)
{
    if (tensors.empty()) throw CodecError(std::string("nerltensor ") + op + ": empty tensor list");
    std::vector<Decoded> out;
    out.reserve(tensors.size());
    for (const auto &v : tensors)
    {
        out.push_back(decode(v.bin, v.len, t));
        require_same_dims(out.front(), out.back(), op);
    }
    return out;
}

std::vector<unsigned char> weighted_sum(const std::vector<TensorView> &tensors, NerlTensorType t, const std::vector<double> &weights,
                                        NerlTensorType out_t)
{
    if (tensors.empty()) throw CodecError("nerltensor weighted_sum: empty tensor list");
    if (tensors.size() != weights.size()) throw CodecError("nerltensor weighted_sum: tensors and weights lengths differ");
    // Stream the inputs: only the accumulator and one decoded tensor are alive at a time.
    Decoded acc = decode(tensors[0].bin, tensors[0].len, t);
    for (auto &v : acc.values) v *= weights[0];
    for (size_t k = 1; k < tensors.size(); k++)
    {
        Decoded d = decode(tensors[k].bin, tensors[k].len, t);
        require_same_dims(acc, d, "weighted_sum");
        const double w = weights[k];
        for (size_t i = 0; i < acc.values.size(); i++) acc.values[i] += w * d.values[i];
    }
    return encode(acc.values, acc.dims, out_t);
}

std::vector<unsigned char> axpby(const unsigned char *x, size_t xlen, const unsigned char *y, size_t ylen, NerlTensorType t, double a,
                                 double b)
{
    Decoded dx = decode(x, xlen, t);
    Decoded dy = decode(y, ylen, t);
    require_same_dims(dx, dy, "axpby");
    for (size_t i = 0; i < dx.values.size(); i++) dx.values[i] = a * dx.values[i] + b * dy.values[i];
    return encode(dx.values, dx.dims, t);
}

bool map2_op_from_string(const std::string &name, Map2Op &out) noexcept
{
    if (name == "add") out = Map2Op::Add;
    else if (name == "sub") out = Map2Op::Sub;
    else if (name == "mul") out = Map2Op::Mul;
    else if (name == "div") out = Map2Op::Div;
    else if (name == "max") out = Map2Op::Max;
    else if (name == "min") out = Map2Op::Min;
    else return false;
    return true;
}

std::vector<unsigned char> map2(Map2Op op, const unsigned char *a, size_t alen, const unsigned char *b, size_t blen, NerlTensorType t)
{
    Decoded da = decode(a, alen, t);
    Decoded db = decode(b, blen, t);
    require_same_dims(da, db, "map2");
    for (size_t i = 0; i < da.values.size(); i++)
    {
        const double x = da.values[i], y = db.values[i];
        double r = 0.0;
        switch (op)
        {
            case Map2Op::Add: r = x + y; break;
            case Map2Op::Sub: r = x - y; break;
            case Map2Op::Mul: r = x * y; break;
            case Map2Op::Div: r = (y == 0.0) ? 0.0 : x / y; break; // safe division (e.g. Adam/Yogi denominators)
            case Map2Op::Max: r = std::max(x, y); break;
            case Map2Op::Min: r = std::min(x, y); break;
        }
        da.values[i] = r;
    }
    return encode(da.values, da.dims, t);
}

bool map1_op_from_string(const std::string &name, Map1Op &out) noexcept
{
    if (name == "sqrt") out = Map1Op::Sqrt;
    else if (name == "square") out = Map1Op::Square;
    else if (name == "abs") out = Map1Op::Abs;
    else if (name == "sign") out = Map1Op::Sign;
    else if (name == "add_scalar") out = Map1Op::AddScalar;
    else if (name == "clip_value") out = Map1Op::ClipValue;
    else if (name == "fill") out = Map1Op::Fill;
    else return false;
    return true;
}

std::vector<unsigned char> map1(Map1Op op, const unsigned char *a, size_t alen, NerlTensorType t, double arg)
{
    if (op == Map1Op::ClipValue && !(arg >= 0.0)) throw CodecError("nerltensor map1 clip_value: bound must be >= 0");
    Decoded d = decode(a, alen, t);
    for (auto &x : d.values)
    {
        switch (op)
        {
            case Map1Op::Sqrt: x = std::sqrt(std::max(x, 0.0)); break;
            case Map1Op::Square: x = x * x; break;
            case Map1Op::Abs: x = std::fabs(x); break;
            case Map1Op::Sign: x = static_cast<double>((x > 0.0) - (x < 0.0)); break; // NaN -> 0
            case Map1Op::AddScalar: x = x + arg; break;
            case Map1Op::ClipValue: x = std::min(std::max(x, -arg), arg); break;
            case Map1Op::Fill: x = arg; break;
        }
    }
    return encode(d.values, d.dims, t);
}

double l2_norm(const unsigned char *a, size_t alen, NerlTensorType t)
{
    Decoded d = decode(a, alen, t);
    double acc = 0.0;
    for (double x : d.values) acc += x * x;
    return std::sqrt(acc);
}

std::vector<std::vector<double>> pairwise_sq_dist(const std::vector<TensorView> &tensors, NerlTensorType t)
{
    std::vector<Decoded> ds = decode_all(tensors, t, "pairwise_sq_dist");
    const size_t n = ds.size();
    std::vector<std::vector<double>> out(n, std::vector<double>(n, 0.0));
    for (size_t i = 0; i < n; i++)
    {
        for (size_t j = i + 1; j < n; j++)
        {
            double acc = 0.0;
            for (size_t e = 0; e < ds[i].values.size(); e++)
            {
                const double diff = ds[i].values[e] - ds[j].values[e];
                acc += diff * diff;
            }
            out[i][j] = out[j][i] = acc;
        }
    }
    return out;
}

std::vector<unsigned char> coord_median(const std::vector<TensorView> &tensors, NerlTensorType t)
{
    std::vector<Decoded> ds = decode_all(tensors, t, "coord_median");
    const size_t n = ds.size();
    const size_t mid = n / 2;
    std::vector<double> column(n);
    std::vector<double> result(ds[0].values.size());
    for (size_t e = 0; e < result.size(); e++)
    {
        for (size_t k = 0; k < n; k++) column[k] = ds[k].values[e];
        std::nth_element(column.begin(), column.begin() + mid, column.end());
        const double upper = column[mid];
        if (n % 2 == 1)
        {
            result[e] = upper;
        }
        else
        {
            // after nth_element every value left of mid is <= upper: the lower middle is their max
            const double lower = *std::max_element(column.begin(), column.begin() + mid);
            result[e] = 0.5 * (lower + upper);
        }
    }
    return encode(result, ds[0].dims, t);
}

std::vector<unsigned char> trimmed_mean(const std::vector<TensorView> &tensors, NerlTensorType t, size_t trim_k)
{
    if (tensors.empty()) throw CodecError("nerltensor trimmed_mean: empty tensor list");
    if (trim_k > (tensors.size() - 1) / 2) // 2 * trim_k >= N, written without overflow
        throw CodecError("nerltensor trimmed_mean: 2 * trim_k (trim_k = " + std::to_string(trim_k) +
                         ") must be smaller than the number of tensors (" + std::to_string(tensors.size()) + ")");
    std::vector<Decoded> ds = decode_all(tensors, t, "trimmed_mean");
    const size_t n = ds.size();
    const size_t kept = n - 2 * trim_k;
    std::vector<double> column(n);
    std::vector<double> result(ds[0].values.size());
    for (size_t e = 0; e < result.size(); e++)
    {
        for (size_t k = 0; k < n; k++) column[k] = ds[k].values[e];
        std::sort(column.begin(), column.end());
        double acc = 0.0;
        for (size_t k = trim_k; k < n - trim_k; k++) acc += column[k];
        result[e] = acc / static_cast<double>(kept);
    }
    return encode(result, ds[0].dims, t);
}

// Uniform double in (0, 1]: 53 random bits, never 0 so log() below is finite.
static double uniform_open0(std::mt19937_64 &rng)
{
    return (static_cast<double>(rng() >> 11) + 1.0) * (1.0 / 9007199254740992.0); // 2^-53
}

std::vector<unsigned char> gaussian_noise(const unsigned char *a, size_t alen, NerlTensorType t, double sigma, uint64_t seed)
{
    if (!(sigma >= 0.0) || !std::isfinite(sigma)) throw CodecError("nerltensor gaussian_noise: sigma must be finite and >= 0");
    Decoded d = decode(a, alen, t);
    // std::normal_distribution is implementation defined; Box-Muller over the
    // standard specified mt19937_64 stream gives the same noise on every platform.
    std::mt19937_64 rng(seed);
    const double two_pi = 6.283185307179586476925286766559;
    for (size_t i = 0; i < d.values.size(); i += 2)
    {
        const double u1 = uniform_open0(rng);
        const double u2 = uniform_open0(rng);
        const double r = std::sqrt(-2.0 * std::log(u1));
        d.values[i] += sigma * r * std::cos(two_pi * u2);
        if (i + 1 < d.values.size()) d.values[i + 1] += sigma * r * std::sin(two_pi * u2);
    }
    return encode(d.values, d.dims, t);
}

size_t int8_num_chunks(size_t num_elements, size_t chunk_size)
{
    if (chunk_size == 0) throw CodecError("nerltensor int8: chunk size must be positive");
    return (num_elements + chunk_size - 1) / chunk_size;
}

// quantize_int8 is implemented with the other compression codecs in NerlTensorCompression.cpp

std::vector<unsigned char> dequantize_int8(const unsigned char *scales, size_t scales_len, const unsigned char *data, size_t data_len,
                                           size_t chunk_size, const uint32_t dims[NERLTENSOR_DIMS], NerlTensorType out_t)
{
    for (int i = 0; i < NERLTENSOR_DIMS; i++)
        if (dims[i] == 0) throw CodecError("nerltensor dequantize_int8: dimension " + std::to_string(i) + " is zero");
    const size_t n = checked_num_elements(dims);
    if (n != data_len)
        throw CodecError("nerltensor dequantize_int8: data size " + std::to_string(data_len) + " does not match dims (" + std::to_string(n) +
                         " elements)");
    const size_t chunks = int8_num_chunks(data_len, chunk_size);
    if (scales_len != chunks * sizeof(float))
        throw CodecError("nerltensor dequantize_int8: expected " + std::to_string(chunks) + " float32 scales, got " +
                         std::to_string(scales_len) + " bytes");
    std::vector<double> values(data_len);
    for (size_t c = 0; c < chunks; c++)
    {
        const double scale = load_le<float>(scales + c * sizeof(float));
        const size_t begin = c * chunk_size;
        const size_t end = std::min(data_len, begin + chunk_size);
        for (size_t i = begin; i < end; i++) values[i] = static_cast<int8_t>(data[i]) * scale;
    }
    return encode(values, dims, out_t);
}

} // namespace nerltensor
