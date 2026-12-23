/*****************************************************
 * Authors: David Leon
 *
 * OnnxTensorCodec - implementation (see OnnxTensorCodec.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxTensorCodec.h"

#include <cmath>
#include <limits>
#include <sstream>

#include "OnnxModelProto.h"

namespace nerlnet::onnxbridge
{
namespace
{

/// Largest dim that a NerlTensor header of type t stores exactly.
int64_t max_exact_dim(NerlTensorType t)
{
    switch (t)
    {
        case NerlTensorType::Float: return int64_t(1) << 24;  // float32 mantissa
        case NerlTensorType::Double: return int64_t(1) << 53; // float64 mantissa
        case NerlTensorType::Int32: return std::numeric_limits<int32_t>::max();
        case NerlTensorType::Int16: return std::numeric_limits<int16_t>::max();
        default: return std::numeric_limits<uint32_t>::max(); // compact: uint32 dims
    }
}

/// Reads element i of a NerlTensor data block as double.
inline double load_element(const unsigned char *src, NerlTensorType t, size_t i)
{
    switch (t)
    {
        case NerlTensorType::Float: return nerltensor::load_le<float>(src + i * 4);
        case NerlTensorType::Double: return nerltensor::load_le<double>(src + i * 8);
        case NerlTensorType::Int32: return nerltensor::load_le<int32_t>(src + i * 4);
        case NerlTensorType::Int16: return nerltensor::load_le<int16_t>(src + i * 2);
        case NerlTensorType::Float16: return nerltensor::half_to_float(nerltensor::load_le<uint16_t>(src + i * 2));
        case NerlTensorType::BFloat16: return nerltensor::bfloat16_to_float(nerltensor::load_le<uint16_t>(src + i * 2));
        case NerlTensorType::UInt8: return src[i];
        case NerlTensorType::Int8: return static_cast<int8_t>(src[i]);
    }
    return 0.0;
}

template <typename Int>
inline Int saturate(double v)
{
    if (std::isnan(v)) return 0;
    const double r = std::nearbyint(v);
    if (r <= static_cast<double>(std::numeric_limits<Int>::lowest())) return std::numeric_limits<Int>::lowest();
    if (r >= static_cast<double>(std::numeric_limits<Int>::max())) return std::numeric_limits<Int>::max();
    return static_cast<Int>(r);
}

inline void store_element(unsigned char *dst, int32_t dst_type, size_t i, double v)
{
    switch (dst_type)
    {
        case onnx_dtype::FLOAT: nerltensor::store_le<float>(dst + i * 4, static_cast<float>(v)); break;
        case onnx_dtype::DOUBLE: nerltensor::store_le<double>(dst + i * 8, v); break;
        case onnx_dtype::FLOAT16: nerltensor::store_le<uint16_t>(dst + i * 2, nerltensor::float_to_half(static_cast<float>(v))); break;
        case onnx_dtype::BFLOAT16:
            nerltensor::store_le<uint16_t>(dst + i * 2, nerltensor::float_to_bfloat16(static_cast<float>(v)));
            break;
        case onnx_dtype::UINT8: dst[i] = saturate<uint8_t>(v); break;
        case onnx_dtype::INT8: dst[i] = static_cast<unsigned char>(saturate<int8_t>(v)); break;
        case onnx_dtype::UINT16: nerltensor::store_le<uint16_t>(dst + i * 2, saturate<uint16_t>(v)); break;
        case onnx_dtype::INT16: nerltensor::store_le<int16_t>(dst + i * 2, saturate<int16_t>(v)); break;
        case onnx_dtype::INT32: nerltensor::store_le<int32_t>(dst + i * 4, saturate<int32_t>(v)); break;
        case onnx_dtype::UINT32: nerltensor::store_le<uint32_t>(dst + i * 4, saturate<uint32_t>(v)); break;
        case onnx_dtype::INT64: nerltensor::store_le<int64_t>(dst + i * 8, saturate<int64_t>(v)); break;
        case onnx_dtype::UINT64: nerltensor::store_le<uint64_t>(dst + i * 8, saturate<uint64_t>(v)); break;
        case onnx_dtype::BOOL: dst[i] = v != 0.0 ? 1 : 0; break;
        default: throw OnnxBridgeError("unsupported model input element type " + onnx_dtype_name(dst_type));
    }
}

template <typename T>
void copy_as_floats(const T *src, size_t n, std::vector<float> &out)
{
    out.resize(n);
    for (size_t i = 0; i < n; i++) out[i] = static_cast<float>(src[i]);
}

} // namespace

Shape NerlTensorView::shape() const
{
    Shape s = {static_cast<int64_t>(dims[0]), static_cast<int64_t>(dims[1])};
    if (dims[2] != 1) s.push_back(static_cast<int64_t>(dims[2]));
    return s;
}

NerlTensorView view_nerltensor(const unsigned char *bin, size_t len, NerlTensorType type)
{
    NerlTensorView view;
    uint32_t dims[nerltensor::NERLTENSOR_DIMS];
    try
    {
        nerltensor::read_dims(bin, len, type, dims);
    }
    catch (const nerltensor::CodecError &e)
    {
        throw OnnxBridgeError(std::string("bad NerlTensor: ") + e.what());
    }
    view.type = type;
    view.dims = {dims[0], dims[1], dims[2]};
    view.num_elements = static_cast<size_t>(dims[0]) * dims[1] * dims[2];
    view.data = bin + nerltensor::nerltensor_header_size(type);
    return view;
}

int32_t onnx_type_of(NerlTensorType type)
{
    switch (type)
    {
        case NerlTensorType::Float: return onnx_dtype::FLOAT;
        case NerlTensorType::Double: return onnx_dtype::DOUBLE;
        case NerlTensorType::Int32: return onnx_dtype::INT32;
        case NerlTensorType::Int16: return onnx_dtype::INT16;
        case NerlTensorType::Float16: return onnx_dtype::FLOAT16;
        case NerlTensorType::BFloat16: return onnx_dtype::BFLOAT16;
        case NerlTensorType::UInt8: return onnx_dtype::UINT8;
        case NerlTensorType::Int8: return onnx_dtype::INT8;
    }
    return onnx_dtype::UNDEFINED;
}

void convert_elements(const unsigned char *src, NerlTensorType src_type, size_t count, int32_t dst_type, double scale,
                      unsigned char *dst)
{
    const bool scaled = scale != 1.0 && !nerltensor::tensor_type_is_float(src_type) && onnx_dtype_is_floating(dst_type);
    // Fast paths: float32 -> float32 / float16, float16 -> float32.
    if (!scaled && src_type == NerlTensorType::Float && dst_type == onnx_dtype::FLOAT)
    {
        std::memcpy(dst, src, count * sizeof(float));
        return;
    }
    if (!scaled && onnx_type_of(src_type) == dst_type)
    {
        std::memcpy(dst, src, count * nerltensor::tensor_type_size(src_type));
        return;
    }
    for (size_t i = 0; i < count; i++)
    {
        double v = load_element(src, src_type, i);
        if (scaled) v *= scale;
        store_element(dst, dst_type, i, v);
    }
}

std::vector<float> tensor_to_floats(const Ort::Value &value, Shape &shape)
{
    if (!value.IsTensor()) throw OnnxBridgeError("model output is not a tensor");
    const Ort::TensorTypeAndShapeInfo info = value.GetTensorTypeAndShapeInfo();
    shape = info.GetShape();
    const size_t n = info.GetElementCount();
    const auto type = static_cast<int32_t>(info.GetElementType());
    const void *raw = value.GetTensorRawData();
    std::vector<float> out;
    switch (type)
    {
        case onnx_dtype::FLOAT: copy_as_floats(static_cast<const float *>(raw), n, out); break;
        case onnx_dtype::DOUBLE: copy_as_floats(static_cast<const double *>(raw), n, out); break;
        case onnx_dtype::INT64: copy_as_floats(static_cast<const int64_t *>(raw), n, out); break;
        case onnx_dtype::INT32: copy_as_floats(static_cast<const int32_t *>(raw), n, out); break;
        case onnx_dtype::INT16: copy_as_floats(static_cast<const int16_t *>(raw), n, out); break;
        case onnx_dtype::UINT8: copy_as_floats(static_cast<const uint8_t *>(raw), n, out); break;
        case onnx_dtype::INT8: copy_as_floats(static_cast<const int8_t *>(raw), n, out); break;
        case onnx_dtype::BOOL: copy_as_floats(static_cast<const uint8_t *>(raw), n, out); break;
        case onnx_dtype::FLOAT16:
        case onnx_dtype::BFLOAT16:
        {
            const auto *bits = static_cast<const uint16_t *>(raw);
            out.resize(n);
            for (size_t i = 0; i < n; i++)
            {
                out[i] = type == onnx_dtype::FLOAT16 ? nerltensor::half_to_float(bits[i]) : nerltensor::bfloat16_to_float(bits[i]);
            }
            break;
        }
        default: throw OnnxBridgeError("unsupported model output element type " + onnx_dtype_name(type));
    }
    return out;
}

NerlDims nerltensor_dims_of(const Shape &shape)
{
    int64_t dims[nerltensor::NERLTENSOR_DIMS] = {1, 1, 1};
    for (size_t i = 0; i < shape.size(); i++)
    {
        const size_t slot = i < nerltensor::NERLTENSOR_DIMS ? i : nerltensor::NERLTENSOR_DIMS - 1;
        dims[slot] = i < nerltensor::NERLTENSOR_DIMS ? shape[i] : dims[slot] * shape[i];
    }
    NerlDims out{};
    for (int i = 0; i < nerltensor::NERLTENSOR_DIMS; i++)
    {
        if (dims[i] <= 0 || dims[i] > std::numeric_limits<uint32_t>::max())
        {
            throw OnnxBridgeError("tensor dim " + std::to_string(dims[i]) + " cannot be encoded as a NerlTensor dim");
        }
        out[i] = static_cast<uint32_t>(dims[i]);
    }
    return out;
}

size_t encoded_size(size_t n, NerlTensorType t)
{
    return nerltensor::nerltensor_binary_size(t, n);
}

void encode_floats(const float *data, size_t n, const NerlDims &dims, NerlTensorType t, unsigned char *out)
{
    if (static_cast<size_t>(dims[0]) * dims[1] * dims[2] != n) throw OnnxBridgeError("NerlTensor dims do not match the data size");
    const int64_t limit = max_exact_dim(t);
    for (uint32_t d : dims)
    {
        if (static_cast<int64_t>(d) > limit)
        {
            std::ostringstream oss;
            oss << "dim " << d << " cannot be stored exactly in a " << nerltensor::tensor_type_name(t) << " NerlTensor header (max "
                << limit << ")";
            throw OnnxBridgeError(oss.str());
        }
    }
    // The codec converts the data (rounding / saturation) and writes dims [X, Y*Z, 1]; the header is then rewritten.
    nerltensor::encode_nerltensor(data, dims[0], static_cast<size_t>(dims[1]) * dims[2], t, out);
    const size_t esize = nerltensor::tensor_type_size(t);
    for (int i = 0; i < nerltensor::NERLTENSOR_DIMS; i++)
    {
        switch (t)
        {
            case NerlTensorType::Float: nerltensor::store_le<float>(out + i * esize, static_cast<float>(dims[i])); break;
            case NerlTensorType::Double: nerltensor::store_le<double>(out + i * esize, static_cast<double>(dims[i])); break;
            case NerlTensorType::Int32: nerltensor::store_le<int32_t>(out + i * esize, static_cast<int32_t>(dims[i])); break;
            case NerlTensorType::Int16: nerltensor::store_le<int16_t>(out + i * esize, static_cast<int16_t>(dims[i])); break;
            default: nerltensor::store_le<uint32_t>(out + i * sizeof(uint32_t), dims[i]); break;
        }
    }
}

Shape wire_shape_for_flat(size_t n, NerlTensorType t)
{
    if (n == 0) throw OnnxBridgeError("cannot encode an empty vector as a NerlTensor");
    const auto count = static_cast<int64_t>(n);
    const int64_t limit = max_exact_dim(t);
    if (count <= limit) return {count};
    for (auto x = static_cast<int64_t>(std::sqrt(static_cast<double>(count))); x >= 2; x--)
    {
        if (count % x == 0 && count / x <= limit) return {count / x, x};
    }
    throw OnnxBridgeError("vector of " + std::to_string(n) + " elements cannot be encoded exactly as a " +
                          nerltensor::tensor_type_name(t) + " NerlTensor");
}

} // namespace nerlnet::onnxbridge
