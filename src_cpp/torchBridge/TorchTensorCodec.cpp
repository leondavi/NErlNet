/*****************************************************
 * Authors: David Leon
 *
 * TorchTensorCodec - implementation (see TorchTensorCodec.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchTensorCodec.h"

#include <cmath>
#include <cstring>
#include <limits>
#include <sstream>

namespace nerlnet::torchbridge
{
namespace
{

/// Largest dim that a legacy header of type t stores exactly.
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

void write_header(const std::array<uint32_t, nerltensor::NERLTENSOR_DIMS> &dims, NerlTensorType t, unsigned char *out)
{
    const int64_t limit = max_exact_dim(t);
    for (int i = 0; i < nerltensor::NERLTENSOR_DIMS; i++)
    {
        if (static_cast<int64_t>(dims[i]) > limit)
        {
            std::ostringstream oss;
            oss << "dim " << dims[i] << " cannot be stored exactly in a " << nerltensor::tensor_type_name(t)
                << " NerlTensor header (max " << limit << ")";
            throw TorchBridgeError(oss.str());
        }
    }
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

/// Prepares the data of tensor for the wire: CPU, contiguous, dtype of t (rounded + saturated for ints).
TorchTensor to_wire_data(const TorchTensor &tensor, NerlTensorType t)
{
    const c10::ScalarType target = torch_dtype_of(t);
    TorchTensor data = tensor.detach();
    if (!data.device().is_cpu())
    {
        data = data.to(torch::kCPU);
    }
    if (data.scalar_type() != target)
    {
        const bool target_is_int = !c10::isFloatingType(target);
        if (target_is_int && data.is_floating_point())
        {
            double lo = 0.0, hi = 0.0;
            switch (target)
            {
                case torch::kByte: lo = 0; hi = 255; break;
                case torch::kChar: lo = -128; hi = 127; break;
                case torch::kShort: lo = std::numeric_limits<int16_t>::min(); hi = std::numeric_limits<int16_t>::max(); break;
                default: lo = std::numeric_limits<int32_t>::min(); hi = std::numeric_limits<int32_t>::max(); break;
            }
            data = data.to(torch::kDouble).round().clamp(lo, hi);
        }
        data = data.to(target);
    }
    return data.contiguous();
}

} // namespace

DecodedNerlTensor decode_nerltensor(const unsigned char *bin, size_t len, NerlTensorType t, bool copy)
{
    DecodedNerlTensor result;
    result.type = t;
    uint32_t dims[nerltensor::NERLTENSOR_DIMS];
    nerltensor::read_dims(bin, len, t, dims); // validates positive dims and binary size
    for (int i = 0; i < nerltensor::NERLTENSOR_DIMS; i++)
    {
        result.dims[i] = dims[i];
    }

    std::vector<int64_t> shape = {static_cast<int64_t>(dims[0]), static_cast<int64_t>(dims[1])};
    if (dims[2] != 1)
    {
        shape.push_back(static_cast<int64_t>(dims[2]));
    }

    const c10::ScalarType dtype = torch_dtype_of(t);
    const size_t esize = nerltensor::tensor_type_size(t);
    const unsigned char *data = bin + nerltensor::nerltensor_header_size(t);
    const bool aligned = (reinterpret_cast<uintptr_t>(data) % esize) == 0;
    const auto options = torch::TensorOptions().dtype(dtype).device(torch::kCPU);

    if (!copy && aligned)
    {
        // Zero-copy view. from_blob takes a non-const pointer; the view is treated as read-only.
        result.tensor = torch::from_blob(const_cast<unsigned char *>(data), shape, options);
        result.zero_copy = true;
    }
    else
    {
        result.tensor = torch::empty(shape, options);
        std::memcpy(result.tensor.data_ptr(), data, static_cast<size_t>(result.tensor.numel()) * esize);
    }
    return result;
}

std::array<uint32_t, nerltensor::NERLTENSOR_DIMS> nerltensor_dims_of(const TorchTensor &tensor)
{
    std::array<int64_t, nerltensor::NERLTENSOR_DIMS> dims{1, 1, 1};
    const auto sizes = tensor.sizes();
    for (size_t i = 0; i < sizes.size(); i++)
    {
        const size_t slot = std::min<size_t>(i, nerltensor::NERLTENSOR_DIMS - 1); // fold rank > 3 into Z
        dims[slot] = (i < nerltensor::NERLTENSOR_DIMS) ? sizes[i] : dims[slot] * sizes[i];
    }
    std::array<uint32_t, nerltensor::NERLTENSOR_DIMS> out{};
    for (int i = 0; i < nerltensor::NERLTENSOR_DIMS; i++)
    {
        if (dims[i] <= 0 || dims[i] > std::numeric_limits<uint32_t>::max())
        {
            throw TorchBridgeError("cannot encode a tensor with shape " + c10::str(tensor.sizes()) +
                                   " as a NerlTensor (empty or too large dims)");
        }
        out[i] = static_cast<uint32_t>(dims[i]);
    }
    return out;
}

size_t encoded_nerltensor_size(const TorchTensor &tensor, NerlTensorType t)
{
    return nerltensor::nerltensor_binary_size(t, static_cast<size_t>(tensor.numel()));
}

void encode_nerltensor(const TorchTensor &tensor, NerlTensorType t, unsigned char *out)
{
    const auto dims = nerltensor_dims_of(tensor);
    write_header(dims, t, out);
    const TorchTensor data = to_wire_data(tensor, t);
    const size_t bytes = static_cast<size_t>(data.numel()) * nerltensor::tensor_type_size(t);
    if (bytes > 0)
    {
        std::memcpy(out + nerltensor::nerltensor_header_size(t), data.data_ptr(), bytes);
    }
}

std::vector<unsigned char> encode_nerltensor(const TorchTensor &tensor, NerlTensorType t)
{
    std::vector<unsigned char> out(encoded_nerltensor_size(tensor, t));
    encode_nerltensor(tensor, t, out.data());
    return out;
}

std::vector<int64_t> wire_shape_for_flat(int64_t n, NerlTensorType t)
{
    if (n <= 0)
    {
        throw TorchBridgeError("cannot encode an empty vector as a NerlTensor");
    }
    const int64_t limit = max_exact_dim(t);
    if (n <= limit)
    {
        return {n};
    }
    // Fold into X * Y with both dims exactly representable; prefer a near-square shape.
    for (int64_t x = static_cast<int64_t>(std::sqrt(static_cast<double>(n))); x >= 2; x--)
    {
        if (n % x == 0 && n / x <= limit)
        {
            return {n / x, x};
        }
    }
    throw TorchBridgeError("vector of " + std::to_string(n) + " elements cannot be encoded exactly as a " +
                           nerltensor::tensor_type_name(t) + " NerlTensor");
}

} // namespace nerlnet::torchbridge
