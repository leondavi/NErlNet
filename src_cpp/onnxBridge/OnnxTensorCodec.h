/*****************************************************
 * Authors: David Leon
 *
 * OnnxTensorCodec - NerlTensor <-> ONNX Runtime tensors.
 *
 * Decoding never copies the NerlTensor binary: a NerlTensorView points into it
 * (validated by nerltensorCodec's read_dims). Elements are converted straight
 * into the buffer of the model's declared input type:
 *
 *   NerlTensor type   ONNX element type      NerlTensor type   ONNX element type
 *   float             FLOAT                  float16           FLOAT16
 *   double            DOUBLE                 bfloat16          BFLOAT16
 *   int32             INT32                  uint8             UINT8
 *   int16             INT16                  int8              INT8
 *
 * Any NerlTensor type can feed any numeric model input: integer batches feeding
 * a floating input are multiplied by input_scale (e.g. 1/255 for uint8 images);
 * floating values written to integer inputs are rounded and saturated.
 *
 * Encoding writes the 3 NerlTensor dims [X, Y, Z]: rank < 3 is padded with 1,
 * rank > 3 folds the trailing dims into Z (same rule as the torch bridge).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <array>
#include <cstdint>
#include <vector>

#include <onnxruntime_cxx_api.h>

#include "onnxDefinitions.h"

namespace nerlnet::onnxbridge
{

using NerlDims = std::array<uint32_t, nerltensor::NERLTENSOR_DIMS>;

/// Zero-copy view of an encoded NerlTensor.
struct NerlTensorView
{
    const unsigned char *data{nullptr}; // first element (after the header)
    size_t num_elements{0};
    NerlTensorType type{NerlTensorType::Float};
    NerlDims dims{0, 0, 0};

    size_t rows() const { return dims[0]; }
    /// {X, Y} when Z == 1, else {X, Y, Z}.
    Shape shape() const;
};

/// Validates the header and size (throws OnnxBridgeError) and returns a view.
NerlTensorView view_nerltensor(const unsigned char *bin, size_t len, NerlTensorType type);

/// ONNX element type of a NerlTensor type (table above).
int32_t onnx_type_of(NerlTensorType type);

/// Converts `count` elements of src (NerlTensor element type) into dst (ONNX element type dst_type).
/// scale multiplies integer sources written to floating destinations.
void convert_elements(const unsigned char *src, NerlTensorType src_type, size_t count, int32_t dst_type, double scale,
                      unsigned char *dst);

/// Float32 copy of a CPU tensor (float, float16, bfloat16, double and integer types).
std::vector<float> tensor_to_floats(const Ort::Value &value, Shape &shape);

/// NerlTensor dims of a tensor shape (rank > 3 folds into Z, rank < 3 padded with 1).
NerlDims nerltensor_dims_of(const Shape &shape);

/// Bytes of an encoded NerlTensor of type t with n elements.
size_t encoded_size(size_t n, NerlTensorType t);

/// Encodes n floats with dims as a NerlTensor of type t into out (encoded_size bytes).
/// Throws OnnxBridgeError when a dim cannot be stored exactly in the header.
void encode_floats(const float *data, size_t n, const NerlDims &dims, NerlTensorType t, unsigned char *out);

/// Shape a flat vector of n values is sent with ({n}, or {n / x, x} when n exceeds the
/// header limit of t, e.g. 2^24 for float). Throws OnnxBridgeError if no exact shape exists.
Shape wire_shape_for_flat(size_t n, NerlTensorType t);

} // namespace nerlnet::onnxbridge
