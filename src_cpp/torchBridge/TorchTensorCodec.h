/*****************************************************
 * Authors: David Leon
 *
 * TorchTensorCodec - NerlTensor binary <-> torch::Tensor.
 *
 * Decoding is zero-copy whenever possible: the returned tensor is a
 * torch::from_blob view over the NerlTensor binary (no allocation, no copy).
 * Such a view is only valid while the binary is alive - inside a NIF call that
 * is the duration of the call. Pass copy=true when the tensor must outlive it.
 * Views are never written to (all bridge operations create new tensors).
 *
 * Every NerlTensor type is supported, including the compact quantized wire
 * types (float16 -> kHalf, bfloat16 -> kBFloat16, uint8 -> kByte, int8 -> kChar).
 * Sizes and dims are validated by nerltensorCodec (read_dims).
 *
 * Encoding writes the 3 NerlTensor dims [X, Y, Z]; tensors of rank > 3 fold
 * their trailing dims into Z, rank < 3 is padded with 1.
 *
 * No Erlang dependency: usable from NIFs and from native tests.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <vector>

#include "torchDefinitions.h"

namespace nerlnet::torchbridge
{

struct DecodedNerlTensor
{
    TorchTensor tensor;                    // shape {X, Y} when Z == 1, else {X, Y, Z}
    NerlTensorType type{NerlTensorType::Float};
    std::array<uint32_t, nerltensor::NERLTENSOR_DIMS> dims{0, 0, 0};
    bool zero_copy{false};                 // tensor is a view over the input buffer
};

/**
 * Decodes a NerlTensor binary of type t.
 * Throws nerltensor::CodecError on a malformed binary (bad size / dims).
 * @param copy  force an owning tensor (otherwise zero-copy when the data is aligned)
 */
DecodedNerlTensor decode_nerltensor(const unsigned char *bin, size_t len, NerlTensorType t, bool copy = false);

/// NerlTensor dims [X, Y, Z] of a tensor shape (rank > 3 folds into Z).
std::array<uint32_t, nerltensor::NERLTENSOR_DIMS> nerltensor_dims_of(const TorchTensor &tensor);

/// Size in bytes of encode_nerltensor's output.
size_t encoded_nerltensor_size(const TorchTensor &tensor, NerlTensorType t);

/**
 * Encodes tensor (any device / dtype / layout) as a NerlTensor of type t into out
 * (encoded_nerltensor_size bytes). Floating -> integer types round to nearest and saturate.
 * Throws TorchBridgeError when a dim cannot be stored exactly in the header.
 */
void encode_nerltensor(const TorchTensor &tensor, NerlTensorType t, unsigned char *out);
std::vector<unsigned char> encode_nerltensor(const TorchTensor &tensor, NerlTensorType t);

/**
 * Wire shape for a flat vector of n elements, e.g. a model's weights.
 * Legacy float headers store dims as float32 (exact up to 2^24), so long vectors
 * are folded into {X, Y} with X * Y == n. Throws when no exact folding exists.
 */
std::vector<int64_t> wire_shape_for_flat(int64_t n, NerlTensorType t);

} // namespace nerlnet::torchbridge
