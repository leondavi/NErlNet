/*****************************************************
 * Authors: David Leon
 *
 * OnnxModelProto - a small, dependency free reader of .onnx files
 * (ModelProto protobuf wire format).
 *
 * ONNX Runtime's public API does not expose a model's initializers, its opset
 * or the element types of a training model's inputs. This reader extracts just
 * that, without linking protobuf / onnx:
 *   - ir_version, opset imports, producer
 *   - graph inputs / outputs: name, element type, dims (-1 = dynamic) and dim names
 *   - initializers: name, data type, dims and (optionally) their values as float32
 *     (raw_data or typed *_data fields; FLOAT, FLOAT16, BFLOAT16, DOUBLE)
 *
 * Initializers are the weights of an inference model: get/set weights of
 * inference-only workers (federated learning) read them here, and
 * replace_initializer_data() writes new values into the serialized model, which
 * is then reloaded by ONNX Runtime (and can be saved as a regular .onnx file).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstdint>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

#include "onnxDefinitions.h"

namespace nerlnet::onnxbridge
{

/// ONNX TensorProto.DataType values (identical to ONNXTensorElementDataType).
namespace onnx_dtype
{
inline constexpr int32_t UNDEFINED = 0;
inline constexpr int32_t FLOAT = 1;
inline constexpr int32_t UINT8 = 2;
inline constexpr int32_t INT8 = 3;
inline constexpr int32_t UINT16 = 4;
inline constexpr int32_t INT16 = 5;
inline constexpr int32_t INT32 = 6;
inline constexpr int32_t INT64 = 7;
inline constexpr int32_t STRING = 8;
inline constexpr int32_t BOOL = 9;
inline constexpr int32_t FLOAT16 = 10;
inline constexpr int32_t DOUBLE = 11;
inline constexpr int32_t UINT32 = 12;
inline constexpr int32_t UINT64 = 13;
inline constexpr int32_t BFLOAT16 = 16;
} // namespace onnx_dtype

/// Name of an ONNX element type ("float", "float16", "int64", ...).
std::string onnx_dtype_name(int32_t dtype);
/// FLOAT, FLOAT16, BFLOAT16 or DOUBLE.
bool onnx_dtype_is_floating(int32_t dtype);
/// Bytes per element (0 for STRING / unknown).
size_t onnx_dtype_size(int32_t dtype);

struct OnnxValueInfo
{
    std::string name;
    int32_t elem_type{onnx_dtype::UNDEFINED}; // UNDEFINED for non tensor values
    Shape dims;                               // -1 = dynamic / unknown
    std::vector<std::string> dim_params;      // symbolic dim names ("" when fixed)
    bool has_shape{false};
};

struct OnnxInitializer
{
    std::string name;
    int32_t data_type{onnx_dtype::UNDEFINED};
    Shape dims;
    size_t num_elements{0};
    bool external{false};       // stored in an external data file (not supported for weights)
    std::vector<float> values;  // float32 copy (floating initializers, when values were requested)
};

struct OnnxModelInfo
{
    int64_t ir_version{0};
    std::vector<std::pair<std::string, int64_t>> opsets; // (domain, version), "" = ai.onnx
    std::string producer_name;
    std::string producer_version;
    std::string graph_name;
    std::vector<OnnxValueInfo> inputs;  // graph inputs that are not initializers
    std::vector<OnnxValueInfo> outputs;
    std::vector<OnnxInitializer> initializers;

    /// Default domain opset version (0 when absent).
    int64_t default_opset() const;
    /// Total elements of the floating point initializers.
    size_t floating_initializer_elements() const;
};

/// Reads a .onnx file. With load_values the floating initializers' values are
/// decoded to float32. Throws OnnxBridgeError on I/O or format errors.
OnnxModelInfo read_onnx_model(const std::string &path, bool load_values);

/// Same, from an in-memory serialized ModelProto.
OnnxModelInfo parse_onnx_model(const unsigned char *data, size_t size, bool load_values);

/// Reads a whole file. Throws OnnxBridgeError.
std::vector<unsigned char> read_file_bytes(const std::string &path);

/**
 * Copy of a serialized ModelProto where the data of the named initializers is
 * replaced by raw_by_name[name] (little endian bytes in the initializer's own
 * data type, stored as raw_data). Every other byte of the model is kept as is.
 * Throws OnnxBridgeError if a name is not an initializer of the main graph.
 */
std::vector<unsigned char> replace_initializer_data(const unsigned char *data, size_t size,
                                                    const std::unordered_map<std::string, std::vector<unsigned char>> &raw_by_name);

} // namespace nerlnet::onnxbridge
