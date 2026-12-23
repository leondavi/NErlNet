/*****************************************************
 * Authors: David Leon
 *
 * OnnxSession - implementation (see OnnxSession.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxSession.h"

#include <cmath>
#include <cstring>
#include <fstream>
#include <sstream>
#include <unordered_map>

#include <Logger.h>

#include "OnnxExecutionProvider.h"
#include "OnnxRuntimeEnv.h"
#include "OnnxTensorCodec.h"

namespace nerlnet::onnxbridge
{
namespace
{

std::string shape_str(const Shape &shape)
{
    std::ostringstream oss;
    oss << "[";
    for (size_t i = 0; i < shape.size(); i++) oss << (i ? ", " : "") << shape[i];
    oss << "]";
    return oss.str();
}

OnnxIoInfo io_info(const std::string &name, const Ort::TypeInfo &type)
{
    OnnxIoInfo info;
    info.name = name;
    if (type.GetONNXType() != ONNX_TYPE_TENSOR) throw OnnxBridgeError("model input/output '" + name + "' is not a tensor");
    const auto tensor = type.GetTensorTypeAndShapeInfo();
    info.elem_type = static_cast<int32_t>(tensor.GetElementType());
    info.dims = tensor.GetShape();
    for (auto &d : info.dims)
    {
        if (d <= 0) d = -1;
    }
    return info;
}

size_t product_from(const Shape &shape, size_t from)
{
    size_t total = 1;
    for (size_t i = from; i < shape.size(); i++) total *= static_cast<size_t>(shape[i]);
    return total;
}

} // namespace

OnnxSession::OnnxSession(const std::string &path, const OnnxTrainConfig &config)
    : OnnxSession(read_file_bytes(path), path, config)
{
}

OnnxSession::OnnxSession(std::vector<unsigned char> bytes, std::string origin, const OnnxTrainConfig &config)
    : _origin(std::move(origin)),
      _config(config),
      _bytes(std::move(bytes)),
      _cpu_memory(Ort::MemoryInfo::CreateCpu(OrtArenaAllocator, OrtMemTypeDefault))
{
    // Weights stored in external data files are resolved relative to the model file:
    // such models are loaded from their path (and their weights cannot be replaced).
    try
    {
        load_layout();
    }
    catch (const OnnxBridgeError &e)
    {
        throw OnnxBridgeError("cannot load ONNX model '" + _origin + "': " + e.what());
    }
    for (const auto &init : _layout->initializers)
    {
        if (init.external) _external_data = true;
    }
    create_session();
    describe_io();
}

void OnnxSession::create_session()
{
    std::string selected;
    Ort::SessionOptions options = make_session_options(_config, false, selected);
    auto make = [&](const Ort::SessionOptions &opts) {
        return _external_data ? std::make_unique<Ort::Session>(ort_env(), _origin.c_str(), opts)
                              : std::make_unique<Ort::Session>(ort_env(), _bytes.data(), _bytes.size(), opts);
    };
    try
    {
        _session = make(options);
    }
    catch (const Ort::Exception &e)
    {
        if (selected == "cpu") throw OnnxBridgeError("cannot load ONNX model '" + _origin + "': " + e.what());
        LogWarning << "[onnxBridge] session creation with execution provider '" << selected << "' failed (" << e.what()
                   << ") - retrying on cpu" << std::endl;
        Ort::SessionOptions cpu_options = make_session_options(_config, true, selected);
        try
        {
            _session = make(cpu_options);
        }
        catch (const Ort::Exception &e2)
        {
            throw OnnxBridgeError("cannot load ONNX model '" + _origin + "': " + e2.what());
        }
    }
    _execution_provider = selected;
}

void OnnxSession::describe_io()
{
    Ort::AllocatorWithDefaultOptions allocator;
    const size_t num_inputs = _session->GetInputCount();
    const size_t num_outputs = _session->GetOutputCount();
    if (num_inputs == 0 || num_outputs == 0) throw OnnxBridgeError("ONNX model '" + _origin + "' has no inputs or no outputs");

    std::vector<OnnxIoInfo> inputs, outputs;
    for (size_t i = 0; i < num_inputs; i++)
    {
        inputs.push_back(io_info(_session->GetInputNameAllocated(i, allocator).get(), _session->GetInputTypeInfo(i)));
    }
    for (size_t i = 0; i < num_outputs; i++)
    {
        outputs.push_back(io_info(_session->GetOutputNameAllocated(i, allocator).get(), _session->GetOutputTypeInfo(i)));
    }

    auto pick = [&](const std::vector<OnnxIoInfo> &all, const std::string &wanted, const char *what) -> OnnxIoInfo {
        if (wanted.empty()) return all.front();
        std::string names;
        for (const auto &io : all)
        {
            if (io.name == wanted) return io;
            names += (names.empty() ? "" : ", ") + io.name;
        }
        throw OnnxBridgeError(std::string("ONNX model '") + _origin + "' has no " + what + " named '" + wanted + "' (has: " + names + ")");
    };
    _input = pick(inputs, _config.input_name, "input");
    _output = pick(outputs, _config.output_name, "output");
    if (inputs.size() > 1)
    {
        throw OnnxBridgeError("ONNX model '" + _origin + "' has " + std::to_string(inputs.size()) +
                              " inputs; Nerlnet ONNX workers feed a single input tensor");
    }
    if (onnx_dtype_size(_input.elem_type) == 0)
    {
        throw OnnxBridgeError("ONNX model input '" + _input.name + "' has unsupported element type " + onnx_dtype_name(_input.elem_type));
    }
}

OnnxRunResult OnnxSession::run(const void *data, const Shape &shape)
{
    if (shape.empty() || shape[0] <= 0) throw OnnxBridgeError("input shape " + shape_str(shape) + " has no batch rows");
    const size_t esize = onnx_dtype_size(_input.elem_type);
    const auto rows = static_cast<size_t>(shape[0]);
    const size_t row_elems = product_from(shape, 1);
    const int64_t fixed_batch = _input.dims.empty() ? -1 : _input.dims[0];
    const size_t chunk = (fixed_batch > 0 && static_cast<size_t>(fixed_batch) != rows) ? static_cast<size_t>(fixed_batch) : rows;

    OnnxRunResult result;
    std::vector<unsigned char> padded; // last partial chunk of a fixed batch model
    for (size_t start = 0; start < rows; start += chunk)
    {
        const size_t len = std::min(chunk, rows - start);
        const auto *src = static_cast<const unsigned char *>(data) + start * row_elems * esize;
        void *chunk_data = const_cast<unsigned char *>(src); // ONNX Runtime never writes inputs
        if (len < chunk)
        {
            padded.assign(chunk * row_elems * esize, 0);
            std::memcpy(padded.data(), src, len * row_elems * esize);
            chunk_data = padded.data();
        }
        Shape chunk_shape = shape;
        chunk_shape[0] = static_cast<int64_t>(chunk);

        Ort::Value input = Ort::Value::CreateTensor(_cpu_memory, chunk_data, chunk * row_elems * esize, chunk_shape.data(),
                                                    chunk_shape.size(), static_cast<ONNXTensorElementDataType>(_input.elem_type));
        Ort::IoBinding binding(*_session);
        binding.BindInput(_input.name.c_str(), input);
        binding.BindOutput(_output.name.c_str(), _cpu_memory);
        try
        {
            _session->Run(Ort::RunOptions{nullptr}, binding);
        }
        catch (const Ort::Exception &e)
        {
            throw OnnxBridgeError("inference failed for input shape " + shape_str(chunk_shape) + " (model input '" + _input.name +
                                  "' " + onnx_dtype_name(_input.elem_type) + shape_str(_input.dims) + "): " + e.what());
        }
        std::vector<Ort::Value> outputs = binding.GetOutputValues();
        Shape out_shape;
        std::vector<float> values = tensor_to_floats(outputs.at(0), out_shape);
        if (len < chunk || chunk != rows)
        {
            // Batch first output: keep the rows of this chunk.
            if (out_shape.empty() || out_shape[0] != static_cast<int64_t>(chunk))
            {
                throw OnnxBridgeError("model output shape " + shape_str(out_shape) + " is not batch first (fixed batch " +
                                      std::to_string(chunk) + ")");
            }
            values.resize(len * product_from(out_shape, 1));
            out_shape[0] = static_cast<int64_t>(len);
        }
        if (result.shape.empty())
        {
            result.shape = out_shape;
        }
        else
        {
            result.shape[0] += out_shape[0];
        }
        result.values.insert(result.values.end(), values.begin(), values.end());
    }
    return result;
}

void OnnxSession::load_layout()
{
    if (!_layout) _layout = parse_onnx_model(_bytes.data(), _bytes.size(), false);
}

const OnnxModelInfo &OnnxSession::model_info()
{
    load_layout();
    return *_layout;
}

size_t OnnxSession::weights_count()
{
    load_layout();
    return _layout->floating_initializer_elements();
}

std::vector<float> OnnxSession::get_weights()
{
    if (_weights_cache) return *_weights_cache;
    const OnnxModelInfo info = parse_onnx_model(_bytes.data(), _bytes.size(), true);
    std::vector<float> flat;
    flat.reserve(info.floating_initializer_elements());
    for (const auto &init : info.initializers)
    {
        if (!onnx_dtype_is_floating(init.data_type)) continue;
        if (init.external)
        {
            throw OnnxBridgeError("initializer '" + init.name + "' uses external data, which the weights exchange does not support");
        }
        flat.insert(flat.end(), init.values.begin(), init.values.end());
    }
    _weights_cache = flat;
    return flat;
}

void OnnxSession::set_weights(const float *values, size_t n)
{
    load_layout();
    const size_t expected = _layout->floating_initializer_elements();
    if (n != expected)
    {
        throw OnnxBridgeError("set_weights: got " + std::to_string(n) + " values, the model has " + std::to_string(expected) +
                              " floating point initializer elements");
    }
    for (size_t i = 0; i < n; i++)
    {
        if (!std::isfinite(values[i])) throw OnnxBridgeError("set_weights: value " + std::to_string(i) + " is not finite");
    }
    std::unordered_map<std::string, std::vector<unsigned char>> raw_by_name;
    size_t offset = 0;
    for (const auto &init : _layout->initializers)
    {
        if (!onnx_dtype_is_floating(init.data_type)) continue;
        if (init.external)
        {
            throw OnnxBridgeError("initializer '" + init.name + "' uses external data, which the weights exchange does not support");
        }
        std::vector<unsigned char> raw(init.num_elements * onnx_dtype_size(init.data_type));
        for (size_t i = 0; i < init.num_elements; i++)
        {
            const float v = values[offset + i];
            switch (init.data_type)
            {
                case onnx_dtype::FLOAT: nerltensor::store_le<float>(raw.data() + 4 * i, v); break;
                case onnx_dtype::DOUBLE: nerltensor::store_le<double>(raw.data() + 8 * i, v); break;
                case onnx_dtype::FLOAT16: nerltensor::store_le<uint16_t>(raw.data() + 2 * i, nerltensor::float_to_half(v)); break;
                default: nerltensor::store_le<uint16_t>(raw.data() + 2 * i, nerltensor::float_to_bfloat16(v)); break;
            }
        }
        offset += init.num_elements;
        raw_by_name.emplace(init.name, std::move(raw));
    }

    // Strong guarantee: the current model stays in place if the new one fails to load.
    std::vector<unsigned char> updated = replace_initializer_data(_bytes.data(), _bytes.size(), raw_by_name);
    std::swap(_bytes, updated);
    std::unique_ptr<Ort::Session> previous = std::move(_session);
    try
    {
        create_session();
    }
    catch (...)
    {
        std::swap(_bytes, updated);
        _session = std::move(previous);
        throw;
    }
    _layout.reset();
    _weights_cache.reset();
}

void OnnxSession::save(const std::string &path) const
{
    std::ofstream file(path, std::ios::binary | std::ios::trunc);
    if (!file) throw OnnxBridgeError("cannot write '" + path + "'");
    file.write(reinterpret_cast<const char *>(_bytes.data()), static_cast<std::streamsize>(_bytes.size()));
    if (!file) throw OnnxBridgeError("failed writing '" + path + "'");
}

} // namespace nerlnet::onnxbridge
