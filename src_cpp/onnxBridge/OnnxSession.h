/*****************************************************
 * Authors: David Leon
 *
 * OnnxSession - an inference model of a worker: one Ort::Session, its IO
 * description and its weights (initializers).
 *
 *  - The serialized model is kept in memory: the session is created from it,
 *    weights replacement rewrites it (OnnxModelProto) and reloads the session,
 *    and save() writes it back as a regular .onnx file.
 *  - run() binds the input buffer and the output with Ort::IoBinding (outputs
 *    are copied to CPU memory whatever the execution provider).
 *  - Dynamic batch dims are used as is; a model exported with a fixed batch
 *    size B is run in chunks of B rows (the last chunk zero padded, its padded
 *    rows dropped from the output).
 *  - One input per model (the first, or input_name); one output is returned
 *    (the first, or output_name).
 *  - Models keeping their weights in external data files are loaded from their
 *    path (the side files must sit next to the model); their weights cannot be
 *    exchanged.
 *
 * Not thread safe: the owning worker serializes calls.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <optional>
#include <string>
#include <vector>

#include <onnxruntime_cxx_api.h>

#include "OnnxModelProto.h"
#include "OnnxTrainConfig.h"

namespace nerlnet::onnxbridge
{

struct OnnxIoInfo
{
    std::string name;
    int32_t elem_type{onnx_dtype::UNDEFINED};
    Shape dims; // -1 = dynamic
};

struct OnnxRunResult
{
    std::vector<float> values;
    Shape shape;
};

class OnnxSession
{
public:
    /// Loads path with the worker's session options (EP fallback to CPU on failure).
    OnnxSession(const std::string &path, const OnnxTrainConfig &config);
    /// Loads a serialized model (e.g. exported from a training session).
    OnnxSession(std::vector<unsigned char> bytes, std::string origin, const OnnxTrainConfig &config);

    const OnnxIoInfo &input() const { return _input; }
    const OnnxIoInfo &output() const { return _output; }
    const std::string &origin() const { return _origin; }
    const std::string &execution_provider() const { return _execution_provider; }
    size_t model_size_bytes() const { return _bytes.size(); }

    /**
     * Runs the model on data (elements of input().elem_type, row major, shape
     * `shape` with the batch first). Returns the selected output as float32.
     */
    OnnxRunResult run(const void *data, const Shape &shape);

    /// Floating point initializers, in graph order, as one float32 vector.
    std::vector<float> get_weights();
    /// Number of floating point initializer elements (length of get_weights()).
    size_t weights_count();
    /// Replaces every floating initializer (inverse of get_weights) and reloads the session.
    void set_weights(const float *values, size_t n);
    /// Writes the current model (with its current weights) to path.
    void save(const std::string &path) const;
    /// Graph description (opset, producer, inputs / outputs) of the current model.
    const OnnxModelInfo &model_info();

private:
    void create_session();
    void describe_io();
    void load_layout();

    std::string _origin;               // file the model came from
    OnnxTrainConfig _config;
    std::vector<unsigned char> _bytes; // current serialized model (declared before the session)
    std::unique_ptr<Ort::Session> _session;
    Ort::MemoryInfo _cpu_memory;
    std::string _execution_provider;
    OnnxIoInfo _input;
    OnnxIoInfo _output;
    std::optional<OnnxModelInfo> _layout;           // initializer layout (no values)
    bool _external_data{false};                     // weights in external files: loaded from _origin
    std::optional<std::vector<float>> _weights_cache;
};

} // namespace nerlnet::onnxbridge
