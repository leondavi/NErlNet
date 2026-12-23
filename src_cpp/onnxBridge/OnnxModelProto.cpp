/*****************************************************
 * Authors: David Leon
 *
 * OnnxModelProto - implementation (see OnnxModelProto.h)
 *
 * Protobuf wire format: every field is a varint key (field_number << 3 | wire
 * type) followed by a varint (0), 8 bytes (1), a length delimited payload (2)
 * or 4 bytes (5). Unknown fields are skipped, so newer ONNX versions parse.
 *
 * Field numbers used (onnx/onnx.proto3):
 *   ModelProto        ir_version=1 producer_name=2 producer_version=3 graph=7 opset_import=8
 *   OperatorSetId     domain=1 version=2
 *   GraphProto        name=2 initializer=5 input=11 output=12
 *   TensorProto       dims=1 data_type=2 float_data=4 int32_data=5 name=8
 *                     raw_data=9 double_data=10 data_location=14
 *   ValueInfoProto    name=1 type=2
 *   TypeProto         tensor_type=1          TypeProto.Tensor  elem_type=1 shape=2
 *   TensorShapeProto  dim=1                  Dimension         dim_value=1 dim_param=2
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "OnnxModelProto.h"

#include <cstring>
#include <fstream>
#include <limits>
#include <unordered_set>

namespace nerlnet::onnxbridge
{
namespace
{

enum WireType : uint32_t
{
    WIRE_VARINT = 0,
    WIRE_FIXED64 = 1,
    WIRE_LEN = 2,
    WIRE_FIXED32 = 5
};

/// Bounds checked cursor over a protobuf message.
class Reader
{
public:
    Reader(const unsigned char *data, size_t size) : _p(data), _end(data + size) {}

    bool done() const { return _p >= _end; }

    uint64_t varint()
    {
        uint64_t value = 0;
        for (int shift = 0; shift < 64; shift += 7)
        {
            if (_p >= _end) fail("truncated varint");
            const unsigned char byte = *_p++;
            value |= static_cast<uint64_t>(byte & 0x7F) << shift;
            if ((byte & 0x80) == 0) return value;
        }
        fail("varint longer than 10 bytes");
    }

    /// Reads a field key. Returns false at the end of the message.
    bool key(uint32_t &field, uint32_t &wire)
    {
        if (done()) return false;
        const uint64_t k = varint();
        field = static_cast<uint32_t>(k >> 3);
        wire = static_cast<uint32_t>(k & 7);
        if (field == 0) fail("field number 0");
        return true;
    }

    Reader sub()
    {
        const uint64_t len = varint();
        if (len > static_cast<uint64_t>(_end - _p)) fail("length delimited field exceeds the message");
        Reader r(_p, static_cast<size_t>(len));
        _p += len;
        return r;
    }

    std::string string()
    {
        Reader r = sub();
        return std::string(reinterpret_cast<const char *>(r._p), static_cast<size_t>(r._end - r._p));
    }

    template <typename T>
    T fixed()
    {
        if (static_cast<size_t>(_end - _p) < sizeof(T)) fail("truncated fixed field");
        T v;
        std::memcpy(&v, _p, sizeof(T));
        _p += sizeof(T);
        return v;
    }

    void skip(uint32_t wire)
    {
        switch (wire)
        {
            case WIRE_VARINT: (void)varint(); break;
            case WIRE_FIXED64: (void)fixed<uint64_t>(); break;
            case WIRE_LEN: (void)sub(); break;
            case WIRE_FIXED32: (void)fixed<uint32_t>(); break;
            default: fail("unsupported wire type " + std::to_string(wire));
        }
    }

    const unsigned char *data() const { return _p; }
    size_t remaining() const { return static_cast<size_t>(_end - _p); }

    [[noreturn]] static void fail(const std::string &what) { throw OnnxBridgeError("malformed ONNX model: " + what); }

private:
    const unsigned char *_p;
    const unsigned char *_end;
};

/// Repeated scalar field: packed (one length delimited run) or one value per key.
template <typename Fn>
void read_repeated_varint(Reader &r, uint32_t wire, Fn &&fn)
{
    if (wire == WIRE_LEN)
    {
        Reader packed = r.sub();
        while (!packed.done()) fn(packed.varint());
    }
    else if (wire == WIRE_VARINT)
    {
        fn(r.varint());
    }
    else
    {
        r.skip(wire);
    }
}

template <typename T, typename Fn>
void read_repeated_fixed(Reader &r, uint32_t wire, uint32_t expected_wire, Fn &&fn)
{
    if (wire == WIRE_LEN)
    {
        Reader packed = r.sub();
        if (packed.remaining() % sizeof(T) != 0) Reader::fail("packed fixed field size");
        while (!packed.done()) fn(packed.template fixed<T>());
    }
    else if (wire == expected_wire)
    {
        fn(r.template fixed<T>());
    }
    else
    {
        r.skip(wire);
    }
}

void parse_dimension(Reader r, OnnxValueInfo &info)
{
    int64_t value = -1;
    std::string param;
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        if (field == 1 && wire == WIRE_VARINT)
            value = static_cast<int64_t>(r.varint());
        else if (field == 2 && wire == WIRE_LEN)
            param = r.string();
        else
            r.skip(wire);
    }
    info.dims.push_back(value > 0 ? value : -1);
    info.dim_params.push_back(param);
}

void parse_tensor_type(Reader r, OnnxValueInfo &info)
{
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        if (field == 1 && wire == WIRE_VARINT)
        {
            info.elem_type = static_cast<int32_t>(r.varint());
        }
        else if (field == 2 && wire == WIRE_LEN)
        {
            info.has_shape = true;
            Reader shape = r.sub();
            uint32_t f2, w2;
            while (shape.key(f2, w2))
            {
                if (f2 == 1 && w2 == WIRE_LEN)
                    parse_dimension(shape.sub(), info);
                else
                    shape.skip(w2);
            }
        }
        else
        {
            r.skip(wire);
        }
    }
}

OnnxValueInfo parse_value_info(Reader r)
{
    OnnxValueInfo info;
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        if (field == 1 && wire == WIRE_LEN)
        {
            info.name = r.string();
        }
        else if (field == 2 && wire == WIRE_LEN)
        {
            Reader type = r.sub();
            uint32_t f2, w2;
            while (type.key(f2, w2))
            {
                if (f2 == 1 && w2 == WIRE_LEN)
                    parse_tensor_type(type.sub(), info);
                else
                    type.skip(w2);
            }
        }
        else
        {
            r.skip(wire);
        }
    }
    return info;
}

/// Decodes raw_data (little endian) of a floating tensor into float32.
void decode_raw(const unsigned char *raw, size_t size, int32_t dtype, size_t count, std::vector<float> &out)
{
    const size_t esize = onnx_dtype_size(dtype);
    if (size != esize * count)
    {
        Reader::fail("raw_data holds " + std::to_string(size) + " bytes, expected " + std::to_string(esize * count));
    }
    out.resize(count);
    for (size_t i = 0; i < count; i++)
    {
        const unsigned char *p = raw + i * esize;
        switch (dtype)
        {
            case onnx_dtype::FLOAT: out[i] = nerltensor::load_le<float>(p); break;
            case onnx_dtype::DOUBLE: out[i] = static_cast<float>(nerltensor::load_le<double>(p)); break;
            case onnx_dtype::FLOAT16: out[i] = nerltensor::half_to_float(nerltensor::load_le<uint16_t>(p)); break;
            case onnx_dtype::BFLOAT16: out[i] = nerltensor::bfloat16_to_float(nerltensor::load_le<uint16_t>(p)); break;
            default: Reader::fail("not a floating tensor");
        }
    }
}

OnnxInitializer parse_initializer(Reader r, bool load_values)
{
    OnnxInitializer init;
    const unsigned char *raw = nullptr;
    size_t raw_size = 0;
    std::vector<float> typed;   // float_data / double_data
    std::vector<uint32_t> bits; // int32_data (float16 / bfloat16 bit patterns)
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        switch (field)
        {
            case 1: read_repeated_varint(r, wire, [&](uint64_t v) { init.dims.push_back(static_cast<int64_t>(v)); }); break;
            case 2:
                if (wire == WIRE_VARINT)
                    init.data_type = static_cast<int32_t>(r.varint());
                else
                    r.skip(wire);
                break;
            case 4:
                if (load_values)
                    read_repeated_fixed<float>(r, wire, WIRE_FIXED32, [&](float v) { typed.push_back(v); });
                else
                    r.skip(wire);
                break;
            case 5:
                if (load_values)
                    read_repeated_varint(r, wire, [&](uint64_t v) { bits.push_back(static_cast<uint32_t>(v)); });
                else
                    r.skip(wire);
                break;
            case 8:
                if (wire == WIRE_LEN)
                    init.name = r.string();
                else
                    r.skip(wire);
                break;
            case 9:
                if (wire == WIRE_LEN)
                {
                    Reader payload = r.sub();
                    raw = payload.data();
                    raw_size = payload.remaining();
                }
                else
                {
                    r.skip(wire);
                }
                break;
            case 10:
                if (load_values)
                    read_repeated_fixed<double>(r, wire, WIRE_FIXED64, [&](double v) { typed.push_back(static_cast<float>(v)); });
                else
                    r.skip(wire);
                break;
            case 14:
                if (wire == WIRE_VARINT)
                    init.external = r.varint() == 1; // DataLocation EXTERNAL
                else
                    r.skip(wire);
                break;
            default: r.skip(wire); break;
        }
    }

    size_t count = 1;
    for (int64_t d : init.dims)
    {
        if (d < 0) Reader::fail("negative dim in initializer '" + init.name + "'");
        if (d > 0 && count > std::numeric_limits<size_t>::max() / static_cast<size_t>(d)) Reader::fail("initializer too large");
        count *= static_cast<size_t>(d);
    }
    init.num_elements = count;

    if (load_values && onnx_dtype_is_floating(init.data_type) && !init.external)
    {
        if (raw)
        {
            decode_raw(raw, raw_size, init.data_type, count, init.values);
        }
        else if (init.data_type == onnx_dtype::FLOAT16 || init.data_type == onnx_dtype::BFLOAT16)
        {
            if (bits.size() != count) Reader::fail("initializer '" + init.name + "' has " + std::to_string(bits.size()) + " values");
            init.values.resize(count);
            for (size_t i = 0; i < count; i++)
            {
                const auto b = static_cast<uint16_t>(bits[i]);
                init.values[i] = init.data_type == onnx_dtype::FLOAT16 ? nerltensor::half_to_float(b) : nerltensor::bfloat16_to_float(b);
            }
        }
        else
        {
            if (typed.size() != count) Reader::fail("initializer '" + init.name + "' has " + std::to_string(typed.size()) + " values");
            init.values = std::move(typed);
        }
    }
    return init;
}

void parse_graph(Reader r, OnnxModelInfo &info, bool load_values)
{
    std::vector<OnnxValueInfo> all_inputs;
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        if (wire != WIRE_LEN)
        {
            r.skip(wire);
            continue;
        }
        switch (field)
        {
            case 2: info.graph_name = r.string(); break;
            case 5: info.initializers.push_back(parse_initializer(r.sub(), load_values)); break;
            case 11: all_inputs.push_back(parse_value_info(r.sub())); break;
            case 12: info.outputs.push_back(parse_value_info(r.sub())); break;
            default: r.skip(wire); break;
        }
    }
    // IR < 4 lists initializers as graph inputs too: keep the real inputs only.
    std::unordered_set<std::string> init_names;
    for (const auto &init : info.initializers) init_names.insert(init.name);
    for (auto &input : all_inputs)
    {
        if (!init_names.count(input.name)) info.inputs.push_back(std::move(input));
    }
}

// ---------------------------------------------------------------------------
// Writing (initializer replacement)
// ---------------------------------------------------------------------------

void write_varint(std::vector<unsigned char> &out, uint64_t v)
{
    while (v >= 0x80)
    {
        out.push_back(static_cast<unsigned char>(v | 0x80));
        v >>= 7;
    }
    out.push_back(static_cast<unsigned char>(v));
}

void write_len_field(std::vector<unsigned char> &out, uint32_t field, const unsigned char *data, size_t size)
{
    write_varint(out, (static_cast<uint64_t>(field) << 3) | WIRE_LEN);
    write_varint(out, size);
    out.insert(out.end(), data, data + size);
}

/// Name (field 8) of a TensorProto, "" if absent.
std::string tensor_name(Reader r)
{
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        if (field == 8 && wire == WIRE_LEN) return r.string();
        r.skip(wire);
    }
    return "";
}

/// TensorProto with its data fields replaced by raw_data.
std::vector<unsigned char> rewrite_tensor(Reader r, const std::vector<unsigned char> &raw)
{
    std::vector<unsigned char> out;
    uint32_t field, wire;
    for (const unsigned char *start = r.data(); r.key(field, wire); start = r.data())
    {
        r.skip(wire);
        switch (field)
        {
            case 4: case 5: case 6: case 7: case 9: case 10: case 11: case 13: case 14: break; // data / location fields
            default: out.insert(out.end(), start, r.data()); break;
        }
    }
    write_len_field(out, 9, raw.data(), raw.size());
    return out;
}

std::vector<unsigned char> rewrite_graph(Reader r, const std::unordered_map<std::string, std::vector<unsigned char>> &raw_by_name,
                                         size_t &replaced)
{
    std::vector<unsigned char> out;
    uint32_t field, wire;
    for (const unsigned char *start = r.data(); r.key(field, wire); start = r.data())
    {
        if (field == 5 && wire == WIRE_LEN)
        {
            Reader tensor = r.sub();
            auto it = raw_by_name.find(tensor_name(tensor));
            if (it != raw_by_name.end())
            {
                const std::vector<unsigned char> rewritten = rewrite_tensor(tensor, it->second);
                write_len_field(out, 5, rewritten.data(), rewritten.size());
                replaced++;
                continue;
            }
        }
        else
        {
            r.skip(wire);
        }
        out.insert(out.end(), start, r.data());
    }
    return out;
}

} // namespace

std::vector<unsigned char> replace_initializer_data(const unsigned char *data, size_t size,
                                                    const std::unordered_map<std::string, std::vector<unsigned char>> &raw_by_name)
{
    std::vector<unsigned char> out;
    out.reserve(size + 64);
    size_t replaced = 0;
    Reader r(data, size);
    uint32_t field, wire;
    for (const unsigned char *start = r.data(); r.key(field, wire); start = r.data())
    {
        if (field == 7 && wire == WIRE_LEN)
        {
            const std::vector<unsigned char> graph = rewrite_graph(r.sub(), raw_by_name, replaced);
            write_len_field(out, 7, graph.data(), graph.size());
            continue;
        }
        r.skip(wire);
        out.insert(out.end(), start, r.data());
    }
    if (replaced != raw_by_name.size())
    {
        throw OnnxBridgeError("replace_initializer_data: " + std::to_string(raw_by_name.size() - replaced) +
                              " initializer(s) not found in the model graph");
    }
    return out;
}

std::string onnx_dtype_name(int32_t dtype)
{
    switch (dtype)
    {
        case onnx_dtype::FLOAT: return "float";
        case onnx_dtype::UINT8: return "uint8";
        case onnx_dtype::INT8: return "int8";
        case onnx_dtype::UINT16: return "uint16";
        case onnx_dtype::INT16: return "int16";
        case onnx_dtype::INT32: return "int32";
        case onnx_dtype::INT64: return "int64";
        case onnx_dtype::STRING: return "string";
        case onnx_dtype::BOOL: return "bool";
        case onnx_dtype::FLOAT16: return "float16";
        case onnx_dtype::DOUBLE: return "double";
        case onnx_dtype::UINT32: return "uint32";
        case onnx_dtype::UINT64: return "uint64";
        case onnx_dtype::BFLOAT16: return "bfloat16";
        default: return "undefined(" + std::to_string(dtype) + ")";
    }
}

bool onnx_dtype_is_floating(int32_t dtype)
{
    return dtype == onnx_dtype::FLOAT || dtype == onnx_dtype::FLOAT16 || dtype == onnx_dtype::BFLOAT16 || dtype == onnx_dtype::DOUBLE;
}

size_t onnx_dtype_size(int32_t dtype)
{
    switch (dtype)
    {
        case onnx_dtype::UINT8:
        case onnx_dtype::INT8:
        case onnx_dtype::BOOL: return 1;
        case onnx_dtype::UINT16:
        case onnx_dtype::INT16:
        case onnx_dtype::FLOAT16:
        case onnx_dtype::BFLOAT16: return 2;
        case onnx_dtype::FLOAT:
        case onnx_dtype::INT32:
        case onnx_dtype::UINT32: return 4;
        case onnx_dtype::INT64:
        case onnx_dtype::DOUBLE:
        case onnx_dtype::UINT64: return 8;
        default: return 0;
    }
}

int64_t OnnxModelInfo::default_opset() const
{
    for (const auto &op : opsets)
    {
        if (op.first.empty() || op.first == "ai.onnx") return op.second;
    }
    return 0;
}

size_t OnnxModelInfo::floating_initializer_elements() const
{
    size_t total = 0;
    for (const auto &init : initializers)
    {
        if (onnx_dtype_is_floating(init.data_type)) total += init.num_elements;
    }
    return total;
}

OnnxModelInfo parse_onnx_model(const unsigned char *data, size_t size, bool load_values)
{
    OnnxModelInfo info;
    Reader r(data, size);
    bool has_graph = false;
    uint32_t field, wire;
    while (r.key(field, wire))
    {
        if (field == 1 && wire == WIRE_VARINT)
        {
            info.ir_version = static_cast<int64_t>(r.varint());
        }
        else if (field == 2 && wire == WIRE_LEN)
        {
            info.producer_name = r.string();
        }
        else if (field == 3 && wire == WIRE_LEN)
        {
            info.producer_version = r.string();
        }
        else if (field == 7 && wire == WIRE_LEN)
        {
            parse_graph(r.sub(), info, load_values);
            has_graph = true;
        }
        else if (field == 8 && wire == WIRE_LEN)
        {
            Reader op = r.sub();
            std::string domain;
            int64_t version = 0;
            uint32_t f2, w2;
            while (op.key(f2, w2))
            {
                if (f2 == 1 && w2 == WIRE_LEN)
                    domain = op.string();
                else if (f2 == 2 && w2 == WIRE_VARINT)
                    version = static_cast<int64_t>(op.varint());
                else
                    op.skip(w2);
            }
            info.opsets.emplace_back(domain, version);
        }
        else
        {
            r.skip(wire);
        }
    }
    if (!has_graph || info.ir_version <= 0) Reader::fail("no graph / ir_version (is this an .onnx file?)");
    return info;
}

std::vector<unsigned char> read_file_bytes(const std::string &path)
{
    std::ifstream file(path, std::ios::binary | std::ios::ate);
    if (!file) throw OnnxBridgeError("cannot open ONNX model '" + path + "'");
    const std::streamsize size = file.tellg();
    if (size <= 0) throw OnnxBridgeError("ONNX model '" + path + "' is empty");
    std::vector<unsigned char> bytes(static_cast<size_t>(size));
    file.seekg(0);
    if (!file.read(reinterpret_cast<char *>(bytes.data()), size)) throw OnnxBridgeError("cannot read ONNX model '" + path + "'");
    return bytes;
}

OnnxModelInfo read_onnx_model(const std::string &path, bool load_values)
{
    const std::vector<unsigned char> bytes = read_file_bytes(path);
    try
    {
        return parse_onnx_model(bytes.data(), bytes.size(), load_values);
    }
    catch (const OnnxBridgeError &e)
    {
        throw OnnxBridgeError(std::string(e.what()) + " (" + path + ")");
    }
}

} // namespace nerlnet::onnxbridge
