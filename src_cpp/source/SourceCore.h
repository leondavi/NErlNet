/*****************************************************
 * Nerlnet Source NIF - core types
 *
 *  - SourceParams   : "key=value;key=value" argument strings (DC source "args")
 *  - NerlTensorType : NerlTensor element types and the binary encoder
 *  - SampleRing     : bounded, thread-safe FIFO of samples (producer: capture
 *                     thread / network / push NIF, consumer: Erlang transmitter)
 *  - NRLS frames    : parser for the sensor wire format (sdk/nerlnet_sensor.h)
 *
 * NerlTensor binary layout (as produced by nerlNIF:nerltensor_conversion/2):
 *   [X, Y, Z, d0, d1, ...]  - every element (dims included) stored as the
 *   tensor element type, little endian; X = #samples, Y = sample size, Z = 1.
 *****************************************************/
#pragma once

#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <cstring>
#include <deque>
#include <limits>
#include <map>
#include <mutex>
#include <stdexcept>
#include <string>
#include <vector>

#include "NerlTensorCodec.h"
#include "sdk/nerlnet_sensor.h"

namespace nerlsource
{

// ---------------------------------------------------------------------------
// Errors
// ---------------------------------------------------------------------------
class SourceError : public std::runtime_error
{
public:
    using std::runtime_error::runtime_error;
};

// A pushed frame did not fit in a full Block buffer within the push timeout
// (nothing consumes it). The NIF returns {error, <<"buffer_full">>}.
class SourceBufferFull : public SourceError
{
public:
    SourceBufferFull() : SourceError("buffer_full") {}
};

// ---------------------------------------------------------------------------
// Parameters: "driver=udp; port=5555; shape=1x5x1"
// Separators: ';' or newline. Whitespace around keys/values is trimmed.
// ---------------------------------------------------------------------------
class SourceParams
{
public:
    SourceParams() = default;
    explicit SourceParams(const std::string &text) { parse(text); }

    void parse(const std::string &text);

    bool has(const std::string &key) const { return _kv.count(key) > 0; }
    std::string get(const std::string &key, const std::string &fallback = "") const;
    long long get_int(const std::string &key, long long fallback) const;
    double get_double(const std::string &key, double fallback) const;
    bool get_bool(const std::string &key, bool fallback) const;
    void set(const std::string &key, const std::string &value) { _kv[key] = value; }
    const std::map<std::string, std::string> &all() const { return _kv; }
    const std::string &raw() const { return _raw; }

    // "64x64x3" | "64,64,3" -> {64,64,3}
    static std::vector<uint32_t> parse_shape(const std::string &text);

private:
    std::map<std::string, std::string> _kv;
    std::string _raw;
};

// NerlTensor types, layouts and encoding live in src_cpp/nerltensor (shared
// with the nerlTensorNIF and the worker bridges).
using nerltensor::NerlTensorType;
using nerltensor::tensor_type_from_string;
using nerltensor::tensor_type_name;
using nerltensor::tensor_type_size;
using nerltensor::tensor_type_is_compact;
using nerltensor::nerltensor_header_size;
using nerltensor::nerltensor_binary_size;
using nerltensor::encode_nerltensor;
using nerltensor::store_le;

// ---------------------------------------------------------------------------
// Bounded sample FIFO
// ---------------------------------------------------------------------------
enum class OverflowPolicy
{
    DropOldest, // live sensors: keep the freshest data
    DropNewest,
    Block       // replay sources (files): never lose data
};

OverflowPolicy overflow_policy_from_string(const std::string &name);

class SampleRing
{
public:
    SampleRing(size_t sample_size, size_t capacity_samples, OverflowPolicy policy);

    size_t sample_size() const { return _sample_size; }
    size_t capacity() const { return _capacity; }
    OverflowPolicy policy() const { return _policy; }

    // Push n samples (n*sample_size floats). Returns samples accepted.
    // With Block policy waits for room (or until close()); timeout_ms >= 0
    // bounds that wait for the whole call (samples that did not fit in time
    // are not accepted and counted as dropped), < 0 waits without limit.
    size_t push(const float *data, size_t n) { return push(data, n, -1); }
    size_t push(const float *data, size_t n, int timeout_ms);

    // Wait until at least `min_samples` are available, the ring is closed, or
    // the timeout expires; then move up to `max_samples` into out.
    // Returns number of samples moved.
    size_t pop(std::vector<float> &out, size_t min_samples, size_t max_samples, int timeout_ms);

    // Batch-aligned pop: waits up to timeout_ms for one full batch, then moves
    // as many whole batches as are ready (at most max_batches). A trailing
    // partial batch is moved only if allow_partial is set or the ring is closed
    // (end of stream), so FIFO order is never broken by re-queueing.
    size_t pop_batches(std::vector<float> &out, size_t batch_size, size_t max_batches, int timeout_ms, bool allow_partial);

    // No more data will be pushed (end of stream). Wakes all waiters.
    void close();
    void reopen();
    bool closed() const;
    size_t size() const;

    uint64_t total_pushed() const { return _pushed.load(); }
    uint64_t total_dropped() const { return _dropped.load(); }

private:
    const size_t _sample_size;
    const size_t _capacity;
    const OverflowPolicy _policy;
    mutable std::mutex _mtx;
    std::condition_variable _cv_data;
    std::condition_variable _cv_room;
    std::deque<float> _buf; // flat storage, multiple of sample_size
    bool _closed{false};
    std::atomic<uint64_t> _pushed{0};
    std::atomic<uint64_t> _dropped{0};
};

// ---------------------------------------------------------------------------
// NRLS frames
// ---------------------------------------------------------------------------
struct NrlsHeader
{
    uint8_t version{0};
    uint8_t dtype{0};
    uint16_t flags{0};
    uint32_t num_samples{0};
    uint32_t sample_size{0};
    size_t payload_bytes() const;
    bool end_of_stream() const { return (flags & NRLS_FLAG_EOS) != 0; }
};

size_t nrls_dtype_size(uint8_t dtype); // 0 if unknown

// Parse a header from 16 bytes. Throws SourceError on bad magic/version/dtype
// or if the frame would exceed max_frame_bytes.
NrlsHeader nrls_parse_header(const unsigned char *p, size_t max_frame_bytes);

// Convert a payload of any NRLS dtype into floats (appends to out).
void nrls_payload_to_float(const NrlsHeader &h, const unsigned char *payload, std::vector<float> &out);

// ---------------------------------------------------------------------------
// CSV -> batches (fast path used by CSV sources; replaces the Erlang parser)
// ---------------------------------------------------------------------------
struct CsvParseOptions
{
    char delimiter{','};
    bool skip_header{false};   // skip first non-empty line
    size_t skip_rows{0};       // rows to skip after the header
    size_t max_rows{0};        // 0 = all
};

struct CsvMatrix
{
    std::vector<double> values; // row-major
    size_t rows{0};
    size_t cols{0};
};

// Parses numeric CSV text. Accepts \n, \r\n and \r line endings, scientific
// notation, leading '+', whitespace, and an optional header line.
// Throws SourceError with the line number on malformed input or ragged rows.
CsvMatrix parse_csv(const char *data, size_t len, const CsvParseOptions &opts);

// Encodes rows [row_begin, row_end) of a CsvMatrix as a NerlTensor of type t.
std::vector<unsigned char> encode_csv_rows(const CsvMatrix &m, size_t row_begin, size_t row_end, NerlTensorType t);

} // namespace nerlsource
