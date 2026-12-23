#include "SourceCore.h"

#include <cctype>
#include <cerrno>
#include <cmath>
#include <cstdlib>

namespace nerlsource
{

// ===========================================================================
// SourceParams
// ===========================================================================
static std::string trim(const std::string &s)
{
    size_t b = 0, e = s.size();
    while (b < e && std::isspace(static_cast<unsigned char>(s[b]))) b++;
    while (e > b && std::isspace(static_cast<unsigned char>(s[e - 1]))) e--;
    return s.substr(b, e - b);
}

static std::string lower(std::string s)
{
    std::transform(s.begin(), s.end(), s.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return s;
}

void SourceParams::parse(const std::string &text)
{
    _raw = text;
    std::string token;
    auto flush = [&]() {
        std::string t = trim(token);
        token.clear();
        if (t.empty()) return;
        size_t eq = t.find('=');
        if (eq == std::string::npos)
        {
            _kv[lower(t)] = "1"; // bare flag: "gray" == "gray=1"
            return;
        }
        _kv[lower(trim(t.substr(0, eq)))] = trim(t.substr(eq + 1));
    };
    for (char c : text)
    {
        if (c == ';' || c == '\n' || c == '\r') flush();
        else token.push_back(c);
    }
    flush();
}

std::string SourceParams::get(const std::string &key, const std::string &fallback) const
{
    auto it = _kv.find(key);
    return it == _kv.end() ? fallback : it->second;
}

long long SourceParams::get_int(const std::string &key, long long fallback) const
{
    auto it = _kv.find(key);
    if (it == _kv.end() || it->second.empty()) return fallback;
    char *end = nullptr;
    errno = 0;
    long long v = std::strtoll(it->second.c_str(), &end, 10);
    if (errno != 0 || end == it->second.c_str() || *end != '\0')
        throw SourceError("parameter '" + key + "' must be an integer, got '" + it->second + "'");
    return v;
}

double SourceParams::get_double(const std::string &key, double fallback) const
{
    auto it = _kv.find(key);
    if (it == _kv.end() || it->second.empty()) return fallback;
    char *end = nullptr;
    errno = 0;
    double v = std::strtod(it->second.c_str(), &end);
    if (errno != 0 || end == it->second.c_str() || *end != '\0')
        throw SourceError("parameter '" + key + "' must be a number, got '" + it->second + "'");
    return v;
}

bool SourceParams::get_bool(const std::string &key, bool fallback) const
{
    auto it = _kv.find(key);
    if (it == _kv.end()) return fallback;
    std::string v = lower(it->second);
    if (v == "1" || v == "true" || v == "yes" || v == "on") return true;
    if (v == "0" || v == "false" || v == "no" || v == "off") return false;
    throw SourceError("parameter '" + key + "' must be a boolean, got '" + it->second + "'");
}

std::vector<uint32_t> SourceParams::parse_shape(const std::string &text)
{
    std::vector<uint32_t> dims;
    std::string cur;
    auto flush = [&]() {
        std::string t = trim(cur);
        cur.clear();
        if (t.empty()) return;
        char *end = nullptr;
        long v = std::strtol(t.c_str(), &end, 10);
        if (end == t.c_str() || *end != '\0' || v <= 0)
            throw SourceError("invalid shape '" + text + "' (expected e.g. 64x64x3)");
        dims.push_back(static_cast<uint32_t>(v));
    };
    for (char c : text)
    {
        if (c == 'x' || c == 'X' || c == ',' || c == '*') flush();
        else cur.push_back(c);
    }
    flush();
    if (dims.empty()) throw SourceError("empty shape");
    if (dims.size() > NERL_SENSOR_MAX_DIMS) throw SourceError("shape '" + text + "' has more than 3 dimensions");
    return dims;
}

// ===========================================================================
// SampleRing
// ===========================================================================
OverflowPolicy overflow_policy_from_string(const std::string &name)
{
    std::string n = lower(trim(name));
    if (n.empty() || n == "drop_oldest" || n == "oldest") return OverflowPolicy::DropOldest;
    if (n == "drop_newest" || n == "newest") return OverflowPolicy::DropNewest;
    if (n == "block") return OverflowPolicy::Block;
    throw SourceError("unknown overflow policy '" + name + "' (drop_oldest|drop_newest|block)");
}

SampleRing::SampleRing(size_t sample_size, size_t capacity_samples, OverflowPolicy policy)
    : _sample_size(sample_size), _capacity(std::max<size_t>(1, capacity_samples)), _policy(policy)
{
    if (sample_size == 0) throw SourceError("sample size must be positive");
}

size_t SampleRing::push(const float *data, size_t n, int timeout_ms)
{
    std::unique_lock<std::mutex> lk(_mtx);
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::milliseconds(std::max(timeout_ms, 0));
    size_t accepted = 0;
    for (size_t i = 0; i < n; i++)
    {
        size_t held = _buf.size() / _sample_size;
        if (held >= _capacity)
        {
            if (_policy == OverflowPolicy::Block)
            {
                auto room = [&] { return _closed || _buf.size() / _sample_size < _capacity; };
                if (timeout_ms < 0) _cv_room.wait(lk, room);
                else if (!_cv_room.wait_until(lk, deadline, room))
                {
                    _dropped += (n - i); // nobody consumed in time: the caller is told (buffer full)
                    break;
                }
                if (_closed) break;
            }
            else if (_policy == OverflowPolicy::DropOldest)
            {
                _buf.erase(_buf.begin(), _buf.begin() + static_cast<std::ptrdiff_t>(_sample_size));
                _dropped++;
            }
            else
            {
                _dropped += (n - i);
                break;
            }
        }
        const float *s = data + i * _sample_size;
        _buf.insert(_buf.end(), s, s + _sample_size);
        accepted++;
    }
    _pushed += accepted;
    lk.unlock();
    if (accepted) _cv_data.notify_all();
    return accepted;
}

size_t SampleRing::pop(std::vector<float> &out, size_t min_samples, size_t max_samples, int timeout_ms)
{
    std::unique_lock<std::mutex> lk(_mtx);
    auto ready = [&] { return _closed || _buf.size() / _sample_size >= std::max<size_t>(1, min_samples); };
    if (timeout_ms < 0) _cv_data.wait(lk, ready);
    else _cv_data.wait_for(lk, std::chrono::milliseconds(timeout_ms), ready);

    size_t avail = _buf.size() / _sample_size;
    size_t take = std::min(avail, max_samples);
    if (take == 0) return 0;
    auto first = _buf.begin();
    auto last = first + static_cast<std::ptrdiff_t>(take * _sample_size);
    out.insert(out.end(), first, last);
    _buf.erase(first, last);
    lk.unlock();
    _cv_room.notify_all();
    return take;
}

size_t SampleRing::pop_batches(std::vector<float> &out, size_t batch_size, size_t max_batches, int timeout_ms, bool allow_partial)
{
    std::unique_lock<std::mutex> lk(_mtx);
    batch_size = std::max<size_t>(1, batch_size);
    auto ready = [&] { return _closed || _buf.size() / _sample_size >= batch_size; };
    if (timeout_ms < 0) _cv_data.wait(lk, ready);
    else _cv_data.wait_for(lk, std::chrono::milliseconds(timeout_ms), ready);

    const size_t avail = _buf.size() / _sample_size;
    size_t take = std::min(avail / batch_size, max_batches) * batch_size;
    const bool partial_allowed = allow_partial || _closed;
    if (partial_allowed && take < max_batches * batch_size && take < avail)
        take = std::min(avail, take + batch_size); // one trailing partial batch
    if (take == 0) return 0;
    auto first = _buf.begin();
    auto last = first + static_cast<std::ptrdiff_t>(take * _sample_size);
    out.insert(out.end(), first, last);
    _buf.erase(first, last);
    lk.unlock();
    _cv_room.notify_all();
    return take;
}

void SampleRing::close()
{
    {
        std::lock_guard<std::mutex> lk(_mtx);
        _closed = true;
    }
    _cv_data.notify_all();
    _cv_room.notify_all();
}

void SampleRing::reopen()
{
    std::lock_guard<std::mutex> lk(_mtx);
    _closed = false;
}

bool SampleRing::closed() const
{
    std::lock_guard<std::mutex> lk(_mtx);
    return _closed;
}

size_t SampleRing::size() const
{
    std::lock_guard<std::mutex> lk(_mtx);
    return _buf.size() / _sample_size;
}

// ===========================================================================
// NRLS
// ===========================================================================
size_t nrls_dtype_size(uint8_t dtype)
{
    switch (dtype)
    {
        case NRLS_FLOAT32: return 4;
        case NRLS_FLOAT64: return 8;
        case NRLS_INT32: return 4;
        case NRLS_INT16: return 2;
        case NRLS_UINT8: return 1;
        default: return 0;
    }
}

size_t NrlsHeader::payload_bytes() const
{
    return static_cast<size_t>(num_samples) * sample_size * nrls_dtype_size(dtype);
}

template <typename T>
static T load_le(const unsigned char *p)
{
    T v;
    std::memcpy(&v, p, sizeof(T));
    return v;
}

NrlsHeader nrls_parse_header(const unsigned char *p, size_t max_frame_bytes)
{
    if (p[0] != NRLS_MAGIC_0 || p[1] != NRLS_MAGIC_1 || p[2] != NRLS_MAGIC_2 || p[3] != NRLS_MAGIC_3)
        throw SourceError("bad NRLS magic (expected 'NRLS')");
    NrlsHeader h;
    h.version = p[4];
    h.dtype = p[5];
    h.flags = load_le<uint16_t>(p + 6);
    h.num_samples = load_le<uint32_t>(p + 8);
    h.sample_size = load_le<uint32_t>(p + 12);
    if (h.version != NRLS_VERSION) throw SourceError("unsupported NRLS version " + std::to_string(h.version));
    if (nrls_dtype_size(h.dtype) == 0) throw SourceError("unsupported NRLS dtype " + std::to_string(h.dtype));
    // overflow-safe size check: num_samples * sample_size fits in 64 bits (two u32), but multiplying
    // by the element size may wrap (2^31 * 2^31 * 4 == 0 mod 2^64), so divide the limit instead
    const unsigned long long elems = static_cast<unsigned long long>(h.num_samples) * h.sample_size;
    if (elems > max_frame_bytes / nrls_dtype_size(h.dtype))
        throw SourceError("NRLS frame of " + std::to_string(elems) + " elements x " + std::to_string(nrls_dtype_size(h.dtype)) +
                          " bytes exceeds limit " + std::to_string(max_frame_bytes));
    if (h.num_samples > 0 && h.sample_size == 0) throw SourceError("NRLS frame with zero sample size");
    return h;
}

void nrls_payload_to_float(const NrlsHeader &h, const unsigned char *payload, std::vector<float> &out)
{
    const size_t n = static_cast<size_t>(h.num_samples) * h.sample_size;
    const size_t base = out.size();
    out.resize(base + n);
    float *dst = out.data() + base;
    switch (h.dtype)
    {
        case NRLS_FLOAT32: std::memcpy(dst, payload, n * 4); break;
        case NRLS_FLOAT64: for (size_t i = 0; i < n; i++) dst[i] = static_cast<float>(load_le<double>(payload + 8 * i)); break;
        case NRLS_INT32: for (size_t i = 0; i < n; i++) dst[i] = static_cast<float>(load_le<int32_t>(payload + 4 * i)); break;
        case NRLS_INT16: for (size_t i = 0; i < n; i++) dst[i] = static_cast<float>(load_le<int16_t>(payload + 2 * i)); break;
        case NRLS_UINT8: for (size_t i = 0; i < n; i++) dst[i] = static_cast<float>(payload[i]); break;
        default: throw SourceError("unsupported NRLS dtype");
    }
}

// ===========================================================================
// CSV
// ===========================================================================
// True when the first field of a line parses as a number (header auto-detection).
static bool first_field_is_number(const char *line, size_t line_len, char delimiter)
{
    size_t j = 0;
    while (j < line_len && line[j] != delimiter) j++;
    std::string field(line, j);
    size_t b = 0, e = field.size();
    while (b < e && std::isspace(static_cast<unsigned char>(field[b]))) b++;
    while (e > b && std::isspace(static_cast<unsigned char>(field[e - 1]))) e--;
    if (b == e) return true; // empty field: let the row parser report it
    field = field.substr(b, e - b);
    char *end = nullptr;
    std::strtod(field.c_str(), &end);
    return end != field.c_str() && *end == '\0';
}

CsvMatrix parse_csv(const char *data, size_t len, const CsvParseOptions &opts)
{
    CsvMatrix m;
    size_t pos = 0;
    size_t line_no = 0;
    bool header_pending = opts.skip_header;
    bool first_line = true; // only the first non-blank line may be an undeclared header
    size_t rows_to_skip = opts.skip_rows;
    std::string scratch;

    while (pos < len)
    {
        // find end of line (\n, \r\n or \r)
        size_t eol = pos;
        while (eol < len && data[eol] != '\n' && data[eol] != '\r') eol++;
        const char *line = data + pos;
        const size_t line_len = eol - pos;
        size_t next = eol + 1;
        if (eol < len && data[eol] == '\r' && next < len && data[next] == '\n') next++; // CRLF
        pos = next;
        line_no++;

        // skip blank lines
        bool blank = true;
        for (size_t i = 0; i < line_len; i++)
            if (!std::isspace(static_cast<unsigned char>(line[i]))) { blank = false; break; }
        if (blank) continue;

        if (header_pending) { header_pending = false; first_line = false; continue; }
        if (first_line)
        {
            first_line = false;
            // Looks like a header row that was not declared: skip it before counting skip_rows,
            // so start_row=N skips N data rows whether or not the file has a header.
            if (!first_field_is_number(line, line_len, opts.delimiter)) continue;
        }
        if (rows_to_skip > 0) { rows_to_skip--; continue; }
        if (opts.max_rows && m.rows >= opts.max_rows) break;

        size_t cols = 0;
        size_t i = 0;
        while (i <= line_len)
        {
            size_t j = i;
            while (j < line_len && line[j] != opts.delimiter) j++;
            scratch.assign(line + i, j - i);
            // trim
            size_t b = 0, e = scratch.size();
            while (b < e && std::isspace(static_cast<unsigned char>(scratch[b]))) b++;
            while (e > b && std::isspace(static_cast<unsigned char>(scratch[e - 1]))) e--;
            if (b == e)
                throw SourceError("CSV line " + std::to_string(line_no) + ": empty field " + std::to_string(cols + 1));
            scratch = scratch.substr(b, e - b);
            char *end = nullptr;
            double v = std::strtod(scratch.c_str(), &end);
            if (end == scratch.c_str() || *end != '\0')
                throw SourceError("CSV line " + std::to_string(line_no) + ": '" + scratch + "' is not a number");
            m.values.push_back(v);
            cols++;
            i = j + 1;
        }
        if (m.rows == 0) m.cols = cols;
        else if (cols != m.cols)
            throw SourceError("CSV line " + std::to_string(line_no) + ": expected " + std::to_string(m.cols) +
                              " columns, got " + std::to_string(cols));
        m.rows++;
    }
    return m;
}

std::vector<unsigned char> encode_csv_rows(const CsvMatrix &m, size_t row_begin, size_t row_end, NerlTensorType t)
{
    if (row_end > m.rows || row_begin > row_end) throw SourceError("row range out of bounds");
    const size_t n = row_end - row_begin;
    std::vector<unsigned char> bin(nerltensor_binary_size(t, n * m.cols));
    nerltensor::encode_nerltensor(m.values.data() + row_begin * m.cols, n, m.cols, t, bin.data());
    return bin;
}

} // namespace nerlsource
