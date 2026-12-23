#include "Source.h"

#include <algorithm>
#include <cctype>

namespace nerlsource
{

// implemented in drivers/NetworkDrivers.cpp
size_t driver_ingest_frames(SensorDriver &d, const unsigned char *data, size_t len);
uint64_t driver_frames_rejected(const SensorDriver &d);

static std::string lower(std::string s)
{
    std::transform(s.begin(), s.end(), s.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return s;
}

std::string resolve_driver(const std::string &source_type, const SourceParams &params)
{
    const std::string t = lower(source_type);
    const std::string explicit_driver = lower(params.get("driver"));
    if (!explicit_driver.empty()) return explicit_driver;
    // DC source type codes (SourceTypeDict): 0=csv 1=camDummy 2=sensor
    if (t == "csv" || t == "0") return "csv";
    if (t == "camdummy" || t == "1") return "synthetic";
    if (t == "sensor" || t == "2") return "push";
    return t;
}

StreamSource::StreamSource(SourceConfig cfg) : _cfg(std::move(cfg))
{
    if (_cfg.batch_size == 0) throw SourceError("batch size must be positive");
    if (_cfg.driver.empty()) _cfg.driver = resolve_driver(_cfg.source_type, _cfg.params);
    if (_cfg.driver == "synthetic" && lower(_cfg.source_type) == "camdummy" && !_cfg.params.has("pattern"))
        _cfg.params.set("pattern", "image");
    _driver = make_driver(_cfg.driver);
    _driver->open(_cfg.params);
    if (_driver->sample_size() == 0) throw SourceError("driver '" + _cfg.driver + "' did not define a sample size");

    // Buffer: default 64 batches, at least 1024 samples. Files never drop data.
    const size_t default_cap = std::max<size_t>(1024, 64 * _cfg.batch_size);
    const size_t capacity = static_cast<size_t>(_cfg.params.get_int("buffer", static_cast<long long>(default_cap)));
    OverflowPolicy policy = _driver->finite() ? OverflowPolicy::Block
                                              : overflow_policy_from_string(_cfg.params.get("overflow", "drop_oldest"));
    _ring = std::make_unique<SampleRing>(_driver->sample_size(), capacity, policy);
}

StreamSource::~StreamSource()
{
    try
    {
        stop();
    }
    catch (...)
    {
    }
}

void StreamSource::start()
{
    std::lock_guard<std::mutex> lk(_lifecycle_mtx);
    if (_running) return;
    _eos = false;
    _ring->reopen();
    _driver->start();
    _running = true;
    if (_driver->has_capture_loop()) _capture = std::thread([this] { capture_loop(); });
}

void StreamSource::stop()
{
    std::lock_guard<std::mutex> lk(_lifecycle_mtx);
    if (!_running) return;
    _running = false;
    _ring->close(); // unblocks a capture thread waiting for room
    if (_capture.joinable()) _capture.join();
    _driver->stop();
}

void StreamSource::capture_loop()
{
    std::vector<float> chunk;
    const uint32_t max_chunk = static_cast<uint32_t>(std::max<size_t>(1, config().batch_size));
    while (_running)
    {
        chunk.clear();
        int r = 0;
        try
        {
            r = _driver->read(chunk, max_chunk, 200);
        }
        catch (const std::exception &e)
        {
            {
                std::lock_guard<std::mutex> lk(_err_mtx);
                _last_error = e.what();
            }
            r = NERL_SENSOR_EOF;
        }
        if (r > 0)
        {
            const size_t n = std::min(static_cast<size_t>(r), chunk.size() / _driver->sample_size());
            _ring->push(chunk.data(), n);
        }
        else if (r == NERL_SENSOR_EOF)
        {
            _eos = true;
            _ring->close();
            break;
        }
    }
}

EncodedBatch StreamSource::encode(const float *samples, size_t n, NerlTensorType type) const
{
    EncodedBatch b;
    b.num_samples = n;
    const size_t ss = _driver->sample_size();
    b.bin.resize(nerltensor_binary_size(type, n * ss));
    encode_nerltensor(samples, n, ss, type, b.bin.data());
    return b;
}

void StreamSource::set_output(NerlTensorType type, size_t batch_size)
{
    if (batch_size == 0) throw SourceError("batch size must be positive");
    std::lock_guard<std::mutex> lk(_cfg_mtx);
    _cfg.tensor_type = type;
    _cfg.batch_size = batch_size;
}

SourceConfig StreamSource::config() const
{
    std::lock_guard<std::mutex> lk(_cfg_mtx);
    return _cfg;
}

std::vector<EncodedBatch> StreamSource::fetch_batches(size_t max_batches, int timeout_ms, bool flush_partial)
{
    std::vector<EncodedBatch> out;
    if (max_batches == 0) return out;
    NerlTensorType type;
    size_t bs;
    {
        std::lock_guard<std::mutex> lk(_cfg_mtx);
        type = _cfg.tensor_type;
        bs = _cfg.batch_size;
    }
    const size_t ss = _driver->sample_size();
    std::vector<float> buf;
    buf.reserve(bs * ss * std::min<size_t>(max_batches, 64));

    // Whole batches only, unless flushing or at end of stream (see pop_batches).
    const size_t got = _ring->pop_batches(buf, bs, max_batches, timeout_ms, flush_partial);
    for (size_t off = 0; off < got; off += bs)
    {
        const size_t n = std::min(bs, got - off);
        out.push_back(encode(buf.data() + off * ss, n, type));
        _batches++;
    }
    return out;
}

size_t StreamSource::push_frames(const unsigned char *data, size_t len)
{
    return driver_ingest_frames(*_driver, data, len);
}

size_t StreamSource::push_samples(const float *data, size_t n)
{
    // Direct injection is allowed for any driver: samples land in the main ring.
    return _ring->push(data, n);
}

bool StreamSource::more() const
{
    return !(_ring->closed() && _ring->size() == 0);
}

SourceStats StreamSource::stats() const
{
    SourceStats s;
    s.driver = _driver->name();
    s.sample_size = _driver->sample_size();
    s.shape = _driver->shape();
    {
        std::lock_guard<std::mutex> lk(_cfg_mtx);
        s.batch_size = _cfg.batch_size;
        s.tensor_type = tensor_type_name(_cfg.tensor_type);
    }
    s.running = _running;
    s.end_of_stream = _eos || (_ring->closed() && _ring->size() == 0);
    s.samples_received = _ring->total_pushed();
    s.samples_dropped = _ring->total_dropped();
    s.batches_emitted = _batches.load();
    s.frames_rejected = driver_frames_rejected(*_driver);
    s.buffered_samples = _ring->size();
    std::lock_guard<std::mutex> lk(_err_mtx);
    s.last_error = _last_error;
    return s;
}

} // namespace nerlsource
