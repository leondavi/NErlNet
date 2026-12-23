/*****************************************************
 * Nerlnet Source NIF - StreamSource
 *
 * One StreamSource per Nerlnet source entity that streams live data:
 *
 *    driver (camera / tcp / udp / plugin / synthetic / csv / push)
 *        |  capture thread (read loop)
 *        v
 *    SampleRing (bounded; drop-oldest for live sensors, block for files)
 *        |  fetch_batches()  <- Erlang transmitter (dirty IO scheduler)
 *        v
 *    NerlTensor batches  {Binary, Type}  (X = batch size, Y = sample size, Z = 1)
 *
 * Thread-safety: all public methods may be called from any scheduler thread.
 *****************************************************/
#pragma once

#include <atomic>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

#include "SourceCore.h"
#include "drivers/SensorDriver.h"

namespace nerlsource
{

struct SourceConfig
{
    std::string source_type;   // csv | camDummy | sensor (DC source type)
    std::string driver;        // resolved driver name
    NerlTensorType tensor_type{NerlTensorType::Float};
    size_t batch_size{1};
    SourceParams params;
};

struct EncodedBatch
{
    std::vector<unsigned char> bin;
    size_t num_samples{0};
};

struct SourceStats
{
    std::string driver;
    size_t sample_size{0};
    std::vector<uint32_t> shape;
    size_t batch_size{0};
    std::string tensor_type;
    bool running{false};
    bool end_of_stream{false};
    uint64_t samples_received{0};
    uint64_t samples_dropped{0};
    uint64_t batches_emitted{0};
    uint64_t frames_rejected{0};
    size_t buffered_samples{0};
    std::string last_error;
};

class StreamSource
{
public:
    // Builds the driver and validates params. Throws SourceError.
    explicit StreamSource(SourceConfig cfg);
    ~StreamSource();

    StreamSource(const StreamSource &) = delete;
    StreamSource &operator=(const StreamSource &) = delete;

    void start();
    void stop();

    // Wait up to timeout_ms for at least one full batch (or end of stream),
    // then return up to max_batches batches. A trailing partial batch is only
    // emitted at end of stream (or when flush_partial is set).
    std::vector<EncodedBatch> fetch_batches(size_t max_batches, int timeout_ms, bool flush_partial = false);

    // Push samples from Erlang (NRLS frames). Only for tcp/udp/push drivers.
    size_t push_frames(const unsigned char *data, size_t len);
    // Push raw float samples (n * sample_size values) from Erlang.
    size_t push_samples(const float *data, size_t n);

    // Change the wire type / batch size of future batches (per experiment phase:
    // e.g. the sensor produces FP32 and the phase transmits FP16).
    void set_output(NerlTensorType type, size_t batch_size);

    bool more() const; // false once end of stream reached and buffer drained
    SourceStats stats() const;
    SourceConfig config() const;

private:
    void capture_loop();
    EncodedBatch encode(const float *samples, size_t n, NerlTensorType type) const;

    SourceConfig _cfg;
    std::unique_ptr<SensorDriver> _driver;
    std::unique_ptr<SampleRing> _ring;
    std::thread _capture;
    std::atomic<bool> _running{false};
    std::atomic<bool> _eos{false};
    std::atomic<uint64_t> _batches{0};
    mutable std::mutex _cfg_mtx; // guards _cfg.tensor_type / _cfg.batch_size
    mutable std::mutex _err_mtx;
    std::string _last_error;
    std::mutex _lifecycle_mtx;
};

// Resolve the driver for a DC source type + args (e.g. camDummy -> synthetic).
std::string resolve_driver(const std::string &source_type, const SourceParams &params);

} // namespace nerlsource
