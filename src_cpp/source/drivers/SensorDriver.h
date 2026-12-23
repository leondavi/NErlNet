/*****************************************************
 * Nerlnet Source NIF - sensor drivers
 *
 * A SensorDriver produces samples (flat float vectors of sample_size()).
 * It is driven by one capture thread owned by StreamSource:
 *     open() -> start() -> read()* -> stop()
 *
 * Built-in drivers (selected with "driver=<name>" in the source args):
 *   csv        replay a CSV file (optionally looping, at a fixed rate)
 *   synthetic  generated data: gaussian clusters, sine waves, moving image
 *   tcp        NRLS frames over TCP (server: robots/cameras connect to us)
 *   udp        NRLS frames over UDP datagrams
 *   push       samples arrive only through Erlang (HTTP /pushSamples or
 *              sourceNIF:source_push_nif/2)
 *   plugin     user shared library implementing sdk/nerlnet_sensor.h
 *   camera     OpenCV VideoCapture (only when built with NERL_OPENCV)
 *****************************************************/
#pragma once

#include <memory>
#include <string>
#include <vector>

#include "../SourceCore.h"

namespace nerlsource
{

class SensorDriver
{
public:
    virtual ~SensorDriver() = default;

    virtual std::string name() const = 0;

    // Validate params, open devices/files/sockets. Must set the sample size.
    virtual void open(const SourceParams &params) = 0;
    virtual void start() {}
    virtual void stop() {}

    // Block up to timeout_ms; append up to max_samples samples to out.
    // Return samples produced, 0 on timeout, NERL_SENSOR_EOF at end of stream.
    virtual int read(std::vector<float> &out, uint32_t max_samples, int timeout_ms) = 0;

    // Finite sources (files) are replayed without dropping data.
    virtual bool finite() const { return false; }
    // Whether the capture thread should call read() (push driver: no).
    virtual bool has_capture_loop() const { return true; }

    size_t sample_size() const { return _sample_size; }
    const std::vector<uint32_t> &shape() const { return _shape; }
    double nominal_rate_hz() const { return _rate_hz; }

protected:
    void set_shape(const std::vector<uint32_t> &shape);
    size_t _sample_size{0};
    std::vector<uint32_t> _shape;
    double _rate_hz{0.0};
};

// Factory: throws SourceError for unknown drivers or bad params.
std::unique_ptr<SensorDriver> make_driver(const std::string &driver_name);

// Names of drivers compiled into this build (for error messages / info).
std::vector<std::string> available_drivers();

} // namespace nerlsource
