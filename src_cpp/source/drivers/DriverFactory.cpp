#include "SensorDriver.h"

namespace nerlsource
{

std::unique_ptr<SensorDriver> make_csv_driver();
std::unique_ptr<SensorDriver> make_synthetic_driver();
std::unique_ptr<SensorDriver> make_tcp_driver();
std::unique_ptr<SensorDriver> make_udp_driver();
std::unique_ptr<SensorDriver> make_push_driver();
std::unique_ptr<SensorDriver> make_plugin_driver();
std::unique_ptr<SensorDriver> make_camera_driver();

void SensorDriver::set_shape(const std::vector<uint32_t> &shape)
{
    if (shape.empty()) throw SourceError("empty sample shape");
    size_t n = 1;
    for (uint32_t d : shape)
    {
        if (d == 0) throw SourceError("zero dimension in sample shape");
        n *= d;
    }
    _shape = shape;
    _sample_size = n;
}

std::unique_ptr<SensorDriver> make_driver(const std::string &driver_name)
{
    if (driver_name == "csv") return make_csv_driver();
    if (driver_name == "synthetic" || driver_name == "camdummy" || driver_name == "dummy") return make_synthetic_driver();
    if (driver_name == "tcp") return make_tcp_driver();
    if (driver_name == "udp") return make_udp_driver();
    if (driver_name == "push" || driver_name == "http") return make_push_driver();
    if (driver_name == "plugin") return make_plugin_driver();
    if (driver_name == "camera" || driver_name == "opencv") return make_camera_driver();
    std::string names;
    for (const auto &n : available_drivers()) names += (names.empty() ? "" : "|") + n;
    throw SourceError("unknown sensor driver '" + driver_name + "' (available: " + names + ")");
}

std::vector<std::string> available_drivers()
{
    std::vector<std::string> d{"csv", "synthetic", "tcp", "udp", "push", "plugin"};
#ifdef NERL_HAS_OPENCV
    d.push_back("camera");
#endif
    return d;
}

} // namespace nerlsource
