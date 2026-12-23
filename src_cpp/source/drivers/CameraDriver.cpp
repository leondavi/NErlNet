// driver=camera (requires building with OpenCV: -DNERL_OPENCV=ON or AUTO)
//   device=0 | device=rtsp://... | device=/dev/video2 | device=file.mp4
//   width=64 height=64   gray=0|1   layout=chw|hwc (default chw)
//   normalize=1 (scale to [0,1])   rate_hz=<camera fps>   flip=0|1
//   labels=<comma separated floats appended to every sample> (optional)
// Without OpenCV, stream frames from Python instead (src_py/nerlSensors).
#include "SensorDriver.h"
#include "DriverUtils.h"

#ifdef NERL_HAS_OPENCV
#include <opencv2/imgproc.hpp>
#include <opencv2/videoio.hpp>
#include <sstream>
#endif

namespace nerlsource
{

#ifdef NERL_HAS_OPENCV
class CameraDriver : public SensorDriver
{
public:
    std::string name() const override { return "camera"; }

    void open(const SourceParams &p) override
    {
        _device = p.get("device", "0");
        _w = static_cast<int>(p.get_int("width", 64));
        _h = static_cast<int>(p.get_int("height", 64));
        _gray = p.get_bool("gray", false);
        _chw = p.get("layout", "chw") != "hwc";
        _normalize = p.get_bool("normalize", true);
        _flip = p.get_bool("flip", false);
        _rate_hz = p.get_double("rate_hz", 0.0);
        if (_w <= 0 || _h <= 0) throw SourceError("camera driver: width/height must be positive");
        std::stringstream ls(p.get("labels", ""));
        std::string tok;
        while (std::getline(ls, tok, ','))
            if (!tok.empty()) _labels.push_back(std::stof(tok));
        const uint32_t c = _gray ? 1 : 3;
        set_shape(_labels.empty() ? std::vector<uint32_t>{c, static_cast<uint32_t>(_h), static_cast<uint32_t>(_w)}
                                  : std::vector<uint32_t>{static_cast<uint32_t>(c * _h * _w + _labels.size())});
        open_capture();
    }

    void start() override { if (!_cap.isOpened()) open_capture(); _pacer.set_rate(_rate_hz); }
    void stop() override { _cap.release(); }

    int read(std::vector<float> &out, uint32_t max_samples, int timeout_ms) override
    {
        if (max_samples == 0) return 0;
        if (!_pacer.wait(timeout_ms)) return NERL_SENSOR_TIMEOUT;
        cv::Mat frame;
        if (!_cap.read(frame) || frame.empty()) return NERL_SENSOR_EOF;
        if (_flip) cv::flip(frame, frame, 1);
        cv::Mat resized, conv;
        cv::resize(frame, resized, cv::Size(_w, _h), 0, 0, cv::INTER_AREA);
        if (_gray) cv::cvtColor(resized, conv, cv::COLOR_BGR2GRAY);
        else cv::cvtColor(resized, conv, cv::COLOR_BGR2RGB);
        const int c = conv.channels();
        const float scale = _normalize ? 1.0f / 255.0f : 1.0f;
        const size_t base = out.size();
        out.resize(base + static_cast<size_t>(c) * _h * _w);
        float *dst = out.data() + base;
        for (int y = 0; y < _h; y++)
        {
            const unsigned char *row = conv.ptr<unsigned char>(y);
            for (int x = 0; x < _w; x++)
                for (int k = 0; k < c; k++)
                {
                    float v = row[x * c + k] * scale;
                    if (_chw) dst[static_cast<size_t>(k) * _h * _w + static_cast<size_t>(y) * _w + x] = v;
                    else dst[(static_cast<size_t>(y) * _w + x) * c + k] = v;
                }
        }
        out.insert(out.end(), _labels.begin(), _labels.end());
        return 1;
    }

private:
    void open_capture()
    {
        bool numeric = !_device.empty() && std::all_of(_device.begin(), _device.end(), ::isdigit);
        bool ok = numeric ? _cap.open(std::stoi(_device)) : _cap.open(_device);
        if (!ok) throw SourceError("camera driver: cannot open device '" + _device + "'");
    }

    std::string _device;
    int _w{64}, _h{64};
    bool _gray{false}, _chw{true}, _normalize{true}, _flip{false};
    std::vector<float> _labels;
    cv::VideoCapture _cap;
    RatePacer _pacer;
};

std::unique_ptr<SensorDriver> make_camera_driver() { return std::make_unique<CameraDriver>(); }
#else
std::unique_ptr<SensorDriver> make_camera_driver()
{
    throw SourceError("camera driver not available: Nerlnet was built without OpenCV "
                      "(install OpenCV and rebuild with -DNERL_OPENCV=ON), or stream frames "
                      "with src_py/nerlSensors (driver=tcp)");
}
#endif

} // namespace nerlsource
