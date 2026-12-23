// driver=synthetic (also DC source type "camDummy"): deterministic test signals.
//   pattern=gaussian|sine|image   (default gaussian)
//   gaussian: features=5 classes=3 labels=1 (append one-hot label) spread=1.0
//   sine:     shape=<n> channels of sin waves with noise
//   image:    shape=HxWxC moving gradient + noise in [0,1] (camera stand-in)
//   rate_hz=100   count=0 (0 = infinite)   seed=42   noise=0.05
#include "SensorDriver.h"
#include "DriverUtils.h"

#include <cmath>
#include <random>

namespace nerlsource
{

class SyntheticDriver : public SensorDriver
{
public:
    std::string name() const override { return "synthetic"; }
    bool finite() const override { return _count > 0; }

    void open(const SourceParams &p) override
    {
        _pattern = p.get("pattern", "gaussian");
        _rng.seed(static_cast<uint32_t>(p.get_int("seed", 42)));
        _noise = p.get_double("noise", 0.05);
        _count = static_cast<uint64_t>(p.get_int("count", 0));
        _rate_hz = p.get_double("rate_hz", 100.0);
        if (_pattern == "gaussian")
        {
            _features = static_cast<uint32_t>(p.get_int("features", 5));
            _classes = static_cast<uint32_t>(p.get_int("classes", 3));
            _labels = p.get_bool("labels", true);
            _spread = p.get_double("spread", 1.0);
            if (_features == 0 || _classes == 0) throw SourceError("synthetic driver: features/classes must be > 0");
            set_shape({_features + (_labels ? _classes : 0u)});
        }
        else if (_pattern == "sine")
        {
            set_shape(p.has("shape") ? SourceParams::parse_shape(p.get("shape")) : std::vector<uint32_t>{8});
        }
        else if (_pattern == "image")
        {
            set_shape(p.has("shape") ? SourceParams::parse_shape(p.get("shape")) : std::vector<uint32_t>{32, 32, 1});
        }
        else
        {
            throw SourceError("synthetic driver: unknown pattern '" + _pattern + "' (gaussian|sine|image)");
        }
        _pacer.set_rate(_rate_hz);
    }

    void start() override { _produced = 0; _pacer.set_rate(_rate_hz); }

    int read(std::vector<float> &out, uint32_t max_samples, int timeout_ms) override
    {
        uint32_t n = 0;
        while (n < max_samples)
        {
            if (_count && _produced >= _count) return n ? static_cast<int>(n) : NERL_SENSOR_EOF;
            if (!_pacer.wait(n ? 0 : timeout_ms)) break;
            generate(out);
            _produced++;
            n++;
            if (_rate_hz > 0) break;
        }
        return static_cast<int>(n);
    }

private:
    void generate(std::vector<float> &out)
    {
        std::normal_distribution<double> noise(0.0, _noise);
        if (_pattern == "gaussian")
        {
            std::uniform_int_distribution<uint32_t> pick(0, _classes - 1);
            std::normal_distribution<double> g(0.0, _spread);
            const uint32_t cls = pick(_rng);
            for (uint32_t f = 0; f < _features; f++)
                out.push_back(static_cast<float>(4.0 * cls * ((f % 2) ? 1.0 : -1.0) + g(_rng)));
            if (_labels)
                for (uint32_t c = 0; c < _classes; c++) out.push_back(c == cls ? 1.0f : 0.0f);
        }
        else if (_pattern == "sine")
        {
            const double t = static_cast<double>(_produced) / std::max(1.0, _rate_hz);
            for (size_t ch = 0; ch < _sample_size; ch++)
                out.push_back(static_cast<float>(std::sin(2 * M_PI * (0.5 + ch) * t) + noise(_rng)));
        }
        else // image
        {
            const uint32_t h = _shape[0], w = _shape.size() > 1 ? _shape[1] : 1, c = _shape.size() > 2 ? _shape[2] : 1;
            const double phase = static_cast<double>(_produced) * 0.1;
            for (uint32_t y = 0; y < h; y++)
                for (uint32_t x = 0; x < w; x++)
                    for (uint32_t k = 0; k < c; k++)
                    {
                        double v = 0.5 + 0.5 * std::sin(phase + 0.3 * x + 0.2 * y + k) + noise(_rng);
                        out.push_back(static_cast<float>(std::min(1.0, std::max(0.0, v))));
                    }
        }
    }

    std::string _pattern;
    std::mt19937 _rng;
    double _noise{0.05}, _spread{1.0};
    uint64_t _count{0}, _produced{0};
    uint32_t _features{5}, _classes{3};
    bool _labels{true};
    RatePacer _pacer;
};

std::unique_ptr<SensorDriver> make_synthetic_driver() { return std::make_unique<SyntheticDriver>(); }

} // namespace nerlsource
