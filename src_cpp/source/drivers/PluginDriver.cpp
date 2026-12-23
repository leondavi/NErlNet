// driver=plugin  path=/abs/path/libmysensor.so  [any plugin-specific keys]
// Loads a shared library implementing sdk/nerlnet_sensor.h. The complete args
// string is handed to the plugin's create().
#include "SensorDriver.h"

#include <dlfcn.h>

namespace nerlsource
{

class PluginDriver : public SensorDriver
{
public:
    ~PluginDriver() override
    {
        if (_self && _api)
        {
            if (_started) _api->stop(_self);
            _api->destroy(_self);
        }
        if (_lib) dlclose(_lib);
    }

    std::string name() const override { return _api && _api->name ? std::string("plugin:") + _api->name : "plugin"; }

    void open(const SourceParams &p) override
    {
        const std::string path = p.get("path", p.get("plugin"));
        if (path.empty()) throw SourceError("plugin driver: missing 'path=<shared library>'");
        _lib = dlopen(path.c_str(), RTLD_NOW | RTLD_LOCAL);
        if (!_lib) throw SourceError(std::string("plugin driver: dlopen failed: ") + dlerror());
        auto entry = reinterpret_cast<nerl_sensor_entry_fn>(dlsym(_lib, NERL_SENSOR_ENTRY_SYMBOL));
        if (!entry) throw SourceError("plugin driver: '" + path + "' does not export " NERL_SENSOR_ENTRY_SYMBOL "()");
        _api = entry();
        if (!_api) throw SourceError("plugin driver: entry returned NULL");
        if (_api->abi_version != NERL_SENSOR_ABI_VERSION)
            throw SourceError("plugin driver: ABI version " + std::to_string(_api->abi_version) + " != " +
                              std::to_string(NERL_SENSOR_ABI_VERSION));
        if (!_api->create || !_api->get_info || !_api->start || !_api->read || !_api->stop || !_api->destroy)
            throw SourceError("plugin driver: incomplete nerl_sensor_api table");
        char err[512] = {0};
        _self = _api->create(p.raw().c_str(), err, sizeof(err));
        if (!_self) throw SourceError(std::string("plugin create() failed: ") + (err[0] ? err : "unknown error"));
        nerl_sensor_info info{};
        if (_api->get_info(_self, &info) != NERL_SENSOR_OK || info.sample_size == 0)
            throw SourceError("plugin get_info() failed: " + last_error());
        std::vector<uint32_t> shape;
        for (uint32_t d : info.dims)
            if (d) shape.push_back(d);
        size_t prod = 1;
        for (uint32_t d : shape) prod *= d;
        if (shape.empty() || prod != info.sample_size) shape = {info.sample_size};
        set_shape(shape);
        _rate_hz = info.rate_hz;
    }

    void start() override
    {
        if (_api->start(_self) != NERL_SENSOR_OK) throw SourceError("plugin start() failed: " + last_error());
        _started = true;
    }

    void stop() override
    {
        if (_started) _api->stop(_self);
        _started = false;
    }

    int read(std::vector<float> &out, uint32_t max_samples, int timeout_ms) override
    {
        const size_t base = out.size();
        out.resize(base + static_cast<size_t>(max_samples) * _sample_size);
        int r = _api->read(_self, out.data() + base, max_samples, timeout_ms);
        if (r <= 0)
        {
            out.resize(base);
            if (r == NERL_SENSOR_ERROR) throw SourceError("plugin read() failed: " + last_error());
            return r; // timeout (0) or EOF
        }
        if (static_cast<uint32_t>(r) > max_samples) r = static_cast<int>(max_samples);
        out.resize(base + static_cast<size_t>(r) * _sample_size);
        return r;
    }

private:
    std::string last_error() const
    {
        if (_api && _api->last_error && _self)
        {
            const char *e = _api->last_error(_self);
            if (e) return e;
        }
        return "unknown error";
    }

    void *_lib{nullptr};
    const nerl_sensor_api *_api{nullptr};
    void *_self{nullptr};
    bool _started{false};
};

std::unique_ptr<SensorDriver> make_plugin_driver() { return std::make_unique<PluginDriver>(); }

} // namespace nerlsource
