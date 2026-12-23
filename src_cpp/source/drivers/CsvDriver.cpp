// driver=csv : replay a numeric CSV file as a sensor stream.
//   file=/path/data.csv   (required)
//   skip_header=0|1       (default: auto-detect a non-numeric first row)
//   delimiter=,           start_row=0   rows=0 (all)
//   loop=0|1              rate_hz=0 (0 = as fast as the source consumes)
#include "SensorDriver.h"
#include "DriverUtils.h"

#include <fstream>
#include <sstream>

namespace nerlsource
{

class CsvDriver : public SensorDriver
{
public:
    std::string name() const override { return "csv"; }
    bool finite() const override { return !_loop; }

    void open(const SourceParams &p) override
    {
        const std::string file = p.get("file", p.get("path"));
        if (file.empty()) throw SourceError("csv driver: missing 'file=<path>'");
        std::ifstream in(file, std::ios::binary);
        if (!in) throw SourceError("csv driver: cannot open '" + file + "'");
        std::stringstream ss;
        ss << in.rdbuf();
        const std::string text = ss.str();

        CsvParseOptions opts;
        const std::string delim = p.get("delimiter", ",");
        opts.delimiter = delim == "tab" || delim == "\\t" ? '\t' : delim.empty() ? ',' : delim[0];
        opts.skip_header = p.get_bool("skip_header", false);
        opts.skip_rows = static_cast<size_t>(p.get_int("start_row", 0));
        opts.max_rows = static_cast<size_t>(p.get_int("rows", 0));
        _m = parse_csv(text.data(), text.size(), opts);
        if (_m.rows == 0) throw SourceError("csv driver: '" + file + "' has no data rows");
        set_shape({static_cast<uint32_t>(_m.cols)});
        _loop = p.get_bool("loop", false);
        _rate_hz = p.get_double("rate_hz", 0.0);
        _pacer.set_rate(_rate_hz);
    }

    void start() override { _row = 0; _pacer.set_rate(_rate_hz); }

    int read(std::vector<float> &out, uint32_t max_samples, int timeout_ms) override
    {
        uint32_t produced = 0;
        while (produced < max_samples)
        {
            if (_row >= _m.rows)
            {
                if (!_loop) return produced ? static_cast<int>(produced) : NERL_SENSOR_EOF;
                _row = 0;
            }
            if (!_pacer.wait(produced ? 0 : timeout_ms)) break;
            const double *r = _m.values.data() + _row * _m.cols;
            for (size_t c = 0; c < _m.cols; c++) out.push_back(static_cast<float>(r[c]));
            _row++;
            produced++;
            if (_rate_hz > 0) break; // paced: one sample per slot
        }
        return static_cast<int>(produced);
    }

private:
    CsvMatrix _m;
    size_t _row{0};
    bool _loop{false};
    RatePacer _pacer;
};

std::unique_ptr<SensorDriver> make_csv_driver() { return std::make_unique<CsvDriver>(); }

} // namespace nerlsource
