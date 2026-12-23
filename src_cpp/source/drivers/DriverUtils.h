#pragma once

#include <chrono>
#include <thread>

namespace nerlsource
{

// Paces a producer to a target rate (samples per second). rate <= 0 disables pacing.
class RatePacer
{
public:
    explicit RatePacer(double rate_hz = 0.0) { set_rate(rate_hz); }
    void set_rate(double rate_hz)
    {
        _period = rate_hz > 0 ? std::chrono::duration<double>(1.0 / rate_hz) : std::chrono::duration<double>(0);
        _next = clock::now();
    }
    // Returns false if the next slot is further than timeout_ms away (caller should return timeout).
    bool wait(int timeout_ms)
    {
        if (_period.count() <= 0) return true;
        auto now = clock::now();
        if (_next > now)
        {
            auto wait_for = std::chrono::duration_cast<std::chrono::milliseconds>(_next - now);
            if (timeout_ms >= 0 && wait_for.count() > timeout_ms)
            {
                std::this_thread::sleep_for(std::chrono::milliseconds(timeout_ms));
                return false;
            }
            std::this_thread::sleep_until(_next);
        }
        else if (now - _next > std::chrono::seconds(1))
        {
            _next = now; // fell far behind (consumer stalled): don't burst
        }
        _next += std::chrono::duration_cast<clock::duration>(_period);
        return true;
    }

private:
    using clock = std::chrono::steady_clock;
    std::chrono::duration<double> _period{0};
    clock::time_point _next{clock::now()};
};

} // namespace nerlsource
