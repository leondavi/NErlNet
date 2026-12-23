/*****************************************************
 * Authors: David Leon
 *
 * TorchLrScheduler - implementation (see TorchLrScheduler.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchLrScheduler.h"

#include <algorithm>
#include <cmath>

namespace nerlnet::torchbridge
{
namespace
{

constexpr double kPi = 3.14159265358979323846;

/// Cosine interpolation from start (pct = 0) to end (pct = 1), as OneCycleLR's _annealing_cos.
double annealing_cos(double start, double end, double pct)
{
    return end + (start - end) / 2.0 * (std::cos(kPi * pct) + 1.0);
}

} // namespace

LrScheduler::LrScheduler(const TorchTrainConfig &config)
    : _name(config.schedule.name), _base_lr(config.learning_rate), _s(config.schedule), _plateau_lr(config.learning_rate)
{
    _active = _name != "none" || _s.warmup_steps > 0;
}

double LrScheduler::schedule_lr(int64_t t) const
{
    const double lr0 = _base_lr;
    const double td = static_cast<double>(t);
    if (_name == "step")
    {
        return lr0 * std::pow(_s.gamma.value_or(0.1), static_cast<double>(t / _s.step_size));
    }
    if (_name == "multistep")
    {
        const auto passed = std::count_if(_s.milestones.begin(), _s.milestones.end(), [t](int64_t m) { return m <= t; });
        return lr0 * std::pow(_s.gamma.value_or(0.1), static_cast<double>(passed));
    }
    if (_name == "exponential")
    {
        return lr0 * std::pow(_s.gamma.value_or(0.95), td);
    }
    if (_name == "cosine")
    {
        return _s.eta_min + (lr0 - _s.eta_min) * (1.0 + std::cos(kPi * td / static_cast<double>(_s.t_max))) / 2.0;
    }
    if (_name == "cosine_warm_restarts")
    {
        double t_cur = 0.0, t_i = static_cast<double>(_s.t_0);
        if (_s.t_mult == 1)
        {
            t_cur = static_cast<double>(t % _s.t_0);
        }
        else
        {
            const double mult = static_cast<double>(_s.t_mult);
            const double n = std::floor(std::log(td / t_i * (mult - 1.0) + 1.0) / std::log(mult));
            t_cur = td - t_i * (std::pow(mult, n) - 1.0) / (mult - 1.0);
            t_i = t_i * std::pow(mult, n);
        }
        return _s.eta_min + (lr0 - _s.eta_min) * (1.0 + std::cos(kPi * t_cur / t_i)) / 2.0;
    }
    if (_name == "onecycle")
    {
        const double max_lr = _s.max_lr.value_or(lr0);
        const double initial_lr = max_lr / _s.div_factor;
        const double min_lr = initial_lr / _s.final_div_factor;
        const double last = static_cast<double>(_s.total_steps - 1);
        const double phase1_end = std::max(1.0, _s.pct_start * static_cast<double>(_s.total_steps) - 1.0);
        const double step = std::min(td, last); // after total_steps the lr stays at its final value
        if (step <= phase1_end) return annealing_cos(initial_lr, max_lr, step / phase1_end);
        return annealing_cos(max_lr, min_lr, (step - phase1_end) / std::max(1.0, last - phase1_end));
    }
    if (_name == "plateau")
    {
        return _plateau_lr;
    }
    return lr0; // none / linear_warmup
}

double LrScheduler::current_lr() const
{
    if (_t < _s.warmup_steps)
    {
        const double main_lr = schedule_lr(0);
        return main_lr * static_cast<double>(_t + 1) / static_cast<double>(_s.warmup_steps);
    }
    return schedule_lr(_t - _s.warmup_steps);
}

void LrScheduler::step(double loss)
{
    if (_name == "plateau" && _t >= _s.warmup_steps && std::isfinite(loss))
    {
        // ReduceLROnPlateau, mode=min, threshold_mode=rel, cooldown=0
        if (loss < _best * (1.0 - _s.threshold))
        {
            _best = loss;
            _bad_steps = 0;
        }
        else if (++_bad_steps > _s.patience)
        {
            _plateau_lr = std::max(_plateau_lr * _s.factor, _s.min_lr);
            _bad_steps = 0;
        }
    }
    _t++;
}

} // namespace nerlnet::torchbridge
