/*****************************************************
 * Authors: David Leon
 *
 * TorchLrScheduler - learning rate schedules of torch workers.
 *
 *   none                  constant lr
 *   step                  lr * gamma^floor(t / step_size)
 *   multistep             lr * gamma^(number of milestones <= t)
 *   exponential           lr * gamma^t
 *   cosine                eta_min + (lr - eta_min) * (1 + cos(pi * t / t_max)) / 2
 *   cosine_warm_restarts  SGDR: cosine cycles of t_0, t_0 * t_mult, ... steps
 *   onecycle              cosine warm up to max_lr for pct_start of total_steps, then down to
 *                         max_lr / div_factor / final_div_factor
 *   plateau               lr *= factor when the train loss did not improve (relative threshold)
 *                         for more than patience steps, never below min_lr
 *   linear_warmup         constant lr after warmup
 *
 * warmup_steps > 0 adds a linear warm up in front of any schedule: step t < warmup
 * uses lr * (t + 1) / warmup_steps, then the schedule starts at its own t = 0.
 * Closed forms follow torch.optim.lr_scheduler. A "step" is one scheduler step:
 * an optimizer update (lr_scheduler_step = batch) or a local epoch (epoch).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstdint>
#include <limits>
#include <string>
#include <vector>

#include "TorchTrainConfig.h"

namespace nerlnet::torchbridge
{

class LrScheduler
{
public:
    /// Validates the schedule of config (throws TorchBridgeError). base_lr = config.learning_rate.
    explicit LrScheduler(const TorchTrainConfig &config);

    /// True when the schedule changes the lr (not "none" without warm up).
    bool active() const { return _active; }
    /// Learning rate for the next optimizer update.
    double current_lr() const;
    /// Advances one scheduler step; loss drives "plateau".
    void step(double loss);
    int64_t steps() const { return _t; }
    const std::string &name() const { return _name; }

private:
    double schedule_lr(int64_t t) const; // lr of the main schedule at its own step t

    std::string _name;
    bool _active{false};
    double _base_lr;
    TorchTrainConfig::Schedule _s;
    int64_t _t{0};

    // plateau state
    double _plateau_lr;
    double _best{std::numeric_limits<double>::infinity()};
    int64_t _bad_steps{0};
};

} // namespace nerlnet::torchbridge
