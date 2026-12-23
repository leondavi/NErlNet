#!/usr/bin/env python3
"""Generates tests/optimizer_reference_data.h - reference optimizer / lr schedule trajectories.

Author: David Leon

Every case runs a few optimizer steps of PyTorch (torch.optim, float64, single
tensor code path) on a small deterministic problem
    loss(p) = sum(w * (p - c)^2) + 0.05 * sum(p^4)
and records the parameters after the last step. torch_bridge_tests replays the
same steps with the bridge's optimizers (built from train_params) and compares.
Lion is not part of torch.optim: its reference is the update rule of the paper
(Chen et al. 2023), written out below.

Schedules: the learning rate used by each of the first steps of a
torch.optim.lr_scheduler (SGD, lr = 0.1), plateau driven by a fixed loss sequence.

Usage: python3 generate_optimizer_reference.py > optimizer_reference_data.h
"""
import torch

P0 = [0.5, -1.2, 2.0, 0.0, -0.3]
C = [1.0, -0.5, 0.25, 0.8, -1.0]
W = [1.0, 2.0, 0.5, 1.5, 3.0]
STEPS = 12

# (case name, torch.optim class or "lion", constructor kwargs, train_params for the bridge, steps)
CASES = [
    ("sgd_momentum_dampening", torch.optim.SGD, dict(lr=0.05, momentum=0.9, dampening=0.1, weight_decay=0.01),
     {"optimizer": "sgd", "lr": "0.05", "momentum": "0.9", "dampening": "0.1", "weight_decay": "0.01"}, STEPS),
    ("sgd_nesterov", torch.optim.SGD, dict(lr=0.05, momentum=0.9, nesterov=True),
     {"optimizer": "sgd", "lr": "0.05", "optimizer_args": "momentum=0.9,nesterov=1"}, STEPS),
    ("sgd_plain", torch.optim.SGD, dict(lr=0.05),
     {"optimizer": "sgd", "lr": "0.05", "momentum": "0"}, STEPS),
    ("adam_amsgrad", torch.optim.Adam, dict(lr=0.05, betas=(0.8, 0.99), eps=1e-6, weight_decay=0.01, amsgrad=True),
     {"optimizer": "adam", "lr": "0.05", "betas": "0.8x0.99", "eps": "1e-6", "weight_decay": "0.01", "amsgrad": "true"}, STEPS),
    ("adamw", torch.optim.AdamW, dict(lr=0.05, weight_decay=0.1),
     {"optimizer": "adamw", "lr": "0.05", "weight_decay": "0.1"}, STEPS),
    ("rmsprop_centered", torch.optim.RMSprop, dict(lr=0.01, alpha=0.9, eps=1e-6, momentum=0.5, centered=True, weight_decay=0.01),
     {"optimizer": "rmsprop", "lr": "0.01", "optimizer_args": "alpha=0.9,eps=1e-6,momentum=0.5,centered=1,weight_decay=0.01"}, STEPS),
    ("adagrad", torch.optim.Adagrad, dict(lr=0.1, lr_decay=0.01, initial_accumulator_value=0.1, eps=1e-8, weight_decay=0.01),
     {"optimizer": "adagrad", "lr": "0.1", "lr_decay": "0.01", "initial_accumulator_value": "0.1", "eps": "1e-8",
      "weight_decay": "0.01"}, STEPS),
    ("adamax", torch.optim.Adamax, dict(lr=0.05, betas=(0.85, 0.99), weight_decay=0.01),
     {"optimizer": "adamax", "lr": "0.05", "betas": "0.85x0.99", "weight_decay": "0.01"}, STEPS),
    ("nadam", torch.optim.NAdam, dict(lr=0.05, momentum_decay=0.004, weight_decay=0.01),
     {"optimizer": "nadam", "lr": "0.05", "momentum_decay": "0.004", "weight_decay": "0.01"}, STEPS),
    ("nadam_decoupled", torch.optim.NAdam, dict(lr=0.05, betas=(0.9, 0.95), weight_decay=0.1, decoupled_weight_decay=True),
     {"optimizer": "nadam", "lr": "0.05", "betas": "0.9x0.95", "weight_decay": "0.1", "decoupled_weight_decay": "1"}, STEPS),
    ("radam", torch.optim.RAdam, dict(lr=0.05, betas=(0.9, 0.9), weight_decay=0.01),
     {"optimizer": "radam", "lr": "0.05", "betas": "0.9x0.9", "weight_decay": "0.01"}, STEPS),
    ("radam_decoupled", torch.optim.RAdam, dict(lr=0.05, weight_decay=0.1, decoupled_weight_decay=True),
     {"optimizer": "radam", "lr": "0.05", "weight_decay": "0.1", "decoupled_weight_decay": "true"}, STEPS),
    ("adadelta", torch.optim.Adadelta, dict(lr=1.0, rho=0.8, eps=1e-6, weight_decay=0.01),
     {"optimizer": "adadelta", "lr": "1.0", "rho": "0.8", "eps": "1e-6", "weight_decay": "0.01"}, STEPS),
    ("lbfgs", torch.optim.LBFGS, dict(lr=1.0, max_iter=4, history_size=5),
     {"optimizer": "lbfgs", "lr": "1.0", "max_iter": "4", "history_size": "5"}, 3),
    ("lbfgs_strong_wolfe", torch.optim.LBFGS, dict(lr=1.0, max_iter=4, history_size=5, line_search_fn="strong_wolfe"),
     {"optimizer": "lbfgs", "lr": "1.0", "max_iter": "4", "history_size": "5", "line_search_fn": "strong_wolfe"}, 3),
    ("lion", "lion", dict(lr=0.01, betas=(0.9, 0.99), weight_decay=0.1),
     {"optimizer": "lion", "lr": "0.01", "weight_decay": "0.1"}, STEPS),
]


SCHED_LR = 0.1
SCHED_STEPS = 30
PLATEAU_LOSSES = [1.0, 0.9, 0.95, 0.91, 0.92, 0.93, 0.85, 0.86, 0.87, 0.88, 0.89, 0.9, 0.7, 0.71, 0.72, 0.73,
                  0.74, 0.75, 0.76, 0.77, 0.78, 0.79, 0.8, 0.81, 0.82, 0.83, 0.84, 0.85, 0.86, 0.87]

# (case name, scheduler factory, train_params for the bridge)
SCHEDULES = [
    ("step", lambda o: torch.optim.lr_scheduler.StepLR(o, step_size=4, gamma=0.5),
     {"lr_scheduler": "step", "step_size": "4", "gamma": "0.5"}),
    ("multistep", lambda o: torch.optim.lr_scheduler.MultiStepLR(o, milestones=[3, 7, 20], gamma=0.3),
     {"lr_scheduler": "multistep", "lr_scheduler_args": "milestones=3x7x20,gamma=0.3"}),
    ("exponential", lambda o: torch.optim.lr_scheduler.ExponentialLR(o, gamma=0.9),
     {"lr_scheduler": "exponential", "gamma": "0.9"}),
    ("cosine", lambda o: torch.optim.lr_scheduler.CosineAnnealingLR(o, T_max=10, eta_min=0.01),
     {"lr_scheduler": "cosine", "t_max": "10", "eta_min": "0.01"}),
    ("cosine_warm_restarts", lambda o: torch.optim.lr_scheduler.CosineAnnealingWarmRestarts(o, T_0=5, T_mult=1, eta_min=0.001),
     {"lr_scheduler": "cosine_warm_restarts", "t_0": "5", "eta_min": "0.001"}),
    ("cosine_warm_restarts_mult2", lambda o: torch.optim.lr_scheduler.CosineAnnealingWarmRestarts(o, T_0=3, T_mult=2, eta_min=0.001),
     {"lr_scheduler": "cosine_warm_restarts", "t_0": "3", "t_mult": "2", "eta_min": "0.001"}),
    ("onecycle", lambda o: torch.optim.lr_scheduler.OneCycleLR(o, max_lr=0.5, total_steps=SCHED_STEPS, pct_start=0.3),
     {"lr_scheduler": "onecycle", "max_lr": "0.5", "total_steps": str(SCHED_STEPS), "pct_start": "0.3"}),
    ("plateau", lambda o: torch.optim.lr_scheduler.ReduceLROnPlateau(o, factor=0.5, patience=2, threshold=1e-4, min_lr=0.02),
     {"lr_scheduler": "plateau", "lr_scheduler_args": "factor=0.5,patience=2,threshold=1e-4,min_lr=0.02"}),
]


def run_schedule(factory):
    p = torch.zeros(1, requires_grad=True)
    opt = torch.optim.SGD([p], lr=SCHED_LR)
    sched = factory(opt)
    lrs = []
    for i in range(SCHED_STEPS):
        lrs.append(opt.param_groups[0]["lr"])
        opt.step()
        if isinstance(sched, torch.optim.lr_scheduler.ReduceLROnPlateau):
            sched.step(PLATEAU_LOSSES[i])
        else:
            sched.step()
    return lrs


def loss_fn(p, c, w):
    return (w * (p - c) ** 2).sum() + 0.05 * (p ** 4).sum()


def run_case(cls, kwargs, steps):
    p = torch.tensor(P0, dtype=torch.float64, requires_grad=True)
    c = torch.tensor(C, dtype=torch.float64)
    w = torch.tensor(W, dtype=torch.float64)
    if cls == "lion":
        exp_avg = torch.zeros_like(p)
        lr, (b1, b2), wd = kwargs["lr"], kwargs["betas"], kwargs["weight_decay"]
        for _ in range(steps):
            p.grad = None
            loss_fn(p, c, w).backward()
            with torch.no_grad():
                g = p.grad
                p.mul_(1 - lr * wd)
                update = exp_avg * b1 + g * (1 - b1)
                p.add_(update.sign(), alpha=-lr)
                exp_avg.mul_(b2).add_(g, alpha=1 - b2)
        return p.detach().tolist()
    extra = {} if cls is torch.optim.LBFGS else {"foreach": False}
    opt = cls([p], **kwargs, **extra)

    def closure():
        opt.zero_grad()
        loss = loss_fn(p, c, w)
        loss.backward()
        return loss

    for _ in range(steps):
        if cls is torch.optim.LBFGS:
            opt.step(closure)
        else:
            closure()
            opt.step()
    return p.detach().tolist()


def main():
    print("/*****************************************************")
    print(" * Authors: David Leon")
    print(" *")
    print(" * Reference optimizer trajectories - generated by generate_optimizer_reference.py")
    print(f" * with PyTorch {torch.__version__} (float64). Do not edit by hand.")
    print(" *")
    print(" * Copyright (c) 2021 Nerlnet")
    print(" *****************************************************/")
    print("#pragma once\n")
    print("#include <map>\n#include <string>\n#include <vector>\n")
    print("namespace optimizer_reference\n{\n")
    fmt = lambda v: "{" + ", ".join(repr(float(x)) for x in v) + "}"
    print(f"const std::vector<double> kP0 = {fmt(P0)};")
    print(f"const std::vector<double> kC = {fmt(C)};")
    print(f"const std::vector<double> kW = {fmt(W)};\n")
    print("struct Case\n{\n    const char *name;\n    std::map<std::string, std::string> train_params;\n"
          "    int steps;\n    std::vector<double> expected; // parameters after `steps` updates\n};\n")
    print("const std::vector<Case> kCases = {")
    for name, cls, kwargs, params, steps in CASES:
        expected = run_case(cls, kwargs, steps)
        tp = ", ".join('{"%s", "%s"}' % kv for kv in params.items())
        print(f'    {{"{name}", {{{tp}}}, {steps}, {fmt(expected)}}},')
    print("};\n")
    print(f"constexpr double kScheduleLr = {SCHED_LR!r};")
    print(f"const std::vector<double> kPlateauLosses = {fmt(PLATEAU_LOSSES)};\n")
    print("struct Schedule\n{\n    const char *name;\n    std::map<std::string, std::string> train_params;\n"
          "    std::vector<double> lrs; // lr used by each step\n};\n")
    print("const std::vector<Schedule> kSchedules = {")
    for name, factory, params in SCHEDULES:
        tp = ", ".join('{"%s", "%s"}' % kv for kv in params.items())
        print(f'    {{"{name}", {{{tp}}}, {fmt(run_schedule(factory))}}},')
    print("};\n\n} // namespace optimizer_reference")


if __name__ == "__main__":
    main()
