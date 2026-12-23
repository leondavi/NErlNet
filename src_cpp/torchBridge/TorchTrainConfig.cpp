/*****************************************************
 * Authors: David Leon
 *
 * TorchTrainConfig - implementation (see TorchTrainConfig.h)
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchTrainConfig.h"

#include <algorithm>
#include <cctype>
#include <cmath>
#include <functional>
#include <initializer_list>

namespace nerlnet::torchbridge
{
namespace
{

std::string lower_trim(const std::string &s)
{
    size_t b = 0, e = s.size();
    while (b < e && std::isspace(static_cast<unsigned char>(s[b]))) b++;
    while (e > b && std::isspace(static_cast<unsigned char>(s[e - 1]))) e--;
    std::string r = s.substr(b, e - b);
    std::transform(r.begin(), r.end(), r.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return r;
}

/// Reads train params with key aliases; blank values count as missing.
class ParamReader
{
public:
    explicit ParamReader(const TrainParamsMap &params) : _params(params) {}

    std::optional<std::string> text(std::initializer_list<const char *> keys) const
    {
        for (const char *key : keys)
        {
            auto it = _params.find(key);
            if (it != _params.end() && !lower_trim(it->second).empty())
            {
                _key = key;
                return it->second;
            }
        }
        return std::nullopt;
    }

    double real(std::initializer_list<const char *> keys, double fallback) const
    {
        auto v = text(keys);
        return v ? to_real(*_key, *v) : fallback;
    }

    std::optional<double> optional_real(std::initializer_list<const char *> keys) const
    {
        auto v = text(keys);
        return v ? std::optional<double>(to_real(*_key, *v)) : std::nullopt;
    }

    int64_t integer(std::initializer_list<const char *> keys, int64_t fallback) const
    {
        auto v = text(keys);
        return v ? to_integer(*_key, *v) : fallback;
    }

    bool flag(std::initializer_list<const char *> keys, bool fallback) const
    {
        auto v = text(keys);
        return v ? to_flag(*_key, *v) : fallback;
    }

    static double to_real(const std::string &key, const std::string &value)
    {
        const std::string t = lower_trim(value);
        // fractions such as "1/255" (input_scale)
        const size_t slash = t.find('/');
        if (slash != std::string::npos)
        {
            const double num = to_real(key, t.substr(0, slash)), den = to_real(key, t.substr(slash + 1));
            if (den == 0.0) throw TorchBridgeError("train param '" + key + "': division by zero in '" + value + "'");
            return num / den;
        }
        size_t used = 0;
        double v = 0;
        try
        {
            v = std::stod(t, &used);
        }
        catch (const std::exception &)
        {
            used = 0;
        }
        if (used == 0 || used != t.size() || !std::isfinite(v))
        {
            throw TorchBridgeError("train param '" + key + "' must be a number, got '" + value + "'");
        }
        return v;
    }

    static int64_t to_integer(const std::string &key, const std::string &value)
    {
        const double v = to_real(key, value);
        if (std::floor(v) != v) throw TorchBridgeError("train param '" + key + "' must be an integer, got '" + value + "'");
        return static_cast<int64_t>(v);
    }

    static bool to_flag(const std::string &key, const std::string &value)
    {
        const std::string v = lower_trim(value);
        if (v == "1" || v == "true" || v == "yes" || v == "on") return true;
        if (v == "0" || v == "false" || v == "no" || v == "off") return false;
        throw TorchBridgeError("train param '" + key + "' must be true/false, got '" + value + "'");
    }

private:
    const TrainParamsMap &_params;
    mutable std::optional<std::string> _key; // key of the last successful lookup
};

ModelDtypePolicy parse_model_dtype(const std::string &value)
{
    const std::string v = lower_trim(value);
    if (v == "auto") return ModelDtypePolicy::Auto;
    if (v == "float32" || v == "float" || v == "fp32") return ModelDtypePolicy::Float32;
    if (v == "float16" || v == "half" || v == "fp16") return ModelDtypePolicy::Float16;
    if (v == "bfloat16" || v == "bf16") return ModelDtypePolicy::BFloat16;
    if (v == "match_input" || v == "match") return ModelDtypePolicy::MatchInput;
    throw TorchBridgeError("train param 'model_dtype' must be auto|float32|float16|bfloat16|match_input, got '" + value + "'");
}

void validate_device(const std::string &device)
{
    const std::string d = lower_trim(device);
    if (d == "auto" || d == "cpu" || d == "cuda" || d == "mps") return;
    if (d.rfind("cuda:", 0) == 0 && d.size() > 5 &&
        std::all_of(d.begin() + 5, d.end(), [](unsigned char c) { return std::isdigit(c); }))
    {
        return;
    }
    throw TorchBridgeError("train param 'device' must be auto|cpu|cuda|cuda:N|mps, got '" + device + "'");
}

/// Real numbers of a list value: "0.9x0.999", "1.0,2.0", "[1, 2]".
std::vector<double> parse_real_list(const std::string &key, const std::string &value)
{
    std::vector<double> out;
    std::string token;
    for (char ch : value + ",")
    {
        if (std::isdigit(static_cast<unsigned char>(ch)) || ch == '.' || ch == 'e' || ch == 'E' || ch == '-' || ch == '+')
        {
            token.push_back(ch);
        }
        else if (!token.empty())
        {
            out.push_back(ParamReader::to_real(key, token));
            token.clear();
        }
    }
    return out;
}

void set_betas(TorchTrainConfig &c, const std::string &key, const std::string &value)
{
    const auto betas = parse_real_list(key, value);
    if (betas.size() != 2) throw TorchBridgeError("train param '" + key + "' must hold 2 numbers, e.g. 0.9x0.999");
    c.optim.beta1 = betas[0];
    c.optim.beta2 = betas[1];
}

/// Setter of one optimizer / scheduler key (shared by flat train_params and *_args strings).
using KeySetter = std::function<void(TorchTrainConfig &, const std::string &key, const std::string &value)>;

KeySetter real_into(std::optional<double> TorchTrainConfig::Optim::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.optim.*field = ParamReader::to_real(k, v); };
}
KeySetter real_into(double TorchTrainConfig::Optim::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.optim.*field = ParamReader::to_real(k, v); };
}
KeySetter flag_into(bool TorchTrainConfig::Optim::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.optim.*field = ParamReader::to_flag(k, v); };
}
KeySetter int_into(int64_t TorchTrainConfig::Optim::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.optim.*field = ParamReader::to_integer(k, v); };
}
KeySetter real_into(double TorchTrainConfig::Schedule::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.schedule.*field = ParamReader::to_real(k, v); };
}
KeySetter real_into(std::optional<double> TorchTrainConfig::Schedule::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.schedule.*field = ParamReader::to_real(k, v); };
}
KeySetter int_into(int64_t TorchTrainConfig::Schedule::*field)
{
    return [field](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.schedule.*field = ParamReader::to_integer(k, v); };
}

/// Optimizer hyper-parameters: accepted as flat train_params and inside optimizer_args.
const std::map<std::string, KeySetter> &optimizer_keys()
{
    using O = TorchTrainConfig::Optim;
    static const std::map<std::string, KeySetter> keys = {
        {"momentum", real_into(&O::momentum)},
        {"weight_decay", real_into(&O::weight_decay)},
        {"wd", real_into(&O::weight_decay)},
        {"eps", real_into(&O::eps)},
        {"epsilon", real_into(&O::eps)},
        {"beta1", real_into(&O::beta1)},
        {"beta2", real_into(&O::beta2)},
        {"betas", set_betas},
        {"dampening", real_into(&O::dampening)},
        {"nesterov", flag_into(&O::nesterov)},
        {"amsgrad", flag_into(&O::amsgrad)},
        {"alpha", real_into(&O::alpha)},
        {"centered", flag_into(&O::centered)},
        {"lr_decay", real_into(&O::lr_decay)},
        {"initial_accumulator_value", real_into(&O::initial_accumulator_value)},
        {"history_size", int_into(&O::history_size)},
        {"max_iter", int_into(&O::max_iter)},
        {"line_search_fn", [](TorchTrainConfig &c, const std::string &k, const std::string &v) {
             const std::string fn = lower_trim(v);
             if (fn != "none" && fn != "strong_wolfe") throw TorchBridgeError("train param '" + k + "' must be none|strong_wolfe, got '" + v + "'");
             c.optim.line_search_fn = fn;
         }},
        {"momentum_decay", real_into(&O::momentum_decay)},
        {"decoupled_weight_decay", flag_into(&O::decoupled_weight_decay)},
        {"rho", real_into(&O::rho)},
        {"grad_clip", [](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.grad_clip = ParamReader::to_real(k, v); }},
        {"max_grad_norm", [](TorchTrainConfig &c, const std::string &k, const std::string &v) { c.grad_clip = ParamReader::to_real(k, v); }},
    };
    return keys;
}

/// LR schedule parameters: accepted as flat train_params and inside lr_scheduler_args.
const std::map<std::string, KeySetter> &scheduler_keys()
{
    using S = TorchTrainConfig::Schedule;
    static const std::map<std::string, KeySetter> keys = {
        {"warmup_steps", int_into(&S::warmup_steps)},
        {"step_size", int_into(&S::step_size)},
        {"gamma", real_into(&S::gamma)},
        {"milestones", [](TorchTrainConfig &c, const std::string &, const std::string &v) { c.schedule.milestones = parse_shape_value(v); }},
        {"t_max", int_into(&S::t_max)},
        {"eta_min", real_into(&S::eta_min)},
        {"t_0", int_into(&S::t_0)},
        {"t_mult", int_into(&S::t_mult)},
        {"max_lr", real_into(&S::max_lr)},
        {"total_steps", int_into(&S::total_steps)},
        {"pct_start", real_into(&S::pct_start)},
        {"div_factor", real_into(&S::div_factor)},
        {"final_div_factor", real_into(&S::final_div_factor)},
        {"factor", real_into(&S::factor)},
        {"patience", int_into(&S::patience)},
        {"threshold", real_into(&S::threshold)},
        {"min_lr", real_into(&S::min_lr)},
    };
    return keys;
}

std::string keys_list(const std::map<std::string, KeySetter> &keys)
{
    std::string out;
    for (const auto &entry : keys) out += (out.empty() ? "" : ", ") + entry.first;
    return out;
}

/// Applies "key=value" pairs separated by ',', ';' or spaces.
void apply_args(TorchTrainConfig &config, const std::string &args, const std::map<std::string, KeySetter> &keys, const char *what)
{
    std::string item;
    auto apply = [&](const std::string &raw) {
        const std::string pair = lower_trim(raw);
        if (pair.empty() || pair == "none") return;
        const size_t eq = pair.find('=');
        if (eq == std::string::npos) throw TorchBridgeError(std::string(what) + ": expected key=value, got '" + raw + "'");
        const std::string key = lower_trim(pair.substr(0, eq)), value = lower_trim(pair.substr(eq + 1));
        auto it = keys.find(key);
        if (it == keys.end()) throw TorchBridgeError(std::string(what) + ": unknown key '" + key + "' (" + keys_list(keys) + ")");
        it->second(config, key, value);
    };
    for (char c : args)
    {
        if (c == ',' || c == ';' || c == ' ')
        {
            apply(item);
            item.clear();
        }
        else
        {
            item.push_back(c);
        }
    }
    apply(item);
}

WeightInit parse_weight_init(const std::string &value)
{
    const std::string v = lower_trim(value);
    if (v == "default") return WeightInit::Default;
    if (v == "xavier_uniform" || v == "glorot_uniform") return WeightInit::XavierUniform;
    if (v == "xavier_normal" || v == "glorot_normal") return WeightInit::XavierNormal;
    if (v == "kaiming_uniform" || v == "he_uniform") return WeightInit::KaimingUniform;
    if (v == "kaiming_normal" || v == "he_normal") return WeightInit::KaimingNormal;
    if (v == "orthogonal") return WeightInit::Orthogonal;
    if (v == "zeros") return WeightInit::Zeros;
    throw TorchBridgeError("train param 'init' must be default|xavier_uniform|xavier_normal|kaiming_uniform|kaiming_normal|orthogonal|zeros, got '" +
                           value + "'");
}

std::string canonical_scheduler_name(const std::string &value)
{
    std::string v = lower_trim(value);
    std::replace(v.begin(), v.end(), '-', '_');
    static const std::vector<std::string> names = {"none", "step", "multistep", "exponential", "cosine", "cosine_warm_restarts",
                                                   "onecycle", "plateau", "linear_warmup"};
    if (v == "steplr") v = "step";
    if (v == "one_cycle") v = "onecycle";
    if (v == "reduce_on_plateau") v = "plateau";
    if (v == "warmup") v = "linear_warmup";
    if (std::find(names.begin(), names.end(), v) == names.end())
    {
        throw TorchBridgeError("train param 'lr_scheduler' must be none|step|multistep|exponential|cosine|cosine_warm_restarts|onecycle|"
                               "plateau|linear_warmup, got '" + value + "'");
    }
    return v;
}

void require(bool ok, const std::string &message)
{
    if (!ok) throw TorchBridgeError(message);
}

/// Range checks after every key was applied.
void validate(const TorchTrainConfig &c)
{
    const auto &o = c.optim;
    require(c.learning_rate > 0.0, "train param 'lr' must be > 0");
    require(c.epochs >= 1, "train param 'epochs' must be >= 1");
    require(c.grad_clip >= 0.0, "train param 'grad_clip' / 'max_grad_norm' must be >= 0");
    require(c.grad_accum_steps >= 1, "train param 'grad_accum_steps' must be >= 1");
    require(c.batch_size >= 0, "train param 'batch_size' must be >= 0");
    require(c.num_threads >= 0, "train param 'num_threads' must be >= 0");
    require(c.fedprox_mu >= 0.0, "train param 'fedprox_mu' must be >= 0");
    require(c.label_smoothing >= 0.0 && c.label_smoothing < 1.0, "train param 'label_smoothing' must be in [0, 1)");
    for (double w : c.class_weights) require(w >= 0.0, "train param 'class_weights' must be >= 0");
    require(!o.momentum || *o.momentum >= 0.0, "optimizer momentum must be >= 0");
    require(!o.weight_decay || *o.weight_decay >= 0.0, "optimizer weight_decay must be >= 0");
    require(!o.eps || *o.eps >= 0.0, "optimizer eps must be >= 0");
    require((!o.beta1 || (*o.beta1 >= 0.0 && *o.beta1 < 1.0)) && (!o.beta2 || (*o.beta2 >= 0.0 && *o.beta2 < 1.0)),
            "optimizer betas must be in [0, 1)");
    require(o.alpha >= 0.0 && o.rho >= 0.0 && o.rho <= 1.0, "optimizer alpha must be >= 0 and rho in [0, 1]");
    require(o.lr_decay >= 0.0 && o.initial_accumulator_value >= 0.0, "adagrad lr_decay / initial_accumulator_value must be >= 0");
    require(o.history_size >= 1 && o.max_iter >= 1, "lbfgs history_size / max_iter must be >= 1");
    require(!(o.nesterov && c.optimizer == "sgd" && (o.momentum.value_or(0.9) <= 0.0 || o.dampening != 0.0)),
            "sgd nesterov requires momentum > 0 and dampening = 0");

    const auto &s = c.schedule;
    require(s.warmup_steps >= 0, "lr_scheduler warmup_steps must be >= 0");
    const std::string &n = s.name;
    if (n == "step") require(s.step_size >= 1, "lr_scheduler step needs step_size >= 1");
    if (n == "multistep")
    {
        require(!s.milestones.empty(), "lr_scheduler multistep needs milestones, e.g. milestones=10x20x30");
        require(std::is_sorted(s.milestones.begin(), s.milestones.end()), "lr_scheduler milestones must be increasing");
    }
    if (n == "cosine") require(s.t_max >= 1, "lr_scheduler cosine needs t_max >= 1");
    if (n == "cosine_warm_restarts") require(s.t_0 >= 1 && s.t_mult >= 1, "lr_scheduler cosine_warm_restarts needs t_0 >= 1 and t_mult >= 1");
    if (n == "onecycle")
    {
        require(s.total_steps >= 2, "lr_scheduler onecycle needs total_steps >= 2");
        require(s.pct_start > 0.0 && s.pct_start < 1.0, "lr_scheduler onecycle pct_start must be in (0, 1)");
        require(s.div_factor > 0.0 && s.final_div_factor > 0.0, "lr_scheduler onecycle div factors must be > 0");
        require(!s.max_lr || *s.max_lr > 0.0, "lr_scheduler onecycle max_lr must be > 0");
    }
    if (n == "plateau") require(s.factor > 0.0 && s.factor < 1.0 && s.patience >= 0 && s.min_lr >= 0.0,
                                "lr_scheduler plateau needs 0 < factor < 1, patience >= 0, min_lr >= 0");
    require(!s.gamma || *s.gamma > 0.0, "lr_scheduler gamma must be > 0");
    require(s.eta_min >= 0.0, "lr_scheduler eta_min must be >= 0");
}

} // namespace

std::vector<int64_t> parse_shape_value(const std::string &text)
{
    std::vector<int64_t> dims;
    std::string token;
    auto flush = [&]() {
        if (!token.empty())
        {
            dims.push_back(ParamReader::to_integer("shape", token));
            token.clear();
        }
    };
    for (char ch : text)
    {
        if (std::isdigit(static_cast<unsigned char>(ch)) || ch == '-' || ch == '.')
            token.push_back(ch);
        else
            flush();
    }
    flush();
    return dims;
}

std::string canonical_optimizer_name(const std::string &value)
{
    std::string v = lower_trim(value);
    std::replace(v.begin(), v.end(), '-', '_');
    // legacy OptimizerEnum codes: GD=0 CGD=1 SGD=2 QUASINEUTON=3 LVM=4 ADAM=5
    if (v == "0" || v == "1" || v == "2" || v == "sgd" || v == "gd" || v == "cgd") return "sgd";
    if (v == "3" || v == "4" || v == "5" || v == "adam") return "adam";
    if (v == "l_bfgs") return "lbfgs";
    static const std::vector<std::string> names = {"adamw", "rmsprop", "adagrad", "lbfgs", "adamax", "nadam", "radam", "adadelta", "lion"};
    if (std::find(names.begin(), names.end(), v) != names.end()) return v;
    throw TorchBridgeError("train param 'optimizer' must be sgd|adam|adamw|rmsprop|adagrad|lbfgs|adamax|nadam|radam|adadelta|lion, got '" +
                           value + "'");
}

std::string canonical_loss_name(const std::string &value)
{
    std::string v = lower_trim(value);
    std::replace(v.begin(), v.end(), '-', '_');
    // legacy LossMethodEnum codes: SSE=1 MSE=2 NSE=3 MINKOWSKIE=4 WSE=5 CEE=6 MAE=7 CEE3D=8
    if (v == "1" || v == "2" || v == "3" || v == "5" || v == "mse" || v == "sse") return "mse";
    if (v == "4" || v == "7" || v == "l1" || v == "mae") return "l1";
    if (v == "6" || v == "8" || v == "cross_entropy" || v == "ce" || v == "cee") return "cross_entropy";
    if (v == "smooth_l1") return "smooth_l1";
    if (v == "huber") return "huber";
    if (v == "bce") return "bce";
    if (v == "bce_logits" || v == "bce_with_logits") return "bce_logits";
    if (v == "nll") return "nll";
    if (v == "kl_div" || v == "kl") return "kl_div";
    throw TorchBridgeError("train param 'loss' must be mse|l1|smooth_l1|huber|cross_entropy|bce|bce_logits|nll|kl_div, got '" +
                           value + "'");
}

std::string model_dtype_policy_name(ModelDtypePolicy policy)
{
    switch (policy)
    {
        case ModelDtypePolicy::Auto: return "auto";
        case ModelDtypePolicy::Float32: return "float32";
        case ModelDtypePolicy::Float16: return "float16";
        case ModelDtypePolicy::BFloat16: return "bfloat16";
        case ModelDtypePolicy::MatchInput: return "match_input";
    }
    return "auto";
}

std::string weight_init_name(WeightInit init)
{
    switch (init)
    {
        case WeightInit::Default: return "default";
        case WeightInit::XavierUniform: return "xavier_uniform";
        case WeightInit::XavierNormal: return "xavier_normal";
        case WeightInit::KaimingUniform: return "kaiming_uniform";
        case WeightInit::KaimingNormal: return "kaiming_normal";
        case WeightInit::Orthogonal: return "orthogonal";
        case WeightInit::Zeros: return "zeros";
    }
    return "default";
}

bool is_optimizer_param(const std::string &key)
{
    if (key == param::GRAD_CLIP || key == param::MAX_GRAD_NORM) return false; // applied per step, no rebuild needed
    return key == param::OPTIMIZER || key == param::OPTIMIZER_ALT || key == param::OPTIMIZER_ARGS || optimizer_keys().count(key) > 0;
}

bool is_scheduler_param(const std::string &key)
{
    return key == param::LR_SCHEDULER || key == param::LR_SCHEDULER_ARGS || key == param::LR_SCHEDULER_STEP ||
           key == param::LEARNING_RATE || key == param::LEARNING_RATE_ALT || scheduler_keys().count(key) > 0;
}

void apply_optimizer_args(TorchTrainConfig &config, const std::string &optimizer_args)
{
    apply_args(config, optimizer_args, optimizer_keys(), "optimizer_args");
}

void apply_scheduler_args(TorchTrainConfig &config, const std::string &scheduler_args)
{
    apply_args(config, scheduler_args, scheduler_keys(), "lr_scheduler_args");
}

TorchTrainConfig parse_train_config(const TrainParamsMap &params)
{
    const ParamReader p(params);
    TorchTrainConfig c;

    c.model_path = p.text({param::MODEL_PATH}).value_or("");
    c.model_spec = p.text({param::MODEL_SPEC}).value_or("");

    c.learning_rate = p.real({param::LEARNING_RATE, param::LEARNING_RATE_ALT}, c.learning_rate);
    c.epochs = p.integer({param::EPOCHS}, c.epochs);
    if (auto opt = p.text({param::OPTIMIZER, param::OPTIMIZER_ALT})) c.optimizer = canonical_optimizer_name(*opt);
    // flat hyper-parameter keys, then optimizer_args (which wins)
    for (const auto &entry : optimizer_keys())
    {
        if (auto v = p.text({entry.first.c_str()})) entry.second(c, entry.first, lower_trim(*v));
    }
    if (auto args = p.text({param::OPTIMIZER_ARGS})) apply_optimizer_args(c, *args);

    if (auto sched = p.text({param::LR_SCHEDULER})) c.schedule.name = canonical_scheduler_name(*sched);
    for (const auto &entry : scheduler_keys())
    {
        if (auto v = p.text({entry.first.c_str()})) entry.second(c, entry.first, lower_trim(*v));
    }
    if (auto args = p.text({param::LR_SCHEDULER_ARGS})) apply_scheduler_args(c, *args);
    if (auto unit = p.text({param::LR_SCHEDULER_STEP}))
    {
        const std::string u = lower_trim(*unit);
        if (u != "batch" && u != "epoch") throw TorchBridgeError("train param 'lr_scheduler_step' must be batch|epoch, got '" + *unit + "'");
        c.schedule.per_epoch = u == "epoch";
    }

    if (auto loss = p.text({param::LOSS, param::LOSS_ALT})) c.loss = canonical_loss_name(*loss);
    c.huber_delta = p.real({param::HUBER_DELTA}, c.huber_delta);
    c.label_smoothing = p.real({param::LABEL_SMOOTHING}, c.label_smoothing);
    if (auto weights = p.text({param::CLASS_WEIGHTS}))
    {
        c.class_weights = parse_real_list(param::CLASS_WEIGHTS, *weights);
        if (c.class_weights.empty()) throw TorchBridgeError("train param 'class_weights' must list one weight per class, e.g. 1.0x2.0x1.0");
    }
    c.grad_accum_steps = p.integer({param::GRAD_ACCUM_STEPS}, c.grad_accum_steps);
    c.batch_size = p.integer({param::BATCH_SIZE}, c.batch_size);
    c.shuffle = p.flag({param::SHUFFLE}, c.shuffle);

    if (auto shape = p.text({param::INPUT_SHAPE})) c.input_shape = parse_shape_value(*shape);
    if (auto shape = p.text({param::LABELS_SHAPE})) c.labels_shape = parse_shape_value(*shape);
    c.labels_offset = p.text({param::LABELS_OFFSET}).value_or("default");

    c.w_init_rand = p.flag({param::W_INIT_RAND}, c.w_init_rand);
    if (p.text({param::SEED})) c.seed = p.integer({param::SEED}, 0);
    if (auto init = p.text({param::INIT})) c.init = parse_weight_init(*init);

    if (auto device = p.text({param::DEVICE}))
    {
        validate_device(*device);
        c.device = lower_trim(*device);
    }
    c.num_threads = p.integer({param::NUM_THREADS}, c.num_threads);
    if (auto dtype = p.text({param::MODEL_DTYPE})) c.model_dtype = parse_model_dtype(*dtype);
    c.input_scale = p.real({param::INPUT_SCALE}, c.input_scale);
    if (auto out = p.text({param::OUTPUT_TYPE})) c.output_type = nerltensor_type_from_name(lower_trim(*out));
    c.fl_include_buffers = p.flag({param::FL_INCLUDE_BUFFERS}, c.fl_include_buffers);
    c.fl_reset_optimizer = p.flag({param::FL_RESET_OPTIMIZER}, c.fl_reset_optimizer);
    c.fedprox_mu = p.real({param::FEDPROX_MU}, c.fedprox_mu);

    validate(c);
    return c;
}

} // namespace nerlnet::torchbridge
