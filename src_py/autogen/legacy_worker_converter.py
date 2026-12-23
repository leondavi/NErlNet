#!/usr/bin/env python3
################################################
# Nerlnet - 2021 GPL-3.0 license
# Authors: David Leon
################################################
"""Legacy (OpenNN style) worker definition -> libtorch train params.

Nerlnet 1.7.0 removed the OpenNN backend. Worker definitions written for it
(``infraType`` "opennn" / "0": modelType, layersSizes, layerTypesList,
layers_functions, lossMethod, lossArgs, lr, epochs, optimizer, optimizerArgs)
run on libtorch after this conversion. The mapping is identical to the Erlang
converter src_erl/NerlnetApp/src/Bridge/torchWorkers/nerlLegacyModel.erl (its
module doc holds the full legacy grammar); both are checked against the shared
golden file src_erl/NerlnetApp/test/data/legacy_models_golden.json.

API::

    convert(fields) -> ("ok", train_params, warnings) | ("error", reason_tuple)
    to_torch_train_params(fields) -> (train_params, warnings)   # raises LegacyConversionError

CLI::

    legacy_worker_converter.py convert-dc <dc.json> [-o out.json | --in-place] [--batch-size N]
    legacy_worker_converter.py convert-worker <worker.json> [-o out.json | --in-place] [--batch-size N]
    legacy_worker_converter.py show <dc.json | worker.json>
    legacy_worker_converter.py golden <out.json> <json files...>
"""
import argparse
import json
import os
import re
import sys

# ---- worker definition fields ----
FIELD_MODEL_TYPE = "modelType"
FIELD_LAYER_SIZES = "layersSizes"
FIELD_LAYER_TYPES = "layerTypesList"
FIELD_LAYERS_FUNCTIONS = "layers_functions"
FIELD_LOSS_METHOD = "lossMethod"
FIELD_LOSS_ARGS = "lossArgs"
FIELD_LR = "lr"
FIELD_EPOCHS = "epochs"
FIELD_OPTIMIZER = "optimizer"
FIELD_OPTIMIZER_ARGS = "optimizerArgs"
FIELD_INFRA_TYPE = "infraType"
FIELD_DS_TYPE = "distributedSystemType"
FIELD_DS_ARGS = "distributedSystemArgs"
FIELD_DS_TOKEN = "distributedSystemToken"
FIELD_BATCH_SIZES = ["batchSize", "batch_size_nerlnet", "nerlnet_batch_size"]
DEFAULT_BATCH_SIZE = "1"
LEGACY_INFRA_TYPES = ("", "0", "opennn", "onn")

# ---- layer types (LayerTypeMap) ----
L_DEFAULT, L_SCALING, L_CONV, L_PERCEPTRON, L_POOLING, L_PROBABILISTIC = 0, 1, 2, 3, 4, 5
L_LSTM, L_RECURRENT, L_UNSCALING, L_FLATTEN, L_BOUNDING, L_ACTIVATION = 6, 7, 8, 9, 10, 11
L_EMBEDDING, L_MULTIHEADATTENTION, L_LAYERNORM, L_SEQUENCEPOOLING, L_ADDITION = 12, 13, 14, 15, 16
L_TRANSFORMERENCODER, L_GROUPEDQUERYATTENTION, L_UPSAMPLING, L_CONCATENATION = 17, 18, 19, 20

LEGACY_LAYER_NAMES = {
    0: "Default", 1: "Scaling", 2: "Conv", 3: "Perceptron", 4: "Pooling", 5: "Probabilistic",
    6: "LSTM", 7: "Recurrent", 8: "Unscaling", 9: "Flatten", 10: "Bounding", 11: "Activation",
    12: "Embedding", 13: "MultiHeadAttention", 14: "LayerNorm", 15: "SequencePooling", 16: "Addition",
    17: "TransformerEncoder", 18: "GroupedQueryAttention", 19: "Upsampling", 20: "Concatenation",
}
UNSUPPORTED_LAYERS = (L_ADDITION, L_GROUPEDQUERYATTENTION, L_UPSAMPLING, L_CONCATENATION)

# ---- ActivationFunctionsMap code -> (layer-spec layer, warning or None) ----
A_TANH, A_RELU, A_GELU, A_GELU_TANH, A_SOFTMAX = 4, 6, 12, 13, 16
ACTIVATIONS = {
    1: ("hardtanh(min=0,max=1)", "activation Threshold (step) is not differentiable - using hardtanh(min=0,max=1)"),
    2: ("tanh()", "activation Sign is not differentiable - using tanh"),
    3: ("sigmoid()", None),
    4: ("tanh()", None),
    5: (None, None),            # Linear = identity, no layer
    6: ("relu()", None),
    7: ("elu()", None),
    8: ("selu()", None),
    9: ("softplus()", None),
    10: ("softsign()", None),
    11: ("hardsigmoid()", None),
    12: ("gelu()", None),
    13: ("gelu(approx=tanh)", None),
    14: ("silu()", None),
    15: ("leaky_relu()", None),
    16: ("softmax", None),       # dim depends on the shape
}
P_BINARY, P_LOGISTIC, P_COMPETITIVE, P_SOFTMAX = 1, 2, 3, 4

SCALING_NONE = 1
SCALING_METHODS = {2: "minmax", 3: "meanstd", 4: "std", 5: "log", 6: "image_minmax"}
UNSCALING_METHODS = {2: "minmax", 3: "meanstd", 4: "std", 5: "log"}
POOLING_NONE, POOLING_MAX, POOLING_AVG, POOLING_FIRSTTOKEN = 1, 2, 3, 4
BOUNDING_NONE, BOUNDING_BOUNDING = 1, 2
EMBEDDING_PLAIN, EMBEDDING_POSITIONAL = 1, 2
ATTENTION_MASK_NONE, ATTENTION_MASK_CAUSAL = 1, 2
NORMALIZATION_LAYERNORM, NORMALIZATION_RMSNORM = 1, 2

MODEL_TYPES_AUTOENCODER = ("7", "8", "9")
MODEL_TYPE_AE_CLASSIFIER = "9"

OPT_GD, OPT_CGD, OPT_SGD, OPT_QUASINEWTON, OPT_LVM, OPT_ADAM = "0", "1", "2", "3", "4", "5"
OPT_NAMES = {"gd": "0", "cgd": "1", "sgd": "2", "quasineuton": "3", "quasinewton": "3", "lvm": "4", "adam": "5"}

LOSS_SSE, LOSS_MSE, LOSS_NSE, LOSS_MINKOWSKI, LOSS_WSE, LOSS_CEE, LOSS_MAE, LOSS_CEE3D = "1", "2", "3", "4", "5", "6", "7", "8"
LOSS_NAMES = {"sse": "1", "mse": "2", "nse": "3", "minkowskie": "4", "wse": "5", "cee": "6", "mae": "7", "cee3d": "8"}
MINKOWSKI_DEFAULT_EXPONENT = 1.5
MINKOWSKI_L1_BELOW = 1.25
MINKOWSKI_L2_ABOVE = 1.75
L2_DEFAULT_REG_WEIGHT = "0.01"

CONV_TYPE_SAME = 1
DEFAULT_POOL_SIZE = 2
TRANSFORMER_FF_MULTIPLIER = 4

T_SCALING, T_UNSCALING, T_BOUNDING = "scaling", "unscaling", "bounding"
T_LAYER_SEPARATOR = "; "
T_TRAINABLE_LAYERS = ("linear", "conv2d", "batchnorm1d", "batchnorm2d", "layernorm", "embedding", "lstm", "rnn",
                      "multihead_attention", "transformer_encoder")
ADAM_DEFAULT_BETA1, ADAM_DEFAULT_BETA2 = "0.9", "0.999"

FNV_OFFSET, FNV_PRIME, SEED_MASK = 2166136261, 16777619, 0x7FFFFFFF

_NUMBER_RE = re.compile(r"^[+-]?([0-9]+\.?[0-9]*|\.[0-9]+)([eE][+-]?[0-9]+)?$")
_INTEGER_RE = re.compile(r"^[+-]?[0-9]+$")


class LegacyConversionError(Exception):
    """Raised with a reason tuple identical to the Erlang {error, Reason} term."""

    def __init__(self, reason):
        super().__init__(reason)
        self.reason = reason


def _fail(reason):
    raise LegacyConversionError(reason)


def _invalid(idx, message):
    _fail(("invalid_legacy_layer", idx, message))


# ---------------------------------------------------------------------------
# helpers shared with the Erlang implementation
# ---------------------------------------------------------------------------
def format_number(n):
    if isinstance(n, bool):
        n = int(n)
    if isinstance(n, int):
        return str(n)
    if n == float(int(n)) and abs(n) < 1.0e15:
        return str(int(n))
    return f"{n:.10f}".rstrip("0").rstrip(".")


def to_text(value):
    if value is None:
        return ""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        return format_number(value)
    if isinstance(value, (list, tuple)):
        return ",".join(to_text(v) for v in value)
    return str(value)


def _strip_entry(text):
    return text.strip("[\" \t\r\n]")


def _number_start(text):
    if not text:
        return False
    c = text[0]
    if c.isdigit() or c == ".":
        return c in "0123456789."
    if c in "+-" and len(text) > 1:
        return text[1] in "0123456789."
    return False


def _read_number(text):
    pos = 0
    sign = ""
    if text[:1] in ("-", "+"):
        sign = "-" if text[0] == "-" else ""
        pos = 1
    start = pos
    while pos < len(text) and text[pos] in "0123456789":
        pos += 1
    integer = text[start:pos]
    if pos < len(text) and text[pos] == ".":
        pos += 1
        fstart = pos
        while pos < len(text) and text[pos] in "0123456789":
            pos += 1
        frac = text[fstart:pos]
        if not integer and not frac:
            raise _SpecError(f"expected a number in '{text}'")
        return float(f"{sign}{integer or '0'}.{frac or '0'}"), text[pos:]
    if not integer:
        raise _SpecError(f"expected a number in '{text}'")
    return int(sign + integer), text[pos:]


def _read_number_list(text):
    first, rest = _read_number(text)
    numbers = [first]
    while rest[:1] == "x":
        rest = rest[1:]
        if not _number_start(rest):
            raise _SpecError(f"expected a number after 'x' in 'x{rest}'")
        n, rest = _read_number(rest)
        numbers.append(n)
    return numbers, rest


class _SpecError(Exception):
    pass


def _integral(n):
    if isinstance(n, int):
        return n
    if n == int(n):
        return int(n)
    return None


def parse_layer_spec(entry):
    """One layersSizes entry -> {"text", "dims", "params"} (raises _SpecError)."""
    text = _strip_entry(to_text(entry)).lower()
    if not text:
        raise _SpecError("empty layer size entry")
    dims = []
    rest = text
    if _number_start(text):
        numbers, rest = _read_number_list(text)
        for n in numbers:
            d = _integral(n)
            if d is None or d <= 0:
                raise _SpecError(f"layer dimensions must be positive integers in '{text}'")
            dims.append(d)
    params = {}
    while rest:
        letter = rest[0]
        rest = rest[1:]
        if not ("a" <= letter <= "z") or letter == "x":
            raise _SpecError(f"unexpected character '{letter}' in '{text}'")
        values = []
        if _number_start(rest):
            values, rest = _read_number_list(rest)
        if letter in params:
            raise _SpecError(f"parameter '{letter}' given twice in '{text}'")
        params[letter] = values
    return {"text": text, "dims": dims, "params": params}


def parse_layer_specs(layers_sizes):
    specs = []
    for idx, entry in enumerate(to_text(layers_sizes).split(",")):
        try:
            specs.append(parse_layer_spec(entry))
        except _SpecError as err:
            _fail(("layer_size_entry", idx, str(err)))
    return specs


class _Spec:
    def __init__(self, idx, spec):
        self.idx = idx
        self.dims = spec["dims"]
        self.params = spec["params"]

    def dim(self, i, default):
        return self.dims[i] if i < len(self.dims) else default

    def has(self, letter):
        return letter in self.params

    def values(self, letter):
        return self.params.get(letter, [])

    def has_value(self, letter):
        return bool(self.values(letter))

    def value(self, letter, default):
        v = self.values(letter)
        return v[0] if v else default

    def int_values(self, letter):
        out = []
        for v in self.values(letter):
            i = _integral(v)
            if i is None:
                _invalid(self.idx, f"parameter '{letter}' must be an integer")
            out.append(i)
        return out

    def int_value(self, letter, default):
        v = self.int_values(letter)
        return v[0] if v else default

    def pair_value(self, letter, default):
        v = self.int_values(letter)
        if not v:
            return [default, default]
        if len(v) == 1:
            return [v[0], v[0]]
        return [v[0], v[1]]


# ---- shapes: ("flat", F) | ("seq", S, D) | ("img", H, W, C) ----
def _shape_dims(shape):
    return list(shape[1:])


def _shape_text(shape):
    return _dims_text(_shape_dims(shape))


def _dims_text(dims):
    return "x".join(str(d) for d in dims)


def _numel(shape):
    n = 1
    for d in _shape_dims(shape):
        n *= d
    return n


def _pair_text(a, b):
    return str(a) if a == b else f"{a}x{b}"


def _layer(name, keys=()):
    if not keys:
        return f"{name}()"
    return name + "(" + ",".join(f"{k}={v}" for k, v in keys) + ")"


def _shape_param(batch, features):
    return f"[{batch},{features}]"


def _layer_name(layer_type):
    return LEGACY_LAYER_NAMES.get(layer_type, f"Unknown({layer_type})")


def _warning(ctx, message):
    idx, layer_type = ctx
    return f"layer {idx} ({_layer_name(layer_type)}): {message}"


# ---------------------------------------------------------------------------
# fields
# ---------------------------------------------------------------------------
def _lookup(fields, name):
    if name in fields:
        text = to_text(fields[name])
        if text.strip():
            return text
    return None


def _required(fields, name):
    v = _lookup(fields, name)
    if v is None:
        _fail(("missing_field", name))
    return v


def _optional(fields, name, default):
    v = _lookup(fields, name)
    return default if v is None else v


def _number_or_fail(name, text0):
    text = text0.strip()
    if not _NUMBER_RE.match(text):
        _fail(("invalid_field", name, text0))
    return float(text)


def _integer_or_fail(name, text0):
    text = text0.strip()
    if not _INTEGER_RE.match(text):
        _fail(("invalid_field", name, text0))
    return int(text)


def _required_number(fields, name, kind):
    text = _required(fields, name).strip()
    if kind == "positive":
        valid = _number_or_fail(name, text) > 0
    else:
        valid = _integer_or_fail(name, text) > 0
    if not valid:
        _fail(("invalid_field", name, text))
    return text


def _parse_int_list(text, name):
    out = []
    for entry in text.split(","):
        e = _strip_entry(entry)
        if not _INTEGER_RE.match(e):
            _fail(("invalid_field", name, text))
        out.append(int(e))
    return out


def _parse_key_values(text, name):
    result = {}
    for token in (t.strip() for t in re.split("[,;]", text)):
        if not token or "=" not in token:
            continue
        key, value = token.split("=", 1)
        key = key.strip()
        if not key:
            _fail(("invalid_field", name, text))
        result[key.lower()] = value.strip()
    return result


def _normalize_code(text):
    return text.strip().lower()


def _fnv1a(text):
    h = FNV_OFFSET
    for byte in text.encode("utf-8"):
        h = ((h ^ byte) * FNV_PRIME) & 0xFFFFFFFF
    return h


# ---------------------------------------------------------------------------
# conversion
# ---------------------------------------------------------------------------
def _check_supported(idx, layer_type, func, spec):
    unsupported = (layer_type in UNSUPPORTED_LAYERS
                   or (layer_type == L_LAYERNORM and spec.has("r"))
                   or (layer_type == L_MULTIHEADATTENTION and func == ATTENTION_MASK_CAUSAL))
    if unsupported:
        name = {L_LAYERNORM: "LayerNorm(residual r<k>)",
                L_MULTIHEADATTENTION: "MultiHeadAttention(causal mask)"}.get(layer_type, _layer_name(layer_type))
        _fail(("unsupported_legacy_layer", idx, name))
    if layer_type == L_DEFAULT:
        _invalid(idx, "type 0 (Default) is not a concrete layer type")
    if layer_type not in LEGACY_LAYER_NAMES:
        _invalid(idx, f"unknown layer type {layer_type}")


def _shape_from(idx, dims):
    if len(dims) == 1:
        return ("flat", dims[0])
    if len(dims) == 2:
        return ("seq", dims[0], dims[1])
    if len(dims) == 3:
        return ("img", dims[0], dims[1], dims[2])
    _invalid(idx, "a layer shape must have 1 to 3 dimensions")


def _first_input_shape(idx, layer_type, spec):
    if spec.has("i"):
        return _shape_from(idx, spec.int_values("i"))
    if layer_type in (L_CONV, L_POOLING):
        if len(spec.dims) >= 2:
            return ("img", spec.dim(0, 1), spec.dim(1, 1), spec.dim(2, 1))
        _invalid(idx, "a first image layer needs HxWxC dims")
    if layer_type in (L_SCALING, L_UNSCALING, L_BOUNDING, L_ACTIVATION, L_FLATTEN):
        return _shape_from(idx, spec.dims)
    if layer_type == L_EMBEDDING:
        if len(spec.dims) == 3:
            return ("flat", spec.dims[1])
        _invalid(idx, "Embedding needs VxSxD (vocabulary x sequence x embedding)")
    _invalid(idx, "cannot be the first layer without an explicit input shape i<dims> (e.g. i16x8)")


def _input_layers(shape):
    if shape[0] == "flat":
        return []
    if shape[0] == "seq":
        return [_layer("reshape", [("shape", _dims_text([shape[1], shape[2]]))])]
    _, h, w, c = shape
    if c == 1:
        return [_layer("reshape", [("shape", _dims_text([1, h, w]))])]
    return [_layer("reshape", [("shape", _dims_text([h, w, c]))]), _layer("permute", [("dims", "0x3x1x2")])]


def _softmax(shape):
    return _layer("softmax", [("dim", "2" if shape[0] == "seq" else "1")])


def _activation(ctx, code, shape):
    if code not in ACTIVATIONS:
        _invalid(ctx[0], f"unknown activation code {code}")
    layer, warning = ACTIVATIONS[code]
    if code == A_SOFTMAX:
        return [_softmax(shape)], []
    layers = [] if layer is None else [layer]
    return layers, ([] if warning is None else [_warning(ctx, warning)])


def _probabilistic_softmax(ctx, neurons, shape):
    if neurons <= 1:
        return ["sigmoid()"], [_warning(ctx, "softmax over a single output - using sigmoid")]
    return [_softmax(shape)], []


def _probabilistic_activation(ctx, code, neurons, shape):
    if code in (P_BINARY, P_LOGISTIC):
        return ["sigmoid()"], []
    if code == P_COMPETITIVE:
        layers, w = _probabilistic_softmax(ctx, neurons, shape)
        return layers, [_warning(ctx, "probabilistic activation Competitive -> softmax")] + w
    if code == P_SOFTMAX:
        return _probabilistic_softmax(ctx, neurons, shape)
    layers, w = _activation(ctx, code, shape)
    return layers, [_warning(ctx, f"probabilistic activation code {code} is interpreted as an ActivationFunctionsMap code")] + w


def _dropout_probability(ctx, spec):
    if not spec.has_value("d"):
        return []
    percent = spec.value("d", 0)
    if percent < 0 or percent >= 100:
        _invalid(ctx[0], "dropout percent must be in [0,100)")
    if percent == 0:
        return []
    return [format_number(percent / 100)]


def _dropout(ctx, spec):
    return [_layer("dropout", [("p", p)]) for p in _dropout_probability(ctx, spec)]


def _heads(idx, spec, d):
    heads = spec.int_value("h", 1)
    if heads > 0 and d % heads == 0:
        return heads
    _invalid(idx, f"h<heads> must divide the embedding dimension {d}")


def _require_image(idx, shape):
    if shape[0] != "img":
        _invalid(idx, f"expects an input of shape HxWxC, got {_shape_text(shape)}")
    return shape


def _require_sequence(idx, shape):
    if shape[0] != "seq":
        _invalid(idx, f"expects an input of shape SxD (sequence x embedding), got {_shape_text(shape)}")
    return shape[1], shape[2]


def _conv_out(idx, size, kernel, stride, padding):
    if padding >= 0 and size + 2 * padding >= kernel:
        return (size + 2 * padding - kernel) // stride + 1
    _invalid(idx, "the kernel does not fit the input (output size is not positive)")


def _positive_or_invalid(idx, values, message):
    if not all(v > 0 for v in values):
        _invalid(idx, message)


def _dims_mismatch(ctx, spec, shape, check):
    if not check:
        return []
    if not spec.dims or spec.has("i") or spec.dims == _shape_dims(shape):
        return []
    return [_warning(ctx, f"declared input {_dims_text(spec.dims)} differs from the previous layer output "
                          f"{_shape_text(shape)} - using {_shape_text(shape)}")]


def _layer_to_torch(layer_type, ctx, func, spec, shape):
    """-> (torch layers, new shape, warnings)"""
    idx = ctx[0]
    if layer_type == L_SCALING:
        w = _dims_mismatch(ctx, spec, shape, idx > 0)
        if func == SCALING_NONE:
            return [], shape, w
        if func in SCALING_METHODS:
            return [_layer(T_SCALING, [("method", SCALING_METHODS[func])])], shape, w
        _invalid(idx, f"unknown scaling method code {func}")
    if layer_type == L_UNSCALING:
        if func == SCALING_NONE:
            return [], shape, []
        if func in UNSCALING_METHODS:
            return [_layer(T_UNSCALING, [("method", UNSCALING_METHODS[func])])], shape, []
        _invalid(idx, f"unknown unscaling method code {func}")
    if layer_type == L_BOUNDING:
        if func == BOUNDING_NONE:
            return [], shape, []
        if func == BOUNDING_BOUNDING:
            keys = []
            if spec.has_value("l"):
                keys.append(("min", format_number(spec.value("l", 0))))
            if spec.has_value("u"):
                keys.append(("max", format_number(spec.value("u", 0))))
            if not keys:
                return [], shape, [_warning(ctx, "no bounds given (l<min>u<max>) - layer skipped")]
            return [_layer(T_BOUNDING, keys)], shape, []
        _invalid(idx, f"unknown bounding method code {func}")
    if layer_type == L_ACTIVATION:
        layers, w = _activation(ctx, func, shape)
        return layers, shape, w
    if layer_type == L_FLATTEN:
        if shape[0] == "flat":
            return [], shape, []
        return ["flatten()"], ("flat", _numel(shape)), []
    if layer_type in (L_PERCEPTRON, L_PROBABILISTIC):
        neurons = spec.dim(0, 0)
        _positive_or_invalid(idx, [neurons], "needs the number of neurons")
        if shape[0] == "img":
            pre, in_features, out_shape = ["flatten()"], _numel(shape), ("flat", neurons)
        elif shape[0] == "flat":
            pre, in_features, out_shape = [], shape[1], ("flat", neurons)
        else:
            pre, in_features, out_shape = [], shape[2], ("seq", shape[1], neurons)
        linear = _layer("linear", [("in", str(in_features)), ("out", str(neurons))])
        norm, norm_w = [], []
        if spec.has("b"):
            if out_shape[0] == "flat":
                norm = [_layer("batchnorm1d", [("features", str(neurons))])]
            else:
                norm_w = [_warning(ctx, "batch normalization over a sequence is not supported - skipped")]
        if layer_type == L_PERCEPTRON:
            act, act_w = _activation(ctx, func, out_shape)
        else:
            act, act_w = _probabilistic_activation(ctx, func, neurons, out_shape)
        return pre + [linear] + norm + act + _dropout(ctx, spec), out_shape, norm_w + act_w
    if layer_type == L_CONV:
        _, h, w, c = _require_image(idx, shape)
        mismatch_w = _dims_mismatch(ctx, spec, shape, idx > 0)
        kernel = spec.int_values("k")
        kernel_w = []
        if len(kernel) == 4:
            kh, kw, cin, filters = kernel
            if cin != c:
                kernel_w = [_warning(ctx, f"kernel channels {cin} differ from the input channels {c} - using {c}")]
        elif len(kernel) == 3:
            kh, kw, filters = kernel
        else:
            _invalid(idx, "kernel must be k<kh>x<kw>x<cin>x<filters> or k<kh>x<kw>x<filters>")
        _positive_or_invalid(idx, [kh, kw, filters], "kernel sizes and filters must be positive")
        sh, sw = spec.pair_value("s", 1)
        _positive_or_invalid(idx, [sh, sw], "strides must be positive")
        pad_w = []
        if not spec.has("t"):
            ph, pw = spec.pair_value("p", 0)
        elif spec.int_value("t", 0) != CONV_TYPE_SAME:
            ph, pw = 0, 0
        elif kh % 2 == 0 or kw % 2 == 0:
            ph, pw = 0, 0
            pad_w = [_warning(ctx, "Same convolution needs odd kernels - using Valid")]
        else:
            ph, pw = (kh - 1) // 2, (kw - 1) // 2
        out_shape = ("img", _conv_out(idx, h, kh, sh, ph), _conv_out(idx, w, kw, sw, pw), filters)
        keys = [("in", str(c)), ("out", str(filters)), ("k", _pair_text(kh, kw))]
        if (sh, sw) != (1, 1):
            keys.append(("stride", _pair_text(sh, sw)))
        if (ph, pw) != (0, 0):
            keys.append(("padding", _pair_text(ph, pw)))
        norm = [_layer("batchnorm2d", [("features", str(filters))])] if spec.has("b") else []
        act, act_w = _activation(ctx, func, out_shape)
        return [_layer("conv2d", keys)] + norm + act + _dropout(ctx, spec), out_shape, mismatch_w + kernel_w + pad_w + act_w
    if layer_type == L_POOLING:
        _, h, w, c = _require_image(idx, shape)
        mismatch_w = _dims_mismatch(ctx, spec, shape, idx > 0)
        if func == POOLING_NONE:
            return [], shape, mismatch_w
        if func == POOLING_MAX:
            name = "maxpool2d"
        elif func == POOLING_AVG:
            name = "avgpool2d"
        elif func == POOLING_FIRSTTOKEN:
            _invalid(idx, "FirstToken pooling applies to SequencePooling only")
        else:
            _invalid(idx, f"unknown pooling method code {func}")
        kh, kw = spec.pair_value("k", DEFAULT_POOL_SIZE)
        _positive_or_invalid(idx, [kh, kw], "pool sizes must be positive")
        sh, sw = spec.pair_value("s", 1) if spec.has_value("s") else (kh, kw)
        _positive_or_invalid(idx, [sh, sw], "strides must be positive")
        ph, pw = spec.pair_value("p", 0)
        if not (ph >= 0 and pw >= 0 and ph * 2 <= kh and pw * 2 <= kw):
            _invalid(idx, "padding must be at most half of the pool size")
        out_shape = ("img", _conv_out(idx, h, kh, sh, ph), _conv_out(idx, w, kw, sw, pw), c)
        keys = [("k", _pair_text(kh, kw))]
        if (sh, sw) != (kh, kw):
            keys.append(("stride", _pair_text(sh, sw)))
        if (ph, pw) != (0, 0):
            keys.append(("padding", _pair_text(ph, pw)))
        return [_layer(name, keys)], out_shape, mismatch_w
    if layer_type in (L_LSTM, L_RECURRENT):
        if shape[0] != "seq":
            _invalid(idx, f"expects an input of shape TxF (time steps x features), got {_shape_text(shape)}")
        t, f = shape[1], shape[2]
        units = spec.dim(0, 0)
        _positive_or_invalid(idx, [units], "needs the number of units")
        if spec.has("q"):
            out, out_shape = "seq", ("seq", t, units)
        else:
            out, out_shape = "last", ("flat", units)
        common = [("in", str(f)), ("hidden", str(units))]
        if layer_type == L_LSTM:
            w = [] if func == A_TANH else [_warning(ctx, f"libtorch LSTM cells use tanh - activation code {func} ignored")]
            return [_layer("lstm", common + [("out", out)])], out_shape, w
        if func == A_TANH:
            nonlinearity, w = "tanh", []
        elif func == A_RELU:
            nonlinearity, w = "relu", []
        else:
            nonlinearity = "tanh"
            w = [_warning(ctx, f"recurrent activation code {func} is not available (tanh|relu) - using tanh")]
        return [_layer("rnn", common + [("nonlinearity", nonlinearity), ("out", out)])], out_shape, w
    if layer_type == L_EMBEDDING:
        if len(spec.dims) != 3:
            _invalid(idx, "Embedding needs VxSxD (vocabulary x sequence x embedding)")
        v, s, d = spec.dims
        if shape != ("flat", s):
            _invalid(idx, f"expects token ids of shape {s}, got {_shape_text(shape)}")
        embedding = _layer("embedding", [("num", str(v)), ("dim", str(d))])
        if func == EMBEDDING_PLAIN:
            return [embedding] + _dropout(ctx, spec), ("seq", s, d), []
        if func == EMBEDDING_POSITIONAL:
            keys = [("dim", str(d)), ("max_len", str(s))] + [("dropout", p) for p in _dropout_probability(ctx, spec)]
            return ([embedding, _layer("positional_encoding", keys)], ("seq", s, d),
                    [_warning(ctx, "the sqrt(D) scaling of the legacy positional embedding is not applied")])
        _invalid(idx, f"unknown embedding method code {func}")
    if layer_type == L_MULTIHEADATTENTION:
        _, d = _require_sequence(idx, shape)
        heads = _heads(idx, spec, d)
        if func != ATTENTION_MASK_NONE:
            _invalid(idx, f"unknown attention mask code {func}")
        keys = [("dim", str(d)), ("heads", str(heads))] + [("dropout", p) for p in _dropout_probability(ctx, spec)]
        return [_layer("multihead_attention", keys)], shape, []
    if layer_type == L_LAYERNORM:
        _, d = _require_sequence(idx, shape)
        norm = _layer("layernorm", [("shape", str(d)), ("eps", "0.000001")])
        if func == NORMALIZATION_LAYERNORM:
            return [norm], shape, []
        if func == NORMALIZATION_RMSNORM:
            return [norm], shape, [_warning(ctx, "RMSNorm is not available in the layer-spec DSL - using layernorm (mean centered)")]
        _invalid(idx, f"unknown normalization method code {func}")
    if layer_type == L_SEQUENCEPOOLING:
        _, d = _require_sequence(idx, shape)
        modes = {POOLING_NONE: "mean", POOLING_MAX: "max", POOLING_AVG: "mean", POOLING_FIRSTTOKEN: "first"}
        if func not in modes:
            _invalid(idx, f"unknown pooling method code {func}")
        return [_layer("seq_pool", [("mode", modes[func])])], ("flat", d), []
    if layer_type == L_TRANSFORMERENCODER:
        _, d = _require_sequence(idx, shape)
        heads = _heads(idx, spec, d)
        feed_forward = spec.int_value("f", TRANSFORMER_FF_MULTIPLIER * d)
        _positive_or_invalid(idx, [feed_forward], "f<feed forward size> must be positive")
        probability = _dropout_probability(ctx, spec)
        dropout = probability[0] if probability else "0"
        if func == A_RELU:
            activation, w = "relu", []
        elif func == A_GELU:
            activation, w = "gelu", []
        elif func == A_GELU_TANH:
            activation, w = "gelu", [_warning(ctx, "GELU-Tanh feed-forward activation -> gelu (exact)")]
        else:
            activation = "relu"
            w = [_warning(ctx, f"feed-forward activation code {func} is not available (relu|gelu) - using relu")]
        keys = [("d_model", str(d)), ("nhead", str(heads)), ("ff", str(feed_forward)), ("layers", "1"),
                ("dropout", dropout), ("activation", activation), ("norm_first", "0")]
        return [_layer("transformer_encoder", keys)], shape, w
    _invalid(idx, f"unknown layer type {layer_type}")


def _loss(code, layers, loss_args):
    if code == LOSS_MSE:
        return "mse", layers, []
    if code == LOSS_SSE:
        return "mse", layers, ["loss: SSE (sum) -> mse (mean): same minimizer, gradients scaled by 1/N"]
    if code == LOSS_NSE:
        return "mse", layers, ["loss: NSE (normalized squared error) -> mse"]
    if code == LOSS_WSE:
        return "mse", layers, ["loss: WSE (weighted squared error) -> mse (class weights are not applied)"]
    if code == LOSS_MAE:
        return "l1", layers, []
    if code == LOSS_MINKOWSKI:
        exponent = _number_or_fail(FIELD_LOSS_ARGS, loss_args["minkowski"]) if "minkowski" in loss_args \
            else MINKOWSKI_DEFAULT_EXPONENT
        if exponent <= MINKOWSKI_L1_BELOW:
            name = "l1"
        elif exponent >= MINKOWSKI_L2_ABOVE:
            name = "mse"
        else:
            name = "smooth_l1"
        return name, layers, [f"loss: MinkowskiE (exponent {format_number(exponent)}) -> {name}"]
    if code == LOSS_CEE:
        return _cross_entropy(layers, [])
    if code == LOSS_CEE3D:
        return _cross_entropy(layers, ["loss: CEE3D (token cross entropy) -> cross entropy over the last dim"])
    _fail(("invalid_field", FIELD_LOSS_METHOD, code))


def _cross_entropy(layers, w):
    last = layers[-1]
    if last.startswith("softmax("):
        return ("nll", layers[:-1] + ["log_" + last],
                w + ["loss: CEE with a softmax output -> log_softmax + nll (predictions are log-probabilities)"])
    if last == "sigmoid()":
        return "bce", layers, w
    return "cross_entropy", layers, w + ["loss: CEE without a softmax / sigmoid output -> cross_entropy over the logits"]


def _optimizer(fields):
    code = _normalize_code(_optional(fields, FIELD_OPTIMIZER, OPT_ADAM))
    code = OPT_NAMES.get(code, code)
    args = _parse_key_values(_optional(fields, FIELD_OPTIMIZER_ARGS, ""), FIELD_OPTIMIZER_ARGS)
    params, warnings = {}, []
    if code == OPT_GD:
        name, params = "sgd", {"batch_size": "0"}
    elif code == OPT_SGD:
        name = "sgd"
    elif code == OPT_ADAM:
        name = "adam"
    elif code == OPT_CGD:
        name, warnings = "adam", ["optimizer: CGD (conjugate gradient) is not available - using adam"]
    elif code == OPT_QUASINEWTON:
        name, warnings = "adam", ["optimizer: QuasiNewton is not available - using adam"]
    elif code == OPT_LVM:
        name, warnings = "adam", ["optimizer: LVM (Levenberg-Marquardt) is not available - using adam"]
    else:
        name, warnings = "adam", [f"optimizer: unknown optimizer code {code} - using adam"]
    betas = {}
    for key in sorted(args):
        value = args[key]
        if key == "batch_size" and code == OPT_GD:
            warnings.append("optimizer: GD trains on the whole batch - batch_size ignored")
        elif key == "batch_size":
            if _integer_or_fail(FIELD_OPTIMIZER_ARGS, value) < 0:
                _fail(("invalid_field", FIELD_OPTIMIZER_ARGS, value))
            params["batch_size"] = value
        elif key in ("momentum", "nesterov") and name == "sgd":
            _number_or_fail(FIELD_OPTIMIZER_ARGS, value)
            params[key] = value
        elif key in ("beta1", "beta2") and name == "adam":
            _number_or_fail(FIELD_OPTIMIZER_ARGS, value)
            betas[key] = value
        elif key == "epsilon" and name == "adam":
            _number_or_fail(FIELD_OPTIMIZER_ARGS, value)
            params["eps"] = value
        elif key == "clip":
            _number_or_fail(FIELD_OPTIMIZER_ARGS, value)
            params["grad_clip"] = value
        else:
            warnings.append(f"optimizer: argument '{key}' is not used by {name} - ignored")
    if name == "sgd" and "momentum" not in params:
        params["momentum"] = "0"   # legacy (stochastic) gradient descent has no momentum by default
    if betas:
        params["betas"] = betas.get("beta1", ADAM_DEFAULT_BETA1) + "x" + betas.get("beta2", ADAM_DEFAULT_BETA2)
    params["optimizer"] = name
    return params, warnings


def _regularization(loss_args):
    reg = loss_args.get("reg", "").lower()
    if reg == "l2":
        weight = loss_args.get("reg_weight", L2_DEFAULT_REG_WEIGHT)
        _number_or_fail(FIELD_LOSS_ARGS, weight)
        return {"weight_decay": weight}, []
    if reg == "l1":
        return {}, ["regularization: L1 is not available - ignored"]
    if reg in ("", "none", "noregularization"):
        return {}, []
    return {}, [f"regularization: unknown method '{reg}' - ignored"]


def _labels(model_type, batch, input_features, output_count, last_idx):
    if model_type in MODEL_TYPES_AUTOENCODER:
        warnings = []
        if output_count != input_features:
            _invalid(last_idx, f"autoencoder output size {output_count} differs from its input size {input_features}")
        if model_type == MODEL_TYPE_AE_CLASSIFIER:
            warnings.append("model: ae_classifier anomaly thresholding (modelArgs) is not available on libtorch - "
                            "predictions are reconstructions")
        return {"labels_offset": "0", "labels_shape": _shape_param(batch, input_features)}, warnings
    return {"labels_offset": "default", "labels_shape": _shape_param(batch, output_count)}, []


def _seed(fields):
    if _optional(fields, FIELD_DS_TYPE, "0").strip() == "0":
        return {}
    return {"seed": str(_fnv1a(_optional(fields, FIELD_DS_TOKEN, "").strip()) & SEED_MASK)}


def _batch_size(fields):
    for name in FIELD_BATCH_SIZES:
        value = _lookup(fields, name)
        if value is not None:
            text = value.strip()
            if _INTEGER_RE.match(text) and int(text) > 0:
                return str(int(text))
            _fail(("invalid_field", name, value))
    return DEFAULT_BATCH_SIZE


def to_torch_train_params(fields):
    """Legacy model fields -> (train_params, warnings); raises LegacyConversionError."""
    if not isinstance(fields, dict):
        _fail(("invalid_field", "model", "not_a_map"))
    sizes = _required(fields, FIELD_LAYER_SIZES)
    types = _parse_int_list(_required(fields, FIELD_LAYER_TYPES), FIELD_LAYER_TYPES)
    funcs = _parse_int_list(_required(fields, FIELD_LAYERS_FUNCTIONS), FIELD_LAYERS_FUNCTIONS)
    specs = [_Spec(i, s) for i, s in enumerate(parse_layer_specs(sizes))]
    if len(types) != len(specs) or len(funcs) != len(specs):
        _fail(("field_length_mismatch", len(specs), len(types), len(funcs)))
    layers = list(zip(range(len(specs)), types, funcs, specs))
    for idx, layer_type, func, spec in layers:
        _check_supported(idx, layer_type, func, spec)

    model_type = _normalize_code(_optional(fields, FIELD_MODEL_TYPE, "0"))
    lr = _required_number(fields, FIELD_LR, "positive")
    epochs = _required_number(fields, FIELD_EPOCHS, "positive_integer")
    batch = _batch_size(fields)
    loss_args = _parse_key_values(_optional(fields, FIELD_LOSS_ARGS, ""), FIELD_LOSS_ARGS)
    loss_code = _normalize_code(_required(fields, FIELD_LOSS_METHOD))
    loss_code = LOSS_NAMES.get(loss_code, loss_code)

    shape = _first_input_shape(0, layers[0][1], layers[0][3])
    input_features = _numel(shape)
    torch_layers = _input_layers(shape)
    warnings = []
    for idx, layer_type, func, spec in layers:
        new_layers, shape, w = _layer_to_torch(layer_type, (idx, layer_type), func, spec, shape)
        torch_layers += new_layers
        warnings += w
    if not any(layer.split("(")[0] in T_TRAINABLE_LAYERS for layer in torch_layers):
        _invalid(0, "the model has no trainable layers")

    loss_name, torch_layers, loss_w = _loss(loss_code, torch_layers, loss_args)
    opt_params, opt_w = _optimizer(fields)
    reg_params, reg_w = _regularization(loss_args)
    label_params, label_w = _labels(model_type, batch, input_features, _numel(shape), len(layers) - 1)
    params = {}
    for part in (opt_params, reg_params, label_params, _seed(fields)):
        params.update(part)
    params.update({"model_spec": T_LAYER_SEPARATOR.join(torch_layers), "lr": lr, "epochs": epochs,
                   "loss": loss_name, "input_tensor_shape": _shape_param(batch, input_features)})
    return params, warnings + loss_w + opt_w + reg_w + label_w


def convert(fields):
    """-> ("ok", train_params, warnings) | ("error", reason_tuple)"""
    try:
        params, warnings = to_torch_train_params(fields)
        return ("ok", params, warnings)
    except LegacyConversionError as err:
        return ("error", err.reason)


# ---------------------------------------------------------------------------
# distributed config files
# ---------------------------------------------------------------------------
def is_legacy_model(model):
    return to_text(model.get(FIELD_INFRA_TYPE, "")).strip().lower() in LEGACY_INFRA_TYPES


WORKER_FILE_KEY = "worker"


def legacy_models_of(doc, batch_size=None):
    """[(sha, fields)] of a distributed config (model_sha) or of a single worker file.
    The Nerlnet batch size comes from nerlnetSettings.batchSize unless batch_size is given."""
    batch = to_text(batch_size if batch_size else doc.get("nerlnetSettings", {}).get("batchSize", "")).strip()
    if isinstance(doc.get("model_sha"), dict):
        entries = list(doc["model_sha"].items())
    elif FIELD_LAYER_SIZES in doc:
        entries = [(WORKER_FILE_KEY, doc)]
    else:
        entries = []
    out = []
    for sha, model in entries:
        if isinstance(model, dict) and is_legacy_model(model) and FIELD_LAYER_SIZES in model:
            fields = dict(model)
            if batch and (batch_size or not any(fields.get(k) for k in FIELD_BATCH_SIZES)):
                for k in FIELD_BATCH_SIZES:
                    fields.pop(k, None)
                fields["batchSize"] = batch
            out.append((sha, fields))
    return out


# train_params of a native entry: identity of the training first, then the batch layout
TRAIN_PARAMS_ORDER = ("lr", "epochs", "optimizer", "momentum", "nesterov", "betas", "eps", "weight_decay",
                      "grad_clip", "batch_size", "loss", "huber_delta", "input_tensor_shape", "labels_shape",
                      "labels_offset", "seed")


def ordered_train_params(params):
    """train_params (without model_spec) in the order written to native entries."""
    rest = {k: v for k, v in params.items() if k != "model_spec"}
    ordered = {k: rest.pop(k) for k in TRAIN_PARAMS_ORDER if k in rest}
    ordered.update(rest)
    return ordered


def torch_model_entry(model, params):
    """A native torch model_sha entry equivalent to a legacy one.

    Only the fields libtorch workers read are written: infraType, the distributed system
    fields (still used by legacy federated groups), torch_model_spec and train_params. The
    OpenNN fields (modelType, modelArgs, layersSizes, layerTypesList, layers_functions,
    lossMethod, lossArgs, optimizer codes) and every ``_doc_*`` string are dropped.
    """
    return {
        FIELD_INFRA_TYPE: "torch",
        FIELD_DS_TYPE: to_text(model.get(FIELD_DS_TYPE, "0")).strip() or "0",
        FIELD_DS_ARGS: to_text(model.get(FIELD_DS_ARGS, "")),
        FIELD_DS_TOKEN: to_text(model.get(FIELD_DS_TOKEN, "none")).strip() or "none",
        "torch_model_spec": params["model_spec"],
        "train_params": ordered_train_params(params),
    }


def convert_dc(doc, batch_size=None):
    """Returns (new_doc, report) - legacy model_sha entries replaced by torch entries.
    report: [(sha, status, warnings)], status "converted" or "kept (cannot convert)"."""
    new_doc = json.loads(json.dumps(doc))
    report = []
    for sha, fields in legacy_models_of(doc, batch_size):
        status, *rest = convert(fields)
        if status == "ok":
            params, warnings = rest
            if sha == WORKER_FILE_KEY and not isinstance(doc.get("model_sha"), dict):
                new_doc = torch_model_entry(doc, params)
            else:
                new_doc["model_sha"][sha] = torch_model_entry(doc["model_sha"][sha], params)
            report.append((sha, "converted", warnings))
        else:
            report.append((sha, "kept (cannot convert)", [repr(rest[0])]))
    return new_doc, report


# ---------------------------------------------------------------------------
# formatting preserving rewrite
# ---------------------------------------------------------------------------
def _indent_unit(text):
    """Indentation step of a JSON text (the first indented line), default 4 spaces."""
    for line in text.splitlines()[1:]:
        stripped = line.lstrip(" \t")
        if stripped and len(stripped) < len(line):
            return line[:len(line) - len(stripped)]
    return " " * 4


def _object_end(text, start):
    """Index after the '}' closing the object that starts at text[start] == '{'."""
    depth, i, in_string = 0, start, False
    while i < len(text):
        c = text[i]
        if in_string:
            if c == "\\":
                i += 1
            elif c == '"':
                in_string = False
        elif c == '"':
            in_string = True
        elif c == "{":
            depth += 1
        elif c == "}":
            depth -= 1
            if depth == 0:
                return i + 1
        i += 1
    raise ValueError("unbalanced JSON object")


def _dump(value, unit, prefix):
    lines = json.dumps(value, indent=len(unit) if unit.strip(" ") == "" else unit).splitlines()
    return "\n".join([lines[0]] + [prefix + line for line in lines[1:]])


def rewrite_text(text, doc, new_doc):
    """new_doc as text, keeping the formatting of text: only the model_sha entries that
    changed are re-serialized (same indentation step), everything else is kept byte for byte.
    A single worker file (no model_sha) is re-serialized whole."""
    unit = _indent_unit(text)
    if not isinstance(doc.get("model_sha"), dict):
        return _dump(new_doc, unit, "") + ("\n" if text.endswith("\n") else "")
    out = text
    for sha, entry in new_doc["model_sha"].items():
        if doc["model_sha"].get(sha) == entry:
            continue
        match = re.search(r'"%s"\s*:\s*\{' % re.escape(sha), out)
        if match is None:
            raise ValueError(f"model_sha entry {sha} not found in the text")
        start = match.end() - 1
        line_start = out.rfind("\n", 0, match.start()) + 1
        prefix = out[line_start:match.start()]
        out = out[:start] + _dump(entry, unit, prefix) + out[_object_end(out, start):]
    if json.loads(out) != new_doc:
        raise ValueError("formatting preserving rewrite changed the document")
    return out


def golden_result(fields):
    """Conversion result in the golden file format."""
    status, *rest = convert(fields)
    if status == "ok":
        return {"ok": {"train_params": rest[0], "warnings": rest[1]}}
    return {"error": list(rest[0])}


def golden_entries(paths, root, cases=None):
    """Conversion results of every legacy model of the given files (key "<relative path>#<sha>")
    and of the synthetic cases (key "cases#<name>")."""
    out = {}
    for path in sorted(paths):
        with open(path) as f:
            doc = json.load(f)
        rel = os.path.relpath(path, root)
        for sha, fields in legacy_models_of(doc):
            out[f"{rel}#{sha}"] = golden_result(fields)
    for name, fields in sorted((cases or {}).items()):
        out[f"cases#{name}"] = golden_result(fields)
    return out


def _convert_file(path, output, in_place, batch_size):
    with open(path) as f:
        text = f.read()
    doc = json.loads(text)
    new_doc, report = convert_dc(doc, batch_size)
    for sha, status, warnings in report:
        print(f"[{status}] {path}#{sha}", file=sys.stderr)
        for w in warnings:
            print(f"    {w}", file=sys.stderr)
    new_text = rewrite_text(text, doc, new_doc)
    target = path if in_place else output
    if target:
        with open(target, "w") as f:
            f.write(new_text)
    else:
        sys.stdout.write(new_text if new_text.endswith("\n") else new_text + "\n")
    return 1 if any(status != "converted" for _, status, _ in report) else 0


def _main(argv):
    parser = argparse.ArgumentParser(description="Convert legacy (OpenNN style) Nerlnet workers to libtorch")
    sub = parser.add_subparsers(dest="cmd", required=True)
    for cmd, what in (("convert-dc", "the legacy model_sha entries of a distributed config"),
                      ("convert-worker", "a single legacy worker file (worker_*.json)")):
        p = sub.add_parser(cmd, help=f"replace {what} by native torch entries (formatting kept)")
        p.add_argument("file")
        p.add_argument("-o", "--output")
        p.add_argument("--in-place", action="store_true")
        p.add_argument("--batch-size", help="Nerlnet batch size (default: nerlnetSettings.batchSize, else 1)")
    p_show = sub.add_parser("show", help="print the conversion of every legacy model of a file")
    p_show.add_argument("files", nargs="+")
    p_gold = sub.add_parser("golden", help="write the golden file of the converter tests")
    p_gold.add_argument("output")
    p_gold.add_argument("files", nargs="+")
    p_gold.add_argument("--root", default=os.getcwd())
    p_gold.add_argument("--cases", help="JSON object of synthetic legacy models {name: fields}")
    args = parser.parse_args(argv)

    if args.cmd in ("convert-dc", "convert-worker"):
        return _convert_file(args.file, args.output, args.in_place, args.batch_size)
    if args.cmd == "show":
        for path in args.files:
            with open(path) as f:
                doc = json.load(f)
            for sha, fields in legacy_models_of(doc):
                print(f"{path}#{sha}")
                print(json.dumps(convert(fields), indent=2))
        return 0
    if args.cmd == "golden":
        cases = None
        if args.cases:
            with open(args.cases) as f:
                cases = json.load(f)
        entries = golden_entries(args.files, args.root, cases)
        with open(args.output, "w") as f:
            json.dump(entries, f, indent=1, sort_keys=True)
            f.write("\n")
        print(f"{len(entries)} models written to {args.output}")
        return 0
    return 1


if __name__ == "__main__":
    sys.exit(_main(sys.argv[1:]))
