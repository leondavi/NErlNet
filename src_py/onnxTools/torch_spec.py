"""
Authors: David Leon

torch_spec.py - builds a PyTorch nn.Sequential from a Nerlnet layer-spec DSL
string (the "torch_model_spec" of torch workers), so a spec model can be
exported to ONNX (export_torch_to_onnx.py).

Grammar and semantics follow src_cpp/torchBridge/Readme.md ("Layer-spec DSL
reference"); src_cpp/torchBridge/TorchModelSpec.cpp is the reference parser and
TorchLayers.cpp the reference for the custom layers. Layers are named 0, 1, ...
like nn.Sequential and the custom layers use the same sub-module names as the
C++ builder, so state_dict keys match.

    spec  := layer ( (';' | newline) layer )* [';']        '#' starts a comment
    layer := name [ '(' [ key=value ( ',' key=value )* ] ')' ]

The legacy OpenNN style layers (scaling, unscaling) are not exported: they
compute per-batch statistics; use normalized data or batchnorm/layernorm.
"""
from __future__ import annotations

import math
import re
from typing import Dict, List, Tuple

import torch
from torch import nn


class SpecError(ValueError):
    """Invalid layer-spec DSL."""


# ---------------------------------------------------------------------------
# Parsing
# ---------------------------------------------------------------------------

def parse_spec(spec: str) -> List[Tuple[str, Dict[str, str]]]:
    """[(layer_name, {key: value})] of a DSL string (names / keys lower case)."""
    lines = [line.split("#", 1)[0] for line in spec.splitlines()]
    text = ";".join(lines)
    layers = []
    for index, raw in enumerate(part.strip() for part in text.split(";")):
        if not raw:
            continue
        m = re.fullmatch(r"([A-Za-z_][A-Za-z0-9_]*)\s*(?:\((.*)\))?", raw, flags=re.S)
        if not m:
            raise SpecError(f"layer {index + 1}: cannot parse '{raw}'")
        name, args = m.group(1).lower(), (m.group(2) or "").strip()
        params: Dict[str, str] = {}
        if args:
            for item in args.split(","):
                if "=" not in item:
                    raise SpecError(f"{name} (layer {index + 1}): expected key=value, got '{item.strip()}'")
                k, v = item.split("=", 1)
                params[k.strip().lower()] = v.strip()
        layers.append((name, params))
    if not layers:
        raise SpecError("empty model spec")
    return layers


class _Args:
    def __init__(self, layer: str, index: int, params: Dict[str, str]):
        self.layer, self.index, self.params, self.used = layer, index, params, set()

    def _get(self, key, default, required):
        if key in self.params:
            self.used.add(key)
            return self.params[key]
        if required:
            raise SpecError(f"{self.layer} (layer {self.index}): missing key '{key}'")
        return default

    def int(self, key, default=None, required=False) -> int:
        v = self._get(key, default, required and default is None)
        return int(float(v)) if isinstance(v, str) else v

    def float(self, key, default=None) -> float:
        v = self._get(key, default, default is None)
        return float(v)

    def bool(self, key, default=False) -> bool:
        v = self._get(key, None, False)
        if v is None:
            return default
        return str(v).lower() in ("1", "true", "yes", "on")

    def str(self, key, default) -> str:
        return str(self._get(key, default, False)).lower()

    def ints(self, key, default=None, required=False) -> Tuple[int, ...]:
        v = self._get(key, default, required and default is None)
        if isinstance(v, str):
            return tuple(int(float(x)) for x in v.lower().split("x"))
        if isinstance(v, int):
            return (v,)
        return tuple(v)

    def spatial(self, key, n, default=None):
        vals = self.ints(key, default, required=default is None)
        if len(vals) == 1:
            return vals[0] if n == 1 else vals * n
        if len(vals) != n:
            raise SpecError(f"{self.layer} (layer {self.index}): '{key}' needs 1 or {n} values")
        return tuple(vals)

    def check_unused(self):
        unknown = set(self.params) - self.used
        if unknown:
            raise SpecError(f"{self.layer} (layer {self.index}): unknown key(s) {sorted(unknown)}")


# ---------------------------------------------------------------------------
# Custom layers (TorchLayers.cpp semantics)
# ---------------------------------------------------------------------------

class Reshape(nn.Module):
    def __init__(self, shape):
        super().__init__()
        self.shape = tuple(shape)

    def forward(self, x):
        return x.reshape((x.shape[0],) + self.shape)


class Permute(nn.Module):
    def __init__(self, dims):
        super().__init__()
        self.dims = tuple(dims)

    def forward(self, x):
        return x.permute(self.dims)


class TokenEmbedding(nn.Module):
    def __init__(self, num, dim, padding_idx):
        super().__init__()
        self.embedding = nn.Embedding(num, dim, padding_idx=padding_idx if padding_idx >= 0 else None)

    def forward(self, x):
        ids = x.round().long() if x.is_floating_point() else x.long()
        return self.embedding(ids)


class SplitBilinear(nn.Module):
    def __init__(self, in1, in2, out):
        super().__init__()
        self.in1, self.in2 = in1, in2
        self.bilinear = nn.Bilinear(in1, in2, out)

    def forward(self, x):
        if x.shape[-1] == self.in1 + self.in2:
            return self.bilinear(x[..., :self.in1], x[..., self.in1:])
        return self.bilinear(x, x)


class RecurrentLayer(nn.Module):
    def __init__(self, kind, input_size, hidden, layers, bidirectional, dropout, return_sequence, nonlinearity="tanh"):
        super().__init__()
        self.kind, self.input_size, self.bidirectional, self.return_sequence = kind, input_size, bidirectional, return_sequence
        common = dict(num_layers=layers, bidirectional=bidirectional, dropout=dropout, batch_first=True)
        if kind == "lstm":
            self.lstm = nn.LSTM(input_size, hidden, **common)
        elif kind == "gru":
            self.gru = nn.GRU(input_size, hidden, **common)
        else:
            self.rnn = nn.RNN(input_size, hidden, nonlinearity=nonlinearity, **common)

    def forward(self, x):
        if x.dim() == 2:
            x = x.unsqueeze(1) if x.shape[1] == self.input_size else x.unsqueeze(-1)
        module = getattr(self, self.kind)
        output, state = module(x)
        if self.return_sequence:
            return output
        h_n = state[0] if self.kind == "lstm" else state
        if self.bidirectional:
            return torch.cat([h_n[-2], h_n[-1]], dim=1)
        return h_n[-1]


def _self_attend(attention, x):
    if x.dim() == 2:
        seq_first = x.unsqueeze(0)
        return attention(seq_first, seq_first, seq_first, need_weights=False)[0].squeeze(0)
    seq_first = x.transpose(0, 1)
    return attention(seq_first, seq_first, seq_first, need_weights=False)[0].transpose(0, 1)


class SelfAttention(nn.Module):
    def __init__(self, dim, heads, dropout):
        super().__init__()
        self.attention = nn.MultiheadAttention(dim, heads, dropout=dropout)

    def forward(self, x):
        return _self_attend(self.attention, x)


class PositionalEncoding(nn.Module):
    def __init__(self, dim, max_len, dropout):
        super().__init__()
        self.dropout = nn.Dropout(dropout)
        position = torch.arange(max_len, dtype=torch.float32).unsqueeze(1)
        div_term = torch.exp(torch.arange(0, dim, 2, dtype=torch.float32) * (-math.log(10000.0) / dim))
        pe = torch.zeros(max_len, dim)
        pe[:, 0::2] = torch.sin(position * div_term)
        pe[:, 1::2] = torch.cos(position * div_term)[:, : dim // 2]
        self.register_buffer("pe", pe, persistent=False)  # not trained / not exchanged

    def forward(self, x):
        return self.dropout(x + self.pe[: x.shape[1]].unsqueeze(0))


class TransformerBlock(nn.Module):
    def __init__(self, d_model, nhead, ff, dropout, gelu, norm_first):
        super().__init__()
        self.gelu, self.norm_first = gelu, norm_first
        self.self_attn = nn.MultiheadAttention(d_model, nhead, dropout=dropout)
        self.linear1 = nn.Linear(d_model, ff)
        self.linear2 = nn.Linear(ff, d_model)
        self.norm1 = nn.LayerNorm(d_model)
        self.norm2 = nn.LayerNorm(d_model)
        self.dropout = nn.Dropout(dropout)
        self.dropout1 = nn.Dropout(dropout)
        self.dropout2 = nn.Dropout(dropout)

    def _sa(self, x):
        return self.dropout1(_self_attend(self.self_attn, x))

    def _ff(self, x):
        h = self.linear1(x)
        h = torch.nn.functional.gelu(h) if self.gelu else torch.relu(h)
        return self.dropout2(self.linear2(self.dropout(h)))

    def forward(self, x):
        if self.norm_first:
            y = x + self._sa(self.norm1(x))
            return y + self._ff(self.norm2(y))
        y = self.norm1(x + self._sa(x))
        return self.norm2(y + self._ff(y))


class TransformerEncoderStack(nn.Module):
    def __init__(self, layers, **block):
        super().__init__()
        for i in range(layers):
            self.add_module(f"layers_{i}", TransformerBlock(**block))
        self.layers = layers
        self.norm = nn.LayerNorm(block["d_model"]) if block["norm_first"] else None

    def forward(self, x):
        for i in range(self.layers):
            x = getattr(self, f"layers_{i}")(x)
        return self.norm(x) if self.norm is not None else x


class SeqPool(nn.Module):
    def __init__(self, mode, dim):
        super().__init__()
        self.mode, self.dim = mode, dim

    def forward(self, x):
        if self.mode == "mean":
            return x.mean(self.dim)
        if self.mode == "max":
            return x.max(self.dim).values
        if self.mode == "sum":
            return x.sum(self.dim)
        if self.mode == "first":
            return x.select(self.dim, 0)
        return x.select(self.dim, x.shape[self.dim] - 1)


class Bounding(nn.Module):
    def __init__(self, lo, hi):
        super().__init__()
        self.lo, self.hi = lo, hi

    def forward(self, x):
        return torch.clamp(x, min=self.lo, max=self.hi)


# ---------------------------------------------------------------------------
# Builder
# ---------------------------------------------------------------------------

_ACTIVATIONS = {
    "relu": lambda a: nn.ReLU(), "relu6": lambda a: nn.ReLU6(), "selu": lambda a: nn.SELU(), "silu": lambda a: nn.SiLU(),
    "mish": lambda a: nn.Mish(), "identity": lambda a: nn.Identity(), "sigmoid": lambda a: nn.Sigmoid(), "tanh": lambda a: nn.Tanh(),
    "hardswish": lambda a: nn.Hardswish(), "hardsigmoid": lambda a: nn.Hardsigmoid(), "softsign": lambda a: nn.Softsign(),
    "tanhshrink": lambda a: nn.Tanhshrink(),
    "leaky_relu": lambda a: nn.LeakyReLU(a.float("slope", 0.01)),
    "prelu": lambda a: nn.PReLU(a.int("params", 1)),
    "elu": lambda a: nn.ELU(a.float("alpha", 1.0)),
    "celu": lambda a: nn.CELU(a.float("alpha", 1.0)),
    "gelu": lambda a: nn.GELU(approximate=a.str("approx", "none")),
    "hardtanh": lambda a: nn.Hardtanh(a.float("min", -1.0), a.float("max", 1.0)),
    "softplus": lambda a: nn.Softplus(beta=a.float("beta", 1.0)),
    "softmax": lambda a: nn.Softmax(dim=a.int("dim", 1)),
    "log_softmax": lambda a: nn.LogSoftmax(dim=a.int("dim", 1)),
}


def _conv(n, transpose):
    def make(a):
        kw = dict(stride=a.spatial("stride", n, 1), padding=a.spatial("padding", n, 0), groups=a.int("groups", 1),
                  bias=a.bool("bias", True), dilation=a.spatial("dilation", n, 1))
        cls = {1: nn.Conv1d, 2: nn.Conv2d, 3: nn.Conv3d}[n] if not transpose else {1: nn.ConvTranspose1d, 2: nn.ConvTranspose2d}[n]
        if transpose:
            kw["output_padding"] = a.spatial("output_padding", n, 0)
        return cls(a.int("in", required=True), a.int("out", required=True), a.spatial("k", n), **kw)
    return make


def _pool(n, kind):
    def make(a):
        k = a.spatial("k", n)
        stride = a.spatial("stride", n, a.params.get("k"))
        padding = a.spatial("padding", n, 0)
        cls = {("max", 1): nn.MaxPool1d, ("max", 2): nn.MaxPool2d, ("max", 3): nn.MaxPool3d,
               ("avg", 1): nn.AvgPool1d, ("avg", 2): nn.AvgPool2d, ("avg", 3): nn.AvgPool3d}[(kind, n)]
        return cls(k, stride=stride, padding=padding)
    return make


def _adaptive(n, kind):
    def make(a):
        out = a.spatial("out", n)
        cls = {("avg", 1): nn.AdaptiveAvgPool1d, ("avg", 2): nn.AdaptiveAvgPool2d,
               ("max", 1): nn.AdaptiveMaxPool1d, ("max", 2): nn.AdaptiveMaxPool2d}[(kind, n)]
        return cls(out)
    return make


def _recurrent(kind):
    def make(a):
        return RecurrentLayer(kind, a.int("in", required=True), a.int("hidden", required=True), a.int("layers", 1),
                              a.bool("bidirectional"), a.float("dropout", 0.0), a.str("out", "seq") == "seq",
                              a.str("nonlinearity", "tanh") if kind == "rnn" else "tanh")
    return make


def _unsupported(name):
    def make(a):
        raise SpecError(f"{name}: legacy OpenNN style layer (per-batch statistics) cannot be exported to ONNX; "
                        "use normalized data or batchnorm1d / layernorm")
    return make


_LAYERS = {
    "linear": lambda a: nn.Linear(a.int("in", required=True), a.int("out", required=True), bias=a.bool("bias", True)),
    "bilinear": lambda a: SplitBilinear(a.int("in1", required=True), a.int("in2", required=True), a.int("out", required=True)),
    "conv1d": _conv(1, False), "conv2d": _conv(2, False), "conv3d": _conv(3, False),
    "conv_transpose1d": _conv(1, True), "conv_transpose2d": _conv(2, True),
    "maxpool1d": _pool(1, "max"), "maxpool2d": _pool(2, "max"), "maxpool3d": _pool(3, "max"),
    "avgpool1d": _pool(1, "avg"), "avgpool2d": _pool(2, "avg"), "avgpool3d": _pool(3, "avg"),
    "adaptive_avgpool1d": _adaptive(1, "avg"), "adaptive_avgpool2d": _adaptive(2, "avg"),
    "adaptive_maxpool1d": _adaptive(1, "max"), "adaptive_maxpool2d": _adaptive(2, "max"),
    "batchnorm1d": lambda a: nn.BatchNorm1d(a.int("features", required=True), eps=a.float("eps", 1e-5), momentum=a.float("momentum", 0.1)),
    "batchnorm2d": lambda a: nn.BatchNorm2d(a.int("features", required=True), eps=a.float("eps", 1e-5), momentum=a.float("momentum", 0.1)),
    "batchnorm3d": lambda a: nn.BatchNorm3d(a.int("features", required=True), eps=a.float("eps", 1e-5), momentum=a.float("momentum", 0.1)),
    "layernorm": lambda a: nn.LayerNorm(list(a.ints("shape", required=True)), eps=a.float("eps", 1e-5)),
    "groupnorm": lambda a: nn.GroupNorm(a.int("groups", required=True), a.int("channels", required=True), eps=a.float("eps", 1e-5)),
    "instancenorm1d": lambda a: nn.InstanceNorm1d(a.int("features", required=True), eps=a.float("eps", 1e-5), affine=a.bool("affine")),
    "instancenorm2d": lambda a: nn.InstanceNorm2d(a.int("features", required=True), eps=a.float("eps", 1e-5), affine=a.bool("affine")),
    "dropout": lambda a: nn.Dropout(a.float("p", 0.5)),
    "dropout2d": lambda a: nn.Dropout2d(a.float("p", 0.5)),
    "alpha_dropout": lambda a: nn.AlphaDropout(a.float("p", 0.5)),
    "flatten": lambda a: nn.Flatten(a.int("start", 1), a.int("end", -1)),
    "unflatten": lambda a: nn.Unflatten(a.int("dim", required=True), a.ints("shape", required=True)),
    "reshape": lambda a: Reshape(a.ints("shape", required=True)),
    "permute": lambda a: Permute(a.ints("dims", required=True)),
    "embedding": lambda a: TokenEmbedding(a.int("num", required=True), a.int("dim", required=True), a.int("padding_idx", -1)),
    "lstm": _recurrent("lstm"), "gru": _recurrent("gru"), "rnn": _recurrent("rnn"),
    "multihead_attention": lambda a: SelfAttention(a.int("dim", required=True), a.int("heads", required=True), a.float("dropout", 0.0)),
    "positional_encoding": lambda a: PositionalEncoding(a.int("dim", required=True), a.int("max_len", 5000), a.float("dropout", 0.0)),
    "transformer_encoder": lambda a: TransformerEncoderStack(
        a.int("layers", 1), d_model=a.int("d_model", required=True), nhead=a.int("nhead", required=True), ff=a.int("ff", 2048),
        dropout=a.float("dropout", 0.1), gelu=a.str("activation", "relu") == "gelu", norm_first=a.bool("norm_first")),
    "seq_pool": lambda a: SeqPool(a.str("mode", "mean"), a.int("dim", 1)),
    "bounding": lambda a: Bounding(float(a.params["min"]) if "min" in a.params and not a.used.add("min") else None,
                                   float(a.params["max"]) if "max" in a.params and not a.used.add("max") else None),
    "scaling": _unsupported("scaling"), "unscaling": _unsupported("unscaling"),
}
_LAYERS.update(_ACTIVATIONS)


def build_model(spec: str) -> nn.Sequential:
    """nn.Sequential of a layer-spec DSL string. Raises SpecError."""
    modules = []
    for index, (name, params) in enumerate(parse_spec(spec), start=1):
        if name not in _LAYERS:
            close = [n for n in _LAYERS if n[:3] == name[:3]]
            hint = f" (did you mean '{close[0]}'?)" if close else ""
            raise SpecError(f"layer {index}: unknown layer '{name}'{hint}")
        args = _Args(name, index, params)
        modules.append(_LAYERS[name](args))
        args.check_unused()
    return nn.Sequential(*modules)
