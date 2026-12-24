################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Strategy and participation parameters of the "collaborations" section of a
distributed config - mirrors nerlFedConfig (src_erl/NerlnetApp/src/Bridge/Federated):
the same accepted values and the same messages, golden vectors shared with the
Erlang tests (src_erl/NerlnetApp/test/data/collab/params_golden.json).

    "strategy": {"name": "multi_krum", "params": {"f": 1, "m": 3}},
    "participation": {"fraction": 0.5, "min_clients": 2, "deadline_ms": 30000, "seed": 7}

strategy.params
    fedprox                        mu >= 0
    fedavgm                        server_lr > 0, momentum in [0, 1)
    fedadam, fedyogi, fedadagrad   server_lr > 0, beta1, beta2 in [0, 1), tau > 0
    trimmed_mean                   beta in [0, 0.5)
    krum                           f integer >= 0
    multi_krum                     f integer >= 0, m integer >= 1
    a parameter the strategy does not use is kept (warning)
participation
    fraction in (0, 1], min_clients integer >= 1, deadline_ms integer >= 0, seed integer >= 0

Integers may be given as an integral float or text ("f": 1.0 or "1" -> 1); numbers as
text are read like the Erlang side ("0.5", "1e-3"; not ".5").

    validate(dc_json) -> (errors, warnings)     (used by ApiServer.validate_jsons)
"""

import json
import math
import os
import re

STRATEGIES = ("fedavg", "fedavgm", "fedprox", "fedadam", "fedyogi", "fedadagrad",
              "median", "trimmed_mean", "krum", "multi_krum")
FUSION = "fusion"

_ADAPTIVE = {"server_lr": ("number", ("gt", 0)), "beta1": ("number", ("range", 0, 1)),
             "beta2": ("number", ("range", 0, 1)), "tau": ("number", ("gt", 0))}
STRATEGY_PARAM_SPECS = {
    "fedprox": {"mu": ("number", ("ge", 0))},
    "fedavgm": {"server_lr": ("number", ("gt", 0)), "momentum": ("number", ("range", 0, 1))},
    "fedadam": _ADAPTIVE,
    "fedyogi": _ADAPTIVE,
    "fedadagrad": _ADAPTIVE,
    "trimmed_mean": {"beta": ("number", ("range", 0, 0.5))},
    "krum": {"f": ("integer", ("ge", 0))},
    "multi_krum": {"f": ("integer", ("ge", 0)), "m": ("integer", ("ge", 1))},
}
# participation fields in the order nerlFedConfig checks them, with their defaults
PARTICIPATION_SPECS = (("fraction", ("number", ("fraction",)), 1.0),
                       ("min_clients", ("integer", ("ge", 1)), 1),
                       ("deadline_ms", ("integer", ("ge", 0)), 30000),
                       ("seed", ("integer", ("ge", 0)), 7))

_INT = re.compile(r"^[+-]?[0-9]+$")
_FLOAT = re.compile(r"^[+-]?[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?$")


class CollaborationParamError(ValueError):
    pass


def show(value) -> str:
    """a json value in a message, like nerlFedConfig: numbers as they are, strings in double quotes"""
    if value is None:
        return "null"
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        return repr(value) if math.isfinite(value) else ("NaN" if value != value else ("Infinity" if value > 0 else "-Infinity"))
    if isinstance(value, str):
        return f'"{value}"'
    return json.dumps(value, separators=(",", ":"))


def to_number(value):
    """a number of the configuration (int / float / numeric text) or None - nerlFedConfig:to_number/1"""
    if isinstance(value, bool):
        return None
    if isinstance(value, int):
        return value
    if isinstance(value, float):
        return value if math.isfinite(value) else None
    if not isinstance(value, str):
        return None
    text = value.strip()
    if _INT.match(text):
        return int(text)
    if _FLOAT.match(text):
        return float(text)
    parts = text.lower().split("e")
    if len(parts) == 2 and _INT.match(parts[1]):
        mantissa = to_number(parts[0])
        if mantissa is not None:
            return mantissa * math.pow(10, int(parts[1]))
    return None


def checked_value(value, kind: str, bound: tuple, name: str, field: str):
    number = to_number(value)
    if kind == "integer":
        if isinstance(number, float) and number == int(number):
            number = int(number)
        if not isinstance(number, int):
            raise CollaborationParamError(f"collaboration {name}: {field} must be an integer, got {show(value)}")
    elif number is None:
        raise CollaborationParamError(f"collaboration {name}: {field} must be a number, got {show(value)}")
    rule = bound[0]
    if rule == "ge" and not number >= bound[1]:
        raise CollaborationParamError(f"collaboration {name}: {field} must be >= {show(bound[1])}, got {show(number)}")
    if rule == "gt" and not number > bound[1]:
        raise CollaborationParamError(f"collaboration {name}: {field} must be > {show(bound[1])}, got {show(number)}")
    if rule == "range" and not bound[1] <= number < bound[2]:
        raise CollaborationParamError(f"collaboration {name}: {field} must be in [{show(bound[1])}, {show(bound[2])}), "
                                      f"got {show(number)}")
    if rule == "fraction" and not 0 < number <= 1:
        raise CollaborationParamError(f"collaboration {name}: {field} must be in (0, 1], got {show(number)}")
    return number


def parse_params(strategy: str, params: dict, name: str = "") -> dict:
    """strategy.params with the known parameters checked and normalized (raises CollaborationParamError)"""
    specs = STRATEGY_PARAM_SPECS.get(strategy, {})
    parsed = {}
    for key, value in (params or {}).items():
        key = str(key).strip()
        if key in specs:
            kind, bound = specs[key]
            value = checked_value(value, kind, bound, name, f"strategy.params.{key}")
        parsed[key] = value
    return parsed


def parse_participation(participation: dict, name: str = "") -> dict:
    """participation numbers checked and normalized (raises CollaborationParamError)"""
    participation = participation or {}
    parsed = {}
    for key, (kind, bound), default in PARTICIPATION_SPECS:
        parsed[key] = checked_value(participation.get(key, default), kind, bound, name, f"participation.{key}")
    parsed["fraction"] = float(parsed["fraction"])
    return parsed


def _strategy_of(collab: dict):
    strategy = collab.get("strategy") or {}
    if not isinstance(strategy, dict):
        return None, {}
    strategy_name = str(strategy.get("name", "fedavg")).strip().lower()
    params = strategy.get("params") or {}
    return (strategy_name if strategy_name in STRATEGIES else None), (params if isinstance(params, dict) else {})


def _load(json_or_path):
    if isinstance(json_or_path, dict):
        return json_or_path
    if isinstance(json_or_path, str) and os.path.isfile(json_or_path):
        with open(json_or_path, "r", encoding="utf-8") as handle:
            return json.load(handle)
    if isinstance(json_or_path, str):
        return json.loads(json_or_path)
    return {}


def validate(dc_json) -> tuple:
    """
    (errors, warnings) of the strategy and participation parameters of every collaboration
    (the first error of a collaboration, as the main server reports it). Fusion strategies
    (fusion methods) and unknown strategy names are left to the main server's validation.
    """
    errors, warnings = [], []
    for collab in _load(dc_json).get("collaborations", []) or []:
        if not isinstance(collab, dict):
            continue
        name = str(collab.get("name", "")).strip()
        try:
            if str(collab.get("paradigm", "federated")).strip().lower() != FUSION:
                strategy, params = _strategy_of(collab)
                if strategy is not None:
                    parsed = parse_params(strategy, params, name)
                    known = STRATEGY_PARAM_SPECS.get(strategy, {})
                    warnings += [f"collaboration {name}: strategy.params {key} is not used by {strategy}"
                                 for key in sorted(parsed) if key not in known]
            participation = collab.get("participation")
            if participation is None or isinstance(participation, dict):
                parse_participation(participation, name)
        except CollaborationParamError as error:
            errors.append(str(error))
    return errors, warnings
