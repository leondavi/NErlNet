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
compression
    uplink one of UPLINK_CODECS, downlink one of DOWNLINK_CODECS (case and spaces ignored)
round (round.mode buffered: asynchronous buffered aggregation, FedBuff)
    mode sync | buffered, buffer_size integer >= 1, max_staleness integer >= 0,
    staleness_weighting polynomial | constant | hinge, staleness_alpha >= 0, staleness_hinge integer >= 0;
    buffered: federated paradigm and a linear strategy (BUFFERED_STRATEGIES) only,
    fedavg / fedprox take strategy.params.server_lr > 0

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
# compression codecs (src_py/autogen/JsonCollaborationDefinitions.py uplink_codecs / downlink_codecs)
UPLINK_CODECS = ("none", "float16", "bfloat16", "int8", "int8_stochastic", "topk", "randk", "delta_int8")
DOWNLINK_CODECS = ("none", "float16", "bfloat16", "delta_int8")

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


def check_compression(compression: dict, name: str = "") -> dict:
    """compression.uplink / downlink checked against the accepted codecs (raises CollaborationParamError);
    returns them normalized, like nerlFedConfig"""
    compression = compression or {}
    parsed = {}
    for key, allowed in (("uplink", UPLINK_CODECS), ("downlink", DOWNLINK_CODECS)):
        value = compression.get(key, "none")
        text = (value if isinstance(value, str) else show(value)).strip().lower()
        if text not in allowed:
            raise CollaborationParamError(f'collaboration {name}: compression.{key} "{text}" is not one of '
                                          f'[{",".join(allowed)}]')
        parsed[key] = text
    return parsed


# round.mode (src_py/autogen/JsonCollaborationDefinitions.py round_modes / staleness_weightings)
ROUND_MODES = ("sync", "buffered")
STALENESS_WEIGHTINGS = ("polynomial", "constant", "hinge")
# strategies buffered aggregation supports: the linear ones (nerlFedStrategy aggregate_mean/4)
BUFFERED_STRATEGIES = ("fedavg", "fedavgm", "fedprox", "fedadam", "fedyogi", "fedadagrad")
# strategy parameters only buffered mode reads (the FedBuff server learning rate)
BUFFERED_PARAM_SPECS = {"fedavg": {"server_lr": ("number", ("gt", 0))},
                        "fedprox": {"server_lr": ("number", ("gt", 0))}}


def _enum(value, allowed: tuple, name: str, field: str) -> str:
    text = (value if isinstance(value, str) else show(value)).strip().lower()
    if text not in allowed:
        raise CollaborationParamError(f'collaboration {name}: {field} "{text}" is not one of [{",".join(allowed)}]')
    return text


def parse_round(round_section: dict, name: str = "") -> dict:
    """round.mode and the buffered aggregation keys checked and normalized, defaults filled in
    (raises CollaborationParamError) - nerlFedConfig:parse_round_mode/2"""
    r = round_section or {}
    parsed = {"mode": _enum(r.get("mode", "sync"), ROUND_MODES, name, "round.mode")}
    parsed["buffer_size"] = checked_value(r.get("buffer_size", 2), "integer", ("ge", 1), name, "round.buffer_size")
    parsed["max_staleness"] = checked_value(r.get("max_staleness", 20), "integer", ("ge", 0), name, "round.max_staleness")
    parsed["staleness_weighting"] = _enum(r.get("staleness_weighting", "polynomial"), STALENESS_WEIGHTINGS, name,
                                          "round.staleness_weighting")
    parsed["staleness_alpha"] = float(checked_value(r.get("staleness_alpha", 0.5), "number", ("ge", 0), name,
                                                    "round.staleness_alpha"))
    parsed["staleness_hinge"] = checked_value(r.get("staleness_hinge", 4), "integer", ("ge", 0), name, "round.staleness_hinge")
    return parsed


def _worker_count(workers) -> int:
    if isinstance(workers, str):
        return len([w for w in workers.split(",") if w.strip()])
    return len(workers) if isinstance(workers, list) else 0


def check_round_mode(collab: dict, parsed_round: dict, name: str = "") -> list:
    """round.mode buffered: the paradigm, the strategy and the buffered strategy parameters
    (raises CollaborationParamError); returns the warnings - nerlFedConfig:validate_round_mode/1"""
    if parsed_round["mode"] != "buffered":
        return []
    paradigm = str(collab.get("paradigm", "federated")).strip().lower()
    if paradigm != "federated":
        raise CollaborationParamError(f"collaboration {name}: round.mode buffered is supported by the federated "
                                      f"paradigm only (paradigm is {paradigm})")
    strategy, params = _strategy_of(collab)
    if strategy is not None and strategy not in BUFFERED_STRATEGIES:
        raise CollaborationParamError(f"collaboration {name}: round.mode buffered needs a linear strategy "
                                      f"({', '.join(BUFFERED_STRATEGIES)}), got {strategy}")
    for key, (kind, bound) in BUFFERED_PARAM_SPECS.get(strategy, {}).items():
        if key in params:
            checked_value(params[key], kind, bound, name, f"strategy.params.{key}")
    warnings = []
    participation = collab.get("participation")
    fraction = to_number(participation.get("fraction", 1.0)) if isinstance(participation, dict) else 1.0
    if fraction is not None and fraction < 1.0:
        warnings.append(f"collaboration {name}: participation.fraction is ignored with round.mode buffered "
                        "(every active client trains and sends updates)")
    roles = collab.get("roles") if isinstance(collab.get("roles"), dict) else {}
    clients = _worker_count(roles.get("clients", []))
    if parsed_round["buffer_size"] > clients:
        warnings.append(f"collaboration {name}: round.buffer_size ({parsed_round['buffer_size']}) is larger than the "
                        f"number of clients ({clients}): the buffer aggregates once every active client sent an update")
    return warnings


# topology.final_consensus of gossip collaborations (JsonCollaborationDefinitions.py final_consensus_modes)
FINAL_CONSENSUS_MODES = ("none", "average")
TOPOLOGY_CONSENSUS_DEFAULTS = {"consensus_tol": 0.001, "consensus_max_rounds": 100, "consensus_timeout_ms": 60000}
MIN_CONSENSUS_TIMEOUT_MS = 100


def parse_topology_consensus(topology: dict, name: str = "") -> dict:
    """topology.final_consensus and its keys checked and normalized, defaults filled in
    (raises CollaborationParamError) - nerlFedConfig:parse_topology/2"""
    t = topology or {}
    parsed = {"final_consensus": _enum(t.get("final_consensus", "none"), FINAL_CONSENSUS_MODES, name, "topology.final_consensus")}
    raw_tol = t.get("consensus_tol", TOPOLOGY_CONSENSUS_DEFAULTS["consensus_tol"])
    tol = to_number(raw_tol)
    if tol is None:
        raise CollaborationParamError(f"collaboration {name}: topology.consensus_tol must be a number, got {show(raw_tol)}")
    if not 0 < tol < 1:
        raise CollaborationParamError(f"collaboration {name}: topology.consensus_tol must be in (0, 1), got {show(tol)}")
    parsed["consensus_tol"] = float(tol)
    parsed["consensus_max_rounds"] = checked_value(t.get("consensus_max_rounds", TOPOLOGY_CONSENSUS_DEFAULTS["consensus_max_rounds"]),
                                                   "integer", ("ge", 1), name, "topology.consensus_max_rounds")
    parsed["consensus_timeout_ms"] = checked_value(t.get("consensus_timeout_ms", TOPOLOGY_CONSENSUS_DEFAULTS["consensus_timeout_ms"]),
                                                   "integer", ("ge", MIN_CONSENSUS_TIMEOUT_MS), name, "topology.consensus_timeout_ms")
    return parsed


def _peers_of(collab: dict) -> list:
    roles = collab.get("roles") if isinstance(collab.get("roles"), dict) else {}
    peers = roles.get("peers", [])
    if isinstance(peers, str):
        return [p.strip() for p in peers.split(",") if p.strip()]
    return [str(p) for p in peers] if isinstance(peers, list) else []


def gossip_neighbours(peer: str, peers: list, topology: dict) -> list:
    """neighbours of a gossip peer - nerlFedConfig:neighbours/2 (ring, full, k_regular, connection_map)"""
    graph = str(topology.get("graph", "ring")).strip().lower()
    if peer not in peers:
        return []
    if graph == "full":
        return [p for p in peers if p != peer]
    if graph == "connection_map":
        connections = topology.get("connections") if isinstance(topology.get("connections"), dict) else {}
        out = [str(p) for p in connections.get(peer, [])]
        incoming = [str(p) for p, ns in connections.items() if peer in [str(n) for n in ns]]
        return [p for p in sorted(set(out + incoming)) if p != peer and p in peers]
    half = 1 if graph == "ring" else (int(to_number(topology.get("degree", 2)) or 2) + 1) // 2
    n, i = len(peers), peers.index(peer)
    indices = sorted({(i + off) % n for k in range(1, half + 1) for off in (k, -k)})
    return [peers[j] for j in indices if j != i]


def check_final_consensus(collab: dict, parsed_topology: dict, name: str = "") -> None:
    """final_consensus average needs a connected gossip graph (raises CollaborationParamError) -
    nerlFedConfig:validate_roles(gossip, ...)"""
    if parsed_topology["final_consensus"] != "average" or str(collab.get("paradigm", "")).strip().lower() != "gossip":
        return
    peers = _peers_of(collab)
    if not peers:
        return
    topology = collab.get("topology") if isinstance(collab.get("topology"), dict) else {}
    seen, frontier = [], [peers[0]]
    while frontier:
        peer = frontier.pop(0)
        if peer not in seen:
            seen.append(peer)
            frontier += gossip_neighbours(peer, peers, topology)
    unreached = [p for p in peers if p not in seen]
    if unreached:
        raise CollaborationParamError(f"collaboration {name}: topology.final_consensus average needs a connected graph: "
                                      f"peer(s) [{','.join(unreached)}] cannot be reached from {peers[0]}")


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
    (errors, warnings) of the strategy, participation, compression and round mode parameters of every collaboration
    (the first error of a collaboration, as the main server reports it). Fusion strategies
    (fusion methods) and unknown strategy names are left to the main server's validation.
    """
    errors, warnings = [], []
    for collab in _load(dc_json).get("collaborations", []) or []:
        if not isinstance(collab, dict):
            continue
        name = str(collab.get("name", "")).strip()
        try:
            round_section = collab.get("round")
            parsed_round = parse_round(round_section if isinstance(round_section, dict) else None, name)
            if str(collab.get("paradigm", "federated")).strip().lower() != FUSION:
                strategy, params = _strategy_of(collab)
                if strategy is not None:
                    parsed = parse_params(strategy, params, name)
                    known = dict(STRATEGY_PARAM_SPECS.get(strategy, {}))
                    if parsed_round["mode"] == "buffered":
                        known.update(BUFFERED_PARAM_SPECS.get(strategy, {}))
                    warnings += [f"collaboration {name}: strategy.params {key} is not used by {strategy}"
                                 for key in sorted(parsed) if key not in known]
            participation = collab.get("participation")
            if participation is None or isinstance(participation, dict):
                parse_participation(participation, name)
            compression = collab.get("compression")
            if compression is None or isinstance(compression, dict):
                check_compression(compression, name)
            warnings += check_round_mode(collab, parsed_round, name)
            topology = collab.get("topology")
            if topology is None or isinstance(topology, dict):
                check_final_consensus(collab, parse_topology_consensus(topology, name), name)
        except CollaborationParamError as error:
            errors.append(str(error))
    return errors, warnings
