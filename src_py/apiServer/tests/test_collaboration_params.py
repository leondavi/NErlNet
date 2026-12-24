################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Strategy and participation parameters of the "collaborations" section: the same
accepted values and messages as nerlFedConfig (golden vectors shared with the
Erlang tests, src_erl/NerlnetApp/test/data/collab/params_golden.json).
"""

import json
import os

import pytest

import collaboration_params

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", ".."))
GOLDEN = os.path.join(REPO, "src_erl", "NerlnetApp", "test", "data", "collab", "params_golden.json")

with open(GOLDEN, encoding="utf-8") as _handle:
    CASES = json.load(_handle)["cases"]


def _dc(case):
    entry = {"name": "fedP", "roles": {"server": "ws", "clients": ["w1", "w2"]}}
    if "strategy" in case:
        entry["strategy"] = {"name": case["strategy"], "params": case["params"]}
    else:
        entry["participation"] = case["participation"]
    return {"collaborations": [entry]}


@pytest.mark.parametrize("case", CASES, ids=[json.dumps(c, sort_keys=True)[:60] for c in CASES])
def test_golden_params(case):
    errors, warnings = collaboration_params.validate(_dc(case))
    if case["error"] is None:
        assert errors == []
        section = case.get("params", case.get("participation"))
        parsed = collaboration_params.parse_params(case["strategy"], section) if "strategy" in case \
            else collaboration_params.parse_participation(section)
        for key, value in case["normalized"].items():
            assert parsed[key] == value and type(parsed[key]) is type(value), (key, parsed[key])
        if case.get("warning"):
            assert f"collaboration fedP: {case['warning']}" in warnings
    else:
        assert errors == [f"collaboration fedP: {case['error']}"]


def test_strategies_match_the_autogen_definitions():
    from autogen.JsonCollaborationDefinitions import CollaborationEnums
    assert list(collaboration_params.STRATEGIES) == CollaborationEnums["strategies"]


def test_fusion_and_unknown_strategies_are_not_checked_here():
    dc = {"collaborations": [{"name": "fu", "paradigm": "fusion", "roles": {"members": ["a"], "fuser": "f"},
                              "strategy": {"name": "majority", "params": {"f": 1.5}}},
                             {"name": "x", "strategy": {"name": "nosuch", "params": {"f": 1.5}}},
                             "not an object"]}
    assert collaboration_params.validate(dc) == ([], [])


def test_non_finite_numbers_are_refused():
    dc = {"collaborations": [{"name": "fedP", "strategy": {"name": "fedprox", "params": {"mu": float("nan")}}}]}
    assert collaboration_params.validate(dc)[0] == ["collaboration fedP: strategy.params.mu must be a number, got NaN"]


def test_apiserver_validate_jsons_reports_parameter_errors():
    from apiServer import ApiServer
    dc = {"collaborations": [{"name": "fedP", "strategy": {"name": "krum", "params": {"f": 1.5}}}]}
    report = ApiServer.validate_jsons(dc, {"connectionsMap": {}}, log=False)
    assert "collaboration fedP: strategy.params.f must be an integer, got 1.5" in report["errors"]


def test_codecs_match_the_autogen_definitions():
    from autogen.JsonCollaborationDefinitions import CollaborationEnums
    assert list(collaboration_params.UPLINK_CODECS) == CollaborationEnums["uplink_codecs"]
    assert list(collaboration_params.DOWNLINK_CODECS) == CollaborationEnums["downlink_codecs"]


def _compression_dc(compression):
    return {"collaborations": [{"name": "fedP", "roles": {"server": "ws", "clients": ["w1"]},
                                "compression": compression}]}


def test_downlink_delta_int8_is_accepted():
    assert collaboration_params.validate(_compression_dc({"uplink": "delta_int8", "downlink": " Delta_INT8 "})) == ([], [])
    assert collaboration_params.check_compression({"downlink": "delta_int8"}) == {"uplink": "none", "downlink": "delta_int8"}
    assert collaboration_params.validate(_compression_dc(None)) == ([], [])


def test_unknown_codecs_are_refused_like_nerlFedConfig():
    # the messages of nerlFedConfig:parse_compression/2
    errors, _ = collaboration_params.validate(_compression_dc({"downlink": " TopK "}))
    assert errors == ['collaboration fedP: compression.downlink "topk" is not one of '
                      '[none,float16,bfloat16,delta_int8]']
    errors, _ = collaboration_params.validate(_compression_dc({"uplink": 5}))
    assert errors == ['collaboration fedP: compression.uplink "5" is not one of '
                      '[none,float16,bfloat16,int8,int8_stochastic,topk,randk,delta_int8]']


# round.mode (sync | buffered): golden vectors shared with nerlFedBuffer_tests and nerl_model
ROUND_GOLDEN = os.path.join(REPO, "src_erl", "NerlnetApp", "test", "data", "collab", "round_mode_golden.json")

with open(ROUND_GOLDEN, encoding="utf-8") as _handle:
    ROUND_CASES = json.load(_handle)["cases"]


def _round_dc(case):
    paradigm = case.get("paradigm", "federated")
    roles = {"hierarchical": {"server": "ws", "aggregators": {"agg": ["w1", "w2"]}},
             "gossip": {"peers": ["w1", "w2"]}}.get(paradigm, {"server": "ws", "clients": ["w1", "w2"]})
    entry = {"name": "fedB", "paradigm": paradigm, "roles": roles}
    entry.update({key: case[key] for key in ("strategy", "round", "participation") if key in case})
    return {"collaborations": [entry]}


@pytest.mark.parametrize("case", ROUND_CASES, ids=[json.dumps(c, sort_keys=True)[:70] for c in ROUND_CASES])
def test_golden_round_mode(case):
    errors, warnings = collaboration_params.validate(_round_dc(case))
    if case["error"] is None:
        assert errors == []
        parsed = collaboration_params.parse_round(case["round"], "fedB")
        for key, value in case.get("normalized", {}).items():
            assert parsed[key] == value and type(parsed[key]) is type(value), (key, parsed[key])
        strategy = case.get("strategy", {})
        params = collaboration_params.parse_params(strategy.get("name", "fedavg"), strategy.get("params", {}))
        if parsed["mode"] == "buffered":
            for key, spec in collaboration_params.BUFFERED_PARAM_SPECS.get(strategy.get("name", "fedavg"), {}).items():
                if key in params:
                    params[key] = collaboration_params.checked_value(params[key], *spec, "fedB", key)
        for key, value in case.get("normalized_params", {}).items():
            assert params[key] == value and type(params[key]) is type(value), (key, params[key])
        if case.get("warning"):
            assert f"collaboration fedB: {case['warning']}" in warnings
        if case.get("no_warning"):
            assert f"collaboration fedB: {case['no_warning']}" not in warnings
    else:
        assert errors == [f"collaboration fedB: {case['error']}"]


def test_round_mode_enums_match_the_autogen_definitions():
    from autogen.JsonCollaborationDefinitions import CollaborationEnums, CollaborationDefaults
    assert list(collaboration_params.ROUND_MODES) == CollaborationEnums["round_modes"]
    assert list(collaboration_params.STALENESS_WEIGHTINGS) == CollaborationEnums["staleness_weightings"]
    assert set(collaboration_params.BUFFERED_STRATEGIES) < set(CollaborationEnums["strategies"])
    defaults = collaboration_params.parse_round({})
    for key in ("buffer_size", "max_staleness", "staleness_alpha", "staleness_hinge"):
        assert defaults[key] == CollaborationDefaults[key]


CONSENSUS_GOLDEN = os.path.join(REPO, "src_erl", "NerlnetApp", "test", "data", "collab", "consensus_golden.json")
with open(CONSENSUS_GOLDEN, encoding="utf-8") as _handle:
    CONSENSUS_CASES = json.load(_handle)["cases"]


@pytest.mark.parametrize("case", CONSENSUS_CASES, ids=[json.dumps(c, sort_keys=True)[:70] for c in CONSENSUS_CASES])
def test_golden_final_consensus(case):
    """topology.final_consensus: the same accepted values and messages as nerlFedConfig (nerlFedGossipConsensus_tests)"""
    dc = {"collaborations": [{"name": "gc", "paradigm": "gossip", "roles": {"peers": ["p1", "p2", "p3", "p4"]},
                              "topology": case["topology"]}]}
    errors, _warnings = collaboration_params.validate(dc)
    if case["error"] is None:
        assert errors == []
        parsed = dict(collaboration_params.parse_topology_consensus(case["topology"]), graph=case["topology"].get("graph", "ring"))
        for key, value in case["normalized"].items():
            assert parsed[key] == value and type(parsed[key]) is type(value), (key, parsed[key])
    else:
        assert errors == [f"collaboration gc: {case['error']}"]


def test_final_consensus_modes_match_the_autogen_definitions():
    import importlib.util
    spec = importlib.util.spec_from_file_location("collab_defs", os.path.join(REPO, "src_py", "autogen", "JsonCollaborationDefinitions.py"))
    defs = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(defs)
    assert tuple(defs.CollaborationEnums["final_consensus_modes"]) == collaboration_params.FINAL_CONSENSUS_MODES
    for key, value in collaboration_params.TOPOLOGY_CONSENSUS_DEFAULTS.items():
        assert defs.CollaborationDefaults[key] == value


def test_gossip_neighbours_match_the_erlang_topologies():
    peers = ["a", "b", "c", "d", "e"]
    assert collaboration_params.gossip_neighbours("a", peers, {"graph": "ring"}) == ["b", "e"]
    assert collaboration_params.gossip_neighbours("a", peers, {"graph": "k_regular", "degree": 4}) == ["b", "c", "d", "e"]
    assert collaboration_params.gossip_neighbours("c", peers, {"graph": "full"}) == ["a", "b", "d", "e"]
    assert collaboration_params.gossip_neighbours("b", peers, {"graph": "connection_map", "connections": {"a": ["b"], "b": ["c"]}}) == ["a", "c"]
