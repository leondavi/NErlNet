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
