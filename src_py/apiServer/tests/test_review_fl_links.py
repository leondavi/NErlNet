################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Regression tests of links_properties.py (numeric values accepted exactly as
nerlLinksProperties.erl accepts them) and nerlFLDB.py (out of range numbers in
a /flRound record).

    cd src_py && python3 -m pytest apiServer/tests/test_review_fl_links.py -q
"""

import json

import pytest

import links_properties
from nerlFLDB import NerlFLDB, handle_fl_round_post, FL_RECORD_STATUS_STORED, FL_RECORD_STATUS_IGNORED


def conn_with(props: dict) -> dict:
    return {"connectionsMap": {"r1": ["mainServer", "c1", "s1"]},
            "linksProperties": {"r1->c1": props}}


# Strings binary_to_integer / binary_to_float of the main server reject
@pytest.mark.parametrize("value", ["nan", "inf", "-inf", "1e3", ".5", "5.", "1_000", "0x10", "Infinity"])
def test_numeric_strings_rejected_by_erlang_are_invalid(value):
    errors = links_properties.validate(conn_with({"latencyMs": value}))
    assert errors and "latencyMs must be a number" in errors[0]


# Strings both parsers accept
@pytest.mark.parametrize("value,expected", [("5", 5), ("+5", 5), (" 7 ", 7), ("1.5", 1.5), ("+1.5", 1.5),
                                            ("1.5e3", 1500.0), ("1.5E-3", 0.0015)])
def test_numeric_strings_accepted_by_erlang_are_valid(value, expected):
    conn = conn_with({"latencyMs": value})
    assert links_properties.validate(conn) == []
    assert links_properties.parse(conn)[("r1", "c1")]["latencyMs"] == expected


def test_non_finite_json_numbers_are_invalid():
    # Python's json accepts the NaN / Infinity literals (jsx does not)
    conn = json.loads('{"connectionsMap": {"r1": ["mainServer", "c1"]}, '
                      '"linksProperties": {"r1->c1": {"lossPct": NaN}, "c1->r1": {"latencyMs": Infinity}}}')
    errors = links_properties.validate(conn)
    assert len(errors) == 2
    assert all("must be a number" in error for error in errors)


def test_fl_round_with_overflowing_numbers_is_stored_not_raised():
    """1e400 decodes to inf: int(inf) raised OverflowError out of handle_fl_round_post."""
    db = NerlFLDB("p")
    status, records, error = handle_fl_round_post(b'{"collaboration": "fedA", "round": 1, "samples": 1e400, "bytes_up": Infinity}',
                                                  None, db)
    assert status == FL_RECORD_STATUS_STORED and error is None
    assert records[0].samples is None and records[0].bytes_up is None
    assert len(db) == 1


def test_fl_round_with_infinite_round_is_ignored():
    status, records, error = handle_fl_round_post(b'{"collaboration": "fedA", "round": 1e400}', None, NerlFLDB())
    assert status == FL_RECORD_STATUS_IGNORED and records == []
    assert "round" in error


def test_fl_round_large_integer_counters_are_exact():
    big = 2 ** 53 + 1
    status, records, _ = handle_fl_round_post(json.dumps({"collaboration": "a", "round": 2, "bytes_down": big}).encode(), None, NerlFLDB())
    assert status == FL_RECORD_STATUS_STORED
    assert records[0].bytes_down == big
