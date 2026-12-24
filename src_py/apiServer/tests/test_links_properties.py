################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
links_properties: Python validator of linksProperties (conn_*.json), the same
matrix as src_erl/NerlnetApp/test/nerlLinksProperties_tests.erl.
"""

import json

import pytest

import links_properties as lp

CONNECTIONS = {"r1": ["mainServer", "c1", "s1", "r2"], "r2": ["c2"]}


def conn(links=None):
    conn_json = {"connectionsMap": CONNECTIONS}
    if links is not None:
        conn_json["linksProperties"] = links
    return conn_json


def test_no_links_properties():
    parsed = lp.parse(conn())
    assert parsed == {"default": lp.builtin_defaults()}
    assert lp.lookup("r1", "c1", parsed) == {"latencyMs": 0, "jitterMs": 0, "bandwidthKbps": 0,
                                             "lossPct": 0, "queuePkts": 0, "lossClasses": ["data"],
                                             "outages": []}
    assert lp.validate(conn()) == []


def test_directed_and_bidirectional():
    links = {"default": {"latencyMs": 5, "lossClasses": ["data", "BULK"]},
             "r1->c1": {"latencyMs": "20", "jitterMs": 2.5},
             " r1 <-> r2 ": {"bandwidthKbps": 1000, "lossPct": "5"},
             "r1->mainServer": {"queuePkts": 10},
             "apiServer->r1": {"latencyMs": 1}}  # router of mainServer is adjacent to apiServer
    parsed = lp.parse(conn(links))
    default = parsed["default"]
    assert default["latencyMs"] == 5 and default["lossClasses"] == ["data", "bulk"]
    r1_c1 = lp.lookup("r1", "c1", parsed)
    assert (r1_c1["latencyMs"], r1_c1["jitterMs"], r1_c1["lossClasses"]) == (20, 2.5, ["data", "bulk"])
    assert lp.lookup("c1", "r1", parsed) == default  # directed
    assert lp.lookup("r1", "r2", parsed)["bandwidthKbps"] == 1000
    assert lp.lookup("r2", "r1", parsed)["lossPct"] == 5 and lp.lookup("r2", "r1", parsed)["latencyMs"] == 5
    assert lp.lookup("r1", "mainServer", parsed)["queuePkts"] == 10
    assert set(parsed) == {"default", ("r1", "c1"), ("r1", "r2"), ("r2", "r1"), ("r1", "mainServer"), ("apiServer", "r1")}
    assert lp.validate(conn(links)) == []


@pytest.mark.parametrize("links, expected", [
    ({"r1->c9": {}}, "unknown entity c9"),
    ({"c1->c2": {}}, "c1 and c2 are not adjacent"),
    ({"mainServer<->c1": {}}, "mainServer and c1 are not adjacent"),
    ({"r1=>c1": {}}, "bad link key"),
    ({"->c1": {}}, "bad link key"),
    ({"r1->r1": {}}, "self link"),
    ({"r1->c1": {"latencyMs": -1}}, "latencyMs must be >= 0"),
    ({"r1->c1": {"lossPct": 101}}, "lossPct must be <= 100"),
    ({"r1->c1": {"bandwidthKbps": "fast"}}, "bandwidthKbps must be a number"),
    ({"r1->c1": {"bandwidthKbps": True}}, "bandwidthKbps must be a number"),
    ({"r1->c1": {"latency": 1}}, "unknown property latency"),
    ({"r1->c1": {"lossClasses": ["video"]}}, "unknown class 'video'"),
    ({"r1->c1": {"lossClasses": "data"}}, "lossClasses must be a list"),
    ({"default": {"jitterMs": "-2"}}, "jitterMs must be >= 0"),
    ({"r1->c1": 5}, "properties must be an object"),
    ({"r1->c1": {}, "r1<->c1": {}}, "duplicate link r1->c1"),
])
def test_validation_matrix(links, expected):
    errors = lp.validate(conn(links))
    assert len(errors) == 1 and expected in errors[0], errors
    with pytest.raises(lp.LinksPropertiesError, match=expected):
        lp.parse(conn(links))


def test_validate_collects_all_errors_and_reads_files(tmp_path):
    links = {"r1->c9": {}, "r1->c1": {"lossPct": 200}, "r1->s1": {"latencyMs": 3}}
    errors = lp.validate(conn(links))
    assert len(errors) == 2
    path = tmp_path / "conn.json"
    path.write_text(json.dumps(conn(links)))
    assert lp.validate(str(path)) == errors
    assert lp.validate(json.dumps(conn(links))) == errors
    assert lp.validate({"connectionsMap": CONNECTIONS, "linksProperties": []}) == ["linksProperties['linksProperties']: not an object: []"]
    assert lp.validate(str(tmp_path / "missing.json"))[0].startswith("cannot read connections json")


def test_dc_entities_are_known_but_must_be_adjacent():
    dc_json = {"devices": [{"name": "d1", "entities": "mainServer,apiServer,r1,r2,c1,c2,c3,s1"}]}
    errors = lp.validate(conn({"r1->c3": {}}), dc_json)
    assert len(errors) == 1 and "r1 and c3 are not adjacent" in errors[0]


def test_outages_windows():
    links = {"default": {"latencyMs": 1},
             "r1->c1": {"outages": [[60000, "61000.5"], ["20000", 35000], [35000, 40000]]},
             "r1<->r2": {"outages": []}}
    parsed = lp.parse(conn(links))
    assert parsed[("r1", "c1")]["outages"] == [[20000, 35000], [35000, 40000], [60000, 61000.5]]  # sorted
    assert parsed[("r1", "c1")]["latencyMs"] == 1  # other properties inherit the default
    assert parsed[("r2", "r1")]["outages"] == []
    assert lp.lookup("c1", "r1", parsed)["outages"] == []


@pytest.mark.parametrize("outages, fragment", [
    ({"start": 1}, "outages must be a list"),
    ([5], "a window must be [startMs, endMs]"),
    ([[1, 2, 3]], "a window must be [startMs, endMs]"),
    ([["a", 2]], "window bounds must be numbers"),
    ([[True, 2]], "window bounds must be numbers"),
    ([[-1, 2]], "0 <= startMs < endMs"),
    ([[5, 5]], "0 <= startMs < endMs"),
    ([[10, 20], [15, 30]], "windows overlap at 15 ms"),
])
def test_outages_errors(outages, fragment):
    errors = lp.validate(conn({"r1->c1": {"outages": outages}}))
    assert len(errors) == 1 and fragment in errors[0] and "'r1->c1'" in errors[0]
