################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
router_policies: Python mirror of src_erl/NerlnetApp/src/nerlRouting.erl.

Every golden vector of src_erl/NerlnetApp/test/data/routing/ (shared with the
Erlang nerlRouting_tests and the Rust nerl_model tests) must give exactly the
"expected" object: tables, candidates, alternates, coverage, longest path and
the message texts.
"""

import glob
import json
import os
import random

import pytest

import router_policies as rp

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", ".."))
GOLDEN_DIR = os.path.join(REPO_ROOT, "src_erl", "NerlnetApp", "test", "data", "routing")
GOLDEN_FILES = sorted(glob.glob(os.path.join(GOLDEN_DIR, "*.json")))
CONN_FILES = sorted(glob.glob(os.path.join(REPO_ROOT, "inputJsonsFiles", "ConnectionMap", "*.json")) +
                    glob.glob(os.path.join(REPO_ROOT, "tests", "inputJsonsFiles", "conn_*.json")))

RING4 = {"connectionsMap": {"r1": ["mainServer", "r2"], "r2": ["r3", "s1"],
                            "r3": ["r4", "c1"], "r4": ["r1", "c2"]}}


def dc_routers(names, policy, **extra):
    return {"routers": [{"name": name, "policy": policy, **extra} for name in names]}


def load(path):
    with open(path, encoding="utf-8") as json_file:
        return json.load(json_file)


def test_golden_vectors_exist():
    assert len(GOLDEN_FILES) >= 15


@pytest.mark.parametrize("path", GOLDEN_FILES, ids=os.path.basename)
def test_golden_vector(path):
    case = load(path)
    given, expected = case["input"], case["expected"]
    edges = [tuple(edge) for edge in given["edges"]]
    conn = given.get("conn", {})
    if "connectionsMap" in conn:
        assert rp.conn_edges(conn) == edges
    actual = rp.compute(edges, dc=given.get("dc", {}), conn=conn, routers=given.get("routers")).expected()
    for key in sorted(set(expected) | set(actual)):
        assert (key, actual.get(key, "missing")) == (key, expected.get(key, "missing"))


def test_validate_reads_dc_and_conn():
    errors, warnings, infos = rp.validate(dc_routers(["r1", "r2", "r3", "r4"], "1"), RING4)
    assert (errors, warnings, infos) == ([], [], [])
    errors, _, _ = rp.validate({"routers": [{"name": "r1"}], "nerlnetSettings": {"routing": {"ttl": 1}}},
                               json.dumps(RING4))
    assert errors == ["nerlnetSettings.routing.ttl must be an integer between 2 and 255"]
    errors, _, _ = rp.validate({}, "/nonexistent/conn.json")
    assert errors and errors[0].startswith("cannot read json:")


def test_ring4_ecmp_plan_values():
    result = rp.compute(rp.conn_edges(RING4), dc=dc_routers(["r1", "r2", "r3", "r4"], "1"), conn=RING4)
    assert result.ok and result.warnings == [] and result.infos == []
    for router, dest, hop in [("r2", "c2", "r1"), ("r2", "r4", "r3"), ("r3", "apiServer", "r2"),
                              ("r3", "mainServer", "r4"), ("r3", "r1", "r2"), ("r1", "c1", "r2"), ("r1", "r3", "r4")]:
        assert (router, dest, result.next_hop(router, dest)) == (router, dest, hop)
    assert result.candidates_of("r2", "c2") == ["r1", "r3"]
    assert result.path("s1", "c2") == ["s1", "r2", "r1", "r4", "c2"]
    assert result.route_stats_enabled("r2") and result.policy("c1") == 0
    text = result.describe()
    assert "router r2: policy 1 (ECMP)" in text
    assert "apiServer \u2192 r1 \u2192 r2 \u2192 r3 \u2192 c1" in text


def test_policy0_queries():
    result = rp.compute(rp.conn_edges(RING4), dc=dc_routers(["r1", "r2", "r3", "r4"], "0"), conn=RING4)
    assert result.next_hop("r1", "r3") == "r2"
    assert result.path("r2", "c2") == ["r2", "r1", "r4", "c2"]
    assert result.next_hop("r1", "r1") is None and result.path("r1", "r1") is None
    assert result.next_hop("r1", "unknown") is None and result.table("unknown") == {}
    assert not result.route_stats_enabled("r1")


def test_ttl_follows_the_runtime():
    """Forwarders drop a frame at ttl <= 1: an H-hop path delivers with ttl >= H."""
    dc = dc_routers(["r1", "r2", "r3", "r4"], "0")
    dc["nerlnetSettings"] = {"routing": {"ttl": 4}}  # longest forwarding path: 4 hops
    assert rp.validate(dc, RING4)[0] == []
    dc["nerlnetSettings"]["routing"]["ttl"] = 3
    assert rp.validate(dc, RING4)[0] == [
        "nerlnetSettings.routing.ttl 3 must be at least the longest forwarding path "
        "(4 hops: apiServer \u2192 r1 \u2192 r2 \u2192 r3 \u2192 c1)"]


def _detour_warnings(warnings):
    return [w for w in warnings if "failover detour" in w]


def _undirected(pairs):
    return [edge for a, b in pairs for edge in ((a, b), (b, a))]


def test_failover_detour_ttl_ring():
    """A detoured frame keeps its TTL: ring of four with failover, 4-hop paths, 5-hop detours."""
    dc = dc_routers(["r1", "r2", "r3", "r4"], "0", failover="true")
    result = rp.compute(rp.conn_edges(RING4), dc=dc, conn=RING4)
    assert result.ok and _detour_warnings(result.warnings) == []
    assert result.longest_path == (4, ["apiServer", "r1", "r2", "r3", "c1"])
    assert result.longest_detour == (5, ["apiServer", "r1", "r4", "r3", "r2", "s1"], "r1", "r4")
    dc["nerlnetSettings"] = {"routing": {"ttl": 5}}
    assert _detour_warnings(rp.validate(dc, RING4)[1]) == []
    dc["nerlnetSettings"]["routing"]["ttl"] = 4  # enough for every primary path: a warning, not an error
    errors, warnings, _ = rp.validate(dc, RING4)
    assert errors == []
    assert _detour_warnings(warnings) == [
        "nerlnetSettings.routing.ttl 4 should be at least 5, the longest path with one failover detour "
        "(apiServer \u2192 r1 \u2192 r4 \u2192 r3 \u2192 r2 \u2192 s1, detour at r1 via r4); "
        "frames on that detour would expire"]
    dc["nerlnetSettings"]["routing"]["ttl"] = 3
    assert rp.validate(dc, RING4)[0][0].startswith("nerlnetSettings.routing.ttl 3 must be at least the longest")
    dc["nerlnetSettings"]["routing"]["ttl"] = 4
    dc["nerlnetSettings"]["transport"] = {"wire": "legacy"}  # no detours without frames
    result = rp.compute(rp.conn_edges(RING4), dc=dc, conn=RING4)
    assert result.longest_detour is None and _detour_warnings(result.warnings) == []


def test_failover_off_has_no_detour():
    dc = dc_routers(["r1", "r2", "r3", "r4"], "0")
    dc["nerlnetSettings"] = {"routing": {"ttl": 4}}
    result = rp.compute(rp.conn_edges(RING4), dc=dc, conn=RING4)
    assert result.ok and result.warnings == [] and result.longest_detour is None


def test_failover_line_has_no_alternate():
    edges = _undirected([("c1", "r1"), ("r1", "r2"), ("r2", "r3"), ("r3", "c2")])
    dc = dc_routers(["r1", "r2", "r3"], "0", failover="true")
    dc["nerlnetSettings"] = {"routing": {"ttl": 4}}
    result = rp.compute(edges, dc=dc)
    assert result.ok and result.longest_detour is None and _detour_warnings(result.warnings) == []


LONG_ALTERNATE = _undirected([("c1", "r1"), ("r1", "r2"), ("r2", "c2"), ("r1", "r3"), ("r3", "r4"),
                              ("r4", "r5"), ("r5", "r2")])


def _long_alternate(static=None):
    dc = {"routers": [{"name": r, "failover": str(r == "r1").lower()} for r in ["r1", "r2", "r3", "r4", "r5"]],
          "nerlnetSettings": {"routing": {"ttl": 5}}}
    routing = {"linkCosts": {"r1<->r3": 10}}
    if static:
        routing["staticRoutes"] = static
    return rp.compute(LONG_ALTERNATE, dc=dc, conn={"routing": routing})


def test_failover_alternate_longer_than_primary():
    result = _long_alternate()
    assert result.alternate("r1", "r2") == ("r3", "link")
    assert result.longest_path == (5, ["c1", "r1", "r2", "r5", "r4", "r3"])
    assert result.longest_detour == (6, ["c1", "r1", "r3", "r4", "r5", "r2", "c2"], "r1", "r3")
    assert [w.split(",")[0] for w in _detour_warnings(result.warnings)] == [
        "nerlnetSettings.routing.ttl 5 should be at least 6"]


def test_failover_static_routes_are_not_detoured():
    result = _long_alternate({"r1": {"c2": "r2", "r2": "r2"}})
    assert result.alternate("r1", "c2") is None and result.alternate("r1", "r2") is None
    hops, _, at, via = result.longest_detour
    assert hops < 6 and (at, via) == ("r1", "r3")
    assert _detour_warnings(result.warnings) == []


def test_failover_detour_matches_brute_force():
    """Longest detour = brute force over every forwarding walk of every origin."""
    rng = random.Random(20261224)
    for _ in range(100):
        n_routers = 3 + rng.randint(1, 6)
        routers = [f"r{i}" for i in range(1, n_routers + 1)]
        pairs = [(routers[rng.randrange(i)], routers[i]) for i in range(1, n_routers)]
        pairs += [(a, b) for a in routers for b in routers if a < b and rng.random() < 0.25]
        pairs += [(f"e{i}", rng.choice(routers)) for i in range(1, 2 + rng.randint(1, 4))]
        policy = rng.choice(["0", "1"])
        failover = {r for r in routers if rng.random() < 0.5}
        dc = {"routers": [{"name": r, "policy": policy, "failover": str(r in failover).lower()} for r in routers]}
        result = rp.compute(_undirected(pairs), dc=dc)
        assert result.ok

        def branches(x, d):
            if x in routers and policy == "1":
                return result.candidates_of(x, d)
            return [result.next_hop(x, d)]

        def post(x, d):
            return 0 if x == d else 1 + max(post(y, d) for y in branches(x, d))

        def walks(x, d, k):
            if x == d:
                return [(d, k)]
            return [(x, k)] + [w for y in branches(x, d) for w in walks(y, d, k + 1)]

        vertices = result.graph.vertices
        expected = max([0] + [k + 1 + post(result.alternate(r, d)[0], d)
                              for d in vertices for o in vertices if o != d
                              for r, k in walks(o, d, 0) if r in failover and result.alternate(r, d)])
        if result.longest_detour is None:
            assert expected == 0
        else:
            hops, path, at, via = result.longest_detour
            assert hops == expected == len(path) - 1
            assert path[path.index(at) + 1] == via and at not in path[path.index(at) + 1:]


def test_self_loop_is_ignored():
    edges = [("r1", "r1"), ("r1", "c1"), ("c1", "r1"), ("r1", "r2"), ("r2", "r1"), ("r2", "c2"), ("c2", "r2")]
    result = rp.compute(edges, routers=["r1", "r2"])
    assert result.ok and result.warnings == []
    assert result.path("c1", "c2") == ["c1", "r1", "r2", "c2"]


def test_values_follow_the_erlang_parser():
    assert rp._to_integer(" 16 ") == 16 and rp._to_integer("+5") == 5 and rp._to_integer(2.0) == 2
    for bad in ("1_000", "1e3", "1.5", 1.5, True, None, [], "\u00a016", float("nan"), float("inf")):
        assert rp._to_integer(bad) is None, bad
    assert rp._to_bool(" TRUE ") is True and rp._to_bool(False) is False and rp._to_bool(1) is None


def bfs_next_hop(edges, origin, dest):
    """Next hop of digraph:get_short_path/3 (reference: breadth first search on edges in insertion order)."""
    out = {}
    for a, b in edges:
        out.setdefault(a, [])
        if b not in out[a]:
            out[a].append(b)
    parent, queue = {origin: None}, [origin]
    while queue:
        vertex = queue.pop(0)
        for neighbour in out.get(vertex, []):
            if neighbour not in parent:
                parent[neighbour] = vertex
                queue.append(neighbour)
    if origin == dest or dest not in parent:
        return None
    while parent[dest] != origin:
        dest = parent[dest]
    return dest


def strongly_connected(edges):
    vertices = {v for edge in edges for v in edge}
    for origin in vertices:
        seen, stack = {origin}, [origin]
        while stack:
            vertex = stack.pop()
            for a, b in edges:
                if a == vertex and b not in seen:
                    seen.add(b)
                    stack.append(b)
        if seen != vertices:
            return False
    return True


@pytest.mark.parametrize("path", CONN_FILES, ids=os.path.basename)
def test_repository_connection_maps(path):
    """Policy 0 is the next hop of digraph:get_short_path/3; policy 1 forwards loop free."""
    conn = load(path)
    edges = rp.conn_edges(conn)
    assert strongly_connected(edges), f"{os.path.basename(path)}: not all entities connected"
    routers = sorted(conn["connectionsMap"])
    result = rp.compute(edges, dc=dc_routers(routers, "0"))
    vertices = result.graph.vertices
    for origin in vertices:
        for dest in vertices:
            assert result.next_hop(origin, dest) == bfs_next_hop(edges, origin, dest), (origin, dest)
    ecmp = rp.compute(edges, dc=dc_routers(routers, "1"))
    assert not [e for e in ecmp.errors if "loop" in e]


def test_random_graphs_ecmp_properties():
    rng = random.Random(7)
    for _ in range(40):
        routers = [f"r{i}" for i in range(rng.randint(2, 7))]
        edges = [(routers[i], routers[i + 1]) for i in range(len(routers) - 1)]
        for _ in range(rng.randint(0, 6)):
            a, b = rng.sample(routers, 2)
            edges.append((a, b))
        clients = [f"c{i}" for i in range(rng.randint(1, 4))]
        for client in clients:
            edges.append((client, rng.choice(routers)))
        both = []
        for a, b in edges:
            both += [(a, b), (b, a)]
        result = rp.compute(both, dc=dc_routers(routers, "1"))
        assert result.ok, result.errors
        for origin in result.graph.vertices:
            for dest in result.graph.vertices:
                if origin == dest:
                    continue
                path = result.path(origin, dest)
                assert path is not None and len(set(path)) == len(path)
                assert all(v in routers for v in path[1:-1])  # router-only transit
        shuffled = list(both)
        rng.shuffle(shuffled)
        again = rp.compute(shuffled, dc=dc_routers(list(reversed(routers)), "1"))
        assert again.next_hops == result.next_hops  # ECMP does not depend on edge or entry order


ROUTING_EXAMPLES = [
    ("inputJsonsFiles/DistributedConfig/dc_mnist_4w_5d_4r_4s_routing.json",
     "inputJsonsFiles/ConnectionMap/conn_4Router4Client4S_routing.json"),
    ("examples/routing_ring/dc_ring4_ecmp.json", "examples/routing_ring/conn_ring4.json"),
    ("examples/routing_ring/dc_ring4_policy0.json", "examples/routing_ring/conn_ring4.json"),
]


@pytest.mark.parametrize("dc_path, conn_path", ROUTING_EXAMPLES, ids=lambda p: os.path.basename(p))
def test_routing_examples_validate_clean(dc_path, conn_path):
    errors, warnings, infos = rp.validate(os.path.join(REPO_ROOT, dc_path), os.path.join(REPO_ROOT, conn_path))
    assert (errors, warnings, infos) == ([], [], [])


def test_routing_examples_tables():
    """The tables the example READMEs describe."""
    def tables(dc_path, conn_path):
        conn = load(os.path.join(REPO_ROOT, conn_path))
        return rp.compute(rp.conn_edges(conn), dc=load(os.path.join(REPO_ROOT, dc_path)), conn=conn)

    ring = tables(*ROUTING_EXAMPLES[1])
    assert (ring.next_hop("router_1", "client_1"), ring.next_hop("router_1", "client_2")) == ("router_2", "router_4")  # ECMP splits source_1's traffic
    ring0 = tables(*ROUTING_EXAMPLES[2])
    assert (ring0.next_hop("router_1", "client_1"), ring0.next_hop("router_1", "client_2")) == ("router_2", "router_2")  # policy 0: one side of the ring
    mnist = tables(*ROUTING_EXAMPLES[0])
    assert mnist.next_hop("r3", "mainServer") == "r4" and mnist.static == {"r3": {"apiServer": "r4", "mainServer": "r4"}}
    assert mnist.next_hop("r2", "r4") == "r3" and mnist.next_hop("r4", "c2") == "r3"   # costs keep transit off r1
    assert mnist.candidates_of("r1", "c3") == ["r2", "r4"] and mnist.candidates_of("r3", "c1") == ["r2", "r4"]
