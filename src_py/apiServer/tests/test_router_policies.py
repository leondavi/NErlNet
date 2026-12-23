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
