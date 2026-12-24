################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Router policies: validation and routing tables of a cluster - mirrors
src_erl/NerlnetApp/src/nerlRouting.erl (same algorithms, same ordering, same
message texts; golden vectors in src_erl/NerlnetApp/test/data/routing/, format
and normative algorithm in its README.md, reference in docs/Routing.md).

Inputs:
    DC "routers" entries     {"name", "policy", "failover", "qos"}
    conn "routing" section   {"linkCosts", "staticRoutes", "nextHopWeights"}
    nerlnetSettings.routing  {"ttl", "routeStats", "failover": {...}}

Policies (DC router "policy"): 0 = shortest path (routing table), 1 = ECMP.
An unknown code is a warning and runs as 0; entities that are not routers
always use 0.

    validate(dc_json, conn_json) -> (errors, warnings, infos)
    compute(edges, dc=None, conn=None, routers=None) -> RoutingResult
    conn_edges(conn_json) -> [(from, to), ...]   the communication graph as jsonParser builds it

The json arguments of validate() may be decoded dicts, json strings or paths.

    python3 router_policies.py <dc.json> <conn.json>    prints the messages and the tables
"""

import heapq
import json
import re
import sys
from collections import deque

POLICY_SHORTEST_PATH = 0
POLICY_ECMP = 1
KNOWN_POLICIES = (POLICY_SHORTEST_PATH, POLICY_ECMP)
POLICY_NAMES = {POLICY_SHORTEST_PATH: "shortest path", POLICY_ECMP: "ECMP"}

DEFAULT_TTL = 16
MIN_TTL = 2
MAX_TTL = 255
DEFAULT_LINK_COST = 1
MAX_LINK_COST = 65535
MAX_NEXT_HOP_WEIGHT = 100
MAX_CLASS_WEIGHT = 64
TRAFFIC_CLASSES = ("control", "fl", "data", "bulk")
DROPPABLE_CLASSES = ("data", "bulk")
DEFAULT_CLASS_WEIGHTS = {"control": 8, "fl": 4, "data": 2, "bulk": 1}
DEFAULT_FAILOVER = {"failThreshold": 3, "holdDownMs": 5000, "revert": "never", "revertQuietMs": 1000}
MAIN_SERVER_NAME = "mainServer"
API_SERVER_NAME = "apiServer"
ARROW = " \u2192 "

# string:trim/1 whitespace of Erlang (Python's str.strip() removes more characters)
_ERL_WHITESPACE = "\t\n\x0b\x0c\r \x85\u200e\u200f\u2028\u2029"
_ERL_INTEGER_RE = re.compile(r"[+-]?[0-9]+")


class RoutingResult:
    """
    Result of compute(): ok is True when the configuration is valid; errors,
    warnings and infos are sorted message lists without duplicates. When ok,
    the tables are filled (names are entity names):
        routers, policies, router_options, settings, link_costs {"default": c, (a, b): c},
        costs_present, next_hops {origin: {dest: hop}}, candidates {router: {dest: [hops]}},
        static, next_hop_weights, alternates {router: {dest: (via, "node"|"link")}},
        coverage {router: {"covered", "total", "pct"}}, longest_path (hops, [path]),
        longest_detour (hops, [path], router, alternate) or None: the longest path with one
        failover detour (routers with failover on, frame wire)
    """

    def __init__(self):
        self.ok = False
        self.errors, self.warnings, self.infos = [], [], []
        self.graph = None
        self.routers = []
        self.policies = {}
        self.router_options = {}
        self.settings = {}
        self.link_costs = {"default": DEFAULT_LINK_COST}
        self.costs_present = False
        self.next_hops = {}
        self.candidates = {}
        self.static = {}
        self.next_hop_weights = {}
        self.alternates = {}
        self.coverage = {}
        self.longest_path = (0, [])
        self.longest_detour = None

    # ---- queries (same as the nerlRouting API) ----
    def next_hop(self, origin, dest):
        """Next hop from origin towards dest, or None (no route)."""
        return self.next_hops.get(origin, {}).get(dest)

    def table(self, origin) -> dict:
        return dict(self.next_hops.get(origin, {}))

    def path(self, origin, dest):
        """Forwarding path [origin, ..., dest] following the assigned next hops, or None."""
        return _path(self.next_hops, len(self.graph.vertices) if self.graph else 0, origin, dest)

    def candidates_of(self, router, dest) -> list:
        return list(self.candidates.get(router, {}).get(dest, []))

    def alternate(self, router, dest):
        """(via, "node" | "link") or None."""
        return self.alternates.get(router, {}).get(dest)

    def policy(self, name) -> int:
        return self.policies.get(name, POLICY_SHORTEST_PATH)

    def route_stats_enabled(self, name) -> bool:
        """Whether route.<dest>.<hop> stats are kept: routing.routeStats or a policy other than 0."""
        return bool(self.settings.get("routeStats")) or self.policy(name) != POLICY_SHORTEST_PATH

    def path_cost(self, path) -> int:
        return _path_cost(self.link_costs, path)

    def expected(self) -> dict:
        """The result in the "expected" format of the golden vectors."""
        if not self.ok:
            return {"result": "error", "errors": list(self.errors)}
        link_costs = {("default" if key == "default" else f"{key[0]}->{key[1]}"): value
                      for key, value in self.link_costs.items()}
        hops, path = self.longest_path
        return {
            "result": "ok",
            "warnings": list(self.warnings),
            "infos": list(self.infos),
            "policies": {router: self.policy(router) for router in self.routers},
            "settings": {"ttl": self.settings["ttl"], "routeStats": self.settings["routeStats"],
                         "wire": self.settings["wire"], "failover": dict(self.settings["failover"])},
            "routerOptions": {router: {"failover": options["failover"],
                                       "qos": {key: dict(value) for key, value in options["qos"].items()}}
                              for router, options in self.router_options.items()},
            "linkCosts": link_costs,
            "costsPresent": self.costs_present,
            "nextHops": {origin: dict(table) for origin, table in self.next_hops.items()},
            "candidates": {router: {dest: list(c) for dest, c in self.candidates.get(router, {}).items()}
                           for router in self.routers},
            "static": {router: dict(routes) for router, routes in self.static.items()},
            "nextHopWeights": {router: dict(weights) for router, weights in self.next_hop_weights.items()},
            "alternates": {router: {dest: {"via": via, "protection": protection}
                                    for dest, (via, protection) in alternates.items()}
                           for router, alternates in self.alternates.items()},
            "coverage": {router: dict(coverage) for router, coverage in self.coverage.items()},
            "longestPath": {"hops": hops, "path": list(path)},
            "longestDetour": None if self.longest_detour is None else {
                "hops": self.longest_detour[0], "path": list(self.longest_detour[1]),
                "at": self.longest_detour[2], "via": self.longest_detour[3]},
        }

    def describe(self, name=None) -> str:
        """Human-readable tables of every router (or of one entity)."""
        if not self.ok:
            return "\n".join(self.errors)
        if name is not None:
            return self._describe_one(name)
        hops, path = self.longest_path
        n_static = sum(len(routes) for routes in self.static.values())
        header = (f"routing: ttl {self.settings['ttl']}, routeStats {str(self.settings['routeStats']).lower()}, "
                  f"link costs {'yes' if self.costs_present else 'no'}, static routes {n_static}, "
                  f"longest path {hops} hops ({ARROW.join(path)})\n")
        return header + "".join(self._describe_one(router) for router in self.routers)

    def _describe_one(self, name) -> str:
        policy = self.policy(name)
        if name in self.router_options:
            coverage = self.coverage[name]
            failover = "on" if self.router_options[name]["failover"] else "off"
            head = (f"router {name}: policy {policy} ({POLICY_NAMES[policy]}), failover {failover}, alternates cover "
                    f"{coverage['pct']}% ({coverage['covered']} of {coverage['total']})\n")
        else:
            head = f"{name}: policy {policy} ({POLICY_NAMES[policy]})\n"
        static = self.static.get(name, {})
        rows = [["destination", "next hop", "cost", "candidates", "alternate"]]
        for dest, hop in sorted(self.next_hops.get(name, {}).items()):
            alternate = self.alternate(name, dest)
            rows.append([dest, f"{hop} (static)" if dest in static else hop,
                         str(self.path_cost(self.path(name, dest))),
                         " ".join(self.candidates_of(name, dest)),
                         f"{alternate[0]} ({alternate[1]})" if alternate else "-"])
        widths = [max(len(row[i]) for row in rows) for i in range(len(rows[0]))]
        return head + "".join("  " + "  ".join(cell.ljust(width) for cell, width in zip(row, widths)).rstrip() + "\n"
                              for row in rows)


class _Graph:
    """Vertices (byte order), out-neighbours in edge insertion order, in-neighbours."""

    def __init__(self, edges):
        self.out, self.inn = {}, {}
        seen = set()
        for a, b in edges:
            self.out.setdefault(a, [])
            self.out.setdefault(b, [])
            self.inn.setdefault(a, [])
            self.inn.setdefault(b, [])
            if (a, b) not in seen:
                seen.add((a, b))
                self.out[a].append(b)
                self.inn[b].append(a)
        self.vertices = sorted(self.out)

    def adjacent(self, a, b) -> bool:
        return b in self.out.get(a, ())


class _RoutingError(Exception):
    def __init__(self, message):
        super().__init__(message)
        self.message = message


# ==================================================================
# API
# ==================================================================

def _load(json_or_path):
    """A decoded json dict, a json string or a path to a json file (None -> {})."""
    if json_or_path is None:
        return {}
    if isinstance(json_or_path, dict):
        return json_or_path
    text = str(json_or_path)
    if text.lstrip().startswith("{"):
        return json.loads(text)
    with open(text) as json_file:
        return json.load(json_file)


def conn_edges(conn_json) -> list:
    """
    Directed edges of a conn json in the order jsonParser adds them to the
    communication graph: connectionsMap entries in byte order of their names,
    each listed entity in order; router -> mainServer first adds router <->
    apiServer; every connection adds Router -> Entity then Entity -> Router
    unless present.
    """
    conn_json = _load(conn_json)
    connections = conn_json.get("connectionsMap") if isinstance(conn_json, dict) else None
    if not isinstance(connections, dict):
        return []
    edges, seen = [], set()

    def add(a, b):
        if (a, b) not in seen:
            seen.add((a, b))
            edges.append((a, b))

    for router in sorted(connections):
        entities = connections[router]
        for entity in entities if isinstance(entities, list) else []:
            if entity == MAIN_SERVER_NAME:
                add(router, API_SERVER_NAME)
                add(API_SERVER_NAME, router)
            add(router, entity)
            add(entity, router)
    return edges


def validate(dc_json, conn_json):
    """
    (errors, warnings, infos) of the routing configuration of a DC json and a
    conn json - the messages the main server reports at deploy.
    """
    try:
        dc_json = _load(dc_json)
        conn_json = _load(conn_json)
    except (OSError, ValueError) as error:
        return [f"cannot read json: {error}"], [], []
    result = compute(conn_edges(conn_json), dc=dc_json, conn=conn_json)
    return result.errors, result.warnings, result.infos


def compute(edges, dc=None, conn=None, routers=None) -> RoutingResult:
    """
    Parses the routing configuration and computes every table. edges: the
    directed edges of the communication graph in insertion order; dc / conn:
    decoded DC / conn json (only "routers", "nerlnetSettings" and "routing" are
    read); routers: router names (default: the names of the DC router entries).
    """
    graph = _Graph(edges)
    dc = dc if isinstance(dc, dict) else {}
    conn = conn if isinstance(conn, dict) else {}
    index = set(graph.vertices)
    dc_routers = dc.get("routers")
    dc_routers = dc_routers if isinstance(dc_routers, list) else []
    if routers is not None:
        router_list = sorted(r for r in routers if r in graph.out)
    else:
        router_list = sorted({entry["name"] for entry in dc_routers
                              if isinstance(entry, dict) and isinstance(entry.get("name"), str)
                              and entry["name"] in index})
    router_set = set(router_list)
    ctx = {"graph": graph, "index": index, "routers": router_list, "router_set": router_set}

    options, policies, warnings0, errors = _parse_dc_routers(dc_routers, ctx)
    settings, settings_errors = _parse_settings(dc.get("nerlnetSettings", {}))
    errors += settings_errors
    routing = {}
    if "routing" in conn:
        if isinstance(conn["routing"], dict):
            routing = conn["routing"]
        else:
            errors.append("routing must be an object")
    costs, costs_present, cost_errors = _parse_link_costs(routing, ctx)
    static, static_errors = _parse_static_routes(routing, ctx)
    weights, weight_errors = _parse_next_hop_weights(routing, ctx)
    errors += cost_errors + static_errors + weight_errors

    result = RoutingResult()
    if errors:
        result.errors = _finish(errors)
        return result
    result.graph = graph
    result.routers = router_list
    result.policies = policies
    result.router_options = options
    result.settings = settings
    result.link_costs = costs
    result.costs_present = costs_present
    result.static = static
    result.next_hop_weights = weights
    _build(result, router_set, warnings0)
    return result


# ==================================================================
# Tables
# ==================================================================

def _build(result: RoutingResult, router_set: set, warnings0: list):
    graph, costs = result.graph, result.link_costs
    vertices = graph.vertices

    def cost(a, b):
        return costs.get((a, b), costs["default"])

    dist_r = {d: _dijkstra_to(graph, d, cost, router_set, True) for d in vertices}
    dist_u = {d: _dijkstra_to(graph, d, cost, router_set, False) for d in vertices}
    sorted_out = {v: sorted(set(graph.out[v]) - {v}) for v in vertices}
    candidates = {}
    for s in vertices:
        cands = {}
        for d in vertices:
            if d != s:
                c = _candidate_set(s, d, sorted_out, cost, router_set, dist_r, dist_u)
                if c:
                    cands[d] = c
        candidates[s] = cands
    result.candidates = candidates
    result.next_hops = {s: _origin_table(s, result, candidates) for s in vertices}

    branches = {d: _branches_to(d, result) for d in vertices}
    errors = _forwarding_errors(vertices, branches, result)
    if errors:
        result.errors = _finish(errors)
        return
    hops, longest, memos = _longest_path(vertices, branches)
    ttl = result.settings["ttl"]
    if ttl < hops:
        result.errors = [f"nerlnetSettings.routing.ttl {ttl} must be at least the longest forwarding path "
                         f"({hops} hops: {ARROW.join(longest)})"]
        return
    result.longest_path = (hops, longest)
    _finish_ok(result, router_set, branches, memos, dist_r, dist_u, warnings0)


def _finish_ok(result: RoutingResult, router_set, branches, memos, dist_r, dist_u, warnings0):
    vertices = result.graph.vertices
    routers = result.routers
    result.alternates, result.coverage = _alternates(routers, vertices, branches, result, router_set)
    result.longest_detour = _longest_detour(vertices, branches, memos, result)
    ttl = result.settings["ttl"]
    detour_warn = [f"nerlnetSettings.routing.ttl {ttl} should be at least {hops}, the longest path with one "
                   f"failover detour ({ARROW.join(path)}, detour at {at} via {via}); frames on that detour "
                   f"would expire"
                   for hops, path, at, via in [result.longest_detour or (0, [], None, None)] if ttl < hops]

    transit = []
    for o in vertices:
        for d in vertices:
            if o == d:
                continue
            path = result.path(o, d)
            if not path or len(path) < 2:
                continue
            first_hop = path[1]
            intermediates = [v for v in path[1:-1] if v not in router_set]
            if intermediates and (o in router_set or first_hop not in router_set):
                transit.append(f"route {o}{ARROW}{d} passes through {intermediates[0]}; "
                               f"only routers forward legacy messages")
    failover_warn = [f"router {r}: failover has no effect with transport wire legacy (frames only)"
                     for r in routers
                     if result.settings["wire"] == "legacy" and result.router_options[r]["failover"]]
    ecmp_info = [f"router {r}: ECMP has no effect (no destination has two equal-cost next hops)"
                 for r in routers
                 if result.policies[r] == POLICY_ECMP
                 and not any(len(c) > 1 and not _is_static(result, r, d) for d, c in result.candidates[r].items())]
    static_info = []
    for r, routes in result.static.items():
        for d, n in routes.items():
            path_cost = result.path_cost(result.path(r, d))
            shortest = _base_dist(result, dist_r, dist_u, r, d)
            if path_cost > shortest:
                static_info.append(f"static route {r}{ARROW}{d} via {n}: path cost {path_cost} "
                                   f"is above the shortest cost {shortest}")
    coverage_info = [f"router {r}: failover covers {c['pct']}% of destinations ({c['covered']} of {c['total']})"
                     for r in routers if result.router_options[r]["failover"]
                     for c in [result.coverage[r]]]
    weights_info = [f"router {r}: nextHopWeights are not applied yet (equal weights are used)"
                    for r in result.next_hop_weights]
    result.ok = True
    result.warnings = _finish(warnings0 + transit + failover_warn + detour_warn)
    result.infos = _finish(ecmp_info + static_info + coverage_info + weights_info)


def _candidate_set(s, d, sorted_out, cost, router_set, dist_r, dist_u):
    """Equal-cost next hops of s towards d (sorted): routers-only transit, else unrestricted."""
    dr = dist_r[d]
    if s in dr:
        ds = dr[s]
        return [n for n in sorted_out[s] if (n == d or n in router_set) and n in dr and cost(s, n) + dr[n] == ds]
    du = dist_u[d]
    if s in du:
        ds = du[s]
        return [n for n in sorted_out[s] if n in du and cost(s, n) + du[n] == ds]
    return []


def _origin_table(s, result: RoutingResult, candidates) -> dict:
    policy = result.policies.get(s, POLICY_SHORTEST_PATH)
    pinned = result.static.get(s, {})
    cands = candidates[s]
    dests = sorted(cands)
    free = [d for d in dests if d not in pinned]
    if policy == POLICY_ECMP:
        assigned = _ecmp_assign(free, cands)
    elif result.costs_present:
        assigned = {d: cands[d][0] for d in free}
    else:
        bfs = _bfs_next_hops(result.graph, s)
        assigned = {d: bfs[d] for d in free if d in bfs}
    assigned.update({d: pinned[d] for d in dests if d in pinned})
    return assigned


def _ecmp_assign(dests, cands) -> dict:
    """Smooth weighted round robin per distinct candidate set (weights 1), destinations in byte order."""
    assigned, states = {}, {}
    for d in dests:
        cand_set = cands[d]
        if len(cand_set) == 1:
            assigned[d] = cand_set[0]
            continue
        key = tuple(cand_set)
        current = {n: c + 1 for n, c in states.get(key, {n: 0 for n in cand_set}).items()}
        pick = cand_set[0]
        for n in cand_set[1:]:
            if current[n] > current[pick]:
                pick = n
        current[pick] -= len(cand_set)
        states[key] = current
        assigned[d] = pick
    return assigned


def _bfs_next_hops(graph: _Graph, s) -> dict:
    """Next hops exactly as digraph:get_short_path/3 finds them (edges in insertion order)."""
    queue = deque((s, n) for n in graph.out[s])
    seen = {s}
    next_hops = {}
    while queue:
        src, dst = queue.popleft()
        if dst in seen:
            continue
        seen.add(dst)
        next_hops[dst] = dst if src == s else next_hops[src]
        queue.extend((dst, n) for n in graph.out[dst])
    return next_hops


def _dijkstra_to(graph: _Graph, d, cost, router_set, restricted) -> dict:
    """Distance of every vertex to d (reverse Dijkstra); restricted: only d and routers are transited."""
    dist = {d: 0}
    done = set()
    heap = [(0, d)]
    while heap:
        dv, v = heapq.heappop(heap)
        if v in done:
            continue
        done.add(v)
        if restricted and v != d and v not in router_set:
            continue
        for u in graph.inn[v]:
            nd = dv + cost(u, v)
            if u not in dist or dist[u] > nd:
                dist[u] = nd
                heapq.heappush(heap, (nd, u))
    return dist


# ==================================================================
# Forwarding simulation
# ==================================================================

def _branches_to(d, result: RoutingResult) -> dict:
    """Forwarding branches towards d: the static route, every ECMP candidate of a policy 1 router, else the next hop."""
    branches = {}
    for x in result.graph.vertices:
        if x == d:
            continue
        static = result.static.get(x, {})
        if d in static:
            branches[x] = [static[d]]
        elif result.policies.get(x, POLICY_SHORTEST_PATH) == POLICY_ECMP:
            branches[x] = list(result.candidates[x].get(d, []))
        else:
            hop = result.next_hop(x, d)
            branches[x] = [hop] if hop is not None else []
    return branches


def _forwarding_errors(vertices, branches, result) -> list:
    no_route = [f"no route from {x} to {d}" for d in vertices for x in vertices if x != d and not branches[d][x]]
    loops = []
    for d in vertices:
        loops += _loop_error(d, branches[d], vertices, result)
    return no_route + loops


def _loop_error(d, br, vertices, result) -> list:
    cycle = _find_cycle(vertices, d, br)
    if cycle is None:
        return []
    static_at = [x for x in cycle if d in result.static.get(x, {})]
    if not static_at:
        start = min(cycle)
        path = _rotate(cycle, start)
        return [f"route {start}{ARROW}{d} creates a loop: {ARROW.join(path)}"]
    start = min(static_at)
    path = _rotate(cycle, start)
    return [f"static route {start}{ARROW}{d} via {path[1]} creates a loop: {ARROW.join(path)}"]


class _Cycle(Exception):
    def __init__(self, cycle):
        super().__init__("cycle")
        self.cycle = cycle


def _find_cycle(vertices, d, br):
    """First cycle of the forwarding graph towards d (depth first from every vertex in byte order)."""
    color = {}

    def dfs(v, stack):
        if v == d:
            return
        state = color.get(v, "white")
        if state == "black":
            return
        if state == "grey":
            raise _Cycle(stack[stack.index(v):])
        color[v] = "grey"
        stack.append(v)
        for n in br.get(v, []):
            dfs(n, stack)
        stack.pop()
        color[v] = "black"

    try:
        for v in vertices:
            dfs(v, [])
    except _Cycle as found:
        return found.cycle
    return None


def _rotate(cycle, start):
    i = cycle.index(start)
    return cycle[i:] + cycle[:i] + [start]


def _longest_path(vertices, branches):
    """Longest forwarding path in hops; ties: first origin, then destination (byte order), then first branch.
    Also returns the memo of every destination {d: {v: (hops, next)}}."""
    memos = {}
    for d in vertices:
        br, memo = branches[d], {}

        def longest_from(v, d=d, br=br, memo=memo):
            if v == d:
                memo[d] = (0, None)
                return 0
            if v in memo:
                return memo[v][0]
            best = (-1, None)
            for n in br[v]:
                h = longest_from(n)
                if h + 1 > best[0]:
                    best = (h + 1, n)
            memo[v] = best
            return best[0]

        for v in vertices:
            longest_from(v)
        memos[d] = memo
    best_hops, best_path = 0, []
    for o in vertices:
        for d in vertices:
            if o == d:
                continue
            memo = memos[d]
            if memo[o][0] > best_hops:
                walk, v = [o], o
                while v != d:
                    v = memo[v][1]
                    walk.append(v)
                best_hops, best_path = memo[o][0], walk
    return best_hops, best_path, memos


def _walk(memo, v, d):
    walk = [v]
    while v != d:
        v = memo[v][1]
        walk.append(v)
    return walk


def _longest_detour(vertices, branches, memos, result: RoutingResult):
    """Longest path with one failover detour, (hops, path, router, alternate) or None.

    A frame towards d reaches router r (failover on, frame wire) on the longest forwarding
    path ending at r, r hands it to its alternate n (one hop, same TTL, REROUTED: never
    detoured again) and n forwards it on its longest forwarding path to d. Routers and
    destinations in byte order, ties keep the first; the path to r is the longest-predecessor
    walk (ties: smallest name), the path from n the longest forwarding path memo.
    """
    failover = [r for r in result.routers
                if result.settings["wire"] != "legacy" and result.router_options[r]["failover"]]
    if not failover:
        return None
    pres = {d: _longest_to(vertices, d, branches[d]) for d in vertices}
    best_hops, best = 0, None
    for r in failover:
        alts = result.alternates.get(r, {})
        for d in sorted(alts):
            n = alts[d][0]
            pre, memo = pres[d], memos[d]
            hops = pre[r][0] + 1 + memo[n][0]
            if hops > best_hops:
                back, v = [r], r
                while pre[v][1] is not None:
                    v = pre[v][1]
                    back.append(v)
                best_hops, best = hops, (hops, back[::-1] + _walk(memo, n, d), r, n)
    return best


def _longest_to(vertices, d, br) -> dict:
    """Longest forwarding path towards d ending at every vertex: {v: (hops, predecessor or None)}."""
    preds = {}
    for x in vertices:
        if x != d:
            for n in br[x]:
                preds.setdefault(n, []).append(x)
    memo = {}

    def longest_to(v):
        if v not in memo:
            best = (0, None)
            for x in sorted(preds.get(v, [])):
                h = longest_to(x) + 1
                if h > best[0]:
                    best = (h, x)
            memo[v] = best
        return memo[v][0]

    for v in vertices:
        longest_to(v)
    return memo


def _reach_sets(vertices, d, br) -> dict:
    """Vertices on any forwarding path from every vertex to d (both included)."""
    sets = {}

    def reach(v):
        if v == d:
            sets[d] = frozenset([d])
            return sets[d]
        if v in sets:
            return sets[v]
        result = {v}
        for n in br[v]:
            result |= reach(n)
        sets[v] = frozenset(result)
        return sets[v]

    for v in vertices:
        reach(v)
    return sets


def _alternates(routers, vertices, branches, result: RoutingResult, router_set):
    """Loop-free alternates (RFC 5286 on the forwarding graph) and coverage of every router."""
    reach = {d: _reach_sets(vertices, d, branches[d]) for d in vertices}
    alternates, coverage = {}, {}
    for s in routers:
        dests = [d for d in sorted(result.next_hops.get(s, {})) if not _is_static(result, s, d)]
        alts = {}
        for d in dests:
            primary = result.next_hop(s, d)
            r = reach[d]
            qualified = []
            for n in sorted(set(result.graph.out[s])):
                if n == s or n == primary or not (n == d or n in router_set) or s in r[n]:
                    continue
                protection = "node" if d != primary and primary not in r[n] else "link"
                cost = 0 if n == d else result.path_cost(result.path(n, d))
                qualified.append((cost, n, protection))
            if qualified:
                _, via, protection = min(qualified)
                alts[d] = (via, protection)
        total, covered = len(dests), len(alts)
        alternates[s] = alts
        coverage[s] = {"covered": covered, "total": total, "pct": 100 if total == 0 else covered * 100 // total}
    return alternates, coverage


def _is_static(result: RoutingResult, router, dest) -> bool:
    return dest in result.static.get(router, {})


def _path(next_hops, n_vertices, origin, dest):
    if origin == dest:
        return None
    path, at, left = [origin], origin, n_vertices
    while at != dest:
        if left == 0:
            return None
        nxt = next_hops.get(at, {}).get(dest)
        if nxt is None or nxt in path:
            return None
        path.append(nxt)
        at, left = nxt, left - 1
    return path


def _path_cost(link_costs, path) -> int:
    if not path:
        return 0
    default = link_costs["default"]
    return sum(link_costs.get(edge, default) for edge in zip(path[:-1], path[1:]))


def _base_dist(result: RoutingResult, dist_r, dist_u, r, d) -> int:
    """Shortest cost r -> d by the metric of r (static routes ignored)."""
    if (result.costs_present or result.policies.get(r, 0) == POLICY_ECMP) and r in dist_r[d]:
        return dist_r[d][r]
    return dist_u[d][r]


# ==================================================================
# Parsing: DC router entries
# ==================================================================

def _parse_dc_routers(entries, ctx):
    index, routers = ctx["index"], ctx["routers"]
    options = {r: {"failover": False, "qos": _default_qos()} for r in routers}
    policies = {r: POLICY_SHORTEST_PATH for r in routers}
    warnings, errors = [], []
    named = []
    for entry in entries:
        if isinstance(entry, dict) and isinstance(entry.get("name"), str):
            named.append((entry["name"], entry))
        else:
            named.append(None)
    if None in named:
        errors.append('routers: every entry needs a "name"')
    seen = set()
    for name, entry in sorted((x for x in named if x is not None), key=lambda x: x[0]): # stable: first entry wins
        if name in seen:
            errors.append(f"router {name}: duplicate entry")
            continue
        seen.add(name)
        if name not in index:
            warnings.append(f"router {name} is not in the communication graph")
            continue
        if name not in options:
            continue
        policy, policy_warnings, policy_errors = _router_policy(name, entry)
        failover, failover_errors = _router_failover(name, entry)
        qos, qos_errors = _router_qos(name, entry)
        options[name] = {"failover": failover, "qos": qos}
        policies[name] = policy
        warnings += policy_warnings
        errors += policy_errors + failover_errors + qos_errors
    return options, policies, warnings, errors


def _router_policy(name, entry):
    if "policy" not in entry:
        return POLICY_SHORTEST_PATH, [], []
    policy = _to_integer(entry["policy"])
    if policy is None:
        return POLICY_SHORTEST_PATH, [], [f"router {name}: policy must be an integer"]
    if policy in KNOWN_POLICIES:
        return policy, [], []
    return POLICY_SHORTEST_PATH, [f"router {name}: unknown policy {policy}, using 0 (shortest path)"], []


def _router_failover(name, entry):
    if "failover" not in entry:
        return False, []
    value = _to_bool(entry["failover"])
    if value is None:
        return False, [f"router {name}: failover must be a boolean"]
    return value, []


def _default_qos() -> dict:
    return {"classWeights": dict(DEFAULT_CLASS_WEIGHTS),
            "dropPolicy": {"data": "tail", "bulk": "tail"},
            "maxQueueDelayMs": {"data": 0, "bulk": 0}}


def _router_qos(name, entry):
    defaults = _default_qos()
    if "qos" not in entry:
        return defaults, []
    qos = entry["qos"]
    if not isinstance(qos, dict):
        return defaults, [f"router {name}: qos must be an object"]

    def class_weight(value):
        number = _to_integer(value)
        return number if number is not None and 1 <= number <= MAX_CLASS_WEIGHT else None

    def drop_policy(value):
        normalized = _normalize(value)
        return normalized if normalized in ("tail", "head") else None

    def queue_delay(value):
        number = _to_integer(value)
        return number if number is not None and number >= 0 else None

    errors = []
    parsed = {}
    for key, allowed, convert, expect in (
            ("classWeights", TRAFFIC_CLASSES, class_weight, "an integer between 1 and 64"),
            ("dropPolicy", DROPPABLE_CLASSES, drop_policy, '"tail" or "head"'),
            ("maxQueueDelayMs", DROPPABLE_CLASSES, queue_delay, "a non-negative integer")):
        values, key_errors = _class_map(name, qos, key, allowed, defaults[key], convert, expect)
        parsed[key] = values
        errors += key_errors
    return parsed, errors


def _class_map(name, qos, key, allowed, defaults, convert, expect):
    if key not in qos:
        return defaults, []
    values = qos[key]
    if not isinstance(values, dict):
        return defaults, [f"router {name}: qos.{key} must be an object"]
    result, errors = dict(defaults), []
    for traffic_class in sorted(values):
        if traffic_class not in TRAFFIC_CLASSES:
            errors.append(f"router {name}: unknown traffic class {traffic_class} in qos.{key}")
        elif traffic_class not in allowed:
            errors.append(f"router {name}: qos.{key}.{traffic_class} is not allowed "
                          f"(control and fl messages are never dropped)")
        else:
            converted = convert(values[traffic_class])
            if converted is None:
                errors.append(f"router {name}: qos.{key}.{traffic_class} must be {expect}")
            else:
                result[traffic_class] = converted
    return result, errors


# ==================================================================
# Parsing: nerlnetSettings.routing
# ==================================================================

def _parse_settings(nerlnet_settings):
    # the frame wire is the default (1.7.2); only "legacy" selects the legacy wire
    if not isinstance(nerlnet_settings, dict):
        return {"ttl": DEFAULT_TTL, "routeStats": False, "failover": dict(DEFAULT_FAILOVER), "wire": "frame"}, []
    wire = "frame"
    transport = nerlnet_settings.get("transport")
    if isinstance(transport, dict) and "wire" in transport and _normalize(transport["wire"]) == "legacy":
        wire = "legacy"
    settings = {"ttl": DEFAULT_TTL, "routeStats": False, "failover": dict(DEFAULT_FAILOVER), "wire": wire}
    if "routing" not in nerlnet_settings:
        return settings, []
    routing = nerlnet_settings["routing"]
    if not isinstance(routing, dict):
        return settings, ["nerlnetSettings.routing must be an object"]
    errors = []

    def ttl(value):
        number = _to_integer(value)
        return number if number is not None and MIN_TTL <= number <= MAX_TTL else None

    settings["ttl"] = _setting(routing, "ttl", DEFAULT_TTL, ttl,
                               "nerlnetSettings.routing.ttl must be an integer between 2 and 255", errors)
    settings["routeStats"] = _setting(routing, "routeStats", False, _to_bool,
                                      "nerlnetSettings.routing.routeStats must be a boolean", errors)
    if "failover" in routing:
        failover = routing["failover"]
        if isinstance(failover, dict):
            settings["failover"] = _parse_failover(failover, errors)
        else:
            errors.append("nerlnetSettings.routing.failover must be an object")
    return settings, errors


def _parse_failover(failover, errors) -> dict:
    def positive(value):
        number = _to_integer(value)
        return number if number is not None and number > 0 else None

    def non_negative(value):
        number = _to_integer(value)
        return number if number is not None and number >= 0 else None

    def revert(value):
        normalized = _normalize(value)
        return normalized if normalized in ("never", "auto") else None

    prefix = "nerlnetSettings.routing.failover."
    return {
        "failThreshold": _setting(failover, "failThreshold", 3, positive,
                                  prefix + "failThreshold must be a positive integer", errors),
        "holdDownMs": _setting(failover, "holdDownMs", 5000, non_negative,
                               prefix + "holdDownMs must be a non-negative integer", errors),
        "revert": _setting(failover, "revert", "never", revert,
                           prefix + 'revert must be "never" or "auto"', errors),
        "revertQuietMs": _setting(failover, "revertQuietMs", 1000, non_negative,
                                  prefix + "revertQuietMs must be a non-negative integer", errors),
    }


def _setting(values, key, default, convert, error, errors):
    if key not in values:
        return default
    converted = convert(values[key])
    if converted is None:
        errors.append(error)
        return default
    return converted


# ==================================================================
# Parsing: conn routing
# ==================================================================

def _section(routing, key):
    """(section, errors)"""
    if key not in routing:
        return {}, []
    if isinstance(routing[key], dict):
        return routing[key], []
    return None, [f"routing.{key} must be an object"]


def _parse_link_costs(routing, ctx):
    """linkCosts: "default", "A->B", "A<->B" (same key rules as linksProperties)"""
    section, errors = _section(routing, "linkCosts")
    costs = {"default": DEFAULT_LINK_COST}
    if section is None:
        return costs, False, errors
    for key in sorted(section):
        value = section[key]
        if key == "default":
            cost = _link_cost(value)
            if cost is None:
                errors.append(_cost_error(key))
            else:
                costs["default"] = cost
            continue
        try:
            directions = _link_key(key, ctx)
            cost = _link_cost(value)
            if cost is None:
                raise _RoutingError(_cost_error(key))
            for a, b in directions:
                if (a, b) in costs:
                    raise _RoutingError(f'linkCosts "{key}": duplicate link {a}->{b}')
            for direction in directions:
                costs[direction] = cost
        except _RoutingError as error:
            errors.append(error.message)
    return costs, bool(section), errors


def _cost_error(key) -> str:
    return f'linkCosts "{key}": cost must be an integer between 1 and 65535'


def _link_cost(value):
    number = _to_integer(value)
    return number if number is not None and 1 <= number <= MAX_LINK_COST else None


def _bad_key(key) -> str:
    return f'linkCosts "{key}": bad link key (use "A->B", "A<->B" or "default")'


def _link_key(key, ctx) -> list:
    graph, index = ctx["graph"], ctx["index"]
    if "<->" in key:
        from_text, to_text = key.split("<->", 1)
        both = True
    elif "->" in key:
        from_text, to_text = key.split("->", 1)
        both = False
    else:
        raise _RoutingError(_bad_key(key))

    def endpoint(text):
        name = text.strip(_ERL_WHITESPACE)
        if not name:
            raise _RoutingError(_bad_key(key))
        if name not in index:
            raise _RoutingError(f'linkCosts "{key}": unknown entity {name}')
        return name

    a = endpoint(from_text)
    b = endpoint(to_text)
    if a == b:
        raise _RoutingError(f'linkCosts "{key}": a link needs two different entities')
    if not graph.adjacent(a, b):
        raise _RoutingError(f'linkCosts "{key}": there is no link {a}->{b}')
    if both:
        if not graph.adjacent(b, a):
            raise _RoutingError(f'linkCosts "{key}": there is no link {b}->{a}')
        return [(a, b), (b, a)]
    return [(a, b)]


def _parse_static_routes(routing, ctx):
    """staticRoutes: {router: {destination: nextHop}}"""
    section, errors = _section(routing, "staticRoutes")
    if section is None:
        return {}, errors
    index, router_set, graph = ctx["index"], ctx["router_set"], ctx["graph"]
    static = {}
    for router in sorted(section):
        routes = section[router]
        if router not in index:
            errors.append(f"staticRoutes: unknown entity {router}")
        elif router not in router_set:
            errors.append(f"staticRoutes: {router} is not a router")
        elif not isinstance(routes, dict):
            errors.append(f"staticRoutes.{router} must be an object")
        else:
            parsed = {}
            for dest in sorted(routes):
                hop = routes[dest]
                prefix = f"static route {router}{ARROW}{dest}"
                if dest not in index:
                    errors.append(f"{prefix}: unknown destination {dest}")
                elif dest == router:
                    errors.append(f"{prefix}: a router cannot route to itself")
                elif not isinstance(hop, str):
                    errors.append(f"{prefix}: next hop must be an entity name (per-class routes are not supported)")
                elif hop not in index:
                    errors.append(f"{prefix} via {hop}: unknown entity {hop}")
                elif hop == router or not graph.adjacent(router, hop):
                    errors.append(f"{prefix} via {hop}: {hop} is not a neighbour of {router}")
                elif hop != dest and hop not in router_set:
                    errors.append(f"{prefix} via {hop}: the next hop must be a router or the destination")
                else:
                    parsed[dest] = hop
            if parsed:
                static[router] = parsed
    return static, errors


def _parse_next_hop_weights(routing, ctx):
    """nextHopWeights: {router: {neighbour: weight}} - parsed and validated only"""
    section, errors = _section(routing, "nextHopWeights")
    if section is None:
        return {}, errors
    index, router_set, graph = ctx["index"], ctx["router_set"], ctx["graph"]
    weights = {}
    for router in sorted(section):
        values = section[router]
        if router not in index:
            errors.append(f"nextHopWeights: unknown entity {router}")
        elif router not in router_set:
            errors.append(f"nextHopWeights: {router} is not a router")
        elif not isinstance(values, dict):
            errors.append(f"nextHopWeights.{router} must be an object")
        else:
            parsed = {}
            for neighbour in sorted(values):
                if neighbour not in index:
                    errors.append(f"nextHopWeights.{router}: unknown entity {neighbour}")
                elif neighbour == router or not graph.adjacent(router, neighbour):
                    errors.append(f"nextHopWeights.{router}: {neighbour} is not a neighbour of {router}")
                else:
                    weight = _to_integer(values[neighbour])
                    if weight is not None and 1 <= weight <= MAX_NEXT_HOP_WEIGHT:
                        parsed[neighbour] = weight
                    else:
                        errors.append(f"nextHopWeights.{router}.{neighbour} must be an integer between 1 and 100")
            if parsed:
                weights[router] = parsed
    return weights, errors


# ==================================================================
# Helpers
# ==================================================================

def _to_integer(value):
    """Integer, integral float or numeric string (as nerlSettings accepts); None otherwise."""
    if isinstance(value, bool):
        return None
    if isinstance(value, int):
        return value
    if isinstance(value, float):
        return int(value) if value.is_integer() else None # False for NaN / Infinity
    if isinstance(value, str):
        text = value.strip(_ERL_WHITESPACE)
        return int(text) if _ERL_INTEGER_RE.fullmatch(text) else None
    return None


def _normalize(value):
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, str):
        return value.strip(_ERL_WHITESPACE).lower()
    return None


def _to_bool(value):
    normalized = _normalize(value)
    if normalized == "true":
        return True
    if normalized == "false":
        return False
    return None


def _finish(messages) -> list:
    """Sorted (UTF-8 byte order = code point order) without duplicates."""
    return sorted(set(messages))


def main(argv) -> int:
    if len(argv) != 3:
        print(__doc__)
        return 2
    try:
        dc_json, conn_json = _load(argv[1]), _load(argv[2])
    except (OSError, ValueError) as error:
        print(f"cannot read json: {error}")
        return 2
    result = compute(conn_edges(conn_json), dc=dc_json, conn=conn_json)
    for label, messages in (("error", result.errors), ("warning", result.warnings), ("info", result.infos)):
        for message in messages:
            print(f"{label}: {message}")
    if result.ok:
        print(result.describe(), end="")
    return 0 if result.ok else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv))
