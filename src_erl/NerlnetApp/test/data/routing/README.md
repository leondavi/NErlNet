# Router policies: golden vectors

Each `*.json` file in this directory describes one routing case: the inputs
(the communication graph, DC router entries, the conn `routing` section and
`nerlnetSettings`) and the exact expected result (next-hop tables, ECMP
candidates, loop-free alternates, coverage, longest forwarding path, longest
path with one failover detour, and the warnings, infos or errors with their
exact text).

The Erlang engine (`src_erl/NerlnetApp/src/nerlRouting.erl`) is checked
against every file by `nerlRouting_tests` (`golden_vectors_test_`). The Python
(`src_py/apiServer/router_policies.py`) and Rust (`nerl_model` `routing.rs`)
implementations must run the same files and produce the same `expected`
object. Message texts are part of the contract.

## Cases

| File | What it covers |
|------|----------------|
| `ring4_policy0.json` | Ring r1-r2-r3-r4-r1 (the e2e topology `tests/inputJsonsFiles/conn_test_synt_1d_2c_1s_4r_4w.json`), policy 0: breadth first search next hops |
| `ring4_ecmp.json` | Same ring, policy 1 on every router, `routeStats` on: round robin over equal-cost next hops |
| `diamond_ecmp.json` | r1 -> {r2, r3} -> s1..s4: r1 balances s1..s4 over r2/r3, sources are never transited |
| `multihomed_transit.json` | `conn_4Router4Clients4S_mnist.json`, policy 0: routes through a multi-homed client (transit warnings) |
| `ecmp_fallback_transit.json` | `conn_synt_dc_8d_8w_2c_4s_4r.json`, policy 1: halves joined only through mainServer/apiServer, fallback to unrestricted distances |
| `costs_asymmetric.json` | `linkCosts` default 1 and `r1->r2` 10 (one direction), policy 0: Dijkstra, ties to the smallest neighbour name |
| `costs_ecmp.json` | `linkCosts` `r3<->r4` 3, policy 1: equal-cost sets follow the costs |
| `static_override.json` | Static routes (one longer than the shortest path: info) |
| `static_loop.json` | Static route creating a loop (error) |
| `unreachable.json` | One-way link: no route errors |
| `static_invalid.json` | Every static route validation error |
| `ttl_too_small.json` | `routing.ttl` below the longest forwarding path (error) |
| `lfa_protection.json` | Failover on every router, wire set to legacy: node/link protecting alternates, coverage infos, no-effect warnings |
| `ecmp_no_effect.json` | Policy 1 on a router without equal-cost choices (info) |
| `unknown_policy.json` | Unknown policy code (warning, runs as 0) |
| `mixed_policy_loop.json` | Policy 1 router next to a policy 0 router whose hop-count shortest path crosses a client: loop error |
| `config_errors.json` | Invalid DC router entries, `nerlnetSettings.routing` and conn `routing` values |
| `qos_and_settings.json` | Valid router options and settings given as strings, `nextHopWeights` info |
| `detour_ttl_ring.json` | Ring, failover on every router, `routing.ttl` 4: enough for every forwarding path (4 hops) but not for the longest detour (5 hops): warning |
| `detour_long_alternate.json` | Loop-free alternate much longer than the primary path (`linkCosts`), failover on one router: detour warning |
| `detour_static_excluded.json` | Same graph with static routes at the failover router: statically routed destinations are never detoured, no warning |
| `detour_line.json` | Line with failover on every router: no loop-free alternate, `longestDetour` null |

## File format

```json
{
  "name": "ring4_ecmp",
  "description": "...",
  "input": {
    "edges":   [["r1", "apiServer"], ["apiServer", "r1"], ...],
    "routers": ["r1", "r2", "r3", "r4"],
    "dc":      {"routers": [{"name": "r1", "port": "8086", "policy": "1"}, ...],
                "nerlnetSettings": {"routing": {"routeStats": "true"}}},
    "conn":    {"connectionsMap": {...}, "routing": {...}}
  },
  "expected": { ... }
}
```

### input

- `edges`: the directed edges of the communication graph **in insertion
  order**. This order is authoritative: policy 0 without link costs explores
  out-neighbours in this order. Vertices are the endpoints of the edges.
- `routers`: the router names (vertices that forward). Absent: the names of
  the `dc.routers` entries that are vertices.
- `dc`: the parts of the DC json the engine reads, `routers` and
  `nerlnetSettings` (the engine reads `nerlnetSettings.routing` and
  `nerlnetSettings.transport.wire`).
- `conn`: the parts of the conn json the engine reads, `routing`, and
  `connectionsMap` when the case derives from a connection map.

When `conn.connectionsMap` is present, `edges` equals the build of jsonParser
(`nerlRouting:conn_edges/1`, checked by the test): connectionsMap entries in
byte order of their names (Erlang `maps:to_list/1` order, valid up to 32
entries), each listed entity in order; a `mainServer` entry first connects the
router with `apiServer`; every connection adds `Router -> Entity` then
`Entity -> Router`, skipping an edge that already exists.

### expected

On success:

| Key | Content |
|-----|---------|
| `result` | `"ok"` |
| `warnings`, `infos` | message lists, sorted by UTF-8 bytes, no duplicates |
| `policies` | effective policy per router (0 or 1) |
| `settings` | `ttl`, `routeStats`, `wire` (`frame`, the default, or `legacy` when `transport.wire` is `"legacy"`), `failover` {`failThreshold`, `holdDownMs`, `revert`, `revertQuietMs`} |
| `routerOptions` | per router: `failover` and `qos` {`classWeights`, `dropPolicy`, `maxQueueDelayMs`} with defaults filled |
| `linkCosts` | `default` and every directed `"A->B"` cost from `routing.linkCosts` |
| `costsPresent` | `routing.linkCosts` has at least one key |
| `nextHops` | `{origin: {destination: nextHop}}` for **every** vertex as origin |
| `candidates` | `{router: {destination: [equal-cost next hops]}}` (sorted) |
| `static` | parsed static routes `{router: {destination: nextHop}}` |
| `nextHopWeights` | parsed weights (validated, not applied yet) |
| `alternates` | `{router: {destination: {"via": N, "protection": "node" or "link"}}}` |
| `coverage` | `{router: {"covered", "total", "pct"}}` |
| `longestPath` | `{"hops": H, "path": [...]}` |
| `longestDetour` | `{"hops": H, "path": [...], "at": R, "via": N}` (R detours to its alternate N), or `null` when no router can detour |

On failure: `{"result": "error", "errors": [...]}` (sorted, no duplicates).

## Algorithm (normative)

Values: an integer may be a JSON integer, an integral float (`1.0`) or a
numeric string (`" 16 "`, trimmed); a boolean may be `true`/`false` or the
strings `"true"`/`"false"` (case and surrounding spaces ignored);
enumerations are case-insensitive strings. Unknown keys are ignored. Objects
are processed in byte order of their keys; DC router entries in byte order of
their names (stable: the first entry of a name is used, later ones are a
duplicate error). Every invalid field reports its own error; a section that
is not an object reports one error and its content is not examined.

Phases: (1) parse all configuration; any error -> result error. (2) compute
the tables; (3) simulate forwarding: no-route and loop errors -> result
error; (4) TTL check -> result error; (5) alternates, longest detour,
warnings, infos.

1. **Policies.** Router `policy` 0 = shortest path, 1 = ECMP; missing -> 0;
   other integers -> warning, 0. Non-routers always 0.
2. **Costs.** `cost(A,B)` = the `linkCosts` entry of the directed link, else
   `default` (1). Keys `"A->B"`, `"A<->B"` (both directions), `"default"`;
   endpoints trimmed, must be vertices, different, and the link(s) must exist.
3. **Distances** to each destination D (reverse Dijkstra): `distR` transits
   routers only (a vertex other than D that is not a router is never relaxed
   through, but gets a distance as an origin); `distU` is unrestricted.
4. **Candidates** of S towards D: if `distR(S,D)` is finite,
   `sorted{N in out(S), N != S : (N == D or router(N)) and
   cost(S,N) + distR(N,D) == distR(S,D)}`; else the same with `distU` and no
   router condition; else none (no route). "sorted" is byte order of names.
5. **Next hops** of origin S (static routes of S first and verbatim):
   - policy 1: destinations in byte order; one candidate -> it; else smooth
     weighted round robin over the candidate set: one state per distinct set,
     all weights 1, each pick adds 1 to every member's counter, takes the
     largest counter (ties: smallest name) and subtracts the set size from it;
   - policy 0 with costs present: the first (smallest) candidate;
   - policy 0 without costs: breadth first search from S exactly like
     `digraph:get_short_path/3`: a FIFO queue of edges seeded with S's
     out-edges in insertion order; popping (V1, V2) with V2 unvisited marks V2,
     records its next hop (V2 if V1 == S, else V1's next hop) and enqueues
     V2's out-edges in insertion order.
6. **Forwarding branches** of X towards D: its static route; for a policy 1
   router all its candidates; otherwise its next hop.
   - Every X != D without a branch: `no route from X to D`.
   - Loops: depth first search from every vertex in byte order, branches in
     order, not descending into D; reaching a vertex on the current stack
     closes the first cycle (one error per destination). If a vertex of the
     cycle has a static route for D, the cycle is written from the smallest
     such vertex R: `static route R → D via N creates a loop: R → N → … → R`;
     otherwise from its smallest vertex V: `route V → D creates a loop: …`.
7. **Longest forwarding path**: maximum hops over every origin O != D and
   every branch; ties keep the first (O, D) in byte order and the first branch.
   Error when `ttl < hops`: a forwarder drops a frame that arrives with
   `ttl <= 1` and decrements it otherwise, so an H-hop path (H - 1 forwarders)
   delivers with `ttl >= H`.
8. **Paths** follow the assigned next hops. Transit warning for origin O and
   destination D when an intermediate vertex is not a router, naming the first
   one X, emitted when O is a router or the first intermediate is not a router
   (a non-router origin whose first hop is a router is covered by that
   router's own warning).
9. **Alternates** of router S towards D (S's static destinations excluded):
   neighbours N (byte order) with N != S, N != P (the next hop),
   N router or N == D, such that no forwarding branch path from N to D visits S.
   Node protecting when D != P and no such path visits P; else link
   protecting. Choose the smallest forwarding path cost from N to D (0 when
   N == D), then the smallest name. Coverage: `total` = routed non-static
   destinations, `covered` = those with an alternate,
   `pct = covered * 100 div total` (100 when total is 0).
10. **Longest detour** (failover routers: routers with `failover` on, none
    when `transport.wire` is `"legacy"`; `null` when there is none or no
    failover router has an alternate). A detoured frame keeps its TTL and
    carries the REROUTED flag (never detoured again). For destination D, let
    `pre(V)` be the longest forwarding path ending at V: 0 when no vertex
    X != D has V among its branches towards D, else
    `max(pre(X) + 1)` over those X, keeping the smallest X on ties
    (the predecessor). For every failover router R (byte order) and every
    destination D with an alternate N of R (byte order):
    `H = pre(R) + 1 + longest(N, D)` where `longest(N, D)` is the longest
    forwarding path of step 7 (0 when N == D). Keep the first strictly
    largest H. The path is the predecessor walk to R followed by the step 7
    walk from N to D. Warning when `ttl < H` (the TTL already passed step 7:
    only a link failure would send frames on the detour).
11. **Infos**: ECMP no effect (policy 1 router, no non-static destination with
    two or more candidates); static route whose path cost exceeds the
    shortest cost (`distR` when costs are present or the router runs policy 1
    and it is finite, else `distU`); failover coverage for routers with
    failover on; nextHopWeights present for a router.
12. **Warnings**: unknown policy; DC router entry not in the graph; transit;
    failover on with transport wire legacy; TTL below the longest detour.

## Messages

`→` is U+2192. `K` is a JSON key as written, names are entity names.

Errors:

```
routing must be an object
routing.linkCosts must be an object
routing.staticRoutes must be an object
routing.nextHopWeights must be an object
linkCosts "K": bad link key (use "A->B", "A<->B" or "default")
linkCosts "K": unknown entity X
linkCosts "K": a link needs two different entities
linkCosts "K": there is no link A->B
linkCosts "K": cost must be an integer between 1 and 65535
linkCosts "K": duplicate link A->B
staticRoutes: unknown entity X
staticRoutes: X is not a router
staticRoutes.R must be an object
static route R → D: unknown destination D
static route R → R: a router cannot route to itself
static route R → D: next hop must be an entity name (per-class routes are not supported)
static route R → D via N: unknown entity N
static route R → D via N: N is not a neighbour of R
static route R → D via N: the next hop must be a router or the destination
nextHopWeights: unknown entity X
nextHopWeights: X is not a router
nextHopWeights.R must be an object
nextHopWeights.R: unknown entity N
nextHopWeights.R: N is not a neighbour of R
nextHopWeights.R.N must be an integer between 1 and 100
nerlnetSettings.routing must be an object
nerlnetSettings.routing.ttl must be an integer between 2 and 255
nerlnetSettings.routing.routeStats must be a boolean
nerlnetSettings.routing.failover must be an object
nerlnetSettings.routing.failover.failThreshold must be a positive integer
nerlnetSettings.routing.failover.holdDownMs must be a non-negative integer
nerlnetSettings.routing.failover.revert must be "never" or "auto"
nerlnetSettings.routing.failover.revertQuietMs must be a non-negative integer
routers: every entry needs a "name"
router R: duplicate entry
router R: policy must be an integer
router R: failover must be a boolean
router R: qos must be an object
router R: qos.F must be an object                    (F: classWeights, dropPolicy, maxQueueDelayMs)
router R: unknown traffic class C in qos.F
router R: qos.F.C is not allowed (control and fl messages are never dropped)
router R: qos.classWeights.C must be an integer between 1 and 64
router R: qos.dropPolicy.C must be "tail" or "head"
router R: qos.maxQueueDelayMs.C must be a non-negative integer
no route from X to D
route V → D creates a loop: V → … → V
static route R → D via N creates a loop: R → N → … → R
nerlnetSettings.routing.ttl T must be at least the longest forwarding path (H hops: O → … → D)
```

Warnings:

```
router R: unknown policy P, using 0 (shortest path)
router R is not in the communication graph
route O → D passes through X; only routers forward legacy messages
router R: failover has no effect with transport wire legacy (frames only)
nerlnetSettings.routing.ttl T should be at least H, the longest path with one failover detour (O → … → D, detour at R via N); frames on that detour would expire
```

Infos:

```
router R: ECMP has no effect (no destination has two equal-cost next hops)
static route R → D via N: path cost C is above the shortest cost S
router R: failover covers P% of destinations (C of T)
router R: nextHopWeights are not applied yet (equal weights are used)
```

## Adding or updating a case

Write the `input` object (with `edges`, or with `conn.connectionsMap` and the
edges of `nerlRouting:conn_edges/1`), then produce `expected` from an Erlang
shell with the test build on the code path:

```erlang
Case = json:decode(element(2, file:read_file(File))),
In = maps:get(<<"input">>, Case),
Expected = nerlRouting_tests:golden_expected(
             nerlRouting:compute(nerlRouting_tests:golden_input(In))).
```

Review the expected tables by hand before committing: a golden vector is a
specification, not a snapshot.
