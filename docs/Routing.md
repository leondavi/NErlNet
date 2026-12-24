# Routing and router policies

Routers forward every message that is not addressed to an entity on their
own HTTP endpoint: data batches from sources to workers, federated-learning
updates and global models, statistics and results to the main server. This
page is the reference for **how a next hop is chosen** (router policies), the
JSON keys that configure it, the validation messages and the statistics.

* [Status in this release](#status-in-this-release)
* [Quick start](#quick-start)
* [The communication graph](#the-communication-graph)
* [Policies](#policies)
* [Link costs and static routes](#link-costs-and-static-routes)
* [Ordering guarantees](#ordering-guarantees)
* [TTL](#ttl)
* [Failover (loop-free alternates)](#failover-loop-free-alternates)
* [Router QoS](#router-qos)
* [JSON reference](#json-reference)
* [Validation messages](#validation-messages)
* [Statistics](#statistics)
* [Mixed versions](#mixed-versions)
* [Limits](#limits)
* [Implementation](#implementation)

---

## Status in this release

Everything below is implemented since 1.7.2; 1.7.4 adds the failover detours
to the TTL check.

| Part | Status |
|---|---|
| Routing engine: policies 0 / 1, link costs, static routes, tables, loop and reachability checks, TTL check (failover detours included), loop-free alternates (`nerlRouting.erl`) | **implemented** (unit and golden-vector tests) |
| Runtime: routers forward by the policy tables on both wires, deploy rejects an invalid routing configuration (`invalid_routing`), `routing.ttl` applied to new frames, `router.*` / `route.*` statistics | **implemented** (full-flow ECMP variant) |
| Router QoS (`qos` in a DC router entry) | **implemented** |
| Failover (`failover`, `nerlnetSettings.routing.failover`) and `linksProperties.outages` | **implemented** (frame wire, the default since 1.7.2; full-flow failover variant) |
| Python validation with the same messages (`router_policies.py`, `ApiServer.validate_jsons()`, run by `ApiServer.initialization()`) and statistics parsers (`Stats.get_router_stats()`, `get_route_stats()`) | **implemented** |
| NerlDesigner router inspector, routes overlay and validation (`nerl_model` `routing.rs`) | **implemented** |
| `nextHopWeights` (weighted ECMP) | planned — validated only (info message) |

Policy 0 without link costs routes exactly as earlier releases: the next hop of
the shortest path in hops. Devices older than 1.7.2 ignore the new DC and conn
keys but refuse a conn file that uses `linksProperties.<link>.outages`.

## Quick start

Check a configuration and print the routing table of every router:

```bash
python3 src_py/apiServer/router_policies.py \
    inputJsonsFiles/DistributedConfig/dc_mnist_4w_5d_4r_4s_routing.json \
    inputJsonsFiles/ConnectionMap/conn_4Router4Client4S_routing.json
```

```
routing: ttl 16, routeStats true, link costs yes, static routes 2, longest path 4 hops (apiServer → r1 → r2 → r3 → c3)
router r1: policy 1 (ECMP), failover off, alternates cover 69% (9 of 13)
  destination  next hop    cost  candidates  alternate
  c3           r2          4     r2 r4       r4 (node)
  r3           r4          3     r2 r4       r2 (node)
  ...
```

Errors, warnings and infos are printed first (`error: …`, `warning: …`,
`info: …`); the exit status is 1 when the configuration is invalid. From
Python:

```python
from apiServer import ApiServer
report = ApiServer.validate_jsons("dc.json", "conn.json")   # {"errors": [...], "warnings": [...], "infos": [...]}

import router_policies                                       # src_py/apiServer on sys.path
errors, warnings, infos = router_policies.validate("dc.json", "conn.json")
```

Examples: [`examples/routing_ring/`](../examples/routing_ring/README.md)
(ECMP on a ring of four routers) and
`inputJsonsFiles/{DistributedConfig/dc_mnist_4w_5d_4r_4s_routing.json, ConnectionMap/conn_4Router4Client4S_routing.json}`
(mixed policies, link costs and static routes).

## The communication graph

The main server builds a directed graph from `connectionsMap`: every listed
entity is connected to its router in both directions, and a router connected
to `mainServer` is also connected to `apiServer`. Edges are inserted in a fixed
order (entries in byte order of the router names, each list in order) — that
order is what policy 0 explores, so it is part of the behaviour. The graph
must be strongly connected.

Vertices are **routers** (the names of the DC `routers` entries) and
**endpoints** (mainServer, apiServer, clients, sources). Only routers forward
legacy (`/unicast`, `/broadcast`) messages; frames (`transport.wire: "frame"`,
the default since 1.7.2) can be forwarded by any entity, but a route through a client or the main
server is almost always a topology mistake (a multi-homed client used as a
bridge). Validation warns about such routes.

## Policies

The DC router entry selects the policy: `"policy": "0"` or `"policy": "1"`
(a JSON integer or a numeric string). An unknown code is a warning and runs as
0; endpoints always use 0. Codes are generated from
`src_py/autogen/JsonElementsDefinitions.py` (`RouterPolicyDict`) into
`router_definitions_ag.hrl`.

### 0 — shortest path (routing table)

One next hop per destination. Without link costs this is exactly the next hop
of earlier releases: a breadth-first search over out-neighbours in edge
insertion order (`digraph:get_short_path/3`); any vertex may be transited.
With link costs (`routing.linkCosts`) it is Dijkstra with transit restricted to
routers, and ties go to the smallest neighbour name.

### 1 — equal-cost multipath (ECMP)

For a router S and a destination D, the candidates are the out-neighbours N of
S that are routers or D itself and lie on a shortest path:
`cost(S,N) + dist(N,D) == dist(S,D)`, where `dist` only transits routers. When
D cannot be reached through routers only, unrestricted distances are used
(with a transit warning).

Destinations are assigned to candidates **per destination, deterministically
and balanced**: destinations are taken in byte order of their names; a single
candidate is used directly; otherwise a smooth weighted round robin (all
weights 1, ties to the smallest name) runs over the sorted candidate set, with
one round-robin state per distinct candidate set. Static routes are applied
first and take no part in the round robin.

Each (router, destination) pair has **one fixed next hop** — messages are
never sprayed per message, class or source. The benefit is load spread over
parallel paths for different destinations (e.g. two clients behind the far
side of a ring are reached through both halves); the trade-off is that a frame
addressed to several destinations may split at a router into one copy per next
hop (visible in `link.<peer>.bytes_sent`).

Validation reports an info when ECMP cannot change anything on a router
("no destination has two equal-cost next hops").

Mixing policies is allowed; validation simulates forwarding from every entity
to every destination following **every** ECMP candidate, so a combination
that could loop (for example a policy 1 router next to a policy 0 router whose
hop-count shortest path crosses a client) is rejected.

## Link costs and static routes

Both live in the conn file, next to `connectionsMap`:

```json
"routing": {
  "linkCosts":    {"default": 1, "r1<->r2": 2, "r1->r4": 2},
  "staticRoutes": {"r3": {"mainServer": "r4", "apiServer": "r4"}}
}
```

* **linkCosts** — integer cost 1..65535 per directed link; keys as in
  `linksProperties`: `"A->B"` (one direction), `"A<->B"` (both), `"default"`
  (every other link, default 1). The link must exist. With costs present,
  policies 0 and 1 use Dijkstra with router-only transit.
* **staticRoutes** — `{router: {destination: nextHop}}`. The next hop must be a
  neighbour of the router and either a router or the destination itself. A
  static route overrides the policy for that destination on that router only;
  the rest of the path follows the other routers' tables. Validation follows
  every path and rejects loops and unreachable destinations; a static route
  longer than the shortest path is an info. Per-class routes are not supported
  (they would break per-destination order across classes).

## Ordering guarantees

The transport keeps per-destination FIFO order on every link (one sender per
directed link, retries do not reorder). Because every policy gives each
(origin, destination) pair one fixed path, **per-destination order holds end to
end** and the chunks of a large message stay together on one path. This is
true for policy 0, ECMP and static routes alike. Every hop strictly decreases
the distance to the destination, so routes are loop free on both wires.

## TTL

Frames carry a TTL. A forwarder drops a frame that arrives with `ttl <= 1`
(statistic `ttl_expired`) and forwards it with `ttl - 1` otherwise, so an
H-hop path (H − 1 forwarders) delivers with `ttl >= H`. Validation computes
the longest forwarding path over every origin, destination and ECMP branch
(static routes included) and rejects `nerlnetSettings.routing.ttl` below it.

Failover detours are checked as well. A detoured frame keeps its TTL, and the
path of the loop-free alternate can be longer than the primary one. When at
least one router has `"failover": "true"` and the transport wire is the
default `frame`, validation also computes the **longest path with one
detour**: the longest forwarding path that reaches a failover router, the hop
to that router's alternate, then the alternate's longest forwarding path to
the destination. One detour per frame is counted, because a frame is detoured
at most once (`REROUTED` flag); statically routed destinations are left out
because they are never detoured. If `routing.ttl` covers every forwarding path
but not this detour path, validation gives a **warning** that names the path
and the minimum TTL:

```
nerlnetSettings.routing.ttl 4 should be at least 5, the longest path with one failover detour (apiServer → r1 → r4 → r3 → r2 → s1, detour at r1 via r4); frames on that detour would expire
```

It is a warning, not an error: the run deploys, because frames take that path
only after a link fails. If the link does fail, frames on the detour are
dropped as `ttl_expired`; raise `routing.ttl` to the number given (the
NerlDesigner quick fix *Raise the frame hop limit to H* does it). In a ring of
four routers with one leaf each and failover on, every forwarding path is at
most 4 hops and the longest detour is 5; the default 16 covers both. With
failover off, or with `transport.wire` set to `"legacy"`, there are no detours
and the check is the same as before. The check is static: it assumes any
failover router can lose its primary link (it does not read
`linksProperties.outages`), and for ECMP routers it counts the alternate's
longest branch, so it is an upper bound.
New frames carry `routing.ttl` (default 16). Legacy messages have no TTL.

## Failover (loop-free alternates)

A router with `"failover": "true"` detects a dead link (after
`failThreshold` consecutive connection failures) and hand the frames queued for
it to a precomputed **loop-free alternate** (RFC 5286, checked on the real
forwarding graph: every forwarding path from the alternate to the destination
avoids the router). An alternate is *node protecting* when its paths also
avoid the primary next hop, else *link protecting*. One detour per frame
(`REROUTED` flag) keeps detours loop free. Frames only; legacy messages and
statically routed destinations are never detoured. `revert`: `"never"`
(default, stay on the alternate until redeploy) or `"auto"` (probe the primary
after `holdDownMs`). Validation reports the coverage of each router with
failover on, warns when `routing.ttl` is below the longest path with one
detour (see [TTL](#ttl)) and warns that failover has no effect when
`transport.wire` is set to `"legacy"`. With the default frame wire, `"failover": "true"` on a router is
all that is needed.

`linksProperties.<link>.outages: [[startMs, endMs], ...]` emulates a link
failure (requests fail as `connect_failed` without being sent) during windows
measured from the moment the sender's transport is configured; windows are
`0 <= startMs < endMs`, any order, no overlap.

## Router QoS

`qos` in a DC router entry tunes the router's outgoing links:
`classWeights` (weighted round robin between the control / fl / data / bulk
queues, default 8 / 4 / 2 / 1), `dropPolicy` for data and bulk (`"tail"`,
today's behaviour, or `"head"`: drop the oldest queued item instead of the new
one) and `maxQueueDelayMs` for data and bulk (drop items that waited longer; 0
= off). Control and FL messages are never dropped.

## JSON reference

All keys are optional. Integers may be JSON numbers or numeric strings,
booleans may be `true` / `false` or `"true"` / `"false"`.

**DC router entry** (`routers[]`):

| Key | Values | Default |
|---|---|---|
| `policy` | `0` shortest path, `1` ECMP | `0` |
| `failover` | boolean | `false` |
| `qos.classWeights` | `{control, fl, data, bulk}` integers 1..64 | `8, 4, 2, 1` |
| `qos.dropPolicy` | `{data, bulk}`: `"tail"` / `"head"` | `"tail"` |
| `qos.maxQueueDelayMs` | `{data, bulk}`: integer ≥ 0 (0 = off) | `0` |

**DC `nerlnetSettings.routing`**:

| Key | Values | Default |
|---|---|---|
| `ttl` | integer 2..255; at least the longest forwarding path (error) and, with failover on, the longest path with one detour (warning) | `16` |
| `routeStats` | boolean: keep `route.<dest>.<hop>` statistics on policy 0 routers too | `false` |
| `failover.failThreshold` | integer ≥ 1 | `3` |
| `failover.holdDownMs` | integer ≥ 0 | `5000` |
| `failover.revert` | `"never"` / `"auto"` | `"never"` |
| `failover.revertQuietMs` | integer ≥ 0 | `1000` |

**Conn `routing`**:

| Key | Values | Default |
|---|---|---|
| `linkCosts` | `{"default" \| "A->B" \| "A<->B": 1..65535}` | every link 1 (hop count) |
| `staticRoutes` | `{router: {destination: nextHop}}` | none |
| `nextHopWeights` | `{router: {neighbour: 1..100}}` (not applied yet) | none |

**Conn `linksProperties.<link>`**: `outages` `[[startMs, endMs], ...]` (see
[Failover](#failover-loop-free-alternates)).

## Validation messages

The Erlang engine, the Python validator and NerlDesigner produce the same
texts (`→` is U+2192). Errors make the configuration invalid; warnings and
infos do not. Messages are sorted and deduplicated.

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
router R: qos.F must be an object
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

`linksProperties` errors (including `outages`) come from the links validator
and are reported by `ApiServer.validate_jsons()` together with these.

## Statistics

Statistics are numeric and reported per entity in the communication
statistics of the main server. The Python `Stats` object parses them (missing
keys are 0; unknown keys become extra columns).

| Key | Meaning | `Stats` method |
|---|---|---|
| `router.policy` | effective policy (0 / 1) | `get_router_stats()` |
| `router.forwarded` | messages forwarded (a whole frame or its first chunk, or a legacy message) | `get_router_stats()` |
| `router.no_route` | messages dropped for lack of a route | `get_router_stats()` |
| `ttl_expired` | messages dropped because their TTL ran out (a chunked message counts once) | `get_router_stats()` |
| `router.detours`, `router.detour_dropped` | frames handed to an alternate / dropped by the one-detour rule | `get_router_stats()` |
| `router.failover_coverage_pct` | share of destinations with an alternate | `get_router_stats()` |
| `route.<dest>.<hop>` | messages forwarded towards `dest` through `hop` (policy ≠ 0 or `routeStats`) | `get_route_stats()` |
| `link.<peer>.down`, `.down_events` | link currently down (1/0), transitions to down | `get_link_stats()` |
| `link.<peer>.dropped_head`, `.dropped_stale` | QoS drops (`dropPolicy: "head"`, `maxQueueDelayMs`) | `get_link_stats()` |
| `link.<peer>.detoured` | items handed to an alternate | `get_link_stats()` |

`router.detours`, `router.detour_dropped` and `router.failover_coverage_pct`
exist only on routers with failover on; a missing key reads as 0 (for example
from a device older than 1.7.2).

Reading `route.*`: with ECMP every destination has exactly one row per router
(one fixed next hop). Summing `messages` per (entity, hop) shows how a router
spreads its traffic over its neighbours; comparing it with
`router_policies.compute(...).next_hop(router, dest)` checks that the cluster
routes as predicted.

## Mixed versions

Devices running a release older than 1.7.2 ignore the conn `routing` section,
the router `failover` / `qos` keys and `nerlnetSettings.routing` (unknown keys
are ignored), and run policy `"1"` as shortest path. They **reject**
`linksProperties.<link>.outages` (unknown property). Deploy the same release
on every device when using routing features.

## Limits

* Policies are per router; endpoints always use policy 0.
* No per-message, per-class or per-source path choice (ordering first).
* `nextHopWeights`, ACL rules, congestion marking, a runtime link-state API and
  a `/routes` endpoint are on the roadmap, not implemented.
* The connection-map order rule for policy 0 holds for up to 32 routers listed
  in `connectionsMap` (Erlang map order beyond that, which the Python and Rust
  validators do not reproduce); use link costs for a name-ordered,
  insertion-independent tie break on larger maps.

## Implementation

| Component | File |
|---|---|
| Routing engine (Erlang, reference) | `src_erl/NerlnetApp/src/nerlRouting.erl` |
| Golden vectors, normative algorithm and message catalogue | `src_erl/NerlnetApp/test/data/routing/` (`README.md`) |
| Python mirror and CLI | `src_py/apiServer/router_policies.py` (tests: `src_py/apiServer/tests/test_router_policies.py`) |
| Pre-deploy validation | `ApiServer.validate_jsons()` / `initialization()` (`src_py/apiServer/apiServer.py`) |
| Link properties (outages) | `src_py/apiServer/links_properties.py` |
| Statistics parsers | `src_py/apiServer/stats.py` |
| Policy codes | `src_py/autogen/JsonElementsDefinitions.py` → `src_erl/NerlnetApp/src/router_definitions_ag.hrl` |
