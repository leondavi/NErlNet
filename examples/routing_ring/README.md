# Routing on a ring: ECMP vs shortest path

Four routers on a ring, one source on one side and two clients on the
opposite side. Every client is two router hops away from the source in **both**
directions around the ring, so there are two equal-cost paths. The example
shows what router policy `"1"` (equal-cost multipath, ECMP) does with them and
how to read the `route.*` statistics. Reference: [docs/Routing.md](../../docs/Routing.md).

```
                    mainServer + apiServer
                            │
              s1 ──────────r1──────────┐
                           │           │
                           r2          r4
                           │           │
                           └──────────r3─────── c1 (w1, w2)
                                       └─────── c2 (w3, w4)
```

| File | Purpose |
|------|---------|
| `conn_ring4.json` | connection map: ring r1–r2–r3–r4–r1, `mainServer` and `s1` on r1, `c1` and `c2` on r3 |
| `dc_ring4_ecmp.json` | every router with `"policy": "1"`, `nerlnetSettings.routing.routeStats` on |
| `dc_ring4_policy0.json` | the same cluster with `"policy": "0"` (shortest path), `routeStats` on |
| `exp_ring4.json` | training (120 batches) and prediction (60 batches), `s1` round robin over w1–w4 |

Everything runs on one machine (device `local`, `127.0.0.1`) with the small MLP
and the dataset of [`examples/local_single_machine`](../local_single_machine/README.md)
(`csvFilePath` points to `../local_single_machine/data/local_blobs_5f_3c.csv`).

## What ECMP does on the ring

From r1, both clients are reached through r2 **or** r4 at the same cost (3 hops
from r1, counting the last hop to the client). Print the tables:

```bash
python3 src_py/apiServer/router_policies.py examples/routing_ring/dc_ring4_ecmp.json examples/routing_ring/conn_ring4.json
python3 src_py/apiServer/router_policies.py examples/routing_ring/dc_ring4_policy0.json examples/routing_ring/conn_ring4.json
```

Router r1 (excerpt):

| destination | policy 0 next hop | policy 1 next hop | candidates |
|---|---|---|---|
| c1 | r2 | r2 | r2 r4 |
| c2 | r2 | **r4** | r2 r4 |
| r3 | r2 | r2 | r2 r4 |

* **Policy 0** keeps one next hop per destination, the first one the
  breadth-first search finds (the order of the connection map): everything
  r1 sends to the far side goes through r2, and the r1–r4 link carries no data.
* **Policy 1** assigns destinations to the equal-cost next hops in turn
  (destinations in name order, a round robin per candidate set {r2, r4}):
  c1 → r2, c2 → r4, r3 → r2. The batches s1 deals round robin to
  w1/w2 (on c1) leave through r2, those for w3/w4 (on c2) through r4 — both
  halves of the ring carry data.
* The choice is **per destination, fixed for the whole run**: all batches to c1
  follow the same path, so they arrive in order, and the chunks of one batch
  never split. ECMP never sprays one destination's messages over both paths.
* r3 does the same in the other direction: results and statistics to
  `mainServer` leave through r4, those to `apiServer` and r1 through r2.

Both configurations validate without warnings: transit is through routers
only and every path is at most 4 hops (`apiServer → r1 → r2 → r3 → c1`), well
within the default TTL of 16.

## Run it

Start Nerlnet as device `127.0.0.1` and run the experiment as in
[`examples/local_single_machine`](../local_single_machine/README.md#run-it), with
these files:

```python
from apiServer import ApiServer
api = ApiServer()
ex = "examples/routing_ring"
api.initialization("ring4", f"{ex}/dc_ring4_ecmp.json", f"{ex}/conn_ring4.json", f"{ex}/exp_ring4.json",
                   "examples/local_single_machine/data/local_blobs_5f_3c.csv")
api.send_jsons_to_devices()
train_stats, prediction_stats = api.run_all_experiment_phases()
```

`initialization()` validates the routing configuration first
(`ApiServer.validate_jsons()`), with the messages the main server uses.

> **Status (1.7.2):** the routing engine and validation are in this release;
> routers forward by the policy tables once the runtime wiring lands (see
> [Status in this release](../../docs/Routing.md#status-in-this-release)).
> Until then both DC files run with the shortest-path routes of policy 0 and
> the main server reports no `route.*` / `router.*` statistics.

## Reading `route.*` statistics

With `routeStats` on (or any router running policy `"1"`), each router
reports `route.<dest>.<hop>`: the number of messages it forwarded towards
`dest` through the neighbour `hop`. Router r1 of the ECMP run is expected to
report `route.c1.r2` and `route.c2.r4` (no `route.c2.r2`); the policy 0 run
reports `route.c1.r2` and `route.c2.r2`.

```python
routes = train_stats.get_route_stats()              # entity, dest, hop, messages
routes[routes.entity == "r1"]
routes.groupby(["entity", "hop"])["messages"].sum()  # load per outgoing link of each router
train_stats.get_router_stats()                      # policy, forwarded, no_route, ttl_expired, ...
train_stats.get_link_stats()[["entity", "peer", "msgs_sent", "bytes_sent"]]
```

Check the run against the prediction:

```python
import json, sys
sys.path.insert(0, "src_py/apiServer")
import router_policies as rp
conn = json.load(open(f"{ex}/conn_ring4.json"))
tables = rp.compute(rp.conn_edges(conn), dc=json.load(open(f"{ex}/dc_ring4_ecmp.json")), conn=conn)
for row in routes.itertuples():
    assert tables.next_hop(row.entity, row.dest) == row.hop, row
```

On r1, `link.r2.bytes_sent` and `link.r4.bytes_sent` should be about equal with
ECMP (each carries the batches of two workers), while with policy 0 the r1→r4
link carries no batches.
