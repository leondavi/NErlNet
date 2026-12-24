# Routing on a ring: ECMP vs shortest path

Four routers on a ring, one source on one side and two clients on the
opposite side. Every client is two router hops away from the source in **both**
directions around the ring, so there are two equal-cost paths. The example
shows what router policy `"1"` (equal-cost multipath, ECMP) does with them and
how to read the `route.*` statistics. Reference: [docs/Routing.md](../../docs/Routing.md).

```
                   mainServer + apiServer
                              │
     source_1 ─────────── router_1 ───────────┐
                              │               │
                          router_2        router_4
                              │               │
                              └────────── router_3 ───────── client_1 (worker_1, worker_2)
                                              └───────────── client_2 (worker_3, worker_4)
```

| File | Purpose |
|------|---------|
| `conn_ring4.json` | connection map: ring `router_1`–`router_2`–`router_3`–`router_4`–`router_1`, `mainServer` and `source_1` on `router_1`, `client_1` and `client_2` on `router_3` |
| `dc_ring4_ecmp.json` | every router with `"policy": "1"`, `nerlnetSettings.routing.routeStats` on |
| `dc_ring4_policy0.json` | the same cluster with `"policy": "0"` (shortest path), `routeStats` on |
| `exp_ring4.json` | training (120 batches) and prediction (60 batches), `source_1` round robin over `worker_1`–`worker_4` |

Everything runs on one machine (device `local`, `127.0.0.1`) with the small MLP
and the dataset of [`examples/local_single_machine`](../local_single_machine/README.md)
(`csvFilePath` points to `../local_single_machine/data/local_blobs_5f_3c.csv`).

## What ECMP does on the ring

From `router_1`, both clients are reached through `router_2` **or** `router_4`
at the same cost (3 hops from `router_1`, counting the last hop to the client).
Print the tables:

```bash
python3 src_py/apiServer/router_policies.py examples/routing_ring/dc_ring4_ecmp.json examples/routing_ring/conn_ring4.json
python3 src_py/apiServer/router_policies.py examples/routing_ring/dc_ring4_policy0.json examples/routing_ring/conn_ring4.json
```

Router `router_1` (excerpt):

| destination | policy 0 next hop | policy 1 next hop | candidates |
|---|---|---|---|
| client_1 | router_2 | router_2 | router_2 router_4 |
| client_2 | router_2 | **router_4** | router_2 router_4 |
| router_3 | router_2 | router_2 | router_2 router_4 |

* **Policy 0** keeps one next hop per destination, the first one the
  breadth-first search finds (the order of the connection map): everything
  `router_1` sends to the far side goes through `router_2`, and the
  `router_1`–`router_4` link carries no data.
* **Policy 1** assigns destinations to the equal-cost next hops in turn
  (destinations in name order, a round robin per candidate set
  {`router_2`, `router_4`}): `client_1` → `router_2`, `client_2` → `router_4`,
  `router_3` → `router_2`. The batches `source_1` deals round robin to
  `worker_1`/`worker_2` (on `client_1`) leave through `router_2`, those for
  `worker_3`/`worker_4` (on `client_2`) through `router_4` — both halves of the
  ring carry data.
* The choice is **per destination, fixed for the whole run**: all batches to `client_1`
  follow the same path, so they arrive in order, and the chunks of one batch
  never split. ECMP never sprays one destination's messages over both paths.
* `router_3` does the same in the other direction: results and statistics to
  `mainServer` leave through `router_4`, those to `apiServer` and `router_1`
  through `router_2`.

Both configurations validate without warnings: transit is through routers
only and every path is at most 4 hops
(`apiServer → router_1 → router_2 → router_3 → client_1`), well within the
default TTL of 16.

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

> **Status (1.7.2):** routers forward by the policy tables and report
> `route.*` / `router.*` statistics. Measured on one machine: with
> `dc_ring4_ecmp.json`, router_1 sent client_1's traffic via router_2 and
> client_2's via router_4 (equal bytes on both links); with
> `dc_ring4_policy0.json` all traffic went via router_2.

## Reading `route.*` statistics

With `routeStats` on (or any router running policy `"1"`), each router
reports `route.<dest>.<hop>`: the number of messages it forwarded towards
`dest` through the neighbour `hop`. Router `router_1` of the ECMP run is
expected to report `route.client_1.router_2` and `route.client_2.router_4`
(no `route.client_2.router_2`); the policy 0 run reports
`route.client_1.router_2` and `route.client_2.router_2`.

```python
routes = train_stats.get_route_stats()              # entity, dest, hop, messages
routes[routes.entity == "router_1"]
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

On `router_1`, `link.router_2.bytes_sent` and `link.router_4.bytes_sent`
should be about equal with ECMP (each carries the batches of two workers),
while with policy 0 the `router_1` → `router_4` link carries no batches.
