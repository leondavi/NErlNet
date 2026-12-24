# Distributed & Collaborative Learning in Nerlnet

Nerlnet workers can learn **together**: federated learning clusters with a
parameter server, hierarchical (edge → cloud) federations, serverless gossip
learning and prediction fusion. A collaboration is declared once in the
distributed config (DC) json — from NerlDesigner, NerlWorld or by hand — and
Nerlnet wires the workers, the protocol, the aggregation and the metrics.

This guide is both the user manual and the design reference.

* [Paradigms](#paradigms)
* [Quick start](#quick-start)
* [The `collaborations` schema](#the-collaborations-schema)
* [Strategies](#aggregation-strategies)
* [Privacy and compression](#privacy-and-compression)
* [Data partitioning (non-IID experiments)](#data-partitioning-non-iid-experiments)
* [Observability](#observability)
* [FL traffic and routing](#fl-traffic-and-routing)
* [Examples](#examples)
* [Legacy configurations (migration)](#legacy-configurations-migration)
* [Design](#design)
* [Limitations and roadmap](#limitations-and-roadmap)

---

## Paradigms

| Paradigm | Roles | What happens |
|---|---|---|
| `federated` | `server`, `clients` | Clients train on their own data. Every `local_steps` batches each client sends its model; the server aggregates (FedAvg, FedAdam, median, …) and sends the new global model back. |
| `hierarchical` | `server`, `aggregators: {agg: [clients]}` | Two tiers: clients report to an edge aggregator, the aggregator aggregates its children and reports the Σn‑weighted result to the global server, then forwards the global model down. |
| `gossip` | `peers` | No server. Every `mix_every_steps` batches a peer sends its model to its neighbours and mixes with the latest neighbour models (Metropolis weights). Asynchronous decentralized SGD. |
| `fusion` | `members`, `fuser` | Members train independently (a generalization of *tiles*). At prediction time the fuser combines the members' predictions of each batch online (soft voting or majority). With a `tiles` section every member learns from one tile of the image ([ImageTiles.md](ImageTiles.md)). |

Any worker can take part in at most one collaboration. Workers that take part
in collaborations may share one `model_sha` (with `distributedSystemType` `"0"`):
the role comes from the `collaborations` section, not from the model.

## Quick start

```bash
# FedAvg: 1 server + 4 clients, label-skewed (Dirichlet α = 0.1) data
inputJsonsFiles/DistributedConfig/dc_fl_fedavg_1d_3c_4s_5w.json
inputJsonsFiles/ConnectionMap/conn_fl_fedavg_1d_3c_4s_5w.json
inputJsonsFiles/experimentsFlow/exp_fl_fedavg_1d_3c_4s_5w.json
```

Run it like any other experiment (NerlWorld, or the apiServer from Jupyter) and
read the per-round metrics with `stats.get_fl_rounds_df()` (see
[Observability](#observability)).

## The `collaborations` schema

`collaborations` is an optional top-level list of the DC json. Every field
except `name` and `roles` is optional; the defaults are shown.

```json
"collaborations": [
  {
    "name": "fedA",
    "paradigm": "federated",
    "token": "<default: first 5 hex chars of sha256(name)>",
    "roles": { "server": ["ws"], "clients": ["w1", "w2", "w3", "w4"] },
    "strategy": { "name": "fedavg", "params": {} },
    "round": { "local_steps": 50, "weighting": "num_samples", "final_sync": true,
               "on_wait": "buffer", "buffer_batches": 64 },
    "participation": { "fraction": 1.0, "min_clients": 1, "deadline_ms": 30000, "seed": 7,
                       "unselected": "train" },
    "privacy": { "mode": "none", "clip_norm": 1.0, "noise_multiplier": 0.0 },
    "compression": { "uplink": "none", "downlink": "none", "delta": false },
    "topology": { "graph": "ring", "degree": 2, "mix_every_steps": 20 },
    "evaluation": { "eval_model": "global" },
    "tiles": { "image": "1x28x28", "grid": "2x2", "overlap": 0 }
  }
]
```

`tiles` applies to the `fusion` paradigm only: the source sends every member its tile of each
image (see [ImageTiles.md](ImageTiles.md)).

Roles per paradigm:

```json
"roles": { "server": ["ws"], "clients": ["w1", "w2"] }                                  // federated
"roles": { "server": ["wg"], "aggregators": { "aggA": ["w1", "w2"], "aggB": ["w3"] } }  // hierarchical
"roles": { "peers": ["p1", "p2", "p3", "p4"] }                                          // gossip
"roles": { "members": ["m1", "m2", "m3"], "fuser": ["f"] }                              // fusion
```

Worker lists may also be comma separated strings (`"w1,w2"`); a single worker
may be given as a string. Numbers and booleans may be json numbers/booleans or
strings.

### What each knob does

| Field | Values | Meaning |
|---|---|---|
| `token` | any non-empty string | Shared secret of the collaboration; joins with another token are rejected. |
| `strategy.name` | `fedavg` `fedprox` `fedavgm` `fedadam` `fedyogi` `fedadagrad` `median` `trimmed_mean` `krum` `multi_krum` (fusion: `sum_prob` `majority`) | Server aggregation, see [strategies](#aggregation-strategies). |
| `strategy.params` | object | Strategy parameters (`server_lr`, `momentum`, `beta1`, `beta2`, `tau`, `mu`, `beta`, `f`, `m`). |
| `round.local_steps` | ≥ 1 | Local batches between two updates of a client. |
| `round.weighting` | `num_samples` `uniform` `label_counts` | Weight of each client in averaging strategies: samples trained since the last global model (FedAvg) or equal weights. `label_counts` is accepted as an alias of `num_samples` (the labelled samples of a round are its samples; logged at info level). |
| `round.final_sync` | bool | When the last stream of a client ends it sends a final update and waits for the final global model, so every member ends the phase with the same model. `false`: the client just leaves. |
| `round.on_wait` | `buffer` `block` `continue` | What a client does with batches that arrive while it waits for the global model: keep up to `buffer_batches` and train them afterwards (no data loss, default); drop them (original Nerlnet behaviour); never wait (keep training; at the next batch boundary the client continues from the global model plus what it learned since its update, `w = global + (w_now − w_sent)`, and those batches count in its next update). |
| `round.buffer_batches` | ≥ 0 | Buffer size for `buffer`. Batches beyond it are dropped and counted (`batches_dropped_train`). |
| `participation.fraction` | (0, 1] | Fraction of the active clients sampled per round (deterministic per `seed` and round). What the others do: `participation.unselected`. |
| `participation.unselected` | `train` `idle` `rebase` `discard` | What a client that is not sampled for a round does with its batches. `train` (default): trains, and the next global model replaces that work. `idle`: waits and keeps up to `buffer_batches` batches, trained once it is sampled (the classical setting: data waits for its round, rounds take longer). `rebase`: trains and keeps the work, `w = global + (w_now − w_base)`, sent with its samples once sampled (stale work, more client drift on non-IID data). `discard`: waits and drops the batches. A client waiting longer than the sync timeout resumes training. No effect with `fraction` 1.0 (warning). |
| `participation.min_clients` | ≥ 1 | Minimum number of updates to aggregate when the deadline fires. |
| `participation.deadline_ms` | ≥ 0 | Round deadline. With ≥ `min_clients` updates the round aggregates without the stragglers; otherwise the round is skipped and the current model is re-sent so nobody blocks. `0` disables the deadline (rounds wait for every cohort member). |
| `participation.seed` | int | Seed of client sampling (privacy noise is never derived from it, see [privacy](#privacy-and-compression)). |
| `privacy.*` | see [privacy](#privacy-and-compression) | Differential privacy. |
| `compression.uplink` | `none` `float16` `bfloat16` `int8` `int8_stochastic` `delta_int8` `topk` `randk` | Encoding of client → server updates (see [compression](#privacy-and-compression)). |
| `compression.downlink` | `none` `float16` `bfloat16` | Encoding of server → client global models. |
| `compression.delta` | bool | Clients send `weights − global` instead of weights (compresses better, required for meaningful int8). `delta_int8`, `topk` and `randk` always send deltas. |
| `compression.ratio` | (0, 1], default `0.01` | Fraction of the coordinates `topk` / `randk` send. |
| `compression.errorFeedback` | bool, default `true` for `topk` / `randk` | Keep what was not sent and add it to the next update (error feedback). |
| `topology.graph` | `ring` `full` `k_regular` `connection_map` | Gossip neighbourhood. `k_regular`: ring lattice of `degree` neighbours; `connection_map`: explicit `"connections": {"p1": ["p2"], …}` (made symmetric). |
| `topology.mix_every_steps` | ≥ 1 | Local batches between two gossip mixes. |
| `evaluation.eval_model` | `global` `local` | The server worker always holds the global model (predict with it to evaluate the federation). With `local` clients keep their own model for prediction (personalization) — reported for analysis. |

Validation runs on every device when the DC is loaded; errors stop the run with
a message that names the collaboration and the field (unknown worker, worker in
two collaborations, worker both in a collaboration and with a legacy
`distributedSystemType`, wrong enum value, server listed as a client, …).
Warnings (e.g. FedProx with ONNX Runtime workers, central DP with
sample weighting, `min_clients` larger than the number of clients) are logged.

### Experiment flow extension: `partitioning`

See [data partitioning](#data-partitioning-non-iid-experiments).

## Aggregation strategies

All strategies aggregate full model weights (deltas are rebuilt by the server)
with double precision accumulation (`nerlTensorNIF`, dirty CPU NIFs).

| Strategy | Update rule | Params (defaults) |
|---|---|---|
| `fedavg` | w ← Σ pᵢ wᵢ, pᵢ = nᵢ/Σn (or per `weighting`) — McMahan et al. 2017 | — |
| `fedprox` | FedAvg aggregation; clients add μ/2‖w − w_g‖² (train param `fedprox_mu`) — Li et al. 2020 | `mu` (0.01) |
| `fedavgm` | Δ = avg − w; m ← βm + Δ; w ← w + η m — Hsu et al. 2019 | `server_lr` (1.0), `momentum` (0.9) |
| `fedadam` | m ← β₁m + (1−β₁)Δ; v ← β₂v + (1−β₂)Δ²; w ← w + η m/(√v+τ) — Reddi et al. 2021 | `server_lr` (0.01), `beta1` (0.9), `beta2` (0.99), `tau` (1e‑3) |
| `fedyogi` | as FedAdam with v ← v − (1−β₂)Δ² sign(v − Δ²) | same |
| `fedadagrad` | as FedAdam with v ← v + Δ² | same |
| `median` | coordinate-wise median — Yin et al. 2018 | — |
| `trimmed_mean` | coordinate-wise mean without the ⌊βN⌋ smallest and largest values | `beta` (0.1) |
| `krum` | the update with the smallest sum of squared distances to its N−f−2 nearest — Blanchard et al. 2017 | `f` (1) |
| `multi_krum` | mean of the `m` best Krum scores | `f` (1), `m` (N−f) |

Robust strategies count every update once (weighting ignored). Krum needs
N > 2f + 2 updates; otherwise the round falls back to the median (reported).

Fusion methods: `sum_prob` averages the members' outputs element-wise (soft
voting); `majority` votes the per-sample argmax and reports one-hot rows (ties
broken by the highest mean output). The fuser fuses the pending batches when
every streaming member ended and every member was heard from in the phase; a
member that sent nothing is waited for 30 s, then the batches are fused without
it. The fuser's state is reset when a phase starts; a member prediction that
arrives after the phase ended (while the fuser is idle) is dropped, so it never
mixes with the next phase's batch of the same id. The fuser appears in the
statistics as a regular worker (the fused prediction of every batch).

## Privacy and compression

**Differential privacy** (`privacy.mode`):

* `local` — each client clips its update (delta from the global model) to L2
  norm `clip_norm` (C) and adds N(0, (z·C)²) before sending (z = `noise_multiplier`).
* `central` — the trusted server clips every client delta to C, sums the
  clipped deltas and divides by a fixed denominator, max(updates received,
  round cohort size) — also when the deadline closes a round with fewer
  updates — and adds N(0, (z·C/denominator)²) to the new global model
  (DP-FedAvg, McMahan et al. 2018). `weighting` is ignored. Linear strategies
  (`fedavg`, `fedprox`, `fedavgm`, `fedadam`, `fedyogi`, `fedadagrad`) use this
  fixed-denominator mean; robust strategies receive the clipped updates.

The noise is drawn from a secret, cryptographically random seed on the worker
that adds it; it is never derived from values another party knows (token,
round, worker names, `participation.seed`), so neither the server (local DP)
nor a reader of the experiment configuration (central DP) can regenerate and
remove it. Runs with noise are therefore not bit-reproducible. Codec randomness
(stochastic rounding, `randk`) stays seeded and reproducible.
Nerlnet does not track a privacy budget (ε, δ); compute it offline from z, the
sampling fraction and the number of rounds.

**Compression** (`compression.uplink`, client → server):

| codec | payload | bytes (n weights) | notes |
|---|---|---|---|
| `none` | float32 weights or delta | 4n | |
| `float16` / `bfloat16` | 16-bit weights or delta | 2n | |
| `int8` | per-chunk int8 (256 values per chunk, float32 scale) | ≈ n | round to nearest; combine with `delta: true` |
| `int8_stochastic` | same format as `int8` | ≈ n | unbiased stochastic rounding, E[q·s] = x: client errors average out at the server |
| `delta_int8` | int8 of `weights − global` | ≈ n | always a delta, quantized in one fused pass (no intermediate tensor) |
| `topk` | the `ratio`·n largest coordinates of the delta | 8·ratio·n | uint32 index + float32 value per coordinate |
| `randk` | `ratio`·n seeded random coordinates of the delta | 8·ratio·n | values not rescaled |

`topk` / `randk` use error feedback by default (`errorFeedback: true`; Seide et
al. 2014, Karimireddy et al. 2019): the client keeps the residual of what it did
not send and adds it to its next delta, so every coordinate is eventually
transmitted (residual + sent = delta + previous residual). The residual is
reset when the client joins a new session. Stochastic rounding and `randk` are
seeded per (collaboration, round, client), reproducible run to run.
`delta_int8`, `topk` and `randk` need a global model to refer to: they are
rejected for gossip collaborations, and fall back to `int8` / `none` when a
sender has no base model. A hierarchical aggregator compresses its uplink to
the parent with the parent's settings (with its own error feedback residual).
Example: `"compression": {"uplink": "topk", "ratio": 0.01}` sends 1% of the
coordinates (≈ 50× fewer bytes than float32 deltas).

Downlink compression is limited to 16-bit formats (every client must
reconstruct the same model). Bytes per round are reported (`bytes_up`,
`bytes_down`). Decoders only look at the payload, so a server decodes every
codec.

**Streaming aggregation**: with the linear strategies (`fedavg`, `fedprox`,
`fedavgm`, `fedadam`, `fedyogi`, `fedadagrad`) the server adds every update to
a native double precision accumulator when it arrives and keeps only its
metadata, so its memory is O(model) whatever the number of clients. int8 and
sparse deltas are added without being expanded to dense tensors; the
accumulator returns update norms for the round report. Central DP clips each
delta before adding it. Robust strategies (`median`, `trimmed_mean`, `krum`,
`multi_krum`) need every update and keep them until the round closes; their
native kernels also expand every update to double precision, so plan about
12 bytes per weight per update (100 updates of a 1M weight model: 1.2 GB), and
Krum costs O(N² · weights).

Native kernels (`libnerltensor_nif`, dirty CPU NIFs, pure Erlang fallback with
identical results): `quantize_int8_stochastic_nif`, `delta_int8_nif`,
`topk_nif` (radix selection, no sort), `randk_nif`, `sparse_to_dense_nif`,
`ef_compress_nif`, and the accumulator resource `acc_new_nif` /
`acc_add_nif` / `acc_add_int8_nif` / `acc_add_sparse_nif` / `acc_result_nif` /
`acc_reset_nif`. Throughput benchmark: `cmake --build <build> --target
nerltensor_bench && <build>/src_cpp/nerltensor/nerltensor_bench` (10M float32
weights on an Apple Silicon laptop: int8 quantization ≈ 3-4 GB/s, stochastic
int8 ≈ 2.5 GB/s, top-k 1% ≈ 13 ms, error feedback top-k 1% ≈ 21 ms,
accumulator add ≈ 4.8 GB/s).

## Data partitioning (non-IID experiments)

The experiment flow (exp_*.json) accepts an optional `partitioning` object at
the top level (applies to training phases; add `"apply_to": "all"` for every
phase) or inside a phase (overrides the top level):

```json
"partitioning": { "method": "dirichlet", "alpha": 0.1, "shards_per_source": 2,
                  "label_columns": "auto", "seed": 7 }
```

| Method | Split of the phase rows among the phase's sources |
|---|---|
| `contiguous` | Original behaviour (each source piece reads its own row range). Default. |
| `iid` | Shuffle and split evenly. |
| `dirichlet` | Label skew: per class, proportions ~ Dir(α) over the sources (Hsu et al. 2019). Small α → each source sees few classes; large α → IID. |
| `shards` | Sort by label, cut into sources × `shards_per_source` shards, give each source `shards_per_source` random shards (McMahan et al. 2017). |

Give every client its own source (one source piece per client worker) to
reproduce the classical federated setting. The per-source label histograms are
stored with the experiment (`get_partition_histograms_df()`); continuous labels
fall back to `iid` with a warning.

## Observability

Every round the server sends a record to the apiServer (`/flRound`):

```json
{"collaboration": "fedA", "server": "ws", "round": 3, "version": 4,
 "t_start_us": 0, "t_end_us": 0, "participants": ["w1","w2"], "stragglers": ["w3"],
 "samples": 1200, "bytes_up": 123456, "bytes_down": 234567,
 "update_norms": {"w1": 0.12, "w2": 0.3}, "strategy": "fedavg",
 "mean_loss": 0.41, "global_loss": 0.52, "client_loss": {"w1": 0.38, "w2": 0.44},
 "closed_by": "complete", "skipped": false}
```

* `mean_loss`, `client_loss` — the last local training loss of each participant
  (its own model after `local_steps` batches, on its own data).
* `global_loss` — federated evaluation of the model the round started from:
  every client reports the loss of the first batch it trains on a new global
  model (computed before the optimizer step, on data that model never saw), and
  the server averages them weighted by samples. No extra computation; exact
  with one optimizer step per batch (`epochs` 1, `batch_size` = the Nerlnet
  batch). Missing (`null`) for clients with `on_wait: continue` that keep
  their local progress.
* `closed_by` — `complete`, `deadline` or `phase_end`; skipped rounds carry
  `skip_reason`. Strategy details when present: `pseudo_gradient_norm` (server
  optimizers), `fallback` and `selected` (Krum), `trimmed_per_side`.

In the apiServer `Stats`:

* `get_fl_rounds_df()` — one row per round: duration, participants,
  stragglers, participation rate, samples, bytes, update norms, skipped,
  `mean_loss`, `global_loss`, `client_loss`, `closed_by`, `pseudo_gradient_norm`.
* `get_fl_communication_cost()` — bytes up/down per round and cumulative.
* `get_fl_participation()` — per round and worker: participated / straggler.
* `get_partition_histograms_df()` — label histogram per source.

Worker statistics add `fl_bytes_sent`, `fl_bytes_received`,
`fl_messages_sent`, `fl_messages_received` and `batches_buffered`.

## FL traffic and routing

Collaboration messages travel in the transport class `fl`: their own queue on
every link (weight 4 of 8/4/2/1 next to control, data and bulk), retried on
failure and **never dropped** by queue limits. Emulated loss only applies to
the classes listed in a link's `lossClasses` (default: `data`), so updates are
lost only if you add `fl` there on purpose. Updates are
unicast from a client worker's Nerlnet client to the server's client; the
global model is one multicast frame that routers split per next hop. Routing
follows the router policies of the cluster ([Routing.md](Routing.md)):

* Every (router, destination) pair has one fixed next hop, so the updates of a
  client and the global models reach their destination **in order**, with
  every policy (shortest path, ECMP, static routes).
* With ECMP (`"policy": "1"`), different destinations behind the same router
  may leave through different neighbours: the global model to clients on the
  far side of a ring is split over both halves. A multicast frame can then be
  copied once per next hop instead of once per link of a single tree — compare
  `link.<peer>.bytes_sent` (`Stats.get_link_stats()`) with
  `get_fl_communication_cost()` when choosing a policy.
* `routing.linkCosts` steers FL traffic away from slow links (costs are
  directed, so the uplink and the downlink can differ), and a static route
  pins the path of one destination, e.g. aggregator → global server.

**Aggregator placement near edge routers** (hierarchical collaborations):

1. Group the client workers by the edge router their Nerlnet clients are
   attached to (the router that serves their site or rack).
2. Put each aggregator worker on a Nerlnet client attached to **the same edge
   router** as its children (or one hop away). Child updates then cross a
   single router; only the aggregated, Σn-weighted update crosses the core.
3. Put the global server on a client attached to the core router (next to the
   main server when it is central).
4. Check the paths before running:
   `python3 src_py/apiServer/router_policies.py dc.json conn.json` prints, per
   router, the next hop and the path cost of every destination — the
   aggregator's client should be one hop from its children's router and the
   server's client reachable from every aggregator on the intended path.
5. After a run, `get_fl_communication_cost()` gives bytes per round and
   `get_link_stats()` bytes per link: core links should carry about one update
   per aggregator per round.

## Examples

All four are single-host (127.0.0.1) torch examples on the synthetic 3-gaussians
dataset; move entities to other devices by editing `devices`.

| Example (dc/conn/exp in `inputJsonsFiles/`) | Shows |
|---|---|
| `*_fl_fedavg_1d_3c_4s_5w.json` | FedAvg, 1 server + 4 clients, one source per client, Dirichlet α = 0.1, deadline + `min_clients: 3`, prediction on the server (global model) and the clients. |
| `*_fl_hierarchical_1d_3c_4s_7w.json` | 2-tier: `wg` ← `aggA`(w1, w2), `aggB`(w3, w4); FedAvgM at the aggregators and the root; float16 delta uplink, float16 downlink. |
| `*_fl_gossip_ring_1d_2c_4s_4w.json` | 4 peers on a ring, Metropolis mixing every 20 steps, bfloat16 gossip messages, shards partitioning. |
| `*_fl_fusion_1d_2c_3s_4w.json` | 3 members trained on IID splits, fuser `f` soft-votes their predictions. |

FedAvg (excerpt):

```json
"collaborations": [{
  "name": "fedA", "paradigm": "federated",
  "roles": {"server": ["ws"], "clients": ["w1", "w2", "w3", "w4"]},
  "strategy": {"name": "fedavg", "params": {}},
  "round": {"local_steps": 20, "weighting": "num_samples", "final_sync": true, "on_wait": "buffer", "buffer_batches": 64},
  "participation": {"fraction": 1.0, "min_clients": 3, "deadline_ms": 30000, "seed": 7}
}]
```
```json
"partitioning": {"method": "dirichlet", "alpha": 0.1, "label_columns": "auto", "seed": 7}
```

Hierarchical:

```json
{"name": "hierEdge", "paradigm": "hierarchical",
 "roles": {"server": ["wg"], "aggregators": {"aggA": ["w1", "w2"], "aggB": ["w3", "w4"]}},
 "strategy": {"name": "fedavgm", "params": {"server_lr": 1.0, "momentum": 0.5}},
 "compression": {"uplink": "float16", "downlink": "float16", "delta": true}}
```

Gossip:

```json
{"name": "gossipRing", "paradigm": "gossip", "roles": {"peers": ["p1", "p2", "p3", "p4"]},
 "topology": {"graph": "ring", "mix_every_steps": 20}, "compression": {"uplink": "bfloat16"}}
```

Fusion:

```json
{"name": "fusionVote", "paradigm": "fusion",
 "roles": {"members": ["m1", "m2", "m3"], "fuser": ["f"]}, "strategy": {"name": "sum_prob"}}
```

## Legacy configurations (migration)

Configurations without `collaborations` keep working: models with
`distributedSystemType` 1–6 are lowered into a federated collaboration per
`distributedSystemToken`, named `legacy_<token>`:

| Legacy | Becomes |
|---|---|
| 1 / 2 (FedClientAvg / FedServerAvg) | `fedavg`, `weighting: num_samples` |
| 3 / 4 (weighted classification) | `fedavg`, `weighting: label_counts` |
| 5 / 6 (autoencoder) | `fedavg`, `weighting: num_samples` (warning logged) |
| 7 (tiles) | unchanged (no collaboration; offline voting with `generate_stats_tiles()`) — consider `fusion` with `tiles` ([ImageTiles.md](ImageTiles.md)) |
| `SyncMaxCount=N` (or `local_steps=N`) | `round.local_steps` (default 100) |

Changes compared to the original implementation: tokens may have any length;
`"none"`/empty `distributedSystemArgs` mean defaults; exactly one server per
token is required and a client token without a server (or the reverse) is a
clear configuration error; the initial global model is broadcast to every
client before training; the server no longer averages its own stale model with
the clients; FedAvg is sample weighted; rounds survive clients leaving
mid-round; batches are buffered instead of dropped while waiting; the phase
ends with a final synchronization.

To migrate, set every worker model to `distributedSystemType: "0"` and add an
equivalent `collaborations` entry — all workers may then share one model.

## Design

### Components (`src_erl/NerlnetApp/src/Bridge/Federated/`)

| Module | Responsibility |
|---|---|
| `nerlFed.hrl` | Protocol tags, defaults, records (`#fl_update{}`, `#fl_client{}`). Enumerations come from the generated `collaboration_definitions_ag.hrl` (`src_py/autogen/JsonCollaborationDefinitions.py`). |
| `nerlFedConfig` | Parsing, legacy lowering, validation, role resolution, gossip topologies and Metropolis weights. |
| `nerlFedServer` | Round coordinator (gen_statem) of a server or aggregator. |
| `nerlFedClient` | Client protocol (pure functions over `#fl_client{}`), run inside the worker. |
| `nerlFedStrategy` + `nerlFedStratAvg` / `nerlFedStratOpt` / `nerlFedStratRobust` | Strategy behaviour and implementations. |
| `nerlFedTensor` | Tensor math: `nerlTensorNIF` when loaded, an equivalent pure Erlang fallback otherwise. |
| `nerlFedPayload`, `nerlFedPrivacy`, `nerlFedModel` | Payload encoding (full/delta/quantized), DP stages, backend independent weights access. |
| `nerlFedPeer`, `nerlFedFusion` | Gossip and fusion worker controllers. |
| `onnWorkers/workerFederatedClient`, `workerFederatedServer` | Worker controllers of federated clients and servers/aggregators. |

### Protocol

Messages travel as the worker-to-worker event `fl` (never stored in the w2w
inbox). Unicast goes through the clients and routers like any w2w message; the
global model is multicast (one HTTP message per remote client, grouped per next
hop by the routers).

```
{fl_join, Token, Client, Meta}
{fl_join_ack, Token, Server, Sid, Version, GlobalPayload, ClientCfg}   % initial broadcast
{fl_round_start, Sid, Round, Version, RoundCfg}                         % only with fraction < 1
{fl_update, Sid, Round, BaseVersion, Client, Payload, #{n, steps, loss, final, label_counts}}
{fl_global, Sid, Round, NewVersion, Payload}
{fl_leave, Sid, Client, Reason}
{fl_gossip, Token, Peer, Step, Payload}                                 % gossip
{fl_fusion, Token, Member, SourceName, BatchID, Prediction}             % fusion
{fl_fusion, Token, Member, eos}

Payload = {full, NT} | {delta, NT} | {quant, WireType, {full | delta, Q}}
          Q = NT (float16 / bfloat16) | {Scales, Data, Dims, ChunkSize} (int8)
            | {Indices, Values, Dims} (sparse: uint32 LE indices, float32 LE values)
```

### Round coordinator

```
registering ──join──▶ collecting(R) ──all cohort reported / left──▶ aggregate ▶ commit ▶ collecting(R+1)
     ▲                     │  deadline: ≥ min_clients → aggregate; else skip (re-send model)
     └── no active client ─┘
aggregator: registering ─first child join─▶ joining_parent ─ack─▶ registering …
            collecting ─complete─▶ awaiting_parent ─parent fl_global─▶ commit ▶ collecting
```

* Cohort = active clients (joined, with data) sampled with `fraction`/`seed`;
  with `fraction = 1` clients joining mid-round join the cohort.
* Idempotency key `{Sid, Round, Client}`: duplicates are ignored; stale updates
  (older round, another session, delta of an old base) and malformed updates
  (other model dims, unknown payload, non-numeric metadata) are dropped and the
  sender receives the current model. A cohort member missing 3 consecutive
  rounds is removed (any later update brings it back).
* Final sync: a client whose last stream ended sends its last update with
  `final: true`, waits for the round's model and leaves the cohort.
* Phase end (server worker going idle) closes the open round and resets all
  buffers; clients join again in the next phase.
* While it has active clients the server holds a virtual stream on its Nerlnet
  client, so the phase ends only after the final synchronization.

### Client worker

`workerGeneric` gained the state `fl_sync` (waiting for a global model). The
controller hooks return `fl_sync` to wait and `resume` to continue. `fl`
messages that arrive while a batch is being trained are postponed, so weights
are only read or replaced between batches. Batches arriving while waiting
follow `on_wait`; buffered batches and stream ends are replayed in order. A
client joins with its first data stream (a client without data never blocks a
round) and stops waiting after `max(60 s, 3 × deadline_ms)` without an answer
(it keeps training and retries the join).

Every batch handed to the backend arms a timeout (`nerlnetSettings`
`workerBatchTimeoutMs`, default 120000, 0 disables). When no result arrives in
time the worker counts `nif_timeouts`, handles the stream ends that arrived
meanwhile and continues in degraded mode: incoming batches are dropped
(`batches_dropped_degraded`) while the backend is still busy. The late result
is counted (`late_nif_results`), discarded, and ends degraded mode. The native call itself
cannot be cancelled and keeps its dirty CPU scheduler until it returns (see
[DataPath.md](DataPath.md#workers-and-native-code-limits-to-know)).

## Limitations and roadmap

* One collaboration per worker. A server/aggregator/fuser does not need data;
  a phase in which no client of a collaboration receives data ends normally.
* FedProx's proximal term is applied by libtorch workers only (`fedprox_mu`);
  ONNX Runtime workers train with plain FedAvg (validation warning).
* `eval_model: local` does not keep a separate personalized copy yet: clients
  predict with their latest (synchronized) model.
* Gossip mixing is asynchronous and unweighted by data size; there is no
  push-sum for directed graphs.
* Secure aggregation is not implemented; the transport is plain HTTP inside
  the Nerlnet network.
* Gossip peers report no per-mix metrics and end a phase on their own models
  (no final consensus step).

Roadmap:

* `global_accuracy` per round: the accuracy of the same pre-step forward pass
  whose loss gives `global_loss` (needs the backends to return it with the loss).
* Downlink `delta_int8`: the server sends the quantized change of the global
  model and applies the same reconstruction itself, so clients stay exact
  (about 4x fewer downlink bytes than float32).
* Column-blocked robust kernels (median, trimmed mean, Krum) so their memory
  no longer grows as updates x weights x 8 bytes.
* Gossip metrics (neighbours mixed, consensus distance) and an optional final
  averaging step.
* Asynchronous buffered aggregation (FedBuff), split learning, federated
  distillation (logit sharing), secure aggregation (SecAgg), privacy
  accounting.
