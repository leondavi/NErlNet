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
* [Buffered (asynchronous) aggregation](#buffered-asynchronous-aggregation)
* [Gossip final consensus](#gossip-final-consensus)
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
| `federated` | `server`, `clients` | Clients train on their own data. Every `local_steps` batches each client sends its model; the server aggregates (FedAvg, FedAdam, median, …) and sends the new global model back. With `round.mode: buffered` nobody waits: the server aggregates every `buffer_size` updates ([FedBuff](#buffered-asynchronous-aggregation)). |
| `hierarchical` | `server`, `aggregators: {agg: [clients]}` | Two tiers: clients report to an edge aggregator, the aggregator aggregates its children and reports the Σn‑weighted result to the global server, then forwards the global model down. |
| `gossip` | `peers` | No server. Every `mix_every_steps` batches a peer sends its model to its neighbours and mixes with the latest neighbour models (Metropolis weights). Asynchronous decentralized SGD; optionally an exact [final consensus](#gossip-final-consensus) so every peer ends with the same model. |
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
               "on_wait": "buffer", "buffer_batches": 64, "mode": "sync" },
    "participation": { "fraction": 1.0, "min_clients": 1, "deadline_ms": 30000, "seed": 7,
                       "unselected": "train" },
    "privacy": { "mode": "none", "clip_norm": 1.0, "noise_multiplier": 0.0 },
    "compression": { "uplink": "none", "downlink": "none", "delta": false },
    "topology": { "graph": "ring", "degree": 2, "mix_every_steps": 20, "final_consensus": "none" },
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
| `round.final_sync` | bool | When the last stream of a client ends it sends a final update and waits for the global model of that round. Members whose streams end in the same round end the phase with the same model; a client whose stream ends earlier keeps the model of its own final round. `false`: the client just leaves. |
| `round.on_wait` | `buffer` `block` `continue` | What a client does with batches that arrive while it waits for the global model: keep up to `buffer_batches` and train them afterwards (no data loss, default); drop them (original Nerlnet behaviour); never wait (keep training; at the next batch boundary the client continues from the global model plus what it learned since its update, `w = global + (w_now − w_sent)`, and those batches count in its next update). |
| `round.buffer_batches` | ≥ 0 | Buffer size for `buffer`. Batches beyond it are dropped and counted (`batches_dropped_train`). |
| `round.mode` | `sync` `buffered` | Synchronous rounds (default, unchanged behaviour) or [buffered asynchronous aggregation](#buffered-asynchronous-aggregation) (FedBuff, federated paradigm only) with `buffer_size`, `max_staleness`, `staleness_weighting`, `staleness_alpha`, `staleness_hinge`. |
| `participation.fraction` | (0, 1] | Fraction of the active clients sampled per round (deterministic per `seed` and round). What the others do: `participation.unselected`. |
| `participation.unselected` | `train` `idle` `rebase` `discard` | What a client that is not sampled for a round does with its batches. `train` (default): trains, and the next global model replaces that work. `idle`: waits and keeps up to `buffer_batches` batches, trained once it is sampled (the classical setting: data waits for its round, rounds take longer). `rebase`: trains and keeps the work, `w = global + (w_now − w_base)`, sent with its samples once sampled (stale work, more client drift on non-IID data). `discard`: waits and drops the batches. A client waiting longer than the sync timeout resumes training. No effect with `fraction` 1.0 (warning). |
| `participation.min_clients` | ≥ 1 | Minimum number of updates to aggregate when the deadline fires. |
| `participation.deadline_ms` | ≥ 0 | Round deadline. With ≥ `min_clients` updates the round aggregates without the stragglers; otherwise the round is skipped and the current model is re-sent so nobody blocks. `0` disables the deadline (rounds wait for every cohort member). |
| `participation.seed` | int | Seed of client sampling (privacy noise is never derived from it, see [privacy](#privacy-and-compression)). |
| `privacy.*` | see [privacy](#privacy-and-compression) | Differential privacy. |
| `compression.uplink` | `none` `float16` `bfloat16` `int8` `int8_stochastic` `delta_int8` `topk` `randk` | Encoding of client → server updates (see [compression](#privacy-and-compression)). |
| `compression.downlink` | `none` `float16` `bfloat16` `delta_int8` | Encoding of server → client global models. `delta_int8` sends the int8 change of the global model; clients rebuild the server's model bit for bit (see [compression](#privacy-and-compression)). |
| `compression.delta` | bool | Clients send `weights − global` instead of weights (compresses better, required for meaningful int8). `delta_int8`, `topk` and `randk` always send deltas. |
| `compression.ratio` | (0, 1], default `0.01` | Fraction of the coordinates `topk` / `randk` send. |
| `compression.errorFeedback` | bool, default `true` for `topk` / `randk` | Keep what was not sent and add it to the next update (error feedback). |
| `topology.graph` | `ring` `full` `k_regular` `connection_map` | Gossip neighbourhood. `k_regular`: ring lattice of `degree` neighbours; `connection_map`: explicit `"connections": {"p1": ["p2"], …}` (made symmetric). |
| `topology.mix_every_steps` | ≥ 1 | Local batches between two gossip mixes. |
| `topology.final_consensus` | `none` `average` | Gossip only. `none` (default): each peer ends the phase on its own model. `average`: the peers run an exact [final consensus](#gossip-final-consensus) when their data ends, so every peer ends with the same model. Keys: `consensus_tol` (0, 1), default 0.001; `consensus_max_rounds` ≥ 1, default 100; `consensus_timeout_ms` ≥ 100, default 60000. |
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

## Buffered (asynchronous) aggregation

With `"round": {"mode": "buffered"}` a federated collaboration stops working in
rounds (FedBuff, Nguyen et al. 2022). No client waits for the others:

* A client keeps training. Every `local_steps` batches it sends the **delta**
  of what it learned since its last update. The delta is computed from the
  newest global model it holds, and that model's version is the update's base
  version.
* The server adds every delta to a buffer as it arrives. The buffer aggregates
  as soon as it holds updates of **K = min(`buffer_size`, active clients)**
  distinct clients. The new model (version + 1) goes to the clients whose
  updates were aggregated; the others keep training on the model they have and
  get the newest one with their next aggregation.
* An update's **staleness** `s` is the number of versions between its base
  model and the current model. Older updates weigh less, and an update older
  than `max_staleness` versions is dropped (counted in the report; the sender
  gets the current model).
* When a client receives a newer model it keeps what it learned since its last
  update, `w = global + (w_now − w_last_sent)`: the part it already sent is in
  the server's buffer or already in the new model.

Update rule (double precision accumulation, memory O(model)):

```
s_i   = version − base_version_i
Delta = 1/K' · Σ_i (n_i / n_avg) · w(s_i) · delta_i      K' = min(buffer_size, active clients)
Mean  = global + eta · Delta                              n_avg = mean sample weight of all updates so far
```

Each update counts in proportion to the samples it trained (`round.weighting`;
with `uniform` this is FedBuff's `(1/K) Σ_i w(s_i) delta_i`). As in FedBuff the
staleness weights are not renormalized: stale updates move the model less, and
a buffer flushed with fewer than K' updates (deadline, final sync, phase end)
takes a proportionally smaller step.

| Strategy | Buffered step |
|---|---|
| `fedavg`, `fedprox` | `w ← w + eta · Delta`, `eta` = `strategy.params.server_lr` (default 1.0, the FedBuff server learning rate; read in buffered mode only). FedProx clients add their proximal term toward the last global model they received. |
| `fedavgm`, `fedadam`, `fedyogi`, `fedadagrad` | The server optimizer takes `Delta` as its pseudo gradient (its own `server_lr` scales the step). |
| `median`, `trimmed_mean`, `krum`, `multi_krum` | Refused: robust aggregation needs every update computed from one base model. |

Staleness weighting (`round.staleness_weighting`):

| Value | w(s) |
|---|---|
| `polynomial` (default) | `(1 + s)^−alpha`, alpha = `staleness_alpha` (default 0.5, as in FedBuff) |
| `constant` | `1` |
| `hinge` | `1` when `s ≤ staleness_hinge`, otherwise `1 / (1 + alpha (s − staleness_hinge))` (FedAsync) |

When the buffer aggregates (`closed_by` in the round record):

* `buffer_full` — it holds updates of K' clients. A fast client that sends
  again before the buffer aggregates has its deltas added up and still counts
  once toward K.
* `complete` — every active client sent its final update (final sync): the
  buffer is flushed, even below K, and every finishing client gets the same
  final model.
* `deadline` — the buffer has been open for `participation.deadline_ms` and
  holds updates of at least `min_clients` clients, or a final update; otherwise
  it stays open. An active client that sends nothing for 3 consecutive
  deadlines is removed (it comes back with its next update), so a client that
  disappeared does not keep the phase open; `deadline_ms: 0` disables this.
* `phase_end` — the server worker's training phase ends.

```json
"round": {"mode": "buffered", "local_steps": 10, "buffer_size": 2, "max_staleness": 20,
          "staleness_weighting": "polynomial", "staleness_alpha": 0.5, "staleness_hinge": 4},
"strategy": {"name": "fedavg", "params": {"server_lr": 1.0}}
```

| Field | Values (default) | Meaning |
|---|---|---|
| `round.mode` | `sync` `buffered` (`sync`) | Synchronous rounds (unchanged behaviour) or buffered asynchronous aggregation. |
| `round.buffer_size` | integer ≥ 1 (2) | K: distinct clients whose updates one aggregation combines (at most the active clients). Larger than the number of clients: warning. |
| `round.max_staleness` | integer ≥ 0 (20) | Updates older than this many versions are dropped. |
| `round.staleness_weighting` | `polynomial` `constant` `hinge` (`polynomial`) | Weight of an update by its staleness. |
| `round.staleness_alpha` | number ≥ 0 (0.5) | Polynomial exponent / hinge slope. |
| `round.staleness_hinge` | integer ≥ 0 (4) | Staleness up to which the hinge weight is 1. |
| `strategy.params.server_lr` (`fedavg`, `fedprox`) | number > 0 (1.0) | Server learning rate of buffered mode. |

The keys are checked in every mode: a bad value is an error even with
`mode: sync`.

How it combines with the other settings:

* **Paradigm** — federated only; hierarchical, gossip and fusion
  collaborations with `mode: buffered` are refused (`round.mode buffered is
  supported by the federated paradigm only (paradigm is hierarchical)`).
* **Participation** — client sampling does not apply: with `fraction` < 1 a
  warning is logged and every active client trains, `unselected` has no
  effect. `min_clients` and `deadline_ms` apply to the buffer (above).
* **`on_wait` / `buffer_batches`** — apply only while a client waits, which in
  buffered mode means its join and its final update.
* **Compression** — updates are always deltas (`compression.delta` is
  implied) and every uplink codec works, `topk` / `randk` with error feedback
  included. Downlink `delta_int8` works too: a client that holds the previous
  version gets the int8 change, a client several versions behind the full
  model.
* **Privacy** — `local` clips and noises every delta on the client. `central`
  clips every delta on the server to `clip_norm`, weights the updates uniformly
  (times their staleness weight ≤ 1) with the fixed denominator
  max(updates, K), and adds N(0, (z·C/denominator)²) to `Delta` before `eta`
  scales it.
* **Malformed updates** (a newer base version than the server's, other model
  dims, non-finite values, a full model of an older version — the server keeps
  no old models) are answered with the current model and change nothing; a
  final update that is dropped (too stale or malformed) still ends that
  client's participation, so the phase is not held open by it.
* **Bias** — buffered aggregation does not wait for slow clients. A client
  that trains more often contributes more often, and the updates of a client
  that is always late are discounted by staleness, so on non-IID data the model
  leans toward the faster clients. Use `staleness_weighting: constant` and a
  larger `buffer_size` to reduce the effect, or `sync` rounds when every client
  must count equally.

## Gossip final consensus

With `"topology": {"final_consensus": "average"}` every gossip peer ends the
phase with the same model:

```json
{"name": "gossipRing", "paradigm": "gossip", "roles": {"peers": ["p1", "p2", "p3", "p4"]},
 "topology": {"graph": "ring", "mix_every_steps": 20, "final_consensus": "average",
              "consensus_tol": 0.001}}
```

1. When the last data stream of a peer ends, the peer runs R synchronous
   Metropolis rounds with its neighbours (x ← W x, the same doubly stochastic
   weights as the asynchronous mixing).
2. x^R − avg = (W − J/n)^R (x^0 − avg), so R is the smallest number of rounds
   with ‖(W − J/n)^R‖_F < `consensus_tol`, at most `consensus_max_rounds`.
   Every peer computes the same R from the shared topology, without extra
   messages; this holds on any connected graph.
3. The first peer of `roles.peers` (the leader) then floods its model through
   the graph, losslessly. Every peer adopts it, so all peers end bit for bit on
   the same model, within `consensus_tol` of the exact average.
4. Peers whose data ended earlier wait; a peer without data in the phase joins
   when the first consensus message reaches it. A peer with data holds a
   virtual stream on its client from its first stream until its consensus
   ends, so the phase ends after the consensus.
5. A neighbour that sends nothing for `consensus_timeout_ms` is mixed without
   (its weight stays with the peer) and no longer waited for. If the leader's
   model does not arrive, the peer keeps its own model and reports
   `agreed: false`. A peer whose data ends after its neighbours finished
   without it adopts the leader's model on arrival and reports `late: true`
   and `late_batches` (the batches it trained meanwhile, whose training is
   discarded); every other `final` record has `late: false`.
6. Consensus rounds use the gossip uplink codec; the agree step is always
   float32.

Validation (Erlang, the apiServer and NerlDesigner / NerlWorld, shared golden
vectors in `src_erl/NerlnetApp/test/data/collab/consensus_golden.json`): an
unknown mode, `consensus_tol` outside (0, 1), `consensus_max_rounds` < 1 or
`consensus_timeout_ms` < 100 is an error, and so is `average` on a disconnected
graph ("topology.final_consensus average needs a connected graph: peer(s)
[p3,p4] cannot be reached from p1").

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

**Downlink compression** (`compression.downlink`, server → client):

| codec | payload | bytes (n weights) | notes |
|---|---|---|---|
| `none` | float32 global model | 4n | default |
| `float16` / `bfloat16` | 16-bit global model | 2n | every client gets the same rounded model |
| `delta_int8` | int8 of the change of the global model since the version the client holds | ≈ n (n + 4·⌈n/256⌉) | about 4x fewer downlink bytes than float32; clients hold the server's model bit for bit |

`delta_int8` works like this. The server keeps a downlink reference R, the
model every in-sync client holds. When a round commits a new model G, the
server sends Q = int8(G + E − R) and applies the same reconstruction as the
clients, R := R + dequant(Q). E is the error feedback residual, E := G + E − R,
the part of the change the int8 step did not deliver; it goes out with the next
change (server-side error compensation, as in DoubleSqueeze, Tang et al. 2019).
From then on R is the global model: the server aggregates against it, the
strategies (momentum, Adam) and the server worker's model continue from it, and
the clients train from it. R stays within one quantization step of the
aggregated trajectory after any number of rounds, so drift does not build up.
The last residual (at most half an int8 step of the last change) is not sent:
the final model is R.

Version safety: a delta payload names the version it applies to, and the server
records the last version it sent to each client. A client holding that base
version (or the new version itself) gets the delta; every other client gets the
full float32 model: join acknowledgements are always full, and so is the model
for a client that missed rounds, rejoins after a drop or comes back after being
removed as a straggler. The full fallback is float32 rather than int8, because a
lossy full model would leave that client off R for the rest of the run. A
client that receives a delta for a base it does not hold (a lost `fl_global`)
does not apply it: it sends `fl_resync` and the server answers with the full
model. Unselected clients (client sampling, every `participation.unselected`
policy) still receive every global model, so they stay in sync; in buffered
rounds the clients several versions behind get full models the same way.

Hierarchical collaborations: each tier encodes for its own children. An
aggregator decodes the root's deltas on the root model it holds (also the base
of its uplink to the root) and re-encodes for its children against its own
reference, with its own residual, so every tier is exact with its children.

Exactness holds when the server and its clients use the same model type (the
usual case: every worker of a collaboration runs the same model) and the same
tensor backend (native library or pure Erlang fallback, which give the same
results). Devices older than 1.7.4 cannot decode downlink deltas; run the same
release everywhere. Bytes per round are reported (`bytes_up`, `bytes_down`,
each receiver counted with the payload it got); with `delta_int8` the round
record also carries `downlink_full`, the number of receivers that got a full
model instead of the delta (late joins, resyncs). Decoders only look at the
payload, so a server decodes every uplink codec. Example:
`"compression": {"uplink": "delta_int8", "downlink": "delta_int8"}` sends int8
changes both ways (about 4x fewer bytes than float32 models in each direction;
in the FedAvg example, 3.9x fewer downlink bytes with the same loss curve to
about 1e-4).

**Streaming aggregation**: with the linear strategies (`fedavg`, `fedprox`,
`fedavgm`, `fedadam`, `fedyogi`, `fedadagrad`) the server adds every update to
a native double precision accumulator when it arrives and keeps only its
metadata, so its memory is O(model) whatever the number of clients. int8 and
sparse deltas are added without being expanded to dense tensors; the
accumulator returns update norms for the round report. Central DP clips each
delta before adding it. Robust strategies (`median`, `trimmed_mean`, `krum`,
`multi_krum`) need every update and keep them until the round closes, in their
wire type (4 bytes per weight for float32 updates). Their kernels are column
blocked: they read the stored updates in place, a block of coordinates at a
time (about 64 KiB of doubles), so closing a round adds only the result and
O(N²) for the Krum distance matrix, never a double precision copy of every
update. 100 float32 updates of a 1M weight model: 400 MB of stored updates and
about 4 MB more when the round closes (1.7.3 and earlier: 1.2 GB). Krum still
costs O(N² · weights) time.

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

The robust kernels (`coord_median_nif`, `trimmed_mean_nif`,
`pairwise_sq_dist_nif`) give the median and the trimmed mean bit for bit as in
1.7.3. Krum distances are accumulated without fused multiply-add, so they are
identical on every compiler and CPU and equal to the pure Erlang fallback (which
is column blocked too, 4096 coordinates per block). A NaN or Inf distance
raises `{nerltensor_error, Msg}`; non-finite updates are rejected before
aggregation, so this is only a safety net. There is nothing to configure: the
block size follows from the number of updates. Peak extra memory of one kernel
call (float32, 1M weights): 76 / 140 / 268 / 524 MB for 8 / 16 / 32 / 64
updates in 1.7.3, about 4 MB for any number of updates now (`cmake --build
<build> --target nerltensor_robust_bench`).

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
 "mean_loss": 0.41, "global_loss": 0.52, "global_accuracy": 0.81,
 "client_loss": {"w1": 0.38, "w2": 0.44}, "closed_by": "complete", "skipped": false}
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
* `global_accuracy` — the accuracy of the same forward pass whose loss gives
  `global_loss` (the first batch each client trains on a new global model,
  before the optimizer step), averaged by the server weighted by samples;
  hierarchical aggregators forward their children's weighted accuracy. Present
  only for classification models (a regression model, or a round where no
  client reported one, has no key). No extra forward pass: the backend keeps
  the outputs of the reported loss and the client asks for the accuracy only on
  the first batch of each global model. libtorch: argmax of the outputs against
  class indices or one-hot / probability rows (`cross_entropy`, `nll`,
  `kl_div`, and `mse`, `l1`, `huber`, `smooth_l1` on one-hot labels); `bce` /
  `bce_logits`: one binary decision per output (threshold 0.5 on probabilities,
  0 on logits). Labels that do not fit (continuous targets, out-of-range
  classes) mean "not a classification" and nothing is reported. ONNX Runtime:
  argmax, with training artifacts whose training model also outputs the
  predictions; `src_py/onnxTools/generate_training_artifacts.py` adds them by
  default (`--no-predictions-output` writes the old loss-only model; older
  artifacts keep working without accuracy). Exact under the same condition as
  `global_loss`. Native API: `train_accuracy_nif(ModelId) -> float() |
  undefined | {error, Reason}`.
* `closed_by` — `complete`, `deadline` or `phase_end` (buffered mode:
  `buffer_full`, `complete`, `deadline`, `phase_end`); skipped rounds carry
  `skip_reason`. Strategy details when present: `pseudo_gradient_norm` (server
  optimizers), `fallback` and `selected` (Krum), `trimmed_per_side`.

In [buffered mode](#buffered-asynchronous-aggregation) every aggregation sends
a record: `round` is the aggregation index, `version` the new model version,
and the record adds (absent from synchronous records):

```json
{"mode": "buffered", "buffer_size": 2, "buffered_updates": 3, "staleness_mean": 0.67,
 "staleness_max": 1, "dropped_stale": 0, "closed_by": "buffer_full", "stragglers": []}
```

* `buffered_updates` — updates aggregated (each update of a fast client
  counts, while `participants` lists every client once).
* `staleness_mean`, `staleness_max` — staleness of the aggregated updates.
* `dropped_stale` — updates dropped as too stale since the previous aggregation.

In the apiServer `Stats`:

* `get_fl_rounds_df()` — one row per round: duration, participants,
  stragglers, participation rate, samples, bytes, update norms, skipped,
  `mean_loss`, `global_loss`, `global_accuracy`, `client_loss`, `closed_by`, `pseudo_gradient_norm`,
  and for buffered mode `mode`, `buffer_size`, `buffered_updates`,
  `staleness_mean`, `staleness_max`, `dropped_stale` (empty for synchronous
  rounds).
* `get_fl_communication_cost()` — bytes up/down per round and cumulative.
* `get_fl_participation()` — per round and worker: participated / straggler.
* `get_partition_histograms_df()` — label histogram per source.
* `get_gossip_mixes_df(collaboration=None, kind=None)` and
  `get_gossip_consensus(collaboration=None, plot=False)` — gossip mixes and
  consensus distance (below); `ExperimentFlow.get_gossip_mixes_df()` covers
  every phase.

Worker statistics add `fl_bytes_sent`, `fl_bytes_received`,
`fl_messages_sent`, `fl_messages_received` and `batches_buffered`.

**Gossip mixes.** Every mix of a gossip peer is reported to the apiServer
(`/gossipMix`, transport class `fl`):

```json
{"collaboration": "gossipRing", "peer": "p1", "kind": "mix", "step": 40, "mix": 2,
 "t_us": 0, "neighbours": ["p2", "p4"], "mixed": ["p2"], "silent": ["p4"], "num_mixed": 1,
 "consensus_distance": 0.12, "final_consensus": "none"}
```

* `mixed` — the neighbours whose model arrived since the last mix and were
  mixed in; `silent` — those that sent nothing (their weight stays with the
  peer).
* `consensus_distance` = ‖x_i − mean_j x_j‖₂, the L2 distance between the
  peer's model before the mix and the plain average of the neighbour models it
  mixed (`null` when nothing arrived). It costs one weighted sum and one
  distance per mix and is 0 exactly when the peer agrees with its
  neighbourhood.
* `kind` — `mix` (asynchronous mix while training), `consensus` (a round of
  the final consensus, with `round` and `rounds`) or `final` (end of a peer's
  final consensus, with `rounds`, `agreed`, `leader`, `timeouts`, `late`,
  `late_batches`).

NerlWorld's Federated results tab shows a gossip section (peers, mixes,
neighbours mixed, the last consensus distance, final consensus agreement, and
consensus distance charts), and the bridge writes
`phaseN_<name>_gossip_mixes.csv`.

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
| `nerlFedBuffer` | Buffered aggregation (`round.mode: buffered`): staleness weights, the delta accumulator, merging the updates of a fast client, aggregation through the strategy's `aggregate_mean/4`. Driven by the buffered clauses of `nerlFedServer`. |
| `nerlFedClient` | Client protocol (pure functions over `#fl_client{}`), run inside the worker. |
| `nerlFedStrategy` + `nerlFedStratAvg` / `nerlFedStratOpt` / `nerlFedStratRobust` | Strategy behaviour and implementations. |
| `nerlFedTensor` | Tensor math: `nerlTensorNIF` when loaded, an equivalent pure Erlang fallback otherwise. |
| `nerlFedPayload`, `nerlFedPrivacy`, `nerlFedModel` | Payload encoding (full/delta/quantized), DP stages, backend independent weights access. |
| `nerlFedPeer`, `nerlFedFusion` | Gossip (mix reports, final consensus) and fusion worker controllers. |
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
{fl_resync, Sid, Client, HeldVersion}                                   % downlink delta of a base not held: send the full model
{fl_gossip, Token, Peer, Step, Payload}                                 % gossip
{fl_gossip_consensus, Token, Peer, Round, Payload}                      % gossip final consensus round
{fl_gossip_agree, Token, Leader, Sender, Payload}                       % the leader's model, flooded (lossless)
{fl_fusion, Token, Member, SourceName, BatchID, Prediction}             % fusion
{fl_fusion, Token, Member, eos}

Payload = {full, NT} | {delta, NT} | {quant, WireType, {full | delta, Q}}
          | {based, BaseVersion, Payload}                               % downlink delta_int8: applies to BaseVersion only
          Q = NT (float16 / bfloat16) | {Scales, Data, Dims, ChunkSize} (int8)
            | {Indices, Values, Dims} (sparse: uint32 LE indices, float32 LE values)
```

In buffered mode the messages are the same: `fl_update` always carries a delta,
its `BaseVersion` is the newest global version the client holds and its `Round`
is ignored; `fl_global` goes to the clients whose updates were aggregated.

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
* Buffered mode uses the same states: `collecting` keeps one open buffer
  (no cohort, nobody waits), every accepted update may close it
  (`buffer_full`, or `complete` when every active client sent its final
  update), and the deadline closes it with ≥ `min_clients` clients or a final
  update.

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
* Buffered aggregation has no concurrency limit (every active client trains at
  once; FedBuff's sampling of the clients that train concurrently is not
  implemented), supports the federated paradigm and the linear strategies only,
  and accepts full-model updates only of the current version (buffered clients
  always send deltas).
* Secure aggregation is not implemented; the transport is plain HTTP inside
  the Nerlnet network.
* Gossip final consensus: rounds wait for the slowest neighbour, up to
  `consensus_timeout_ms`. Peers should end their data within that time of each
  other: a peer that ends later finds the consensus already done and adopts
  the agreed model without the training it did meanwhile (its `final` record
  says `late: true` with `late_batches`, the batches discarded, and a warning
  is logged; its neighbours' records count the `timeouts`); a stream that starts
  after its peer joined the consensus is trained after it, so that peer's final
  model differs. Lossy gossip codecs (`bfloat16`, `int8`) add their rounding to
  the averaging rounds (the agreed model is still identical on every peer).

Roadmap:

* Split learning, federated distillation (logit sharing), secure aggregation
  (SecAgg), privacy accounting.
