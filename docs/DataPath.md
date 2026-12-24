# The data path: sources, workers and flow control

This page explains how training and prediction data moves through a Nerlnet cluster, what
limits its speed, and the settings that control it. The settings live in `nerlnetSettings`
of the distributed config (`dc_*.json`) unless a section says otherwise.

```
source ──(batch)──► router ──► client ──► worker ──► libtorch / ONNX Runtime NIF (dirty CPU scheduler)
   ▲                                         │
   └──────────── credits (flow control) ◄────┘  loss / prediction ──► client ──► main server
```

## Where the time goes

A source parses its part of the CSV once per phase (native parser, about 0.5 MB in 20 ms and
40 MB in 200 ms). Each batch then travels as a binary NerlTensor: it is never converted to
Erlang lists, and the worker NIF reads it in place. Encoding and decoding a 155 KB batch message
costs about 12 µs, and handing a batch to the NIF and getting the result back costs about 5-8 µs
on top of the NIF itself. So inside one node the Erlang side is well under 1 % of a batch. The
speed of an experiment is set by:

1. the **source frequency** (batches per second per worker),
2. the **worker** (the model and the CPU / GPU it runs on),
3. how **several workers on one node** share the CPU (see the torch backend README,
   "Threads with several workers").

## Source frequency

`frequency` (per source, or `nerlnetSettings.frequency`) is the number of batches a source sends
per second. With casting and several workers every (client, worker) send counts. Since 1.7.2 a
source keeps the frequency on a schedule (microsecond clock), so the rate it reports
(`actual_frequency` in the statistics) matches the configured one, for example 100.0 Hz for
100 Hz (it was 91 Hz) and 1000 Hz for 1000 Hz (it was 500 Hz). Above 2000 Hz the old code stopped
pacing at all.

A source never waits for the workers unless flow control is enabled. A worker that is busy
with a batch drops the batches that arrive in the meantime (counted as `batches_dropped_train` /
`batches_dropped_predict` in the worker statistics). Dropped training batches are lost data,
and dropped prediction batches leave the accuracy computed on a subset.

## Flow control (credits)

```json
"nerlnetSettings": {
  "flowControl": {"enabled": true, "initialCredits": 8, "creditBatch": 4, "creditWaitMs": 5000}
}
```

With flow control a source sends at most `initialCredits` batches to a client before that
client gives credits back. The client returns `creditBatch` credits every `creditBatch` batches
that its workers are **done** with: trained, predicted, dropped or failed. A CSV source without
credits waits up to `creditWaitMs` and then sends anyway (counted as `credit_timeouts`). A live
sensor stream drops the batch instead (`batches_dropped_no_credit`). A worker that has no
policy of its own (that is, not a federated client) keeps up to `initialCredits` batches that
arrive while it is busy, in training and in prediction, and processes them in order.

The result is an adaptive rate: the source runs at the configured frequency or at the speed
of the slowest worker of each client, whichever is lower, and no batch is lost. Measured on
`examples/local_single_machine` with a model that trains at about 450 batches/s and the
frequency set to 1000 or 5000 Hz: every batch was trained and predicted, and the sources slowed
down to 410-490 Hz. Without flow control, 58-67 % of the batches were dropped at 1000 Hz. Before 1.7.2
credits were returned when a client received a batch, not when the worker finished it, so
enabling flow control did not prevent drops.

**Recommendation.** Enable flow control for experiments with CSV sources, and set the frequency
to the highest rate you accept. Flow control is off by default (unchanged), which keeps the
behaviour of a live stream, where the newest data matters more than every batch.

## Shuffling each epoch

```json
"nerlnetSettings": {"shuffleEachEpoch": {"enabled": true, "seed": 42}}
```

With `epochs` > 1 a CSV source sends its batches again in each epoch. By default the order is
the same every time. With `shuffleEachEpoch` the sources of a training phase send their batches
in a new order every epoch. The order depends only on the seed, the source name and the epoch,
so a run can be reproduced, and every source and epoch gets its own order. The samples inside a
batch stay together (the torch train param `shuffle` shuffles inside a batch). Batch IDs still
count the sent positions. Prediction phases (one epoch) and live streams are not affected.

## Model checkpoints

Trained models can be saved on the devices and loaded again, from the ApiServer:

```python
api.save_models()                                  # every worker -> <runtime>/checkpoints/<experiment>/<worker>.pt
api.save_models(["worker_1"], directory="exp1")    # one worker  -> <runtime>/checkpoints/exp1/worker_1.pt
api.load_models(directory="exp1")                  # load the saved weights back (libtorch workers)
```

Each call returns a report: `{"request", "op", "dir", "results": {worker: {"ok": True, "path": ...}
| {"ok": False, "error": ...}}, "missing": [workers that did not answer within 120 s]}`. A worker
saves or loads between two batches: during a phase the request waits for the batch in progress.
Files are `<worker>.pt` for libtorch (TorchScript archive for `pt_path` models, `torch::save`
archive for layer-spec models) and `<worker>.onnx` for ONNX Runtime (an inference model with the
trained weights). Loading is supported by libtorch workers. Start an ONNX worker from the saved
`.onnx` with `model_path`. Optimizer state is not part of a checkpoint (the optimizer restarts).

To start the workers of a new experiment from saved weights, set the train param
`init_checkpoint` of the model to the saved file, for example `"init_checkpoint":
"exp1/worker_1.pt"`. A worker whose checkpoint cannot be read does not start.

**Where files may go.** Each device resolves the directory itself:

| `directory` | Files written to / read from |
|---|---|
| none | `<runtime>/checkpoints/<experiment name>` (ApiServer) or `<runtime>/checkpoints/default` |
| relative, e.g. `exp1/round3` | `<runtime>/checkpoints/exp1/round3` (letters, digits, `.`, `_`, `-`; no `..`) |
| absolute | only below the runtime root, the state directory, or a directory listed in `NERLNET_CHECKPOINT_DIRS` (`:`-separated, set by the owner of the device) |

Anything else (`..`, hidden components, other absolute paths) is refused, so a request can never
write or read outside the directories the owner of the device allowed. `/saveModels` and
`/loadModels` of the main server are control requests: with access control enabled
(docs/Discovery.md) they need the token, like `/restart`.

Main server API (used by the ApiServer): `POST /saveModels` and `POST /loadModels` with the JSON
body `{"request": <u32>, "workers": [names] | "all", "dir": "..."}`; the report is posted to the
ApiServer at `/modelsCheckpoint`.

## Between the ApiServer and the main server

- **Uploading source data** (`/updateCSV`): each source's CSV piece is compressed with zlib level 1
  by default (`NERLNET_CSV_ZLIB_LEVEL=0..9`, or `Transmitter(csv_zlib_level=)`; `6` was the default
  before 1.7.4 and suits links below about 1 MB/s). Every Nerlnet version decompresses any level.
  Sources are sent one at a time, in order, while the next piece is read and compressed in the
  background. 201 MB over 1 Gb/s: about 10 s in 1.7.3, under 2 s in 1.7.4.
- **Connections**: the ApiServer reuses one connection to the main server and opens a new one after
  4 s without requests, so a request never meets a connection the main server is closing for
  idleness. The ApiServer's receiver keeps the main server's connection open (HTTP keep-alive)
  instead of one TCP connection per message, which could use up the ports of a single host.
- **Delivery to the ApiServer**: every ack and results chunk is retried for up to 15 s (7 attempts,
  backoff 250 ms doubling up to 4 s) before it goes through the router, so an ApiServer that
  restarts or is briefly unreachable loses nothing. Retries carry the same `x-nerl-ack-seq`, so the
  ApiServer drops duplicates. Once the ApiServer is clearly gone, later messages are tried once
  until it answers again.
- **Busy main server**: while the sources are casting, `/clientsPhaseUpdate`, `/updateCSV` and a
  `/startCasting` that cannot run are answered `409 Busy: main server refused the request, <reason>`
  instead of being dropped. A phase update is still accepted after casting ends, even while a client
  has not reported the end of the phase: that is how a run whose client never answered is left.
- **A phase fails fast when its session goes away**: while a phase waits for the sources to finish,
  the ApiServer polls `GET /status` of the devices every 2 s and raises `NerlnetMainServerError`
  with the reason when the session ended or was reset, another session replaced it, or a device
  stopped answering for 60 s. Before, the phase waited forever.
- **Control messages** between entities (`clientIdle`, `sourceDone`, ...) are retried for about
  5.5 s instead of about 300 ms, so a short burst of failed connects no longer hangs a run.

## Workers and native code: limits to know

- **Dirty schedulers.** Train and predict calls run on the dirty CPU schedulers of the node
  (one per core by default), so a node trains at most as many batches at once as it has cores.
- **A stuck backend call cannot be cancelled.** When a batch gets no result within
  `workerBatchTimeoutMs`, the worker moves on in degraded mode, but the native call keeps its
  dirty scheduler until it returns. If as many calls are stuck as there are dirty CPU
  schedulers, every other native call of the node waits, including tensor encoding and
  aggregation for other workers. Restart the node after repeated `nif_timeouts`.
- **MPS / several workers per GPU.** See "MPS (Apple GPU) with several workers" in the torch
  backend README: one accelerator worker per node, and the CPU for small models.
