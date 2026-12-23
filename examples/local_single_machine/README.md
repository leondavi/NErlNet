# Start here: Nerlnet on a single machine

The smallest complete Nerlnet experiment: every entity runs on this computer (`127.0.0.1`) and
trains small libtorch models on a synthetic 3-class dataset. Use it to check an installation,
to learn the experiment flow, and as a template for your own experiments.

```
                 ┌───────────────────── this computer (device "local", 127.0.0.1) ──────────────────────┐
 ApiServer ◄────►│ mainServer ── router_1 ─┬─ source_1 (round robin) ─┐                                 │
 (notebook /     │                         └─ source_2 (broadcast) ───┼─► client_1: worker_1, worker_2  │
  NerlWorld)     │                                                    └─► client_2: worker_3, worker_4  │
                 └──────────────────────────────────────────────────────────────────────────────────────┘
```

## What it demonstrates

* **Distributed configuration** (`dc_local_1d_2s_2c_4w.json`) - 1 device, main server + apiServer,
  1 router, 2 CSV sources, 2 clients with 2 workers each, all workers sharing one model entry.
* **Model without files** - a 5 → 32 → 16 → 3 MLP written in the layer-spec DSL
  (`torch_model_spec`, see [src_cpp/torchBridge/Readme.md](../../src_cpp/torchBridge/Readme.md)):
  `linear(in=5,out=32); relu(); linear(in=32,out=16); relu(); linear(in=16,out=3); log_softmax(dim=1)`
  with the `nll` loss and the Adam optimizer (learning rate 0.01, mini-batches of 50 samples).
* **Source policies** - `source_1` deals its batches round robin (`worker_1` and `worker_2` train
  on different batches), `source_2` broadcasts (`worker_3` and `worker_4` receive identical batches).
* **Experiment flow** (`exp_local_1d_2s_2c_4w.json`) - a training phase (rows 0-8999) and a
  prediction phase on held-out rows (9000-11999); every range is a whole number of batches.
* **Federated learning** (`fedavg/`) - FedAvg with 1 server worker (`fed_server`) and 3 client
  workers, one source per client, label-skewed (Dirichlet, α = 1.0) data.

| File | Purpose |
|------|---------|
| `dc_local_1d_2s_2c_4w.json` | distributed config (entities, ports, the torch model, training parameters) |
| `conn_local_1d_2s_2c_4w.json` | connection map (everything behind router `router_1`) |
| `exp_local_1d_2s_2c_4w.json` | experiment flow (training + prediction phases) |
| `fedavg/dc_local_fedavg_1d_3s_2c_4w.json` | the same cluster with a `collaborations` section: FedAvg, `fed_server` = server, `worker_1`-`worker_3` = clients |
| `fedavg/conn_…`, `fedavg/exp_…` | its connection map and experiment flow (Dirichlet partitioning) |
| `data/local_blobs_5f_3c.csv` | the dataset (12,000 rows, ~0.5 MB) |
| `generate_dataset.py` | re-creates the dataset (fixed seed; standard library only) |
| `nerlworld.json`, `fedavg/nerlworld.json` | NerlWorld workspace settings - open the folder and press Run |
| `local_single_machine.ipynb` | the same experiment from Jupyter, with plots |

**Dataset.** Three Gaussian blobs in 5 dimensions, one row per sample:
`f0,f1,f2,f3,f4,class_0,class_1,class_2` (one-hot label, no header row). The classes overlap a
little, so a good model reaches about 92-94 % accuracy - not a trivial 100 %.

## Run it

### 1. Install and build (once, no sudo)

```bash
./NerlnetInstall.sh          # per-user install: libtorch, Python venv, `nerlnet` command (see docs/Install.md)
nerlnet build            # Erlang application + native workers
nerlnet doctor               # checks the installation
```

### 2. Start Nerlnet as device `127.0.0.1`

The example's only device is `127.0.0.1`, so tell Nerlnet that this machine is that device:

```bash
./NerlnetRun.sh daemon start --device-ip 127.0.0.1    # background (logs: ./NerlnetRun.sh daemon logs -f)
# or, in a terminal of its own:
./NerlnetRun.sh release --device-ip 127.0.0.1
```

`--device-ip` (or the `NERLNET_DEVICE_IP` environment variable) overrides the usual
"which device am I" lookup, which matches this machine's addresses against
`config/subnets.nerlconfig` - no config file needs to be edited.

A running Nerlnet accepts several experiments in a row: sending new JSONs redeploys the
cluster (and releases the previous experiment's models), so there is no need to restart the
daemon between runs.

### 3. Run the experiment - pick one

* **NerlWorld** (GUI):

  ```bash
  ./NerlWorld.sh examples/local_single_machine           # FedAvg: examples/local_single_machine/fedavg
  ```

  The workspace opens with the files, the dataset and the device already set (device `local` is
  launched on *This machine* with `--device-ip 127.0.0.1`, so NerlWorld can also start/stop
  Nerlnet for you). Press
  **Run experiment**; follow the loss in *Monitor* and the accuracy in *Results*.

* **Jupyter**:

  ```bash
  nerlnet jupyter -d examples/local_single_machine   # then open local_single_machine.ipynb
  ```

  Run all cells; set `VARIANT = "fedavg"` in the first cell for the federated variant.

* **Your own Python script** - the ApiServer flow in short:

  ```python
  from apiServer import ApiServer
  api = ApiServer()
  ex = "examples/local_single_machine"
  api.initialization("local", f"{ex}/dc_local_1d_2s_2c_4w.json", f"{ex}/conn_local_1d_2s_2c_4w.json",
                     f"{ex}/exp_local_1d_2s_2c_4w.json", f"{ex}/data/local_blobs_5f_3c.csv")
  api.send_jsons_to_devices()
  train_stats, prediction_stats = api.run_all_experiment_phases()
  train_stats.get_loss_ts(plot=True)
  _, cm_per_worker = prediction_stats.get_confusion_matrices(plot=True)
  prediction_stats.get_model_performence_stats(cm_per_worker, show=True)
  ```

  `csvFilePath` in the experiment files is relative to their folder, so the scripts above pass the
  CSV explicitly. To store absolute paths in the files instead (no `csv_path` needed afterwards):
  `python3 examples/local_single_machine/generate_dataset.py --pin-paths`.

## Expected results

Measured on an Apple Silicon laptop (CPU workers, one thread each); both phases take a few seconds.

**Base example** - training loss (mean of the first / last 10 % of each worker's batches) and
accuracy on the 3,000 held-out samples:

| Worker | Source | Batches | Loss: first → last | Accuracy |
|--------|--------|---------|--------------------|----------|
| worker_1 | source_1, round robin | 60 | 0.92 → 0.24 | 91.5 % |
| worker_2 | source_1, round robin | 60 | 0.90 → 0.15 | 92.9 % |
| worker_3 | source_2, broadcast | 60 | 0.92 → 0.25 | 92.0 % |
| worker_4 | source_2, broadcast | 60 | 0.92 → 0.25 | 92.0 % |

`worker_3` and `worker_4` start from the same weights (`seed`) and receive the same batches, so
their curves and results are identical; `worker_1` and `worker_2` see different halves of
`source_1`'s rows.

**FedAvg** - 7 recorded rounds (`train_stats.get_fl_rounds_df()`), 3 participants per round until
the client with the least data runs out of batches. Label histogram per client
(`get_partition_histograms_df()`):

| Source → client | class_0 | class_1 | class_2 |
|-----------------|---------|---------|---------|
| source_1 → worker_1 | 1279 | 389 | 432 |
| source_2 → worker_2 | 1239 | 1117 | 1094 |
| source_3 → worker_3 | 484 | 1476 | 1440 |

The global model (prediction on the server worker `fed_server`) reaches 93.2 % accuracy, the clients
92.8-93.2 %, although every client trained on a skewed label mix.

Small differences between runs are normal (batch arrival order, thread timing).

## Adapt it

* **Your data** - put a numeric CSV (features first, then the label columns) somewhere and point
  `csvFilePath` to it; update `numOfFeatures`, `numOfLabels`, `headersNames`, the phase row ranges
  (`startingSample`, `numOfBatches`), and the model's `in=` / `out=` and `input_tensor_shape` /
  `labels_shape`. NerlDesigner (`./NerlDesigner.sh examples/local_single_machine`) edits all of
  it with validation.
* **Names** - entity names are yours to choose (`router_1`, `source_1`, `client_1`, `worker_1`
  here; `mainServer` and `apiServer` are fixed). A name starts with a lower-case letter, continues
  with letters, digits or `_`, and is unique in the cluster.
* **More workers** - add workers to a client's `workers` list (and to the `workers` table), then
  list them in a source piece of the experiment flow.
* **Other optimizers / losses** - `train_params.optimizer` (`sgd`, `adam`, `adamw`, `rmsprop`,
  `adagrad`, ...) and `train_params.loss`; see the train_params table in the torchBridge Readme.
* **Several machines** - give each machine a device with its real IPv4 and move entities between
  their `entities` lists; every port must be free on its device. Start each machine with
  `./NerlnetRun.sh daemon start --device-ip <its IPv4>`, or list your network prefix
  (e.g. `192.168.`) in `config/subnets.nerlconfig` and start it without `--device-ip`.
  All machines must run the same Nerlnet version (1.7 does not interoperate with 1.6).
* **Federated settings** - the `collaborations` section of `fedavg/dc_…` (strategy, local steps,
  participation, compression, privacy); see [docs/DistributedLearning.md](../../docs/DistributedLearning.md).

## Where Nerlnet tools look for experiment files

NerlDesigner, NerlWorld and the ApiServer (`showJsons()` / `setJsons()`) list every `dc_*.json`,
`conn_*.json`, `exp_*.json` (and `worker_*.json`) found under the **JSON directories** (searched
recursively; hidden folders, `results/` and `target/` are skipped):

1. `<repo>/inputJsonsFiles` and
2. `~/.nerlnet/json` (created the first time any tool runs) - a good place for your own files,

plus any directory you add. The list is stored in `~/.nerlnet/settings.json` and shared by all
the tools (set `NERLNET_USER_DIR` to keep it somewhere else):

```json
{ "json_dirs": ["/home/me/NErlNet/inputJsonsFiles", "/home/me/.nerlnet/json", "/home/me/NErlNet/examples/local_single_machine"] }
```

Earlier directories win when two of them hold a file with the same name; an empty or missing
list means the two defaults. From Python:

```python
api.add_json_dir("examples/local_single_machine")   # saved for every tool
api.showJsons()                                      # numbered per kind, grouped by directory
api.get_json_dirs(); api.remove_json_dir(path); api.refresh_jsons()
```

The older `config/jsonsDir.nerlconfig` still works: each directory it lists (one per line) is
appended to the list.
