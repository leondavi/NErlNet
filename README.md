<div align="center">

<img alt="Nerlnet" src="src_rs/assets/nerlnet_logo_card.png" width="190">

### Distributed machine learning on the edge

Federated and distributed training on real devices — designed, run and measured from one place.

[![CI](https://github.com/leondavi/NErlNet/actions/workflows/pr.yml/badge.svg?branch=master)](https://github.com/leondavi/NErlNet/actions/workflows/pr.yml)
[![License: GPL-3.0](https://img.shields.io/badge/license-GPL--3.0-blue.svg)](LICENSE)
[![Version](https://img.shields.io/badge/version-1.7.1-crimson.svg)](docs/CHANGELOG.md)
![Platforms](https://img.shields.io/badge/platforms-Linux%20%7C%20macOS-555.svg)
![Erlang/OTP](https://img.shields.io/badge/Erlang%2FOTP-28-A90533.svg?logo=erlang&logoColor=white)
![Backends](https://img.shields.io/badge/backends-libtorch%20%7C%20ONNX%20Runtime-EE4C2C.svg)
[![Website](https://img.shields.io/badge/website-leondavi.github.io%2FNErlNet-A90533.svg)](https://leondavi.github.io/NErlNet/)
[![Cite](https://img.shields.io/badge/cite-CITATION.cff-1f6feb.svg)](CITATION.cff)
[![Discord](https://img.shields.io/badge/Discord-join-5865F2.svg?logo=discord&logoColor=white)](https://discord.gg/xwBTbzER)
[![Hugging Face](https://img.shields.io/badge/Hugging%20Face-Nerlnet-FFD21E.svg?logo=huggingface&logoColor=000)](https://huggingface.co/Nerlnet)

[Website](https://leondavi.github.io/NErlNet/) · [Quick start](#quick-start) · [Features](#features) · [Documentation](#documentation) · [Examples](examples/) · [Install guide](docs/Install.md) · [Changelog](docs/CHANGELOG.md)

<img src="docs/assets/nerlnet-demo.gif" alt="Nerlnet in motion: a sensor streams into a source, an FP16 NerlTensor batch travels to a libtorch / ONNX Runtime worker, which turns it into predictions" width="800">

</div>

## What is Nerlnet?

Nerlnet is an open-source framework for **researching and deploying distributed machine
learning on IoT and edge devices**. You describe a cluster — devices, data sources, routers,
clients and the neural-network workers they host — and Nerlnet deploys it on one machine or many,
streams data through it, trains and predicts on every worker, and reports what happened: loss,
accuracy, messages, throughput and drops, per worker and per link.

The communication layer is written in **Erlang/OTP** (every entity is an HTTP server on
[Cowboy](https://github.com/ninenines/cowboy)), the workers run **libtorch** or **ONNX Runtime**
through native NIFs, and experiments are driven from **Python**, **Jupyter** or the
**NerlWorld** desktop app.

## Why Nerlnet?

- **Real devices, not only simulation.** The same experiment files run on a laptop
  (`127.0.0.1`), a lab of edge devices or cloud VMs — move entities between devices, nothing
  else changes.
- **Measure the network, not just the model.** Per-link statistics, network emulation
  (latency, jitter, bandwidth, loss) and quantized wire formats make communication a first-class
  experimental variable.
- **Federated learning built in.** Strategies, privacy, compression, topologies and non-IID
  partitioning are declared in JSON and wired automatically.
- **From design to results without glue code.** NerlDesigner builds and validates the cluster,
  NerlWorld runs it and compares results, the Python API exposes every statistic.
- **Installs per user.** No `sudo`, no system directories — `./NerlnetInstall.sh` and
  `nerlnet doctor`.

## Features

<table>
<tr>
<td width="50%" valign="top">

**Distributed & federated learning**<br>
FedAvg, FedProx, FedAvgM, FedAdam / FedYogi / FedAdagrad, robust aggregation (median, trimmed
mean, Krum, Multi-Krum); federated, hierarchical, gossip and fusion paradigms; local / central
differential privacy; compressed updates; Dirichlet and shard non-IID partitioning.

</td>
<td width="50%" valign="top">

**Two inference & training backends**<br>
libtorch workers (layer-spec DSL incl. conv, LSTM/GRU, attention, transformers, or TorchScript
files) on CPU, CUDA and Apple MPS; ONNX Runtime workers on CPU, CoreML and CUDA, with
on-device training on training builds.

</td>
</tr>
<tr>
<td valign="top">

**Real sensors & data streams**<br>
CSV sources with round-robin / broadcast / random policies, or live sensors — cameras, robots,
any producer — over TCP, UDP, HTTP, an in-process C plugin API or the Python SDK.

</td>
<td valign="top">

**Quantized wire formats**<br>
NerlTensors in `float32`, `float16`, `bfloat16`, `uint8` and `int8`; sources can transmit FP16
while sensors produce FP32, and workers adapt with `model_dtype`.

</td>
</tr>
<tr>
<td valign="top">

**Network emulation & transport**<br>
Per-link latency, jitter, bandwidth, loss and queue limits in the connection map; framed,
compressed, ordered transport with per-class retries and live link statistics.

</td>
<td valign="top">

**Desktop apps, Python & Jupyter**<br>
**NerlDesigner** designs and validates clusters; **NerlWorld** brings them up locally or over
SSH, monitors them live and compares results; the Python `ApiServer` and Jupyter notebooks give
full programmatic control.

</td>
</tr>
</table>

## Architecture

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/nerlnet-architecture-dark.svg">
  <img alt="Nerlnet architecture: NerlDesigner writes the dc, conn and exp JSON files. NerlWorld, the experiment runner, opens them as a workspace, prepares runs (variants, sweeps, doctor), starts the devices locally or over SSH, discovers Nerlnet hosts on the LAN, monitors the cluster live and compares and exports results; it drives the mainServer through its API endpoint, as Jupyter notebooks can. In the cluster, four routers (router_1 to router_4, each on its own device) form a ring from conn_*.json: the mainServer is attached to router_1, sources (source_1 to source_3) and clients (client_1 to client_3) to router_2, router_3 and router_4, and every message travels router to router, each hop chosen by the router policy (shortest path or equal-cost multipath, link costs, failover), for example from source_1 through router_2 and router_3 to client_2. Sources stream NerlTensor batches using C++ drivers through the source NIF. In each client, workers are Erlang processes that call through the NIF bridge (nerlTorchNIF, nerlOnnxNIF) into the C++ libtorch or ONNX Runtime engine; the FedAvg clients worker_3 and worker_4 exchange weights with the FedAvg server worker fed_server. Loss values, predictions and statistics travel back through the routers to the mainServer and out through its API endpoint to NerlWorld." src="docs/assets/nerlnet-architecture-light.svg" width="100%">
</picture>

<sub><b>Legend:</b> dashed crimson: control (the main server orchestrates every entity). Solid teal: data batches (sources, routers, clients, workers). Dark: results (loss, predictions, statistics). Dotted teal: federated weight exchange. Gray: router links from <code>conn_*.json</code>. Every entity is an HTTP server, and messages between entities travel router to router, each hop chosen by the router policy, so data from <code>source_1</code> reaches <code>client_2</code> through <code>router_2</code> and <code>router_3</code>. Inside a client, each worker is an Erlang process (<code>gen_statem</code>) that calls through the NIF bridge (<code>nerlTorchNIF</code> / <code>nerlOnnxNIF</code>, native libraries loaded into the same Erlang VM) into the C++ engine built on libtorch or ONNX Runtime. NerlWorld drives the cluster through the main server's API endpoint (<code>apiServer</code>, a Python process with its own port on the main server's device); Jupyter notebooks can use the same endpoint.</sub>

An experiment is three JSON files:

| File | Describes |
|---|---|
| `dc_<name>.json` — distributed config | devices and their entities (main server, routers, sources, clients), the workers each client hosts, model definitions and collaborations |
| `conn_<name>.json` — connection map | which entity talks to which router, plus optional per-link network emulation |
| `exp_<name>.json` — experiment flow | the dataset, the phases (training / prediction) and which rows each source streams to which workers |

## Quick start

Linux or macOS, no `sudo` needed ([requirements](docs/Install.md#requirements)):

```bash
git clone --recurse-submodules https://github.com/leondavi/NErlNet.git && cd NErlNet
./NerlnetInstall.sh                 # per-user install into ~/.local, then builds Nerlnet
nerlnet doctor                      # verifies the toolchain, backends and build
```

<sub>`nerlnet` not found? Open a new terminal, or run `eval "$(~/.local/bin/nerlnet env)"`.</sub>

Run the [single-machine example](examples/local_single_machine) — a router, two sources and
four libtorch workers, all on `127.0.0.1`:

```bash
nerlnet run daemon start --device-ip 127.0.0.1      # = ./NerlnetRun.sh daemon start ...
nerlnet world examples/local_single_machine         # opens NerlWorld: press "Run experiment"
```

Prefer notebooks? `nerlnet jupyter` and open
`examples/local_single_machine/local_single_machine.ipynb`. When you are done:
`nerlnet run daemon stop`.

> If the installer reports missing system packages, it prints the exact command to install
> them (the only step that may need an administrator) and exits — run it, then run
> `./NerlnetInstall.sh` again. Options such as `--infra all` (add ONNX Runtime) and
> `--torch cu124` are in the [install guide](docs/Install.md).

## Desktop apps

<table>
<tr>
<td width="50%" align="center"><img src="docs/assets/nerldesigner-cluster.png" alt="NerlDesigner cluster canvas: one device at 127.0.0.1 with main server, API server, router, two sources, two clients and four workers"><br><b>NerlDesigner</b> — cluster canvas with live validation</td>
<td width="50%" align="center"><img src="docs/assets/nerlworld-overview.png" alt="NerlWorld setup step: experiment files loaded, dataset settings and a ready-to-run validation"><br><b>NerlWorld</b> — prepare, run, monitor and compare experiments</td>
</tr>
</table>

<details>
<summary><b>More screenshots</b></summary>

<table>
<tr>
<td width="50%" align="center"><img src="docs/assets/nerldesigner-worker.png" alt="NerlDesigner worker designer: a libtorch CNN layer graph with shape inference and parameter counts"><br>Worker designer — layer graph, shape inference, parameter counts</td>
<td width="50%" align="center"><img src="docs/assets/nerldesigner-experiment.png" alt="NerlDesigner experiment flow: data slices per phase and sources mapped to target workers"><br>Experiment flow — data slices and source → worker mapping</td>
</tr>
<tr>
<td colspan="2" align="center"><img src="docs/assets/nerlworld-network.png" alt="NerlWorld network map of the single-machine cluster with link status legend" width="70%"><br>NerlWorld network map — link status between entities</td>
</tr>
</table>

</details>

```bash
nerldesigner [project_dir]     # or ./NerlDesigner.sh
nerlworld [workspace_dir]      # or ./NerlWorld.sh
```

## Python API

The `ApiServer` (in `src_py/apiServer`) drives a running cluster from a script or notebook:

```python
from apiServer import ApiServer

api = ApiServer()
ex = "examples/local_single_machine"
api.initialization("local", f"{ex}/dc_local_1d_2s_2c_4w.json", f"{ex}/conn_local_1d_2s_2c_4w.json",
                   f"{ex}/exp_local_1d_2s_2c_4w.json", f"{ex}/data/local_blobs_5f_3c.csv")
api.send_jsons_to_devices()
train_stats, prediction_stats = api.run_all_experiment_phases()

train_stats.get_loss_ts(plot=True)                                   # loss per worker
_, cm = prediction_stats.get_confusion_matrices(plot=True)          # confusion matrices
prediction_stats.get_model_performence_stats(cm, show=True)          # accuracy, F1, ...
```

`api.help()` lists the API; `api.download_dataset(i)` fetches the Nerlnet datasets from
Hugging Face into `~/.cache/nerlnet/data`.

## Platforms & backends

| | Linux x86_64 | Linux aarch64 | macOS Apple Silicon | macOS Intel |
|---|:---:|:---:|:---:|:---:|
| Nerlnet runtime (Erlang/OTP 25+, 28 recommended) | Yes | Yes | Yes | Yes |
| libtorch workers | CPU · CUDA 11.8 / 12.1 / 12.4 | existing install (`--torch-root`) | CPU · MPS | CPU (libtorch 2.2.2) |
| ONNX Runtime workers | CPU · CUDA 12 / 13 · training build | CPU · training build | CPU · CoreML | CPU (1.23.2) |
| NerlDesigner / NerlWorld | Yes | Yes | Yes | Yes |

Default versions: libtorch 2.5.1, ONNX Runtime 1.32.0 (both pinned by SHA-256).

<details>
<summary><b>Federated strategies and options</b></summary>

| Strategy (`strategy.name`) | Kind |
|---|---|
| `fedavg` | weighted mean of client models (num_samples, uniform or label counts) |
| `fedprox` | FedAvg with the proximal term applied by the clients |
| `fedavgm`, `fedadam`, `fedyogi`, `fedadagrad` | server-side optimizers on the averaged update |
| `median`, `trimmed_mean`, `krum`, `multi_krum` | Byzantine-robust aggregation |

| Option | Values |
|---|---|
| Paradigm | `federated` (server + clients), `hierarchical` (edge aggregators), `gossip` (serverless peers on a topology), `fusion` (prediction fusion) |
| Privacy | `local` or `central` differential privacy (`clip_norm`, `noise_multiplier`) |
| Compression | `float16`, `bfloat16`, `int8`, `int8_stochastic`, `delta_int8`, `topk`, `randk` (uplink / downlink) |
| Participation | fraction, minimum clients, round deadline, seed |

Full reference: [docs/DistributedLearning.md](docs/DistributedLearning.md).

</details>

## Documentation

| Topic | Where |
|---|---|
| Installation, layout, upgrade, uninstall, troubleshooting | [docs/Install.md](docs/Install.md) |
| Federated & collaborative learning | [docs/DistributedLearning.md](docs/DistributedLearning.md) |
| libtorch workers: layer DSL, train params, devices | [src_cpp/torchBridge/Readme.md](src_cpp/torchBridge/Readme.md) |
| ONNX Runtime workers | [src_cpp/onnxBridge/README.md](src_cpp/onnxBridge/README.md) |
| Sources and live sensors | [src_cpp/source/README.md](src_cpp/source/README.md) |
| NerlDesigner & NerlWorld | [src_rs/README.md](src_rs/README.md) |
| Examples (single machine, federated, torch, ONNX, multi-device) | [examples/](examples/) |
| What changed in 1.7.0 | [docs/CHANGELOG.md](docs/CHANGELOG.md) |

<details>
<summary><b>Running Nerlnet on several devices</b></summary>

1. On **every** device: clone the same Nerlnet version, `./NerlnetInstall.sh`, `nerlnet doctor`.
2. Design the cluster with NerlDesigner: one device entry per machine (its IPv4 address) and the
   entities it hosts. Ports must be free on their device.
3. Start Nerlnet on each device: `nerlnet run daemon start` — the device finds itself in the
   distributed config through `config/subnets.nerlconfig` (network prefixes such as `192.168.`),
   or pass `--device-ip <its IPv4>`. `nerlnet run daemon enable` starts it at login / boot
   (launchd or a systemd user unit).
4. Run the experiment from NerlWorld (it can also start the devices over SSH) or the Python API
   on the apiServer machine.

All devices of a cluster must run Nerlnet 1.7 (mixed 1.6 / 1.7 clusters are not supported).

</details>

<details>
<summary><b>Coming from Nerlnet 1.6 or OpenNN workers?</b></summary>

- The system-wide link of earlier versions is gone and nothing needs `sudo` any more — see
  [migrating from 1.6](docs/Install.md#migrating-from-nerlnet-16-and-older) for the optional
  cleanup commands.
- **NerlPlanner is deprecated:** `./NerlnetPlanner.sh` opens NerlDesigner;
  `./NerlnetPlanner.sh --classic` keeps the classic planner for legacy OpenNN-format files.
- **OpenNN was removed.** Worker definitions written for it keep working: they are converted to
  libtorch models when the cluster starts. `python3 src_py/autogen/legacy_worker_converter.py
  convert-dc <dc.json> -o <dc_torch.json>` rewrites a distributed config with native torch
  entries.

</details>

## Use cases

- **Research:** federated / collaborative learning under real network conditions, robustness to
  stragglers and Byzantine clients, communication-efficient training (quantization,
  compression), non-IID data, edge-vs-cloud trade-offs.
- **Teaching:** a complete distributed-ML system students can run on one laptop and then spread
  over a classroom of devices.
- **Industry & IoT:** prototyping on-device learning for sensor fleets, cameras and robots;
  sizing links and devices before deployment.

## Citing Nerlnet

Academic researchers can use Nerlnet for free, provided they cite this repository:

```bibtex
@software{Leon_NErlNet,
  author  = {Leon, David and Ben-Shimol, Yehuda},
  title   = {{NErlNet}},
  version = {1.7.1},
  year    = {2026},
  url     = {https://github.com/leondavi/NErlNet}
}
```

GitHub's "Cite this repository" button uses [CITATION.cff](CITATION.cff).

## Contributing & community

Contributions are welcome — read [CONTRIBUTING.md](docs/CONTRIBUTING.md) and the
[Code of Conduct](docs/CODE_OF_CONDUCT.md). Run `nerlnet test` (or `./tests/NerlnetAllTests.sh`)
before opening a pull request.

[![Discord](https://img.shields.io/badge/Discord-chat-5865F2.svg?logo=discord&logoColor=white)](https://discord.gg/xwBTbzER)
[![LinkedIn](https://img.shields.io/badge/LinkedIn-Nerlnet-0077B5.svg?logo=linkedin&logoColor=white)](https://www.linkedin.com/company/nerlnet)
[![YouTube](https://img.shields.io/badge/YouTube-channel-FF0000.svg?logo=youtube&logoColor=white)](https://www.youtube.com/channel/UCnnWPPKiHioTBy7Zq5shrQw)
[![Hugging Face](https://img.shields.io/badge/Hugging%20Face-datasets-FFD21E.svg?logo=huggingface&logoColor=000)](https://huggingface.co/Nerlnet)
![Contributors](https://img.shields.io/github/contributors/leondavi/NErlNet)
![Issues](https://img.shields.io/github/issues/leondavi/NErlNet)

## Acknowledgements

Nerlnet is developed by **David Leon**, **Dr. Yehuda Ben-Shimol**, and the community of Nerlnet
open-source contributors.

### Supported by

Nerlnet is supported by cloud credits granted to the project.
We are grateful to both programs for supporting open-source research.

<table>
<tr>
<td align="center" width="50%" valign="top">
<a href="https://aws.amazon.com/"><img src="https://github.com/leondavi/NErlNet/assets/18975070/5fe285fd-43c9-4de8-a619-5ebaace33b29" height="64" alt="Amazon Web Services"></a><br><br>
<b>Amazon Web Services</b><br>
AWS credits from the <b>AWSOpen</b> program for open-source projects<br>
<sub>2025 – 2027</sub>
</td>
<td align="center" width="50%" valign="top">
<a href="https://azure.microsoft.com/"><img src="https://github.com/leondavi/NErlNet/assets/18975070/d3255b30-ae3b-46fd-a87f-6c1ec7ae231b" height="64" alt="Microsoft Azure"></a><br><br>
<b>Microsoft Azure</b><br>
Azure credits from Microsoft's <b>Azure credits for open-source projects</b> program<br>
<sub>2024 – 2025</sub>
</td>
</tr>
</table>

Built on [Erlang/OTP](https://www.erlang.org/), [Cowboy](https://github.com/ninenines/cowboy),
[Rebar3](https://github.com/erlang/rebar3), [LibTorch](https://docs.pytorch.org/cppdocs/index.html),
[ONNX Runtime](https://onnxruntime.ai/), [NIFPP](https://github.com/goertzenator/nifpp),
[Simple Cpp Logger](https://github.com/nadrino/simple-cpp-logger), [egui](https://github.com/emilk/egui)
and [Flask](https://flask.palletsprojects.com/).

## License

Nerlnet is released under the [GNU General Public License v3.0](LICENSE).
