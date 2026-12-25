<div align="center">

<img alt="Nerlnet" src="src_rs/assets/nerlnet_logo_card.png" width="190">

### Distributed machine learning on the edge

Federated and distributed training on real devices, designed, run and measured from one place.

[![CI](https://github.com/leondavi/NErlNet/actions/workflows/pr.yml/badge.svg?branch=master)](https://github.com/leondavi/NErlNet/actions/workflows/pr.yml)
[![Release](https://img.shields.io/github/v/release/leondavi/NErlNet?label=release&color=A90533)](https://github.com/leondavi/NErlNet/releases)
[![License: GPL-3.0](https://img.shields.io/badge/license-GPL--3.0-blue.svg)](LICENSE)
![Platforms](https://img.shields.io/badge/platforms-Linux%20%7C%20macOS-555.svg)
![Backends](https://img.shields.io/badge/backends-libtorch%20%7C%20ONNX%20Runtime-EE4C2C.svg)
[![Website](https://img.shields.io/badge/website-leondavi.github.io%2FNErlNet-A90533.svg)](https://leondavi.github.io/NErlNet/)
[![Cite](https://img.shields.io/badge/cite-CITATION.cff-1f6feb.svg)](CITATION.cff)

[Website](https://leondavi.github.io/NErlNet/) ·
[Get started](https://leondavi.github.io/NErlNet/get-started.html) ·
[Wiki](https://github.com/leondavi/NErlNet/wiki) ·
[Quick start](#quick-start) ·
[Features](#features) ·
[Documentation](#documentation) ·
[Examples](examples/) ·
[Changelog](docs/CHANGELOG.md)

<img src="docs/assets/nerlnet-demo.gif" alt="Nerlnet in motion: a sensor streams into a source, an FP16 NerlTensor batch travels to a libtorch / ONNX Runtime worker, which turns it into predictions" width="800">

</div>

## What is Nerlnet?

Nerlnet is an open-source framework for **researching and deploying distributed machine learning
on IoT and edge devices**. You describe a cluster (devices, data sources, routers, clients and the
neural-network workers they host) and Nerlnet deploys it on one machine or many, streams data
through it, trains and predicts on every worker, and reports what happened: loss, accuracy,
messages, throughput and drops, per worker and per link.

The communication layer is written in **Erlang/OTP** (every entity is an HTTP server on
[Cowboy](https://github.com/ninenines/cowboy)), workers run **libtorch** or **ONNX Runtime** through
native NIFs, and experiments are driven from the **NerlWorld** desktop app, **Python** or **Jupyter**.

**Why researchers and engineers use it**

- **Real devices, not only simulation.** The same experiment files run on a laptop
  (`127.0.0.1`), a lab of edge devices or cloud VMs; move entities between devices and nothing else
  changes.
- **The network is part of the experiment.** Per-link statistics, network emulation (latency,
  jitter, bandwidth, loss, outages) and quantized wire formats make communication a first-class
  variable.
- **Federated learning built in.** Strategies, privacy, compression, topologies and non-IID
  partitioning are declared in JSON and wired automatically.
- **From design to results without glue code.** NerlDesigner builds and validates the cluster,
  NerlWorld runs it and compares results, and the Python API exposes every statistic.
- **Installs in one line, per user.** No system directories and no root for Nerlnet itself.

## Quick start

On **macOS, Ubuntu or Debian** ([requirements](docs/Install.md#requirements)):

```bash
curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash
```

The installer clones Nerlnet into `~/NErlNet`, detects your machine (Apple Silicon or Intel, NVIDIA
GPU and its CUDA driver, Jetson or Raspberry Pi, memory and disk) and recommends a setup, for
example libtorch with MPS and ONNX Runtime with CoreML on Apple Silicon. Everything installs under
`~/.local`; it then builds Nerlnet and runs `nerlnet doctor`. Add `| bash -s -- --yes` to accept
the recommendation without questions.

Then run the [single-machine example](examples/local_single_machine), which puts a router, two
sources and four libtorch workers on `127.0.0.1`:

```bash
cd ~/NErlNet
nerlnet run daemon start --device-ip 127.0.0.1    # start Nerlnet in the background
nerlnet world examples/local_single_machine       # open NerlWorld and press "Run experiment"
```

A running Nerlnet accepts one experiment after another and stays at the same memory from one to
the next (each session's entities, models and connections are freed when it ends);
`nerlnet run daemon stop` stops it cleanly in a few seconds, also in the middle of training.
Prefer notebooks? Run `nerlnet jupyter -d examples/local_single_machine` and open
`local_single_machine.ipynb`. The [Get started](https://leondavi.github.io/NErlNet/get-started.html)
page walks through the same steps with screenshots.

<details>
<summary>Install from a clone instead</summary>

```bash
git clone --recurse-submodules https://github.com/leondavi/NErlNet.git && cd NErlNet
./NerlnetInstall.sh        # the same guided installer (./NerlnetInstall.sh --yes accepts the recommendation)
nerlnet doctor             # checks the toolchain, the backends and the build
```

`nerlnet build` (or `./NerlnetInstall.sh build`) rebuilds the native libraries later. If `nerlnet`
is not found, open a new terminal or run `eval "$(~/.local/bin/nerlnet env)"`.

Missing system packages (compiler, CMake, Erlang, Python) are installed with Homebrew on macOS.
On Debian and Ubuntu the installer shows the exact `sudo apt-get install ...` command and runs it
only after you confirm; without a terminal it prints the command and exits with code 2.
See [docs/Install.md](docs/Install.md) for every option.
</details>

## Features

<table>
<tr>
<td width="50%" valign="top">

**Distributed and federated learning**<br>
FedAvg, FedProx, FedAvgM, FedAdam / FedYogi / FedAdagrad and robust aggregation (median, trimmed
mean, Krum, Multi-Krum); synchronous rounds or buffered asynchronous aggregation (FedBuff);
federated, hierarchical, gossip (with an optional exact final consensus) and fusion paradigms;
local or central differential privacy; compressed updates in both directions; per-round global
loss and accuracy; Dirichlet and shard non-IID partitioning.

</td>
<td width="50%" valign="top">

**Two inference and training backends**<br>
libtorch workers (layer DSL with convolutions, LSTM/GRU, attention and transformers, or
TorchScript files) on CPU, CUDA and Apple MPS; ONNX Runtime workers on CPU, CoreML and CUDA, with
on-device training on training builds.

</td>
</tr>
<tr>
<td valign="top">

**Real sensors and data streams**<br>
CSV sources with round-robin, broadcast or random policies, or live sensors (cameras, robots,
any producer) over TCP, UDP, HTTP, an in-process C plugin API or the Python SDK.

</td>
<td valign="top">

**Quantized wire formats**<br>
NerlTensors in `float32`, `float16`, `bfloat16`, `uint8` and `int8`: a source can transmit FP16
while its sensor produces FP32, and workers adapt with `model_dtype`.

</td>
</tr>
<tr>
<td valign="top">

**Transport, routing and network emulation**<br>
Ordered transport with per-class priorities and retries; router policies (shortest path, equal-cost
multipath, link costs, static routes, quality of service, failover); per-link latency, jitter,
bandwidth, loss and outages; live link statistics.

</td>
<td valign="top">

**Desktop apps, Python and Jupyter**<br>
**NerlDesigner** designs and validates clusters (a plain New cluster wizard, the FL wizard, bundled
examples kept read-only); **NerlWorld** finds Nerlnet hosts on the LAN,
brings clusters up locally or over SSH, runs sweeps, monitors them live and compares results. It
can also keep the main server on another computer over SSH, and a run keeps going if the
connection drops. The Python `ApiServer` and Jupyter notebooks give full programmatic control.

</td>
</tr>
</table>

## Architecture

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/nerlnet-architecture-dark.svg">
  <img alt="Nerlnet architecture: NerlDesigner writes the dc, conn and exp JSON files. NerlWorld, the experiment runner, opens them as a workspace, prepares runs (variants, sweeps, doctor), starts the devices locally or over SSH, discovers Nerlnet hosts on the LAN, monitors the cluster live and compares and exports results; it drives the mainServer through its API endpoint, as Jupyter notebooks can. In the cluster, four routers (router_1 to router_4, each on its own device) form a ring from conn_*.json: the mainServer is attached to router_1, sources (source_1 to source_3) and clients (client_1 to client_3) to router_2, router_3 and router_4, and every message travels router to router, each hop chosen by the router policy (shortest path or equal-cost multipath, link costs, failover), for example from source_1 through router_2 and router_3 to client_2. Sources stream NerlTensor batches using C++ drivers through the source NIF. In each client, workers are Erlang processes that call through the NIF bridge (nerlTorchNIF, nerlOnnxNIF) into the C++ libtorch or ONNX Runtime engine; the FedAvg clients worker_3 and worker_4 exchange weights with the FedAvg server worker fed_server. Loss values, predictions and statistics travel back through the routers to the mainServer and out through its API endpoint to NerlWorld." src="docs/assets/nerlnet-architecture-light.svg" width="100%">
</picture>

<sub><b>Legend:</b> dashed crimson: control (the main server orchestrates every entity). Solid teal: data batches (sources, routers, clients, workers). Dark: results (loss, predictions, statistics). Dotted teal: federated weight exchange. Gray: router links from <code>conn_*.json</code>. Every entity is an HTTP server, and messages between entities travel router to router, each hop chosen by the router policy, so data from <code>source_1</code> reaches <code>client_2</code> through <code>router_2</code> and <code>router_3</code>. Inside a client, each worker is an Erlang process (<code>gen_statem</code>) that calls through the NIF bridge (<code>nerlTorchNIF</code> / <code>nerlOnnxNIF</code>, native libraries loaded into the same Erlang VM) into the C++ engine built on libtorch or ONNX Runtime. NerlWorld drives the cluster through the main server's API endpoint (<code>apiServer</code>, a Python process with its own port on the main server's device); Jupyter notebooks can use the same endpoint.</sub>

An experiment is described by three JSON files:

| File | Describes |
|---|---|
| `dc_<name>.json`: distributed config | devices and their entities (the main server with its API endpoint, routers, sources, clients), the workers each client hosts, model definitions and collaborations |
| `conn_<name>.json`: connection map | which entity talks to which router, per-link network emulation and routing options |
| `exp_<name>.json`: experiment flow | the dataset, the phases (training and prediction) and which rows each source streams to which workers |

## Desktop apps

<table>
<tr>
<td width="50%" align="center"><img src="docs/assets/nerldesigner-cluster.png" alt="NerlDesigner cluster canvas with the routing_ring example: one device at 127.0.0.1 with the main server and its API endpoint, four routers on a ring, source_1, and client_1 and client_2 hosting worker_1 to worker_4, each sphere with its name inside"><br><b>NerlDesigner</b>: cluster canvas with live validation</td>
<td width="50%" align="center"><img src="docs/assets/nerlworld-overview.png" alt="NerlWorld Setup step with the single-machine example: experiment files loaded, dataset settings and a ready-to-run validation"><br><b>NerlWorld</b>: prepare, run, monitor and compare experiments</td>
</tr>
</table>

<details>
<summary><b>More screenshots</b></summary>

<table>
<tr>
<td width="50%" align="center"><img src="docs/assets/nerldesigner-worker.png" alt="NerlDesigner worker designer: a libtorch CNN layer graph with shape inference and parameter counts"><br>Worker designer: layer graph, shape inference, parameter counts</td>
<td width="50%" align="center"><img src="docs/assets/nerldesigner-experiment.png" alt="NerlDesigner experiment flow: data slices per phase and sources mapped to target workers"><br>Experiment flow: data slices and source-to-worker mapping</td>
</tr>
<tr>
<td colspan="2" align="center"><img src="docs/assets/nerlworld-network.png" alt="NerlWorld network map after a real run of the routing_ring example: the main server, four routers on a ring, source_1, client_1 and client_2 with their workers, each sphere with its name inside, and the per-link message and byte counters" width="70%"><br>NerlWorld network map: per-link counters of a run</td>
</tr>
</table>

</details>

```bash
nerlnet designer [project_dir]     # NerlDesigner (or ./NerlDesigner.sh)
nerlnet world [workspace_dir]      # NerlWorld (or ./NerlWorld.sh)
```

Step-by-step guides: [NerlDesigner](https://leondavi.github.io/NErlNet/nerldesigner.html) and
[NerlWorld](https://leondavi.github.io/NErlNet/nerlworld.html).

## Python API

The `ApiServer` (in `src_py/apiServer`) drives a running cluster from a script or a notebook:

```python
from apiServer import ApiServer

api = ApiServer()
ex = "examples/local_single_machine"
api.initialization("local", f"{ex}/dc_local_1d_2s_2c_4w.json", f"{ex}/conn_local_1d_2s_2c_4w.json",
                   f"{ex}/exp_local_1d_2s_2c_4w.json", f"{ex}/data/local_blobs_5f_3c.csv")
api.send_jsons_to_devices()
train_stats, prediction_stats = api.run_all_experiment_phases()

train_stats.get_loss_ts(plot=True)                               # loss per worker
_, cm = prediction_stats.get_confusion_matrices(plot=True)      # confusion matrices
prediction_stats.get_model_performence_stats(cm, show=True)      # accuracy, F1, ...
```

`api.help()` lists the whole API, and `api.download_dataset(i)` fetches the Nerlnet datasets from
Hugging Face into `~/.cache/nerlnet/data`.

## Platforms and backends

| | Linux x86_64 | Linux aarch64 | macOS Apple Silicon | macOS Intel |
|---|:---:|:---:|:---:|:---:|
| Nerlnet runtime (Erlang/OTP 25+, 28 recommended) | Yes | Yes | Yes | Yes |
| libtorch workers | CPU, CUDA 11.8 / 12.1 / 12.4 | existing install (`--torch-root`) | CPU, MPS | CPU (libtorch 2.2.2) |
| ONNX Runtime workers | CPU, CUDA 12 / 13, training build | CPU, training build | CPU, CoreML | CPU (1.23.2) |
| NerlDesigner and NerlWorld | Yes | Yes | Yes | Yes |

Default versions: libtorch 2.5.1 and ONNX Runtime 1.32.0, both pinned by SHA-256.

<details>
<summary><b>Federated strategies and options</b></summary>

| Strategy (`strategy.name`) | Kind |
|---|---|
| `fedavg` | weighted mean of client models (number of samples, uniform or label counts) |
| `fedprox` | FedAvg with a proximal term applied by the clients |
| `fedavgm`, `fedadam`, `fedyogi`, `fedadagrad` | server-side optimizers on the averaged update |
| `median`, `trimmed_mean`, `krum`, `multi_krum` | Byzantine-robust aggregation |

| Option | Values |
|---|---|
| Paradigm | `federated` (server and clients), `hierarchical` (edge aggregators), `gossip` (serverless peers on a topology, optional `final_consensus: average`), `fusion` (prediction fusion) |
| Round mode | `sync` rounds, or `buffered` asynchronous aggregation (FedBuff: `buffer_size`, staleness weighting, `max_staleness`) |
| Privacy | `local` or `central` differential privacy (`clip_norm`, `noise_multiplier`) |
| Compression | uplink `float16`, `bfloat16`, `int8`, `int8_stochastic`, `delta_int8`, `topk`, `randk`; downlink `float16`, `bfloat16`, `delta_int8` (exact on the clients) |
| Participation | fraction, minimum clients, round deadline, seed |

Full reference: [docs/DistributedLearning.md](docs/DistributedLearning.md).

</details>

## Documentation

| Topic | Where |
|---|---|
| Guides, concepts and reference | [Wiki](https://github.com/leondavi/NErlNet/wiki) |
| Install, first experiment, app guides | [Website](https://leondavi.github.io/NErlNet/) |
| Installation, layout, upgrade, uninstall, troubleshooting | [docs/Install.md](docs/Install.md) |
| Federated and collaborative learning | [docs/DistributedLearning.md](docs/DistributedLearning.md) |
| Router policies and routing options | [docs/Routing.md](docs/Routing.md) |
| LAN discovery, sessions and securing a cluster | [docs/Discovery.md](docs/Discovery.md) |
| Main server on another computer (NerlWorld over SSH) | [docs/RemoteController.md](docs/RemoteController.md) |
| Data path: pacing, flow control, shuffle, model checkpoints | [docs/DataPath.md](docs/DataPath.md) |
| Interactive state machines of the entities | [State machines](https://leondavi.github.io/NErlNet/state-machines.html) |
| libtorch workers: layer DSL, training parameters, devices | [src_cpp/torchBridge/Readme.md](src_cpp/torchBridge/Readme.md) |
| ONNX Runtime workers | [src_cpp/onnxBridge/README.md](src_cpp/onnxBridge/README.md) |
| Sources and live sensors | [src_cpp/source/README.md](src_cpp/source/README.md) |
| NerlDesigner and NerlWorld | [src_rs/README.md](src_rs/README.md) |
| Examples (single machine, federated, routing, torch, ONNX, multi-device) | [examples/](examples/) |
| Release notes | [docs/CHANGELOG.md](docs/CHANGELOG.md) |

<details>
<summary><b>Running Nerlnet on several devices</b></summary>

1. On every device, install the same Nerlnet version
   (`curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash -s -- --version vX.Y.Z`, or clone
   and run `./NerlnetInstall.sh`), then `nerlnet doctor`.
2. Start Nerlnet on each device with `nerlnet run daemon start`. A device finds itself in the
   distributed config through `config/subnets.nerlconfig` (network prefixes such as `192.168.`),
   or pass `--device-ip <its IPv4>`. `nerlnet run daemon enable` starts it at login or boot
   (launchd or a systemd user unit).
3. Find the running devices with `nerlnet discover`, the Discover hosts panel in NerlDesigner
   or the Discover & map step in NerlWorld.
4. Design the cluster in NerlDesigner: one device entry per machine (its IPv4 address) and the
   entities it hosts. Ports must be free on their device.
5. Run the experiment from NerlWorld (which can also start the devices over SSH, and keep the main
   server on another computer, see [docs/RemoteController.md](docs/RemoteController.md)) or from the
   Python API on the machine that hosts the main server and its API endpoint.

All devices of a cluster must run Nerlnet 1.7; mixed 1.6 and 1.7 clusters are not supported.

</details>

<details>
<summary><b>Coming from Nerlnet 1.6 or OpenNN workers?</b></summary>

- The system-wide link of earlier versions is gone, and Nerlnet itself no longer needs `sudo`. See
  [migrating from 1.6](docs/Install.md#migrating-from-nerlnet-16-and-older) for the optional
  cleanup commands (`nerlnet migrate` helps).
- **NerlPlanner is deprecated:** `./NerlnetPlanner.sh` opens NerlDesigner, and
  `./NerlnetPlanner.sh --classic` keeps the classic planner for legacy OpenNN-format files.
- **OpenNN was removed.** Worker definitions written for it keep working: they are converted to
  libtorch models when the cluster starts. `python3 src_py/autogen/legacy_worker_converter.py
  convert-dc <dc.json> -o <dc_torch.json>` rewrites a distributed config with native libtorch
  entries.

</details>

## Use cases

- **Research:** federated and collaborative learning under real network conditions, robustness to
  stragglers and Byzantine clients, communication-efficient training (quantization, compression),
  non-IID data, edge-versus-cloud trade-offs.
- **Teaching:** a complete distributed machine learning system that students run on one laptop and
  then spread over a classroom of devices.
- **Industry and IoT:** prototyping on-device learning for sensor fleets, cameras and robots, and
  sizing links and devices before deployment.

## Citing Nerlnet

Academic researchers can use Nerlnet for free, provided they cite this repository:

```bibtex
@software{Leon_NErlNet,
  author  = {Leon, David and Ben-Shimol, Yehuda},
  title   = {{NErlNet}},
  version = {1.7.5},
  year    = {2026},
  url     = {https://github.com/leondavi/NErlNet}
}
```

GitHub's "Cite this repository" button uses [CITATION.cff](CITATION.cff).

## Contributing and community

Contributions are welcome. Read [CONTRIBUTING.md](docs/CONTRIBUTING.md) and the
[Code of Conduct](docs/CODE_OF_CONDUCT.md), and run `nerlnet test` (or `./tests/NerlnetAllTests.sh`)
before opening a pull request.

[![Discord](https://img.shields.io/badge/Discord-chat-5865F2.svg?logo=discord&logoColor=white)](https://discord.gg/xwBTbzER)
[![LinkedIn](https://img.shields.io/badge/LinkedIn-Nerlnet-0077B5.svg?logo=linkedin&logoColor=white)](https://www.linkedin.com/company/nerlnet)
[![YouTube](https://img.shields.io/badge/YouTube-channel-FF0000.svg?logo=youtube&logoColor=white)](https://www.youtube.com/channel/UCnnWPPKiHioTBy7Zq5shrQw)
[![Hugging Face](https://img.shields.io/badge/Hugging%20Face-datasets-FFD21E.svg?logo=huggingface&logoColor=000)](https://huggingface.co/Nerlnet)
![Contributors](https://img.shields.io/github/contributors/leondavi/NErlNet)

## Acknowledgements

Nerlnet is developed by **David Leon**, **Dr. Yehuda Ben-Shimol** and the community of Nerlnet
open-source contributors.

### Supported by

Nerlnet is supported by cloud credits granted to the project. We are grateful to both programs for
supporting open-source research.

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
