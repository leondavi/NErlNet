![Version](https://img.shields.io/github/v/release/leondavi/NErlNet)
![Contributors](https://img.shields.io/github/contributors/leondavi/NErlNet)
![Issues](https://img.shields.io/github/issues/leondavi/NErlNet)
[![Discord](https://shields.microej.com/discord/914616114204516393)](https://discord.gg/xwBTbzER)  
[![LinkedIn](https://img.shields.io/badge/Linkedin-%230077B5.svg?logo=linkedin&logoColor=white)](https://www.linkedin.com/company/nerlnet)
[![YouTube](https://img.shields.io/badge/YouTube-%23FF0000.svg?logo=YouTube&logoColor=white)](https://www.youtube.com/channel/UCnnWPPKiHioTBy7Zq5shrQw)
[![Hugging Face](https://img.shields.io/badge/Hugging%20Face-FFD21E?logo=huggingface&logoColor=000)](https://huggingface.co/Nerlnet)

# NErlNet

<p align="center">
  <img src="NerlnetLogo.png" width="200" title="NerlNet">
</p>

Nerlnet is an open-source framework designed for researching and deploying distributed machine learning algorithms on IoT devices. It offers comprehensive insights into both edge devices running neural network models and the performance and statistics of network operations. With the ability to simulate distributed ML clusters on a single machine or across multiple machines, Nerlnet enables seamless deployment of these clusters—with minimal modifications—onto various types of IoT devices.

By streamlining the setup of distributed clusters composed of multiple edge models, Nerlnet provides full control and monitoring over communication flows. Its Python API empowers users to manage experiments efficiently, collect data, and analyze performance metrics throughout the research process.  

Nerlnet library combines the following languages to achieve a stable and efficient distributed ML system framework:  
• The communication layer of Nerlnet is based on an Cowboy - an HTTP web server open-source library.  
• ML on the edge of the distributed cluster runs on libtorch (the C++ core of PyTorch) or ONNX Runtime workers.  
• Management of Nerlnet cluster - An HTTP server of Flask communicates with Nerlnet's main server to control the cluster's entities.  

![image](https://user-images.githubusercontent.com/18975070/144730156-5bd03ad7-fc5f-45e9-8b4e-62d582af2200.png) 
![image](https://user-images.githubusercontent.com/18975070/144730182-c535b20a-a5f9-4d4f-8632-77d49732f17f.png) 
![image](https://user-images.githubusercontent.com/18975070/144730189-4bad4fba-e559-45a6-b163-d3e5d7d87e1f.png) 
![image](https://user-images.githubusercontent.com/18975070/144730205-5a665819-4be0-40aa-88e5-868ba99aab17.png)
<img width="48" height="48" alt="image" src="https://github.com/user-attachments/assets/bff3958e-6e66-422d-b35d-f695fbd9337c" />

 
### Nerlnet cluster is defined by three configuration files (Json files):
- Distributed Configuration that defines entities of Nerlnet: Source, Router, Client.
  - A client is a host of workers. A worker is a NN model that can move between phases of train and predict.
  - Source generates data streams that are sent to workers.
  - Router controls the data flow through Nerlnet cluster.

### References and libraries:
- [ONNX Runtime](https://onnxruntime.ai/), a cross-platform inference and training accelerator for ONNX models.   
- [Cowboy](https://github.com/ninenines/cowboy) an HTTP server for Erlang/OTP.  
- [NIFPP](https://github.com/goertzenator/nifpp) C++11 Wrapper for Erlang NIF API.   
- [Rebar3](https://github.com/erlang/rebar3), an Erlang tool that makes it easy to create, develop, and release Erlang libraries, applications, and systems in a repeatable manner.
- [Simple Cpp Logger](https://github.com/nadrino/simple-cpp-logger), simple cpp logger headers-only implementation.
- [LibTorch](https://docs.pytorch.org/cppdocs/index.html), a research and production ready C++ library for tensor computation and dynamic neural networks with strong emphasis on GPU acceleration as well as fast CPU performance.

Nerlnet is developed by David Leon, Dr. Yehuda Ben-Shimol, and the community of Nerlnet open-source contributors.  
Academic researchers can use Nerlnet for free, provided they cite this repository.  

### Nerlnet Architecture Example:
<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/assets/nerlnet-architecture-dark.svg">
  <img alt="Nerlnet architecture: NerlDesigner writes the dc, conn and exp JSON files; NerlWorld drives the Python apiServer, which sends the JSONs and phase, data and casting requests to the mainServer. In the cluster, devices host entities: sources stream NerlTensor batches through routers to clients, whose workers (libtorch or ONNX Runtime, optionally federated clients and server) train and predict. Loss values, predictions and statistics flow back through the routers to the mainServer and the apiServer." src="docs/assets/nerlnet-architecture-light.svg" width="100%">
</picture>

<sub><b>Legend:</b> dashed crimson = control (mainServer orchestrates every entity) · solid teal = data batches (sources → routers → clients → workers) · dark = results (loss, predictions, statistics) · dotted teal = federated weight exchange · gray = router links from <code>conn_*.json</code>. Every entity is an HTTP server and messages between entities travel through routers.</sub>

## What's new in 1.7.0
- **NerlDesigner** (`./NerlDesigner.sh`) – native desktop app (Rust) to design clusters, workers, connection maps, experiments and federated / collaborative setups visually. Replaces the former Python designer.
- **NerlWorld** (`./NerlWorld.sh`) – native desktop app to prepare and run experiments, monitor the cluster live and analyse results (replaces NerlMonitor).
- **Federated & collaborative learning** – FedAvg, FedAvgM, FedAdam/Yogi/Adagrad, FedProx, robust aggregation (median, trimmed mean, Krum), differential privacy, compressed updates, hierarchical, gossip and fusion topologies, non-IID data partitioning. See [docs/DistributedLearning.md](docs/DistributedLearning.md).
- **Backends** – libtorch workers (any layer stack incl. transformers, CPU / CUDA / Apple MPS) and ONNX Runtime workers; OpenNN was removed (legacy worker files are converted automatically).
- **Live sensors** – cameras, robots and any data producer stream into Nerlnet sources ([src_cpp/source/README.md](src_cpp/source/README.md), Python SDK in `src_py/nerlSensors`).
- **Quantization** – NerlTensors in `float16`, `bfloat16`, `uint8` and `int8`; sensors may produce FP32 while sources transmit FP16, and torch workers adapt with `model_dtype`.
- **macOS support** (Apple Silicon), hardened install/build/run scripts with a `daemon` mode, and a new website in [`website/`](website/).

# Build and Run Nerlnet:
Recommended cmake version 3.26 (CMake 4.x supported)   
Minimum erlang version otp 25 (Tested 25, 26, 28)   
Linux: gcc/g++ 10.3 or newer · macOS: Apple clang (Xcode Command Line Tools) on Apple Silicon or Intel   
Rust toolchain (rustup) for NerlDesigner / NerlWorld   

### On every device that hosts Nerlnet cluster entities, do the following steps:

1. Clone this repository with its submodules ```git clone --recurse-submodules <link to this repo> NErlNet```  
2. Run ```./NerlnetInstall.sh --deps --torch``` (sudo is requested only for system locations)  
  2.1 ```--deps``` installs the toolchain (Homebrew on macOS: cmake, erlang, rebar3, python; apt/dnf on Linux).  
  2.2 ```--torch``` downloads libtorch for the device (CPU, CUDA or Apple MPS) - no sudo needed.  
      ```--onnx``` installs ONNX Runtime; ```--infra torch|onnx|all``` selects the worker backends (libtorch is the default).  
  2.3 ```--erlang``` / ```--cmake``` build Erlang (OTP 28) and CMake from source (Linux).  
  2.4 On successful installation, NErlNet directory is accessible  
      via the following path: ```/usr/local/lib/nerlnet-lib/NErlNet``` (a link to this checkout)
3. Run ```./NerlnetBuild.sh``` (libtorch workers; ```--infra onnx|all``` adds ONNX Runtime workers)
4. Test Nerlnet by running: ```./tests/NerlnetAllTests.sh``` (```--full-flow``` adds the end-to-end experiments)

> **OpenNN was removed in Nerlnet 1.7.0.** Worker definitions written for it (```infraType``` ```"opennn"``` / ```"0"```,
> with ```layersSizes``` / ```layerTypesList``` / ```layers_functions```) keep working: they are converted to libtorch
> models when the cluster starts (```src_erl/NerlnetApp/src/Bridge/torchWorkers/nerlLegacyModel.erl```).
> ```python3 src_py/autogen/legacy_worker_converter.py convert-dc <dc.json> -o <dc_torch.json>``` rewrites a
> distributed config with native torch model entries (```convert-worker``` does the same for a single worker file),
> and ```show <dc.json>``` prints the conversion. The configuration files shipped in the repository already use
> native torch entries.

5. Design the cluster with **NerlDesigner**: ```./NerlDesigner.sh [project_dir]```  
It creates and validates the json files of distributed configuration, connection map and experiment flow:  
- dc_\<any name\>.json  
- conn_\<any name\>.json  
- exp_\<any name\>.json  
(The classic [NerlPlanner](https://github.com/leondavi/NErlNet/wiki/NerlPlanner) is still available with ```./NerlnetPlanner.sh```.)
6. Start Nerlnet on every device: ```./NerlnetRun.sh``` (foreground) or as a service:  
```./NerlnetRun.sh daemon start|stop|restart|status|logs``` (```daemon enable``` starts it at boot/login via systemd or launchd).
7. Run experiments:  
- with **NerlWorld**: ```./NerlWorld.sh [workspace_dir]``` – setup, cluster bring-up, live runs, monitoring, results and comparisons; or  
- in Jupyter on the API-Server device: ```./NerlnetJupyterLaunch.sh``` and follow ApiServerInstance.help() and the [examples](https://github.com/leondavi/NErlNet/tree/master/examples).

### Attach live sensors
Declare a source of type ```"2"``` (sensor) with a driver in its ```args``` (e.g. ```"driver=tcp;port=5555;shape=3x64x64"```) and stream into it:
```bash
python3 -m nerlSensors camera --url tcp://<source-host>:5555 --width 64 --height 64   # run from src_py
```
TCP/UDP/HTTP streams, an in-process C plugin API and a header-only C/C++ client are documented in [src_cpp/source/README.md](src_cpp/source/README.md).

## Python API and Jupyter-lab (For Api-Server): 
Minimum Python version: 3.8  
  
Communication with Nerlnet is done through a simple python API that can be easily used through Jupyter notebook.       
The API allows the user to collect statistics insights of a distributed machine learning network:   
Number of messages, throughput, loss, predictions, models performance, etc.  

### Instructions
1. Open a jupyter lab environment using ```./NerlnetJupyterLaunch.sh --dir <experiment_directory>```  
1.1    Use --help to see all options (port, venv location, torch, notebook vs. lab).  
1.2    Required Python modules are listed in ```src_py/requirements.txt``` (installed automatically into the venv).  
2. Read the instructions of importing Api-Server within the generated readme.md file inside <experiment_directory> folder. 
3. Follow the [Example Notebook](https://github.com/leondavi/NErlNet/blob/master/examples/example_run.ipynb)

### Distributed ML on The Edge
Distributed ML on the edge - A new evolution step of AI.  

https://github.com/leondavi/NErlNet/assets/18975070/15a3957a-3fd6-4fb2-a365-7e1578468298  

## Gratitudes
<h3 align="center">Amazon AWS</h1>
<p align="center"> <img src="https://github.com/leondavi/NErlNet/assets/18975070/5fe285fd-43c9-4de8-a619-5ebaace33b29" width="50" title="Amazon AWS Sponsorship"></p>  

<p align="center"> A grant of AWS credits as part of AWSOpen program for open source projects (2025-2027).</p>
<h3 align="center">Microsoft Azure</h1>
<p align="center"> <img src="https://github.com/leondavi/NErlNet/assets/18975070/d3255b30-ae3b-46fd-a87f-6c1ec7ae231b" width="50" title="Microsoft Azure Sponsorship"></p>  
<p align="center"> A grant of Azure credits as part of Microsoft’s Azure credits for open source projects program (2024-2025).</p>  

