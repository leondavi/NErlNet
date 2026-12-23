# Nerlnet Planner (classic) - deprecated

> **Deprecated since 1.7.0.** NerlPlanner (classic) edits **legacy OpenNN-format files only**.
> Use **NerlDesigner** (`./NerlDesigner.sh`, `src_rs/nerl_designer`) for every 1.7.0 file:
> torch / ONNX workers, `train_params`, collaborations, `nerlnetSettings` transport and flow-control
> keys, link properties and so on.
>
> NerlPlanner never rewrites a file it cannot write back as it was read. Importing a distributed config
> with 1.7.0 workers, `collaborations`, keys it does not know, workers no client hosts, duplicated names
> or entities a device lists but nobody defines is refused (code -7) with a message that names every
> reason; open such files with NerlDesigner.

## Library vs GUI modules

Some modules of this folder are a library other parts of Nerlnet import; they must keep loading without
any GUI package (FreeSimpleGUI / PySimpleGUI, tkinter, graphviz, pydot).
`src_py/tests/test_nerlplanner_library.py` enforces it.

| Module | Kind | Used by |
| --- | --- | --- |
| `Definitions.py`, `JsonElementWorkerDefinitions.py`, `JsonElementsDefinitions.py`, `JsonDistributedConfigDefs.py`, `CppHeadersExporter.py`, `CppHeadersExporterDefs.py`, `ErlHeadersExporter.py`, `ErlHeadersExporterDefs.py` | library (shims re-exporting `src_py/autogen`, the single source of truth) | apiServer, NerlWorld, the build (header generation) |
| `_autogen.py` | library (loads the autogen modules for the shims) | the shims |
| `JsonElements.py` | library (`GetFields`, entity classes) | apiServer (`networkComponents.py`), the planner |
| `JsonElementWorker.py`, `JsonDistributedConfig.py` | library (legacy worker / DC model, import - export; graphviz and pydot load only to draw a worker) | the planner, tests |
| `logger.py` | library | the planner |
| `main.py`, `Handlers.py`, `HandlersGlobals.py`, `Pinger.py`, `Win*Dialog.py`, `Win*Definitions.py`, `WinWorkerDialogDefnitions.py` | GUI (FreeSimpleGUI; PySimpleGUI if FreeSimpleGUI is not installed) | `./NerlnetPlanner.sh` |

## Running

1. `sudo apt install graphviz` (Linux) or `brew install graphviz` (macOS) - draws worker graphs.
2. Create a virtualenv, then `pip install -r src_py/nerlPlanner/requirements.txt`
   (FreeSimpleGUI needs a Python built with tkinter).
3. `./NerlnetPlanner.sh`

---

NerlPlanner is a Nerlnet tool that assists users generating the json files of a distributed Nerlnet network.
There are 3 kinds of json files: 
- Distributed Configuration json file (DC json file with prefix dc e.g., dc_\<any name\>.json)
- Communication network. (json file with prefix comm e.g., comm_\<any name|>.json)
- Experiment. (json file with prefix exp e.g., exp_\<any name\>.json)
A distributed nerlnet network consists of different entities and their connectivity.  
### Entities
Entities are Routers, Sources and Clients:  
- Router allows the connection between entities (Router<->Router, Router<->Sources, Router<->Client).
- Source streams data through Nerlnet network toward edge workers.
- Client is a communication envelope that hosts workers.

### Special Entities
Main Server is a special entities that controls a Nerlnet cluster.
It creates and initializes entities based on loaded json files.
API Server is a controling API allow user to control the Nerlnet cluster through  
a pythonic API. It communicates with the main server through HTTP protocol.  

### Workers
Workers are ML models FSM. FSM of worker has mainly train and predict states. 
A worker has an ML model that perform train/predict according to its FSM state. 
It receives data from sources through its client.

### Devices
A device hosts entities. Each device should have a unique ip address.  
A single device can be defined and it can host alone all entities under its memory/cpu constraints.

![Screenshot 2023-09-03 at 15 11 10](https://github.com/leondavi/NErlNet/assets/18975070/de31d840-7151-4a51-93ff-37f52442a687)
![Screenshot 2023-09-03 at 15 10 47](https://github.com/leondavi/NErlNet/assets/18975070/c81811e8-b3f4-448d-9ea0-3855074cc549)
