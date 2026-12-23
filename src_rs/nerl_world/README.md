# NerlWorld

NerlWorld is the **runner** of Nerlnet: a native desktop app (Rust, egui) to
prepare an experiment, bring the cluster up, run it with live progress,
monitor it, and gather and compare the results. It does for a whole
experiment what `NerlnetJupyterLaunch.sh` + the example notebooks do cell by
cell – with one click, clear errors and a reproducible record of every run.

```bash
./NerlWorld.sh                                   # build on first use, then launch
./NerlWorld.sh examples/torch/s1_w4_syntetic     # open an experiment folder
./NerlWorld.sh --help
```

Manual build: `cd src_rs && cargo build --release -p nerl_world` → `src_rs/target/release/nerlworld [WORKSPACE_DIR]`.

## Architecture

```
┌──────────────── NerlWorld (Rust / egui) ────────────────┐      ┌──── Nerlnet devices ────┐
│ Setup · Variants · Cluster · Run · Monitor · Results …  │      │  NerlnetRun.sh (Erlang)  │
│  nerl_model  ← load / edit / validate dc, conn, exp      │      │  initiator :8484         │
│  run::prepare → results/<run>/configs + manifest.json    │ ssh  │  main server, routers,   │
│  cluster  → NerlnetRun.sh (local child / ssh), probes ───┼─────►│  sources, clients,       │
│  monitor  → TCP + GET /status probes, daemon logs        │      │  workers                 │
│  bridge   ⇅ newline-delimited JSON on stdin/stdout       │      └────────────▲─────────────┘
└───────────────────────────┬─────────────────────────────┘                   │ HTTP
                            ▼                                                  │
           src_py/nerlWorldBridge/bridge.py  ──  ApiServer (src_py/apiServer) ─┘
```

NerlWorld never re-implements the experiment protocol. For every run it starts
`src_py/nerlWorldBridge/bridge.py` in the Nerlnet virtualenv; the bridge drives
the maintained `ApiServer` exactly like the notebooks
(`initialization → send_jsons_to_devices → run_current_experiment_phase →
generate_stats → next_experiment_phase …`) and reports every step as a JSON
event (`step`, `progress`, `phase`, `phase_results`, `fl_round`, `log`,
`error` with traceback and suggested fix, `finished`). The Rust mirror of the
protocol is `src/bridge/protocol.rs`.

Nothing slow runs on the UI thread: the bridge, `NerlnetRun.sh`, `ssh`,
probes, CSV scans, the doctor and history scans run on threads or child
processes (own process groups, killed on exit) and report through channels.

## Workflow: three sections, four steps each

NerlWorld is organised as **Prepare → Execution → Results**. The header shows
the three sections (with a status LED and how many steps are complete); under
it, the current section's steps form a numbered step bar, and the sidebar
mirrors the same grouping. Steps stay freely clickable, every page has
**Back / Next step** buttons, and each section/step has a status LED whose
hover card (or click / Enter) explains the state, since when, and links to
what needs attention.

| Section | Step | What it does |
|---|---|---|
| **Prepare** | 1 Workspace | Open a folder with `dc_*/conn_*/exp_*.json` (NerlDesigner project folders work as-is), create one, or start from a repository example (copied, the repo stays clean). |
| | 2 Setup | Choose the three files and edit what matters for execution: device IPs and entity placement, sources (type, policy, frequency, epochs, sensor driver args), which model each worker runs (libtorch / ONNX Runtime, execution provider, inference-only), batch size, dataset, phases and source pieces. Live validation (`nerl_model` + execution checks); atomic saves; “Open in NerlDesigner”. |
| | 3 Variants | Optional: precision (wire type, `model_dtype`), federated knobs and data partitioning – applied to a **copy** of the configs per run – and the sweep builder. |
| | 4 Doctor | The **ready-to-run checklist** (configs valid, cluster reachable, environment OK) with “Go to Execution”, plus every environment check with its fix command and the settings (repository, interpreter, motion, theme). |
| **Execution** | 1 Cluster | Start Nerlnet on each device – on this machine (managed child, live log) or over SSH – and wait until port 8484 listens; stop / restart. |
| | 2 Machines & network | **Machines**: every device with live reachability (concurrent TCP probes of 8484 and each entity port with backoff), p50 latency + sparkline, last seen, `/status` state, version and `lastError`, ports open vs expected, quick actions (probe, logs, start / stop / restart via daemon or SSH, reset). **Network map**: the connection map with device containers, router↔router and router↔entity links, live node and link health, per-link traffic when reported (`link.<peer>.*`), `linksProperties` emulation labels, route highlighting (click a source), drag, zoom/pan and a minimap. |
| | 3 Run | Mission-control dashboard: pre-flight, HUD tiles and gauges, step timeline, live cluster map, errors with suggested fixes, console, cancel and step mode. |
| | 4 Monitor | Health map, inspector with metric charts (phase boundaries marked), events, alert rules, daemon logs, confirmed controls and recording. |
| **Results** | 1 Runs | Every run with status, variant, duration and wire volume; open, add to comparison, open folder. |
| | 2 Results | Training (loss per worker), prediction (metrics, confusion matrices), communication, federated dashboard and reproducibility manifest of the selected run. |
| | 3 Compare | Side-by-side table, bar charts and overlays over rounds / wall time / cumulative bytes; CSV export. |
| | 4 Export | Inventory of the run folder, re-export of figures and tidy tables, window PNG, comparison CSV. |

**Charts** share one toolbar: smoothing (EMA or moving window, raw shown
faintly), log scale, series selection, reset view, hover values with a
crosshair, legend toggles, and export of just that chart as PNG, SVG or CSV.

**Status LEDs.** Prepare: green = valid and environment OK, amber = warnings,
red = errors or missing prerequisites, grey = nothing loaded. Execution: grey =
idle/stopped, pulsing blue = starting/deploying, pulsing green = running, red =
failed, teal = finished. Results: green = results ready, amber = partial, grey
= not ready. Pulsing respects “reduce motion”.

**Keyboard.** ⌘1 / ⌘2 / ⌘3 jump to a section, ⌘[ / ⌘] previous / next step,
⌘↩ runs the experiment, F5 probes the machines (Machines & network).

**Deep links.** `--page` accepts the step names (`workspace`, `setup`,
`variants`, `doctor`, `cluster`, `machines`, `network`, `run`, `monitor`,
`runs`, `results`, `compare`, `export`) and the older names (`home`, `plan`);
`--tab` picks the Results tab (`overview`, `training`, `prediction`,
`communication`, `federated`, `reproducibility`).

**Unattended runs.** `--run` starts one run of the workspace, `--sweep` the
sweep saved on the Variants step (it starts the managed devices first and
restarts them between runs, waiting until port 8484 is free again);
`--quit-when-done` closes NerlWorld afterwards. With `--screenshot FILE`,
`--screenshot-after SECS` takes the picture after that many seconds – e.g.
the Monitor during a run:

```bash
nerlworld --sweep --quit-when-done examples/local_single_machine/fedavg
nerlworld --sweep --page monitor --screenshot monitor.png --screenshot-after 12 my_workspace
```

## A run folder

```
<workspace>/results/20261223-101000_mnist_fp16/
├── configs/                 dc/conn/exp exactly as sent (variant applied)
├── manifest.json            versions, git commit (+dirty), host, python, config hashes,
│                            precision (wire types, model dtypes, wire-volume estimate),
│                            federated overrides, collaborations, status, errors
├── results.json             every phase: loss, min loss, confusion, performance,
│                            communication, frequencies, batches, fl_rounds, warnings
├── phase*_*.csv             loss / performance / batches / communication / frequencies / fl rounds
├── fl_rounds_tidy.csv       run,collaboration,round,client,metric,value
├── figures/*.svg            loss curves, confusion matrices, FL accuracy when reported (+ “Save PNG” screenshots)
├── monitor/                 monitoring recordings made during the run
└── nerlworld_console.log
```

## Python interpreter

The bridge needs the ApiServer requirements (`src_py/requirements.txt`).
NerlWorld picks, in order: `$NERLNET_VENV_PATH`, the venv recorded in
`~/.nerlnet/install.conf` (`NERLNET_VENV_PATH`), `<prefix>/lib/nerlnet/venv`
(prefix: `$NERLNET_PREFIX`, `install.conf`, else `~/.local`), `<repo>/.venv`
(created by `./NerlnetJupyterLaunch.sh --env-only`), `$NERLNET_PYTHON`,
`python3`. Change it in Doctor → Settings or with `./NerlWorld.sh --python <path>`.

The checkout is found through `$NERLNET_HOME` (or `$NERLNET_PATH`), the
folders above the executable and the working directory, then
`NERLNET_HOME` in `install.conf`. Over SSH, a device whose "remote NErlNet"
field is empty runs the per-user `nerlnet run …` command (falling back to
`~/.local/bin/nerlnet`); a folder runs `./NerlnetRun.sh` there. Local devices
on 127.0.0.1 start with `--device-ip 127.0.0.1`; set "bind IP" (`device_ip`
in `nerlworld.json`) to override it.

## Development

```bash
cd src_rs
cargo test -p nerl_world                 # Rust unit + bridge end-to-end tests
cargo build --release -p nerl_world
python3 -m unittest discover -s ../src_py/nerlWorldBridge/tests -t ../src_py/nerlWorldBridge
./target/debug/nerlworld --page results --screenshot /tmp/results.png <workspace>   # visual check
```

Source layout: `app.rs` (state, background plumbing), `views/` (one module per
page + `hud`, `charts`, `widgets`), `bridge/`, `config/` (documents,
precision, federated, backends, execution checks, CSV scan), `run/`
(prepare, controller, timeline, entities, sweeps), `cluster/`, `monitor/`,
`results/`, `doctor.rs`. The look comes from the shared `nerl_theme` crate
(same as NerlDesigner).
