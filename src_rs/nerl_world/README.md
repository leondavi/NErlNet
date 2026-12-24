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
| **Execution** | 1 Cluster | Start Nerlnet on each device – on this machine (managed child, live log) or over SSH – and wait until port 8484 listens; stop / restart. **Session** controls for the whole cluster: **New session** (send the configs and stop before the first phase), **End session** (`POST /session/end?id=` on every device; Nerlnet keeps running), **Reset** (`/reset`) and **Restart managed** as the recovery step, with the session of every device (ours, started elsewhere, none, or unsupported before 1.7.2). |
| | 2 Machines & network | **Machines**: every device with live reachability (concurrent TCP probes of 8484 and each entity port with backoff), p50 latency + sparkline, last seen, `/status` state, version and `lastError`, ports open vs expected, quick actions (probe, logs, start / stop / restart via daemon or SSH, reset). **Network map**: the connection map with device containers, router↔router and router↔entity links, live node and link health, per-link traffic when reported (`link.<peer>.*`), `linksProperties` emulation labels, route highlighting (click a source), drag, zoom/pan and a minimap. **Discover & map**: the Nerlnet hosts of the LAN (UDP discovery protocol v1 on port 8484, TCP `/status` sweep of the local /24 when nothing answers or on request, other subnets by address or CIDR) with version/release, state, session, backends and OS; every DC device is matched to the host answering its address and can be pointed at another host or address – runs use that address in their **copy** of the DC (`host_map` in `nerlworld.json`, the DC file is not changed); reachability, version mismatches and sessions started elsewhere are flagged. |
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

**Keyboard.** ⌘K opens the command palette (every step and the common actions,
filtered as you type), ⌘/ lists the shortcuts, ⌘1 / ⌘2 / ⌘3 jump to a section,
⌘[ / ⌘] previous / next step, ⌘↩ runs the experiment, F5 probes the machines
(Machines & network). The header has buttons for the palette and the shortcuts.

**First run.** The Workspace step shows a four-step checklist (Nerlnet installed,
the single-machine example open, a run, its results) with the action of each
step; Hide puts it away, ⌘K › “Show the first-experiment checklist” brings it
back. **Run experiment** starts Nerlnet on the managed devices first when it
does not listen yet (local main server), then runs; if the run's device check
fails, “Start Nerlnet and continue” does the same for that run.

**Deep links.** `--page` accepts the step names (`workspace`, `setup`,
`variants`, `doctor`, `cluster`, `machines`, `network`, `hosts` (Discover &
map, starts a discovery), `run`, `monitor`,
`runs`, `results`, `compare`, `export`) and the older names (`home`, `plan`);
`--tab` picks the Results tab (`overview`, `training`, `prediction`,
`communication`, `federated`, `reproducibility`). For screenshots, `--theme dark|light`
sets the theme for that session only (not saved), `--dialog about|shortcuts|palette|stop-on-host` opens
that window and `--card prepare|execution|results` a section's status card.

**Sessions between runs.** With a bridge 1.1 (`ready.commands` lists
`end_session`) and Nerlnet 1.7.2 devices, every run asks the bridge to end the
session on every device after its last phase (Run options › “End the session
after each run”, `end_session_after_run`): the devices keep `NerlnetRun.sh`
running and take the next run or sweep variant directly. Managed devices are
restarted between sweep variants only as a recovery step – after a failed or
cancelled run, or when the bridge or the devices have no sessions (Run options
› “Restart managed devices when needed between sweep runs”). A run warns when a
device runs a session started elsewhere (it replaces it).

**Unattended runs.** `--run` starts one run of the workspace, `--sweep` the
sweep saved on the Variants step (it starts the managed devices first; between
runs the session is ended, or the devices restart as described above);
`--quit-when-done` closes NerlWorld afterwards. With `--screenshot FILE`,
`--screenshot-after SECS` takes the picture after that many seconds – e.g.
the Monitor during a run:

```bash
nerlworld --sweep --quit-when-done examples/local_single_machine/fedavg
nerlworld --sweep --page monitor --screenshot monitor.png --screenshot-after 12 my_workspace
```

**Main server on another host.** In Doctor › *Main server connection*,
*SSH host* moves the bridge and the main server's API endpoint to a host
reached over SSH (`"controller"` in `nerlworld.json`; `--controller
ssh://user@host:port` for one session). Each run then connects to the host
(*Connecting to the main server host*), checks the devices from there,
uploads the model files and the dataset into a cache on the host keyed by
sha256 (*Uploading inputs*, with progress; a sweep uploads them once), runs
in a work directory there and fetches the result files into the local run
folder (*Fetching results*). What was sent is kept in the run folder's
`remote/` (rewritten configs and `bundle.json`), and `manifest.json` gains a
`controller` section. The Doctor adds *Remote controller* checks and *Test
connection*; in this mode the main server device's IP must be an address of
the host, not of this computer. Logins use SSH keys only (`BatchMode=yes`).
On the host a run host owns the run, so the run goes on when the connection
drops: NerlWorld reconnects and replays what it missed; **Detach** /
**Reattach** / **Stop on host** are on the Run page, and **Runs › Remote runs**
reattaches to or fetches the results of the host's runs after NerlWorld
restarted (`remote.json` in the run folder). Setup, settings, security model
and troubleshooting: [docs/RemoteController.md](../../docs/RemoteController.md).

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
├── remote/                  remote runs: configs as sent to the host + bundle.json (files, sha256, sources)
├── remote.json              remote runs: run id, host, work directory, last event (reattach)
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
