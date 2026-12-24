# Nerlnet Rust tools

A Cargo workspace with the native Nerlnet desktop tools.

| Crate | Kind | Purpose |
| --- | --- | --- |
| `nerl_model` | library | Data model of every Nerlnet JSON document (DC, connection map, experiment flow, worker models), validation, layer-spec DSL, cluster generator. No GUI dependencies. |
| `nerl_theme` | library | The shared Nerlnet look: palette, fonts, egui visuals, painting primitives, animation helpers, widgets, brand assets. |
| `nerl_designer` | binary `nerldesigner` | **NerlDesigner** — design clusters, workers, collaborations and experiments. Replaces the Python NerlPlanner and the NiceGUI designer. |
| `nerl_world` | binary `nerlworld` | **NerlWorld** — prepare, run and monitor Nerlnet experiments (built on `nerl_model` and `nerl_theme`). |

## Build and run

Requirements: Rust 1.85+ (stable). macOS needs nothing else; Linux needs the usual
windowing libraries (`libxkbcommon`, `libwayland`/`libx11`, `libgtk-3` for file dialogs).

```bash
cd src_rs
cargo build --release
./target/release/nerldesigner                      # empty project
./target/release/nerldesigner ../examples/torch/s1_w4_syntetic   # open a project folder
./target/release/nerldesigner dc_x.json conn_x.json # import files
cargo test                                          # model + round-trip tests
```

`NERLDESIGNER_SNAPSHOT=<dir> nerldesigner <project>` walks through every page, saves a
PNG per page into `<dir>` and exits (used for documentation and visual checks; it never
writes project files). Every step starts from the project as opened, with no dialog
left open by an earlier step. Options:

| Variable | Effect |
| --- | --- |
| `NERLDESIGNER_SIZE=WxH` | window size in points (e.g. `1100x700`) |
| `NERLDESIGNER_SNAPSHOT_ONLY=19,22` | only the steps whose name starts with one of the prefixes |
| `NERLDESIGNER_SNAPSHOT_THEME=dark\|light` | that theme on every step (default: each step's own) |
| `NERLDESIGNER_SNAPSHOT_DIALOG=about\|shortcuts\|palette\|library\|empty` | open that dialog on every step; `empty` starts each step from an empty project |

`tools/ui_snapshots.sh OUT_DIR [PROJECT_DIR]` captures every page and dialog of both
apps, dark and light, at 1100x700, 1440x900 and 1920x1200 (scratch HOME, nothing written
to the project). `cargo test -p nerl_theme --test ui_rules` checks the UI rules these
screenshots were reviewed against (contrast, one red, focus rings, plain labels, plurals,
cards inside their columns).

```bash
NERLDESIGNER_SNAPSHOT=/tmp/shots NERLDESIGNER_SIZE=1100x700 NERLDESIGNER_SNAPSHOT_THEME=light \
  NERLDESIGNER_SNAPSHOT_DIALOG=palette NERLDESIGNER_SNAPSHOT_ONLY=01 nerldesigner ../examples/local_single_machine
```

## NerlDesigner

Pages (⌘1 … ⌘7, ⌘K opens the command palette):

* **Overview** — project files, HUD counters, issues, bundled examples, recent projects.
  Bundled examples (the `examples/` tree, `inputJsonsFiles/debug` and `inputJsonsFiles/vision`
  of the checkout) open read-only: the top bar shows "Example (read-only)", and the first edit
  or Save offers **Save a copy** into `~/.nerlnet/json` (`<example>_copy`; a relative
  `csvFilePath` becomes absolute so the copy keeps the dataset). `State::save_to` refuses the
  bundled folders.
* **New cluster wizard** (Overview, File › New cluster…, ⇧⌘N, the command palette) — four
  steps: name, devices and the first IPv4; workers per device and one model (the new-project
  MLP or a libtorch template); sources, clients, routers and an optional CSV; review with
  live validation. The result (`device_N`, `router_N`, `source_N`, `client_N`, `worker_N`,
  ports from 8083) passes validation as created.
* **Cluster** — the visual cluster designer: glass device containers holding entity
  spheres (the main server with its docked API endpoint, routers, sources, clients and
  workers). Each sphere shows its name inside and grows to fit it (one radius per role,
  `nerl_theme::sphere::group_fit`, text widths from the bundled Inter font with
  `nerl_theme::text::text_width`); a name too long for the role's largest sphere keeps the
  role icon inside and goes beside the sphere in a glass side label placed clear of spheres,
  tubes, combs and other labels (`place_side_label`). The SVG export draws the same;
  drag entities between devices, drag workers between clients, Shift-drag (or `L`) to
  draw router links (the connection map), collaboration hulls and dotted sync edges,
  legend, minimap, auto-layout (by device / by topology), DOT and SVG export, and an
  inspector for the selected device, entity, worker, link or collaboration.
  * **Router policies** (`docs/Routing.md`): the router inspector sets the policy
    (shortest path or ECMP), failover with the share of destinations that have a
    loop-free alternate, traffic shaping (class weights, drop policy, oldest message
    kept) and static routes (next hops offered from the router's neighbours), and shows
    the predicted routing table and the routing messages with one-click fixes. The link
    inspector sets the routing cost of a link (or derives it from the emulated latency)
    and its outage windows. The **Routes** overlay (toolbar, or "Show the routes" in a
    router's inspector; Esc closes it) draws every entity's next hop towards one
    destination: solid next hops, dashed equal-cost candidates, dotted failover
    alternates. Tables and messages come from `nerl_model::routing`, which runs the
    same algorithms as the runtime and the Python validator (golden vectors).
  * **Discover hosts** (`docs/Discovery.md`): the toolbar window and the device
    inspector find the machines of the LAN running Nerlnet (UDP broadcast, TCP sweep as
    fallback, other subnets by address or range) and list host name, address (a choice
    for multi-homed hosts), version (mismatches flagged), state and session, backends
    and system. "Add as device" names the device after the host; "Assign to" sets an
    existing device's address. Devices are then marked online, busy (a session runs) or
    offline on the canvas, and the worker inspector shows the torch / onnx backends of
    the worker's host.
* **Federated / collaborative wizard** — paradigm (federated, hierarchical, gossip,
  fusion) → strategy (FedAvg, FedAvgM, FedProx, FedAdam, FedYogi, FedAdagrad, median,
  trimmed mean, Krum) → topology (clients, workers per client, aggregators, devices,
  star / two-level router tree, ports) → data partitioning with a label-mix preview →
  one shared model → rounds, participation, privacy, compression → validated diff
  preview → apply.
* **Image tiles** (`docs/ImageTiles.md`): a fusion collaboration's inspector has an
  "Image tiles" group (image C×H×W, grid rows×cols, overlap, the tile of every member)
  with a live preview of the tiles over the image; validation uses the rules and messages
  of `src_py/apiServer/tiles.py` (geometry checked against the shared golden vectors),
  the planner counts the tile bytes a source sends to members, the wizard has an
  "Image tiles · fusion" recipe, and legacy `distributedSystemType` 7 groups convert to
  voting fusion collaborations with a generated `fuser` worker (toolbar).
* **Configuration** — every field of the DC as forms (settings, servers, devices,
  routers with policy and failover, sources incl. sensor driver arguments, clients,
  workers, `model_sha`, collaborations, unknown keys) plus a JSON preview; the advanced
  cluster settings include routing (frame hop limit, per-route statistics) and router
  failover timing.
* **Workers** — model library (cluster models grouped by `model_sha`, standalone worker
  files) and the model editor:
  * **libtorch**: searchable layer palette (linear, convolution, pooling, normalisation,
    dropout, reshape, embedding, recurrent, attention / transformer, activations),
    drag-to-reorder layers, typed parameter forms with defaults, live shape inference
    and parameter counts, auto-fill of input sizes, code view of the
    `torch_model_spec` DSL, or a TorchScript `.pt` with checksum; `train_params`
    form (optimizer, loss, device, `model_dtype`, …) and “Export to ONNX”.
  * **ONNX Runtime**: model file + checksum, built-in inspector (opset, inputs,
    outputs read from the protobuf), training artifacts, `train_params`.
  * **Legacy OpenNN** worker JSONs still load, are flagged, and convert to libtorch in
    one click (`nerl_model::legacy`).
  * Templates, distribution role, JSON view with `_doc_*` keys, custom `model_sha` keys,
    and “apply to all workers sharing this model”.
* **Experiment** — dataset, optional partitioning (contiguous / IID / Dirichlet /
  shards), phases and source pieces with wire precision (`float`, `float16`,
  `bfloat16`, `int8`, …).
* **Validation** — every rule across all files, filterable, click to navigate.
* **Run** — build Nerlnet, run it, launch JupyterLab, probe entity ports, live console.

Undo/redo (⌘Z / ⇧⌘Z), drag-and-drop of JSON files or folders, light/dark themes,
reduce-motion, UI scale and recent projects are persisted between sessions.

### Coverage of the former Python tools

| NerlPlanner / Python NerlDesigner feature | NerlDesigner |
| --- | --- |
| Settings, main server and its API endpoint, devices, routers, sources, clients, workers | Cluster inspector and Configuration page |
| LAN scanner (Pinger) | Device inspector › “Scan the LAN” (threaded, cancellable) |
| Worker dialog / worker designer, presets, token generator | Workers page (libtorch, ONNX, legacy conversion, templates) |
| Connection map dialog / graph visualizer | Cluster canvas (links, layouts, DOT/SVG export) |
| Experiment flow dialog / designer | Experiment page |
| Import / export with prefix detection | File menu, drag-and-drop, prefix *and* content detection |
| Graphviz DC / worker graphs | DOT/SVG export, layer diagrams |
| Jupyter launcher | Run page |

## `nerl_model` API (for NerlWorld and other tools)

```rust
use nerl_model::{Project, DistributedConfig, ConnectionMap, Experiment, Worker};

let (project, warnings) = Project::open_dir(path)?;      // all dc_/conn_/exp_/worker_ files
let issues = project.validate();                          // Vec<Issue> (severity, doc, location, message)
project.save_to_dir(path, /*documentation*/ true)?;

let (dc, warnings) = DistributedConfig::from_json_str(&text)?; dc.to_json_string(true);
let cm = ConnectionMap::from_json_str(&text)?;  cm.to_json_string(); cm.unreachable_from_main(&dc);
let exp = Experiment::from_json_str(&text)?;    exp.to_json_string();
let w = Worker::from_json_str(&text)?;          w.sha(); w.to_json_string(true);
nerl_model::generate::generate(&ClusterSpec { .. });     // collaborative cluster generator
nerl_model::torch_spec::{parse, format, infer, autofill}; // layer DSL
nerl_model::onnx_info::inspect_file(path);                // ONNX inputs / outputs / opset
nerl_model::legacy::to_torch(&legacy_worker, batch);      // OpenNN → libtorch
nerl_model::discovery::{discover, Job, fetch_status, end_session, reset}; // LAN discovery v1 + sessions (docs/Discovery.md)
nerl_model::routing::for_project(&dc, &cm);              // router policies: tables, alternates, messages (docs/Routing.md)

// The API endpoint (`apiServer`) is part of the main server: they move together.
dc.main_server_device(); dc.set_main_server_device(Some(i));   // assign/unassign_entity do the same
dc.api_endpoint().port; dc.set_api_port("8082"); dc.node_names(); // node_names: entities without apiServer
dc.api_split(); dc.colocate_api_with_main_server();             // a file that splits them: warning + fix
nerl_model::validate::quick_fix(&dc, &issue).map(|f| f.apply(&mut dc, Some(&mut cm)));
```

The DC format is unchanged: `apiServer` keeps its top-level section (port, args) and stays
listed among a device's entities, and the Python ApiServer still runs as its own process on
its own port. A file that places it on another device than the main server is kept as
written; validation warns and offers the fix.

Output is byte-compatible with NerlPlanner (`json.dumps(indent=4)`), `model_sha` keys
are computed like `Worker.get_sha()`, unknown keys are preserved everywhere and
unchanged workers are written back verbatim. `cargo test` round-trips every JSON file in
`inputJsonsFiles/` and `examples/`.

## `nerl_theme` API

```rust
nerl_theme::install(&ctx);                      // fonts + image loaders (once)
nerl_theme::apply(&ctx, ThemeMode::Dark);       // visuals
let c = nerl_theme::colors(mode);               // surfaces, text, accents
nerl_theme::paint::{capsule, edge, glass, glow_ellipse, hud_brackets, gauge, sparkline, space_background};
nerl_theme::paint::{api_port, api_port_rect};   // the main server's docked API endpoint pill
nerl_theme::widgets::{card, hud_tile, badge, primary_button, page_header, caption, brand_header};
nerl_theme::anim::{pulse, phase, hover, set_reduce_motion};
nerl_theme::icons::GRAPH;                       // Phosphor icons
nerl_theme::assets::{logo, mark, app_icon};
```

Fonts and their licenses live in `assets/fonts/`.
