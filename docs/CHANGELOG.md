# Changelog

All notable changes to Nerlnet. Versions follow `VERSION` in the repository root.

## 1.7.5 — Serotonin — 2026-12-25

A memory and shutdown review: a node that runs one experiment after another now stays at the same
memory, frees what a deployment held as soon as it ends, and stops cleanly and quickly, even in
the middle of training.

- **Measured.** Three full-flow experiments back to back on one node give the same figures after
  each run (BEAM about 77 MB, the same process, ETS, port and atom counts, RSS within 10 MB),
  and a `/reset` brings the node back to its idle process and table counts plus the OTP services
  started on first use. SIGTERM ends the node with exit code 0, no crash dump, no VM left behind and
  ports 8484 and the entity ports free: about 1 s idle, about 3 s in the middle of training (6.2 s
  before, see below).
- **Faster, quiet stop and reset.** The deployment teardown stopped the cowboy listeners first,
  while the entities kept running and the link senders of this device were still connected to
  them. Ranch stops listeners one at a time and each one waited for its connections to linger
  (cowboy `linger_timeout`, 1 s), so a stop or reset during training took one second per listener
  and logged about a hundred `link ... failed (econnrefused)` warnings as the sources kept casting
  to the listeners already closed. The teardown now stops the entities, then their link senders
  (which closes the connections from the peer side), then the listeners: 6.2 s → 3 s for the
  full-flow cluster, no warnings.
- **Native memory.**
  - libtorch training no longer keeps a view of the NIF input binary when a mini-batch throws
    (out of memory, a `c10::Error`): the labels kept for `train_accuracy_nif` were cloned only on
    success, so a failed train left them pointing into a binary the BEAM had freed. Both cached
    tensors are now dropped on any exception.
  - A live source (TCP, UDP, HTTP, plugin) stops its native driver as soon as its process ends:
    `source_stop_nif` had no caller, so the capture and client threads and the bound socket lived
    until the resource was garbage collected, and its destructor then joined them on whichever
    scheduler collected it. A redeploy on the same port no longer depends on that.
  - A worker that fails after its native model was created (an init checkpoint that does not load,
    a distributed controller that fails at init) removes the model, and a worker that crashes
    mid-experiment has its model freed by its negotiator at once instead of at the end of the
    session (CPU and accelerator memory). A teardown still frees every model itself.
  - The worker registry is never destroyed at VM exit: `exit()` ran its destructor while dirty
    schedulers could still be inside a NIF of a registered worker, possibly after the libtorch
    statics were gone. The torch `remove_nerlworker_nif` also checks that the model is a libtorch
    worker, as the ONNX one does.
- **Erlang memory.** The initiator collects after a deployment and a reset (it idles for the whole
  experiment holding the JSONs, their decoded maps and, on the main server device, the multipart
  body with every torch model); the per-device deploy sender drops that body before watching the
  device for up to 10 minutes; a source hibernates after parsing a phase's CSV piece (the inflated
  CSV and the previous phase's batches are freed); the main server deletes the statistics table of
  an entity when its first report replaces it (7 tables per deployment in the full-flow cluster);
  frame deliverers are linked to the transport registry, so a registry restart no longer leaves
  them waiting forever; gossip consensus drops a neighbour's model for a round it already mixed
  instead of keeping it until the consensus ends.
- **apiServer memory.**
  - A new run of a phase drops the results still buffered from a run that was never processed (a
    timeout, an abort, an interrupted phase) and closes that run's tag. Before, its chunks stayed
    in memory and a retry mixed them into its own statistics.
  - `reset()` releases the last experiment: the focused experiment and the components in
    `globalVars`, the transmitter and event sync kept by the receiver module, and the federated /
    gossip records that arrived with no experiment focused (written, never read).
    `terminate()` releases the receiver's references and keeps the experiments for their
    statistics. `initialization()` with an existing experiment name replaces the old experiment
    (with a warning) instead of failing on an assertion.
  - The statistics plots close their figure on a non-interactive backend (Agg in scripts, CI, the
    NerlWorld bridge), where `plt.show()` displays nothing and every plot kept its figure for the
    life of the process (`src_py/apiServer/nerl_plot.py`). Jupyter and windowed backends behave as
    before.
  - The NerlWorld bridge and the run host terminate the apiServer when they exit, so the receiver
    port is released at once.
- **Tooling.** The Erlang/OTP version probes of the installer, `experiment_baseline.py` and the
  NerlWorld Doctor run with `ERL_CRASH_DUMP_SECONDS=0`: a probe whose reader went away no longer
  leaves an `erl_crash.dump` in the current directory. The test helper waits as long as
  `./NerlnetRun.sh daemon stop` (35 s, `NERLNET_STOP_TIMEOUT`) before killing a node and reports a
  clean stop.

## 1.7.4 — Serotonin — 2026-12-24

The federated roadmap is complete (buffered aggregation, downlink int8 deltas, global accuracy,
gossip metrics and consensus, robust aggregation in constant memory), the routing TTL check
covers failover detours, and the apps get names inside their spheres plus a round of UX fixes.

- **Asynchronous buffered aggregation (FedBuff)** (docs/DistributedLearning.md#buffered-asynchronous-aggregation).
  New opt-in `round.mode: "buffered"` for federated collaborations: clients never wait for a
  round; every `local_steps` batches they send a delta and keep training, and the server
  aggregates as soon as it holds updates of `buffer_size` distinct clients, weighting each update
  by its staleness (`polynomial` (default), `constant` or `hinge`) and dropping updates older than
  `max_staleness` versions. Works with FedAvg / FedProx (FedBuff server learning rate
  `server_lr`), the server optimizers (FedAvgM, FedAdam, FedYogi, FedAdagrad), every uplink codec,
  downlink `delta_int8` and local or central DP; robust strategies and the other paradigms are
  refused with a clear message. Final sync flushes the buffer so finishing clients end on one
  model. Each aggregation reports `mode`, `buffer_size`, `buffered_updates`, `staleness_mean`,
  `staleness_max` and `dropped_stale` (new `get_fl_rounds_df()` columns). The round mode is
  validated with the same messages in the main server, the apiServer, NerlDesigner and NerlWorld
  (shared golden vectors), and NerlDesigner's collaboration form gains the buffered round fields.
  `sync` stays the default; existing experiments run exactly as before.
- **Federated metrics and gossip consensus** (docs/DistributedLearning.md#observability).
  Federated rounds report `global_accuracy`, the sample-weighted accuracy of the same pre-step
  forward pass that gives `global_loss`, for classification models: libtorch and ONNX Runtime
  workers measure it (new `train_accuracy_nif`, asked only on the first batch of each global
  model), hierarchical aggregators forward it, and it is a new `get_fl_rounds_df()` column charted
  in NerlWorld. ONNX training artifacts now include the predictions output
  (`generate_training_artifacts.py --no-predictions-output` writes the old loss-only model).
  Every gossip mix reports the neighbours mixed and silent and the consensus distance to the
  apiServer (`/gossipMix`, `Stats.get_gossip_mixes_df()`, `get_gossip_consensus()`) and to the
  NerlWorld Federated tab, which now also appears for gossip-only runs. New gossip
  `topology.final_consensus: "average"`: when their data ends the peers run the Metropolis rounds
  needed to shrink their disagreement by `consensus_tol` (computed from the topology, any
  connected graph), then adopt the leader's model, so every peer ends the phase with the same
  model. The default `none` keeps the previous behaviour.
- **Downlink `delta_int8`** (docs/DistributedLearning.md#privacy-and-compression).
  `compression.downlink: "delta_int8"` sends the int8 change of the global model (about 4x fewer
  downlink bytes than float32; 3.9x in the FedAvg example with the same loss curve) and the server
  applies the same reconstruction itself, so clients hold the server's model bit for bit;
  server-side error feedback keeps it within one quantization step of the aggregated model. Deltas
  carry the version they apply to: late joiners, rejoining clients and clients that missed a
  model (new `fl_resync` message) get the full float32 model, hierarchical aggregators re-encode
  for their children, and round records report `downlink_full`. NerlDesigner, NerlWorld and the
  Python validator now offer and check exactly the runtime's codecs (NerlDesigner's uplink list
  lacked `int8_stochastic`, `topk`, `randk` and `delta_int8`; NerlWorld no longer offers
  uplink-only codecs for the downlink). A federated client no longer lowers its model version
  when an older model answers a pending update.
- **TTL validation covers failover detours** (docs/Routing.md#ttl). A detoured frame keeps its
  TTL, and the path of the loop-free alternate can be longer than the primary one. With failover
  on (frame wire), validation now also computes the longest path with one detour; a
  `nerlnetSettings.routing.ttl` that covers every forwarding path but not that one gives a warning
  that names the path and the minimum TTL (`... should be at least 5, the longest path with one
  failover detour (...)`). Before, a detoured frame could expire without notice. The Erlang,
  Python (`router_policies.py`) and Rust (`nerl_model`) validators agree; the routing golden
  vectors gain a `longestDetour` field and four detour cases, and NerlDesigner offers its *Raise
  the frame hop limit* quick fix for the warning too. Configurations without failover validate
  exactly as before.
- **Robust aggregation in constant extra memory** (docs/DistributedLearning.md#privacy-and-compression).
  The median, trimmed mean and Krum / Multi-Krum kernels are column blocked: they read the stored
  updates in place, a block of coordinates at a time, instead of copying every update to double
  precision when a round closes (float32 model of 1M weights, 64 updates: 524 MB → 4 MB extra), and
  Krum distances run about 3x faster. Median and trimmed mean give the same bits as before. Krum
  distances are now computed without fused multiply-add, identical on every platform and equal to
  the pure Erlang fallback (which is column blocked as well: about 15x less memory, Krum 2.5-4x
  faster); a non-finite distance raises a clear `nerltensor_error`. New benchmark target
  `nerltensor_robust_bench`.
- **Apps**: NerlDesigner keeps the bundled examples as shipped. An example opens read-only
  (*Example (read-only)* in the top bar); the first edit or Save offers **Save a copy** into
  `~/.nerlnet/json` (`<example>_copy`, never replacing an existing folder without consent, and a
  relative dataset path becomes absolute so the copy keeps its data), and nothing is ever written
  into the bundled folders. A new plain **New cluster** wizard (Overview, File › New cluster…,
  ⇧⌘N, the command palette) builds a cluster in four steps (devices, workers and model, data
  flow, review) that passes validation as created. In NerlWorld, a remote run refused because
  the main server host is busy now opens *The main server host is busy*, with **Reattach to the
  running experiment**, **Stop the run on the host…** (asks first), **Retry** and **Details**,
  also on the failed run's card (`nerlworld --dialog remote-busy` shows it with a sample).
- **Names inside the spheres** (NerlDesigner cluster canvas, NerlWorld network map, SVG export).
  Every entity sphere shows its name inside, on a dense coloured core in the heading face with at
  least 4.5:1 contrast, and grows to fit it, with one radius and one font per role so rows stay
  even (short names are drawn larger, slightly long ones slightly smaller). A name too long even
  for the role's largest sphere keeps the role icon inside and goes beside the sphere in a glass
  side label with a hue dot, placed clear of other spheres, tubes, worker combs, sync arcs and
  labels, shortened in the middle so the trailing index stays readable. Tubes plug into the glass
  rim; hit-testing, device frames, layouts and the SVG export use the new sizes. Checkboxes are
  clearly visible in the light theme (3:1 box edge, accent check mark), and radio buttons,
  buttons and fields get a visible edge on white. The NerlWorld run page's cluster map shows names and
  counters whole at normal window sizes ("mainServer", "293 msgs in · 302 out" instead of
  "main…ver", "293 m…out"): the map takes the full width with the timeline below, capsules grow
  with their column and never overlap, a long counter breaks onto a second line, and the map grows
  with its tallest column.

- **Website and docs**: a "Federated learning that keeps up with real devices" capability card,
  buffered aggregation in the federated server's state machine walk-through, the New cluster
  wizard, read-only examples and busy-host actions in the app guides, and refreshed NerlDesigner
  screenshots with names inside the spheres. docs/DistributedLearning.md gains the buffered
  aggregation and gossip final consensus sections, and its roadmap now lists only split learning,
  federated distillation, secure aggregation and privacy accounting.
- **Transport between the ApiServer and the main server** (docs/DataPath.md#between-the-apiserver-and-the-main-server).
  A review with an end-to-end benchmark and fault injection on a real node. Uploads of source data
  are 3-6x faster (zlib level 1 by default, `NERLNET_CSV_ZLIB_LEVEL`; the next source is compressed
  while the current one is sent). The ApiServer's receiver keeps connections alive (Linux: acks
  1,672 -> 5,809/s, 4 MB results chunks 133 -> 263 MB/s) instead of a TCP connection per message,
  which could use up a host's ports, and results chunks decode about 3x faster. Legacy json results
  are written about 30x faster with the same bytes (a 20,000-result prediction phase in 0.7 s
  instead of 17-29 s). An ApiServer that restarts or is unreachable for a few seconds no longer
  loses results or the ack that ends a phase (retries for up to 15 s, then a fast fallback). Phase
  results take about 60% less memory and the end-of-phase statistics are several times faster with
  many workers (320k results: decode 2.77 -> 1.22 s, peak memory 398 -> 132 MB), with the same
  values. Bugs fixed: a request could fail on a connection the main server was closing for
  idleness; a phase update during casting corrupted the running phase, and `updateCSV` or
  `startCasting` during casting left the requester waiting forever (now `409 Busy`); a phase waited
  forever when its session ended, the device was reset or the node died (now a clear
  `NerlnetMainServerError`); a control message was dropped after about 300 ms of connect failures
  and hung the run (now about 5.5 s of retries); NerlWorld's live federated rounds skipped or
  repeated rounds with several collaborations. New opt-in `NERLNET_RECEIVER_ALLOWED_HOSTS` keeps
  other hosts from failing or stopping a run (docs/Discovery.md).
- **CI**: the macOS jobs run on `macos-15` with Python 3.12 (GitHub retired `macos-14`), the
  installer passes Ubuntu's shellcheck 0.9, the installer test no longer needs a `build/` folder,
  and the Rust code passes clippy 1.101.

## 1.7.3 — Serotonin — 2026-12-24

NerlWorld can run with the main server on another computer, plus a round of reliability fixes.

- **NerlWorld with the main server on another host** (docs/RemoteController.md). NerlWorld can
  run on one computer while the main server and its API endpoint run on a host reached over SSH:
  Doctor › *Main server connection* › *SSH host* (`"controller"` in `nerlworld.json`), or
  `nerlworld --controller ssh://user@host:port` for one session. For each run NerlWorld starts
  `nerlnet bridge` on the host, checks the devices from there, uploads the model files (including
  ONNX external data and training artifacts) and the dataset into a cache on the host keyed by
  sha256 (resumable, verified, uploaded once for a whole sweep), runs the experiment in a work
  directory there, and fetches the results into the local run folder, so Results, Compare and
  Export work unchanged. The manifest records the host, run id and remote versions. The Doctor
  gains *Remote controller* checks (login, Nerlnet and Python on the host, the main server address,
  the API port, a bridge round trip) and turns ssh errors into fixes (`ssh-copy-id`, `ssh-keygen
  -R`, `nerlnet upgrade`). Logins use your SSH keys with `BatchMode=yes`; no password is asked or
  stored and no secret is put on a command line. This is the attached mode: a dropped connection
  cancels the run, as closing NerlWorld does during a local run.
- **Remote runs survive the connection.** On the main server's host each run is owned by a run
  host started detached from the SSH login (`run_spawn`, src_py/nerlWorldBridge/runhost.py); it
  numbers and keeps every event (`events.ndjson`), never cancels the run when NerlWorld goes away,
  and holds a host lock (one run per host: "busy: run X started at T from H"). When the connection
  drops, NerlWorld reconnects with backoff (2 s … 60 s, for 30 minutes), replays the events it
  missed and resends commands that did not arrive (the host ignores ids it has handled). The Run
  page has **Detach**, **Reattach** and **Stop on host**; after NerlWorld restarts, **Runs › Remote
  runs** lists the host's runs to reattach (state replay), fetch results (also of runs started
  from another computer) or stop them. Stop on host and a cancel that does not stop in time run
  `nerlnet bridge kill` on the host, which checks the run host's pid against its start time.
  `nerlnet bridge --attach RUN_ID`, `runs --json`, `kill RUN_ID` and `gc` are the host side;
  `controller.ssh.detach` (default on) and `idle_exit_min` are the settings.
- **Bridge protocol 2** (`src_py/nerlWorldBridge`, bridge 1.3): `hello`, `preflight`,
  `stage_query`, `stage_put`, `workdir_create`, `results_list`, `file_read`, `cleanup`,
  `run_spawn`, `runs_list`, `kill_run` and `detach`; `init` accepts `base_dir`; `ready` lists
  `capabilities`; a run host's lines carry a sequence number (`seq`, `replay` while replaying). Protocol 1 commands and events are unchanged.
  `nerlnet bridge` (scripts/nerlnet_bridge.sh) starts the bridge with the Nerlnet venv and keeps
  stdout for the protocol; `nerlnet bridge probe --json` prints the host facts.
- NerlWorld writes bridge commands from a writer thread, so a slow connection never blocks the
  window. Device SSH settings gain a jump host (`ssh_jump`, `ProxyJump`), and every SSH command
  separates its options from the destination with `--`.

- **Control plane hardening** (main server, initiator, access control, docs/Discovery.md).
  Remote input no longer crashes the main server (which ended the experiment): a loss batch with a
  report of wrong types, or entity statistics that are not a plain text. A token file that is
  empty or has a blank first line now refuses control requests instead of turning the token check
  off; a secret is compared as bytes (a secret that is not UTF-8 answered 500 and broke the main
  server's resets) and whole (secrets above 256 bytes were cut and always refused); a token file
  that other users can read is reported. Log messages are cut at 64 K characters, so a payload is
  never logged whole (an updateCSV piece that arrived while casting was written to the log in
  full). Replies to a rejected upload and `GET /status` failure reasons no longer show local
  paths. A deployment message of a session that already ended (a failed send to another device,
  a retried `/jsonReceived`) no longer reaches the next session. The DC atom budget counts UTF-8
  names by characters.
- **Uploads that cannot disturb a running session.** `/sendJsons` is received into a private
  staging directory and installed only when complete: a rejected or interrupted upload leaves the
  running session's JSONs and model files in place. One upload at a time per device (a concurrent
  one gets `409`); at most 256 parts and 16 GiB per request (`NERLNET_UPLOAD_MAX_PARTS`,
  `NERLNET_UPLOAD_MAX_TOTAL_MB`, `413`). An entity that stops while the deployment starts now marks
  the health `degraded`.
- A source `frequency` of 0, a negative or a non-numeric value is refused when the DC file is
  checked (`dc.json: sources[0] (s1): "frequency" must be a positive integer`); it crashed the
  source when it started.

- **Data path fixes**: a timed-out prediction batch replays the worker buffer (the phase could
  hang); the credit of a timed-out batch is returned once (each timeout used to cost a source a
  credit for good); a buffered end of stream or empty batch no longer stops the replay; checkpoint
  requests while a worker is degraded are deferred instead of blocking it; checkpoint saves are
  atomic and a checkpoint that does not fit leaves the model untouched; per-phase credit counts
  reset; a failed tile cut keeps its credit; after an `on_wait: continue` or `unselected: rebase`
  rebase, FedProx is anchored at the received global model (new `set_fedprox_anchor` NIF).
- **Frame wire fixes**: a chunked message still arriving after 30 s is delivered (the reassembly
  timeout restarts with every chunk); a router waits for room at most 5 s per forwarded request;
  failover on an emulated link detours instead of dropping; idle frame deliverers release memory;
  `localFastPath` keeps order behind chunked messages; `ttl_expired` and router receive counts are
  per message.
- **Federated fixes**: hierarchical aggregation rebuilds a child delta on a parent model adopted
  mid-round; aggregator round records no longer replace the root round in the FL database and
  charts; fusers and gossip peers ignore predictions or models with other dims instead of crashing;
  strategy and participation parameters are validated before deploy in Erlang and Python with the
  same rules and messages (bad values used to crash at runtime); tiles numbers are read the same
  way in Erlang and Python.
- **Apps**: NerlWorld starts Nerlnet on managed devices when you press Run (Start Nerlnet & run), a
  "Your first experiment" checklist, a command palette (Ctrl/Cmd+K) and a shortcuts window
  (Ctrl/Cmd+/), a confirmation for Stop on host, readable Disconnected and Detached states,
  Results opening the newest finished run and "Compare the latest N runs"; NerlDesigner gains a
  first-cluster checklist and Run in NerlWorld up front; both apps gain small help buttons that
  open the matching wiki page. NerlDesigner now writes the strategy parameter names the runtime
  reads (`momentum`, `beta`, `m` instead of `server_momentum`, `trim_ratio`, `multi_k`, which were
  silently ignored), renames old names on load and validates them like the runtime.
- **Website**: a friendlier first-steps path, an interactive architecture explorer (including the
  main server over SSH and a dropped-connection walk-through) and a new interactive State machines
  page.

## 1.7.2 — Serotonin — 2026-12-24

The 1.7 line is named **Serotonin**, following the release-name convention (Epinephrine,
Oxytocin, Vasopressin, Endorphins, Neuropeptide, Dopamine). The release name is kept in
`RELEASE_NAME`; `nerlnet --version` prints it.

- **The frame wire is now the default** (`nerlnetSettings.transport.wire`, docs/Routing.md). A DC
  file without a `transport.wire` setting now uses binary NerlFrames on `/nerlFrame`: small
  messages are coalesced, large ones are chunked so control messages are not stuck behind them, and
  any entity can forward. Measured with the transport benchmark: 9.6x more 1 KB messages per second
  than the legacy wire, 4.2x for broadcasts, 3.7x through three routers, and in a cluster of 111
  entities and 11 routers on one node, 15x more messages per second at 4.4x less CPU per message. Router failover (`"failover": "true"`) works without further settings, because it
  needs frames. A casting source now sends one `batchMulti` message per batch for all of its clients.
  Set `"transport": {"wire": "legacy"}` to keep the previous behaviour.
  *Compatibility.* Every 1.7.x device accepts frames, whatever its own setting. Messages to the
  apiServer always use the legacy wire. A peer that answers `404` on `/nerlFrame` is switched to the
  legacy wire for that link automatically (transport counter `link_downgrades`). Devices older than
  1.7 do not understand frames, and a 1.6 main server answers every unknown path with `200`, so
  frames sent to it would be lost without that downgrade. In a cluster with devices older than 1.7,
  set `"wire": "legacy"`.
- **Sources keep their frequency** (docs/DataPath.md). A source paces its batches on a
  microsecond schedule: 100 Hz is now 100.0 Hz (was 91 Hz), 1000 Hz is 1000 Hz (was 500 Hz), and
  frequencies above 2000 Hz are paced (were unlimited).
- **Flow control that follows the workers.** A client returns credits when its workers are done
  with a batch (trained, predicted, dropped or failed), not when it receives the batch. With flow
  control enabled a worker keeps up to `initialCredits` batches that arrive while it is busy, also
  in prediction. With `flowControl.enabled`, no batch is dropped and a source slows down to what
  its workers can do (measured: 0 dropped batches instead of 13-92 %). The default stays off;
  docs/DataPath.md recommends enabling it for CSV sources.
- **Several torch workers on one node share the CPU.** A worker without `num_threads` uses the
  libtorch default of the node divided by its torch workers (at least 1), set on every call. One
  worker's setting no longer changes the others. Measured with 4-8 workers on one node: 1.4x to
  2.8x more samples per second.
- **Model checkpoints.** `ApiServer.save_models()` / `load_models()` (main server `/saveModels`,
  `/loadModels`) save every worker's model, or the listed workers' models, on its device and load
  it back (libtorch). Files go under `<runtime>/checkpoints` or below a directory the device owner
  allows (`NERLNET_CHECKPOINT_DIRS`). The train param `init_checkpoint` starts a worker from saved
  weights.
- **Shuffle each epoch.** `nerlnetSettings.shuffleEachEpoch` (`{"enabled": true, "seed": 42}`)
  sends a CSV source's batches in a new, reproducible order every training epoch.
- **Configuration errors you can act on.** The dc and conn files are checked before a deployment.
  A mistake is reported with its JSON path, for example `dc.json: clients[0] (c1): worker "w9" is
  not defined in "workers"`, `this device (10.0.0.7) is not listed`, `entities c1 and c2 both use
  port 8083`, or `connectionsMap leaves c2 unreachable`. Before, these were crashes with stack
  traces. `GET /status` `lastError` is now one line of text. Names in the conn map or device
  entities that the DC does not define give a warning and are ignored, as before.
- **Safer on a shared LAN** (docs/Discovery.md, "Securing a Nerlnet cluster on a shared LAN"). A DC
  file can no longer exhaust the Erlang atom table and crash the node: at most 16384 names per
  deployment (`NERLNET_DC_MAX_NAMES`), and a node close to its atom limit asks to be restarted.
  `/sendJsons` limits uploads to 64 KiB per form field, 16 MiB per dc/conn JSON and 8 GiB per model
  file (`NERLNET_UPLOAD_MAX_FILE_MB`), and answers `413` above that. Two optional settings, both
  off by default, protect the control requests (`/sendJsons`, `/reset`, `/session/end`, the main
  server's `/restart`): a shared token (`NERLNET_TOKEN` or `NERLNET_TOKEN_FILE`, header
  `x-nerl-token`, sent by the ApiServer and passed on by the main server) and an allow-list
  (`NERLNET_CONTROL_ALLOW`). `daemon enable` writes both into the autostart unit (the secret stays
  in a private file).
- **Deployment failures are reported at once.** If a device fails to deploy, or cannot be reached,
  `send_jsons_to_devices()` raises `NerlnetMainServerError` naming the device and the reason. This
  also covers the main server's own device. Before, the run waited for the 180 s timeout.
- **Health in `GET /status`**: `health` (`ok` / `degraded`) and `entityFailures` show the entities
  that stopped during a run. `clock` lets clients estimate each device's clock offset.
- **Statistics without one slow entity.** A statistics request is answered after 15 s with the
  entities that replied. Before, one entity that did not answer cost the whole report after the
  120 s timeout.
- **Logs**: `NERLNET_LOG_LEVEL` sets the log level of the node (default unchanged: notice, with
  the entities at info; they used to allow debug). The daemon log `nerlnet.log` is now written and
  rotated by the node: 10 MB per file, 5 older files kept (`NERLNET_LOG_MAX_MB`,
  `NERLNET_LOG_FILES`). Standard output of the node goes to `nerlnet.console.log`.
  `NerlnetRun.sh daemon stop` waits 35 s (was 20 s) before SIGKILL, longer than the node's 30 s
  shutdown allowance (`NERLNET_STOP_TIMEOUT`).
- NerlWorld verified on real sweeps (variants across wire precision and FL strategy / Dirichlet α);
  sweeps no longer stall between runs, accuracy is the share of correctly classified samples,
  the Federated tab shows the global model, and new `--sweep` / `--quit-when-done` flags.
- Prediction statistics checked against scikit-learn: `Stats.get_accuracy_per_worker()` gives the
  share of correctly classified samples (the experiment summary's Min. / Avg. Accuracy use it instead
  of the mean of the one-vs-rest class accuracies); balanced accuracy of a class absent from the labels
  follows scikit-learn; all-NaN predictions count as wrong instead of failing the confusion matrices;
  label rows without a class (all zeros) are no longer counted as class 0; `get_confusion_matrices`
  takes a `threshold` for single-output models (0.0 for logits, e.g. `bce_logits`). Regression
  experiments report their training loss and `get_predict_regression_stats()` (MSE, RMSE, MAE, R2).
  Workers report `acc_time_training` / `average_time_training` (and the prediction pair), which were always 0.
- **Image tiles**: a fusion collaboration takes a `tiles` section (`image`, `grid`, `overlap`,
  `assignment`); the source sends every member its tile of each image (CSV and live sources, every
  policy) and the fuser fuses the members' predictions, reported as a regular worker in the
  statistics. Validated by the main server and the apiServer (`tiles.py`); new example
  `examples/tiles_fusion_synthetic` and guide `docs/ImageTiles.md`. The legacy offline tile statistics
  (`StatsTiles`) no longer count samples twice when a token has several streams, no longer depend on the
  `s<tile>_<stream>` source naming (descriptive names crashed or were mis-grouped), keep the batches
  after a missing one, and plot a single token. Fusion: a member prediction that arrived after the phase
  ended no longer leaks into the next prediction phase.
- **FedProx now works with libtorch workers**: the proximal term μ·(w − w_global) is applied per
  optimizer update (w_global = the model received at the start of the round). Before 1.7.2,
  `fedprox_mu` was ignored by libtorch workers and FedProx behaved exactly like FedAvg.
- **Federated learning, per round metrics**: every round record now carries `global_loss`, the
  loss of the round's starting global model on each client's next fresh batch (computed before the
  optimizer step, weighted by samples, no extra computation), `client_loss`, `closed_by`
  (`complete` / `deadline` / `phase_end`) and the strategy details (`pseudo_gradient_norm`, Krum
  `fallback` / `selected`, `skip_reason`). The apiServer keeps them, together with `mean_loss`,
  which it used to drop, in `get_fl_rounds_df()`, so NerlWorld's global loss and client loss
  charts are filled.
- **Federated learning, `on_wait: continue`**: the batches a client trains while its update is
  unanswered are kept (`w = global + (w_now − w_sent)`) and count in its next update. Before, the
  global model overwrote them: `continue` ended with the same model as `block`.
- **Federated learning, `participation.unselected`** (`train` default, `idle`, `rebase`, `discard`):
  what a client that is not sampled for a round (`fraction` < 1) does with its batches. With the
  default, as before, that work is replaced by the next global model.
- **Federated learning, hierarchical**: after an aggregator adopts a newer parent model during a
  round, its children's delta updates of that round (`delta`, int8, top-k) are rebuilt on the
  round's starting model instead of being answered as stale and lost.
- **Federated learning, server cost**: update norms are computed without a temporary tensor,
  robust strategies no longer compute them twice, and the encoded global model is reused for every
  join and stale answer of a version (rounds 23-47% faster, a join storm with a float16 downlink
  about 14-30x faster). `round.weighting: label_counts` is now an alias of `num_samples` (it
  gave the same weights, or the last batch only).
- Communication statistics count bytes for sources, routers and the main server (they reported 0);
  client performance statistics measure the Nerlnet VM instead of the whole machine.
- Several experiments per start are supported (new JSONs redeploy the cluster); the previous
  experiment's native models are now released on redeploy.
- `NerlnetRun.sh` can start right after a previous node stopped (only a listening socket counts as
  "port in use").
- The API server is presented as part of the main server: NerlDesigner draws one Main Server
  node with its API endpoint, and placing or moving either one moves both. The DC format and
  the runtime are unchanged (`apiServer` keeps its section and port, and the Python ApiServer
  still runs as its own process); a file that puts it on another device is kept as written and
  validation offers to move it next to the main server.

- **One-line install** on macOS, Debian and Ubuntu:
  `curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash` (new `install.sh`, also served
  by the website). It clones the latest release with its submodules into `~/NErlNet` (or updates
  an existing clone without touching local changes), runs the guided installer reading answers
  from the terminal even through the pipe, then `nerlnet doctor`. Options: `--dir`, `--version`,
  `--branch`, `--repo`, `--no-doctor`, `--dry-run`; everything else goes to the installer
  (`… | bash -s -- --yes --infra onnx`). No telemetry.
- **Guided setup with hardware detection**: `./NerlnetInstall.sh` detects the OS and version, CPU,
  memory, free disk, Apple Silicon vs Intel (and Rosetta terminals), NVIDIA GPUs with the CUDA
  version their driver supports and the CUDA runtime / cuDNN libraries, Jetson and Raspberry Pi
  boards, existing libtorch / ONNX Runtime installs (including a Python `torch` and Homebrew's
  onnxruntime), Erlang, CMake, the compiler and Rust; it shows "Detected … / Recommended …" with
  download and disk sizes and a menu (recommended, libtorch only, ONNX Runtime only, both,
  customize), then asks for the extras (Python + JupyterLab, desktop apps, PATH). Recommendations:
  MPS + CoreML on Apple Silicon, the newest pinned libtorch CUDA build the driver supports
  (cu124 / cu121 / cu118) and ONNX Runtime CUDA 12 when the runtime is installed, ONNX Runtime on
  aarch64 boards, ONNX Runtime only on low memory / disk. `--yes` accepts the recommendation;
  `--print-detection` prints it. Numbered steps with elapsed time and a final summary with the
  next commands.
- **`NerlnetBuild.sh` is merged into the installer**: `nerlnet build` / `./NerlnetInstall.sh build`
  with the same options (`--infra`, `-j`, `--build-dir`, `--rebuild`, `--clean`, `--build-type`,
  `-g`, `-DVAR=VALUE`, …); `install` runs it as its last step (new `--build-dir`). Update scripts
  that called `./NerlnetBuild.sh …` to `./NerlnetInstall.sh build …`.
- **System packages**: on Debian/Ubuntu, in an interactive terminal, the installer shows the exact
  `sudo apt-get` command and runs it only after you confirm (non-interactive or declined: printed,
  exit code 2 as before); on macOS it offers `brew install` and prints Homebrew's official install
  command when Homebrew is missing. On Ubuntu < 24.04 / Debian < 12, whose Erlang is too old, it
  offers to build OTP from source or prints the RabbitMQ / Erlang Solutions repository commands.
  `--system-deps install` without a terminal now fails before anything is written.
- New `tests/NerlnetInstallTest.sh` (suite `install`, CI job "Installer tests" on Linux and
  macOS): detection and recommendation table with fake inputs, sudo consent through a
  pseudo-terminal, dry-run, and `install.sh` against a local repository.

- **Router policies** ([Routing.md](Routing.md)): routers forward by policy tables — policy `"0"`
  (shortest path, as before) or `"1"` (ECMP: destinations balanced deterministically over equal-cost
  next hops, one fixed path per destination so per-destination order holds) — with conn
  `routing.linkCosts` / `staticRoutes` and `nerlnetSettings.routing` (`ttl` applied to new frames,
  `routeStats`, `failover`). Router `qos` (class weights, drop-oldest, staleness deadline) and
  failover to loop-free alternates when a link goes down (revert `never` / `auto`);
  `linksProperties.outages` emulates link failures. Deploy rejects an invalid routing configuration;
  validation gives the same messages in Erlang and Python (`ApiServer.validate_jsons()`, CLI
  `src_py/apiServer/router_policies.py`), with shared golden vectors. New statistics `router.*`,
  `route.<dest>.<hop>` and `link.<peer>.down` / `dropped_head` / `dropped_stale` / `detoured`
  (`Stats.get_router_stats()`, `get_route_stats()`, `get_link_stats()`). `nextHopWeights` is validated
  but not applied yet. Examples: `examples/routing_ring/`, `conn_4Router4Client4S_routing.json`.
  `conn_2R4C1S_health_david.json` fixed (r1 listed itself instead of r2; the cluster could not be
  deployed).
- **LAN discovery and sessions** ([Discovery.md](Discovery.md)): every node answers
  `NERLNET-DISCOVER` on UDP 8484 (private networks only, rate limited) with its version, hostname,
  addresses, state, session and backends; `nerlnet discover` and Python `nerl_discovery`, with a
  `/status` sweep fallback. Every `/sendJsons` starts a session and `POST /session/end` tears the
  experiment down while keeping the node ready for the next one (`ApiServer.end_session()`,
  `auto_end_session`); NerlWorld sweeps end the session after each run instead of restarting the
  daemons. NerlDesigner has a Discover hosts panel and NerlWorld a Discover & map step.
- **Transport performance**: a held request is no longer re-examined on every enqueue (flood
  throughput 66k → 287k messages/s, control p99 18 → 5 ms in the benchmark), responses are parsed
  in-process, link sockets use a 64 KiB buffer, legacy routers forward bodies without re-encoding them.
- **Reliability**: 36 validated defects fixed across the Erlang runtime, each with a regression test —
  malformed or unexpected messages no longer crash sources, clients, workers, federated roles or the
  main server; duplicate acks and retried messages are counted once; retries keep their order on
  emulated links; failover keeps frames held in link emulation; federated join floods and non-finite
  updates are handled; memory sampling and monitor processes no longer outlive their phase or client;
  the node returns to the same process and table count after every session.
- **Desktop apps**: entities drawn as half-transparent bubble spheres joined by tubes, live traffic
  particles and route overlays (ECMP paths) in NerlWorld, live router statistics, router inspector,
  the API endpoint drawn as part of the main server; UI polish (text fits its shapes, contrast, focus
  rings, plain-language labels); NerlWorld binary accuracy fixed (it showed recall).
- **Readable names**: the beginner examples and new NerlDesigner entities use `router_1`,
  `source_1`, `client_1`, `worker_1`, `fed_server`; files with short names load unchanged.
- **Website and documentation**: redrawn logo and website (plain-language tour, multi-router
  examples), new architecture figure (NerlWorld, four routers, worker → NIF bridge → C++ engine),
  refreshed wiki.

## 1.7.1 — 2026-12-23

- Transport: link senders close idle connections before the peer does, resend a request that
  hit a connection the peer had already closed, and keep per-destination order across retries;
  data links keep two requests in flight.
- Full-flow tests run without the system link and never touch `config/` or tracked files;
  baselines re-recorded on libtorch with a fixed seed and one-sided comparisons.
- `NerlnetRun.sh --device-ip`, `nerlnet doctor`, desktop app installation (`.desktop` on
  Linux, `.app` bundles on macOS) and the NerlPlanner launcher redirect to NerlDesigner.
- Website: dedicated pages for examples, NerlDesigner and NerlWorld.

## 1.7.0 — 2026-12-23

### Highlights

- **NerlDesigner** (`./NerlDesigner.sh`, `nerldesigner`) — native desktop app (Rust) to design
  clusters, workers, connection maps, experiment flows and federated / collaborative setups
  visually, with validation.
- **NerlWorld** (`./NerlWorld.sh`, `nerlworld`) — native desktop app to prepare and run
  experiments, bring clusters up locally or over SSH, monitor them live and analyse results
  (replaces NerlMonitor).
- **Federated & collaborative learning** — FedAvg, FedAvgM, FedAdam / FedYogi / FedAdagrad,
  FedProx, robust aggregation (median, trimmed mean, Krum), differential privacy, compressed
  updates, hierarchical, gossip and fusion topologies, non-IID data partitioning
  ([DistributedLearning.md](DistributedLearning.md)).
- **Backends** — libtorch workers (any layer stack incl. transformers; CPU, CUDA, Apple MPS) and
  ONNX Runtime workers (CPU, CoreML, CUDA; on-device training with training builds).
  **OpenNN was removed**: legacy worker definitions are converted to libtorch models
  automatically.
- **Live sensors** — cameras, robots and any data producer stream into Nerlnet sources over
  TCP / UDP / HTTP, an in-process C plugin API, or the Python SDK (`src_py/nerlSensors`).
- **Quantized wire formats** — NerlTensors in `float16`, `bfloat16`, `uint8` and `int8`.
- **macOS** (Apple Silicon) is a supported platform.

### Installation: per user, no sudo

- `./NerlnetInstall.sh` installs into `~/.local` (`--prefix`) and never calls `sudo`. System
  packages are detected by capability; when some are missing the installer prints the one
  command to run (apt, dnf, pacman, zypper) and exits with code 2. On macOS
  `--system-deps install` uses Homebrew.
- New `nerlnet` command (`install`, `doctor [--deep] [--json]`, `status`, `upgrade`,
  `uninstall`, `prune`, `env`, `migrate`, plus `run`, `build`, `test`, `designer`, `world`,
  `jupyter`).
- Every created file is recorded in `~/.local/share/nerlnet/manifest.tsv`; `nerlnet uninstall`
  removes exactly those files (`--purge` also removes settings, state and caches).
- Downloads (libtorch, ONNX Runtime, CMake, OTP sources, rebar3) are verified against pinned
  SHA-256 checksums; cached archives are re-verified; `--require-checksums` refuses unpinned
  archives. A lock, a plan screen with a disk-space check, and a dry-run that writes nothing.
- Python virtual environment in `~/.local/lib/nerlnet/venv` (uv when available), with extras
  `jupyter`, `torch`, `onnx`, `dev`.
- NerlDesigner / NerlWorld are installed with Linux desktop entries or macOS `.app` bundles.
- Shell startup files are edited only with consent (`--modify-path ask|yes|no`).
- See [Install.md](Install.md).

**Migration.** The `/usr/local/lib/nerlnet-lib/NErlNet` link (and `/usr/local/bin/rebar3`) of
earlier versions is no longer used by any component — there is no fallback to it. The installer
and `nerlnet migrate` detect it, remove it when it is writable by you, and otherwise print the
`sudo` commands to remove it yourself; `nerlnet doctor` warns while it exists. Deprecated
installer options (`--deps`, `--torch-dir`, `--onnx-dir`, `--torch-uninstall`,
`--onnx-uninstall`, `--no-link`) still work in 1.7 with a warning.

### Runtime

- **Private runtime directory.** Transient files (received JSONs, uploaded models, results,
  temporary data, logs) moved from the shared `/tmp/nerlnet` to `$NERLNET_RUNTIME_DIR`, else
  `~/.cache/nerlnet/run` (Linux) / `~/Library/Caches/nerlnet/run` (macOS). The directory is
  created `0700`, every component below it must be owned by the user and not group/other
  writable, and files are written with exclusive create + rename, so other local users can no
  longer plant or swap files and symlinks. The ONNX Runtime workers export temporary models into
  a private `mkdtemp` directory instead of a predictable `/tmp` path.
- **Logical wire paths.** The apiServer sends file paths relative to the receiving device's
  runtime directory (`jsons/dc.json`, `torch/models/pt/<sha>/<file>`, …); receivers map them to
  their own directory and still accept the legacy `/tmp/nerlnet/` prefix as a name. Paths with
  `..` and other absolute paths are rejected. **Mixed 1.6 / 1.7 clusters are not supported** —
  upgrade every device.
- **Datasets** default to `~/.cache/nerlnet/data` (`$NERLNET_DATA_DIR`); `csvFilePath` accepts
  `~`, `$NERLNET_DATA_DIR` and paths relative to the experiment file, and maps the old
  `/tmp/nerlnet/data/...` prefix.
- **Device IP override.** `NERLNET_DEVICE_IP` or `./NerlnetRun.sh --device-ip IP` selects this
  device in the distributed config (validated: a local IPv4 address or `127.0.0.1`), before the
  `device_ip` application value and `config/subnets.nerlconfig`. Subnet matching now considers
  every IPv4 address of an interface and prefers non-loopback ones; an unresolvable device is a
  clear startup error listing the addresses tried. Single-machine experiments no longer need
  edits to `config/subnets.nerlconfig`.
- Paths are resolved without the link everywhere: Erlang NIF loaders and config files, Python,
  the Rust apps and the scripts share one precedence (`NERLNET_HOME` / `NERLNET_PATH`, the
  enclosing checkout, `~/.nerlnet/install.conf`); rebar3 builds into `<checkout>/build/rebar`.

### Transport and results

- Link senders close idle keep-alive connections after about 4 s (below the request timeout of
  any peer) and Nerlnet listeners keep idle connections for 300 s, fixing messages lost when a
  peer had closed a reused connection.
- A request that fails on a reused connection before any response byte is re-sent once, for
  every message class (a duplicate is possible in rare cases).
- Per-destination ordering is preserved across retries: no new request is issued to a peer
  while a control / federated message to it awaits a retry, and re-queued messages keep their
  issue order. Data / bulk requests are pipelined (window 2); control / federated requests are
  never overtaken.
- Results chunks (NRES) carry a per-phase-run tag chosen by the apiServer, so a second
  `send_jsons_to_devices()` or a device restart in the same session no longer marks the next
  phase's results as stale.
- The sender refuses to compress / send frames above the receiver's inflated-size limit.

### Tools and documentation

- **NerlPlanner is deprecated.** `./NerlnetPlanner.sh` now opens NerlDesigner;
  `./NerlnetPlanner.sh --classic` still runs the classic Python planner for legacy
  OpenNN-format files only.
- CI runs per user on Ubuntu 24.04 (Erlang/OTP 28) and macOS 14, with a job that fails if
  anything calls `sudo`, a Rust job (tests + clippy) and a guard against the legacy link path.
- The Docker image is based on `ubuntu:24.04` with Erlang/OTP 28 from a key-verified apt
  repository and an unprivileged user; it does not run the installer.
- New [Install.md](Install.md); README rewritten; examples use `--device-ip 127.0.0.1` and
  `$NERLNET_DATA_DIR`.
