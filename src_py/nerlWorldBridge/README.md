# nerlWorldBridge

The bridge between NerlWorld (`src_rs/nerl_world`) and the Python ApiServer.
NerlWorld starts it inside the Nerlnet virtualenv:

```bash
python3 -u src_py/nerlWorldBridge/bridge.py --nerlnet-path /path/to/NErlNet
```

and talks newline-delimited JSON on stdin/stdout:

* commands: `{"id": 1, "cmd": "init", "args": {...}}` – `ping`, `env`,
  `init`, `send_jsons`, `run_phase`, `run_all`, `statistics`, `export`,
  `cancel`, `shutdown`, and (bridge 1.1) `end_session`, `device_sessions`,
  `discover` (devices and sessions, see [docs/Discovery.md](../../docs/Discovery.md));
  the run option `end_session_after_run` ends the session on every device after
  the last phase, so the devices take the next run without a daemon restart;
* responses: `{"event": "response", "id": 1, "ok": true, "data": {...}}`;
* events: `ready` (protocol, bridge_version, commands), `log`, `step`, `progress`, `phase`, `phase_results`,
  `fl_round`, `error` (kind, message, traceback, hint, reason, timeout),
  `finished`.

Protocol 2 (bridge 1.2, Nerlnet 1.7.3) adds the remote-controller commands
used when NerlWorld runs on another computer and starts the bridge on the
main server's host over SSH (`nerlnet bridge`, see
[docs/RemoteController.md](../../docs/RemoteController.md)): `hello`,
`preflight`, `stage_query` / `stage_put` (chunked, resumable upload into a
cache keyed by sha256), `workdir_create`, `results_list` / `file_read`
(fetching results) and `cleanup` (retention). `init` accepts `base_dir`, and
`ready` lists `capabilities`. Refused transfer commands are answered with an
error response, never broadcast as an `error` event. `bridge.py probe --json
[--bind IP:PORT]` prints the host facts as one JSON line.

Detached runs (bridge 1.3): `run_spawn` starts a run host (`runhost.py`, `bridge.py host`)
that owns the run, numbers every line (`seq`) into `events.ndjson` and serves one client at a
time on a private unix socket; `bridge.py --attach RUN_ID [--from-seq N] [--replay
full|state|none]` relays stdio to it (and replays the log of a host that is gone).
`bridge.py runs --json`, `kill RUN_ID` and `gc` manage the runs of the host; `runs_list`,
`kill_run` and `detach` are the protocol commands.

Partial results: when a results chunk of a phase never reaches the ApiServer it
flags the phase (`results_partial`, `missing_results_chunks`). The bridge
forwards both per phase, in the `phase_results` record (also saved in
`results.json`, with a warning line) and in the `phase` event of state
`finished`; NerlWorld shows a "Partial results" badge with the missing chunk ids.

Everything ApiServer prints is turned into `log` events; file descriptor 1 is
redirected to stderr so stdout stays a clean protocol channel. The protocol
is implemented in `protocol.py` and mirrored in
`src_rs/nerl_world/src/bridge/protocol.rs` – keep them in sync.

| File | Purpose |
|------|---------|
| `bridge.py` | entry point, stdio setup, command dispatch, session worker thread |
| `protocol.py` | command parsing, JSON-safe serialisation, error payloads and suggested fixes |
| `session.py` | `ExperimentSession`: drives ApiServer like the notebooks, step tracking, timeouts/cancel, FL round watcher |
| `results.py` | statistics → phase records, `results.json` and per-phase CSV files |
| `env_check.py` | interpreter / package report (stdlib only; also `python env_check.py`) |
| `staging.py` | remote-controller work root: content-addressed upload cache, work directories, results fetch, retention |
| `probe.py` | host facts for `hello` and `bridge.py probe` (stdlib only) |
| `runhost.py` | detached run host (event log, socket, replay, host lock), `--attach` relay, runs / kill |

Tests (no cluster needed, ApiServer is faked):

```bash
python3 -m unittest discover -s src_py/nerlWorldBridge/tests -t src_py/nerlWorldBridge -v
```
