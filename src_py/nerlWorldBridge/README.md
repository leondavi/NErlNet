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

Tests (no cluster needed, ApiServer is faked):

```bash
python3 -m unittest discover -s src_py/nerlWorldBridge/tests -t src_py/nerlWorldBridge -v
```
