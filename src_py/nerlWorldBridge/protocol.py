################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
NerlWorld bridge protocol: newline-delimited JSON over stdin/stdout.

Every line written to stdout is exactly one JSON object. Two kinds exist:

* responses  - ``{"event": "response", "id": <n>, "ok": true, "data": {...}}``
               or ``{"event": "response", "id": <n>, "ok": false, "error": {...}}``
* events     - ``{"event": "<kind>", ...}`` emitted asynchronously
               (log, step, progress, phase, phase_results, fl_round, error, finished, ready).

Protocol 2 adds the remote-controller commands (hello, preflight, stage_query, stage_put,
workdir_create, results_list, file_read, cleanup; see staging.py and docs/RemoteController.md)
and the ``capabilities`` list of ``ready``. Unknown fields must be ignored by both sides.

Commands read from stdin look like ``{"id": <n>, "cmd": "<name>", "args": {...}}``.
The Rust side (src_rs/nerl_world/src/bridge/protocol.rs) mirrors these shapes;
keep both files in sync and bump PROTOCOL_VERSION on breaking changes.
"""

import json
import math
import threading
import traceback

# Protocol 2 (Nerlnet 1.7.3) adds the remote-controller commands below; every
# protocol 1 command and event is unchanged, so a protocol 1 client keeps working.
PROTOCOL_VERSION = 2
# 1.1: discover, device_sessions, end_session, run option end_session_after_run
# 1.2: protocol 2 - hello, preflight, stage_query/stage_put, workdir_create, results_list,
#      file_read, cleanup; init accepts base_dir; `bridge.py probe`
# 1.3: detached runs - run_spawn, runs_list, kill_run, detach; the run host (runhost.py),
#      `bridge.py --attach`, `runs`, `kill`, `gc`; event lines carry "seq" from a run host
BRIDGE_VERSION = "1.3.0"

# Features a protocol 2 bridge announces in `ready` and `hello` (clients test these, never the
# version numbers). "detach": run hosts that outlive the connection (run_spawn, --attach with
# replay by sequence number, runs/kill/gc).
CAPABILITIES = ("hello", "preflight", "stage", "workdir", "fetch", "cleanup", "base_dir", "session_end",
                "detach", "runs")

# Commands handled synchronously by the stdin loop (never queued behind a run).
# The remote-controller transfer commands are short (one chunk each) and must not wait for a phase.
IMMEDIATE_COMMANDS = ("ping", "env", "cancel", "shutdown", "detach",
                      "hello", "stage_query", "stage_put", "workdir_create", "results_list", "file_read",
                      "runs_list")
# Commands executed sequentially by the session worker thread.
SESSION_COMMANDS = ("init", "send_jsons", "run_phase", "run_all", "export", "statistics", "end_session")
# Commands answered from a thread of their own (network queries that may run during a run).
BACKGROUND_COMMANDS = ("discover", "device_sessions", "preflight", "cleanup", "run_spawn", "kill_run")
ALL_COMMANDS = IMMEDIATE_COMMANDS + SESSION_COMMANDS + BACKGROUND_COMMANDS

# Ordered steps of a single experiment phase (mirrors ApiServer.run_current_experiment_phase).
PHASE_STEPS = ("send_data", "set_phase", "casting", "processing", "statistics")


class ProtocolError(Exception):
    """Raised when a command line cannot be parsed or is malformed."""


class Command():
    def __init__(self, cmd_id, name: str, args: dict):
        self.id = cmd_id
        self.name = name
        self.args = args

    def __repr__(self):
        return f"Command(id={self.id}, name={self.name}, args={self.args})"


def parse_command(line: str) -> Command:
    """Parse one stdin line into a Command, raising ProtocolError with a readable message."""
    line = line.strip()
    if not line:
        raise ProtocolError("empty command line")
    try:
        obj = json.loads(line)
    except json.JSONDecodeError as err:
        raise ProtocolError(f"invalid JSON: {err.msg} (column {err.colno})")
    if not isinstance(obj, dict):
        raise ProtocolError("command must be a JSON object")
    name = obj.get("cmd")
    if not isinstance(name, str) or not name:
        raise ProtocolError("missing 'cmd' field")
    if name not in ALL_COMMANDS:
        raise ProtocolError(f"unknown command '{name}' (known: {', '.join(ALL_COMMANDS)})")
    args = obj.get("args", {})
    if args is None:
        args = {}
    if not isinstance(args, dict):
        raise ProtocolError("'args' must be a JSON object")
    return Command(obj.get("id"), name, args)


def to_jsonable(value):
    """
    Recursively convert numpy / pandas / tuple-keyed structures into plain JSON types.
    NaN and +-inf become None so that the output is strict JSON.
    Duck-typed so that importing this module never requires numpy.
    """
    if value is None or isinstance(value, (bool, str)):
        return value
    if isinstance(value, int):
        return value
    if isinstance(value, float):
        return value if math.isfinite(value) else None
    if isinstance(value, dict):
        return {_key_to_str(k): to_jsonable(v) for k, v in value.items()}
    if isinstance(value, (list, tuple, set)):
        return [to_jsonable(v) for v in value]
    if hasattr(value, "tolist"):   # numpy arrays and numpy scalars
        return to_jsonable(value.tolist())
    if hasattr(value, "item"):
        return to_jsonable(value.item())
    return str(value)


def _key_to_str(key) -> str:
    if isinstance(key, tuple):
        return "/".join(str(k) for k in key)
    return str(key)


class Emitter():
    """
    Thread-safe writer of protocol lines to the (private) protocol stream.

    Envelope: with ``sequence=True`` every line carries ``"seq": n`` (1, 2, ...), a number the
    client may use to resume a stream (M2 run host: attach from a sequence number, events
    re-sent during a replay carry ``"replay": true``). Clients ignore fields they do not know,
    so adding the envelope never breaks a protocol 1 or 2 client.
    """

    def __init__(self, stream, sequence: bool = False):
        self.stream = stream
        self.lock = threading.Lock()
        self.sequence = sequence
        self.seq = 0

    def emit(self, event: str, **fields):
        obj = {"event": event}
        obj.update(fields)
        self._write(obj)

    def write_raw(self, line: str):
        """Write an already serialized protocol line (a relay passing lines through)."""
        with self.lock:
            try:
                self.stream.write(line + "\n")
                self.stream.flush()
            except (BrokenPipeError, ValueError):
                pass

    def respond_ok(self, cmd_id, data=None):
        self._write({"event": "response", "id": cmd_id, "ok": True, "data": data if data is not None else {}})

    def respond_error(self, cmd_id, error: dict):
        self._write({"event": "response", "id": cmd_id, "ok": False, "error": error})

    def _write(self, obj: dict):
        with self.lock:
            if self.sequence:
                self.seq += 1
                obj["seq"] = self.seq
            line = json.dumps(to_jsonable(obj), separators=(",", ":"))
            try:
                self.stream.write(line + "\n")
                self.stream.flush()
            except (BrokenPipeError, ValueError):
                pass  # the GUI went away; nothing sensible left to do


def describe_exception(err: BaseException, context: dict = None) -> dict:
    """Build the error payload (message, kind, traceback, actionable hint)."""
    context = context or {}
    payload = {
        "kind": type(err).__name__,
        "message": str(err) or type(err).__name__,
        "traceback": "".join(traceback.format_exception(type(err), err, err.__traceback__)),
        "hint": getattr(err, "hint", "") or hint_for_exception(err, context),
    }
    # NerlnetSyncError / NerlnetTimeoutError / NerlnetMainServerError carry extra context.
    for attr in ("reason", "timeout"):
        value = getattr(err, attr, None)
        if value not in (None, ""):
            payload[attr] = str(value)
    return payload


def hint_for_exception(err: BaseException, context: dict) -> str:
    """Translate common failures into a suggested fix shown in the NerlWorld UI."""
    text = f"{type(err).__name__}: {err}".lower()
    main_server = context.get("main_server", "the main server")
    python = context.get("python", "python3")
    if isinstance(err, ModuleNotFoundError) or "no module named" in text:
        missing = getattr(err, "name", None) or "a package"
        return (f"Python package '{missing}' is missing in the selected interpreter. "
                f"Install the requirements: {python} -m pip install -r src_py/requirements.txt "
                f"(or run ./NerlnetJupyterLaunch.sh once to create the Nerlnet venv).")
    if "connection refused" in text or "connectionerror" in text or "max retries exceeded" in text \
            or "failed to establish a new connection" in text:
        return (f"Cannot reach {main_server}. Make sure NerlnetRun.sh is running on every device "
                f"(Cluster tab -> Launch) and that the IPs in the DC file are correct.")
    if "timed out" in text or "timeout" in text:
        return (f"{main_server} did not answer in time. Check the Nerlnet logs on the devices "
                f"(Cluster tab) - a crashed entity or a wrong IP is the usual cause.")
    if "batch size" in text:
        return "batchSize must be identical in the DC file (nerlnetSettings) and in the experiment flow JSON."
    if "address already in use" in text or ("port" in text and "busy" in text):
        return ("The apiServer port is busy. Stop the other process (an old notebook kernel?) "
                "or change the apiServer port in the DC file.")
    if isinstance(err, FileNotFoundError):
        return "A file is missing - check csvFilePath in the experiment JSON (or set a CSV override) and torch pt_path entries."
    if isinstance(err, KeyError):
        return (f"Key {err} was not found - the JSON files are probably inconsistent "
                f"(e.g. a worker listed in a sourcePiece is not defined in the DC file). Use Validate in the Setup tab.")
    if "cancel" in text:
        return "The run was cancelled. Restart Nerlnet on the devices before running again (Cluster tab -> Restart)."
    if "main server error" in text:
        return "The main server reported an error. Inspect the Nerlnet logs in the Cluster tab."
    return ""
