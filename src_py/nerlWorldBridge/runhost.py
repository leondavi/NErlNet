################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
The run host of NerlWorld's remote controller (detached runs, docs/RemoteController.md).

A run host is a process of its own on the main server's host, started detached from
the SSH login (`run_spawn`): it owns the BridgeServer and the experiment session, so
the run goes on when the connection to NerlWorld drops or NerlWorld closes. It

* writes every protocol line with a sequence number to runs/<id>/events.ndjson
  (flushed per line, fsynced at phase boundaries and when the run finished);
* serves one attached client at a time on a private unix socket (ctl.sock, mode 0600,
  in the 0700 work directory; a short path below /tmp/nw-<uid> when that path is too
  long for a socket). A client sends {"attach": {"from_seq": N, "replay": "full|state|none"}}
  first, then receives `attached`, the replayed lines (marked "replay": true),
  `replay_done` and the live stream; it sends commands like a stdio client. A newer
  client replaces the older one;
* never cancels the run when a client goes away; it ends on `detach {"end": true}` or
  `shutdown`, on SIGTERM (`nerlnet bridge kill`), or after `idle_exit_s` without a client
  while no run is in progress (finished, or never started);
* holds <workroot>/controller.lock (flock) for its lifetime: one run per host, and a
  second run is refused with "busy: run X started at T from H";
* keeps runs/<id>/state.json (pid, process start time, state, last seq, last command id).

`bridge.py --attach RUN_ID` relays stdio to the socket over SSH (`relay`); when the host
is gone it replays events.ndjson and then answers the transfer commands itself, so the
results can still be fetched.
"""

import fcntl
import hashlib
import json
import os
import queue
import signal
import socket
import subprocess
import sys
import threading
import time
from datetime import datetime

from protocol import SESSION_COMMANDS, Emitter
from staging import RUN_ID_RE, StagingError, Workroot, check_run_id

STATE_FILE = "state.json"
EVENTS_FILE = "events.ndjson"
HOST_LOG = "host.log"
SOCKET_NAME = "ctl.sock"
LOCK_FILE = "controller.lock"
LOCK_INFO = "controller.json"

DEFAULT_IDLE_EXIT_S = 1800
STATE_REPLAY_LOGS = 2000          # replay "state": every non-log event + the last 2000 log lines
SOCKET_PATH_MAX = 100             # sun_path is 104 bytes on macOS, 108 on Linux
CLIENT_SEND_TIMEOUT_S = 10.0      # a stalled client is dropped, the run goes on
SPAWN_TIMEOUT_S = 30.0
REPLAY_MODES = ("full", "state", "none")
FSYNC_EVENTS = ("phase", "finished", "phase_results")


class Busy(StagingError):
    """Another run holds the host (controller.lock)."""


class NoSuchRun(StagingError):
    """No run with that id on this host."""


# ---------------------------------------------------------------------------
# Processes, state files, the host lock
# ---------------------------------------------------------------------------
def process_start_time(pid: int) -> str:
    """The start time of a process as `ps` prints it ("" when unknown): with the pid it
    identifies the process, so a recycled pid is never signalled."""
    try:
        out = subprocess.run(["ps", "-o", "lstart=", "-p", str(int(pid))], capture_output=True, text=True,
                             timeout=5, env=dict(os.environ, LC_ALL="C")).stdout
        return " ".join(out.split())
    except (OSError, ValueError, subprocess.SubprocessError):
        return ""


def pid_alive(pid) -> bool:
    try:
        pid = int(pid)
    except (TypeError, ValueError):
        return False
    if pid <= 0:
        return False
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def host_alive(state: dict) -> bool:
    """The run host of `state` is still the same live process."""
    pid = state.get("pid")
    if not pid_alive(pid):
        return False
    started = state.get("start_time") or ""
    return not started or process_start_time(pid) == started


def read_state(run_dir: str) -> dict:
    try:
        with open(os.path.join(run_dir, STATE_FILE), encoding="utf-8") as handle:
            state = json.load(handle)
        return state if isinstance(state, dict) else {}
    except (OSError, ValueError):
        return {}


def write_json_atomic(path: str, data: dict):
    tmp = f"{path}.{os.getpid()}.tmp"
    fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as handle:
        json.dump(data, handle)
    os.replace(tmp, path)


def socket_path_for(run_dir: str) -> str:
    """ctl.sock in the work directory, or a short private path when that is too long for a socket."""
    path = os.path.join(run_dir, SOCKET_NAME)
    if len(path.encode()) <= SOCKET_PATH_MAX:
        return path
    uid = os.geteuid() if hasattr(os, "geteuid") else 0
    short_dir = f"/tmp/nw-{uid}"
    try:
        os.mkdir(short_dir, 0o700)
    except FileExistsError:
        pass
    info = os.lstat(short_dir)
    if not os.path.isdir(short_dir) or os.path.islink(short_dir) or info.st_uid != uid or info.st_mode & 0o077:
        raise StagingError(f"{short_dir} is not a private directory of yours", f"Remove it: rm -rf {short_dir}")
    digest = hashlib.sha256(os.path.abspath(run_dir).encode()).hexdigest()[:16]
    return os.path.join(short_dir, f"{digest}.sock")


class HostLock():
    """<workroot>/controller.lock, held (flock) by the run host for its whole life."""

    def __init__(self, workroot: Workroot):
        self.path = os.path.join(workroot.root, LOCK_FILE)
        self.info_path = os.path.join(workroot.root, LOCK_INFO)
        self.fd = None

    def acquire(self, info: dict):
        fd = os.open(self.path, os.O_RDWR | os.O_CREAT, 0o600)
        try:
            fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError:
            os.close(fd)
            raise busy_error(lock_info(self.info_path))
        self.fd = fd
        write_json_atomic(self.info_path, info)

    def release(self):
        if self.fd is not None:
            try:
                os.unlink(self.info_path)
            except OSError:
                pass
            os.close(self.fd)
            self.fd = None


def lock_info(info_path: str) -> dict:
    try:
        with open(info_path, encoding="utf-8") as handle:
            return json.load(handle)
    except (OSError, ValueError):
        return {}


def busy_error(info: dict) -> Busy:
    run_id = info.get("run_id", "?")
    return Busy(f"busy: run {run_id} started at {info.get('started_at', '?')} from {info.get('ui_host', '?')}",
                f"Wait until it finished, reattach to it, or stop it: nerlnet bridge kill {run_id}",
                holder=info)


def lock_holder(workroot: Workroot):
    """The controller.json of the run holding the host, None when the host is free."""
    path = os.path.join(workroot.root, LOCK_FILE)
    if not os.path.exists(path):
        return None
    fd = os.open(path, os.O_RDWR | os.O_CREAT, 0o600)
    try:
        fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        return lock_info(os.path.join(workroot.root, LOCK_INFO)) or {"run_id": "?"}
    finally:
        os.close(fd)  # closing drops a lock taken here
    return None


# ---------------------------------------------------------------------------
# The event log
# ---------------------------------------------------------------------------
class EventLog():
    """events.ndjson with an in-memory seq -> byte offset index for replays."""

    def __init__(self, path: str):
        self.path = path
        self.handle = open(path, "wb")  # a run host starts its run: a fresh log
        self.offsets = []                # offsets[seq - 1]
        self.last_seq = 0
        self.lock = threading.Lock()

    def append(self, seq: int, line: str, sync: bool = False):
        data = (line + "\n").encode("utf-8")
        with self.lock:
            self.offsets.append(self.handle.tell())
            self.handle.write(data)
            self.handle.flush()
            if sync:
                os.fsync(self.handle.fileno())
            self.last_seq = seq

    def sync(self):
        with self.lock:
            self.handle.flush()
            os.fsync(self.handle.fileno())

    def lines(self, from_seq: int, to_seq: int):
        """Lines with from_seq <= seq <= to_seq."""
        from_seq = max(1, int(from_seq))
        if from_seq > to_seq:
            return
        with self.lock:
            start = self.offsets[from_seq - 1] if from_seq - 1 < len(self.offsets) else None
        if start is None:
            return
        with open(self.path, "rb") as reader:
            reader.seek(start)
            seq = from_seq
            for raw in reader:
                if seq > to_seq:
                    break
                yield raw.decode("utf-8").rstrip("\n")
                seq += 1


def line_event(line: str) -> str:
    """The event kind of a stored line (cheap: the line starts with {"event":"...")."""
    if line.startswith('{"event":"'):
        end = line.find('"', 10)
        if end > 0:
            return line[10:end]
    try:
        return json.loads(line).get("event", "")
    except ValueError:
        return ""


def as_replay(line: str) -> str:
    return line[:-1] + ',"replay":true}' if line.endswith("}") else line


def replay_selection(lines, mode: str):
    """`full`: every line; `state`: every non-log line and the last STATE_REPLAY_LOGS log lines."""
    if mode == "none":
        return []
    lines = list(lines)
    if mode != "state":
        return lines
    log_total = sum(1 for line in lines if line_event(line) == "log")
    skip = max(0, log_total - STATE_REPLAY_LOGS)
    out = []
    for line in lines:
        if line_event(line) == "log":
            if skip:
                skip -= 1
                continue
        out.append(line)
    return out


def file_lines(path: str, from_seq: int):
    """Lines of an events.ndjson on disk with seq >= from_seq (a host that is gone)."""
    try:
        with open(path, "rb") as reader:
            for raw in reader:
                line = raw.decode("utf-8", "replace").rstrip("\n")
                if not line:
                    continue
                try:
                    seq = json.loads(line).get("seq", 0)
                except ValueError:
                    continue  # a torn last line of a killed host
                if seq >= from_seq:
                    yield line
    except OSError:
        return


# ---------------------------------------------------------------------------
# The run host
# ---------------------------------------------------------------------------
class HostEmitter(Emitter):
    """Numbers every line, logs it and sends it to the attached client. Responses to transfer
    commands (file_read chunks, ...) go to the client only, without a number."""

    def __init__(self, host):
        super().__init__(None, sequence=True)
        self.host = host
        self.transient_ids = set()

    def _write(self, obj: dict):
        from protocol import to_jsonable
        transient = obj.get("event") == "response" and obj.get("id") in self.transient_ids
        with self.lock:
            if transient:
                self.transient_ids.discard(obj.get("id"))
            else:
                self.seq += 1
                obj["seq"] = self.seq
            line = json.dumps(to_jsonable(obj), separators=(",", ":"))
            if not transient:
                event = obj.get("event")
                self.host.log.append(self.seq, line, sync=event in FSYNC_EVENTS)
                self.host.observe(obj)
            self.host.send_to_client(line)

    def write_raw(self, line: str):
        with self.lock:
            self.host.send_to_client(line)


class RunHost():
    def __init__(self, nerlnet_path: str, run_id: str, ui_host: str = "", idle_exit_s: float = DEFAULT_IDLE_EXIT_S,
                 workroot: Workroot = None, api_factory=None):
        self.nerlnet_path = nerlnet_path
        self.workroot = workroot or Workroot()
        self.run_id = check_run_id(run_id)
        self.run_dir = self.workroot.run_dir(run_id)
        self.ui_host = ui_host or "?"
        self.idle_exit_s = float(idle_exit_s)
        self.api_factory = api_factory
        self.lock = HostLock(self.workroot)
        self.client = None
        self.client_lock = threading.Lock()
        self.client_left_at = time.monotonic()
        self.exit_requested = threading.Event()
        self.cancel_on_exit = False
        self.finished = None             # {"ok", "cancelled"} once the run finished
        self.export_ids = set()
        self.seen_ids = set()
        # what the experiment session is doing, for a client that reattaches without its own
        # memory (NerlWorld restarted): new | initializing | initialized | running | finished
        self.session_state = "new"
        self.inflight = {}               # session command id -> name, until its response
        self.last_cmd_id = 0
        self.started_at = datetime.now().isoformat(timespec="seconds")
        self.state_dirty = threading.Event()
        self.listener = None
        self.socket_path = ""

    # -- start / stop --------------------------------------------------
    def start(self):
        if not os.path.isdir(self.run_dir):
            raise NoSuchRun(f"no work directory for run {self.run_id}", "Create it first (workdir_create).")
        self.lock.acquire({"run_id": self.run_id, "started_at": self.started_at, "ui_host": self.ui_host,
                           "pid": os.getpid()})
        from bridge import BridgeServer
        self.log = EventLog(os.path.join(self.run_dir, EVENTS_FILE))
        self.emitter = HostEmitter(self)
        self.server = BridgeServer(self.emitter, self.nerlnet_path, api_factory=self.api_factory, workroot=self.workroot)
        self.socket_path = socket_path_for(self.run_dir)
        if os.path.lexists(self.socket_path):
            os.unlink(self.socket_path)
        self.listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        old = os.umask(0o177)
        try:
            self.listener.bind(self.socket_path)
        finally:
            os.umask(old)
        os.chmod(self.socket_path, 0o600)
        self.listener.listen(4)
        with open(os.path.join(self.run_dir, "host.pid"), "w", encoding="utf-8") as handle:
            handle.write(str(os.getpid()))
        self.start_time = process_start_time(os.getpid())
        self.server.announce()
        self.write_state("running")
        threading.Thread(target=self._accept_loop, name="runhost-accept", daemon=True).start()

    def write_state(self, state: str, exit_code=None):
        data = {"run_id": self.run_id, "pid": os.getpid(), "start_time": getattr(self, "start_time", ""),
                "started_at": self.started_at, "ui_host": self.ui_host, "state": state,
                "ok": (self.finished or {}).get("ok"), "cancelled": (self.finished or {}).get("cancelled"),
                "last_seq": self.log.last_seq if hasattr(self, "log") else 0, "last_cmd_id": self.last_cmd_id,
                "socket": self.socket_path, "workdir": self.run_dir, "exit_code": exit_code,
                "updated_at": datetime.now().isoformat(timespec="seconds")}
        write_json_atomic(os.path.join(self.run_dir, STATE_FILE), data)

    def serve(self) -> int:
        """Wait until the host should end; returns the exit code."""
        last_state = time.monotonic()
        while not self.exit_requested.wait(0.25):
            now = time.monotonic()
            idle = self.finished is not None or self.session_state in ("new", "initialized")
            if idle and self.client is None and now - self.client_left_at >= self.idle_exit_s:
                # the run finished (or never started) and no NerlWorld came back
                self.emitter.emit("log", level="info", source="runhost",
                                  message=f"no client for {int(self.idle_exit_s)} s and no run in progress: exiting")
                break
            if self.state_dirty.is_set() or now - last_state > 5:
                self.state_dirty.clear()
                last_state = now
                self.write_state("finished" if self.finished is not None else "running")
        return self.stop()

    def stop(self) -> int:
        code = 0
        if self.finished is None and self.cancel_on_exit:
            self.server.session.cancel()
            if self.server.worker is not None:
                self.server.worker.stop(5.0)
            code = 1
        if self.finished is not None or self.cancel_on_exit:
            self.server.session.close() # receiver port, transmitter and waits released before the exit
        try:
            self.log.sync()
        except (OSError, ValueError):
            pass
        self.write_state("exited", exit_code=code)
        with self.client_lock:
            if self.client is not None:
                try:
                    self.client.close()
                except OSError:
                    pass
                self.client = None
        try:
            self.listener.close()
            os.unlink(self.socket_path)
        except OSError:
            pass
        self.lock.release()
        return code

    def request_exit(self, cancel: bool):
        self.cancel_on_exit = cancel
        self.exit_requested.set()

    # -- events ---------------------------------------------------------
    def observe(self, obj: dict):
        """Called for every logged line (under the emitter lock)."""
        event = obj.get("event")
        if event == "response" and obj.get("id") in self.inflight:
            name = self.inflight.pop(obj.get("id"))
            if name == "init" and self.session_state == "initializing":
                self.session_state = "initialized" if obj.get("ok") else "new"
        if event == "finished":
            self.session_state = "finished"
            self.finished = {"ok": bool(obj.get("ok")), "cancelled": bool(obj.get("cancelled"))}
            self.client_left_at = time.monotonic() if self.client is None else self.client_left_at
            self.state_dirty.set()
        elif event == "response" and obj.get("id") in self.export_ids and self.finished is None:
            self.finished = {"ok": bool(obj.get("ok")), "cancelled": False}
            self.state_dirty.set()

    def send_to_client(self, line: str):
        """Send one line to the attached client (callers hold the emitter lock); a failing client is dropped."""
        client = self.client
        if client is None:
            return
        try:
            client.sendall((line + "\n").encode("utf-8"))
        except OSError:
            self._drop(client)

    def _drop(self, conn):
        with self.client_lock:
            if self.client is conn:
                self.client = None
                self.client_left_at = time.monotonic()
        try:
            conn.close()
        except OSError:
            pass

    # -- clients --------------------------------------------------------
    def _accept_loop(self):
        while not self.exit_requested.is_set():
            try:
                conn, _ = self.listener.accept()
            except OSError:
                return
            threading.Thread(target=self._serve_client, args=(conn,), name="runhost-client", daemon=True).start()

    def _serve_client(self, conn):
        # one timeout for sends (a stalled client is dropped); reads simply retry on it
        conn.settimeout(CLIENT_SEND_TIMEOUT_S)
        lines = socket_lines(conn, first_line_timeout_s=CLIENT_SEND_TIMEOUT_S)
        first = next(lines, None)
        try:
            request = json.loads(first).get("attach") if first else None
        except (ValueError, AttributeError):
            request = None
        if not isinstance(request, dict):
            conn.close()
            return
        try:
            self._attach(conn, int(request.get("from_seq", 1) or 1), str(request.get("replay", "full")))
        except (OSError, ValueError):
            self._drop(conn)
            return
        for line in lines:
            if not self._command(conn, line):
                break
        self._drop(conn)

    def _attach(self, conn, from_seq: int, mode: str):
        mode = mode if mode in REPLAY_MODES else "full"
        with self.client_lock:
            old, self.client = self.client, None
        if old is not None:
            try:
                old.sendall((json.dumps({"event": "detached", "reason": "another NerlWorld attached to this run"}) + "\n").encode())
            except OSError:
                pass
            try:
                old.shutdown(socket.SHUT_RDWR)
                old.close()
            except OSError:
                pass

        def send(line):
            conn.sendall((line + "\n").encode("utf-8"))
        conn.settimeout(CLIENT_SEND_TIMEOUT_S)
        snapshot = self.log.last_seq
        send(json.dumps({"event": "attached", "run_id": self.run_id, "last_seq": snapshot,
                         "host_state": "finished" if self.finished is not None else "running",
                         "last_cmd_id": self.last_cmd_id, "host_alive": True}))
        for line in replay_selection(self.log.lines(from_seq, snapshot), mode):
            send(as_replay(line))
        with self.emitter.lock:
            # the lines logged meanwhile, then live: nothing is lost or sent twice
            if mode != "none":
                for line in self.log.lines(max(from_seq, snapshot + 1), self.log.last_seq):
                    send(as_replay(line))
            send(json.dumps({"event": "replay_done", "last_seq": self.log.last_seq, "last_cmd_id": self.last_cmd_id,
                             "session": self.session_state,
                             "inflight": [[cid, name] for cid, name in sorted(self.inflight.items())]}))
            with self.client_lock:
                self.client = conn

    def _command(self, conn, line: str) -> bool:
        """Handle one client line; False ends this client."""
        try:
            obj = json.loads(line)
        except ValueError:
            obj = None
        if not isinstance(obj, dict):
            self.server.handle_line(line)  # answered with a protocol error event
            return True
        cmd_id, name = obj.get("id"), obj.get("cmd")
        args = obj.get("args") if isinstance(obj.get("args"), dict) else {}
        if isinstance(cmd_id, int) and not isinstance(cmd_id, bool):
            if cmd_id in self.seen_ids:
                return True  # a command resent after a reconnect: already handled
            self.seen_ids.add(cmd_id)
            self.last_cmd_id = max(self.last_cmd_id, cmd_id)
        if name == "detach":
            end = bool(args.get("end", False))
            self.emitter.respond_ok(cmd_id, {"detached": True, "end": end})
            if end:
                self.request_exit(cancel=False)
            else:
                with self.emitter.lock:
                    try:
                        conn.sendall((json.dumps({"event": "detached", "reason": "detached by NerlWorld"}) + "\n").encode())
                    except OSError:
                        pass
            return False
        if name == "shutdown":
            self.emitter.respond_ok(cmd_id, {"bye": True})
            self.request_exit(cancel=True)
            return False
        if name in self.server.control:
            self.emitter.transient_ids.add(cmd_id)
        if name == "export":
            self.export_ids.add(cmd_id)
        if name in SESSION_COMMANDS and isinstance(cmd_id, int):
            with self.emitter.lock:
                self.inflight[cmd_id] = name
                if name == "init":
                    self.session_state = "initializing"
                elif name in ("send_jsons", "run_phase", "run_all") and self.session_state != "finished":
                    self.session_state = "running"
        self.server.handle_line(line)
        return True


def socket_lines(conn, first_line_timeout_s: float = None):
    """Lines read from a socket whose timeout is meant for sends: read timeouts are retried
    (except before the first line, when first_line_timeout_s is given)."""
    buf = b""
    started = time.monotonic()
    first = True
    while True:
        while b"\n" in buf:
            raw, buf = buf.split(b"\n", 1)
            first = False
            yield raw.decode("utf-8", "replace")
        try:
            data = conn.recv(65536)
        except socket.timeout:
            if first and first_line_timeout_s is not None and time.monotonic() - started > first_line_timeout_s:
                return
            continue
        except OSError:
            return
        if not data:
            return
        buf += data


def run_host(nerlnet_path: str, run_id: str, ui_host: str, idle_exit_s: float, workroot: Workroot, api_factory=None) -> int:
    """The `bridge.py host` entry point (stdout/stderr go to host.log)."""
    import logging
    from bridge import EmitterLogHandler, StdoutToLog
    host = RunHost(nerlnet_path, run_id, ui_host, idle_exit_s, workroot, api_factory)
    try:
        host.start()
    except Busy as err:
        sys.stderr.write(f"{err}\n")
        return 3
    root_logger = logging.getLogger()
    root_logger.handlers = [EmitterLogHandler(host.emitter, lambda: host.server.session)]
    root_logger.setLevel(logging.INFO)
    sys.stdout = StdoutToLog(host.emitter)
    signal.signal(signal.SIGTERM, lambda *_: host.request_exit(cancel=True))
    signal.signal(signal.SIGHUP, signal.SIG_IGN)
    return host.serve()


# ---------------------------------------------------------------------------
# Used by the stdio bridge: spawn, list, kill
# ---------------------------------------------------------------------------
BRIDGE_PY = os.path.join(os.path.dirname(os.path.abspath(__file__)), "bridge.py")


def spawn_host(workroot: Workroot, nerlnet_path: str, run_id: str, ui_host: str = "",
               idle_exit_s: float = DEFAULT_IDLE_EXIT_S, timeout_s: float = SPAWN_TIMEOUT_S) -> dict:
    """Start the run host of runs/<run_id> detached from this process and the SSH login."""
    run_dir = workroot.run_dir(run_id)
    if not os.path.isdir(run_dir):
        raise NoSuchRun(f"no work directory for run {run_id}", "Upload the inputs first (workdir_create).")
    holder = lock_holder(workroot)
    deadline = time.monotonic() + 10.0
    while holder and time.monotonic() < deadline:
        # the previous run's host may be ending right now (a sweep starts the next variant at once)
        state = read_state(workroot.run_dir(holder["run_id"])) if RUN_ID_RE.match(str(holder.get("run_id", ""))) else {}
        if state.get("state") not in ("finished", "exited"):
            break
        time.sleep(0.2)
        holder = lock_holder(workroot)
    if holder:
        raise busy_error(holder)
    for stale in (STATE_FILE, EVENTS_FILE):
        try:
            os.unlink(os.path.join(run_dir, stale))
        except OSError:
            pass
    log_path = os.path.join(run_dir, HOST_LOG)
    with open(log_path, "ab") as log:
        os.chmod(log_path, 0o600)
        proc = subprocess.Popen([sys.executable, "-u", BRIDGE_PY, "--nerlnet-path", nerlnet_path, "host",
                                 "--run-id", run_id, "--ui-host", ui_host or "?", "--idle-exit", str(float(idle_exit_s)),
                                 "--workroot", workroot.root],
                                stdin=subprocess.DEVNULL, stdout=log, stderr=subprocess.STDOUT,
                                start_new_session=True, close_fds=True, cwd=nerlnet_path)
    deadline = time.monotonic() + timeout_s
    while time.monotonic() < deadline:
        state = read_state(run_dir)
        if state.get("pid") == proc.pid and state.get("state") == "running" and os.path.exists(state.get("socket", "")):
            threading.Thread(target=proc.wait, daemon=True).start()  # reap it if it ends before this bridge
            return {"run_id": run_id, "pid": proc.pid, "socket": state["socket"], "workdir": run_dir,
                    "started_at": state.get("started_at")}
        code = proc.poll()
        if code is not None:
            tail = _tail(log_path)
            if code == 3 and "busy:" in tail:
                raise busy_error(lock_holder(workroot) or {})
            raise StagingError(f"the run host exited at once (code {code}): {tail}",
                               f"See {log_path} on the host.")
        time.sleep(0.05)
    proc.kill()
    raise StagingError(f"the run host did not start within {int(timeout_s)} s", f"See {log_path} on the host.")


def _tail(path: str, limit: int = 600) -> str:
    try:
        with open(path, "rb") as handle:
            handle.seek(0, os.SEEK_END)
            size = handle.tell()
            handle.seek(max(0, size - limit))
            return handle.read().decode("utf-8", "replace").strip()
    except OSError:
        return ""


def runs_report(workroot: Workroot) -> dict:
    """Every run directory with its host state: {"runs": [...], "lock": holder or null}."""
    runs = []
    if os.path.isdir(workroot.runs):
        for name in sorted(os.listdir(workroot.runs)):
            run_dir = os.path.join(workroot.runs, name)
            if not RUN_ID_RE.match(name) or not os.path.isdir(run_dir) or os.path.islink(run_dir):
                continue
            state = read_state(run_dir)
            alive = bool(state) and state.get("state") != "exited" and host_alive(state)
            results = os.path.join(run_dir, "results", "results.json")
            runs.append({"run_id": name, "state": (state.get("state") if alive else ("exited" if state else "staged")),
                         "alive": alive, "ok": state.get("ok"), "cancelled": state.get("cancelled"),
                         "started_at": state.get("started_at"), "ui_host": state.get("ui_host"),
                         "last_seq": state.get("last_seq", 0), "exit_code": state.get("exit_code"),
                         "has_results": os.path.isfile(results), "workdir": run_dir,
                         "mtime": int(os.stat(run_dir).st_mtime)})
    return {"runs": runs, "lock": lock_holder(workroot)}


def kill_run(workroot: Workroot, run_id: str, grace_s: float = 8.0) -> dict:
    """SIGTERM the run host (it cancels the run and ends), SIGKILL after grace_s. The pid is
    signalled only when its start time matches state.json."""
    run_dir = workroot.run_dir(run_id)
    state = read_state(run_dir)
    if not state:
        raise NoSuchRun(f"no run host state for {run_id}", "Nothing to stop.")
    pid = int(state.get("pid") or 0)
    if state.get("state") == "exited" or not host_alive(state):
        return {"run_id": run_id, "killed": False, "was_running": False}
    os.killpg(pid, signal.SIGTERM) if _own_group(pid) else os.kill(pid, signal.SIGTERM)
    deadline = time.monotonic() + grace_s
    while time.monotonic() < deadline:
        if not pid_alive(pid) or read_state(run_dir).get("state") == "exited":
            return {"run_id": run_id, "killed": True, "was_running": True, "forced": False}
        time.sleep(0.1)
    try:
        os.killpg(pid, signal.SIGKILL) if _own_group(pid) else os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    data = read_state(run_dir)
    data.update(state="exited", exit_code=-9)
    write_json_atomic(os.path.join(run_dir, STATE_FILE), data)
    return {"run_id": run_id, "killed": True, "was_running": True, "forced": True}


def _own_group(pid: int) -> bool:
    try:
        return os.getpgid(pid) == pid
    except OSError:
        return False


# ---------------------------------------------------------------------------
# The relay of `bridge.py --attach`
# ---------------------------------------------------------------------------
def relay(nerlnet_path: str, workroot: Workroot, run_id: str, from_seq: int, mode: str, out_stream, in_stream,
          server_factory) -> int:
    """
    Connect this stdio session to the run host's socket. When the host is gone (or goes
    away), replay its log and then answer the transfer commands here (server_factory(emitter)
    builds a BridgeServer), so the results can be fetched.
    """
    emitter = Emitter(out_stream)
    run_id = check_run_id(run_id)
    run_dir = workroot.run_dir(run_id)
    state = read_state(run_dir)
    if not os.path.isdir(run_dir):
        emitter.emit("error", kind="NoSuchRun", message=f"no run {run_id} on this host", traceback="",
                     hint="The run's work directory was removed (retention) or the run id is wrong.")
        return 3
    conn = None
    if state and state.get("state") != "exited" and host_alive(state):
        try:
            conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            conn.connect(state.get("socket", ""))
            conn.sendall((json.dumps({"attach": {"from_seq": int(from_seq), "replay": mode}}) + "\n").encode())
        except OSError:
            conn = None
    inbox = queue.Queue()

    def read_stdin():
        for line in iter(in_stream.readline, ""):
            inbox.put(line)
        inbox.put(None)
    threading.Thread(target=read_stdin, name="relay-stdin", daemon=True).start()
    pending = []
    if conn is not None:
        ended = threading.Event()

        def pump():
            for line in socket_lines(conn):
                emitter.write_raw(line)
            ended.set()
        threading.Thread(target=pump, name="relay-pump", daemon=True).start()
        while not ended.is_set():
            try:
                line = inbox.get(timeout=0.05)
            except queue.Empty:
                continue
            if line is None:
                # NerlWorld went away (or the connection dropped): the run goes on
                try:
                    conn.shutdown(socket.SHUT_RDWR)
                except OSError:
                    pass
                conn.close()
                return 0
            try:
                conn.sendall(line.encode("utf-8"))
            except OSError:
                pending.append(line)
                break
        # the host closed the connection: a newer client replaced us, a detach, or the host ended
        deadline = time.monotonic() + 3.0
        while time.monotonic() < deadline:
            state = read_state(run_dir)
            if state.get("state") == "exited" or not host_alive(state):
                break
            time.sleep(0.1)
        conn.close()
        if state.get("state") != "exited" and host_alive(state):
            return 0  # still running (replaced or detached)
        emitter.emit("host_exited", code=state.get("exit_code"))
    else:
        last = read_state(run_dir)
        emitter.emit("attached", run_id=run_id, last_seq=last.get("last_seq", 0), host_state=last.get("state", "staged"),
                     last_cmd_id=last.get("last_cmd_id", 0), host_alive=False)
        last_seq = last.get("last_seq", 0) or 0
        for line in replay_selection(file_lines(os.path.join(run_dir, EVENTS_FILE), int(from_seq)), mode):
            emitter.write_raw(as_replay(line))
            try:
                last_seq = max(last_seq, json.loads(line).get("seq", 0))
            except ValueError:
                pass
        emitter.emit("replay_done", last_seq=last_seq, last_cmd_id=last.get("last_cmd_id", 0), session="exited",
                     inflight=[])
        emitter.emit("host_exited", code=last.get("exit_code"))
    # the host is gone: serve the transfer commands (results_list, file_read, ...) here
    server = server_factory(emitter)
    while True:
        line = pending.pop(0) if pending else inbox.get()
        if line is None:
            break
        try:
            obj = json.loads(line)
            name = obj.get("cmd")
        except (ValueError, AttributeError):
            obj, name = {}, None
        if name in ("detach", "shutdown"):
            emitter.respond_ok(obj.get("id"), {"bye": True})
            break
        if not server.handle_line(line):
            break
    return 0
