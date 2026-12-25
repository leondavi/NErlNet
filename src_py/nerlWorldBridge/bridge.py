#!/usr/bin/env python3
################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
NerlWorld bridge - lets the NerlWorld desktop app (src_rs/nerl_world) drive the
Python ApiServer without re-implementing the Nerlnet experiment protocol.

Usage (normally spawned by NerlWorld inside the Nerlnet virtualenv):

    python3 src_py/nerlWorldBridge/bridge.py --nerlnet-path /path/to/NErlNet
    python3 src_py/nerlWorldBridge/bridge.py probe --json [--bind IP:PORT ...]

On the main server's host NerlWorld starts it over SSH through `nerlnet bridge`
(scripts/nerlnet_bridge.sh, docs/RemoteController.md); the protocol is the same.

Protocol: newline-delimited JSON, commands on stdin, responses/events on stdout
(see protocol.py). Everything else that would normally be printed - ApiServer
prints, logging, Flask output - is turned into "log" events or sent to stderr
so that stdout stays a clean protocol channel.
"""

import argparse
import io
import json
import logging
import os
import queue
import re
import socket
import sys
import threading
from concurrent.futures import ThreadPoolExecutor

BRIDGE_DIR = os.path.dirname(os.path.abspath(__file__))
if BRIDGE_DIR not in sys.path:
    sys.path.insert(0, BRIDGE_DIR)

from protocol import (ALL_COMMANDS, BACKGROUND_COMMANDS, BRIDGE_VERSION, CAPABILITIES,  # noqa: E402
                      IMMEDIATE_COMMANDS, PROTOCOL_VERSION, Emitter, ProtocolError, describe_exception,
                      parse_command)
from env_check import environment_report  # noqa: E402
from session import ExperimentSession  # noqa: E402
from staging import Workroot  # noqa: E402

# preflight: at most this many targets, each probed with a TCP connect
MAX_PREFLIGHT_TARGETS = 512

SEND_PROGRESS_RE = re.compile(r"([\d.]+)% Sent")


class EmitterLogHandler(logging.Handler):
    """Forward Python logging records as protocol "log" events (and data-send progress)."""

    def __init__(self, emitter: Emitter, session_ref):
        super().__init__(level=logging.DEBUG)
        self.emitter = emitter
        self.session_ref = session_ref

    def emit(self, record):
        try:
            message = record.getMessage()
        except Exception:
            message = str(record.msg)
        self.emitter.emit("log", level=record.levelname.lower(), source=record.name, message=message)
        match = SEND_PROGRESS_RE.search(message)
        session = self.session_ref()
        if match and session is not None:
            self.emitter.emit("progress", step="send_data", fraction=float(match.group(1)) / 100.0,
                              phase=session.tracker.phase)


class StdoutToLog(io.TextIOBase):
    """sys.stdout replacement: complete lines printed by ApiServer become log events."""

    def __init__(self, emitter: Emitter):
        super().__init__()
        self.emitter = emitter
        self.buffer_text = ""
        self.lock = threading.Lock()

    def writable(self):
        return True

    def write(self, text):
        with self.lock:
            self.buffer_text += text
            while "\n" in self.buffer_text:
                line, self.buffer_text = self.buffer_text.split("\n", 1)
                if line.strip():
                    self.emitter.emit("log", level="info", source="stdout", message=line)
        return len(text)

    def flush(self):
        pass


class SessionWorker():
    """Runs session commands one at a time on a background thread so stdin stays responsive."""

    def __init__(self, server):
        self.server = server
        self.commands = queue.Queue()
        self.thread = threading.Thread(target=self._loop, name="nerlworld-session", daemon=True)
        self.thread.start()

    def submit(self, cmd):
        self.commands.put(cmd)

    def stop(self, timeout_s: float = 3.0):
        """Let already-queued commands finish (bounded by timeout_s), then end the thread."""
        self.commands.put(None)
        self.thread.join(timeout_s)

    def _loop(self):
        while True:
            cmd = self.commands.get()
            if cmd is None:
                return
            self.server.execute_session_command(cmd)


class BridgeServer():
    """Dispatches parsed commands. `synchronous=True` runs everything inline (used by tests)."""

    def __init__(self, emitter: Emitter, nerlnet_path: str, api_factory=None, synchronous=False, workroot=None):
        self.emitter = emitter
        self.nerlnet_path = nerlnet_path
        self.session = ExperimentSession(emitter, nerlnet_path, api_factory=api_factory)
        self.workroot = workroot or Workroot()
        self.worker = None if synchronous else SessionWorker(self)
        # protocol 2 commands answered by the bridge itself (not by the experiment session);
        # their failures are answered, never broadcast as "error" events (the run is not failed by
        # a refused chunk the client retries)
        self.control = {
            "hello": self.hello,
            "stage_query": lambda a: self.workroot.stage_query(a.get("files")),
            "stage_put": lambda a: self.workroot.stage_put(a.get("sha256"), a.get("offset"), a.get("data"),
                                                           bool(a.get("last", False)), a.get("size")),
            "workdir_create": lambda a: self.workroot.workdir_create(a.get("run_id"), a.get("files")),
            "results_list": lambda a: self.workroot.results_list(a.get("run_id")),
            "file_read": lambda a: self.workroot.file_read(a.get("run_id"), a.get("name"), a.get("offset", 0),
                                                           a.get("length", 1024 * 1024), a.get("area", "results")),
            "run_spawn": self.run_spawn,
            "runs_list": lambda a: __import__("runhost").runs_report(self.workroot),
            "kill_run": lambda a: __import__("runhost").kill_run(self.workroot, a.get("run_id"),
                                                                 float(a.get("grace_s", 8.0))),
            "preflight": self.preflight,
            "cleanup": lambda a: self.workroot.cleanup(a.get("keep_runs", 10), a.get("keep_days", 14),
                                                       a.get("cache_max_gib", 10), a.get("protect") or ()),
        }

    def announce(self):
        self.emitter.emit("ready", protocol=PROTOCOL_VERSION, bridge_version=BRIDGE_VERSION,
                          python=sys.executable, pid=os.getpid(), nerlnet_path=self.nerlnet_path,
                          commands=list(ALL_COMMANDS), capabilities=list(CAPABILITIES))

    def hello(self, args: dict) -> dict:
        """
        Protocol 2 handshake: the client's protocol and version in, the host facts out. A cluster
        token travels here (stdin, never the SSH command line) and reaches the ApiServer as
        NERLNET_TOKEN unless the host's environment already sets one.
        """
        from probe import host_facts
        token = args.get("token")
        if isinstance(token, str) and token.strip() and not os.environ.get("NERLNET_TOKEN"):
            os.environ["NERLNET_TOKEN"] = token.strip()
        facts = host_facts(self.nerlnet_path, self.workroot)
        facts["client_protocol"] = args.get("protocol")
        return facts

    def run_spawn(self, args: dict) -> dict:
        """Start the detached run host of runs/<run_id> (runhost.py); refused while another run holds the host."""
        import runhost
        return runhost.spawn_host(self.workroot, self.nerlnet_path, args.get("run_id"), str(args.get("ui_host") or "?"),
                                  float(args.get("idle_exit_s", runhost.DEFAULT_IDLE_EXIT_S)))

    @staticmethod
    def preflight(args: dict) -> dict:
        """TCP-connect every {name, ip, port} target from this host: {"unreachable": ["name (ip)", ...]}."""
        targets = args.get("targets") or []
        if not isinstance(targets, list) or len(targets) > MAX_PREFLIGHT_TARGETS:
            raise ValueError(f"'targets' must be a list of at most {MAX_PREFLIGHT_TARGETS} entries")
        timeout = max(0.05, min(30.0, float(args.get("timeout_ms", 1500)) / 1000.0))

        def reachable(target):
            try:
                with socket.create_connection((str(target.get("ip", "")), int(target.get("port", 8484))), timeout):
                    return True
            except (OSError, ValueError, TypeError, OverflowError):
                return False
        if not targets:
            return {"unreachable": []}
        with ThreadPoolExecutor(max_workers=min(32, len(targets))) as pool:
            answers = list(pool.map(reachable, targets))
        return {"unreachable": [f"{t.get('name', '?')} ({t.get('ip', '?')})" for t, ok in zip(targets, answers) if not ok]}

    def handle_line(self, line: str) -> bool:
        """Handle one stdin line. Returns False when the bridge should exit."""
        if not line.strip():
            return True
        try:
            cmd = parse_command(line)
        except ProtocolError as err:
            self.emitter.emit("error", kind="ProtocolError", message=str(err), traceback="",
                              hint="This is a NerlWorld bug - please report it with the console log.")
            return True
        if cmd.name in self.control and cmd.name in IMMEDIATE_COMMANDS:
            self.execute_control_command(cmd)
            return True
        if cmd.name in IMMEDIATE_COMMANDS:
            return self.execute_immediate_command(cmd)
        if cmd.name in self.control:
            if self.worker is None:
                self.execute_control_command(cmd)
            else:
                threading.Thread(target=self.execute_control_command, args=(cmd,),
                                 name=f"nerlworld-{cmd.name}", daemon=True).start()
            return True
        if cmd.name in BACKGROUND_COMMANDS and self.worker is not None:
            threading.Thread(target=self.execute_session_command, args=(cmd,),
                             name=f"nerlworld-{cmd.name}", daemon=True).start()
            return True
        if self.worker is None:
            self.execute_session_command(cmd)
        else:
            self.worker.submit(cmd)
        return True

    def execute_immediate_command(self, cmd) -> bool:
        if cmd.name == "ping":
            self.emitter.respond_ok(cmd.id, {"pong": True})
        elif cmd.name == "env":
            self.emitter.respond_ok(cmd.id, environment_report(self.nerlnet_path))
        elif cmd.name == "cancel":
            self.emitter.respond_ok(cmd.id, self.session.cancel())
        elif cmd.name in ("shutdown", "detach"):
            self.session.cancel()
            if self.worker is not None:
                self.worker.stop()
            self.session.close()
            self.emitter.respond_ok(cmd.id, {"bye": True})
            return False
        return True

    def execute_control_command(self, cmd):
        try:
            self.emitter.respond_ok(cmd.id, self.control[cmd.name](cmd.args))
        except Exception as err:
            error = describe_exception(err, self.session.context)
            error["command"] = cmd.name
            error["traceback"] = ""  # refused transfers are expected outcomes, not crashes
            for key, value in (getattr(err, "extra", None) or {}).items():
                error[key] = value
            self.emitter.respond_error(cmd.id, error)

    def execute_session_command(self, cmd):
        try:
            data = getattr(self.session, cmd.name)(cmd.args)
            self.emitter.respond_ok(cmd.id, data)
        except BaseException as err:  # includes SystemExit raised by ApiServer
            error = describe_exception(err, self.session.context)
            error["command"] = cmd.name
            self.emitter.emit("error", **error)
            self.emitter.respond_error(cmd.id, error)


def default_nerlnet_path() -> str:
    return os.path.abspath(os.path.join(BRIDGE_DIR, "..", ".."))


def default_nerlnet_path_from_env() -> str:
    """$NERLNET_HOME, else $NERLNET_PATH (same value, older name), else the checkout of this file."""
    for env_name in ("NERLNET_HOME", "NERLNET_PATH"):
        value = os.environ.get(env_name, "").strip()
        if value:
            return value
    return default_nerlnet_path()


def configure_python_path(nerlnet_path: str):
    """Make `from apiServer import *` work exactly as in set_jupyter_env.py."""
    for sub in (("src_py", "apiServer"), ("src_py",), ("src_py", "nerlPlanner")):
        path = os.path.join(nerlnet_path, *sub)
        if path not in sys.path:
            sys.path.append(path)


def claim_stdout():
    """
    Keep a private handle on the real stdout for protocol lines and point file
    descriptor 1 at stderr, so that output written by C extensions or child
    processes cannot corrupt the protocol stream.
    """
    sys.stdout.flush()
    protocol_fd = os.dup(1)
    os.dup2(2, 1)
    return os.fdopen(protocol_fd, "w", buffering=1, encoding="utf-8")


def testing_api_factory():
    """
    Test hook (end-to-end tests of NerlWorld without devices): with NERLWORLD_BRIDGE_TESTING=1,
    NERLWORLD_BRIDGE_API_FACTORY=module:function (module in tests/) replaces the ApiServer.
    Ignored, and reported on stderr, without NERLWORLD_BRIDGE_TESTING=1.
    """
    spec = os.environ.get("NERLWORLD_BRIDGE_API_FACTORY", "").strip()
    if not spec:
        return None
    if os.environ.get("NERLWORLD_BRIDGE_TESTING") != "1":
        sys.stderr.write("bridge: NERLWORLD_BRIDGE_API_FACTORY is ignored without NERLWORLD_BRIDGE_TESTING=1\n")
        return None
    import importlib
    module_name, _, function = spec.partition(":")
    tests_dir = os.path.join(BRIDGE_DIR, "tests")
    if tests_dir not in sys.path:
        sys.path.insert(0, tests_dir)
    return getattr(importlib.import_module(module_name), function or "make")


def run_attach(nerlnet_path: str, args) -> int:
    """`bridge.py --attach RUN_ID`: stdio <-> the run host's socket (see runhost.relay)."""
    import runhost
    out = claim_stdout()
    configure_python_path(nerlnet_path)
    os.chdir(nerlnet_path)
    workroot = Workroot(args.workroot) if args.workroot else Workroot()
    try:
        return runhost.relay(nerlnet_path, workroot, args.attach, args.from_seq, args.replay, out, sys.stdin,
                             lambda emitter: BridgeServer(emitter, nerlnet_path, workroot=workroot))
    except Exception as err:  # an invalid run id, an unsafe work root, ...
        Emitter(out).emit("error", **describe_exception(err))
        return 3


def run_admin(command: str, nerlnet_path: str, argv, workroot_path=None) -> int:
    """`runs [--json]`, `kill RUN_ID`, `gc [--keep-runs N --keep-days D --cache-max-gib G]` and the internal
    `host` (one JSON object on stdout, except `host` which logs to host.log)."""
    import runhost
    configure_python_path(nerlnet_path)
    parser = argparse.ArgumentParser(prog=f"nerlnet bridge {command}")
    parser.add_argument("--json", action="store_true", help="print one JSON object (the only format)")
    parser.add_argument("--workroot", default=workroot_path, help=argparse.SUPPRESS)
    if command in ("kill", "host"):
        parser.add_argument("run_id", nargs="?" if command == "host" else None)
    if command == "kill":
        parser.add_argument("--grace", type=float, default=8.0, help="seconds before SIGKILL (default 8)")
    if command == "gc":
        parser.add_argument("--keep-runs", type=int, default=10)
        parser.add_argument("--keep-days", type=float, default=14)
        parser.add_argument("--cache-max-gib", type=float, default=10)
    if command == "host":
        parser.add_argument("--run-id", dest="host_run_id")
        parser.add_argument("--ui-host", default="?")
        parser.add_argument("--idle-exit", type=float, default=runhost.DEFAULT_IDLE_EXIT_S)
    args = parser.parse_args(argv)
    workroot = Workroot(args.workroot) if args.workroot else Workroot()
    if command == "host":
        os.chdir(nerlnet_path)
        return runhost.run_host(nerlnet_path, args.host_run_id or args.run_id, args.ui_host, args.idle_exit, workroot,
                                api_factory=testing_api_factory())
    try:
        if command == "runs":
            report = runhost.runs_report(workroot)
        elif command == "kill":
            report = runhost.kill_run(workroot, args.run_id, args.grace)
        else:
            report = workroot.cleanup(args.keep_runs, args.keep_days, args.cache_max_gib)
    except Exception as err:
        print(json.dumps({"error": str(err), "kind": type(err).__name__, "hint": getattr(err, "hint", "")}), flush=True)
        return 1
    print(json.dumps(report), flush=True)
    return 0


def run_probe(nerlnet_path: str, argv) -> int:
    """`bridge.py probe [--json] [--bind IP:PORT]...`: the host facts NerlWorld's Doctor checks (one JSON line)."""
    from probe import parse_bind, probe_report
    parser = argparse.ArgumentParser(prog="nerlnet bridge probe", description="facts about this host for NerlWorld")
    parser.add_argument("--json", action="store_true", help="print one JSON object (the only format; kept for clarity)")
    parser.add_argument("--bind", action="append", default=[], metavar="IP:PORT",
                        help="also test that a listener can bind IP:PORT (repeatable)")
    args = parser.parse_args(argv)
    try:
        binds = [parse_bind(b) for b in args.bind]
    except ValueError as err:
        parser.error(str(err))
    configure_python_path(nerlnet_path)
    print(json.dumps(probe_report(nerlnet_path, binds)), flush=True)
    return 0


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="NerlWorld <-> ApiServer bridge (newline-delimited JSON on stdio)")
    parser.add_argument("--nerlnet-path", default=default_nerlnet_path_from_env(),
                        help="root of the NErlNet checkout (default: $NERLNET_HOME, else $NERLNET_PATH, "
                             "else two levels above this file)")
    parser.add_argument("command", nargs="?", choices=["stdio", "probe", "runs", "kill", "gc", "host"], default="stdio",
                        help="stdio (default): serve the protocol on stdin/stdout; probe: print the host facts; "
                             "runs: list the runs of this host; kill RUN_ID: stop a run host; gc: apply retention; "
                             "host: a run host (started by run_spawn)")
    parser.add_argument("--attach", metavar="RUN_ID", help="relay stdio to the run host of RUN_ID (detached runs)")
    parser.add_argument("--from-seq", type=int, default=1, help="with --attach: replay from this sequence number")
    parser.add_argument("--replay", choices=["full", "state", "none"], default="full",
                        help="with --attach: full replay, or state (every non-log event and the last 2000 log lines)")
    parser.add_argument("--workroot", help=argparse.SUPPRESS)
    args, rest = parser.parse_known_args(argv)
    nerlnet_path = os.path.abspath(args.nerlnet_path)
    if args.command == "probe":
        return run_probe(nerlnet_path, rest)
    if args.command in ("runs", "kill", "gc", "host"):
        return run_admin(args.command, nerlnet_path, rest, args.workroot)
    if rest:
        parser.error(f"unrecognized arguments: {' '.join(rest)}")
    if args.attach:
        return run_attach(nerlnet_path, args)

    emitter = Emitter(claim_stdout())
    configure_python_path(nerlnet_path)
    os.chdir(nerlnet_path)  # relative paths in the JSON files are relative to the repo root

    server = BridgeServer(emitter, nerlnet_path, api_factory=testing_api_factory())
    root_logger = logging.getLogger()
    # Installing a handler first turns logger.py's logging.basicConfig() into a no-op.
    root_logger.handlers = [EmitterLogHandler(emitter, lambda: server.session)]
    root_logger.setLevel(logging.INFO)
    sys.stdout = StdoutToLog(emitter)

    server.announce()
    for line in sys.stdin:
        if not server.handle_line(line):
            break
    else:
        server.session.cancel()  # stdin closed: NerlWorld exited
        if server.worker is not None:
            server.worker.stop()
    server.session.close()
    return 0


if __name__ == "__main__":
    sys.exit(main())
