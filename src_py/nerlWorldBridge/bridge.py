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

Protocol: newline-delimited JSON, commands on stdin, responses/events on stdout
(see protocol.py). Everything else that would normally be printed - ApiServer
prints, logging, Flask output - is turned into "log" events or sent to stderr
so that stdout stays a clean protocol channel.
"""

import argparse
import io
import logging
import os
import queue
import re
import sys
import threading

BRIDGE_DIR = os.path.dirname(os.path.abspath(__file__))
if BRIDGE_DIR not in sys.path:
    sys.path.insert(0, BRIDGE_DIR)

from protocol import (ALL_COMMANDS, BACKGROUND_COMMANDS, BRIDGE_VERSION, IMMEDIATE_COMMANDS,  # noqa: E402
                      PROTOCOL_VERSION, Emitter, ProtocolError, describe_exception, parse_command)
from env_check import environment_report  # noqa: E402
from session import ExperimentSession  # noqa: E402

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

    def __init__(self, emitter: Emitter, nerlnet_path: str, api_factory=None, synchronous=False):
        self.emitter = emitter
        self.nerlnet_path = nerlnet_path
        self.session = ExperimentSession(emitter, nerlnet_path, api_factory=api_factory)
        self.worker = None if synchronous else SessionWorker(self)

    def announce(self):
        self.emitter.emit("ready", protocol=PROTOCOL_VERSION, bridge_version=BRIDGE_VERSION,
                          python=sys.executable, pid=os.getpid(), nerlnet_path=self.nerlnet_path,
                          commands=list(ALL_COMMANDS))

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
        if cmd.name in IMMEDIATE_COMMANDS:
            return self.execute_immediate_command(cmd)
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
        elif cmd.name == "shutdown":
            self.session.cancel()
            if self.worker is not None:
                self.worker.stop()
            self.emitter.respond_ok(cmd.id, {"bye": True})
            return False
        return True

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


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="NerlWorld <-> ApiServer bridge (newline-delimited JSON on stdio)")
    parser.add_argument("--nerlnet-path", default=default_nerlnet_path_from_env(),
                        help="root of the NErlNet checkout (default: $NERLNET_HOME, else $NERLNET_PATH, "
                             "else two levels above this file)")
    args = parser.parse_args(argv)
    nerlnet_path = os.path.abspath(args.nerlnet_path)

    emitter = Emitter(claim_stdout())
    configure_python_path(nerlnet_path)
    os.chdir(nerlnet_path)  # relative paths in the JSON files are relative to the repo root

    server = BridgeServer(emitter, nerlnet_path)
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
    return 0


if __name__ == "__main__":
    sys.exit(main())
