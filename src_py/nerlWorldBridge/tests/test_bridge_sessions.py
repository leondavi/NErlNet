################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Bridge commands for devices and sessions: end_session, device_sessions, discover and the
run option end_session_after_run, against a fake device initiator on 127.0.0.1.

    python3 -m unittest discover -s src_py/nerlWorldBridge/tests -t src_py/nerlWorldBridge -v
"""

import io
import json
import os
import sys
import tempfile
import threading
import unittest
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import parse_qs, urlparse

BRIDGE_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, BRIDGE_DIR)
sys.path.insert(0, os.path.abspath(os.path.join(BRIDGE_DIR, "..", "apiServer")))  # nerl_discovery (stdlib only)

from bridge import BridgeServer  # noqa: E402
from protocol import ALL_COMMANDS, BACKGROUND_COMMANDS, Emitter, parse_command  # noqa: E402
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # sibling test module, independent of the runner's rootdir
from test_bridge import FakeApiServer  # noqa: E402


class Initiator(BaseHTTPRequestHandler):
    session = "s-9"
    calls = []

    def log_message(self, *args):
        pass

    def _reply(self, code, body):
        data = json.dumps(body).encode()
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        state = "deployed" if Initiator.session else "no_session"
        self._reply(200, {"state": "running" if Initiator.session else "waiting_init", "version": "1.7.2",
                          "hostname": "node", "session": {"state": state, "id": Initiator.session}})

    def do_POST(self):
        url = urlparse(self.path)
        self.rfile.read(int(self.headers.get("Content-Length") or 0))
        requested = parse_qs(url.query).get("id", [None])[0]
        Initiator.calls.append(requested)
        if Initiator.session is None:
            self._reply(200, {"result": "no_session", "session": {"state": "no_session"}})
        elif requested not in (None, Initiator.session):
            self._reply(409, {"error": "session_mismatch", "current_id": Initiator.session})
        else:
            Initiator.session = None
            self._reply(200, {"result": "ended", "session": {"state": "no_session"}})


class SessionApi(FakeApiServer):
    def __init__(self):
        super().__init__()
        self.end_calls = []

    def end_session(self, devices=None, session_id="current", port=8484):
        self.end_calls.append((devices, session_id, port))
        return {"10.0.0.1": {"ip": "10.0.0.1", "result": "ended"}}


class BridgeSessionsTest(unittest.TestCase):
    def setUp(self):
        Initiator.session = "s-9"
        Initiator.calls = []
        self.http = ThreadingHTTPServer(("127.0.0.1", 0), Initiator)
        threading.Thread(target=self.http.serve_forever, daemon=True).start()
        self.port = self.http.server_address[1]
        self.tmp = tempfile.TemporaryDirectory()
        self.files = {}
        for key in ("dc", "conn", "exp"):
            path = os.path.join(self.tmp.name, f"{key}_test.json")
            content = {"experimentName": "unit"} if key == "exp" else {}
            if key == "dc":
                content = {"devices": [{"name": "d1", "ipv4": "127.0.0.1", "entities": "mainServer,apiServer"}]}
            with open(path, "w") as handle:
                json.dump(content, handle)
            self.files[key] = path
        self.out = io.StringIO()
        self.api = SessionApi()
        self.server = BridgeServer(Emitter(self.out), self.tmp.name, api_factory=lambda dc: self.api, synchronous=True)

    def tearDown(self):
        self.http.shutdown()
        self.http.server_close()
        self.tmp.cleanup()

    def send(self, cmd_id, name, args=None):
        return self.server.handle_line(json.dumps({"id": cmd_id, "cmd": name, "args": args or {}}))

    def events(self):
        return [json.loads(line) for line in self.out.getvalue().splitlines()]

    def response(self, cmd_id):
        return [e for e in self.events() if e["event"] == "response" and e["id"] == cmd_id][-1]

    def test_commands_are_known(self):
        for name in ("end_session", "device_sessions", "discover"):
            self.assertIn(name, ALL_COMMANDS)
            parse_command(json.dumps({"id": 1, "cmd": name}))
        # network queries and the protocol 2 preflight / cleanup run on threads of their own
        self.assertEqual(set(BACKGROUND_COMMANDS), {"discover", "device_sessions", "preflight", "cleanup", "run_spawn", "kill_run"})
        self.server.announce()
        ready = [e for e in self.events() if e["event"] == "ready"][-1]
        self.assertIn("end_session", ready["commands"])

    def test_end_session_without_init_by_devices_and_by_dc(self):
        self.send(1, "end_session", {"devices": ["127.0.0.1"], "port": self.port})
        data = self.response(1)["data"]
        self.assertEqual(data["devices"]["127.0.0.1"]["result"], "ended")
        self.assertEqual((data["ended"], data["no_session"], data["failed"]), (1, 0, []))
        self.send(2, "end_session", {"dc": self.files["dc"], "port": self.port})
        self.assertEqual(self.response(2)["data"]["no_session"], 1)
        self.assertEqual(Initiator.calls, [None, None])
        steps = [(e["step"], e["state"]) for e in self.events() if e["event"] == "step"]
        self.assertEqual(steps.count(("end_session", "done")), 2)

    def test_end_session_with_a_session_id_reports_the_mismatch(self):
        self.send(1, "end_session", {"devices": "127.0.0.1", "port": self.port, "session_id": "s-1"})
        data = self.response(1)["data"]
        self.assertEqual(data["failed"], ["127.0.0.1"])
        self.assertEqual(data["devices"]["127.0.0.1"]["result"], "mismatch")
        self.assertEqual(data["devices"]["127.0.0.1"]["current_id"], "s-9")
        self.assertEqual(Initiator.session, "s-9")

    def test_end_session_after_init_uses_the_api_server(self):
        self.send(1, "init", self.files)
        self.send(2, "end_session", {})
        self.assertTrue(self.response(2)["ok"])
        self.assertEqual(self.api.end_calls, [(None, "current", 8484)])

    def test_end_session_without_devices_fails_with_a_hint(self):
        self.send(1, "end_session", {})
        error = self.response(1)["error"]
        self.assertIn("no devices", error["message"])
        self.assertTrue(error["hint"])

    def test_device_sessions(self):
        self.send(1, "device_sessions", {"devices": ["127.0.0.1"], "port": self.port})
        device = self.response(1)["data"]["devices"]["127.0.0.1"]
        self.assertTrue(device["reachable"])
        self.assertEqual(device["session"]["id"], "s-9")

    def test_discover_by_sweep(self):
        self.send(1, "discover", {"broadcast": False, "sweep": "127.0.0.1/32", "port": self.port, "timeout_s": 1})
        hosts = self.response(1)["data"]["hosts"]
        self.assertEqual([(h["hostname"], h["ip"], h["sources"]) for h in hosts], [("node", "127.0.0.1", ["http"])])

    def test_run_option_end_session_after_run(self):
        self.send(1, "init", dict(self.files, end_session_after_run=True))
        self.send(2, "run_all", {})
        self.assertTrue(self.response(2)["ok"])
        self.assertEqual(len(self.api.end_calls), 1)
        api2 = SessionApi()
        server2 = BridgeServer(Emitter(io.StringIO()), self.tmp.name, api_factory=lambda dc: api2, synchronous=True)
        server2.handle_line(json.dumps({"id": 1, "cmd": "init", "args": self.files}))
        server2.handle_line(json.dumps({"id": 2, "cmd": "run_all", "args": {}}))
        self.assertEqual(api2.end_calls, [])  # off by default
        server2.handle_line(json.dumps({"id": 3, "cmd": "run_all", "args": {"send_jsons": False, "end_session_after_run": True}}))
        self.assertEqual(len(api2.end_calls), 1)

    def test_a_failing_end_session_after_run_keeps_the_run_successful(self):
        def broken(**kwargs):
            raise RuntimeError("device gone")
        self.api.end_session = broken
        self.send(1, "init", dict(self.files, end_session_after_run=True))
        self.send(2, "run_all", {})
        self.assertTrue(self.response(2)["ok"])
        logs = [e["message"] for e in self.events() if e["event"] == "log"]
        self.assertTrue(any("ending the session after the run failed" in m for m in logs))


if __name__ == "__main__":
    unittest.main()
