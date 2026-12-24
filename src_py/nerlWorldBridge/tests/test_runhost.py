################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Tests of the detached run host (runhost.py): spawn, event log with sequence numbers,
attach with full / state replay, a newer client replacing an older one, the host
surviving a client that goes away, transient transfer responses, the host lock,
detach {end}, kill, idle exit, the relay of a host that is gone, socket permissions.
The run hosts are real processes with the fake ApiServer of tests/fake_api.py.

    python3 -m unittest discover -s src_py/nerlWorldBridge/tests -p 'test_runhost.py' -v
"""

import io
import json
import os
import socket
import stat
import sys
import tempfile
import time
import unittest

BRIDGE_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, BRIDGE_DIR)

import runhost  # noqa: E402
from bridge import BridgeServer  # noqa: E402
from staging import Workroot  # noqa: E402

REPO = os.path.abspath(os.path.join(BRIDGE_DIR, "..", ".."))
CONFIGS = [{"path": "dc.json", "text": "{}"}, {"path": "conn.json", "text": "{}"},
           {"path": "exp.json", "text": json.dumps({"experimentName": "detached"})}]


class Client():
    """An attached client on the run host's socket."""

    def __init__(self, path, from_seq=1, replay="full"):
        self.sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.sock.settimeout(20)
        self.sock.connect(path)
        self.buf = b""
        self.events = []
        self.sock.sendall((json.dumps({"attach": {"from_seq": from_seq, "replay": replay}}) + "\n").encode())

    def send(self, cmd_id, cmd, args=None):
        self.sock.sendall((json.dumps({"id": cmd_id, "cmd": cmd, "args": args or {}}) + "\n").encode())

    def read(self):
        while b"\n" not in self.buf:
            data = self.sock.recv(65536)
            if not data:
                return None
            self.buf += data
        raw, self.buf = self.buf.split(b"\n", 1)
        event = json.loads(raw)
        self.events.append(event)
        return event

    def until(self, predicate, timeout=30):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            event = self.read()
            if event is None:
                raise AssertionError(f"connection closed; got {self.events[-5:]}")
            if predicate(event):
                return event
        raise AssertionError(f"timed out; got {self.events[-5:]}")

    def close(self):
        self.sock.close()


class RunHostTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Workroot(os.path.join(self.tmp.name, "nerlworld"))
        self.saved = {k: os.environ.get(k) for k in ("NERLWORLD_BRIDGE_TESTING", "NERLWORLD_BRIDGE_API_FACTORY")}
        os.environ["NERLWORLD_BRIDGE_TESTING"] = "1"
        os.environ["NERLWORLD_BRIDGE_API_FACTORY"] = "fake_api:make"
        self.spawned = []

    def tearDown(self):
        for run_id in self.spawned:
            try:
                runhost.kill_run(self.root, run_id, grace_s=2)
            except Exception:
                pass
        for key, value in self.saved.items():
            if value is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = value
        self.tmp.cleanup()

    def spawn(self, run_id, idle=600):
        workdir = self.root.workdir_create(run_id, CONFIGS)["workdir"]
        info = runhost.spawn_host(self.root, REPO, run_id, "laptop", idle_exit_s=idle)
        self.spawned.append(run_id)
        return workdir, info

    def run_to_finish(self, client, workdir):
        client.send(1, "init", {"base_dir": workdir, "dc": "dc.json", "conn": "conn.json", "exp": "exp.json"})
        client.until(lambda e: e.get("event") == "response" and e.get("id") == 1)
        client.send(2, "run_all", {"send_jsons": True})
        return client.until(lambda e: e.get("event") == "finished")

    def test_attach_run_detach_reattach_and_end(self):
        workdir, info = self.spawn("r-attach")
        path = info["socket"]
        self.assertEqual(stat.S_IMODE(os.stat(path).st_mode), 0o600)
        state = runhost.read_state(workdir)
        self.assertEqual(state["state"], "running")
        self.assertTrue(runhost.host_alive(state))
        self.assertEqual(runhost.lock_holder(self.root)["run_id"], "r-attach")

        client = Client(path)
        attached = client.read()
        self.assertEqual((attached["event"], attached["host_alive"], attached["last_cmd_id"]), ("attached", True, 0))
        ready = client.read()
        self.assertEqual((ready["event"], ready["seq"], ready["replay"]), ("ready", 1, True))
        self.assertIn("detach", ready["capabilities"])
        done = client.until(lambda e: e["event"] == "replay_done")
        self.assertEqual(done["last_seq"], 1)
        finished = self.run_to_finish(client, workdir)
        self.assertTrue(finished["ok"])
        live = [e for e in client.events if "seq" in e and not e.get("replay")]
        seqs = [e["seq"] for e in live]
        self.assertEqual(seqs, list(range(2, 2 + len(seqs))), "live lines are numbered without gaps")
        # a transfer response goes to the client only, without a number, and is not logged
        client.send(3, "results_list", {"run_id": "r-attach"})
        listing = client.until(lambda e: e.get("id") == 3)
        self.assertNotIn("seq", listing)
        self.assertIn("results.json", [f["name"] for f in listing["data"]["files"]])
        client.close()

        # the client went away: the host keeps running and keeps everything
        time.sleep(0.3)
        self.assertTrue(runhost.host_alive(runhost.read_state(workdir)))
        with open(os.path.join(workdir, runhost.EVENTS_FILE)) as handle:
            logged = [json.loads(line) for line in handle]
        self.assertEqual([e["seq"] for e in logged], list(range(1, len(logged) + 1)))
        self.assertFalse(any(e.get("id") == 3 for e in logged))
        last = logged[-1]["seq"]

        # reattach from a sequence number: only the lines from there, marked as replayed
        again = Client(path, from_seq=5)
        attached = again.read()
        self.assertEqual(attached["last_cmd_id"], 3)
        self.assertEqual(attached["host_state"], "finished")
        done = again.until(lambda e: e["event"] == "replay_done")
        replayed = [e for e in again.events if e.get("replay")]
        self.assertEqual([e["seq"] for e in replayed], list(range(5, last + 1)))
        self.assertEqual(done["last_seq"], last)

        # a newer client replaces this one; state replay keeps every non-log event
        newer = Client(path, from_seq=1, replay="state")
        newer.until(lambda e: e["event"] == "replay_done")
        self.assertEqual(again.until(lambda e: e["event"] == "detached")["event"], "detached")
        kinds = [e["event"] for e in newer.events if e.get("replay")]
        non_log = [e["event"] for e in logged if e["event"] != "log"]
        self.assertEqual([k for k in kinds if k != "log"], non_log)
        # a resent command id is ignored
        newer.send(2, "run_all", {})
        newer.send(4, "ping")
        pong = newer.until(lambda e: e.get("id") == 4)
        self.assertTrue(pong["ok"])
        self.assertFalse(any(e.get("id") == 2 for e in newer.events if not e.get("replay")))

        # detach {end}: the host ends, frees the lock and removes its socket
        newer.send(5, "detach", {"end": True})
        newer.until(lambda e: e.get("id") == 5)
        deadline = time.monotonic() + 10
        while time.monotonic() < deadline and runhost.read_state(workdir).get("state") != "exited":
            time.sleep(0.1)
        self.assertEqual(runhost.read_state(workdir)["state"], "exited")
        self.assertIsNone(runhost.lock_holder(self.root))
        self.assertFalse(os.path.exists(path))
        report = runhost.runs_report(self.root)
        run = [r for r in report["runs"] if r["run_id"] == "r-attach"][0]
        self.assertFalse(run["alive"])
        self.assertTrue(run["has_results"])

        # the relay of a host that is gone: replay from the log, then transfer commands are answered
        out = io.StringIO()
        stdin = io.StringIO(json.dumps({"id": 9, "cmd": "results_list", "args": {"run_id": "r-attach"}}) + "\n"
                            + json.dumps({"id": 10, "cmd": "shutdown"}) + "\n")
        code = runhost.relay(REPO, self.root, "r-attach", 1, "state", out, stdin,
                             lambda emitter: BridgeServer(emitter, REPO, workroot=self.root))
        self.assertEqual(code, 0)
        lines = [json.loads(line) for line in out.getvalue().splitlines()]
        self.assertEqual(lines[0]["event"], "attached")
        self.assertFalse(lines[0]["host_alive"])
        kinds = [line["event"] for line in lines]
        self.assertIn("finished", kinds)
        self.assertLess(kinds.index("replay_done"), kinds.index("host_exited"))
        self.assertTrue([line for line in lines if line.get("id") == 9][0]["ok"])

    def test_busy_lock_kill_and_idle_exit(self):
        workdir, info = self.spawn("r-one")
        with self.assertRaises(runhost.Busy) as ctx:
            self.root.workdir_create("r-two", CONFIGS)
            runhost.spawn_host(self.root, REPO, "r-two", "desk")
        self.assertIn("busy: run r-one started at", str(ctx.exception))
        self.assertIn("from laptop", str(ctx.exception))
        # kill: graceful SIGTERM, verified by the process start time
        result = runhost.kill_run(self.root, "r-one", grace_s=10)
        self.assertTrue(result["killed"] and result["was_running"])
        self.assertEqual(runhost.read_state(workdir)["state"], "exited")
        self.assertFalse(runhost.kill_run(self.root, "r-one")["killed"])
        self.assertIsNone(runhost.lock_holder(self.root))
        # a pid whose start time does not match is never signalled
        self.assertFalse(runhost.host_alive({"pid": os.getpid(), "start_time": "Mon Jan  1 00:00:00 1990"}))

        # idle exit: the run finished and no client came back
        workdir, info = self.spawn("r-idle", idle=0.5)
        client = Client(info["socket"])
        client.until(lambda e: e["event"] == "replay_done")
        self.run_to_finish(client, workdir)
        client.close()
        deadline = time.monotonic() + 15
        while time.monotonic() < deadline and runhost.read_state(workdir).get("state") != "exited":
            time.sleep(0.1)
        self.assertEqual(runhost.read_state(workdir)["state"], "exited")
        self.assertIsNone(runhost.lock_holder(self.root))

    def test_reattach_reports_the_session_state(self):
        workdir, info = self.spawn("r-session")
        client = Client(info["socket"])
        done = client.until(lambda e: e["event"] == "replay_done")
        self.assertEqual((done["session"], done["inflight"]), ("new", []))
        client.send(1, "init", {"base_dir": workdir, "dc": "dc.json", "conn": "conn.json", "exp": "exp.json"})
        client.until(lambda e: e.get("id") == 1)
        client.close()
        # a NerlWorld that restarted learns that init is done and nothing runs yet
        again = Client(info["socket"], replay="state")
        done = again.until(lambda e: e["event"] == "replay_done")
        self.assertEqual((done["session"], done["inflight"], done["last_cmd_id"]), ("initialized", [], 1))
        again.send(2, "run_all", {"send_jsons": True})
        again.until(lambda e: e["event"] == "finished")
        again.close()
        third = Client(info["socket"], replay="none")
        done = third.until(lambda e: e["event"] == "replay_done")
        self.assertEqual(done["session"], "finished")
        self.assertFalse([e for e in third.events if e.get("replay")])
        third.close()

    def test_cleanup_skips_a_live_run_host(self):
        workdir, info = self.spawn("r-live")
        os.unlink(os.path.join(workdir, "bridge.pid"))  # the creating bridge is gone; the host is not
        report = self.root.cleanup(keep_runs=0, keep_days=0, cache_max_gib=0)
        self.assertNotIn("r-live", report["removed_runs"])
        self.assertTrue(os.path.isdir(workdir))

    def test_unknown_run_and_bad_attach(self):
        out = io.StringIO()
        self.root.ensure()
        code = runhost.relay(REPO, self.root, "nope", 1, "full", out, io.StringIO(""), lambda e: None)
        self.assertEqual(code, 3)
        self.assertEqual(json.loads(out.getvalue().splitlines()[0])["kind"], "NoSuchRun")
        with self.assertRaises(runhost.NoSuchRun):
            runhost.spawn_host(self.root, REPO, "nope", "x")


class ReplaySelectionTest(unittest.TestCase):
    def test_state_keeps_the_last_logs_and_every_other_event(self):
        lines = [json.dumps({"event": "log", "message": str(i), "seq": i + 1}, separators=(",", ":")) for i in range(2500)]
        lines.insert(10, '{"event":"phase","state":"started","seq":0}')
        picked = runhost.replay_selection(lines, "state")
        self.assertEqual(sum(1 for line in picked if runhost.line_event(line) == "log"), runhost.STATE_REPLAY_LOGS)
        self.assertIn('{"event":"phase","state":"started","seq":0}', picked)
        self.assertEqual(json.loads(picked[-1])["message"], "2499")
        self.assertEqual(runhost.replay_selection(lines, "none"), [])
        self.assertEqual(runhost.as_replay('{"a":1}'), '{"a":1,"replay":true}')

    def test_long_socket_paths_fall_back_to_a_private_short_one(self):
        with tempfile.TemporaryDirectory() as tmp:
            deep = os.path.join(tmp, "x" * 120)
            path = runhost.socket_path_for(deep)
            self.assertLessEqual(len(path.encode()), runhost.SOCKET_PATH_MAX)
            self.assertEqual(stat.S_IMODE(os.stat(os.path.dirname(path)).st_mode), 0o700)
            self.assertEqual(runhost.socket_path_for(tmp), os.path.join(tmp, runhost.SOCKET_NAME))


if __name__ == "__main__":
    unittest.main()
