################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Tests of the protocol 2 remote-controller commands (staging.py, probe.py and their
dispatch in bridge.py): chunked upload into the content-addressed cache, resume,
checksum mismatch, refused paths, work directories, results fetch limits, retention,
hello/probe and init with base_dir. No cluster and no third-party package needed.

    python3 -m unittest discover -s src_py/nerlWorldBridge/tests -p 'test_remote.py' -v
"""

import base64
import hashlib
import io
import json
import os
import subprocess
import sys
import tempfile
import time
import unittest

BRIDGE_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, BRIDGE_DIR)

from bridge import BridgeServer  # noqa: E402
from protocol import CAPABILITIES, PROTOCOL_VERSION, Emitter  # noqa: E402
from staging import (MAX_READ_BYTES, ChecksumMismatch, OffsetMismatch, StagingError, UnsafePath,  # noqa: E402
                     Workroot, check_relative_path)

REPO = os.path.abspath(os.path.join(BRIDGE_DIR, "..", ".."))


def sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def b64(data: bytes) -> str:
    return base64.b64encode(data).decode("ascii")


class WorkrootTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Workroot(os.path.join(self.tmp.name, "nerlworld"))
        self.data = os.urandom(300_000)
        self.sha = sha(self.data)

    def tearDown(self):
        self.tmp.cleanup()

    def upload(self, data, digest, chunk=65536, stop_after=None):
        offset = 0
        sent = 0
        while offset < len(data):
            part = data[offset:offset + chunk]
            last = offset + len(part) >= len(data)
            answer = self.root.stage_put(digest, offset, b64(part), last=last, size=len(data))
            offset += len(part)
            sent += 1
            self.assertEqual(answer["size_now"], offset)
            if stop_after is not None and sent >= stop_after:
                return answer
        return answer

    def test_chunked_upload_lands_in_the_cache_with_private_modes(self):
        answer = self.upload(self.data, self.sha)
        self.assertTrue(answer["complete"])
        cached = self.root.cache_path(self.sha)
        with open(cached, "rb") as handle:
            self.assertEqual(handle.read(), self.data)
        self.assertEqual(os.stat(cached).st_mode & 0o777, 0o600)
        self.assertEqual(os.stat(self.root.root).st_mode & 0o777, 0o700)
        self.assertFalse(os.path.exists(self.root.part_path(self.sha)))
        query = self.root.stage_query([{"sha256": self.sha, "size": len(self.data)}])["files"][0]
        self.assertEqual(query, {"sha256": self.sha, "present_bytes": len(self.data), "complete": True})
        # a second upload of the same content is answered from the cache
        again = self.root.stage_put(self.sha, 0, b64(self.data[:10]), last=False)
        self.assertTrue(again["complete"])

    def test_resume_after_an_interrupted_upload(self):
        self.upload(self.data, self.sha, stop_after=2)
        query = self.root.stage_query([{"sha256": self.sha, "size": len(self.data)}])["files"][0]
        self.assertFalse(query["complete"])
        self.assertEqual(query["present_bytes"], 2 * 65536)
        # a chunk beyond the partial upload is refused with the offset to resume from
        with self.assertRaises(OffsetMismatch) as ctx:
            self.root.stage_put(self.sha, 3 * 65536, b64(self.data[3 * 65536:4 * 65536]))
        self.assertEqual(ctx.exception.extra["size_now"], 2 * 65536)
        # a retried chunk (offset below the current size) rewrites from there
        self.root.stage_put(self.sha, 65536, b64(self.data[65536:2 * 65536]))
        offset = query["present_bytes"]
        while offset < len(self.data):
            part = self.data[offset:offset + 65536]
            answer = self.root.stage_put(self.sha, offset, b64(part), last=offset + len(part) >= len(self.data))
            offset += len(part)
        self.assertTrue(answer["complete"])
        with open(self.root.cache_path(self.sha), "rb") as handle:
            self.assertEqual(sha(handle.read()), self.sha)

    def test_checksum_mismatch_deletes_the_partial_upload(self):
        wrong = sha(b"something else")
        with self.assertRaises(ChecksumMismatch):
            self.upload(self.data, wrong)
        self.assertFalse(os.path.exists(self.root.part_path(wrong)))
        self.assertFalse(os.path.exists(self.root.cache_path(wrong)))
        with self.assertRaises(ChecksumMismatch):  # announced size differs
            self.root.stage_put(self.sha, 0, b64(self.data), last=True, size=len(self.data) + 1)
        self.assertFalse(os.path.exists(self.root.part_path(self.sha)))

    def test_invalid_input_is_refused(self):
        for bad in ("../" + "a" * 61, "A" * 64, "abc", None, 7):
            with self.assertRaises(StagingError):
                self.root.stage_put(bad, 0, "")
        with self.assertRaises(StagingError):
            self.root.stage_put(self.sha, 0, "not base64!!")
        with self.assertRaises(StagingError):
            self.root.stage_put(self.sha, -1, "")

    def test_path_traversal_and_bad_names_are_refused(self):
        for bad in ("../x", "a/../../x", "/etc/passwd", "a//b", "./a", "a\\b", "", "a/\x00b", "inputs/.."):
            with self.assertRaises(UnsafePath, msg=bad):
                check_relative_path(bad)
        self.assertEqual(check_relative_path("inputs/models/abc/my model.pt"), "inputs/models/abc/my model.pt")
        self.upload(self.data, self.sha)
        for run_id in ("../escape", "-x", "", "a/b", "x" * 97):
            with self.assertRaises(UnsafePath, msg=run_id):
                self.root.workdir_create(run_id, [])
        with self.assertRaises(UnsafePath):
            self.root.workdir_create("r1", [{"path": "../outside.csv", "sha256": self.sha}])
        with self.assertRaises(UnsafePath):
            self.root.workdir_create("r1", [{"path": "a.json", "text": "{}"}, {"path": "a.json", "text": "{}"}])
        with self.assertRaises(StagingError):  # not uploaded
            self.root.workdir_create("r1", [{"path": "x.csv", "sha256": sha(b"missing")}])
        self.assertFalse(os.path.exists(os.path.join(self.tmp.name, "outside.csv")))
        for name in ("../dc.json", "a/b", ".", "..", "x" * 200, "res ult.json"):
            with self.assertRaises(UnsafePath, msg=name):
                self.root.file_read("r1", name)

    def test_workdir_from_cache_and_text(self):
        self.upload(self.data, self.sha)
        answer = self.root.workdir_create("20261224-1200_exp-ab12", [
            {"path": "dc.json", "text": '{"a": 1}'},
            {"path": "inputs/data/train.csv", "sha256": self.sha},
        ])
        workdir = answer["workdir"]
        self.assertEqual(workdir, self.root.run_dir("20261224-1200_exp-ab12"))
        with open(os.path.join(workdir, "dc.json")) as handle:
            self.assertEqual(json.load(handle), {"a": 1})
        with open(os.path.join(workdir, "inputs", "data", "train.csv"), "rb") as handle:
            self.assertEqual(handle.read(), self.data)
        self.assertTrue(os.path.isdir(os.path.join(workdir, "results")))
        self.assertEqual(os.stat(os.path.join(workdir, "inputs")).st_mode & 0o777, 0o700)
        # creating it again replaces the previous contents
        self.root.workdir_create("20261224-1200_exp-ab12", [{"path": "conn.json", "text": "{}"}])
        self.assertFalse(os.path.exists(os.path.join(workdir, "dc.json")))

    def test_results_list_and_file_read_limits(self):
        self.root.workdir_create("r1", [])
        results = self.root.results_dir("r1")
        payload = os.urandom(MAX_READ_BYTES + 1000)
        with open(os.path.join(results, "results.json"), "wb") as handle:
            handle.write(payload)
        with open(os.path.join(results, "phase1_train_loss.csv"), "w") as handle:
            handle.write("x\n")
        os.symlink("/etc/hosts", os.path.join(results, "link.txt"))
        os.mkdir(os.path.join(results, "sub"))
        listed = {f["name"]: f for f in self.root.results_list("r1")["files"]}
        self.assertEqual(set(listed), {"results.json", "phase1_train_loss.csv"})
        self.assertEqual(listed["results.json"]["sha256"], sha(payload))
        with self.assertRaises(StagingError):
            self.root.file_read("r1", "results.json", 0, MAX_READ_BYTES + 1)
        with self.assertRaises(StagingError):
            self.root.file_read("r1", "results.json", 0, 0)
        with self.assertRaises(StagingError):
            self.root.file_read("r1", "link.txt")  # symlinks are never followed
        first = self.root.file_read("r1", "results.json", 0, MAX_READ_BYTES)
        self.assertFalse(first["eof"])
        rest = self.root.file_read("r1", "results.json", MAX_READ_BYTES, MAX_READ_BYTES)
        self.assertTrue(rest["eof"])
        self.assertEqual(base64.b64decode(first["data"]) + base64.b64decode(rest["data"]), payload)
        with self.assertRaises(StagingError):
            self.root.results_list("never-ran")

    def test_cleanup_keeps_recent_live_and_protected_runs(self):
        now = time.time()
        for index in range(5):
            self.root.workdir_create(f"run{index}", [])
            path = self.root.run_dir(f"run{index}")
            os.unlink(os.path.join(path, "bridge.pid"))  # finished runs
            os.utime(path, (now - index * 3600, now - index * 3600))
        self.upload(self.data, self.sha)
        self.root.workdir_create("live", [{"path": "x.csv", "sha256": self.sha}])  # bridge.pid = this process
        stale = self.root.part_path(sha(b"stale"))
        with open(stale, "wb") as handle:
            handle.write(b"x")
        os.utime(stale, (now - 30 * 86400, now - 30 * 86400))
        answer = self.root.cleanup(keep_runs=2, keep_days=14, cache_max_gib=0, protect=["run4"], now=now)
        left = sorted(os.listdir(self.root.runs))
        self.assertIn("live", left)
        self.assertIn("run4", left)
        self.assertEqual(sorted(answer["removed_runs"]), ["run1", "run2", "run3"])
        self.assertEqual(answer["removed_parts"], 1)
        # the cached input is hard-linked into the live run: kept even above the cache limit
        self.assertTrue(os.path.isfile(self.root.cache_path(self.sha)))
        import shutil
        shutil.rmtree(self.root.run_dir("live"))
        answer = self.root.cleanup(keep_runs=10, keep_days=14, cache_max_gib=0, now=now)
        self.assertFalse(os.path.exists(self.root.cache_path(self.sha)))
        self.assertEqual(answer["removed_cache_bytes"], len(self.data))


class FakeApi():
    """Enough of ApiServer for init: records the paths it was given."""

    def __init__(self):
        self.init_args = None
        self.transmitter = None

    def initialization(self, name, dc, conn, exp, csv):
        self.init_args = (name, dc, conn, exp, csv)

    def get_experiment_flow(self, name):
        class Flow():
            exp_phase_list = []
        return Flow()


class BridgeProtocol2Test(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.out = io.StringIO()
        self.api = FakeApi()
        self.root = Workroot(os.path.join(self.tmp.name, "nerlworld"))
        self.server = BridgeServer(Emitter(self.out), REPO, api_factory=lambda dc: self.api, synchronous=True,
                                   workroot=self.root)

    def tearDown(self):
        self.tmp.cleanup()

    def send(self, cmd_id, name, args=None):
        return self.server.handle_line(json.dumps({"id": cmd_id, "cmd": name, "args": args or {}}))

    def events(self):
        return [json.loads(line) for line in self.out.getvalue().splitlines()]

    def response(self, cmd_id):
        return [e for e in self.events() if e["event"] == "response" and e["id"] == cmd_id][-1]

    def test_ready_announces_protocol_2_capabilities(self):
        self.server.announce()
        ready = self.events()[-1]
        self.assertEqual(ready["protocol"], PROTOCOL_VERSION)
        self.assertGreaterEqual(PROTOCOL_VERSION, 2)
        for cap in ("stage", "fetch", "preflight", "base_dir"):
            self.assertIn(cap, ready["capabilities"])
        self.assertIn("stage_put", ready["commands"])

    def test_hello_reports_the_host_and_takes_the_token(self):
        saved = os.environ.pop("NERLNET_TOKEN", None)
        try:
            self.send(1, "hello", {"client": "nerlworld", "client_version": "1.7.3", "protocol": 2, "token": "t0k"})
            data = self.response(1)["data"]
            self.assertEqual(os.environ.get("NERLNET_TOKEN"), "t0k")
        finally:
            os.environ.pop("NERLNET_TOKEN", None)
            if saved is not None:
                os.environ["NERLNET_TOKEN"] = saved
        self.assertEqual(data["protocol"], PROTOCOL_VERSION)
        self.assertEqual(sorted(data["capabilities"]), sorted(CAPABILITIES))
        with open(os.path.join(REPO, "VERSION")) as handle:
            self.assertEqual(data["nerlnet_version"], handle.read().strip())
        self.assertIn("127.0.0.1", data["ips"])
        self.assertEqual(data["workroot"], self.root.root)
        self.assertGreater(data["disk_free_bytes"], 0)
        self.assertNotIn("t0k", self.out.getvalue())  # the token is never echoed

    def test_refused_transfer_is_answered_not_broadcast(self):
        data = b"hello world"
        self.send(1, "stage_put", {"sha256": sha(b"other"), "offset": 0, "data": b64(data), "last": True})
        answer = self.response(1)
        self.assertFalse(answer["ok"])
        self.assertEqual(answer["error"]["kind"], "ChecksumMismatch")
        self.assertEqual(answer["error"]["command"], "stage_put")
        self.assertFalse([e for e in self.events() if e["event"] == "error"])
        self.send(2, "stage_put", {"sha256": sha(data), "offset": 5, "data": b64(data)})
        self.assertEqual(self.response(2)["error"]["kind"], "OffsetMismatch")
        self.assertEqual(self.response(2)["error"]["size_now"], 0)

    def test_stage_workdir_init_with_base_dir_and_fetch(self):
        csv = b"a,b\n1,2\n"
        self.send(1, "stage_query", {"files": [{"sha256": sha(csv), "size": len(csv)}]})
        self.assertFalse(self.response(1)["data"]["files"][0]["complete"])
        self.send(2, "stage_put", {"sha256": sha(csv), "offset": 0, "data": b64(csv), "last": True, "size": len(csv)})
        self.assertTrue(self.response(2)["data"]["complete"])
        files = [{"path": "dc.json", "text": "{}"}, {"path": "conn.json", "text": "{}"},
                 {"path": "exp.json", "text": json.dumps({"experimentName": "remote"})},
                 {"path": "inputs/data/train.csv", "sha256": sha(csv)}]
        self.send(3, "workdir_create", {"run_id": "r-1", "files": files})
        workdir = self.response(3)["data"]["workdir"]
        self.send(4, "init", {"base_dir": workdir, "dc": "dc.json", "conn": "conn.json", "exp": "exp.json",
                              "csv_path": "inputs/data/train.csv"})
        self.assertTrue(self.response(4)["ok"], self.response(4))
        _, dc, conn, exp, csv_path = self.api.init_args
        self.assertEqual(dc, os.path.join(workdir, "dc.json"))
        self.assertEqual(csv_path, os.path.join(workdir, "inputs", "data", "train.csv"))
        self.assertEqual(self.server.session.results_dir, os.path.join(workdir, "results"))
        self.send(5, "export")
        self.assertTrue(self.response(5)["ok"])
        self.send(6, "results_list", {"run_id": "r-1"})
        names = [f["name"] for f in self.response(6)["data"]["files"]]
        self.assertIn("results.json", names)
        self.send(7, "file_read", {"run_id": "r-1", "name": "results.json", "offset": 0, "length": 65536})
        record = json.loads(base64.b64decode(self.response(7)["data"]["data"]))
        self.assertEqual(record["experiment_name"], "remote")

    def test_base_dir_must_exist(self):
        self.send(1, "init", {"base_dir": os.path.join(self.tmp.name, "nope"), "dc": "dc.json",
                              "conn": "conn.json", "exp": "exp.json"})
        self.assertIn("work directory not found", self.response(1)["error"]["message"])

    def test_preflight_from_this_host(self):
        import socket
        listener = socket.socket()
        listener.bind(("127.0.0.1", 0))
        listener.listen(1)
        port = listener.getsockname()[1]
        closed = socket.socket()
        closed.bind(("127.0.0.1", 0))
        closed_port = closed.getsockname()[1]
        closed.close()
        try:
            self.send(1, "preflight", {"targets": [{"name": "a", "ip": "127.0.0.1", "port": port},
                                                   {"name": "b", "ip": "127.0.0.1", "port": closed_port}],
                                       "timeout_ms": 500})
        finally:
            listener.close()
        self.assertEqual(self.response(1)["data"]["unreachable"], ["b (127.0.0.1)"])

    def test_sequence_envelope(self):
        out = io.StringIO()
        emitter = Emitter(out, sequence=True)
        emitter.emit("log", message="a")
        emitter.respond_ok(3, {})
        lines = [json.loads(line) for line in out.getvalue().splitlines()]
        self.assertEqual([line["seq"] for line in lines], [1, 2])


class ProbeCommandTest(unittest.TestCase):
    def test_probe_prints_one_json_object(self):
        with tempfile.TemporaryDirectory() as tmp:
            env = dict(os.environ, NERLNET_RUNTIME_DIR=os.path.join(tmp, "rt"))
            proc = subprocess.run([sys.executable, os.path.join(BRIDGE_DIR, "bridge.py"), "--nerlnet-path", REPO,
                                   "probe", "--json", "--bind", "127.0.0.1:0"],
                                  capture_output=True, text=True, timeout=60, env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        lines = [line for line in proc.stdout.splitlines() if line.strip()]
        self.assertEqual(len(lines), 1)
        report = json.loads(lines[0])
        self.assertEqual(report["probe"], 1)
        self.assertEqual(report["protocol"], PROTOCOL_VERSION)
        self.assertTrue(report["workroot_writable"], report.get("workroot_error"))
        self.assertTrue(report["workroot"].startswith(os.path.realpath(tmp)) or report["workroot"].startswith(tmp))
        self.assertTrue(report["binds"][0]["ok"])
        self.assertIn("missing", report["env"])

    def test_bad_bind_is_a_usage_error(self):
        proc = subprocess.run([sys.executable, os.path.join(BRIDGE_DIR, "bridge.py"), "probe", "--bind", "nope"],
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
