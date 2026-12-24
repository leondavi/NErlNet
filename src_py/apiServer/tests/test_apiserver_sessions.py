################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Sessions of ApiServer (docs/Discovery.md, "Sessions"): send_jsons_to_devices() starts a
session (headers + "nerlnetSession" in the dc file), end_session() / device_sessions()
talk to the device initiators (a fake initiator on 127.0.0.1 here), auto_end_session ends
the session after run_all_experiment_phases().
"""

import importlib
import json
import threading
from http.server import ThreadingHTTPServer

import pytest

import globalVars as globe
import nerl_discovery
from events_sync import EventSync
from singleton import Singleton

from .test_nerl_discovery import FakeInitiator

api_module = importlib.import_module("apiServer")
if not hasattr(api_module, "ApiServer"):
    api_module = importlib.import_module("apiServer.apiServer")
ApiServer = api_module.ApiServer


class FakeJsonDirParser():
    def __init__(self, *args, **kwargs):
        pass


class FakePhase():
    def __init__(self, name):
        self.name = name

    def get_name(self):
        return self.name

    def get_phase_type(self):
        return "training"


class FakeFlow():
    def __init__(self):
        self.exp_phase_list = [FakePhase("p1")]
        self.current_exp_phase_index = 0
        self.events_sync_inst = EventSync()

    def get_current_experiment_phase(self):
        return self.exp_phase_list[self.current_exp_phase_index]

    def get_events_sync(self):
        return self.events_sync_inst

    def get_exp_name(self):
        return "mnist-sweep-3"

    def generate_stats(self, phase):
        return f"stats:{phase.get_name()}"


class HttpSession():
    def __init__(self):
        self.headers = {"User-Agent": "test"}


class RecordingTransmitter():
    def __init__(self, api):
        self.api = api
        self.session = HttpSession()
        self.sent = {}
        self.headers_at_send = None

    def send_jsons_to_devices(self, files):
        self.headers_at_send = dict(self.session.headers)
        for field, (_name, stream, _ctype) in files:
            self.sent[field] = stream.read()
        self.api.apiserver_event_sync.set_event_done(EventSync.SEND_JSONS)


@pytest.fixture
def api(monkeypatch, tmp_path):
    monkeypatch.setattr(api_module, "JsonDirParser", FakeJsonDirParser)
    monkeypatch.setattr(api_module, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    monkeypatch.setattr(globe, "experiment_focused_on", None)
    Singleton._instances.pop(ApiServer, None)
    server = ApiServer()
    flow = FakeFlow()
    server.experiments_dict["mnist-sweep-3"] = flow
    server.current_exp = flow
    monkeypatch.setattr(globe, "experiment_focused_on", flow)
    server.transmitter = RecordingTransmitter(server)
    yield server
    Singleton._instances.pop(ApiServer, None)


@pytest.fixture
def initiator():
    FakeInitiator.current_session = "s-1"
    FakeInitiator.session_end_calls = []
    server = ThreadingHTTPServer(("127.0.0.1", 0), FakeInitiator)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    yield server
    server.shutdown()
    server.server_close()


def write_jsons(tmp_path):
    dc_path, conn_path = tmp_path / "dc.json", tmp_path / "conn.json"
    dc_path.write_text(json.dumps({"nerlnetSettings": {"batchSize": 10}, "devices": []}))
    conn_path.write_text("{}")
    return str(dc_path), str(conn_path)


def test_send_jsons_starts_a_session(api, tmp_path):
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    api.send_jsons_to_devices()
    sent_dc = json.loads(api.transmitter.sent["jsons/dc.json"])
    assert api.session_id.startswith("api-") and api.session_name == "mnist-sweep-3"
    assert sent_dc["nerlnetSession"] == {"id": api.session_id, "name": "mnist-sweep-3"}
    assert sent_dc["nerlnetSettings"] == {"batchSize": 10}  # the rest of the dc file is unchanged
    assert api.transmitter.headers_at_send["x-nerl-session-id"] == api.session_id
    assert api.transmitter.headers_at_send["x-nerl-session-name"] == "mnist-sweep-3"
    # the headers are removed after the request
    assert api.transmitter.session.headers == {"User-Agent": "test"}
    first = api.session_id
    api.send_jsons_to_devices(session_name="Run ü 2")
    assert api.session_id != first
    assert json.loads(api.transmitter.sent["jsons/dc.json"])["nerlnetSession"]["name"] == "Run ü 2"
    assert api.transmitter.headers_at_send["x-nerl-session-name"] == "Run  2"  # latin-1 safe header


class SilentTransmitter(RecordingTransmitter):
    """The main server never acks received_jsons_done (its own device failed to deploy)."""
    def send_jsons_to_devices(self, files):
        self.headers_at_send = dict(self.session.headers)


def test_failed_deployment_of_the_main_server_device_is_reported(api, tmp_path, monkeypatch):
    from nerl_errors import NerlnetMainServerError

    class Components():
        mainServerIp = "127.0.0.1"
    monkeypatch.setattr(globe, "components", Components(), raising=False)
    api.transmitter = SilentTransmitter(api)
    api.MAIN_DEVICE_WATCH_INTERVAL_S = 0.05
    statuses = []

    def fake_status(ip, port, timeout):
        statuses.append(ip)
        if len(statuses) < 3:  # still deploying
            return {"state": "deploying", "version": "1.7.2", "session": {"state": "deploying", "id": api.session_id}}
        return {"state": "waiting_init", "version": "1.7.2", "lastError": "port 8081 of entity mainServer is in use",
                "session": {"state": "no_session", "last": {"id": api.session_id, "end_reason": "deploy_failed"}}}
    monkeypatch.setattr(nerl_discovery, "fetch_status", fake_status)
    api.set_timeouts({"send_jsons": 20})
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    with pytest.raises(NerlnetMainServerError) as error:
        api.send_jsons_to_devices()
    assert "device of the main server (127.0.0.1): deployment failed: port 8081 of entity mainServer is in use" in str(error.value)
    assert set(statuses) == {"127.0.0.1"}


def test_failure_of_an_older_session_is_not_reported(api, tmp_path, monkeypatch):
    class Components():
        mainServerIp = "127.0.0.1"
    monkeypatch.setattr(globe, "components", Components(), raising=False)
    api.MAIN_DEVICE_WATCH_INTERVAL_S = 0.01
    monkeypatch.setattr(nerl_discovery, "fetch_status", lambda ip, port, timeout: {
        "state": "waiting_init", "version": "1.7.2", "lastError": "old",
        "session": {"state": "no_session", "last": {"id": "s-older", "end_reason": "deploy_failed"}}})
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    api.send_jsons_to_devices()  # the recording transmitter acks: no error
    assert api.apiserver_event_sync.get_error_status() is False


def test_a_dc_stream_that_is_not_json_is_sent_as_is(api, tmp_path):
    dc_path, conn_path = write_jsons(tmp_path)
    (tmp_path / "dc.json").write_text("not json")
    api._dc_path, api._conn_path = dc_path, conn_path
    api.send_jsons_to_devices()
    assert api.transmitter.sent["jsons/dc.json"] == b"not json"


def test_end_session_on_every_device(api, initiator, monkeypatch):
    port = initiator.server_address[1]
    api.session_id = "s-0"
    api.apiserver_event_sync.set_event_wait(EventSync.SEND_JSONS)
    api.apiserver_event_sync.set_event_done(EventSync.SEND_JSONS)
    # another (newer) session runs on the device: left alone
    report = api.end_session(devices=["127.0.0.1"], port=port)
    assert report["127.0.0.1"]["result"] == nerl_discovery.SESSION_MISMATCH
    assert api.session_id == "s-0"
    assert api.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS) == EventSync.DONE
    # force: whatever runs
    report = api.end_session(devices="127.0.0.1", session_id=None, port=port)
    assert report["127.0.0.1"]["result"] == nerl_discovery.SESSION_ENDED
    assert api.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS) != EventSync.DONE  # send_jsons needed again
    # idempotent
    assert api.end_session(devices=["127.0.0.1"], port=port)["127.0.0.1"]["result"] == nerl_discovery.SESSION_NONE
    assert FakeInitiator.session_end_calls == ["s-0", None, None]


def test_end_session_defaults_to_the_dc_devices(api, initiator, monkeypatch):
    port = initiator.server_address[1]

    class Components():
        devicesIp = ["127.0.0.1", "127.0.0.1"]
    monkeypatch.setattr(globe, "components", Components(), raising=False)
    api.session_id = "s-1"
    report = api.end_session(port=port)
    assert list(report) == ["127.0.0.1"] and report["127.0.0.1"]["result"] == nerl_discovery.SESSION_ENDED
    assert api.session_id is None
    assert FakeInitiator.session_end_calls == ["s-1"]
    assert api.device_sessions(port=port)["127.0.0.1"]["reachable"] is True


def test_end_session_without_devices_raises(api, monkeypatch):
    monkeypatch.setattr(globe, "components", None, raising=False)
    with pytest.raises(ValueError):
        api.end_session()


def run_one_phase(api, monkeypatch):
    def run_phase():
        api.next_expertiment_phase_exist = False
    monkeypatch.setattr(api, "run_current_experiment_phase", run_phase)
    monkeypatch.setattr(api, "next_experiment_phase", lambda: None)
    api.apiserver_event_sync.set_event_wait(EventSync.SEND_JSONS)
    api.apiserver_event_sync.set_event_done(EventSync.SEND_JSONS)
    return api.run_all_experiment_phases()


def test_auto_end_session_after_run_all(api, monkeypatch):
    calls = []
    monkeypatch.setattr(api, "end_session", lambda *a, **k: calls.append("end") or {})
    assert api.auto_end_session is False
    assert run_one_phase(api, monkeypatch) == ["stats:p1"]
    assert calls == []  # off by default (backward compatible)
    api.set_auto_end_session(True)
    api.next_expertiment_phase_exist = True
    assert run_one_phase(api, monkeypatch) == ["stats:p1"]
    assert calls == ["end"]


def test_auto_end_session_failure_keeps_the_stats(api, monkeypatch):
    def broken(*args, **kwargs):
        raise ValueError("no devices")
    monkeypatch.setattr(api, "end_session", broken)
    api.auto_end_session = True
    assert run_one_phase(api, monkeypatch) == ["stats:p1"]


def test_auto_end_session_survives_reset(api):
    api.set_auto_end_session(True)
    api.reset()
    assert api.auto_end_session is True
