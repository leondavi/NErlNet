################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Model checkpoints, apiServer side: the saveModels / loadModels requests of the
Transmitter, the /modelsCheckpoint report route of the receiver, and
ApiServer.save_models / load_models waiting for the report of their request.
"""

import importlib
import json
import threading
import types
import pytest
import requests

pytest.importorskip("flask")
pytest.importorskip("flask_restful")

import receiver
from transmitter import Transmitter
from nerl_errors import NerlnetError, NerlnetTimeoutError

MAIN_SERVER = "http://127.0.0.1:8080"


def make_response(status=200, text="OK"):
    response = requests.models.Response()
    response.status_code = status
    response._content = text.encode()
    response.url = MAIN_SERVER
    return response


class RecordingSession():
    def __init__(self, on_post=None):
        self.calls = []
        self.on_post = on_post

    def post(self, url, **kwargs):
        self.calls.append((url, kwargs))
        if self.on_post:
            self.on_post(url, kwargs)
        return make_response()

    def close(self):
        pass


def report(request_id, op="save", results=None, missing=None):
    return {"request": request_id, "op": op, "dir": "exp1",
            "results": results if results is not None else {"w1": {"ok": True, "path": "/r/checkpoints/exp1/w1.pt"}},
            "missing": missing or []}


# ---------------------------------------------------------------------------
# Transmitter
# ---------------------------------------------------------------------------
def test_transmitter_requests():
    session = RecordingSession()
    transmitter = Transmitter(None, MAIN_SERVER, session=session)
    transmitter.models_checkpoint("save", 7, ["w1", "w2"], "exp1")
    transmitter.models_checkpoint("load", 8)
    (url1, kw1), (url2, kw2) = session.calls
    assert url1 == MAIN_SERVER + "/saveModels"
    assert json.loads(kw1["data"]) == {"request": 7, "workers": ["w1", "w2"], "dir": "exp1"}
    assert url2 == MAIN_SERVER + "/loadModels"
    assert json.loads(kw2["data"]) == {"request": 8}
    with pytest.raises(ValueError):
        transmitter.models_checkpoint("delete", 9)


# ---------------------------------------------------------------------------
# Receiver
# ---------------------------------------------------------------------------
def test_receiver_route_stores_reports():
    client = receiver.receiver.test_client()
    answer = client.post("/modelsCheckpoint", data=json.dumps(report(11)))
    assert answer.status_code == 200
    assert receiver.checkpoint_reports.wait(11, 1) == report(11)
    assert receiver.checkpoint_reports.wait(11, 0.05) is None # taken once
    for bad in [b"junk", b"[1]", json.dumps({"request": "x", "op": "save"}).encode(),
                json.dumps({"request": 1, "op": "delete"}).encode(),
                json.dumps({"request": 1, "op": "save", "results": {"w1": 3}}).encode()]:
        assert client.post("/modelsCheckpoint", data=bad).status_code == 400


def test_reports_wait_and_bound():
    reports = receiver.CheckpointReports()
    threading.Timer(0.05, lambda: reports.put(report(5))).start()
    assert reports.wait(5, 2)["request"] == 5
    assert reports.wait(6, 0.05) is None
    for i in range(receiver.CheckpointReports.MAX_KEPT + 10):
        reports.put(report(100 + i))
    assert reports.wait(100, 0.01) is None # oldest dropped
    assert reports.wait(100 + receiver.CheckpointReports.MAX_KEPT + 9, 0.01) is not None


# ---------------------------------------------------------------------------
# ApiServer
# ---------------------------------------------------------------------------
def api_with(session):
    api_module = importlib.import_module("apiServer")
    if not hasattr(api_module, "ApiServer"):
        api_module = importlib.import_module("apiServer.apiServer")
    api = api_module.ApiServer.__new__(api_module.ApiServer)
    api.transmitter = Transmitter(None, MAIN_SERVER, session=session)
    api.experiment_name = "my exp/1"
    return api


def test_save_and_load_models_wait_for_their_report():
    def answer(url, kwargs):
        body = json.loads(kwargs["data"])
        op = "save" if url.endswith("/saveModels") else "load"
        results = {"w1": {"ok": True, "path": "/r/w1.pt"}, "w2": {"ok": False, "error": "no_such_checkpoint"}}
        threading.Timer(0.05, lambda: receiver.checkpoint_reports.put(report(body["request"] + 1, op))).start() # someone else's
        threading.Timer(0.1, lambda: receiver.checkpoint_reports.put(report(body["request"], op, results))).start()
    session = RecordingSession(answer)
    api = api_with(session)
    saved = api.save_models()
    assert saved["op"] == "save" and saved["results"]["w1"]["ok"]
    assert json.loads(session.calls[0][1]["data"])["dir"] == "my_exp_1" # default: the experiment name, sanitized
    loaded = api.load_models("w1", directory="exp1")
    assert loaded["op"] == "load"
    assert json.loads(session.calls[1][1]["data"])["workers"] == ["w1"]


def test_timeout_and_not_initialized():
    api = api_with(RecordingSession())
    with pytest.raises(NerlnetTimeoutError):
        api.save_models(timeout=0.05)
    api.transmitter = None
    with pytest.raises(NerlnetError):
        api.load_models()
