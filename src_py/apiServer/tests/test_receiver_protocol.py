################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Main server <-> apiServer protocol v2, apiServer side:
/ackPy (direct v2 acks with ack-seq, legacy acks + validation), /phaseResults
(NRES chunks, duplicates, LAST), receiver lifecycle (start / stop / busy port /
terminate), results format negotiation and updateCSV v2 fallback in the
Transmitter, and the model artifact paths sent with the DC file.
"""

import errno
import importlib
import json
import socket
import threading
import time
import zlib
import pytest
import requests

pytest.importorskip("flask")
pytest.importorskip("flask_restful")

import receiver
import globalVars as globe
from events_sync import EventSync
from nerl_errors import NerlnetMainServerError
from decoderHttpMainServer import encode_nres_chunk, NRES_CONTENT_TYPE
import nerltensor_codec
import numpy as np

V2_HEADERS = {"x-nerl-proto": "2"}
TENSOR = nerltensor_codec.encode(np.array([1.0, 2.0], dtype=np.float32).reshape(1, 2, 1), "float")


# ---------------------------------------------------------------------------
# Fakes
# ---------------------------------------------------------------------------
class FakeTransmitter():
    def __init__(self, error=None):
        self.validations = 0
        self.error = error
        self.validated = threading.Event()

    def send_ack_validation(self):
        self.validations += 1
        self.validated.set()
        if self.error:
            raise self.error


class FakePhase():
    """ExperimentPhase results API backed by the real implementation when available."""
    def __init__(self):
        experiment_phase = importlib.import_module("experiment_phase")
        self.real = experiment_phase.ExperimentPhase.__new__(experiment_phase.ExperimentPhase)
        self.real.name, self.real.phase_type = "p1", "training"
        self.real.raw_data_buffer = []
        self.real.results_lock = threading.Lock()
        self.real.results_chunks = {}
        self.real.results_last_received = False

    def __getattr__(self, name):
        return getattr(self.real, name)


class FakeFlow():
    def __init__(self):
        self.events_sync_inst = EventSync()
        self.phase = FakePhase()

    def get_events_sync(self):
        return self.events_sync_inst

    def get_current_experiment_phase(self):
        return self.phase


@pytest.fixture
def setup(monkeypatch):
    """A focused experiment, an apiServer event sync and a fake transmitter in the Flask config."""
    flow = FakeFlow()
    api_sync = EventSync()
    transmitter = FakeTransmitter()
    monkeypatch.setattr(globe, "experiment_focused_on", flow)
    for key, value in (("API_SERVER_EVENT_SYNC", api_sync), ("TRANSMITTER", transmitter), ("GLOBE_COMPONNETNS", None)):
        monkeypatch.setitem(receiver.receiver.config, key, value)
    receiver.ack_seq_history.clear()
    return flow, api_sync, transmitter, receiver.receiver.test_client()


def ack(client, body, seq=None, legacy=False):
    headers = {} if legacy else dict(V2_HEADERS)
    if seq is not None:
        headers["x-nerl-ack-seq"] = str(seq)
    return client.post("/ackPy", data=body, headers=headers)


# ---------------------------------------------------------------------------
# /ackPy
# ---------------------------------------------------------------------------
def test_v2_ack_completes_the_event_without_validation(setup):
    flow, api_sync, transmitter, client = setup
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.UPDATE_CSV)
    response = ack(client, "update_csv_done", seq=17)
    assert response.status_code == 200
    assert sync.get_event_status(EventSync.UPDATE_CSV) == EventSync.DONE
    time.sleep(0.1)
    assert transmitter.validations == 0


def test_api_server_events_are_completed_too(setup):
    flow, api_sync, _, client = setup
    api_sync.set_event_wait(EventSync.SEND_JSONS)
    assert ack(client, "received_jsons_done", seq=1).status_code == 200
    assert api_sync.get_event_status(EventSync.SEND_JSONS) == EventSync.DONE


def test_duplicate_ack_seq_is_ignored(setup):
    flow, _, _, client = setup
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.UPDATE_PHASE)
    assert ack(client, "update_phase_done", seq=5).status_code == 200
    sync.reset()                                   # next phase waits for the same event again
    sync.set_event_wait(EventSync.UPDATE_PHASE)
    response = ack(client, "update_phase_done", seq=5) # late retransmission of the old ack
    assert response.status_code == 200 and "DUPLICATE" in response.get_data(as_text=True)
    assert sync.get_event_status(EventSync.UPDATE_PHASE) == EventSync.WAIT
    assert ack(client, "update_phase_done", seq=6).status_code == 200
    assert sync.get_event_status(EventSync.UPDATE_PHASE) == EventSync.DONE


def test_repeated_ack_without_seq_is_idempotent(setup):
    flow, _, _, client = setup
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.START_CASTING)
    for _ in range(3):
        assert ack(client, "start_casting_done").status_code == 200
    assert sync.get_event_status(EventSync.START_CASTING) == EventSync.DONE


def test_unknown_event_is_400(setup):
    _, _, _, client = setup
    assert ack(client, "no_such_event", seq=1).status_code == 400
    assert ack(client, "", seq=2).status_code == 400


def test_main_server_error_reason_reaches_the_waiter(setup):
    flow, _, _, client = setup
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.START_CASTING)
    errors = []
    def wait():
        try:
            sync.sync_on_event(EventSync.START_CASTING, timeout=5)
        except NerlnetMainServerError as error:
            errors.append(error)
    waiter = threading.Thread(target=wait)
    waiter.start()
    assert ack(client, "main_server_error|source s1 crashed", seq=9).status_code == 200
    waiter.join(3)
    assert len(errors) == 1 and errors[0].reason == "source s1 crashed"


def test_legacy_acks_retransmitted_by_an_old_main_server(setup):
    """Old main servers send each ack up to 6 times (no seq) and must not get a validation:
    one arriving during their retransmission wait crashes them ({badmatch, ok})."""
    flow, _, transmitter, client = setup
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.UPDATE_CSV)
    for _ in range(6):
        assert ack(client, "update_csv_done", legacy=True).status_code == 200
    assert sync.get_event_status(EventSync.UPDATE_CSV) == EventSync.DONE
    time.sleep(0.1)
    assert transmitter.validations == 0


def test_ack_before_initialization(monkeypatch):
    monkeypatch.setattr(globe, "experiment_focused_on", None)
    monkeypatch.setitem(receiver.receiver.config, "API_SERVER_EVENT_SYNC", None)
    response = receiver.receiver.test_client().post("/ackPy", data="update_csv_done", headers=V2_HEADERS)
    assert response.status_code == 200


# ---------------------------------------------------------------------------
# /phaseResults and legacy results
# ---------------------------------------------------------------------------
def post_chunk(client, chunk_seq, last=False, phase_seq=1, records=None):
    records = records if records is not None else [(f"w1#s1#{chunk_seq}#1#1.0#t#float", TENSOR)]
    body = encode_nres_chunk("training", last, phase_seq, chunk_seq, records)
    return client.post("/phaseResults", data=body, headers={**V2_HEADERS, "Content-Type": NRES_CONTENT_TYPE})


def test_phase_results_chunks_duplicates_and_last(setup):
    flow, _, _, client = setup
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.RESULTS)
    assert post_chunk(client, 0).status_code == 200
    assert post_chunk(client, 1).status_code == 200
    response = post_chunk(client, 1)                # retransmitted chunk
    assert response.status_code == 200 and "DUPLICATE" in response.get_data(as_text=True)
    assert sync.get_event_status(EventSync.RESULTS) == EventSync.WAIT
    assert post_chunk(client, 2, last=True, records=[]).status_code == 200
    assert sync.get_event_status(EventSync.RESULTS) == EventSync.DONE
    assert flow.phase.results_complete()
    assert flow.phase.get_num_of_results_chunks() == 3


def test_phase_results_through_the_router_without_headers(setup):
    """The router fallback forwards the chunk as form data: the body is self describing."""
    flow, _, _, client = setup
    body = encode_nres_chunk("training", True, 1, 0, [])
    assert client.post("/phaseResults", data=body, content_type="application/x-www-form-urlencoded").status_code == 200
    assert flow.phase.results_complete()


def test_bad_chunk_and_no_experiment_are_400(setup, monkeypatch):
    _, _, _, client = setup
    assert client.post("/phaseResults", data=b"garbage").status_code == 400
    monkeypatch.setattr(globe, "experiment_focused_on", None)
    assert post_chunk(client, 0).status_code == 400


def test_legacy_json_results_are_buffered(setup):
    flow, _, _, client = setup
    key = "w1#s1#0#1#1.0#t#float"
    assert client.post("/trainRes", json={key: list(TENSOR)}).status_code == 200
    assert client.post("/predRes", json={key: list(TENSOR)}).status_code == 200
    assert client.post("/trainRes", data="not json").status_code == 400
    assert len(flow.phase.get_raw_data_buffer()) == 2


def test_statistics_errors_are_answered_not_raised(setup, monkeypatch):
    _, _, transmitter, client = setup
    monkeypatch.setattr(globe, "experiment_focused_on", None) # handler error (no experiment)
    assert client.post("/statistics", data="c1&messages_sent:1:int#|").status_code == 400
    time.sleep(0.1)
    assert transmitter.validations == 0


# ---------------------------------------------------------------------------
# Receiver lifecycle
# ---------------------------------------------------------------------------
class Components():
    receiverIp = "127.0.0.1"
    receiverPort = "0"


@pytest.fixture
def running_receiver(setup):
    _, api_sync, transmitter, _ = setup
    receiver.start_receiver(Components(), transmitter, api_sync)
    yield receiver.get_receiver_address()
    receiver.stop_receiver()


def test_start_serve_and_stop_releases_the_port(running_receiver, setup):
    flow, _, _, _ = setup
    host, port = running_receiver
    assert receiver.is_receiver_running()
    flow.get_events_sync().set_event_wait(EventSync.UPDATE_CSV)
    response = requests.post(f"http://{host}:{port}/ackPy", data="update_csv_done", headers={**V2_HEADERS, "x-nerl-ack-seq": "1"}, timeout=5)
    assert response.status_code == 200
    assert flow.get_events_sync().get_event_status(EventSync.UPDATE_CSV) == EventSync.DONE
    assert receiver.stop_receiver() is True
    assert not receiver.is_receiver_running()
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
        sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        sock.bind((host, port))                     # released
    assert receiver.stop_receiver() is False


def test_second_start_is_refused(running_receiver, setup):
    _, api_sync, transmitter, _ = setup
    with pytest.raises(RuntimeError):
        receiver.start_receiver(Components(), transmitter, api_sync)


def test_busy_port_raises_the_real_oserror(setup):
    _, api_sync, transmitter, _ = setup
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as blocker:
        blocker.bind(("127.0.0.1", 0))
        blocker.listen(1)
        busy = Components()
        busy.receiverPort = str(blocker.getsockname()[1])
        with pytest.raises(OSError) as error_info:
            receiver.start_receiver(busy, transmitter, api_sync)
        assert error_info.value.errno == errno.EADDRINUSE
    assert not receiver.is_receiver_running()


def test_terminate_route_stops_the_receiver(running_receiver, setup):
    _, api_sync, _, _ = setup
    host, port = running_receiver
    api_sync.set_event_wait(EventSync.TERMINATE)
    assert requests.post(f"http://{host}:{port}/terminate", timeout=5).status_code == 200
    assert api_sync.get_event_status(EventSync.TERMINATE) == EventSync.DONE
    deadline = time.monotonic() + 3
    while receiver.is_receiver_running() and time.monotonic() < deadline:
        time.sleep(0.05)
    assert not receiver.is_receiver_running()


def test_init_receiver_sets_the_event_on_a_busy_port(setup):
    _, api_sync, transmitter, _ = setup
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as blocker:
        blocker.bind(("127.0.0.1", 0))
        blocker.listen(1)
        busy = Components()
        busy.receiverPort = str(blocker.getsockname()[1])
        problem = threading.Event()
        receiver.initReceiver(busy, transmitter, problem, api_sync)
        assert problem.is_set()


# ---------------------------------------------------------------------------
# ApiServer / Transmitter side of the protocol
# ---------------------------------------------------------------------------
def api_module():
    module = importlib.import_module("apiServer")
    return module if hasattr(module, "ApiServer") else importlib.import_module("apiServer.apiServer")


def test_api_server_reports_a_bind_failure_as_system_exit(monkeypatch):
    module = api_module()
    api = module.ApiServer.__new__(module.ApiServer)
    api.transmitter, api.apiserver_event_sync = None, EventSync()
    monkeypatch.setattr(module, "_receiver_thread", None)
    monkeypatch.setattr(module, "is_port_free", lambda port: True)
    monkeypatch.setattr(globe, "components", Components())
    def refuse(*args, **kwargs):
        raise OSError(errno.EADDRNOTAVAIL, "Can't assign requested address")
    monkeypatch.setattr(module.receiver, "start_receiver", refuse)
    with pytest.raises(SystemExit) as exit_info:
        api._start_receiver()
    assert isinstance(exit_info.value.__cause__, OSError)


def make_transmitter(monkeypatch, responses, **kwargs):
    from transmitter import Transmitter
    transmitter = Transmitter(None, "http://127.0.0.1:8080", **kwargs)
    calls = []
    def request(method, url, **request_kwargs):
        calls.append((url, request_kwargs))
        response = requests.models.Response()
        response.status_code, headers = responses[min(len(calls), len(responses)) - 1]
        response.headers.update(headers)
        response._content = b"OK"
        response.url = url
        return response
    monkeypatch.setattr(transmitter.session, "request", request)
    return transmitter, calls


def test_phase_update_negotiates_nres1(monkeypatch):
    transmitter, calls = make_transmitter(monkeypatch, [(200, {"x-nerl-results": "nres1"})])
    assert transmitter.clients_set_phase("training") == "nres1"
    assert calls[0][1]["headers"] == {"x-nerl-results": "nres1"}


def test_phase_update_with_an_old_main_server_is_json(monkeypatch):
    transmitter, _ = make_transmitter(monkeypatch, [(200, {})])
    assert transmitter.clients_set_phase("prediction") == "json"


def test_phase_update_json_preference_sends_no_header(monkeypatch):
    transmitter, calls = make_transmitter(monkeypatch, [(200, {})], results_format="json")
    assert transmitter.clients_set_phase("training") == "json"
    assert calls[0][1]["headers"] is None


class Piece():
    def get_source_name(self): return "s1"
    def get_target_workers(self): return "w1,w2"
    def get_num_of_batches(self): return 4
    def get_nerltensor_type(self): return "float"
    def get_phase(self): return "training"


def test_update_csv_v2_is_default_and_falls_back_to_v1(monkeypatch, tmp_path):
    csv_path = tmp_path / "piece.csv"
    csv_path.write_text("1,2\n3,4\n")
    transmitter, calls = make_transmitter(monkeypatch, [(500, {}), (200, {})])
    assert transmitter.csv_wire == "v2"
    transmitter.update_csv([str(csv_path)], [Piece()])
    (v2_url, v2_kwargs), (v1_url, v1_kwargs) = calls
    assert v2_kwargs["params"]["v"] == "2" and zlib.decompress(v2_kwargs["data"]) == b"1,2\n3,4\n"
    assert v1_kwargs["params"] is None
    assert zlib.decompress(v1_kwargs["data"]) == b"1#1#s1#w1,w2#training#4#float#1,2\n3,4\n"
    assert transmitter.csv_wire == "v1"             # remembered for the next pieces


def test_dc_stream_uses_the_path_field_of_each_asset(tmp_path):
    from contextlib import ExitStack
    module = api_module()
    training_dir = tmp_path / "artifacts"
    training_dir.mkdir()
    dc = {"model_sha": {"t1": {"infraType": "torch", "pt_path": "/local/m.pt"},
                        "o1": {"infraType": "onnx", "onnx_path": "/local/m.onnx", "onnx_training_artifacts": str(training_dir)}}}
    dc_path = tmp_path / "dc.json"
    dc_path.write_text(json.dumps(dc))
    assets = {"t1": {"sha": "t1", "remote_path": "/tmp/nerlnet/torch/models/pt/t1/m.pt", "path_field": "pt_path"},
              "o1": {"sha": "o1", "remote_path": "/tmp/nerlnet/onnx/models/o1/m.onnx", "path_field": "onnx_path"},
              "o1:training:0": {"sha": "o1", "remote_path": "/tmp/nerlnet/onnx/models/o1/optimizer.onnx",
                                "path_field": "onnx_training_artifacts"}}
    api = module.ApiServer.__new__(module.ApiServer)
    with ExitStack() as stack:
        sent = json.loads(api._prepare_dc_stream(stack, str(dc_path), assets).read())
    assert sent["model_sha"]["t1"]["pt_path"] == "/tmp/nerlnet/torch/models/pt/t1/m.pt"
    assert sent["model_sha"]["o1"]["onnx_path"] == "/tmp/nerlnet/onnx/models/o1/m.onnx"
    assert "pt_path" not in sent["model_sha"]["o1"]  # ONNX entries no longer get a pt_path
    assert sent["model_sha"]["o1"]["onnx_training_artifacts"] == "/tmp/nerlnet/onnx/models/o1"
