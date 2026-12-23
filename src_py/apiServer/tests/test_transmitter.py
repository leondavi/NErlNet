################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of transmitter.py with a mocked requests.Session.request: timeouts,
HTTP errors, refused connections, retry policy and the updateCSV wire formats.
"""

import io
import socket
import threading
import zlib
import pytest
import requests

import transmitter as transmitter_module
from transmitter import (Transmitter, CSV_WIRE_V1, CSV_WIRE_V2, CONNECT_TIMEOUT_S, DEFAULT_READ_TIMEOUT_S,
                         UPDATE_CSV_MIN_READ_TIMEOUT_S, SEND_JSONS_MIN_READ_TIMEOUT_S, create_http_session,
                         multipart_files_size)
from events_sync import EventSync
from nerl_errors import NerlnetError, NerlnetTransportError, NerlnetHttpError

MAIN_SERVER = "http://127.0.0.1:8080"


def make_response(status=200, text="OK", url=MAIN_SERVER):
    response = requests.models.Response()
    response.status_code = status
    response._content = text.encode()
    response.url = url
    return response


class RecordingRequest():
    """Replacement of Session.request: records calls, returns / raises what it is told to."""

    def __init__(self, result=None, on_call=None):
        self.calls = []
        self.result = result if result is not None else make_response()
        self.on_call = on_call

    def __call__(self, method, url, **kwargs):
        self.calls.append((method, url, kwargs))
        if self.on_call:
            self.on_call(method, url, kwargs)
        if isinstance(self.result, BaseException):
            raise self.result
        return self.result


@pytest.fixture
def make_transmitter(monkeypatch):
    def factory(result=None, on_call=None, **kwargs):
        transmitter = Transmitter(None, MAIN_SERVER, **kwargs)
        recorder = RecordingRequest(result, on_call)
        monkeypatch.setattr(transmitter.session, "request", recorder)
        return transmitter, recorder
    return factory


class FakeSourcePiece():
    def __init__(self, source_name="s1", workers="w1,w2", batches=10, nerltensor_type="float", phase="training"):
        self.source_name, self.workers, self.batches, self.type, self.phase = source_name, workers, batches, nerltensor_type, phase

    def get_source_name(self):
        return self.source_name

    def get_target_workers(self):
        return self.workers

    def get_num_of_batches(self):
        return self.batches

    def get_nerltensor_type(self):
        return self.type

    def get_phase(self):
        return self.phase


# ---------------------------------------------------------------------------
# Session / retry policy
# ---------------------------------------------------------------------------
def test_one_session_with_connect_only_retries():
    transmitter = Transmitter(None, MAIN_SERVER)
    session = transmitter.session
    assert isinstance(session, requests.Session)
    retry = session.get_adapter(MAIN_SERVER).max_retries
    assert retry.connect == 3
    assert retry.read == 0
    assert retry.status == 0
    assert retry.backoff_factor == 0.5
    assert transmitter.csv_wire == CSV_WIRE_V2  # protocol v2 default
    transmitter.close()


def test_broken_terminate_path_is_removed():
    assert not hasattr(Transmitter, "terminate_receiver")
    assert not hasattr(Transmitter, "terminate")


def test_invalid_csv_wire():
    with pytest.raises(ValueError):
        Transmitter(None, MAIN_SERVER, csv_wire="v3")


# ---------------------------------------------------------------------------
# Errors and timeouts
# ---------------------------------------------------------------------------
def test_explicit_default_timeout(make_transmitter):
    transmitter, recorder = make_transmitter()
    transmitter.clients_set_phase("training")
    method, url, kwargs = recorder.calls[0]
    assert method == "POST"
    assert url == MAIN_SERVER + "/clientsPhaseUpdate"
    assert kwargs["data"] == "training"
    assert kwargs["timeout"] == (CONNECT_TIMEOUT_S, DEFAULT_READ_TIMEOUT_S)


def test_read_timeout_raises_transport_error(make_transmitter):
    cause = requests.exceptions.ReadTimeout("read timed out")
    transmitter, _ = make_transmitter(result=cause)
    with pytest.raises(NerlnetTransportError) as info:
        transmitter.start_casting(type("Phase", (), {"get_sources_str_list": lambda self: "s1,s2"})())
    assert info.value.url == MAIN_SERVER + "/startCasting"
    assert info.value.cause is cause
    assert isinstance(info.value, ConnectionError)
    assert isinstance(info.value, NerlnetError)
    assert not isinstance(info.value, NerlnetHttpError)


def test_http_500_raises_http_error(make_transmitter):
    transmitter, _ = make_transmitter(result=make_response(500, "internal error: badmatch"))
    with pytest.raises(NerlnetHttpError) as info:
        transmitter.send_ack_validation()
    assert info.value.status == 500
    assert "badmatch" in info.value.body
    assert info.value.url == MAIN_SERVER + "/apiserver_ack_validation"
    assert isinstance(info.value, NerlnetTransportError)


def test_connection_refused_mocked(make_transmitter):
    transmitter, _ = make_transmitter(result=requests.exceptions.ConnectionError("[Errno 61] Connection refused"))
    with pytest.raises(NerlnetTransportError) as info:
        transmitter.restart()
    assert "Connection refused" in str(info.value)


def test_connection_refused_real_socket():
    """A real refused connection goes through the retry adapter and ends as NerlnetTransportError."""
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
        sock.bind(("127.0.0.1", 0))
        free_port = sock.getsockname()[1]
    transmitter = Transmitter(None, f"http://127.0.0.1:{free_port}")
    transmitter.session.get_adapter("http://").max_retries.backoff_factor = 0  # keep the test fast
    with pytest.raises(NerlnetTransportError):
        transmitter.clients_set_phase("training")
    transmitter.close()


# ---------------------------------------------------------------------------
# sendJsons
# ---------------------------------------------------------------------------
def test_send_jsons_scales_read_timeout_with_payload(make_transmitter):
    transmitter, recorder = make_transmitter()
    big_model = io.BytesIO(b"\0" * (40 * 1024 * 1024))  # 40 MB -> 80 s
    files = [("jsons/dc.json", ("dc.json", io.BytesIO(b"{}"), "application/json")),
             ("torch/models/pt/x/m.pt", ("m.pt", big_model, "application/octet-stream"))]
    transmitter.send_jsons_to_devices(files)
    _, url, kwargs = recorder.calls[0]
    assert url == "http://127.0.0.1:8484/sendJsons"
    connect_timeout, read_timeout = kwargs["timeout"]
    assert connect_timeout == CONNECT_TIMEOUT_S
    assert read_timeout == pytest.approx(80, rel=0.01)


def test_send_jsons_minimum_read_timeout(make_transmitter):
    transmitter, recorder = make_transmitter()
    transmitter.send_jsons_to_devices([("dc", ("dc.json", io.BytesIO(b"{}"), "application/json"))])
    assert recorder.calls[0][2]["timeout"] == (CONNECT_TIMEOUT_S, SEND_JSONS_MIN_READ_TIMEOUT_S)


def test_multipart_files_size_of_real_file(tmp_path):
    path = tmp_path / "conn.json"
    path.write_bytes(b"x" * 1234)
    with open(path, "rb") as handle:
        assert multipart_files_size([("conn", ("conn.json", handle, "application/json"))]) == 1234


# ---------------------------------------------------------------------------
# updateCSV
# ---------------------------------------------------------------------------
def write_csv(tmp_path, name, text):
    path = tmp_path / name
    path.write_text(text)
    return str(path)


def test_update_csv_v1_body(make_transmitter, tmp_path):
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V1)
    csv_text = "1,2,3\n4,5,6\n"
    csv_files = [write_csv(tmp_path, "a.csv", csv_text), write_csv(tmp_path, "b.csv", "7,8,9\n")]
    pieces = [FakeSourcePiece("s1"), FakeSourcePiece("s2", workers="w3", nerltensor_type="float16", phase="prediction")]
    transmitter.update_csv(csv_files, pieces)
    assert len(recorder.calls) == 2
    _, url, kwargs = recorder.calls[0]
    assert url == MAIN_SERVER + "/updateCSV"
    assert kwargs["params"] is None
    assert zlib.decompress(kwargs["data"]).decode() == f"1#2#s1#w1,w2#training#10#float#{csv_text}"
    assert kwargs["timeout"] == (CONNECT_TIMEOUT_S, UPDATE_CSV_MIN_READ_TIMEOUT_S)
    assert zlib.decompress(recorder.calls[1][2]["data"]).decode() == "2#2#s2#w3#prediction#10#float16#7,8,9\n"


def test_update_csv_v2_query_and_body(make_transmitter, tmp_path):
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V2)
    csv_text = "1,2,3\n"
    transmitter.update_csv([write_csv(tmp_path, "a.csv", csv_text)], [FakeSourcePiece("s1", workers=["w1", "w2"], batches=3)])
    _, url, kwargs = recorder.calls[0]
    assert url == MAIN_SERVER + "/updateCSV"
    assert kwargs["params"] == {"v": "2", "index": 1, "total": 1, "source": "s1", "workers": "w1,w2",
                                "phase": "training", "batches": 3, "type": "float"}
    assert zlib.decompress(kwargs["data"]).decode() == csv_text


def test_update_csv_length_mismatch(make_transmitter):
    transmitter, _ = make_transmitter()
    with pytest.raises(ValueError):
        transmitter.update_csv(["a.csv"], [])


def test_update_csv_http_error_stops_the_upload(make_transmitter, tmp_path):
    transmitter, recorder = make_transmitter(result=make_response(404, "no route"), csv_wire=CSV_WIRE_V1)
    csv_files = [write_csv(tmp_path, "a.csv", "1\n"), write_csv(tmp_path, "b.csv", "2\n")]
    with pytest.raises(NerlnetHttpError):
        transmitter.update_csv(csv_files, [FakeSourcePiece("s1"), FakeSourcePiece("s2")])
    assert len(recorder.calls) == 1


def test_update_csv_v2_rejection_of_a_v2_main_server_is_raised_not_downgraded(make_transmitter, tmp_path):
    """A v2 main server answers 400 for bad fields (initHandler:validate_fields): no v1 retry, no downgrade."""
    transmitter, recorder = make_transmitter(result=make_response(400, "Bad request"), csv_wire=CSV_WIRE_V2)
    with pytest.raises(NerlnetHttpError) as info:
        transmitter.update_csv([write_csv(tmp_path, "a.csv", "1\n")], [FakeSourcePiece("no_such_source")])
    assert info.value.status == 400
    assert len(recorder.calls) == 1
    assert transmitter.csv_wire == CSV_WIRE_V2


@pytest.mark.parametrize("status", [500, 404, 405, 501])
def test_update_csv_main_server_without_v2_falls_back_to_v1(make_transmitter, tmp_path, status):
    """Main servers before protocol v2 crash on the v2 body (500); a missing route / method is 404 / 405 / 501."""
    responses = iter([make_response(status, "v2 unsupported"), make_response(200), make_response(200)])
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V2)
    recorder.on_call = lambda method, url, kwargs: setattr(recorder, "result", next(responses))
    csv_files = [write_csv(tmp_path, "a.csv", "1\n"), write_csv(tmp_path, "b.csv", "2\n")]
    transmitter.update_csv(csv_files, [FakeSourcePiece("s1"), FakeSourcePiece("s2")])
    assert transmitter.csv_wire == CSV_WIRE_V1
    assert [call[2]["params"] is not None for call in recorder.calls] == [True, False, False]


# ---------------------------------------------------------------------------
# statistics: request + wait for the ack of the receiver thread
# ---------------------------------------------------------------------------
def test_statistics_waits_for_receiver_ack(make_transmitter):
    sync = EventSync()

    def receiver_acks_later(method, url, kwargs):
        threading.Timer(0.1, sync.set_event_done, args=(EventSync.COMMUNICATION_STATS,)).start()

    transmitter, recorder = make_transmitter(on_call=receiver_acks_later)
    transmitter.statistics(sync)
    assert recorder.calls[0][1] == MAIN_SERVER + "/statistics"
    assert sync.get_event_status(EventSync.COMMUNICATION_STATS) == EventSync.DONE


def test_statistics_post_failure_raises_before_waiting(make_transmitter):
    sync = EventSync()
    transmitter, _ = make_transmitter(result=requests.exceptions.ConnectionError("refused"))
    with pytest.raises(NerlnetTransportError):
        transmitter.statistics(sync)


def test_create_http_session_is_independent():
    assert create_http_session() is not create_http_session()
    assert transmitter_module.CSV_WIRE_FORMATS == (CSV_WIRE_V1, CSV_WIRE_V2)
