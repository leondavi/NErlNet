################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
apiServer side of the apiServer <-> main server transport (1.7.4 review):

  - updateCSV bodies: zlib level (default 1, NERLNET_CSV_ZLIB_LEVEL / csv_zlib_level),
    binary reading equal to the previous text mode reading, the next source compressed
    while the current one is sent (order, fields and the v1 fall back unchanged).
  - pooled connections are replaced after POOL_IDLE_REFRESH_S without requests: a request
    must not meet a keep-alive connection that the main server closes at that moment.
  - decode_nres_chunk works on bytes slices: same records and NresDecodeError for every
    malformed input as the previous memoryview decoder.
"""

import random
import re
import socket
import struct
import threading
import time
import zlib

import pytest
import requests

import transmitter as transmitter_module
from transmitter import (Transmitter, CSV_WIRE_V1, CSV_WIRE_V2, CSV_ZLIB_LEVEL_ENV, DEFAULT_CSV_ZLIB_LEVEL,
                         csv_zlib_level_from_env, read_csv_bytes)
from decoderHttpMainServer import (decode_nres_chunk, encode_nres_chunk, NresDecodeError, NRES_HEADER, NRES_KEY_LEN,
                                   NRES_TENSOR_LEN, NRES_MAGIC, NRES_VERSION, NRES_PHASE_NAMES, NRES_FLAG_LAST, NresChunk)
from nerl_errors import NerlnetHttpError, NerlnetTransportError

from .test_transmitter import RecordingRequest, FakeSourcePiece, make_response, MAIN_SERVER


@pytest.fixture
def make_transmitter(monkeypatch):
    def factory(result=None, on_call=None, **kwargs):
        transmitter = Transmitter(None, MAIN_SERVER, **kwargs)
        recorder = RecordingRequest(result, on_call)
        monkeypatch.setattr(transmitter.session, "request", recorder)
        return transmitter, recorder
    return factory


def write_bytes(tmp_path, name, data: bytes) -> str:
    path = tmp_path / name
    path.write_bytes(data)
    return str(path)


# ---------------------------------------------------------------------------
# zlib level
# ---------------------------------------------------------------------------
def test_default_zlib_level_is_fast_and_inflates_to_the_csv(make_transmitter, tmp_path, monkeypatch):
    monkeypatch.delenv(CSV_ZLIB_LEVEL_ENV, raising=False)
    csv = b"".join(b"%d,%d,%d\n" % (i, i * 7 % 255, i % 10) for i in range(5000))
    transmitter, recorder = make_transmitter()
    assert transmitter.csv_zlib_level == DEFAULT_CSV_ZLIB_LEVEL == 1
    transmitter.update_csv([write_bytes(tmp_path, "a.csv", csv)], [FakeSourcePiece("s1")])
    body = recorder.calls[0][2]["data"]
    assert body == zlib.compress(csv, 1)
    assert zlib.decompress(body) == csv


@pytest.mark.parametrize("value,expected", [("6", 6), ("0", 0), (" 9 ", 9), ("", 1), ("10", 1), ("-1", 1), ("fast", 1)])
def test_zlib_level_from_the_environment(monkeypatch, value, expected):
    monkeypatch.setenv(CSV_ZLIB_LEVEL_ENV, value)
    assert csv_zlib_level_from_env() == expected
    assert Transmitter(None, MAIN_SERVER).csv_zlib_level == expected


@pytest.mark.parametrize("level", [10, -1, 1.5, "6", True])
def test_invalid_zlib_level_argument_is_rejected(level):
    with pytest.raises(ValueError):
        Transmitter(None, MAIN_SERVER, csv_zlib_level=level)


def test_explicit_zlib_level_is_used_for_both_wire_formats(make_transmitter, tmp_path):
    csv = b"1,2,3\n" * 1000
    for wire in (CSV_WIRE_V1, CSV_WIRE_V2):
        transmitter, recorder = make_transmitter(csv_wire=wire, csv_zlib_level=6)
        transmitter.update_csv([write_bytes(tmp_path, "a.csv", csv)], [FakeSourcePiece("s1")])
        body = recorder.calls[0][2]["data"]
        prefix = b"1#1#s1#w1,w2#training#10#float#" if wire == CSV_WIRE_V1 else b""
        assert body == zlib.compress(prefix + csv, 6)


# ---------------------------------------------------------------------------
# binary reading == previous text mode reading
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("data", [
    b"1,2,3\n4,5,6\n",
    b"1,2,3\r\n4,5,6\r\n",          # csv written on Windows
    b"1,2\r3,4\r",                   # old Mac line ends
    b"1,2\r\n3,4\n5,6\r7,8",         # mixed, no final newline
    "x,\u00e9,y\n".encode("utf-8"),  # non ascii text
    b"",
])
def test_read_csv_bytes_equals_text_mode_reading(tmp_path, data):
    path = write_bytes(tmp_path, "a.csv", data)
    with open(path, "r", encoding="utf-8") as text_file:
        assert read_csv_bytes(path) == text_file.read().encode()


# ---------------------------------------------------------------------------
# next source compressed while the current one is sent
# ---------------------------------------------------------------------------
def test_sources_are_sent_in_order_with_their_own_bodies(make_transmitter, tmp_path):
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V2)
    csvs = [(b"%d,%d\n" % (i, i)) * (i + 1) for i in range(5)]
    files = [write_bytes(tmp_path, f"s{i}.csv", csv) for i, csv in enumerate(csvs)]
    transmitter.update_csv(files, [FakeSourcePiece(f"s{i}", batches=i) for i in range(5)])
    assert [call[2]["params"]["index"] for call in recorder.calls] == [1, 2, 3, 4, 5]
    assert [call[2]["params"]["total"] for call in recorder.calls] == [5] * 5
    assert [call[2]["params"]["source"] for call in recorder.calls] == [f"s{i}" for i in range(5)]
    assert [zlib.decompress(call[2]["data"]) for call in recorder.calls] == csvs


def test_the_next_body_is_prepared_while_the_current_request_is_on_the_wire(make_transmitter, tmp_path, monkeypatch):
    """While source 1 is posted, the body of source 2 is already being made (in another thread)."""
    started = []
    real_csv_body = Transmitter._csv_body

    def csv_body(self, csv_file, fields, csv_wire):
        started.append(fields[0])
        return real_csv_body(self, csv_file, fields, csv_wire)
    monkeypatch.setattr(Transmitter, "_csv_body", csv_body)

    seen_during_post = []

    def on_call(method, url, kwargs):
        index = kwargs["params"]["index"]
        deadline = time.monotonic() + 5
        while index < 3 and index + 1 not in started and time.monotonic() < deadline:
            time.sleep(0.001)
        seen_during_post.append(list(started))
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V2, on_call=on_call)
    files = [write_bytes(tmp_path, f"s{i}.csv", b"1,2\n") for i in range(3)]
    transmitter.update_csv(files, [FakeSourcePiece(f"s{i}") for i in range(3)])
    assert seen_during_post[0][:2] == [1, 2] and seen_during_post[1][:3] == [1, 2, 3]


def test_v1_fall_back_remakes_the_prepared_v2_body_of_the_next_source(make_transmitter, tmp_path):
    responses = iter([make_response(500, "v2 unsupported")] + [make_response(200)] * 3)
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V2)
    recorder.on_call = lambda method, url, kwargs: setattr(recorder, "result", next(responses))
    files = [write_bytes(tmp_path, f"s{i}.csv", b"%d\n" % i) for i in range(3)]
    transmitter.update_csv(files, [FakeSourcePiece(f"s{i}") for i in range(3)])
    assert transmitter.csv_wire == CSV_WIRE_V1
    assert [call[2]["params"] is not None for call in recorder.calls] == [True, False, False, False]
    assert [zlib.decompress(call[2]["data"]) for call in recorder.calls[1:]] == [
        b"1#3#s0#w1,w2#training#10#float#0\n", b"2#3#s1#w1,w2#training#10#float#1\n", b"3#3#s2#w1,w2#training#10#float#2\n"]


def test_an_error_stops_the_upload_without_sending_the_prepared_body(make_transmitter, tmp_path):
    transmitter, recorder = make_transmitter(result=make_response(400, "Bad request"), csv_wire=CSV_WIRE_V2)
    files = [write_bytes(tmp_path, f"s{i}.csv", b"1\n") for i in range(3)]
    with pytest.raises(NerlnetHttpError):
        transmitter.update_csv(files, [FakeSourcePiece(f"s{i}") for i in range(3)])
    assert len(recorder.calls) == 1


def test_a_missing_csv_file_raises_after_the_sources_before_it(make_transmitter, tmp_path):
    transmitter, recorder = make_transmitter(csv_wire=CSV_WIRE_V2)
    files = [write_bytes(tmp_path, "s0.csv", b"1\n"), str(tmp_path / "missing.csv")]
    with pytest.raises(FileNotFoundError):
        transmitter.update_csv(files, [FakeSourcePiece("s0"), FakeSourcePiece("s1")])
    assert len(recorder.calls) == 1


def test_update_csv_without_sources_sends_nothing(make_transmitter):
    transmitter, recorder = make_transmitter()
    transmitter.update_csv([], [])
    assert recorder.calls == []


# ---------------------------------------------------------------------------
# idle keep-alive connections
# ---------------------------------------------------------------------------
def test_pool_is_dropped_only_after_the_idle_threshold(make_transmitter, monkeypatch):
    transmitter, recorder = make_transmitter()
    closes = []
    monkeypatch.setattr(transmitter.session, "close", lambda: closes.append(True))
    transmitter.restart()
    transmitter.restart()                       # back to back: the pooled connection is reused
    assert closes == []
    transmitter._last_request_end -= transmitter_module.POOL_IDLE_REFRESH_S + 0.5
    transmitter.restart()                       # after the idle threshold: a new connection
    assert closes == [True]
    assert len(recorder.calls) == 3


def test_failed_requests_also_count_as_activity(make_transmitter):
    transmitter, _ = make_transmitter(result=make_response(500, "boom"))
    with pytest.raises(NerlnetHttpError):
        transmitter.restart()
    assert transmitter._last_request_end is not None


class ClosingKeepAliveServer():
    """
    HTTP server that answers the first request of a connection and closes the connection
    when a second request arrives on it, without answering: a keep-alive connection whose
    idle close (cowboy request_timeout) crosses the next request.
    """
    def __init__(self):
        self.listener = socket.socket()
        self.listener.bind(("127.0.0.1", 0))
        self.listener.listen(8)
        self.port = self.listener.getsockname()[1]
        self.connections = 0
        threading.Thread(target=self._serve, daemon=True).start()

    def _serve(self):
        while True:
            try:
                conn, _ = self.listener.accept()
            except OSError:
                return
            self.connections += 1
            threading.Thread(target=self._handle, args=(conn,), daemon=True).start()

    @staticmethod
    def _read_request(conn, buf):
        while b"\r\n\r\n" not in buf:
            data = conn.recv(65536)
            if not data:
                return None, b""
            buf += data
        head, _, rest = buf.partition(b"\r\n\r\n")
        length = next((int(line.split(b":")[1]) for line in head.split(b"\r\n") if line.lower().startswith(b"content-length:")), 0)
        while len(rest) < length:
            rest += conn.recv(65536)
        return head, rest[length:]

    def _handle(self, conn):
        with conn:
            conn.settimeout(5)
            head, buf = self._read_request(conn, b"")
            if head is None:
                return
            conn.sendall(b"HTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\nOK")
            self._read_request(conn, buf) # the second request: closed unanswered

    def close(self):
        self.listener.close()


def test_request_after_idle_uses_a_new_connection_not_the_one_the_server_closes(monkeypatch):
    server = ClosingKeepAliveServer()
    monkeypatch.setattr(transmitter_module, "POOL_IDLE_REFRESH_S", 0.05)
    transmitter = Transmitter(None, f"http://127.0.0.1:{server.port}")
    try:
        transmitter.restart()
        time.sleep(0.1)
        transmitter.restart()       # previously: sent on the pooled connection -> closed unanswered
        assert server.connections == 2
    finally:
        transmitter.close()
        server.close()


def test_without_the_idle_refresh_the_reused_connection_fails(monkeypatch):
    """The failure the refresh avoids (validates the server model of the test above)."""
    server = ClosingKeepAliveServer()
    monkeypatch.setattr(transmitter_module, "POOL_IDLE_REFRESH_S", 3600)
    transmitter = Transmitter(None, f"http://127.0.0.1:{server.port}")
    try:
        transmitter.restart()
        with pytest.raises(NerlnetTransportError):
            transmitter.restart()
    finally:
        transmitter.close()
        server.close()


# ---------------------------------------------------------------------------
# NRES decode: same results as the previous (memoryview) decoder
# ---------------------------------------------------------------------------
def reference_decode(buf) -> NresChunk:
    """The decoder of 1.7.3 (memoryview based), kept here as the reference."""
    view = memoryview(buf)
    if len(view) < NRES_HEADER.size:
        raise NresDecodeError("short")
    magic, version, phase_code, flags, _rsv, phase_seq, chunk_seq, count, tag = NRES_HEADER.unpack_from(view, 0)
    if magic != NRES_MAGIC or version != NRES_VERSION or phase_code not in NRES_PHASE_NAMES:
        raise NresDecodeError("header")
    offset = NRES_HEADER.size
    records = []
    for _ in range(count):
        if offset + NRES_KEY_LEN.size > len(view):
            raise NresDecodeError("key length")
        (key_len,) = NRES_KEY_LEN.unpack_from(view, offset)
        offset += NRES_KEY_LEN.size
        key_end = offset + key_len
        if key_end + NRES_TENSOR_LEN.size > len(view):
            raise NresDecodeError("key")
        try:
            key = bytes(view[offset:key_end]).decode('utf-8')
        except UnicodeDecodeError:
            raise NresDecodeError("utf-8") from None
        (tensor_len,) = NRES_TENSOR_LEN.unpack_from(view, key_end)
        offset = key_end + NRES_TENSOR_LEN.size
        if offset + tensor_len > len(view):
            raise NresDecodeError("tensor")
        records.append((key, bytes(view[offset:offset + tensor_len])))
        offset += tensor_len
    if offset != len(view):
        raise NresDecodeError("trailing")
    return NresChunk(NRES_PHASE_NAMES[phase_code], bool(flags & NRES_FLAG_LAST), phase_seq, chunk_seq, records, tag)


def sample_chunk(rng, count=12) -> bytes:
    records = [(f"w{i}#s{rng.randrange(3)}#{i}#17000{i}#{rng.random()*1e3:.3f}#tok#float",
                bytes(rng.randrange(256) for _ in range(rng.randrange(0, 40)))) for i in range(count)]
    return encode_nres_chunk(rng.choice(["training", "prediction"]), rng.random() < 0.5, rng.randrange(2**32),
                             rng.randrange(2**32), records, rng.randrange(2**32))


def outcome(decoder, data):
    try:
        return decoder(data)
    except NresDecodeError:
        return NresDecodeError


def test_decode_matches_the_reference_on_valid_chunks_and_buffer_types():
    rng = random.Random(1)
    for _ in range(50):
        data = sample_chunk(rng)
        expected = reference_decode(data)
        for buf in (data, bytearray(data), memoryview(data)):
            assert decode_nres_chunk(buf) == expected


def test_every_truncation_and_extension_raises_nres_decode_error():
    data = sample_chunk(random.Random(2), count=4)
    for cut in range(len(data)):
        assert outcome(decode_nres_chunk, data[:cut]) is NresDecodeError
    assert outcome(decode_nres_chunk, data + b"\0") is NresDecodeError


def test_random_corruptions_give_the_reference_outcome():
    rng = random.Random(3)
    for _ in range(3000):
        data = bytearray(sample_chunk(rng, count=rng.randrange(0, 5)))
        for _ in range(rng.randrange(1, 4)):
            data[rng.randrange(len(data))] = rng.randrange(256)
        if rng.random() < 0.3: # a corrupted count / length field
            struct.pack_into(">I", data, 16, rng.randrange(8))
        assert outcome(decode_nres_chunk, bytes(data)) == outcome(reference_decode, bytes(data))


def test_non_utf8_key_is_a_decode_error():
    data = encode_nres_chunk("training", True, 1, 0, [("k", b"\x01")])
    key_at = NRES_HEADER.size + NRES_KEY_LEN.size
    with pytest.raises(NresDecodeError, match="utf-8"):
        decode_nres_chunk(data[:key_at] + b"\xff" + data[key_at + 1:])


# ---------------------------------------------------------------------------
# receiver: HTTP/1.1 keep-alive connections
# ---------------------------------------------------------------------------
import http.client
import receiver
import globalVars as globe
from events_sync import EventSync


class ReceiverComponents():
    receiverIp = "127.0.0.1"
    receiverPort = "0"


class CountingFlow():
    """A focused experiment whose phase only counts results chunks."""
    def __init__(self):
        self.events_sync_inst = EventSync()
        self.chunks = []

    def get_events_sync(self):
        return self.events_sync_inst

    def get_current_experiment_phase(self):
        return self

    def add_results_chunk(self, chunk):
        self.chunks.append(chunk)
        return True


@pytest.fixture
def live_receiver(monkeypatch):
    """The real receiver on a free port; yields (port, server, opened connections counter)."""
    flow = CountingFlow()
    monkeypatch.setattr(globe, "experiment_focused_on", flow)
    receiver.ack_seq_history.clear()
    opened = []
    real_track = receiver.ReceiverWSGIServer.track_connection

    def track(self, connection, is_open):
        if is_open:
            opened.append(connection)
        real_track(self, connection, is_open)
    monkeypatch.setattr(receiver.ReceiverWSGIServer, "track_connection", track)
    receiver.start_receiver(ReceiverComponents(), None, EventSync())
    server = receiver._server
    try:
        yield server.port, server, opened, flow
    finally:
        receiver.stop_receiver()


def ack_request(conn, seq, body=b"update_csv_done", extra_headers=None):
    headers = {"x-nerl-proto": "2", "x-nerl-ack-seq": str(seq), "content-type": "text/plain"}
    headers.update(extra_headers or {})
    conn.request("POST", "/ackPy", body=body, headers=headers)
    response = conn.getresponse()
    return response, response.read()


def raw_exchange(port, payload: bytes, quiet_s=0.5, timeout=5.0):
    """Send raw bytes; returns (received bytes, closed by the receiver) after EOF or quiet_s without data."""
    with socket.create_connection(("127.0.0.1", port), timeout=timeout) as sock:
        sock.sendall(payload)
        data = sock.recv(65536)
        sock.settimeout(quiet_s)
        while True:
            try:
                chunk = sock.recv(65536)
            except socket.timeout:
                return data, False
            if not chunk:
                return data, True
            data += chunk


def statuses(data: bytes) -> list:
    return re.findall(rb"HTTP/1\.[01] (\d{3})", data)


def test_sequential_messages_share_one_connection(live_receiver):
    port, server, opened, flow = live_receiver
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        for seq in range(1, 31):
            response, _ = ack_request(conn, seq)
            assert response.status == 200
            assert (response.getheader("connection") or "").lower() != "close"
        chunk = encode_nres_chunk("training", True, 1, 0, [("w1#s1#0#1#1.0#t#float", b"\x01\x02")])
        conn.request("POST", "/phaseResults", body=chunk, headers={"content-type": "application/x-nerl-results"})
        response = conn.getresponse()
        assert response.status == 200 and response.read()
    finally:
        conn.close()
    assert len(opened) == 1
    assert len(flow.chunks) == 1


def test_a_body_the_route_does_not_read_does_not_corrupt_the_next_request(live_receiver):
    """404 (no such route) with a body, then an ack on the same connection."""
    port, _, opened, _ = live_receiver
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        conn.request("POST", "/noSuchRoute", body=b"x" * 100000, headers={"content-type": "application/octet-stream"})
        response = conn.getresponse()
        response.read()
        assert response.status == 404
        response, body = ack_request(conn, 1)
        assert response.status == 200
    finally:
        conn.close()
    assert len(opened) == 1


def test_pipelined_requests_are_answered_in_order(live_receiver):
    port, _, _, _ = live_receiver
    def ack_bytes(seq, event):
        return (b"POST /ackPy HTTP/1.1\r\nHost: x\r\nx-nerl-proto: 2\r\nx-nerl-ack-seq: %d\r\n"
                b"content-type: text/plain\r\ncontent-length: %d\r\n\r\n%s" % (seq, len(event), event))
    data, closed = raw_exchange(port, ack_bytes(1, b"update_csv_done") + ack_bytes(2, b"no_such_event") + ack_bytes(3, b"update_phase_done"))
    assert statuses(data) == [b"200", b"400", b"200"]
    assert not closed


def test_requests_werkzeug_handles_still_close_the_connection(live_receiver):
    port, _, _, _ = live_receiver
    chunked = (b"POST /ackPy HTTP/1.1\r\nHost: x\r\nx-nerl-proto: 2\r\nx-nerl-ack-seq: 9\r\n"
               b"transfer-encoding: chunked\r\n\r\nf\r\nupdate_csv_done\r\n0\r\n\r\n")
    data, closed = raw_exchange(port, chunked)
    assert statuses(data) == [b"200"] and b"connection: close" in data.lower() and closed
    closing = (b"POST /ackPy HTTP/1.1\r\nHost: x\r\nconnection: close\r\nx-nerl-proto: 2\r\nx-nerl-ack-seq: 10\r\n"
               b"content-length: 15\r\n\r\nupdate_csv_done")
    data, closed = raw_exchange(port, closing)
    assert statuses(data) == [b"200"] and b"connection: close" in data.lower() and closed
    http10 = b"POST /ackPy HTTP/1.0\r\nx-nerl-proto: 2\r\nx-nerl-ack-seq: 11\r\ncontent-length: 15\r\n\r\nupdate_csv_done"
    data, closed = raw_exchange(port, http10)
    assert statuses(data) == [b"200"] and closed


def test_client_closing_inside_the_body_does_not_break_the_receiver(live_receiver):
    port, _, _, _ = live_receiver
    with socket.create_connection(("127.0.0.1", port), timeout=5) as sock:
        sock.sendall(b"POST /phaseResults HTTP/1.1\r\nHost: x\r\ncontent-length: 1000\r\n\r\nNRES")
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        response, _ = ack_request(conn, 1)
        assert response.status == 200
    finally:
        conn.close()


def test_stop_receiver_closes_idle_keep_alive_connections(live_receiver):
    port, server, _, _ = live_receiver
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        response, _ = ack_request(conn, 1)
        assert response.status == 200
        assert server.open_connections() == 1
        receiver.stop_receiver()
        deadline = time.monotonic() + 3
        while server.open_connections() and time.monotonic() < deadline:
            time.sleep(0.02)
        assert server.open_connections() == 0
        conn.sock.settimeout(2)
        assert conn.sock.recv(1) == b""          # the receiver closed the connection
    finally:
        conn.close()


def test_an_idle_keep_alive_connection_is_closed_after_the_idle_timeout(live_receiver, monkeypatch):
    port, server, _, _ = live_receiver
    monkeypatch.setattr(receiver.KeepAliveRequestHandler, "timeout", 0.3)
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        response, _ = ack_request(conn, 1)
        assert response.status == 200
        conn.sock.settimeout(3)
        assert conn.sock.recv(1) == b""          # closed by the receiver after 0.3 s without a request
    finally:
        conn.close()
    assert receiver.KEEP_ALIVE_IDLE_TIMEOUT_S > 120  # longer than httpc's keep_alive_timeout: the client closes first


def test_keep_alive_connections_send_without_nagle_delay(live_receiver):
    """TCP_NODELAY on accepted connections: werkzeug's two sends per response would wait for the
    client's delayed ACK (40 ms per request on Linux) on a connection that stays open."""
    port, server, _, _ = live_receiver
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        ack_request(conn, 1)
        with server._connections_lock:
            connections = list(server._connections)
        assert connections and all(c.getsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY) for c in connections)
        start = time.perf_counter()
        for seq in range(2, 42):
            response, _ = ack_request(conn, seq)
            assert response.status == 200
        assert (time.perf_counter() - start) / 40 < 0.02
    finally:
        conn.close()


# ---------------------------------------------------------------------------
# receiver: allowed hosts (NERLNET_RECEIVER_ALLOWED_HOSTS, opt-in)
# ---------------------------------------------------------------------------
class DeviceComponents():
    devicesIp = ["192.168.1.10", "192.168.1.11"]


@pytest.mark.parametrize("spec,peer,allowed", [
    ("", "203.0.113.9", True),                         # unset: every host (as before)
    ("devices", "192.168.1.11", True),
    ("devices", "192.168.1.99", False),
    ("devices", "127.0.0.1", True),                    # loopback always
    ("devices", "::1", True),
    ("devices", "::ffff:192.168.1.10", True),          # IPv4 mapped IPv6 peer
    ("10.0.4.0/24", "10.0.4.7", True),
    ("10.0.4.0/24", "192.168.1.10", False),            # devices not listed
    ("devices, 10.0.4.7", "10.0.4.7", True),
    ("192.168.1.50", "192.168.1.50", True),
    ("devices", "not-an-ip", False),
    ("bogus-entry", "192.168.1.10", False),            # invalid list: refuse (logged)
])
def test_check_peer(spec, peer, allowed):
    refused = receiver.check_peer(peer, {receiver.RECEIVER_ALLOWED_HOSTS_ENV: spec}, DeviceComponents())
    assert (refused is None) == allowed


def test_allowed_hosts_rejects_an_empty_list():
    with pytest.raises(ValueError):
        receiver.AllowedHosts(" , ")


def test_a_host_not_allowed_gets_403_and_changes_nothing(monkeypatch):
    flow = CountingFlow()
    monkeypatch.setattr(globe, "experiment_focused_on", flow)
    monkeypatch.setattr(globe, "components", DeviceComponents(), raising=False)
    api_sync = EventSync()
    monkeypatch.setitem(receiver.receiver.config, "API_SERVER_EVENT_SYNC", api_sync)
    receiver.ack_seq_history.clear()
    monkeypatch.setenv(receiver.RECEIVER_ALLOWED_HOSTS_ENV, "devices")
    client = receiver.receiver.test_client()
    stranger = {"REMOTE_ADDR": "192.168.1.99"}
    response = client.post("/ackPy", data="main_server_error|spoofed", headers={"x-nerl-proto": "2", "x-nerl-ack-seq": "1"},
                           environ_base=stranger)
    assert response.status_code == 403
    assert not api_sync.get_error_status()
    api_sync.set_event_wait(EventSync.TERMINATE)
    assert client.post("/terminate", environ_base=stranger).status_code == 403
    assert api_sync.get_event_status(EventSync.TERMINATE) == EventSync.WAIT
    device = {"REMOTE_ADDR": "192.168.1.10"}
    response = client.post("/ackPy", data="main_server_error|real", headers={"x-nerl-proto": "2", "x-nerl-ack-seq": "2"},
                           environ_base=device)
    assert response.status_code == 200 and api_sync.get_error_status()
