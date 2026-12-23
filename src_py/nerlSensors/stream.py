"""
Sensor stream clients: push samples into a Nerlnet sensor source.

Transports (match the source "args" driver):
    tcp   driver=tcp;port=<p>;shape=...   reliable, ordered, any frame size
    udp   driver=udp;port=<p>;shape=...   lowest latency, frames <= 64 KB, may drop
    http  driver=push;shape=...           POST to the source port /pushSamples
                                          (no extra port; goes through firewalls)
"""
import math
import socket
import time
import urllib.request

from .protocol import NrlsDType, encode_frame, encode_eos_frame, MAX_UDP_PAYLOAD, FRAME_HEADER_SIZE


def _sample_size(sample_shape):
    if isinstance(sample_shape, int):
        return sample_shape
    return int(math.prod(sample_shape))


class SensorStream:
    """Streams samples to a Nerlnet sensor source over TCP or UDP.

    sample_shape -- shape of ONE sample (e.g. (5,) features, (3, 64, 64) image),
                    must match the source args "shape" (its product = sample size).
    dtype        -- wire dtype of the values you send (Nerlnet converts to the
                    experiment's nerltensorType, e.g. float16, at the source).
    rate_hz      -- optional pacing of send() calls (samples per second).
    send_timeout -- TCP: seconds a send may block (None = until the source reads it).
                    connect_timeout only bounds the connection attempt.
    """

    def __init__(self, host, port, sample_shape, transport="tcp", dtype=NrlsDType.FLOAT32,
                 rate_hz=None, connect_timeout=5.0, retries=30, retry_delay=1.0, max_datagram=MAX_UDP_PAYLOAD,
                 send_timeout=None):
        self.host, self.port = host, int(port)
        self.sample_size = _sample_size(sample_shape)
        self.transport = transport.lower()
        self.dtype = NrlsDType(dtype)
        self._period = 1.0 / rate_hz if rate_hz else 0.0
        self._next_send = time.monotonic()
        self._sock = None
        self.samples_sent = 0
        self.bytes_sent = 0
        self.max_datagram = int(max_datagram)
        self.send_timeout = send_timeout
        if self.transport not in ("tcp", "udp"):
            raise ValueError("transport must be 'tcp' or 'udp' (use HttpSensorStream for http)")
        self._connect(connect_timeout, retries, retry_delay)

    # -- lifecycle -----------------------------------------------------------
    def _connect(self, timeout, retries, delay):
        if self.transport == "udp":
            self._sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
            return
        last_error = None
        for _ in range(max(1, retries)):
            try:
                self._sock = socket.create_connection((self.host, self.port), timeout=timeout)
                # create_connection leaves the connect timeout on the socket: a large frame on a
                # slow link would then time out in the middle of sendall()
                self._sock.settimeout(self.send_timeout)
                self._sock.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
                return
            except OSError as err:  # Nerlnet may not be up yet: retry
                last_error = err
                time.sleep(delay)
        raise ConnectionError(f"cannot reach Nerlnet sensor source at {self.host}:{self.port}: {last_error}")

    def close(self, end_of_stream=False):
        """Closes the stream; end_of_stream=True tells the source no more data will come."""
        if self._sock is None:
            return
        try:
            if end_of_stream:
                self._send_bytes(encode_eos_frame(self.sample_size))
        finally:
            if self._sock is not None: # a failed send already closed it
                self._sock.close()
                self._sock = None

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        self.close()

    # -- sending ---------------------------------------------------------------
    def send(self, samples):
        """Sends one sample or a batch (list of lists / numpy array of shape (N, *sample_shape))."""
        self._pace()
        frame = encode_frame(samples, self.sample_size, self.dtype)
        if self.transport == "udp" and len(frame) > self.max_datagram:
            self._send_udp_split(samples)
            return
        self._send_bytes(frame)

    def _send_udp_split(self, samples):
        """Splits a large batch into several datagrams (whole samples per datagram)."""
        elem = {NrlsDType.FLOAT32: 4, NrlsDType.FLOAT64: 8, NrlsDType.INT32: 4,
                NrlsDType.INT16: 2, NrlsDType.UINT8: 1}[self.dtype]
        per_frame = max(1, (self.max_datagram - FRAME_HEADER_SIZE) // (self.sample_size * elem))
        if self.sample_size * elem + FRAME_HEADER_SIZE > self.max_datagram:
            raise ValueError(f"a single sample ({self.sample_size * elem} bytes) does not fit in a "
                             f"{self.max_datagram}-byte UDP datagram - use transport='tcp' or 'http'")
        try:
            import numpy as np
            rows = np.asarray(samples).reshape(-1, self.sample_size)
        except ImportError:
            flat = [v for row in samples for v in (row if isinstance(row, (list, tuple)) else [row])]
            rows = [flat[i:i + self.sample_size] for i in range(0, len(flat), self.sample_size)]
        for i in range(0, len(rows), per_frame):
            self._send_bytes(encode_frame(rows[i:i + per_frame], self.sample_size, self.dtype))

    def _send_bytes(self, frame):
        if self._sock is None:
            raise ConnectionError(f"the stream to {self.host}:{self.port} is closed")
        if self.transport == "udp":
            self._sock.sendto(frame, (self.host, self.port))
        else:
            try:
                self._sock.sendall(frame)
            except OSError as err:
                # part of the frame may have been sent: the TCP stream is out of frame sync,
                # so the connection cannot be reused (a retry would send a frame mid-frame)
                self._sock.close()
                self._sock = None
                raise ConnectionError(f"sending to Nerlnet sensor source {self.host}:{self.port} failed: {err}") from err
        self.bytes_sent += len(frame)
        self.samples_sent += int.from_bytes(frame[8:12], "little")

    def _pace(self):
        if not self._period:
            return
        now = time.monotonic()
        if self._next_send > now:
            time.sleep(self._next_send - now)
        self._next_send = max(self._next_send, now) + self._period


class HttpSensorStream:
    """Pushes samples with HTTP POST to <source host>:<source port>/pushSamples.

    Use with source args "driver=push;shape=..." - no extra port is opened.
    Batching several samples per send() is recommended (HTTP overhead per call).
    """

    def __init__(self, host, source_port, sample_shape, dtype=NrlsDType.FLOAT32, timeout=10.0):
        self.url = f"http://{host}:{int(source_port)}/pushSamples"
        self.sample_size = _sample_size(sample_shape)
        self.dtype = NrlsDType(dtype)
        self.timeout = timeout
        self.samples_sent = 0

    def send(self, samples):
        frame = encode_frame(samples, self.sample_size, self.dtype)
        self._post(frame)
        self.samples_sent += int.from_bytes(frame[8:12], "little")

    def close(self, end_of_stream=False):
        if end_of_stream:
            self._post(encode_eos_frame(self.sample_size))

    def _post(self, payload):
        req = urllib.request.Request(self.url, data=payload, method="POST",
                                     headers={"Content-Type": "application/octet-stream"})
        with urllib.request.urlopen(req, timeout=self.timeout) as resp:
            if resp.status != 200:
                raise RuntimeError(f"Nerlnet rejected samples ({resp.status}): {resp.read().decode()}")

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        self.close()


def open_stream(url, sample_shape, **kwargs):
    """Opens a stream from a URL: tcp://host:port, udp://host:port or http://host:sourcePort."""
    scheme, rest = url.split("://", 1)
    host, port = rest.rsplit(":", 1)
    if scheme == "http":
        return HttpSensorStream(host, int(port), sample_shape, **kwargs)
    return SensorStream(host, int(port), sample_shape, transport=scheme, **kwargs)
