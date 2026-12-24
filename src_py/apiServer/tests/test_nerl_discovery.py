################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
nerl_discovery.py (docs/Discovery.md) against local fakes: a UDP responder and an
HTTP initiator (/status, /session/end) on 127.0.0.1 - no Nerlnet node, no LAN traffic
(broadcast=False, interfaces=[]).
"""

import json
import socket
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlparse, parse_qs

import pytest

import nerl_discovery as nd

STATUS = {"state": "running", "version": "1.7.2", "release": "Serotonin", "hostname": "node-a",
          "ips": ["192.168.7.20"], "device_ip": "127.0.0.1", "http_port": 8484,
          "session": {"id": "s-1", "state": "deployed", "name": "exp"}, "device": "d1",
          "entities": ["c1", "r1"], "backends": ["torch"], "os": "linux", "arch": "x86_64",
          "otp": "28", "uptime_s": 5}


# ---------------------------------------------------------------------------
# Fakes
# ---------------------------------------------------------------------------
class UdpResponder():
    """Answers NERLNET-DISCOVER requests like nerlDiscovery.erl (or stays silent / answers garbage)."""

    def __init__(self, port=0, mode="ok", extra=None):
        self.sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        self.sock.bind(("127.0.0.1", port))
        self.port = self.sock.getsockname()[1]
        self.mode = mode
        self.extra = extra or {}
        self.requests = []
        self.sock.settimeout(0.1)
        self.running = True
        self.thread = threading.Thread(target=self._loop, daemon=True)
        self.thread.start()

    def _loop(self):
        while self.running:
            try:
                data, addr = self.sock.recvfrom(2048)
            except socket.timeout:
                continue
            except OSError:
                return
            self.requests.append(data)
            text = data.decode("ascii", "replace")
            if not text.startswith(nd.REQUEST_PREFIX) or self.mode == "silent":
                continue
            nonce = text[len(nd.REQUEST_PREFIX):]
            if self.mode == "wrong_nonce":
                nonce = "dead"
            reply = dict(STATUS, nerlnet=1, nonce=nonce, **self.extra)
            payload = b"not json" if self.mode == "garbage" else json.dumps(reply).encode()
            self.sock.sendto(payload, addr)

    def close(self):
        self.running = False
        self.thread.join(1)
        self.sock.close()


class FakeInitiator(BaseHTTPRequestHandler):
    status_body = STATUS
    current_session = "s-1"
    session_end_calls = []

    def log_message(self, *args):
        pass

    def _reply(self, code, body):
        data = json.dumps(body).encode() if not isinstance(body, bytes) else body
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        if self.path == "/status":
            self._reply(200, self.status_body)
        else:
            self._reply(404, {"error": "no_route"})

    def do_POST(self):
        url = urlparse(self.path)
        length = int(self.headers.get("Content-Length") or 0)
        self.rfile.read(length)
        if url.path != "/session/end":
            self._reply(404, {"error": "no_route"})
            return
        requested = parse_qs(url.query).get("id", [None])[0]
        type(self).session_end_calls.append(requested)
        current = type(self).current_session
        if current is None:
            self._reply(200, {"result": "no_session", "session": {"state": "no_session"}})
        elif requested not in (None, current):
            self._reply(409, {"error": "session_mismatch", "current_id": current, "requested_id": requested})
        else:
            type(self).current_session = None
            self._reply(200, {"result": "ended", "session": {"state": "no_session", "last": {"id": current}}})


@pytest.fixture
def initiator():
    FakeInitiator.status_body = STATUS
    FakeInitiator.current_session = "s-1"
    FakeInitiator.session_end_calls = []
    server = ThreadingHTTPServer(("127.0.0.1", 0), FakeInitiator)
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    yield server
    server.shutdown()
    server.server_close()


def free_port():
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def local_discover(port, **kwargs):
    kwargs.setdefault("broadcast", False)
    kwargs.setdefault("interfaces", [])
    kwargs.setdefault("timeout", 0.6)
    return nd.discover(port=port, **kwargs)


# ---------------------------------------------------------------------------
# Protocol and parsing
# ---------------------------------------------------------------------------
def test_request_and_response_parsing():
    request, nonce = nd.make_request()
    assert request == f"NERLNET-DISCOVER 1 {nonce}".encode()
    assert len(nonce) == 16 and len(request) <= 128
    assert nd.make_request("ABCdef01")[0] == b"NERLNET-DISCOVER 1 ABCdef01"
    with pytest.raises(ValueError):
        nd.make_request("not-hex")
    with pytest.raises(ValueError):
        nd.make_request("a" * 33)
    good = json.dumps({"nerlnet": 1, "nonce": "ab"}).encode()
    assert nd.parse_response(good, "AB") == {"nerlnet": 1, "nonce": "ab"}
    assert nd.parse_response(good, "cd") is None
    assert nd.parse_response(json.dumps({"nerlnet": 2, "nonce": "ab"}).encode(), "ab") is None
    assert nd.parse_response(b"[1,2]", "ab") is None
    assert nd.parse_response(b"\xff\xfe", "ab") is None


def test_parse_ip_addr_linux():
    text = ("1: lo    inet 127.0.0.1/8 scope host lo\\       valid_lft forever\n"
            "2: eth0    inet 192.168.1.5/24 brd 192.168.1.255 scope global dynamic eth0\\ ...\n"
            "3: wg0    inet 10.8.0.2/32 scope global wg0\n")
    interfaces = nd.parse_ip_addr(text)
    assert [(i["name"], i["ip"], i["prefix"], i["broadcast"], i["loopback"]) for i in interfaces] == [
        ("lo", "127.0.0.1", 8, "127.255.255.255", True),
        ("eth0", "192.168.1.5", 24, "192.168.1.255", False),
        ("wg0", "10.8.0.2", 32, None, False)]
    assert nd.broadcast_targets(interfaces) == ["255.255.255.255", "192.168.1.255"]
    assert nd.auto_sweep_cidrs(interfaces) == ["192.168.1.0/24", "10.8.0.2/32"]


def test_parse_ifconfig_macos_and_net_tools():
    macos = ("lo0: flags=8049<UP,LOOPBACK,RUNNING,MULTICAST> mtu 16384\n\tinet 127.0.0.1 netmask 0xff000000\n"
             "en0: flags=8863<UP,BROADCAST> mtu 1500\n\tinet6 fe80::1%en0 prefixlen 64\n"
             "\tinet 192.168.1.105 netmask 0xfffffe00 broadcast 192.168.1.255\n")
    interfaces = nd.parse_ifconfig(macos)
    assert [(i["name"], i["ip"], i["prefix"], i["broadcast"]) for i in interfaces] == [
        ("lo0", "127.0.0.1", 8, "127.255.255.255"), ("en0", "192.168.1.105", 23, "192.168.1.255")]
    assert nd.auto_sweep_cidrs(interfaces) == ["192.168.1.0/24"]  # a /23 is swept as the /24 around the address
    new_tools = "eth0: flags=4163<UP,BROADCAST>  mtu 1500\n        inet 10.0.0.7  netmask 255.255.0.0  broadcast 10.0.255.255\n"
    old_tools = "eth1      Link encap:Ethernet  HWaddr 00:11\n          inet addr:172.16.4.2  Bcast:172.16.4.255  Mask:255.255.255.0\n"
    assert [(i["ip"], i["prefix"], i["broadcast"]) for i in nd.parse_ifconfig(new_tools + old_tools)] == [
        ("10.0.0.7", 16, "10.0.255.255"), ("172.16.4.2", 24, "172.16.4.255")]


def test_sweep_hosts():
    assert nd.sweep_hosts("127.0.0.1/32") == ["127.0.0.1"]
    assert nd.sweep_hosts(["10.0.0.0/30", "10.0.0.1/32"]) == ["10.0.0.1", "10.0.0.2"]
    assert len(nd.sweep_hosts("192.168.3.0/24")) == 254
    assert nd.sweep_hosts("10.0.0.4/31,10.0.0.9/32") == ["10.0.0.4", "10.0.0.5", "10.0.0.9"]
    with pytest.raises(ValueError):
        nd.sweep_hosts("10.0.0.0/16", max_hosts=1024)
    with pytest.raises(ValueError):
        nd.sweep_hosts(["10.0.0.0/24", "10.0.1.0/24"], max_hosts=300)
    with pytest.raises(ValueError):
        nd.sweep_hosts("fd00::/120")


# ---------------------------------------------------------------------------
# UDP discovery, HTTP sweep, merge
# ---------------------------------------------------------------------------
def test_udp_discovery_of_a_local_responder():
    responder = UdpResponder()
    try:
        hosts = local_discover(responder.port, targets=["127.0.0.1"], sweep=False)
    finally:
        responder.close()
    assert len(hosts) == 1
    host = hosts[0]
    assert host["hostname"] == "node-a" and host["ip"] == "127.0.0.1" and host["sources"] == ["udp"]
    assert host["version"] == "1.7.2" and host["release"] == "Serotonin" and host["device"] == "d1"
    assert host["session"]["id"] == "s-1" and host["backends"] == ["torch"] and not host["legacy"]
    assert responder.requests and all(r.startswith(b"NERLNET-DISCOVER 1 ") for r in responder.requests)


@pytest.mark.parametrize("mode", ["silent", "wrong_nonce", "garbage"])
def test_no_valid_reply_returns_nothing_within_the_timeout(mode):
    responder = UdpResponder(mode=mode)
    try:
        started = time.monotonic()
        hosts = local_discover(responder.port, targets=["127.0.0.1"], sweep=False, timeout=0.5)
        elapsed = time.monotonic() - started
    finally:
        responder.close()
    assert hosts == []
    assert 0.45 <= elapsed < 2.0


def test_http_sweep_of_an_explicit_cidr(initiator):
    port = initiator.server_address[1]
    hosts = local_discover(port, sweep="127.0.0.1/32")
    assert len(hosts) == 1
    assert hosts[0]["sources"] == ["http"] and hosts[0]["hostname"] == "node-a" and hosts[0]["state"] == "running"


def test_udp_and_http_results_are_merged(initiator):
    port = initiator.server_address[1]
    try:
        responder = UdpResponder(port=port)  # same number, UDP
    except OSError:
        pytest.skip("UDP port of the fake initiator is taken")
    try:
        hosts = local_discover(port, targets=["127.0.0.1"], sweep="127.0.0.1/32")
    finally:
        responder.close()
    assert len(hosts) == 1
    assert sorted(hosts[0]["sources"]) == ["http", "udp"]


def test_sweep_fallback_only_when_udp_found_nothing(initiator, monkeypatch):
    port = initiator.server_address[1]
    interfaces = [{"name": "lo", "ip": "127.0.0.1", "prefix": 8, "broadcast": None, "loopback": True}]
    monkeypatch.setattr(nd, "auto_sweep_cidrs", lambda _ifaces: ["127.0.0.1/32"])
    monkeypatch.setattr(nd, "udp_discover", lambda targets, port, timeout: [])
    hosts = nd.discover(port=port, timeout=0.5, interfaces=interfaces)  # broadcast on, sweep=None
    assert [h["sources"] for h in hosts] == [["http"]]
    assert nd.discover(port=port, timeout=0.5, interfaces=interfaces, sweep=False) == []


def test_legacy_status_is_kept_and_folded_into_a_full_record(initiator):
    FakeInitiator.status_body = {"state": "waiting_init", "version": "1.7.1"}
    port = initiator.server_address[1]
    hosts = local_discover(port, sweep="127.0.0.1/32")
    assert len(hosts) == 1 and hosts[0]["legacy"] and hosts[0]["hostname"] is None and hosts[0]["version"] == "1.7.1"
    full = nd.normalize(dict(STATUS, device_ip=None), "10.0.0.5", "udp")
    legacy = nd.normalize({"state": "running", "version": "1.7.2"}, "10.0.0.5", "http")
    other = nd.normalize({"state": "running", "version": "1.7.2"}, "10.0.0.9", "http")
    merged = nd.merge_hosts([legacy, full, other])
    assert [(h["ip"], h["legacy"]) for h in merged] == [("10.0.0.5", False), ("10.0.0.9", True)]


def test_duplicates_are_merged_by_hostname_and_addresses():
    a = nd.normalize(STATUS, "127.0.0.1", "udp")
    b = nd.normalize(dict(STATUS, device=None), "127.0.0.1", "udp")
    c = nd.normalize(dict(STATUS, hostname="node-b", device_ip="10.0.0.2", ips=["10.0.0.2"]), "10.0.0.2", "udp")
    merged = nd.merge_hosts([a, b, c])
    assert [(h["hostname"], h["ip"]) for h in merged] == [("node-b", "10.0.0.2"), ("node-a", "127.0.0.1")]
    assert merged[1]["device"] == "d1"
    # one machine answering on loopback and on its LAN address (broadcast) is one host, shown by its LAN address
    lan = nd.normalize(STATUS, "192.168.7.20", "udp")
    http = nd.normalize(STATUS, "192.168.7.20", "http")
    merged = nd.merge_hosts([a, lan, http])
    assert len(merged) == 1
    assert merged[0]["ip"] == "192.168.7.20" and merged[0]["addrs"] == ["127.0.0.1", "192.168.7.20"]
    assert merged[0]["sources"] == ["udp", "http"]
    # same hostname, other machine (other addresses): two hosts
    twin = nd.normalize(dict(STATUS, ips=["192.168.7.21"]), "192.168.7.21", "udp")
    assert len(nd.merge_hosts([lan, twin])) == 2
    # the configured device address wins when it is not loopback and the device answered there
    assert nd.choose_ip(["127.0.0.1", "10.0.0.3", "10.0.0.4"], "10.0.0.4") == "10.0.0.4"
    assert nd.choose_ip(["127.0.0.1", "10.0.0.3"], "127.0.0.1") == "10.0.0.3"
    assert nd.choose_ip(["127.0.0.1"], None) == "127.0.0.1"


def test_cli_json_and_table(capsys, monkeypatch):
    responder = UdpResponder()
    try:
        assert nd.main(["--no-broadcast", "--host", "127.0.0.1", "--port", str(responder.port),
                        "--timeout", "0.5", "--no-sweep", "--json"]) == 0
        hosts = json.loads(capsys.readouterr().out)
        assert hosts[0]["hostname"] == "node-a"
        assert nd.main(["--no-broadcast", "--host", "127.0.0.1", "--port", str(responder.port),
                        "--timeout", "0.5", "--no-sweep"]) == 0
        table = capsys.readouterr().out.splitlines()
        assert table[0].split()[:5] == ["HOST", "IP", "VERSION", "RELEASE", "STATE"]
        assert "node-a" in table[1] and "s-1 (exp) deployed" in table[1] and "torch" in table[1]
    finally:
        responder.close()
    assert nd.main(["--sweep", "10.0.0.0/16", "--no-broadcast"]) == 2  # more than --max-hosts


# ---------------------------------------------------------------------------
# Sessions
# ---------------------------------------------------------------------------
def test_end_session_results(initiator):
    port = initiator.server_address[1]
    mismatch = nd.end_session("127.0.0.1", port, session_id="s-0")
    assert mismatch["result"] == nd.SESSION_MISMATCH and mismatch["current_id"] == "s-1" and mismatch["http_status"] == 409
    ended = nd.end_session("127.0.0.1", port, session_id="s-1")
    assert ended["result"] == nd.SESSION_ENDED and ended["session"]["last"]["id"] == "s-1"
    assert nd.end_session("127.0.0.1", port)["result"] == nd.SESSION_NONE
    assert FakeInitiator.session_end_calls == ["s-0", "s-1", None]
    assert nd.end_session("127.0.0.1", free_port(), timeout=2)["result"] == nd.SESSION_UNREACHABLE


def test_end_session_on_a_device_without_sessions():
    class Old(FakeInitiator):
        def do_POST(self):
            self._reply(404, {"error": "no_route"})
    server = ThreadingHTTPServer(("127.0.0.1", 0), Old)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    try:
        assert nd.end_session("127.0.0.1", server.server_address[1])["result"] == nd.SESSION_UNSUPPORTED
    finally:
        server.shutdown()
        server.server_close()


def test_device_status(initiator):
    port = initiator.server_address[1]
    status = nd.device_status("127.0.0.1", port)
    assert status["reachable"] and status["state"] == "running" and status["session"]["id"] == "s-1"
    assert nd.device_status("127.0.0.1", free_port(), timeout=1)["reachable"] is False
