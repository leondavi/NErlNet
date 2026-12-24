#!/usr/bin/env python3
################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Find the Nerlnet devices of the LAN and manage their sessions (docs/Discovery.md).

Standard library only: runs with the system python3, without the Nerlnet venv.

Discovery protocol v1: a UDP datagram ``NERLNET-DISCOVER 1 <nonce>`` (nonce: 1..32
hex characters) sent to UDP port 8484 - the limited broadcast 255.255.255.255,
the directed broadcast of every IPv4 interface and 127.0.0.1 - is answered by
every running Nerlnet VM (nerlDiscovery.erl) with one JSON object that echoes
the nonce. Where broadcasts are filtered, a TCP sweep of ``GET /status`` on port
8484 finds the same fields (the initiator serves them in /status too).

    discover(timeout=1.5, port=8484, broadcast=True, sweep=None, ...)  -> [host, ...]
    device_status(ip)                                                  -> /status of one device
    end_session(ip, session_id=None)                                   -> POST /session/end

Command line (``nerlnet discover`` runs this file):

    python3 nerl_discovery.py [--timeout S] [--sweep [CIDR ...]] [--host IP ...] [--json]
"""

import argparse
import http.client
import ipaddress
import json
import os
import re
import secrets
import select
import shutil
import socket
import subprocess
import sys
import time
import urllib.parse
from concurrent.futures import ThreadPoolExecutor

PROTOCOL_VERSION = 1
DEFAULT_PORT = 8484
DEFAULT_TIMEOUT_S = 1.5
REQUEST_PREFIX = "NERLNET-DISCOVER 1 "
MAX_NONCE_CHARS = 32
MAX_RESPONSE_BYTES = 1200
RECV_BUFFER_BYTES = 4096
MAX_STATUS_BYTES = 256 * 1024
LIMITED_BROADCAST = "255.255.255.255"
LOOPBACK = "127.0.0.1"
AUTO_SWEEP_PREFIX = 24  # the automatic sweep covers the /24 around each interface address

# session results of end_session()
SESSION_ENDED = "ended"
SESSION_NONE = "no_session"
SESSION_MISMATCH = "mismatch"
SESSION_UNSUPPORTED = "unsupported"   # a device before 1.7.2 (no /session/end)
SESSION_UNREACHABLE = "unreachable"
SESSION_ERROR = "error"

_IPV4 = r"(\d{1,3}(?:\.\d{1,3}){3})"
_NONCE_RE = re.compile(r"^[0-9a-fA-F]{1,32}$")


# ---------------------------------------------------------------------------
# Protocol
# ---------------------------------------------------------------------------
def make_request(nonce: str = None):
    """(datagram bytes, nonce); a random 16 hex characters nonce by default."""
    nonce = nonce or secrets.token_hex(8)
    if not _NONCE_RE.match(nonce):
        raise ValueError(f"nonce must be 1..{MAX_NONCE_CHARS} hex characters, got {nonce!r}")
    return (REQUEST_PREFIX + nonce).encode("ascii"), nonce


def parse_response(data: bytes, nonce: str):
    """The reply dict when data is a v1 reply to nonce, else None."""
    if not data or len(data) > RECV_BUFFER_BYTES:
        return None
    try:
        reply = json.loads(data.decode("utf-8"))
    except (UnicodeDecodeError, ValueError):
        return None
    if not isinstance(reply, dict) or reply.get("nerlnet") != PROTOCOL_VERSION:
        return None
    if str(reply.get("nonce", "")).lower() != nonce.lower():
        return None
    return reply


# ---------------------------------------------------------------------------
# Interfaces (no third-party package: `ip` on Linux, `ifconfig` on macOS/BSD)
# ---------------------------------------------------------------------------
def _run(cmd: list) -> str:
    exe = shutil.which(cmd[0]) or next((p for p in (f"/sbin/{cmd[0]}", f"/usr/sbin/{cmd[0]}", f"/bin/{cmd[0]}")
                                        if os.path.exists(p)), None)
    if not exe:
        return ""
    try:
        return subprocess.run([exe] + cmd[1:], capture_output=True, text=True, timeout=3,
                              env=dict(os.environ, LC_ALL="C")).stdout
    except (OSError, subprocess.SubprocessError):
        return ""


def _interface(name: str, ip: str, prefix: int, broadcast: str = None):
    try:
        network = ipaddress.ip_network(f"{ip}/{prefix}", strict=False)
    except ValueError:
        return None
    if not broadcast and prefix < 31:
        broadcast = str(network.broadcast_address)
    return {"name": name, "ip": ip, "prefix": prefix, "broadcast": broadcast,
            "loopback": ipaddress.ip_address(ip).is_loopback}


def parse_ip_addr(text: str) -> list:
    """Interfaces of `ip -o -4 addr show` output."""
    found = []
    for line in text.splitlines():
        match = re.match(r"^\d+:\s+(\S+)\s+inet\s+" + _IPV4 + r"/(\d+)(?:\s+brd\s+" + _IPV4 + ")?", line)
        if match:
            iface = _interface(match.group(1), match.group(2), int(match.group(3)), match.group(4))
            if iface:
                found.append(iface)
    return found


def _mask_to_prefix(mask: str):
    try:
        value = int(mask, 16) if mask.lower().startswith("0x") else int(ipaddress.IPv4Address(mask))
    except ValueError:
        return None
    return bin(value).count("1")


def parse_ifconfig(text: str) -> list:
    """Interfaces of `ifconfig` output (macOS/BSD, Linux net-tools new and old formats)."""
    found = []
    name = None
    for line in text.splitlines():
        header = re.match(r"^([^\s:]+):?\s+(?:flags=|Link\s)", line)
        if header:
            name = header.group(1)
            continue
        inet = re.search(r"\binet\s+(?:addr:)?" + _IPV4, line)
        if not inet or name is None:
            continue
        mask = re.search(r"(?:netmask\s+|Mask:)(0x[0-9a-fA-F]+|" + _IPV4 + ")", line)
        brd = re.search(r"(?:broadcast\s+|Bcast:)" + _IPV4, line)
        prefix = _mask_to_prefix(mask.group(1)) if mask else None
        iface = _interface(name, inet.group(1), prefix if prefix is not None else 24, brd.group(1) if brd else None)
        if iface:
            found.append(iface)
    return found


def primary_ip():
    """The address of the default route (no packet is sent), None without a route."""
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    try:
        sock.connect(("192.0.2.1", 9))  # TEST-NET-1: only selects the route
        return sock.getsockname()[0]
    except OSError:
        return None
    finally:
        sock.close()


def local_interfaces() -> list:
    """IPv4 interfaces: [{name, ip, prefix, broadcast, loopback}]."""
    interfaces = parse_ip_addr(_run(["ip", "-o", "-4", "addr", "show"]))
    if not interfaces:
        interfaces = parse_ifconfig(_run(["ifconfig"]))
    if not interfaces:
        ip = primary_ip()
        if ip:
            interfaces = [_interface("default", ip, 24)]
    unique = {}
    for iface in interfaces:
        unique.setdefault(iface["ip"], iface)
    return list(unique.values())


def broadcast_targets(interfaces: list) -> list:
    """255.255.255.255 and the directed broadcast of every non-loopback interface."""
    targets = [LIMITED_BROADCAST]
    for iface in interfaces:
        if not iface["loopback"] and iface.get("broadcast") and iface["broadcast"] not in targets:
            targets.append(iface["broadcast"])
    return targets


def auto_sweep_cidrs(interfaces: list) -> list:
    """The /24 (or the smaller network) around every private non-loopback address."""
    cidrs = []
    for iface in interfaces:
        address = ipaddress.ip_address(iface["ip"])
        if iface["loopback"] or not address.is_private or address.is_link_local:
            continue
        prefix = max(iface["prefix"], AUTO_SWEEP_PREFIX)
        cidr = str(ipaddress.ip_network(f"{iface['ip']}/{prefix}", strict=False))
        if cidr not in cidrs:
            cidrs.append(cidr)
    return cidrs


def sweep_hosts(cidrs, max_hosts: int = 1024) -> list:
    """Host addresses of the CIDRs (a /31 or /32 counts all its addresses); ValueError past max_hosts."""
    if isinstance(cidrs, str):
        cidrs = [c for c in re.split(r"[,\s]+", cidrs) if c]
    hosts = []
    for cidr in cidrs:
        network = ipaddress.ip_network(cidr.strip(), strict=False)
        if network.version != 4:
            raise ValueError(f"only IPv4 ranges can be swept: {cidr}")
        addresses = list(network) if network.num_addresses <= 2 else None
        if addresses is None and network.num_addresses - 2 > max_hosts:
            raise ValueError(f"{cidr} has {network.num_addresses - 2} hosts, more than max_hosts={max_hosts}")
        for address in addresses if addresses is not None else network.hosts():
            text = str(address)
            if text not in hosts:
                hosts.append(text)
            if len(hosts) > max_hosts:
                raise ValueError(f"the sweep covers more than max_hosts={max_hosts} hosts")
    return hosts


# ---------------------------------------------------------------------------
# UDP discovery and HTTP sweep
# ---------------------------------------------------------------------------
def udp_discover(targets: list, port: int = DEFAULT_PORT, timeout: float = DEFAULT_TIMEOUT_S) -> list:
    """[(source address, reply)] of the replies received within timeout (the request is sent twice)."""
    request, nonce = make_request()
    replies = []
    sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    try:
        sock.setsockopt(socket.SOL_SOCKET, socket.SO_BROADCAST, 1)
        sock.bind(("", 0))
        sock.setblocking(False)
        deadline = time.monotonic() + timeout
        resend_at = time.monotonic() + timeout / 3.0
        _send_all(sock, request, targets, port)
        while True:
            now = time.monotonic()
            if now >= deadline:
                break
            if resend_at is not None and now >= resend_at:
                _send_all(sock, request, targets, port)  # one retry: UDP may lose the first one
                resend_at = None
            wait = min(deadline, resend_at or deadline) - now
            readable, _, _ = select.select([sock], [], [], max(wait, 0.0))
            if not readable:
                continue
            try:
                data, (address, _port) = sock.recvfrom(RECV_BUFFER_BYTES)
            except (BlockingIOError, InterruptedError):
                continue
            except OSError:  # e.g. ICMP port unreachable reported on the socket
                continue
            reply = parse_response(data, nonce)
            if reply is not None:
                replies.append((address, reply))
    finally:
        sock.close()
    return replies


def _send_all(sock, request: bytes, targets: list, port: int):
    for target in targets:
        try:
            sock.sendto(request, (target, port))
        except OSError:
            pass  # no route for this broadcast address, interface down ...


def _http(method: str, ip: str, port: int, path: str, timeout: float):
    """(status, parsed JSON or text or None); raises OSError / http.client errors."""
    conn = http.client.HTTPConnection(ip, port, timeout=timeout)
    try:
        headers = {"Content-Type": "text/plain"} if method == "POST" else {}
        token = os.environ.get("NERLNET_TOKEN", "").strip()
        if token and method == "POST":
            headers["x-nerl-token"] = token # control requests (POST /session/end)
        conn.request(method, path, body=b"" if method == "POST" else None, headers=headers)
        response = conn.getresponse()
        body = response.read(MAX_STATUS_BYTES)
        try:
            return response.status, json.loads(body.decode("utf-8"))
        except (UnicodeDecodeError, ValueError):
            return response.status, body.decode("utf-8", "replace")
    finally:
        conn.close()


def fetch_status(ip: str, port: int = DEFAULT_PORT, timeout: float = DEFAULT_TIMEOUT_S):
    """GET /status of a Nerlnet device: the dict, or None when ip is not a Nerlnet device."""
    try:
        status, body = _http("GET", ip, port, "/status", timeout)
    except (OSError, http.client.HTTPException, ValueError):
        return None
    if status == 200 and isinstance(body, dict) and "state" in body and "version" in body:
        return body
    return None


def http_sweep(hosts: list, port: int = DEFAULT_PORT, timeout: float = DEFAULT_TIMEOUT_S, concurrency: int = 64) -> list:
    """[(ip, /status dict)] of the hosts that answer like a Nerlnet initiator."""
    if not hosts:
        return []
    with ThreadPoolExecutor(max_workers=max(1, min(concurrency, len(hosts)))) as pool:
        results = list(pool.map(lambda ip: (ip, fetch_status(ip, port, timeout)), hosts))
    return [(ip, status) for ip, status in results if status is not None]


# ---------------------------------------------------------------------------
# Host records
# ---------------------------------------------------------------------------
HOST_FIELDS = ("hostname", "ip", "addrs", "ips", "device_ip", "http_port", "version", "release", "state",
               "session", "device", "entities", "backends", "os", "arch", "otp", "uptime_s", "sources", "legacy")


def normalize(raw: dict, addr: str, source: str, port: int = DEFAULT_PORT) -> dict:
    """One host record from a UDP reply or a /status body received from addr."""
    device_ip = raw.get("device_ip") or None
    return {
        "hostname": raw.get("hostname"),
        "ip": choose_ip([addr], device_ip),
        "addrs": [addr],
        "ips": list(raw.get("ips") or []),
        "device_ip": device_ip,
        "http_port": raw.get("http_port", port),
        "version": raw.get("version"),
        "release": raw.get("release"),
        "state": raw.get("state"),
        "session": raw.get("session") if isinstance(raw.get("session"), dict) else None,
        "device": raw.get("device"),
        "entities": list(raw.get("entities") or []),
        "backends": list(raw.get("backends") or []),
        "os": raw.get("os"),
        "arch": raw.get("arch"),
        "otp": raw.get("otp"),
        "uptime_s": raw.get("uptime_s"),
        "sources": [source],
        "legacy": "hostname" not in raw,  # a device before 1.7.2: /status has state and version only
    }


def choose_ip(addrs: list, device_ip=None) -> str:
    """
    The address to show / use for a host: its configured device_ip when it answered there and it is
    not loopback, else the first non-loopback address that answered, else the (loopback) address.
    """
    def loopback(ip):
        return ipaddress.ip_address(ip).is_loopback
    if device_ip and device_ip in addrs and not loopback(device_ip):
        return device_ip
    return next((a for a in addrs if not loopback(a)), addrs[0])


def _host_key(record: dict):
    # one machine answers from several addresses (loopback, every interface): its hostname and its
    # list of interface addresses identify it; a device before 1.7.2 is identified by its address
    if record.get("hostname") and record.get("ips"):
        return (record["hostname"], tuple(sorted(record["ips"])))
    return (record.get("hostname"), record["addrs"][0])


def merge_hosts(records: list) -> list:
    """Records of one host merged (sources and answering addresses joined); sorted by ip."""
    merged = {}
    for record in records:
        key = _host_key(record)
        if key not in merged:
            merged[key] = dict(record, addrs=list(record["addrs"]), sources=list(record["sources"]))
            continue
        target = merged[key]
        for field in HOST_FIELDS:
            if field in ("addrs", "sources"):
                target[field] += [v for v in record[field] if v not in target[field]]
            elif field != "ip" and target.get(field) in (None, [], "") and record.get(field) not in (None, [], ""):
                target[field] = record[field]
        target["legacy"] = target["legacy"] and record["legacy"]
    for record in merged.values():
        record["ip"] = choose_ip(record["addrs"], record.get("device_ip"))
    # a legacy record (no hostname) of an address that a full record covers is the same device
    full_addrs = {a for r in merged.values() if not r["legacy"] for a in r["addrs"] + r["ips"]}
    hosts = [r for r in merged.values() if not (r["legacy"] and r["ip"] in full_addrs)]
    return sorted(hosts, key=lambda r: (ipaddress.ip_address(r["ip"]), r.get("hostname") or ""))


def discover(timeout: float = DEFAULT_TIMEOUT_S, port: int = DEFAULT_PORT, broadcast: bool = True, sweep=None,
             max_hosts: int = 1024, concurrency: int = 64, targets=None, interfaces=None) -> list:
    """
    The Nerlnet devices of the LAN, one dict per host (HOST_FIELDS).

    broadcast  - send the UDP request to 255.255.255.255, every interface broadcast and 127.0.0.1
    targets    - more addresses to ask by unicast UDP (e.g. hosts behind a router)
    sweep      - TCP sweep of GET /status: None = the local /24(s) only when UDP found nothing,
                 "auto"/True = always the local /24(s), a CIDR string or list = those ranges, False = never
    max_hosts  - upper bound of swept addresses (ValueError beyond)
    """
    interfaces = local_interfaces() if interfaces is None else interfaces
    udp_targets = []
    if broadcast:
        udp_targets += broadcast_targets(interfaces) + [LOOPBACK]
    udp_targets += [t for t in (targets or []) if t not in udp_targets]
    records = []
    if udp_targets:
        records += [normalize(reply, addr, "udp", port) for addr, reply in udp_discover(udp_targets, port, timeout)]

    if sweep is None:
        cidrs = auto_sweep_cidrs(interfaces) if broadcast and not records else []
    elif sweep is False:
        cidrs = []
    elif sweep is True or sweep == "auto":
        cidrs = auto_sweep_cidrs(interfaces)
    else:
        cidrs = sweep
    hosts = sweep_hosts(cidrs, max_hosts) if cidrs else []
    records += [normalize(status, ip, "http", port) for ip, status in http_sweep(hosts, port, timeout, concurrency)]
    return merge_hosts(records)


# ---------------------------------------------------------------------------
# Sessions (POST /session/end, GET /status of the initiator)
# ---------------------------------------------------------------------------
def device_status(ip: str, port: int = DEFAULT_PORT, timeout: float = 5.0) -> dict:
    """{"ip", "reachable", "state", "session", "status"} of one device (session None before 1.7.2)."""
    status = fetch_status(ip, port, timeout)
    if status is None:
        return {"ip": ip, "reachable": False, "state": None, "session": None, "status": None}
    return {"ip": ip, "reachable": True, "state": status.get("state"), "session": status.get("session"),
            "status": status}


def end_session(ip: str, port: int = DEFAULT_PORT, session_id: str = None, timeout: float = 130.0) -> dict:
    """
    POST /session/end to one device; session_id ends only that session (409 -> "mismatch").
    Returns {"ip", "result": ended | no_session | mismatch | unsupported | unreachable | error,
             "http_status", "session", "current_id", "error"}.
    """
    path = "/session/end"
    if session_id:
        path += "?" + urllib.parse.urlencode({"id": session_id})
    outcome = {"ip": ip, "result": SESSION_ERROR, "http_status": None, "session": None, "current_id": None, "error": None}
    try:
        status, body = _http("POST", ip, port, path, timeout)
    except (OSError, http.client.HTTPException) as error:
        outcome.update(result=SESSION_UNREACHABLE, error=str(error) or type(error).__name__)
        return outcome
    outcome["http_status"] = status
    body = body if isinstance(body, dict) else {"text": body}
    if status == 200 and body.get("result") in (SESSION_ENDED, SESSION_NONE):
        outcome.update(result=body["result"], session=body.get("session"))
    elif status == 409:
        outcome.update(result=SESSION_MISMATCH, current_id=body.get("current_id"),
                       error=f"the device runs session {body.get('current_id')}, not {session_id}")
    elif status in (404, 405):
        outcome.update(result=SESSION_UNSUPPORTED, error="the device does not support sessions (Nerlnet before 1.7.2)")
    else:
        outcome.update(error=str(body.get("reason") or body.get("error") or body.get("text") or f"HTTP {status}"))
    return outcome


# ---------------------------------------------------------------------------
# Command line
# ---------------------------------------------------------------------------
def _session_text(session) -> str:
    if not isinstance(session, dict) or session.get("state") in (None, "no_session"):
        return "-"
    name = session.get("name")
    return f"{session.get('id')}{' (' + name + ')' if name else ''} {session.get('state')}"


def format_table(hosts: list) -> str:
    columns = ("HOST", "IP", "VERSION", "RELEASE", "STATE", "SESSION", "DEVICE", "BACKENDS")
    rows = [(h.get("hostname") or "?", h["ip"], h.get("version") or "?", h.get("release") or "-",
             h.get("state") or "?", _session_text(h.get("session")), h.get("device") or "-",
             ",".join(h.get("backends") or []) or "-") for h in hosts]
    widths = [max(len(str(c)) for c in col) for col in zip(columns, *rows)]
    lines = ["  ".join(str(v).ljust(w) for v, w in zip(row, widths)).rstrip() for row in [columns] + rows]
    return "\n".join(lines)


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(prog="nerlnet discover",
                                     description="Find the Nerlnet devices (NerlnetRun.sh running) of the LAN.")
    parser.add_argument("--timeout", type=float, default=DEFAULT_TIMEOUT_S, help="seconds to wait for replies (default 1.5)")
    parser.add_argument("--port", type=int, default=DEFAULT_PORT, help="discovery / initiator port (default 8484)")
    parser.add_argument("--sweep", nargs="*", metavar="CIDR",
                        help="also probe GET /status on every address of the CIDRs (no CIDR: the local /24s)")
    parser.add_argument("--no-sweep", action="store_true", help="never fall back to the TCP sweep")
    parser.add_argument("--no-broadcast", action="store_true", help="do not broadcast (use --host / --sweep)")
    parser.add_argument("--host", action="append", default=[], metavar="IP", help="also ask this address (unicast)")
    parser.add_argument("--max-hosts", type=int, default=1024, help="upper bound of swept addresses (default 1024)")
    parser.add_argument("--json", action="store_true", help="print the hosts as JSON")
    args = parser.parse_args(argv)

    if args.no_sweep:
        sweep = False
    elif args.sweep is None:
        sweep = None
    else:
        sweep = args.sweep or "auto"
    try:
        hosts = discover(timeout=args.timeout, port=args.port, broadcast=not args.no_broadcast, sweep=sweep,
                         max_hosts=args.max_hosts, targets=args.host)
    except ValueError as error:
        print(f"nerlnet discover: {error}", file=sys.stderr)
        return 2
    if args.json:
        print(json.dumps(hosts, indent=2))
    elif hosts:
        print(format_table(hosts))
    else:
        print("No Nerlnet device found. Is NerlnetRun.sh running on the devices? "
              "UDP port 8484 may be blocked by a firewall: try --sweep [CIDR] (TCP).", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
