################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Facts about the host a bridge runs on, for NerlWorld's remote controller:
`nerlnet bridge probe --json` (Doctor, one SSH call) and the `hello` command.

Only the standard library (and the stdlib-only apiServer/nerl_discovery.py) is
imported, so a probe answers even when the Nerlnet venv lacks packages.
"""

import os
import platform
import socket
import subprocess
import sys

from env_check import environment_report
from protocol import BRIDGE_VERSION, CAPABILITIES, PROTOCOL_VERSION
from staging import Workroot


def _first_line(path: str) -> str:
    try:
        with open(path, encoding="utf-8") as handle:
            return handle.readline().strip()
    except OSError:
        return ""


def nerlnet_version(nerlnet_path: str) -> str:
    return _first_line(os.path.join(nerlnet_path, "VERSION"))


def release_name(nerlnet_path: str) -> str:
    return _first_line(os.path.join(nerlnet_path, "RELEASE_NAME"))


def local_ips() -> list:
    """IPv4 addresses of this host (127.0.0.1 first)."""
    ips = ["127.0.0.1"]
    try:
        import nerl_discovery
        found = [iface["ip"] for iface in nerl_discovery.local_interfaces()]
    except Exception:
        found = []
        try:
            found = [info[4][0] for info in socket.getaddrinfo(socket.gethostname(), None, socket.AF_INET)]
        except OSError:
            pass
    for ip in found:
        if ip not in ips:
            ips.append(ip)
    return ips


def bind_check(ip: str, port: int) -> dict:
    """Whether a TCP listener could bind ip:port here (the ApiServer receiver of a DC file)."""
    sock = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    try:
        if os.name != "nt":
            sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        sock.bind((ip, int(port)))
        return {"ip": ip, "port": int(port), "ok": True, "error": ""}
    except (OSError, ValueError, OverflowError) as err:
        return {"ip": ip, "port": port, "ok": False, "error": str(err)}
    finally:
        sock.close()


def linger_status() -> dict:
    """Linux: whether user processes survive the end of the SSH login (loginctl); {} elsewhere."""
    if not sys.platform.startswith("linux"):
        return {}
    try:
        user = os.environ.get("USER") or str(os.getuid())
        out = subprocess.run(["loginctl", "show-user", user, "--property=Linger"], capture_output=True,
                             text=True, timeout=3).stdout.strip()
    except (OSError, subprocess.SubprocessError):
        return {"known": False}
    return {"known": out.startswith("Linger="), "linger": out == "Linger=yes"}


def host_facts(nerlnet_path: str, workroot: Workroot = None) -> dict:
    """What hello answers: versions, capabilities, interpreter, runtime/work directories, disk, addresses."""
    workroot = workroot or Workroot()
    runtime_dir = ""
    try:
        import nerl_paths
        runtime_dir = nerl_paths.runtime_dir()
    except ImportError:
        pass
    return {
        "protocol": PROTOCOL_VERSION,
        "bridge_version": BRIDGE_VERSION,
        "capabilities": list(CAPABILITIES),
        "nerlnet_version": nerlnet_version(nerlnet_path),
        "release": release_name(nerlnet_path),
        "nerlnet_path": nerlnet_path,
        "python": sys.executable,
        "python_version": platform.python_version(),
        "venv": sys.prefix,
        "runtime_dir": runtime_dir,
        "workroot": workroot.root,
        "disk_free_bytes": workroot.disk_free_bytes(),
        "ips": local_ips(),
        "hostname": socket.gethostname(),
        "os": platform.system(),
        "arch": platform.machine(),
        "pid": os.getpid(),
    }


def probe_report(nerlnet_path: str, binds=(), workroot: Workroot = None) -> dict:
    """`bridge.py probe`: host facts + the environment report + work root writable + bind checks."""
    workroot = workroot or Workroot()
    report = host_facts(nerlnet_path, workroot)
    report["probe"] = 1
    report["env"] = environment_report(nerlnet_path)
    try:
        workroot.ensure()
        test = os.path.join(workroot.root, f".probe-{os.getpid()}")
        with open(test, "w", encoding="utf-8") as handle:
            handle.write("ok")
        os.unlink(test)
        report["workroot_writable"], report["workroot_error"] = True, ""
    except Exception as err:  # unsafe runtime directory, read-only file system, ...
        report["workroot_writable"], report["workroot_error"] = False, str(err)
    report["disk_free_bytes"] = workroot.disk_free_bytes()
    report["binds"] = [bind_check(ip, port) for ip, port in binds]
    report["linger"] = linger_status()
    return report


def parse_bind(text: str):
    """'10.0.0.5:8088' -> ('10.0.0.5', 8088); ValueError otherwise."""
    ip, sep, port = str(text).rpartition(":")
    if not sep or not ip or not port.isdigit() or not 0 <= int(port) < 65536:
        raise ValueError(f"--bind expects IP:PORT, got {text!r}")
    return ip, int(port)
