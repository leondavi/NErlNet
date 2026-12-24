//! Finding the Nerlnet devices of the LAN and managing their sessions
//! (`docs/Discovery.md`, protocol v1). Standard library only.
//!
//! Discovery: one UDP datagram `NERLNET-DISCOVER 1 <nonce>` sent to port
//! 8484 (the limited broadcast, the directed broadcast of every IPv4
//! interface, `127.0.0.1` and any unicast target) is answered by every
//! running Nerlnet VM with one JSON object echoing the nonce. Where
//! broadcasts are filtered, a TCP sweep of `GET /status` on port 8484 finds
//! the same fields. Replies of one machine are merged into one [`Host`].
//!
//! Sessions: `GET /session`, `POST /session/end[?id=]` and `POST /reset` of
//! the initiator (port 8484); a device before 1.7.2 answers 404 there and is
//! reported as [`EndResult::Unsupported`].
//!
//! The behaviour mirrors `src_py/apiServer/nerl_discovery.py` (interfaces,
//! automatic sweep ranges, merge rules); [`merge`] sorts by host name, then
//! address.

use serde_json::Value;
use std::collections::VecDeque;
use std::hash::{BuildHasher, Hasher};
use std::io::{Read, Write};
use std::net::{IpAddr, Ipv4Addr, SocketAddr, TcpStream, ToSocketAddrs, UdpSocket};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::mpsc::{channel, Receiver, TryRecvError};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

/// UDP port of the responder and TCP port of the initiator.
pub const DISCOVERY_PORT: u16 = 8484;
pub const PROTOCOL_VERSION: u64 = 1;
pub const DEFAULT_TIMEOUT: Duration = Duration::from_millis(1500);
pub const REQUEST_PREFIX: &str = "NERLNET-DISCOVER 1 ";
/// Largest reply accepted (the responder sends at most 1200 bytes).
pub const RECV_BUFFER_BYTES: usize = 4096;
/// Largest HTTP body read from `/status`, `/session`, `/session/end`.
pub const MAX_HTTP_BYTES: usize = 256 * 1024;
/// The automatic sweep covers the /24 around each private interface address.
pub const AUTO_SWEEP_PREFIX: u8 = 24;

/// When the TCP sweep of `GET /status` runs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Sweep {
    /// The local /24(s), only when UDP found nothing.
    Auto,
    /// The local /24(s), always.
    Always,
    Never,
    /// These CIDRs (a plain address counts as /32).
    Ranges(Vec<String>),
}

/// Options of [`discover`].
#[derive(Clone, Debug)]
pub struct Options {
    /// How long replies are collected (also the timeout of each sweep probe).
    pub timeout: Duration,
    pub port: u16,
    /// Ask 255.255.255.255, every interface broadcast and 127.0.0.1.
    pub broadcast: bool,
    /// More addresses to ask by unicast UDP (hosts behind a router).
    pub targets: Vec<Ipv4Addr>,
    pub sweep: Sweep,
    /// Concurrent sweep connections.
    pub concurrency: usize,
    /// Upper bound of swept addresses (an error beyond).
    pub max_hosts: usize,
}

impl Default for Options {
    fn default() -> Self {
        Options {
            timeout: DEFAULT_TIMEOUT,
            port: DISCOVERY_PORT,
            broadcast: true,
            targets: Vec::new(),
            sweep: Sweep::Auto,
            concurrency: 64,
            max_hosts: 1024,
        }
    }
}

/// The session a device runs (`no_session`, `deploying`, `deployed`).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SessionInfo {
    pub id: String,
    pub state: String,
    pub name: String,
    pub started_at: String,
}

impl SessionInfo {
    /// The session object of a reply or of `GET /session`.
    pub fn from_value(v: &Value) -> Option<SessionInfo> {
        let o = v.as_object()?;
        Some(SessionInfo {
            id: text(o.get("id")),
            state: text(o.get("state")),
            name: text(o.get("name")),
            started_at: text(o.get("started_at")),
        })
    }

    /// A session is deployed or being deployed.
    pub fn active(&self) -> bool {
        matches!(self.state.as_str(), "deployed" | "deploying")
    }

    /// `api-4f1c… (mnist)`, empty when no session runs.
    pub fn short(&self) -> String {
        if !self.active() {
            return String::new();
        }
        let id: String =
            if self.id.chars().count() > 14 { format!("{}…", self.id.chars().take(13).collect::<String>()) } else { self.id.clone() };
        if self.name.is_empty() {
            id
        } else {
            format!("{id} ({})", self.name)
        }
    }
}

/// One Nerlnet device (one machine, whatever address it answered from).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Host {
    /// Empty for a device before 1.7.2 found by the sweep.
    pub hostname: String,
    /// The address to use: the device IP when it answered there and is not
    /// loopback, else the first non-loopback address that answered.
    pub ip: String,
    /// Every address that answered.
    pub addrs: Vec<String>,
    /// IPv4 addresses of the host's interfaces.
    pub ips: Vec<String>,
    /// The IP this device uses in a distributed configuration.
    pub device_ip: Option<String>,
    pub http_port: u16,
    pub version: String,
    pub release: String,
    /// Initiator lifecycle: `waiting_init`, `deploying`, `running`, `resetting`.
    pub state: String,
    pub session: Option<SessionInfo>,
    /// Device name in the DC file (only while deployed).
    pub device: Option<String>,
    pub entities: Vec<String>,
    /// Worker backends whose NIF is loaded (`torch`, `onnx`).
    pub backends: Vec<String>,
    pub os: String,
    pub arch: String,
    pub otp: String,
    pub uptime_s: Option<u64>,
    pub via_udp: bool,
    pub via_http: bool,
    /// A device before 1.7.2 (its `/status` holds only `state` and `version`).
    pub legacy: bool,
}

impl Host {
    pub fn has_backend(&self, b: &str) -> bool {
        self.backends.iter().any(|x| x.eq_ignore_ascii_case(b))
    }

    /// A session is deployed or being deployed on this host.
    pub fn busy(&self) -> bool {
        self.session.as_ref().is_some_and(SessionInfo::active)
    }

    /// `ip` is one of the host's addresses.
    pub fn answers_ip(&self, ip: &str) -> bool {
        let ip = ip.trim();
        !ip.is_empty()
            && (self.ip == ip
                || self.ips.iter().any(|x| x == ip)
                || self.addrs.iter().any(|x| x == ip)
                || self.device_ip.as_deref() == Some(ip))
    }

    /// Host name, or the address for a legacy host.
    pub fn label(&self) -> String {
        if self.hostname.is_empty() {
            self.ip.clone()
        } else {
            self.hostname.clone()
        }
    }

    /// Non-loopback IPv4 addresses a DC device could use (device IP first).
    pub fn candidate_ips(&self) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        let mut add = |ip: &str| {
            if !ip.is_empty() && !is_loopback(ip) && ip.parse::<Ipv4Addr>().is_ok() && !out.iter().any(|x| x == ip) {
                out.push(ip.to_string());
            }
        };
        if let Some(d) = &self.device_ip {
            add(d);
        }
        add(&self.ip);
        for ip in &self.ips {
            add(ip);
        }
        for ip in &self.addrs {
            add(ip);
        }
        if out.is_empty() && !self.ip.is_empty() {
            out.push(self.ip.clone());
        }
        out
    }
}

// ---------------------------------------------------------------------------
// Protocol
// ---------------------------------------------------------------------------

/// A random nonce of 16 hex characters.
pub fn new_nonce() -> String {
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    let mut h = std::collections::hash_map::RandomState::new().build_hasher();
    h.write_u64(COUNTER.fetch_add(1, Ordering::Relaxed));
    h.write_u128(std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_nanos()).unwrap_or(0));
    h.write_u32(std::process::id());
    format!("{:016x}", h.finish())
}

/// The request datagram text.
pub fn request(nonce: &str) -> String {
    format!("{REQUEST_PREFIX}{nonce}")
}

fn text(v: Option<&Value>) -> String {
    match v {
        None | Some(Value::Null) => String::new(),
        Some(Value::String(s)) => s.clone(),
        Some(other) => other.to_string(),
    }
}

fn strings(v: Option<&Value>) -> Vec<String> {
    match v {
        Some(Value::Array(a)) => a.iter().map(|x| text(Some(x))).filter(|s| !s.is_empty()).collect(),
        _ => Vec::new(),
    }
}

fn is_loopback(ip: &str) -> bool {
    ip.parse::<IpAddr>().is_ok_and(|a| a.is_loopback())
}

/// The address to use among those that answered (see [`Host::ip`]).
pub fn choose_ip(addrs: &[String], device_ip: Option<&str>) -> String {
    if let Some(d) = device_ip {
        if addrs.iter().any(|a| a == d) && !is_loopback(d) {
            return d.to_string();
        }
    }
    addrs.iter().find(|a| !is_loopback(a)).or_else(|| addrs.first()).cloned().unwrap_or_default()
}

/// A host record from a reply or a `/status` body received from `from`.
fn host_from(raw: &serde_json::Map<String, Value>, from: IpAddr, via_udp: bool) -> Host {
    let addr = from.to_string();
    let device_ip = Some(text(raw.get("device_ip"))).filter(|s| !s.is_empty());
    let addrs = vec![addr];
    Host {
        hostname: text(raw.get("hostname")),
        ip: choose_ip(&addrs, device_ip.as_deref()),
        ips: strings(raw.get("ips")),
        device_ip,
        http_port: raw.get("http_port").and_then(Value::as_u64).and_then(|p| u16::try_from(p).ok()).unwrap_or(DISCOVERY_PORT),
        version: text(raw.get("version")),
        release: text(raw.get("release")),
        state: text(raw.get("state")),
        session: raw.get("session").and_then(SessionInfo::from_value),
        device: Some(text(raw.get("device"))).filter(|s| !s.is_empty()),
        entities: strings(raw.get("entities")),
        backends: strings(raw.get("backends")),
        os: text(raw.get("os")),
        arch: text(raw.get("arch")),
        otp: text(raw.get("otp")),
        uptime_s: raw.get("uptime_s").and_then(Value::as_u64),
        via_udp,
        via_http: !via_udp,
        legacy: !raw.contains_key("hostname"),
        addrs,
    }
}

/// The host of a v1 reply to `nonce` (other versions, other nonces and
/// anything that is not a JSON object are `None`; unknown keys are ignored).
pub fn parse_reply(bytes: &[u8], nonce: &str, from: IpAddr) -> Option<Host> {
    if bytes.is_empty() || bytes.len() > RECV_BUFFER_BYTES {
        return None;
    }
    let v: Value = serde_json::from_slice(bytes).ok()?;
    let o = v.as_object()?;
    if o.get("nerlnet").and_then(Value::as_u64) != Some(PROTOCOL_VERSION) {
        return None;
    }
    if !text(o.get("nonce")).eq_ignore_ascii_case(nonce) {
        return None;
    }
    Some(host_from(o, from, true))
}

/// The host of a `GET /status` body: a JSON object with `state` and
/// `version`; without `hostname` it is a device before 1.7.2 (`legacy`).
pub fn parse_status(json: &Value, from: IpAddr) -> Option<Host> {
    let o = json.as_object()?;
    if !o.contains_key("state") || !o.contains_key("version") {
        return None;
    }
    Some(host_from(o, from, false))
}

/// One machine's records merged (key: host name and sorted interface list;
/// a legacy record by its address), a legacy record of an address a full
/// record covers dropped; sorted by host name, then address.
pub fn merge(hosts: Vec<Host>) -> Vec<Host> {
    type Key = (String, Vec<String>);
    let key = |h: &Host| -> Key {
        if !h.hostname.is_empty() && !h.ips.is_empty() {
            let mut ips = h.ips.clone();
            ips.sort();
            (h.hostname.clone(), ips)
        } else {
            (h.hostname.clone(), vec![h.addrs.first().cloned().unwrap_or_else(|| h.ip.clone())])
        }
    };
    let mut merged: Vec<(Key, Host)> = Vec::new();
    for h in hosts {
        let k = key(&h);
        let Some((_, t)) = merged.iter_mut().find(|(mk, _)| *mk == k) else {
            merged.push((k, h));
            continue;
        };
        for a in &h.addrs {
            if !t.addrs.contains(a) {
                t.addrs.push(a.clone());
            }
        }
        t.via_udp |= h.via_udp;
        t.via_http |= h.via_http;
        t.legacy &= h.legacy;
        let fill = |dst: &mut String, src: &String| {
            if dst.is_empty() && !src.is_empty() {
                *dst = src.clone();
            }
        };
        fill(&mut t.hostname, &h.hostname);
        fill(&mut t.version, &h.version);
        fill(&mut t.release, &h.release);
        fill(&mut t.state, &h.state);
        fill(&mut t.os, &h.os);
        fill(&mut t.arch, &h.arch);
        fill(&mut t.otp, &h.otp);
        for (dst, src) in [(&mut t.ips, &h.ips), (&mut t.entities, &h.entities), (&mut t.backends, &h.backends)] {
            if dst.is_empty() {
                dst.clone_from(src);
            }
        }
        if t.device_ip.is_none() {
            t.device_ip.clone_from(&h.device_ip);
        }
        if t.session.is_none() {
            t.session.clone_from(&h.session);
        }
        if t.device.is_none() {
            t.device.clone_from(&h.device);
        }
        if t.uptime_s.is_none() {
            t.uptime_s = h.uptime_s;
        }
    }
    let mut hosts: Vec<Host> = merged
        .into_iter()
        .map(|(_, mut h)| {
            h.ip = choose_ip(&h.addrs, h.device_ip.as_deref());
            h
        })
        .collect();
    let covered: Vec<String> = hosts.iter().filter(|h| !h.legacy).flat_map(|h| h.addrs.iter().chain(h.ips.iter()).cloned()).collect();
    hosts.retain(|h| !(h.legacy && covered.contains(&h.ip)));
    let ip_key = |h: &Host| h.ip.parse::<Ipv4Addr>().map(u32::from).unwrap_or(u32::MAX);
    hosts.sort_by(|a, b| a.hostname.cmp(&b.hostname).then_with(|| ip_key(a).cmp(&ip_key(b))).then_with(|| a.ip.cmp(&b.ip)));
    hosts
}

/// Hosts whose Nerlnet version differs from `expected` (none when `expected` is empty).
pub fn version_mismatch<'a>(hosts: &'a [Host], expected: &str) -> Vec<&'a Host> {
    let expected = expected.trim();
    if expected.is_empty() {
        return Vec::new();
    }
    hosts.iter().filter(|h| !h.version.trim().is_empty() && h.version.trim() != expected).collect()
}

// ---------------------------------------------------------------------------
// Interfaces (`ip -o -4 addr show` on Linux, `ifconfig` on macOS / BSD)
// ---------------------------------------------------------------------------

/// One IPv4 interface address.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Interface {
    pub name: String,
    pub ip: Ipv4Addr,
    pub prefix: u8,
    pub broadcast: Option<Ipv4Addr>,
    pub loopback: bool,
}

fn mask_of(prefix: u8) -> u32 {
    if prefix == 0 {
        0
    } else {
        u32::MAX << (32 - u32::from(prefix.min(32)))
    }
}

fn interface(name: &str, ip: Ipv4Addr, prefix: u8, broadcast: Option<Ipv4Addr>) -> Option<Interface> {
    if prefix > 32 {
        return None;
    }
    let broadcast = broadcast.or_else(|| (prefix < 31).then(|| Ipv4Addr::from(u32::from(ip) | !mask_of(prefix))));
    Some(Interface { name: name.to_string(), ip, prefix, broadcast, loopback: ip.is_loopback() })
}

/// Interfaces of `ip -o -4 addr show` output.
pub fn parse_ip_addr(output: &str) -> Vec<Interface> {
    let mut found = Vec::new();
    for line in output.lines() {
        let t: Vec<&str> = line.split_whitespace().collect();
        if t.len() < 4 || !t[0].ends_with(':') || !t[0].trim_end_matches(':').bytes().all(|b| b.is_ascii_digit()) || t[2] != "inet" {
            continue;
        }
        let Some((ip, prefix)) = t[3].split_once('/') else { continue };
        let (Ok(ip), Ok(prefix)) = (ip.parse::<Ipv4Addr>(), prefix.parse::<u8>()) else { continue };
        let brd = t.iter().position(|x| *x == "brd").and_then(|i| t.get(i + 1)).and_then(|b| b.parse().ok());
        if let Some(i) = interface(t[1], ip, prefix, brd) {
            found.push(i);
        }
    }
    found
}

fn mask_to_prefix(mask: &str) -> Option<u8> {
    let value = if let Some(hex) = mask.strip_prefix("0x").or_else(|| mask.strip_prefix("0X")) {
        u32::from_str_radix(hex, 16).ok()?
    } else {
        u32::from(mask.parse::<Ipv4Addr>().ok()?)
    };
    Some(value.count_ones() as u8)
}

/// Interfaces of `ifconfig` output (macOS / BSD, Linux net-tools new and old formats).
pub fn parse_ifconfig(output: &str) -> Vec<Interface> {
    let mut found = Vec::new();
    let mut name: Option<String> = None;
    for line in output.lines() {
        if !line.starts_with([' ', '\t']) && !line.is_empty() {
            if line.contains("flags=") || line.contains(" Link ") || line.contains("\tLink ") {
                name = line.split_whitespace().next().map(|n| n.trim_end_matches(':').to_string());
            }
            continue;
        }
        let t: Vec<&str> = line.split_whitespace().collect();
        let Some(pos) = t.iter().position(|x| *x == "inet") else { continue };
        let Some(name) = &name else { continue };
        let Some(ip) = t.get(pos + 1).map(|x| x.trim_start_matches("addr:")).and_then(|x| x.parse::<Ipv4Addr>().ok()) else {
            continue;
        };
        let mut prefix = None;
        let mut brd = None;
        for (i, tok) in t.iter().enumerate() {
            if *tok == "netmask" {
                prefix = t.get(i + 1).and_then(|m| mask_to_prefix(m));
            } else if let Some(m) = tok.strip_prefix("Mask:") {
                prefix = mask_to_prefix(m);
            } else if *tok == "broadcast" {
                brd = t.get(i + 1).and_then(|b| b.parse().ok());
            } else if let Some(b) = tok.strip_prefix("Bcast:") {
                brd = b.parse().ok();
            }
        }
        if let Some(i) = interface(name, ip, prefix.unwrap_or(24), brd) {
            found.push(i);
        }
    }
    found
}

fn run_tool(cmd: &str, args: &[&str]) -> String {
    let exe = std::env::var_os("PATH")
        .map(|p| std::env::split_paths(&p).map(|d| d.join(cmd)).collect::<Vec<_>>())
        .unwrap_or_default()
        .into_iter()
        .chain(["/sbin", "/usr/sbin", "/bin", "/usr/bin"].iter().map(|d| std::path::Path::new(d).join(cmd)))
        .find(|p| p.is_file());
    let Some(exe) = exe else { return String::new() };
    let Ok(mut child) = std::process::Command::new(exe)
        .args(args)
        .env("LC_ALL", "C")
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::null())
        .spawn()
    else {
        return String::new();
    };
    let deadline = Instant::now() + Duration::from_secs(3);
    loop {
        match child.try_wait() {
            Ok(Some(_)) => break,
            Ok(None) if Instant::now() < deadline => std::thread::sleep(Duration::from_millis(10)),
            _ => {
                let _ = child.kill();
                let _ = child.wait();
                return String::new();
            }
        }
    }
    let mut out = String::new();
    if let Some(mut s) = child.stdout.take() {
        let _ = s.read_to_string(&mut out);
    }
    out
}

/// The address of the default route (no packet is sent).
pub fn primary_ip() -> Option<Ipv4Addr> {
    let s = UdpSocket::bind("0.0.0.0:0").ok()?;
    s.connect("192.0.2.1:9").ok()?;
    match s.local_addr().ok()?.ip() {
        IpAddr::V4(ip) if !ip.is_unspecified() => Some(ip),
        _ => None,
    }
}

/// IPv4 interfaces of this machine (one per address).
pub fn local_interfaces() -> Vec<Interface> {
    let mut list = parse_ip_addr(&run_tool("ip", &["-o", "-4", "addr", "show"]));
    if list.is_empty() {
        list = parse_ifconfig(&run_tool("ifconfig", &[]));
    }
    if list.is_empty() {
        list = primary_ip().and_then(|ip| interface("default", ip, 24, None)).into_iter().collect();
    }
    let mut unique: Vec<Interface> = Vec::new();
    for i in list {
        if !unique.iter().any(|u| u.ip == i.ip) {
            unique.push(i);
        }
    }
    unique
}

/// 255.255.255.255 and the directed broadcast of every non-loopback interface.
pub fn broadcast_targets(interfaces: &[Interface]) -> Vec<Ipv4Addr> {
    let mut out = vec![Ipv4Addr::BROADCAST];
    for i in interfaces {
        if let Some(b) = i.broadcast.filter(|_| !i.loopback) {
            if !out.contains(&b) {
                out.push(b);
            }
        }
    }
    out
}

/// The /24 (or the smaller network) around every private, non-loopback, non-link-local address.
pub fn auto_sweep_cidrs(interfaces: &[Interface]) -> Vec<String> {
    let mut out = Vec::new();
    for i in interfaces {
        if i.loopback || !i.ip.is_private() || i.ip.is_link_local() {
            continue;
        }
        let prefix = i.prefix.max(AUTO_SWEEP_PREFIX);
        let cidr = format!("{}/{prefix}", Ipv4Addr::from(u32::from(i.ip) & mask_of(prefix)));
        if !out.contains(&cidr) {
            out.push(cidr);
        }
    }
    out
}

/// Host addresses of the CIDRs (a /31 or /32 counts all its addresses; a
/// plain address is a /32). An error beyond `max_hosts`.
pub fn sweep_hosts(cidrs: &[String], max_hosts: usize) -> Result<Vec<Ipv4Addr>, String> {
    let mut out: Vec<Ipv4Addr> = Vec::new();
    for cidr in cidrs.iter().flat_map(|c| c.split([',', ' ', '\t', '\n'])).map(str::trim).filter(|c| !c.is_empty()) {
        let (ip, prefix) = cidr.split_once('/').unwrap_or((cidr, "32"));
        let ip: Ipv4Addr = ip.trim().parse().map_err(|_| format!("only IPv4 ranges can be swept: {cidr}"))?;
        let prefix: u8 = prefix.trim().parse().ok().filter(|p| *p <= 32).ok_or_else(|| format!("bad prefix in {cidr}"))?;
        let base = u32::from(ip) & mask_of(prefix);
        let size = 1u64 << (32 - u32::from(prefix));
        let (first, last) =
            if size <= 2 { (u64::from(base), u64::from(base) + size - 1) } else { (u64::from(base) + 1, u64::from(base) + size - 2) };
        if size > 2 && (size - 2) as usize > max_hosts {
            return Err(format!("{cidr} has {} hosts, more than the limit of {max_hosts}", size - 2));
        }
        for a in first..=last {
            let a = Ipv4Addr::from(a as u32);
            if !out.contains(&a) {
                out.push(a);
            }
            if out.len() > max_hosts {
                return Err(format!("the sweep covers more than {max_hosts} hosts"));
            }
        }
    }
    Ok(out)
}

// ---------------------------------------------------------------------------
// UDP discovery and TCP sweep
// ---------------------------------------------------------------------------

/// Hosts that replied to the request within `timeout` (sent again at `timeout / 3`).
pub fn udp_discover(targets: &[Ipv4Addr], port: u16, timeout: Duration) -> Vec<Host> {
    udp_discover_cancellable(targets, port, timeout, &AtomicBool::new(false))
}

fn udp_discover_cancellable(targets: &[Ipv4Addr], port: u16, timeout: Duration, cancel: &AtomicBool) -> Vec<Host> {
    let nonce = new_nonce();
    let req = request(&nonce);
    let Ok(sock) = UdpSocket::bind("0.0.0.0:0") else { return Vec::new() };
    let _ = sock.set_broadcast(true);
    let send_all = || {
        for t in targets {
            let _ = sock.send_to(req.as_bytes(), SocketAddr::new(IpAddr::V4(*t), port));
        }
    };
    let start = Instant::now();
    let deadline = start + timeout;
    let mut resend_at = Some(start + timeout / 3);
    send_all();
    let mut out = Vec::new();
    let mut buf = vec![0u8; RECV_BUFFER_BYTES + 1];
    loop {
        let now = Instant::now();
        if now >= deadline || cancel.load(Ordering::Relaxed) {
            break;
        }
        if resend_at.is_some_and(|r| now >= r) {
            send_all();
            resend_at = None;
        }
        // short slices keep cancel responsive
        let until = resend_at.unwrap_or(deadline).min(deadline);
        let wait = until.saturating_duration_since(now).clamp(Duration::from_millis(1), Duration::from_millis(100));
        let _ = sock.set_read_timeout(Some(wait));
        match sock.recv_from(&mut buf) {
            Ok((n, from)) => {
                if let Some(h) = parse_reply(&buf[..n], &nonce, from.ip()) {
                    out.push(h);
                }
            }
            Err(_) => continue, // timeout, ICMP port unreachable, interrupted
        }
    }
    out
}

/// The hosts among `ips` that answer `GET /status` like a Nerlnet initiator.
pub fn http_sweep(ips: &[Ipv4Addr], port: u16, timeout: Duration, concurrency: usize) -> Vec<Host> {
    http_sweep_cancellable(ips, port, timeout, concurrency, &AtomicBool::new(false))
}

fn http_sweep_cancellable(ips: &[Ipv4Addr], port: u16, timeout: Duration, concurrency: usize, cancel: &AtomicBool) -> Vec<Host> {
    if ips.is_empty() {
        return Vec::new();
    }
    let queue = Mutex::new(ips.iter().copied().collect::<VecDeque<_>>());
    let found = Mutex::new(Vec::new());
    std::thread::scope(|s| {
        for _ in 0..concurrency.clamp(1, 64).min(ips.len()) {
            s.spawn(|| loop {
                if cancel.load(Ordering::Relaxed) {
                    return;
                }
                let Some(ip) = queue.lock().ok().and_then(|mut q| q.pop_front()) else { return };
                if let Ok(h) = fetch_status(&ip.to_string(), port, timeout) {
                    if let Ok(mut f) = found.lock() {
                        f.push(h);
                    }
                }
            });
        }
    });
    found.into_inner().unwrap_or_default()
}

/// The Nerlnet devices of the LAN (blocking: about `timeout`, plus the sweep).
pub fn discover(opts: &Options) -> Result<Vec<Host>, String> {
    discover_cancellable(opts, None, &AtomicBool::new(false))
}

fn discover_cancellable(opts: &Options, interfaces: Option<Vec<Interface>>, cancel: &AtomicBool) -> Result<Vec<Host>, String> {
    let needs_interfaces = opts.broadcast || matches!(opts.sweep, Sweep::Auto | Sweep::Always);
    let interfaces = match interfaces {
        Some(i) => i,
        None if needs_interfaces => local_interfaces(),
        None => Vec::new(),
    };
    let mut targets: Vec<Ipv4Addr> = Vec::new();
    if opts.broadcast {
        targets.extend(broadcast_targets(&interfaces));
        targets.push(Ipv4Addr::LOCALHOST);
    }
    for t in &opts.targets {
        if !targets.contains(t) {
            targets.push(*t);
        }
    }
    let mut records = if targets.is_empty() { Vec::new() } else { udp_discover_cancellable(&targets, opts.port, opts.timeout, cancel) };
    if cancel.load(Ordering::Relaxed) {
        return Err("cancelled".into());
    }
    let cidrs = match &opts.sweep {
        Sweep::Auto if opts.broadcast && records.is_empty() => auto_sweep_cidrs(&interfaces),
        Sweep::Auto | Sweep::Never => Vec::new(),
        Sweep::Always => auto_sweep_cidrs(&interfaces),
        Sweep::Ranges(r) => r.clone(),
    };
    let ips = sweep_hosts(&cidrs, opts.max_hosts)?;
    records.extend(http_sweep_cancellable(&ips, opts.port, opts.timeout, opts.concurrency, cancel));
    if cancel.load(Ordering::Relaxed) {
        return Err("cancelled".into());
    }
    Ok(merge(records))
}

/// A discovery running on a background thread.
pub struct Job {
    rx: Receiver<Result<Vec<Host>, String>>,
    cancel: Arc<AtomicBool>,
    done: bool,
}

impl Job {
    pub fn start(opts: Options) -> Job {
        Job::start_with(opts, || {})
    }

    /// Like [`Job::start`]; `notify` runs on the worker thread once the result is ready (e.g. a UI repaint).
    pub fn start_with(opts: Options, notify: impl FnOnce() + Send + 'static) -> Job {
        let (tx, rx) = channel();
        let cancel = Arc::new(AtomicBool::new(false));
        let flag = cancel.clone();
        std::thread::spawn(move || {
            let _ = tx.send(discover_cancellable(&opts, None, &flag));
            notify();
        });
        Job { rx, cancel, done: false }
    }

    /// The result once the discovery has finished (returned once).
    pub fn poll(&mut self) -> Option<Result<Vec<Host>, String>> {
        if self.done {
            return None;
        }
        match self.rx.try_recv() {
            Ok(r) => {
                self.done = true;
                Some(r)
            }
            Err(TryRecvError::Empty) => None,
            Err(TryRecvError::Disconnected) => {
                self.done = true;
                Some(Err("the discovery thread stopped".into()))
            }
        }
    }

    pub fn running(&self) -> bool {
        !self.done
    }

    /// Stop early; [`Job::poll`] then returns `Err("cancelled")`.
    pub fn cancel(&mut self) {
        self.cancel.store(true, Ordering::Relaxed);
    }
}

// ---------------------------------------------------------------------------
// HTTP (initiator, port 8484)
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Cluster token (optional access control of the devices, `nerlAccess`)
// ---------------------------------------------------------------------------

/// Header that carries the cluster token on control requests.
pub const TOKEN_HEADER: &str = "x-nerl-token";
/// Longest token the devices accept (bytes); longer secrets are cut like the node does.
pub const TOKEN_MAX_BYTES: usize = 256;
/// Error of a device that requires the cluster token (HTTP 401).
pub const TOKEN_REQUIRED: &str = "the device requires the cluster token (set NERLNET_TOKEN or NERLNET_TOKEN_FILE for NerlWorld)";
/// Error of a device that does not take control requests from this machine (HTTP 403).
pub const SOURCE_NOT_ALLOWED: &str = "the device does not accept control requests from this machine (NERLNET_CONTROL_ALLOW)";

static TOKEN_FILE_SETTING: std::sync::RwLock<Option<std::path::PathBuf>> = std::sync::RwLock::new(None);

/// A token file chosen in the app's settings; used when neither
/// `NERLNET_TOKEN` nor `NERLNET_TOKEN_FILE` is set.
pub fn set_token_file(path: Option<std::path::PathBuf>) {
    if let Ok(mut g) = TOKEN_FILE_SETTING.write() {
        *g = path.filter(|p| !p.as_os_str().is_empty());
    }
}

/// Secret of the cluster: `NERLNET_TOKEN`, else the first line of
/// `NERLNET_TOKEN_FILE` (else of the file set with [`set_token_file`]);
/// trimmed, at most [`TOKEN_MAX_BYTES`], `None` when empty or unset. An
/// unreadable file gives `None` (the device then answers 401, shown to the user).
pub fn control_token() -> Option<String> {
    let setting = TOKEN_FILE_SETTING.read().ok().and_then(|g| g.clone());
    token_from(|k| std::env::var(k).ok(), setting.as_deref())
}

/// [`control_token`] over an explicit environment and settings file.
pub fn token_from(env: impl Fn(&str) -> Option<String>, setting: Option<&std::path::Path>) -> Option<String> {
    fn clean(s: &str) -> Option<String> {
        let line = s.lines().next().unwrap_or("").trim();
        if line.is_empty() {
            return None;
        }
        let mut end = line.len().min(TOKEN_MAX_BYTES);
        while !line.is_char_boundary(end) {
            end -= 1;
        }
        Some(line[..end].to_string())
    }
    if let Some(t) = env("NERLNET_TOKEN").as_deref().and_then(clean) {
        return Some(t);
    }
    let file = env("NERLNET_TOKEN_FILE")
        .filter(|f| !f.trim().is_empty())
        .map(std::path::PathBuf::from)
        .or_else(|| setting.map(std::path::Path::to_path_buf))?;
    std::fs::read_to_string(file).ok().as_deref().and_then(clean)
}

/// The token header line for a request (`""` for GET or without a token).
pub fn token_header_line(method: &str) -> String {
    match control_token() {
        Some(t) if method.eq_ignore_ascii_case("POST") => format!("{TOKEN_HEADER}: {t}\r\n"),
        _ => String::new(),
    }
}

/// The access-control answers of a device as clear errors (401, 403).
pub fn access_error(status: u16) -> Option<&'static str> {
    match status {
        401 => Some(TOKEN_REQUIRED),
        403 => Some(SOURCE_NOT_ALLOWED),
        _ => None,
    }
}

/// A minimal HTTP/1.0 exchange: `(status, body)`. POST requests carry the
/// cluster token when one is configured (see [`control_token`]); the request
/// text is never logged.
pub fn http_request(ip: &str, port: u16, method: &str, path: &str, timeout: Duration) -> Result<(u16, String), String> {
    let addr = (ip.trim(), port).to_socket_addrs().map_err(|e| format!("{ip}: {e}"))?.next().ok_or_else(|| format!("{ip}: no address"))?;
    let mut s = TcpStream::connect_timeout(&addr, timeout).map_err(|e| format!("connect {ip}:{port}: {e}"))?;
    let _ = s.set_read_timeout(Some(timeout));
    let _ = s.set_write_timeout(Some(timeout));
    let host = if ip.contains(':') { format!("[{ip}]:{port}") } else { format!("{ip}:{port}") };
    let token = token_header_line(method);
    let req = format!(
        "{method} {path} HTTP/1.0\r\nHost: {host}\r\nUser-Agent: Nerlnet\r\nAccept: application/json\r\nContent-Type: text/plain\r\nContent-Length: 0\r\n{token}Connection: close\r\n\r\n"
    );
    s.write_all(req.as_bytes()).map_err(|e| format!("write {ip}:{port}: {e}"))?;
    let mut buf = Vec::new();
    let mut chunk = [0u8; 8192];
    loop {
        match s.read(&mut chunk) {
            Ok(0) => break,
            Ok(n) => {
                buf.extend_from_slice(&chunk[..n]);
                if buf.len() > MAX_HTTP_BYTES + 16 * 1024 || complete(&buf) {
                    break;
                }
            }
            Err(e) if matches!(e.kind(), std::io::ErrorKind::Interrupted) => continue,
            Err(e) => {
                if head_end(&buf).is_some() {
                    break;
                }
                return Err(format!("read {ip}:{port}: {e}"));
            }
        }
    }
    parse_http(&buf)
}

fn head_end(buf: &[u8]) -> Option<usize> {
    buf.windows(4).position(|w| w == b"\r\n\r\n").map(|i| i + 4).or_else(|| buf.windows(2).position(|w| w == b"\n\n").map(|i| i + 2))
}

fn header<'a>(head: &'a str, name: &str) -> Option<&'a str> {
    head.lines().skip(1).find_map(|l| l.split_once(':').filter(|(k, _)| k.trim().eq_ignore_ascii_case(name)).map(|(_, v)| v.trim()))
}

/// Headers and a Content-Length body fully received.
fn complete(buf: &[u8]) -> bool {
    let Some(end) = head_end(buf) else { return false };
    let head = String::from_utf8_lossy(&buf[..end]);
    header(&head, "content-length").and_then(|v| v.parse::<usize>().ok()).is_some_and(|n| buf.len() - end >= n)
}

/// Parse a raw response (Content-Length or chunked body, else up to the end).
pub fn parse_http(raw: &[u8]) -> Result<(u16, String), String> {
    let end = head_end(raw).unwrap_or(raw.len());
    let head = String::from_utf8_lossy(&raw[..end]).to_string();
    let line = head.lines().next().unwrap_or("");
    let mut parts = line.split_whitespace();
    if !parts.next().unwrap_or("").starts_with("HTTP/") {
        return Err(format!("not an HTTP response: {}", line.chars().take(60).collect::<String>()));
    }
    let status: u16 = parts.next().and_then(|c| c.parse().ok()).ok_or_else(|| format!("bad status line: {line}"))?;
    let mut body = raw[end.min(raw.len())..].to_vec();
    if header(&head, "transfer-encoding").is_some_and(|v| v.eq_ignore_ascii_case("chunked")) {
        body = dechunk(&body);
    } else if let Some(n) = header(&head, "content-length").and_then(|v| v.parse::<usize>().ok()) {
        body.truncate(n);
    }
    body.truncate(MAX_HTTP_BYTES);
    Ok((status, String::from_utf8_lossy(&body).to_string()))
}

fn dechunk(mut b: &[u8]) -> Vec<u8> {
    let mut out = Vec::new();
    while let Some(i) = b.windows(2).position(|w| w == b"\r\n") {
        let size = String::from_utf8_lossy(&b[..i]);
        let Ok(n) = usize::from_str_radix(size.split(';').next().unwrap_or("").trim(), 16) else { break };
        if n == 0 {
            break;
        }
        let start = i + 2;
        let stop = (start + n).min(b.len());
        out.extend_from_slice(&b[start..stop]);
        b = &b[(stop + 2).min(b.len())..];
    }
    out
}

fn from_addr(ip: &str) -> Result<IpAddr, String> {
    ip.trim().parse::<IpAddr>().or_else(|_| {
        (ip.trim(), 0).to_socket_addrs().ok().and_then(|mut a| a.next()).map(|a| a.ip()).ok_or_else(|| format!("{ip}: unknown host"))
    })
}

/// `GET /status` of one device as a [`Host`]; an error when it is not a Nerlnet device.
pub fn fetch_status(ip: &str, port: u16, timeout: Duration) -> Result<Host, String> {
    let from = from_addr(ip)?;
    let (status, body) = http_request(ip, port, "GET", "/status", timeout)?;
    if status != 200 {
        return Err(format!("{ip}:{port}/status answered HTTP {status}"));
    }
    let v: Value = serde_json::from_str(body.trim()).map_err(|_| format!("{ip}:{port} is not a Nerlnet device (no JSON status)"))?;
    let mut h = parse_status(&v, from).ok_or_else(|| format!("{ip}:{port} is not a Nerlnet device"))?;
    if h.http_port == DISCOVERY_PORT {
        h.http_port = port;
    }
    Ok(h)
}

const UNSUPPORTED: &str = "unsupported: the device runs Nerlnet before 1.7.2 (no sessions)";

/// `GET /session`: the session object.
pub fn get_session(ip: &str, port: u16, timeout: Duration) -> Result<Value, String> {
    let (status, body) = http_request(ip, port, "GET", "/session", timeout)?;
    match status {
        200 => serde_json::from_str::<Value>(body.trim()).ok().filter(Value::is_object).ok_or_else(|| UNSUPPORTED.to_string()),
        404 | 405 => Err(UNSUPPORTED.into()),
        s => Err(format!("{ip}:{port}/session answered HTTP {s}")),
    }
}

/// Outcome of `POST /session/end`.
#[derive(Clone, Debug, PartialEq)]
pub enum EndResult {
    /// The session was ended (the reply's `session` object).
    Ended(Value),
    /// Nothing to end.
    NoSession(Value),
    /// Another session runs there (left untouched).
    Mismatch { current_id: String },
    /// A device before 1.7.2 (404, 405 or a reply that is not the expected JSON).
    Unsupported,
}

impl EndResult {
    /// `ended`, `no_session`, `mismatch`, `unsupported` (the bridge's words).
    pub fn label(&self) -> &'static str {
        match self {
            EndResult::Ended(_) => "ended",
            EndResult::NoSession(_) => "no_session",
            EndResult::Mismatch { .. } => "mismatch",
            EndResult::Unsupported => "unsupported",
        }
    }
}

fn url_encode(s: &str) -> String {
    s.bytes()
        .map(|b| match b {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => (b as char).to_string(),
            _ => format!("%{b:02X}"),
        })
        .collect()
}

/// Interpret the answer of `POST /session/end`.
pub fn end_result(status: u16, body: &str) -> Result<EndResult, String> {
    if let Some(e) = access_error(status) {
        return Err(e.to_string());
    }
    let v: Option<Value> = serde_json::from_str(body.trim()).ok().filter(Value::is_object);
    let session = || v.as_ref().and_then(|v| v.get("session")).cloned().unwrap_or(Value::Null);
    match (status, v.as_ref().and_then(|v| v.get("result")).and_then(Value::as_str)) {
        (200, Some("ended")) => Ok(EndResult::Ended(session())),
        (200, Some("no_session")) => Ok(EndResult::NoSession(session())),
        (409, _) => Ok(EndResult::Mismatch { current_id: v.as_ref().map(|v| text(v.get("current_id"))).unwrap_or_default() }),
        (404 | 405, _) | (200, None) => Ok(EndResult::Unsupported),
        (s, _) => {
            let reason = v.as_ref().map(|v| text(v.get("error").or_else(|| v.get("reason")))).filter(|r| !r.is_empty());
            Err(reason.unwrap_or_else(|| format!("HTTP {s}")))
        }
    }
}

/// `POST /session/end`; with `id` only that session is ended (another one gives [`EndResult::Mismatch`]).
pub fn end_session(ip: &str, port: u16, id: Option<&str>, timeout: Duration) -> Result<EndResult, String> {
    let path = match id.map(str::trim).filter(|i| !i.is_empty()) {
        Some(i) => format!("/session/end?id={}", url_encode(i)),
        None => "/session/end".to_string(),
    };
    let (status, body) = http_request(ip, port, "POST", &path, timeout)?;
    end_result(status, &body)
}

/// `POST /reset`: tears the deployment down; the status JSON (or the text reply of an old device).
pub fn reset(ip: &str, port: u16, timeout: Duration) -> Result<Value, String> {
    let (status, body) = http_request(ip, port, "POST", "/reset", timeout)?;
    if let Some(e) = access_error(status) {
        return Err(e.to_string());
    }
    if status != 200 {
        return Err(format!("{ip}:{port}/reset answered HTTP {status}"));
    }
    Ok(serde_json::from_str(body.trim()).unwrap_or(Value::String(body)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::net::TcpListener;

    fn lo() -> IpAddr {
        IpAddr::V4(Ipv4Addr::LOCALHOST)
    }

    fn reply(nonce: &str, extra: Value) -> Vec<u8> {
        let mut v = json!({"nerlnet": 1, "nonce": nonce, "version": "1.7.2", "release": "Serotonin", "hostname": "lab-node1",
            "ips": ["192.168.1.20"], "device_ip": "192.168.1.20", "http_port": 8484, "state": "running",
            "session": {"id": "api-4f1c", "state": "deployed", "name": "mnist", "started_at": "2026-12-23T10:00:00Z"},
            "device": "pc1", "entities": ["mainServer", "r1"], "backends": ["torch", "onnx"], "os": "linux", "arch": "x86_64",
            "otp": "28", "uptime_s": 5321, "future_key": {"x": 1}});
        if let (Some(o), Some(e)) = (v.as_object_mut(), extra.as_object()) {
            for (k, x) in e {
                o.insert(k.clone(), x.clone());
            }
        }
        serde_json::to_vec(&v).unwrap()
    }

    #[test]
    fn protocol_request_and_reply() {
        let n = new_nonce();
        assert_eq!(n.len(), 16);
        assert!(n.bytes().all(|b| b.is_ascii_hexdigit()));
        assert_ne!(n, new_nonce());
        assert_eq!(request("ab12"), "NERLNET-DISCOVER 1 ab12");
        let h = parse_reply(&reply("ab12", json!({})), "AB12", lo()).unwrap();
        assert_eq!(h.hostname, "lab-node1");
        assert_eq!(h.ip, "127.0.0.1", "device_ip did not answer: the answering address");
        assert_eq!(h.session.as_ref().unwrap().short(), "api-4f1c (mnist)");
        assert!(h.busy() && h.has_backend("ONNX") && h.via_udp && !h.legacy);
        assert_eq!(h.uptime_s, Some(5321));
        assert!(h.answers_ip("192.168.1.20"));
        assert_eq!(h.candidate_ips(), vec!["192.168.1.20".to_string()]);
        assert!(parse_reply(&reply("ffff", json!({})), "ab12", lo()).is_none(), "other nonce");
        assert!(parse_reply(&reply("ab12", json!({"nerlnet": 2})), "ab12", lo()).is_none(), "other version");
        assert!(parse_reply(b"not json", "ab12", lo()).is_none());
        assert!(parse_reply(b"[1]", "ab12", lo()).is_none());
        let from_dev = parse_reply(&reply("ab12", json!({})), "ab12", "192.168.1.20".parse().unwrap()).unwrap();
        assert_eq!(from_dev.ip, "192.168.1.20");
    }

    #[test]
    fn status_and_legacy() {
        let legacy = parse_status(&json!({"state": "running", "version": "1.7.0"}), "10.0.0.5".parse().unwrap()).unwrap();
        assert!(legacy.legacy && legacy.hostname.is_empty() && !legacy.via_udp && legacy.via_http);
        assert_eq!(legacy.label(), "10.0.0.5");
        assert!(parse_status(&json!({"state": "running"}), lo()).is_none());
        assert!(parse_status(&json!("x"), lo()).is_none());
    }

    #[test]
    fn merge_rules() {
        let a = parse_reply(&reply("1", json!({})), "1", lo()).unwrap();
        let b = parse_reply(&reply("1", json!({})), "1", "192.168.1.20".parse().unwrap()).unwrap();
        let mut c =
            parse_status(&json!({"state": "running", "version": "1.7.2", "hostname": "lab-node1", "ips": ["192.168.1.20"]}), lo()).unwrap();
        c.addrs = vec!["192.168.1.20".into()];
        let legacy_same = parse_status(&json!({"state": "running", "version": "1.7.0"}), "192.168.1.20".parse().unwrap()).unwrap();
        let legacy_other = parse_status(&json!({"state": "running", "version": "1.7.0"}), "192.168.1.30".parse().unwrap()).unwrap();
        let other = parse_reply(
            &reply("1", json!({"hostname": "alpha", "ips": ["192.168.1.9"], "device_ip": null})),
            "1",
            "192.168.1.9".parse().unwrap(),
        )
        .unwrap();
        let hosts = merge(vec![a, b, c, legacy_same, legacy_other, other]);
        let labels: Vec<String> = hosts.iter().map(Host::label).collect();
        assert_eq!(labels, ["192.168.1.30", "alpha", "lab-node1"]);
        let node = &hosts[2];
        assert_eq!(node.ip, "192.168.1.20", "device ip preferred once it answered");
        assert_eq!(node.addrs, ["127.0.0.1", "192.168.1.20"]);
        assert!(node.via_udp && node.via_http && !node.legacy);
        assert_eq!(version_mismatch(&hosts, "1.7.2").len(), 1);
        assert!(version_mismatch(&hosts, "").is_empty());
    }

    #[test]
    fn interfaces_parse() {
        let ip = "1: lo    inet 127.0.0.1/8 scope host lo\\       valid_lft forever\n\
                  2: eth0    inet 192.168.1.20/24 brd 192.168.1.255 scope global eth0\n\
                  3: wg0    inet 10.8.0.2/32 scope global wg0\n";
        let l = parse_ip_addr(ip);
        assert_eq!(l.len(), 3);
        assert!(l[0].loopback);
        assert_eq!(l[1].broadcast, Some("192.168.1.255".parse().unwrap()));
        assert_eq!(l[2].broadcast, None);
        let mac =
            "lo0: flags=8049<UP,LOOPBACK,RUNNING,MULTICAST> mtu 16384\n\tinet 127.0.0.1 netmask 0xff000000\n\tinet6 ::1 prefixlen 128\n\
                   en0: flags=8863<UP,BROADCAST> mtu 1500\n\tether aa:bb\n\tinet 10.0.4.7 netmask 0xfffff000 broadcast 10.0.15.255\n";
        let m = parse_ifconfig(mac);
        assert_eq!(m.len(), 2);
        assert_eq!((m[1].name.as_str(), m[1].prefix), ("en0", 20));
        let old = "eth0      Link encap:Ethernet  HWaddr 00:11\n          inet addr:172.16.5.4  Bcast:172.16.5.255  Mask:255.255.255.0\n";
        let o = parse_ifconfig(old);
        assert_eq!((o[0].ip, o[0].prefix), ("172.16.5.4".parse().unwrap(), 24));
        let all: Vec<Interface> = l.into_iter().chain(m).chain(o).collect();
        let b = broadcast_targets(&all);
        assert_eq!(b[0], Ipv4Addr::BROADCAST);
        assert!(b.contains(&"10.0.15.255".parse().unwrap()) && !b.contains(&"127.255.255.255".parse().unwrap()));
        assert_eq!(auto_sweep_cidrs(&all), ["192.168.1.0/24", "10.8.0.2/32", "10.0.4.0/24", "172.16.5.0/24"]);
    }

    #[test]
    fn sweep_ranges() {
        assert_eq!(sweep_hosts(&["127.0.0.1/32".into()], 10).unwrap(), [Ipv4Addr::LOCALHOST]);
        assert_eq!(sweep_hosts(&["10.0.0.0/30, 10.0.0.1".into()], 10).unwrap().len(), 2);
        assert_eq!(sweep_hosts(&["10.0.0.0/24".into()], 1024).unwrap().len(), 254);
        assert!(sweep_hosts(&["10.0.0.0/16".into()], 1024).is_err());
        assert!(sweep_hosts(&["fe80::1/64".into()], 10).is_err());
    }

    #[test]
    fn http_parsing_and_session_end_results() {
        assert_eq!(parse_http(b"HTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\n{}xx").unwrap(), (200, "{}".into()));
        assert_eq!(parse_http(b"HTTP/1.1 200 OK\r\ntransfer-encoding: chunked\r\n\r\n2\r\n{}\r\n0\r\n\r\n").unwrap().1, "{}");
        assert!(parse_http(b"garbage").is_err());
        let ended = end_result(200, r#"{"result":"ended","session":{"id":"s1"}}"#).unwrap();
        assert_eq!(ended, EndResult::Ended(json!({"id": "s1"})));
        assert_eq!(end_result(200, r#"{"result":"no_session","session":{}}"#).unwrap().label(), "no_session");
        assert_eq!(
            end_result(409, r#"{"error":"session_mismatch","current_id":"api-77","requested_id":"x"}"#).unwrap(),
            EndResult::Mismatch { current_id: "api-77".into() }
        );
        assert_eq!(end_result(404, "not found").unwrap(), EndResult::Unsupported);
        assert_eq!(end_result(200, "ok").unwrap(), EndResult::Unsupported);
        assert_eq!(end_result(500, r#"{"error":"session_end_failed"}"#).unwrap_err(), "session_end_failed");
        assert_eq!(url_encode("api-4f:1 c"), "api-4f%3A1%20c");
    }

    /// Tests that change the token setting run one at a time.
    static TOKEN_LOCK: Mutex<()> = Mutex::new(());

    /// One-shot HTTP stub: answers `status`/`body` once and hands back the whole request text.
    fn one_shot(status: u16, body: &'static str) -> (u16, std::sync::mpsc::Receiver<String>) {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            if let Some(Ok(mut s)) = l.incoming().next() {
                let mut buf = [0u8; 4096];
                let n = s.read(&mut buf).unwrap_or(0);
                let _ = tx.send(String::from_utf8_lossy(&buf[..n]).to_string());
                let _ = write!(s, "HTTP/1.1 {status} X\r\ncontent-type: application/json\r\ncontent-length: {}\r\n\r\n{body}", body.len());
            }
        });
        (port, rx)
    }

    #[test]
    fn token_comes_from_env_then_file_then_setting() {
        let dir = std::env::temp_dir().join(format!("nerl_tok_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("token");
        std::fs::write(&file, "  from-file \nsecond line\n").unwrap();
        let setting = dir.join("setting");
        std::fs::write(&setting, "from-setting\n").unwrap();
        let env =
            |pairs: &'static [(&'static str, &'static str)]| move |k: &str| pairs.iter().find(|(n, _)| *n == k).map(|(_, v)| v.to_string());
        let f = file.to_str().unwrap().to_string();
        let file_env = move |k: &str| (k == "NERLNET_TOKEN_FILE").then(|| f.clone());
        assert_eq!(token_from(env(&[("NERLNET_TOKEN", " s3cret ")]), Some(&setting)).as_deref(), Some("s3cret"));
        assert_eq!(token_from(&file_env, Some(&setting)).as_deref(), Some("from-file"));
        assert_eq!(token_from(env(&[("NERLNET_TOKEN", "  ")]), Some(&setting)).as_deref(), Some("from-setting"));
        assert_eq!(token_from(env(&[]), None), None);
        assert_eq!(token_from(env(&[("NERLNET_TOKEN_FILE", "/definitely/not/here")]), None), None);
        let long = "é".repeat(200); // 400 bytes: cut to 256 on a char boundary
        let long_env = move |k: &str| (k == "NERLNET_TOKEN").then(|| long.clone());
        assert_eq!(token_from(long_env, None).unwrap().len(), TOKEN_MAX_BYTES);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn control_requests_carry_the_token_only_when_configured() {
        let _g = TOKEN_LOCK.lock().unwrap_or_else(|e| e.into_inner());
        if std::env::var_os("NERLNET_TOKEN").is_some() || std::env::var_os("NERLNET_TOKEN_FILE").is_some() {
            return; // the test environment configures a token itself
        }
        let t = Duration::from_secs(3);
        // no token: requests are unchanged
        set_token_file(None);
        let (port, rx) = one_shot(200, r#"{"result":"no_session","session":{}}"#);
        end_session("127.0.0.1", port, None, t).unwrap();
        assert!(!rx.recv().unwrap().to_ascii_lowercase().contains(TOKEN_HEADER));
        // with a token: POST sends it, GET does not
        let dir = std::env::temp_dir().join(format!("nerl_tok_http_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("t"), "s3cret\n").unwrap();
        set_token_file(Some(dir.join("t")));
        let (port, rx) = one_shot(200, r#"{"result":"ended","session":{}}"#);
        end_session("127.0.0.1", port, Some("s-1"), t).unwrap();
        assert!(rx.recv().unwrap().contains("x-nerl-token: s3cret\r\n"));
        let (port, rx) = one_shot(200, "{}");
        http_request("127.0.0.1", port, "GET", "/status", t).unwrap();
        assert!(!rx.recv().unwrap().contains(TOKEN_HEADER));
        set_token_file(None);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn access_answers_map_to_clear_errors() {
        let _g = TOKEN_LOCK.lock().unwrap_or_else(|e| e.into_inner());
        assert_eq!(end_result(401, r#"{"error":"token_required"}"#).unwrap_err(), TOKEN_REQUIRED);
        assert_eq!(end_result(403, r#"{"error":"source_not_allowed"}"#).unwrap_err(), SOURCE_NOT_ALLOWED);
        let (port, _rx) = one_shot(401, r#"{"error":"token_required"}"#);
        assert!(reset("127.0.0.1", port, Duration::from_secs(3)).unwrap_err().contains("cluster token"));
        let (port, _rx) = one_shot(403, r#"{"error":"source_not_allowed"}"#);
        assert!(reset("127.0.0.1", port, Duration::from_secs(3)).unwrap_err().contains("NERLNET_CONTROL_ALLOW"));
    }

    /// A tiny HTTP server answering `routes` (path with query -> (status, body)); returns its port.
    fn http_server(routes: Vec<(&'static str, u16, String)>, requests: Arc<Mutex<Vec<String>>>) -> u16 {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        std::thread::spawn(move || {
            for s in l.incoming().flatten() {
                let mut s = s;
                let mut buf = [0u8; 2048];
                let n = s.read(&mut buf).unwrap_or(0);
                let req = String::from_utf8_lossy(&buf[..n]).to_string();
                let line = req.lines().next().unwrap_or("").to_string();
                requests.lock().unwrap().push(line.clone());
                let target = line.split_whitespace().take(2).collect::<Vec<_>>().join(" ");
                let (status, body) =
                    routes.iter().find(|(r, _, _)| *r == target).map(|(_, s, b)| (*s, b.clone())).unwrap_or((404, "not found".into()));
                let _ = write!(s, "HTTP/1.1 {status} X\r\ncontent-type: application/json\r\ncontent-length: {}\r\n\r\n{body}", body.len());
            }
        });
        port
    }

    #[test]
    fn udp_responder_and_http_sweep_end_to_end() {
        let requests = Arc::new(Mutex::new(Vec::new()));
        let status =
            json!({"state": "running", "version": "1.7.2", "hostname": "box", "ips": ["127.0.0.1"], "backends": ["torch"]}).to_string();
        let port = http_server(
            vec![
                ("GET /status", 200, status),
                ("GET /session", 200, json!({"state": "deployed", "id": "s-1"}).to_string()),
                ("POST /session/end?id=s-1", 200, json!({"result": "ended", "session": {"id": "s-1"}}).to_string()),
                ("POST /session/end?id=other", 409, json!({"error": "session_mismatch", "current_id": "s-1"}).to_string()),
                ("POST /session/end", 200, json!({"result": "no_session", "session": {}}).to_string()),
                ("POST /reset", 200, json!({"state": "waiting_init"}).to_string()),
            ],
            requests.clone(),
        );
        // UDP responder on the same port number (UDP and TCP ports are separate)
        let udp = UdpSocket::bind(("127.0.0.1", port)).unwrap();
        std::thread::spawn(move || {
            let mut buf = [0u8; 256];
            while let Ok((n, from)) = udp.recv_from(&mut buf) {
                let req = String::from_utf8_lossy(&buf[..n]).to_string();
                let Some(nonce) = req.strip_prefix(REQUEST_PREFIX) else { continue };
                // noise first: another nonce and another version must be ignored
                let _ = udp.send_to(&reply("0000", json!({"hostname": "stale"})), from);
                let _ = udp.send_to(&reply(nonce, json!({"nerlnet": 2, "hostname": "future"})), from);
                let _ = udp.send_to(&reply(nonce, json!({"hostname": "box", "ips": ["127.0.0.1"], "device_ip": "127.0.0.1"})), from);
            }
        });
        let opts = Options {
            timeout: Duration::from_millis(600),
            port,
            broadcast: false,
            targets: vec![Ipv4Addr::LOCALHOST],
            sweep: Sweep::Never,
            ..Options::default()
        };
        let hosts = discover(&opts).unwrap();
        assert_eq!(hosts.len(), 1, "{hosts:?}");
        assert_eq!((hosts[0].hostname.as_str(), hosts[0].ip.as_str()), ("box", "127.0.0.1"));
        assert!(hosts[0].via_udp && !hosts[0].via_http);

        // UDP and the sweep of 127.0.0.1/32 merge into one host
        let hosts = discover(&Options { sweep: Sweep::Ranges(vec!["127.0.0.1/32".into()]), ..opts.clone() }).unwrap();
        assert_eq!(hosts.len(), 1, "{hosts:?}");
        assert!(hosts[0].via_udp && hosts[0].via_http);

        // background job
        let mut job = Job::start(Options { targets: Vec::new(), sweep: Sweep::Ranges(vec!["127.0.0.1".into()]), ..opts.clone() });
        let deadline = Instant::now() + Duration::from_secs(10);
        let mut got = None;
        while got.is_none() && Instant::now() < deadline {
            got = job.poll();
            std::thread::sleep(Duration::from_millis(10));
        }
        let hosts = got.unwrap().unwrap();
        assert!(hosts[0].via_http && !hosts[0].via_udp && hosts[0].has_backend("torch"));
        assert!(!job.running() && job.poll().is_none());

        // sessions
        let t = Duration::from_secs(2);
        assert_eq!(fetch_status("127.0.0.1", port, t).unwrap().http_port, port);
        assert_eq!(get_session("127.0.0.1", port, t).unwrap()["id"], "s-1");
        assert!(matches!(end_session("127.0.0.1", port, Some("s-1"), t).unwrap(), EndResult::Ended(_)));
        assert_eq!(end_session("127.0.0.1", port, Some("other"), t).unwrap(), EndResult::Mismatch { current_id: "s-1".into() });
        assert_eq!(end_session("127.0.0.1", port, None, t).unwrap().label(), "no_session");
        assert_eq!(reset("127.0.0.1", port, t).unwrap()["state"], "waiting_init");
        assert!(requests.lock().unwrap().iter().any(|r| r.starts_with("POST /session/end?id=s-1 HTTP/1.0")));
    }

    #[test]
    fn old_nodes_are_unsupported_and_closed_ports_fail() {
        let requests = Arc::new(Mutex::new(Vec::new()));
        let port = http_server(vec![("GET /status", 200, json!({"state": "running", "version": "1.7.0"}).to_string())], requests);
        let t = Duration::from_secs(2);
        assert!(fetch_status("127.0.0.1", port, t).unwrap().legacy);
        assert!(get_session("127.0.0.1", port, t).unwrap_err().starts_with("unsupported"));
        assert_eq!(end_session("127.0.0.1", port, Some("x"), t).unwrap(), EndResult::Unsupported);
        let free = TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port();
        assert!(fetch_status("127.0.0.1", free, Duration::from_millis(300)).is_err());
    }

    /// Against a running Nerlnet node: `NERLNET_E2E_IP=127.0.0.1 cargo test -p nerl_model discovery -- --ignored`.
    #[test]
    #[ignore]
    fn e2e_against_a_real_node() {
        let ip: Ipv4Addr = std::env::var("NERLNET_E2E_IP").expect("NERLNET_E2E_IP").parse().unwrap();
        let hosts = discover(&Options { broadcast: false, targets: vec![ip], sweep: Sweep::Never, ..Options::default() }).unwrap();
        assert_eq!(hosts.len(), 1, "{hosts:?}");
        let h = &hosts[0];
        eprintln!("udp: {h:?}");
        assert!(h.via_udp && !h.hostname.is_empty() && !h.version.is_empty());
        let full = discover(&Options::default()).unwrap();
        eprintln!("broadcast + fallback: {} host(s): {:?}", full.len(), full.iter().map(|h| (h.label(), h.ip.clone())).collect::<Vec<_>>());
        assert!(full.iter().any(|x| x.hostname == h.hostname));
        let t = Duration::from_secs(10);
        let st = fetch_status(&ip.to_string(), DISCOVERY_PORT, t).unwrap();
        assert_eq!(st.hostname, h.hostname);
        let swept = discover(&Options { broadcast: false, sweep: Sweep::Ranges(vec![format!("{ip}/32")]), ..Options::default() }).unwrap();
        assert!(swept[0].via_http);
        let session = get_session(&ip.to_string(), DISCOVERY_PORT, t).unwrap();
        eprintln!("session: {session}");
        let state = session["state"].as_str().unwrap_or("").to_string();
        let r = end_session(&ip.to_string(), DISCOVERY_PORT, Some("not-the-running-one"), Duration::from_secs(130)).unwrap();
        eprintln!("end with a foreign id: {r:?}");
        if state == "deployed" {
            assert!(matches!(r, EndResult::Mismatch { .. }));
        } else {
            assert_eq!(r.label(), "no_session");
        }
        let r = end_session(&ip.to_string(), DISCOVERY_PORT, None, Duration::from_secs(130)).unwrap();
        eprintln!("end: {r:?}");
        assert!(matches!(r, EndResult::Ended(_) | EndResult::NoSession(_)));
        let after = get_session(&ip.to_string(), DISCOVERY_PORT, t).unwrap();
        assert_ne!(after["state"], "deployed");
        eprintln!("reset: {}", reset(&ip.to_string(), DISCOVERY_PORT, Duration::from_secs(30)).unwrap());
    }

    #[test]
    fn job_cancel() {
        let mut job = Job::start(Options {
            timeout: Duration::from_secs(5),
            broadcast: false,
            targets: vec![Ipv4Addr::LOCALHOST],
            sweep: Sweep::Never,
            port: 9,
            ..Options::default()
        });
        job.cancel();
        let deadline = Instant::now() + Duration::from_secs(3);
        let mut got = None;
        while got.is_none() && Instant::now() < deadline {
            got = job.poll();
            std::thread::sleep(Duration::from_millis(10));
        }
        assert_eq!(got.unwrap().unwrap_err(), "cancelled");
    }
}
