//! LAN scanner (the NerlPlanner "Pinger"): pings every host of a CIDR range
//! from a pool of background threads. Non-blocking and cancellable.

use std::net::{Ipv4Addr, UdpSocket};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

const THREADS: usize = 48;
const MAX_HOSTS: u32 = 4094; // up to a /20

pub struct Scanner {
    pub total: usize,
    done: Arc<AtomicUsize>,
    found: Arc<Mutex<Vec<Ipv4Addr>>>,
    cancel: Arc<AtomicBool>,
}

/// This host's LAN address (no packet is sent).
pub fn local_ip() -> Option<Ipv4Addr> {
    let s = UdpSocket::bind("0.0.0.0:0").ok()?;
    s.connect("8.8.8.8:80").ok()?;
    match s.local_addr().ok()?.ip() {
        std::net::IpAddr::V4(v4) => Some(v4),
        _ => None,
    }
}

/// Default range: the local /24.
pub fn default_cidr() -> String {
    let ip = local_ip().unwrap_or(Ipv4Addr::new(192, 168, 1, 1)).octets();
    format!("{}.{}.{}.0/24", ip[0], ip[1], ip[2])
}

fn parse_cidr(cidr: &str) -> Result<Vec<Ipv4Addr>, String> {
    let (ip, bits) = cidr.trim().split_once('/').ok_or("expected a.b.c.d/nn")?;
    let ip: Ipv4Addr = ip.trim().parse().map_err(|_| format!("invalid address '{ip}'"))?;
    let bits: u32 = bits.trim().parse().map_err(|_| format!("invalid prefix '{bits}'"))?;
    if !(20..=32).contains(&bits) {
        return Err("prefix must be between /20 and /32".into());
    }
    let mask = if bits == 0 { 0 } else { u32::MAX << (32 - bits) };
    let net = u32::from(ip) & mask;
    let size = 1u32 << (32 - bits);
    let hosts: Vec<Ipv4Addr> = if size <= 2 {
        (0..size).map(|i| Ipv4Addr::from(net + i)).collect()
    } else {
        (1..size - 1).take(MAX_HOSTS as usize).map(|i| Ipv4Addr::from(net + i)).collect()
    };
    Ok(hosts)
}

fn ping(ip: Ipv4Addr) -> bool {
    let mut cmd = Command::new("ping");
    if cfg!(target_os = "macos") {
        cmd.args(["-c", "1", "-W", "700", &ip.to_string()]);
    } else {
        cmd.args(["-c", "1", "-W", "1", &ip.to_string()]);
    }
    cmd.stdout(Stdio::null()).stderr(Stdio::null()).status().map(|s| s.success()).unwrap_or(false)
}

impl Scanner {
    pub fn start(cidr: &str) -> Result<Scanner, String> {
        let hosts = Arc::new(parse_cidr(cidr)?);
        let s = Scanner {
            total: hosts.len(),
            done: Arc::new(AtomicUsize::new(0)),
            found: Arc::new(Mutex::new(Vec::new())),
            cancel: Arc::new(AtomicBool::new(false)),
        };
        let next = Arc::new(AtomicUsize::new(0));
        for _ in 0..THREADS.min(hosts.len().max(1)) {
            let (hosts, next, done, found, cancel) = (hosts.clone(), next.clone(), s.done.clone(), s.found.clone(), s.cancel.clone());
            std::thread::spawn(move || loop {
                if cancel.load(Ordering::Relaxed) {
                    break;
                }
                let i = next.fetch_add(1, Ordering::Relaxed);
                let Some(ip) = hosts.get(i).copied() else { break };
                if ping(ip) {
                    if let Ok(mut f) = found.lock() {
                        f.push(ip);
                        f.sort();
                    }
                }
                done.fetch_add(1, Ordering::Relaxed);
            });
        }
        Ok(s)
    }

    pub fn progress(&self) -> f32 {
        if self.total == 0 {
            1.0
        } else {
            self.done.load(Ordering::Relaxed) as f32 / self.total as f32
        }
    }

    pub fn finished(&self) -> bool {
        self.cancel.load(Ordering::Relaxed) || self.done.load(Ordering::Relaxed) >= self.total
    }

    pub fn found(&self) -> Vec<Ipv4Addr> {
        self.found.lock().map(|f| f.clone()).unwrap_or_default()
    }

    pub fn cancel(&self) {
        self.cancel.store(true, Ordering::Relaxed);
    }
}

impl Drop for Scanner {
    fn drop(&mut self) {
        self.cancel();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cidr() {
        assert_eq!(parse_cidr("10.0.0.7/30").unwrap().len(), 2);
        assert_eq!(parse_cidr("192.168.1.0/24").unwrap().len(), 254);
        assert!(parse_cidr("10.0.0.0/8").is_err());
        assert!(parse_cidr("nope").is_err());
    }
}
