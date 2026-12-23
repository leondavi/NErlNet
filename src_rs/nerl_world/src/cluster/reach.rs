//! Reachability checks: ICMP ping (system `ping`) and TCP connects to the
//! Nerlnet init port and to every entity port configured for a device.

use std::net::{SocketAddr, TcpStream, ToSocketAddrs};
use std::time::{Duration, Instant};

/// True if a TCP connection to `ip:port` succeeds within `timeout`.
pub fn tcp_open(ip: &str, port: u16, timeout: Duration) -> bool {
    let Ok(mut addrs) = (ip, port).to_socket_addrs() else {
        return false;
    };
    addrs.any(|a: SocketAddr| TcpStream::connect_timeout(&a, timeout).is_ok())
}

/// True if a new listener could take local `port` now: nothing accepts on
/// 127.0.0.1 and a plain bind to 0.0.0.0 succeeds. The bind is done without
/// `SO_REUSEADDR` – like NerlnetRun.sh's start check – so sockets of a
/// stopped node lingering in TIME_WAIT still count as busy.
pub fn local_port_free(port: u16) -> bool {
    if tcp_open("127.0.0.1", port, Duration::from_millis(300)) {
        return false;
    }
    bind_without_reuse(port)
}

fn bind_without_reuse(port: u16) -> bool {
    // SAFETY: plain socket/bind/close on a socket owned by this function;
    // the sockaddr is fully initialised before the call.
    unsafe {
        let fd = libc::socket(libc::AF_INET, libc::SOCK_STREAM, 0);
        if fd < 0 {
            return false;
        }
        let mut addr: libc::sockaddr_in = std::mem::zeroed();
        #[cfg(any(target_os = "macos", target_os = "ios", target_os = "freebsd"))]
        {
            addr.sin_len = std::mem::size_of::<libc::sockaddr_in>() as u8;
        }
        addr.sin_family = libc::AF_INET as libc::sa_family_t;
        addr.sin_port = port.to_be();
        addr.sin_addr = libc::in_addr { s_addr: 0 };
        let ok = libc::bind(
            fd,
            &addr as *const libc::sockaddr_in as *const libc::sockaddr,
            std::mem::size_of::<libc::sockaddr_in>() as libc::socklen_t,
        ) == 0;
        libc::close(fd);
        ok
    }
}

/// One probed port.
#[derive(Clone, Debug, PartialEq)]
pub struct PortProbe {
    pub entity: String,
    pub port: u16,
    pub open: bool,
}

/// Result of checking one device.
#[derive(Clone, Debug, PartialEq)]
pub struct ReachReport {
    /// `None` when ping is unavailable.
    pub ping: Option<bool>,
    pub ping_ms: Option<f64>,
    /// Nerlnet initiator listening (NerlnetRun.sh started and waiting for configs).
    pub init_open: bool,
    /// Entity ports (open once the configs were received).
    pub ports: Vec<PortProbe>,
    pub checked_at: Instant,
}

impl ReachReport {
    pub fn open_ports(&self) -> usize {
        self.ports.iter().filter(|p| p.open).count()
    }
}

/// Ping once (macOS and Linux flags differ for the timeout).
pub fn ping(ip: &str) -> Option<(bool, Option<f64>)> {
    let args: Vec<&str> = if cfg!(target_os = "macos") {
        vec!["-c", "1", "-t", "2", ip]
    } else {
        vec!["-c", "1", "-W", "2", ip]
    };
    let (code, out, _) = crate::proc::run_capture("ping", &args, None, Duration::from_secs(4))?;
    let ms = out
        .split("time=")
        .nth(1)
        .and_then(|t| t.split_whitespace().next())
        .and_then(|t| t.parse::<f64>().ok());
    Some((code == 0, ms))
}

/// Check a device: ping, init port, and the given (entity, port) pairs. Blocking.
pub fn check_device(ip: &str, entity_ports: &[(String, u16)]) -> ReachReport {
    let timeout = Duration::from_millis(800);
    let (ping, ping_ms) = match ping(ip) {
        Some((ok, ms)) => (Some(ok), ms),
        None => (None, None),
    };
    let init_open = tcp_open(ip, crate::paths::NERLNET_INIT_PORT, timeout);
    let ports = entity_ports
        .iter()
        .map(|(entity, port)| PortProbe {
            entity: entity.clone(),
            port: *port,
            open: tcp_open(ip, *port, timeout),
        })
        .collect();
    ReachReport {
        ping,
        ping_ms,
        init_open,
        ports,
        checked_at: Instant::now(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::net::TcpListener;

    #[test]
    fn tcp_probe_detects_listener() {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        assert!(tcp_open("127.0.0.1", port, Duration::from_millis(500)));
        drop(l);
        assert!(!tcp_open("not an ip", 80, Duration::from_millis(100)));
    }

    #[test]
    fn check_device_reports_ports() {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        let r = check_device("127.0.0.1", &[("r1".into(), port)]);
        assert_eq!(r.open_ports(), 1);
    }

    #[test]
    fn port_free_sees_listeners_and_lingering_connections() {
        let l = TcpListener::bind("0.0.0.0:0").unwrap();
        let port = l.local_addr().unwrap().port();
        assert!(!local_port_free(port), "a listener holds the port");
        drop(l);
        // The server side closes an accepted connection first: its socket
        // stays in TIME_WAIT on `port` after the listener is gone. (A fresh
        // listener: the probe above left a connection in the old backlog.)
        let l = TcpListener::bind("0.0.0.0:0").unwrap();
        let port = l.local_addr().unwrap().port();
        let client = TcpStream::connect(("127.0.0.1", port)).unwrap();
        let (server, _) = l.accept().unwrap();
        drop(l);
        drop(server);
        std::thread::sleep(Duration::from_millis(100));
        drop(client);
        std::thread::sleep(Duration::from_millis(100));
        assert!(
            !local_port_free(port),
            "TIME_WAIT still blocks a plain bind"
        );
        // A port nobody used is free.
        let spare = TcpListener::bind("0.0.0.0:0").unwrap();
        let free = spare.local_addr().unwrap().port();
        drop(spare);
        assert!(local_port_free(free));
    }
}
