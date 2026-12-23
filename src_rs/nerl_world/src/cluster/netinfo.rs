//! IPv4 addresses of this machine (to tell which DC devices are "local").

use std::net::UdpSocket;
use std::time::Duration;

/// All IPv4 addresses of this host, loopback included. Blocking (runs
/// `ifconfig` / `ip`), so call it from a background thread.
pub fn local_ipv4s() -> Vec<String> {
    let mut ips = vec!["127.0.0.1".to_string()];
    let outputs = [
        crate::proc::run_capture("ifconfig", &[], None, Duration::from_secs(3)),
        crate::proc::run_capture("ip", &["-4", "-o", "addr"], None, Duration::from_secs(3)),
    ];
    for (_, out, _) in outputs.into_iter().flatten() {
        for ip in parse_inet_lines(&out) {
            if !ips.contains(&ip) {
                ips.push(ip);
            }
        }
    }
    if let Some(ip) = primary_ipv4() {
        if !ips.contains(&ip) {
            ips.push(ip);
        }
    }
    ips
}

/// Extract `inet a.b.c.d` addresses from `ifconfig` or `ip -4 -o addr` output.
pub fn parse_inet_lines(text: &str) -> Vec<String> {
    let mut out = Vec::new();
    for line in text.lines() {
        let mut tokens = line.split_whitespace();
        while let Some(t) = tokens.next() {
            if t == "inet" {
                if let Some(addr) = tokens.next() {
                    let addr = addr.trim_start_matches("addr:");
                    let ip = addr.split('/').next().unwrap_or(addr);
                    if ip.parse::<std::net::Ipv4Addr>().is_ok() && !out.iter().any(|x| x == ip) {
                        out.push(ip.to_string());
                    }
                }
            }
        }
    }
    out
}

/// The address used for the default route (no packet is sent).
pub fn primary_ipv4() -> Option<String> {
    let sock = UdpSocket::bind("0.0.0.0:0").ok()?;
    sock.connect("10.255.255.255:1").ok()?;
    let ip = sock.local_addr().ok()?.ip().to_string();
    (ip != "0.0.0.0").then_some(ip)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_ifconfig_and_ip_output() {
        let ifconfig = "en0: flags=8863<UP>\n\tinet 192.168.1.20 netmask 0xffffff00 broadcast 192.168.1.255\n\tinet6 fe80::1\nlo0:\n\tinet 127.0.0.1 netmask 0xff000000";
        assert_eq!(
            parse_inet_lines(ifconfig),
            vec!["192.168.1.20", "127.0.0.1"]
        );
        let ip = "2: eth0    inet 10.0.0.5/24 brd 10.0.0.255 scope global eth0\\       valid_lft forever";
        assert_eq!(parse_inet_lines(ip), vec!["10.0.0.5"]);
        assert_eq!(
            parse_inet_lines("inet addr:172.16.0.2  Bcast:172.16.255.255"),
            vec!["172.16.0.2"]
        );
    }

    #[test]
    fn local_list_contains_loopback() {
        assert!(local_ipv4s().contains(&"127.0.0.1".to_string()));
    }
}
