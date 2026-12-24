//! Network probes used by the Monitor: TCP connects, a minimal HTTP/1.0
//! client with hard timeouts, and the initiator's `GET /status` document
//! (`{"state": "waiting_init|deploying|running|resetting", "version", "lastError"?}`).

use serde::Deserialize;
use std::io::{Read, Write};
use std::net::{TcpStream, ToSocketAddrs};
use std::time::{Duration, Instant};

/// State reported by the initiator (`GET http://<device>:8484/status`).
#[derive(Clone, Debug, Default, PartialEq, Deserialize)]
pub struct InitStatus {
    /// "waiting_init", "running" or "resetting".
    #[serde(default)]
    pub state: String,
    #[serde(default)]
    pub version: String,
    /// Last deployment/runtime error reported by the initiator (any JSON shape).
    #[serde(default, rename = "lastError")]
    pub last_error: Option<serde_json::Value>,
    /// Nerlnet 1.7.2+: the session object (`id`, `state`, `name`, `started_at`, ...).
    #[serde(default)]
    pub session: Option<serde_json::Value>,
    /// Nerlnet 1.7.2+: host name of the device (absent before 1.7.2).
    #[serde(default)]
    pub hostname: Option<String>,
    /// Nerlnet 1.7.2+: worker backends whose NIF is loaded (`torch`, `onnx`).
    #[serde(default)]
    pub backends: Vec<String>,
}

impl InitStatus {
    /// The session reported by the device; `None` before Nerlnet 1.7.2.
    pub fn session_info(&self) -> Option<nerl_model::discovery::SessionInfo> {
        self.session
            .as_ref()
            .and_then(nerl_model::discovery::SessionInfo::from_value)
    }

    /// The device supports sessions (`/session/end`): Nerlnet 1.7.2 or later.
    pub fn supports_sessions(&self) -> bool {
        self.session.as_ref().is_some_and(|s| s.is_object())
    }

    /// `lastError` as display text (strings verbatim, other JSON compact).
    pub fn last_error_text(&self) -> Option<String> {
        match self.last_error.as_ref()? {
            serde_json::Value::Null => None,
            serde_json::Value::String(s) if s.is_empty() => None,
            serde_json::Value::String(s) => Some(s.clone()),
            other => Some(other.to_string()),
        }
    }
}

/// A parsed HTTP response.
#[derive(Clone, Debug, PartialEq)]
pub struct HttpResponse {
    pub status: u16,
    pub body: String,
}

fn connect(ip: &str, port: u16, timeout: Duration) -> std::io::Result<TcpStream> {
    let addr = (ip, port)
        .to_socket_addrs()?
        .next()
        .ok_or_else(|| std::io::Error::other("no address"))?;
    let s = TcpStream::connect_timeout(&addr, timeout)?;
    s.set_read_timeout(Some(timeout))?;
    s.set_write_timeout(Some(timeout))?;
    Ok(s)
}

/// TCP connect latency in milliseconds, `None` when closed / unreachable.
pub fn tcp_latency_ms(ip: &str, port: u16, timeout: Duration) -> Option<f64> {
    let start = Instant::now();
    connect(ip, port, timeout)
        .ok()
        .map(|_| start.elapsed().as_secs_f64() * 1000.0)
}

/// Send one HTTP/1.0 request and read the whole response (bounded to 1 MiB).
pub fn http(
    ip: &str,
    port: u16,
    method: &str,
    path: &str,
    body: &str,
    timeout: Duration,
) -> Result<HttpResponse, String> {
    let mut s = connect(ip, port, timeout).map_err(|e| format!("connect {ip}:{port}: {e}"))?;
    // POST carries the cluster token when one is configured (never logged)
    let token = nerl_model::discovery::token_header_line(method);
    let req = format!(
        "{method} {path} HTTP/1.0\r\nHost: {ip}:{port}\r\nUser-Agent: NerlWorld\r\nContent-Type: text/plain\r\nContent-Length: {}\r\n{token}Connection: close\r\n\r\n{body}",
        body.len()
    );
    s.write_all(req.as_bytes())
        .map_err(|e| format!("write: {e}"))?;
    let mut buf = Vec::new();
    s.take(1 << 20)
        .read_to_end(&mut buf)
        .map_err(|e| format!("read: {e}"))?;
    parse_http(&String::from_utf8_lossy(&buf))
}

/// Parse a raw HTTP response.
pub fn parse_http(raw: &str) -> Result<HttpResponse, String> {
    let (head, body) = raw
        .split_once("\r\n\r\n")
        .or_else(|| raw.split_once("\n\n"))
        .unwrap_or((raw, ""));
    let status_line = head.lines().next().ok_or("empty response")?;
    let mut parts = status_line.split_whitespace();
    let proto = parts.next().unwrap_or("");
    if !proto.starts_with("HTTP/") {
        return Err(format!("not an HTTP response: {status_line}"));
    }
    let status = parts
        .next()
        .and_then(|c| c.parse().ok())
        .ok_or_else(|| format!("bad status line: {status_line}"))?;
    Ok(HttpResponse {
        status,
        body: body.to_string(),
    })
}

/// Parse the `/status` JSON body; `None` when it is not the expected document.
pub fn parse_status(body: &str) -> Option<InitStatus> {
    let s: InitStatus = serde_json::from_str(body.trim()).ok()?;
    (!s.state.is_empty()).then_some(s)
}

/// Query the initiator status. `Ok(None)` = the endpoint exists but is not
/// implemented by this Nerlnet version (404 / not JSON).
pub fn init_status(ip: &str, timeout: Duration) -> Result<Option<InitStatus>, String> {
    let r = http(
        ip,
        crate::paths::NERLNET_INIT_PORT,
        "GET",
        "/status",
        "",
        timeout,
    )?;
    if r.status != 200 {
        return Ok(None);
    }
    Ok(parse_status(&r.body))
}

/// Ask a device to reset (`POST /reset` on the initiator).
pub fn reset_device(ip: &str, timeout: Duration) -> Result<String, String> {
    reset_device_at(ip, crate::paths::NERLNET_INIT_PORT, timeout)
}

fn reset_device_at(ip: &str, port: u16, timeout: Duration) -> Result<String, String> {
    let r = http(ip, port, "POST", "/reset", "reset", timeout)?;
    match r.status {
        200..=299 => Ok(format!("reset accepted ({})", r.status)),
        404 | 405 => {
            Err("this Nerlnet version has no /reset endpoint – restart the daemon instead".into())
        }
        s @ (401 | 403) => Err(nerl_model::discovery::access_error(s)
            .unwrap_or_default()
            .to_string()),
        s => Err(format!("reset refused with HTTP {s}: {}", r.body.trim())),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::net::TcpListener;

    /// A device with access control answers 401 without the cluster token.
    #[test]
    fn reset_reports_a_missing_cluster_token() {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        std::thread::spawn(move || {
            if let Some(Ok(mut s)) = l.incoming().next() {
                let mut buf = [0u8; 2048];
                let _ = s.read(&mut buf);
                let body = r#"{"error":"token_required"}"#;
                let _ = write!(
                    s,
                    "HTTP/1.1 401 Unauthorized\r\nContent-Length: {}\r\n\r\n{body}",
                    body.len()
                );
            }
        });
        let e = reset_device_at("127.0.0.1", port, Duration::from_secs(3)).unwrap_err();
        assert!(e.contains("cluster token"), "{e}");
    }

    #[test]
    fn parses_http_and_status() {
        let r = parse_http("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n{\"state\":\"waiting_init\",\"version\":\"1.7.0\"}").unwrap();
        assert_eq!(r.status, 200);
        assert_eq!(
            parse_status(&r.body),
            Some(InitStatus {
                state: "waiting_init".into(),
                version: "1.7.0".into(),
                ..Default::default()
            })
        );
        for state in ["waiting_init", "deploying", "running", "resetting"] {
            assert_eq!(
                parse_status(&format!("{{\"state\":\"{state}\",\"version\":\"1.7.0\"}}"))
                    .unwrap()
                    .state,
                state
            );
        }
        let failed = parse_status(r#"{"state":"waiting_init","version":"1.7.0","lastError":"deploy failed: port 8081 in use"}"#).unwrap();
        assert_eq!(
            failed.last_error_text().as_deref(),
            Some("deploy failed: port 8081 in use")
        );
        let structured = parse_status(
            r#"{"state":"waiting_init","version":"1.7.0","lastError":{"reason":"badarg"}}"#,
        )
        .unwrap();
        assert_eq!(
            structured.last_error_text().as_deref(),
            Some(r#"{"reason":"badarg"}"#)
        );
        assert_eq!(parse_status("<html>404</html>"), None);
        assert_eq!(parse_status("{}"), None);
        assert!(parse_http("garbage").is_err());
        assert_eq!(
            parse_http("HTTP/1.0 404 Not Found\n\nnope").unwrap().status,
            404
        );
    }

    #[test]
    fn talks_to_a_local_http_server() {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        std::thread::spawn(move || {
            if let Ok((mut s, _)) = l.accept() {
                let mut buf = [0u8; 512];
                let _ = s.read(&mut buf);
                let req = String::from_utf8_lossy(&buf);
                assert!(req.starts_with("GET /status HTTP/1.0"));
                let _ = s.write_all(
                    b"HTTP/1.0 200 OK\r\n\r\n{\"state\":\"running\",\"version\":\"1.7.0\"}",
                );
            }
        });
        let r = http(
            "127.0.0.1",
            port,
            "GET",
            "/status",
            "",
            Duration::from_secs(2),
        )
        .unwrap();
        assert_eq!(parse_status(&r.body).unwrap().state, "running");
    }
}
