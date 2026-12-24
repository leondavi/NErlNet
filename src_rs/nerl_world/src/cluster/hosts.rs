//! Discovered Nerlnet hosts, the device → host mapping used for runs, and
//! session control (`/session/end`, `/reset`) of the cluster's devices.
//!
//! Discovery itself is `nerl_model::discovery` (UDP protocol v1 with the TCP
//! `/status` sweep as fallback). The mapping (`nerlworld.json` `host_map`)
//! only ever changes the run's copy of the DC, never the user's file.

use indexmap::IndexMap;
use nerl_model::discovery::{self, EndResult, Host, SessionInfo};
use nerl_model::DistributedConfig;
use std::collections::HashSet;
use std::time::{Duration, Instant};

/// Timeout of `/session/end` (the teardown of a large deployment takes a while).
pub const END_TIMEOUT: Duration = Duration::from_secs(130);
/// Timeout of `/reset`.
pub const RESET_TIMEOUT: Duration = Duration::from_secs(30);

/// Replace the IPv4 of mapped devices; returns one note per changed device.
pub fn apply_host_map(dc: &mut DistributedConfig, map: &IndexMap<String, String>) -> Vec<String> {
    let mut notes = Vec::new();
    for d in &mut dc.devices {
        let Some(ip) = map.get(&d.name).map(|s| s.trim()) else {
            continue;
        };
        if ip.is_empty() || ip == d.ipv4.trim() || !nerl_model::validate::valid_ipv4(ip) {
            continue;
        }
        notes.push(format!("device {} uses {ip} (DC file: {})", d.name, d.ipv4));
        d.ipv4 = ip.to_string();
    }
    notes
}

/// Index of the host answering `ip`.
pub fn host_for_ip(hosts: &[Host], ip: &str) -> Option<usize> {
    hosts.iter().position(|h| h.answers_ip(ip))
}

/// State of the "Discover & map" panel.
#[derive(Default)]
pub struct DiscoveryState {
    pub job: Option<discovery::Job>,
    pub hosts: Vec<Host>,
    pub error: Option<String>,
    pub finished_at: Option<Instant>,
    /// Also sweep the local /24 over TCP (not only when UDP found nothing).
    pub sweep: bool,
    /// Extra addresses / CIDRs to ask (comma separated), for other subnets.
    pub extra: String,
}

impl DiscoveryState {
    pub fn running(&self) -> bool {
        self.job.as_ref().is_some_and(discovery::Job::running)
    }

    /// Start a discovery in the background (`notify` wakes the UI).
    pub fn start(&mut self, notify: impl FnOnce() + Send + 'static) {
        if self.running() {
            return;
        }
        let mut opts = discovery::Options::default();
        let mut ranges = Vec::new();
        for part in self
            .extra
            .split([',', ' '])
            .map(str::trim)
            .filter(|p| !p.is_empty())
        {
            match part.parse::<std::net::Ipv4Addr>() {
                Ok(ip) => opts.targets.push(ip),
                Err(_) => ranges.push(part.to_string()),
            }
        }
        opts.sweep = if !ranges.is_empty() {
            if self.sweep {
                ranges.extend(discovery::auto_sweep_cidrs(&discovery::local_interfaces()));
            }
            discovery::Sweep::Ranges(ranges)
        } else if self.sweep {
            discovery::Sweep::Always
        } else {
            discovery::Sweep::Auto
        };
        self.error = None;
        self.job = Some(discovery::Job::start_with(opts, notify));
    }

    /// Collect a finished discovery; `true` when it just finished.
    pub fn poll(&mut self) -> bool {
        let Some(job) = &mut self.job else {
            return false;
        };
        let Some(r) = job.poll() else {
            return false;
        };
        self.job = None;
        self.finished_at = Some(Instant::now());
        match r {
            Ok(h) => self.hosts = h,
            Err(e) => self.error = Some(e),
        }
        true
    }
}

/// Session state of one device as NerlWorld sees it.
#[derive(Clone, Debug, PartialEq)]
pub enum SessionView {
    /// Not probed yet or unreachable.
    Unknown,
    /// Nerlnet before 1.7.2: no sessions.
    Unsupported,
    /// No session runs.
    Idle,
    /// A session runs; `ours` when NerlWorld started it.
    Active { info: SessionInfo, ours: bool },
}

impl SessionView {
    pub fn of(
        status: Option<&crate::monitor::probe::InitStatus>,
        ours: &HashSet<String>,
    ) -> SessionView {
        let Some(s) = status else {
            return SessionView::Unknown;
        };
        if !s.supports_sessions() {
            return SessionView::Unsupported;
        }
        match s.session_info() {
            Some(info) if info.active() => {
                let ours = ours.contains(&info.id);
                SessionView::Active { info, ours }
            }
            _ => SessionView::Idle,
        }
    }

    pub fn label(&self) -> String {
        match self {
            SessionView::Unknown => "session unknown".into(),
            SessionView::Unsupported => "sessions unsupported".into(),
            SessionView::Idle => "no session".into(),
            SessionView::Active { info, ours: true } => format!("session {}", info.short()),
            SessionView::Active { info, ours: false } => format!("other session {}", info.short()),
        }
    }

    pub fn id(&self) -> Option<&str> {
        match self {
            SessionView::Active { info, .. } => Some(info.id.as_str()),
            _ => None,
        }
    }
}

/// What ending (or resetting) the session did on one device.
#[derive(Clone, Debug, PartialEq)]
pub enum DeviceOutcome {
    Ended,
    NoSession,
    /// Another session runs there (left running): its id.
    Mismatch(String),
    /// Nerlnet before 1.7.2.
    Unsupported,
    Reset,
    Failed(String),
}

impl DeviceOutcome {
    pub fn ok(&self) -> bool {
        matches!(
            self,
            DeviceOutcome::Ended | DeviceOutcome::NoSession | DeviceOutcome::Reset
        )
    }

    /// A few words for a badge (`ended`, `mismatch`, ...).
    pub fn short(&self) -> &'static str {
        match self {
            DeviceOutcome::Ended => "ended",
            DeviceOutcome::NoSession => "no session",
            DeviceOutcome::Mismatch(_) => "other session",
            DeviceOutcome::Unsupported => "unsupported",
            DeviceOutcome::Reset => "reset",
            DeviceOutcome::Failed(_) => "failed",
        }
    }

    pub fn text(&self) -> String {
        match self {
            DeviceOutcome::Ended => "session ended".into(),
            DeviceOutcome::NoSession => "no session to end".into(),
            DeviceOutcome::Mismatch(id) => format!("runs another session ({id}), left running"),
            DeviceOutcome::Unsupported => {
                "unsupported (Nerlnet before 1.7.2: restart the daemon instead)".into()
            }
            DeviceOutcome::Reset => "reset".into(),
            DeviceOutcome::Failed(e) => e.clone(),
        }
    }
}

/// One device's answer.
#[derive(Clone, Debug, PartialEq)]
pub struct DeviceReport {
    pub device: String,
    pub ip: String,
    pub outcome: DeviceOutcome,
}

/// What a session action was.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SessionAction {
    End,
    Reset,
}

impl SessionAction {
    pub fn label(self) -> &'static str {
        match self {
            SessionAction::End => "End session",
            SessionAction::Reset => "Reset",
        }
    }
}

/// A device to act on: (name, ip, session id guard).
pub type Target = (String, String, Option<String>);

/// `POST /session/end?id=` (or `/reset`) on every distinct IP, concurrently.
/// Devices sharing an IP (several devices of one machine) are asked once.
pub fn act(action: SessionAction, targets: Vec<Target>, port: u16) -> Vec<DeviceReport> {
    let mut first_of_ip: Vec<(String, String, Option<String>)> = Vec::new();
    for t in &targets {
        if !first_of_ip.iter().any(|f| f.1 == t.1) {
            first_of_ip.push(t.clone());
        }
    }
    let answers: Vec<(String, DeviceOutcome)> = std::thread::scope(|s| {
        let handles: Vec<_> = first_of_ip
            .iter()
            .map(|(_, ip, id)| {
                s.spawn(move || {
                    let outcome = match action {
                        SessionAction::End => {
                            match discovery::end_session(ip, port, id.as_deref(), END_TIMEOUT) {
                                Ok(EndResult::Ended(_)) => DeviceOutcome::Ended,
                                Ok(EndResult::NoSession(_)) => DeviceOutcome::NoSession,
                                Ok(EndResult::Mismatch { current_id }) => {
                                    DeviceOutcome::Mismatch(current_id)
                                }
                                Ok(EndResult::Unsupported) => DeviceOutcome::Unsupported,
                                Err(e) => DeviceOutcome::Failed(e),
                            }
                        }
                        SessionAction::Reset => match discovery::reset(ip, port, RESET_TIMEOUT) {
                            Ok(_) => DeviceOutcome::Reset,
                            Err(e) => DeviceOutcome::Failed(e),
                        },
                    };
                    (ip.clone(), outcome)
                })
            })
            .collect();
        handles.into_iter().filter_map(|h| h.join().ok()).collect()
    });
    targets
        .into_iter()
        .map(|(device, ip, _)| {
            let outcome = answers
                .iter()
                .find(|(a, _)| *a == ip)
                .map(|(_, o)| o.clone())
                .unwrap_or_else(|| DeviceOutcome::Failed("no answer".into()));
            DeviceReport {
                device,
                ip,
                outcome,
            }
        })
        .collect()
}

/// One line summarising a session action.
pub fn summary(action: SessionAction, reports: &[DeviceReport]) -> String {
    let ok = reports.iter().filter(|r| r.outcome.ok()).count();
    let failed: Vec<String> = reports
        .iter()
        .filter(|r| !r.outcome.ok())
        .map(|r| format!("{}: {}", r.device, r.outcome.text()))
        .collect();
    if failed.is_empty() {
        format!(
            "{}: done on {ok} of {} devices",
            action.label(),
            reports.len()
        )
    } else {
        format!(
            "{}: done on {ok} of {} devices · {}",
            action.label(),
            reports.len(),
            failed.join(" · ")
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::monitor::probe::InitStatus;
    use std::io::{Read, Write};

    #[test]
    fn host_map_changes_only_the_copy() {
        let mut dc = DistributedConfig::new_default();
        let name = dc.devices[0].name.clone();
        let before = dc.devices[0].ipv4.clone();
        let mut map = IndexMap::new();
        map.insert(name.clone(), "10.1.2.3".to_string());
        map.insert("ghost".to_string(), "10.9.9.9".to_string());
        let mut copy = dc.clone();
        let notes = apply_host_map(&mut copy, &map);
        assert_eq!(copy.devices[0].ipv4, "10.1.2.3");
        assert_eq!(dc.devices[0].ipv4, before);
        assert_eq!(notes.len(), 1);
        map.insert(name, "not an ip".into());
        assert!(apply_host_map(&mut dc, &map).is_empty());
    }

    #[test]
    fn session_view_of_status() {
        let ours: HashSet<String> = ["s-1".to_string()].into_iter().collect();
        assert_eq!(SessionView::of(None, &ours), SessionView::Unknown);
        let old = InitStatus {
            state: "running".into(),
            version: "1.7.0".into(),
            ..Default::default()
        };
        assert_eq!(SessionView::of(Some(&old), &ours), SessionView::Unsupported);
        let mk = |v: serde_json::Value| InitStatus {
            state: "running".into(),
            session: Some(v),
            ..Default::default()
        };
        assert_eq!(
            SessionView::of(Some(&mk(serde_json::json!({"state": "no_session"}))), &ours),
            SessionView::Idle
        );
        let v = SessionView::of(
            Some(&mk(serde_json::json!({"state": "deployed", "id": "s-1"}))),
            &ours,
        );
        assert!(matches!(v, SessionView::Active { ours: true, .. }));
        assert_eq!(v.id(), Some("s-1"));
        let v = SessionView::of(
            Some(&mk(
                serde_json::json!({"state": "deployed", "id": "x", "name": "mnist"}),
            )),
            &ours,
        );
        assert_eq!(v.label(), "other session x (mnist)");
    }

    /// End and reset against a local initiator answering 200 / 409 / 404.
    #[test]
    fn act_reports_every_device() {
        let l = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        std::thread::spawn(move || {
            for mut s in l.incoming().flatten() {
                let mut buf = [0u8; 1024];
                let n = s.read(&mut buf).unwrap_or(0);
                let line = String::from_utf8_lossy(&buf[..n])
                    .lines()
                    .next()
                    .unwrap_or("")
                    .to_string();
                let (status, body) = if line.starts_with("POST /session/end?id=mine ") {
                    (200, r#"{"result":"ended","session":{}}"#)
                } else if line.starts_with("POST /session/end?id=") {
                    (409, r#"{"error":"session_mismatch","current_id":"mine"}"#)
                } else if line.starts_with("POST /reset ") {
                    (200, r#"{"state":"waiting_init"}"#)
                } else {
                    (404, "nope")
                };
                let _ = write!(
                    s,
                    "HTTP/1.1 {status} X\r\ncontent-length: {}\r\n\r\n{body}",
                    body.len()
                );
            }
        });
        let r = act(
            SessionAction::End,
            vec![("pc1".into(), "127.0.0.1".into(), Some("mine".into()))],
            port,
        );
        assert_eq!(r[0].outcome, DeviceOutcome::Ended);
        let r = act(
            SessionAction::End,
            vec![
                ("pc1".into(), "127.0.0.1".into(), Some("old".into())),
                ("pc2".into(), "127.0.0.1".into(), None),
            ],
            port,
        );
        assert_eq!(
            r.len(),
            2,
            "devices sharing an IP are asked once, both reported"
        );
        assert_eq!(r[1].outcome, DeviceOutcome::Mismatch("mine".into()));
        assert!(summary(SessionAction::End, &r).contains("runs another session (mine)"));
        let r = act(
            SessionAction::End,
            vec![("pc1".into(), "127.0.0.1".into(), None)],
            port,
        );
        assert_eq!(r[0].outcome, DeviceOutcome::Unsupported);
        let r = act(
            SessionAction::Reset,
            vec![("pc1".into(), "127.0.0.1".into(), None)],
            port,
        );
        assert_eq!(r[0].outcome, DeviceOutcome::Reset);
        assert_eq!(
            summary(SessionAction::Reset, &r),
            "Reset: done on 1 of 1 devices"
        );
    }
}
