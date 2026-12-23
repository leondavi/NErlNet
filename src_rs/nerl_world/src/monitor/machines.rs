//! Per-machine status rows for the Machines panel: reachability state with
//! reasons, latency p50 over the last probes, ports open vs expected, the
//! initiator's `/status` and when the machine was last seen.

use super::{Health, MonitorState};
use crate::results::fl::percentile;
use std::time::Duration;

/// Probes used for the latency p50.
pub const LATENCY_WINDOW: usize = 20;
/// p50 latency above this marks a machine as degraded.
pub const HIGH_LATENCY_MS: f64 = 250.0;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MachineState {
    Reachable,
    Degraded,
    Unreachable,
    Unknown,
}

impl MachineState {
    pub fn label(self) -> &'static str {
        match self {
            MachineState::Reachable => "reachable",
            MachineState::Degraded => "degraded",
            MachineState::Unreachable => "unreachable",
            MachineState::Unknown => "unknown",
        }
    }
}

/// One row of the Machines panel.
#[derive(Clone, Debug, PartialEq)]
pub struct MachineRow {
    pub name: String,
    pub ip: String,
    pub entities: Vec<String>,
    pub state: MachineState,
    pub reasons: Vec<String>,
    pub latency_p50: Option<f64>,
    pub latency: Vec<f64>,
    pub last_seen: Option<Duration>,
    pub init_state: Option<String>,
    pub version: Option<String>,
    pub last_error: Option<String>,
    pub ports_open: usize,
    pub ports_expected: usize,
}

/// Classify a machine from its probe facts.
pub fn classify(
    health: Health,
    init_open: bool,
    ports_open: usize,
    ports_expected: usize,
    p50: Option<f64>,
    waiting: bool,
) -> (MachineState, Vec<String>) {
    if health == Health::Unknown {
        return (MachineState::Unknown, vec!["not probed yet".into()]);
    }
    if !init_open && ports_open == 0 {
        return (
            MachineState::Unreachable,
            vec!["initiator port 8484 and all entity ports closed".into()],
        );
    }
    let mut reasons = Vec::new();
    if !init_open {
        reasons.push("initiator port 8484 closed".into());
    }
    // While Nerlnet waits for its configs the entity ports are legitimately closed.
    if !waiting && ports_open < ports_expected {
        reasons.push(format!(
            "{} of {ports_expected} entity ports closed",
            ports_expected - ports_open
        ));
    }
    if let Some(l) = p50 {
        if l > HIGH_LATENCY_MS {
            reasons.push(format!("high latency (p50 {l:.0} ms)"));
        }
    }
    if reasons.is_empty() {
        (MachineState::Reachable, Vec::new())
    } else {
        (MachineState::Degraded, reasons)
    }
}

/// Rows for every monitored device.
pub fn machine_rows(m: &MonitorState) -> Vec<MachineRow> {
    m.devices
        .iter()
        .map(|d| {
            let ents: Vec<_> = m.entities.iter().filter(|e| e.device == d.name).collect();
            let ported: Vec<_> = ents
                .iter()
                .filter(|e| e.port.is_some() && e.role != "apiServer")
                .collect();
            let open = ported.iter().filter(|e| e.latency_ms.is_some()).count();
            let latency: Vec<f64> = m
                .series_of(&d.name, "init_latency_ms")
                .map(|s| s.values())
                .unwrap_or_default();
            let window: Vec<f64> = latency.iter().rev().take(LATENCY_WINDOW).copied().collect();
            let p50 = percentile(&window, 50.0);
            let waiting = matches!(d.health, Health::Waiting | Health::Starting);
            let (state, reasons) = classify(
                d.health,
                d.latency_ms.is_some(),
                open,
                ported.len(),
                p50,
                waiting,
            );
            MachineRow {
                name: d.name.clone(),
                ip: d.ip.clone(),
                entities: ents.iter().map(|e| e.name.clone()).collect(),
                state,
                reasons,
                latency_p50: p50,
                latency,
                last_seen: d.last_seen.map(|t| t.elapsed()),
                init_state: d.init.as_ref().map(|s| s.state.clone()),
                version: d
                    .init
                    .as_ref()
                    .map(|s| s.version.clone())
                    .filter(|v| !v.is_empty()),
                last_error: (!d.last_error.is_empty()).then(|| d.last_error.clone()),
                ports_open: open,
                ports_expected: ported.len(),
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classification_rules() {
        assert_eq!(
            classify(Health::Unknown, false, 0, 3, None, false).0,
            MachineState::Unknown
        );
        assert_eq!(
            classify(Health::Down, false, 0, 3, None, false).0,
            MachineState::Unreachable
        );
        assert_eq!(
            classify(Health::Running, true, 3, 3, Some(1.0), false),
            (MachineState::Reachable, vec![])
        );
        let (s, r) = classify(Health::Degraded, true, 1, 3, Some(1.0), false);
        assert_eq!(s, MachineState::Degraded);
        assert_eq!(r, vec!["2 of 3 entity ports closed"]);
        // Waiting for configs: closed entity ports are expected.
        assert_eq!(
            classify(Health::Waiting, true, 0, 3, Some(2.0), true).0,
            MachineState::Reachable
        );
        let (s, r) = classify(Health::Running, true, 3, 3, Some(400.0), false);
        assert_eq!(s, MachineState::Degraded);
        assert!(r[0].starts_with("high latency"));
        assert_eq!(
            classify(Health::Degraded, false, 2, 3, None, false).1[0],
            "initiator port 8484 closed"
        );
    }

    #[test]
    fn rows_from_monitor_state() {
        let mut m = MonitorState::new(std::sync::Arc::new(|| {}));
        let set = crate::config::tests::example_set();
        m.sync_from_dc(&set.dc.unwrap().value);
        for v in [1.0, 3.0, 2.0] {
            m.sample("pc1", "init_latency_ms", v);
        }
        m.devices[0].health = Health::Waiting;
        m.devices[0].latency_ms = Some(2.0);
        let rows = machine_rows(&m);
        assert_eq!(rows.len(), 1);
        let r = &rows[0];
        assert_eq!(r.latency_p50, Some(2.0));
        assert_eq!(r.state, MachineState::Reachable);
        assert!(r.ports_expected >= 4 && r.ports_open == 0);
        assert!(r.entities.contains(&"w1".to_string()));
    }
}
