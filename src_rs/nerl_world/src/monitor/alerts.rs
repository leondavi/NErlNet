//! Alert rules evaluated against the monitoring state.

use serde::{Deserialize, Serialize};

/// User-configurable thresholds (stored in the workspace file).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AlertRules {
    /// An entity/device down for longer than this many seconds.
    #[serde(default = "d_down")]
    pub down_after_s: u64,
    /// Dropped / received batches above this percentage.
    #[serde(default = "d_drop")]
    pub drop_rate_pct: f64,
    /// Stragglers in a federated round at or above this count.
    #[serde(default = "d_strag")]
    pub stragglers: usize,
    #[serde(default = "yes")]
    pub main_server_errors: bool,
    #[serde(default = "yes")]
    pub nif_timeouts: bool,
    /// Also show OS notifications (osascript / notify-send).
    #[serde(default)]
    pub desktop_notifications: bool,
}

fn d_down() -> u64 {
    10
}
fn d_drop() -> f64 {
    5.0
}
fn d_strag() -> usize {
    1
}
fn yes() -> bool {
    true
}

impl Default for AlertRules {
    fn default() -> Self {
        AlertRules {
            down_after_s: 10,
            drop_rate_pct: 5.0,
            stragglers: 1,
            main_server_errors: true,
            nif_timeouts: true,
            desktop_notifications: false,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Rule {
    Down,
    DropRate,
    Stragglers,
    MainServerError,
    NifTimeout,
}

impl Rule {
    pub fn label(self) -> &'static str {
        match self {
            Rule::Down => "down",
            Rule::DropRate => "drop rate",
            Rule::Stragglers => "stragglers",
            Rule::MainServerError => "main server error",
            Rule::NifTimeout => "NIF timeout",
        }
    }
}

/// A raised alert.
#[derive(Clone, Debug)]
pub struct Alert {
    pub rule: Rule,
    pub entity: String,
    pub message: String,
    pub time: String,
    pub active: bool,
}

/// Facts the rules look at (gathered by the monitor each tick).
#[derive(Clone, Debug, Default)]
pub struct Observation {
    /// (entity, seconds down)
    pub down: Vec<(String, u64)>,
    /// (worker, received, dropped)
    pub batches: Vec<(String, u64, u64)>,
    /// (collaboration/round label, stragglers)
    pub last_round_stragglers: Option<(String, usize)>,
    pub main_server_error: Option<String>,
    pub nif_timeout: Option<String>,
}

/// Evaluate rules; returns (rule, entity, message) for every violated rule.
pub fn evaluate(rules: &AlertRules, obs: &Observation) -> Vec<(Rule, String, String)> {
    let mut out = Vec::new();
    for (e, secs) in &obs.down {
        if *secs >= rules.down_after_s {
            out.push((
                Rule::Down,
                e.clone(),
                format!("{e} has been down for {secs}s"),
            ));
        }
    }
    for (w, recv, drop) in &obs.batches {
        let total = recv + drop;
        if total > 0 {
            let pct = 100.0 * *drop as f64 / total as f64;
            if pct > rules.drop_rate_pct {
                out.push((
                    Rule::DropRate,
                    w.clone(),
                    format!("{w} dropped {pct:.1}% of its batches ({drop}/{total})"),
                ));
            }
        }
    }
    if let Some((label, n)) = &obs.last_round_stragglers {
        if rules.stragglers > 0 && *n >= rules.stragglers {
            out.push((
                Rule::Stragglers,
                label.clone(),
                format!("{} in {label}", nerl_theme::text::plural(*n, "straggler")),
            ));
        }
    }
    if rules.main_server_errors {
        if let Some(m) = &obs.main_server_error {
            out.push((Rule::MainServerError, "mainServer".into(), m.clone()));
        }
    }
    if rules.nif_timeouts {
        if let Some(m) = &obs.nif_timeout {
            out.push((Rule::NifTimeout, "worker".into(), m.clone()));
        }
    }
    out
}

/// Fire an OS notification (best effort, detached).
pub fn desktop_notify(title: &str, body: &str) {
    let esc = |s: &str| s.replace('\\', "\\\\").replace('"', "\\\"");
    let _ = if cfg!(target_os = "macos") {
        std::process::Command::new("osascript")
            .arg("-e")
            .arg(format!(
                "display notification \"{}\" with title \"{}\"",
                esc(body),
                esc(title)
            ))
            .spawn()
    } else {
        std::process::Command::new("notify-send")
            .arg(title)
            .arg(body)
            .spawn()
    };
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rules_fire_on_thresholds() {
        let rules = AlertRules::default();
        let obs = Observation {
            down: vec![("r1".into(), 3), ("c2".into(), 12)],
            batches: vec![
                ("w1".into(), 95, 5),
                ("w2".into(), 90, 10),
                ("w3".into(), 0, 0),
            ],
            last_round_stragglers: Some(("fl1 round 4".into(), 2)),
            main_server_error: Some("main server error".into()),
            nif_timeout: None,
        };
        let fired = evaluate(&rules, &obs);
        let kinds: Vec<(Rule, &str)> = fired.iter().map(|(r, e, _)| (*r, e.as_str())).collect();
        assert_eq!(
            kinds,
            vec![
                (Rule::Down, "c2"),
                (Rule::DropRate, "w2"),
                (Rule::Stragglers, "fl1 round 4"),
                (Rule::MainServerError, "mainServer")
            ]
        );
        let quiet = AlertRules {
            main_server_errors: false,
            stragglers: 0,
            ..rules
        };
        assert_eq!(evaluate(&quiet, &obs).len(), 2);
    }
}
