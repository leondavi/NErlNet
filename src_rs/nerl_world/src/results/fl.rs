//! Federated-learning round records and the aggregates shown on the FL dashboard.
//!
//! Records come from the ApiServer (`Stats.get_fl_rounds_df()` / the `/flRound`
//! route) through the bridge. Parsing is deliberately tolerant: field names
//! have aliases, lists may be arrays or comma-separated strings, and unknown
//! numeric fields are kept in `metrics` so new backend columns show up in the
//! tidy export without a NerlWorld release.

use indexmap::IndexMap;
use serde_json::Value;

/// One aggregation round of one collaboration.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct FlRound {
    pub collaboration: String,
    pub round: u64,
    /// The aggregating (server) worker, when reported.
    pub server: String,
    pub participants: Vec<String>,
    pub stragglers: Vec<String>,
    pub samples: Option<f64>,
    pub bytes_up: Option<f64>,
    pub bytes_down: Option<f64>,
    /// Round wall-clock duration in seconds.
    pub duration_s: Option<f64>,
    /// Seconds since the start of the phase when the round closed.
    pub time_s: Option<f64>,
    pub global_loss: Option<f64>,
    pub global_accuracy: Option<f64>,
    pub update_norm: Option<f64>,
    /// Counts reported without worker lists (`num_participants`, `num_stragglers`).
    pub participant_count: Option<f64>,
    pub straggler_count: Option<f64>,
    /// Per-client loss of the round.
    pub client_loss: IndexMap<String, f64>,
    /// Every other numeric field, by name.
    pub metrics: IndexMap<String, f64>,
}

fn num(v: &Value) -> Option<f64> {
    match v {
        Value::Number(n) => n.as_f64(),
        Value::String(s) => s.trim().parse().ok(),
        Value::Bool(b) => Some(if *b { 1.0 } else { 0.0 }),
        _ => None,
    }
}

fn names(v: &Value) -> Vec<String> {
    match v {
        Value::Array(a) => a
            .iter()
            .filter_map(|x| {
                x.as_str()
                    .map(str::to_string)
                    .or_else(|| (!x.is_null()).then(|| x.to_string()))
            })
            .collect(),
        Value::String(s) => s
            .split([',', ';', ' '])
            .map(str::trim)
            .filter(|x| !x.is_empty())
            .map(str::to_string)
            .collect(),
        _ => Vec::new(),
    }
}

const KNOWN: &[&str] = &[
    "collaboration",
    "collab",
    "name",
    "round",
    "round_id",
    "server",
    "participants",
    "clients",
    "stragglers",
    "samples",
    "num_samples",
    "bytes_up",
    "uplink_bytes",
    "bytes_down",
    "downlink_bytes",
    "duration_s",
    "duration_ms",
    "round_duration_ms",
    "time_s",
    "elapsed_s",
    "global_loss",
    "loss",
    "global_accuracy",
    "accuracy",
    "update_norm",
    "update_norm_mean",
    "mean_update_norm",
    "num_participants",
    "num_stragglers",
    "t_start_us",
    "t_end_us",
    "client_loss",
    "client_losses",
];

impl FlRound {
    /// Participants of the round (list length, else the reported count).
    pub fn num_participants(&self) -> usize {
        if self.participants.is_empty() {
            self.participant_count.unwrap_or(0.0) as usize
        } else {
            self.participants.len()
        }
    }

    /// Stragglers of the round (list length, else the reported count).
    pub fn num_stragglers(&self) -> usize {
        if self.stragglers.is_empty() {
            self.straggler_count.unwrap_or(0.0) as usize
        } else {
            self.stragglers.len()
        }
    }

    /// Parse one record; `None` when it has no round number.
    pub fn from_value(v: &Value) -> Option<FlRound> {
        let o = v.as_object()?;
        let get = |keys: &[&str]| keys.iter().find_map(|k| o.get(*k));
        let round = get(&["round", "round_id"]).and_then(num)? as u64;
        let mut r = FlRound {
            collaboration: get(&["collaboration", "collab", "name"])
                .and_then(Value::as_str)
                .unwrap_or("default")
                .to_string(),
            round,
            server: get(&["server"])
                .and_then(Value::as_str)
                .unwrap_or_default()
                .to_string(),
            participants: get(&["participants", "clients"])
                .map(names)
                .unwrap_or_default(),
            stragglers: get(&["stragglers"]).map(names).unwrap_or_default(),
            samples: get(&["samples", "num_samples"]).and_then(num),
            bytes_up: get(&["bytes_up", "uplink_bytes"]).and_then(num),
            bytes_down: get(&["bytes_down", "downlink_bytes"]).and_then(num),
            duration_s: get(&["duration_s"]).and_then(num).or_else(|| {
                get(&["duration_ms", "round_duration_ms"])
                    .and_then(num)
                    .map(|ms| ms / 1000.0)
            }),
            time_s: get(&["time_s", "elapsed_s"])
                .and_then(num)
                .or_else(|| get(&["t_end_us"]).and_then(num).map(|us| us / 1e6)),
            global_loss: get(&["global_loss", "loss"]).and_then(num),
            global_accuracy: get(&["global_accuracy", "accuracy"]).and_then(num),
            update_norm: get(&["update_norm", "update_norm_mean", "mean_update_norm"])
                .and_then(num),
            participant_count: get(&["num_participants"]).and_then(num),
            straggler_count: get(&["num_stragglers"]).and_then(num),
            ..Default::default()
        };
        if r.duration_s.is_none() {
            if let (Some(a), Some(b)) = (
                get(&["t_start_us"]).and_then(num),
                get(&["t_end_us"]).and_then(num),
            ) {
                r.duration_s = Some((b - a).max(0.0) / 1e6);
            }
        }
        if let Some(cl) = get(&["client_loss", "client_losses"]).and_then(Value::as_object) {
            r.client_loss = cl
                .iter()
                .filter_map(|(k, v)| num(v).map(|x| (k.clone(), x)))
                .collect();
        }
        for (k, v) in o {
            if !KNOWN.contains(&k.as_str()) {
                if let Some(x) = num(v) {
                    r.metrics.insert(k.clone(), x);
                }
            }
        }
        Some(r)
    }

    /// Parse a list of records, skipping malformed ones, sorted by (collaboration, round).
    pub fn parse_all(values: &[Value]) -> Vec<FlRound> {
        let mut v: Vec<FlRound> = values.iter().filter_map(FlRound::from_value).collect();
        v.sort_by(|a, b| {
            (a.collaboration.as_str(), a.round).cmp(&(b.collaboration.as_str(), b.round))
        });
        v.dedup_by(|a, b| a.collaboration == b.collaboration && a.round == b.round);
        v
    }

    /// Tidy rows `(client, metric, value)`; client is empty for round-level metrics.
    pub fn tidy(&self) -> Vec<(String, String, f64)> {
        let mut rows = Vec::new();
        let mut push = |client: &str, metric: &str, v: Option<f64>| {
            if let Some(x) = v {
                rows.push((client.to_string(), metric.to_string(), x));
            }
        };
        push("", "participants", Some(self.num_participants() as f64));
        push("", "stragglers", Some(self.num_stragglers() as f64));
        push("", "samples", self.samples);
        push("", "bytes_up", self.bytes_up);
        push("", "bytes_down", self.bytes_down);
        push("", "duration_s", self.duration_s);
        push("", "time_s", self.time_s);
        push("", "global_loss", self.global_loss);
        push("", "global_accuracy", self.global_accuracy);
        push("", "update_norm", self.update_norm);
        for (k, v) in &self.metrics {
            push("", k, Some(*v));
        }
        for (client, loss) in &self.client_loss {
            push(client, "loss", Some(*loss));
        }
        for p in &self.participants {
            push(p, "participated", Some(1.0));
        }
        for s in &self.stragglers {
            push(s, "straggler", Some(1.0));
        }
        rows
    }
}

/// Rounds grouped by collaboration name (in first-seen order).
pub fn by_collaboration(rounds: &[FlRound]) -> IndexMap<String, Vec<FlRound>> {
    let mut m: IndexMap<String, Vec<FlRound>> = IndexMap::new();
    for r in rounds {
        m.entry(r.collaboration.clone())
            .or_default()
            .push(r.clone());
    }
    m
}

/// Linear-interpolated percentile (p in 0..=100) of unsorted values.
pub fn percentile(values: &[f64], p: f64) -> Option<f64> {
    if values.is_empty() {
        return None;
    }
    let mut v = values.to_vec();
    v.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    let rank = (p / 100.0).clamp(0.0, 1.0) * (v.len() - 1) as f64;
    let (lo, hi) = (rank.floor() as usize, rank.ceil() as usize);
    Some(v[lo] + (v[hi] - v[lo]) * (rank - lo as f64))
}

/// Summary of one collaboration's rounds.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct CollabStats {
    pub rounds: usize,
    pub duration_p50: Option<f64>,
    pub duration_p95: Option<f64>,
    pub bytes_up_total: f64,
    pub bytes_down_total: f64,
    pub straggler_events: usize,
    pub final_accuracy: Option<f64>,
    pub final_loss: Option<f64>,
    pub best_accuracy: Option<f64>,
}

pub fn collab_stats(rounds: &[FlRound]) -> CollabStats {
    let durations: Vec<f64> = rounds.iter().filter_map(|r| r.duration_s).collect();
    CollabStats {
        rounds: rounds.len(),
        duration_p50: percentile(&durations, 50.0),
        duration_p95: percentile(&durations, 95.0),
        bytes_up_total: rounds.iter().filter_map(|r| r.bytes_up).sum(),
        bytes_down_total: rounds.iter().filter_map(|r| r.bytes_down).sum(),
        straggler_events: rounds.iter().map(FlRound::num_stragglers).sum(),
        final_accuracy: rounds.iter().rev().find_map(|r| r.global_accuracy),
        final_loss: rounds.iter().rev().find_map(|r| r.global_loss),
        best_accuracy: rounds
            .iter()
            .filter_map(|r| r.global_accuracy)
            .fold(None, |m: Option<f64>, x| Some(m.map_or(x, |m| m.max(x)))),
    }
}

/// X axis choices for round overlays.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum XAxis {
    Round,
    WallTime,
    CumulativeBytes,
}

impl XAxis {
    pub const ALL: [XAxis; 3] = [XAxis::Round, XAxis::WallTime, XAxis::CumulativeBytes];

    pub fn label(self) -> &'static str {
        match self {
            XAxis::Round => "Round",
            XAxis::WallTime => "Wall time (s)",
            XAxis::CumulativeBytes => "Cumulative bytes",
        }
    }
}

/// (x, y) points of a per-round metric against the chosen x axis.
pub fn series(rounds: &[FlRound], x: XAxis, y: impl Fn(&FlRound) -> Option<f64>) -> Vec<[f64; 2]> {
    // Wall time is relative to the start of the first round.
    let base = rounds
        .first()
        .and_then(|r| r.time_s.map(|t| t - r.duration_s.unwrap_or(0.0)))
        .unwrap_or(0.0);
    let mut wall = 0.0;
    let mut bytes = 0.0;
    let mut out = Vec::new();
    for r in rounds {
        wall = r
            .time_s
            .map(|t| t - base)
            .unwrap_or(wall + r.duration_s.unwrap_or(0.0));
        bytes += r.bytes_up.unwrap_or(0.0) + r.bytes_down.unwrap_or(0.0);
        let xv = match x {
            XAxis::Round => r.round as f64,
            XAxis::WallTime => wall,
            XAxis::CumulativeBytes => bytes,
        };
        if let Some(yv) = y(r) {
            out.push([xv, yv]);
        }
    }
    out
}

/// First x (on the chosen axis) where global accuracy reaches `target`.
pub fn time_to_target(rounds: &[FlRound], x: XAxis, target: f64) -> Option<f64> {
    series(rounds, x, |r| r.global_accuracy)
        .into_iter()
        .find(|p| p[1] >= target)
        .map(|p| p[0])
}

/// All clients seen in any round (participants, stragglers, client losses), sorted.
pub fn clients(rounds: &[FlRound]) -> Vec<String> {
    let mut set: Vec<String> = rounds
        .iter()
        .flat_map(|r| {
            r.participants
                .iter()
                .chain(r.stragglers.iter())
                .chain(r.client_loss.keys())
                .cloned()
        })
        .collect();
    set.sort();
    set.dedup();
    set
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn sample() -> Vec<FlRound> {
        FlRound::parse_all(&[
            json!({"collaboration": "fl1", "round": 2, "participants": ["c1", "c2"], "stragglers": "c3", "bytes_up": 100, "bytes_down": 50,
                   "duration_ms": 2000, "global_accuracy": 0.8, "client_loss": {"c1": 0.4, "c2": 0.6}, "lr": 0.1}),
            json!({"collaboration": "fl1", "round": 1, "participants": "c1,c2,c3", "bytes_up": 100, "bytes_down": 50,
                   "duration_s": 1.0, "global_accuracy": 0.5, "loss": 0.9}),
            json!({"collaboration": "fl1", "round": 1}),
            json!({"no_round": true}),
        ])
    }

    #[test]
    fn tolerant_parsing_and_ordering() {
        let r = sample();
        assert_eq!(r.len(), 2);
        assert_eq!(r[0].round, 1);
        assert_eq!(r[0].participants, vec!["c1", "c2", "c3"]);
        assert_eq!(r[0].global_loss, Some(0.9));
        assert_eq!(r[1].duration_s, Some(2.0));
        assert_eq!(r[1].stragglers, vec!["c3"]);
        assert_eq!(r[1].metrics["lr"], 0.1);
        assert_eq!(clients(&r), vec!["c1", "c2", "c3"]);
    }

    #[test]
    fn aggregates_and_series() {
        let r = sample();
        let s = collab_stats(&r);
        assert_eq!(s.rounds, 2);
        assert_eq!(s.duration_p50, Some(1.5));
        assert_eq!(s.bytes_up_total, 200.0);
        assert_eq!(s.straggler_events, 1);
        assert_eq!(s.final_accuracy, Some(0.8));
        assert_eq!(
            series(&r, XAxis::CumulativeBytes, |x| x.global_accuracy),
            vec![[150.0, 0.5], [300.0, 0.8]]
        );
        assert_eq!(
            series(&r, XAxis::WallTime, |x| x.global_accuracy),
            vec![[1.0, 0.5], [3.0, 0.8]]
        );
        assert_eq!(time_to_target(&r, XAxis::Round, 0.75), Some(2.0));
        assert_eq!(time_to_target(&r, XAxis::Round, 0.95), None);
    }

    #[test]
    fn tidy_rows_cover_round_and_client_metrics() {
        let r = sample();
        let rows = r[1].tidy();
        assert!(rows.contains(&("".into(), "global_accuracy".into(), 0.8)));
        assert!(rows.contains(&("c1".into(), "loss".into(), 0.4)));
        assert!(rows.contains(&("c3".into(), "straggler".into(), 1.0)));
        assert!(rows.contains(&("".into(), "lr".into(), 0.1)));
    }

    #[test]
    fn parses_apiserver_rounds_dataframe_columns() {
        let r = FlRound::from_value(&json!({
            "collaboration": "fl1", "round": 3, "version": 3, "strategy": "fedavg", "server": "c1",
            "t_start_us": 1_000_000, "t_end_us": 3_500_000, "num_participants": 4, "num_stragglers": 1,
            "participation_rate": 0.8, "samples": 1200, "bytes_up": 10, "bytes_down": 20, "bytes_total": 30,
            "mean_update_norm": 0.25, "max_update_norm": 0.5, "skipped": false, "phase": "train"
        }))
        .unwrap();
        assert_eq!((r.num_participants(), r.num_stragglers()), (4, 1));
        assert_eq!(r.duration_s, Some(2.5));
        assert_eq!(r.time_s, Some(3.5));
        assert_eq!(r.update_norm, Some(0.25));
        assert_eq!(r.metrics.get("participation_rate"), Some(&0.8));
        assert!(!r.metrics.contains_key("t_end_us"));
        assert_eq!(
            series(&[r], XAxis::WallTime, |x| x.samples),
            vec![[2.5, 1200.0]]
        );
    }

    #[test]
    fn percentiles() {
        assert_eq!(percentile(&[], 50.0), None);
        assert_eq!(percentile(&[3.0, 1.0, 2.0], 50.0), Some(2.0));
        assert_eq!(percentile(&[0.0, 10.0], 95.0), Some(9.5));
    }
}
