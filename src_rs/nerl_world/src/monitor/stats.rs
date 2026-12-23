//! Parser for the main server's statistics string – a Rust port of
//! `decode_main_server_ets_str` in `src_py/apiServer/decoderHttpMainServer.py`.
//!
//! Format (separators from decoderHttpMainServerDefs.py):
//! * `|` separates entities (the list ends with a trailing `|`);
//! * `name&k:v:type#k:v:type#…` – communication stats of an entity;
//! * `name&…;k:v:type#…` – `;` introduces performance stats (CPU/memory…);
//! * `worker^k$v$type@k$v$type@…` – stats of a worker hosted by a client.
//!
//! The ApiServer receiver decodes this string before NerlWorld sees the
//! numbers (they arrive as JSON through the bridge), so [`decode`] is the
//! reference parser kept in lock-step with the Python one and exercised by
//! tests; [`link_stats_of`] is used live to read per-link counters.
#![cfg_attr(not(test), allow(dead_code))]

use indexmap::IndexMap;

/// A typed statistic value.
#[derive(Clone, Debug, PartialEq)]
pub enum StatValue {
    Int(i64),
    Float(f64),
    Text(String),
}

impl StatValue {
    pub fn as_f64(&self) -> Option<f64> {
        match self {
            StatValue::Int(i) => Some(*i as f64),
            StatValue::Float(f) => Some(*f),
            StatValue::Text(t) => t.parse().ok(),
        }
    }

    fn parse(value: &str, ty: &str) -> StatValue {
        match ty {
            "string" => StatValue::Text(value.to_string()),
            "float" => value
                .parse()
                .map(StatValue::Float)
                .unwrap_or_else(|_| StatValue::Text(value.to_string())),
            _ => value
                .parse()
                .map(StatValue::Int)
                .or_else(|_| value.parse().map(StatValue::Float))
                .unwrap_or_else(|_| StatValue::Text(value.to_string())),
        }
    }
}

pub type StatMap = IndexMap<String, StatValue>;

/// Decoded statistics: communication and performance maps per entity.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct MainServerStats {
    pub comm: IndexMap<String, StatMap>,
    pub perf: IndexMap<String, StatMap>,
}

fn triplets(text: &str, item_sep: char, field_sep: char) -> StatMap {
    let mut m = StatMap::new();
    for t in text.split(item_sep).filter(|t| !t.is_empty()) {
        let parts: Vec<&str> = t.split(field_sep).collect();
        if parts.len() == 3 {
            m.insert(parts[0].to_string(), StatValue::parse(parts[1], parts[2]));
        }
    }
    m
}

/// Decode a statistics string.
pub fn decode(text: &str) -> MainServerStats {
    let mut out = MainServerStats::default();
    let chunks: Vec<&str> = text.split('|').collect();
    // Like the Python version, the element after the last '|' is ignored.
    for chunk in &chunks[..chunks.len().saturating_sub(1)] {
        if let Some((name, rest)) = chunk.split_once('&') {
            let (comm_part, perf_part) = match rest.split_once(';') {
                Some((c, p)) => (c, Some(p)),
                None => (rest, None),
            };
            out.comm
                .insert(name.to_string(), triplets(comm_part, '#', ':'));
            if let Some(p) = perf_part {
                out.perf.insert(name.to_string(), triplets(p, '#', ':'));
            }
        } else if let Some((worker, rest)) = chunk.split_once('^') {
            out.comm
                .insert(worker.to_string(), triplets(rest, '@', '$'));
        }
    }
    out
}

/// Per-link counters (`link.<peer>.<metric>`) found in an entity's stats.
pub fn link_stats(stats: &StatMap) -> IndexMap<String, IndexMap<String, f64>> {
    let mut out: IndexMap<String, IndexMap<String, f64>> = IndexMap::new();
    for (k, v) in stats {
        if let Some(rest) = k.strip_prefix("link.") {
            if let Some((peer, metric)) = rest.rsplit_once('.') {
                if let Some(x) = v.as_f64() {
                    out.entry(peer.to_string())
                        .or_default()
                        .insert(metric.to_string(), x);
                }
            }
        }
    }
    out
}

/// Per-link counters from the latest numeric stats of an entity
/// (`link.<peer>.<metric>` keys, introduced with the transport redesign).
pub fn link_stats_of<'a>(
    stats: impl IntoIterator<Item = (&'a String, f64)>,
) -> IndexMap<String, IndexMap<String, f64>> {
    let mut out: IndexMap<String, IndexMap<String, f64>> = IndexMap::new();
    for (k, v) in stats {
        if let Some((peer, metric)) = k.strip_prefix("link.").and_then(|r| r.rsplit_once('.')) {
            out.entry(peer.to_string())
                .or_default()
                .insert(metric.to_string(), v);
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decodes_entities_workers_and_perf() {
        let s = "c2&bytes_sent:0:int#messages_sent:8015:int#bad_messages:0:int#;cpu_util:0.5:float#memory_usage:1024:int#|\
                 w4^bytes_sent$10$int@empty_batches$0$int@avg$1.5$float@|\
                 r1&messages_received:42:int#link.c2.msgs_sent:40:int#link.c2.dropped_rx:2:int#name:r1:string#|";
        let d = decode(s);
        assert_eq!(d.comm["c2"]["messages_sent"], StatValue::Int(8015));
        assert_eq!(d.perf["c2"]["cpu_util"], StatValue::Float(0.5));
        assert_eq!(d.comm["w4"]["avg"].as_f64(), Some(1.5));
        assert_eq!(d.comm["r1"]["name"], StatValue::Text("r1".into()));
        let links = link_stats(&d.comm["r1"]);
        assert_eq!(links["c2"]["msgs_sent"], 40.0);
        assert_eq!(links["c2"]["dropped_rx"], 2.0);
        let latest = [
            ("link.c2.bytes_sent".to_string(), 7.0),
            ("messages_sent".to_string(), 1.0),
        ];
        let live = link_stats_of(latest.iter().map(|(k, v)| (k, *v)));
        assert_eq!(live["c2"]["bytes_sent"], 7.0);
        assert_eq!(live.len(), 1);
    }

    #[test]
    fn tolerates_garbage() {
        assert_eq!(decode(""), MainServerStats::default());
        let d = decode("x&a:1#broken#b:2:int#|");
        assert_eq!(d.comm["x"].len(), 1);
    }
}
