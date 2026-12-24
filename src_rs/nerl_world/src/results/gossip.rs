//! Gossip mix records (`Stats.get_gossip_mixes_df()` / the `/gossipMix` route)
//! and the consensus aggregates shown on the federated dashboard.
//!
//! One record per mix of a peer: `kind` is `mix` (asynchronous mix while
//! training), `consensus` (a synchronous round of the final consensus) or
//! `final` (end of a peer's final consensus). `consensus_distance` is the L2
//! distance between the peer's model and the mean of the neighbour models it
//! mixed. Parsing is tolerant like `results::fl`.

use indexmap::IndexMap;
use serde_json::Value;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum MixKind {
    #[default]
    Mix,
    Consensus,
    Final,
}

/// One mix of one gossip peer.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct GossipMix {
    pub collaboration: String,
    pub peer: String,
    pub kind: MixKind,
    /// Mix index (kind `mix`) or consensus round (kind `consensus`).
    pub index: Option<u64>,
    pub rounds: Option<u64>,
    pub num_mixed: Option<f64>,
    pub consensus_distance: Option<f64>,
    /// Ended on the leader's model (final records).
    pub agreed: Option<bool>,
    pub timeouts: Option<f64>,
    /// The peer's data ended after its neighbours finished the consensus without it: it only
    /// adopted the leader's model, discarding the training of `late_batches` batches.
    pub late: Option<bool>,
    pub late_batches: Option<f64>,
}

fn num(v: &Value) -> Option<f64> {
    match v {
        Value::Number(n) => n.as_f64(),
        Value::String(s) => s.trim().parse().ok(),
        _ => None,
    }
    .filter(|x| x.is_finite())
}

fn text(v: Option<&Value>) -> String {
    match v {
        Some(Value::String(s)) => s.clone(),
        Some(Value::Null) | None => String::new(),
        Some(other) => other.to_string(),
    }
}

impl GossipMix {
    /// A record from a json object (`None` without collaboration / peer or with an unknown kind).
    pub fn parse(v: &Value) -> Option<GossipMix> {
        let o = v.as_object()?;
        let collaboration = text(o.get("collaboration"));
        let peer = text(o.get("peer"));
        if collaboration.is_empty() || peer.is_empty() {
            return None;
        }
        let kind = match text(o.get("kind")).to_ascii_lowercase().as_str() {
            "" | "mix" => MixKind::Mix,
            "consensus" => MixKind::Consensus,
            "final" => MixKind::Final,
            _ => return None,
        };
        let key = if kind == MixKind::Mix { "mix" } else { "round" };
        let index = o
            .get(key)
            .and_then(num)
            .filter(|x| *x >= 0.0)
            .map(|x| x as u64);
        let num_mixed = o.get("num_mixed").and_then(num).or_else(|| {
            o.get("mixed")
                .and_then(Value::as_array)
                .map(|a| a.len() as f64)
        });
        Some(GossipMix {
            collaboration,
            peer,
            kind,
            index,
            rounds: o.get("rounds").and_then(num).map(|x| x as u64),
            num_mixed,
            consensus_distance: o.get("consensus_distance").and_then(num),
            agreed: o.get("agreed").and_then(Value::as_bool),
            timeouts: o.get("timeouts").and_then(num),
            late: o.get("late").and_then(Value::as_bool),
            late_batches: o.get("late_batches").and_then(num),
        })
    }

    pub fn parse_all(values: &[Value]) -> Vec<GossipMix> {
        values.iter().filter_map(GossipMix::parse).collect()
    }
}

/// Mixes grouped by collaboration (in order of appearance).
pub fn by_collaboration(mixes: &[GossipMix]) -> IndexMap<String, Vec<GossipMix>> {
    let mut groups: IndexMap<String, Vec<GossipMix>> = IndexMap::new();
    for m in mixes {
        groups
            .entry(m.collaboration.clone())
            .or_default()
            .push(m.clone());
    }
    groups
}

/// (index, mean consensus distance over the peers that reported it) of one kind, by index.
pub fn mean_distance_series(mixes: &[GossipMix], kind: MixKind) -> Vec<[f64; 2]> {
    let mut by_index: IndexMap<u64, Vec<f64>> = IndexMap::new();
    for m in mixes.iter().filter(|m| m.kind == kind) {
        if let (Some(i), Some(d)) = (m.index, m.consensus_distance) {
            by_index.entry(i).or_default().push(d);
        }
    }
    let mut points: Vec<[f64; 2]> = by_index
        .into_iter()
        .map(|(i, ds)| [i as f64, ds.iter().sum::<f64>() / ds.len() as f64])
        .collect();
    points.sort_by(|a, b| a[0].total_cmp(&b[0]));
    points
}

/// Summary of a collaboration's gossip: mixes, mean neighbours mixed, final consensus.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct GossipStats {
    pub peers: usize,
    pub mixes: usize,
    pub mean_mixed: Option<f64>,
    pub last_distance: Option<f64>,
    /// Peers that ended a final consensus / of them on the leader's model.
    pub finals: usize,
    pub agreed: usize,
    /// Peers that only adopted the leader's model (late), and the batches they discarded.
    pub late: usize,
    pub late_batches: f64,
    pub consensus_rounds: Option<u64>,
}

pub fn gossip_stats(mixes: &[GossipMix]) -> GossipStats {
    let mut peers: Vec<&str> = mixes.iter().map(|m| m.peer.as_str()).collect();
    peers.sort_unstable();
    peers.dedup();
    let async_mixes: Vec<&GossipMix> = mixes.iter().filter(|m| m.kind == MixKind::Mix).collect();
    let mixed: Vec<f64> = async_mixes.iter().filter_map(|m| m.num_mixed).collect();
    let finals: Vec<&GossipMix> = mixes.iter().filter(|m| m.kind == MixKind::Final).collect();
    let last_of = |kind| mean_distance_series(mixes, kind).last().map(|p| p[1]);
    let last_distance = last_of(MixKind::Consensus).or_else(|| last_of(MixKind::Mix));
    GossipStats {
        peers: peers.len(),
        mixes: async_mixes.len(),
        mean_mixed: (!mixed.is_empty()).then(|| mixed.iter().sum::<f64>() / mixed.len() as f64),
        last_distance,
        finals: finals.len(),
        agreed: finals.iter().filter(|m| m.agreed == Some(true)).count(),
        late: finals.iter().filter(|m| m.late == Some(true)).count(),
        late_batches: finals.iter().filter_map(|m| m.late_batches).sum(),
        consensus_rounds: finals.iter().filter_map(|m| m.rounds).max(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn sample() -> Vec<GossipMix> {
        GossipMix::parse_all(&[
            json!({"collaboration": "g", "peer": "p1", "kind": "mix", "mix": 1, "num_mixed": 1, "consensus_distance": 1.0}),
            json!({"collaboration": "g", "peer": "p2", "kind": "mix", "mix": 1, "mixed": ["p1", "p3"], "consensus_distance": 3.0}),
            json!({"collaboration": "g", "peer": "p1", "kind": "mix", "mix": 2, "num_mixed": 2, "consensus_distance": null}),
            json!({"collaboration": "g", "peer": "p1", "kind": "consensus", "round": 1, "rounds": 2, "consensus_distance": 0.5}),
            json!({"collaboration": "g", "peer": "p1", "kind": "consensus", "round": 2, "rounds": 2, "consensus_distance": 0.01}),
            json!({"collaboration": "g", "peer": "p1", "kind": "final", "rounds": 2, "agreed": true}),
            json!({"collaboration": "g", "peer": "p2", "kind": "final", "rounds": 2, "agreed": false, "late": true, "late_batches": 4}),
            json!({"collaboration": "g", "peer": "p3", "kind": "weird"}),
            json!({"peer": "p3"}),
        ])
    }

    #[test]
    fn parses_tolerantly() {
        let m = sample();
        assert_eq!(m.len(), 7);
        assert_eq!(m[1].num_mixed, Some(2.0));
        assert_eq!(m[2].consensus_distance, None);
        assert_eq!(m[3].kind, MixKind::Consensus);
        assert_eq!(m[3].index, Some(1));
    }

    #[test]
    fn series_and_stats() {
        let m = sample();
        assert_eq!(mean_distance_series(&m, MixKind::Mix), vec![[1.0, 2.0]]);
        assert_eq!(
            mean_distance_series(&m, MixKind::Consensus),
            vec![[1.0, 0.5], [2.0, 0.01]]
        );
        let st = gossip_stats(&m);
        assert_eq!((st.peers, st.mixes, st.finals, st.agreed), (2, 3, 2, 1));
        assert_eq!((st.late, st.late_batches), (1, 4.0));
        assert_eq!(st.consensus_rounds, Some(2));
        assert_eq!(st.last_distance, Some(0.01));
        assert!((st.mean_mixed.unwrap() - 5.0 / 3.0).abs() < 1e-12);
        assert_eq!(by_collaboration(&m).len(), 1);
    }
}
