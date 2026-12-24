//! Collaborations: federated, hierarchical, gossip and fusion groups of
//! workers (DC top-level `"collaborations"`).
//!
//! With collaborations, roles come from this section and all members may share
//! one `model_sha` (their `distributedSystemType` stays `"0"`). The legacy
//! form (`distributedSystemType` 1/2 + token) still loads and can be converted
//! with [`convert_legacy`].

use crate::dc::{DistributedConfig, Extras};
use crate::pyjson::{scalar_to_string, sha256_hex};
use indexmap::IndexMap;
use serde_json::{Map, Value};
use std::collections::{HashMap, HashSet, VecDeque};

pub const PARADIGMS: &[&str] = &["federated", "hierarchical", "gossip", "fusion"];
pub const STRATEGIES: &[&str] =
    &["fedavg", "fedavgm", "fedprox", "fedadam", "fedyogi", "fedadagrad", "median", "trimmed_mean", "krum", "multi_krum"];

/// How a fusion collaboration combines its members (`strategy.name` of fusion).
pub const FUSION_METHODS: &[&str] = &["sum_prob", "majority"];

/// Valid `strategy.name` values for a paradigm.
pub fn strategies_for(paradigm: &str) -> &'static [&'static str] {
    if paradigm == "fusion" {
        FUSION_METHODS
    } else {
        STRATEGIES
    }
}

pub fn paradigm_help(p: &str) -> &'static str {
    match p {
        "federated" => "One server aggregates the models of its clients every round (classic FL).",
        "hierarchical" => "Clients → regional aggregators → global server (edge → fog → cloud).",
        "gossip" => "Serverless: peers average with their neighbours on a graph (decentralised).",
        "fusion" => "Members train independently; a fuser combines their predictions/weights (ensemble, tiles generalisation).",
        _ => "",
    }
}

pub fn strategy_help(s: &str) -> &'static str {
    match s {
        "fedavg" => "FedAvg: weighted average of client models. The robust default.",
        "fedavgm" => "FedAvg with server momentum: smoother global updates on non-IID data.",
        "fedprox" => "FedProx: adds a proximal term μ‖w−w_global‖² to local training; stabilises heterogeneous clients. Applies to torch workers only.",
        "fedadam" => "FedAdam: server-side Adam on the averaged update; strong on non-IID data.",
        "fedyogi" => "FedYogi: Adam variant with additive second-moment updates; robust to noisy updates.",
        "fedadagrad" => "FedAdagrad: server-side Adagrad on the averaged update.",
        "median" => "Coordinate-wise median: Byzantine-robust while fewer than half the clients are faulty.",
        "trimmed_mean" => "Trimmed mean: drops the largest/smallest fraction per coordinate before averaging (Byzantine-robust).",
        "krum" => "Krum: selects the update closest to its neighbours; tolerates f Byzantine clients when n > 2f + 2.",
        "multi_krum" => "Multi-Krum: averages the k updates Krum scores best; Byzantine-robust with better efficiency.",
        "sum_prob" => "Soft voting: element-wise mean of the members' outputs.",
        "majority" => "Hard voting: per-sample majority of the members' argmax.",
        _ => "",
    }
}

/// `(param, default, help)` of each strategy. The names are the keys the runtime reads
/// (`nerlFedConfig:strategy_params/3`, `src_py/apiServer/collaboration_params.py`).
pub fn strategy_params(s: &str) -> &'static [(&'static str, &'static str, &'static str)] {
    match s {
        "fedavgm" => &[("server_lr", "1.0", "server learning rate"), ("momentum", "0.9", "server momentum β")],
        "fedprox" => &[("mu", "0.01", "proximal term weight μ (torch workers only)")],
        "fedadam" | "fedyogi" | "fedadagrad" => &[
            ("server_lr", "0.01", "server learning rate η"),
            ("beta1", "0.9", "first-moment decay β₁"),
            ("beta2", "0.99", "second-moment decay β₂"),
            ("tau", "0.001", "adaptivity τ"),
        ],
        "trimmed_mean" => &[("beta", "0.1", "fraction trimmed at each end")],
        "krum" => &[("f", "1", "number of Byzantine clients tolerated")],
        "multi_krum" => &[("f", "1", "number of Byzantine clients tolerated"), ("m", "2", "number of selected updates averaged")],
        _ => &[],
    }
}

/// Parameter names written by NerlDesigner before 1.7.3 that the runtime never read:
/// `(strategy, old name, runtime name)`. They are renamed when a DC is loaded.
pub const LEGACY_PARAM_NAMES: &[(&str, &str, &str)] =
    &[("fedavgm", "server_momentum", "momentum"), ("trimmed_mean", "trim_ratio", "beta"), ("multi_krum", "multi_k", "m")];

/// Rename the legacy parameter names of `s` to the runtime's; one note per rename.
/// An old name next to its new name is dropped (the runtime name wins).
pub fn migrate_strategy_params(collab: &str, s: &mut Strategy) -> Vec<String> {
    let mut notes = Vec::new();
    for (strategy, old, new) in LEGACY_PARAM_NAMES {
        if s.name != *strategy {
            continue;
        }
        let Some(i) = s.params.get_index_of(*old) else { continue };
        let (_, v) = s.params.shift_remove_index(i).expect("index from get_index_of");
        if s.params.contains_key(*new) {
            notes.push(format!("collaboration {collab}: strategy.params.{old} dropped, {new} (the name the runtime reads) is set"));
        } else {
            s.params.shift_insert(i.min(s.params.len()), new.to_string(), v);
            notes.push(format!(
                "collaboration {collab}: strategy.params.{old} renamed to {new} (the name the runtime reads); save to keep it"
            ));
        }
    }
    notes
}

/// A JSON value in a message, like nerlFedConfig and collaboration_params.py: numbers as they
/// are (floats with a decimal point), strings in double quotes.
pub fn show_value(v: &Value) -> String {
    match v {
        Value::Null => "null".into(),
        Value::Bool(b) => b.to_string(),
        Value::Number(n) => match (n.as_i64(), n.as_f64()) {
            (Some(i), _) if !n.is_f64() => i.to_string(),
            (_, Some(f)) => show_f64(f),
            _ => n.to_string(),
        },
        Value::String(s) => format!("\"{s}\""),
        other => other.to_string(),
    }
}

fn show_f64(f: f64) -> String {
    // Rust's Debug of f64 matches Python's repr for the values configurations use
    format!("{f:?}")
}

/// A number of the configuration: JSON number or numeric text ("0.5", "1e-3"; not ".5").
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Num {
    Int(i64),
    Float(f64),
}

impl Num {
    fn f(self) -> f64 {
        match self {
            Num::Int(i) => i as f64,
            Num::Float(f) => f,
        }
    }
    fn show(self) -> String {
        match self {
            Num::Int(i) => i.to_string(),
            Num::Float(f) => show_f64(f),
        }
    }
    pub fn to_value(self) -> Value {
        match self {
            Num::Int(i) => Value::from(i),
            Num::Float(f) => Value::from(f),
        }
    }
}

fn is_int_text(t: &str) -> bool {
    let d = t.strip_prefix(['+', '-']).unwrap_or(t);
    !d.is_empty() && d.bytes().all(|b| b.is_ascii_digit())
}

fn is_float_text(t: &str) -> bool {
    // [+-]?digits.digits([eE][+-]?digits)?
    let (mant, exp) = match t.find(['e', 'E']) {
        Some(i) => (&t[..i], Some(&t[i + 1..])),
        None => (t, None),
    };
    let Some((a, b)) = mant.split_once('.') else { return false };
    is_int_text(a) && !b.is_empty() && b.bytes().all(|c| c.is_ascii_digit()) && exp.is_none_or(is_int_text)
}

/// `nerlFedConfig:to_number/1`.
pub fn to_number(v: &Value) -> Option<Num> {
    match v {
        Value::Number(n) if !n.is_f64() => n.as_i64().map(Num::Int).or_else(|| n.as_f64().map(Num::Float)),
        Value::Number(n) => n.as_f64().filter(|f| f.is_finite()).map(Num::Float),
        Value::String(s) => {
            let t = s.trim();
            if is_int_text(t) {
                t.parse::<i64>().ok().map(Num::Int)
            } else if is_float_text(t) {
                t.parse::<f64>().ok().map(Num::Float)
            } else {
                let (m, e) = t.to_ascii_lowercase().split_once('e').map(|(m, e)| (m.to_string(), e.to_string()))?;
                if !is_int_text(&e) {
                    return None;
                }
                let m = to_number(&Value::String(m))?;
                Some(Num::Float(m.f() * 10f64.powi(e.parse::<i32>().ok()?)))
            }
        }
        _ => None,
    }
}

#[derive(Clone, Copy)]
enum Kind {
    Number,
    Integer,
}

#[derive(Clone, Copy)]
enum Bound {
    Ge(f64),
    Gt(f64),
    /// `[lo, hi)`
    Range(f64, f64),
    /// `(0, 1]`
    Fraction,
}

fn bound_text(b: f64) -> String {
    if b.fract() == 0.0 {
        format!("{}", b as i64)
    } else {
        show_f64(b)
    }
}

/// Check one value; `Err` is the message after "collaboration <name>: ".
fn checked(v: &Value, kind: Kind, bound: Bound, field: &str) -> Result<Num, String> {
    let n = to_number(v);
    let n = match kind {
        Kind::Integer => match n {
            Some(Num::Int(i)) => Num::Int(i),
            Some(Num::Float(f)) if f.fract() == 0.0 && f.abs() < 9.0e15 => Num::Int(f as i64),
            _ => return Err(format!("{field} must be an integer, got {}", show_value(v))),
        },
        Kind::Number => n.ok_or_else(|| format!("{field} must be a number, got {}", show_value(v)))?,
    };
    let x = n.f();
    let ok = match bound {
        Bound::Ge(b) => x >= b,
        Bound::Gt(b) => x > b,
        Bound::Range(lo, hi) => lo <= x && x < hi,
        Bound::Fraction => 0.0 < x && x <= 1.0,
    };
    if ok {
        return Ok(n);
    }
    Err(match bound {
        Bound::Ge(b) => format!("{field} must be >= {}, got {}", bound_text(b), n.show()),
        Bound::Gt(b) => format!("{field} must be > {}, got {}", bound_text(b), n.show()),
        Bound::Range(lo, hi) => format!("{field} must be in [{}, {}), got {}", bound_text(lo), bound_text(hi), n.show()),
        Bound::Fraction => format!("{field} must be in (0, 1], got {}", n.show()),
    })
}

fn param_spec(strategy: &str, key: &str) -> Option<(Kind, Bound)> {
    use Bound::*;
    use Kind::*;
    Some(match (strategy, key) {
        ("fedprox", "mu") => (Number, Ge(0.0)),
        ("fedavgm", "server_lr") => (Number, Gt(0.0)),
        ("fedavgm", "momentum") => (Number, Range(0.0, 1.0)),
        ("fedadam" | "fedyogi" | "fedadagrad", "server_lr" | "tau") => (Number, Gt(0.0)),
        ("fedadam" | "fedyogi" | "fedadagrad", "beta1" | "beta2") => (Number, Range(0.0, 1.0)),
        ("trimmed_mean", "beta") => (Number, Range(0.0, 0.5)),
        ("krum" | "multi_krum", "f") => (Integer, Ge(0.0)),
        ("multi_krum", "m") => (Integer, Ge(1.0)),
        _ => return None,
    })
}

/// Participation fields in the order the runtime checks them (a missing field takes a
/// valid default there).
const PARTICIPATION_SPECS: &[(&str, Kind, Bound)] = &[
    ("fraction", Kind::Number, Bound::Fraction),
    ("min_clients", Kind::Integer, Bound::Ge(1.0)),
    ("deadline_ms", Kind::Integer, Bound::Ge(0.0)),
    ("seed", Kind::Integer, Bound::Ge(0.0)),
];

/// Outcome of checking strategy and participation parameters like the runtime.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct ParamCheck {
    /// The first error, as the main server reports it (without "collaboration <name>: ").
    pub error: Option<String>,
    /// The checked values after parsing (integers as integers, numeric text as numbers).
    pub normalized: IndexMap<String, Value>,
    /// Parameters the strategy does not use (kept, as the runtime does).
    pub warnings: Vec<String>,
}

/// `strategy.params` of `strategy`, checked like `nerlFedConfig:strategy_params/3`.
pub fn check_strategy_params(strategy: &str, params: &IndexMap<String, Value>) -> ParamCheck {
    let mut out = ParamCheck::default();
    let known = STRATEGIES.contains(&strategy);
    for (key, v) in params {
        let key = key.trim();
        match param_spec(strategy, key) {
            Some((kind, bound)) => match checked(v, kind, bound, &format!("strategy.params.{key}")) {
                Ok(n) => {
                    out.normalized.insert(key.to_string(), n.to_value());
                }
                Err(e) => {
                    out.error = Some(e);
                    return out;
                }
            },
            None => {
                // kept as written, like the runtime
                out.normalized.insert(key.to_string(), v.clone());
                if known {
                    out.warnings.push(format!("strategy.params {key} is not used by {strategy}"));
                }
            }
        }
    }
    out.warnings.sort();
    out
}

/// The `participation` section, checked like the runtime (missing fields take their defaults).
pub fn check_participation(p: &IndexMap<String, Value>) -> ParamCheck {
    let mut out = ParamCheck::default();
    for (key, kind, bound) in PARTICIPATION_SPECS {
        let Some(v) = p.get(*key) else { continue };
        match checked(v, *kind, *bound, &format!("participation.{key}")) {
            Ok(n) => {
                let n = if *key == "fraction" { Num::Float(n.f()) } else { n };
                out.normalized.insert(key.to_string(), n.to_value());
            }
            Err(e) => {
                out.error = Some(e);
                return out;
            }
        }
    }
    out
}

/// `round.mode` values (src_py/autogen/JsonCollaborationDefinitions.py `round_modes`).
pub const ROUND_MODES: &[&str] = &["sync", "buffered"];
/// `round.staleness_weighting` values (`staleness_weightings`).
pub const STALENESS_WEIGHTINGS: &[&str] = &["polynomial", "constant", "hinge"];
/// Strategies buffered aggregation supports: the linear ones (`nerlFedStrategy` `aggregate_mean/4`).
pub const BUFFERED_STRATEGIES: &[&str] = &["fedavg", "fedavgm", "fedprox", "fedadam", "fedyogi", "fedadagrad"];

/// Strategy parameters only `round.mode` buffered reads (the FedBuff server learning rate).
pub fn buffered_params(strategy: &str) -> &'static [&'static str] {
    match strategy {
        "fedavg" | "fedprox" => &["server_lr"],
        _ => &[],
    }
}

/// An enumerated value checked like `nerlFedConfig:enum/4` (trimmed, lower case).
fn checked_choice(v: &Value, allowed: &[&str], field: &str) -> Result<String, String> {
    let text = match v {
        Value::String(s) => s.trim().to_lowercase(),
        other => show_value(other).trim().to_lowercase(),
    };
    if allowed.contains(&text.as_str()) {
        Ok(text)
    } else {
        Err(format!("{field} \"{text}\" is not one of [{}]", allowed.join(",")))
    }
}

/// `round.mode` and the buffered aggregation keys, checked like `nerlFedConfig:parse_round_mode/2`
/// (missing keys take their defaults; checked in every mode).
pub fn check_round(r: &IndexMap<String, Value>) -> ParamCheck {
    let mut out = ParamCheck::default();
    let choices: [(&str, &[&str]); 2] = [("mode", ROUND_MODES), ("staleness_weighting", STALENESS_WEIGHTINGS)];
    for (key, allowed) in choices {
        if let Some(v) = r.get(key) {
            match checked_choice(v, allowed, &format!("round.{key}")) {
                Ok(t) => {
                    out.normalized.insert(key.to_string(), Value::from(t));
                }
                Err(e) => {
                    out.error = Some(e);
                    return out;
                }
            }
        }
    }
    let numbers: [(&str, Kind, Bound); 4] = [
        ("buffer_size", Kind::Integer, Bound::Ge(1.0)),
        ("max_staleness", Kind::Integer, Bound::Ge(0.0)),
        ("staleness_alpha", Kind::Number, Bound::Ge(0.0)),
        ("staleness_hinge", Kind::Integer, Bound::Ge(0.0)),
    ];
    for (key, kind, bound) in numbers {
        let Some(v) = r.get(key) else { continue };
        match checked(v, kind, bound, &format!("round.{key}")) {
            Ok(n) => {
                let n = if key == "staleness_alpha" { Num::Float(n.f()) } else { n };
                out.normalized.insert(key.to_string(), n.to_value());
            }
            Err(e) => {
                out.error = Some(e);
                return out;
            }
        }
    }
    out
}

/// `round.mode` buffered: the paradigm, the strategy and its buffered parameters
/// (`nerlFedConfig:validate_round_mode/1`), plus the runtime's warnings. Nothing in sync mode.
pub fn check_round_mode(c: &Collaboration) -> ParamCheck {
    let empty = IndexMap::new();
    let round = c.sections.get("round").unwrap_or(&empty);
    let mut out = check_round(round);
    if out.error.is_some() || out.normalized.get("mode").and_then(Value::as_str) != Some("buffered") {
        return out;
    }
    let paradigm = if c.paradigm.trim().is_empty() { "federated".to_string() } else { c.paradigm.trim().to_lowercase() };
    if paradigm != "federated" {
        out.error = Some(format!("round.mode buffered is supported by the federated paradigm only (paradigm is {paradigm})"));
        return out;
    }
    if let Some(s) = &c.strategy {
        let name = s.name.trim().to_lowercase();
        if STRATEGIES.contains(&name.as_str()) && !BUFFERED_STRATEGIES.contains(&name.as_str()) {
            out.error = Some(format!("round.mode buffered needs a linear strategy ({}), got {name}", BUFFERED_STRATEGIES.join(", ")));
            return out;
        }
        for key in buffered_params(&name) {
            if let Some(v) = s.params.get(*key) {
                if let Err(e) = checked(v, Kind::Number, Bound::Gt(0.0), &format!("strategy.params.{key}")) {
                    out.error = Some(e);
                    return out;
                }
            }
        }
    }
    let fraction = c.sections.get("participation").and_then(|p| p.get("fraction")).and_then(to_number).map(Num::f).unwrap_or(1.0);
    if fraction < 1.0 {
        out.warnings
            .push("participation.fraction is ignored with round.mode buffered (every active client trains and sends updates)".into());
    }
    let k = out.normalized.get("buffer_size").and_then(Value::as_i64).unwrap_or(2);
    let clients = c.roles.clients.as_ref().map(Vec::len).unwrap_or(0) as i64;
    if k > clients {
        out.warnings.push(format!(
            "round.buffer_size ({k}) is larger than the number of clients ({clients}): the buffer aggregates once every active client sent an update"
        ));
    }
    out
}

/// `topology.final_consensus` values of gossip collaborations (`final_consensus_modes`).
pub const FINAL_CONSENSUS_MODES: &[&str] = &["none", "average"];
/// Smallest `topology.consensus_timeout_ms` (nerlFed.hrl `FL_MIN_CONSENSUS_TIMEOUT_MS`).
pub const MIN_CONSENSUS_TIMEOUT_MS: f64 = 100.0;

/// Neighbours of a gossip peer, like `nerlFedConfig:neighbours/2` (ring, full, k_regular,
/// connection_map made symmetric).
pub fn gossip_neighbours(peer: &str, peers: &[String], topology: Option<&IndexMap<String, Value>>) -> Vec<String> {
    let Some(i) = peers.iter().position(|p| p == peer) else { return Vec::new() };
    let get = |k: &str| topology.and_then(|t| t.get(k));
    let graph = get("graph").map(|g| scalar_to_string(g).trim().to_lowercase()).unwrap_or_else(|| "ring".into());
    match graph.as_str() {
        "full" => peers.iter().filter(|p| *p != peer).cloned().collect(),
        "connection_map" => {
            let conn = get("connections").and_then(Value::as_object);
            let mut out: Vec<String> = conn.and_then(|m| m.get(peer)).map(str_list).unwrap_or_default();
            for (p, ns) in conn.into_iter().flatten() {
                if str_list(ns).iter().any(|n| n == peer) {
                    out.push(p.clone());
                }
            }
            out.sort();
            out.dedup();
            out.retain(|p| p != peer && peers.contains(p));
            out
        }
        g => {
            let half = if g == "k_regular" {
                let degree = get("degree").and_then(to_number).map(|n| n.f() as i64).unwrap_or(2);
                ((degree + 1) / 2).max(0) as usize
            } else {
                1
            };
            let n = peers.len();
            let mut idx: Vec<usize> = (1..=half).flat_map(|k| [(i + k) % n, (i + n * half - k) % n]).collect();
            idx.sort_unstable();
            idx.dedup();
            idx.into_iter().filter(|j| *j != i).map(|j| peers[j].clone()).collect()
        }
    }
}

/// `topology.final_consensus` and its keys checked like `nerlFedConfig:parse_topology/2`, and
/// the connected graph `final_consensus` average needs (gossip; `validate_roles/3`).
pub fn check_topology_consensus(c: &Collaboration) -> ParamCheck {
    let mut out = ParamCheck::default();
    let empty = IndexMap::new();
    let t = c.sections.get("topology").unwrap_or(&empty);
    if let Some(v) = t.get("final_consensus") {
        match checked_choice(v, FINAL_CONSENSUS_MODES, "topology.final_consensus") {
            Ok(m) => {
                out.normalized.insert("final_consensus".into(), Value::from(m));
            }
            Err(e) => {
                out.error = Some(e);
                return out;
            }
        }
    }
    if let Some(v) = t.get("consensus_tol") {
        match checked(v, Kind::Number, Bound::Gt(0.0), "topology.consensus_tol") {
            Ok(n) if n.f() < 1.0 => {
                out.normalized.insert("consensus_tol".into(), Num::Float(n.f()).to_value());
            }
            Ok(n) => {
                out.error = Some(format!("topology.consensus_tol must be in (0, 1), got {}", n.show()));
                return out;
            }
            Err(e) if e.contains("must be a number") => {
                out.error = Some(e);
                return out;
            }
            Err(_) => {
                let n = to_number(v).map(Num::show).unwrap_or_default();
                out.error = Some(format!("topology.consensus_tol must be in (0, 1), got {n}"));
                return out;
            }
        }
    }
    let ints = [("consensus_max_rounds", 1.0), ("consensus_timeout_ms", MIN_CONSENSUS_TIMEOUT_MS)];
    for (key, min) in ints {
        let Some(v) = t.get(key) else { continue };
        match checked(v, Kind::Integer, Bound::Ge(min), &format!("topology.{key}")) {
            Ok(n) => {
                out.normalized.insert(key.to_string(), n.to_value());
            }
            Err(e) => {
                out.error = Some(e);
                return out;
            }
        }
    }
    let average = out.normalized.get("final_consensus").and_then(Value::as_str) == Some("average");
    let peers = c.roles.peers.clone().unwrap_or_default();
    if average && c.paradigm.trim().eq_ignore_ascii_case("gossip") && !peers.is_empty() {
        let mut seen: Vec<String> = Vec::new();
        let mut frontier = vec![peers[0].clone()];
        while let Some(p) = frontier.pop() {
            if !seen.contains(&p) {
                frontier.extend(gossip_neighbours(&p, &peers, Some(t)));
                seen.push(p);
            }
        }
        let unreached: Vec<String> = peers.iter().filter(|p| !seen.contains(p)).cloned().collect();
        if !unreached.is_empty() {
            out.error = Some(format!(
                "topology.final_consensus average needs a connected graph: peer(s) [{}] cannot be reached from {}",
                unreached.join(","),
                peers[0]
            ));
        }
    }
    out
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FieldKind {
    Int,
    Float,
    Bool,
    Choice(&'static [&'static str]),
}

/// A typed field of a collaboration section.
#[derive(Clone, Copy, Debug)]
pub struct Field {
    pub key: &'static str,
    pub kind: FieldKind,
    pub default: &'static str,
    pub help: &'static str,
}

const fn f(key: &'static str, kind: FieldKind, default: &'static str, help: &'static str) -> Field {
    Field { key, kind, default, help }
}

/// Section name → fields, in the order the UI shows them.
pub const SECTIONS: &[(&str, &[Field])] = &[
    (
        "round",
        &[
            f("local_steps", FieldKind::Int, "50", "local training batches between synchronisations"),
            f("weighting", FieldKind::Choice(&["num_samples", "uniform", "label_counts"]), "num_samples", "how client models are weighted"),
            f("final_sync", FieldKind::Bool, "true", "synchronise once more when the phase ends"),
            f(
                "on_wait",
                FieldKind::Choice(&["buffer", "block", "continue"]),
                "buffer",
                "what clients do while waiting for the global model",
            ),
            f("buffer_batches", FieldKind::Int, "64", "batches buffered while waiting (on_wait=buffer)"),
            f(
                "mode",
                FieldKind::Choice(ROUND_MODES),
                "sync",
                "sync: rounds wait for the clients; buffered: asynchronous aggregation of every buffer_size updates (FedBuff)",
            ),
            f("buffer_size", FieldKind::Int, "2", "buffered: client updates aggregated together"),
            f("max_staleness", FieldKind::Int, "20", "buffered: updates older than this many model versions are dropped"),
            f(
                "staleness_weighting",
                FieldKind::Choice(STALENESS_WEIGHTINGS),
                "polynomial",
                "buffered: weight of an update s versions old: (1+s)^-alpha, 1, or hinge",
            ),
            f("staleness_alpha", FieldKind::Float, "0.5", "buffered: polynomial exponent / hinge slope"),
            f("staleness_hinge", FieldKind::Int, "4", "buffered: staleness up to which the hinge weight is 1"),
        ],
    ),
    (
        "participation",
        &[
            f("fraction", FieldKind::Float, "1.0", "fraction of clients sampled each round"),
            f("min_clients", FieldKind::Int, "1", "minimum clients needed to aggregate"),
            f("deadline_ms", FieldKind::Int, "30000", "round deadline; late clients are skipped"),
            f("seed", FieldKind::Int, "7", "sampling seed"),
        ],
    ),
    (
        "privacy",
        &[
            f(
                "mode",
                FieldKind::Choice(&["none", "central", "local"]),
                "none",
                "differential privacy: none, central (server adds noise) or local (clients add noise)",
            ),
            f("clip_norm", FieldKind::Float, "1.0", "L2 clipping norm of each update"),
            f("noise_multiplier", FieldKind::Float, "0.0", "Gaussian noise σ relative to clip_norm"),
        ],
    ),
    (
        "compression",
        &[
            f("uplink", FieldKind::Choice(UPLINK_CODECS), "none", "client → server precision (float16 halves traffic, int8 quarters it)"),
            f("downlink", FieldKind::Choice(DOWNLINK_CODECS), "none", "server → client precision"),
            f("delta", FieldKind::Bool, "false", "send weight deltas instead of full weights"),
        ],
    ),
    (
        "topology",
        &[
            f("graph", FieldKind::Choice(&["ring", "full", "k_regular", "connection_map"]), "ring", "gossip neighbourhood graph"),
            f("degree", FieldKind::Int, "2", "neighbours per peer (k_regular)"),
            f("mix_every_steps", FieldKind::Int, "20", "local steps between gossip exchanges"),
            f(
                "final_consensus",
                FieldKind::Choice(FINAL_CONSENSUS_MODES),
                "none",
                "average: when the data ends, peers average exactly and all end with the same model",
            ),
            f("consensus_tol", FieldKind::Float, "0.001", "final consensus: relative disagreement left before agreeing, in (0, 1)"),
            f("consensus_max_rounds", FieldKind::Int, "100", "final consensus: at most this many averaging rounds"),
            f("consensus_timeout_ms", FieldKind::Int, "60000", "final consensus: wait for a silent neighbour (>= 100 ms)"),
        ],
    ),
    ("evaluation", &[f("eval_model", FieldKind::Choice(&["global", "local"]), "global", "evaluate with the global or the local model")]),
];

/// compression.uplink codecs (src_py/autogen/JsonCollaborationDefinitions.py uplink_codecs).
pub const UPLINK_CODECS: &[&str] = &["none", "float16", "bfloat16", "int8", "int8_stochastic", "topk", "randk", "delta_int8"];
/// compression.downlink codecs (src_py/autogen/JsonCollaborationDefinitions.py downlink_codecs).
pub const DOWNLINK_CODECS: &[&str] = &["none", "float16", "bfloat16", "delta_int8"];

pub fn section_fields(section: &str) -> &'static [Field] {
    SECTIONS.iter().find(|(s, _)| *s == section).map(|(_, f)| *f).unwrap_or(&[])
}

/// Which sections are meaningful for a paradigm.
pub fn sections_for(paradigm: &str) -> Vec<&'static str> {
    match paradigm {
        "gossip" => vec!["round", "topology", "privacy", "compression", "evaluation"],
        "fusion" => vec!["round", "evaluation", "tiles"],
        _ => vec!["round", "participation", "privacy", "compression", "evaluation"],
    }
}

/// Plain title of a policy section (`round` → "Rounds").
pub fn section_title(name: &str) -> &str {
    match name {
        "round" => "Rounds",
        "participation" => "Participation",
        "privacy" => "Privacy",
        "compression" => "Compression",
        "evaluation" => "Evaluation",
        "topology" => "Gossip topology",
        "tiles" => "Image tiles",
        other => other,
    }
}

/// Member lists of a collaboration. `None` = key absent.
#[derive(Clone, Debug, PartialEq, Default)]
pub struct Roles {
    pub server: Option<Vec<String>>,
    pub clients: Option<Vec<String>>,
    pub aggregators: Option<IndexMap<String, Vec<String>>>,
    pub peers: Option<Vec<String>>,
    pub members: Option<Vec<String>>,
    pub fuser: Option<Vec<String>>,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Strategy {
    pub name: String,
    pub params: IndexMap<String, Value>,
    /// `params` was present when loaded (kept even when empty).
    pub has_params: bool,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Collaboration {
    pub name: String,
    pub paradigm: String,
    pub token: Option<String>,
    pub roles: Roles,
    pub strategy: Option<Strategy>,
    /// Optional sections (`round`, `participation`, …) with their JSON values.
    pub sections: IndexMap<String, IndexMap<String, Value>>,
    pub extras: Extras,
}

fn str_list(v: &Value) -> Vec<String> {
    match v {
        Value::Array(a) => a.iter().map(scalar_to_string).collect(),
        Value::String(s) => s.split(',').map(|x| x.trim().to_string()).filter(|x| !x.is_empty()).collect(),
        _ => Vec::new(),
    }
}

fn list_value(v: &[String]) -> Value {
    Value::Array(v.iter().map(|s| Value::String(s.clone())).collect())
}

const SECTION_KEYS: &[&str] = &["round", "participation", "privacy", "compression", "topology", "evaluation", "tiles"];

/// First 5 hex chars of sha256(name): the default collaboration token.
pub fn default_token(name: &str) -> String {
    sha256_hex(name)[..5].to_string()
}

impl Collaboration {
    pub fn new(name: &str, paradigm: &str) -> Collaboration {
        let mut c = Collaboration { name: name.into(), paradigm: paradigm.into(), ..Default::default() };
        match paradigm {
            "hierarchical" => {
                c.roles.server = Some(Vec::new());
                c.roles.aggregators = Some(IndexMap::new());
            }
            "gossip" => {
                c.roles.peers = Some(Vec::new());
                c.sections.insert(
                    "topology".into(),
                    IndexMap::from([("graph".to_string(), Value::from("ring")), ("degree".into(), Value::from(2))]),
                );
            }
            "fusion" => {
                c.roles.members = Some(Vec::new());
                c.roles.fuser = Some(Vec::new());
            }
            _ => {
                c.roles.server = Some(Vec::new());
                c.roles.clients = Some(Vec::new());
            }
        }
        if paradigm != "fusion" && paradigm != "gossip" {
            c.strategy = Some(Strategy { name: "fedavg".into(), ..Default::default() });
        }
        c.sections.insert("round".into(), IndexMap::from([("local_steps".to_string(), Value::from(50))]));
        c
    }

    pub fn from_value(v: &Value) -> Option<Collaboration> {
        let o = v.as_object()?;
        let mut c = Collaboration {
            name: o.get("name").map(scalar_to_string).unwrap_or_default(),
            paradigm: o.get("paradigm").map(scalar_to_string).unwrap_or_default(),
            token: o.get("token").map(scalar_to_string),
            ..Default::default()
        };
        if let Some(r) = o.get("roles").and_then(Value::as_object) {
            for (k, val) in r {
                let list_like = val.is_array() || val.is_string();
                match k.as_str() {
                    _ if !list_like && k != "aggregators" => {
                        c.roles.extras.insert(k.clone(), val.clone());
                    }
                    "server" => c.roles.server = Some(str_list(val)),
                    "clients" => c.roles.clients = Some(str_list(val)),
                    "peers" => c.roles.peers = Some(str_list(val)),
                    "members" => c.roles.members = Some(str_list(val)),
                    "fuser" => c.roles.fuser = Some(str_list(val)),
                    "aggregators" if val.is_object() => {
                        c.roles.aggregators = Some(val.as_object().into_iter().flatten().map(|(a, l)| (a.clone(), str_list(l))).collect());
                    }
                    _ => {
                        c.roles.extras.insert(k.clone(), val.clone());
                    }
                }
            }
        }
        if let Some(s) = o.get("strategy").and_then(Value::as_object) {
            c.strategy = Some(Strategy {
                name: s.get("name").map(scalar_to_string).unwrap_or_default(),
                params: s
                    .get("params")
                    .and_then(Value::as_object)
                    .map(|m| m.iter().map(|(k, v)| (k.clone(), v.clone())).collect())
                    .unwrap_or_default(),
                has_params: s.contains_key("params"),
                extras: s.iter().filter(|(k, _)| *k != "name" && *k != "params").map(|(k, v)| (k.clone(), v.clone())).collect(),
            });
        }
        for key in SECTION_KEYS {
            if let Some(m) = o.get(*key).and_then(Value::as_object) {
                c.sections.insert(key.to_string(), m.iter().map(|(k, v)| (k.clone(), v.clone())).collect());
            }
        }
        let known = ["name", "paradigm", "token"];
        // roles / strategy / sections that are not objects are kept as written
        let parsed_objects = |k: &str| k == "roles" || k == "strategy" || SECTION_KEYS.contains(&k);
        c.extras = o
            .iter()
            .filter(|(k, v)| !known.contains(&k.as_str()) && (!parsed_objects(k) || !v.is_object()))
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect();
        Some(c)
    }

    pub fn to_value(&self) -> Value {
        let mut o = Map::new();
        o.insert("name".into(), Value::String(self.name.clone()));
        o.insert("paradigm".into(), Value::String(self.paradigm.clone()));
        if let Some(t) = &self.token {
            o.insert("token".into(), Value::String(t.clone()));
        }
        let mut r = Map::new();
        let r_ = &self.roles;
        for (k, v) in
            [("server", &r_.server), ("clients", &r_.clients), ("peers", &r_.peers), ("members", &r_.members), ("fuser", &r_.fuser)]
        {
            if let Some(l) = v {
                r.insert(k.into(), list_value(l));
            }
        }
        if let Some(a) = &r_.aggregators {
            r.insert("aggregators".into(), Value::Object(a.iter().map(|(k, l)| (k.clone(), list_value(l))).collect()));
        }
        for (k, v) in &r_.extras {
            r.insert(k.clone(), v.clone());
        }
        if !self.extras.contains_key("roles") {
            o.insert("roles".into(), Value::Object(r));
        }
        if let Some(s) = &self.strategy {
            let mut m = Map::new();
            m.insert("name".into(), Value::String(s.name.clone()));
            if s.has_params || !s.params.is_empty() {
                m.insert("params".into(), Value::Object(s.params.iter().map(|(k, v)| (k.clone(), v.clone())).collect()));
            }
            for (k, v) in &s.extras {
                m.insert(k.clone(), v.clone());
            }
            o.insert("strategy".into(), Value::Object(m));
        }
        for key in SECTION_KEYS {
            if let Some(sec) = self.sections.get(*key) {
                o.insert(key.to_string(), Value::Object(sec.iter().map(|(k, v)| (k.clone(), v.clone())).collect()));
            }
        }
        for (k, v) in &self.extras {
            o.insert(k.clone(), v.clone());
        }
        Value::Object(o)
    }

    /// The `tiles` section as written (`docs/ImageTiles.md`), if any.
    pub fn tiles(&self) -> Option<Value> {
        self.sections
            .get(crate::tiles::KEY)
            .map(|m| Value::Object(m.iter().map(|(k, v)| (k.clone(), v.clone())).collect()))
            .or_else(|| self.extras.get(crate::tiles::KEY).cloned())
    }

    /// The parsed `tiles` section: `None` without one, `Some(Err)` when invalid.
    pub fn tiles_spec(&self) -> Option<Result<crate::tiles::TilesSpec, String>> {
        let t = self.tiles()?;
        Some(crate::tiles::parse(&t, self.roles.members.as_deref().unwrap_or_default(), &self.name))
    }

    pub fn effective_token(&self) -> String {
        self.token.clone().filter(|t| !t.trim().is_empty()).unwrap_or_else(|| default_token(&self.name))
    }

    /// A section value (with the catalogue default when absent).
    pub fn get(&self, section: &str, key: &str) -> Option<String> {
        if let Some(v) = self.sections.get(section).and_then(|s| s.get(key)) {
            return Some(scalar_to_string(v));
        }
        section_fields(section).iter().find(|f| f.key == key).map(|f| f.default.to_string())
    }

    /// Every worker referenced, with its role, in role order.
    pub fn members_with_roles(&self) -> Vec<(String, &'static str)> {
        let mut out = Vec::new();
        let r = &self.roles;
        for w in r.server.iter().flatten() {
            out.push((w.clone(), "server"));
        }
        if let Some(a) = &r.aggregators {
            for (agg, kids) in a {
                out.push((agg.clone(), "aggregator"));
                for k in kids {
                    out.push((k.clone(), "client"));
                }
            }
        }
        for w in r.clients.iter().flatten() {
            out.push((w.clone(), "client"));
        }
        for w in r.peers.iter().flatten() {
            out.push((w.clone(), "peer"));
        }
        for w in r.members.iter().flatten() {
            out.push((w.clone(), "member"));
        }
        for w in r.fuser.iter().flatten() {
            out.push((w.clone(), "fuser"));
        }
        out
    }

    pub fn members(&self) -> Vec<String> {
        let mut seen = HashSet::new();
        self.members_with_roles().into_iter().map(|(w, _)| w).filter(|w| seen.insert(w.clone())).collect()
    }

    pub fn role_of(&self, worker: &str) -> Option<String> {
        self.members_with_roles().into_iter().find(|(w, _)| w == worker).map(|(_, r)| r.to_string())
    }

    /// Participants that train (clients / peers / members / aggregator children).
    pub fn trainers(&self) -> Vec<String> {
        self.members_with_roles().into_iter().filter(|(_, r)| matches!(*r, "client" | "peer" | "member")).map(|(w, _)| w).collect()
    }

    /// Logical synchronisation edges (drawn as dashed lines).
    pub fn sync_edges(&self) -> Vec<(String, String)> {
        let r = &self.roles;
        let server = r.server.as_ref().and_then(|s| s.first()).cloned();
        let mut out = Vec::new();
        match self.paradigm.as_str() {
            "federated" => {
                if let Some(s) = &server {
                    for c in r.clients.iter().flatten() {
                        out.push((s.clone(), c.clone()));
                    }
                }
            }
            "hierarchical" => {
                for (agg, kids) in r.aggregators.iter().flatten() {
                    if let Some(s) = &server {
                        out.push((s.clone(), agg.clone()));
                    }
                    for k in kids {
                        out.push((agg.clone(), k.clone()));
                    }
                }
            }
            "gossip" => {
                let peers: Vec<String> = r.peers.clone().unwrap_or_default();
                let n = peers.len();
                let graph = self.get("topology", "graph").unwrap_or_else(|| "ring".into());
                let degree = self.get("topology", "degree").and_then(|d| d.parse::<usize>().ok()).unwrap_or(2);
                let mut set = HashSet::new();
                let mut add = |a: usize, b: usize| {
                    if a != b && set.insert((a.min(b), a.max(b))) {
                        out.push((peers[a.min(b)].clone(), peers[a.max(b)].clone()));
                    }
                };
                match graph.as_str() {
                    "full" => {
                        for a in 0..n {
                            for b in a + 1..n {
                                add(a, b);
                            }
                        }
                    }
                    "k_regular" => {
                        for a in 0..n {
                            for k in 1..=degree.div_ceil(2) {
                                add(a, (a + k) % n.max(1));
                            }
                        }
                    }
                    "connection_map" => {}
                    _ => {
                        if n == 2 {
                            add(0, 1);
                        } else {
                            for a in 0..n {
                                add(a, (a + 1) % n);
                            }
                        }
                    }
                }
            }
            "fusion" => {
                if let Some(fz) = r.fuser.as_ref().and_then(|f| f.first()) {
                    for m in r.members.iter().flatten() {
                        out.push((m.clone(), fz.clone()));
                    }
                }
            }
            _ => {}
        }
        out
    }

    pub fn rename(&mut self, old: &str, new: &str) {
        let fix = |l: &mut Option<Vec<String>>| {
            for x in l.iter_mut().flatten() {
                if x == old {
                    *x = new.to_string();
                }
            }
        };
        let r = &mut self.roles;
        fix(&mut r.server);
        fix(&mut r.clients);
        fix(&mut r.peers);
        fix(&mut r.members);
        fix(&mut r.fuser);
        if let Some(a) = r.aggregators.take() {
            r.aggregators = Some(
                a.into_iter()
                    .map(|(k, l)| {
                        (
                            if k == old { new.to_string() } else { k },
                            l.into_iter().map(|x| if x == old { new.to_string() } else { x }).collect(),
                        )
                    })
                    .collect(),
            );
        }
    }

    pub fn remove_worker(&mut self, w: &str) {
        let r = &mut self.roles;
        for l in [&mut r.server, &mut r.clients, &mut r.peers, &mut r.members, &mut r.fuser].into_iter().flatten() {
            l.retain(|x| x != w);
        }
        if let Some(a) = &mut r.aggregators {
            a.shift_remove(w);
            for kids in a.values_mut() {
                kids.retain(|x| x != w);
            }
        }
    }
}

/// Convert legacy federated workers (distributedSystemType 1–6 + token) into
/// collaborations. Returns the number of collaborations created.
pub fn convert_legacy(dc: &mut DistributedConfig) -> usize {
    let mut groups: IndexMap<String, (Vec<String>, Vec<String>, String)> = IndexMap::new();
    for w in &dc.workers {
        let t = w.model.distributed_system_type.as_str();
        let token = w.model.distributed_system_token.trim().to_string();
        let entry = || (Vec::new(), Vec::new(), String::new());
        match t {
            "1" | "3" | "5" => {
                let g = groups.entry(token).or_insert_with(entry);
                g.1.push(w.name.clone());
                if g.2.is_empty() {
                    g.2 = w.model.distributed_system_args.clone();
                }
            }
            "2" | "4" | "6" => {
                let g = groups.entry(token).or_insert_with(entry);
                g.0.push(w.name.clone());
                if g.2.is_empty() {
                    g.2 = w.model.distributed_system_args.clone();
                }
            }
            _ => {}
        }
    }
    let mut created = 0;
    for (token, (servers, clients, args)) in groups {
        let name = format!("fed_{token}");
        let mut c = Collaboration::new(&name, "federated");
        c.token = Some(token.clone());
        c.roles.server = Some(servers.clone());
        c.roles.clients = Some(clients.clone());
        if let Some(n) = args.split(',').find_map(|kv| kv.trim().strip_prefix("SyncMaxCount=")).and_then(|n| n.trim().parse::<i64>().ok()) {
            c.sections.entry("round".into()).or_default().insert("local_steps".into(), Value::from(n));
        }
        for w in dc.workers.iter_mut().filter(|w| servers.contains(&w.name) || clients.contains(&w.name)) {
            w.model.distributed_system_type = "0".into();
            w.model.distributed_system_token = "none".into();
            w.model.distributed_system_args = String::new();
        }
        dc.collaborations.push(c);
        created += 1;
    }
    created
}

/// Tile shape `[C, H, W]` of a legacy tile model: its `reshape(shape=CxHxW)`
/// layer, else a 4-dimensional `input_tensor_shape`.
fn legacy_tile_shape(w: &crate::worker::Worker) -> Option<[u32; 3]> {
    let spec = &w.torch_model_spec;
    if let Some(i) = spec.find("reshape(shape=") {
        let rest = &spec[i + "reshape(shape=".len()..];
        let dims = crate::tiles::parse_dims_text(&rest[..rest.find(')')?])?;
        return match dims.as_slice() {
            [c, h, w] => Some([*c, *h, *w]),
            [h, w] => Some([1, *h, *w]),
            _ => None,
        };
    }
    let shape = w.train_params.get("input_tensor_shape").and_then(crate::tiles::shape_list)?;
    match shape.as_slice() {
        [_, c, h, w] => Some([*c as u32, *h as u32, *w as u32]),
        _ => None,
    }
}

/// Convert legacy tile groups (`distributedSystemType` 7, one token per
/// group of workers that share an image) into fusion collaborations that vote
/// (majority, like the offline hard vote), each with a generated fuser worker
/// on the client of its first member. When the members' tile shape is known
/// (`reshape(shape=CxHxW)`), a `tiles` section stacks the tiles as rows of
/// one image. Returns one note per collaboration (what changed, what to do).
pub fn convert_legacy_tiles(dc: &mut DistributedConfig) -> Vec<String> {
    let mut groups: IndexMap<String, Vec<String>> = IndexMap::new();
    for w in dc.workers.iter().filter(|w| w.model.distributed_system_type.trim() == "7") {
        groups.entry(w.model.distributed_system_token.trim().to_string()).or_default().push(w.name.clone());
    }
    let mut notes = Vec::new();
    for (token, mut members) in groups {
        members.sort();
        let first = members[0].clone();
        let fuser = if dc.worker_index("fuser").is_none() { "fuser".to_string() } else { dc.next_free_name("fuser_") };
        let Some(model) = dc.workers.iter().find(|w| w.name == first).map(|w| w.model.clone()) else { continue };
        let shape = legacy_tile_shape(&model);
        let mut fuser_model = model.clone();
        fuser_model.distributed_system_type = "0".into();
        fuser_model.distributed_system_token = "none".into();
        fuser_model.distributed_system_args = String::new();
        dc.workers.push(crate::dc::DcWorker { name: fuser.clone(), model: fuser_model, ..Default::default() });
        if let Some(client) = dc.clients.iter_mut().find(|c| c.workers.contains(&first)) {
            client.workers.push(fuser.clone());
        }
        for w in dc.workers.iter_mut().filter(|w| members.contains(&w.name)) {
            w.model.distributed_system_type = "0".into();
            w.model.distributed_system_token = "none".into();
            w.model.distributed_system_args = String::new();
        }
        let name = format!("tiles_{token}");
        let mut c = Collaboration::new(&name, "fusion");
        c.roles.members = Some(members.clone());
        c.roles.fuser = Some(vec![fuser.clone()]);
        c.strategy = Some(Strategy { name: "majority".into(), ..Default::default() });
        let mut note = format!("{name}: {} vote, fused by {fuser}", members.join(", "));
        if let Some([ch, th, tw]) = shape {
            let rows = members.len() as u32;
            c.sections.insert(
                crate::tiles::KEY.into(),
                IndexMap::from([
                    ("image".to_string(), Value::from(format!("{ch}x{}x{tw}", th * rows))),
                    ("grid".to_string(), Value::from(format!("{rows}x1"))),
                    ("overlap".to_string(), Value::from(0)),
                ]),
            );
            note.push_str(&format!(
                "; tiles {ch}x{th}x{tw} stacked as rows of a {ch}x{}x{tw} image: stream whole images ({} values per sample) from one source to all members",
                th * rows,
                ch * th * rows * tw
            ));
        } else {
            note.push_str("; no tile shape found: the members keep receiving their own sources' rows");
        }
        dc.collaborations.push(c);
        notes.push(note);
    }
    notes
}

/// Whether a gossip edge set is connected over `nodes`.
pub fn connected(nodes: &[String], edges: &[(String, String)]) -> bool {
    if nodes.len() <= 1 {
        return true;
    }
    let mut adj: HashMap<&str, Vec<&str>> = HashMap::new();
    for (a, b) in edges {
        adj.entry(a).or_default().push(b);
        adj.entry(b).or_default().push(a);
    }
    let mut seen = HashSet::from([nodes[0].as_str()]);
    let mut q = VecDeque::from([nodes[0].as_str()]);
    while let Some(n) = q.pop_front() {
        for m in adj.get(n).into_iter().flatten() {
            if seen.insert(m) {
                q.push_back(m);
            }
        }
    }
    nodes.iter().all(|n| seen.contains(n.as_str()))
}

#[cfg(test)]
mod tests {
    /// The shared golden vectors of the runtime (nerlFedConfig_tests, test_collaboration_params.py).
    #[test]
    fn strategy_and_participation_params_match_the_runtime_golden_file() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_erl/NerlnetApp/test/data/collab/params_golden.json");
        let text = std::fs::read_to_string(&path).expect("params_golden.json");
        let golden: Value = serde_json::from_str(&text).unwrap();
        let cases = golden["cases"].as_array().unwrap();
        assert!(cases.len() >= 20);
        for case in cases {
            let to_map =
                |v: &Value| -> IndexMap<String, Value> { v.as_object().unwrap().iter().map(|(k, v)| (k.clone(), v.clone())).collect() };
            let chk = if let Some(strategy) = case.get("strategy").and_then(Value::as_str) {
                check_strategy_params(strategy, &to_map(&case["params"]))
            } else {
                check_participation(&to_map(&case["participation"]))
            };
            assert_eq!(chk.error.as_deref(), case["error"].as_str(), "{case}");
            if let Some(norm) = case.get("normalized").and_then(Value::as_object) {
                for (k, want) in norm {
                    let got = chk.normalized.get(k).unwrap_or_else(|| panic!("{k} missing: {case}"));
                    assert_eq!(got.is_i64(), want.is_i64(), "{k} integer-ness: {case}");
                    let (g, w) = (got.as_f64().unwrap(), want.as_f64().unwrap());
                    assert!((g - w).abs() < 1e-12, "{k}: {g} != {w}: {case}");
                }
            }
            if let Some(w) = case.get("warning").and_then(Value::as_str) {
                assert!(chk.warnings.iter().any(|x| x == w), "{case}: {:?}", chk.warnings);
            }
        }
    }

    /// round.mode (sync | buffered): the shared golden vectors of the runtime
    /// (nerlFedBuffer_tests, test_collaboration_params.py).
    #[test]
    fn round_mode_matches_the_runtime_golden_file() {
        let path =
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_erl/NerlnetApp/test/data/collab/round_mode_golden.json");
        let golden: Value = serde_json::from_str(&std::fs::read_to_string(&path).expect("round_mode_golden.json")).unwrap();
        let cases = golden["cases"].as_array().unwrap();
        assert!(cases.len() >= 20);
        for case in cases {
            let paradigm = case.get("paradigm").and_then(Value::as_str).unwrap_or("federated");
            let roles = match paradigm {
                "hierarchical" => serde_json::json!({"server": "ws", "aggregators": {"agg": ["w1", "w2"]}}),
                "gossip" => serde_json::json!({"peers": ["w1", "w2"]}),
                _ => serde_json::json!({"server": "ws", "clients": ["w1", "w2"]}),
            };
            let mut entry = serde_json::json!({"name": "fedB", "paradigm": paradigm, "roles": roles});
            for key in ["strategy", "round", "participation"] {
                if let Some(v) = case.get(key) {
                    entry[key] = v.clone();
                }
            }
            let c = Collaboration::from_value(&entry).expect("collaboration");
            let strategy = c.strategy.clone().unwrap_or(Strategy { name: "fedavg".into(), ..Default::default() });
            let params = check_strategy_params(&strategy.name, &strategy.params);
            let round = check_round_mode(&c);
            let error = params.error.clone().or(round.error.clone());
            assert_eq!(error.as_deref(), case["error"].as_str(), "{case}");
            if error.is_some() {
                continue;
            }
            for (k, want) in case.get("normalized").and_then(Value::as_object).into_iter().flatten() {
                let got = round.normalized.get(k).cloned().unwrap_or_else(|| {
                    let d = section_fields("round").iter().find(|f| f.key == k).expect("round field").default;
                    serde_json::from_str(d).unwrap_or(Value::from(d))
                });
                match want {
                    Value::String(w) => assert_eq!(got.as_str(), Some(w.as_str()), "{k}: {case}"),
                    _ => {
                        assert_eq!(got.is_i64(), want.is_i64(), "{k} integer-ness: {case}");
                        assert!((got.as_f64().unwrap() - want.as_f64().unwrap()).abs() < 1e-12, "{k}: {case}");
                    }
                }
            }
            let buffered = round.normalized.get("mode").and_then(Value::as_str) == Some("buffered");
            let skipped: Vec<String> =
                buffered_params(&strategy.name).iter().map(|k| format!("strategy.params {k} is not used by {}", strategy.name)).collect();
            let warnings: Vec<String> =
                params.warnings.into_iter().filter(|w| !(buffered && skipped.contains(w))).chain(round.warnings).collect();
            if let Some(w) = case.get("warning").and_then(Value::as_str) {
                assert!(warnings.iter().any(|x| x == w), "missing warning {w}: {warnings:?}");
            }
            if let Some(w) = case.get("no_warning").and_then(Value::as_str) {
                assert!(!warnings.iter().any(|x| x == w), "unexpected warning {w}");
            }
        }
    }

    #[test]
    fn round_mode_choices_match_the_autogen_definitions() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_py/autogen/JsonCollaborationDefinitions.py");
        let text = std::fs::read_to_string(&path).expect("JsonCollaborationDefinitions.py");
        let list = |name: &str| -> Vec<String> {
            let start = text.find(&format!("(\"{name}\"")).unwrap_or_else(|| panic!("{name} missing"));
            let rest = &text[start..];
            let (open, close) = (rest.find('[').unwrap(), rest.find(']').unwrap());
            rest[open + 1..close].split(',').map(|v| v.trim().trim_matches('"').to_string()).filter(|v| !v.is_empty()).collect()
        };
        assert_eq!(list("round_modes"), ROUND_MODES);
        assert_eq!(list("staleness_weightings"), STALENESS_WEIGHTINGS);
        assert!(BUFFERED_STRATEGIES.iter().all(|s| STRATEGIES.contains(s)));
    }

    /// topology.final_consensus: the shared golden vectors of the runtime
    /// (nerlFedGossipConsensus_tests, test_collaboration_params.py).
    #[test]
    fn final_consensus_matches_the_runtime_golden_file() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_erl/NerlnetApp/test/data/collab/consensus_golden.json");
        let golden: Value = serde_json::from_str(&std::fs::read_to_string(&path).expect("consensus_golden.json")).unwrap();
        let cases = golden["cases"].as_array().unwrap();
        assert!(cases.len() > 5);
        for case in cases {
            let entry = serde_json::json!({"name": "gc", "paradigm": "gossip", "roles": {"peers": ["p1", "p2", "p3", "p4"]},
                                           "topology": case["topology"]});
            let c = Collaboration::from_value(&entry).expect("collaboration");
            let chk = check_topology_consensus(&c);
            assert_eq!(chk.error.as_deref(), case["error"].as_str(), "{case}");
            if chk.error.is_some() {
                continue;
            }
            for (k, want) in case.get("normalized").and_then(Value::as_object).into_iter().flatten() {
                // checked keys are normalized; others (graph) are kept as given, else the field default
                let got = chk.normalized.get(k).or_else(|| case["topology"].get(k)).cloned().unwrap_or_else(|| {
                    let d = section_fields("topology").iter().find(|f| f.key == k).expect("topology field").default;
                    serde_json::from_str(d).unwrap_or(Value::from(d))
                });
                match want {
                    Value::String(w) => assert_eq!(got.as_str(), Some(w.as_str()), "{k}: {case}"),
                    _ => {
                        assert_eq!(got.is_i64(), want.is_i64(), "{k} integer-ness: {case}");
                        assert!((got.as_f64().unwrap() - want.as_f64().unwrap()).abs() < 1e-12, "{k}: {case}");
                    }
                }
            }
        }
    }

    #[test]
    fn final_consensus_modes_match_the_autogen_definitions() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_py/autogen/JsonCollaborationDefinitions.py");
        let text = std::fs::read_to_string(&path).expect("JsonCollaborationDefinitions.py");
        let start = text.find("(\"final_consensus_modes\"").expect("final_consensus_modes missing");
        let rest = &text[start..];
        let (open, close) = (rest.find('[').unwrap(), rest.find(']').unwrap());
        let list: Vec<String> =
            rest[open + 1..close].split(',').map(|v| v.trim().trim_matches('"').to_string()).filter(|v| !v.is_empty()).collect();
        assert_eq!(list, FINAL_CONSENSUS_MODES);
        let peers: Vec<String> = ["a", "b", "c", "d", "e"].iter().map(|s| s.to_string()).collect();
        let topo = |v: Value| v.as_object().unwrap().iter().map(|(k, v)| (k.clone(), v.clone())).collect::<IndexMap<String, Value>>();
        assert_eq!(gossip_neighbours("a", &peers, None), ["b", "e"]);
        assert_eq!(
            gossip_neighbours("a", &peers, Some(&topo(serde_json::json!({"graph": "k_regular", "degree": 4})))),
            ["b", "c", "d", "e"]
        );
        let conn = topo(serde_json::json!({"graph": "connection_map", "connections": {"a": ["b"], "b": ["c"]}}));
        assert_eq!(gossip_neighbours("b", &peers, Some(&conn)), ["a", "c"]);
    }

    /// The codec choices offered are the runtime's (the generator of collaboration_definitions_ag.hrl).
    #[test]
    fn compression_codecs_match_the_autogen_definitions() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_py/autogen/JsonCollaborationDefinitions.py");
        let text = std::fs::read_to_string(&path).expect("JsonCollaborationDefinitions.py");
        let list = |name: &str| -> Vec<String> {
            let start = text.find(&format!("(\"{name}\"")).unwrap_or_else(|| panic!("{name} missing"));
            let rest = &text[start..];
            let (open, close) = (rest.find('[').unwrap(), rest.find(']').unwrap());
            rest[open + 1..close].split(',').map(|v| v.trim().trim_matches('"').to_string()).filter(|v| !v.is_empty()).collect()
        };
        assert_eq!(list("uplink_codecs"), UPLINK_CODECS);
        assert_eq!(list("downlink_codecs"), DOWNLINK_CODECS);
        let choices = |key: &str| match section_fields("compression").iter().find(|f| f.key == key).map(|f| &f.kind) {
            Some(FieldKind::Choice(c)) => c.to_vec(),
            _ => panic!("{key} is not a choice"),
        };
        assert_eq!(choices("uplink"), UPLINK_CODECS);
        assert_eq!(choices("downlink"), DOWNLINK_CODECS);
    }

    #[test]
    fn offered_parameter_names_are_the_ones_the_runtime_reads() {
        let all: Vec<&str> = STRATEGIES.iter().flat_map(|s| strategy_params(s).iter().map(|p| p.0)).collect();
        for old in ["server_momentum", "trim_ratio", "multi_k"] {
            assert!(!all.contains(&old), "{old}");
        }
        assert!(strategy_params("fedadagrad").iter().any(|p| p.0 == "beta1"));
        // every offered default passes the runtime's rules
        for s in STRATEGIES {
            let params = strategy_params(s).iter().map(|(k, d, _)| (k.to_string(), Value::from(*d))).collect();
            let chk = check_strategy_params(s, &params);
            assert_eq!(chk.error, None, "{s}");
            assert!(chk.warnings.is_empty(), "{s}: {:?}", chk.warnings);
        }
    }

    #[test]
    fn legacy_parameter_names_are_renamed_on_load() {
        let text = r#"{"devices": [], "collaborations": [
            {"name": "fl", "paradigm": "federated", "strategy": {"name": "fedavgm", "params": {"server_lr": 1.0, "server_momentum": 0.8}}},
            {"name": "tm", "paradigm": "federated", "strategy": {"name": "trimmed_mean", "params": {"trim_ratio": 0.2}}},
            {"name": "mk", "paradigm": "federated", "strategy": {"name": "multi_krum", "params": {"multi_k": 3, "m": 4}}}
        ]}"#;
        let (dc, warnings) = crate::DistributedConfig::from_json_str(text).unwrap();
        let p = |i: usize| dc.collaborations[i].strategy.as_ref().unwrap().params.clone();
        assert_eq!(p(0).keys().collect::<Vec<_>>(), ["server_lr", "momentum"]);
        assert_eq!(p(0)["momentum"], Value::from(0.8));
        assert_eq!(p(1)["beta"], Value::from(0.2));
        assert_eq!(p(2)["m"], Value::from(4));
        assert!(!p(2).contains_key("multi_k"));
        assert!(warnings.iter().any(|w| w.contains("server_momentum renamed to momentum")), "{warnings:?}");
        assert!(warnings.iter().any(|w| w.contains("multi_k dropped")), "{warnings:?}");
    }

    use super::*;

    /// Legacy type-7 tile groups become voting fusion collaborations with a fuser.
    #[test]
    fn legacy_tile_groups_become_fusion_with_tiles() {
        let path =
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/tiles3_mnist_example/dc_12w_12c_13d_4s_4r_tiles_rr.json");
        let (mut dc, _) = DistributedConfig::from_json_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        let before = dc.workers.len();
        let notes = convert_legacy_tiles(&mut dc);
        assert_eq!(notes.len(), 4, "{notes:?}");
        assert_eq!(dc.workers.len(), before + 4);
        assert!(dc.workers.iter().all(|w| w.model.distributed_system_type != "7"));
        let c = dc.collaborations.iter().find(|c| c.name == "tiles_t_cl0").unwrap();
        assert_eq!(c.paradigm, "fusion");
        assert_eq!(c.roles.fuser.as_deref(), Some(&["fuser".to_string()][..]));
        assert_eq!(c.strategy.as_ref().unwrap().name, "majority");
        let spec = c.tiles_spec().unwrap().unwrap();
        assert_eq!((spec.image, spec.grid, spec.tile()), ([1, 27, 28], [3, 1], (9, 28)));
        // the fuser sits with the first member and the result validates
        let fuser_client = dc.clients.iter().find(|cl| cl.workers.contains(&"fuser".to_string())).unwrap();
        assert!(fuser_client.workers.contains(&c.roles.members.as_ref().unwrap()[0]));
        let errors: Vec<_> = crate::validate::validate_collaborations(&dc, None)
            .into_iter()
            .filter(|i| i.severity == crate::validate::Severity::Error)
            .collect();
        assert!(errors.is_empty(), "{errors:#?}");
        // and the converted file loads again
        let text = dc.to_json_string(true);
        let (again, _) = DistributedConfig::from_json_str(&text).unwrap();
        assert_eq!(again.collaborations.len(), dc.collaborations.len());
    }

    #[test]
    fn non_object_roles_and_strategy_roundtrip() {
        let v = serde_json::json!({"name": "g", "paradigm": "federated", "roles": "w1,w2", "strategy": "fedavg"});
        let c = Collaboration::from_value(&v).unwrap();
        assert_eq!(c.to_value(), v);
        let v = serde_json::json!({"name": "g", "paradigm": "federated",
            "roles": {"server": ["w1"], "clients": ["w2"], "peers": 3}, "strategy": {"name": "fedavg"}});
        let c = Collaboration::from_value(&v).unwrap();
        assert_eq!(c.to_value(), v);
    }

    #[test]
    fn roundtrip_and_edges() {
        let v = serde_json::json!({
            "name": "fedA", "paradigm": "hierarchical",
            "roles": {"server": ["wg"], "aggregators": {"aggA": ["w1", "w2"], "aggB": ["w3"]}},
            "strategy": {"name": "fedadam", "params": {"server_lr": 0.01}},
            "round": {"local_steps": 50, "final_sync": true},
            "custom": 1
        });
        let c = Collaboration::from_value(&v).unwrap();
        assert_eq!(c.to_value(), v);
        assert_eq!(c.sync_edges().len(), 5);
        assert_eq!(c.role_of("aggA").as_deref(), Some("aggregator"));
        assert_eq!(c.effective_token(), default_token("fedA"));
        assert_eq!(default_token("fedA").len(), 5);
    }

    #[test]
    fn gossip_graphs() {
        let mut c = Collaboration::new("g", "gossip");
        c.roles.peers = Some((1..=5).map(|i| format!("w{i}")).collect());
        assert_eq!(c.sync_edges().len(), 5); // ring
        assert!(connected(&c.members(), &c.sync_edges()));
        c.sections.get_mut("topology").unwrap().insert("graph".into(), Value::from("full"));
        assert_eq!(c.sync_edges().len(), 10);
    }

    #[test]
    fn legacy_conversion() {
        let mut dc = DistributedConfig::new_default();
        let mut s = dc.workers[0].clone();
        s.name = "ws".into();
        dc.workers[0].model.distributed_system_type = "1".into();
        dc.workers[0].model.distributed_system_token = "9922u".into();
        dc.workers[0].model.distributed_system_args = "SyncMaxCount=30".into();
        s.model.distributed_system_type = "2".into();
        s.model.distributed_system_token = "9922u".into();
        dc.workers.push(s);
        assert_eq!(convert_legacy(&mut dc), 1);
        let c = &dc.collaborations[0];
        assert_eq!(c.roles.server.as_deref(), Some(&["ws".to_string()][..]));
        assert_eq!(c.get("round", "local_steps").as_deref(), Some("30"));
        assert!(dc.workers.iter().all(|w| w.model.distributed_system_type == "0"));
        assert_eq!(dc.workers[0].model.sha(), dc.workers[1].model.sha());
    }
}
