//! Advanced `nerlnetSettings` keys of a DC (transport, flow control, queue
//! limits, results format, worker batch timeout, routing).
//!
//! The schema mirrors `src_erl/NerlnetApp/src/nerlSettings.erl` (`schema/0`)
//! and the defaults of `nerlSettings.hrl`: same key names, types, defaults and
//! ranges. Values live in [`crate::Settings::extras`] exactly as they were
//! written (numbers stay numbers, numeric strings stay strings), so files
//! round-trip unchanged; an absent key means "use the runtime default".
//!
//! Conversion rules are those of `nerlSettings:convert/3`: integers accept a
//! JSON integer, an integral float or a numeric string; booleans and
//! enumerations accept strings (case-insensitive, trimmed). Unknown keys are
//! ignored by the runtime and preserved here.

use crate::dc::Extras;
use crate::pyjson::scalar_to_string;
use serde_json::{Map, Value};

/// Type of a setting (`nerlSettings` schema types).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    /// Integer > 0.
    PosInt,
    /// Integer >= 0.
    NonNegInt,
    /// Integer in `[min, max]`.
    IntRange(i64, i64),
    Bool,
    Enum(&'static [&'static str]),
}

/// One advanced setting.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Spec {
    /// Path inside `nerlnetSettings` (e.g. `["transport", "queueLimits", "fl"]`).
    pub path: &'static [&'static str],
    pub kind: Kind,
    /// Runtime default as text (`nerlSettings.hrl`).
    pub default: &'static str,
    /// Group id (see [`GROUPS`]).
    pub group: &'static str,
}

impl Spec {
    /// Key of the friendly label (`settings.transport.wire`).
    pub fn label_key(&self) -> String {
        format!("settings.{}", self.path.join("."))
    }

    /// Full JSON path (`nerlnetSettings.transport.wire`).
    pub fn json_path(&self) -> String {
        format!("nerlnetSettings.{}", self.path.join("."))
    }
}

pub const NS_TRANSPORT_WIRES: &[&str] = &["legacy", "frame"];
pub const NS_RESULTS_FORMATS: &[&str] = &["auto", "json", "nres1"];
pub const NS_FAILOVER_REVERTS: &[&str] = &["never", "auto"];

/// `(group id, title)` in display order.
pub const GROUPS: &[(&str, &str)] = &[
    ("general", "Workers"),
    ("transport", "Transport"),
    ("queueLimits", "Queue limits per traffic class"),
    ("flowControl", "Flow control"),
    ("results", "Results"),
    ("routing", "Routing"),
    ("failover", "Router failover"),
];

const fn spec(path: &'static [&'static str], kind: Kind, default: &'static str, group: &'static str) -> Spec {
    Spec { path, kind, default, group }
}

/// Every advanced setting, in `nerlSettings:schema/0` order.
pub const SPECS: &[Spec] = &[
    spec(&["workerBatchTimeoutMs"], Kind::NonNegInt, "120000", "general"),
    spec(&["transport", "wire"], Kind::Enum(NS_TRANSPORT_WIRES), "legacy", "transport"),
    spec(&["transport", "localFastPath"], Kind::Bool, "false", "transport"),
    spec(&["transport", "maxChunkBytes"], Kind::PosInt, "1048576", "transport"),
    spec(&["transport", "pipelining"], Kind::PosInt, "2", "transport"),
    spec(&["transport", "seed"], Kind::NonNegInt, "0", "transport"),
    spec(&["transport", "queueLimits", "control"], Kind::NonNegInt, "0", "queueLimits"),
    spec(&["transport", "queueLimits", "fl"], Kind::NonNegInt, "64", "queueLimits"),
    spec(&["transport", "queueLimits", "data"], Kind::NonNegInt, "256", "queueLimits"),
    spec(&["transport", "queueLimits", "bulk"], Kind::NonNegInt, "16", "queueLimits"),
    spec(&["flowControl", "enabled"], Kind::Bool, "false", "flowControl"),
    spec(&["flowControl", "initialCredits"], Kind::PosInt, "8", "flowControl"),
    spec(&["flowControl", "creditBatch"], Kind::PosInt, "4", "flowControl"),
    spec(&["flowControl", "creditWaitMs"], Kind::NonNegInt, "5000", "flowControl"),
    spec(&["results", "format"], Kind::Enum(NS_RESULTS_FORMATS), "auto", "results"),
    spec(&["results", "chunkBytes"], Kind::PosInt, "4194304", "results"),
    spec(&["results", "flushIntervalMs"], Kind::PosInt, "2000", "results"),
    spec(&["routing", "ttl"], Kind::IntRange(2, 255), "16", "routing"),
    spec(&["routing", "routeStats"], Kind::Bool, "false", "routing"),
    spec(&["routing", "failover", "failThreshold"], Kind::PosInt, "3", "failover"),
    spec(&["routing", "failover", "holdDownMs"], Kind::NonNegInt, "5000", "failover"),
    spec(&["routing", "failover", "revert"], Kind::Enum(NS_FAILOVER_REVERTS), "never", "failover"),
    spec(&["routing", "failover", "revertQuietMs"], Kind::NonNegInt, "1000", "failover"),
];

/// Object keys of the schema (`transport`, `transport.queueLimits`, …).
const OBJECTS: &[&[&str]] =
    &[&["transport"], &["transport", "queueLimits"], &["flowControl"], &["results"], &["routing"], &["routing", "failover"]];

/// Keys handled by [`crate::Settings`] itself.
const BASIC_KEYS: &[&str] = &["frequency", "batchSize"];

pub fn spec_of(path: &[&str]) -> Option<&'static Spec> {
    SPECS.iter().find(|s| s.path == path)
}

/// The stored value of a setting, if any.
pub fn get<'a>(extras: &'a Extras, path: &[&str]) -> Option<&'a Value> {
    let (first, rest) = path.split_first()?;
    let mut v = extras.get(*first)?;
    for k in rest {
        v = v.as_object()?.get(*k)?;
    }
    Some(v)
}

/// The stored value as text (`None` when absent).
pub fn get_text(extras: &Extras, path: &[&str]) -> Option<String> {
    get(extras, path).map(scalar_to_string)
}

/// The value the runtime uses: the stored one when valid, else the default.
pub fn effective(extras: &Extras, s: &Spec) -> String {
    match get(extras, s.path) {
        Some(v) => convert(s.kind, v).unwrap_or_else(|_| s.default.to_string()),
        None => s.default.to_string(),
    }
}

/// Integer, integral float or numeric string (`nerlSettings:to_integer/1`).
fn to_integer(v: &Value) -> Option<i64> {
    match v {
        Value::Number(n) => n.as_i64().or_else(|| n.as_f64().filter(|f| f.fract() == 0.0 && f.abs() < 9.0e15).map(|f| f as i64)),
        Value::String(s) => s.trim().parse::<i64>().ok(),
        _ => None,
    }
}

/// Lower-case form of strings and booleans (`nerlSettings:normalize/1`).
fn normalize(v: &Value) -> Option<String> {
    match v {
        Value::Bool(b) => Some(b.to_string()),
        Value::Null => Some("null".into()),
        Value::String(s) => Some(s.trim().to_lowercase()),
        _ => None,
    }
}

/// Canonical text of a valid value, or the reason it is refused.
pub fn convert(kind: Kind, v: &Value) -> Result<String, String> {
    let shown = || match v {
        Value::String(s) => format!("'{s}'"),
        other => other.to_string(),
    };
    match kind {
        Kind::PosInt => match to_integer(v) {
            Some(i) if i > 0 => Ok(i.to_string()),
            Some(_) => Err(format!("{} must be a positive whole number", shown())),
            None => Err(format!("{} is not a whole number", shown())),
        },
        Kind::NonNegInt => match to_integer(v) {
            Some(i) if i >= 0 => Ok(i.to_string()),
            Some(_) => Err(format!("{} must be 0 or more", shown())),
            None => Err(format!("{} is not a whole number", shown())),
        },
        Kind::IntRange(lo, hi) => match to_integer(v) {
            Some(i) if (lo..=hi).contains(&i) => Ok(i.to_string()),
            Some(_) => Err(format!("{} must be between {lo} and {hi}", shown())),
            None => Err(format!("{} is not a whole number", shown())),
        },
        Kind::Bool => match normalize(v).as_deref() {
            Some("true") => Ok("true".into()),
            Some("false") => Ok("false".into()),
            _ => Err(format!("{} must be true or false", shown())),
        },
        Kind::Enum(allowed) => match normalize(v) {
            Some(n) if allowed.contains(&n.as_str()) => Ok(n),
            _ => Err(format!("{} must be one of {}", shown(), allowed.join(", "))),
        },
    }
}

fn object_at<'a>(extras: &'a mut Extras, path: &[&str]) -> Option<&'a mut Map<String, Value>> {
    let (first, rest) = path.split_first()?;
    let entry = extras.entry(first.to_string()).or_insert_with(|| Value::Object(Map::new()));
    if !entry.is_object() {
        return None;
    }
    let mut obj = entry.as_object_mut()?;
    for k in rest {
        let e = obj.entry(k.to_string()).or_insert_with(|| Value::Object(Map::new()));
        if !e.is_object() {
            return None;
        }
        obj = e.as_object_mut()?;
    }
    Some(obj)
}

/// Store `text` for a setting. An empty text removes the key (back to the
/// default). Integers keep the JSON type already stored (a number stays a
/// number); new values are written as strings like the other DC fields.
/// Booleans are JSON booleans unless a string was stored. Returns `false`
/// when a parent key holds something other than an object (nothing changes).
pub fn set(extras: &mut Extras, s: &Spec, text: &str) -> bool {
    let text = text.trim();
    if text.is_empty() {
        reset(extras, s);
        return true;
    }
    let old = get(extras, s.path).cloned();
    let value = match s.kind {
        Kind::PosInt | Kind::NonNegInt | Kind::IntRange(..) => match (old.as_ref(), text.parse::<i64>()) {
            (Some(Value::Number(_)), Ok(i)) => Value::from(i),
            _ => Value::String(text.to_string()),
        },
        Kind::Bool => match (old.as_ref(), text.to_lowercase().as_str()) {
            (Some(Value::String(_)), t) => Value::String(t.to_string()),
            (_, "true") => Value::Bool(true),
            (_, "false") => Value::Bool(false),
            (_, t) => Value::String(t.to_string()),
        },
        Kind::Enum(_) => Value::String(text.to_string()),
    };
    let (key, parents) = s.path.split_last().expect("non-empty path");
    if parents.is_empty() {
        extras.insert(key.to_string(), value);
        return true;
    }
    match object_at(extras, parents) {
        Some(obj) => {
            obj.insert(key.to_string(), value);
            true
        }
        None => false,
    }
}

/// Remove a setting; parent objects left empty are removed too.
pub fn reset(extras: &mut Extras, s: &Spec) {
    let (key, parents) = s.path.split_last().expect("non-empty path");
    if parents.is_empty() {
        extras.shift_remove(*key);
        return;
    }
    fn remove_in(obj: &mut Map<String, Value>, path: &[&str], key: &str) {
        match path.split_first() {
            None => {
                obj.shift_remove(key);
            }
            Some((first, rest)) => {
                if let Some(Value::Object(child)) = obj.get_mut(*first) {
                    remove_in(child, rest, key);
                    if child.is_empty() {
                        obj.shift_remove(*first);
                    }
                }
            }
        }
    }
    let (first, rest) = parents.split_first().expect("parents");
    if let Some(Value::Object(child)) = extras.get_mut(*first) {
        remove_in(child, rest, key);
        if child.is_empty() {
            extras.shift_remove(*first);
        }
    }
}

/// Whether any advanced setting is stored.
pub fn any_set(extras: &Extras) -> bool {
    SPECS.iter().any(|s| get(extras, s.path).is_some())
}

/// Keys the runtime does not know (ignored by Nerlnet, preserved here), as
/// dotted paths inside `nerlnetSettings`.
pub fn unknown_keys(extras: &Extras) -> Vec<String> {
    let mut out = Vec::new();
    for (k, v) in extras {
        if BASIC_KEYS.contains(&k.as_str()) {
            continue;
        }
        walk_unknown(&[k.as_str()], v, &mut out);
    }
    out
}

fn walk_unknown(path: &[&str], v: &Value, out: &mut Vec<String>) {
    if spec_of(path).is_some() {
        return;
    }
    if OBJECTS.contains(&path) {
        if let Value::Object(m) = v {
            for (k, child) in m {
                let mut p = path.to_vec();
                p.push(k.as_str());
                walk_unknown(&p, child, out);
            }
        }
        return;
    }
    out.push(path.join("."));
}

/// Errors the runtime would raise (`nerlSettings:parse/1`), one per key:
/// `(json path, message)`.
pub fn errors(extras: &Extras) -> Vec<(String, String)> {
    let mut out = Vec::new();
    for obj in OBJECTS {
        if let Some(v) = get(extras, obj) {
            if !v.is_object() {
                out.push((format!("nerlnetSettings.{}", obj.join(".")), format!("must be an object, got {v}")));
            }
        }
    }
    for s in SPECS {
        if let Some(v) = get(extras, s.path) {
            if let Err(e) = convert(s.kind, v) {
                out.push((s.json_path(), e));
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::DistributedConfig;

    fn extras(v: Value) -> Extras {
        v.as_object().unwrap().iter().map(|(k, v)| (k.clone(), v.clone())).collect()
    }

    #[test]
    fn schema_matches_the_runtime() {
        // defaults of nerlSettings.hrl, parsed from the header itself
        let hrl = std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/../../src_erl/NerlnetApp/src/nerlSettings.hrl")).unwrap();
        let define = |name: &str| -> String {
            let line = hrl.lines().find(|l| l.starts_with(&format!("-define({name},"))).unwrap_or_else(|| panic!("{name}"));
            line.split_once(',').unwrap().1.split(')').next().unwrap().trim().to_string()
        };
        for (path, name) in [
            ("workerBatchTimeoutMs", "NS_DEFAULT_WORKER_BATCH_TIMEOUT_MS"),
            ("transport.wire", "NS_DEFAULT_TRANSPORT_WIRE"),
            ("transport.localFastPath", "NS_DEFAULT_TRANSPORT_LOCAL_FAST_PATH"),
            ("transport.maxChunkBytes", "NS_DEFAULT_TRANSPORT_MAX_CHUNK_BYTES"),
            ("transport.pipelining", "NS_DEFAULT_TRANSPORT_PIPELINING"),
            ("transport.seed", "NS_DEFAULT_TRANSPORT_SEED"),
            ("transport.queueLimits.control", "NS_DEFAULT_QUEUE_LIMIT_CONTROL"),
            ("transport.queueLimits.fl", "NS_DEFAULT_QUEUE_LIMIT_FL"),
            ("transport.queueLimits.data", "NS_DEFAULT_QUEUE_LIMIT_DATA"),
            ("transport.queueLimits.bulk", "NS_DEFAULT_QUEUE_LIMIT_BULK"),
            ("flowControl.enabled", "NS_DEFAULT_FLOW_CONTROL_ENABLED"),
            ("flowControl.initialCredits", "NS_DEFAULT_FLOW_CONTROL_INITIAL_CREDITS"),
            ("flowControl.creditBatch", "NS_DEFAULT_FLOW_CONTROL_CREDIT_BATCH"),
            ("flowControl.creditWaitMs", "NS_DEFAULT_FLOW_CONTROL_CREDIT_WAIT_MS"),
            ("results.format", "NS_DEFAULT_RESULTS_FORMAT"),
            ("results.chunkBytes", "NS_DEFAULT_RESULTS_CHUNK_BYTES"),
            ("results.flushIntervalMs", "NS_DEFAULT_RESULTS_FLUSH_INTERVAL_MS"),
            ("routing.ttl", "NS_DEFAULT_ROUTING_TTL"),
            ("routing.routeStats", "NS_DEFAULT_ROUTING_ROUTE_STATS"),
            ("routing.failover.failThreshold", "NS_DEFAULT_FAILOVER_FAIL_THRESHOLD"),
            ("routing.failover.holdDownMs", "NS_DEFAULT_FAILOVER_HOLD_DOWN_MS"),
            ("routing.failover.revert", "NS_DEFAULT_FAILOVER_REVERT"),
            ("routing.failover.revertQuietMs", "NS_DEFAULT_FAILOVER_REVERT_QUIET_MS"),
        ] {
            let p: Vec<&str> = path.split('.').collect();
            assert_eq!(spec_of(&p).unwrap().default, define(name), "{path}");
        }
        assert_eq!(SPECS.len(), 23);
        assert_eq!(
            spec_of(&["routing", "ttl"]).unwrap().kind,
            Kind::IntRange(define("NS_MIN_ROUTING_TTL").parse().unwrap(), define("NS_MAX_ROUTING_TTL").parse().unwrap())
        );
        assert_eq!(define("NS_FAILOVER_REVERTS"), format!("[{}]", NS_FAILOVER_REVERTS.join(", ")));
        assert_eq!(define("NS_TRANSPORT_WIRES"), format!("[{}]", NS_TRANSPORT_WIRES.join(", ")));
        assert_eq!(define("NS_RESULTS_FORMATS"), format!("[{}]", NS_RESULTS_FORMATS.join(", ")));
        // every key of the Erlang schema is here
        let erl = std::fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/../../src_erl/NerlnetApp/src/nerlSettings.erl")).unwrap();
        for s in SPECS {
            let key = s.path.last().unwrap();
            assert!(erl.contains(&format!("{{{key}, ")), "{key} not in nerlSettings:schema/0");
        }
    }

    #[test]
    fn conversion_rules() {
        let pos = |v: Value| convert(Kind::PosInt, &v);
        assert_eq!(pos(Value::from(5)), Ok("5".into()));
        assert_eq!(pos(Value::from(" 7 ")), Ok("7".into()));
        assert_eq!(pos(serde_json::json!(4.0)), Ok("4".into()));
        assert!(pos(Value::from(0)).is_err());
        assert!(pos(serde_json::json!(1.5)).is_err());
        assert!(pos(Value::from("x")).is_err());
        assert_eq!(convert(Kind::NonNegInt, &Value::from(0)), Ok("0".into()));
        assert!(convert(Kind::NonNegInt, &Value::from(-1)).is_err());
        assert_eq!(convert(Kind::Bool, &Value::from(" TRUE ")), Ok("true".into()));
        assert_eq!(convert(Kind::Bool, &Value::Bool(false)), Ok("false".into()));
        assert!(convert(Kind::Bool, &Value::from(1)).is_err());
        assert_eq!(convert(Kind::Enum(NS_TRANSPORT_WIRES), &Value::from("Frame")), Ok("frame".into()));
        assert!(convert(Kind::Enum(NS_RESULTS_FORMATS), &Value::from("csv")).is_err());
        assert_eq!(convert(Kind::IntRange(2, 255), &Value::from("16")), Ok("16".into()));
        assert!(convert(Kind::IntRange(2, 255), &Value::from(1)).is_err());
        assert!(convert(Kind::IntRange(2, 255), &Value::from(256)).is_err());
    }

    #[test]
    fn set_reset_keep_types_and_roundtrip() {
        let mut e = extras(serde_json::json!({"workerBatchTimeoutMs": 1000, "transport": {"wire": "frame", "custom": 1}}));
        let timeout = spec_of(&["workerBatchTimeoutMs"]).unwrap();
        assert!(set(&mut e, timeout, "2000"));
        assert_eq!(e["workerBatchTimeoutMs"], Value::from(2000)); // stays a number
        let fl = spec_of(&["transport", "queueLimits", "fl"]).unwrap();
        assert!(set(&mut e, fl, "32"));
        assert_eq!(get(&e, fl.path), Some(&Value::from("32"))); // new values are strings
        let fc = spec_of(&["flowControl", "enabled"]).unwrap();
        assert!(set(&mut e, fc, "true"));
        assert_eq!(e["flowControl"]["enabled"], Value::Bool(true));
        assert_eq!(effective(&e, fc), "true");
        assert_eq!(effective(&e, spec_of(&["results", "format"]).unwrap()), "auto");
        reset(&mut e, fc);
        assert!(!e.contains_key("flowControl"), "empty parents are pruned");
        reset(&mut e, fl);
        assert_eq!(e["transport"], serde_json::json!({"wire": "frame", "custom": 1}));
        assert!(set(&mut e, timeout, ""));
        assert!(!e.contains_key("workerBatchTimeoutMs"));
        assert_eq!(unknown_keys(&e), vec!["transport.custom".to_string()]);
        // a parent that is not an object is never overwritten
        let mut bad = extras(serde_json::json!({"transport": "frame"}));
        assert!(!set(&mut bad, fl, "3"));
        assert_eq!(bad["transport"], "frame");
        assert_eq!(errors(&bad).len(), 1);

        // the advanced keys round-trip through a DC unchanged
        let mut dc = DistributedConfig::new_default();
        set(&mut dc.settings.extras, fl, "8");
        set(&mut dc.settings.extras, spec_of(&["results", "format"]).unwrap(), "nres1");
        let text = dc.to_json_string(false);
        let (dc2, _) = DistributedConfig::from_json_str(&text).unwrap();
        assert_eq!(dc2.to_json_string(false), text);
        assert_eq!(get_text(&dc2.settings.extras, fl.path).as_deref(), Some("8"));
    }

    #[test]
    fn errors_name_every_bad_key() {
        let e = extras(serde_json::json!({
            "workerBatchTimeoutMs": -1,
            "transport": {"wire": "udp", "queueLimits": {"fl": "x"}, "pipelining": 0},
            "flowControl": {"enabled": "yes"},
            "results": {"format": "nres1", "chunkBytes": 10}
        }));
        let errs: Vec<String> = errors(&e).into_iter().map(|(p, _)| p).collect();
        assert_eq!(
            errs,
            [
                "nerlnetSettings.workerBatchTimeoutMs",
                "nerlnetSettings.transport.wire",
                "nerlnetSettings.transport.pipelining",
                "nerlnetSettings.transport.queueLimits.fl",
                "nerlnetSettings.flowControl.enabled",
            ]
        );
        assert!(any_set(&e));
        assert!(!any_set(&Extras::new()));
    }
}
