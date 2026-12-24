//! Link emulation properties (`linksProperties` of a `conn_*.json`).
//!
//! ```json
//! "linksProperties": {
//!     "default": {"latencyMs": 0, "jitterMs": 0, "bandwidthKbps": 0,
//!                 "lossPct": 0, "queuePkts": 0, "lossClasses": ["data"]},
//!     "r1->c1":  {"latencyMs": 20},
//!     "r1<->r2": {"bandwidthKbps": 1000},
//!     "r2->r1":  {"outages": [[20000, 35000]]}
//! }
//! ```
//!
//! `outages` lists the windows (`[startMs, endMs]`, `0 <= startMs < endMs`,
//! any order, no overlap) during which the link is down, relative to the
//! moment the transport of the sending entity is configured. Devices before
//! Nerlnet 1.7.2 reject a connection map that uses it (unknown property).
//!
//! Parsing and validation mirror `src_erl/NerlnetApp/src/nerlLinksProperties.erl`
//! and `src_py/apiServer/links_properties.py` (same rules and messages):
//! endpoints must be adjacent in the communication graph (every connection
//! map entry is an edge in both directions; a router linked to `mainServer`
//! is also linked to `apiServer`), values are numbers or numeric strings
//! `>= 0`, `lossPct <= 100`, `lossClasses` lists known traffic classes.
//!
//! The section is stored verbatim in [`ConnectionMap::extras`]; the editing
//! helpers change only the entries they touch, so files round-trip.

use crate::conn::ConnectionMap;
use crate::defs;
use indexmap::IndexMap;
use serde_json::{Map, Value};
use std::collections::HashSet;

pub const LINKS_PROPERTIES_FIELD: &str = "linksProperties";
pub const LINKS_DEFAULT_KEY: &str = "default";
pub const LINK_DIRECTED_SEP: &str = "->";
pub const LINK_BIDIRECTIONAL_SEP: &str = "<->";
pub const LINK_MAX_LOSS_PCT: f64 = 100.0;
/// Traffic classes of the transport (control 0, fl 1, data 2, bulk 3).
pub const LINK_TRAFFIC_CLASSES: &[&str] = &["control", "fl", "data", "bulk"];
/// Numeric properties and their maximum.
pub const LINK_NUMERIC_PROPS: &[(&str, Option<f64>)] =
    &[("latencyMs", None), ("jitterMs", None), ("bandwidthKbps", None), ("lossPct", Some(LINK_MAX_LOSS_PCT)), ("queuePkts", None)];
pub const LINK_PROPS: &[&str] = &["latencyMs", "jitterMs", "bandwidthKbps", "lossPct", "queuePkts", "lossClasses", "outages"];

/// One outage window `[start, end)` in milliseconds.
pub type Outage = (f64, f64);

/// Emulated properties of one directed link.
#[derive(Clone, Debug, PartialEq)]
pub struct LinkProps {
    pub latency_ms: f64,
    pub jitter_ms: f64,
    /// 0 = unlimited.
    pub bandwidth_kbps: f64,
    pub loss_pct: f64,
    /// 0 = unlimited.
    pub queue_pkts: f64,
    pub loss_classes: Vec<String>,
    /// Down windows, sorted by start.
    pub outages: Vec<Outage>,
}

impl Default for LinkProps {
    /// The builtin defaults (`LINK_BUILTIN_DEFAULTS`).
    fn default() -> Self {
        LinkProps {
            latency_ms: 0.0,
            jitter_ms: 0.0,
            bandwidth_kbps: 0.0,
            loss_pct: 0.0,
            queue_pkts: 0.0,
            loss_classes: vec!["data".into()],
            outages: Vec::new(),
        }
    }
}

impl LinkProps {
    /// The numeric value of a property by JSON key.
    pub fn number(&self, prop: &str) -> Option<f64> {
        Some(match prop {
            "latencyMs" => self.latency_ms,
            "jitterMs" => self.jitter_ms,
            "bandwidthKbps" => self.bandwidth_kbps,
            "lossPct" => self.loss_pct,
            "queuePkts" => self.queue_pkts,
            _ => return None,
        })
    }

    fn slot(&mut self, prop: &str) -> Option<&mut f64> {
        Some(match prop {
            "latencyMs" => &mut self.latency_ms,
            "jitterMs" => &mut self.jitter_ms,
            "bandwidthKbps" => &mut self.bandwidth_kbps,
            "lossPct" => &mut self.loss_pct,
            "queuePkts" => &mut self.queue_pkts,
            _ => return None,
        })
    }

    /// Short label for an edge ("20 ms ±5 · 1 Mbps · 2% loss"), empty when nothing is emulated.
    pub fn label(&self) -> String {
        let mut parts = Vec::new();
        if self.latency_ms > 0.0 {
            if self.jitter_ms > 0.0 {
                parts.push(format!("{} ms ±{}", trim(self.latency_ms), trim(self.jitter_ms)));
            } else {
                parts.push(format!("{} ms", trim(self.latency_ms)));
            }
        }
        if self.bandwidth_kbps > 0.0 {
            parts.push(if self.bandwidth_kbps >= 1000.0 {
                format!("{} Mbps", trim(self.bandwidth_kbps / 1000.0))
            } else {
                format!("{} kbps", trim(self.bandwidth_kbps))
            });
        }
        if self.loss_pct > 0.0 {
            parts.push(format!("{}% loss", trim(self.loss_pct)));
        }
        if self.queue_pkts > 0.0 {
            parts.push(format!("q {}", trim(self.queue_pkts)));
        }
        match self.outages.len() {
            0 => {}
            1 => parts.push("1 outage".into()),
            n => parts.push(format!("{n} outages")),
        }
        parts.join(" · ")
    }
}

/// `20` for 20.0, `0.5` for 0.5.
pub fn trim(v: f64) -> String {
    if v.fract() == 0.0 {
        format!("{v:.0}")
    } else {
        format!("{v}")
    }
}

/// A directed link and its properties.
type DirectedProps = ((String, String), LinkProps);

/// Parsed `linksProperties` of a connection map.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct LinksProperties {
    /// The section exists in the file.
    pub present: bool,
    pub default: LinkProps,
    /// Directed links with explicit properties.
    pub links: IndexMap<(String, String), LinkProps>,
    /// Validation errors (same wording as the Python validator), each with
    /// the entry key it concerns.
    pub errors: Vec<(String, String)>,
}

impl LinksProperties {
    /// Properties of the directed link `from -> to` (the default when unspecified).
    pub fn lookup(&self, from: &str, to: &str) -> &LinkProps {
        self.links.get(&(from.to_string(), to.to_string())).unwrap_or(&self.default)
    }
}

/// A number as accepted by `nerlLinksProperties:to_number/1`: JSON numbers
/// (finite), or strings matching `binary_to_integer` / `binary_to_float`
/// (`[+-]?[0-9]+` or `[+-]?[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?`).
pub fn to_number(v: &Value) -> Option<f64> {
    match v {
        Value::Number(n) => n.as_f64().filter(|f| f.is_finite()),
        Value::String(s) => {
            let t = s.trim();
            if erl_integer(t) || erl_float(t) {
                t.parse::<f64>().ok()
            } else {
                None
            }
        }
        _ => None,
    }
}

fn digits(s: &str) -> bool {
    !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit())
}

fn unsign(s: &str) -> &str {
    s.strip_prefix(['+', '-']).unwrap_or(s)
}

fn erl_integer(s: &str) -> bool {
    digits(unsign(s))
}

fn erl_float(s: &str) -> bool {
    let s = unsign(s);
    let (mantissa, exp) = match s.find(['e', 'E']) {
        Some(i) => (&s[..i], Some(&s[i + 1..])),
        None => (s, None),
    };
    let Some((int, frac)) = mantissa.split_once('.') else { return false };
    digits(int) && digits(frac) && exp.is_none_or(|e| digits(unsign(e)))
}

/// Python-like rendering of a value in messages (`'abc'`, `5`, `[1, 'x']`).
fn repr(v: &Value) -> String {
    match v {
        Value::String(s) => format!("'{s}'"),
        Value::Array(a) => format!("[{}]", a.iter().map(repr).collect::<Vec<_>>().join(", ")),
        Value::Object(m) => format!("{{{}}}", m.iter().map(|(k, v)| format!("'{k}': {}", repr(v))).collect::<Vec<_>>().join(", ")),
        Value::Bool(true) => "True".into(),
        Value::Bool(false) => "False".into(),
        Value::Null => "None".into(),
        other => other.to_string(),
    }
}

/// A number as Python prints the value `_to_number` returns (`5`, `2.5`, `3.0`).
fn py_number(v: &Value, n: f64) -> String {
    let integral = match v {
        Value::Number(x) => x.is_i64() || x.is_u64(),
        Value::String(s) => erl_integer(s.trim()),
        _ => false,
    };
    if integral {
        format!("{n:.0}")
    } else if n.fract() == 0.0 && n.abs() < 1e16 {
        format!("{n:.1}")
    } else {
        format!("{n}")
    }
}

/// Parse `outages` (`_parse_outages`): windows sorted by start.
pub fn parse_outages(value: &Value) -> Result<Vec<Outage>, String> {
    let list = value.as_array().ok_or_else(|| format!("outages must be a list of [startMs, endMs] windows, got {}", repr(value)))?;
    let mut windows: Vec<(Outage, String)> = Vec::new();
    for w in list {
        let pair =
            w.as_array().filter(|a| a.len() == 2).ok_or_else(|| format!("outages: a window must be [startMs, endMs], got {}", repr(w)))?;
        let (Some(start), Some(end)) = (to_number(&pair[0]), to_number(&pair[1])) else {
            return Err(format!("outages: window bounds must be numbers, got {}", repr(w)));
        };
        if start < 0.0 || end <= start {
            return Err(format!("outages: a window needs 0 <= startMs < endMs, got {}", repr(w)));
        }
        windows.push(((start, end), py_number(&pair[0], start)));
    }
    windows.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));
    for pair in windows.windows(2) {
        let ((_, prev_end), _) = pair[0];
        let ((start, _), ref shown) = pair[1];
        if start < prev_end {
            return Err(format!("outages: windows overlap at {shown} ms"));
        }
    }
    Ok(windows.into_iter().map(|(w, _)| w).collect())
}

/// Parse one properties object over `base` (`_parse_props`).
pub fn parse_props(props: &Value, base: &LinkProps) -> Result<LinkProps, String> {
    let obj = props.as_object().ok_or_else(|| format!("properties must be an object, got {}", repr(props)))?;
    let mut p = base.clone();
    for (prop, value) in obj {
        if prop == "lossClasses" {
            let list = value.as_array().ok_or_else(|| format!("lossClasses must be a list, got {}", repr(value)))?;
            let mut classes = Vec::new();
            for c in list {
                let name = c.as_str().map(str::to_string).unwrap_or_else(|| c.to_string()).trim().to_lowercase();
                if !LINK_TRAFFIC_CLASSES.contains(&name.as_str()) {
                    return Err(format!("lossClasses: unknown class {} (known: {})", repr(c), LINK_TRAFFIC_CLASSES.join(", ")));
                }
                classes.push(name);
            }
            p.loss_classes = classes;
            continue;
        }
        if prop == "outages" {
            p.outages = parse_outages(value)?;
            continue;
        }
        let Some(&(_, max)) = LINK_NUMERIC_PROPS.iter().find(|(k, _)| k == prop) else {
            return Err(format!("unknown property {prop} (known: {})", LINK_PROPS.join(", ")));
        };
        let n = to_number(value).ok_or_else(|| format!("{prop} must be a number, got {}", repr(value)))?;
        if n < 0.0 {
            return Err(format!("{prop} must be >= 0, got {}", repr(value)));
        }
        if let Some(m) = max {
            if n > m {
                return Err(format!("{prop} must be <= {}, got {}", trim(m), repr(value)));
            }
        }
        *p.slot(prop).expect("numeric property") = n;
    }
    Ok(p)
}

/// Vertices and directed edges of the communication graph as `jsonParser`
/// builds it (`communication_graph`).
pub fn communication_graph(cm: &ConnectionMap, dc_entities: &[String]) -> (HashSet<String>, HashSet<(String, String)>) {
    let mut vertices: HashSet<String> = dc_entities.iter().cloned().collect();
    let mut edges = HashSet::new();
    for (router, list) in &cm.routers {
        let router = router.trim().to_string();
        vertices.insert(router.clone());
        for e in list {
            let e = e.trim().to_string();
            if e.is_empty() {
                continue;
            }
            vertices.insert(e.clone());
            edges.insert((router.clone(), e.clone()));
            edges.insert((e.clone(), router.clone()));
            if e == defs::MAIN_SERVER {
                vertices.insert(defs::API_SERVER.to_string());
                edges.insert((router.clone(), defs::API_SERVER.to_string()));
                edges.insert((defs::API_SERVER.to_string(), router.clone()));
            }
        }
    }
    (vertices, edges)
}

/// A link key: `(from, to, bidirectional)`; `None` when malformed.
pub fn split_key(key: &str) -> Option<(String, String, bool)> {
    let (a, b, both) = if let Some((a, b)) = key.split_once(LINK_BIDIRECTIONAL_SEP) {
        (a, b, true)
    } else if let Some((a, b)) = key.split_once(LINK_DIRECTED_SEP) {
        (a, b, false)
    } else {
        return None;
    };
    let (a, b) = (a.trim(), b.trim());
    (!a.is_empty() && !b.is_empty()).then(|| (a.to_string(), b.to_string(), both))
}

/// The `linksProperties` section of a connection map, if present.
pub fn section(cm: &ConnectionMap) -> Option<&Value> {
    cm.extras.get(LINKS_PROPERTIES_FIELD)
}

/// Parse `linksProperties`, collecting every error (`links_properties.validate`).
/// `dc_entities` are the entities placed on the DC's devices (extra vertices).
pub fn parse(cm: &ConnectionMap, dc_entities: &[String]) -> LinksProperties {
    let mut out = LinksProperties::default();
    let Some(links) = section(cm) else { return out };
    out.present = true;
    let Some(links) = links.as_object() else {
        out.errors.push((LINKS_PROPERTIES_FIELD.into(), format!("linksProperties['linksProperties']: not an object: {}", repr(links))));
        return out;
    };
    let (vertices, edges) = communication_graph(cm, dc_entities);
    if let Some(d) = links.get(LINKS_DEFAULT_KEY) {
        match parse_props(d, &LinkProps::default()) {
            Ok(p) => out.default = p,
            Err(e) => out.errors.push((LINKS_DEFAULT_KEY.into(), format!("linksProperties['default']: {e}"))),
        }
    }
    let mut keys: Vec<&String> = links.keys().filter(|k| *k != LINKS_DEFAULT_KEY).collect();
    keys.sort();
    for key in keys {
        let err = |m: String| (key.clone(), format!("linksProperties['{key}']: {m}"));
        let parsed = (|| -> Result<Vec<DirectedProps>, String> {
            let (a, b, both) = split_key(key).ok_or("bad link key (expected 'A->B' or 'A<->B')")?;
            for n in [&a, &b] {
                if !vertices.contains(n) {
                    return Err(format!("unknown entity {n}"));
                }
            }
            if a == b {
                return Err("self link".into());
            }
            if !edges.contains(&(a.clone(), b.clone())) {
                return Err(format!("{a} and {b} are not adjacent in connectionsMap"));
            }
            if both && !edges.contains(&(b.clone(), a.clone())) {
                return Err(format!("{b} and {a} are not adjacent in connectionsMap"));
            }
            let props = parse_props(&links[key.as_str()], &out.default)?;
            let mut v = vec![((a.clone(), b.clone()), props.clone())];
            if both {
                v.push(((b, a), props));
            }
            Ok(v)
        })();
        match parsed {
            Ok(list) => {
                // all directions of a key are checked before any is stored (like Python)
                if let Some((edge, _)) = list.iter().find(|(edge, _)| out.links.contains_key(edge)) {
                    out.errors.push(err(format!("duplicate link {}->{}", edge.0, edge.1)));
                } else {
                    out.links.extend(list);
                }
            }
            Err(e) => out.errors.push(err(e)),
        }
    }
    out
}

/// Entry keys of the section that concern the undirected link `a`–`b`
/// (`a->b`, `b->a`, `a<->b`, `b<->a`), in file order.
pub fn keys_for(cm: &ConnectionMap, a: &str, b: &str) -> Vec<String> {
    let Some(Value::Object(m)) = section(cm) else { return Vec::new() };
    m.keys()
        .filter(|k| *k != LINKS_DEFAULT_KEY)
        .filter(|k| split_key(k).is_some_and(|(x, y, _)| (x == a && y == b) || (x == b && y == a)))
        .cloned()
        .collect()
}

/// Canonical key of a link in one direction (`a->b`) or both (`a<->b`).
pub fn link_key(a: &str, b: &str, both: bool) -> String {
    format!("{a}{}{b}", if both { LINK_BIDIRECTIONAL_SEP } else { LINK_DIRECTED_SEP })
}

/// The properties object stored under `key` (`None` when absent or not an object).
pub fn entry<'a>(cm: &'a ConnectionMap, key: &str) -> Option<&'a Map<String, Value>> {
    section(cm)?.as_object()?.get(key)?.as_object()
}

fn entry_mut<'a>(cm: &'a mut ConnectionMap, key: &str) -> Option<&'a mut Map<String, Value>> {
    let sec = cm.extras.entry(LINKS_PROPERTIES_FIELD.to_string()).or_insert_with(|| Value::Object(Map::new()));
    let e = sec.as_object_mut()?.entry(key.to_string()).or_insert_with(|| Value::Object(Map::new()));
    e.as_object_mut()
}

/// Set a numeric property from text; empty text removes it (inherit the
/// default). A value that parses is stored as a JSON number, anything else
/// as a string so validation can point at it. `false` when the section or
/// the entry holds something other than an object (nothing changes).
pub fn set_number(cm: &mut ConnectionMap, key: &str, prop: &str, text: &str) -> bool {
    let t = text.trim();
    if t.is_empty() {
        remove_prop(cm, key, prop);
        return true;
    }
    let value = match (t.parse::<i64>(), t.parse::<f64>()) {
        (Ok(i), _) => Value::from(i),
        (_, Ok(f)) if f.is_finite() && erl_float(t) => serde_json::Number::from_f64(f).map(Value::Number).unwrap_or(Value::from(t)),
        _ => Value::String(t.to_string()),
    };
    match entry_mut(cm, key) {
        Some(m) => {
            m.insert(prop.to_string(), value);
            true
        }
        None => false,
    }
}

/// Set `lossClasses` (`None` removes it: inherit the default).
pub fn set_loss_classes(cm: &mut ConnectionMap, key: &str, classes: Option<&[String]>) -> bool {
    match classes {
        None => {
            remove_prop(cm, key, "lossClasses");
            true
        }
        Some(list) => match entry_mut(cm, key) {
            Some(m) => {
                m.insert("lossClasses".into(), Value::Array(list.iter().map(|c| Value::String(c.clone())).collect()));
                true
            }
            None => false,
        },
    }
}

/// Set `outages` (`None` or an empty list removes it: inherit the default).
/// Integral bounds are stored as JSON integers.
pub fn set_outages(cm: &mut ConnectionMap, key: &str, windows: Option<&[Outage]>) -> bool {
    match windows {
        None | Some([]) => {
            remove_prop(cm, key, "outages");
            true
        }
        Some(list) => {
            let num = |x: f64| {
                if x.fract() == 0.0 && x.abs() < 9.0e15 {
                    Value::from(x as i64)
                } else {
                    serde_json::Number::from_f64(x).map(Value::Number).unwrap_or(Value::from(0))
                }
            };
            match entry_mut(cm, key) {
                Some(m) => {
                    m.insert("outages".into(), Value::Array(list.iter().map(|&(a, b)| Value::Array(vec![num(a), num(b)])).collect()));
                    true
                }
                None => false,
            }
        }
    }
}

/// Link keys whose entry uses `outages` (refused by devices before 1.7.2).
pub fn keys_with_outages(cm: &ConnectionMap) -> Vec<String> {
    let Some(Value::Object(m)) = section(cm) else { return Vec::new() };
    m.iter().filter(|(_, v)| v.get("outages").is_some_and(|o| o.as_array().is_none_or(|a| !a.is_empty()))).map(|(k, _)| k.clone()).collect()
}

/// Remove one property; an entry left empty is removed, and so is an empty section.
pub fn remove_prop(cm: &mut ConnectionMap, key: &str, prop: &str) {
    if let Some(Value::Object(sec)) = cm.extras.get_mut(LINKS_PROPERTIES_FIELD) {
        if let Some(Value::Object(e)) = sec.get_mut(key) {
            e.shift_remove(prop);
            if e.is_empty() {
                sec.shift_remove(key);
            }
        }
    }
    prune(cm);
}

/// Remove a whole entry.
pub fn remove_entry(cm: &mut ConnectionMap, key: &str) {
    if let Some(Value::Object(sec)) = cm.extras.get_mut(LINKS_PROPERTIES_FIELD) {
        sec.shift_remove(key);
    }
    prune(cm);
}

fn prune(cm: &mut ConnectionMap) {
    if matches!(cm.extras.get(LINKS_PROPERTIES_FIELD), Some(Value::Object(m)) if m.is_empty()) {
        cm.extras.shift_remove(LINKS_PROPERTIES_FIELD);
    }
}

/// Rename an entity inside the link keys (keeps entry order).
pub fn rename(cm: &mut ConnectionMap, old: &str, new: &str) {
    let Some(Value::Object(sec)) = cm.extras.get_mut(LINKS_PROPERTIES_FIELD) else { return };
    let renamed: Map<String, Value> = std::mem::take(sec)
        .into_iter()
        .map(|(k, v)| match split_key(&k) {
            Some((a, b, both)) if a == old || b == old => {
                let a = if a == old { new.to_string() } else { a };
                let b = if b == old { new.to_string() } else { b };
                (link_key(&a, &b, both), v)
            }
            _ => (k, v),
        })
        .collect();
    *sec = renamed;
}

/// Remove the entries of a link that no longer exists (`a`–`b` disconnected).
pub fn remove_link(cm: &mut ConnectionMap, a: &str, b: &str) {
    for k in keys_for(cm, a, b) {
        remove_entry(cm, &k);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cm(v: Value) -> ConnectionMap {
        ConnectionMap::from_value(&v).unwrap()
    }

    fn base() -> Value {
        serde_json::json!({"connectionsMap": {"r1": ["mainServer", "c1", "r2"], "r2": ["s1"]}})
    }

    fn with_links(links: Value) -> ConnectionMap {
        let mut v = base();
        v["linksProperties"] = links;
        cm(v)
    }

    #[test]
    fn absent_section_gives_builtin_defaults() {
        let p = parse(&cm(base()), &[]);
        assert!(!p.present && p.errors.is_empty());
        assert_eq!(p.default, LinkProps::default());
        assert_eq!(p.lookup("r1", "c1").loss_classes, vec!["data".to_string()]);
    }

    #[test]
    fn valid_section_parses_like_python() {
        let c = with_links(serde_json::json!({
            "default": {"latencyMs": 1, "lossClasses": ["data", "FL"]},
            "r1->c1": {"latencyMs": "20", "jitterMs": 2.5},
            "r1<->r2": {"bandwidthKbps": 1000, "lossPct": "1.5"},
            "apiServer->r1": {"queuePkts": 4}
        }));
        let p = parse(&c, &[]);
        assert!(p.errors.is_empty(), "{:?}", p.errors);
        assert_eq!(p.default.loss_classes, vec!["data".to_string(), "fl".to_string()]);
        assert_eq!(p.lookup("r1", "c1").latency_ms, 20.0);
        assert_eq!(p.lookup("r1", "c1").jitter_ms, 2.5);
        // explicit entries inherit the default entry
        assert_eq!(p.lookup("r2", "r1").latency_ms, 1.0);
        assert_eq!(p.lookup("r2", "r1").loss_pct, 1.5);
        assert_eq!(p.lookup("c1", "r1").latency_ms, 1.0);
        assert_eq!(p.lookup("r1", "c1").label(), "20 ms ±2.5");
        assert_eq!(p.lookup("r2", "r1").label(), "1 ms · 1 Mbps · 1.5% loss");
    }

    #[test]
    fn every_rule_is_enforced() {
        let c = with_links(serde_json::json!({
            "default": {"lossPct": 101},
            "r1->c9": {},
            "c1->s1": {},
            "r1->r1": {},
            "r1": {},
            "r1->c1": {"latencyMs": -1},
            "c1->r1": {"latencyMs": "1e3"},
            "r2->s1": {"lossClasses": ["video"]},
            "s1->r2": {"speed": 1},
            "r2<->r1": {"lossClasses": "data"},
            "r1->r2": {}
        }));
        let p = parse(&c, &[]);
        let msgs: Vec<&str> = p.errors.iter().map(|(_, m)| m.as_str()).collect();
        let has = |part: &str| msgs.iter().any(|m| m.contains(part));
        assert!(has("linksProperties['default']: lossPct must be <= 100, got 101"), "{msgs:?}");
        assert!(has("linksProperties['r1->c9']: unknown entity c9"));
        assert!(has("c1 and s1 are not adjacent in connectionsMap"));
        assert!(has("linksProperties['r1->r1']: self link"));
        assert!(has("linksProperties['r1']: bad link key"));
        assert!(has("latencyMs must be >= 0, got -1"));
        // "1e3" is accepted by Python's float() but not by the Erlang parser
        assert!(has("latencyMs must be a number, got '1e3'"));
        assert!(has("lossClasses: unknown class 'video'"));
        assert!(has("unknown property speed"));
        assert!(has("lossClasses must be a list"));
        assert_eq!(p.errors.len(), 10, "{msgs:?}");
        // device entities count as vertices (unknown entity vs not adjacent)
        let c = with_links(serde_json::json!({"r1->c9": {}}));
        let p = parse(&c, &["c9".to_string()]);
        assert!(p.errors[0].1.contains("not adjacent"));
        // duplicates across a directed and a bidirectional key
        let c = with_links(serde_json::json!({"r1->r2": {}, "r2<->r1": {}}));
        assert!(parse(&c, &[]).errors[0].1.contains("duplicate link r1->r2"));
        let c = with_links(serde_json::json!([1]));
        assert!(parse(&c, &[]).errors[0].1.contains("not an object"));
    }

    #[test]
    fn outages_follow_the_python_rules() {
        let ok = with_links(serde_json::json!({"r2->r1": {"outages": [[60000, 61000], ["20000", 35000.5]]}}));
        let p = parse(&ok, &[]);
        assert!(p.errors.is_empty(), "{:?}", p.errors);
        assert_eq!(p.lookup("r2", "r1").outages, vec![(20000.0, 35000.5), (60000.0, 61000.0)]);
        assert_eq!(p.lookup("r2", "r1").label(), "2 outages");
        assert!(p.lookup("r1", "r2").outages.is_empty());
        let msg = |v: Value| {
            let c = with_links(serde_json::json!({"r2->r1": {"outages": v}}));
            parse(&c, &[]).errors[0].1.clone()
        };
        assert_eq!(msg(serde_json::json!(5)), "linksProperties['r2->r1']: outages must be a list of [startMs, endMs] windows, got 5");
        assert_eq!(
            msg(serde_json::json!([[1, 2, 3]])),
            "linksProperties['r2->r1']: outages: a window must be [startMs, endMs], got [1, 2, 3]"
        );
        assert_eq!(msg(serde_json::json!([[1, "x"]])), "linksProperties['r2->r1']: outages: window bounds must be numbers, got [1, 'x']");
        assert_eq!(msg(serde_json::json!([[5, 5]])), "linksProperties['r2->r1']: outages: a window needs 0 <= startMs < endMs, got [5, 5]");
        assert_eq!(
            msg(serde_json::json!([[-1, 5]])),
            "linksProperties['r2->r1']: outages: a window needs 0 <= startMs < endMs, got [-1, 5]"
        );
        assert_eq!(msg(serde_json::json!([[10, 30], [20, 40]])), "linksProperties['r2->r1']: outages: windows overlap at 20 ms");
        assert_eq!(msg(serde_json::json!([[10, 30], [20.0, 40]])), "linksProperties['r2->r1']: outages: windows overlap at 20.0 ms");
        // editing
        let mut c = cm(base());
        assert!(set_outages(&mut c, "r2->r1", Some(&[(20000.0, 35000.0)])));
        assert_eq!(entry(&c, "r2->r1").unwrap()["outages"], serde_json::json!([[20000, 35000]]));
        assert_eq!(keys_with_outages(&c), vec!["r2->r1".to_string()]);
        assert!(set_outages(&mut c, "r2->r1", None));
        assert!(section(&c).is_none());
    }

    #[test]
    fn erlang_number_rules() {
        for ok in ["5", "+5", "-0", " 7 ", "1.5", "2.0e3", "1.0E-2"] {
            assert!(to_number(&Value::from(ok)).is_some(), "{ok}");
        }
        for bad in ["1e3", ".5", "5.", "1_000", "nan", "inf", "", "0x10"] {
            assert!(to_number(&Value::from(bad)).is_none(), "{bad}");
        }
        assert!(to_number(&Value::Bool(true)).is_none());
        assert_eq!(to_number(&serde_json::json!(3)), Some(3.0));
    }

    #[test]
    fn editing_keeps_the_rest_and_roundtrips() {
        let mut c = with_links(serde_json::json!({"default": {"latencyMs": 1}, "r1->c1": {"latencyMs": 20, "custom": true}}));
        assert_eq!(keys_for(&c, "c1", "r1"), vec!["r1->c1".to_string()]);
        assert!(set_number(&mut c, "r1->c1", "lossPct", "2.5"));
        assert!(set_number(&mut c, "r1<->r2", "bandwidthKbps", "1000"));
        assert!(set_loss_classes(&mut c, "r1<->r2", Some(&["data".to_string(), "bulk".to_string()])));
        assert_eq!(entry(&c, "r1->c1").unwrap()["lossPct"], serde_json::json!(2.5));
        assert_eq!(entry(&c, "r1<->r2").unwrap()["bandwidthKbps"], serde_json::json!(1000));
        // a bad text is kept as a string and reported
        assert!(set_number(&mut c, "r1->c1", "jitterMs", "abc"));
        // one error per entry, like the Python validator (here: the unknown property 'custom')
        assert_eq!(parse(&c, &[]).errors.len(), 1);
        assert!(set_number(&mut c, "r1->c1", "jitterMs", ""));
        remove_prop(&mut c, "r1->c1", "custom");
        assert!(parse(&c, &[]).errors.is_empty());
        let text = c.to_json_string();
        assert_eq!(ConnectionMap::from_json_str(&text).unwrap().to_json_string(), text);
        // rename and removal
        rename(&mut c, "r2", "router2");
        assert_eq!(keys_for(&c, "r1", "router2"), vec!["r1<->router2".to_string()]);
        remove_link(&mut c, "r1", "router2");
        remove_link(&mut c, "r1", "c1");
        remove_entry(&mut c, "default");
        assert!(section(&c).is_none(), "an empty section is removed");
        // a section that is not an object is never overwritten
        let mut bad = with_links(Value::from("x"));
        assert!(!set_number(&mut bad, "r1->c1", "latencyMs", "1"));
        assert_eq!(section(&bad), Some(&Value::from("x")));
    }
}
