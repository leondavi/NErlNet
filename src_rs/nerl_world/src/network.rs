//! The communication network of an experiment: the graph described by the
//! connection map (`conn_*.json`), the devices hosting each entity (DC), the
//! optional per-link emulation (`linksProperties`, parsed like
//! `src_py/apiServer/links_properties.py`), routes and a layered layout.

use indexmap::IndexMap;
use nerl_model::{DistributedConfig, EntityKind};
use serde_json::Value;
use std::collections::{HashMap, HashSet, VecDeque};

pub const MAIN_SERVER: &str = "mainServer";
pub const API_SERVER: &str = "apiServer";
const TRAFFIC_CLASSES: &[&str] = &["control", "fl", "data", "bulk"];

// ---------------------------------------------------------------------------
// linksProperties
// ---------------------------------------------------------------------------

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
        }
    }
}

impl LinkProps {
    /// Short label for an edge ("20 ms ±5 · 1 Mbps · 2% loss"), empty when nothing is emulated.
    pub fn label(&self) -> String {
        let mut parts = Vec::new();
        if self.latency_ms > 0.0 {
            if self.jitter_ms > 0.0 {
                parts.push(format!(
                    "{} ms ±{}",
                    trim(self.latency_ms),
                    trim(self.jitter_ms)
                ));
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
        parts.join(" · ")
    }
}

fn trim(v: f64) -> String {
    if v.fract() == 0.0 {
        format!("{v:.0}")
    } else {
        format!("{v}").trim_end_matches('0').to_string()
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
    /// Validation errors (same wording as the Python validator).
    pub errors: Vec<String>,
}

impl LinksProperties {
    /// Properties of the directed link `from -> to` (the default when unspecified).
    pub fn lookup(&self, from: &str, to: &str) -> &LinkProps {
        self.links
            .get(&(from.to_string(), to.to_string()))
            .unwrap_or(&self.default)
    }
}

fn to_number(v: &Value) -> Option<f64> {
    match v {
        Value::Number(n) => n.as_f64(),
        Value::String(s) => s.trim().parse().ok(),
        _ => None,
    }
}

fn parse_props(key: &str, props: &Value, base: &LinkProps) -> Result<LinkProps, String> {
    let err = |m: String| format!("linksProperties['{key}']: {m}");
    let obj = props
        .as_object()
        .ok_or_else(|| err(format!("properties must be an object, got {props}")))?;
    let mut p = base.clone();
    for (prop, value) in obj {
        if prop == "lossClasses" {
            let list = value
                .as_array()
                .ok_or_else(|| err(format!("lossClasses must be a list, got {value}")))?;
            let mut classes = Vec::new();
            for c in list {
                let name = c
                    .as_str()
                    .map(str::to_string)
                    .unwrap_or_else(|| c.to_string())
                    .trim()
                    .to_lowercase();
                if !TRAFFIC_CLASSES.contains(&name.as_str()) {
                    return Err(err(format!(
                        "lossClasses: unknown class {c} (known: {})",
                        TRAFFIC_CLASSES.join(", ")
                    )));
                }
                classes.push(name);
            }
            p.loss_classes = classes;
            continue;
        }
        let slot = match prop.as_str() {
            "latencyMs" => &mut p.latency_ms,
            "jitterMs" => &mut p.jitter_ms,
            "bandwidthKbps" => &mut p.bandwidth_kbps,
            "lossPct" => &mut p.loss_pct,
            "queuePkts" => &mut p.queue_pkts,
            other => return Err(err(format!("unknown property {other} (known: latencyMs, jitterMs, bandwidthKbps, lossPct, queuePkts, lossClasses)"))),
        };
        let n =
            to_number(value).ok_or_else(|| err(format!("{prop} must be a number, got {value}")))?;
        if n < 0.0 {
            return Err(err(format!("{prop} must be >= 0, got {value}")));
        }
        if prop == "lossPct" && n > 100.0 {
            return Err(err(format!("{prop} must be <= 100, got {value}")));
        }
        *slot = n;
    }
    Ok(p)
}

/// Directed adjacency of the communication graph exactly as `communication_graph` builds it.
pub fn communication_edges(conn: &Value) -> (HashSet<String>, HashSet<(String, String)>) {
    let mut vertices = HashSet::new();
    let mut edges = HashSet::new();
    if let Some(map) = conn.get("connectionsMap").and_then(Value::as_object) {
        for (router, entities) in map {
            let router = router.trim().to_string();
            vertices.insert(router.clone());
            let list: Vec<String> = match entities {
                Value::Array(a) => a
                    .iter()
                    .map(|v| {
                        v.as_str()
                            .map(str::to_string)
                            .unwrap_or_else(|| v.to_string())
                    })
                    .collect(),
                Value::String(s) => s.split(',').map(str::to_string).collect(),
                _ => Vec::new(),
            };
            for e in list {
                let e = e.trim().to_string();
                if e.is_empty() {
                    continue;
                }
                vertices.insert(e.clone());
                edges.insert((router.clone(), e.clone()));
                edges.insert((e.clone(), router.clone()));
                if e == MAIN_SERVER {
                    vertices.insert(API_SERVER.to_string());
                    edges.insert((router.clone(), API_SERVER.to_string()));
                    edges.insert((API_SERVER.to_string(), router.clone()));
                }
            }
        }
    }
    (vertices, edges)
}

/// Parse `linksProperties`, collecting every error (like `links_properties.validate`).
pub fn parse_links_properties(conn: &Value, dc_entities: &[String]) -> LinksProperties {
    let mut out = LinksProperties::default();
    let Some(links) = conn.get("linksProperties") else {
        return out;
    };
    out.present = true;
    let Some(links) = links.as_object() else {
        out.errors.push(format!(
            "linksProperties['linksProperties']: not an object: {links}"
        ));
        return out;
    };
    let (mut vertices, edges) = communication_edges(conn);
    vertices.extend(dc_entities.iter().cloned());
    if let Some(d) = links.get("default") {
        match parse_props("default", d, &LinkProps::default()) {
            Ok(p) => out.default = p,
            Err(e) => out.errors.push(e),
        }
    }
    let mut keys: Vec<&String> = links.keys().filter(|k| *k != "default").collect();
    keys.sort();
    for key in keys {
        let parsed = (|| -> Result<Vec<DirectedProps>, String> {
            let err = |m: &str| format!("linksProperties['{key}']: {m}");
            let (a, b, both) = if let Some((a, b)) = key.split_once("<->") {
                (a, b, true)
            } else if let Some((a, b)) = key.split_once("->") {
                (a, b, false)
            } else {
                return Err(err("bad link key (expected 'A->B' or 'A<->B')"));
            };
            let (a, b) = (a.trim().to_string(), b.trim().to_string());
            if a.is_empty() || b.is_empty() {
                return Err(err("bad link key (expected 'A->B' or 'A<->B')"));
            }
            for n in [&a, &b] {
                if !vertices.contains(n) {
                    return Err(err(&format!("unknown entity {n}")));
                }
            }
            if a == b {
                return Err(err("self link"));
            }
            if !edges.contains(&(a.clone(), b.clone())) {
                return Err(err(&format!(
                    "{a} and {b} are not adjacent in connectionsMap"
                )));
            }
            let props = parse_props(key, &links[key.as_str()], &out.default)?;
            let mut v = vec![((a.clone(), b.clone()), props.clone())];
            if both {
                v.push(((b, a), props));
            }
            Ok(v)
        })();
        match parsed {
            Ok(list) => {
                for (edge, props) in list {
                    if out.links.contains_key(&edge) {
                        out.errors.push(format!(
                            "linksProperties['{key}']: duplicate link {}->{}",
                            edge.0, edge.1
                        ));
                    } else {
                        out.links.insert(edge, props);
                    }
                }
            }
            Err(e) => out.errors.push(e),
        }
    }
    out
}

// ---------------------------------------------------------------------------
// Graph
// ---------------------------------------------------------------------------

/// Kind of a node of the network graph.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum NodeKind {
    MainServer,
    ApiServer,
    Router,
    Source,
    Client,
    Worker,
    Other,
}

impl NodeKind {
    /// Role label (matches the colour/icon helpers of the views).
    pub fn role(self) -> &'static str {
        match self {
            NodeKind::MainServer => "mainServer",
            NodeKind::ApiServer => "apiServer",
            NodeKind::Router => "router",
            NodeKind::Source => "source",
            NodeKind::Client => "client",
            NodeKind::Worker => "worker",
            NodeKind::Other => "entity",
        }
    }

    /// Layer of the layered layout (0 = top).
    fn layer(self) -> usize {
        match self {
            NodeKind::MainServer | NodeKind::ApiServer => 0,
            NodeKind::Router => 1,
            NodeKind::Source | NodeKind::Client | NodeKind::Other => 2,
            NodeKind::Worker => 3,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct NetNode {
    pub name: String,
    pub kind: NodeKind,
    /// Hosting device ("" when the entity is not placed on a device).
    pub device: String,
}

/// An undirected edge between node indices.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct NetEdge {
    pub a: usize,
    pub b: usize,
    /// Client → worker containment (not a network link).
    pub hosted: bool,
}

/// The whole network.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct NetGraph {
    pub nodes: Vec<NetNode>,
    pub edges: Vec<NetEdge>,
    /// (device name, IPv4) in DC order.
    pub devices: Vec<(String, String)>,
    pub links: LinksProperties,
}

impl NetGraph {
    /// Build from the DC and the raw connection-map JSON.
    pub fn build(dc: &DistributedConfig, conn: &Value) -> NetGraph {
        let mut g = NetGraph {
            devices: dc
                .devices
                .iter()
                .map(|d| (d.name.clone(), d.ipv4.clone()))
                .collect(),
            ..Default::default()
        };
        let device_of = |e: &str| {
            dc.device_of(e)
                .and_then(|i| dc.devices.get(i))
                .map(|d| d.name.clone())
                .unwrap_or_default()
        };
        let kind_of = |e: &str| match dc.entity_kind(e) {
            Some(EntityKind::MainServer) => NodeKind::MainServer,
            Some(EntityKind::ApiServer) => NodeKind::ApiServer,
            Some(EntityKind::Router) => NodeKind::Router,
            Some(EntityKind::Source) => NodeKind::Source,
            Some(EntityKind::Client) => NodeKind::Client,
            None if e == MAIN_SERVER => NodeKind::MainServer,
            None if e == API_SERVER => NodeKind::ApiServer,
            None => NodeKind::Other,
        };
        let (vertices, edges) = communication_edges(conn);
        let mut names: Vec<String> = dc.entity_names();
        let mut extra: Vec<String> = vertices
            .into_iter()
            .filter(|v| !names.contains(v))
            .collect();
        extra.sort();
        names.extend(extra);
        for n in &names {
            g.nodes.push(NetNode {
                name: n.clone(),
                kind: kind_of(n),
                device: device_of(n),
            });
        }
        // Workers hang below their client.
        for c in &dc.clients {
            for w in &c.workers {
                g.nodes.push(NetNode {
                    name: w.clone(),
                    kind: NodeKind::Worker,
                    device: device_of(&c.name),
                });
            }
        }
        let index: HashMap<String, usize> = g
            .nodes
            .iter()
            .enumerate()
            .map(|(i, n)| (n.name.clone(), i))
            .collect();
        let mut seen = HashSet::new();
        let mut sorted: Vec<(String, String)> = edges.into_iter().collect();
        sorted.sort();
        for (a, b) in sorted {
            let (Some(&ia), Some(&ib)) = (index.get(&a), index.get(&b)) else {
                continue;
            };
            let key = (ia.min(ib), ia.max(ib));
            if seen.insert(key) {
                g.edges.push(NetEdge {
                    a: key.0,
                    b: key.1,
                    hosted: false,
                });
            }
        }
        for c in &dc.clients {
            for w in &c.workers {
                if let (Some(&ia), Some(&ib)) = (index.get(&c.name), index.get(w)) {
                    g.edges.push(NetEdge {
                        a: ia,
                        b: ib,
                        hosted: true,
                    });
                }
            }
        }
        g.links = parse_links_properties(conn, &names);
        g
    }

    pub fn index_of(&self, name: &str) -> Option<usize> {
        self.nodes.iter().position(|n| n.name == name)
    }

    fn neighbours(&self, i: usize) -> Vec<usize> {
        self.edges
            .iter()
            .filter_map(|e| {
                if e.a == i {
                    Some(e.b)
                } else if e.b == i {
                    Some(e.a)
                } else {
                    None
                }
            })
            .collect()
    }

    /// Shortest path (node indices) from `from` to `to`, BFS over all edges.
    pub fn path(&self, from: usize, to: usize) -> Option<Vec<usize>> {
        let mut prev: HashMap<usize, usize> = HashMap::new();
        let mut q = VecDeque::from([from]);
        let mut seen = HashSet::from([from]);
        while let Some(u) = q.pop_front() {
            if u == to {
                let mut p = vec![to];
                let mut cur = to;
                while let Some(&b) = prev.get(&cur) {
                    p.push(b);
                    cur = b;
                }
                p.reverse();
                return Some(p);
            }
            let mut ns = self.neighbours(u);
            ns.sort();
            for v in ns {
                if seen.insert(v) {
                    prev.insert(v, u);
                    q.push_back(v);
                }
            }
        }
        None
    }

    /// Nodes and edges on the routes from `from` to each target (and to the main server).
    pub fn route(
        &self,
        from: &str,
        targets: &[String],
    ) -> (HashSet<usize>, HashSet<(usize, usize)>) {
        let mut nodes = HashSet::new();
        let mut edges = HashSet::new();
        let Some(f) = self.index_of(from) else {
            return (nodes, edges);
        };
        nodes.insert(f);
        let mut goals: Vec<&str> = targets.iter().map(String::as_str).collect();
        goals.push(MAIN_SERVER);
        for t in goals {
            let Some(ti) = self.index_of(t) else { continue };
            if let Some(p) = self.path(f, ti) {
                for w in p.windows(2) {
                    edges.insert((w[0].min(w[1]), w[0].max(w[1])));
                }
                nodes.extend(p);
            }
        }
        (nodes, edges)
    }

    /// Layered layout in a unit box: x in 0..1 (ordered by device to keep each
    /// device's entities together), y by layer (servers, routers, sources/clients, workers).
    pub fn layered_layout(&self) -> Vec<[f32; 2]> {
        let device_rank = |d: &str| {
            self.devices
                .iter()
                .position(|(n, _)| n == d)
                .unwrap_or(usize::MAX)
        };
        let used_layers: Vec<usize> = {
            let mut v: Vec<usize> = self.nodes.iter().map(|n| n.kind.layer()).collect();
            v.sort();
            v.dedup();
            v
        };
        let mut pos = vec![[0.5f32, 0.5f32]; self.nodes.len()];
        for (li, layer) in used_layers.iter().enumerate() {
            let mut members: Vec<usize> = (0..self.nodes.len())
                .filter(|i| self.nodes[*i].kind.layer() == *layer)
                .collect();
            members.sort_by_key(|i| {
                (
                    device_rank(&self.nodes[*i].device),
                    self.nodes[*i].name.clone(),
                )
            });
            let n = members.len().max(1) as f32;
            let y = if used_layers.len() > 1 {
                li as f32 / (used_layers.len() - 1) as f32
            } else {
                0.5
            };
            for (k, i) in members.iter().enumerate() {
                pos[*i] = [(k as f32 + 0.5) / n, y];
            }
        }
        pos
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn repo_file(p: &str) -> Value {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .join(p);
        serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap()
    }

    #[test]
    fn links_properties_like_the_python_validator() {
        let conn = json!({
            "connectionsMap": {"r1": ["mainServer", "c1", "r2"], "r2": ["r1", "s1"]},
            "linksProperties": {
                "default": {"latencyMs": 1, "lossClasses": ["data", "FL"]},
                "r1->c1": {"latencyMs": "20", "jitterMs": 5},
                "r1<->r2": {"bandwidthKbps": 1000, "lossPct": 2.5},
                "c1->s1": {"latencyMs": 1},
                "r1->x9": {"latencyMs": 1},
                "r2->s1": {"lossPct": 101},
                "r1->apiServer": {"color": 1}
            }
        });
        let lp = parse_links_properties(&conn, &[]);
        assert!(lp.present);
        assert_eq!(lp.default.latency_ms, 1.0);
        assert_eq!(lp.default.loss_classes, vec!["data", "fl"]);
        assert_eq!(lp.lookup("r1", "c1").latency_ms, 20.0);
        assert_eq!(lp.lookup("r1", "c1").jitter_ms, 5.0);
        assert_eq!(lp.lookup("c1", "r1"), &lp.default);
        assert_eq!(lp.lookup("r2", "r1").bandwidth_kbps, 1000.0);
        assert_eq!(lp.lookup("r1", "r2").label(), "1 ms · 1 Mbps · 2.5% loss");
        assert_eq!(lp.lookup("r1", "c1").label(), "20 ms ±5");
        let joined = lp.errors.join("\n");
        assert!(joined.contains("c1 and s1 are not adjacent"), "{joined}");
        assert!(joined.contains("unknown entity x9"));
        assert!(joined.contains("lossPct must be <= 100"));
        assert!(joined.contains("unknown property color"));
        assert_eq!(lp.errors.len(), 4);
        let none = parse_links_properties(&json!({"connectionsMap": {}}), &[]);
        assert!(!none.present && none.errors.is_empty());
        assert_eq!(LinkProps::default().label(), "");
    }

    #[test]
    fn builds_multi_router_graph_routes_and_layout() {
        let dc_v = repo_file("inputJsonsFiles/DistributedConfig/dc_mnist_4w_5d_4r_4s_rr.json");
        let conn = repo_file("inputJsonsFiles/ConnectionMap/conn_4Router4Client4S.json");
        let (dc, _) = DistributedConfig::from_value(&dc_v).unwrap();
        let g = NetGraph::build(&dc, &conn);
        let routers = g
            .nodes
            .iter()
            .filter(|n| n.kind == NodeKind::Router)
            .count();
        assert_eq!(routers, 4);
        assert!(g.nodes.iter().any(|n| n.kind == NodeKind::ApiServer));
        assert!(g.edges.iter().any(|e| e.hosted));
        // Every router-router edge appears once (undirected, deduplicated).
        let mut keys: Vec<(usize, usize)> = g
            .edges
            .iter()
            .filter(|e| !e.hosted)
            .map(|e| (e.a, e.b))
            .collect();
        let n = keys.len();
        keys.sort();
        keys.dedup();
        assert_eq!(keys.len(), n);
        // A route from a source reaches the main server through routers.
        let source = g
            .nodes
            .iter()
            .find(|n| n.kind == NodeKind::Source)
            .unwrap()
            .name
            .clone();
        let client = g
            .nodes
            .iter()
            .find(|n| n.kind == NodeKind::Client)
            .unwrap()
            .name
            .clone();
        let (nodes, edges) = g.route(&source, std::slice::from_ref(&client));
        assert!(nodes.contains(&g.index_of(MAIN_SERVER).unwrap()));
        assert!(nodes.contains(&g.index_of(&client).unwrap()));
        assert!(nodes.iter().any(|i| g.nodes[*i].kind == NodeKind::Router));
        assert!(!edges.is_empty());
        let pos = g.layered_layout();
        let ms = g.index_of(MAIN_SERVER).unwrap();
        let r = g
            .nodes
            .iter()
            .position(|n| n.kind == NodeKind::Router)
            .unwrap();
        assert!(pos[ms][1] < pos[r][1]);
        assert!(pos
            .iter()
            .all(|p| (0.0..=1.0).contains(&p[0]) && (0.0..=1.0).contains(&p[1])));
    }
}
