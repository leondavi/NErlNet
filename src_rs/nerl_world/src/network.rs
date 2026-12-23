//! The communication network of an experiment: the graph described by the
//! connection map (`conn_*.json`), the devices hosting each entity (DC), the
//! optional per-link emulation (`linksProperties`, parsed by
//! [`nerl_model::links`] with the rules of `nerlLinksProperties.erl`), routes
//! and a layered layout.
//!
//! The main server's API endpoint (`apiServer`) is part of the main server:
//! it is not a node of its own. The graph carries it as [`ApiEndpoint`], and
//! links the connection map draws to it end at the main server node
//! ([`NetEdge::api`]).

pub use nerl_model::links::LinksProperties;
use nerl_model::{ConnectionMap, DistributedConfig, EntityKind};
use serde_json::Value;
use std::collections::{HashMap, HashSet, VecDeque};

pub const MAIN_SERVER: &str = "mainServer";
pub const API_SERVER: &str = "apiServer";

// ---------------------------------------------------------------------------
// linksProperties
// ---------------------------------------------------------------------------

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

/// Parse `linksProperties` of a raw connection map with
/// [`nerl_model::links::parse`] (every error collected, same rules and
/// messages as the main server). `dc_entities` are extra graph vertices.
pub fn parse_links_properties(conn: &Value, dc_entities: &[String]) -> LinksProperties {
    let cm = ConnectionMap::from_value(conn).unwrap_or_else(|_| ConnectionMap {
        // no usable connectionsMap: still validate linksProperties (endpoints will be unknown)
        extras: conn
            .as_object()
            .map(|o| {
                o.iter()
                    .filter(|(k, _)| *k != "connectionsMap")
                    .map(|(k, v)| (k.clone(), v.clone()))
                    .collect()
            })
            .unwrap_or_default(),
        ..Default::default()
    });
    nerl_model::links::parse(&cm, dc_entities)
}

/// The error messages of parsed `linksProperties`.
pub fn links_errors(lp: &LinksProperties) -> Vec<String> {
    lp.errors.iter().map(|(_, m)| m.clone()).collect()
}

// ---------------------------------------------------------------------------
// Graph
// ---------------------------------------------------------------------------

/// Kind of a node of the network graph.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum NodeKind {
    /// The main server, with its API endpoint.
    MainServer,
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
            NodeKind::MainServer => 0,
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
    /// The main server end of this link is its API endpoint (the connection
    /// map names `apiServer`): drawn to the API pill of the main server node.
    pub api: bool,
}

/// The main server's API endpoint, shown on the main server node.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct ApiEndpoint {
    pub port: String,
    /// Device the file places it on ("" when unplaced).
    pub device: String,
    /// Not on the main server's device (a hand-written file).
    pub split: bool,
}

/// The whole network.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct NetGraph {
    pub nodes: Vec<NetNode>,
    pub edges: Vec<NetEdge>,
    /// (device name, IPv4) in DC order.
    pub devices: Vec<(String, String)>,
    pub links: LinksProperties,
    /// The main server's API endpoint.
    pub api: ApiEndpoint,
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
        let device_of = |e: &str| -> String {
            dc.device_of(e)
                .and_then(|i| dc.devices.get(i))
                .map(|d| d.name.clone())
                .unwrap_or_default()
        };
        let kind_of = |e: &str| match dc.entity_kind(e) {
            Some(EntityKind::MainServer | EntityKind::ApiServer) => NodeKind::MainServer,
            Some(EntityKind::Router) => NodeKind::Router,
            Some(EntityKind::Source) => NodeKind::Source,
            Some(EntityKind::Client) => NodeKind::Client,
            None if e == MAIN_SERVER => NodeKind::MainServer,
            None => NodeKind::Other,
        };
        g.api = ApiEndpoint {
            port: dc.api_endpoint().port.clone(),
            device: device_of(API_SERVER),
            split: dc.api_split(),
        };
        let (vertices, edges) = communication_edges(conn);
        // the API endpoint is drawn on the main server node
        let mut names: Vec<String> = dc.node_names();
        let mut extra: Vec<String> = vertices
            .into_iter()
            .filter(|v| !names.contains(v) && v != API_SERVER)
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
        // Links to the API endpoint end at the main server node. Every router
        // linked to the main server is also linked to its API endpoint at
        // runtime; those implied links are drawn once (plain links first).
        fn to_main(n: &str) -> &str {
            if n == API_SERVER {
                MAIN_SERVER
            } else {
                n
            }
        }
        for api_pass in [false, true] {
            for (a, b) in &sorted {
                let api = a == API_SERVER || b == API_SERVER;
                if api != api_pass {
                    continue;
                }
                let (Some(&ia), Some(&ib)) = (index.get(to_main(a)), index.get(to_main(b))) else {
                    continue;
                };
                let key = (ia.min(ib), ia.max(ib));
                if ia != ib && seen.insert(key) {
                    g.edges.push(NetEdge {
                        a: key.0,
                        b: key.1,
                        hosted: false,
                        api,
                    });
                }
            }
        }
        for c in &dc.clients {
            for w in &c.workers {
                if let (Some(&ia), Some(&ib)) = (index.get(&c.name), index.get(w)) {
                    g.edges.push(NetEdge {
                        a: ia,
                        b: ib,
                        hosted: true,
                        api: false,
                    });
                }
            }
        }
        let mut known = names.clone();
        known.push(API_SERVER.to_string());
        g.links = parse_links_properties(conn, &known);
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
    use nerl_model::links::LinkProps;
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
        let joined = links_errors(&lp).join("\n");
        assert!(joined.contains("c1 and s1 are not adjacent"), "{joined}");
        assert!(joined.contains("unknown entity x9"));
        assert!(joined.contains("lossPct must be <= 100"));
        assert!(joined.contains("unknown property color"));
        assert_eq!(lp.errors.len(), 4);
        let none = parse_links_properties(&json!({"connectionsMap": {}}), &[]);
        assert!(!none.present && none.errors.is_empty());
        assert_eq!(LinkProps::default().label(), "");
    }

    /// Numbers follow `nerlLinksProperties:to_number/1` (binary_to_integer,
    /// then binary_to_float): Python/Rust float syntax the main server
    /// rejects is an error here too.
    #[test]
    fn links_properties_numbers_like_the_main_server() {
        for bad in ["1e3", "inf", "nan", "-inf", ".5", "5.", "1_000", "0x10", ""] {
            let conn = json!({
                "connectionsMap": {"r1": ["mainServer", "c1"]},
                "linksProperties": {"r1->c1": {"latencyMs": bad}}
            });
            let lp = parse_links_properties(&conn, &[]);
            let errors = links_errors(&lp);
            assert_eq!(errors.len(), 1, "{bad:?}: {errors:?}");
            assert!(
                errors[0].contains(&format!("latencyMs must be a number, got '{bad}'")),
                "{bad:?}: {errors:?}"
            );
            assert_eq!(
                lp.lookup("r1", "c1"),
                &lp.default,
                "{bad:?} must not be applied"
            );
        }
        for (good, value) in [
            ("20", 20.0),
            ("+7", 7.0),
            (" 3 ", 3.0),
            ("1.5", 1.5),
            ("2.0e1", 20.0),
        ] {
            let conn = json!({
                "connectionsMap": {"r1": ["mainServer", "c1"]},
                "linksProperties": {"r1->c1": {"latencyMs": good}}
            });
            let lp = parse_links_properties(&conn, &[]);
            assert!(lp.errors.is_empty(), "{good:?}: {:?}", lp.errors);
            assert_eq!(lp.lookup("r1", "c1").latency_ms, value);
        }
        // no usable connectionsMap: the section is still validated
        let lp = parse_links_properties(&json!({"linksProperties": {"r1->c1": {}}}), &[]);
        assert!(links_errors(&lp)[0].contains("unknown entity r1"));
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
        // the API endpoint is part of the main server node, not a node of its own
        assert!(g.nodes.iter().all(|n| n.name != API_SERVER));
        assert_eq!(g.api.port, dc.api_endpoint().port);
        assert!(!g.api.split);
        let main = g.index_of(MAIN_SERVER).unwrap();
        assert!(
            g.edges.iter().all(|e| !e.api),
            "implied API links are drawn once"
        );
        assert!(g.edges.iter().any(|e| e.a == main || e.b == main));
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

    #[test]
    fn api_endpoint_is_part_of_the_main_server_node() {
        let mut dc = DistributedConfig::new_default();
        // r1 names the API endpoint only (no mainServer entry): one API link
        let conn = serde_json::json!({"connectionsMap": {"r1": ["apiServer", "c1", "s1"]}});
        let g = NetGraph::build(&dc, &conn);
        assert!(g.nodes.iter().all(|n| n.name != API_SERVER));
        let (main, r1) = (g.index_of(MAIN_SERVER).unwrap(), g.index_of("r1").unwrap());
        let api: Vec<&NetEdge> = g.edges.iter().filter(|e| e.api).collect();
        assert_eq!(api.len(), 1);
        assert_eq!(
            (api[0].a.min(api[0].b), api[0].a.max(api[0].b)),
            (main.min(r1), main.max(r1))
        );
        assert!(g.links.errors.is_empty());
        // a file that puts the API endpoint on another device is flagged
        dc.devices.push(nerl_model::Device {
            name: "pc2".into(),
            ipv4: "10.0.0.2".into(),
            ..Default::default()
        });
        dc.devices[0].entities.retain(|e| e != API_SERVER);
        dc.devices[1].entities.push(API_SERVER.into());
        let g = NetGraph::build(&dc, &conn);
        assert!(g.api.split);
        assert_eq!(g.api.device, "pc2");
    }
}
