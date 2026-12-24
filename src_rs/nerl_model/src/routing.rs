//! Router policies: validation and routing tables of a cluster.
//!
//! Mirrors `src_erl/NerlnetApp/src/nerlRouting.erl` and
//! `src_py/apiServer/router_policies.py`: same algorithms, same ordering and
//! the same message texts. The golden vectors in
//! `src_erl/NerlnetApp/test/data/routing/` are the contract (format and the
//! normative algorithm in its `README.md`, reference in `docs/Routing.md`).
//!
//! Inputs:
//!
//! * DC `routers` entries: `{"name", "policy", "failover", "qos"}`
//! * conn `routing` section: `{"linkCosts", "staticRoutes", "nextHopWeights"}`
//! * `nerlnetSettings.routing`: `{"ttl", "routeStats", "failover": {...}}`
//!
//! Policies (DC router `policy`): 0 = shortest path (routing table), 1 = ECMP.
//! An unknown code is a warning and runs as 0; entities that are not routers
//! always use 0.
//!
//! * [`compute`]: the tables from the directed edges and the json sections
//! * [`conn_edges`]: the communication graph as `jsonParser` builds it
//! * [`for_project`]: both from a [`DistributedConfig`] and a [`ConnectionMap`]

use crate::conn::ConnectionMap;
use crate::dc::DistributedConfig;
use crate::defs;
use serde_json::{json, Map, Value};
use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet, BinaryHeap, HashMap, HashSet, VecDeque};

pub const POLICY_SHORTEST_PATH: i64 = 0;
pub const POLICY_ECMP: i64 = 1;
pub const KNOWN_POLICIES: &[i64] = &[POLICY_SHORTEST_PATH, POLICY_ECMP];

pub const DEFAULT_TTL: i64 = 16;
pub const MIN_TTL: i64 = 2;
pub const MAX_TTL: i64 = 255;
pub const DEFAULT_LINK_COST: u64 = 1;
pub const MAX_LINK_COST: i64 = 65535;
pub const MAX_NEXT_HOP_WEIGHT: i64 = 100;
pub const MAX_CLASS_WEIGHT: i64 = 64;
pub const TRAFFIC_CLASSES: &[&str] = &["control", "fl", "data", "bulk"];
pub const DROPPABLE_CLASSES: &[&str] = &["data", "bulk"];
pub const DEFAULT_CLASS_WEIGHTS: &[(&str, i64)] = &[("control", 8), ("fl", 4), ("data", 2), ("bulk", 1)];
pub const DROP_POLICIES: &[&str] = &["tail", "head"];
pub const FAILOVER_REVERTS: &[&str] = &["never", "auto"];
pub const DEFAULT_FAIL_THRESHOLD: i64 = 3;
pub const DEFAULT_HOLD_DOWN_MS: i64 = 5000;
pub const DEFAULT_REVERT: &str = "never";
pub const DEFAULT_REVERT_QUIET_MS: i64 = 1000;
/// The conn json section of the routing configuration.
pub const ROUTING_FIELD: &str = "routing";
const ARROW: &str = " \u{2192} ";

/// `string:trim/1` whitespace of Erlang.
const ERL_WHITESPACE: &[char] = &['\t', '\n', '\u{0b}', '\u{0c}', '\r', ' ', '\u{85}', '\u{200e}', '\u{200f}', '\u{2028}', '\u{2029}'];

fn policy_name(policy: i64) -> &'static str {
    if policy == POLICY_ECMP {
        "ECMP"
    } else {
        "shortest path"
    }
}

// ==================================================================
// Result types
// ==================================================================

/// Failover parameters (`nerlnetSettings.routing.failover`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FailoverSettings {
    pub fail_threshold: i64,
    pub hold_down_ms: i64,
    pub revert: String,
    pub revert_quiet_ms: i64,
}

impl Default for FailoverSettings {
    fn default() -> Self {
        FailoverSettings {
            fail_threshold: DEFAULT_FAIL_THRESHOLD,
            hold_down_ms: DEFAULT_HOLD_DOWN_MS,
            revert: DEFAULT_REVERT.into(),
            revert_quiet_ms: DEFAULT_REVERT_QUIET_MS,
        }
    }
}

/// `nerlnetSettings.routing` with defaults filled, plus the transport wire.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RoutingSettings {
    pub ttl: i64,
    pub route_stats: bool,
    /// `frame` (the default) or `legacy` (`nerlnetSettings.transport.wire`).
    pub wire: String,
    pub failover: FailoverSettings,
}

impl Default for RoutingSettings {
    fn default() -> Self {
        RoutingSettings { ttl: DEFAULT_TTL, route_stats: false, wire: "frame".into(), failover: FailoverSettings::default() }
    }
}

/// Router QoS (`qos` of a DC router entry) with defaults filled.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Qos {
    /// `control`, `fl`, `data`, `bulk` weights.
    pub class_weights: BTreeMap<String, i64>,
    /// `data`, `bulk`: `tail` or `head`.
    pub drop_policy: BTreeMap<String, String>,
    /// `data`, `bulk`: 0 = off.
    pub max_queue_delay_ms: BTreeMap<String, i64>,
}

impl Default for Qos {
    fn default() -> Self {
        Qos {
            class_weights: DEFAULT_CLASS_WEIGHTS.iter().map(|(k, v)| (k.to_string(), *v)).collect(),
            drop_policy: DROPPABLE_CLASSES.iter().map(|k| (k.to_string(), "tail".to_string())).collect(),
            max_queue_delay_ms: DROPPABLE_CLASSES.iter().map(|k| (k.to_string(), 0)).collect(),
        }
    }
}

/// Options of one router entry.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RouterOptions {
    pub failover: bool,
    pub qos: Qos,
}

/// Kind of protection of a loop-free alternate.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Protection {
    /// The alternate avoids the primary next hop.
    Node,
    /// The alternate avoids only the link to the primary next hop.
    Link,
}

impl Protection {
    pub fn as_str(self) -> &'static str {
        match self {
            Protection::Node => "node",
            Protection::Link => "link",
        }
    }
}

/// Failover coverage of a router.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Coverage {
    pub covered: usize,
    pub total: usize,
    pub pct: usize,
}

/// Result of [`compute`]. `ok` when the configuration is valid; `errors`,
/// `warnings` and `infos` are sorted message lists without duplicates.
///
/// When the configuration parses but forwarding fails (no route, a loop, a
/// TTL below the longest path) the tables computed so far (`next_hops`,
/// `candidates`) are kept so a UI can show the faulty routes; `alternates`,
/// `coverage`, `longest_path` and `longest_detour` are filled only when `ok`.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Routing {
    pub ok: bool,
    pub errors: Vec<String>,
    pub warnings: Vec<String>,
    pub infos: Vec<String>,
    /// Every vertex of the graph (byte order).
    pub vertices: Vec<String>,
    /// Out-neighbours of every vertex in edge insertion order.
    pub out: BTreeMap<String, Vec<String>>,
    /// Router names (byte order).
    pub routers: Vec<String>,
    pub policies: BTreeMap<String, i64>,
    pub router_options: BTreeMap<String, RouterOptions>,
    pub settings: RoutingSettings,
    /// `linkCosts.default`.
    pub default_cost: u64,
    /// Directed link costs from `routing.linkCosts`.
    pub link_costs: BTreeMap<(String, String), u64>,
    pub costs_present: bool,
    /// `{origin: {destination: next hop}}` for every vertex.
    pub next_hops: BTreeMap<String, BTreeMap<String, String>>,
    /// `{vertex: {destination: [equal-cost next hops]}}` (sorted).
    pub candidates: BTreeMap<String, BTreeMap<String, Vec<String>>>,
    pub static_routes: BTreeMap<String, BTreeMap<String, String>>,
    pub next_hop_weights: BTreeMap<String, BTreeMap<String, i64>>,
    pub alternates: BTreeMap<String, BTreeMap<String, (String, Protection)>>,
    pub coverage: BTreeMap<String, Coverage>,
    /// Longest forwarding path: hops and path.
    pub longest_path: (usize, Vec<String>),
    /// Longest path with one failover detour (routers with failover on, frame
    /// wire): hops, path, the router that detours and its alternate; `None`
    /// when no router can detour.
    pub longest_detour: Option<(usize, Vec<String>, String, String)>,
}

impl Routing {
    /// Next hop from `origin` towards `dest`.
    pub fn next_hop(&self, origin: &str, dest: &str) -> Option<&str> {
        self.next_hops.get(origin)?.get(dest).map(String::as_str)
    }

    /// Forwarding path `[origin, …, dest]` following the assigned next hops.
    pub fn path(&self, origin: &str, dest: &str) -> Option<Vec<String>> {
        if origin == dest {
            return None;
        }
        let mut path = vec![origin.to_string()];
        let mut at = origin.to_string();
        let mut left = self.vertices.len();
        while at != dest {
            if left == 0 {
                return None;
            }
            let next = self.next_hop(&at, dest)?.to_string();
            if path.contains(&next) {
                return None;
            }
            path.push(next.clone());
            at = next;
            left -= 1;
        }
        Some(path)
    }

    pub fn candidates_of(&self, router: &str, dest: &str) -> &[String] {
        self.candidates.get(router).and_then(|m| m.get(dest)).map(Vec::as_slice).unwrap_or(&[])
    }

    pub fn alternate(&self, router: &str, dest: &str) -> Option<&(String, Protection)> {
        self.alternates.get(router)?.get(dest)
    }

    pub fn policy(&self, name: &str) -> i64 {
        self.policies.get(name).copied().unwrap_or(POLICY_SHORTEST_PATH)
    }

    pub fn is_router(&self, name: &str) -> bool {
        self.routers.binary_search_by(|r| r.as_str().cmp(name)).is_ok()
    }

    pub fn is_static(&self, router: &str, dest: &str) -> bool {
        self.static_routes.get(router).is_some_and(|m| m.contains_key(dest))
    }

    /// Whether `route.<dest>.<hop>` stats are kept: `routing.routeStats` or a policy other than 0.
    pub fn route_stats_enabled(&self, name: &str) -> bool {
        self.settings.route_stats || self.policy(name) != POLICY_SHORTEST_PATH
    }

    /// Cost of the directed link `a -> b`.
    pub fn cost(&self, a: &str, b: &str) -> u64 {
        self.link_costs.get(&(a.to_string(), b.to_string())).copied().unwrap_or(self.default_cost)
    }

    pub fn path_cost(&self, path: &[String]) -> u64 {
        path.windows(2).map(|w| self.cost(&w[0], &w[1])).sum()
    }

    /// Every message with its severity, errors first.
    pub fn messages(&self) -> Vec<(crate::validate::Severity, &str)> {
        use crate::validate::Severity;
        let mut out: Vec<(Severity, &str)> = self.errors.iter().map(|m| (Severity::Error, m.as_str())).collect();
        out.extend(self.warnings.iter().map(|m| (Severity::Warning, m.as_str())));
        out.extend(self.infos.iter().map(|m| (Severity::Info, m.as_str())));
        out
    }

    /// The result in the `expected` format of the golden vectors.
    pub fn expected(&self) -> Value {
        if !self.ok {
            return json!({"result": "error", "errors": self.errors});
        }
        let mut link_costs = Map::new();
        link_costs.insert("default".into(), json!(self.default_cost));
        for ((a, b), c) in &self.link_costs {
            link_costs.insert(format!("{a}->{b}"), json!(c));
        }
        let qos = |q: &Qos| json!({"classWeights": q.class_weights, "dropPolicy": q.drop_policy, "maxQueueDelayMs": q.max_queue_delay_ms});
        let options: Map<String, Value> =
            self.router_options.iter().map(|(r, o)| (r.clone(), json!({"failover": o.failover, "qos": qos(&o.qos)}))).collect();
        let candidates: Map<String, Value> =
            self.routers.iter().map(|r| (r.clone(), json!(self.candidates.get(r).cloned().unwrap_or_default()))).collect();
        let alternates: Map<String, Value> = self
            .alternates
            .iter()
            .map(|(r, alts)| {
                let m: Map<String, Value> =
                    alts.iter().map(|(d, (via, p))| (d.clone(), json!({"via": via, "protection": p.as_str()}))).collect();
                (r.clone(), Value::Object(m))
            })
            .collect();
        let coverage: Map<String, Value> =
            self.coverage.iter().map(|(r, c)| (r.clone(), json!({"covered": c.covered, "total": c.total, "pct": c.pct}))).collect();
        let f = &self.settings.failover;
        json!({
            "result": "ok",
            "warnings": self.warnings,
            "infos": self.infos,
            "policies": self.routers.iter().map(|r| (r.clone(), json!(self.policy(r)))).collect::<Map<String, Value>>(),
            "settings": {"ttl": self.settings.ttl, "routeStats": self.settings.route_stats, "wire": self.settings.wire,
                         "failover": {"failThreshold": f.fail_threshold, "holdDownMs": f.hold_down_ms,
                                      "revert": f.revert, "revertQuietMs": f.revert_quiet_ms}},
            "routerOptions": options,
            "linkCosts": link_costs,
            "costsPresent": self.costs_present,
            "nextHops": self.next_hops,
            "candidates": candidates,
            "static": self.static_routes,
            "nextHopWeights": self.next_hop_weights,
            "alternates": alternates,
            "coverage": coverage,
            "longestPath": {"hops": self.longest_path.0, "path": self.longest_path.1},
            "longestDetour": self.longest_detour.as_ref().map(|(hops, path, at, via)| json!({"hops": hops, "path": path, "at": at, "via": via})),
        })
    }

    /// Human-readable tables of every router.
    pub fn describe(&self) -> String {
        if !self.ok {
            return self.errors.join("\n");
        }
        let n_static: usize = self.static_routes.values().map(BTreeMap::len).sum();
        let mut out = format!(
            "routing: ttl {}, routeStats {}, link costs {}, static routes {}, longest path {} hops ({})\n",
            self.settings.ttl,
            self.settings.route_stats,
            if self.costs_present { "yes" } else { "no" },
            n_static,
            self.longest_path.0,
            self.longest_path.1.join(ARROW)
        );
        for r in &self.routers {
            out.push_str(&self.describe_one(r));
        }
        out
    }

    /// The table of one entity.
    pub fn describe_one(&self, name: &str) -> String {
        let policy = self.policy(name);
        let mut out = match (self.router_options.get(name), self.coverage.get(name)) {
            (Some(o), Some(c)) => format!(
                "router {name}: policy {policy} ({}), failover {}, alternates cover {}% ({} of {})\n",
                policy_name(policy),
                if o.failover { "on" } else { "off" },
                c.pct,
                c.covered,
                c.total
            ),
            _ => format!("{name}: policy {policy} ({})\n", policy_name(policy)),
        };
        let mut rows = vec![["destination", "next hop", "cost", "candidates", "alternate"].map(String::from).to_vec()];
        for (dest, hop) in self.next_hops.get(name).into_iter().flatten() {
            let alt = self.alternate(name, dest).map(|(v, p)| format!("{v} ({})", p.as_str())).unwrap_or_else(|| "-".into());
            rows.push(vec![
                dest.clone(),
                if self.is_static(name, dest) { format!("{hop} (static)") } else { hop.clone() },
                self.path(name, dest).map(|p| self.path_cost(&p)).unwrap_or(0).to_string(),
                self.candidates_of(name, dest).join(" "),
                alt,
            ]);
        }
        let widths: Vec<usize> = (0..5).map(|i| rows.iter().map(|r| r[i].chars().count()).max().unwrap_or(0)).collect();
        for row in rows {
            let cells: Vec<String> = row.iter().zip(&widths).map(|(c, w)| format!("{c:<w$}")).collect();
            out.push_str(&format!("  {}\n", cells.join("  ").trim_end()));
        }
        out
    }
}

// ==================================================================
// API
// ==================================================================

/// Directed edges of a conn json in the order `jsonParser` adds them:
/// connectionsMap entries in byte order of their names, each listed entity
/// in order; a router linked to mainServer first adds router <-> apiServer;
/// every connection adds Router -> Entity then Entity -> Router unless present.
pub fn conn_edges(conn: &Value) -> Vec<(String, String)> {
    let Some(connections) = conn.get("connectionsMap").and_then(Value::as_object) else { return Vec::new() };
    let mut edges = Vec::new();
    let mut seen = HashSet::new();
    let mut add = |a: &str, b: &str| {
        if seen.insert((a.to_string(), b.to_string())) {
            edges.push((a.to_string(), b.to_string()));
        }
    };
    let mut keys: Vec<&String> = connections.keys().collect();
    keys.sort();
    for router in keys {
        let Some(list) = connections[router.as_str()].as_array() else { continue };
        for entity in list {
            let entity = match entity {
                Value::String(s) => s.clone(),
                other => crate::pyjson::scalar_to_string(other),
            };
            if entity == defs::MAIN_SERVER {
                add(router, defs::API_SERVER);
                add(defs::API_SERVER, router);
            }
            add(router, &entity);
            add(&entity, router);
        }
    }
    edges
}

/// The parts of a DC the routing engine reads: `routers` and `nerlnetSettings`.
pub fn dc_routing_value(dc: &DistributedConfig) -> Value {
    let routers: Vec<Value> = dc
        .routers
        .iter()
        .map(|r| {
            let mut m = Map::new();
            m.insert("name".into(), Value::String(r.name.clone()));
            m.insert("port".into(), Value::String(r.port.clone()));
            if !r.policy.trim().is_empty() {
                m.insert("policy".into(), Value::String(r.policy.clone()));
            }
            for (k, v) in &r.extras {
                m.insert(k.clone(), v.clone());
            }
            Value::Object(m)
        })
        .collect();
    let settings: Map<String, Value> = dc.settings.extras.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
    json!({"routers": routers, "nerlnetSettings": settings})
}

/// Routing of a project: the communication graph of the connection map, the
/// router entries and settings of the DC, the conn `routing` section.
pub fn for_project(dc: &DistributedConfig, cm: &ConnectionMap) -> Routing {
    let conn = cm.to_value();
    compute(&conn_edges(&conn), &dc_routing_value(dc), &conn, None)
}

/// `(errors, warnings, infos)` of the routing configuration of a DC json and
/// a conn json (the messages the main server reports at deploy).
pub fn validate(dc: &Value, conn: &Value) -> (Vec<String>, Vec<String>, Vec<String>) {
    let r = compute(&conn_edges(conn), dc, conn, None);
    (r.errors, r.warnings, r.infos)
}

/// Parse the routing configuration and compute every table. `edges`: the
/// directed edges of the communication graph in insertion order; `dc` /
/// `conn`: decoded DC / conn json (only `routers`, `nerlnetSettings` and
/// `routing` are read); `routers`: router names (default: the names of the
/// DC router entries that are vertices).
pub fn compute(edges: &[(String, String)], dc: &Value, conn: &Value, routers: Option<&[String]>) -> Routing {
    let g = Graph::new(edges);
    let empty = Vec::new();
    let dc_routers = dc.get("routers").and_then(Value::as_array).unwrap_or(&empty);
    let mut router_ids: Vec<usize> = match routers {
        Some(list) => list.iter().filter_map(|r| g.id(r)).collect(),
        None => dc_routers.iter().filter_map(|e| e.get("name").and_then(Value::as_str)).filter_map(|n| g.id(n)).collect(),
    };
    router_ids.sort_unstable();
    router_ids.dedup();
    let mut is_router = vec![false; g.n()];
    for &r in &router_ids {
        is_router[r] = true;
    }
    let ctx = Ctx { g: &g, is_router: &is_router };

    let mut errors = Vec::new();
    let mut warnings0 = Vec::new();
    let (options, policies) = parse_dc_routers(dc_routers, &ctx, &router_ids, &mut warnings0, &mut errors);
    let settings = parse_settings(dc.get("nerlnetSettings"), &mut errors);
    let mut routing = Map::new();
    if let Some(r) = conn.get(ROUTING_FIELD) {
        match r.as_object() {
            Some(m) => routing = m.clone(),
            None => errors.push("routing must be an object".into()),
        }
    }
    let (costs, default_cost, costs_present) = parse_link_costs(&routing, &ctx, &mut errors);
    let statics = parse_static_routes(&routing, &ctx, &mut errors);
    let weights = parse_next_hop_weights(&routing, &ctx, &mut errors);

    let name = |i: usize| g.names[i].clone();
    let mut result = Routing {
        vertices: g.names.clone(),
        out: (0..g.n()).map(|v| (name(v), g.out[v].iter().map(|&n| name(n)).collect())).collect(),
        routers: router_ids.iter().map(|&r| name(r)).collect(),
        default_cost,
        settings,
        ..Default::default()
    };
    if !errors.is_empty() {
        result.errors = finish(errors);
        return result;
    }
    result.policies = router_ids.iter().map(|&r| (name(r), policies[r])).collect();
    result.router_options = options.iter().map(|(&r, o)| (name(r), o.clone())).collect();
    result.link_costs = costs.iter().map(|(&(a, b), &c)| ((name(a), name(b)), c)).collect();
    result.costs_present = costs_present;
    result.static_routes = statics.iter().map(|(&r, m)| (name(r), m.iter().map(|(&d, &n)| (name(d), name(n))).collect())).collect();
    result.next_hop_weights = weights.iter().map(|(&r, m)| (name(r), m.iter().map(|(&n, &w)| (name(n), w)).collect())).collect();

    let engine =
        Engine { g: &g, is_router: &is_router, policies: &policies, costs: &costs, default_cost, costs_present, statics: &statics };
    engine.build(&mut result, &router_ids, &options, &weights, warnings0);
    result
}

// ==================================================================
// Graph and engine (vertex ids are indices in byte order of names)
// ==================================================================

struct Graph {
    names: Vec<String>,
    index: HashMap<String, usize>,
    /// Out-neighbours in edge insertion order.
    out: Vec<Vec<usize>>,
    inn: Vec<Vec<usize>>,
    adj: HashSet<(usize, usize)>,
}

impl Graph {
    fn new(edges: &[(String, String)]) -> Graph {
        let names: Vec<String> = edges.iter().flat_map(|(a, b)| [a.clone(), b.clone()]).collect::<BTreeSet<_>>().into_iter().collect();
        let index: HashMap<String, usize> = names.iter().enumerate().map(|(i, n)| (n.clone(), i)).collect();
        let mut g = Graph { out: vec![Vec::new(); names.len()], inn: vec![Vec::new(); names.len()], names, index, adj: HashSet::new() };
        for (a, b) in edges {
            let (a, b) = (g.index[a], g.index[b]);
            if g.adj.insert((a, b)) {
                g.out[a].push(b);
                g.inn[b].push(a);
            }
        }
        g
    }

    fn n(&self) -> usize {
        self.names.len()
    }

    fn id(&self, name: &str) -> Option<usize> {
        self.index.get(name).copied()
    }

    fn adjacent(&self, a: usize, b: usize) -> bool {
        self.adj.contains(&(a, b))
    }
}

struct Ctx<'a> {
    g: &'a Graph,
    is_router: &'a [bool],
}

type Statics = BTreeMap<usize, BTreeMap<usize, usize>>;
type Dist = Vec<Option<u64>>;

struct Engine<'a> {
    g: &'a Graph,
    is_router: &'a [bool],
    policies: &'a [i64],
    costs: &'a HashMap<(usize, usize), u64>,
    default_cost: u64,
    costs_present: bool,
    statics: &'a Statics,
}

impl Engine<'_> {
    fn cost(&self, a: usize, b: usize) -> u64 {
        self.costs.get(&(a, b)).copied().unwrap_or(self.default_cost)
    }

    fn static_of(&self, x: usize, d: usize) -> Option<usize> {
        self.statics.get(&x).and_then(|m| m.get(&d)).copied()
    }

    /// Distance of every vertex to `d` (reverse Dijkstra); restricted: only `d` and routers are transited.
    fn dijkstra_to(&self, d: usize, restricted: bool) -> Dist {
        let mut dist: Dist = vec![None; self.g.n()];
        let mut done = vec![false; self.g.n()];
        dist[d] = Some(0);
        let mut heap = BinaryHeap::new();
        heap.push(Reverse((0u64, d)));
        while let Some(Reverse((dv, v))) = heap.pop() {
            if done[v] {
                continue;
            }
            done[v] = true;
            if restricted && v != d && !self.is_router[v] {
                continue;
            }
            for &u in &self.g.inn[v] {
                let nd = dv + self.cost(u, v);
                if dist[u].is_none_or(|x| x > nd) {
                    dist[u] = Some(nd);
                    heap.push(Reverse((nd, u)));
                }
            }
        }
        dist
    }

    /// Equal-cost next hops of `s` towards `d` (sorted): routers-only transit, else unrestricted.
    fn candidate_set(&self, s: usize, d: usize, sorted_out: &[Vec<usize>], dist_r: &[Dist], dist_u: &[Dist]) -> Vec<usize> {
        let dr = &dist_r[d];
        if let Some(ds) = dr[s] {
            return sorted_out[s]
                .iter()
                .copied()
                .filter(|&n| (n == d || self.is_router[n]) && dr[n].is_some_and(|dn| self.cost(s, n) + dn == ds))
                .collect();
        }
        let du = &dist_u[d];
        if let Some(ds) = du[s] {
            return sorted_out[s].iter().copied().filter(|&n| du[n].is_some_and(|dn| self.cost(s, n) + dn == ds)).collect();
        }
        Vec::new()
    }

    fn bfs_next_hops(&self, s: usize) -> HashMap<usize, usize> {
        let mut queue: VecDeque<(usize, usize)> = self.g.out[s].iter().map(|&n| (s, n)).collect();
        let mut seen = vec![false; self.g.n()];
        seen[s] = true;
        let mut hops = HashMap::new();
        while let Some((src, dst)) = queue.pop_front() {
            if seen[dst] {
                continue;
            }
            seen[dst] = true;
            let hop = if src == s { dst } else { hops[&src] };
            hops.insert(dst, hop);
            queue.extend(self.g.out[dst].iter().map(|&n| (dst, n)));
        }
        hops
    }

    fn origin_table(&self, s: usize, cands: &BTreeMap<usize, Vec<usize>>) -> BTreeMap<usize, usize> {
        let pinned = self.statics.get(&s);
        let is_pinned = |d: &usize| pinned.is_some_and(|p| p.contains_key(d));
        let free: Vec<usize> = cands.keys().copied().filter(|d| !is_pinned(d)).collect();
        let mut assigned = BTreeMap::new();
        if self.policies[s] == POLICY_ECMP {
            // smooth weighted round robin per distinct candidate set (weights 1)
            let mut states: HashMap<Vec<usize>, Vec<i64>> = HashMap::new();
            for d in free {
                let set = &cands[&d];
                if set.len() == 1 {
                    assigned.insert(d, set[0]);
                    continue;
                }
                let current = states.entry(set.clone()).or_insert_with(|| vec![0; set.len()]);
                for c in current.iter_mut() {
                    *c += 1;
                }
                let mut pick = 0;
                for i in 1..set.len() {
                    if current[i] > current[pick] {
                        pick = i;
                    }
                }
                current[pick] -= set.len() as i64;
                assigned.insert(d, set[pick]);
            }
        } else if self.costs_present {
            for d in free {
                assigned.insert(d, cands[&d][0]);
            }
        } else {
            let bfs = self.bfs_next_hops(s);
            for d in free {
                if let Some(&h) = bfs.get(&d) {
                    assigned.insert(d, h);
                }
            }
        }
        if let Some(p) = pinned {
            for d in cands.keys() {
                if let Some(&h) = p.get(d) {
                    assigned.insert(*d, h);
                }
            }
        }
        assigned
    }

    fn path(&self, next_hops: &[BTreeMap<usize, usize>], origin: usize, dest: usize) -> Option<Vec<usize>> {
        if origin == dest {
            return None;
        }
        let mut path = vec![origin];
        let (mut at, mut left) = (origin, self.g.n());
        while at != dest {
            if left == 0 {
                return None;
            }
            let next = *next_hops[at].get(&dest)?;
            if path.contains(&next) {
                return None;
            }
            path.push(next);
            at = next;
            left -= 1;
        }
        Some(path)
    }

    fn path_cost(&self, path: Option<&[usize]>) -> u64 {
        path.map(|p| p.windows(2).map(|w| self.cost(w[0], w[1])).sum()).unwrap_or(0)
    }

    /// Forwarding branches towards `d`: the static route, every ECMP candidate of a policy 1 router, else the next hop.
    fn branches_to(&self, d: usize, next_hops: &[BTreeMap<usize, usize>], cands: &[BTreeMap<usize, Vec<usize>>]) -> Vec<Vec<usize>> {
        (0..self.g.n())
            .map(|x| {
                if x == d {
                    Vec::new()
                } else if let Some(h) = self.static_of(x, d) {
                    vec![h]
                } else if self.policies[x] == POLICY_ECMP {
                    cands[x].get(&d).cloned().unwrap_or_default()
                } else {
                    next_hops[x].get(&d).map(|&h| vec![h]).unwrap_or_default()
                }
            })
            .collect()
    }

    fn build(
        &self,
        result: &mut Routing,
        routers: &[usize],
        options: &BTreeMap<usize, RouterOptions>,
        weights: &BTreeMap<usize, BTreeMap<usize, i64>>,
        warnings0: Vec<String>,
    ) {
        let n = self.g.n();
        let names = &self.g.names;
        let dist_r: Vec<Dist> = (0..n).map(|d| self.dijkstra_to(d, true)).collect();
        let dist_u: Vec<Dist> = (0..n).map(|d| self.dijkstra_to(d, false)).collect();
        let sorted_out: Vec<Vec<usize>> = (0..n)
            .map(|v| {
                let mut o: Vec<usize> = self.g.out[v].iter().copied().filter(|&x| x != v).collect();
                o.sort_unstable();
                o.dedup();
                o
            })
            .collect();
        let cands: Vec<BTreeMap<usize, Vec<usize>>> = (0..n)
            .map(|s| {
                (0..n)
                    .filter(|&d| d != s)
                    .filter_map(|d| {
                        let c = self.candidate_set(s, d, &sorted_out, &dist_r, &dist_u);
                        (!c.is_empty()).then_some((d, c))
                    })
                    .collect()
            })
            .collect();
        let next_hops: Vec<BTreeMap<usize, usize>> = (0..n).map(|s| self.origin_table(s, &cands[s])).collect();
        result.candidates = (0..n)
            .map(|s| {
                (
                    names[s].clone(),
                    cands[s].iter().map(|(&d, c)| (names[d].clone(), c.iter().map(|&x| names[x].clone()).collect())).collect(),
                )
            })
            .collect();
        result.next_hops = (0..n)
            .map(|s| (names[s].clone(), next_hops[s].iter().map(|(&d, &h)| (names[d].clone(), names[h].clone())).collect()))
            .collect();

        // forwarding simulation
        let branches: Vec<Vec<Vec<usize>>> = (0..n).map(|d| self.branches_to(d, &next_hops, &cands)).collect();
        let mut errors = Vec::new();
        for d in 0..n {
            for x in 0..n {
                if x != d && branches[d][x].is_empty() {
                    errors.push(format!("no route from {} to {}", names[x], names[d]));
                }
            }
        }
        for (d, br) in branches.iter().enumerate() {
            if let Some(e) = self.loop_error(d, br) {
                errors.push(e);
            }
        }
        if !errors.is_empty() {
            result.errors = finish(errors);
            return;
        }
        let (hops, longest, memos) = longest_path(n, &branches);
        let ttl = result.settings.ttl;
        if ttl < hops as i64 {
            let path: Vec<&str> = longest.iter().map(|&v| names[v].as_str()).collect();
            result.errors = vec![format!(
                "nerlnetSettings.routing.ttl {ttl} must be at least the longest forwarding path ({hops} hops: {})",
                path.join(ARROW)
            )];
            return;
        }
        result.longest_path = (hops, longest.iter().map(|&v| names[v].clone()).collect());

        // alternates and coverage
        let mut alternates: BTreeMap<usize, BTreeMap<usize, (usize, Protection)>> = routers.iter().map(|&r| (r, BTreeMap::new())).collect();
        let mut totals: BTreeMap<usize, usize> = routers.iter().map(|&r| (r, 0)).collect();
        for (d, br) in branches.iter().enumerate() {
            let reach = reach_sets(n, d, br);
            for &s in routers {
                let Some(&primary) = next_hops[s].get(&d) else { continue };
                if self.static_of(s, d).is_some() {
                    continue;
                }
                *totals.get_mut(&s).expect("router") += 1;
                let mut best: Option<(u64, usize, Protection)> = None;
                for &nb in &sorted_out[s] {
                    if nb == primary || !(nb == d || self.is_router[nb]) || reach[nb].contains(&s) {
                        continue;
                    }
                    let protection = if d != primary && !reach[nb].contains(&primary) { Protection::Node } else { Protection::Link };
                    let cost = if nb == d { 0 } else { self.path_cost(self.path(&next_hops, nb, d).as_deref()) };
                    if best.is_none_or(|(c, v, _)| (cost, nb) < (c, v)) {
                        best = Some((cost, nb, protection));
                    }
                }
                if let Some((_, via, p)) = best {
                    alternates.get_mut(&s).expect("router").insert(d, (via, p));
                }
            }
        }
        for &s in routers {
            let total = totals[&s];
            let covered = alternates[&s].len();
            let pct = (covered * 100).checked_div(total).unwrap_or(100);
            result.coverage.insert(names[s].clone(), Coverage { covered, total, pct });
        }
        result.alternates = alternates
            .iter()
            .map(|(&s, m)| (names[s].clone(), m.iter().map(|(&d, &(v, p))| (names[d].clone(), (names[v].clone(), p))).collect()))
            .collect();
        let failover: Vec<usize> = routers.iter().copied().filter(|r| result.settings.wire != "legacy" && options[r].failover).collect();
        result.longest_detour = longest_detour(n, &branches, &memos, &failover, &alternates)
            .map(|(h, path, at, via)| (h, path.iter().map(|&v| names[v].clone()).collect(), names[at].clone(), names[via].clone()));

        // warnings
        let mut warnings = warnings0;
        for o in 0..n {
            for d in 0..n {
                if o == d {
                    continue;
                }
                let Some(path) = self.path(&next_hops, o, d) else { continue };
                if path.len() < 2 {
                    continue;
                }
                let first_hop = path[1];
                let inter = path[1..path.len() - 1].iter().find(|&&v| !self.is_router[v]);
                if let Some(&x) = inter {
                    if self.is_router[o] || !self.is_router[first_hop] {
                        warnings.push(format!(
                            "route {}{ARROW}{} passes through {}; only routers forward legacy messages",
                            names[o], names[d], names[x]
                        ));
                    }
                }
            }
        }
        for &r in routers {
            if result.settings.wire == "legacy" && options[&r].failover {
                warnings.push(format!("router {}: failover has no effect with transport wire legacy (frames only)", names[r]));
            }
        }
        if let Some((dhops, path, at, via)) = &result.longest_detour {
            if ttl < *dhops as i64 {
                warnings.push(format!(
                    "nerlnetSettings.routing.ttl {ttl} should be at least {dhops}, the longest path with one failover detour \
                     ({}, detour at {at} via {via}); frames on that detour would expire",
                    path.join(ARROW)
                ));
            }
        }

        // infos
        let mut infos = Vec::new();
        for &r in routers {
            if self.policies[r] == POLICY_ECMP && !cands[r].iter().any(|(&d, c)| c.len() > 1 && self.static_of(r, d).is_none()) {
                infos.push(format!("router {}: ECMP has no effect (no destination has two equal-cost next hops)", names[r]));
            }
        }
        for (&r, routes) in self.statics {
            for (&d, &hop) in routes {
                let cost = self.path_cost(self.path(&next_hops, r, d).as_deref());
                let shortest = if (self.costs_present || self.policies[r] == POLICY_ECMP) && dist_r[d][r].is_some() {
                    dist_r[d][r].unwrap_or(0)
                } else {
                    dist_u[d][r].unwrap_or(0)
                };
                if cost > shortest {
                    infos.push(format!(
                        "static route {}{ARROW}{} via {}: path cost {cost} is above the shortest cost {shortest}",
                        names[r], names[d], names[hop]
                    ));
                }
            }
        }
        for &r in routers {
            if options[&r].failover {
                let c = result.coverage[&names[r]];
                infos.push(format!("router {}: failover covers {}% of destinations ({} of {})", names[r], c.pct, c.covered, c.total));
            }
        }
        for &r in weights.keys() {
            infos.push(format!("router {}: nextHopWeights are not applied yet (equal weights are used)", names[r]));
        }
        result.ok = true;
        result.warnings = finish(warnings);
        result.infos = finish(infos);
    }

    fn loop_error(&self, d: usize, br: &[Vec<usize>]) -> Option<String> {
        let cycle = find_cycle(self.g.n(), d, br)?;
        let names = &self.g.names;
        let static_at: Vec<usize> = cycle.iter().copied().filter(|&x| self.static_of(x, d).is_some()).collect();
        let fmt = |p: &[usize]| p.iter().map(|&v| names[v].as_str()).collect::<Vec<_>>().join(ARROW);
        match static_at.iter().min() {
            None => {
                let start = *cycle.iter().min().expect("non-empty cycle");
                let path = rotate(&cycle, start);
                Some(format!("route {}{ARROW}{} creates a loop: {}", names[start], names[d], fmt(&path)))
            }
            Some(&start) => {
                let path = rotate(&cycle, start);
                Some(format!("static route {}{ARROW}{} via {} creates a loop: {}", names[start], names[d], names[path[1]], fmt(&path)))
            }
        }
    }
}

/// First cycle of the forwarding graph towards `d` (depth first from every vertex in byte order).
fn find_cycle(n: usize, d: usize, br: &[Vec<usize>]) -> Option<Vec<usize>> {
    // 0 white, 1 grey, 2 black
    fn dfs(v: usize, d: usize, br: &[Vec<usize>], color: &mut [u8], stack: &mut Vec<usize>) -> Option<Vec<usize>> {
        if v == d || color[v] == 2 {
            return None;
        }
        if color[v] == 1 {
            let i = stack.iter().position(|&x| x == v).expect("grey vertex on the stack");
            return Some(stack[i..].to_vec());
        }
        color[v] = 1;
        stack.push(v);
        for &nb in &br[v] {
            if let Some(c) = dfs(nb, d, br, color, stack) {
                return Some(c);
            }
        }
        stack.pop();
        color[v] = 2;
        None
    }
    let mut color = vec![0u8; n];
    (0..n).find_map(|v| dfs(v, d, br, &mut color, &mut Vec::new()))
}

fn rotate(cycle: &[usize], start: usize) -> Vec<usize> {
    let i = cycle.iter().position(|&x| x == start).expect("start on the cycle");
    let mut out: Vec<usize> = cycle[i..].iter().chain(&cycle[..i]).copied().collect();
    out.push(start);
    out
}

/// Longest forwarding path in hops; ties: first origin, then destination (byte order), then first branch.
/// Longest hops from a vertex and its first branch.
type Memo = Option<(i64, Option<usize>)>;

/// Also returns the memo of every destination.
fn longest_path(n: usize, branches: &[Vec<Vec<usize>>]) -> (usize, Vec<usize>, Vec<Vec<Memo>>) {
    fn longest_from(v: usize, d: usize, br: &[Vec<usize>], memo: &mut [Memo]) -> i64 {
        if v == d {
            memo[d] = Some((0, None));
            return 0;
        }
        if let Some((h, _)) = memo[v] {
            return h;
        }
        let mut best: (i64, Option<usize>) = (-1, None);
        for &nb in &br[v] {
            let h = longest_from(nb, d, br, memo);
            if h + 1 > best.0 {
                best = (h + 1, Some(nb));
            }
        }
        memo[v] = Some(best);
        best.0
    }
    let memos: Vec<Vec<Memo>> = (0..n)
        .map(|d| {
            let mut memo = vec![None; n];
            for v in 0..n {
                longest_from(v, d, &branches[d], &mut memo);
            }
            memo
        })
        .collect();
    let (mut best_hops, mut best_path) = (0i64, Vec::new());
    for o in 0..n {
        for (d, memo) in memos.iter().enumerate() {
            if o == d {
                continue;
            }
            let (h, _) = memo[o].expect("memo filled");
            if h > best_hops {
                best_hops = h;
                best_path = walk(memo, o, d);
            }
        }
    }
    (best_hops.max(0) as usize, best_path, memos)
}

/// Longest forwarding path from `v` to `d` following a `longest_path` memo.
fn walk(memo: &[Memo], mut v: usize, d: usize) -> Vec<usize> {
    let mut path = vec![v];
    while v != d {
        v = memo[v].and_then(|(_, next)| next).expect("path to the destination");
        path.push(v);
    }
    path
}

/// Longest path with one failover detour: hops, path, router, alternate.
///
/// A frame towards `d` reaches router `r` (failover on, frame wire) on the
/// longest forwarding path ending at `r`, `r` hands it to its alternate `a`
/// (one hop, same TTL, REROUTED: never detoured again) and `a` forwards it on
/// its longest forwarding path to `d`. Routers and destinations in byte order,
/// ties keep the first; the path to `r` is the longest-predecessor walk (ties:
/// smallest name), the path from `a` the longest forwarding path memo.
fn longest_detour(
    n: usize,
    branches: &[Vec<Vec<usize>>],
    memos: &[Vec<Memo>],
    failover: &[usize],
    alternates: &BTreeMap<usize, BTreeMap<usize, (usize, Protection)>>,
) -> Option<(usize, Vec<usize>, usize, usize)> {
    if failover.is_empty() {
        return None;
    }
    let pres: Vec<Vec<(usize, Option<usize>)>> = (0..n).map(|d| longest_to(n, d, &branches[d])).collect();
    let mut best: Option<(usize, Vec<usize>, usize, usize)> = None;
    for &r in failover {
        for (&d, &(a, _)) in &alternates[&r] {
            let pre = &pres[d];
            let post = memos[d][a].map_or(0, |(h, _)| h.max(0) as usize);
            let hops = pre[r].0 + 1 + post;
            if best.as_ref().is_none_or(|(h, ..)| hops > *h) {
                let mut back = vec![r];
                let mut v = r;
                while let Some(p) = pre[v].1 {
                    back.push(p);
                    v = p;
                }
                back.reverse();
                back.extend(walk(&memos[d], a, d));
                best = Some((hops, back, r, a));
            }
        }
    }
    best
}

/// Longest forwarding path towards `d` ending at every vertex: hops and the
/// predecessor on it (`None` when the vertex is the origin).
fn longest_to(n: usize, d: usize, br: &[Vec<usize>]) -> Vec<(usize, Option<usize>)> {
    fn visit(v: usize, preds: &[Vec<usize>], memo: &mut [Option<(usize, Option<usize>)>]) -> usize {
        if let Some((h, _)) = memo[v] {
            return h;
        }
        let mut best = (0, None);
        for &x in &preds[v] {
            let h = visit(x, preds, memo) + 1;
            if h > best.0 {
                best = (h, Some(x));
            }
        }
        memo[v] = Some(best);
        best.0
    }
    let mut preds = vec![Vec::new(); n];
    for (x, hops) in br.iter().enumerate() {
        if x != d {
            for &nb in hops {
                preds[nb].push(x);
            }
        }
    }
    let mut memo = vec![None; n];
    for v in 0..n {
        visit(v, &preds, &mut memo);
    }
    memo.into_iter().map(|m| m.unwrap_or((0, None))).collect()
}

/// Vertices on any forwarding path from every vertex to `d` (both included).
fn reach_sets(n: usize, d: usize, br: &[Vec<usize>]) -> Vec<HashSet<usize>> {
    fn reach(v: usize, d: usize, br: &[Vec<usize>], sets: &mut [Option<HashSet<usize>>]) {
        if sets[v].is_some() {
            return;
        }
        let mut set = HashSet::from([v]);
        if v != d {
            for &nb in &br[v] {
                reach(nb, d, br, sets);
                set.extend(sets[nb].as_ref().expect("computed").iter().copied());
            }
        }
        sets[v] = Some(set);
    }
    let mut sets = vec![None; n];
    for v in 0..n {
        reach(v, d, br, &mut sets);
    }
    sets.into_iter().map(|s| s.unwrap_or_default()).collect()
}

fn finish(messages: Vec<String>) -> Vec<String> {
    messages.into_iter().collect::<BTreeSet<_>>().into_iter().collect()
}

// ==================================================================
// Value helpers (nerlSettings conversion rules)
// ==================================================================

fn erl_trim(s: &str) -> &str {
    s.trim_matches(ERL_WHITESPACE)
}

/// Integer, integral float or numeric string; `None` otherwise.
pub fn to_integer(v: &Value) -> Option<i64> {
    match v {
        Value::Number(n) => {
            n.as_i64().or_else(|| n.as_f64().filter(|f| f.is_finite() && f.fract() == 0.0 && f.abs() < 9.2e18).map(|f| f as i64))
        }
        Value::String(s) => {
            let t = erl_trim(s);
            let digits = t.strip_prefix(['+', '-']).unwrap_or(t);
            if !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()) {
                t.parse::<i64>().ok()
            } else {
                None
            }
        }
        _ => None,
    }
}

fn normalize(v: &Value) -> Option<String> {
    match v {
        Value::Bool(b) => Some(b.to_string()),
        Value::String(s) => Some(erl_trim(s).to_lowercase()),
        _ => None,
    }
}

/// `true`/`false` or the strings `"true"`/`"false"` (case and spaces ignored).
pub fn to_bool(v: &Value) -> Option<bool> {
    match normalize(v).as_deref() {
        Some("true") => Some(true),
        Some("false") => Some(false),
        _ => None,
    }
}

// ==================================================================
// Parsing: DC router entries
// ==================================================================

fn parse_dc_routers(
    entries: &[Value],
    ctx: &Ctx,
    routers: &[usize],
    warnings: &mut Vec<String>,
    errors: &mut Vec<String>,
) -> (BTreeMap<usize, RouterOptions>, Vec<i64>) {
    let mut options: BTreeMap<usize, RouterOptions> = routers.iter().map(|&r| (r, RouterOptions::default())).collect();
    let mut policies = vec![POLICY_SHORTEST_PATH; ctx.g.n()];
    let mut named: Vec<(&str, &Map<String, Value>)> = Vec::new();
    let mut unnamed = false;
    for e in entries {
        match (e.as_object(), e.get("name").and_then(Value::as_str)) {
            (Some(m), Some(name)) => named.push((name, m)),
            _ => unnamed = true,
        }
    }
    if unnamed {
        errors.push("routers: every entry needs a \"name\"".into());
    }
    named.sort_by(|a, b| a.0.cmp(b.0)); // stable: the first entry of a name wins
    let mut seen = HashSet::new();
    for (name, entry) in named {
        if !seen.insert(name) {
            errors.push(format!("router {name}: duplicate entry"));
            continue;
        }
        let Some(id) = ctx.g.id(name) else {
            warnings.push(format!("router {name} is not in the communication graph"));
            continue;
        };
        if !options.contains_key(&id) {
            continue;
        }
        // policy
        let mut policy = POLICY_SHORTEST_PATH;
        if let Some(p) = entry.get("policy") {
            match to_integer(p) {
                None => errors.push(format!("router {name}: policy must be an integer")),
                Some(p) if KNOWN_POLICIES.contains(&p) => policy = p,
                Some(p) => warnings.push(format!("router {name}: unknown policy {p}, using 0 (shortest path)")),
            }
        }
        let mut failover = false;
        if let Some(f) = entry.get("failover") {
            match to_bool(f) {
                Some(b) => failover = b,
                None => errors.push(format!("router {name}: failover must be a boolean")),
            }
        }
        let qos = parse_qos(name, entry, errors);
        options.insert(id, RouterOptions { failover, qos });
        policies[id] = policy;
    }
    (options, policies)
}

fn parse_qos(name: &str, entry: &Map<String, Value>, errors: &mut Vec<String>) -> Qos {
    let mut qos = Qos::default();
    let Some(q) = entry.get("qos") else { return qos };
    let Some(q) = q.as_object() else {
        errors.push(format!("router {name}: qos must be an object"));
        return qos;
    };
    let class_map = |key: &str, allowed: &[&str], errors: &mut Vec<String>, apply: &mut dyn FnMut(&str, &Value) -> bool, expect: &str| {
        let Some(values) = q.get(key) else { return };
        let Some(values) = values.as_object() else {
            errors.push(format!("router {name}: qos.{key} must be an object"));
            return;
        };
        let mut keys: Vec<&String> = values.keys().collect();
        keys.sort();
        for class in keys {
            if !TRAFFIC_CLASSES.contains(&class.as_str()) {
                errors.push(format!("router {name}: unknown traffic class {class} in qos.{key}"));
            } else if !allowed.contains(&class.as_str()) {
                errors.push(format!("router {name}: qos.{key}.{class} is not allowed (control and fl messages are never dropped)"));
            } else if !apply(class, &values[class.as_str()]) {
                errors.push(format!("router {name}: qos.{key}.{class} must be {expect}"));
            }
        }
    };
    let mut weights = qos.class_weights.clone();
    class_map(
        "classWeights",
        TRAFFIC_CLASSES,
        errors,
        &mut |c, v| match to_integer(v) {
            Some(w) if (1..=MAX_CLASS_WEIGHT).contains(&w) => {
                weights.insert(c.to_string(), w);
                true
            }
            _ => false,
        },
        "an integer between 1 and 64",
    );
    let mut drops = qos.drop_policy.clone();
    class_map(
        "dropPolicy",
        DROPPABLE_CLASSES,
        errors,
        &mut |c, v| match normalize(v) {
            Some(p) if DROP_POLICIES.contains(&p.as_str()) => {
                drops.insert(c.to_string(), p);
                true
            }
            _ => false,
        },
        "\"tail\" or \"head\"",
    );
    let mut delays = qos.max_queue_delay_ms.clone();
    class_map(
        "maxQueueDelayMs",
        DROPPABLE_CLASSES,
        errors,
        &mut |c, v| match to_integer(v) {
            Some(ms) if ms >= 0 => {
                delays.insert(c.to_string(), ms);
                true
            }
            _ => false,
        },
        "a non-negative integer",
    );
    qos.class_weights = weights;
    qos.drop_policy = drops;
    qos.max_queue_delay_ms = delays;
    qos
}

// ==================================================================
// Parsing: nerlnetSettings.routing
// ==================================================================

fn parse_settings(ns: Option<&Value>, errors: &mut Vec<String>) -> RoutingSettings {
    let mut s = RoutingSettings::default();
    let Some(ns) = ns.and_then(Value::as_object) else { return s };
    if let Some(wire) = ns.get("transport").and_then(Value::as_object).and_then(|t| t.get("wire")) {
        // the frame wire is the default (1.7.2); only "legacy" selects the legacy wire
        if normalize(wire).as_deref() == Some("legacy") {
            s.wire = "legacy".into();
        }
    }
    let Some(routing) = ns.get("routing") else { return s };
    let Some(routing) = routing.as_object() else {
        errors.push("nerlnetSettings.routing must be an object".into());
        return s;
    };
    /// The converted value of `key`, or `None` (absent, or invalid: error pushed).
    fn setting<T>(
        m: &Map<String, Value>,
        key: &str,
        convert: impl Fn(&Value) -> Option<T>,
        message: &str,
        errors: &mut Vec<String>,
    ) -> Option<T> {
        let v = m.get(key)?;
        let c = convert(v);
        if c.is_none() {
            errors.push(message.to_string());
        }
        c
    }
    let int_in = |lo: i64, hi: i64| move |v: &Value| to_integer(v).filter(|i| (lo..=hi).contains(i));
    if let Some(t) =
        setting(routing, "ttl", int_in(MIN_TTL, MAX_TTL), "nerlnetSettings.routing.ttl must be an integer between 2 and 255", errors)
    {
        s.ttl = t;
    }
    if let Some(b) = setting(routing, "routeStats", to_bool, "nerlnetSettings.routing.routeStats must be a boolean", errors) {
        s.route_stats = b;
    }
    match routing.get("failover") {
        None => {}
        Some(Value::Object(f)) => {
            const P: &str = "nerlnetSettings.routing.failover.";
            if let Some(v) =
                setting(f, "failThreshold", int_in(1, i64::MAX), &format!("{P}failThreshold must be a positive integer"), errors)
            {
                s.failover.fail_threshold = v;
            }
            if let Some(v) = setting(f, "holdDownMs", int_in(0, i64::MAX), &format!("{P}holdDownMs must be a non-negative integer"), errors)
            {
                s.failover.hold_down_ms = v;
            }
            let revert = |v: &Value| normalize(v).filter(|r| FAILOVER_REVERTS.contains(&r.as_str()));
            if let Some(v) = setting(f, "revert", revert, &format!("{P}revert must be \"never\" or \"auto\""), errors) {
                s.failover.revert = v;
            }
            if let Some(v) =
                setting(f, "revertQuietMs", int_in(0, i64::MAX), &format!("{P}revertQuietMs must be a non-negative integer"), errors)
            {
                s.failover.revert_quiet_ms = v;
            }
        }
        Some(_) => errors.push("nerlnetSettings.routing.failover must be an object".into()),
    }
    s
}

// ==================================================================
// Parsing: conn routing
// ==================================================================

fn section<'a>(routing: &'a Map<String, Value>, key: &str, errors: &mut Vec<String>) -> Option<Option<&'a Map<String, Value>>> {
    match routing.get(key) {
        None => Some(None),
        Some(Value::Object(m)) => Some(Some(m)),
        Some(_) => {
            errors.push(format!("routing.{key} must be an object"));
            None
        }
    }
}

fn sorted_keys(m: &Map<String, Value>) -> Vec<&String> {
    let mut k: Vec<&String> = m.keys().collect();
    k.sort();
    k
}

fn link_cost(v: &Value) -> Option<u64> {
    to_integer(v).filter(|c| (1..=MAX_LINK_COST).contains(c)).map(|c| c as u64)
}

/// Parsed `linkCosts`: (directed costs, default, present).
fn parse_link_costs(routing: &Map<String, Value>, ctx: &Ctx, errors: &mut Vec<String>) -> (HashMap<(usize, usize), u64>, u64, bool) {
    let mut costs = HashMap::new();
    let mut default = DEFAULT_LINK_COST;
    let Some(sec) = section(routing, "linkCosts", errors) else { return (costs, default, false) };
    let Some(sec) = sec else { return (costs, default, false) };
    for key in sorted_keys(sec) {
        let value = &sec[key.as_str()];
        let cost_error = || format!("linkCosts \"{key}\": cost must be an integer between 1 and 65535");
        if key == "default" {
            match link_cost(value) {
                Some(c) => default = c,
                None => errors.push(cost_error()),
            }
            continue;
        }
        let parsed = (|| -> Result<(Vec<(usize, usize)>, u64), String> {
            let dirs = link_key(key, ctx)?;
            let cost = link_cost(value).ok_or_else(cost_error)?;
            for &(a, b) in &dirs {
                if costs.contains_key(&(a, b)) {
                    return Err(format!("linkCosts \"{key}\": duplicate link {}->{}", ctx.g.names[a], ctx.g.names[b]));
                }
            }
            Ok((dirs, cost))
        })();
        match parsed {
            Ok((dirs, cost)) => {
                for d in dirs {
                    costs.insert(d, cost);
                }
            }
            Err(e) => errors.push(e),
        }
    }
    (costs, default, !sec.is_empty())
}

fn link_key(key: &str, ctx: &Ctx) -> Result<Vec<(usize, usize)>, String> {
    let bad = || format!("linkCosts \"{key}\": bad link key (use \"A->B\", \"A<->B\" or \"default\")");
    let (from, to, both) = if let Some((a, b)) = key.split_once("<->") {
        (a, b, true)
    } else if let Some((a, b)) = key.split_once("->") {
        (a, b, false)
    } else {
        return Err(bad());
    };
    let endpoint = |text: &str| -> Result<usize, String> {
        let name = erl_trim(text);
        if name.is_empty() {
            return Err(bad());
        }
        ctx.g.id(name).ok_or_else(|| format!("linkCosts \"{key}\": unknown entity {name}"))
    };
    let a = endpoint(from)?;
    let b = endpoint(to)?;
    let names = &ctx.g.names;
    if a == b {
        return Err(format!("linkCosts \"{key}\": a link needs two different entities"));
    }
    if !ctx.g.adjacent(a, b) {
        return Err(format!("linkCosts \"{key}\": there is no link {}->{}", names[a], names[b]));
    }
    if both {
        if !ctx.g.adjacent(b, a) {
            return Err(format!("linkCosts \"{key}\": there is no link {}->{}", names[b], names[a]));
        }
        return Ok(vec![(a, b), (b, a)]);
    }
    Ok(vec![(a, b)])
}

fn parse_static_routes(routing: &Map<String, Value>, ctx: &Ctx, errors: &mut Vec<String>) -> Statics {
    let mut statics = Statics::new();
    let Some(Some(sec)) = section(routing, "staticRoutes", errors) else { return statics };
    for router in sorted_keys(sec) {
        let routes = &sec[router.as_str()];
        let Some(r) = ctx.g.id(router) else {
            errors.push(format!("staticRoutes: unknown entity {router}"));
            continue;
        };
        if !ctx.is_router[r] {
            errors.push(format!("staticRoutes: {router} is not a router"));
            continue;
        }
        let Some(routes) = routes.as_object() else {
            errors.push(format!("staticRoutes.{router} must be an object"));
            continue;
        };
        let mut parsed = BTreeMap::new();
        for dest in sorted_keys(routes) {
            let prefix = format!("static route {router}{ARROW}{dest}");
            let Some(d) = ctx.g.id(dest) else {
                errors.push(format!("{prefix}: unknown destination {dest}"));
                continue;
            };
            if d == r {
                errors.push(format!("{prefix}: a router cannot route to itself"));
                continue;
            }
            let Some(hop) = routes[dest.as_str()].as_str() else {
                errors.push(format!("{prefix}: next hop must be an entity name (per-class routes are not supported)"));
                continue;
            };
            let Some(h) = ctx.g.id(hop) else {
                errors.push(format!("{prefix} via {hop}: unknown entity {hop}"));
                continue;
            };
            if h == r || !ctx.g.adjacent(r, h) {
                errors.push(format!("{prefix} via {hop}: {hop} is not a neighbour of {router}"));
            } else if h != d && !ctx.is_router[h] {
                errors.push(format!("{prefix} via {hop}: the next hop must be a router or the destination"));
            } else {
                parsed.insert(d, h);
            }
        }
        if !parsed.is_empty() {
            statics.insert(r, parsed);
        }
    }
    statics
}

fn parse_next_hop_weights(routing: &Map<String, Value>, ctx: &Ctx, errors: &mut Vec<String>) -> BTreeMap<usize, BTreeMap<usize, i64>> {
    let mut weights = BTreeMap::new();
    let Some(Some(sec)) = section(routing, "nextHopWeights", errors) else { return weights };
    for router in sorted_keys(sec) {
        let Some(r) = ctx.g.id(router) else {
            errors.push(format!("nextHopWeights: unknown entity {router}"));
            continue;
        };
        if !ctx.is_router[r] {
            errors.push(format!("nextHopWeights: {router} is not a router"));
            continue;
        }
        let Some(values) = sec[router.as_str()].as_object() else {
            errors.push(format!("nextHopWeights.{router} must be an object"));
            continue;
        };
        let mut parsed = BTreeMap::new();
        for nb in sorted_keys(values) {
            let Some(n) = ctx.g.id(nb) else {
                errors.push(format!("nextHopWeights.{router}: unknown entity {nb}"));
                continue;
            };
            if n == r || !ctx.g.adjacent(r, n) {
                errors.push(format!("nextHopWeights.{router}: {nb} is not a neighbour of {router}"));
                continue;
            }
            match to_integer(&values[nb.as_str()]) {
                Some(w) if (1..=MAX_NEXT_HOP_WEIGHT).contains(&w) => {
                    parsed.insert(n, w);
                }
                _ => errors.push(format!("nextHopWeights.{router}.{nb} must be an integer between 1 and 100")),
            }
        }
        if !parsed.is_empty() {
            weights.insert(r, parsed);
        }
    }
    weights
}

// ==================================================================
// Editing helpers (conn `routing` section and DC router entries)
// ==================================================================

/// Whether a router entry turns failover on (an invalid value counts as off).
pub fn router_failover(r: &crate::dc::Router) -> bool {
    r.extras.get("failover").and_then(to_bool).unwrap_or(false)
}

/// Turn failover on (`"failover"` keeps the JSON type already stored) or
/// off (the key is removed: off is the default).
pub fn set_router_failover(r: &mut crate::dc::Router, on: bool) {
    if !on {
        r.extras.shift_remove("failover");
        return;
    }
    let v = match r.extras.get("failover") {
        Some(Value::String(_)) => Value::String("true".into()),
        _ => Value::Bool(true),
    };
    r.extras.insert("failover".into(), v);
}

/// The stored `qos.<field>.<class>` of a router entry as text.
pub fn qos_text(r: &crate::dc::Router, field: &str, class: &str) -> Option<String> {
    r.extras.get("qos")?.get(field)?.get(class).map(crate::pyjson::scalar_to_string)
}

/// Whether the router entry has any `qos` key.
pub fn has_qos(r: &crate::dc::Router) -> bool {
    r.extras.contains_key("qos")
}

/// Set `qos.<field>.<class>` from text; empty text removes it (and empty
/// parents). Integers are stored as JSON numbers, other text as a string so
/// validation points at it. `false` when a parent holds something other than
/// an object (nothing changes).
pub fn set_qos(r: &mut crate::dc::Router, field: &str, class: &str, text: &str) -> bool {
    let t = text.trim();
    if t.is_empty() {
        if let Some(Value::Object(q)) = r.extras.get_mut("qos") {
            if let Some(Value::Object(f)) = q.get_mut(field) {
                f.shift_remove(class);
                if f.is_empty() {
                    q.shift_remove(field);
                }
            }
            if q.is_empty() {
                r.extras.shift_remove("qos");
            }
        }
        return true;
    }
    let value = match t.parse::<i64>() {
        Ok(i) if field != "dropPolicy" => Value::from(i),
        _ => Value::String(t.to_string()),
    };
    let q = r.extras.entry("qos".to_string()).or_insert_with(|| Value::Object(Map::new()));
    let Some(q) = q.as_object_mut() else { return false };
    let f = q.entry(field.to_string()).or_insert_with(|| Value::Object(Map::new()));
    match f.as_object_mut() {
        Some(f) => {
            f.insert(class.to_string(), value);
            true
        }
        None => false,
    }
}

/// The conn `routing` section, if present.
pub fn routing_section(cm: &ConnectionMap) -> Option<&Value> {
    cm.extras.get(ROUTING_FIELD)
}

fn routing_object_mut<'a>(cm: &'a mut ConnectionMap, key: &str) -> Option<&'a mut Map<String, Value>> {
    let sec = cm.extras.entry(ROUTING_FIELD.to_string()).or_insert_with(|| Value::Object(Map::new()));
    let child = sec.as_object_mut()?.entry(key.to_string()).or_insert_with(|| Value::Object(Map::new()));
    child.as_object_mut()
}

fn prune_routing(cm: &mut ConnectionMap) {
    if let Some(Value::Object(sec)) = cm.extras.get_mut(ROUTING_FIELD) {
        sec.retain(|_, v| !matches!(v, Value::Object(m) if m.is_empty()));
        if sec.is_empty() {
            cm.extras.shift_remove(ROUTING_FIELD);
        }
    }
}

/// Static routes of a router as stored (`destination -> next hop`, file order).
pub fn static_routes_of(cm: &ConnectionMap, router: &str) -> Vec<(String, String)> {
    let Some(m) = routing_section(cm).and_then(|r| r.get("staticRoutes")).and_then(|s| s.get(router)).and_then(Value::as_object) else {
        return Vec::new();
    };
    m.iter().map(|(d, h)| (d.clone(), h.as_str().map(str::to_string).unwrap_or_else(|| h.to_string()))).collect()
}

/// Set (or with an empty `next_hop` remove) a static route. `false` when a
/// section holds something other than an object (nothing changes).
pub fn set_static_route(cm: &mut ConnectionMap, router: &str, dest: &str, next_hop: &str) -> bool {
    if next_hop.trim().is_empty() {
        if let Some(Value::Object(sr)) = cm.extras.get_mut(ROUTING_FIELD).and_then(|r| r.get_mut("staticRoutes")) {
            if let Some(Value::Object(m)) = sr.get_mut(router) {
                m.shift_remove(dest);
                if m.is_empty() {
                    sr.shift_remove(router);
                }
            }
        }
        prune_routing(cm);
        return true;
    }
    let Some(sr) = routing_object_mut(cm, "staticRoutes") else { return false };
    let entry = sr.entry(router.to_string()).or_insert_with(|| Value::Object(Map::new()));
    match entry.as_object_mut() {
        Some(m) => {
            m.insert(dest.to_string(), Value::String(next_hop.trim().to_string()));
            true
        }
        None => false,
    }
}

/// The stored cost of a link key (`"A->B"`, `"A<->B"`, `"default"`) as text.
pub fn link_cost_text(cm: &ConnectionMap, key: &str) -> Option<String> {
    routing_section(cm).and_then(|r| r.get("linkCosts")).and_then(|c| c.get(key)).map(crate::pyjson::scalar_to_string)
}

/// Keys of `linkCosts` that concern the undirected link `a`–`b`.
pub fn link_cost_keys_for(cm: &ConnectionMap, a: &str, b: &str) -> Vec<String> {
    let Some(Value::Object(m)) = routing_section(cm).and_then(|r| r.get("linkCosts")) else { return Vec::new() };
    m.keys()
        .filter(|k| *k != "default")
        .filter(|k| crate::links::split_key(k).is_some_and(|(x, y, _)| (x == a && y == b) || (x == b && y == a)))
        .cloned()
        .collect()
}

/// Set a link cost from text (integers are stored as JSON numbers, other
/// text as a string so validation points at it); empty text removes it.
pub fn set_link_cost(cm: &mut ConnectionMap, key: &str, text: &str) -> bool {
    let t = text.trim();
    if t.is_empty() {
        if let Some(Value::Object(c)) = cm.extras.get_mut(ROUTING_FIELD).and_then(|r| r.get_mut("linkCosts")) {
            c.shift_remove(key);
        }
        prune_routing(cm);
        return true;
    }
    let value = t.parse::<i64>().map(Value::from).unwrap_or_else(|_| Value::String(t.to_string()));
    match routing_object_mut(cm, "linkCosts") {
        Some(c) => {
            c.insert(key.to_string(), value);
            true
        }
        None => false,
    }
}

/// A link cost derived from an emulated latency: 1 per started 10 ms, at least 1.
pub fn cost_from_latency(latency_ms: f64) -> u64 {
    if !latency_ms.is_finite() || latency_ms <= 0.0 {
        return 1;
    }
    ((latency_ms / 10.0).ceil() as u64).clamp(1, MAX_LINK_COST as u64)
}

/// Rename an entity inside the conn `routing` section (link keys, static
/// route routers, destinations and next hops, weight keys).
pub fn rename_in_routing(cm: &mut ConnectionMap, old: &str, new: &str) {
    let Some(Value::Object(sec)) = cm.extras.get_mut(ROUTING_FIELD) else { return };
    let ren = |s: &str| if s == old { new.to_string() } else { s.to_string() };
    if let Some(Value::Object(costs)) = sec.get_mut("linkCosts") {
        let renamed: Map<String, Value> = std::mem::take(costs)
            .into_iter()
            .map(|(k, v)| match crate::links::split_key(&k) {
                Some((a, b, both)) if a == old || b == old => (crate::links::link_key(&ren(&a), &ren(&b), both), v),
                _ => (k, v),
            })
            .collect();
        *costs = renamed;
    }
    for key in ["staticRoutes", "nextHopWeights"] {
        if let Some(Value::Object(m)) = sec.get_mut(key) {
            let renamed: Map<String, Value> = std::mem::take(m)
                .into_iter()
                .map(|(r, v)| {
                    let v = match v {
                        Value::Object(inner) => Value::Object(
                            inner
                                .into_iter()
                                .map(|(d, h)| {
                                    let h = match h {
                                        Value::String(s) if key == "staticRoutes" => Value::String(ren(&s)),
                                        other => other,
                                    };
                                    (ren(&d), h)
                                })
                                .collect(),
                        ),
                        other => other,
                    };
                    (ren(&r), v)
                })
                .collect();
            *m = renamed;
        }
    }
}

/// Remove every routing entry that mentions `name` (entity removed).
pub fn remove_from_routing(cm: &mut ConnectionMap, name: &str) {
    let Some(Value::Object(sec)) = cm.extras.get_mut(ROUTING_FIELD) else { return };
    if let Some(Value::Object(costs)) = sec.get_mut("linkCosts") {
        costs.retain(|k, _| crate::links::split_key(k).is_none_or(|(a, b, _)| a != name && b != name));
    }
    for key in ["staticRoutes", "nextHopWeights"] {
        if let Some(Value::Object(m)) = sec.get_mut(key) {
            m.shift_remove(name);
            for v in m.values_mut() {
                if let Value::Object(inner) = v {
                    inner.retain(|d, h| d != name && h.as_str() != Some(name));
                }
            }
            m.retain(|_, v| !matches!(v, Value::Object(i) if i.is_empty()));
        }
    }
    prune_routing(cm);
}

/// Remove the routing entries of a link that no longer exists.
pub fn remove_link_from_routing(cm: &mut ConnectionMap, a: &str, b: &str) {
    for k in link_cost_keys_for(cm, a, b) {
        set_link_cost(cm, &k, "");
    }
    let Some(Value::Object(sec)) = cm.extras.get_mut(ROUTING_FIELD) else { return };
    if let Some(Value::Object(sr)) = sec.get_mut("staticRoutes") {
        for (r, other) in [(a, b), (b, a)] {
            if let Some(Value::Object(m)) = sr.get_mut(r) {
                m.retain(|_, h| h.as_str() != Some(other));
            }
        }
        sr.retain(|_, v| !matches!(v, Value::Object(i) if i.is_empty()));
    }
    prune_routing(cm);
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    fn golden_dir() -> PathBuf {
        PathBuf::from(concat!(env!("CARGO_MANIFEST_DIR"), "/../../src_erl/NerlnetApp/test/data/routing"))
    }

    fn edges_of(v: &Value) -> Vec<(String, String)> {
        v.as_array().unwrap().iter().map(|e| (e[0].as_str().unwrap().to_string(), e[1].as_str().unwrap().to_string())).collect()
    }

    /// The first difference between two json values (path and both sides).
    fn diff(path: &str, a: &Value, b: &Value) -> Option<String> {
        match (a, b) {
            (Value::Object(x), Value::Object(y)) => {
                for k in x.keys().chain(y.keys()) {
                    match (x.get(k), y.get(k)) {
                        (Some(p), Some(q)) => {
                            if let Some(d) = diff(&format!("{path}.{k}"), p, q) {
                                return Some(d);
                            }
                        }
                        (p, q) => return Some(format!("{path}.{k}: got {p:?}, expected {q:?}")),
                    }
                }
                None
            }
            _ if a == b => None,
            _ => Some(format!("{path}: got {a}, expected {b}")),
        }
    }

    #[test]
    fn golden_vectors() {
        let mut files: Vec<PathBuf> = std::fs::read_dir(golden_dir())
            .unwrap()
            .flatten()
            .map(|e| e.path())
            .filter(|p| p.extension().is_some_and(|x| x == "json"))
            .collect();
        files.sort();
        assert!(files.len() >= 18, "golden vectors missing: {files:?}");
        for file in files {
            let case: Value = serde_json::from_str(&std::fs::read_to_string(&file).unwrap()).unwrap();
            let input = &case["input"];
            let edges = edges_of(&input["edges"]);
            let conn = input.get("conn").cloned().unwrap_or(Value::Null);
            if conn.get("connectionsMap").is_some() {
                assert_eq!(conn_edges(&conn), edges, "{}: conn_edges", file.display());
            }
            let routers: Option<Vec<String>> =
                input.get("routers").map(|r| r.as_array().unwrap().iter().map(|x| x.as_str().unwrap().to_string()).collect());
            let dc = input.get("dc").cloned().unwrap_or(Value::Null);
            let result = compute(&edges, &dc, &conn, routers.as_deref());
            let got = result.expected();
            if let Some(d) = diff("expected", &got, &case["expected"]) {
                panic!("{}: {d}", file.display());
            }
            if result.ok {
                // describe never panics and lists every router
                let text = result.describe();
                for r in &result.routers {
                    assert!(text.contains(&format!("router {r}:")));
                }
            }
        }
    }

    #[test]
    fn ring_ecmp_tables_match_the_plan() {
        let case: Value = serde_json::from_str(&std::fs::read_to_string(golden_dir().join("ring4_ecmp.json")).unwrap()).unwrap();
        let input = &case["input"];
        let r = compute(&edges_of(&input["edges"]), &input["dc"], &input["conn"], None);
        assert!(r.ok);
        assert_eq!(r.next_hop("r2", "c2"), Some("r1"));
        assert_eq!(r.next_hop("r2", "r4"), Some("r3"));
        assert_eq!(r.candidates_of("r2", "c2"), ["r1".to_string(), "r3".to_string()]);
        assert!(r.route_stats_enabled("r1"));
        assert_eq!(r.path("r1", "c1").unwrap().len(), 4);
    }

    fn undirected(pairs: &[(&str, &str)]) -> Vec<(String, String)> {
        pairs.iter().flat_map(|&(a, b)| [(a.to_string(), b.to_string()), (b.to_string(), a.to_string())]).collect()
    }

    fn detour_warnings(r: &Routing) -> Vec<&str> {
        r.warnings.iter().filter(|w| w.contains("failover detour")).map(String::as_str).collect()
    }

    fn ring4_failover(ttl: Option<i64>, wire: Option<&str>) -> Routing {
        let conn = json!({"connectionsMap": {"r1": ["mainServer", "r2"], "r2": ["r3", "s1"], "r3": ["r4", "c1"], "r4": ["r1", "c2"]}});
        let mut settings = Map::new();
        if let Some(t) = ttl {
            settings.insert("routing".into(), json!({"ttl": t}));
        }
        if let Some(w) = wire {
            settings.insert("transport".into(), json!({"wire": w}));
        }
        let routers: Vec<Value> = ["r1", "r2", "r3", "r4"].iter().map(|r| json!({"name": r, "failover": "true"})).collect();
        compute(&conn_edges(&conn), &json!({"routers": routers, "nerlnetSettings": settings}), &conn, None)
    }

    #[test]
    fn failover_detour_ttl_ring() {
        let path = |p: &[&str]| p.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        let r = ring4_failover(None, None);
        assert!(r.ok && detour_warnings(&r).is_empty());
        assert_eq!(r.longest_path, (4, path(&["apiServer", "r1", "r2", "r3", "c1"])));
        assert_eq!(r.longest_detour, Some((5, path(&["apiServer", "r1", "r4", "r3", "r2", "s1"]), "r1".into(), "r4".into())));
        assert!(detour_warnings(&ring4_failover(Some(5), None)).is_empty());
        let r4 = ring4_failover(Some(4), None);
        assert!(r4.ok, "a TTL enough for every primary path is a warning, not an error");
        assert_eq!(
            detour_warnings(&r4),
            ["nerlnetSettings.routing.ttl 4 should be at least 5, the longest path with one failover detour \
              (apiServer → r1 → r4 → r3 → r2 → s1, detour at r1 via r4); frames on that detour would expire"]
        );
        let r3 = ring4_failover(Some(3), None);
        assert!(!r3.ok && r3.errors[0].starts_with("nerlnetSettings.routing.ttl 3 must be at least the longest forwarding path"));
        let legacy = ring4_failover(Some(4), Some("legacy"));
        assert!(legacy.ok && legacy.longest_detour.is_none() && detour_warnings(&legacy).is_empty());
    }

    #[test]
    fn failover_detour_line_and_failover_off() {
        let edges = undirected(&[("c1", "r1"), ("r1", "r2"), ("r2", "r3"), ("r3", "c2")]);
        let dc = json!({"routers": [{"name": "r1", "failover": true}, {"name": "r2", "failover": true}, {"name": "r3", "failover": true}],
                        "nerlnetSettings": {"routing": {"ttl": 4}}});
        let r = compute(&edges, &dc, &json!({}), None);
        assert!(r.ok && r.longest_detour.is_none() && detour_warnings(&r).is_empty());
        let off = json!({"routers": [{"name": "r1"}, {"name": "r2"}, {"name": "r3"}]});
        assert!(compute(&edges, &off, &json!({}), None).longest_detour.is_none());
    }

    fn long_alternate(statics: Option<Value>) -> Routing {
        let edges = undirected(&[("c1", "r1"), ("r1", "r2"), ("r2", "c2"), ("r1", "r3"), ("r3", "r4"), ("r4", "r5"), ("r5", "r2")]);
        let routers: Vec<Value> = ["r1", "r2", "r3", "r4", "r5"].iter().map(|r| json!({"name": r, "failover": *r == "r1"})).collect();
        let dc = json!({"routers": routers, "nerlnetSettings": {"routing": {"ttl": 5}}});
        let mut routing = json!({"linkCosts": {"r1<->r3": 10}});
        if let Some(st) = statics {
            routing["staticRoutes"] = st;
        }
        compute(&edges, &dc, &json!({"routing": routing}), None)
    }

    #[test]
    fn failover_detour_longer_than_primary_and_static_excluded() {
        let r = long_alternate(None);
        assert_eq!(r.alternate("r1", "r2"), Some(&("r3".to_string(), Protection::Link)));
        assert_eq!(r.longest_path.0, 5);
        let (hops, path, at, via) = r.longest_detour.clone().unwrap();
        assert_eq!((hops, path.join(" "), at.as_str(), via.as_str()), (6, "c1 r1 r3 r4 r5 r2 c2".into(), "r1", "r3"));
        assert_eq!(detour_warnings(&r).len(), 1);
        let st = long_alternate(Some(json!({"r1": {"c2": "r2", "r2": "r2"}})));
        assert!(st.alternate("r1", "c2").is_none() && st.alternate("r1", "r2").is_none());
        assert!(st.longest_detour.as_ref().is_some_and(|(h, ..)| *h < 6));
        assert!(detour_warnings(&st).is_empty());
    }

    /// The longest detour equals a brute force over every forwarding walk of every origin.
    #[test]
    fn failover_detour_matches_brute_force() {
        let mut seed: u64 = 20261224;
        let mut rnd = |m: usize| {
            seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
            ((seed >> 33) as usize) % m
        };
        for _ in 0..100 {
            let nr = 4 + rnd(6);
            let routers: Vec<String> = (1..=nr).map(|i| format!("r{i}")).collect();
            let mut pairs: Vec<(String, String)> = (1..nr).map(|i| (routers[rnd(i)].clone(), routers[i].clone())).collect();
            for a in 0..nr {
                for b in a + 1..nr {
                    if rnd(4) == 0 {
                        pairs.push((routers[a].clone(), routers[b].clone()));
                    }
                }
            }
            for i in 1..=1 + rnd(4) {
                pairs.push((format!("e{i}"), routers[rnd(nr)].clone()));
            }
            let edges: Vec<(String, String)> = pairs.iter().flat_map(|(a, b)| [(a.clone(), b.clone()), (b.clone(), a.clone())]).collect();
            let policy = if rnd(2) == 0 { "0" } else { "1" };
            let failover: Vec<bool> = (0..nr).map(|_| rnd(2) == 0).collect();
            let entries: Vec<Value> =
                routers.iter().zip(&failover).map(|(r, f)| json!({"name": r, "policy": policy, "failover": f})).collect();
            let r = compute(&edges, &json!({"routers": entries}), &json!({}), None);
            assert!(r.ok);
            let br = |x: &str, d: &str| -> Vec<String> {
                if r.is_router(x) && policy == "1" {
                    r.candidates_of(x, d).to_vec()
                } else {
                    vec![r.next_hop(x, d).unwrap().to_string()]
                }
            };
            fn post(x: &str, d: &str, br: &dyn Fn(&str, &str) -> Vec<String>) -> usize {
                if x == d {
                    0
                } else {
                    1 + br(x, d).iter().map(|y| post(y, d, br)).max().unwrap()
                }
            }
            fn walks(x: &str, d: &str, k: usize, br: &dyn Fn(&str, &str) -> Vec<String>, out: &mut Vec<(String, usize)>) {
                out.push((x.to_string(), k));
                if x != d {
                    for y in br(x, d) {
                        walks(&y, d, k + 1, br, out);
                    }
                }
            }
            let mut expected = 0;
            for d in &r.vertices {
                for o in r.vertices.iter().filter(|o| *o != d) {
                    let mut ws = Vec::new();
                    walks(o, d, 0, &br, &mut ws);
                    for (x, k) in ws {
                        let on = routers.iter().position(|rr| *rr == x).is_some_and(|i| failover[i]);
                        if let (true, Some((a, _))) = (on, r.alternate(&x, d)) {
                            expected = expected.max(k + 1 + post(a, d, &br));
                        }
                    }
                }
            }
            match &r.longest_detour {
                None => assert_eq!(expected, 0),
                Some((hops, path, at, via)) => {
                    assert_eq!((*hops, path.len() - 1), (expected, expected));
                    let i = path.iter().position(|v| v == at).unwrap();
                    assert_eq!(&path[i + 1], via);
                    assert!(!path[i + 1..].contains(at));
                }
            }
        }
    }

    #[test]
    fn value_rules() {
        assert_eq!(to_integer(&json!(" 16 ")), Some(16));
        assert_eq!(to_integer(&json!("+3")), Some(3));
        assert_eq!(to_integer(&json!(2.0)), Some(2));
        assert_eq!(to_integer(&json!(2.5)), None);
        assert_eq!(to_integer(&json!("1.0")), None);
        assert_eq!(to_integer(&json!(true)), None);
        assert_eq!(to_bool(&json!(" TRUE ")), Some(true));
        assert_eq!(to_bool(&json!("no")), None);
        assert_eq!(cost_from_latency(0.0), 1);
        assert_eq!(cost_from_latency(25.0), 3);
    }

    #[test]
    fn project_routing_and_editing_helpers() {
        let mut dc = DistributedConfig::new_default();
        dc.routers.push(crate::dc::Router { name: "r2".into(), port: "8090".into(), policy: "1".into(), ..Default::default() });
        let mut cm = ConnectionMap::from_value(&json!({"connectionsMap": {"router_1": ["mainServer", "r2"], "r2": ["client_1"]}})).unwrap();
        let r = for_project(&dc, &cm);
        assert!(r.ok, "{:?}", r.errors);
        assert_eq!(r.next_hop("router_1", "client_1"), Some("r2"));
        assert!(set_link_cost(&mut cm, "router_1<->r2", "3"));
        assert!(set_static_route(&mut cm, "router_1", "client_1", "r2"));
        assert_eq!(static_routes_of(&cm, "router_1"), vec![("client_1".to_string(), "r2".to_string())]);
        assert_eq!(link_cost_text(&cm, "router_1<->r2").as_deref(), Some("3"));
        let r = for_project(&dc, &cm);
        assert!(r.ok, "{:?}", r.errors);
        assert_eq!(r.cost("router_1", "r2"), 3);
        assert!(r.is_static("router_1", "client_1"));
        rename_in_routing(&mut cm, "r2", "router2");
        assert_eq!(static_routes_of(&cm, "router_1"), vec![("client_1".to_string(), "router2".to_string())]);
        assert_eq!(link_cost_keys_for(&cm, "router_1", "router2"), vec!["router_1<->router2".to_string()]);
        remove_link_from_routing(&mut cm, "router_1", "router2");
        assert!(routing_section(&cm).is_none(), "an empty routing section is removed");
        set_static_route(&mut cm, "router_1", "client_1", "r2");
        set_static_route(&mut cm, "router_1", "client_1", "");
        assert!(routing_section(&cm).is_none());
        set_link_cost(&mut cm, "default", "2");
        remove_from_routing(&mut cm, "client_1");
        assert_eq!(link_cost_text(&cm, "default").as_deref(), Some("2"));
    }

    #[test]
    fn router_option_helpers() {
        let mut r = crate::dc::Router { name: "r1".into(), port: "8086".into(), policy: "1".into(), ..Default::default() };
        assert!(!router_failover(&r));
        set_router_failover(&mut r, true);
        assert_eq!(r.extras["failover"], json!(true));
        r.extras.insert("failover".into(), json!("false"));
        set_router_failover(&mut r, true);
        assert_eq!(r.extras["failover"], json!("true"), "a string stays a string");
        set_router_failover(&mut r, false);
        assert!(!r.extras.contains_key("failover"));
        assert!(set_qos(&mut r, "classWeights", "fl", "6"));
        assert!(set_qos(&mut r, "dropPolicy", "data", "head"));
        assert_eq!(r.extras["qos"], json!({"classWeights": {"fl": 6}, "dropPolicy": {"data": "head"}}));
        assert_eq!(qos_text(&r, "classWeights", "fl").as_deref(), Some("6"));
        set_qos(&mut r, "classWeights", "fl", "");
        set_qos(&mut r, "dropPolicy", "data", "");
        assert!(!has_qos(&r));
    }
}
