//! Network map: the connection map drawn as lit spheres grouped by device,
//! joined by tubes (bent around spheres in their way), with live health,
//! link health, per-link traffic, link emulation labels, route overlays from
//! the shared routing engine (`nerl_model::routing`: a selected source or
//! client shows the hops it takes, both paths of an ECMP router), live router
//! statistics of the 1.7.2 runtime, drag-to-adjust, zoom/pan and a minimap.
//! The main server's API endpoint is a satellite docked to the main server.

use super::hud::{role_icon, NodeState};
use super::led::paint_led;
use super::widgets::{c, note};
use crate::app::NerlWorldApp;
use crate::monitor::Health;
use crate::nav::Led;
use crate::network::{route_hops, NetGraph, NodeKind, RouteHop, RouterLive, MAIN_SERVER};
use egui::{Color32, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2};
use nerl_theme::paint::{
    self, size, Comb, Dash, Edge, LabelPlace, RoleFit, SphereNode, SphereSize, TubeKind,
};
use nerl_theme::palette;
use std::collections::{HashMap, HashSet};

/// Size class (name font, radius range) of a node kind's sphere.
fn size_of(k: NodeKind) -> SphereSize {
    match k {
        NodeKind::MainServer => size::MAIN,
        NodeKind::Router => size::ROUTER,
        NodeKind::Client | NodeKind::Other => size::CLIENT,
        NodeKind::Source => size::SOURCE,
        NodeKind::Worker => size::WORKER,
    }
}

/// Sphere radius and name font of every node kind (world units): the
/// spheres of a kind share one radius, large enough for the names of its
/// nodes that fit, and one name font.
fn kind_fits(g: &NetGraph) -> HashMap<NodeKind, RoleFit> {
    [
        NodeKind::MainServer,
        NodeKind::Router,
        NodeKind::Source,
        NodeKind::Client,
        NodeKind::Worker,
        NodeKind::Other,
    ]
    .into_iter()
    .map(|k| {
        let names = g
            .nodes
            .iter()
            .filter(|n| n.kind == k)
            .map(|n| n.name.as_str());
        (k, paint::group_fit(names, size_of(k)))
    })
    .collect()
}

/// The worker comb under a client (radius-aware).
fn comb_of(radii: &HashMap<NodeKind, f32>) -> Comb {
    Comb::new(radii[&NodeKind::Client], radii[&NodeKind::Worker])
}

/// Room a node's side label takes right of its centre (0 when the name
/// fits inside its role's spheres).
fn side_reach(name: &str, kind: NodeKind, fit: RoleFit) -> f32 {
    let (font, r) = (size_of(kind).font, fit.r);
    if fit.inside(name) {
        0.0
    } else {
        // most of the label: it may reach into the empty margin of a neighbour
        r + paint::LABEL_GAP + 0.6 * paint::side_label_size(name, "", font).x
    }
}

/// Hit / layout rect of a node: its sphere and the text outside it (kind
/// line, side label).
fn node_rect(center: Pos2, r: f32, label: Rect) -> Rect {
    let sq = Rect::from_center_size(center, Vec2::splat(2.0 * nerl_theme::paint::hit_radius(r)));
    if label.is_positive() {
        sq.union(label)
    } else {
        sq
    }
}

/// UI state of the network map.
pub struct NetworkUi {
    pub scene_rect: Rect,
    pub positions: HashMap<String, Pos2>,
    pub layout_key: String,
    /// Selected source or client whose routes are shown.
    pub selected_source: Option<String>,
    pub hide_labels: bool,
    /// Routing tables of the loaded files (key: hash of their routing inputs).
    routing: Option<(u64, nerl_model::routing::Routing)>,
}

impl Default for NetworkUi {
    fn default() -> Self {
        NetworkUi {
            scene_rect: Rect::NOTHING,
            positions: HashMap::new(),
            layout_key: String::new(),
            selected_source: None,
            hide_labels: false,
            routing: None,
        }
    }
}

fn health_led(h: Health) -> Led {
    match h {
        Health::Running => Led::Green,
        Health::Waiting => Led::Teal,
        Health::Starting => Led::Blue,
        Health::Degraded => Led::Amber,
        Health::Down => Led::Red,
        Health::Unknown => Led::Off,
    }
}

/// Bounds of the laid-out graph with a margin (the "Fit" view).
fn world_rect(state: &NetworkUi) -> Rect {
    let mut r = Rect::NOTHING;
    for p in state.positions.values() {
        r = r.union(Rect::from_center_size(*p, Vec2::splat(1.0)));
    }
    if r.is_negative() {
        return Rect::from_min_size(Pos2::ZERO, Vec2::new(900.0, 600.0));
    }
    Rect::from_min_max(
        r.min - Vec2::new(110.0, 90.0),
        r.max + Vec2::new(190.0, 80.0),
    )
}

/// Routers in walking order (depth-first over router-to-router links from
/// the router of the main server): a ring comes out in ring order.
fn router_walk(g: &NetGraph) -> Vec<usize> {
    let routers: Vec<usize> = (0..g.nodes.len())
        .filter(|i| g.nodes[*i].kind == NodeKind::Router)
        .collect();
    let nb = |i: usize| -> Vec<usize> {
        let mut v: Vec<usize> = g
            .edges
            .iter()
            .filter(|e| !e.hosted)
            .filter_map(|e| {
                if e.a == i {
                    Some(e.b)
                } else if e.b == i {
                    Some(e.a)
                } else {
                    None
                }
            })
            .collect();
        v.sort_by(|x, y| g.nodes[*y].name.cmp(&g.nodes[*x].name));
        v
    };
    let start = routers
        .iter()
        .copied()
        .find(|r| {
            nb(*r)
                .iter()
                .any(|n| g.nodes[*n].kind == NodeKind::MainServer)
        })
        .or(routers.first().copied());
    let mut out = Vec::new();
    let mut stack: Vec<usize> = start.into_iter().collect();
    while let Some(r) = stack.pop() {
        if out.contains(&r) {
            continue;
        }
        out.push(r);
        stack.extend(
            nb(r)
                .into_iter()
                .filter(|n| g.nodes[*n].kind == NodeKind::Router && !out.contains(n)),
        );
    }
    let rest: Vec<usize> = routers.into_iter().filter(|r| !out.contains(r)).collect();
    out.extend(rest);
    out
}

/// Left edges for nodes that want to be centred at `targets` (row order):
/// each as close to its target as the previous node allows, never left of `min_x`.
fn settle_row(targets: &[(f32, f32)], min_x: f32, gap: f32) -> Vec<f32> {
    // clusters of touching nodes, each centred on the mean of its nodes' targets
    // (order kept, no overlap, nothing left of `min_x`)
    struct Cluster {
        first: usize,
        len: usize,
        width: f32,
        /// sum over the nodes of (target left edge - offset inside the cluster)
        desire: f32,
    }
    let mut cs: Vec<Cluster> = Vec::new();
    let start_of = |c: &Cluster| (c.desire / c.len as f32).max(min_x);
    for (i, &(center, width)) in targets.iter().enumerate() {
        cs.push(Cluster {
            first: i,
            len: 1,
            width,
            desire: center - width / 2.0,
        });
        while cs.len() > 1 {
            let n = cs.len();
            let (prev_end, cur_start) = (
                start_of(&cs[n - 2]) + cs[n - 2].width + gap,
                start_of(&cs[n - 1]),
            );
            if prev_end <= cur_start {
                break;
            }
            let cur = cs.pop().expect("two clusters");
            let prev = cs.last_mut().expect("two clusters");
            let shift = prev.width + gap;
            prev.desire += cur.desire - shift * cur.len as f32;
            prev.len += cur.len;
            prev.width += gap + cur.width;
        }
    }
    let mut out = vec![0.0; targets.len()];
    for c in &cs {
        let mut x = start_of(c);
        for (k, slot) in out.iter_mut().enumerate().skip(c.first).take(c.len) {
            *slot = x;
            x += targets[k].1 + gap;
        }
    }
    out
}

/// Workers of each client (hosting edges), in graph order.
fn hosted(g: &NetGraph) -> HashMap<usize, Vec<usize>> {
    let mut m: HashMap<usize, Vec<usize>> = HashMap::new();
    for e in g.edges.iter().filter(|e| e.hosted) {
        let (c, w) = if g.nodes[e.a].kind == NodeKind::Worker {
            (e.b, e.a)
        } else {
            (e.a, e.b)
        };
        m.entry(c).or_default().push(w);
    }
    for v in m.values_mut() {
        v.sort();
    }
    m
}

/// Default layout: the main server on top, routers below (four or more
/// snake over two rows so a ring is drawn as a loop), sources and clients
/// next, each client's workers on a comb under it.
fn reset_layout(state: &mut NetworkUi, g: &NetGraph) {
    let unit = g.layered_layout();
    let workers = hosted(g);
    let fits = kind_fits(g);
    let radii: HashMap<NodeKind, f32> = fits.iter().map(|(k, f)| (*k, f.r)).collect();
    let comb = comb_of(&radii);
    let by_x = |mut v: Vec<usize>| {
        v.sort_by(|a, b| unit[*a][0].total_cmp(&unit[*b][0]));
        v
    };
    let mut rows: Vec<Vec<usize>> = Vec::new();
    rows.push(by_x(
        (0..g.nodes.len())
            .filter(|i| g.nodes[*i].kind == NodeKind::MainServer)
            .collect(),
    ));
    let walk = router_walk(g);
    if walk.len() >= 4 {
        let half = walk.len().div_ceil(2);
        let mut second = walk[half..].to_vec();
        second.reverse();
        rows.push(walk[..half].to_vec());
        rows.push(second);
    } else {
        rows.push(walk);
    }
    rows.push(by_x(
        (0..g.nodes.len())
            .filter(|i| {
                matches!(
                    g.nodes[*i].kind,
                    NodeKind::Source | NodeKind::Client | NodeKind::Other
                )
            })
            .collect(),
    ));
    rows.retain(|r| !r.is_empty());
    // room left and right of a node's centre: its sphere and kind line, the
    // side label (on the right) of a name too long for its sphere, the comb
    // of its workers
    let extent_of = |i: usize| -> (f32, f32) {
        let n = &g.nodes[i];
        let right = (side_reach(&n.name, n.kind, fits[&n.kind]) + 12.0).max(98.0);
        let k = workers.get(&i).map_or(0, Vec::len);
        if k == 0 {
            return (98.0, right);
        }
        let half = (k.min(Comb::PER_ROW) as f32 - 1.0) / 2.0 * comb.pitch;
        let shift = comb.shift(k);
        (
            (half + shift + comb.worker_r + 30.0).max(98.0),
            (half - shift + comb.worker_r + paint::LABEL_GAP + paint::WORKER_TAG_W + 30.0)
                .max(right),
        )
    };
    let width_of = |i: usize| -> f32 {
        let (l, r) = extent_of(i);
        l + r
    };
    let row_w = |r: &Vec<usize>| r.iter().map(|i| width_of(*i)).sum::<f32>();
    let total = rows.iter().map(row_w).fold(0.0f32, f32::max);
    let mut pos: HashMap<String, Pos2> = HashMap::new();
    let mut y = 70.0;
    for row in rows.iter_mut() {
        // sources and clients under the routers they hang off (barycentre)
        if row
            .iter()
            .all(|i| !matches!(g.nodes[*i].kind, NodeKind::Router | NodeKind::MainServer))
        {
            let bary = |i: usize| -> f32 {
                let xs: Vec<f32> = g
                    .edges
                    .iter()
                    .filter(|e| !e.hosted && (e.a == i || e.b == i))
                    .filter_map(|e| {
                        pos.get(&g.nodes[if e.a == i { e.b } else { e.a }].name)
                            .map(|p| p.x)
                    })
                    .collect();
                if xs.is_empty() {
                    f32::MAX
                } else {
                    xs.iter().sum::<f32>() / xs.len() as f32
                }
            };
            row.sort_by(|a, b| {
                bary(*a)
                    .total_cmp(&bary(*b))
                    .then(g.nodes[*a].name.cmp(&g.nodes[*b].name))
            });
        }
        let row = &*row;
        let attached = row
            .iter()
            .all(|i| !matches!(g.nodes[*i].kind, NodeKind::Router | NodeKind::MainServer));
        // routers of a snaking pair share columns
        let w = if row.iter().all(|i| g.nodes[*i].kind == NodeKind::Router) {
            row.iter().map(|i| width_of(*i)).sum::<f32>()
        } else {
            row_w(row)
        };
        let start = 60.0 + (total - w) / 2.0;
        // sources and clients: each as close to the column of its router(s) as the row allows
        let lefts: Vec<f32> = if attached {
            let mut fallback = start;
            let targets: Vec<(f32, f32)> = row
                .iter()
                .map(|i| {
                    let wi = width_of(*i);
                    let (li, _) = extent_of(*i);
                    let xs: Vec<f32> = g
                        .edges
                        .iter()
                        .filter(|e| !e.hosted && (e.a == *i || e.b == *i))
                        .filter_map(|e| {
                            pos.get(&g.nodes[if e.a == *i { e.b } else { e.a }].name)
                                .map(|p| p.x)
                        })
                        .collect();
                    // the sphere under its router(s): the box centre is off
                    // the sphere when the node reaches further right
                    let c = if xs.is_empty() {
                        fallback + li
                    } else {
                        xs.iter().sum::<f32>() / xs.len() as f32
                    };
                    fallback = c - li + wi;
                    (c - li + wi / 2.0, wi)
                })
                .collect();
            settle_row(&targets, 60.0, 0.0)
        } else {
            let mut x = start;
            row.iter()
                .map(|i| {
                    let l = x;
                    x += width_of(*i);
                    l
                })
                .collect()
        };
        for (i, x) in row.iter().zip(lefts) {
            let c = Pos2::new(x + extent_of(*i).0, y);
            pos.insert(g.nodes[*i].name.clone(), c);
            if let Some(ws) = workers.get(i) {
                for (k, w) in ws.iter().enumerate() {
                    pos.insert(g.nodes[*w].name.clone(), comb.worker(c, ws.len(), k));
                }
            }
        }
        // the row's spheres, kind lines and worker combs, then a gap
        let rows_of = |i: &usize| {
            workers
                .get(i)
                .map_or(0, |w| w.len().div_ceil(Comb::PER_ROW))
        };
        let comb_rows = row.iter().map(rows_of).max().unwrap_or(0);
        let tallest = row
            .iter()
            .map(|i| radii[&g.nodes[*i].kind])
            .fold(0.0, f32::max);
        y += if comb_rows > 0 {
            comb.row + (comb_rows - 1) as f32 * comb.row_pitch + comb.worker_r + 80.0
        } else {
            (2.0 * tallest + 96.0).max(140.0)
        };
    }
    // a router alone on its row moves over the sources and clients it links to
    for row in rows
        .iter()
        .filter(|r| r.len() == 1 && g.nodes[r[0]].kind == NodeKind::Router)
    {
        let r = row[0];
        let xs: Vec<f32> = g
            .edges
            .iter()
            .filter(|e| !e.hosted && (e.a == r || e.b == r))
            .map(|e| if e.a == r { e.b } else { e.a })
            .filter(|j| {
                matches!(
                    g.nodes[*j].kind,
                    NodeKind::Source | NodeKind::Client | NodeKind::Other
                )
            })
            .filter_map(|j| pos.get(&g.nodes[j].name).map(|p| p.x))
            .collect();
        if let (false, Some(p)) = (xs.is_empty(), pos.get_mut(&g.nodes[r].name)) {
            p.x = xs.iter().sum::<f32>() / xs.len() as f32;
        }
    }
    // the main server above the router(s) it links to
    for (i, n) in g
        .nodes
        .iter()
        .enumerate()
        .filter(|(_, n)| n.kind == NodeKind::MainServer)
    {
        let xs: Vec<f32> = g
            .edges
            .iter()
            .filter(|e| !e.hosted && (e.a == i || e.b == i))
            .map(|e| if e.a == i { e.b } else { e.a })
            .filter(|j| g.nodes[*j].kind == NodeKind::Router)
            .filter_map(|j| pos.get(&g.nodes[j].name).map(|p| p.x))
            .collect();
        if let (false, Some(p)) = (xs.is_empty(), pos.get_mut(&n.name)) {
            p.x = xs.iter().sum::<f32>() / xs.len() as f32;
        }
    }
    // anything left (workers without a client)
    let mut x = 60.0;
    for n in &g.nodes {
        if !pos.contains_key(&n.name) {
            pos.insert(n.name.clone(), Pos2::new(x, y));
            x += 160.0;
        }
    }
    state.positions = pos;
    state.scene_rect = world_rect(state);
}

/// The destinations whose routes a selected entity shows: a source's
/// target clients and the main server; a client's main server and the
/// clients of its collaboration peers.
fn route_destinations(
    app: &NerlWorldApp,
    g: &NetGraph,
    sel: &str,
    targets: &[String],
) -> Vec<String> {
    let Some(dc) = app.configs.dc.as_ref().map(|d| &d.value) else {
        return Vec::new();
    };
    let client_of = |w: &str| dc.owner_client(w).map(|i| dc.clients[i].name.clone());
    let mut out = vec![MAIN_SERVER.to_string()];
    match g.nodes.iter().find(|n| n.name == sel).map(|n| n.kind) {
        Some(NodeKind::Source) => out.extend(targets.iter().filter_map(|w| client_of(w))),
        Some(NodeKind::Client) => {
            let mine: Vec<String> = dc
                .clients
                .iter()
                .find(|c| c.name == sel)
                .map(|c| c.workers.clone())
                .unwrap_or_default();
            for cl in &dc.collaborations {
                let members = cl.members();
                if members.iter().any(|m| mine.contains(m)) {
                    out.extend(members.iter().filter_map(|m| client_of(m)));
                }
            }
        }
        _ => {}
    }
    out.retain(|d| d != sel);
    out.sort();
    out.dedup();
    out
}

/// Routing tables of the loaded DC and connection map (cached while the
/// routing inputs are unchanged).
fn routing_of<'a>(
    state: &'a mut NetworkUi,
    app_dc: &nerl_model::DistributedConfig,
    conn: &nerl_model::ConnectionMap,
) -> &'a nerl_model::routing::Routing {
    use std::hash::{Hash, Hasher};
    let mut h = std::collections::hash_map::DefaultHasher::new();
    conn.to_value().to_string().hash(&mut h);
    nerl_model::routing::dc_routing_value(app_dc)
        .to_string()
        .hash(&mut h);
    let key = h.finish();
    if state.routing.as_ref().map(|(k, _)| *k) != Some(key) {
        state.routing = Some((key, nerl_model::routing::for_project(app_dc, conn)));
    }
    &state.routing.as_ref().expect("routing").1
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    // fusers of the workspace's fusion collaborations (labelled "fused" on the map)
    let fusers = super::widgets::fusers(app);
    let col = c(ui);
    let (Some(dc), Some(conn)) = (app.configs.dc.as_ref(), app.configs.conn.as_ref()) else {
        note(
            ui,
            palette::INFO,
            "Load a DC and a connection map (Prepare → Setup) to see the network.",
        );
        return;
    };
    let conn_v = conn.value.to_value();
    let g = NetGraph::build(&dc.value, &conn_v);
    let key = format!(
        "{}|{}",
        dc.path.display(),
        g.nodes
            .iter()
            .map(|n| n.name.as_str())
            .collect::<Vec<_>>()
            .join(",")
    );
    if app.ui.network.layout_key != key {
        app.ui.network.layout_key = key;
        reset_layout(&mut app.ui.network, &g);
        app.ui.network.selected_source = None;
    }
    // Targets of the selected source: the workers of its pieces (all phases).
    let targets: Vec<String> = match (&app.ui.network.selected_source, &app.configs.exp) {
        (Some(s), Some(exp)) => {
            let mut t: Vec<String> = exp
                .value
                .phases
                .iter()
                .flat_map(|p| p.pieces.iter())
                .filter(|p| &p.source_name == s)
                .flat_map(|p| p.worker_list())
                .collect();
            t.sort();
            t.dedup();
            t
        }
        _ => Vec::new(),
    };
    let selected = app.ui.network.selected_source.clone();
    let dests = selected
        .as_deref()
        .map(|s| route_destinations(app, &g, s, &targets))
        .unwrap_or_default();
    let (dc_value, conn_value) = (dc.value.clone(), conn.value.clone());
    let routing = routing_of(&mut app.ui.network, &dc_value, &conn_value).clone();
    // hops from the routing engine; the BFS route of the graph when the
    // routing configuration cannot route
    let hops: Vec<RouteHop> = selected
        .as_deref()
        .map(|s| route_hops(&routing, s, &dests))
        .unwrap_or_default();
    let idx = |n: &str| {
        g.index_of(if n == crate::network::API_SERVER {
            MAIN_SERVER
        } else {
            n
        })
    };
    let (route_nodes, route_edges): (HashSet<usize>, HashSet<(usize, usize)>) = if !hops.is_empty()
    {
        let mut nodes = HashSet::new();
        let mut edges = HashSet::new();
        for h in &hops {
            if let (Some(a), Some(b)) = (idx(&h.from), idx(&h.to)) {
                nodes.extend([a, b]);
                edges.insert((a.min(b), a.max(b)));
            }
        }
        (nodes, edges)
    } else {
        match &selected {
            Some(s) => g.route(s, &targets),
            None => Default::default(),
        }
    };
    let ecmp_used = hops.iter().any(|h| h.ecmp);

    // Toolbar
    ui.horizontal_wrapped(|ui| {
        if ui.button(format!("{} Auto layout", nerl_theme::icons::TREE_STRUCTURE)).clicked() {
            reset_layout(&mut app.ui.network, &g);
        }
        if ui.button("Fit").clicked() {
            app.ui.network.scene_rect = world_rect(&app.ui.network);
        }
        ui.checkbox(&mut app.ui.network.hide_labels, "hide link labels");
        match &selected {
            Some(s) => {
                let shown: Vec<&str> = dests.iter().map(String::as_str).collect();
                let how = if hops.is_empty() {
                    "shortest path (the routing configuration has no route)"
                } else if ecmp_used {
                    "routing tables · ECMP routers use both equal-cost paths"
                } else {
                    "routing tables"
                };
                ui.label(
                    RichText::new(format!("Routes of {s} → {}", if shown.is_empty() { "—".into() } else { shown.join(", ") }))
                        .color(palette::ink(nerl_theme::ThemeMode::of_ui(ui), palette::SUCCESS)),
                );
                ui.label(RichText::new(format!("· {how}")).size(11.5).color(col.text_weak));
                if ui.small_button("clear").clicked() {
                    app.ui.network.selected_source = None;
                }
            }
            None => {
                ui.label(
                    RichText::new("Click a source or a client to show its routes · drag nodes · scroll/pinch to zoom")
                        .size(11.5)
                        .color(col.text_weak),
                );
            }
        }
    });
    if g.links.present {
        if g.links.errors.is_empty() {
            let custom = g.links.links.len();
            ui.label(
                RichText::new(format!(
                    "Link emulation: default “{}” · {}",
                    if g.links.default.label().is_empty() {
                        "none".into()
                    } else {
                        g.links.default.label()
                    },
                    nerl_theme::text::plural(custom, "custom link")
                ))
                .size(11.5)
                .color(col.text_weak),
            );
        } else {
            note(
                ui,
                palette::WARNING,
                &format!(
                    "linksProperties has {}: {}",
                    nerl_theme::text::plural(g.links.errors.len(), "problem"),
                    crate::network::links_errors(&g.links).join(" · ")
                ),
            );
        }
    }
    legend(ui);

    let running = app.runs.is_busy();
    let monitor = &app.monitor;
    let health = |name: &str| monitor.health_of(name);
    // live router statistics (empty until the runtime reports them)
    let live: HashMap<String, RouterLive> = g
        .nodes
        .iter()
        .filter(|n| n.kind == NodeKind::Router)
        .map(|n| {
            let v = monitor.last_values_of(&n.name);
            (
                n.name.clone(),
                RouterLive::from_stats(v.iter().map(|(k, x)| (k.as_str(), *x))),
            )
        })
        .collect();
    let link_down = |a: &str, b: &str| {
        live.get(a)
            .is_some_and(|l| l.links_down.iter().any(|p| p == b))
            || live
                .get(b)
                .is_some_and(|l| l.links_down.iter().any(|p| p == a))
    };
    let positions = app.ui.network.positions.clone();
    let fits = kind_fits(&g);
    let radii: HashMap<NodeKind, f32> = fits.iter().map(|(k, f)| (*k, f.r)).collect();
    let comb = comb_of(&radii);
    let sphere_of = |i: usize| {
        positions
            .get(&g.nodes[i].name)
            .map(|p| (*p, radii[&g.nodes[i].kind]))
    };
    let main_sphere = g
        .nodes
        .iter()
        .position(|n| n.kind == NodeKind::MainServer)
        .and_then(sphere_of);
    let api_sphere = main_sphere.map(|(c, r)| paint::api_satellite_geom(c, r, 1.0));
    let obstacles: Vec<(Pos2, f32)> = (0..g.nodes.len())
        .filter_map(sphere_of)
        .chain(api_sphere)
        .collect();
    let tube_style = paint::TubeStyle::for_theme(ui.visuals().dark_mode);
    let hosts = hosted(&g);
    // the API end of a link is the main server's satellite
    let end_of = |i: usize, api: bool| -> Option<(Pos2, f32)> {
        if api && g.nodes[i].kind == NodeKind::MainServer {
            api_sphere
        } else {
            sphere_of(i)
        }
    };
    let bend_of = |a: (Pos2, f32), b: (Pos2, f32)| {
        paint::link_bend(a.0, a.1, b.0, b.1, &obstacles, tube_style.clearance, 1.0)
    };
    let mut scene_rect = app.ui.network.scene_rect;
    let mut drags: Vec<(String, Vec2)> = Vec::new();
    let mut clicked: Option<String> = None;
    let mut background_click = false;
    let hide_labels = app.ui.network.hide_labels;
    let dark = ui.visuals().dark_mode;
    let mode = nerl_theme::ThemeMode::of_ui(ui);
    let colors = nerl_theme::colors(mode);
    let outer = ui.available_rect_before_wrap();
    // on-screen scale of the scene (for the spheres' level of detail)
    let lod_scale = if scene_rect.width() > 0.0 {
        (outer.width() / scene_rect.width()).min(outer.height() / scene_rect.height().max(1.0))
    } else {
        1.0
    };
    // routes in the existing green (crimson belongs to the main server)
    let route_col = palette::SUCCESS;
    let reduce = nerl_theme::anim::reduce_motion(ui.ctx());
    let now = (!reduce).then(|| nerl_theme::anim::time(ui.ctx()));
    let sstyle = paint::SphereStyle::for_theme(dark);
    let is_router = |i: usize| g.nodes[i].kind == NodeKind::Router;
    // the kind/status line of a node (below its sphere; right of a worker)
    let caption_of = |i: usize| -> String {
        let n = &g.nodes[i];
        let h = health(&n.name);
        let active = running && h == Health::Running;
        let rl = live
            .get(&n.name)
            .filter(|l| l.present() || !l.links_down.is_empty());
        match rl {
            Some(l) if !l.summary().is_empty() => l.summary(),
            // the fuser of a fusion collaboration: its predictions are the fused ones
            _ if n.kind == NodeKind::Worker && fusers.contains(&n.name) => {
                if active {
                    "fused · combining".to_string()
                } else {
                    "fused".to_string()
                }
            }
            _ if n.kind == NodeKind::Worker => {
                if active {
                    "training".to_string()
                } else {
                    String::new()
                }
            }
            _ if h == Health::Down && running => "down".to_string(),
            _ if h == Health::Down => "offline".to_string(),
            _ if n.device.is_empty() => n.kind.label().to_string(),
            _ => format!("{} · {}", n.kind.label(), n.device),
        }
    };
    let captions: Vec<String> = (0..g.nodes.len()).map(caption_of).collect();
    // text outside the spheres: kind lines, and the side labels of names
    // too long for their spheres, placed clear of spheres, tubes, combs,
    // kind lines and each other
    let caption_rects: Vec<Rect> = (0..g.nodes.len())
        .map(|i| match sphere_of(i) {
            Some((c, r)) => paint::caption_rect(
                c,
                r,
                &captions[i],
                g.nodes[i].kind == NodeKind::Worker,
                1.0,
                lod_scale,
            ),
            None => Rect::NOTHING,
        })
        .collect();
    let pills: Vec<Option<paint::SidePlace>> = {
        let mut obs = paint::LabelObstacles {
            circles: obstacles.clone(),
            ..Default::default()
        };
        obs.rects
            .extend(caption_rects.iter().copied().filter(|r| r.is_positive()));
        for e in g.edges.iter().filter(|e| !e.hosted) {
            if let (Some(sa), Some(sb)) = (end_of(e.a, e.api), end_of(e.b, e.api)) {
                obs.paths.push(paint::sample_curve(
                    &paint::curve_with_bend(sa.0, sa.1, sb.0, sb.1, bend_of(sa, sb)),
                    12,
                ));
            }
        }
        for (ci, ws) in &hosts {
            if let Some((cc, cr)) = sphere_of(*ci) {
                let pts: Vec<Pos2> = ws
                    .iter()
                    .filter_map(|w| sphere_of(*w).map(|s| s.0))
                    .collect();
                obs.paths.extend(paint::comb_lines(
                    cc,
                    cr,
                    &pts,
                    comb.worker_r,
                    comb.bus_gap(),
                ));
            }
        }
        if let Some((sc, sr)) = api_sphere {
            obs.rects.push(Rect::from_min_size(
                Pos2::new(sc.x + sr + paint::LABEL_GAP, sc.y - 8.0),
                Vec2::new(paint::API_LABEL_W, 16.0),
            ));
        }
        let mut order: Vec<usize> = (0..g.nodes.len()).collect();
        // the main server first, then routers, sources and clients, workers last
        order.sort_by_key(|i| match g.nodes[*i].kind {
            NodeKind::MainServer => 0,
            NodeKind::Router => 1,
            NodeKind::Worker => 3,
            _ => 2,
        });
        let mut out = vec![None; g.nodes.len()];
        for i in order {
            let n = &g.nodes[i];
            let Some((c, r)) = sphere_of(i) else { continue };
            let font = size_of(n.kind).font;
            if fits[&n.kind].inside(&n.name) {
                continue;
            }
            let worker = n.kind == NodeKind::Worker;
            let sz = paint::side_label_size(
                &n.name,
                if worker { &captions[i] } else { "" },
                font.max(paint::MIN_SIDE_FONT / lod_scale.max(0.05)),
            );
            let below =
                (!worker && caption_rects[i].is_positive()).then_some(caption_rects[i].max.y);
            // within the visible part of the map
            let view = Some(scene_rect).filter(|v| v.is_positive());
            let p = paint::place_side_label_slot(c, r, sz, paint::LABEL_GAP, below, &obs, view);
            obs.rects.push(p.rect);
            out[i] = Some(p);
        }
        out
    };
    // what a node takes on the map (hit-testing, device frames)
    let label_of = |i: usize| -> Rect {
        let cap = if g.nodes[i].kind == NodeKind::Worker && pills[i].is_some() {
            Rect::NOTHING
        } else {
            caption_rects[i]
        };
        match pills[i] {
            Some(p) if cap.is_positive() => cap.union(p.rect),
            Some(p) => p.rect,
            None => cap,
        }
    };
    let scene = egui::Scene::new()
        .zoom_range(0.2..=2.5)
        .show(ui, &mut scene_rect, |ui| {
            let p = ui.painter().clone();
            // Clicking empty space clears the route (registered first so nodes win).
            let bg = ui.interact(
                ui.max_rect(),
                egui::Id::unique("nerlworld_net_bg"),
                Sense::click(),
            );
            if bg.clicked() {
                background_click = true;
            }
            // Device containers.
            for (dname, ip) in &g.devices {
                let rects: Vec<Rect> = g
                    .nodes
                    .iter()
                    .enumerate()
                    .filter(|(_, n)| &n.device == dname)
                    .filter_map(|(i, n)| {
                        let (c, r) = sphere_of(i)?;
                        let nr = node_rect(c, r, label_of(i));
                        Some(if n.kind == NodeKind::MainServer {
                            let (sc, sr) = paint::api_satellite_geom(c, r, 1.0);
                            nr.union(Rect::from_min_max(sc - Vec2::splat(sr), Pos2::new(sc.x + sr + 6.0 + paint::API_LABEL_W, sc.y + sr)))
                        } else {
                            nr
                        })
                    })
                    .collect();
                if rects.is_empty() {
                    continue;
                }
                let bb = rects
                    .iter()
                    .skip(1)
                    .fold(rects[0], |a, r| a.union(*r))
                    .expand2(Vec2::new(18.0, 24.0));
                let bb = Rect::from_min_max(bb.min - Vec2::new(0.0, 8.0), bb.max);
                let bb = Rect::from_min_max(bb.min - Vec2::new(0.0, 14.0), bb.max);
                let dh = health(dname);
                let (fill, border) = if dark {
                    (palette::alpha(palette::WHITE, 6), palette::alpha(palette::WHITE, 26))
                } else {
                    (palette::alpha(palette::WHITE, 140), Color32::from_rgba_unmultiplied(0x14, 0x18, 0x28, 31))
                };
                p.rect_filled(bb, egui::CornerRadius::same(16), fill);
                p.rect_stroke(bb, egui::CornerRadius::same(16), Stroke::new(1.0, border), egui::StrokeKind::Inside);
                let hy = bb.min.y + 22.0;
                if 11.0 * lod_scale >= nerl_theme::paint::MIN_CANVAS_FONT {
                    let fs = (12.0 * lod_scale).clamp(10.0, 15.0) / lod_scale.max(0.01);
                    let icon = p.layout_no_wrap(nerl_theme::Role::Device.icon().to_string(), egui::FontId::proportional(fs + 1.0), sstyle.text_weak);
                    let x0 = bb.min.x + 14.0;
                    p.galley(Pos2::new(x0, hy - icon.size().y / 2.0), icon.clone(), sstyle.text_weak);
                    let name = p.layout_no_wrap(dname.clone(), egui::FontId::new(fs, nerl_theme::fonts::heading_family()), sstyle.text);
                    let nx = x0 + icon.size().x + 7.0;
                    let nw = name.size().x;
                    p.galley(Pos2::new(nx, hy - name.size().y / 2.0), name, sstyle.text);
                    let ipc = if dark { palette::CYAN } else { Color32::from_rgb(0x0E, 0x74, 0x90) };
                    let ipg = p.layout_no_wrap(format!("  {ip}"), egui::FontId::monospace(fs - 1.0), ipc);
                    let ipw = ipg.size().x;
                    p.galley(Pos2::new(nx + nw, hy - ipg.size().y / 2.0), ipg, ipc);
                    // the device's health light after the address
                    paint_led(ui, Pos2::new(nx + nw + ipw + 10.0, hy), 3.5, health_led(dh));
                }
            }
            // Tubes (all before any sphere): neutral; running links carry
            // traffic dots, waiting links are dimmer, down links dashed.
            let mut dots: Vec<([Pos2; 4], f32, f32, usize)> = Vec::new();
            for e in &g.edges {
                let (a, b) = (&g.nodes[e.a].name, &g.nodes[e.b].name);
                let (Some(sa), Some(sb)) = (end_of(e.a, e.api), end_of(e.b, e.api)) else {
                    continue;
                };
                if e.hosted {
                    // hosting stems are drawn per client below (comb)
                    continue;
                }
                let (ha, hb) = (health(a), health(b));
                let on_route = route_edges.contains(&(e.a, e.b));
                let dimmed = !route_edges.is_empty() && !on_route;
                // an end that is down outside a run is offline, not an error
                let down = link_down(a, b) || (running && (ha == Health::Down || hb == Health::Down));
                let offline_end = !running && (ha == Health::Down || hb == Health::Down);
                let traffic = monitor
                    .links_of(a)
                    .get(b.as_str())
                    .cloned()
                    .or_else(|| monitor.links_of(b).get(a.as_str()).cloned());
                let bytes = traffic
                    .as_ref()
                    .and_then(|t| t.get("bytes_sent").copied())
                    .unwrap_or(0.0);
                let kind = if is_router(e.a) && is_router(e.b) { TubeKind::Backbone } else { TubeKind::Conn };
                let waiting = matches!(ha, Health::Waiting) || matches!(hb, Health::Waiting) || offline_end;
                let bend = bend_of(sa, sb);
                let cp = paint::curve_with_bend(sa.0, sa.1, sb.0, sb.1, bend);
                let body = tube_style.body(kind);
                let color = if down {
                    Some((palette::ERROR, true))
                } else if dimmed {
                    Some((palette::alpha(body, 90), false))
                } else if waiting {
                    Some((palette::alpha(body, 153), false))
                } else {
                    None
                };
                paint::tube(&p, cp, kind, &tube_style, 1.0, color);
                let live = running && !down && (bytes > 0.0 || (ha == Health::Running && hb == Health::Running));
                if live {
                    // throughput maps to the number of dots (log scale)
                    let span = (sb.0 - sa.0).length() - sa.1 - sb.1;
                    let base_n = ((span / 90.0).round() as usize).clamp(1, 4);
                    let max_n = ((span / 40.0) as usize).max(1);
                    let n = if bytes > 0.0 { (base_n + ((bytes.log10() as usize).saturating_sub(3))).min(max_n) } else { base_n };
                    dots.push((cp, sa.1, sb.1, n));
                }
                if !hide_labels {
                    let mut label = Vec::new();
                    if down && link_down(a, b) {
                        label.push("link down".to_string());
                    }
                    // Only links that differ from the default get a label (the default is in the header).
                    let (ab, ba) = (g.links.lookup(a, b), g.links.lookup(b, a));
                    if ab == ba {
                        if ab != &g.links.default && !ab.label().is_empty() {
                            label.push(ab.label());
                        }
                    } else {
                        for (from, to, props) in [(a, b, ab), (b, a, ba)] {
                            if props != &g.links.default && !props.label().is_empty() {
                                label.push(format!("{from}→{to} {}", props.label()));
                            }
                        }
                    }
                    if let Some(t) = &traffic {
                        let msgs = t.get("msgs_sent").copied().unwrap_or(0.0);
                        let dropped: f64 = t
                            .iter()
                            .filter(|(k, _)| k.starts_with("dropped") || *k == "failed")
                            .map(|(_, v)| *v)
                            .sum();
                        label.push(format!(
                            "{msgs:.0} msgs · {}{}",
                            crate::config::precision::human_bytes(bytes),
                            if dropped > 0.0 {
                                format!(" · {dropped:.0} dropped")
                            } else {
                                String::new()
                            }
                        ));
                    }
                    if !label.is_empty() {
                        // 10 u along the light-side normal, clear of the dots
                        let d = cp[3] - cp[0];
                        let mut nrm = Vec2::new(-d.y, d.x).normalized();
                        if nrm.dot(Vec2::new(-0.6, -0.8)) < 0.0 {
                            nrm = -nrm;
                        }
                        let col = if down { palette::ink(mode, palette::ERROR) } else { sstyle.text_weak };
                        edge_label(&p, paint::curve_point(&cp, 0.5) + nrm * 10.0, &label.join(" · "), &sstyle, col);
                    }
                }
            }
            // hosting combs: the comb while the workers sit at their comb
            // positions, straight stems once they were dragged elsewhere
            for (ci, ws) in &hosts {
                let Some((cc, cr)) = sphere_of(*ci) else { continue };
                let pts: Vec<Pos2> = ws.iter().filter_map(|w| sphere_of(*w).map(|s| s.0)).collect();
                let on_comb = pts.len() == ws.len()
                    && pts.iter().enumerate().all(|(k, p)| (*p - comb.worker(cc, ws.len(), k)).length() < 0.5);
                if on_comb {
                    for line in paint::comb_lines(cc, cr, &pts, comb.worker_r, comb.bus_gap()) {
                        paint::stem(&p, &line, &tube_style, 1.0);
                    }
                } else {
                    for w in ws {
                        if let Some(sw) = sphere_of(*w) {
                            let cp = paint::curve_with_bend(cc, cr, sw.0, sw.1, 0.0);
                            paint::stem(&p, &[cp[0], cp[3]], &tube_style, 1.0);
                        }
                    }
                }
            }
            for (cp, ra, rb, n) in &dots {
                paint::traffic_dots(&p, cp, *ra, *rb, 1.0, &tube_style, now, Some(*n));
            }
            // Route hops: arrows in the travel direction, with the live
            // per-hop counts of route.<dest>.<hop> when the runtime reports them.
            let mut per_hop: Vec<((usize, usize), f64, bool)> = Vec::new();
            for h in &hops {
                let (Some(a), Some(b)) = (idx(&h.from), idx(&h.to)) else { continue };
                let n = live.get(&h.from).and_then(|l| l.via(&h.dest, &h.to));
                match per_hop.iter_mut().find(|(k, _, _)| *k == (a, b)) {
                    Some(x) => {
                        x.1 += n.unwrap_or(0.0);
                        x.2 |= n.is_some();
                    }
                    None => per_hop.push(((a, b), n.unwrap_or(0.0), n.is_some())),
                }
            }
            let rph = (!reduce).then(|| nerl_theme::anim::phase(ui.ctx(), 1.6));
            let _ = rph;
            for ((a, b), n, has) in &per_hop {
                let api_a = g.nodes[*a].kind == NodeKind::MainServer && hops.iter().any(|h| h.from == crate::network::API_SERVER);
                let api_b = g.nodes[*b].kind == NodeKind::MainServer && hops.iter().any(|h| h.to == crate::network::API_SERVER);
                let (Some(sa), Some(sb)) = (end_of(*a, api_a), end_of(*b, api_b)) else { continue };
                let bend = bend_of(sa, sb);
                paint::overlay(
                    &p,
                    sa,
                    sb,
                    bend,
                    &Edge {
                        color: route_col,
                        width: 2.2,
                        dash: Dash::Solid,
                        arrow: true,
                        flow: rph.map(|ph| (ph, 1)),
                        bidirectional: false,
                        glow: false,
                    },
                    1.0,
                    1.0,
                    3.0,
                );
                if *has && !hide_labels {
                    let cp = paint::curve_with_bend(sa.0, sa.1, sb.0, sb.1, bend);
                    let d = cp[3] - cp[0];
                    let off = Vec2::new(-d.y, d.x).normalized() * 14.0;
                    edge_label(&p, paint::curve_point(&cp, 0.62) + off, &format!("{} msgs", crate::network::compact(*n)), &sstyle, palette::ink(mode, route_col));
                }
            }
            // every sphere shadow before every sphere
            for (i, n) in g.nodes.iter().enumerate() {
                if let Some((center, r)) = sphere_of(i) {
                    paint::sphere_shadow(&p, center, r, nerl_theme::role_sphere_color(n.kind.role()), &sstyle, false, false);
                }
            }
            // Nodes.
            for (i, n) in g.nodes.iter().enumerate() {
                let Some((center, r)) = sphere_of(i) else { continue };
                let resp = ui.interact(
                    node_rect(center, r, label_of(i)),
                    egui::Id::unique(("nerlworld_net_node", &n.name)),
                    Sense::click_and_drag(),
                );
                if resp.dragged() {
                    drags.push((n.name.clone(), resp.drag_delta()));
                }
                if resp.clicked() {
                    clicked = Some(n.name.clone());
                }
                let h = health(&n.name);
                let dimmed = !route_nodes.is_empty() && !route_nodes.contains(&i);
                let role = n.kind.role();
                let rl = live.get(&n.name).filter(|l| l.present() || !l.links_down.is_empty());
                let trouble = rl.is_some_and(|l| l.no_route.unwrap_or(0.0) > 0.0 || !l.links_down.is_empty());
                let worker = n.kind == NodeKind::Worker;
                let st = NodeState {
                    active: running && h == Health::Running,
                    failed: h == Health::Down,
                    selected: selected.as_deref() == Some(n.name.as_str()),
                    ..Default::default()
                };
                let base = nerl_theme::role_sphere_color(role);
                // nodes off the selected routes recede
                let base = if dimmed { palette::mix(base, sstyle.surface, 0.55) } else { base };
                let place = match pills[i] {
                    // readable when zoomed out: never under the smallest side-label font
                    Some(p) => {
                        let below = (!worker && caption_rects[i].is_positive()).then_some(caption_rects[i].max.y);
                        let tag = if worker { captions[i].as_str() } else { "" };
                        let (pill, _) = p.on_screen(center, r, &n.name, tag, size_of(n.kind).font, 1.0, lod_scale, below);
                        LabelPlace::Side { pill, caption_right: worker }
                    }
                    None => LabelPlace::Inside { caption_right: worker },
                };
                let mut node = SphereNode::new(base, role_icon(role), &n.name, &captions[i], 1.0, place);
                node.name_font = if pills[i].is_some() { size_of(n.kind).font } else { fits[&n.kind].font };
                node.lod_scale = lod_scale;
                node.selected = st.selected;
                node.shadow = false;
                let offline = h == Health::Down && !running;
                node.offline = offline;
                node.activity = st.active.then(|| (!reduce).then(|| nerl_theme::anim::phase(ui.ctx(), 2.4)));
                // one health light per node; routers with routing trouble get a warning badge
                node.led = Some(super::led::led_color(health_led(h), dark));
                node.badge = if h == Health::Down && running {
                    Some(paint::Badge::Error)
                } else if trouble {
                    Some(paint::Badge::Warning)
                } else {
                    None
                };
                node.hover = if resp.hovered() { 1.0 } else { 0.0 };
                paint::sphere_node(&p, center, r, &colors, dark, &node);
                if n.kind == NodeKind::MainServer {
                    let note = if g.api.split {
                        Some(if g.api.device.is_empty() { "unplaced".to_string() } else { format!("on {}", g.api.device) })
                    } else {
                        None
                    };
                    let (sc, sr) = paint::api_satellite_geom(center, r, 1.0);
                    let hit = Rect::from_min_max(sc - Vec2::splat(sr + 4.0), Pos2::new(sc.x + sr + 6.0 + paint::API_LABEL_W, sc.y + sr + 4.0));
                    let api_resp = ui.interact(hit, egui::Id::unique(("nerlworld_net_api", &n.name)), Sense::hover());
                    paint::api_satellite(
                        &p,
                        center,
                        r,
                        &colors,
                        dark,
                        &paint::ApiSatellite {
                            port: &g.api.port,
                            note: note.as_deref(),
                            warn: g.api.split,
                            hover: api_resp.hovered(),
                            selected: false,
                            zoom: 1.0,
                            lod_scale,
                            offline: h == Health::Down && !running,
                        },
                    );
                    api_resp.on_hover_text(format!(
                        "API endpoint :{} — part of the main server.\nThe Python ApiServer, hosted by NerlWorld, talks to the main server through it.{}",
                        g.api.port,
                        if g.api.split { "\nThe DC places it on another device than the main server." } else { "" }
                    ));
                }
                let mut tip = format!(
                    "{} ({role})\ndevice {}\nhealth: {}",
                    n.name,
                    if n.device.is_empty() { "—" } else { &n.device },
                    h.label()
                );
                if n.kind == NodeKind::Router {
                    let policy = routing.policy(&n.name);
                    tip += &format!("\npolicy {policy} ({})", if policy == nerl_model::routing::POLICY_ECMP { "ECMP" } else { "shortest path" });
                    match live.get(&n.name) {
                        Some(l) if l.present() => {
                            tip += &format!(
                                "\nforwarded {} · no route {} · detours {}",
                                l.forwarded.map_or("—".into(), crate::network::compact),
                                l.no_route.map_or("—".into(), crate::network::compact),
                                l.detours.map_or("—".into(), crate::network::compact)
                            );
                            for (d, hop, m) in &l.routes {
                                tip += &format!("\n  → {d} via {hop}: {}", crate::network::compact(*m));
                            }
                            if !l.links_down.is_empty() {
                                tip += &format!("\nlinks down: {}", l.links_down.join(", "));
                            }
                        }
                        _ => tip += "\nno router statistics yet (reported by the 1.7.2 runtime during a run)",
                    }
                }
                resp.on_hover_text(tip);
            }
        });
    app.ui.network.scene_rect = scene_rect;
    for (name, d) in drags {
        if let Some(p) = app.ui.network.positions.get_mut(&name) {
            *p += d;
        }
    }
    if let Some(name) = clicked {
        let kind = g.nodes.iter().find(|n| n.name == name).map(|n| n.kind);
        if matches!(kind, Some(NodeKind::Source | NodeKind::Client)) {
            app.ui.network.selected_source =
                if app.ui.network.selected_source.as_deref() == Some(&name) {
                    None
                } else {
                    Some(name)
                };
        }
    } else if background_click {
        app.ui.network.selected_source = None;
    }
    let _ = scene;
    minimap(ui, outer, &g, &app.ui.network, &colors);
    if running || selected.is_some() {
        nerl_theme::anim::keep_alive(ui.ctx());
    }
}

/// A small label on a surface plate at `at` (link labels, per-hop counts).
fn edge_label(p: &egui::Painter, at: Pos2, text: &str, s: &paint::SphereStyle, color: Color32) {
    let galley = p.layout_no_wrap(text.to_string(), egui::FontId::proportional(10.0), color);
    let r = Rect::from_center_size(at, galley.size() + Vec2::new(8.0, 4.0));
    p.rect_filled(
        r,
        egui::CornerRadius::same(4),
        palette::alpha(s.surface, 235),
    );
    p.galley(r.min + Vec2::new(4.0, 2.0), galley, color);
}

fn legend(ui: &mut Ui) {
    let col = c(ui);
    ui.horizontal_wrapped(|ui| {
        let t = paint::TubeStyle::for_theme(ui.visuals().dark_mode);
        for (label, color, dashed) in [
            ("link", t.conn, false),
            ("link down", palette::ERROR, true),
            ("route (arrows: travel direction)", palette::SUCCESS, false),
        ] {
            let (r, _) = ui.allocate_exact_size(Vec2::new(18.0, 10.0), Sense::hover());
            if dashed {
                ui.painter().extend(egui::Shape::dashed_line(
                    &[r.left_center(), r.right_center()],
                    Stroke::new(2.5, color),
                    4.0,
                    3.0,
                ));
            } else {
                ui.painter()
                    .line_segment([r.left_center(), r.right_center()], Stroke::new(2.5, color));
            }
            ui.label(RichText::new(label).size(11.0).color(col.text_weak));
        }
        let (r, _) = ui.allocate_exact_size(Vec2::new(14.0, 10.0), Sense::hover());
        ui.painter().circle_filled(r.center(), 2.6, t.dot);
        ui.label(
            RichText::new("live traffic (more dots = more bytes)")
                .size(11.0)
                .color(col.text_weak),
        );
    });
}

/// Overview of the whole graph with the visible area, bottom-right of the canvas.
fn minimap(ui: &Ui, canvas: Rect, g: &NetGraph, state: &NetworkUi, colors: &nerl_theme::Colors) {
    if g.nodes.len() < 8 || !canvas.is_positive() {
        return;
    }
    let pts: Vec<Pos2> = state.positions.values().copied().collect();
    let Some(first) = pts.first() else { return };
    let world = pts
        .iter()
        .fold(Rect::from_min_max(*first, *first), |r, p| {
            r.union(Rect::from_min_max(*p, *p))
        })
        .expand2(Vec2::new(100.0, 60.0));
    // only when part of the graph is out of view (never over a fitted map)
    if state.scene_rect.contains_rect(world.shrink(4.0)) {
        return;
    }
    let size = Vec2::new(180.0, 180.0 * world.height() / world.width().max(1.0))
        .min(Vec2::new(180.0, 120.0));
    let mm = Rect::from_min_size(canvas.right_bottom() - size - Vec2::splat(10.0), size);
    let p = ui.painter();
    p.rect_filled(
        mm,
        egui::CornerRadius::same(6),
        colors.panel.gamma_multiply(0.9),
    );
    p.rect_stroke(
        mm,
        egui::CornerRadius::same(6),
        Stroke::new(1.0, colors.border),
        egui::StrokeKind::Inside,
    );
    let map = |q: Pos2| {
        mm.min
            + Vec2::new(
                (q.x - world.min.x) / world.width() * mm.width(),
                (q.y - world.min.y) / world.height() * mm.height(),
            )
    };
    for e in &g.edges {
        if let (Some(a), Some(b)) = (
            state.positions.get(&g.nodes[e.a].name),
            state.positions.get(&g.nodes[e.b].name),
        ) {
            p.line_segment([map(*a), map(*b)], Stroke::new(0.6, colors.text_faint));
        }
    }
    for n in &g.nodes {
        if let Some(q) = state.positions.get(&n.name) {
            p.circle_filled(map(*q), 2.4, nerl_theme::role_sphere_color(n.kind.role()));
        }
    }
    let view =
        Rect::from_min_max(map(state.scene_rect.min), map(state.scene_rect.max)).intersect(mm);
    p.rect_stroke(
        view,
        egui::CornerRadius::same(2),
        Stroke::new(1.0, palette::alpha(colors.text, 170)),
        egui::StrokeKind::Inside,
    );
}
