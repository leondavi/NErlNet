//! Network map: the connection map drawn as capsule nodes grouped by device,
//! with live health, link health, per-link traffic, link emulation labels,
//! route highlighting, drag-to-adjust, zoom/pan and a minimap. The main
//! server's API endpoint is drawn as a pill docked to the main server node.

use super::hud::{role_color, role_icon, NodeState};
use super::led::{led_color, paint_led};
use super::widgets::{c, note};
use crate::app::NerlWorldApp;
use crate::monitor::Health;
use crate::nav::Led;
use crate::network::{NetGraph, NodeKind};
use egui::{Color32, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2};
use nerl_theme::paint::{self, Dash, Edge};
use nerl_theme::palette;
use std::collections::HashMap;

const NODE: Vec2 = Vec2::new(150.0, 44.0);

/// UI state of the network map.
pub struct NetworkUi {
    pub scene_rect: Rect,
    pub positions: HashMap<String, Pos2>,
    pub layout_key: String,
    pub selected_source: Option<String>,
    pub hide_labels: bool,
}

impl Default for NetworkUi {
    fn default() -> Self {
        NetworkUi {
            scene_rect: Rect::NOTHING,
            positions: HashMap::new(),
            layout_key: String::new(),
            selected_source: None,
            hide_labels: false,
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

/// World size of the layout for a graph.
fn world_size(g: &NetGraph) -> Vec2 {
    let widest = [0usize, 1, 2, 3]
        .iter()
        .map(|l| {
            g.nodes
                .iter()
                .filter(|n| {
                    let layer = match n.kind {
                        NodeKind::MainServer => 0,
                        NodeKind::Router => 1,
                        NodeKind::Worker => 3,
                        _ => 2,
                    };
                    layer == *l
                })
                .count()
        })
        .max()
        .unwrap_or(1);
    Vec2::new((widest as f32 * (NODE.x + 46.0)).max(900.0), 560.0)
}

fn reset_layout(state: &mut NetworkUi, g: &NetGraph) {
    let size = world_size(g);
    state.positions = g
        .layered_layout()
        .into_iter()
        .zip(&g.nodes)
        .map(|(p, n)| {
            (
                n.name.clone(),
                Pos2::new(
                    60.0 + p[0] * (size.x - 120.0),
                    60.0 + p[1] * (size.y - 120.0),
                ),
            )
        })
        .collect();
    state.scene_rect = Rect::from_min_size(Pos2::ZERO, size + Vec2::splat(20.0));
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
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
    let (route_nodes, route_edges) = match &app.ui.network.selected_source {
        Some(s) => g.route(s, &targets),
        None => Default::default(),
    };

    // Toolbar
    ui.horizontal_wrapped(|ui| {
        if ui.button(format!("{} Auto layout", nerl_theme::icons::TREE_STRUCTURE)).clicked() {
            reset_layout(&mut app.ui.network, &g);
        }
        if ui.button("Fit").clicked() {
            app.ui.network.scene_rect = Rect::from_min_size(Pos2::ZERO, world_size(&g) + Vec2::splat(20.0));
        }
        ui.checkbox(&mut app.ui.network.hide_labels, "hide link labels");
        match &app.ui.network.selected_source {
            Some(s) => {
                ui.label(RichText::new(format!("Routes of {s} → {} and mainServer", if targets.is_empty() { "—".into() } else { targets.join(", ") })).color(palette::CRIMSON_GLOW));
                if ui.small_button("clear").clicked() {
                    app.ui.network.selected_source = None;
                }
            }
            None => {
                ui.label(RichText::new("Click a source to highlight its routes · drag nodes · scroll/pinch to zoom").size(11.5).color(col.text_faint));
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
    let positions = app.ui.network.positions.clone();
    let rect_of = |name: &str| {
        positions
            .get(name)
            .map(|p| Rect::from_center_size(*p, NODE))
    };
    // the API endpoint pill under the main server node
    let api_split = g.api.split;
    let api_of = |r: Rect| paint::api_port_rect(r, 1.0, api_split);
    let mut scene_rect = app.ui.network.scene_rect;
    let mut drags: Vec<(String, Vec2)> = Vec::new();
    let mut clicked: Option<String> = None;
    let mut background_click = false;
    let hide_labels = app.ui.network.hide_labels;
    let dark = ui.visuals().dark_mode;
    let colors = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui));
    let outer = ui.available_rect_before_wrap();
    // on-screen scale of the scene (for the capsules' level of detail)
    let lod_scale = if scene_rect.width() > 0.0 {
        (outer.width() / scene_rect.width()).min(outer.height() / scene_rect.height().max(1.0))
    } else {
        1.0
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
                    .filter(|n| &n.device == dname)
                    .filter_map(|n| {
                        let r = rect_of(&n.name)?;
                        Some(if n.kind == NodeKind::MainServer { r.union(api_of(r)) } else { r })
                    })
                    .collect();
                if rects.is_empty() {
                    continue;
                }
                let bb = rects
                    .iter()
                    .skip(1)
                    .fold(rects[0], |a, r| a.union(*r))
                    .expand2(Vec2::new(18.0, 30.0));
                let dh = health(dname);
                let tint = role_color("device");
                p.rect_filled(
                    bb,
                    egui::CornerRadius::same(18),
                    tint.gamma_multiply(if dark { 0.10 } else { 0.06 }),
                );
                let mut pts: Vec<Pos2> = vec![
                    bb.left_top(),
                    bb.right_top(),
                    bb.right_bottom(),
                    bb.left_bottom(),
                    bb.left_top(),
                ];
                pts.dedup();
                p.extend(egui::Shape::dashed_line(
                    &pts,
                    Stroke::new(1.0, tint.gamma_multiply(0.7)),
                    6.0,
                    4.0,
                ));
                paint_led(
                    ui,
                    bb.left_top() + Vec2::new(14.0, 13.0),
                    4.0,
                    health_led(dh),
                );
                if 11.0 * lod_scale >= nerl_theme::paint::MIN_CANVAS_FONT {
                    nerl_theme::text::fit_text(
                        &p,
                        bb.left_top() + Vec2::new(24.0, 13.0),
                        egui::Align2::LEFT_CENTER,
                        &format!("{dname} · {ip}"),
                        egui::FontId::proportional(11.0),
                        colors.text_weak,
                        bb.width() - 34.0,
                    );
                }
            }
            // Edges.
            for e in &g.edges {
                let (a, b) = (&g.nodes[e.a].name, &g.nodes[e.b].name);
                let (Some(ra), Some(rb)) = (rect_of(a), rect_of(b)) else {
                    continue;
                };
                let (ha, hb) = (health(a), health(b));
                let on_route = route_edges.contains(&(e.a, e.b));
                let dimmed = !route_edges.is_empty() && !on_route;
                let traffic = monitor
                    .links_of(a)
                    .get(b.as_str())
                    .cloned()
                    .or_else(|| monitor.links_of(b).get(a.as_str()).cloned());
                let bytes = traffic
                    .as_ref()
                    .and_then(|t| t.get("bytes_sent").copied())
                    .unwrap_or(0.0);
                let base = if e.hosted {
                    colors.border
                } else if ha == Health::Down || hb == Health::Down {
                    palette::ERROR
                } else if ha == Health::Running && hb == Health::Running {
                    palette::SUCCESS
                } else if matches!(ha, Health::Waiting) && matches!(hb, Health::Waiting) {
                    palette::CYAN
                } else {
                    colors.text_faint
                };
                let color = if on_route {
                    palette::CRIMSON_GLOW
                } else if dimmed {
                    base.gamma_multiply(0.25)
                } else {
                    base
                };
                let width = if on_route {
                    2.6
                } else {
                    1.2 + ((1.0 + bytes).log10() as f32 / 2.0).min(4.0)
                };
                // a link to the API endpoint ends at the main server's API pill
                let api_end = |i: usize, r: Rect| {
                    if e.api && g.nodes[i].kind == NodeKind::MainServer {
                        api_of(r)
                    } else {
                        r
                    }
                };
                let (ra, rb) = (api_end(e.a, ra), api_end(e.b, rb));
                let a_pt = paint::ellipse_boundary(ra, rb.center());
                let b_pt = paint::ellipse_boundary(rb, ra.center());
                let flow = (running
                    && !e.hosted
                    && (bytes > 0.0 || (ha == Health::Running && hb == Health::Running)))
                    .then(|| (nerl_theme::anim::phase(ui.ctx(), 1.8), 3usize));
                paint::edge(
                    &p,
                    paint::curve(a_pt, b_pt),
                    &Edge {
                        color,
                        width,
                        dash: if e.hosted { Dash::Dotted } else { Dash::Solid },
                        arrow: false,
                        flow,
                        bidirectional: true,
                        glow: on_route,
                    },
                );
                if !hide_labels && !e.hosted {
                    let mut label = Vec::new();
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
                        let mid = a_pt.lerp(b_pt, 0.5);
                        let galley = p.layout_no_wrap(
                            label.join(" · "),
                            egui::FontId::proportional(10.0),
                            colors.text_weak,
                        );
                        let r = Rect::from_center_size(mid, galley.size() + Vec2::new(8.0, 4.0));
                        p.rect_filled(
                            r,
                            egui::CornerRadius::same(4),
                            colors.panel.gamma_multiply(0.92),
                        );
                        p.galley(r.min + Vec2::new(4.0, 2.0), galley, colors.text_weak);
                    }
                }
            }
            // Nodes.
            for (i, n) in g.nodes.iter().enumerate() {
                let Some(r) = rect_of(&n.name) else { continue };
                let resp = ui.interact(
                    r,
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
                let st = NodeState {
                    active: running && h == Health::Running,
                    failed: h == Health::Down,
                    selected: route_nodes.contains(&i)
                        && app.ui.network.selected_source.as_deref() == Some(n.name.as_str()),
                    // one status light per node: its health (inside the capsule,
                    // clear of the subtitle)
                    led: Some(super::led::led_color(health_led(h), ui.visuals().dark_mode)),
                    ..Default::default()
                };
                let color = if dimmed {
                    role_color(role).gamma_multiply(0.35)
                } else {
                    role_color(role)
                };
                let sub = if n.device.is_empty() {
                    role.to_string()
                } else {
                    format!("{role} · {}", n.device)
                };
                super::hud::capsule_scaled(
                    ui,
                    &p,
                    r.center(),
                    r.size(),
                    role_icon(role),
                    &n.name,
                    &sub,
                    color,
                    st,
                    lod_scale,
                );
                if n.kind == NodeKind::MainServer {
                    let pill = api_of(r);
                    let note = if g.api.split {
                        Some(if g.api.device.is_empty() {
                            format!("{} unplaced", nerl_theme::icons::WARNING)
                        } else {
                            format!("{} on {}", nerl_theme::icons::WARNING, g.api.device)
                        })
                    } else {
                        None
                    };
                    let api_resp = ui.interact(
                        pill,
                        egui::Id::unique(("nerlworld_net_api", &n.name)),
                        Sense::hover(),
                    );
                    let api_hover = api_resp.hovered();
                    paint::api_port(
                        &p,
                        r,
                        pill,
                        &colors,
                        dark,
                        &paint::ApiPort {
                            port: &g.api.port,
                            note: note.as_deref(),
                            warn: g.api.split,
                            hover: api_hover,
                            selected: false,
                            zoom: 1.0,
                        },
                    );
                    api_resp.on_hover_text(format!(
                        "API endpoint :{} — part of the main server.\nThe Python ApiServer, hosted by NerlWorld, talks to the main server through it.{}",
                        g.api.port,
                        if g.api.split { "\nThe DC places it on another device than the main server." } else { "" }
                    ));
                }
                resp.on_hover_text(format!(
                    "{} ({role})\ndevice {}\nhealth: {}",
                    n.name,
                    if n.device.is_empty() {
                        "—"
                    } else {
                        &n.device
                    },
                    h.label()
                ));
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
        if kind == Some(NodeKind::Source) {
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
    if running {
        nerl_theme::anim::keep_alive(ui.ctx());
    }
    let _ = led_color;
    let _ = Color32::TRANSPARENT;
}

fn legend(ui: &mut Ui) {
    let col = c(ui);
    ui.horizontal_wrapped(|ui| {
        for (label, color) in [
            ("both ends up", palette::SUCCESS),
            ("waiting for configs", palette::CYAN),
            ("an end is down", palette::ERROR),
            ("unknown", col.text_faint),
            ("route", palette::CRIMSON_GLOW),
        ] {
            let (r, _) = ui.allocate_exact_size(Vec2::new(18.0, 10.0), Sense::hover());
            ui.painter()
                .line_segment([r.left_center(), r.right_center()], Stroke::new(2.0, color));
            ui.label(RichText::new(label).size(11.0).color(col.text_weak));
        }
        ui.label(
            RichText::new(
                "· line thickness = bytes sent (when the transport reports link.<peer>.* stats)",
            )
            .size(11.0)
            .color(col.text_faint),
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
        .expand2(NODE);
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
            p.circle_filled(map(*q), 2.2, role_color(n.kind.role()));
        }
    }
    let view =
        Rect::from_min_max(map(state.scene_rect.min), map(state.scene_rect.max)).intersect(mm);
    p.rect_stroke(
        view,
        egui::CornerRadius::same(2),
        Stroke::new(1.0, palette::CRIMSON_GLOW),
        egui::StrokeKind::Inside,
    );
}
