//! The interactive cluster canvas — a "mission control" view of the cluster:
//! glass device containers, energy-capsule entities, worker pills, Bézier
//! router links with flowing data particles, violet collaboration sync edges,
//! tinted collaboration hulls, legend and minimap.
//!
//! Interaction summary
//! * drag an entity → move it; drop inside another device to re-host it (the
//!   main server carries its API endpoint, drawn as a docked "API" pill)
//! * drag a device header → move the whole device
//! * drag a worker pill onto a client → re-host the worker
//! * Shift-drag (or link mode `L`) between entities → router link
//! * click → select (inspector), Delete → remove, scroll → zoom, drag → pan
//!
//! The "Routes" overlay (toolbar, or a router's inspector) shows every
//! entity's next hop towards one destination: solid arrows are the assigned
//! next hops, dashed arrows the other equal-cost candidates of ECMP routers,
//! dotted arrows the failover alternates (`nerl_model::routing`).

use super::collab_panel::paradigm_color;
use super::layout;
use super::model::{self, kind_color, kind_icon, worker_role, Scene, DEVICE_HEADER};
use crate::layout_store::LayoutStore;
use crate::state::{Selection, State};
use egui::{pos2, vec2, Align2, Color32, CornerRadius, FontId, Pos2, Rect, Sense, Shape, Stroke, StrokeKind, Ui, Vec2};
use nerl_model::{defs, EntityKind};
use nerl_theme::paint::{self, Capsule, Dash, Edge};
use nerl_theme::palette::alpha;
use nerl_theme::widgets::spaced;
use nerl_theme::{anim, fonts, icons, palette, Colors, ThemeMode};

enum Drag {
    Entity { name: String, grab: Vec2 },
    Device { idx: usize, last: Pos2 },
    Worker { name: String },
    Link { from: String },
    Pan,
}

pub struct Canvas {
    pub pan: Vec2,
    pub zoom: f32,
    drag: Option<Drag>,
    pub link_mode: bool,
    link_from: Option<String>,
    pub fit_request: bool,
    pub show_sync: bool,
    pub show_hulls: bool,
    legend_open: bool,
}

impl Default for Canvas {
    fn default() -> Self {
        Canvas {
            pan: vec2(20.0, 20.0),
            zoom: 1.0,
            drag: None,
            link_mode: false,
            link_from: None,
            fit_request: true,
            show_sync: true,
            show_hulls: true,
            legend_open: false,
        }
    }
}

/// Monotone-chain convex hull.
fn convex_hull(mut pts: Vec<Pos2>) -> Vec<Pos2> {
    pts.sort_by(|a, b| a.x.total_cmp(&b.x).then(a.y.total_cmp(&b.y)));
    pts.dedup();
    if pts.len() < 3 {
        return pts;
    }
    let cross = |o: Pos2, a: Pos2, b: Pos2| (a.x - o.x) * (b.y - o.y) - (a.y - o.y) * (b.x - o.x);
    let mut lower: Vec<Pos2> = Vec::new();
    for p in &pts {
        while lower.len() >= 2 && cross(lower[lower.len() - 2], lower[lower.len() - 1], *p) <= 0.0 {
            lower.pop();
        }
        lower.push(*p);
    }
    let mut upper: Vec<Pos2> = Vec::new();
    for p in pts.iter().rev() {
        while upper.len() >= 2 && cross(upper[upper.len() - 2], upper[upper.len() - 1], *p) <= 0.0 {
            upper.pop();
        }
        upper.push(*p);
    }
    lower.pop();
    upper.pop();
    lower.extend(upper);
    lower
}

fn seg_dist(p: Pos2, a: Pos2, b: Pos2) -> f32 {
    let ab = b - a;
    let t = ((p - a).dot(ab) / ab.length_sq().max(1e-6)).clamp(0.0, 1.0);
    (a + ab * t - p).length()
}

/// The ellipse part of a node rect (clients carry worker pills below).
/// Text of a collaboration's name pill.
fn collab_label(cl: &nerl_model::Collaboration) -> String {
    format!("{} {} · {}", icons::HANDSHAKE, cl.name, cl.paradigm)
}

/// Where the ray from `r`'s centre toward `toward` leaves `r`.
fn rect_boundary(r: Rect, toward: Pos2) -> Pos2 {
    let c = r.center();
    let d = toward - c;
    if d.length_sq() < 1e-6 {
        return c;
    }
    let tx = if d.x.abs() > 1e-6 { (r.width() / 2.0) / d.x.abs() } else { f32::INFINITY };
    let ty = if d.y.abs() > 1e-6 { (r.height() / 2.0) / d.y.abs() } else { f32::INFINITY };
    c + d * tx.min(ty).min(1.0)
}

fn ellipse_of(r: Rect) -> Rect {
    Rect::from_min_size(r.min, vec2(r.width(), model::NODE_H))
}

fn in_ellipse(r: Rect, p: Pos2) -> bool {
    let c = r.center();
    let (rx, ry) = (r.width() / 2.0, r.height() / 2.0);
    ((p.x - c.x) / rx).powi(2) + ((p.y - c.y) / ry).powi(2) <= 1.0
}

impl Canvas {
    fn to_screen(&self, origin: Pos2, p: Pos2) -> Pos2 {
        origin + self.pan + p.to_vec2() * self.zoom
    }

    fn to_world(&self, origin: Pos2, p: Pos2) -> Pos2 {
        ((p - origin - self.pan) / self.zoom).to_pos2()
    }

    fn rect_screen(&self, origin: Pos2, r: Rect) -> Rect {
        Rect::from_min_max(self.to_screen(origin, r.min), self.to_screen(origin, r.max))
    }

    pub fn fit(&mut self, view: Rect, bounds: Rect) {
        let b = bounds.expand(60.0);
        self.zoom = (view.width() / b.width()).min(view.height() / b.height()).clamp(0.25, 1.4);
        self.pan = view.size() / 2.0 - b.center().to_vec2() * self.zoom;
    }

    pub fn ui(&mut self, ui: &mut Ui, st: &mut State, mode: ThemeMode) {
        let c = nerl_theme::colors(mode);
        let dark = mode.is_dark();
        let rect = ui.available_rect_before_wrap();
        let resp = ui.allocate_rect(rect, Sense::click_and_drag());
        let origin = rect.min;
        let painter = ui.painter_at(rect);
        let Some(dc) = st.project.dc.clone() else { return };

        if !model::fully_placed(&dc, &st.layout) {
            if st.layout.positions.is_empty() {
                layout::arrange_by_device(&dc, &mut st.layout);
                self.fit_request = true;
            } else {
                layout::place_missing(&dc, &mut st.layout);
            }
        }
        let dragged_entity = match &self.drag {
            Some(Drag::Entity { name, .. }) => Some(name.clone()),
            _ => None,
        };
        let scene = model::build(&dc, &st.layout, dragged_entity.as_deref());
        if self.fit_request {
            self.fit(rect, scene.bounds());
            self.fit_request = false;
        }

        // ---------- input ----------
        let pointer = ui.ctx().pointer_hover_pos().filter(|p| rect.contains(*p));
        let world_ptr = pointer.map(|p| self.to_world(origin, p));
        if resp.hovered() {
            let (scroll, zoom_delta, shift) = ui.input(|i| (i.smooth_scroll_delta, i.zoom_delta(), i.modifiers.shift));
            let factor = zoom_delta * (1.0 + scroll.y * 0.0015);
            if (factor - 1.0).abs() > 1e-4 {
                if let Some(p) = pointer {
                    let before = self.to_world(origin, p);
                    self.zoom = (self.zoom * factor).clamp(0.2, 2.5);
                    self.pan = p - origin - before.to_vec2() * self.zoom;
                }
            }
            if shift && scroll.x.abs() > 0.0 {
                self.pan.x += scroll.x;
            }
        }
        let hit_chip = |w: Pos2| scene.chips.iter().rev().find(|(_, _, r)| r.contains(w)).map(|(c, wk, _)| (c.clone(), wk.clone()));
        let hit_node =
            |w: Pos2| scene.nodes.iter().rev().find(|(_, r)| in_ellipse(ellipse_of(*r), w) || r.contains(w)).map(|(n, _)| n.clone());
        let hit_device_header =
            |w: Pos2| scene.devices.iter().position(|r| Rect::from_min_size(r.min, vec2(r.width(), DEVICE_HEADER)).contains(w));
        let hit_device = |w: Pos2| scene.devices.iter().rposition(|r| r.contains(w));
        let conn = st.project.conn.clone().unwrap_or_default();
        let edges = conn.edges();
        let zoom = self.zoom;
        // links that name apiServer attach to the main server's API pill
        let shape_of = |n: &str| -> Option<Rect> {
            if n == defs::API_SERVER {
                scene.api
            } else {
                scene.node(n).map(ellipse_of)
            }
        };
        let link_points = |a: &str, b: &str| -> Option<(Pos2, Pos2)> {
            let (ra, rb) = (shape_of(a)?, shape_of(b)?);
            Some((paint::ellipse_boundary(ra, rb.center()), paint::ellipse_boundary(rb, ra.center())))
        };
        let hit_api = |w: Pos2| scene.api.is_some_and(|r| r.contains(w));
        let hit_link = |w: Pos2| {
            edges.iter().find(|(a, b)| match link_points(a, b) {
                Some((pa, pb)) => paint::sample(paint::curve(pa, pb), 16).windows(2).any(|s| seg_dist(w, s[0], s[1]) < 7.0 / zoom),
                None => false,
            })
        };
        let hull_labels: Vec<(usize, Rect)> = self.collab_labels(&painter, &dc, &scene);
        let hit_hull_label = |w: Pos2| hull_labels.iter().find(|(_, r)| r.contains(w)).map(|(i, _)| *i);

        if resp.drag_started() {
            if let Some(w) = world_ptr {
                let shift = ui.input(|i| i.modifiers.shift);
                let middle = ui.input(|i| i.pointer.middle_down());
                self.drag = if middle {
                    Some(Drag::Pan)
                } else if let Some((_, wk)) = hit_chip(w).filter(|_| !shift && !self.link_mode) {
                    Some(Drag::Worker { name: wk })
                } else if let Some(n) = hit_node(w) {
                    let r = scene.node(&n).unwrap_or(Rect::NOTHING);
                    let er = ellipse_of(r);
                    let on_handle = (w - pos2(er.max.x, er.center().y)).length() < 10.0 / self.zoom;
                    if shift || self.link_mode || on_handle {
                        Some(Drag::Link { from: n })
                    } else {
                        Some(Drag::Entity { grab: w - r.min, name: n })
                    }
                } else if let Some(d) = hit_device_header(w) {
                    Some(Drag::Device { idx: d, last: w })
                } else {
                    Some(Drag::Pan)
                };
            }
        }
        if resp.dragged() {
            match &mut self.drag {
                Some(Drag::Pan) => self.pan += resp.drag_delta(),
                Some(Drag::Entity { name, grab }) => {
                    if let Some(w) = world_ptr {
                        st.layout.set(LayoutStore::entity_key(name), w - *grab);
                    }
                }
                Some(Drag::Device { idx, last }) => {
                    if let Some(w) = world_ptr {
                        let delta = w - *last;
                        *last = w;
                        if let Some(d) = dc.devices.get(*idx) {
                            for e in &d.entities {
                                let k = LayoutStore::entity_key(e);
                                if let Some(p) = st.layout.get(&k) {
                                    st.layout.set(k, p + delta);
                                }
                            }
                            let k = LayoutStore::device_key(&d.name);
                            let p = st.layout.get(&k).unwrap_or(scene.devices[*idx].min);
                            st.layout.set(k, p + delta);
                        }
                    }
                }
                _ => {}
            }
        }
        if resp.drag_stopped() {
            match self.drag.take() {
                Some(Drag::Entity { name, .. }) => {
                    if let Some(r) = scene.node(&name) {
                        let center = ellipse_of(r).center();
                        let target = scene.devices.iter().rposition(|d| d.contains(center));
                        let cur = dc.device_of(&name);
                        if target != cur {
                            if let Some(dcm) = st.project.dc.as_mut() {
                                match target {
                                    Some(t) => {
                                        dcm.assign_entity(&name, t);
                                        let what = if name == defs::MAIN_SERVER { "The main server and its API endpoint" } else { &name };
                                        st.toasts.info(format!("{what} moved to {}", dcm.devices[t].name));
                                    }
                                    None => {
                                        dcm.unassign_entity(&name);
                                        let what = if name == defs::MAIN_SERVER { "The main server and its API endpoint" } else { &name };
                                        st.toasts.warn(format!("{what}: no longer placed on a device"));
                                    }
                                }
                            }
                        }
                    }
                }
                Some(Drag::Worker { name }) => {
                    if let Some(w) = world_ptr {
                        if let Some(target) = hit_node(w).filter(|n| dc.entity_kind(n) == Some(EntityKind::Client)) {
                            if dc.owner_client(&name).map(|i| dc.clients[i].name.clone()) != Some(target.clone()) {
                                if let Some(dcm) = st.project.dc.as_mut() {
                                    let ti = dcm.clients.iter().position(|c| c.name == target).expect("client");
                                    dcm.assign_worker(&name, ti);
                                    st.toasts.info(format!("{name} is now hosted by {target}"));
                                }
                            }
                        }
                        st.selection = Selection::Worker(name);
                    }
                }
                Some(Drag::Link { from }) => {
                    if let Some(to) = world_ptr.and_then(hit_node) {
                        self.connect(st, &from, &to);
                    }
                }
                _ => {}
            }
        }
        if resp.clicked() {
            if let Some(w) = world_ptr {
                let node = hit_node(w);
                if self.link_mode {
                    if let Some(n) = node {
                        match self.link_from.take() {
                            None => self.link_from = Some(n),
                            Some(from) => self.connect(st, &from, &n),
                        }
                    } else {
                        self.link_from = None;
                    }
                } else if let Some(ci) = hit_hull_label(w) {
                    st.selection = Selection::Collab(ci);
                } else if let Some((_, wk)) = hit_chip(w) {
                    st.selection = Selection::Worker(wk);
                } else if hit_api(w) {
                    st.selection = Selection::Entity(defs::API_SERVER.to_string());
                } else if let Some(n) = node {
                    st.selection = Selection::Entity(n);
                } else if let Some((a, b)) = hit_link(w) {
                    st.selection = Selection::Link(a.clone(), b.clone());
                } else if let Some(d) = hit_device(w) {
                    st.selection = Selection::Device(d);
                } else {
                    st.selection = Selection::None;
                }
            }
        }
        if resp.double_clicked() {
            if let Some((_, wk)) = world_ptr.and_then(hit_chip) {
                st.model_target = Some(crate::state::ModelTarget::Dc(wk));
                st.view = crate::state::View::Workers;
            }
        }
        if resp.hovered() && !ui.ctx().egui_wants_keyboard_input() {
            self.keys(ui, st);
        }
        let hovered_node = world_ptr.and_then(hit_node);
        let hovered_api = world_ptr.is_some_and(hit_api);
        let hovered_chip = world_ptr.and_then(hit_chip).map(|(_, w)| w);

        // ---------- drawing ----------
        paint::space_background(&painter, rect, &c, self.pan, self.zoom, dark);
        let unreachable = conn.runtime_disconnected(&dc);
        for (i, r) in scene.devices.iter().enumerate() {
            self.draw_device(&painter, origin, &dc, i, *r, &c, dark, st);
        }
        if self.show_hulls {
            self.draw_hulls(&painter, origin, &dc, &scene, st);
        }
        // router links: Bézier curves with flowing data particles
        let freq: f32 = dc.settings.frequency.parse().unwrap_or(50.0);
        let period = (6.0 / (freq / 25.0).max(0.2)).clamp(0.8, 8.0) as f64;
        let ph = anim::phase(ui.ctx(), period);
        let routes_on = st.routes_to.is_some();
        for (a, b) in &edges {
            if let Some((pa, pb)) = link_points(a, b) {
                let (sa, sb) = (self.to_screen(origin, pa), self.to_screen(origin, pb));
                let selected =
                    st.selection == Selection::Link(a.clone(), b.clone()) || st.selection == Selection::Link(b.clone(), a.clone());
                let col = if selected {
                    c.glow
                } else if routes_on {
                    alpha(palette::CYAN, if dark { 55 } else { 80 })
                } else {
                    alpha(palette::CYAN, if dark { 150 } else { 190 })
                };
                paint::edge(
                    &painter,
                    paint::curve(sa, sb),
                    &Edge {
                        color: col,
                        width: (if selected { 2.4 } else { 1.6 }) * self.zoom.max(0.6),
                        dash: Dash::Solid,
                        arrow: false,
                        flow: (!routes_on).then_some((ph, 2)),
                        bidirectional: true,
                        glow: !routes_on,
                    },
                );
            }
        }
        // routes overlay: next hops towards one destination
        let routes = match st.routes_to.clone() {
            Some(d) => st.routing().map(|r| (d, r)), // computed only while the overlay is on
            None => None,
        };
        if let Some((dest, r)) = &routes {
            let rph = anim::phase(ui.ctx(), 1.6);
            let off = 3.5 * self.zoom.max(0.6);
            let draw = |from: &str, to: &str, dash: Dash, color: Color32, width: f32, flow: bool, lane: f32| {
                if let Some((pa, pb)) = link_points(from, to) {
                    let (sa, sb) = (self.to_screen(origin, pa), self.to_screen(origin, pb));
                    // shifted to the right of the travel direction: both directions stay visible
                    let d = (sb - sa).normalized();
                    let n = vec2(-d.y, d.x) * off * lane;
                    let cp = paint::curve(sa, sb).map(|p| p + n);
                    paint::edge(
                        &painter,
                        cp,
                        &Edge {
                            color,
                            width,
                            dash,
                            arrow: true,
                            flow: flow.then_some((rph, 1)),
                            bidirectional: false,
                            glow: dash == Dash::Solid,
                        },
                    );
                }
            };
            let w = 2.2 * self.zoom.max(0.6);
            for v in &r.vertices {
                if v == dest {
                    continue;
                }
                let hop = r.next_hop(v, dest);
                let mut dashed: Vec<&str> = Vec::new();
                if r.policy(v) == nerl_model::routing::POLICY_ECMP {
                    for cand in r.candidates_of(v, dest).iter().filter(|c| Some(c.as_str()) != hop) {
                        draw(v, cand, Dash::Dashed, alpha(palette::INFO, 230), w * 0.8, false, 1.0);
                        dashed.push(cand);
                    }
                }
                if let Some((via, _)) = r.alternate(v, dest) {
                    // an alternate that is also a dashed candidate gets its own lane
                    let lane = if dashed.contains(&via.as_str()) { 2.6 } else { 1.0 };
                    draw(v, via, Dash::Dotted, alpha(palette::AMBER, 240), w, false, lane);
                }
                if let Some(h) = hop {
                    draw(v, h, Dash::Solid, palette::SUCCESS, w, true, 1.0);
                }
            }
        }
        if self.show_sync {
            let sph = anim::phase(ui.ctx(), 2.2);
            for cl in &dc.collaborations {
                let col = paradigm_color(&cl.paradigm);
                for (a, b) in cl.sync_edges() {
                    if let (Some(ra), Some(rb)) = (scene.chip(&a), scene.chip(&b)) {
                        // from chip edge to chip edge: the line never crosses the chip labels
                        let (pa, pb) = (
                            self.to_screen(origin, rect_boundary(rb, ra.center())),
                            self.to_screen(origin, rect_boundary(ra, rb.center())),
                        );
                        paint::edge(
                            &painter,
                            paint::curve(pa, pb),
                            &Edge {
                                color: alpha(col, 210),
                                width: 1.6 * self.zoom.max(0.6),
                                dash: Dash::Dotted,
                                arrow: true,
                                flow: Some((sph, 1)),
                                bidirectional: false,
                                glow: false,
                            },
                        );
                    }
                }
            }
        }
        let pulse = anim::pulse(ui.ctx(), 2.6);
        for (name, r) in &scene.nodes {
            let id = ui.scope_id().with(("node", name));
            let hover = anim::hover(ui.ctx(), id, hovered_node.as_deref() == Some(name.as_str()));
            self.draw_node(
                &painter,
                origin,
                &dc,
                name,
                *r,
                &c,
                dark,
                st,
                hover,
                pulse,
                unreachable.contains(name),
                hovered_chip.as_deref(),
                hovered_api,
                pointer,
            );
        }
        if let Some((dest, r)) = &routes {
            if let Some(er) = shape_of(dest) {
                let er = self.rect_screen(origin, er);
                let ring = er.expand(5.0 * self.zoom.max(0.6));
                paint::ellipse_stroke(&painter, ring, Stroke::new(2.0, palette::SUCCESS));
                paint::glow_ellipse(&painter, ring, palette::SUCCESS, 0.5);
            }
            let top = if self.link_mode { 58.0 } else { 22.0 };
            self.routes_banner(&painter, rect, top, dest, r, &c, dark);
        }
        // in-progress links
        let preview = |from: &str, p: Pos2| {
            if let Some(r) = scene.node(from) {
                let a = self.to_screen(origin, paint::ellipse_boundary(ellipse_of(r), self.to_world(origin, p)));
                paint::edge(
                    &painter,
                    paint::curve(a, p),
                    &Edge { color: c.glow, width: 2.0, dash: Dash::Dashed, arrow: true, flow: None, bidirectional: false, glow: true },
                );
            }
        };
        if let (Some(Drag::Link { from }), Some(p)) = (&self.drag, pointer) {
            preview(from, p);
        }
        if let (Some(from), Some(p)) = (&self.link_from, pointer) {
            preview(from, p);
        }
        if let (Some(Drag::Worker { name }), Some(p)) = (&self.drag, pointer) {
            let (_, col) = worker_role(&dc, name);
            let r = Rect::from_center_size(p, vec2(130.0, 24.0));
            painter.rect(r, CornerRadius::same(12), alpha(col, 90), Stroke::new(1.5, col), StrokeKind::Outside);
            painter.text(r.center(), Align2::CENTER_CENTER, format!("{} {name}", icons::BRAIN), FontId::proportional(12.0), palette::WHITE);
        }
        if st.settings.show_legend {
            self.legend(ui, &painter, rect, &c, dark);
        }
        // the minimap only when part of the cluster is out of view (never
        // over a fitted cluster), and only when there is room beside the legend
        let view_world = Rect::from_min_max(self.to_world(origin, rect.min), self.to_world(origin, rect.max));
        if st.settings.show_minimap && rect.width() >= 460.0 && !view_world.contains_rect(scene.bounds().expand(8.0)) {
            self.minimap(ui, &painter, rect, &scene, &dc, &c, dark);
        }
        // full names on hover (canvas text is elided to its shape)
        if self.drag.is_none() {
            if let Some(w) = &hovered_chip {
                resp.clone().on_hover_text_at_pointer(format!("{} {w}", icons::BRAIN));
            } else if let Some(n) = &hovered_node {
                let port = dc.entity_port(n).unwrap_or_default();
                let kind = dc.entity_kind(n).map(|k| k.label()).unwrap_or_default();
                resp.clone().on_hover_text_at_pointer(format!("{n}\n:{port} · {kind}"));
            } else if let Some(i) = world_ptr.and_then(hit_hull_label) {
                if let Some(cl) = dc.collaborations.get(i) {
                    resp.clone().on_hover_text_at_pointer(collab_label(cl));
                }
            } else if let Some(i) = world_ptr.and_then(hit_device_header) {
                if let Some(d) = dc.devices.get(i) {
                    let presence = st.discovery.presence(&d.ipv4).describe();
                    let text = if presence.is_empty() {
                        format!("{} · {}", d.name, d.ipv4)
                    } else {
                        format!("{} · {}\n{presence}", d.name, d.ipv4)
                    };
                    resp.clone().on_hover_text_at_pointer(text);
                }
            }
        }
        if self.link_mode {
            let t = Rect::from_center_size(rect.center_top() + vec2(0.0, 22.0), vec2(470.0, 28.0));
            paint::glass(&painter, t, 14.0, &c, dark);
            painter.text(
                t.center(),
                Align2::CENTER_CENTER,
                format!("{}  LINK MODE — click two entities (one must be a router) · Esc to exit", icons::LINK),
                FontId::proportional(12.0),
                c.glow,
            );
        }
        if resp.hovered() || self.drag.is_some() || !dc.collaborations.is_empty() || !edges.is_empty() {
            anim::keep_alive(ui.ctx());
        }
    }

    /// Legend of the routes overlay, centred at the top of the canvas.
    #[allow(clippy::too_many_arguments)]
    fn routes_banner(
        &self,
        painter: &egui::Painter,
        rect: Rect,
        top: f32,
        dest: &str,
        r: &nerl_model::routing::Routing,
        c: &Colors,
        dark: bool,
    ) {
        let font = FontId::proportional(12.0);
        let max_w = (rect.width() - 48.0).max(80.0);
        let head = if r.ok {
            format!("{}  Routes to {dest}", icons::PATH)
        } else {
            format!(
                "{}  Routes to {dest} (the routing configuration has {})",
                icons::WARNING,
                nerl_theme::text::plural(r.errors.len(), "error")
            )
        };
        let items: [(&str, Dash, Color32); 3] = [
            ("next hop", Dash::Solid, palette::SUCCESS),
            ("equal-cost candidate", Dash::Dashed, palette::INFO),
            ("failover alternate", Dash::Dotted, palette::AMBER),
        ];
        let ink = |col: Color32| palette::ink(if dark { ThemeMode::Dark } else { ThemeMode::Light }, col);
        let head_g = nerl_theme::text::fit_galley(painter, &head, font.clone(), if r.ok { c.text } else { ink(palette::WARNING) }, max_w);
        let sample_w = 22.0;
        let gap = 14.0;
        let item_g: Vec<_> = items
            .iter()
            .map(|(t, _, col)| nerl_theme::text::fit_galley(painter, t, FontId::proportional(11.0), ink(*col), max_w))
            .collect();
        let items_w: f32 = item_g.iter().map(|g| g.width() + sample_w + 6.0).sum::<f32>() + gap * (items.len() as f32 - 1.0);
        // one row when it fits, the legend on a second row otherwise
        let one_row = head_g.width() + gap * 2.0 + items_w <= max_w;
        let inner_w = if one_row { head_g.width() + gap * 2.0 + items_w } else { head_g.width().max(items_w.min(max_w)) };
        let h = if one_row { 28.0 } else { 46.0 };
        let banner = Rect::from_center_size(rect.center_top() + vec2(0.0, top + h / 2.0 - 14.0), vec2(inner_w + 28.0, h));
        paint::glass(painter, banner, 14.0, c, dark);
        let mut x = banner.min.x + 14.0;
        let row1 = if one_row { banner.center().y } else { banner.min.y + 14.0 };
        painter.galley(pos2(x, row1 - head_g.size().y / 2.0), head_g.galley.clone(), c.text);
        let (mut lx, ly) = if one_row {
            x += head_g.width() + gap * 2.0;
            (x, row1)
        } else {
            (banner.min.x + 14.0, banner.max.y - 14.0)
        };
        for ((_, dash, col), g) in items.iter().zip(&item_g) {
            if lx + sample_w + 6.0 + g.width() > banner.max.x - 10.0 {
                break; // no room left (very narrow canvas)
            }
            let (a, b) = (pos2(lx, ly), pos2(lx + sample_w, ly));
            match dash {
                Dash::Solid => {
                    painter.line_segment([a, b], Stroke::new(2.2, *col));
                }
                Dash::Dashed => {
                    painter.extend(Shape::dashed_line(&[a, b], Stroke::new(1.8, *col), 5.0, 3.0));
                }
                Dash::Dotted => {
                    painter.extend(Shape::dotted_line(&[a, b], *col, 5.0, 1.6));
                }
            }
            lx += sample_w + 6.0;
            painter.galley(pos2(lx, ly - g.size().y / 2.0), g.galley.clone(), ink(*col));
            lx += g.width() + gap;
        }
    }

    fn connect(&mut self, st: &mut State, a: &str, b: &str) {
        if a == b {
            return;
        }
        let routers: Vec<String> = st.project.dc.as_ref().map(|d| d.routers.iter().map(|r| r.name.clone()).collect()).unwrap_or_default();
        let cm = st.project.conn.get_or_insert_with(Default::default);
        match cm.connect(a, b, |n| routers.iter().any(|r| r == n)) {
            Ok(()) => {
                st.selection = Selection::Link(a.to_string(), b.to_string());
                st.toasts.success(format!("Linked {a} \u{E0A0} {b}"));
            }
            Err(e) => st.toasts.error(e),
        }
    }

    fn keys(&mut self, ui: &mut Ui, st: &mut State) {
        let (del, l, f, esc) = ui.input(|i| {
            (
                i.key_pressed(egui::Key::Delete) || i.key_pressed(egui::Key::Backspace),
                i.key_pressed(egui::Key::L) && i.modifiers.is_none(),
                i.key_pressed(egui::Key::F) && i.modifiers.is_none(),
                i.key_pressed(egui::Key::Escape),
            )
        });
        if l {
            self.link_mode = !self.link_mode;
            self.link_from = None;
        }
        if f {
            self.fit_request = true;
        }
        if esc {
            if self.link_mode || self.link_from.is_some() || st.routes_to.is_none() {
                self.link_mode = false;
                self.link_from = None;
                st.selection = Selection::None;
            } else {
                st.routes_to = None; // first Esc closes the routes overlay
            }
        }
        if del {
            delete_selection(st);
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn draw_device(
        &self,
        painter: &egui::Painter,
        origin: Pos2,
        dc: &nerl_model::DistributedConfig,
        i: usize,
        r: Rect,
        c: &Colors,
        dark: bool,
        st: &State,
    ) {
        let d = &dc.devices[i];
        let z = self.zoom;
        let sr = self.rect_screen(origin, r);
        let radius = (22.0 * z).clamp(6.0, 40.0);
        let selected = st.selection == Selection::Device(i);
        let drop_target = matches!(&self.drag, Some(Drag::Entity { name, .. }) if dc.device_of(name) != Some(i) && st.layout.get(&LayoutStore::entity_key(name)).is_some_and(|p| r.contains(p + vec2(model::NODE_W / 2.0, model::NODE_H / 2.0))));
        paint::glass(painter, sr, radius, c, dark);
        if selected || drop_target {
            paint::glow_rect(painter, sr, radius, if drop_target { palette::SUCCESS } else { c.glow }, 0.9);
        }
        paint::hud_brackets(painter, sr.shrink(6.0 * z), alpha(palette::role::DEVICE, 150), 12.0 * z);
        let hdr_y = sr.min.y + DEVICE_HEADER * z * 0.55;
        let placeholder = nerl_model::validate::is_placeholder_ip(&d.ipv4);
        let ok = nerl_model::validate::valid_ipv4(&d.ipv4) || placeholder;
        let fs = 11.5 * z;
        // after a discovery: online / busy / offline; else whether the address is valid
        let dot = match st.discovery.presence(&d.ipv4).color() {
            Some(col) if ok => col,
            _ if ok => palette::SUCCESS,
            _ => palette::ERROR,
        };
        painter.circle_filled(pos2(sr.min.x + 18.0 * z, hdr_y), 6.0 * z, alpha(dot, 50));
        painter.circle_filled(pos2(sr.min.x + 18.0 * z, hdr_y), 3.0 * z, dot);
        if fs >= paint::MIN_CANVAS_FONT {
            // name and IP share the header width: the IP keeps its room, the name is elided
            let ip_col = if placeholder {
                palette::WARNING
            } else if ok {
                palette::CYAN
            } else {
                palette::ERROR
            };
            let ip_col = palette::ink(if dark { ThemeMode::Dark } else { ThemeMode::Light }, ip_col);
            let ip = painter.layout_no_wrap(d.ipv4.clone(), FontId::monospace(10.5 * z), ip_col);
            let x0 = sr.min.x + 30.0 * z;
            let room = (sr.max.x - 16.0 * z - x0 - ip.size().x - 12.0 * z).max(0.0);
            let (title, _) = nerl_theme::text::fit_text(
                painter,
                pos2(x0, hdr_y),
                Align2::LEFT_CENTER,
                &format!("{}  {}", nerl_theme::Role::Device.icon(), spaced(&d.name.to_uppercase())),
                FontId::new(fs, fonts::heading_family()),
                c.text_weak,
                room,
            );
            painter.galley(pos2(title.max.x + 12.0 * z, hdr_y - ip.size().y / 2.0), ip, ip_col);
        }
        painter.hline((sr.min.x + 14.0 * z)..=(sr.max.x - 14.0 * z), sr.min.y + DEVICE_HEADER * z, Stroke::new(1.0, c.hairline));
        // a file that put the main server's API endpoint here, away from the main server
        if dc.api_split() && dc.api_device() == Some(i) {
            let p = pos2(sr.center().x, sr.max.y - 18.0 * z);
            painter.text(
                p,
                Align2::CENTER_CENTER,
                format!("{} hosts the main server's API endpoint", icons::WARNING),
                FontId::proportional((10.0 * z).max(5.0)),
                palette::WARNING,
            );
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn draw_node(
        &self,
        painter: &egui::Painter,
        origin: Pos2,
        dc: &nerl_model::DistributedConfig,
        name: &str,
        r: Rect,
        c: &Colors,
        dark: bool,
        st: &State,
        hover: f32,
        pulse: f32,
        unreachable: bool,
        hovered_chip: Option<&str>,
        hovered_api: bool,
        pointer: Option<Pos2>,
    ) {
        let Some(kind) = dc.entity_kind(name) else { return };
        let z = self.zoom;
        let er = self.rect_screen(origin, ellipse_of(r));
        let col = kind_color(kind);
        let api_selected = kind == EntityKind::MainServer && st.selection == Selection::Entity(defs::API_SERVER.to_string());
        let selected = st.selection == Selection::Entity(name.to_string()) || self.link_from.as_deref() == Some(name) || api_selected;
        let unplaced = dc.device_of(name).is_none();
        // worker pills hang below the client capsule
        if let Some(cl) = dc.clients.iter().find(|x| x.name == name) {
            let mode = if dark { ThemeMode::Dark } else { ThemeMode::Light };
            let chip_rect = |i: usize| {
                self.rect_screen(
                    origin,
                    Rect::from_min_size(
                        r.min + vec2(16.0, model::NODE_H + 6.0 + i as f32 * model::CHIP_H),
                        vec2(model::NODE_W - 32.0, model::CHIP_H - 5.0),
                    ),
                )
            };
            // one stem behind all the (opaque) chips
            if !cl.workers.is_empty() {
                let last = chip_rect(cl.workers.len() - 1);
                painter
                    .line_segment([pos2(er.center().x, er.max.y - 2.0), pos2(er.center().x, last.min.y)], Stroke::new(1.0, alpha(col, 70)));
            }
            for (i, w) in cl.workers.iter().enumerate() {
                let scr = chip_rect(i);
                let (role, rc) = worker_role(dc, w);
                let sel = st.selection == Selection::Worker(w.clone());
                let hov = hovered_chip == Some(w.as_str());
                let rr = CornerRadius::same((scr.height() / 2.0) as u8);
                if sel || hov {
                    paint::glow_rect(painter, scr, scr.height() / 2.0, if sel { c.glow } else { rc }, if sel { 1.0 } else { 0.5 });
                }
                // opaque base so links and hulls behind never show through the text
                painter.rect_filled(scr, rr, if dark { c.panel } else { palette::WHITE });
                painter.rect_filled(scr, rr, alpha(rc, if dark { 30 } else { 34 }));
                painter.rect_stroke(scr, rr, Stroke::new(1.0, if sel { c.glow } else { alpha(rc, 170) }), StrokeKind::Inside);
                let fs = 11.0 * z;
                if fs < paint::MIN_CANVAS_FONT {
                    continue;
                }
                let short_role: String = role.split(" · ").next().unwrap_or("").to_string();
                let role_col = palette::ink(mode, rc);
                let rg = painter.layout_no_wrap(short_role, FontId::proportional(9.0 * z), role_col);
                let role_w = if 9.0 * z >= paint::MIN_CANVAS_FONT { rg.size().x } else { 0.0 };
                if role_w > 0.0 {
                    painter.galley(pos2(scr.max.x - 10.0 * z - role_w, scr.center().y - rg.size().y / 2.0), rg, role_col);
                }
                nerl_theme::text::fit_text(
                    painter,
                    scr.left_center() + vec2(10.0 * z, 0.0),
                    Align2::LEFT_CENTER,
                    &format!("{} {w}", icons::BRAIN),
                    FontId::proportional(fs),
                    c.text,
                    scr.width() - 20.0 * z - role_w - if role_w > 0.0 { 8.0 * z } else { 0.0 },
                );
            }
        }
        let port = dc.entity_port(name).unwrap_or_default();
        let subtitle = format!(":{port} · {}{}", kind.label(), if unplaced { " · unplaced" } else { "" });
        let status = if unplaced || unreachable { Some(palette::ERROR) } else { Some(palette::SUCCESS) };
        let active = matches!(kind, EntityKind::Source | EntityKind::MainServer);
        paint::capsule(
            painter,
            er,
            c,
            dark,
            &Capsule {
                role: col,
                icon: kind_icon(kind),
                title: name,
                subtitle: &subtitle,
                hover,
                selected,
                pulse: active.then_some(pulse),
                status,
                progress: None,
                dashed: unplaced,
                zoom: z,
                lod_scale: 1.0,
            },
        );
        // the API endpoint is part of the main server: a pill docked below it
        if kind == EntityKind::MainServer {
            let split = dc.api_split();
            let note = match (split, dc.api_device()) {
                (true, Some(d)) => Some(format!("{} on {}", icons::WARNING, dc.devices[d].name)),
                (true, None) => Some(format!("{} unplaced", icons::WARNING)),
                _ => None,
            };
            let port = dc.api_endpoint().port.clone();
            paint::api_port(
                painter,
                er,
                self.rect_screen(origin, model::api_rect(r, split)),
                c,
                dark,
                &paint::ApiPort { port: &port, note: note.as_deref(), warn: split, hover: hovered_api, selected: api_selected, zoom: z },
            );
        }
        // link anchor on the perimeter
        if pointer.is_some_and(|p| er.expand(10.0).contains(p)) {
            let a = pos2(er.max.x, er.center().y);
            painter.circle(a, 5.5 * z.max(0.7), c.panel, Stroke::new(1.5, c.glow));
        }
    }

    /// Clickable name pills of collaboration hulls (world coordinates).
    fn collab_labels(&self, painter: &egui::Painter, dc: &nerl_model::DistributedConfig, scene: &Scene) -> Vec<(usize, Rect)> {
        dc.collaborations
            .iter()
            .enumerate()
            .filter_map(|(i, cl)| {
                let rects: Vec<Rect> = cl.members().iter().filter_map(|m| scene.chip(m)).collect();
                let bottom = rects.iter().map(|r| r.max.y).fold(f32::NEG_INFINITY, f32::max);
                let left = rects.iter().map(|r| r.min.x).fold(f32::INFINITY, f32::min);
                // sized from the label at zoom 1 (world units), elided past the maximum
                let w = painter.layout_no_wrap(collab_label(cl), FontId::proportional(11.0), Color32::WHITE).size().x + 22.0;
                (!rects.is_empty())
                    .then(|| (i, Rect::from_min_size(pos2(left - 4.0, bottom + 14.0 + i as f32 * 26.0), vec2(w.clamp(110.0, 300.0), 22.0))))
            })
            .collect()
    }

    fn draw_hulls(&self, painter: &egui::Painter, origin: Pos2, dc: &nerl_model::DistributedConfig, scene: &Scene, st: &State) {
        let labels = self.collab_labels(painter, dc, scene);
        for (i, cl) in dc.collaborations.iter().enumerate() {
            let col = paradigm_color(&cl.paradigm);
            let mut pts = Vec::new();
            for m in cl.members() {
                if let Some(r) = scene.chip(&m) {
                    let r = r.expand(9.0);
                    pts.extend([r.left_top(), r.right_top(), r.right_bottom(), r.left_bottom()]);
                }
            }
            if pts.is_empty() {
                continue;
            }
            let hull: Vec<Pos2> = convex_hull(pts).into_iter().map(|p| self.to_screen(origin, p)).collect();
            let selected = st.selection == Selection::Collab(i);
            if hull.len() >= 3 {
                painter.add(Shape::convex_polygon(hull.clone(), alpha(col, if selected { 40 } else { 20 }), Stroke::NONE));
                let mut ring = hull.clone();
                ring.push(hull[0]);
                painter.extend(Shape::dashed_line(&ring, Stroke::new(if selected { 2.0 } else { 1.2 }, alpha(col, 200)), 7.0, 5.0));
            }
            if let Some((_, lr)) = labels.iter().find(|(j, _)| *j == i) {
                let sr = self.rect_screen(origin, *lr);
                if selected {
                    paint::glow_rect(painter, sr, sr.height() / 2.0, col, 0.9);
                }
                painter.rect(
                    sr,
                    CornerRadius::same((sr.height() / 2.0) as u8),
                    alpha(col, if selected { 200 } else { 150 }),
                    Stroke::new(1.0, col),
                    StrokeKind::Inside,
                );
                let fs = 11.0 * self.zoom;
                if fs >= paint::MIN_CANVAS_FONT {
                    let fill = alpha(col, if selected { 200 } else { 150 });
                    nerl_theme::text::fit_text(
                        painter,
                        sr.left_center() + vec2(10.0 * self.zoom, 0.0),
                        Align2::LEFT_CENTER,
                        &collab_label(cl),
                        FontId::proportional(fs),
                        palette::on_accent(palette::mix(Color32::BLACK, col, fill.a() as f32 / 255.0)),
                        sr.width() - 16.0 * self.zoom,
                    );
                }
            }
        }
    }

    /// Collapsible legend anchored bottom-left (a pill when collapsed), so it
    /// never covers device containers by default.
    fn legend(&mut self, ui: &mut Ui, painter: &egui::Painter, rect: Rect, c: &Colors, dark: bool) {
        let pill = Rect::from_min_size(rect.left_bottom() + vec2(14.0, -42.0), vec2(112.0, 28.0));
        paint::glass(painter, pill, 14.0, c, dark);
        let arrow = if self.legend_open { icons::CARET_DOWN } else { icons::CARET_UP };
        painter.text(
            pill.center(),
            Align2::CENTER_CENTER,
            format!("{} {}  {arrow}", icons::INFO, spaced("LEGEND")),
            FontId::proportional(10.0),
            c.text_weak,
        );
        if ui.interact(pill, ui.scope_id().with("legend-pill"), Sense::click()).on_hover_text("Show / hide the legend").clicked() {
            self.legend_open = !self.legend_open;
        }
        if !self.legend_open {
            return;
        }
        let items: [(&str, Color32); 9] = [
            ("Main Server", palette::role::MAIN_SERVER),
            ("Main Server API", palette::role::API_SERVER),
            ("Router", palette::role::ROUTER),
            ("Source", palette::role::SOURCE),
            ("Client", palette::role::CLIENT),
            ("Worker", palette::role::WORKER),
            ("FL server / fuser", palette::role::FED_SERVER),
            ("FL client / peer", palette::role::FED_CLIENT),
            ("Aggregator", palette::role::AGGREGATOR),
        ];
        let h = 30.0 + items.len() as f32 * 18.0 + 40.0;
        let r = Rect::from_min_size(pill.left_top() - vec2(0.0, h + 8.0), vec2(162.0, h));
        paint::glass(painter, r, 14.0, c, dark);
        painter.text(r.min + vec2(14.0, 15.0), Align2::LEFT_CENTER, spaced("LEGEND"), FontId::proportional(9.5), c.text_faint);
        for (i, (t, col)) in items.iter().enumerate() {
            let y = r.min.y + 34.0 + i as f32 * 18.0;
            painter.circle_filled(pos2(r.min.x + 19.0, y), 6.0, alpha(*col, 50));
            painter.circle_filled(pos2(r.min.x + 19.0, y), 3.5, *col);
            painter.text(pos2(r.min.x + 32.0, y), Align2::LEFT_CENTER, *t, FontId::proportional(11.0), c.text_weak);
        }
        let y = r.min.y + 34.0 + items.len() as f32 * 18.0 + 4.0;
        painter.line_segment([pos2(r.min.x + 12.0, y), pos2(r.min.x + 28.0, y)], Stroke::new(2.0, palette::CYAN));
        painter.text(pos2(r.min.x + 34.0, y), Align2::LEFT_CENTER, "router link (data)", FontId::proportional(10.5), c.text_weak);
        painter.extend(Shape::dotted_line(&[pos2(r.min.x + 12.0, y + 17.0), pos2(r.min.x + 28.0, y + 17.0)], palette::VIOLET, 4.0, 1.4));
        painter.text(pos2(r.min.x + 34.0, y + 17.0), Align2::LEFT_CENTER, "collaboration sync", FontId::proportional(10.5), c.text_weak);
    }

    #[allow(clippy::too_many_arguments)]
    fn minimap(
        &mut self,
        ui: &mut Ui,
        painter: &egui::Painter,
        rect: Rect,
        scene: &Scene,
        dc: &nerl_model::DistributedConfig,
        c: &Colors,
        dark: bool,
    ) {
        let size = vec2(210.0, 132.0);
        let mr = Rect::from_min_size(rect.max - size - vec2(14.0, 14.0), size);
        let b = scene.bounds().expand(60.0);
        let s = (mr.width() / b.width()).min(mr.height() / b.height());
        let map = |p: Pos2| mr.min + (p - b.min) * s;
        paint::glass(painter, mr, 14.0, c, dark);
        for d in &scene.devices {
            painter.rect_stroke(Rect::from_min_max(map(d.min), map(d.max)), 4, Stroke::new(1.0, c.border), StrokeKind::Inside);
        }
        for (n, r) in &scene.nodes {
            let col = dc.entity_kind(n).map(kind_color).unwrap_or(c.text);
            paint::ellipse_fill(painter, Rect::from_min_max(map(r.min), map(r.min + vec2(r.width(), model::NODE_H))), col);
        }
        let view_world = Rect::from_min_max(self.to_world(rect.min, rect.min), self.to_world(rect.min, rect.max));
        let vr = Rect::from_min_max(map(view_world.min), map(view_world.max)).intersect(mr);
        painter.rect_filled(vr, 3, alpha(c.glow, 18));
        painter.rect_stroke(vr, 3, Stroke::new(1.2, c.glow), StrokeKind::Inside);
        let r = ui.interact(mr, ui.scope_id().with("minimap"), Sense::click_and_drag());
        if r.clicked() || r.dragged() {
            if let Some(p) = r.interact_pointer_pos() {
                let world = b.min + (p - mr.min) / s;
                self.pan = rect.size() / 2.0 - world.to_vec2() * self.zoom;
            }
        }
    }
}

/// Delete whatever is selected (special servers cannot be deleted).
pub fn delete_selection(st: &mut State) {
    match st.selection.clone() {
        Selection::Entity(e) if !defs::RESERVED_NAMES.contains(&e.as_str()) => st.project.remove_entity(&e),
        Selection::Device(i) => {
            if let Some(dc) = st.project.dc.as_mut() {
                if i < dc.devices.len() {
                    dc.devices.remove(i);
                }
            }
        }
        Selection::Worker(w) => {
            if let Some(dc) = st.project.dc.as_mut() {
                dc.remove_worker(&w);
            }
        }
        Selection::Link(a, b) => {
            if let Some(c) = st.project.conn.as_mut() {
                c.disconnect(&a, &b);
            }
        }
        Selection::Collab(i) => {
            if let Some(dc) = st.project.dc.as_mut() {
                if i < dc.collaborations.len() {
                    dc.collaborations.remove(i);
                }
            }
        }
        _ => return,
    }
    st.selection = Selection::None;
}
