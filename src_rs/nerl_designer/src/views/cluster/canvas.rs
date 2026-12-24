//! The interactive cluster canvas — a "mission control" view of the cluster:
//! glass device containers, entities as lit spheres (workers as small
//! spheres on a stem under their client), router links drawn as tubes with
//! flowing data particles (bent around spheres in their way), violet
//! collaboration sync edges, tinted collaboration hulls, legend and minimap.
//!
//! Interaction summary
//! * drag an entity → move it; drop inside another device to re-host it (the
//!   main server carries its API endpoint, drawn as a docked "API" satellite)
//! * drag a device header → move the whole device
//! * drag a worker onto a client → re-host the worker
//! * Shift-drag (or link mode `L`) between entities → router link
//! * click → select (inspector), Delete → remove, scroll → zoom, drag → pan
//!
//! The "Routes" overlay (toolbar, or a router's inspector) shows every
//! entity's next hop towards one destination: solid arrows are the assigned
//! next hops, dashed arrows the other equal-cost candidates of ECMP routers,
//! dotted arrows the failover alternates (`nerl_model::routing`).

use super::layout;
use super::model::{self, kind_icon, kind_sphere_color, worker_role, Scene, DEVICE_HEADER};
use crate::layout_store::LayoutStore;
use crate::state::{Selection, State};
use egui::{pos2, vec2, Align2, Color32, CornerRadius, FontId, Pos2, Rect, Sense, Shape, Stroke, StrokeKind, Ui, Vec2};
use nerl_model::{defs, EntityKind};
use nerl_theme::paint::{self, Dash, Edge, LabelPlace, SphereNode};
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

/// Sphere a, sphere b (centre, radius) and the bend of a link, world units.
type LinkGeom = ((Pos2, f32), (Pos2, f32), f32);

/// Text of a collaboration's name pill.
fn collab_label(cl: &nerl_model::Collaboration) -> String {
    match cl.strategy.as_ref().map(|s| s.name.as_str()).filter(|s| !s.is_empty()) {
        Some(st) => format!("{} · {} · {st}", cl.name, cl.paradigm),
        None => format!("{} · {}", cl.name, cl.paradigm),
    }
}

/// Whether the world point `w` hits an entity: its sphere (with a little
/// slack) or the text outside it (`label`: kind line and side label).
pub(crate) fn hits_entity(center: Pos2, r: f32, label: Rect, w: Pos2, zoom: f32) -> bool {
    paint::in_circle(center, paint::hit_radius(r * zoom) / zoom, w) || label.expand(2.0).contains(w)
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
                layout::arrange_by_device(&dc, st.project.conn.as_ref(), &mut st.layout);
                self.fit_request = true;
            } else {
                layout::place_missing(&dc, &mut st.layout);
            }
        }
        let dragged_entity = match &self.drag {
            Some(Drag::Entity { name, .. }) => Some(name.clone()),
            _ => None,
        };
        let mut scene = model::build(&dc, &st.layout, dragged_entity.as_deref());
        // side labels of long names: clear of the tubes too
        let view = Rect::from_min_max(self.to_world(origin, rect.min), self.to_world(origin, rect.max));
        scene.place_labels(&dc, st.project.conn.as_ref(), self.zoom, Some(view));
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
        let zoom_now = self.zoom;
        let hit_chip = |w: Pos2| {
            scene
                .chips
                .iter()
                .zip(&scene.chip_pills)
                .rev()
                .find(|((_, _, r), pill)| {
                    let (c, wr) = model::worker_sphere(*r);
                    paint::in_circle(c, paint::hit_radius(wr * zoom_now) / zoom_now, w)
                        || r.contains(w)
                        || pill.is_some_and(|p| p.rect.contains(w))
                })
                .map(|((c, wk, _), _)| (c.clone(), wk.clone()))
        };
        let hit_node = |w: Pos2| {
            (0..scene.nodes.len())
                .rev()
                .find(|i| {
                    let (c, r) = scene.spheres[*i];
                    hits_entity(c, r, scene.label_rect(*i), w, zoom_now)
                })
                .map(|i| scene.nodes[i].0.clone())
        };
        let hit_device_header =
            |w: Pos2| scene.devices.iter().position(|r| Rect::from_min_size(r.min, vec2(r.width(), DEVICE_HEADER)).contains(w));
        let hit_device = |w: Pos2| scene.devices.iter().rposition(|r| r.contains(w));
        let conn = st.project.conn.clone().unwrap_or_default();
        let edges = conn.edges();
        let zoom = self.zoom;
        let tube_style = paint::TubeStyle::for_theme(dark);
        // links run between sphere boundaries and bend around spheres in their
        // way; links that name apiServer attach to the main server's API satellite
        let obstacles = scene.obstacles();
        let routers: Vec<&str> = dc.routers.iter().map(|r| r.name.as_str()).collect();
        let is_router = |n: &str| routers.contains(&n);
        // (sphere a, sphere b, bend) in world units
        let link_geom = |a: &str, b: &str| -> Option<LinkGeom> {
            let ((ca, ra), (cb, rb)) = (scene.sphere(a)?, scene.sphere(b)?);
            Some(((ca, ra), (cb, rb), paint::link_bend(ca, ra, cb, rb, &obstacles, tube_style.clearance, 1.0)))
        };
        let link_cp = |a: &str, b: &str| -> Option<[Pos2; 4]> {
            let ((ca, ra), (cb, rb), bend) = link_geom(a, b)?;
            Some(paint::curve_with_bend(ca, ra, cb, rb, bend))
        };
        let hit_api = |w: Pos2| scene.api.is_some_and(|r| r.contains(w));
        let hit_link = |w: Pos2| {
            edges.iter().find(|(a, b)| match link_cp(a, b) {
                Some(cp) => paint::curve_distance(&cp, w) < 7.0 / zoom,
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
                    let (sc, sr) = scene.sphere(&n).unwrap_or((r.center(), 0.0));
                    let on_handle = (w - pos2(sc.x + sr, sc.y)).length() < 10.0 / self.zoom;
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
                    if let Some((center, _)) = scene.sphere(&name) {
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
        if self.drag.is_none() && (hovered_node.is_some() || hovered_api || hovered_chip.is_some()) {
            ui.ctx().set_cursor_icon(egui::CursorIcon::PointingHand);
        }

        // ---------- drawing (SPEC draw order) ----------
        paint::space_background(&painter, rect, &c, self.pan, self.zoom, dark);
        let unreachable = conn.runtime_disconnected(&dc);
        let sstyle = paint::SphereStyle::for_theme(dark);
        let reduce = anim::reduce_motion(ui.ctx());
        // 2. device frames
        for (i, r) in scene.devices.iter().enumerate() {
            self.draw_device(&painter, origin, &dc, i, *r, &c, dark, st);
        }
        // 3. collaboration hulls
        if self.show_hulls {
            self.draw_hulls(&painter, origin, &dc, &scene, st, dark);
        }
        // 4. tubes: router links, all before any sphere
        let routes_on = st.routes_to.is_some();
        let to_s = |(p, r): (Pos2, f32)| (self.to_screen(origin, p), r * zoom);
        for (a, b) in &edges {
            let Some((sa, sb, bend)) = link_geom(a, b) else { continue };
            let ((pa, ra), (pb, rb)) = (to_s(sa), to_s(sb));
            let cp = paint::curve_with_bend(pa, ra, pb, rb, bend * zoom);
            let kind = if is_router(a) && is_router(b) { paint::TubeKind::Backbone } else { paint::TubeKind::Conn };
            let dim = routes_on.then(|| (alpha(tube_style.body(kind), if dark { 120 } else { 140 }), false));
            paint::tube(&painter, cp, kind, &tube_style, zoom, dim);
            let selected = st.selection == Selection::Link(a.clone(), b.clone()) || st.selection == Selection::Link(b.clone(), a.clone());
            if selected {
                // the selected link: a neutral highlight along the tube
                let pts = paint::sample_curve(&cp, 24);
                painter.add(egui::epaint::PathShape::line(pts, egui::epaint::PathStroke::new(1.6, sstyle.select)));
            }
        }
        // routes towards one destination: laid on the tubes, under the
        // spheres and their label plates (so no text is crossed)
        let routes = match st.routes_to.clone() {
            Some(d) => st.routing().map(|r| (d, r)), // computed only while the overlay is on
            None => None,
        };
        if let Some((dest, r)) = &routes {
            let rph = (!reduce).then(|| anim::phase(ui.ctx(), 1.6));
            let draw = |from: &str, to: &str, dash: Dash, color: Color32, flow: bool, lane: f32| {
                if let Some((sa, sb, bend)) = link_geom(from, to) {
                    paint::overlay(
                        &painter,
                        to_s(sa),
                        to_s(sb),
                        bend * zoom,
                        &Edge {
                            color,
                            width: 2.2 * zoom.clamp(0.6, 1.6),
                            dash,
                            arrow: true,
                            flow: if flow { rph.map(|p| (p, 1)) } else { None },
                            bidirectional: false,
                            glow: false,
                        },
                        lane,
                        zoom,
                        3.0 * zoom,
                    );
                }
            };
            for v in &r.vertices {
                if v == dest {
                    continue;
                }
                let hop = r.next_hop(v, dest);
                let mut dashed: Vec<&str> = Vec::new();
                if r.policy(v) == nerl_model::routing::POLICY_ECMP {
                    for cand in r.candidates_of(v, dest).iter().filter(|c| Some(c.as_str()) != hop) {
                        draw(v, cand, Dash::Dashed, palette::INFO, false, 1.0);
                        dashed.push(cand);
                    }
                }
                if let Some((via, _)) = r.alternate(v, dest) {
                    // an alternate that is also a dashed candidate gets its own lane
                    let lane = if dashed.contains(&via.as_str()) { 2.6 } else { 1.0 };
                    draw(v, via, Dash::Dotted, palette::AMBER, false, lane);
                }
                if let Some(h) = hop {
                    draw(v, h, Dash::Solid, palette::SUCCESS, true, 1.0);
                }
            }
        }
        // 6. hosting stems (the comb under every client)
        for cl in &dc.clients {
            if let Some((cc, cr)) = scene.sphere(&cl.name) {
                let comb = scene.radii.comb();
                let pts: Vec<Pos2> = (0..cl.workers.len()).map(|i| comb.worker(cc, cl.workers.len(), i)).collect();
                for line in paint::comb_lines(cc, cr, &pts, scene.radii.worker, comb.bus_gap()) {
                    let line: Vec<Pos2> = line.into_iter().map(|p| self.to_screen(origin, p)).collect();
                    paint::stem(&painter, &line, &tube_style, zoom);
                }
            }
        }
        // 7. every shadow before every sphere
        let dragged = match &self.drag {
            Some(Drag::Entity { name, .. }) => Some(name.as_str()),
            _ => None,
        };
        for ((name, _), (sc, sr)) in scene.nodes.iter().zip(&scene.spheres) {
            let base = dc.entity_kind(name).map(kind_sphere_color).unwrap_or(c.text);
            let id = ui.scope_id().with(("node", name));
            let hover = anim::hover(ui.ctx(), id, hovered_node.as_deref() == Some(name.as_str()));
            let k = if dragged == Some(name.as_str()) { 1.08 } else { 1.0 + 0.06 * hover };
            let (p, r) = to_s((*sc, *sr));
            paint::sphere_shadow(&painter, p, r * k, base, &sstyle, dragged == Some(name.as_str()), dc.device_of(name).is_none());
        }
        for (_, _, chip) in &scene.chips {
            let (p, r) = to_s(model::worker_sphere(*chip));
            paint::sphere_shadow(&painter, p, r, palette::role::WORKER, &sstyle, false, false);
        }
        // 8-10. spheres, decorations and labels
        for (name, r) in &scene.nodes {
            let id = ui.scope_id().with(("node", name));
            let hover = anim::hover(ui.ctx(), id, hovered_node.as_deref() == Some(name.as_str()));
            self.draw_node(
                &painter,
                origin,
                &dc,
                &scene,
                name,
                *r,
                &c,
                dark,
                st,
                hover,
                unreachable.contains(name),
                hovered_chip.as_deref(),
                hovered_api,
                pointer,
            );
        }
        // federated sync arcs
        if self.show_sync {
            let sph = (!reduce).then(|| anim::phase(ui.ctx(), 2.4));
            for cl in &dc.collaborations {
                for (a, b) in cl.sync_edges() {
                    // from the member up into the server-like worker
                    let (a, b) = if model::worker_fl(&dc, &a) == Some(true) { (b, a) } else { (a, b) };
                    if let (Some(ra), Some(rb)) = (scene.chip(&a), scene.chip(&b)) {
                        let ((ca, wa), (cb, wb)) = (to_s(model::worker_sphere(ra)), to_s(model::worker_sphere(rb)));
                        paint::sync_arc(&painter, ca, wa, cb, wb, zoom, &tube_style, &sstyle, sph);
                    }
                }
            }
        }
        if let Some((dest, r)) = &routes {
            if let Some(sd) = scene.sphere(dest) {
                let (p, rr) = to_s(sd);
                paint::focus_ring(&painter, p, rr, palette::SUCCESS, zoom);
            }
            let top = if self.link_mode { 58.0 } else { 22.0 };
            self.routes_banner(&painter, rect, top, dest, r, &c, dark);
        }
        // in-progress links
        let preview = |from: &str, p: Pos2| {
            if let Some((sc, sr)) = scene.sphere(from) {
                let (a, ar) = to_s((sc, sr));
                let d = p - a;
                if d.length() > ar {
                    let start = paint::circle_boundary(a, ar * paint::TUBE_CUT, p);
                    painter.extend(Shape::dashed_line(&[start, p], Stroke::new(2.0, sstyle.select), 6.0, 4.0));
                    paint::chevron(&painter, p, d, 8.0, Stroke::new(2.0, sstyle.select));
                }
            }
        };
        if let (Some(Drag::Link { from }), Some(p)) = (&self.drag, pointer) {
            preview(from, p);
        }
        if let (Some(from), Some(p)) = (&self.link_from, pointer) {
            preview(from, p);
        }
        if let (Some(Drag::Worker { name }), Some(p)) = (&self.drag, pointer) {
            let z = zoom.max(0.8);
            let r = scene.radii.worker * z;
            let inside = paint::name_fits(name, scene.radii.worker_font(), scene.radii.worker);
            let label = if inside {
                LabelPlace::Inside { caption_right: true }
            } else {
                let size = paint::side_label_size(name, "", paint::size::WORKER.font * z);
                LabelPlace::Side { pill: Rect::from_min_size(p + vec2(r + paint::LABEL_GAP * z, -size.y / 2.0), size), caption_right: true }
            };
            let mut n = SphereNode::new(palette::role::WORKER, icons::BRAIN, name, "", z, label);
            n.name_font = if inside { scene.radii.worker_font() } else { paint::size::WORKER.font } * z;
            n.dragging = true;
            n.selected = true;
            paint::sphere_node(&painter, p, r, &c, dark, &n);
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
                let (role, _) = worker_role(&dc, w);
                let infra = dc.workers.iter().find(|x| &x.name == w).map(|x| x.model.infra_type.clone()).unwrap_or_default();
                let backend = defs::INFRA_TYPES.iter().find(|(_, c)| *c == infra).map(|(n, _)| *n).unwrap_or("");
                let host = dc.owner_client(w).map(|i| dc.clients[i].name.clone()).unwrap_or_default();
                let backend = if backend.is_empty() { String::new() } else { format!(" · {backend}") };
                resp.clone().on_hover_text_at_pointer(format!("{} {w}\n{role}{backend}\nhosted by {host}", icons::BRAIN));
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
        _c: &Colors,
        dark: bool,
        st: &State,
    ) {
        let d = &dc.devices[i];
        let z = self.zoom;
        let sr = self.rect_screen(origin, r);
        let s = paint::SphereStyle::for_theme(dark);
        let radius = (16.0 * z).clamp(4.0, 40.0);
        let selected = st.selection == Selection::Device(i);
        let drop_target = matches!(&self.drag, Some(Drag::Entity { name, .. }) if dc.device_of(name) != Some(i) && st.layout.get(&LayoutStore::entity_key(name)).is_some_and(|p| r.contains(p + model::sphere_offset(dc, name))));
        let (fill, border) = if dark {
            (alpha(palette::WHITE, 6), alpha(palette::WHITE, 26))
        } else {
            (alpha(palette::WHITE, 140), Color32::from_rgba_unmultiplied(0x14, 0x18, 0x28, 31))
        };
        let rr = CornerRadius::same(radius as u8);
        painter.rect_filled(sr, rr, fill);
        let (bw, bc) = if drop_target {
            (1.5, palette::SUCCESS)
        } else if selected {
            (1.5, s.select)
        } else {
            (1.0, border)
        };
        painter.rect_stroke(sr, rr, Stroke::new(bw, bc), StrokeKind::Inside);
        let hdr_y = sr.min.y + 22.0 * z;
        let fs = (12.0 * z).clamp(10.0, 15.0);
        let placeholder = nerl_model::validate::is_placeholder_ip(&d.ipv4);
        let ok = nerl_model::validate::valid_ipv4(&d.ipv4) || placeholder;
        if 12.0 * z >= paint::MIN_CANVAS_FONT {
            let mode = if dark { ThemeMode::Dark } else { ThemeMode::Light };
            let ip_col = if placeholder {
                palette::ink(mode, palette::WARNING)
            } else if ok {
                if dark {
                    palette::CYAN
                } else {
                    Color32::from_rgb(0x0E, 0x74, 0x90)
                }
            } else {
                palette::ink(mode, palette::ERROR)
            };
            let x0 = sr.min.x + 14.0 * z;
            let icon = painter.layout_no_wrap(nerl_theme::Role::Device.icon().to_string(), FontId::proportional(fs + 1.0), s.text_weak);
            painter.galley(pos2(x0, hdr_y - icon.size().y / 2.0), icon.clone(), s.text_weak);
            let ip = painter.layout_no_wrap(format!("  {}", d.ipv4), FontId::monospace(fs - 1.0), ip_col);
            let nx = x0 + icon.size().x + 7.0;
            // the presence light (after a discovery) sits at the right end of the header
            let presence = st.discovery.presence(&d.ipv4).color();
            let room = (sr.max.x - 14.0 * z - nx - ip.size().x - if presence.is_some() { 16.0 } else { 0.0 }).max(0.0);
            let (name, _) = paint::fit_middle(painter, &d.name, FontId::new(fs, fonts::heading_family()), s.text, room);
            let nw = name.size().x;
            painter.galley(pos2(nx, hdr_y - name.size().y / 2.0), name, s.text);
            painter.galley(pos2(nx + nw, hdr_y - ip.size().y / 2.0), ip, ip_col);
            if let Some(col) = presence {
                let p = pos2(sr.max.x - 18.0 * z, hdr_y);
                painter.circle_filled(p, 4.5, s.surface);
                painter.circle_filled(p, 3.0, col);
            }
        }
        // a file that put the main server's API endpoint here, away from the main server
        if dc.api_split() && dc.api_device() == Some(i) {
            let p = pos2(sr.center().x, sr.max.y - 18.0 * z);
            painter.text(
                p,
                Align2::CENTER_CENTER,
                format!("{} hosts the main server's API endpoint", icons::WARNING),
                FontId::proportional((10.0 * z).max(5.0)),
                palette::ink(if dark { ThemeMode::Dark } else { ThemeMode::Light }, palette::WARNING),
            );
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn draw_node(
        &self,
        painter: &egui::Painter,
        origin: Pos2,
        dc: &nerl_model::DistributedConfig,
        scene: &Scene,
        name: &str,
        _r: Rect,
        c: &Colors,
        dark: bool,
        st: &State,
        hover: f32,
        unreachable: bool,
        hovered_chip: Option<&str>,
        hovered_api: bool,
        pointer: Option<Pos2>,
    ) {
        let Some(kind) = dc.entity_kind(name) else { return };
        let Some((wc, rad)) = scene.sphere(name) else { return };
        let z = self.zoom;
        let sc = self.to_screen(origin, wc);
        let sr = rad * z;
        let col = kind_sphere_color(kind);
        let api_selected = kind == EntityKind::MainServer && st.selection == Selection::Entity(defs::API_SERVER.to_string());
        let selected = st.selection == Selection::Entity(name.to_string()) || self.link_from.as_deref() == Some(name);
        let unplaced = dc.device_of(name).is_none();
        let dragging = matches!(&self.drag, Some(Drag::Entity { name: n, .. }) if n == name);
        let mode = if dark { ThemeMode::Dark } else { ThemeMode::Light };
        let s = paint::SphereStyle::for_theme(dark);
        // workers on the comb under their client
        if let Some(cl) = dc.clients.iter().find(|x| x.name == name) {
            for w in &cl.workers {
                let Some(k) = scene.chips.iter().position(|(_, x, _)| x == w) else { continue };
                let (wcw, wr) = model::worker_sphere(scene.chips[k].2);
                let fl = model::worker_fl(dc, w);
                let server = fl == Some(true);
                let tag = model::worker_tag(dc, w);
                let wsc = self.to_screen(origin, wcw);
                let label = match scene.chip_pills[k] {
                    Some(p) => {
                        let (pill, _) = p.on_screen(wsc, wr * z, w, &tag, paint::size::WORKER.font, z, 1.0, None);
                        LabelPlace::Side { pill, caption_right: true }
                    }
                    None => LabelPlace::Inside { caption_right: true },
                };
                let mut n =
                    SphereNode::new(palette::role::WORKER, if server { icons::TREE_STRUCTURE } else { icons::BRAIN }, w, &tag, z, label);
                n.name_font = if scene.chip_pills[k].is_some() { paint::size::WORKER.font } else { scene.radii.worker_font() } * z;
                if server {
                    n.subtitle_color = Some(s.fl_tag);
                }
                n.fl = fl;
                n.selected = st.selection == Selection::Worker(w.clone());
                n.hover = if hovered_chip == Some(w.as_str()) { 1.0 } else { 0.0 };
                n.shadow = false;
                paint::sphere_node(painter, wsc, wr * z, c, dark, &n);
            }
        }
        let subtitle = model::caption_of(dc, name);
        let pill = scene.nodes.iter().position(|(x, _)| x == name).and_then(|i| scene.pills[i]);
        let label = match pill {
            // beside the sphere (it follows a dragged sphere), readable when zoomed out
            Some(p) => {
                let below = paint::caption_rect(sc, sr, &subtitle, false, z, 1.0);
                let below = below.is_positive().then_some(below.max.y);
                let (pill, _) = p.on_screen(sc, sr, name, "", model::size_class(Some(kind)).font, z, 1.0, below);
                LabelPlace::Side { pill, caption_right: false }
            }
            None => LabelPlace::Inside { caption_right: false },
        };
        let mut n = SphereNode::new(col, kind_icon(kind), name, &subtitle, z, label);
        n.name_font = if pill.is_some() { model::size_class(Some(kind)).font } else { scene.radii.font_of_kind(Some(kind)) } * z;
        n.hover = hover;
        n.dragging = dragging;
        n.selected = selected;
        n.offline = unplaced;
        n.shadow = false;
        n.badge = if unplaced || unreachable {
            Some(paint::Badge::Error)
        } else if dc.port_conflict_of(name).is_some() {
            Some(paint::Badge::Warning)
        } else {
            None
        };
        let _ = mode;
        let out = paint::sphere_node(painter, sc, sr, c, dark, &n);
        // the API endpoint is part of the main server: a satellite docked to it
        if kind == EntityKind::MainServer {
            let split = dc.api_split();
            let note = match (split, dc.api_device()) {
                (true, Some(d)) => Some(format!("on {}", dc.devices[d].name)),
                (true, None) => Some("unplaced".to_string()),
                _ => None,
            };
            let port = dc.api_endpoint().port.clone();
            paint::api_satellite(
                painter,
                out.center,
                out.radius,
                c,
                dark,
                &paint::ApiSatellite {
                    port: &port,
                    note: note.as_deref(),
                    warn: split,
                    hover: hovered_api,
                    selected: api_selected,
                    zoom: z,
                    lod_scale: 1.0,
                    offline: unplaced,
                },
            );
        }
        // link anchor on the silhouette
        if pointer.is_some_and(|p| (p - sc).length() < sr + 12.0) && self.drag.is_none() {
            let a = pos2(out.center.x + out.radius, out.center.y);
            painter.circle(a, 4.5 * z.max(0.7), s.surface, Stroke::new(1.5, s.select));
        }
    }

    fn hull_rect(&self, cl: &nerl_model::Collaboration, scene: &Scene) -> Option<Rect> {
        model::hull_rect(cl, &scene.chips)
    }

    /// Clickable name pills of collaboration hulls (world coordinates).
    fn collab_labels(&self, painter: &egui::Painter, dc: &nerl_model::DistributedConfig, scene: &Scene) -> Vec<(usize, Rect)> {
        dc.collaborations
            .iter()
            .enumerate()
            .filter_map(|(i, cl)| {
                let hr = self.hull_rect(cl, scene)?;
                // sized from the label at the drawn (clamped) font, in world units
                let z = self.zoom.max(0.05);
                let fs = (10.5 * z).clamp(9.5, 13.0);
                let w = (painter.layout_no_wrap(collab_label(cl), FontId::new(fs, fonts::heading_family()), Color32::WHITE).size().x
                    + 16.0)
                    / z;
                let h = fs * 1.7 / z;
                Some((i, Rect::from_min_size(pos2(hr.min.x + 12.0, hr.max.y - h / 2.0), vec2(w.min(hr.width() - 24.0).max(60.0), h))))
            })
            .collect()
    }

    fn draw_hulls(&self, painter: &egui::Painter, origin: Pos2, dc: &nerl_model::DistributedConfig, scene: &Scene, st: &State, dark: bool) {
        let labels = self.collab_labels(painter, dc, scene);
        let s = paint::SphereStyle::for_theme(dark);
        let z = self.zoom;
        for (i, cl) in dc.collaborations.iter().enumerate() {
            let Some(hr) = self.hull_rect(cl, scene) else { continue };
            let sr = self.rect_screen(origin, hr);
            let selected = st.selection == Selection::Collab(i);
            let col = palette::VIOLET;
            let rad = 14.0 * z;
            painter.rect_filled(
                sr,
                CornerRadius::same(rad.min(255.0) as u8),
                alpha(
                    col,
                    if selected {
                        26
                    } else if dark {
                        15
                    } else {
                        13
                    },
                ),
            );
            let ink = if dark { col } else { s.violet_ink };
            paint::dashed_round_rect(painter, sr, rad, Stroke::new(if selected { 1.6 } else { 1.0 }, alpha(ink, 140)), 5.0, 4.0);
            if let Some((_, lr)) = labels.iter().find(|(j, _)| *j == i) {
                let pr = self.rect_screen(origin, *lr);
                let rr = CornerRadius::same((pr.height() / 2.0).min(255.0) as u8);
                painter.rect_filled(pr, rr, s.surface);
                painter.rect_filled(pr, rr, alpha(col, if selected { 70 } else { 41 }));
                painter.rect_stroke(pr, rr, Stroke::new(1.0, alpha(ink, 115)), StrokeKind::Inside);
                let fs = (10.5 * z).clamp(9.5, 13.0);
                let lab_ink = if dark { s.fl_tag } else { s.violet_ink };
                nerl_theme::text::fit_text(
                    painter,
                    pr.left_center() + vec2(8.0, 0.0),
                    Align2::LEFT_CENTER,
                    &collab_label(cl),
                    FontId::new(fs, fonts::heading_family()),
                    lab_ink,
                    pr.width() - 12.0,
                );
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
        let s = paint::SphereStyle::for_theme(dark);
        let t = paint::TubeStyle::for_theme(dark);
        let items: [(&str, Color32, f32); 6] = [
            ("Main server", palette::CRIMSON, 9.0),
            ("API endpoint", palette::role::API_SERVER, 6.0),
            ("Router", palette::role::ROUTER, 8.0),
            ("Source", palette::role::SOURCE, 7.0),
            ("Client", palette::role::CLIENT_SPHERE, 7.5),
            ("Worker", palette::role::WORKER, 6.0),
        ];
        let row = 22.0;
        let h = 30.0 + (items.len() + 2) as f32 * row + 44.0;
        let r = Rect::from_min_size(pill.left_top() - vec2(0.0, h + 8.0), vec2(178.0, h));
        paint::glass(painter, r, 14.0, c, dark);
        painter.text(r.min + vec2(14.0, 15.0), Align2::LEFT_CENTER, spaced("LEGEND"), FontId::proportional(9.5), c.text_weak);
        let mut y = r.min.y + 36.0;
        for (label, col, rad) in items {
            let p = pos2(r.min.x + 24.0, y);
            // the dense core of the diagram's spheres
            paint::sphere_body_core(painter, p, rad, col, &s, false, false, paint::ENTITY_CORE * rad);
            painter.text(pos2(r.min.x + 42.0, y), Align2::LEFT_CENTER, label, FontId::proportional(11.0), s.text_weak);
            y += row;
        }
        for (label, server) in [("FL client (one ring)", false), ("FL server (two rings)", true)] {
            let p = pos2(r.min.x + 24.0, y);
            paint::sphere_body_core(painter, p, 5.5, palette::role::WORKER, &s, false, false, paint::ENTITY_CORE * 5.5);
            paint::fl_rings(painter, p, 5.5, server, 0.6);
            painter.text(pos2(r.min.x + 42.0, y), Align2::LEFT_CENTER, label, FontId::proportional(11.0), s.text_weak);
            y += row;
        }
        let (a, b) = (pos2(r.min.x + 14.0, y), pos2(r.min.x + 34.0, y));
        paint::tube(painter, paint::curve_with_bend(a, 0.0, b, 0.0, 0.0), paint::TubeKind::Conn, &t, 1.0, None);
        painter.text(pos2(r.min.x + 42.0, y), Align2::LEFT_CENTER, "router link", FontId::proportional(10.5), s.text_weak);
        y += row;
        painter.extend(Shape::dashed_line(&[pos2(r.min.x + 14.0, y), pos2(r.min.x + 34.0, y)], Stroke::new(1.6, t.sync), 5.0, 3.0));
        painter.text(pos2(r.min.x + 42.0, y), Align2::LEFT_CENTER, "collaboration sync", FontId::proportional(10.5), s.text_weak);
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
        for ((n, _), (sc, sr)) in scene.nodes.iter().zip(&scene.spheres) {
            let col = dc.entity_kind(n).map(kind_sphere_color).unwrap_or(c.text);
            let r = (sr * s).max(2.2);
            painter.circle_filled(map(*sc), r, col);
            painter.circle_filled(map(*sc) - vec2(r * 0.3, r * 0.3), r * 0.4, alpha(Color32::WHITE, 70));
        }
        let view_world = Rect::from_min_max(self.to_world(rect.min, rect.min), self.to_world(rect.min, rect.max));
        let vr = Rect::from_min_max(map(view_world.min), map(view_world.max)).intersect(mr);
        // neutral viewport frame: crimson belongs to the main server sphere
        painter.rect_filled(vr, 3, alpha(c.text, 14));
        painter.rect_stroke(vr, 3, Stroke::new(1.2, alpha(c.text, 170)), StrokeKind::Inside);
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

#[cfg(test)]
mod perf {
    use super::*;

    /// Frame time of the cluster canvas with 100+ spheres (CPU: layout,
    /// painting and tessellation). Run with
    /// `cargo test --release -p nerl_designer canvas_frame_time -- --ignored --nocapture`.
    #[test]
    #[ignore]
    fn canvas_frame_time_with_a_large_cluster() {
        let spec = nerl_model::generate::ClusterSpec {
            clients: 30,
            workers_per_client: 2,
            devices: 6,
            topology: nerl_model::generate::RouterTopology::Tree,
            ..(nerl_model::generate::COLLAB_PRESETS[0].build)()
        };
        let p = nerl_model::generate::generate(&spec);
        for (dark, screen, zoom) in
            [(true, vec2(1440.0, 900.0), Some(1.0)), (false, vec2(1440.0, 900.0), Some(1.0)), (true, vec2(5120.0, 2880.0), None)]
        {
            let mut st = State::new(crate::settings::Settings::default());
            st.project.dc = p.dc.clone();
            st.project.conn = p.conn.clone();
            let dc = st.project.dc.clone().unwrap();
            let spheres = dc.node_names().len() + dc.workers.len() + 1;
            let ctx = egui::Context::default();
            nerl_theme::install(&ctx);
            nerl_theme::apply(&ctx, if dark { ThemeMode::Dark } else { ThemeMode::Light });
            ctx.set_pixels_per_point(2.0);
            let mut canvas = Canvas::default();
            let input = || egui::RawInput { screen_rect: Some(Rect::from_min_size(Pos2::ZERO, screen)), ..Default::default() };
            let mode = if dark { ThemeMode::Dark } else { ThemeMode::Light };
            let frame = |canvas: &mut Canvas, st: &mut State| {
                let out = ctx.run_ui(input(), |ui| canvas.ui(ui, st, mode));
                let prims = ctx.tessellate(out.shapes, out.pixels_per_point);
                prims
                    .iter()
                    .map(|p| match &p.primitive {
                        egui::epaint::Primitive::Mesh(m) => m.vertices.len(),
                        _ => 0,
                    })
                    .sum::<usize>()
            };
            for _ in 0..5 {
                frame(&mut canvas, &mut st); // fonts, fit, first layout
            }
            // at 100 % every sphere on screen has all its glass layers; the 5K
            // screen shows the whole fitted cluster
            if let Some(z) = zoom {
                canvas.zoom = z;
            }
            let n = 60;
            let t0 = std::time::Instant::now();
            let mut verts = 0;
            for _ in 0..n {
                verts = frame(&mut canvas, &mut st);
            }
            let ms = t0.elapsed().as_secs_f64() * 1000.0 / n as f64;
            println!(
                "{} theme, {:.0}x{:.0} pt @2x, zoom {:.2}: {spheres} spheres, {verts} vertices after tessellation, {ms:.2} ms per frame (CPU)",
                if dark { "dark" } else { "light" },
                screen.x,
                screen.y,
                canvas.zoom
            );
            assert!(ms < 16.0, "{ms} ms per frame");
        }
    }
}
