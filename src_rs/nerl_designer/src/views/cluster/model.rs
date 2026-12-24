//! Geometry of the cluster canvas, computed from the DC and stored positions.
//!
//! Positions live in canvas ("world") coordinates; device boxes are derived
//! from the entities placed on them.

use crate::layout_store::LayoutStore;
use egui::{pos2, vec2, Color32, Pos2, Rect, Vec2};
use nerl_model::{defs, ConnectionMap, DistributedConfig, EntityKind};
use nerl_theme::paint::{group_fit, size, Comb, SidePlace, SphereSize};
use nerl_theme::palette::role;

/// Width of an entity node: room for its kind line below the sphere.
pub const NODE_W: f32 = 160.0;
/// Space above a sphere (hover scale, selection ring).
pub const TOP_PAD: f32 = 10.0;
/// The kind line below a sphere: gap, one line and a margin.
pub const LABEL_H: f32 = 32.0;
/// Room a worker's tag takes right of its sphere (world units).
pub const WORKER_LABEL_W: f32 = nerl_theme::paint::WORKER_TAG_W;
pub const DEVICE_PAD: f32 = 18.0;
pub const DEVICE_HEADER: f32 = 38.0;

/// The role colour of an entity kind.
pub fn kind_role(k: EntityKind) -> nerl_theme::Role {
    use nerl_theme::Role;
    match k {
        EntityKind::MainServer => Role::MainServer,
        EntityKind::ApiServer => Role::ApiServer,
        EntityKind::Router => Role::Router,
        EntityKind::Source => Role::Source,
        EntityKind::Client => Role::Client,
    }
}

/// The role colour of an entity kind (shared mapping in `nerl_theme::roles`).
pub fn kind_color(k: EntityKind) -> Color32 {
    kind_role(k).color()
}

/// Base colour of an entity kind's sphere (the main server is the official crimson).
pub fn kind_sphere_color(k: EntityKind) -> Color32 {
    kind_role(k).sphere_color()
}

/// The role icon of an entity kind (shared mapping in `nerl_theme::roles`).
pub fn kind_icon(k: EntityKind) -> &'static str {
    kind_role(k).icon()
}

/// Distributed role of a worker → (label, colour). Collaboration roles win
/// over the legacy `distributedSystemType`.
pub fn worker_role(dc: &DistributedConfig, name: &str) -> (String, Color32) {
    if let Some((c, r)) = dc.collaborations.iter().find_map(|c| c.role_of(name).map(|r| (c, r))) {
        let col = match r.as_str() {
            "server" | "fuser" => role::FED_SERVER,
            "aggregator" => role::AGGREGATOR,
            _ => role::FED_CLIENT,
        };
        return (format!("{r} · {}", c.name), col);
    }
    let Some(w) = dc.workers.iter().find(|w| w.name == name) else { return ("?".into(), role::WORKER) };
    match w.model.distributed_system_type.as_str() {
        "1" | "3" | "5" => ("fed client (legacy)".into(), role::FED_CLIENT),
        "2" | "4" | "6" => ("fed server (legacy)".into(), role::FED_SERVER),
        "7" => ("tiles".into(), role::API_SERVER),
        _ => ("worker".into(), role::WORKER),
    }
}

/// Size class of an entity kind's sphere (name font and radius range).
pub fn size_class(k: Option<EntityKind>) -> SphereSize {
    match k {
        Some(EntityKind::MainServer) => size::MAIN,
        Some(EntityKind::ApiServer) => size::API,
        Some(EntityKind::Router) => size::ROUTER,
        Some(EntityKind::Source) => size::SOURCE,
        _ => size::CLIENT,
    }
}

/// Sphere radius and name font of every role of a DC (world units): each
/// role's spheres share one radius, large enough for the names of its
/// entities that fit, and one name font.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Radii {
    pub main: f32,
    pub router: f32,
    pub source: f32,
    pub client: f32,
    pub worker: f32,
    fonts: [f32; 5],
}

impl Radii {
    pub fn of(dc: &DistributedConfig) -> Radii {
        let main = group_fit([defs::MAIN_SERVER], size::MAIN);
        let router = group_fit(dc.routers.iter().map(|r| r.name.as_str()), size::ROUTER);
        let source = group_fit(dc.sources.iter().map(|r| r.name.as_str()), size::SOURCE);
        let client = group_fit(dc.clients.iter().map(|r| r.name.as_str()), size::CLIENT);
        let worker = group_fit(dc.workers.iter().map(|r| r.name.as_str()), size::WORKER);
        Radii {
            main: main.r,
            router: router.r,
            source: source.r,
            client: client.r,
            worker: worker.r,
            fonts: [main.font, router.font, source.font, client.font, worker.font],
        }
    }

    /// Radius of an entity kind's sphere.
    pub fn of_kind(&self, k: Option<EntityKind>) -> f32 {
        match k {
            Some(EntityKind::MainServer) => self.main,
            Some(EntityKind::ApiServer) => nerl_theme::paint::api_radius(),
            Some(EntityKind::Router) => self.router,
            Some(EntityKind::Source) => self.source,
            _ => self.client,
        }
    }

    /// Font of the names inside an entity kind's spheres.
    pub fn font_of_kind(&self, k: Option<EntityKind>) -> f32 {
        match k {
            Some(EntityKind::MainServer) => self.fonts[0],
            Some(EntityKind::ApiServer) => size::API.font,
            Some(EntityKind::Router) => self.fonts[1],
            Some(EntityKind::Source) => self.fonts[2],
            _ => self.fonts[3],
        }
    }

    /// Font of the names inside worker spheres.
    pub fn worker_font(&self) -> f32 {
        self.fonts[4]
    }

    /// The worker comb under a client.
    pub fn comb(&self) -> Comb {
        Comb::new(self.client, self.worker)
    }
}

/// The kind line under an entity's sphere (`:8086 · Router · ECMP`).
pub fn caption_of(dc: &DistributedConfig, name: &str) -> String {
    let Some(kind) = dc.entity_kind(name) else { return String::new() };
    let port = dc.entity_port(name).unwrap_or_default();
    let policy = if kind == EntityKind::Router {
        match dc.routers.iter().find(|r| r.name == name).map(|r| r.policy.trim().to_string()).as_deref() {
            Some("1") => " · ECMP",
            _ => "",
        }
    } else {
        ""
    };
    if dc.device_of(name).is_none() {
        format!(":{port} · {} · unplaced", kind.label())
    } else {
        format!(":{port} · {}{policy}", kind.label())
    }
}

/// The tag right of a worker sphere: `FL server` for a server-like worker,
/// else its backend.
pub fn worker_tag(dc: &DistributedConfig, name: &str) -> String {
    if worker_fl(dc, name) == Some(true) {
        "FL server".to_string()
    } else {
        worker_backend(dc, name).to_string()
    }
}

/// Room a side label takes right of a sphere of radius `r` (0 when the name
/// fits inside at its role's font `inside_font`): the node reserves it, so
/// the label usually sits there. The label uses the class font `font`.
fn side_room(name: &str, inside_font: f32, r: f32, font: f32, caption: &str) -> f32 {
    if nerl_theme::paint::name_fits(name, inside_font, r) {
        0.0
    } else {
        // most of the label: it may reach into the empty margin of a neighbour
        nerl_theme::paint::LABEL_GAP + 0.6 * nerl_theme::paint::side_label_size(name, caption, font).x
    }
}

/// Federated marking of a worker: `Some(true)` server-like (FL server,
/// fuser, aggregator: two rings), `Some(false)` a member (one ring).
pub fn worker_fl(dc: &DistributedConfig, name: &str) -> Option<bool> {
    if let Some(r) = dc.collaborations.iter().find_map(|c| c.role_of(name)) {
        return Some(matches!(r.as_str(), "server" | "fuser" | "aggregator"));
    }
    let w = dc.workers.iter().find(|w| w.name == name)?;
    match w.model.distributed_system_type.as_str() {
        "1" | "3" | "5" => Some(false),
        "2" | "4" | "6" => Some(true),
        _ => None,
    }
}

/// Backend tag of a worker (`torch`, `onnx`, legacy names).
pub fn worker_backend(dc: &DistributedConfig, name: &str) -> &'static str {
    let infra = dc.workers.iter().find(|w| w.name == name).map(|w| w.model.infra_type.as_str()).unwrap_or("");
    match infra {
        "torch" | "2" => "torch",
        "onnx" | "3" => "onnx",
        "0" => "opennn",
        "1" => "wolfengine",
        _ => "",
    }
}

/// Columns and rows of a client's worker comb.
fn comb_shape(n: usize) -> (usize, usize) {
    (n.clamp(1, Comb::PER_ROW), n.div_ceil(Comb::PER_ROW).max(1))
}

/// Extent of a client node left and right of its sphere centre.
fn client_extent(dc: &DistributedConfig, name: &str, radii: &Radii) -> (f32, f32) {
    let n = workers_of(dc, name);
    let own = side_room(name, radii.font_of_kind(Some(EntityKind::Client)), radii.client, size::CLIENT.font, "") + radii.client;
    if n == 0 {
        return (NODE_W / 2.0, own.max(NODE_W / 2.0));
    }
    let comb = radii.comb();
    let (cols, _) = comb_shape(n);
    let half = (cols as f32 - 1.0) / 2.0 * comb.pitch;
    let shift = comb.shift(n);
    // a worker whose name does not fit carries its side label (with its tag) on the right
    let worker_right = dc
        .clients
        .iter()
        .find(|c| c.name == name)
        .map(|c| {
            c.workers
                .iter()
                .map(|w| side_room(w, radii.worker_font(), radii.worker, size::WORKER.font, &worker_tag(dc, w)))
                .fold(0.0, f32::max)
        })
        .unwrap_or(0.0);
    let tag = (nerl_theme::paint::LABEL_GAP + WORKER_LABEL_W).max(worker_right);
    ((half + shift + radii.worker + 8.0).max(NODE_W / 2.0), (half - shift + radii.worker + tag + 6.0).max(NODE_W / 2.0).max(own))
}

/// Offset of the sphere centre from the node rect's top-left corner.
pub fn sphere_offset(dc: &DistributedConfig, name: &str) -> Vec2 {
    let radii = Radii::of(dc);
    let kind = dc.entity_kind(name);
    let r = radii.of_kind(kind);
    let left = match kind {
        Some(EntityKind::Client) => client_extent(dc, name, &radii).0,
        _ => NODE_W / 2.0,
    };
    let top = match kind {
        // room above for the API satellite
        Some(EntityKind::MainServer) => {
            let (c, sr) = nerl_theme::paint::api_satellite_geom(Pos2::ZERO, r, 1.0);
            (TOP_PAD + r).max(-c.y + sr + TOP_PAD)
        }
        _ => TOP_PAD + r,
    };
    vec2(left, top)
}

fn workers_of(dc: &DistributedConfig, client: &str) -> usize {
    dc.clients.iter().find(|c| c.name == client).map(|c| c.workers.len()).unwrap_or(0)
}

/// Size of an entity node: sphere and kind line (and the side label of a
/// name too long for its sphere); clients grow with their worker comb, the
/// main server reaches up and right for its API satellite.
pub fn node_size(dc: &DistributedConfig, name: &str) -> Vec2 {
    let radii = Radii::of(dc);
    let kind = dc.entity_kind(name);
    let r = radii.of_kind(kind);
    let off = sphere_offset(dc, name);
    let h = off.y + r + LABEL_H;
    match kind {
        Some(EntityKind::Client) => {
            let n = workers_of(dc, name);
            let (l, rt) = client_extent(dc, name, &radii);
            let h = if n > 0 {
                let comb = radii.comb();
                let (_, rows) = comb_shape(n);
                off.y + comb.row + (rows - 1) as f32 * comb.row_pitch + radii.worker + 10.0
            } else {
                h
            };
            vec2(l + rt, h)
        }
        Some(EntityKind::MainServer) => {
            let (c, sr) = nerl_theme::paint::api_satellite_geom(Pos2::ZERO, r, 1.0);
            let reach = c.x + sr + nerl_theme::paint::LABEL_GAP + nerl_theme::paint::API_LABEL_W + if dc.api_split() { 40.0 } else { 0.0 };
            vec2(NODE_W / 2.0 + reach.max(NODE_W / 2.0), h)
        }
        _ => {
            let right = r + side_room(name, radii.font_of_kind(kind), r, size_class(kind).font, "");
            vec2(NODE_W / 2.0 + right.max(NODE_W / 2.0), h)
        }
    }
}

/// The worker unit (sphere and tag) around a worker centre `w` of radius
/// `wr`: the chip rect used for hit-testing and collaboration hulls.
pub fn chip_rect_at(w: Pos2, wr: f32) -> Rect {
    Rect::from_min_max(pos2(w.x - wr - 4.0, w.y - wr - 4.0), pos2(w.x + wr + nerl_theme::paint::LABEL_GAP + WORKER_LABEL_W, w.y + wr + 4.0))
}

/// The worker sphere (centre, radius) of a chip rect.
pub fn worker_sphere(chip: Rect) -> (Pos2, f32) {
    let wr = (chip.height() - 8.0) / 2.0;
    (pos2(chip.min.x + wr + 4.0, chip.center().y), wr)
}

/// Computed scene geometry.
#[derive(Clone)]
pub struct Scene {
    /// entity name → rect
    pub nodes: Vec<(String, Rect)>,
    /// sphere centre and radius of each node (same order as `nodes`)
    pub spheres: Vec<(Pos2, f32)>,
    /// device index → box rect
    pub devices: Vec<Rect>,
    /// (client, worker, chip rect)
    pub chips: Vec<(String, String, Rect)>,
    /// Hit rect of the main server's API satellite and its tag.
    pub api: Option<Rect>,
    /// Centre and radius of the API satellite.
    pub api_sphere: Option<(Pos2, f32)>,
    /// Sphere radius of every role.
    pub radii: Radii,
    /// The kind line under each node's sphere (same order as `nodes`).
    pub captions: Vec<Rect>,
    /// Side label of each node whose name does not fit its sphere.
    pub pills: Vec<Option<SidePlace>>,
    /// Side label of each worker whose name does not fit (same order as `chips`).
    pub chip_pills: Vec<Option<SidePlace>>,
    /// The device boxes before they grew around side labels.
    frames: Vec<Rect>,
}

impl Scene {
    pub fn node(&self, name: &str) -> Option<Rect> {
        self.nodes.iter().find(|(n, _)| n == name).map(|(_, r)| *r)
    }

    /// Sphere centre and radius of an entity (`apiServer`: the satellite).
    pub fn sphere(&self, name: &str) -> Option<(Pos2, f32)> {
        if name == defs::API_SERVER {
            return self.api_sphere;
        }
        self.nodes.iter().position(|(n, _)| n == name).map(|i| self.spheres[i])
    }

    /// Every sphere of the scene (entities, API satellite, workers): the
    /// obstacles links bend around.
    pub fn obstacles(&self) -> Vec<(Pos2, f32)> {
        let mut v = self.spheres.clone();
        v.extend(self.api_sphere);
        v.extend(self.chips.iter().map(|(_, _, r)| worker_sphere(*r)));
        v
    }

    pub fn chip(&self, worker: &str) -> Option<Rect> {
        self.chips.iter().find(|(_, w, _)| w == worker).map(|(_, _, r)| *r)
    }

    /// The text outside node `i`'s sphere: its kind line and side label.
    pub fn label_rect(&self, i: usize) -> Rect {
        let r = self.captions.get(i).copied().unwrap_or(Rect::NOTHING);
        match self.pills.get(i).copied().flatten() {
            Some(p) => r.union(p.rect),
            None => r,
        }
    }

    /// Place the side labels of names too long for their spheres beside
    /// them, clear of spheres, kind lines, tubes (with the connection map),
    /// combs, sync arcs, device headers and each other, at the size they are
    /// drawn at canvas `zoom` (never under the smallest side-label font). The
    /// device frames hold the labels at 100 %, so they do not change with
    /// the zoom. `view`: the visible part of the canvas (world units), where
    /// the labels should stay.
    pub fn place_labels(&mut self, dc: &DistributedConfig, conn: Option<&ConnectionMap>, zoom: f32, view: Option<Rect>) {
        use nerl_theme::paint::{self, LabelObstacles};
        let drawn = |font: f32| font.max(paint::MIN_SIDE_FONT / zoom.max(0.05));
        let mut obs = LabelObstacles { circles: self.obstacles(), ..Default::default() };
        obs.rects.extend(self.captions.iter().copied().filter(|r| r.is_positive()));
        obs.rects.extend(self.api);
        obs.rects.extend(self.frames.iter().map(|d| Rect::from_min_size(d.min, vec2(d.width(), DEVICE_HEADER))));
        if let Some(cm) = conn {
            let all = self.obstacles();
            let clearance = paint::TubeStyle::dark().clearance;
            for (a, b) in cm.edges() {
                if let (Some((ca, ra)), Some((cb, rb))) = (self.sphere(&a), self.sphere(&b)) {
                    let bend = paint::link_bend(ca, ra, cb, rb, &all, clearance, 1.0);
                    obs.paths.push(paint::sample_curve(&paint::curve_with_bend(ca, ra, cb, rb, bend), 12));
                }
            }
        }
        let comb = self.radii.comb();
        for cl in &dc.clients {
            if let Some((cc, cr)) = self.sphere(&cl.name) {
                let pts: Vec<Pos2> = (0..cl.workers.len()).map(|i| comb.worker(cc, cl.workers.len(), i)).collect();
                obs.paths.extend(paint::comb_lines(cc, cr, &pts, self.radii.worker, comb.bus_gap()));
            }
        }
        for cl in &dc.collaborations {
            for (a, b) in cl.sync_edges() {
                if let (Some(ra), Some(rb)) = (self.chip(&a), self.chip(&b)) {
                    let ((ca, wa), (cb, wb)) = (worker_sphere(ra), worker_sphere(rb));
                    obs.paths.push(paint::sample_curve(&paint::sync_arc_points(ca, wa, cb, wb, 1.0), 12));
                }
            }
        }
        // the main server first, then routers, sources, clients and workers
        let mut order: Vec<usize> = (0..self.nodes.len()).collect();
        order.sort_by_key(|i| match dc.entity_kind(&self.nodes[*i].0) {
            Some(EntityKind::MainServer) => 0,
            Some(EntityKind::Router) => 1,
            Some(EntityKind::Source) => 2,
            _ => 3,
        });
        let mut pills = vec![None; self.nodes.len()];
        // (entity, its side label at 100 %): what the device frames hold
        let mut frame_rects: Vec<(String, Rect)> = Vec::new();
        for i in order {
            let name = &self.nodes[i].0;
            let (c, r) = self.spheres[i];
            let font = size_class(dc.entity_kind(name)).font;
            if paint::name_fits(name, self.radii.font_of_kind(dc.entity_kind(name)), r) {
                continue;
            }
            let size = paint::side_label_size(name, "", drawn(font));
            let below = self.captions[i].is_positive().then_some(self.captions[i].max.y);
            let p = paint::place_side_label_slot(c, r, size, paint::LABEL_GAP, below, &obs, view);
            obs.rects.push(p.rect);
            frame_rects.push((
                self.nodes[i].0.clone(),
                paint::side_label_candidates(c, r, paint::side_label_size(name, "", font), paint::LABEL_GAP, below)[p.slot],
            ));
            pills[i] = Some(p);
        }
        let mut chip_pills = vec![None; self.chips.len()];
        for (k, (_, w, chip)) in self.chips.iter().enumerate() {
            let (c, r) = worker_sphere(*chip);
            if paint::name_fits(w, self.radii.worker_font(), r) {
                continue;
            }
            let tag = worker_tag(dc, w);
            let size = paint::side_label_size(w, &tag, drawn(size::WORKER.font));
            let p = paint::place_side_label_slot(c, r, size, paint::LABEL_GAP, None, &obs, view);
            obs.rects.push(p.rect);
            let at_100 = paint::side_label_candidates(c, r, paint::side_label_size(w, &tag, size::WORKER.font), paint::LABEL_GAP, None);
            frame_rects.push((self.chips[k].0.clone(), at_100[p.slot]));
            chip_pills[k] = Some(p);
        }
        // a device frame holds the side labels of its entities and workers
        self.devices = self.frames.clone();
        for (entity, p) in frame_rects {
            if let Some(d) = dc.device_of(&entity).and_then(|d| self.devices.get_mut(d)) {
                *d = d.union(p.expand(DEVICE_PAD));
            }
        }
        self.pills = pills;
        self.chip_pills = chip_pills;
    }

    pub fn bounds(&self) -> Rect {
        let mut r = Rect::NOTHING;
        for (_, n) in &self.nodes {
            r = r.union(*n);
        }
        for d in &self.devices {
            r = r.union(*d);
        }
        // (device frames hold the side labels at 100 %: the bounds, and so
        // the fitted zoom, never depend on the zoom)
        if r.is_negative() {
            Rect::from_min_size(Pos2::ZERO, vec2(800.0, 500.0))
        } else {
            r
        }
    }
}

/// The collaboration hull (world units): a rounded rect around the member
/// workers, their labels and their sync arcs, with 14 u padding.
pub fn hull_rect(cl: &nerl_model::Collaboration, chips: &[(String, String, Rect)]) -> Option<Rect> {
    let chip = |w: &str| chips.iter().find(|(_, x, _)| x == w).map(|(_, _, r)| *r);
    let mut r = Rect::NOTHING;
    for m in cl.members() {
        if let Some(c) = chip(&m) {
            r = r.union(c);
        }
    }
    if r.is_negative() {
        return None;
    }
    for (a, b) in cl.sync_edges() {
        if let (Some(ra), Some(rb)) = (chip(&a), chip(&b)) {
            let ((ca, wa), (cb, wb)) = (worker_sphere(ra), worker_sphere(rb));
            for p in nerl_theme::paint::sync_arc_points(ca, wa, cb, wb, 1.0) {
                r = r.union(Rect::from_min_max(p, p));
            }
        }
    }
    Some(r.expand(14.0))
}

/// Device box from member node rects (excluding `skip`, the node being dragged).
pub fn device_box(dc: &DistributedConfig, layout: &LayoutStore, idx: usize, nodes: &[(String, Rect)], skip: Option<&str>) -> Rect {
    let d = &dc.devices[idx];
    let mut r = Rect::NOTHING;
    for e in &d.entities {
        if Some(e.as_str()) == skip {
            continue;
        }
        if let Some((_, nr)) = nodes.iter().find(|(n, _)| n == e) {
            r = r.union(*nr);
        }
    }
    if r.is_negative() {
        let a = layout.get(&LayoutStore::device_key(&d.name)).unwrap_or(pos2(40.0 + idx as f32 * 260.0, 40.0));
        return Rect::from_min_size(a, vec2(230.0, 130.0));
    }
    Rect::from_min_max(r.min - vec2(DEVICE_PAD, DEVICE_PAD + DEVICE_HEADER), r.max + vec2(DEVICE_PAD, DEVICE_PAD))
}

/// The scene of the DC at the stored positions, with side labels placed
/// clear of spheres and kind lines (call [`Scene::place_labels`] with the
/// connection map to keep them off the tubes too).
pub fn build(dc: &DistributedConfig, layout: &LayoutStore, skip_in_boxes: Option<&str>) -> Scene {
    let radii = Radii::of(dc);
    let comb = radii.comb();
    let mut nodes = Vec::new();
    let mut spheres = Vec::new();
    let mut captions = Vec::new();
    let mut chips = Vec::new();
    for name in dc.node_names() {
        let p = layout.get(&LayoutStore::entity_key(&name)).unwrap_or(Pos2::ZERO);
        let r = Rect::from_min_size(p, node_size(dc, &name));
        let rad = radii.of_kind(dc.entity_kind(&name));
        let center = p + sphere_offset(dc, &name);
        if let Some(c) = dc.clients.iter().find(|c| c.name == name) {
            for (i, w) in c.workers.iter().enumerate() {
                chips.push((name.clone(), w.clone(), chip_rect_at(comb.worker(center, c.workers.len(), i), radii.worker)));
            }
        }
        captions.push(nerl_theme::paint::caption_rect(center, rad, &caption_of(dc, &name), false, 1.0, 1.0));
        spheres.push((center, rad));
        nodes.push((name, r));
    }
    let mut devices: Vec<Rect> = (0..dc.devices.len()).map(|i| device_box(dc, layout, i, &nodes, skip_in_boxes)).collect();
    // a device also holds the collaboration hulls of its workers (sync arcs, pill)
    for cl in &dc.collaborations {
        let Some(h) = hull_rect(cl, &chips) else { continue };
        let devs: Vec<Option<usize>> =
            cl.members().iter().map(|w| dc.owner_client(w).and_then(|ci| dc.device_of(&dc.clients[ci].name))).collect();
        // (not while one of its clients is being dragged out)
        let dragged_member =
            skip_in_boxes.is_some_and(|sk| dc.clients.iter().any(|c| c.name == sk && c.workers.iter().any(|w| cl.members().contains(w))));
        if let Some(Some(d)) = devs.first().copied() {
            if devs.iter().all(|x| *x == Some(d)) && !dragged_member {
                devices[d] = devices[d].union(h.expand2(vec2(8.0, 16.0)));
            }
        }
    }
    let main = nodes.iter().position(|(n, _)| n == defs::MAIN_SERVER).map(|i| spheres[i]);
    let api_sphere = main.map(|(c, r)| nerl_theme::paint::api_satellite_geom(c, r, 1.0));
    let api = api_sphere.map(|(c, r)| {
        let reach = nerl_theme::paint::API_LABEL_W + if dc.api_split() { 40.0 } else { 0.0 };
        Rect::from_min_max(c - vec2(r + 4.0, r + 4.0), pos2(c.x + r + nerl_theme::paint::LABEL_GAP + reach, c.y + r + 4.0))
    });
    let n = nodes.len();
    let k = chips.len();
    let frames = devices.clone();
    let mut scene =
        Scene { nodes, spheres, devices, chips, api, api_sphere, radii, captions, pills: vec![None; n], chip_pills: vec![None; k], frames };
    scene.place_labels(dc, None, 1.0, None);
    scene
}

/// Whether every entity has a stored position.
pub fn fully_placed(dc: &DistributedConfig, layout: &LayoutStore) -> bool {
    dc.node_names().iter().all(|n| layout.get(&LayoutStore::entity_key(n)).is_some())
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    /// The local example with long, unicode and one-letter names.
    pub(crate) fn long_names() -> (DistributedConfig, ConnectionMap) {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/local_single_machine");
        let mut dc = std::fs::read_to_string(root.join("dc_local_1d_2s_2c_4w.json")).unwrap();
        let mut conn = std::fs::read_to_string(root.join("conn_local_1d_2s_2c_4w.json")).unwrap();
        for (a, b) in [
            ("source_1", "experiment_source_with_long_name_17"),
            ("source_2", "s"),
            ("client_1", "client_αβγ"),
            ("client_2", "edge_client_raspberry_pi_rack_04"),
            ("router_1", "backbone_router_main_hall"),
            ("worker_1", "w"),
            ("worker_3", "federated_worker_long_identifier_03"),
        ] {
            dc = dc
                .replace(&format!("\"{a}\""), &format!("\"{b}\""))
                .replace(&format!("{a},"), &format!("{b},"))
                .replace(&format!(",{a}\""), &format!(",{b}\""));
            conn = conn.replace(&format!("\"{a}\""), &format!("\"{b}\""));
        }
        let (dc, _) = DistributedConfig::from_json_str(&dc).unwrap();
        let conn: serde_json::Value = serde_json::from_str(&conn).unwrap();
        (dc, ConnectionMap::from_value(&conn).unwrap())
    }

    #[test]
    fn spheres_hold_their_names_and_long_names_go_beside_them() {
        let (dc, cm) = long_names();
        assert!(dc.sources.iter().any(|s| s.name == "s") && dc.workers.iter().any(|w| w.name == "w"), "renamed");
        let mut layout = LayoutStore::default();
        super::super::layout::arrange_by_device(&dc, Some(&cm), &mut layout);
        let mut scene = build(&dc, &layout, None);
        scene.place_labels(&dc, Some(&cm), 1.0, None);
        let radii = scene.radii;
        // one radius per role, large enough for every fitting name
        for (i, (name, _)) in scene.nodes.iter().enumerate() {
            let (c, r) = scene.spheres[i];
            let fits = nerl_theme::paint::name_fits(name, radii.font_of_kind(dc.entity_kind(name)), r);
            assert_eq!(scene.pills[i].is_none(), fits, "{name}: a side label exactly when the name does not fit");
            if let Some(p) = scene.pills[i] {
                // beside the sphere, clear of every sphere, kind line and other side label
                for (j, (oc, or)) in scene.obstacles().iter().enumerate() {
                    let near = pos2(oc.x.clamp(p.rect.min.x, p.rect.max.x), oc.y.clamp(p.rect.min.y, p.rect.max.y));
                    assert!((near - *oc).length() >= *or, "{name}: side label over sphere {j}");
                }
                for (j, cap) in scene.captions.iter().enumerate() {
                    assert!(!p.rect.intersects(*cap), "{name}: side label over the kind line of {}", scene.nodes[j].0);
                }
                for (j, q) in scene.pills.iter().enumerate() {
                    if let (Some(q), true) = (q, j != i) {
                        assert!(!p.rect.intersects(q.rect), "{name}: side labels overlap");
                    }
                }
                // inside its device frame, and it selects its entity
                let d = dc.device_of(name).unwrap();
                assert!(scene.devices[d].contains_rect(p.rect), "{name}: side label outside its device frame");
                assert!(scene.label_rect(i).contains(p.rect.center()));
                let _ = c;
            }
        }
        let long: Vec<&str> = scene.nodes.iter().zip(&scene.pills).filter(|(_, p)| p.is_some()).map(|((n, _), _)| n.as_str()).collect();
        assert_eq!(long.len(), 3, "{long:?}");
        // the long worker too
        let k = scene.chips.iter().position(|(_, w, _)| w == "federated_worker_long_identifier_03").unwrap();
        assert!(scene.chip_pills[k].is_some());
        assert!(scene.chip_pills.iter().filter(|p| p.is_some()).count() == 1);
        // workers on the comb never overlap each other (sphere and tag)
        for (a, (_, _, ra)) in scene.chips.iter().enumerate() {
            for (_, _, rb) in scene.chips.iter().skip(a + 1) {
                assert!(!ra.intersects(*rb), "{ra:?} {rb:?}");
            }
        }
    }

    #[test]
    fn default_names_fit_and_rows_stay_even() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/local_single_machine");
        let (dc, _) = DistributedConfig::from_json_str(&std::fs::read_to_string(root.join("dc_local_1d_2s_2c_4w.json")).unwrap()).unwrap();
        let layout = {
            let mut l = LayoutStore::default();
            super::super::layout::arrange_by_device(&dc, None, &mut l);
            l
        };
        let scene = build(&dc, &layout, None);
        assert!(scene.pills.iter().all(Option::is_none) && scene.chip_pills.iter().all(Option::is_none), "every default name fits");
        // every client the same size, every worker the same size
        let r_of = |n: &str| scene.sphere(n).unwrap().1;
        assert_eq!(r_of("client_1"), r_of("client_2"));
        assert_eq!(r_of("source_1"), r_of("source_2"));
        assert!(scene.chips.iter().all(|(_, _, c)| (worker_sphere(*c).1 - scene.radii.worker).abs() < 1e-3));
        // the main server is the largest
        assert!(r_of(defs::MAIN_SERVER) > r_of("router_1"));
    }
}
