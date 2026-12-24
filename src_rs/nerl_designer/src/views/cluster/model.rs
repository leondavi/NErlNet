//! Geometry of the cluster canvas, computed from the DC and stored positions.
//!
//! Positions live in canvas ("world") coordinates; device boxes are derived
//! from the entities placed on them.

use crate::layout_store::LayoutStore;
use egui::{pos2, vec2, Color32, Pos2, Rect, Vec2};
use nerl_model::{defs, DistributedConfig, EntityKind};
use nerl_theme::palette::role;

/// Width of an entity node: room for its label below the sphere.
pub const NODE_W: f32 = 160.0;
/// Space above a sphere (hover scale, selection ring).
pub const TOP_PAD: f32 = 10.0;
/// Label block below a sphere: gap, name and kind line.
pub const LABEL_H: f32 = 42.0;
/// Sphere radii (world units, `nerl_theme::sphere::radius`).
pub const R_MAIN: f32 = nerl_theme::paint::radius::MAIN;
pub const R_ROUTER: f32 = nerl_theme::paint::radius::ROUTER;
pub const R_CLIENT: f32 = nerl_theme::paint::radius::CLIENT;
pub const R_SOURCE: f32 = nerl_theme::paint::radius::SOURCE;
/// Radius of a worker sphere.
pub const WORKER_R: f32 = nerl_theme::paint::radius::WORKER;
/// The comb under a client: bus and first worker row below the client
/// centre, row pitch, worker pitch and workers per row.
pub const COMB_BUS: f32 = nerl_theme::paint::comb::BUS;
pub const COMB_ROW: f32 = nerl_theme::paint::comb::ROW;
pub const COMB_ROW_PITCH: f32 = nerl_theme::paint::comb::ROW_PITCH;
pub const COMB_PITCH: f32 = nerl_theme::paint::comb::PITCH;
pub const COMB_PER_ROW: usize = nerl_theme::paint::comb::PER_ROW;
/// Room a worker's label takes right of its sphere (world units).
pub const WORKER_LABEL_W: f32 = 116.0;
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

/// Sphere radius of an entity kind (world units).
pub fn sphere_radius(k: Option<EntityKind>) -> f32 {
    match k {
        Some(EntityKind::MainServer) | Some(EntityKind::ApiServer) => R_MAIN,
        Some(EntityKind::Router) => R_ROUTER,
        Some(EntityKind::Source) => R_SOURCE,
        _ => R_CLIENT,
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
    (n.clamp(1, COMB_PER_ROW), n.div_ceil(COMB_PER_ROW).max(1))
}

/// Extent of a client node left and right of its sphere centre.
fn client_extent(n: usize) -> (f32, f32) {
    if n == 0 {
        return (NODE_W / 2.0, NODE_W / 2.0);
    }
    let (cols, _) = comb_shape(n);
    let half = (cols as f32 - 1.0) / 2.0 * COMB_PITCH;
    ((half + 24.0 + WORKER_R + 8.0).max(NODE_W / 2.0), (half - 24.0 + WORKER_R + 6.0 + WORKER_LABEL_W).max(NODE_W / 2.0))
}

/// Offset of the sphere centre from the node rect's top-left corner.
pub fn sphere_offset(dc: &DistributedConfig, name: &str) -> Vec2 {
    let kind = dc.entity_kind(name);
    let r = sphere_radius(kind);
    let left = match kind {
        Some(EntityKind::Client) => client_extent(workers_of(dc, name)).0,
        _ => NODE_W / 2.0,
    };
    let top = match kind {
        // room above for the API satellite
        Some(EntityKind::MainServer) => {
            let (c, sr) = nerl_theme::paint::api_satellite_geom(Pos2::ZERO, R_MAIN, 1.0);
            (TOP_PAD + r).max(-c.y + sr + TOP_PAD)
        }
        _ => TOP_PAD + r,
    };
    vec2(left, top)
}

fn workers_of(dc: &DistributedConfig, client: &str) -> usize {
    dc.clients.iter().find(|c| c.name == client).map(|c| c.workers.len()).unwrap_or(0)
}

/// The label block under a sphere (world coordinates, for hit-testing).
pub fn label_rect(center: Pos2, r: f32) -> Rect {
    Rect::from_min_size(pos2(center.x - 56.0, center.y + r + 6.0), vec2(112.0, LABEL_H - 8.0))
}

/// Size of an entity node: sphere and label; clients grow with their worker
/// comb, the main server reaches up and right for its API satellite.
pub fn node_size(dc: &DistributedConfig, name: &str) -> Vec2 {
    let kind = dc.entity_kind(name);
    let r = sphere_radius(kind);
    let off = sphere_offset(dc, name);
    let h = off.y + r + LABEL_H;
    match kind {
        Some(EntityKind::Client) => {
            let n = workers_of(dc, name);
            let (l, rt) = client_extent(n);
            let h = if n > 0 {
                let (_, rows) = comb_shape(n);
                off.y + COMB_ROW + (rows - 1) as f32 * COMB_ROW_PITCH + WORKER_R + 10.0
            } else {
                h
            };
            vec2(l + rt, h)
        }
        Some(EntityKind::MainServer) => {
            let (c, sr) = nerl_theme::paint::api_satellite_geom(Pos2::ZERO, R_MAIN, 1.0);
            let reach = c.x + sr + 6.0 + nerl_theme::paint::API_LABEL_W + if dc.api_split() { 40.0 } else { 0.0 };
            vec2(NODE_W / 2.0 + reach.max(NODE_W / 2.0), h)
        }
        _ => vec2(NODE_W, h),
    }
}

/// Centre of worker `i` of a client with `n` workers whose sphere is at `c`.
pub fn worker_center(c: Pos2, n: usize, i: usize) -> Pos2 {
    nerl_theme::paint::comb_worker(c, n, i)
}

/// The worker unit (sphere and label) around a worker centre: the chip rect
/// used for hit-testing and collaboration hulls.
pub fn chip_rect_at(w: Pos2) -> Rect {
    Rect::from_min_max(pos2(w.x - WORKER_R - 4.0, w.y - WORKER_R - 4.0), pos2(w.x + WORKER_R + 6.0 + WORKER_LABEL_W, w.y + WORKER_R + 4.0))
}

/// The worker sphere of a chip rect.
pub fn worker_sphere(chip: Rect) -> (Pos2, f32) {
    (pos2(chip.min.x + WORKER_R + 4.0, chip.center().y), WORKER_R)
}

/// Computed scene geometry.
pub struct Scene {
    /// entity name → rect
    pub nodes: Vec<(String, Rect)>,
    /// sphere centre and radius of each node (same order as `nodes`)
    pub spheres: Vec<(Pos2, f32)>,
    /// device index → box rect
    pub devices: Vec<Rect>,
    /// (client, worker, chip rect)
    pub chips: Vec<(String, String, Rect)>,
    /// Hit rect of the main server's API satellite and its label.
    pub api: Option<Rect>,
    /// Centre and radius of the API satellite.
    pub api_sphere: Option<(Pos2, f32)>,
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

    pub fn bounds(&self) -> Rect {
        let mut r = Rect::NOTHING;
        for (_, n) in &self.nodes {
            r = r.union(*n);
        }
        for d in &self.devices {
            r = r.union(*d);
        }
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

pub fn build(dc: &DistributedConfig, layout: &LayoutStore, skip_in_boxes: Option<&str>) -> Scene {
    let mut nodes = Vec::new();
    let mut spheres = Vec::new();
    let mut chips = Vec::new();
    for name in dc.node_names() {
        let p = layout.get(&LayoutStore::entity_key(&name)).unwrap_or(Pos2::ZERO);
        let r = Rect::from_min_size(p, node_size(dc, &name));
        let rad = sphere_radius(dc.entity_kind(&name));
        let center = p + sphere_offset(dc, &name);
        if let Some(c) = dc.clients.iter().find(|c| c.name == name) {
            for (i, w) in c.workers.iter().enumerate() {
                chips.push((name.clone(), w.clone(), chip_rect_at(worker_center(center, c.workers.len(), i))));
            }
        }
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
        Rect::from_min_max(c - vec2(r + 4.0, r + 4.0), pos2(c.x + r + 6.0 + reach, c.y + r + 4.0))
    });
    Scene { nodes, spheres, devices, chips, api, api_sphere }
}

/// Whether every entity has a stored position.
pub fn fully_placed(dc: &DistributedConfig, layout: &LayoutStore) -> bool {
    dc.node_names().iter().all(|n| layout.get(&LayoutStore::entity_key(n)).is_some())
}
