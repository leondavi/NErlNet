//! Geometry of the cluster canvas, computed from the DC and stored positions.
//!
//! Positions live in canvas ("world") coordinates; device boxes are derived
//! from the entities placed on them.

use crate::layout_store::LayoutStore;
use egui::{pos2, vec2, Color32, Pos2, Rect, Vec2};
use nerl_model::{defs, DistributedConfig, EntityKind};
use nerl_theme::palette::role;

pub const NODE_W: f32 = 184.0;
pub const NODE_H: f32 = 60.0;
pub const CHIP_H: f32 = 26.0;
pub const DEVICE_PAD: f32 = 18.0;
pub const DEVICE_HEADER: f32 = 30.0;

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

/// Extra height of the main server node for its docked API endpoint.
pub const API_H: f32 = 30.0;

/// Size of an entity node (clients grow with their worker chips, the main
/// server carries its API endpoint).
pub fn node_size(dc: &DistributedConfig, name: &str) -> Vec2 {
    match dc.entity_kind(name) {
        Some(EntityKind::Client) => {
            let n = dc.clients.iter().find(|c| c.name == name).map(|c| c.workers.len()).unwrap_or(0);
            vec2(NODE_W, NODE_H + 10.0 + n as f32 * CHIP_H)
        }
        Some(EntityKind::MainServer) => vec2(NODE_W, NODE_H + API_H),
        _ => vec2(NODE_W, NODE_H),
    }
}

/// The API endpoint pill of a main server node rect (world coordinates);
/// `wide` leaves room for the "on another device" note.
pub fn api_rect(node: Rect, wide: bool) -> Rect {
    nerl_theme::paint::api_port_rect(Rect::from_min_size(node.min, vec2(node.width(), NODE_H)), 1.0, wide)
}

/// Computed scene geometry.
pub struct Scene {
    /// entity name → rect
    pub nodes: Vec<(String, Rect)>,
    /// device index → box rect
    pub devices: Vec<Rect>,
    /// (client, worker, chip rect)
    pub chips: Vec<(String, String, Rect)>,
    /// The main server's API endpoint pill (part of the main server node).
    pub api: Option<Rect>,
}

impl Scene {
    pub fn node(&self, name: &str) -> Option<Rect> {
        self.nodes.iter().find(|(n, _)| n == name).map(|(_, r)| *r)
    }

    pub fn chip(&self, worker: &str) -> Option<Rect> {
        self.chips.iter().find(|(_, w, _)| w == worker).map(|(_, _, r)| *r)
    }

    /// The node an entity is drawn in: `apiServer` lives in the main server's.
    pub fn node_of(&self, name: &str) -> Option<Rect> {
        self.node(if name == defs::API_SERVER { defs::MAIN_SERVER } else { name })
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
    let mut chips = Vec::new();
    for name in dc.node_names() {
        let p = layout.get(&LayoutStore::entity_key(&name)).unwrap_or(Pos2::ZERO);
        let r = Rect::from_min_size(p, node_size(dc, &name));
        if let Some(c) = dc.clients.iter().find(|c| c.name == name) {
            for (i, w) in c.workers.iter().enumerate() {
                let top = r.min.y + NODE_H + 6.0 + i as f32 * CHIP_H;
                chips.push((name.clone(), w.clone(), Rect::from_min_size(pos2(r.min.x + 16.0, top), vec2(NODE_W - 32.0, CHIP_H - 5.0))));
            }
        }
        nodes.push((name, r));
    }
    let devices = (0..dc.devices.len()).map(|i| device_box(dc, layout, i, &nodes, skip_in_boxes)).collect();
    let api = nodes.iter().find(|(n, _)| n == defs::MAIN_SERVER).map(|(_, r)| api_rect(*r, dc.api_split()));
    Scene { nodes, devices, chips, api }
}

/// Whether every entity has a stored position.
pub fn fully_placed(dc: &DistributedConfig, layout: &LayoutStore) -> bool {
    dc.node_names().iter().all(|n| layout.get(&LayoutStore::entity_key(n)).is_some())
}
