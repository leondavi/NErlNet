//! Automatic layouts for the cluster canvas.

use super::model::{node_size, DEVICE_HEADER, DEVICE_PAD, NODE_W};
use crate::layout_store::LayoutStore;
use egui::{pos2, Pos2};
use nerl_model::{defs, ConnectionMap, DistributedConfig, EntityKind};
use std::collections::{HashMap, VecDeque};

const COL_GAP: f32 = 22.0;
const ROW_GAP: f32 = 22.0;
const DEVICE_GAP: f32 = 56.0;

/// Order entities of a device into rows: servers, routers, sources, clients.
fn rows_of(dc: &DistributedConfig, entities: &[String]) -> Vec<Vec<String>> {
    let rank = |k: Option<EntityKind>| match k {
        Some(EntityKind::MainServer) | Some(EntityKind::ApiServer) => 0,
        Some(EntityKind::Router) => 1,
        Some(EntityKind::Source) => 2,
        _ => 3,
    };
    let mut rows: Vec<Vec<String>> = vec![Vec::new(); 4];
    for e in entities {
        rows[rank(dc.entity_kind(e))].push(e.clone());
    }
    rows.retain(|r| !r.is_empty());
    rows
}

/// Lay out a group of entities in role rows starting at `origin`; returns its size.
fn place_group(dc: &DistributedConfig, layout: &mut LayoutStore, entities: &[String], origin: Pos2, max_cols: usize) -> egui::Vec2 {
    let mut y = origin.y;
    let mut width: f32 = 0.0;
    for row in rows_of(dc, entities) {
        for chunk in row.chunks(max_cols.max(1)) {
            let mut x = origin.x;
            let mut h: f32 = 0.0;
            for e in chunk {
                layout.set(LayoutStore::entity_key(e), pos2(x, y));
                let s = node_size(dc, e);
                x += s.x + COL_GAP;
                h = h.max(s.y);
            }
            width = width.max(x - origin.x - COL_GAP);
            y += h + ROW_GAP;
        }
    }
    egui::vec2(width.max(NODE_W), (y - origin.y - ROW_GAP).max(0.0))
}

/// Devices on a grid; entities grouped by role inside each device.
pub fn arrange_by_device(dc: &DistributedConfig, layout: &mut LayoutStore) {
    let n = dc.devices.len();
    let cols = ((n as f32).sqrt().ceil() as usize).max(1);
    let mut x = 40.0;
    let mut y = 40.0 + DEVICE_HEADER + DEVICE_PAD;
    let mut row_h: f32 = 0.0;
    for (i, d) in dc.devices.iter().enumerate() {
        if i > 0 && i % cols == 0 {
            x = 40.0;
            y += row_h + DEVICE_GAP + DEVICE_HEADER + 2.0 * DEVICE_PAD;
            row_h = 0.0;
        }
        let origin = pos2(x + DEVICE_PAD, y);
        layout.set(LayoutStore::device_key(&d.name), pos2(x, y - DEVICE_HEADER - DEVICE_PAD));
        let size = if d.entities.is_empty() { egui::vec2(194.0, 80.0) } else { place_group(dc, layout, &d.entities, origin, 3) };
        x += size.x + 2.0 * DEVICE_PAD + DEVICE_GAP;
        row_h = row_h.max(size.y);
    }
    // unplaced entities in a strip below
    let placed: Vec<&String> = dc.devices.iter().flat_map(|d| d.entities.iter()).collect();
    let unplaced: Vec<String> = dc.entity_names().into_iter().filter(|e| !placed.contains(&e)).collect();
    if !unplaced.is_empty() {
        let origin = pos2(40.0 + DEVICE_PAD, y + row_h + DEVICE_GAP + 2.0 * DEVICE_PAD + DEVICE_HEADER);
        place_group(dc, layout, &unplaced, origin, 6);
    }
}

/// Layered by hop distance from the main server (through the links).
pub fn arrange_topology(dc: &DistributedConfig, conn: Option<&ConnectionMap>, layout: &mut LayoutStore) {
    let adj = conn.map(|c| c.adjacency()).unwrap_or_default();
    let mut depth: HashMap<String, usize> = HashMap::new();
    let mut q = VecDeque::from([(defs::MAIN_SERVER.to_string(), 0usize)]);
    depth.insert(defs::MAIN_SERVER.into(), 0);
    while let Some((n, d)) = q.pop_front() {
        for m in adj.get(&n).into_iter().flatten() {
            if !depth.contains_key(m) {
                depth.insert(m.clone(), d + 1);
                q.push_back((m.clone(), d + 1));
            }
        }
    }
    let max_d = depth.values().copied().max().unwrap_or(0);
    let mut cols: Vec<Vec<String>> = vec![Vec::new(); max_d + 2];
    for e in dc.entity_names() {
        let d = match depth.get(&e) {
            Some(d) => *d,
            None if e == defs::API_SERVER => 0,
            None => max_d + 1,
        };
        cols[d].push(e);
    }
    let mut x = 60.0;
    for col in cols.into_iter().filter(|c| !c.is_empty()) {
        let mut y = 60.0;
        for e in &col {
            layout.set(LayoutStore::entity_key(e), pos2(x, y));
            y += node_size(dc, e).y + ROW_GAP + 10.0;
        }
        x += NODE_W + 110.0;
    }
}

/// Give any entity without a position a spot next to its device.
pub fn place_missing(dc: &DistributedConfig, layout: &mut LayoutStore) {
    let mut fallback_y = 40.0;
    for e in dc.entity_names() {
        let key = LayoutStore::entity_key(&e);
        if layout.get(&key).is_some() {
            continue;
        }
        let anchor = dc
            .device_of(&e)
            .and_then(|d| dc.devices[d].entities.iter().filter(|x| **x != e).find_map(|x| layout.get(&LayoutStore::entity_key(x))))
            .map(|p| p + egui::vec2(0.0, 80.0));
        let p = anchor.unwrap_or_else(|| {
            fallback_y += 70.0;
            pos2(-220.0, fallback_y)
        });
        layout.set(key, p);
    }
}
