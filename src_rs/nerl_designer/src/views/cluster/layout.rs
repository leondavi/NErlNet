//! Automatic layouts for the cluster canvas.

use super::model::{node_size, DEVICE_HEADER, DEVICE_PAD, NODE_W};
use crate::layout_store::LayoutStore;
use egui::{pos2, Pos2};
use indexmap::IndexSet;
use nerl_model::{defs, ConnectionMap, DistributedConfig, EntityKind};
use std::collections::{HashMap, VecDeque};

const COL_GAP: f32 = 22.0;
const ROW_GAP: f32 = 22.0;
const DEVICE_GAP: f32 = 56.0;

/// Routers in walking order: depth-first over router-to-router links from
/// the router of the main server, so a ring comes out in ring order.
fn router_walk(dc: &DistributedConfig, conn: Option<&ConnectionMap>) -> Vec<String> {
    let names: Vec<String> = dc.routers.iter().map(|r| r.name.clone()).collect();
    let Some(cm) = conn else { return names };
    let adj = cm.adjacency();
    let start = names.iter().find(|r| adj.get(*r).is_some_and(|n| n.iter().any(|x| x == defs::MAIN_SERVER))).or(names.first()).cloned();
    let mut out: Vec<String> = Vec::new();
    let mut stack: Vec<String> = start.into_iter().collect();
    while let Some(r) = stack.pop() {
        if out.contains(&r) {
            continue;
        }
        out.push(r.clone());
        let mut next: Vec<String> = adj.get(&r).into_iter().flatten().filter(|n| names.contains(n) && !out.contains(n)).cloned().collect();
        next.sort();
        next.reverse(); // the smallest name is walked first
        stack.extend(next);
    }
    let rest: Vec<String> = names.into_iter().filter(|n| !out.contains(n)).collect();
    out.extend(rest);
    out
}

/// Order entities of a device into rows: servers, routers, sources, clients.
/// Four or more routers snake over two rows (the second reversed), so a ring
/// is drawn as a loop.
fn rows_of(dc: &DistributedConfig, entities: &[String], walk: &[String]) -> Vec<Vec<String>> {
    let rank = |k: Option<EntityKind>| match k {
        Some(EntityKind::MainServer) => 0,
        Some(EntityKind::Router) => 1,
        Some(EntityKind::Source) => 2,
        _ => 3,
    };
    let mut rows: Vec<Vec<String>> = vec![Vec::new(); 4];
    // the API endpoint is drawn inside the main server node
    for e in entities.iter().filter(|e| e.as_str() != defs::API_SERVER) {
        rows[rank(dc.entity_kind(e))].push(e.clone());
    }
    rows[1].sort_by_key(|r| walk.iter().position(|w| w == r).unwrap_or(usize::MAX));
    if rows[1].len() >= 4 {
        let half = rows[1].len().div_ceil(2);
        let mut second = rows[1].split_off(half);
        second.reverse();
        rows.insert(2, second);
    }
    rows.retain(|r| !r.is_empty());
    rows
}

/// Lowest point of the sync arcs between workers of the clients in `chunk`
/// (world units), when there are any.
fn sync_bottom(dc: &DistributedConfig, layout: &LayoutStore, chunk: &[String]) -> Option<f32> {
    let radii = super::model::Radii::of(dc);
    let comb = radii.comb();
    let wr = radii.worker;
    let center_of = |w: &str| -> Option<Pos2> {
        let ci = dc.owner_client(w)?;
        let c = &dc.clients[ci];
        if !chunk.contains(&c.name) {
            return None;
        }
        let p = layout.get(&LayoutStore::entity_key(&c.name))? + super::model::sphere_offset(dc, &c.name);
        let i = c.workers.iter().position(|x| x == w)?;
        Some(comb.worker(p, c.workers.len(), i))
    };
    let mut bottom: Option<f32> = None;
    for cl in &dc.collaborations {
        for (a, b) in cl.sync_edges() {
            if let (Some(pa), Some(pb)) = (center_of(&a), center_of(&b)) {
                let cp = nerl_theme::paint::sync_arc_points(pa, wr, pb, wr, 1.0);
                let y = cp.iter().map(|p| p.y).fold(f32::MIN, f32::max);
                bottom = Some(bottom.map_or(y, |v: f32| v.max(y)));
            }
        }
    }
    bottom
}

/// Centre x of the already placed link neighbours of `e` (routers above it).
fn neighbour_x(
    dc: &DistributedConfig,
    layout: &LayoutStore,
    adj: &HashMap<String, IndexSet<String>>,
    placed: &[String],
    e: &str,
) -> Option<f32> {
    let xs: Vec<f32> = adj
        .get(e)
        .into_iter()
        .flatten()
        .filter(|n| placed.contains(n))
        .filter_map(|n| layout.get(&LayoutStore::entity_key(n)).map(|p| p.x + node_size(dc, n).x / 2.0))
        .collect();
    (!xs.is_empty()).then(|| xs.iter().sum::<f32>() / xs.len() as f32)
}

/// Left edges for a row of nodes that want to be centred at `targets` (in
/// row order, sorted by target): as close to their targets as the order
/// allows, never overlapping, never left of `min_x`.
pub fn settle_row(targets: &[(f32, f32)], min_x: f32, gap: f32) -> Vec<f32> {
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
        cs.push(Cluster { first: i, len: 1, width, desire: center - width / 2.0 });
        while cs.len() > 1 {
            let n = cs.len();
            let (prev_end, cur_start) = (start_of(&cs[n - 2]) + cs[n - 2].width + gap, start_of(&cs[n - 1]));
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

/// Lay out a group of entities in role rows starting at `origin`; returns its size.
///
/// Sources and clients sit under the router(s) they link to (their order
/// follows the routers' and each is placed as close to its router's column
/// as the row allows), so links stay short and straight; the main server is
/// moved above its router afterwards.
fn place_group(
    dc: &DistributedConfig,
    layout: &mut LayoutStore,
    entities: &[String],
    origin: Pos2,
    max_cols: usize,
    walk: &[String],
    adj: &HashMap<String, IndexSet<String>>,
) -> egui::Vec2 {
    let mut y = origin.y;
    let mut width: f32 = 0.0;
    let mut placed: Vec<String> = Vec::new();
    for mut row in rows_of(dc, entities, walk) {
        let attached = !matches!(dc.entity_kind(&row[0]), Some(EntityKind::Router | EntityKind::MainServer));
        if attached {
            // order by the routers' columns (entities without a placed router keep their order, last)
            let key = |e: &String| neighbour_x(dc, layout, adj, &placed, e).unwrap_or(f32::MAX);
            row.sort_by(|a, b| key(a).total_cmp(&key(b)));
        }
        // a snaking router row keeps its pair of rows aligned
        let cols = match dc.entity_kind(&row[0]) {
            Some(EntityKind::Router) => max_cols.max(row.len().min(4)),
            // clients stay on one row (up to six): their combs and sync arcs hang below
            Some(EntityKind::Client) => max_cols.max(6),
            _ => max_cols,
        };
        for chunk in row.chunks(cols.max(1)) {
            let mut h: f32 = 0.0;
            let mut fallback = origin.x;
            let targets: Vec<(f32, f32)> = chunk
                .iter()
                .map(|e| {
                    let w = node_size(dc, e).x;
                    let t = if attached { neighbour_x(dc, layout, adj, &placed, e) } else { None };
                    let c = t.unwrap_or(fallback + w / 2.0);
                    fallback = c + w / 2.0 + COL_GAP;
                    (c, w)
                })
                .collect();
            let xs = settle_row(&targets, origin.x, COL_GAP);
            let mut right = origin.x;
            for (e, x) in chunk.iter().zip(xs) {
                layout.set(LayoutStore::entity_key(e), pos2(x, y));
                let s = node_size(dc, e);
                right = right.max(x + s.x);
                h = h.max(s.y);
            }
            placed.extend(chunk.iter().cloned());
            width = width.max(right - origin.x);
            // room below the worker combs for the collaboration's sync arcs and hull pill
            let bottom = sync_bottom(dc, layout, chunk).map_or(y + h, |b| (b + 30.0).max(y + h));
            y = bottom + ROW_GAP;
        }
    }
    // a router alone on its row moves over the sources and clients it links to (a star's fan
    // becomes symmetric and short)
    for row in rows_of(dc, entities, walk) {
        if let [r] = row.as_slice() {
            if dc.entity_kind(r) == Some(EntityKind::Router) {
                let kids: Vec<String> = placed
                    .iter()
                    .filter(|p| !matches!(dc.entity_kind(p), Some(EntityKind::Router | EntityKind::MainServer)))
                    .cloned()
                    .collect();
                if let (Some(cx), Some(p)) = (neighbour_x(dc, layout, adj, &kids, r), layout.get(&LayoutStore::entity_key(r))) {
                    let w = node_size(dc, r).x;
                    layout.set(LayoutStore::entity_key(r), pos2((cx - w / 2.0).max(origin.x), p.y));
                }
            }
        }
    }
    // the main server above the router(s) it links to
    if let Some(ms) = entities.iter().find(|e| e.as_str() == defs::MAIN_SERVER) {
        let others: Vec<String> = placed.iter().filter(|p| p.as_str() != defs::MAIN_SERVER).cloned().collect();
        if let (Some(cx), Some(p)) = (neighbour_x(dc, layout, adj, &others, ms), layout.get(&LayoutStore::entity_key(ms))) {
            let w = node_size(dc, ms).x;
            let x = (cx - w / 2.0).max(origin.x);
            layout.set(LayoutStore::entity_key(ms), pos2(x, p.y));
            width = width.max(x + w - origin.x);
        }
    }
    egui::vec2(width.max(NODE_W), (y - origin.y - ROW_GAP).max(0.0))
}

/// Devices on a grid; entities grouped by role inside each device.
pub fn arrange_by_device(dc: &DistributedConfig, conn: Option<&ConnectionMap>, layout: &mut LayoutStore) {
    let walk = router_walk(dc, conn);
    let adj = conn.map(|c| c.adjacency()).unwrap_or_default();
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
        let size =
            if d.entities.is_empty() { egui::vec2(194.0, 80.0) } else { place_group(dc, layout, &d.entities, origin, 4, &walk, &adj) };
        x += size.x + 2.0 * DEVICE_PAD + DEVICE_GAP;
        row_h = row_h.max(size.y);
    }
    // unplaced entities in a strip below
    let placed: Vec<&String> = dc.devices.iter().flat_map(|d| d.entities.iter()).collect();
    let unplaced: Vec<String> = dc.node_names().into_iter().filter(|e| !placed.contains(&e)).collect();
    if !unplaced.is_empty() {
        let origin = pos2(40.0 + DEVICE_PAD, y + row_h + DEVICE_GAP + 2.0 * DEVICE_PAD + DEVICE_HEADER);
        place_group(dc, layout, &unplaced, origin, 6, &walk, &adj);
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
    for e in dc.node_names() {
        let d = depth.get(&e).copied().unwrap_or(max_d + 1);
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
    for e in dc.node_names() {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rows_settle_next_to_their_targets() {
        // two nodes that want the same column, a third far right
        // two nodes that want the same column share it (centred on it), a third far right
        let xs = settle_row(&[(100.0, 80.0), (100.0, 80.0), (500.0, 80.0)], 0.0, 20.0);
        assert_eq!(xs, vec![10.0, 110.0, 460.0]);
        // never left of the group's edge
        assert_eq!(settle_row(&[(10.0, 80.0)], 40.0, 20.0), vec![40.0]);
    }

    /// Arrange centres the sources and clients of a router under it (a ring and a star).
    #[test]
    fn attached_entities_sit_under_their_router() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/routing_ring");
        let dc =
            nerl_model::DistributedConfig::from_json_str(&std::fs::read_to_string(root.join("dc_ring4_ecmp.json")).unwrap()).unwrap().0;
        let cm = nerl_model::ConnectionMap::from_json_str(&std::fs::read_to_string(root.join("conn_ring4.json")).unwrap()).unwrap();
        let star = nerl_model::generate::generate(&(nerl_model::generate::COLLAB_PRESETS[0].build)());
        for (dc, cm) in [(dc, cm), (star.dc.unwrap(), star.conn.unwrap())] {
            let mut layout = LayoutStore::default();
            arrange_by_device(&dc, Some(&cm), &mut layout);
            let adj = cm.adjacency();
            let cx = |n: &str| layout.get(&LayoutStore::entity_key(n)).unwrap().x + node_size(&dc, n).x / 2.0;
            for r in dc.routers.iter().map(|r| r.name.clone()) {
                // entities linked to this router only
                let kids: Vec<String> = adj
                    .get(&r)
                    .into_iter()
                    .flatten()
                    .filter(|n| dc.sources.iter().any(|s| &s.name == *n) || dc.clients.iter().any(|c| &c.name == *n))
                    .filter(|n| adj.get(*n).is_some_and(|l| l.iter().filter(|x| dc.routers.iter().any(|q| &q.name == *x)).count() == 1))
                    .cloned()
                    .collect();
                if kids.is_empty() {
                    continue;
                }
                let mean = kids.iter().map(|k| cx(k)).sum::<f32>() / kids.len() as f32;
                assert!(
                    (mean - cx(&r)).abs() <= NODE_W / 2.0 + COL_GAP,
                    "{r}: its entities are centred at {mean}, the router at {}",
                    cx(&r)
                );
            }
        }
    }
}
