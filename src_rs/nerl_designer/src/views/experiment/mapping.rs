//! Source → worker mapping of a phase, the centrepiece of the phase editor.
//!
//! * **Canvas** – data slices on the left (source type icon, rows, precision,
//!   sending policy and what it means per worker), target workers on the
//!   right grouped by client (backend badges, collapsible), curved lines in
//!   the slice colour. Drag from a slice to a worker or a client to connect;
//!   click a worker / client with slices selected to toggle; click a line to
//!   disconnect; hover highlights; Shift-click selects several slices.
//! * **Matrix** – slices × workers check boxes grouped by client, with
//!   row / column "all" toggles, for large clusters.
//!
//! Both edit only the comma separated `workers` list of each source piece.

use super::common::{self, faint, int, pct};
use super::{Env, ExperimentView};
use egui::{Align, Align2, Color32, CornerRadius, CursorIcon, FontId, Layout, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2};
use nerl_model::experiment_plan::{self as plan, Policy};
use nerl_model::{Experiment, Phase, Severity};
use nerl_theme::palette::{self, alpha};
use nerl_theme::{anim, colors, icons, paint, ThemeMode};
use std::collections::HashSet;

const NODE_W: f32 = 268.0;
const NODE_H: f32 = 88.0;
const NODE_GAP: f32 = 12.0;
const CARD_W: f32 = 290.0;
const HEADER_H: f32 = 36.0;
const ROW_H: f32 = 28.0;
const CARD_GAP: f32 = 12.0;
/// Clusters with more workers start with their clients collapsed.
const COLLAPSE_ABOVE: usize = 16;

/// Canvas / matrix state.
#[derive(Default)]
pub struct MappingState {
    pub matrix: bool,
    pub collapsed: HashSet<String>,
    /// Worker count the collapse state was initialised for.
    initialised: Option<usize>,
    drag_from: Option<usize>,
    hint: Option<String>,
}

/// A group of target workers (a client, or workers outside every client).
struct Group {
    name: String,
    workers: Vec<String>,
    /// Not a real client (unassigned / unknown workers).
    virtual_group: bool,
}

fn groups(env: &Env, p: &Phase) -> Vec<Group> {
    let mut out: Vec<Group> =
        env.clients.iter().map(|(c, ws)| Group { name: c.clone(), workers: ws.clone(), virtual_group: false }).collect();
    let listed: HashSet<&String> = env.clients.iter().flat_map(|(_, ws)| ws).collect();
    let orphans: Vec<String> = env.workers.iter().filter(|w| !listed.contains(w)).cloned().collect();
    if !orphans.is_empty() {
        out.push(Group { name: "Without client".into(), workers: orphans, virtual_group: true });
    }
    let mut unknown: Vec<String> = Vec::new();
    for sp in &p.pieces {
        for w in sp.worker_list() {
            if !env.workers.contains(&w) && !unknown.contains(&w) {
                unknown.push(w);
            }
        }
    }
    if !unknown.is_empty() {
        out.push(Group { name: "Not in the cluster".into(), workers: unknown, virtual_group: true });
    }
    out
}

/// The "Source → workers" section of the phase editor.
pub fn section(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env, pi: usize) {
    let c = colors(ThemeMode::of_ui(ui));
    if v.mapping.initialised != Some(env.workers.len()) {
        v.mapping.initialised = Some(env.workers.len());
        v.mapping.collapsed =
            if env.workers.len() > COLLAPSE_ABOVE { env.clients.iter().map(|(c, _)| c.clone()).collect() } else { HashSet::new() };
    }
    v.anchor_named(ui, "mapping");
    ui.horizontal(|ui| {
        ui.label(RichText::new(format!("{}  Sources → target workers", icons::FLOW_ARROW)).size(14.5).color(c.text));
        ui.label(faint(
            ui,
            if v.mapping.matrix {
                "tick who receives each slice"
            } else {
                "drag from a slice to a worker or client · click a line to disconnect"
            },
        ));
        ui.with_layout(Layout::right_to_left(Align::Center), |ui| {
            let mut mode = if v.mapping.matrix { "matrix".to_string() } else { "canvas".to_string() };
            if common::segmented(
                ui,
                &mut mode,
                &[("matrix", format!("{} Matrix", icons::GRID_FOUR)), ("canvas", format!("{} Canvas", icons::GRAPH))],
            ) {
                v.mapping.matrix = mode == "matrix";
            }
        });
    });
    ui.add_space(4.0);
    let order = env.workers.clone();
    ui.horizontal_wrapped(|ui| {
        let has_pieces = !e.phases[pi].pieces.is_empty();
        ui.add_enabled_ui(has_pieces && !env.workers.is_empty(), |ui| {
            if common::action_button(ui, icons::LINK, "Connect all", "Every slice of this phase goes to every worker").clicked() {
                plan::connect_all(&mut e.phases[pi], &order);
            }
            if common::action_button(
                ui,
                icons::ARROWS_SPLIT,
                "One source per client",
                "Pair slices with clients in turn: client 1 → slice 1, client 2 → slice 2, …",
            )
            .clicked()
            {
                plan::one_source_per_client(&mut e.phases[pi], &env.clients, &order);
            }
        });
        ui.add_enabled_ui(pi > 0 && has_pieces, |ui| {
            if common::action_button(
                ui,
                icons::COPY,
                "Mirror previous phase",
                "Use the targets of the previous phase (slices matched by source)",
            )
            .clicked()
            {
                let prev = e.phases[pi - 1].clone();
                plan::mirror_targets(&prev, &mut e.phases[pi]);
            }
        });
        ui.add_enabled_ui(has_pieces, |ui| {
            if common::action_button(ui, icons::LINK_BREAK, "Clear", "Remove every target of this phase").clicked() {
                plan::clear_targets(&mut e.phases[pi]);
            }
        });
        if !v.mapping.matrix && !env.clients.is_empty() {
            ui.separator();
            let all_collapsed = env.clients.iter().all(|(c, _)| v.mapping.collapsed.contains(c));
            let (icon, text) =
                if all_collapsed { (icons::ARROWS_OUT_SIMPLE, "Expand clients") } else { (icons::ARROWS_IN_SIMPLE, "Collapse clients") };
            if common::action_button(ui, icon, text, "Show or hide the workers inside every client").clicked() {
                if all_collapsed {
                    v.mapping.collapsed.clear();
                } else {
                    v.mapping.collapsed = env.clients.iter().map(|(c, _)| c.clone()).collect();
                }
            }
        }
    });
    ui.add_space(8.0);
    if env.workers.is_empty() {
        common::empty_state(
            ui,
            icons::BRAIN,
            "The cluster has no workers yet",
            "Add clients and workers on the Cluster page, then connect the slices to them here.",
        );
    } else if e.phases[pi].pieces.is_empty() {
        common::empty_state(ui, icons::ROWS, "Nothing to connect yet", "Add a data slice above, then choose the workers that receive it.");
    } else if v.mapping.matrix {
        matrix(v, ui, e, env, pi);
    } else {
        canvas(v, ui, e, env, pi);
    }
    if let Some(h) = &v.mapping.hint {
        ui.label(RichText::new(format!("{}  {h}", icons::INFO)).size(12.0).color(common::ink(ui, palette::INFO)));
    }
    findings(v, ui, env, pi);
}

/// What a slice delivers, in one sentence.
fn delivery_text(env: &Env, e: &Experiment, pi: usize, si: usize) -> (String, Color32) {
    let Some(s) = env.stats_of(pi, si) else { return (String::new(), palette::INFO) };
    let d = s.delivery;
    let epochs = if d.epochs > 1 { format!(" ({} × {} epochs)", int(d.batches), d.epochs) } else { String::new() };
    if d.targets == 0 {
        return ("no targets yet — drag to a worker".into(), palette::ERROR);
    }
    let _ = e;
    let t = match d.policy {
        Policy::Broadcast if d.targets == 1 => format!("the worker gets all {} batches{epochs}", int(d.batches * d.epochs)),
        Policy::Broadcast => {
            format!("each of {} gets all {} batches{epochs}", nerl_theme::text::plural(d.targets, "worker"), int(d.batches * d.epochs))
        }
        Policy::RoundRobin => format!("{} batches per worker (split in turn)", common::count(d.per_worker)),
        Policy::Random => format!("{} batches per worker on average", common::count(d.per_worker)),
    };
    (t, palette::CYAN)
}

/// Pieces a click on a worker / client applies to.
fn click_targets(v: &mut ExperimentView, n_pieces: usize) -> Option<Vec<usize>> {
    let sel: Vec<usize> = v.selected_pieces.iter().copied().filter(|s| *s < n_pieces).collect();
    if !sel.is_empty() {
        v.mapping.hint = None;
        Some(sel)
    } else if n_pieces == 1 {
        Some(vec![0])
    } else {
        v.mapping.hint = Some("Select a slice on the left first (Shift-click for several), or drag from it.".into());
        None
    }
}

/// Connect `workers` to every piece in `pieces`, or disconnect them when all are already connected.
fn toggle(p: &mut Phase, pieces: &[usize], workers: &[String], order: &[String]) {
    let all_on = pieces.iter().all(|si| {
        let l = p.pieces[*si].worker_list();
        workers.iter().all(|w| l.contains(w))
    });
    for si in pieces {
        plan::set_targets(&mut p.pieces[*si], workers, !all_on, order);
    }
}

fn dist_to_polyline(p: Pos2, pts: &[Pos2]) -> f32 {
    pts.windows(2)
        .map(|w| {
            let (a, b) = (w[0], w[1]);
            let ab = b - a;
            let t = ((p - a).dot(ab) / ab.length_sq().max(1e-6)).clamp(0.0, 1.0);
            (a + ab * t).distance(p)
        })
        .fold(f32::INFINITY, f32::min)
}

/// A line of the canvas: piece → worker (or → collapsed client).
struct Line {
    piece: usize,
    workers: Vec<String>,
    to: Pos2,
    label: Option<String>,
}

fn canvas(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env, pi: usize) {
    let mode = ThemeMode::of_ui(ui);
    let c = colors(mode);
    let dark = mode.is_dark();
    let order = env.workers.clone();
    let groups = groups(env, &e.phases[pi]);
    let training = e.phases[pi].phase_type == "training";
    let n = e.phases[pi].pieces.len();
    let collapsed_set = v.mapping.collapsed.clone();
    let collapsed = |g: &Group| collapsed_set.contains(&g.name);
    // geometry
    let avail = ui.available_width();
    // the link area shrinks first in narrow windows (the nodes and cards keep their size)
    let gap = (avail - NODE_W - CARD_W).clamp(48.0, 480.0);
    let total_w = NODE_W + gap + CARD_W;
    let left_h = n as f32 * NODE_H + (n.saturating_sub(1)) as f32 * NODE_GAP;
    let card_h = |g: &Group| if collapsed(g) { HEADER_H } else { HEADER_H + g.workers.len() as f32 * ROW_H + 8.0 };
    let right_h: f32 = groups.iter().map(card_h).sum::<f32>() + groups.len().saturating_sub(1) as f32 * CARD_GAP;
    let height = left_h.max(right_h) + 28.0;
    let (rect, bg) = ui.allocate_exact_size(Vec2::new(avail, height), Sense::click());
    let x0 = rect.min.x + ((avail - total_w) * 0.5).max(0.0);
    let painter = ui.painter_at(rect.expand(8.0));
    // subtle panel + dot grid
    painter.rect(
        rect,
        CornerRadius::same(12),
        if dark { c.raised } else { alpha(c.bg, 160) },
        Stroke::new(1.0, c.hairline),
        egui::StrokeKind::Inside,
    );
    let step = 22.0;
    let mut y = rect.min.y + step * 0.5;
    while y < rect.max.y {
        let mut x = rect.min.x + step * 0.5;
        while x < rect.max.x {
            painter.circle_filled(Pos2::new(x, y), 0.8, c.grid);
            x += step;
        }
        y += step;
    }
    // the shorter column is centred, but never pushed far down
    let ly0 = rect.min.y + 14.0 + ((left_h.max(right_h) - left_h) * 0.5).min(48.0);
    let ry0 = rect.min.y + 14.0 + ((left_h.max(right_h) - right_h) * 0.5).min(48.0);
    let node_rects: Vec<Rect> =
        (0..n).map(|i| Rect::from_min_size(Pos2::new(x0, ly0 + i as f32 * (NODE_H + NODE_GAP)), Vec2::new(NODE_W, NODE_H))).collect();
    let port = |r: &Rect| Pos2::new(r.max.x, r.center().y);
    // client cards & worker rows
    struct CardGeo {
        rect: Rect,
        header: Rect,
        rows: Vec<(String, Rect)>,
    }
    let mut cards: Vec<CardGeo> = Vec::new();
    let cx = x0 + NODE_W + gap;
    let mut cy = ry0;
    for g in &groups {
        let h = card_h(g);
        let r = Rect::from_min_size(Pos2::new(cx, cy), Vec2::new(CARD_W, h));
        let header = Rect::from_min_size(r.min, Vec2::new(CARD_W, HEADER_H));
        let rows = if collapsed(g) {
            Vec::new()
        } else {
            g.workers
                .iter()
                .enumerate()
                .map(|(i, w)| {
                    (
                        w.clone(),
                        Rect::from_min_size(Pos2::new(cx + 6.0, cy + HEADER_H + i as f32 * ROW_H), Vec2::new(CARD_W - 12.0, ROW_H - 2.0)),
                    )
                })
                .collect()
        };
        cards.push(CardGeo { rect: r, header, rows });
        cy += h + CARD_GAP;
    }
    let row_port = |r: &Rect| Pos2::new(r.min.x - 6.0, r.center().y);
    let header_port = |r: &Rect| Pos2::new(r.min.x, r.center().y);
    // lines
    let mut lines: Vec<Line> = Vec::new();
    for (si, sp) in e.phases[pi].pieces.iter().enumerate() {
        let targets = sp.worker_list();
        for (gi, g) in groups.iter().enumerate() {
            let mine: Vec<String> = g.workers.iter().filter(|w| targets.contains(w)).cloned().collect();
            if mine.is_empty() {
                continue;
            }
            if collapsed(g) {
                lines.push(Line {
                    piece: si,
                    to: header_port(&cards[gi].header),
                    label: Some(format!("{}/{}", mine.len(), g.workers.len())),
                    workers: mine,
                });
            } else {
                for w in mine {
                    let r = cards[gi].rows.iter().find(|(n, _)| *n == w).map(|x| x.1).unwrap_or(cards[gi].header);
                    lines.push(Line { piece: si, workers: vec![w], to: row_port(&r), label: None });
                }
            }
        }
    }
    // interactions (registered after the background, so they win hover)
    let mut node_resp = Vec::new();
    for (si, r) in node_rects.iter().enumerate() {
        node_resp.push(ui.interact(*r, ui.scope_id().with(("exp-node", pi, si)), Sense::click_and_drag()));
    }
    let mut header_resp = Vec::new();
    let mut chevron_resp = Vec::new();
    let mut row_resp: Vec<Vec<egui::Response>> = Vec::new();
    for (gi, cg) in cards.iter().enumerate() {
        header_resp.push(ui.interact(cg.header, ui.scope_id().with(("exp-client", pi, gi)), Sense::click()));
        let chev = Rect::from_min_size(Pos2::new(cg.header.max.x - 30.0, cg.header.min.y + 6.0), Vec2::new(24.0, 24.0));
        chevron_resp.push(ui.interact(chev, ui.scope_id().with(("exp-chev", pi, gi)), Sense::click()));
        row_resp.push(
            cg.rows
                .iter()
                .enumerate()
                .map(|(wi, (_, r))| ui.interact(*r, ui.scope_id().with(("exp-row", pi, gi, wi)), Sense::click()))
                .collect(),
        );
    }
    for r in header_resp.iter().chain(chevron_resp.iter()).chain(row_resp.iter().flatten()) {
        nerl_theme::widgets::focus_ring(ui, r, 8.0);
    }
    let pointer = ui.ctx().pointer_hover_pos();
    let hovered_piece = node_resp.iter().position(|r| r.hovered());
    let mut hovered_worker: Option<String> = None;
    let mut hovered_group: Option<usize> = None;
    for (gi, rows) in row_resp.iter().enumerate() {
        for (wi, r) in rows.iter().enumerate() {
            if r.hovered() {
                hovered_worker = Some(cards[gi].rows[wi].0.clone());
            }
        }
        if header_resp[gi].hovered() {
            hovered_group = Some(gi);
        }
    }
    let samples: Vec<Vec<Pos2>> =
        lines.iter().map(|l| paint::sample(paint::curve(port(&node_rects[l.piece]) + Vec2::new(6.0, 0.0), l.to), 24)).collect();
    let hovered_line = if bg.hovered() && hovered_piece.is_none() && hovered_worker.is_none() && hovered_group.is_none() {
        pointer.and_then(|p| {
            samples
                .iter()
                .enumerate()
                .map(|(i, s)| (i, dist_to_polyline(p, s)))
                .filter(|(_, d)| *d < 6.0)
                .min_by(|a, b| a.1.total_cmp(&b.1))
                .map(|x| x.0)
        })
    } else {
        None
    };
    // focus
    let focus: Option<HashSet<usize>> = if let Some(h) = hovered_piece {
        Some([h].into())
    } else if let Some(w) = &hovered_worker {
        Some(lines.iter().filter(|l| l.workers.contains(w)).map(|l| l.piece).collect())
    } else if let Some(gi) = hovered_group {
        Some(lines.iter().filter(|l| l.workers.iter().any(|w| groups[gi].workers.contains(w))).map(|l| l.piece).collect())
    } else if !v.selected_pieces.is_empty() {
        Some(v.selected_pieces.iter().copied().collect())
    } else {
        None
    };
    let line_active = |i: usize, l: &Line| -> bool {
        if hovered_line == Some(i) {
            return true;
        }
        if let Some(w) = &hovered_worker {
            return l.workers.contains(w);
        }
        if let Some(gi) = hovered_group {
            return l.workers.iter().any(|w| groups[gi].workers.contains(w));
        }
        focus.as_ref().is_none_or(|f| f.contains(&l.piece))
    };
    let animate = focus.is_some() && !anim::reduce_motion(ui.ctx());
    let flow_phase = anim::phase(ui.ctx(), 2.6);
    // draw lines (inactive first)
    let mut idx: Vec<usize> = (0..lines.len()).collect();
    idx.sort_by_key(|i| line_active(*i, &lines[*i]));
    for i in idx {
        let l = &lines[i];
        let col = env.piece_color(&e.phases[pi], l.piece);
        let active = line_active(i, l);
        let hot = hovered_line == Some(i);
        let color = if active { col } else { alpha(col, if dark { 45 } else { 70 }) };
        let cp = paint::curve(port(&node_rects[l.piece]) + Vec2::new(6.0, 0.0), l.to);
        paint::edge(
            &painter,
            cp,
            &paint::Edge {
                color,
                width: if hot {
                    3.4
                } else if active && focus.is_some() {
                    2.4
                } else {
                    1.8
                },
                dash: paint::Dash::Solid,
                arrow: false,
                flow: (animate && active).then_some((flow_phase, 3)),
                bidirectional: false,
                glow: hot || (active && focus.is_some()),
            },
        );
        painter.circle_filled(l.to, 3.5, color);
        if let Some(lbl) = &l.label {
            let pos = l.to - Vec2::new(26.0, 9.0);
            painter.text(
                pos,
                Align2::CENTER_CENTER,
                lbl,
                FontId::proportional(10.5),
                if active { common::ink(ui, col) } else { c.text_faint },
            );
        }
    }
    if animate {
        anim::keep_alive(ui.ctx());
    }
    // nodes
    for (si, r) in node_rects.iter().enumerate() {
        let sp = &e.phases[pi].pieces[si];
        let col = env.piece_color(&e.phases[pi], si);
        let selected = v.selected_pieces.contains(&si);
        let hov = hovered_piece == Some(si);
        let dim = focus.as_ref().is_some_and(|f| !f.contains(&si));
        paint::glass(&painter, *r, 14.0, &c, dark);
        if selected {
            paint::glow_rect(&painter, *r, 14.0, col, 0.7);
        }
        let stroke = if selected {
            Stroke::new(1.8, col)
        } else if hov {
            Stroke::new(1.2, alpha(col, 180))
        } else {
            Stroke::new(1.0, alpha(col, 70))
        };
        painter.rect_stroke(*r, CornerRadius::same(14), stroke, egui::StrokeKind::Inside);
        painter.rect_filled(Rect::from_min_size(r.min + Vec2::new(0.0, 14.0), Vec2::new(4.0, NODE_H - 28.0)), CornerRadius::same(2), col);
        let meta = env.source(&sp.source_name);
        let info = env.source_info(&sp.source_name);
        let text_col = if dim { c.text_faint } else { c.text };
        let x = r.min.x + 16.0;
        painter.text(
            Pos2::new(x, r.min.y + 18.0),
            Align2::LEFT_CENTER,
            common::source_type_icon(meta.map(|m| m.type_code.as_str()).unwrap_or("0")),
            FontId::proportional(16.0),
            common::ink(ui, col),
        );
        let name = if sp.source_name.is_empty() { "(no source)".to_string() } else { sp.source_name.clone() };
        // policy pill (right) first: the name gets the room that is left
        let pol = if meta.is_some() { info.policy.label() } else { "not in cluster" };
        let pol_col = if meta.is_some() { palette::role::SOURCE } else { palette::ERROR };
        let pol_ink = common::ink(ui, pol_col);
        let g = painter.layout_no_wrap(pol.to_string(), FontId::proportional(10.5), pol_ink);
        let pr = Rect::from_min_size(Pos2::new(r.max.x - 14.0 - g.size().x - 12.0, r.min.y + 10.0), g.size() + Vec2::new(12.0, 4.0));
        painter.rect(pr, CornerRadius::same(8), alpha(pol_col, 26), Stroke::new(1.0, alpha(pol_col, 100)), egui::StrokeKind::Inside);
        painter.galley(pr.min + Vec2::new(6.0, 2.0), g, pol_ink);
        nerl_theme::text::fit_text(
            &painter,
            Pos2::new(x + 22.0, r.min.y + 18.0),
            Align2::LEFT_CENTER,
            &name,
            FontId::new(14.0, nerl_theme::fonts::heading_family()),
            text_col,
            pr.min.x - 8.0 - (x + 22.0),
        );
        let bs = plan::batch_size(e).unwrap_or(0);
        let range = plan::piece_range(sp, bs);
        let l2 = match (range, env.total_rows) {
            (Some(rg), Some(t)) => format!("rows {}–{} · {} of the dataset", int(rg.start), int(rg.last()), pct(rg.len(), t)),
            (Some(rg), None) => format!("rows {}–{} · {} samples", int(rg.start), int(rg.last()), int(rg.len())),
            _ => "rows: invalid first sample or batches".into(),
        };
        painter.text(
            Pos2::new(x, r.min.y + 40.0),
            Align2::LEFT_CENTER,
            l2,
            FontId::proportional(11.5),
            if dim { c.text_faint } else { c.text_weak },
        );
        let prec = common::precision(sp.nerltensor_type.as_deref().unwrap_or("float"));
        let rate = if info.frequency > 0.0 { format!(" · {} batches/s", info.frequency) } else { String::new() };
        let l3 = format!("{} batches · {prec}{rate}", int(sp.num_of_batches.trim().parse::<u64>().unwrap_or(0)));
        painter.text(Pos2::new(x, r.min.y + 57.0), Align2::LEFT_CENTER, l3, FontId::proportional(11.0), c.text_faint);
        let (l4, l4c) = delivery_text(env, e, pi, si);
        let l4g = painter.layout_no_wrap(format!("{}  {l4}", icons::ARROW_RIGHT), FontId::proportional(11.0), common::ink(ui, l4c));
        painter.with_clip_rect(r.shrink(4.0)).galley(Pos2::new(x, r.min.y + 74.0 - l4g.size().y * 0.5), l4g, l4c);
        // output port
        let pp = port(r);
        painter.circle_filled(pp, 6.0, if dark { c.panel } else { palette::WHITE });
        painter.circle_stroke(pp, 6.0, Stroke::new(2.0, col));
        painter.circle_filled(pp, 2.6, col);
    }
    // client cards
    let loads = plan::worker_loads(e, env.dc.as_ref());
    let received = |w: &str| loads.iter().find(|l| l.worker == w).and_then(|l| l.per_phase.get(pi).copied()).unwrap_or(0.0);
    let targeted: HashSet<String> = e.phases[pi].pieces.iter().flat_map(|p| p.worker_list()).collect();
    let focus_targets: HashSet<String> = match &focus {
        Some(f) => f.iter().flat_map(|si| e.phases[pi].pieces[*si].worker_list()).collect(),
        None => HashSet::new(),
    };
    for (gi, (g, cg)) in groups.iter().zip(&cards).enumerate() {
        let gc = if g.virtual_group { palette::ERROR } else { palette::role::CLIENT };
        paint::glass(&painter, cg.rect, 12.0, &c, dark);
        if hovered_group == Some(gi) {
            painter.rect_stroke(cg.rect, CornerRadius::same(12), Stroke::new(1.3, alpha(gc, 170)), egui::StrokeKind::Inside);
        }
        let hx = cg.header.min.x + 12.0;
        let hy = cg.header.center().y;
        painter.text(
            Pos2::new(hx, hy),
            Align2::LEFT_CENTER,
            if g.virtual_group { icons::WARNING } else { icons::CPU },
            FontId::proportional(15.0),
            common::ink(ui, gc),
        );
        // name elided so the count, a backend badge and the chevron keep their room
        let ng = nerl_theme::text::fit_galley(
            &painter,
            &g.name,
            FontId::new(13.0, nerl_theme::fonts::heading_family()),
            c.text,
            (cg.header.max.x - 34.0 - 30.0 - 60.0 - (hx + 22.0)).max(30.0),
        );
        let name_w = ng.width();
        painter.galley(Pos2::new(hx + 22.0, hy - ng.size().y * 0.5), ng.galley, c.text);
        let on = g.workers.iter().filter(|w| targeted.contains(*w)).count();
        let cnt_col = if on == 0 { c.text_faint } else { common::ink(ui, palette::role::WORKER) };
        let cnt = painter.text(
            Pos2::new(hx + 30.0 + name_w, hy),
            Align2::LEFT_CENTER,
            format!("{on}/{}", g.workers.len()),
            FontId::proportional(11.0),
            cnt_col,
        );
        // backend badges
        let mut backends: Vec<&str> = g.workers.iter().filter_map(|w| env.backends.get(w).copied()).collect();
        backends.sort();
        backends.dedup();
        let mut bx = cnt.max.x + 8.0;
        for b in backends.iter().take(2) {
            let bg_col = if *b == "ONNX" { palette::VIOLET } else { palette::role::ROUTER };
            let g = painter.layout_no_wrap(b.to_string(), FontId::proportional(10.0), common::ink(ui, bg_col));
            let br = Rect::from_min_size(Pos2::new(bx, hy - 8.0), g.size() + Vec2::new(10.0, 3.0));
            if br.max.x > cg.header.max.x - 34.0 {
                break;
            }
            painter.rect(br, CornerRadius::same(7), alpha(bg_col, 24), Stroke::new(1.0, alpha(bg_col, 90)), egui::StrokeKind::Inside);
            painter.galley(br.min + Vec2::new(5.0, 1.5), g, bg_col);
            bx = br.max.x + 4.0;
        }
        let chev = if collapsed(g) { icons::CARET_RIGHT } else { icons::CARET_DOWN };
        let chev_col = if chevron_resp[gi].hovered() { c.text } else { c.text_faint };
        painter.text(Pos2::new(cg.header.max.x - 18.0, hy), Align2::CENTER_CENTER, chev, FontId::proportional(13.0), chev_col);
        if collapsed(g) {
            let hp = header_port(&cg.header);
            painter.circle_filled(hp, 5.0, if dark { c.panel } else { palette::WHITE });
            painter.circle_stroke(hp, 5.0, Stroke::new(1.6, if on > 0 { palette::role::WORKER } else { c.border }));
        }
        for (wi, (w, rr)) in cg.rows.iter().enumerate() {
            let is_on = targeted.contains(w);
            let hot = row_resp[gi][wi].hovered() || (v.mapping.drag_from.is_some() && pointer.is_some_and(|p| rr.contains(p)));
            let in_focus = focus_targets.contains(w);
            let fill = if hot {
                c.raised
            } else if in_focus {
                alpha(palette::role::WORKER, 22)
            } else {
                Color32::TRANSPARENT
            };
            painter.rect_filled(*rr, CornerRadius::same(7), fill);
            if hot && v.mapping.drag_from.is_some() {
                painter.rect_stroke(*rr, CornerRadius::same(7), Stroke::new(1.3, palette::role::WORKER), egui::StrokeKind::Inside);
            }
            let rp = row_port(rr);
            painter.circle_filled(rp, 4.5, if dark { c.panel } else { palette::WHITE });
            painter.circle_stroke(rp, 4.5, Stroke::new(1.5, if is_on { palette::role::WORKER } else { c.border }));
            let wc = if is_on { palette::role::WORKER } else { c.text_faint };
            painter.text(
                Pos2::new(rr.min.x + 10.0, rr.center().y),
                Align2::LEFT_CENTER,
                icons::BRAIN,
                FontId::proportional(13.0),
                common::ink(ui, wc),
            );
            let got = received(w);
            let (txt, col) = if got > 0.0 {
                (format!("{} batches", common::count(got)), c.text_weak)
            } else if env.dc.as_ref().is_some_and(|d| plan::is_coordinator(d, w)) {
                ("aggregates models".to_string(), c.text_faint)
            } else if training {
                ("no data".to_string(), common::ink(ui, palette::WARNING))
            } else {
                ("—".to_string(), c.text_faint)
            };
            let right = painter.text(Pos2::new(rr.max.x - 8.0, rr.center().y), Align2::RIGHT_CENTER, txt, FontId::proportional(11.0), col);
            // the worker name (and its backend) take what the right column leaves
            let backend = env.backends.get(w).map(|b| painter.layout_no_wrap(b.to_string(), FontId::proportional(10.0), c.text_faint));
            let bw = backend.as_ref().map_or(0.0, |g| g.size().x + 8.0);
            let name_col = if is_on { c.text } else { c.text_weak };
            let room = right.min.x - 10.0 - (rr.min.x + 30.0);
            let ng = nerl_theme::text::fit_galley(&painter, w, FontId::proportional(12.5), name_col, (room - bw).max(room * 0.6));
            let nw = ng.width();
            painter.galley(Pos2::new(rr.min.x + 30.0, rr.center().y - ng.size().y * 0.5), ng.galley, name_col);
            if let Some(g) = backend {
                if rr.min.x + 38.0 + nw + g.size().x <= right.min.x - 6.0 {
                    painter.galley(Pos2::new(rr.min.x + 38.0 + nw, rr.center().y - g.size().y * 0.5), g, c.text_faint);
                }
            }
        }
    }
    // drag preview
    if let Some(from) = v.mapping.drag_from {
        if let (Some(p), Some(r)) = (pointer, node_rects.get(from)) {
            let col = env.piece_color(&e.phases[pi], from);
            paint::edge(
                &painter,
                paint::curve(port(r) + Vec2::new(6.0, 0.0), p),
                &paint::Edge {
                    color: col,
                    width: 2.4,
                    dash: paint::Dash::Dashed,
                    arrow: true,
                    flow: None,
                    bidirectional: false,
                    glow: true,
                },
            );
            ui.ctx().set_cursor_icon(CursorIcon::Grabbing);
        }
    }

    // ---- handle input
    let piece_tip = |si: usize| -> String {
        let sp = &e.phases[pi].pieces[si];
        let info = env.source_info(&sp.source_name);
        let (d, _) = delivery_text(env, e, pi, si);
        let mut t = format!("{}\n{}\n→ {d}", sp.source_name, info.policy.explain());
        if let Some(s) = env.stats_of(pi, si) {
            if let Some(secs) = s.duration {
                t.push_str(&format!("\n≈ {} to stream at {} batches/s", common::duration(secs), s.frequency));
            }
        }
        t.push_str("\n\nClick to select · Shift-click to add · drag to a worker or client to connect");
        t
    };
    let tips: Vec<String> = (0..n).map(piece_tip).collect();
    let mut new_sel: Option<Vec<usize>> = None;
    for (si, r) in node_resp.into_iter().enumerate() {
        if r.drag_started() {
            v.mapping.drag_from = Some(si);
        }
        if r.drag_stopped() {
            if let (Some(from), Some(p)) = (v.mapping.drag_from.take(), ui.ctx().pointer_interact_pos()) {
                let pieces = if v.selected_pieces.contains(&from) { v.selected_pieces.clone() } else { vec![from] };
                let mut workers: Option<Vec<String>> = None;
                for (gi, cg) in cards.iter().enumerate() {
                    if let Some((w, _)) = cg.rows.iter().find(|(_, rr)| rr.contains(p)) {
                        workers = Some(vec![w.clone()]);
                    } else if cg.header.contains(p) || (collapsed(&groups[gi]) && cg.rect.contains(p)) {
                        workers = Some(groups[gi].workers.clone());
                    }
                }
                if let Some(ws) = workers {
                    for s in &pieces {
                        plan::set_targets(&mut e.phases[pi].pieces[*s], &ws, true, &order);
                    }
                    v.mapping.hint = None;
                }
            }
        }
        if r.clicked() {
            let shift = ui.input(|i| i.modifiers.shift || i.modifiers.command);
            if shift {
                let mut s = v.selected_pieces.clone();
                if let Some(pos) = s.iter().position(|x| *x == si) {
                    s.remove(pos);
                } else {
                    s.push(si);
                }
                new_sel = Some(s);
            } else {
                new_sel = Some(vec![si]);
            }
            v.mapping.hint = None;
        }
        if r.hovered() && v.mapping.drag_from.is_none() {
            r.on_hover_cursor(CursorIcon::Grab).on_hover_text(tips[si].clone());
        }
    }
    if let Some(s) = new_sel {
        v.selected_pieces = s;
    }
    for gi in 0..cards.len() {
        if chevron_resp[gi].clicked() {
            let name = groups[gi].name.clone();
            if !v.mapping.collapsed.remove(&name) {
                v.mapping.collapsed.insert(name);
            }
        } else if header_resp[gi].clicked() {
            if let Some(ps) = click_targets(v, n) {
                toggle(&mut e.phases[pi], &ps, &groups[gi].workers, &order);
            }
        }
        if header_resp[gi].hovered() {
            let g = &groups[gi];
            header_resp[gi].clone().on_hover_cursor(CursorIcon::PointingHand).on_hover_text(format!(
                "{}{}\nClick to connect / disconnect all of its workers to the selected slice(s)",
                g.name,
                if g.virtual_group { "" } else { " (client)" }
            ));
        }
        for (wi, r) in row_resp[gi].iter().enumerate() {
            let w = cards[gi].rows[wi].0.clone();
            if r.clicked() {
                if let Some(ps) = click_targets(v, n) {
                    toggle(&mut e.phases[pi], &ps, std::slice::from_ref(&w), &order);
                }
            }
            if r.hovered() {
                let from: Vec<String> =
                    e.phases[pi].pieces.iter().filter(|p| p.worker_list().contains(&w)).map(|p| p.source_name.clone()).collect();
                let client = env.client_of(&w).map(|c| format!(" · client {c}")).unwrap_or_default();
                let backend = env.backends.get(&w).map(|b| format!(" · {b}")).unwrap_or_default();
                let recv = if from.is_empty() {
                    if training {
                        "Receives no data in this training phase".to_string()
                    } else {
                        "Receives nothing in this phase".to_string()
                    }
                } else {
                    format!("Receives {} batches from {}", common::count(received(&w)), from.join(", "))
                };
                r.clone()
                    .on_hover_cursor(CursorIcon::PointingHand)
                    .on_hover_text(format!("{w}{client}{backend}\n{recv}\nClick to connect / disconnect the selected slice(s)"));
            }
        }
    }
    if let Some(i) = hovered_line {
        let l = &lines[i];
        let src = e.phases[pi].pieces[l.piece].source_name.clone();
        let tip = format!("{src} → {}\nClick to disconnect", l.workers.join(", "));
        let bg = bg.on_hover_cursor(CursorIcon::PointingHand).on_hover_text_at_pointer(tip);
        if bg.clicked() {
            plan::set_targets(&mut e.phases[pi].pieces[l.piece], &l.workers, false, &order);
        }
    } else if bg.clicked() {
        v.selected_pieces.clear();
        v.mapping.hint = None;
    }
    if !ui.input(|i| i.pointer.any_down()) {
        v.mapping.drag_from = None;
    }
}

fn matrix(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env, pi: usize) {
    let c = colors(ThemeMode::of_ui(ui));
    let order = env.workers.clone();
    let groups = groups(env, &e.phases[pi]);
    let cols: Vec<(usize, String)> = groups.iter().enumerate().flat_map(|(gi, g)| g.workers.iter().map(move |w| (gi, w.clone()))).collect();
    let bs = plan::batch_size(e).unwrap_or(0);
    egui::Frame::new().fill(c.raised).corner_radius(CornerRadius::same(12)).inner_margin(egui::Margin::same(10)).show(ui, |ui| {
        ui.set_min_width(ui.available_width());
        egui::ScrollArea::horizontal().id_salt(("exp-matrix", pi)).show(ui, |ui| {
            egui::Grid::new(("exp-matrix-grid", pi)).spacing([6.0, 6.0]).show(ui, |ui| {
                // client row
                ui.label("");
                ui.label("");
                let mut last = usize::MAX;
                for (gi, _) in &cols {
                    if *gi != last {
                        let g = &groups[*gi];
                        let col = if g.virtual_group { palette::ERROR } else { palette::role::CLIENT };
                        ui.label(RichText::new(format!("{} {}", icons::CPU, g.name)).size(11.5).color(common::ink(ui, col)));
                        last = *gi;
                    } else {
                        ui.label("");
                    }
                }
                ui.end_row();
                // worker row
                ui.label(RichText::new("Slice").size(11.5).color(c.text_faint));
                ui.label(RichText::new("All").size(11.5).color(c.text_faint));
                for (_, w) in &cols {
                    ui.label(RichText::new(w).size(12.0).color(c.text_weak));
                }
                ui.end_row();
                for si in 0..e.phases[pi].pieces.len() {
                    let col = env.piece_color(&e.phases[pi], si);
                    let sp = &e.phases[pi].pieces[si];
                    let list = sp.worker_list();
                    ui.horizontal(|ui| {
                        let (r, _) = ui.allocate_exact_size(Vec2::splat(12.0), Sense::hover());
                        ui.painter().circle_filled(r.center(), 5.0, col);
                        ui.label(RichText::new(&sp.source_name).strong());
                        if let Some(rg) = plan::piece_range(sp, bs) {
                            ui.label(faint(ui, format!("rows {}–{}", int(rg.start), int(rg.last()))));
                        }
                    });
                    let all = cols.iter().all(|(_, w)| list.contains(w));
                    let mut a = all;
                    if ui.checkbox(&mut a, "").on_hover_text("Connect / disconnect every worker").changed() {
                        let ws: Vec<String> = cols.iter().map(|x| x.1.clone()).collect();
                        plan::set_targets(&mut e.phases[pi].pieces[si], &ws, a, &order);
                    }
                    for (_, w) in &cols {
                        let mut on = e.phases[pi].pieces[si].worker_list().contains(w);
                        if ui.checkbox(&mut on, "").on_hover_text(format!("{} → {w}", e.phases[pi].pieces[si].source_name)).changed() {
                            plan::set_target(&mut e.phases[pi].pieces[si], w, on, &order);
                        }
                    }
                    ui.end_row();
                }
                ui.label(RichText::new("All slices").size(11.5).color(c.text_faint));
                ui.label("");
                for (_, w) in &cols {
                    let all = e.phases[pi].pieces.iter().all(|p| p.worker_list().contains(w));
                    let mut a = all;
                    if ui.checkbox(&mut a, "").on_hover_text(format!("{w} receives every slice")).changed() {
                        for sp in &mut e.phases[pi].pieces {
                            plan::set_target(sp, w, a, &order);
                        }
                    }
                }
                ui.end_row();
            });
        });
    });
    let _ = v;
}

/// Mapping findings of a phase; clicking one selects its slice.
fn findings(v: &mut ExperimentView, ui: &mut Ui, env: &Env, pi: usize) {
    let mut list: Vec<_> = env.mapping.iter().filter(|f| f.phase == pi).collect();
    if list.is_empty() {
        return;
    }
    list.sort_by_key(|f| f.severity);
    ui.add_space(8.0);
    let shown = 8;
    for f in list.iter().take(shown) {
        let col = common::severity_color(f.severity);
        let r = ui.add(
            egui::Label::new(
                RichText::new(format!("{}  {}", common::severity_icon(f.severity), f.message))
                    .size(12.0)
                    .color(if f.severity == Severity::Info { common::ink(ui, col) } else { col }),
            )
            .sense(Sense::click()),
        );
        if let Some(si) = f.piece {
            if r.on_hover_cursor(CursorIcon::PointingHand).on_hover_text("Select this slice").clicked() {
                v.selected_pieces = vec![si];
            }
        }
    }
    if list.len() > shown {
        ui.label(faint(ui, format!("… and {} more (see Review)", list.len() - shown)));
    }
}
