//! The dataset map: one lane per phase over all CSV rows, a coloured segment
//! for every data slice, with data leakage (training ∩ prediction), overlaps
//! inside a phase, rows past the end of the file and unused rows marked.

use super::common::{self, faint, int, pct};
use super::{Env, ExperimentView};
use egui::{Align2, Color32, CornerRadius, FontId, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2};
use nerl_model::experiment_plan::{FindingKind, RowRange};
use nerl_model::Experiment;
use nerl_theme::palette::{self, alpha};
use nerl_theme::{colors, icons, widgets as tw, ThemeMode};

const LABEL_W: f32 = 170.0;
const LANE_H: f32 = 26.0;
const LANE_GAP: f32 = 8.0;

/// Diagonal stripes inside `r`.
fn hatch(p: &egui::Painter, r: Rect, color: Color32, spacing: f32) {
    let p = p.with_clip_rect(r.intersect(p.clip_rect()));
    let mut x = r.min.x - r.height();
    while x < r.max.x {
        p.line_segment([Pos2::new(x, r.max.y), Pos2::new(x + r.height(), r.min.y)], Stroke::new(1.2, color));
        x += spacing;
    }
}

/// The dataset map card.
pub fn card(v: &mut ExperimentView, ui: &mut Ui, e: &Experiment, env: &Env) {
    let c = colors(ThemeMode::of_ui(ui));
    let plan = &env.plan;
    tw::card(ui, None, |ui| {
        ui.set_min_width(ui.available_width());
        ui.horizontal(|ui| {
            ui.label(RichText::new(format!("{}  Dataset map", icons::CHART_BAR)).size(14.5).color(c.text));
            ui.label(faint(ui, "which rows of the CSV every phase and source uses"));
        });
        ui.add_space(6.0);
        if plan.segments.is_empty() {
            ui.label(faint(ui, "Nothing to show yet: add data slices to the phases."));
            return;
        }
        let total = env.total_rows.unwrap_or(0);
        let scale_end = total.max(plan.extent).max(1);
        let lanes = e.phases.len();
        let height = 22.0 + lanes as f32 * (LANE_H + LANE_GAP) + if total > 0 { LANE_H * 0.7 + LANE_GAP } else { 0.0 } + 16.0;
        let avail = ui.available_width();
        let (rect, resp) = ui.allocate_exact_size(Vec2::new(avail, height), Sense::click());
        let p = ui.painter_at(rect.expand(4.0));
        let bar_x0 = rect.min.x + LABEL_W;
        let bar_x1 = rect.max.x - 8.0;
        let x_of = |row: u64| bar_x0 + (bar_x1 - bar_x0) * (row as f64 / scale_end as f64) as f32;
        let top = rect.min.y + 16.0;
        let lane_rect = |i: usize| {
            Rect::from_min_max(
                Pos2::new(bar_x0, top + i as f32 * (LANE_H + LANE_GAP)),
                Pos2::new(bar_x1, top + i as f32 * (LANE_H + LANE_GAP) + LANE_H),
            )
        };
        // header: end of file
        if total > 0 {
            p.text(
                Pos2::new(bar_x0, rect.min.y),
                Align2::LEFT_TOP,
                format!("{} data rows", int(total)),
                FontId::proportional(11.0),
                c.text_faint,
            );
        } else {
            p.text(
                Pos2::new(bar_x0, rect.min.y),
                Align2::LEFT_TOP,
                "file size unknown — scan the CSV (or enter its rows) to see unused rows and the end of the file",
                FontId::proportional(11.0),
                common::ink(ui, palette::WARNING),
            );
        }
        let mut hover: Option<(usize, usize)> = None;
        let pointer = resp.hover_pos();
        for (pi, ph) in e.phases.iter().enumerate() {
            let lr = lane_rect(pi);
            let pc = common::phase_color(&ph.phase_type);
            // label
            p.circle_filled(Pos2::new(rect.min.x + 6.0, lr.center().y), 4.0, pc);
            let g = p.layout_no_wrap(ph.name.clone(), FontId::proportional(12.5), c.text);
            p.with_clip_rect(Rect::from_min_max(Pos2::new(rect.min.x, lr.min.y - 4.0), Pos2::new(bar_x0 - 10.0, lr.max.y + 4.0))).galley(
                Pos2::new(rect.min.x + 16.0, lr.center().y - g.size().y * 0.5),
                g,
                c.text,
            );
            p.rect_filled(lr, CornerRadius::same(6), alpha(c.text_faint, 22));
            for sg in plan.segments.iter().filter(|s| s.phase == pi) {
                let col = env.piece_color(ph, sg.piece);
                let r = Rect::from_min_max(
                    Pos2::new(x_of(sg.range.start), lr.min.y + 2.0),
                    Pos2::new(x_of(sg.range.end).max(x_of(sg.range.start) + 2.0), lr.max.y - 2.0),
                );
                let selected = v.selected_phase == pi && v.selected_pieces.contains(&sg.piece);
                p.rect_filled(r, CornerRadius::same(4), alpha(col, if selected { 235 } else { 170 }));
                if selected {
                    p.rect_stroke(r.expand(1.5), CornerRadius::same(5), Stroke::new(1.5, c.text), egui::StrokeKind::Outside);
                }
                if r.width() > 60.0 {
                    let txt = format!("{} · {}", sg.source, int(sg.range.len()));
                    let g = p.layout_no_wrap(txt, FontId::proportional(11.0), Color32::from_rgb(10, 10, 16));
                    if g.size().x + 8.0 < r.width() {
                        p.galley(Pos2::new(r.min.x + 5.0, r.center().y - g.size().y * 0.5), g, Color32::BLACK);
                    }
                }
                if pointer.is_some_and(|q| r.contains(q)) {
                    hover = Some((pi, sg.piece));
                }
            }
        }
        // findings overlays
        for f in &plan.findings {
            let lr = lane_rect(f.phase);
            let (col, rows): (Color32, Vec<usize>) = match f.kind {
                FindingKind::Leakage => (palette::ERROR, vec![f.phase, f.other.map(|o| o.0).unwrap_or(f.phase)]),
                FindingKind::PhaseOverlap => (palette::WARNING, vec![f.phase]),
                FindingKind::OutOfRange => (palette::ERROR, vec![f.phase]),
            };
            for li in rows {
                let lr2 = lane_rect(li);
                let r = Rect::from_min_max(
                    Pos2::new(x_of(f.range.start), lr2.min.y),
                    Pos2::new(x_of(f.range.end).max(x_of(f.range.start) + 2.0), lr2.max.y),
                );
                hatch(&p, r, alpha(col, 230), 5.0);
                p.rect_stroke(r, CornerRadius::same(3), Stroke::new(1.2, col), egui::StrokeKind::Inside);
            }
            if f.kind == FindingKind::Leakage {
                if let Some((op, _)) = f.other {
                    let (a, b) = (lane_rect(op.min(f.phase)), lane_rect(op.max(f.phase)));
                    let band = Rect::from_min_max(
                        Pos2::new(x_of(f.range.start), a.max.y),
                        Pos2::new(x_of(f.range.end).max(x_of(f.range.start) + 2.0), b.min.y),
                    );
                    p.rect_filled(band, CornerRadius::ZERO, alpha(palette::ERROR, 40));
                }
            }
            let _ = lr;
        }
        let mut y = top + lanes as f32 * (LANE_H + LANE_GAP);
        // unused lane
        if total > 0 {
            let lr = Rect::from_min_max(Pos2::new(bar_x0, y), Pos2::new(bar_x1, y + LANE_H * 0.7));
            let unused: u64 = plan.unused.iter().map(RowRange::len).sum();
            p.text(
                Pos2::new(rect.min.x + 16.0, lr.center().y),
                Align2::LEFT_CENTER,
                "Unused rows",
                FontId::proportional(12.0),
                c.text_weak,
            );
            let txt = if unused == 0 { "none".to_string() } else { format!("{} ({})", int(unused), pct(unused, total)) };
            p.text(Pos2::new(bar_x0 - 10.0, lr.center().y), Align2::RIGHT_CENTER, txt, FontId::proportional(10.5), c.text_faint);
            p.rect_filled(lr, CornerRadius::same(5), alpha(c.text_faint, 14));
            for u in &plan.unused {
                let r = Rect::from_min_max(
                    Pos2::new(x_of(u.start), lr.min.y + 2.0),
                    Pos2::new(x_of(u.end).max(x_of(u.start) + 1.0), lr.max.y - 2.0),
                );
                hatch(&p, r, alpha(c.text_faint, 120), 6.0);
            }
            y = lr.max.y + LANE_GAP;
            // end of file marker
            if plan.extent > total {
                let x = x_of(total);
                p.line_segment([Pos2::new(x, top - 4.0), Pos2::new(x, y - LANE_GAP)], Stroke::new(1.5, palette::ERROR));
                p.text(Pos2::new(x - 4.0, top - 4.0), Align2::RIGHT_BOTTOM, "end of file", FontId::proportional(10.5), palette::ERROR);
                let past = Rect::from_min_max(Pos2::new(x, top), Pos2::new(bar_x1, y - LANE_GAP));
                p.rect_filled(past, CornerRadius::ZERO, alpha(palette::ERROR, 18));
            }
        }
        // axis
        for k in 0..=4 {
            let row = scale_end * k / 4;
            let x = x_of(row);
            p.line_segment([Pos2::new(x, y), Pos2::new(x, y + 4.0)], Stroke::new(1.0, c.border));
            let align = match k {
                0 => Align2::LEFT_TOP,
                4 => Align2::RIGHT_TOP,
                _ => Align2::CENTER_TOP,
            };
            p.text(Pos2::new(x, y + 5.0), align, int(row), FontId::proportional(10.5), c.text_faint);
        }
        // hover & click
        if let Some((hp, hs)) = hover {
            let ph = &e.phases[hp];
            let sp = &ph.pieces[hs];
            let sg = plan.segments.iter().find(|s| s.phase == hp && s.piece == hs);
            let mut t = format!(
                "{} · {}\n{} → {}",
                ph.name,
                common::value("phaseType", &ph.phase_type),
                sp.source_name,
                sp.workers.replace(',', ", ")
            );
            if let Some(sg) = sg {
                t.push_str(&format!(
                    "\nrows {}–{} · {} samples{}",
                    int(sg.range.start),
                    int(sg.range.last()),
                    int(sg.range.len()),
                    if total > 0 { format!(" · {} of the dataset", pct(sg.range.len(), total)) } else { String::new() }
                ));
            }
            for f in plan.findings.iter().filter(|f| (f.phase == hp && f.piece == hs) || f.other == Some((hp, hs))) {
                let what = match f.kind {
                    FindingKind::Leakage => "data leakage",
                    FindingKind::PhaseOverlap => "overlap in the phase",
                    FindingKind::OutOfRange => "past the end of the file",
                };
                t.push_str(&format!("\n⚠ {what}: rows {}–{}", int(f.range.start), int(f.range.last())));
            }
            t.push_str("\nClick to edit");
            let resp = resp.on_hover_text_at_pointer(t);
            if resp.clicked() {
                v.selected_phase = hp;
                v.selected_pieces = vec![hs];
            }
        }
        // legend + summary
        ui.add_space(2.0);
        ui.horizontal_wrapped(|ui| {
            for s in &env.sources {
                if plan.segments.iter().any(|g| g.source == s.name) {
                    let idx = env.sources.iter().position(|x| x.name == s.name).unwrap_or(0);
                    legend(ui, common::source_color(idx, 0), &s.name);
                }
            }
            if plan.findings.iter().any(|f| f.kind == FindingKind::Leakage) {
                legend_hatch(ui, palette::ERROR, "training and prediction share rows (leakage)");
            }
            if plan.findings.iter().any(|f| f.kind == FindingKind::PhaseOverlap) {
                legend_hatch(ui, palette::WARNING, "overlap inside a phase");
            }
            if plan.findings.iter().any(|f| f.kind == FindingKind::OutOfRange) {
                legend_hatch(ui, palette::ERROR, "past the end of the file");
            }
            if total > 0 {
                legend_hatch(ui, c.text_faint, "unused");
            }
        });
        let leaks = plan.findings.iter().filter(|f| f.kind == FindingKind::Leakage).count();
        let oor = plan.findings.iter().filter(|f| f.kind == FindingKind::OutOfRange).count();
        if leaks + oor > 0 {
            ui.add_space(4.0);
            if oor > 0 {
                ui.label(
                    RichText::new(format!(
                        "{}  {} past the end of the file — the API server will refuse the experiment.",
                        icons::WARNING_OCTAGON,
                        if oor == 1 { "1 slice reads".to_string() } else { format!("{oor} slices read") }
                    ))
                    .size(12.0)
                    .color(common::ink(ui, palette::ERROR)),
                );
            }
            if leaks > 0 {
                ui.label(
                    RichText::new(format!("{}  Prediction reuses training rows in {}: the scores will look better than they are. Move the prediction slices to unused rows unless this is intended.", icons::WARNING, nerl_theme::text::plural(leaks, "place")))
                        .size(12.0)
                        .color(common::ink(ui, palette::WARNING)),
                );
            }
        }
    });
}

fn legend(ui: &mut Ui, col: Color32, text: &str) {
    let (r, _) = ui.allocate_exact_size(Vec2::new(14.0, 10.0), Sense::hover());
    ui.painter().rect_filled(r, CornerRadius::same(3), alpha(col, 190));
    ui.label(faint(ui, text));
    ui.add_space(6.0);
}

fn legend_hatch(ui: &mut Ui, col: Color32, text: &str) {
    let (r, _) = ui.allocate_exact_size(Vec2::new(14.0, 10.0), Sense::hover());
    hatch(ui.painter(), r, alpha(col, 220), 4.0);
    ui.painter().rect_stroke(r, CornerRadius::same(2), Stroke::new(1.0, col), egui::StrokeKind::Inside);
    ui.label(faint(ui, text));
    ui.add_space(6.0);
}
