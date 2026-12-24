//! Step 3 – phases: a horizontal timeline of phase cards (select, add,
//! reorder, duplicate, delete with confirmation) and the editor of the
//! selected phase: its data slices (source pieces) and the source → worker
//! mapping.

use super::common::{self, faint, int, pct};
use super::{mapping, Env, ExperimentView};
use egui::{Align, Align2, CornerRadius, FontId, Layout, RichText, Sense, Stroke, Ui, Vec2};
use nerl_model::experiment_plan::{self as plan, FindingKind, RowRange};
use nerl_model::{defs, Experiment, Phase, Severity, SourcePiece};
use nerl_theme::palette::{self, alpha};
use nerl_theme::{colors, icons, paint, widgets as tw, ThemeMode};

/// Width the slices table needs with its full-size columns.
const SLICES_FULL_W: f32 = 1000.0;

const CARD_W: f32 = 228.0;
const CARD_H: f32 = 92.0;

/// Batches and rows of a phase.
fn phase_totals(p: &Phase, bs: u64) -> (u64, Option<RowRange>) {
    let batches = p.pieces.iter().filter_map(|sp| sp.num_of_batches.trim().parse::<u64>().ok()).sum();
    let ranges: Vec<RowRange> = p.pieces.iter().filter_map(|sp| plan::piece_range(sp, bs)).collect();
    let span = (!ranges.is_empty())
        .then(|| RowRange::new(ranges.iter().map(|r| r.start).min().unwrap_or(0), ranges.iter().map(|r| r.end).max().unwrap_or(0)));
    (batches, span)
}

fn new_phase(e: &Experiment, kind: &str) -> Phase {
    Phase { name: plan::unique_phase_name(e, &format!("{kind}_phase")), phase_type: kind.into(), ..Default::default() }
}

/// The phase timeline.
pub fn timeline(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env) {
    let c = colors(ThemeMode::of_ui(ui));
    let bs = plan::batch_size(e).unwrap_or(0);
    egui::ScrollArea::horizontal().id_salt("exp-timeline").show(ui, |ui| {
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 0.0;
            for pi in 0..e.phases.len() {
                let p = &e.phases[pi];
                let (rect, resp) = ui.allocate_exact_size(Vec2::new(CARD_W, CARD_H), Sense::click());
                nerl_theme::widgets::focus_ring(ui, &resp, 12.0);
                let selected = pi == v.selected_phase;
                let pc = common::phase_color(&p.phase_type);
                let painter = ui.painter();
                paint::glass(painter, rect, 12.0, &c, ui.visuals().dark_mode);
                if selected {
                    paint::glow_rect(painter, rect, 12.0, c.glow, 0.6);
                    painter.rect_stroke(rect, CornerRadius::same(12), Stroke::new(1.6, c.accent_ink), egui::StrokeKind::Inside);
                } else if resp.hovered() {
                    painter.rect_stroke(rect, CornerRadius::same(12), Stroke::new(1.0, c.border), egui::StrokeKind::Inside);
                }
                let bar = egui::Rect::from_min_size(rect.min + egui::vec2(0.0, 12.0), Vec2::new(3.0, CARD_H - 24.0));
                painter.rect_filled(bar, CornerRadius::same(2), pc);
                // header: number + name
                let x = rect.min.x + 14.0;
                painter.text(
                    egui::pos2(x, rect.min.y + 12.0),
                    Align2::LEFT_TOP,
                    format!("{}", pi + 1),
                    FontId::proportional(11.0),
                    c.text_faint,
                );
                let name = if p.name.is_empty() { "(unnamed)".to_string() } else { p.name.clone() };
                let (_, cut) = nerl_theme::text::fit_text(
                    painter,
                    egui::pos2(x + 14.0, rect.min.y + 9.0),
                    Align2::LEFT_TOP,
                    &name,
                    FontId::new(14.0, nerl_theme::fonts::heading_family()),
                    c.text,
                    rect.max.x - 10.0 - (x + 14.0),
                );
                if cut {
                    resp.clone().on_hover_text(&name);
                }
                // type pill
                let label = format!("{}  {}", common::phase_icon(&p.phase_type), common::value("phaseType", &p.phase_type));
                let g = painter.layout_no_wrap(label, FontId::proportional(11.0), common::ink(ui, pc));
                let pill = egui::Rect::from_min_size(egui::pos2(x, rect.min.y + 33.0), g.size() + egui::vec2(14.0, 4.0));
                painter.rect(pill, CornerRadius::same(8), alpha(pc, 28), Stroke::new(1.0, alpha(pc, 110)), egui::StrokeKind::Inside);
                painter.galley(pill.min + egui::vec2(7.0, 2.0), g, pc);
                // stats
                let (batches, span) = phase_totals(p, bs);
                let line1 = format!("{} slice{} · {} batches", p.pieces.len(), if p.pieces.len() == 1 { "" } else { "s" }, int(batches));
                painter.text(egui::pos2(x, rect.min.y + 57.0), Align2::LEFT_TOP, line1, FontId::proportional(11.5), c.text_weak);
                let line2 = match (span, env.total_rows) {
                    (Some(r), Some(t)) if t > 0 => format!("rows {}–{} · {}", int(r.start), int(r.last()), pct(r.len(), t)),
                    (Some(r), _) => format!("rows {}–{}", int(r.start), int(r.last())),
                    _ => "no data yet".into(),
                };
                painter.text(egui::pos2(x, rect.min.y + 73.0), Align2::LEFT_TOP, line2, FontId::proportional(11.0), c.text_faint);
                // problems badge
                let worst = phase_worst(env, pi);
                if let Some((sev, n)) = worst {
                    let col = common::severity_color(sev);
                    let pos = egui::pos2(rect.max.x - 14.0, rect.min.y + 41.0);
                    let txt = format!("{} {n}", common::severity_icon(sev));
                    let g = painter.layout_no_wrap(txt, FontId::proportional(11.0), col);
                    let r = egui::Rect::from_min_size(pos - egui::vec2(g.size().x + 10.0, 8.0), g.size() + egui::vec2(10.0, 3.0));
                    painter.rect_filled(r, CornerRadius::same(7), alpha(col, 34));
                    painter.galley(r.min + egui::vec2(5.0, 1.5), g, col);
                }
                let resp = resp.on_hover_text(format!("{} — click to edit", p.name));
                if resp.clicked() && v.selected_phase != pi {
                    v.selected_phase = pi;
                    v.selected_pieces.clear();
                }
                // connector
                let (cr, _) = ui.allocate_exact_size(Vec2::new(30.0, CARD_H), Sense::hover());
                let y = cr.center().y;
                ui.painter().line_segment([egui::pos2(cr.min.x + 4.0, y), egui::pos2(cr.max.x - 6.0, y)], Stroke::new(1.2, c.border));
                ui.painter().text(
                    egui::pos2(cr.max.x - 6.0, y),
                    Align2::CENTER_CENTER,
                    icons::CARET_RIGHT,
                    FontId::proportional(12.0),
                    c.text_faint,
                );
            }
            // add card
            let (rect, _) = ui.allocate_exact_size(Vec2::new(170.0, CARD_H), Sense::hover());
            ui.painter().rect_stroke(rect, CornerRadius::same(12), Stroke::new(1.0, c.border), egui::StrokeKind::Inside);
            let mut child =
                ui.new_child(egui::UiBuilder::new().max_rect(rect.shrink2(egui::vec2(10.0, 10.0))).layout(Layout::top_down(Align::Min)));
            child.spacing_mut().item_spacing.y = 5.0;
            child.label(faint(&child, "Add a phase"));
            let tr = child.add_sized(
                [150.0, 23.0],
                egui::Button::new(
                    RichText::new(format!("{}  Training", icons::BRAIN)).color(common::ink(&child, common::training_color())),
                ),
            );
            if tr.on_hover_text("Workers learn from the rows of this phase").clicked() {
                e.phases.push(new_phase(e, "training"));
                v.selected_phase = e.phases.len() - 1;
                v.selected_pieces.clear();
            }
            let pr = child.add_sized(
                [150.0, 23.0],
                egui::Button::new(
                    RichText::new(format!("{}  Prediction", icons::TARGET)).color(common::ink(&child, common::prediction_color())),
                ),
            );
            if pr.on_hover_text("Workers predict the rows of this phase; labels stay with the API server for scoring").clicked() {
                e.phases.push(new_phase(e, "prediction"));
                v.selected_phase = e.phases.len() - 1;
                v.selected_pieces.clear();
            }
        });
    });
}

/// Worst severity of a phase and the number of problems of that severity.
fn phase_worst(env: &Env, pi: usize) -> Option<(Severity, usize)> {
    let mut sev: Vec<Severity> = Vec::new();
    for i in &env.issues {
        match i.loc {
            nerl_model::Loc::Phase(p) | nerl_model::Loc::Piece(p, _) if p == pi => sev.push(i.severity),
            _ => {}
        }
    }
    sev.extend(env.plan.findings.iter().filter(|f| f.phase == pi && f.kind != FindingKind::PhaseOverlap).map(|f| f.severity()));
    sev.extend(env.mapping.iter().filter(|f| f.phase == pi && f.severity == Severity::Warning).map(|f| f.severity));
    let worst = sev.iter().min().copied()?;
    if worst == Severity::Info {
        return None;
    }
    Some((worst, sev.iter().filter(|s| **s == worst).count()))
}

/// The editor of the selected phase.
pub fn editor(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env) {
    let c = colors(ThemeMode::of_ui(ui));
    if e.phases.is_empty() {
        tw::card(ui, None, |ui| {
            ui.set_min_width(ui.available_width());
            common::empty_state(
                ui,
                icons::FLOW_ARROW,
                "No phases yet",
                "Add a training phase (workers learn) and a prediction phase (workers are scored) above, or let Auto-plan create both.",
            );
        });
        return;
    }
    let pi = v.selected_phase.min(e.phases.len() - 1);
    let n = e.phases.len();
    tw::card(ui, None, |ui| {
        ui.set_min_width(ui.available_width());
        // header
        let mut action: Option<&str> = None;
        ui.horizontal(|ui| {
            let pc = common::phase_color(&e.phases[pi].phase_type);
            ui.label(RichText::new(common::phase_icon(&e.phases[pi].phase_type)).size(20.0).color(pc));
            ui.add(
                egui::TextEdit::singleline(&mut e.phases[pi].name)
                    .font(FontId::new(17.0, nerl_theme::fonts::heading_family()))
                    .desired_width(240.0)
                    .hint_text("phase name"),
            )
            .on_hover_text(common::tip("phaseName"));
            ui.add_space(6.0);
            let choices: Vec<(&str, String)> = defs::PHASE_TYPES.iter().map(|t| (*t, common::value("phaseType", t))).collect();
            common::segmented(ui, &mut e.phases[pi].phase_type, &choices);
            if !defs::PHASE_TYPES.contains(&e.phases[pi].phase_type.as_str()) {
                ui.label(RichText::new(format!("unknown type '{}'", e.phases[pi].phase_type)).color(palette::ERROR));
            }
            ui.with_layout(Layout::right_to_left(Align::Center), |ui| {
                if common::icon_button(ui, icons::TRASH, "Delete this phase…").clicked() {
                    action = Some("delete");
                }
                if common::icon_button(ui, icons::COPY, "Duplicate this phase (placed right after it)").clicked() {
                    action = Some("dup");
                }
                if ui
                    .add_enabled(pi + 1 < n, egui::Button::new(RichText::new(icons::ARROW_RIGHT).size(15.0)).frame(false))
                    .on_hover_text("Run later")
                    .clicked()
                {
                    action = Some("later");
                }
                if ui
                    .add_enabled(pi > 0, egui::Button::new(RichText::new(icons::ARROW_LEFT).size(15.0)).frame(false))
                    .on_hover_text("Run earlier")
                    .clicked()
                {
                    action = Some("earlier");
                }
                ui.label(faint(ui, format!("Phase {} of {n}", pi + 1)));
            });
        });
        let explain = if e.phases[pi].phase_type == "training" {
            "Workers learn from these rows (features + labels are streamed; sources repeat them for their data epochs)."
        } else {
            "Workers predict these rows (only features are streamed; the API server keeps the labels to score the predictions)."
        };
        ui.label(faint(ui, explain));
        match action {
            Some("delete") => v.confirm_delete = Some(pi),
            Some("dup") => {
                let mut copy = e.phases[pi].clone();
                copy.name = plan::unique_phase_name(e, &format!("{}_copy", e.phases[pi].name));
                e.phases.insert(pi + 1, copy);
                v.selected_phase = pi + 1;
            }
            Some("later") => {
                e.phases.swap(pi, pi + 1);
                v.selected_phase = pi + 1;
            }
            Some("earlier") => {
                e.phases.swap(pi, pi - 1);
                v.selected_phase = pi - 1;
            }
            _ => {}
        }
        let pi = v.selected_phase.min(e.phases.len() - 1);
        ui.add_space(12.0);
        slices(v, ui, e, env, pi);
        ui.add_space(16.0);
        ui.painter().hline(ui.min_rect().x_range(), ui.cursor().top() - 6.0, Stroke::new(1.0, c.hairline));
        mapping::section(v, ui, e, env, pi);
    });
}

/// Findings of one piece, worst first: (severity, text).
fn piece_notes(env: &Env, e: &Experiment, pi: usize, si: usize) -> Vec<(Severity, String)> {
    let mut out = Vec::new();
    let name_of = |(p, s): (usize, usize)| {
        let ph = &e.phases[p];
        format!("{} of {}", ph.pieces.get(s).map(|x| x.source_name.as_str()).unwrap_or("?"), ph.name)
    };
    for f in env.plan.findings.iter() {
        let mine = (f.phase == pi && f.piece == si) || f.other == Some((pi, si));
        if !mine {
            continue;
        }
        let other = if f.phase == pi && f.piece == si { f.other } else { Some((f.phase, f.piece)) };
        let rows = format!("rows {}–{}", int(f.range.start), int(f.range.last()));
        let t = match f.kind {
            FindingKind::OutOfRange => {
                format!("Reads past the end of the file: {rows} do not exist ({} data rows)", int(env.total_rows.unwrap_or(0)))
            }
            FindingKind::Leakage => format!(
                "Data leakage: {rows} are also used by {} (training and prediction share rows)",
                other.map(name_of).unwrap_or_default()
            ),
            FindingKind::PhaseOverlap => format!("Overlaps {} in this phase on {rows}", other.map(name_of).unwrap_or_default()),
        };
        out.push((f.severity(), t));
    }
    for i in &env.issues {
        if i.loc == nerl_model::Loc::Piece(pi, si) {
            out.push((i.severity, i.message.clone()));
        }
    }
    out.sort_by_key(|x| x.0);
    out
}

/// The data slices (source pieces) of a phase.
fn slices(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env, pi: usize) {
    let c = colors(ThemeMode::of_ui(ui));
    let bs = plan::batch_size(e).unwrap_or(0);
    ui.horizontal(|ui| {
        ui.label(RichText::new(format!("{}  Data slices", icons::ROWS)).size(14.5).color(c.text));
        ui.label(faint(ui, "each slice streams whole batches of consecutive rows"));
        ui.with_layout(Layout::right_to_left(Align::Center), |ui| {
            if common::action_button(ui, icons::PLUS, "Add slice", "Add a data slice starting after the rows already used").clicked() {
                let used: Vec<&str> = e.phases[pi].pieces.iter().map(|p| p.source_name.as_str()).collect();
                let src = env
                    .sources
                    .iter()
                    .find(|s| !used.contains(&s.name.as_str()))
                    .or(env.sources.first())
                    .map(|s| s.name.clone())
                    .unwrap_or_default();
                let start = plan::next_free_row(e);
                e.phases[pi].pieces.push(SourcePiece {
                    source_name: src,
                    starting_sample: start.to_string(),
                    num_of_batches: "100".into(),
                    workers: String::new(),
                    nerltensor_type: Some("float".into()),
                    ..Default::default()
                });
                v.selected_pieces = vec![e.phases[pi].pieces.len() - 1];
            }
        });
    });
    ui.add_space(4.0);
    if e.phases[pi].pieces.is_empty() {
        common::empty_state(
            ui,
            icons::ROWS,
            "No data slices",
            "A slice says which source streams which rows of the dataset. Add one to start.",
        );
        return;
    }
    let total = env.total_rows;
    let mut remove = None;
    let mut dup = None;
    // narrow windows: smaller pickers and a one-line row range (the rest on hover)
    let compact = ui.available_width() < SLICES_FULL_W;
    egui::Grid::new(("exp-slices", pi)).num_columns(8).spacing([12.0, 8.0]).min_row_height(30.0).show(ui, |ui| {
        for h in ["", "sourceName", "startingSample", "numOfBatches", "piece.rows", "nerltensorType", "piece.workers", ""] {
            if h.is_empty() {
                ui.label("");
            } else {
                ui.label(RichText::new(common::title(h)).size(11.5).color(c.text_faint)).on_hover_text(common::tip(h));
            }
        }
        ui.end_row();
        for si in 0..e.phases[pi].pieces.len() {
            let col = env.piece_color(&e.phases[pi], si);
            let notes = piece_notes(env, e, pi, si);
            let selected = v.selected_pieces.contains(&si);
            // colour + index
            let (r, resp) = ui.allocate_exact_size(Vec2::new(26.0, 26.0), Sense::click());
            nerl_theme::widgets::focus_ring(ui, &resp, 13.0);
            ui.painter().circle_filled(r.center(), if selected { 8.0 } else { 6.5 }, col);
            if selected {
                ui.painter().circle_stroke(r.center(), 11.0, Stroke::new(1.4, alpha(col, 160)));
            }
            if resp.on_hover_text("Select this slice on the mapping below").clicked() {
                v.selected_pieces = vec![si];
            }
            let sp = &mut e.phases[pi].pieces[si];
            // source
            let meta = env.source(&sp.source_name);
            let shown = match meta {
                Some(m) => format!("{}  {}", common::source_type_icon(&m.type_code), sp.source_name),
                None if sp.source_name.is_empty() => "choose…".into(),
                None => format!("{}  {} (not in cluster)", icons::WARNING, sp.source_name),
            };
            // a fixed-width picker: long source names are elided (full name on hover)
            let src_name = sp.source_name.clone();
            egui::ComboBox::from_id_salt(("exp-src", pi, si))
                .selected_text(shown)
                .width(if compact { 130.0 } else { 200.0 })
                .truncate()
                .show_ui(ui, |ui| {
                    for s in &env.sources {
                        let label = format!(
                            "{}  {}   ·  {}",
                            common::source_type_icon(&s.type_code),
                            s.name,
                            common::value("source.type", &s.type_code)
                        );
                        if ui.selectable_label(sp.source_name == s.name, label).on_hover_text(s.info.policy.explain()).clicked() {
                            sp.source_name = s.name.clone();
                        }
                    }
                    if env.sources.is_empty() {
                        ui.label("The cluster has no sources yet");
                    }
                })
                .response
                .on_hover_text(src_name);
            let oor = notes.iter().find(|n| n.0 == Severity::Error).map(|n| n.1.clone());
            common::int_field(ui, &mut sp.starting_sample, 0, if compact { 72.0 } else { 96.0 }, None)
                .on_hover_text(common::tip("startingSample"));
            ui.horizontal(|ui| {
                common::int_field(ui, &mut sp.num_of_batches, 1, if compact { 60.0 } else { 80.0 }, oor.as_deref());
                if let (Some(t), Some(r)) = (total, plan::piece_range(sp, bs)) {
                    if r.end > t && bs > 0 && t > r.start {
                        let fit = (t - r.start) / bs;
                        if fit > 0
                            && ui
                                .small_button("Fit")
                                .on_hover_text(format!("Use {fit} batches so the slice ends inside the file"))
                                .clicked()
                        {
                            sp.num_of_batches = fit.to_string();
                        }
                    }
                }
            });
            // rows streamed
            ui.horizontal(|ui| {
                ui.set_min_width(if compact { 120.0 } else { 210.0 });
                match plan::piece_range(sp, bs) {
                    Some(r) => {
                        let share = total.map(|t| format!(" · {} of the dataset", pct(r.len(), t))).unwrap_or_default();
                        let samples = format!("{} samples{share}", int(r.len()));
                        ui.vertical(|ui| {
                            ui.spacing_mut().item_spacing.y = 0.0;
                            let rows =
                                ui.label(RichText::new(format!("rows {} – {}", int(r.start), int(r.last()))).size(12.5).color(c.text));
                            if compact {
                                rows.on_hover_text(samples);
                            } else {
                                ui.label(faint(ui, samples));
                            }
                        });
                    }
                    None => {
                        ui.label(faint(ui, "—"));
                    }
                }
                if let Some((sev, _)) = notes.first() {
                    let tip = notes.iter().map(|n| format!("• {}", n.1)).collect::<Vec<_>>().join("\n");
                    ui.label(RichText::new(common::severity_icon(*sev)).size(15.0).color(common::severity_color(*sev))).on_hover_text(tip);
                }
            });
            // precision
            let mut t = sp.nerltensor_type.clone().unwrap_or_default();
            let shown = if t.is_empty() { "Float32 (default)".to_string() } else { common::precision(&t) };
            let mut changed = false;
            egui::ComboBox::from_id_salt(("exp-nt", pi, si))
                .selected_text(shown)
                .width(if compact { 104.0 } else { 150.0 })
                .truncate()
                .show_ui(ui, |ui| {
                    for ty in defs::NERLTENSOR_TYPES {
                        let bytes = defs::nerltensor_bytes(ty).unwrap_or(0);
                        let label = format!("{}   · {} B per value", common::precision(ty), bytes);
                        if ui.selectable_label(t == *ty, label).on_hover_text(defs::nerltensor_help(ty)).clicked() {
                            t = ty.to_string();
                            changed = true;
                        }
                    }
                })
                .response
                .on_hover_text(common::tip("nerltensorType"));
            if changed {
                sp.nerltensor_type = Some(t);
            }
            // targets
            let n = sp.worker_list().len();
            let txt = match n {
                0 => format!("{} none", icons::WARNING),
                1 => format!("{} 1 worker", icons::BRAIN),
                _ => format!("{} {}", icons::BRAIN, nerl_theme::text::plural(n, "worker")),
            };
            let col = if n == 0 { palette::ERROR } else { palette::role::WORKER };
            let b = egui::Button::new(RichText::new(txt).size(12.0).color(common::ink(ui, col)))
                .fill(alpha(col, 22))
                .stroke(Stroke::new(1.0, alpha(col, 90)))
                .corner_radius(CornerRadius::same(9));
            if ui
                .add(b)
                .on_hover_text(format!(
                    "{}\nClick to select it on the mapping",
                    if n == 0 { "No target workers".to_string() } else { sp.workers.replace(',', ", ") }
                ))
                .clicked()
            {
                v.selected_pieces = vec![si];
            }
            ui.horizontal(|ui| {
                if common::icon_button(ui, icons::COPY, "Duplicate this slice (starts after the used rows)").clicked() {
                    dup = Some(si);
                }
                if common::icon_button(ui, icons::TRASH, "Remove this slice (undo with Ctrl/⌘+Z)").clicked() {
                    remove = Some(si);
                }
            });
            ui.end_row();
        }
    });
    if let Some(si) = dup {
        let mut copy = e.phases[pi].pieces[si].clone();
        copy.starting_sample = plan::next_free_row(e).to_string();
        e.phases[pi].pieces.insert(si + 1, copy);
        v.selected_pieces = vec![si + 1];
    }
    if let Some(si) = remove {
        e.phases[pi].pieces.remove(si);
        v.selected_pieces.retain(|x| *x != si);
        for x in &mut v.selected_pieces {
            if *x > si {
                *x -= 1;
            }
        }
    }
}

/// Delete confirmation for a phase.
pub fn confirm_delete(v: &mut ExperimentView, ctx: &egui::Context, e: &mut Experiment, pi: usize) {
    let Some(p) = e.phases.get(pi) else {
        v.confirm_delete = None;
        return;
    };
    let (name, slices) = (p.name.clone(), p.pieces.len());
    let mut close = false;
    let r = egui::Modal::new(egui::Id::unique("exp-delete-phase")).backdrop_color(egui::Color32::from_black_alpha(150)).show(ctx, |ui| {
        ui.set_width(380.0);
        ui.label(RichText::new(format!("{}  Delete phase “{name}”?", icons::TRASH)).size(16.0).strong());
        ui.add_space(4.0);
        ui.label(format!(
            "Its {} and their worker targets are removed. You can undo with Ctrl/⌘+Z.",
            nerl_theme::text::plural(slices, "data slice")
        ));
        ui.add_space(10.0);
        ui.horizontal(|ui| {
            if tw::primary_button(ui, "Delete phase").clicked() {
                e.phases.remove(pi);
                v.selected_phase = pi.saturating_sub(1);
                v.selected_pieces.clear();
                close = true;
            }
            if ui.button("Cancel").clicked() || ui.input(|i| i.key_pressed(egui::Key::Escape)) {
                close = true;
            }
        });
    });
    if close || r.should_close() {
        v.confirm_delete = None;
    }
}
