//! Step 4 – review: per phase and per worker totals (batches, samples,
//! estimated duration from the sources' sending rate, bytes on the wire by
//! transmission precision) and every check, each clickable to jump to it.

use super::common::{self, faint, int};
use super::Env;
use egui::{Align, CursorIcon, Layout, RichText, Sense, Ui, Vec2};
use nerl_model::experiment_plan::{self as plan, FindingKind};
use nerl_model::{Experiment, Loc, Severity};
use nerl_theme::palette;
use nerl_theme::{colors, icons, widgets as tw, ThemeMode};

/// One line of the checks list.
struct Check {
    severity: Severity,
    text: String,
    target: Option<(usize, Option<usize>)>,
}

fn checks(e: &Experiment, env: &Env) -> Vec<Check> {
    let mut out: Vec<Check> = Vec::new();
    for i in &env.issues {
        let target = match i.loc {
            Loc::Phase(p) => Some((p, None)),
            Loc::Piece(p, s) => Some((p, Some(s))),
            _ => None,
        };
        let where_ = target.and_then(|(p, _)| e.phases.get(p)).map(|p| format!("{}: ", p.name)).unwrap_or_default();
        out.push(Check { severity: i.severity, text: format!("{where_}{}", i.message), target });
    }
    for f in &env.plan.findings {
        let ph = &e.phases[f.phase];
        let src = ph.pieces.get(f.piece).map(|p| p.source_name.as_str()).unwrap_or("?");
        let rows = format!("rows {}–{}", int(f.range.start), int(f.range.last()));
        let other = f.other.and_then(|(p, _)| e.phases.get(p)).map(|p| p.name.clone()).unwrap_or_default();
        let text = match f.kind {
            FindingKind::Leakage => format!("{}: {src} predicts {rows}, which {other} trains on (data leakage)", ph.name),
            FindingKind::PhaseOverlap => format!("{}: two slices stream the same {rows}", ph.name),
            FindingKind::OutOfRange => format!("{}: {src} reads {rows}, past the end of the file", ph.name),
        };
        out.push(Check { severity: f.severity(), text, target: Some((f.phase, Some(f.piece))) });
    }
    for m in &env.mapping {
        if m.severity == Severity::Error {
            continue; // the validator reports missing / unknown workers already
        }
        let name = e.phases.get(m.phase).map(|p| p.name.as_str()).unwrap_or("?");
        out.push(Check { severity: m.severity, text: format!("{name}: {}", m.message), target: Some((m.phase, m.piece)) });
    }
    out.sort_by_key(|c| c.severity);
    out
}

/// The review card. Returns a phase / piece to focus when a check is clicked.
pub fn card(ui: &mut Ui, e: &Experiment, env: &Env) -> Option<(usize, Option<usize>)> {
    let mut focus = None;
    let w = ui.available_width();
    let wide = w >= 980.0;
    let left_w = if wide { ((w - 16.0) * 0.6).floor() } else { w };
    let right_w = if wide { w - 16.0 - left_w } else { w };
    let tables = |ui: &mut Ui| {
        tw::card(ui, None, |ui| {
            ui.set_min_width(ui.available_width());
            phase_table(ui, e, env);
            ui.add_space(14.0);
            worker_table(ui, e, env);
        });
    };
    let mut checks_card = |ui: &mut Ui| {
        tw::card(ui, None, |ui| {
            ui.set_min_width(ui.available_width());
            focus = check_list(ui, e, env);
        });
    };
    if wide {
        ui.horizontal_top(|ui| {
            ui.spacing_mut().item_spacing.x = 16.0;
            ui.allocate_ui_with_layout(Vec2::new(left_w, 0.0), Layout::top_down(Align::Min), |ui| {
                ui.set_width(left_w);
                tables(ui);
            });
            ui.allocate_ui_with_layout(Vec2::new(right_w, 0.0), Layout::top_down(Align::Min), |ui| {
                ui.set_width(right_w);
                checks_card(ui);
            });
        });
    } else {
        tables(ui);
        ui.add_space(12.0);
        checks_card(ui);
    }
    focus
}

/// A table cell with a name, elided past [`NAME_CELL_W`] (full name on hover).
fn name_cell(ui: &mut Ui, text: &str, strong: bool) {
    let c = colors(ThemeMode::of_ui(ui));
    let font = if strong { egui::FontId::new(13.0, nerl_theme::fonts::heading_family()) } else { egui::FontId::proportional(12.5) };
    nerl_theme::text::fitted_label(ui, text, font, if strong { c.text } else { c.text_faint }, NAME_CELL_W);
}

/// Widest a name column of the review tables gets.
const NAME_CELL_W: f32 = 240.0;

fn header(ui: &mut Ui, cols: &[&str]) {
    let c = colors(ThemeMode::of_ui(ui));
    for h in cols {
        ui.label(RichText::new(*h).size(11.5).color(c.text_faint));
    }
    ui.end_row();
}

fn phase_table(ui: &mut Ui, e: &Experiment, env: &Env) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.label(RichText::new(format!("{}  Per phase", icons::FLOW_ARROW)).size(14.0).color(c.text));
    ui.add_space(4.0);
    let bs = plan::batch_size(e).unwrap_or(0);
    egui::ScrollArea::horizontal().id_salt("exp-review-phases-scroll").show(ui, |ui| {
        egui::Grid::new("exp-review-phases").striped(true).spacing([18.0, 6.0]).show(ui, |ui| {
            header(ui, &["Phase", "Type", "Slices", "Batches sent", "Samples", "Est. time", "On the wire"]);
            for (pi, p) in e.phases.iter().enumerate() {
                let stats: Vec<_> = env.stats.iter().filter(|s| s.phase == pi).collect();
                let batches: u64 = stats.iter().map(|s| s.delivery.sends).sum();
                let samples: u64 = stats.iter().map(|s| s.delivery.batches * s.delivery.epochs * bs).sum();
                let bytes: Option<u64> = stats.iter().map(|s| s.bytes).sum();
                name_cell(ui, &p.name, true);
                common::pill(ui, &common::value("phaseType", &p.phase_type), common::phase_color(&p.phase_type));
                ui.label(p.pieces.len().to_string());
                ui.label(int(batches)).on_hover_text(
                "Batch messages put on the wire (broadcast sources send one per target worker; training repeats the source's data epochs)",
            );
                ui.label(int(samples)).on_hover_text("Samples streamed from the dataset (data epochs included)");
                match plan::phase_duration(&env.stats, pi) {
                    Some(s) if !stats.is_empty() => ui.label(format!("≈ {}", common::duration(s))),
                    _ => ui.label(faint(ui, "—")),
                }
                .on_hover_text("Sources stream in parallel at their sending rate (batches per second, from the cluster)");
                match bytes {
                    Some(b) if !stats.is_empty() => ui.label(common::bytes(b)),
                    _ => ui.label(faint(ui, "—")),
                }
                .on_hover_text(
                    "batch size × values per sample × bytes per value of the transmission precision (prediction sends features only)",
                );
                ui.end_row();
            }
        });
    });
}

fn worker_table(ui: &mut Ui, e: &Experiment, env: &Env) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.label(RichText::new(format!("{}  Per worker", icons::BRAIN)).size(14.0).color(c.text));
    ui.add_space(4.0);
    let loads = plan::worker_loads(e, env.dc.as_ref());
    if loads.is_empty() {
        ui.label(faint(ui, "No workers in the cluster yet."));
        return;
    }
    let bs = plan::batch_size(e).unwrap_or(0) as f64;
    let max_rows = 40;
    egui::ScrollArea::horizontal().id_salt("exp-review-workers").show(ui, |ui| {
        egui::Grid::new("exp-review-workers-grid").striped(true).spacing([18.0, 5.0]).show(ui, |ui| {
            let mut cols: Vec<String> = vec!["Worker".into(), "Client".into(), "Backend".into()];
            cols.extend(e.phases.iter().map(|p| p.name.clone()));
            cols.push("Samples received".into());
            let refs: Vec<&str> = cols.iter().map(String::as_str).collect();
            header(ui, &refs);
            for l in loads.iter().take(max_rows) {
                name_cell(ui, &l.worker, true);
                name_cell(ui, l.client.as_deref().unwrap_or("—"), false);
                ui.label(faint(ui, env.backends.get(&l.worker).copied().unwrap_or("—")));
                for (pi, b) in l.per_phase.iter().enumerate() {
                    let training = e.phases[pi].phase_type == "training";
                    if *b > 0.0 {
                        ui.label(format!("{} batches", common::count(*b)));
                    } else if env.dc.as_ref().is_some_and(|d| plan::is_coordinator(d, &l.worker)) {
                        ui.label(faint(ui, "aggregates"));
                    } else if training {
                        ui.label(RichText::new("no data").color(common::ink(ui, palette::WARNING)));
                    } else {
                        ui.label(faint(ui, "—"));
                    }
                }
                let total: f64 = l.per_phase.iter().sum();
                ui.label(common::count(total * bs));
                ui.end_row();
            }
        });
    });
    if loads.len() > max_rows {
        ui.label(faint(ui, format!("… and {} more workers", loads.len() - max_rows)));
    }
}

fn check_list(ui: &mut Ui, e: &Experiment, env: &Env) -> Option<(usize, Option<usize>)> {
    let c = colors(ThemeMode::of_ui(ui));
    let list = checks(e, env);
    let mut focus = None;
    ui.horizontal(|ui| {
        ui.label(RichText::new(format!("{}  Checks", icons::CHECKS)).size(14.0).color(c.text));
        let errors = list.iter().filter(|x| x.severity == Severity::Error).count();
        let warnings = list.iter().filter(|x| x.severity == Severity::Warning).count();
        if errors > 0 {
            common::pill(ui, &common::problems(errors, 0), palette::ERROR);
        }
        if warnings > 0 {
            common::pill(ui, &common::problems(0, warnings), palette::WARNING);
        }
    });
    ui.add_space(4.0);
    if list.is_empty() {
        ui.label(
            RichText::new(format!("{}  Everything looks good — ready to run.", icons::CHECK_CIRCLE))
                .color(common::ink(ui, palette::SUCCESS)),
        );
        return None;
    }
    {
        let shown = 30;
        for chk in list.iter().take(shown) {
            let col = common::severity_color(chk.severity);
            let text_col = if chk.severity == Severity::Error { col } else { c.text_weak };
            ui.horizontal_top(|ui| {
                ui.label(RichText::new(common::severity_icon(chk.severity)).color(if chk.severity == Severity::Info {
                    common::ink(ui, col)
                } else {
                    col
                }));
                let r = ui.add(egui::Label::new(RichText::new(&chk.text).size(12.5).color(text_col)).wrap().sense(Sense::click()));
                nerl_theme::widgets::focus_ring(ui, &r, 4.0);
                if let Some(t) = chk.target {
                    if r.on_hover_cursor(CursorIcon::PointingHand).on_hover_text("Show it").clicked() {
                        focus = Some(t);
                    }
                }
            });
        }
        if list.len() > shown {
            ui.label(faint(ui, format!("… and {} more", list.len() - shown)));
        }
    }
    focus
}
