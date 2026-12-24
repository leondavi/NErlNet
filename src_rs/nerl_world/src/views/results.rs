//! Results page: run history on the left; the selected run's training,
//! prediction, communication, federated and reproducibility views.

use super::charts::{confusion_grid, grouped_bars};
use super::hud::{self, AMBER, CYAN, VIOLET};
use super::widgets::{c, empty_state, fmt_opt, kv_grid, note, pill, segmented};
use crate::app::NerlWorldApp;
use crate::config::precision::human_bytes;
use crate::results::fl::FlRound;
use crate::results::history::load_record;
use crate::results::model::{Manifest, PhaseResults, RunRecord};
use crate::task::{take_done, Task};
use egui::{RichText, Ui};
use nerl_theme::palette;
use nerl_theme::widgets::card;
use serde_json::Value;
use std::path::{Path, PathBuf};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tab {
    #[default]
    Overview,
    Training,
    Prediction,
    Communication,
    Federated,
    Reproducibility,
}

impl Tab {
    /// `--tab NAME` (case-insensitive tab title).
    pub fn from_name(name: &str) -> Option<Tab> {
        let all = [
            Tab::Overview,
            Tab::Training,
            Tab::Prediction,
            Tab::Communication,
            Tab::Federated,
            Tab::Reproducibility,
        ];
        let n = name.trim().to_ascii_lowercase();
        all.into_iter()
            .find(|t| format!("{t:?}").to_ascii_lowercase() == n)
    }
}

/// The run's errors from the manifest and the results file, each once (the
/// controller copies the bridge's errors into the manifest).
fn unique_errors<'a>(manifest: &'a [String], record: &'a [String]) -> Vec<&'a String> {
    let mut out: Vec<&String> = Vec::new();
    for e in manifest.iter().chain(record) {
        if !out.iter().any(|x| x.trim() == e.trim()) {
            out.push(e);
        }
    }
    out
}

fn status_color(s: &str) -> egui::Color32 {
    match s {
        "completed" => palette::SUCCESS,
        "failed" => palette::ERROR,
        "cancelled" => palette::WARNING,
        _ => palette::INFO,
    }
}

fn load(dir: &Path) -> Result<(RunRecord, Manifest), String> {
    let text = std::fs::read_to_string(dir.join("manifest.json"))
        .map_err(|e| format!("manifest.json: {e}"))?;
    let manifest: Manifest =
        serde_json::from_str(&text).map_err(|e| format!("manifest.json: {e}"))?;
    let record = load_record(dir).unwrap_or_default();
    Ok((record, manifest))
}

/// Select the newest run when none is selected and load the selected one
/// in the background (Results and Export show the same run).
pub fn ensure_selected(app: &mut NerlWorldApp) {
    // Finish background loads.
    if let Some((dir, r)) = take_done(&mut app.results.load_task) {
        if Some(&dir) == app.results.selected.as_ref() {
            match r {
                Ok((rec, man)) => {
                    app.results.record = Some(rec);
                    app.results.manifest = Some(man);
                    app.results.load_error = None;
                }
                Err(e) => app.results.load_error = Some(e),
            }
        }
    }
    if app.results.selected.is_none() {
        // the newest run that has results (an unfinished run folder has none)
        app.results.selected = app
            .history
            .iter()
            .find(|e| e.has_results)
            .or_else(|| app.history.first())
            .map(|e| e.dir.clone());
    }
    if let Some(dir) = app.results.selected.clone() {
        if app.results.record.is_none()
            && app.results.load_task.is_none()
            && app.results.load_error.is_none()
        {
            let d = dir.clone();
            app.results.load_task = Some(Task::spawn(app.waker.clone(), move || {
                (d.clone(), load(&d))
            }));
        }
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    ensure_selected(app);
    run_picker(app, ui);
    egui::CentralPanel::default()
        .frame(egui::Frame::new())
        .show(ui, |ui| {
            if app.history.is_empty() && app.results.selected.is_none() {
                empty_state(
                    ui,
                    nerl_theme::icons::CHART_LINE,
                    "No runs yet",
                    "Finished runs appear here with their figures, metrics and manifest.",
                    None,
                );
                return;
            }
            if let Some(e) = app.results.load_error.clone() {
                super::widgets::error_card(
                    ui,
                    "Cannot open this run",
                    &e,
                    "The folder may have been moved or was written by a failed run.",
                    None,
                );
                return;
            }
            let (Some(record), Some(manifest), Some(dir)) = (
                app.results.record.clone(),
                app.results.manifest.clone(),
                app.results.selected.clone(),
            ) else {
                ui.add(egui::Spinner::new());
                return;
            };
            run_view(app, ui, &dir, &record, &manifest);
        });
}

/// Select a run folder for the Results step (loads it in the background).
pub fn select_run(app: &mut NerlWorldApp, dir: &Path) {
    if app.results.selected.as_deref() == Some(dir) && app.results.record.is_some() {
        return;
    }
    app.results.selected = Some(dir.to_path_buf());
    app.results.record = None;
    app.results.manifest = None;
    app.results.load_error = None;
    app.results.load_task = None;
    app.results.phase = 0;
}

/// Compact selector of the run shown (the full list is the Runs step).
fn run_picker(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let current = app.results.selected.clone();
    let label = current
        .as_ref()
        .and_then(|d| app.history.iter().find(|e| &e.dir == d))
        .map(|e| {
            format!(
                "{} · {} · {}",
                e.when(),
                e.manifest.experiment_name,
                e.manifest.variant
            )
        })
        .unwrap_or_else(|| "— pick a run —".into());
    let mut pick: Option<PathBuf> = None;
    ui.horizontal(|ui| {
        ui.label(RichText::new("Run").strong().color(col.text_weak));
        egui::ComboBox::from_id_salt("results_run_pick")
            .selected_text(label)
            .width(420.0)
            .show_ui(ui, |ui| {
                for e in &app.history {
                    let text = format!(
                        "{} · {} · {} · {}",
                        e.when(),
                        e.manifest.experiment_name,
                        e.manifest.variant,
                        if e.manifest.partial_results.is_empty() {
                            e.manifest.status.clone()
                        } else {
                            format!("{} (partial results)", e.manifest.status)
                        }
                    );
                    if ui
                        .selectable_label(current.as_ref() == Some(&e.dir), text)
                        .clicked()
                    {
                        pick = Some(e.dir.clone());
                    }
                }
            });
        if ui
            .small_button(format!("{} All runs", nerl_theme::icons::LIST_CHECKS))
            .clicked()
        {
            app.page = crate::app::Page::Runs;
        }
    });
    if let Some(d) = pick {
        select_run(app, &d);
    }
    ui.add_space(4.0);
}

/// Partial-results lines of a run: from its phases, else from the manifest.
pub fn partial_lines(record: &RunRecord, manifest: &Manifest) -> Vec<String> {
    let from_record = record.partial_reasons();
    if from_record.is_empty() {
        manifest.partial_results.clone()
    } else {
        from_record
    }
}

/// Amber "Partial results" badge; the tooltip names the missing results chunks.
pub fn partial_badge(ui: &mut Ui, lines: &[String]) {
    if lines.is_empty() {
        return;
    }
    pill(ui, &format!("{} Partial results", nerl_theme::icons::WARNING), palette::WARNING).on_hover_text(format!(
        "{}\nA results chunk never reached the API server; the statistics use the received batches only.",
        lines.join("\n")
    ));
}

fn run_view(
    app: &mut NerlWorldApp,
    ui: &mut Ui,
    dir: &Path,
    record: &RunRecord,
    manifest: &Manifest,
) {
    let col = c(ui);
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            // Title truncates (full text on hover) so it never runs under the buttons.
            let title = if record.experiment_name.is_empty() {
                &manifest.experiment_name
            } else {
                &record.experiment_name
            };
            let folder = dir
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_default();
            ui.horizontal(|ui| {
                let (bar, _) = ui.allocate_exact_size(egui::vec2(4.0, 34.0), egui::Sense::hover());
                ui.painter()
                    .rect_filled(bar, egui::CornerRadius::same(2), col.accent);
                ui.vertical(|ui| {
                    ui.add(
                        egui::Label::new(RichText::new(title).size(21.0).strong().color(col.text))
                            .truncate(),
                    )
                    .on_hover_text(title);
                    ui.horizontal(|ui| {
                        pill(ui, &manifest.status, status_color(&manifest.status));
                        partial_badge(ui, &partial_lines(record, manifest));
                        ui.add(
                            egui::Label::new(
                                RichText::new(format!("{} · {folder}", manifest.variant))
                                    .size(12.5)
                                    .color(col.text_weak),
                            )
                            .truncate(),
                        );
                    });
                });
            });
        },
        |ui| {
            if ui.button("Open folder").clicked() {
                super::widgets::open_in_os(dir);
            }
            if ui
                .button("Save PNG")
                .on_hover_text("Screenshot of this window into figures/")
                .clicked()
            {
                screenshot(ui.ctx(), dir.join("figures"));
                app.toasts.info("Screenshot saved to figures/");
            }
            if ui
                .button("Re-export figures")
                .on_hover_text("Regenerate SVG figures and the tidy FL CSV")
                .clicked()
            {
                match crate::results::export::write_derived(dir, record, manifest) {
                    Ok(f) => app.toasts.ok(format!(
                        "{} written",
                        nerl_theme::text::plural(f.len(), "file")
                    )),
                    Err(e) => app.toasts.error(e),
                }
            }
            if ui.button("Compare…").clicked() {
                if !app.compare.selected.iter().any(|d| d == dir) {
                    app.compare.selected.push(dir.to_path_buf());
                }
                app.compare.dirty = true;
                app.page = crate::app::Page::Compare;
            }
        },
    );
    let rounds = FlRound::parse_all(
        &record
            .phases
            .iter()
            .flat_map(|p| p.fl_rounds.clone())
            .collect::<Vec<_>>(),
    );
    let mixes = crate::results::gossip::GossipMix::parse_all(
        &record
            .phases
            .iter()
            .flat_map(|p| p.gossip_mixes.clone())
            .collect::<Vec<_>>(),
    );
    let mut tabs = vec![
        (Tab::Overview, "Overview"),
        (Tab::Training, "Training"),
        (Tab::Prediction, "Prediction"),
        (Tab::Communication, "Communication"),
    ];
    if !rounds.is_empty() || !mixes.is_empty() {
        tabs.push((Tab::Federated, "Federated"));
    }
    tabs.push((Tab::Reproducibility, "Reproducibility"));
    segmented(ui, &mut app.results.tab, &tabs);
    ui.add_space(8.0);
    egui::ScrollArea::vertical()
        .id_salt("results_body")
        .auto_shrink([false, false])
        .show(ui, |ui| match app.results.tab {
            Tab::Overview => overview(ui, record, manifest, &rounds),
            Tab::Training => training(app, ui, record),
            Tab::Prediction => prediction(app, ui, record),
            Tab::Communication => communication(app, ui, record),
            Tab::Federated => {
                let mut collab = app.results.collab.clone();
                let mut axis = app
                    .results
                    .fl_axis
                    .unwrap_or(crate::results::fl::XAxis::Round);
                if !rounds.is_empty() {
                    super::federated::dashboard(ui, &rounds, record, &mut collab, &mut axis);
                }
                if !mixes.is_empty() {
                    ui.add_space(10.0);
                    super::federated::gossip_dashboard(ui, &mixes, &mut collab);
                }
                app.results.collab = collab;
                app.results.fl_axis = Some(axis);
            }
            Tab::Reproducibility => reproducibility(ui, dir, manifest),
        });
    let _ = col;
}

fn overview(ui: &mut Ui, record: &RunRecord, manifest: &Manifest, rounds: &[FlRound]) {
    let col = c(ui);
    let acc: Vec<f64> = record
        .phases
        .iter()
        .filter(|p| p.is_prediction())
        .filter_map(|p| p.accuracy())
        .collect();
    let f1: Vec<f64> = record
        .phases
        .iter()
        .filter(|p| p.is_prediction())
        .filter_map(|p| p.mean_metric("F1"))
        .collect();
    let train = record.phases.iter().find(|p| p.is_training());
    let curve: Vec<f64> = train
        .map(|p| super::charts::mean_curve(p).into_iter().flatten().collect())
        .unwrap_or_default();
    let measured: f64 = record
        .phases
        .iter()
        .filter_map(|p| p.measured_bytes())
        .sum();
    ui.horizontal_wrapped(|ui| {
        hud::hud_tile(
            ui,
            "Duration",
            &format!("{:.1}", manifest.duration_s.max(record.total_duration_s())),
            "s",
            CYAN,
            &[],
        );
        hud::hud_tile(
            ui,
            "Phases",
            &record.phases.len().to_string(),
            "",
            palette::role::ROUTER,
            &[],
        );
        hud::hud_tile(
            ui,
            "Accuracy",
            &fmt_opt(crate::results::model::mean(&acc), 3),
            "mean",
            palette::SUCCESS,
            &[],
        );
        hud::hud_tile(
            ui,
            "F1",
            &fmt_opt(crate::results::model::mean(&f1), 3),
            "mean",
            palette::SUCCESS,
            &[],
        );
        hud::hud_tile(
            ui,
            "Final loss",
            &fmt_opt(train.and_then(|p| p.final_loss_mean()), 4),
            "",
            AMBER,
            &curve,
        );
        let (v, u) = if measured > 0.0 {
            (human_bytes(measured), "measured".to_string())
        } else {
            (
                human_bytes(manifest.precision.wire_bytes_estimate),
                "estimated".to_string(),
            )
        };
        hud::hud_tile(ui, "Wire volume", &v, &u, CYAN, &[]);
        hud::hud_tile(ui, "Precision", &manifest.precision.label, "", VIOLET, &[]);
        if !rounds.is_empty() {
            hud::hud_tile(
                ui,
                "FL rounds",
                &rounds.len().to_string(),
                "",
                VIOLET,
                &rounds
                    .iter()
                    .filter_map(|r| r.global_accuracy)
                    .collect::<Vec<_>>(),
            );
        }
    });
    ui.add_space(10.0);
    card(ui, Some("Phases"), |ui| {
        egui::Grid::new("phases_overview")
            .num_columns(6)
            .striped(true)
            .spacing([16.0, 6.0])
            .show(ui, |ui| {
                for h in ["#", "Phase", "Type", "Duration", "Key metric", "Warnings"] {
                    ui.label(RichText::new(h).strong());
                }
                ui.end_row();
                for p in &record.phases {
                    ui.label((p.index + 1).to_string());
                    ui.label(RichText::new(&p.name).strong());
                    ui.label(&p.phase_type);
                    ui.label(format!("{:.1}s", p.duration_s));
                    if p.is_training() {
                        ui.label(format!("final loss {}", fmt_opt(p.final_loss_mean(), 4)));
                    } else {
                        ui.label(format!("accuracy {}", fmt_opt(p.accuracy(), 3)));
                    }
                    ui.label(RichText::new(p.warnings.len().to_string()).color(
                        if p.warnings.is_empty() {
                            col.text_faint
                        } else {
                            palette::WARNING
                        },
                    ))
                    .on_hover_text(p.warnings.join("\n"));
                    ui.end_row();
                }
            });
    });
    if !record.errors.is_empty() || !manifest.errors.is_empty() {
        ui.add_space(8.0);
        for e in unique_errors(&manifest.errors, &record.errors) {
            note(ui, palette::ERROR, e);
        }
    }
    for p in &record.phases {
        for w in &p.warnings {
            note(ui, palette::WARNING, &format!("{}: {w}", p.name));
        }
    }
}

fn phase_picker<'a>(
    ui: &mut Ui,
    phases: &[&'a PhaseResults],
    selected: &mut usize,
) -> Option<&'a PhaseResults> {
    if phases.is_empty() {
        return None;
    }
    if phases.len() > 1 {
        ui.horizontal(|ui| {
            ui.label("Phase");
            for (i, p) in phases.iter().enumerate() {
                let text = if p.results_partial {
                    RichText::new(format!("{} {}", nerl_theme::icons::WARNING, p.name))
                        .color(super::widgets::ink(ui, palette::WARNING))
                } else {
                    RichText::new(&p.name)
                };
                let r = ui.selectable_label(*selected == i, text);
                let r = match p.partial_reason() {
                    Some(why) => r.on_hover_text(format!(
                        "Partial results – {why}. Statistics use the received batches only."
                    )),
                    None => r,
                };
                if r.clicked() {
                    *selected = i;
                }
            }
        });
    }
    let i = (*selected).min(phases.len() - 1);
    Some(phases[i])
}

fn training(app: &mut NerlWorldApp, ui: &mut Ui, record: &RunRecord) {
    let col = c(ui);
    let phases: Vec<&PhaseResults> = record.phases.iter().filter(|p| p.is_training()).collect();
    let Some(p) = phase_picker(ui, &phases, &mut app.results.phase) else {
        empty_state(
            ui,
            nerl_theme::icons::CHART_LINE,
            "No training phase",
            "This run has no training results.",
            None,
        );
        return;
    };
    let figures = app.results.selected.as_ref().map(|d| d.join("figures"));
    card(ui, None, |ui| {
        if p.loss.is_empty() {
            ui.label(
                RichText::new("No loss values were reported (non-classification experiment?).")
                    .color(col.text_faint),
            );
            return;
        }
        let mut series: Vec<super::charts::Series> = p
            .loss
            .iter()
            .map(|(w, v)| super::charts::Series {
                name: w.clone(),
                points: v
                    .iter()
                    .enumerate()
                    .filter_map(|(i, y)| y.map(|y| [i as f64, y]))
                    .collect(),
            })
            .collect();
        if series.len() > 1 {
            let mean = super::charts::mean_curve(p);
            series.push(super::charts::Series {
                name: "mean of workers".into(),
                points: mean
                    .iter()
                    .enumerate()
                    .filter_map(|(i, y)| y.map(|y| [i as f64, y]))
                    .collect(),
            });
        }
        super::charts::series_chart(
            ui,
            &format!("loss_{}", p.name),
            &format!("Training loss per worker – {}", p.name),
            "batch",
            "loss",
            &series,
            &[],
            330.0,
            figures.as_deref(),
            true,
        );
    });
    ui.add_space(8.0);
    ui.columns(2, |cols| {
        card(&mut cols[0], Some("Minimum loss"), |ui| {
            egui::Grid::new("minloss")
                .striped(true)
                .num_columns(3)
                .show(ui, |ui| {
                    for (w, v) in &p.min_loss {
                        ui.label(RichText::new(w).strong());
                        ui.label(RichText::new(fmt_opt(*v, 5)).monospace());
                        let last = p
                            .loss
                            .get(w)
                            .and_then(|s| s.iter().rev().flatten().next().copied());
                        ui.label(
                            RichText::new(format!("last {}", fmt_opt(last, 5)))
                                .size(11.0)
                                .color(col.text_weak),
                        );
                        ui.end_row();
                    }
                });
        });
        card(&mut cols[1], Some("Batches received / dropped"), |ui| {
            if p.batches.is_empty() {
                ui.label(RichText::new("not available").color(col.text_faint));
            } else {
                let cats: Vec<String> = p.batches.iter().map(|b| b.worker.clone()).collect();
                let recv: Vec<f64> = p.batches.iter().map(|b| b.received as f64).collect();
                let drop: Vec<f64> = p.batches.iter().map(|b| b.dropped as f64).collect();
                grouped_bars(
                    ui,
                    "batches_bars",
                    &cats,
                    &[("received", recv), ("dropped", drop)],
                    "batches",
                    200.0,
                );
            }
        });
    });
}

fn prediction(app: &mut NerlWorldApp, ui: &mut Ui, record: &RunRecord) {
    let col = c(ui);
    let phases: Vec<&PhaseResults> = record.phases.iter().filter(|p| p.is_prediction()).collect();
    let Some(p) = phase_picker(ui, &phases, &mut app.results.phase) else {
        empty_state(
            ui,
            nerl_theme::icons::CROSSHAIR,
            "No prediction phase",
            "This run has no prediction results.",
            None,
        );
        return;
    };
    // fusion collaborations: members (each on its tile) and the fuser (fused prediction) side by side
    let fusions = fusion_groups(app);
    let fusers: Vec<String> = fusions.iter().map(|g| g.fuser.clone()).collect();
    for g in fusions
        .iter()
        .filter(|g| p.performance_workers().contains(&g.fuser))
    {
        card(ui, Some(&format!("Fusion · {}", g.name)), |ui| {
            egui::Grid::new(("fusion_rows", &g.name))
                .striped(true)
                .num_columns(3)
                .spacing([14.0, 5.0])
                .show(ui, |ui| {
                    for (w, what) in &g.members {
                        ui.label(RichText::new(w).monospace());
                        ui.label(RichText::new(what).color(col.text_weak));
                        ui.label(fmt_opt(p.worker_accuracy(w), 3));
                        ui.end_row();
                    }
                    ui.horizontal(|ui| {
                        ui.label(RichText::new(&g.fuser).monospace().strong());
                        pill(ui, "fused", palette::VIOLET);
                    });
                    ui.label(RichText::new("whole image (fused prediction)").color(col.text_weak));
                    ui.label(RichText::new(fmt_opt(p.worker_accuracy(&g.fuser), 3)).strong());
                    ui.end_row();
                });
            ui.label(
                RichText::new("Accuracy: share of correctly classified samples.")
                    .size(11.0)
                    .color(col.text_weak),
            );
        });
        ui.add_space(8.0);
    }
    card(ui, Some("Model performance (per worker and class)"), |ui| {
        if p.performance.is_empty() {
            ui.label(RichText::new("No performance table (non-classification experiment or no predictions received).").color(col.text_faint));
            return;
        }
        let mut cols: Vec<String> = Vec::new();
        for row in &p.performance {
            for k in row.keys() {
                if !cols.contains(k) {
                    cols.push(k.clone());
                }
            }
        }
        egui::ScrollArea::horizontal()
            .id_salt("perf_scroll")
            .show(ui, |ui| {
                egui::Grid::new("perf_table")
                    .striped(true)
                    .num_columns(cols.len())
                    .spacing([14.0, 5.0])
                    .show(ui, |ui| {
                        for h in &cols {
                            ui.label(RichText::new(h).strong().size(12.0));
                        }
                        ui.end_row();
                        for row in &p.performance {
                            for h in &cols {
                                let txt = match row.get(h) {
                                    Some(Value::Number(n)) if n.is_f64() => {
                                        format!("{:.4}", n.as_f64().unwrap_or(0.0))
                                    }
                                    Some(Value::String(s))
                                        if h == "Worker" && fusers.contains(s) =>
                                    {
                                        format!("{s} (fused)")
                                    }
                                    Some(Value::String(s)) => s.clone(),
                                    Some(v) => v.to_string(),
                                    None => "—".into(),
                                };
                                ui.label(RichText::new(txt).monospace().size(12.0));
                            }
                            ui.end_row();
                        }
                    });
            });
    });
    ui.add_space(8.0);
    // Accuracy (all samples) and macro F1 per worker.
    let workers = p.performance_workers();
    if !workers.is_empty() {
        let metric = |w: &str, m: &str| {
            let v: Vec<f64> = p
                .performance
                .iter()
                .filter(|r| r.get("Worker").and_then(Value::as_str) == Some(w))
                .filter_map(|r| r.get(m).and_then(Value::as_f64))
                .collect();
            crate::results::model::mean(&v).unwrap_or(0.0)
        };
        let acc: Vec<f64> = workers
            .iter()
            .map(|w| p.worker_accuracy(w).unwrap_or(0.0))
            .collect();
        let f1: Vec<f64> = workers.iter().map(|w| metric(w, "F1")).collect();
        card(ui, Some("Accuracy and macro F1 per worker"), |ui| {
            grouped_bars(
                ui,
                "acc_bars",
                &workers,
                &[("accuracy", acc), ("F1", f1)],
                "score",
                220.0,
            );
        });
        ui.add_space(8.0);
    }
    card(ui, Some("Confusion matrices"), |ui| {
        if p.confusion.is_empty() {
            ui.label(RichText::new("not available").color(col.text_faint));
        } else {
            confusion_grid(ui, p);
        }
    });
}

/// A fusion collaboration of the workspace's DC, for the results.
struct FusionGroup {
    name: String,
    fuser: String,
    /// member, what it sees ("tile 0 · rows 0-7, cols 0-7" or "member")
    members: Vec<(String, String)>,
}

fn fusion_groups(app: &NerlWorldApp) -> Vec<FusionGroup> {
    let Some(dc) = app.configs.dc.as_ref().map(|d| &d.value) else {
        return Vec::new();
    };
    dc.collaborations
        .iter()
        .filter(|c| c.paradigm == "fusion")
        .filter_map(|c| {
            let fuser = c.roles.fuser.as_ref()?.first()?.clone();
            let spec = c.tiles_spec().and_then(Result::ok);
            let members = c
                .roles
                .members
                .clone()
                .unwrap_or_default()
                .into_iter()
                .map(|m| {
                    let what = match spec
                        .as_ref()
                        .and_then(|s| Some((s.assignment.get(&m)?, s.rect_of(&m)?)))
                    {
                        Some((i, r)) => format!(
                            "tile {i} · rows {}-{}, cols {}-{}",
                            r.y0,
                            r.y0 + r.h - 1,
                            r.x0,
                            r.x0 + r.w - 1
                        ),
                        None => "member".to_string(),
                    };
                    (m, what)
                })
                .collect();
            Some(FusionGroup {
                name: c.name.clone(),
                fuser,
                members,
            })
        })
        .collect()
}

fn communication(app: &mut NerlWorldApp, ui: &mut Ui, record: &RunRecord) {
    let col = c(ui);
    let mut sel = app.results.phase.min(record.phases.len().saturating_sub(1));
    let all: Vec<&PhaseResults> = record.phases.iter().collect();
    let Some(p) = phase_picker(ui, &all, &mut sel) else {
        return;
    };
    app.results.phase = sel;
    // open on the first group with statistics (not on an empty one)
    if app.results.comm_group.is_empty() || p.comm_rows(&app.results.comm_group).is_empty() {
        if let Some(g) = ["main_server", "routers", "clients", "workers", "sources"]
            .into_iter()
            .find(|g| !p.comm_rows(g).is_empty())
        {
            app.results.comm_group = g.into();
        } else if app.results.comm_group.is_empty() {
            app.results.comm_group = "workers".into();
        }
    }
    ui.horizontal(|ui| {
        for (g, title) in [
            ("main_server", "Main server"),
            ("routers", "Routers"),
            ("clients", "Clients"),
            ("workers", "Workers"),
            ("sources", "Sources"),
        ] {
            let n = p.comm_rows(g).len();
            let text = if n == 0 {
                RichText::new(title).color(col.text_faint)
            } else {
                RichText::new(format!("{title} · {n}"))
            };
            let r = ui.selectable_label(app.results.comm_group == g, text);
            let r = if n == 0 {
                r.on_hover_text("No statistics reported for this group")
            } else {
                r
            };
            if r.clicked() {
                app.results.comm_group = g.into();
            }
        }
    });
    let rows = p.comm_rows(&app.results.comm_group);
    card(ui, Some("Communication statistics"), |ui| {
        if rows.is_empty() {
            ui.label(RichText::new("No statistics for this group.").color(col.text_faint));
            return;
        }
        let mut cols: Vec<String> = Vec::new();
        for (_, stats) in &rows {
            for (k, v) in stats {
                if !v.is_object() && !cols.contains(k) {
                    cols.push(k.clone());
                }
            }
        }
        egui::ScrollArea::horizontal()
            .id_salt("comm_scroll")
            .show(ui, |ui| {
                egui::Grid::new("comm_table")
                    .striped(true)
                    .num_columns(cols.len() + 1)
                    .spacing([14.0, 5.0])
                    .show(ui, |ui| {
                        ui.label(RichText::new("entity").strong());
                        for h in &cols {
                            ui.label(RichText::new(h.replace('_', " ")).strong().size(11.5));
                        }
                        ui.end_row();
                        for (name, stats) in &rows {
                            ui.label(RichText::new(name).strong());
                            for h in &cols {
                                let txt = stats.get(h).map(|v| match v {
                                    Value::Number(n) if n.is_f64() => {
                                        format!("{:.3}", n.as_f64().unwrap_or(0.0))
                                    }
                                    other => other.to_string().trim_matches('"').to_string(),
                                });
                                ui.label(
                                    RichText::new(txt.unwrap_or_else(|| "—".into()))
                                        .monospace()
                                        .size(12.0),
                                );
                            }
                            ui.end_row();
                        }
                    });
            });
    });
    ui.add_space(8.0);
    ui.columns(2, |cols| {
        card(
            &mut cols[0],
            Some("Actual source frequency (batches/s)"),
            |ui| {
                let cats: Vec<String> = p.frequencies.keys().cloned().collect();
                let vals: Vec<f64> = p.frequencies.values().map(|v| v.unwrap_or(0.0)).collect();
                if cats.is_empty() {
                    ui.label(RichText::new("not available").color(col.text_faint));
                } else {
                    grouped_bars(
                        ui,
                        "freq_bars",
                        &cats,
                        &[("actual frequency", vals)],
                        "batches/s",
                        180.0,
                    );
                }
            },
        );
        card(&mut cols[1], Some("Client performance"), |ui| {
            if p.perf_clients.is_empty() {
                ui.label(RichText::new("not available").color(col.text_faint));
            }
            for (client, stats) in &p.perf_clients {
                ui.label(RichText::new(client).strong());
                if let Some(o) = stats.as_object() {
                    let rows: Vec<(&str, String)> =
                        o.iter().map(|(k, v)| (k.as_str(), v.to_string())).collect();
                    kv_grid(ui, &format!("perf_{client}"), &rows);
                }
            }
        });
    });
}

fn reproducibility(ui: &mut Ui, dir: &Path, m: &Manifest) {
    let col = c(ui);
    card(ui, Some("Reproducibility manifest"), |ui| {
        kv_grid(
            ui,
            "manifest_kv",
            &[
                ("Status", m.status.clone()),
                ("Created", m.created_at.clone()),
                ("Finished", m.finished_at.clone()),
                ("Duration", format!("{:.1} s", m.duration_s)),
                ("Variant", m.variant.clone()),
                (
                    "Sweep",
                    if m.sweep_id.is_empty() {
                        "—".into()
                    } else {
                        m.sweep_id.clone()
                    },
                ),
                ("NerlWorld", m.nerlworld_version.clone()),
                ("Nerlnet", m.nerlnet_version.clone()),
                (
                    "Git commit",
                    format!(
                        "{}{}",
                        m.git_commit,
                        if m.git_dirty {
                            " (uncommitted changes)"
                        } else {
                            ""
                        }
                    ),
                ),
                ("Host", format!("{} · {}", m.host, m.os)),
                ("Python", m.python.clone()),
                (
                    "Dataset",
                    if m.csv.is_empty() {
                        "the experiment's dataset file".into()
                    } else {
                        m.csv.clone()
                    },
                ),
                ("Configs hash", m.configs_hash.clone()),
            ],
        );
    });
    ui.add_space(8.0);
    card(ui, Some("Configs used"), |ui| {
        egui::Grid::new("cfgs")
            .striped(true)
            .num_columns(4)
            .show(ui, |ui| {
                for f in &m.configs {
                    ui.label(RichText::new(f.kind.to_uppercase()).strong());
                    ui.label(RichText::new(&f.copy).monospace());
                    ui.label(
                        RichText::new(f.sha256.chars().take(16).collect::<String>())
                            .monospace()
                            .size(11.0)
                            .color(col.text_faint),
                    )
                    .on_hover_text(&f.sha256);
                    ui.label(
                        RichText::new(format!(
                            "from {}",
                            crate::paths::display(Path::new(&f.source))
                        ))
                        .size(11.0)
                        .color(col.text_weak),
                    );
                    ui.end_row();
                }
            });
        if ui.button("Open configs folder").clicked() {
            super::widgets::open_in_os(&dir.join("configs"));
        }
    });
    ui.add_space(8.0);
    card(ui, Some("Precision & federated settings"), |ui| {
        ui.label(format!(
            "Label: {} · estimated wire volume {} · samples {:.0}",
            m.precision.label,
            human_bytes(m.precision.wire_bytes_estimate),
            m.precision.samples
        ));
        for (k, v) in &m.precision.wire_types {
            ui.label(
                RichText::new(format!(
                    "{k}: wire type {}",
                    nerl_model::labels::value("nerltensorType", &v.to_string())
                ))
                .monospace()
                .size(12.0),
            );
        }
        for (k, v) in &m.precision.model_dtypes {
            ui.label(
                RichText::new(format!(
                    "{k}: model precision {}",
                    nerl_model::labels::value("model_dtype", &v.to_string())
                ))
                .monospace()
                .size(12.0),
            );
        }
        if !m.federated.is_null() {
            ui.label(
                RichText::new(serde_json::to_string_pretty(&m.federated).unwrap_or_default())
                    .monospace()
                    .size(11.5),
            );
        }
        for n in &m.notes {
            note(ui, palette::INFO, n);
        }
    });
}

/// Save a PNG screenshot of the window into `dir` (written on the render thread callback).
pub fn screenshot(ctx: &egui::Context, dir: PathBuf) {
    ctx.request_screenshot(move |img| {
        let _ = std::fs::create_dir_all(&dir);
        let [w, h] = img.resolution();
        let bytes: Vec<u8> = img.pixels().iter().flat_map(|p| p.to_array()).collect();
        if let Some(buf) = image::RgbaImage::from_raw(w as u32, h as u32, bytes) {
            let path = dir.join(format!(
                "screenshot_{}.png",
                chrono::Local::now().format("%Y%m%d-%H%M%S")
            ));
            let _ = buf.save(path);
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn run_errors_are_listed_once() {
        let a = vec!["phase 2 timed out".to_string(), "x".to_string()];
        let b = vec!["phase 2 timed out ".to_string(), "y".to_string()];
        let u: Vec<&str> = unique_errors(&a, &b)
            .into_iter()
            .map(String::as_str)
            .collect();
        assert_eq!(u, vec!["phase 2 timed out", "x", "y"]);
    }
}
