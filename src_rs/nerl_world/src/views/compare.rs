//! Compare page: side-by-side table of selected runs (precision variants,
//! strategies, seeds), bar charts of the key numbers and overlays of loss /
//! federated accuracy over rounds, wall time or cumulative bytes.

use super::hud::VIOLET;
use super::widgets::{c, empty_state, fmt_opt, note, pill};
use crate::app::NerlWorldApp;
use crate::chart_style::series_color;
use crate::results::compare::{bytes_label, comparison_csv, CompareRow};
use crate::results::fl::{series, XAxis};
use crate::results::history::load_record;
use egui::{RichText, Ui};
use nerl_theme::palette;
use nerl_theme::widgets::{card, card_full, page_header};

fn rebuild(app: &mut NerlWorldApp) {
    let mut rows = Vec::new();
    for dir in &app.compare.selected {
        if let Some(entry) = app.history.iter().find(|e| &e.dir == dir) {
            let record = load_record(dir).unwrap_or_default();
            rows.push(CompareRow::build(entry, &record));
        }
    }
    app.compare.rows = rows;
    app.compare.dirty = false;
}

/// A per-round value of a federated round (charted against the x axis).
type RoundMetric = fn(&crate::results::fl::FlRound) -> Option<f64>;

/// Title, plot id, values, y-axis unit and value format of a comparison bar chart.
type BarChartSpec<'a> = (&'a str, &'a str, &'a [f64], &'a str, fn(f64) -> String);

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    if app.compare.dirty {
        rebuild(app);
    }
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Compare",
                "Accuracy, loss, bytes on the wire and duration across runs",
            );
        },
        |ui| {
            if ui
                .add_enabled(
                    !app.compare.rows.is_empty(),
                    egui::Button::new("Export CSV…"),
                )
                .clicked()
            {
                let default_dir = app
                    .workspace
                    .as_ref()
                    .map(|w| w.results_dir())
                    .unwrap_or_default();
                if let Some(path) = rfd::FileDialog::new()
                    .set_directory(default_dir)
                    .set_file_name("comparison.csv")
                    .save_file()
                {
                    match std::fs::write(
                        &path,
                        comparison_csv(&app.compare.rows, app.compare.target_accuracy),
                    ) {
                        Ok(()) => app.toasts.ok(format!("Saved {}", path.display())),
                        Err(e) => app.toasts.error(e.to_string()),
                    }
                }
            }
            if ui.button("Clear").clicked() {
                app.compare.selected.clear();
                app.compare.dirty = true;
            }
        },
    );
    // Picker: sweeps first, then single runs.
    let mut sweeps: Vec<String> = app
        .history
        .iter()
        .map(|e| e.manifest.sweep_id.clone())
        .filter(|s| !s.is_empty())
        .collect();
    sweeps.sort();
    sweeps.dedup();
    sweeps.reverse();
    if app.compare.selected.is_empty() && !app.compare.auto_selected {
        if let Some(latest) = sweeps.first() {
            app.compare.selected = app
                .history
                .iter()
                .filter(|e| &e.manifest.sweep_id == latest)
                .map(|e| e.dir.clone())
                .collect();
            app.compare.dirty = true;
            app.compare.auto_selected = true;
        }
    }
    ui.horizontal_wrapped(|ui| {
        ui.label(RichText::new("Add").strong());
        for s in sweeps.iter().take(6) {
            let n = app
                .history
                .iter()
                .filter(|e| &e.manifest.sweep_id == s)
                .count();
            if ui
                .button(format!("{s} ({n})"))
                .on_hover_text("Compare every run of this sweep")
                .clicked()
            {
                app.compare.selected = app
                    .history
                    .iter()
                    .filter(|e| &e.manifest.sweep_id == s)
                    .map(|e| e.dir.clone())
                    .collect();
                app.compare.dirty = true;
            }
        }
        egui::ComboBox::from_id_salt("add_run")
            .selected_text("a run…")
            .width(260.0)
            .show_ui(ui, |ui| {
                for e in &app.history {
                    let label = format!(
                        "{} · {} · {}",
                        e.when(),
                        e.manifest.experiment_name,
                        e.manifest.variant
                    );
                    if ui
                        .selectable_label(app.compare.selected.contains(&e.dir), label)
                        .clicked()
                        && !app.compare.selected.contains(&e.dir)
                    {
                        app.compare.selected.push(e.dir.clone());
                        app.compare.dirty = true;
                    }
                }
            });
    });
    ui.add_space(6.0);
    if app.compare.rows.is_empty() {
        let latest: Vec<std::path::PathBuf> = app
            .history
            .iter()
            .filter(|e| e.has_results)
            .take(4)
            .map(|e| e.dir.clone())
            .collect();
        let (body, action) = if latest.len() >= 2 {
            (
                "Pick runs above, run a sweep (Variants step) – or start with your latest runs.",
                Some(format!("Compare the latest {} runs", latest.len())),
            )
        } else {
            (
                "Comparing needs two runs with results: run the experiment again with another variant, or run a sweep (Variants step).",
                None,
            )
        };
        if empty_state(
            ui,
            nerl_theme::icons::ARROWS_LEFT_RIGHT,
            "Nothing to compare yet",
            body,
            action.as_deref(),
        ) {
            app.compare.selected = latest;
            app.compare.dirty = true;
        }
        return;
    }
    let dark = ui.visuals().dark_mode;
    let rows = app.compare.rows.clone();
    egui::ScrollArea::vertical().auto_shrink([false, false]).show(ui, |ui| {
        card(ui, Some("Runs"), |ui| {
            ui.horizontal(|ui| {
                ui.label("Target accuracy");
                ui.add(egui::Slider::new(&mut app.compare.target_accuracy, 0.0..=1.0).step_by(0.01));
            });
            egui::ScrollArea::horizontal().id_salt("cmp_table").show(ui, |ui| {
                egui::Grid::new("cmp_grid").striped(true).num_columns(11).spacing([14.0, 6.0]).show(ui, |ui| {
                    for h in ["", "Variant", "Status", "Wire", "Accuracy", "F1", "Final loss", "Duration", "Bytes", "Throughput", "FL accuracy · rounds to target"] {
                        ui.label(RichText::new(h).strong().size(12.0));
                    }
                    ui.end_row();
                    let mut remove = None;
                    let best_acc = rows.iter().filter_map(|r| r.accuracy).fold(f64::MIN, f64::max);
                    for (i, r) in rows.iter().enumerate() {
                        let (rect, _) = ui.allocate_exact_size(egui::vec2(10.0, 10.0), egui::Sense::hover());
                        ui.painter().circle_filled(rect.center(), 4.5, series_color(i, dark));
                        ui.label(RichText::new(&r.label).strong()).on_hover_text(r.dir.display().to_string());
                        pill(ui, &r.status, if r.status == "completed" { palette::SUCCESS } else { palette::WARNING });
                        ui.label(&r.wire);
                        let acc = fmt_opt(r.accuracy, 4);
                        ui.label(if r.accuracy == Some(best_acc) { RichText::new(acc).strong().color(super::widgets::ink(ui, palette::SUCCESS)) } else { RichText::new(acc) });
                        ui.label(fmt_opt(r.f1, 4));
                        ui.label(fmt_opt(r.final_loss, 5));
                        ui.label(format!("{:.1}s", r.duration_s));
                        ui.label(bytes_label(r));
                        ui.label(r.throughput().map(|t| format!("{t:.0} samples/s")).unwrap_or_else(|| "—".into()));
                        let tta = r.time_to_target(XAxis::Round, app.compare.target_accuracy);
                        ui.horizontal(|ui| {
                            ui.label(format!("{} / {}", fmt_opt(r.fl_final_accuracy, 3), tta.map(|x| format!("{x:.0}")).unwrap_or_else(|| "—".into())));
                            if ui.small_button(nerl_theme::icons::X).on_hover_text("Remove from comparison").clicked() {
                                remove = Some(i);
                            }
                        });
                        ui.end_row();
                    }
                    if let Some(i) = remove {
                        app.compare.selected.retain(|d| *d != rows[i].dir);
                        app.compare.dirty = true;
                    }
                });
            });
            note(ui, palette::INFO, "Bytes are the counters reported by the cluster when available, otherwise an estimate: batches × epochs × fan-out × (batch size × values per sample + header) × element size.");
        });
        ui.add_space(8.0);
        let cats: Vec<String> = rows.iter().map(|r| r.label.clone()).collect();
        let acc: Vec<f64> = rows.iter().map(|r| r.accuracy.unwrap_or(0.0)).collect();
        let bytes: Vec<f64> = rows.iter().map(|r| r.bytes().0).collect();
        let dur: Vec<f64> = rows.iter().map(|r| r.duration_s).collect();
        let charts: [BarChartSpec; 3] = [
            ("Accuracy", "cmp_acc", &acc, "accuracy", |v| format!("{v:.2}")),
            ("Bytes on the wire", "cmp_bytes", &bytes, "bytes", crate::config::precision::human_bytes),
            ("Duration", "cmp_dur", &dur, "seconds", |v| format!("{v:.0}")),
        ];
        // three charts side by side when they fit, else one per row
        let per_row = if ui.available_width() >= 1050.0 { 3 } else { 1 };
        for chunk in charts.chunks(per_row) {
            ui.columns(per_row, |cols| {
                for (i, (title, id, values, unit, fmt)) in chunk.iter().enumerate() {
                    card_full(&mut cols[i], Some(title), |ui| {
                        super::charts::category_bars(ui, id, &cats, values, unit, 190.0, *fmt);
                    });
                }
            });
            ui.add_space(8.0);
        }
        ui.add_space(8.0);
        let any_fl = rows.iter().any(|r| !r.fl_rounds.is_empty());
        if any_fl {
            card(ui, Some("Federated rounds"), |ui| {
                ui.horizontal(|ui| {
                    ui.label("x axis");
                    for a in XAxis::ALL {
                        ui.selectable_value(&mut app.compare.x_axis, a, a.label());
                    }
                });
                let axis = app.compare.x_axis;
                let has_acc = rows.iter().any(|r| r.fl_rounds.iter().any(|x| x.global_accuracy.is_some()));
                // Without per-round accuracy (Nerlnet reports none) overlay what the rounds carry.
                let metric: RoundMetric = if has_acc { |x| x.global_accuracy } else { |x| x.update_norm };
                let (title, y) = if has_acc {
                    ("Federated accuracy overlay", "global accuracy")
                } else {
                    ("Mean update norm per round (overlay)", "‖Δw‖")
                };
                let series: Vec<super::charts::Series> = rows.iter().map(|r| super::charts::Series { name: r.label.clone(), points: series(&r.fl_rounds, axis, metric) }).collect();
                super::charts::series_chart(ui, "cmp_fl", title, axis.label(), y, &series, &[], 260.0, None, true);
            });
            ui.add_space(8.0);
        }
        card(ui, None, |ui| {
            let series: Vec<super::charts::Series> = rows.iter().filter(|r| !r.loss_curve.is_empty()).map(|r| super::charts::Series { name: r.label.clone(), points: r.loss_curve.clone() }).collect();
            if series.is_empty() {
                ui.label(RichText::new("No training loss in the selected runs.").color(col.text_faint));
            } else {
                super::charts::series_chart(ui, "cmp_loss", "Training loss overlay (mean of workers)", "batch", "loss", &series, &[], 260.0, None, true);
            }
        });
        let _ = VIOLET;
    });
}
