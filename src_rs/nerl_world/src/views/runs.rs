//! Runs step: every run of the workspace, newest first, with status,
//! variant, key numbers and quick actions (open, compare, folder).

use super::led::{led_color, paint_led};
use super::widgets::{c, empty_state, fmt_opt, pill};
use crate::app::{NerlWorldApp, Page};
use crate::nav::Led;
use crate::results::history::RunEntry;
use egui::{RichText, Ui};
use nerl_theme::widgets::{card, page_header};

fn status_led(status: &str) -> Led {
    match status {
        "completed" => Led::Teal,
        "failed" => Led::Red,
        "cancelled" => Led::Off,
        "running" | "prepared" => Led::Blue,
        _ => Led::Off,
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Runs",
                "Every run of this workspace – open one to see its results",
            )
        },
        |ui| {
            if ui
                .button(format!("{} Rescan", nerl_theme::icons::ARROWS_CLOCKWISE))
                .clicked()
            {
                app.refresh_history();
            }
            if let Some(ws) = &app.workspace {
                let dir = ws.results_dir();
                if ui.button("Open results folder").clicked() {
                    super::widgets::open_in_os(&dir);
                }
            }
        },
    );
    if app.history.is_empty() {
        if empty_state(
            ui,
            nerl_theme::icons::LIST_CHECKS,
            "No runs yet",
            "Runs appear here as soon as you start one (Execution → Run).",
            Some("Go to Run"),
        ) {
            app.page = Page::Run;
        }
        return;
    }
    ui.add(
        egui::TextEdit::singleline(&mut app.results.filter)
            .hint_text("filter by name, variant or status")
            .desired_width(320.0),
    );
    ui.add_space(6.0);
    let needle = app.results.filter.to_lowercase();
    let entries: Vec<RunEntry> = app
        .history
        .iter()
        .filter(|e| {
            needle.is_empty()
                || e.folder_name().to_lowercase().contains(&needle)
                || e.manifest.variant.to_lowercase().contains(&needle)
                || e.manifest.status.contains(&needle)
        })
        .cloned()
        .collect();
    let mut open: Option<std::path::PathBuf> = None;
    let mut compare: Option<std::path::PathBuf> = None;
    let dark = ui.visuals().dark_mode;
    card(ui, None, |ui| {
        egui::ScrollArea::both()
            .id_salt("runs_table")
            .auto_shrink([false, true])
            .show(ui, |ui| {
                egui::Grid::new("runs_grid")
                    .num_columns(8)
                    .striped(true)
                    .spacing([14.0, 8.0])
                    .show(ui, |ui| {
                        for h in [
                            "",
                            "When",
                            "Experiment",
                            "Variant",
                            "Status",
                            "Duration",
                            "Wire",
                            "",
                        ] {
                            ui.label(RichText::new(h).strong().size(12.0));
                        }
                        ui.end_row();
                        for e in &entries {
                            let led = status_led(&e.manifest.status);
                            let (r, _) = ui
                                .allocate_exact_size(egui::vec2(12.0, 12.0), egui::Sense::hover());
                            paint_led(ui, r.center(), 4.0, led);
                            ui.label(RichText::new(e.when()).monospace().size(12.0));
                            let selected = app.results.selected.as_ref() == Some(&e.dir);
                            let name = if e.manifest.experiment_name.is_empty() {
                                e.folder_name()
                            } else {
                                e.manifest.experiment_name.clone()
                            };
                            // long names are elided (full name and folder on hover)
                            let name_w =
                                (ui.ctx().content_rect().width() * 0.24).clamp(160.0, 380.0);
                            if ui
                                .allocate_ui(egui::vec2(name_w, 20.0), |ui| {
                                    ui.add(
                                        egui::Button::selectable(
                                            selected,
                                            RichText::new(&name).strong(),
                                        )
                                        .truncate(),
                                    )
                                })
                                .inner
                                .on_hover_text(format!("{name}\n{}", e.dir.display()))
                                .clicked()
                            {
                                open = Some(e.dir.clone());
                            }
                            nerl_theme::text::fitted_label(
                                ui,
                                &e.manifest.variant,
                                egui::FontId::proportional(13.0),
                                nerl_theme::palette::ink(
                                    nerl_theme::ThemeMode::of_ui(ui),
                                    nerl_theme::palette::VIOLET,
                                ),
                                (name_w * 0.7).max(120.0),
                            );
                            ui.horizontal(|ui| {
                                pill(ui, &e.manifest.status, led_color(led, dark));
                                super::results::partial_badge(ui, &e.manifest.partial_results);
                            });
                            ui.label(format!("{:.1}s", e.manifest.duration_s));
                            ui.label(
                                RichText::new(format!(
                                    "{} · {}",
                                    e.manifest.precision.label,
                                    crate::config::precision::human_bytes(
                                        e.manifest.precision.wire_bytes_estimate
                                    )
                                ))
                                .size(12.0)
                                .color(col.text_weak),
                            );
                            ui.horizontal(|ui| {
                                if ui.small_button("Open").clicked() {
                                    open = Some(e.dir.clone());
                                }
                                let in_cmp = app.compare.selected.contains(&e.dir);
                                if ui
                                    .small_button(if in_cmp { "✓ compared" } else { "+ Compare" })
                                    .clicked()
                                    && !in_cmp
                                {
                                    compare = Some(e.dir.clone());
                                }
                                if ui
                                    .small_button(nerl_theme::icons::FOLDER_OPEN)
                                    .on_hover_text("Open the run folder")
                                    .clicked()
                                {
                                    super::widgets::open_in_os(&e.dir);
                                }
                            });
                            ui.end_row();
                        }
                    });
            });
    });
    let _ = fmt_opt;
    if let Some(d) = open {
        super::results::select_run(app, &d);
        app.page = Page::Results;
    }
    if let Some(d) = compare {
        app.compare.selected.push(d);
        app.compare.dirty = true;
        app.compare.auto_selected = true;
        app.toasts.info(format!(
            "{} selected for comparison",
            nerl_theme::text::plural(app.compare.selected.len(), "run")
        ));
    }
}
