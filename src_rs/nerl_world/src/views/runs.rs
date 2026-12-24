//! Runs step: every run of the workspace, newest first, with status,
//! variant, key numbers and quick actions (open, compare, folder).

use super::led::led_color;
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

/// What the Runs table shows for a run's manifest status: a run folder still
/// "prepared" or "running" that is not the current run never finished (NerlWorld
/// closed, or a remote run whose results were not fetched yet).
fn shown_status(status: &str, active: bool, remote_pending: bool) -> (&str, Led, &'static str) {
    match status {
        "prepared" | "running" if active => ("running", Led::Blue, "This run is in progress"),
        "prepared" | "running" if remote_pending => (
            "on the host",
            Led::Amber,
            "A remote run whose results are not here yet: Runs › Remote runs reattaches to it or fetches them",
        ),
        "prepared" | "running" => (
            "not finished",
            Led::Off,
            "NerlWorld closed before this run ended; its folder keeps the configs and whatever was saved",
        ),
        other => (other, status_led(other), ""),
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
    if app.controller().is_remote() {
        remote_card(app, ui);
        ui.add_space(8.0);
    }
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
                        let active_dir = app
                            .runs
                            .run
                            .as_ref()
                            .filter(|_| app.runs.is_busy())
                            .map(|r| r.prepared.dir.clone());
                        for e in &entries {
                            // read only for the rare unfinished folders
                            let remote_pending =
                                matches!(e.manifest.status.as_str(), "prepared" | "running")
                                    && crate::run::controller::RemoteRecord::load(&e.dir)
                                        .is_some_and(|r| r.pending());
                            let (status_text, led, status_tip) = shown_status(
                                &e.manifest.status,
                                active_dir.as_ref() == Some(&e.dir),
                                remote_pending,
                            );
                            // room for the whole glow: the table starts at the scroll area's clip edge
                            super::led::led_slot(ui, 4.0, led);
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
                                let r = pill(ui, status_text, led_color(led, dark));
                                if !status_tip.is_empty() {
                                    r.on_hover_text(status_tip);
                                }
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

/// Runs of the main server host (remote controller): reattach, fetch results, stop.
fn remote_card(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let label = app
        .remote_target()
        .map(|(_, t)| t.label())
        .unwrap_or_default();
    let busy = app.runs.is_busy();
    let checking = app.remote_runs_checking();
    let acting = app.remote_action_running();
    let pending: Vec<(String, String)> = app
        .local_remote_records()
        .into_iter()
        .filter(|(_, r)| r.pending())
        .map(|(_, r)| (r.run_id, r.state))
        .collect();
    let mut action: Option<(&'static str, String)> = None;
    // runs of this workspace may be waiting on the host: look once without a click
    if !pending.is_empty()
        && app.remote_runs.is_none()
        && !checking
        && !app.ui.remote_runs_auto_checked
    {
        app.ui.remote_runs_auto_checked = true;
        action = Some(("check", String::new()));
    }
    card(ui, Some(&format!("Remote runs on {label}")), |ui| {
        ui.horizontal(|ui| {
            ui.add_enabled_ui(!checking, |ui| {
                if ui
                    .button(format!(
                        "{} Check the host",
                        nerl_theme::icons::ARROWS_CLOCKWISE
                    ))
                    .clicked()
                {
                    action = Some(("check", String::new()));
                }
            });
            if checking || acting {
                ui.add(egui::Spinner::new());
            }
            if !pending.is_empty() {
                let text = if pending.len() == 1 {
                    "1 run of this workspace may still be on the host".to_string()
                } else {
                    format!(
                        "{} runs of this workspace may still be on the host",
                        pending.len()
                    )
                };
                ui.label(
                    RichText::new(text)
                        .color(super::widgets::ink(ui, nerl_theme::palette::WARNING)),
                );
            }
        });
        match &app.remote_runs {
            None => {
                ui.label(
                    RichText::new("Runs keep going on the host when the connection drops or NerlWorld closes: check the host to reattach to them or fetch their results.")
                        .size(11.5)
                        .color(col.text_faint),
                );
            }
            Some(Err(e)) => {
                ui.label(
                    RichText::new(e).color(super::widgets::ink(ui, nerl_theme::palette::ERROR)),
                );
            }
            Some(Ok(entries)) if entries.is_empty() => {
                ui.label(RichText::new("No runs on the host.").color(col.text_faint));
            }
            Some(Ok(entries)) => {
                egui::Grid::new("remote_runs_grid")
                    .num_columns(5)
                    .spacing([14.0, 6.0])
                    .striped(true)
                    .show(ui, |ui| {
                        for e in entries {
                            ui.label(RichText::new(&e.run_id).monospace().size(11.5));
                            let (text, color) = match (e.alive, e.state.as_str()) {
                                (true, "finished") => {
                                    ("finished, host waiting", nerl_theme::palette::SUCCESS)
                                }
                                (true, _) => ("running", nerl_theme::palette::INFO),
                                (false, _) if e.cancelled => {
                                    ("cancelled", nerl_theme::palette::WARNING)
                                }
                                (false, _) if e.ok == Some(false) => {
                                    ("failed", nerl_theme::palette::ERROR)
                                }
                                (false, "exited") => ("ended", col.text_weak),
                                _ => ("not started", col.text_weak),
                            };
                            pill(ui, text, color);
                            ui.label(
                                RichText::new(if e.ui_host.is_empty() {
                                    e.started_at.clone()
                                } else {
                                    format!("{} · from {}", e.started_at, e.ui_host)
                                })
                                .size(11.5)
                                .color(col.text_weak),
                            );
                            ui.label(
                                RichText::new(if e.local.is_some() {
                                    "in this workspace"
                                } else {
                                    "started elsewhere"
                                })
                                .size(11.5)
                                .color(col.text_faint),
                            );
                            ui.horizontal(|ui| {
                                if e.alive
                                    && e.local.is_some()
                                    && ui
                                        .add_enabled(!busy, egui::Button::new("Reattach"))
                                        .clicked()
                                {
                                    action = Some(("reattach", e.run_id.clone()));
                                }
                                if e.has_results
                                    && ui
                                        .add_enabled(!acting, egui::Button::new("Fetch results"))
                                        .on_hover_text("Copy the run's results into this workspace")
                                        .clicked()
                                {
                                    action = Some(("fetch", e.run_id.clone()));
                                }
                                if e.alive
                                    && ui
                                        .add_enabled(!acting, egui::Button::new("Stop on host"))
                                        .on_hover_text(
                                            "Cancel the run and end its run host (asks first)",
                                        )
                                        .clicked()
                                {
                                    action = Some(("stop", e.run_id.clone()));
                                }
                            });
                            ui.end_row();
                        }
                    });
            }
        }
    });
    match action {
        Some(("check", _)) => app.check_remote_runs(),
        Some(("reattach", id)) => {
            app.reattach_remote(&id);
        }
        Some(("fetch", id)) => app.fetch_remote(&id),
        Some(("stop", id)) => app.ui.confirm_stop_on_host = Some(id),
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unfinished_run_folders_say_what_happened() {
        assert_eq!(shown_status("prepared", true, false).0, "running");
        assert_eq!(shown_status("running", false, true).0, "on the host");
        assert_eq!(shown_status("prepared", false, false).0, "not finished");
        assert_eq!(shown_status("completed", false, false).0, "completed");
        assert_eq!(shown_status("completed", false, false).1, Led::Teal);
        assert!(!shown_status("prepared", false, false).2.is_empty());
    }
}
