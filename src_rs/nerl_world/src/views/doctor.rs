//! Doctor page: environment checks with fix commands, plus app settings
//! (repository, Python interpreter, motion).

use super::widgets::{c, command_line, path_label, pill};
use crate::app::NerlWorldApp;
use crate::doctor::CheckStatus;
use egui::{RichText, Ui};
use nerl_theme::palette;
use nerl_theme::widgets::{card, page_header, primary_button};

fn status_style(s: CheckStatus) -> (&'static str, egui::Color32) {
    match s {
        CheckStatus::Ok => (nerl_theme::icons::CHECK_CIRCLE, palette::SUCCESS),
        CheckStatus::Info => (nerl_theme::icons::INFO, palette::INFO),
        CheckStatus::Warn => (nerl_theme::icons::WARNING_CIRCLE, palette::WARNING),
        CheckStatus::Fail => (nerl_theme::icons::X_CIRCLE, palette::ERROR),
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Environment doctor",
                "Everything a Nerlnet run needs on this machine, and how to fix what is missing",
            );
        },
        |ui| {
            let running = app.doctor_running();
            ui.add_enabled_ui(!running, |ui| {
                if primary_button(
                    ui,
                    &if running {
                        "Checking…".to_string()
                    } else {
                        format!("{} Re-check", nerl_theme::icons::ARROW_CLOCKWISE)
                    },
                )
                .clicked()
                {
                    app.run_doctor();
                }
            });
            if running {
                ui.add(egui::Spinner::new());
            }
            ui.checkbox(&mut app.ui.doctor_filter_problems, "problems only");
        },
    );
    egui::ScrollArea::vertical()
        .auto_shrink([false, false])
        .show(ui, |ui| {
            super::run::readiness(app, ui, true);
            ui.add_space(10.0);
            settings_card(app, ui);
            ui.add_space(10.0);
            let checks = app.doctor_checks.clone();
            let mut categories: Vec<&str> = checks.iter().map(|c| c.category).collect();
            categories.dedup();
            for cat in categories {
                let items: Vec<_> = checks
                    .iter()
                    .filter(|c| {
                        c.category == cat
                            && (!app.ui.doctor_filter_problems || c.status >= CheckStatus::Warn)
                    })
                    .collect();
                if items.is_empty() {
                    continue;
                }
                card(ui, Some(cat), |ui| {
                    for chk in items {
                        let (sym, color) = status_style(chk.status);
                        ui.horizontal(|ui| {
                            ui.label(RichText::new(sym).color(color).strong());
                            ui.label(RichText::new(&chk.title).strong().color(col.text));
                            ui.label(RichText::new(&chk.detail).color(col.text_weak));
                        });
                        if !chk.fix.is_empty() && chk.status != CheckStatus::Ok {
                            ui.horizontal(|ui| {
                                ui.add_space(22.0);
                                command_line(ui, &chk.fix);
                            });
                        }
                        ui.add_space(2.0);
                    }
                });
                ui.add_space(8.0);
            }
            if checks.is_empty() {
                ui.label(RichText::new("Running checks…").color(col.text_faint));
            }
        });
}

fn settings_card(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    card(ui, Some("Settings"), |ui| {
        egui::Grid::new("settings_grid")
            .num_columns(2)
            .spacing([14.0, 8.0])
            .show(ui, |ui| {
                ui.label("NErlNet repository");
                ui.horizontal(|ui| {
                    path_label(ui, &app.repo.clone());
                    if ui.button("Change…").clicked() {
                        if let Some(p) = rfd::FileDialog::new()
                            .set_directory(&app.repo)
                            .pick_folder()
                        {
                            app.set_repo(p);
                        }
                    }
                });
                ui.end_row();
                ui.label("Python for the bridge");
                ui.horizontal(|ui| {
                    let candidates = crate::paths::python_candidates(&app.repo);
                    let current = app.python.clone();
                    egui::ComboBox::from_id_salt("python_pick")
                        .selected_text(crate::paths::display(&current))
                        .width(320.0)
                        .show_ui(ui, |ui| {
                            for cand in &candidates {
                                if ui
                                    .selectable_label(
                                        cand.path == current,
                                        format!(
                                            "{} — {}",
                                            crate::paths::display(&cand.path),
                                            cand.label
                                        ),
                                    )
                                    .clicked()
                                {
                                    app.set_python(cand.path.clone());
                                }
                            }
                        });
                    if ui.button("Browse…").clicked() {
                        if let Some(p) = rfd::FileDialog::new().pick_file() {
                            app.set_python(p);
                        }
                    }
                    if candidates.iter().all(|c| !c.label.contains("venv")) {
                        pill(ui, "no Nerlnet venv found", palette::WARNING);
                    }
                });
                ui.end_row();
                ui.label("Cluster token");
                ui.horizontal(|ui| {
                    // where the token comes from; the secret itself is never shown
                    let from_env = std::env::var_os("NERLNET_TOKEN").is_some_and(|v| !v.is_empty());
                    let from_env_file = std::env::var_os("NERLNET_TOKEN_FILE").is_some_and(|v| !v.is_empty());
                    let source = if from_env {
                        "set by NERLNET_TOKEN".to_string()
                    } else if from_env_file {
                        "read from NERLNET_TOKEN_FILE".to_string()
                    } else if let Some(f) = &app.settings.token_file {
                        format!("read from {}", crate::paths::display(f))
                    } else {
                        "none (devices without access control)".to_string()
                    };
                    ui.label(RichText::new(source).color(col.text_weak));
                    if !from_env && !from_env_file {
                        if ui
                            .button("Token file…")
                            .on_hover_text("A file whose first line is the cluster token of devices started with NERLNET_TOKEN. Only the path is saved.")
                            .clicked()
                        {
                            if let Some(p) = rfd::FileDialog::new().pick_file() {
                                app.settings.token_file = Some(p);
                                app.persist_settings();
                            }
                        }
                        if app.settings.token_file.is_some() && ui.button("Clear").clicked() {
                            app.settings.token_file = None;
                            app.persist_settings();
                        }
                    }
                });
                ui.end_row();
                ui.label("Motion");
                if ui
                    .checkbox(
                        &mut app.settings.reduce_motion,
                        "Reduce motion (no glow pulses, particles or drifting grid)",
                    )
                    .changed()
                {
                    app.persist_settings();
                }
                ui.end_row();
                ui.label("Theme");
                ui.horizontal(|ui| {
                    if ui.selectable_label(app.mode.is_dark(), "Dark").clicked()
                        && !app.mode.is_dark()
                    {
                        app.toggle_theme();
                    }
                    if ui.selectable_label(!app.mode.is_dark(), "Light").clicked()
                        && app.mode.is_dark()
                    {
                        app.toggle_theme();
                    }
                });
                ui.end_row();
            });
        ui.label(
            RichText::new("The venv is created by ./NerlnetInstall.sh (per user, no sudo). NerlWorld.sh --python wins for one session; NERLNET_VENV_PATH and NERLNET_PYTHON are honoured.")
                .size(11.5)
                .color(col.text_faint),
        );
    });
}
