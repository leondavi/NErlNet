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
            if app.ui.doctor_filter_problems {
                // the checks that need attention come right under the checklist
                let fails = app
                    .doctor_checks
                    .iter()
                    .filter(|c| c.status >= CheckStatus::Warn)
                    .count();
                ui.horizontal(|ui| {
                    ui.label(
                        RichText::new(if fails == 0 {
                            "Nothing needs attention.".to_string()
                        } else {
                            format!(
                                "Showing {} that need attention; each says how to fix it.",
                                nerl_theme::text::plural(fails, "check")
                            )
                        })
                        .color(c(ui).text_weak),
                    );
                    if ui.small_button("Show everything").clicked() {
                        app.ui.doctor_filter_problems = false;
                    }
                });
                ui.add_space(6.0);
            } else {
                settings_card(app, ui);
                ui.add_space(10.0);
                controller_card(app, ui);
                ui.add_space(10.0);
            }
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

/// Workspace setting: where the bridge and the main server's API endpoint run.
fn controller_card(app: &mut NerlWorldApp, ui: &mut Ui) {
    use crate::remote::ssh::HostKeyPolicy;
    use crate::remote::{ControllerMode, CsvLocation};
    let col = c(ui);
    let defaults = app.remote_target().map(|(_, t)| t);
    let facts = app.remote_facts.clone();
    let override_url = app.controller_override.clone();
    let running = app.doctor_running();
    let mut test = false;
    let mut changed = false;
    card(ui, Some("Main server connection"), |ui| {
        let Some(ws) = app.workspace.as_mut() else {
            ui.label(
                RichText::new(
                    "Open a workspace first: the connection is saved with it (nerlworld.json).",
                )
                .color(col.text_faint),
            );
            return;
        };
        let c = &mut ws.file.controller;
        ui.horizontal(|ui| {
            nerl_theme::widgets::help(ui, "The main server collects the results through its API endpoint (a Python program NerlWorld starts). Normally it runs on this computer. When the main server's device is another machine, NerlWorld can start it there over SSH and keep the run going even if your laptop disconnects.", "NerlWorld");
            changed |= ui
                .selectable_value(&mut c.mode, ControllerMode::Local, "This computer")
                .on_hover_text("The main server's API endpoint (the Python ApiServer) runs here: the main server's device must be this computer")
                .changed();
            changed |= ui
                .selectable_value(&mut c.mode, ControllerMode::Ssh, "SSH host")
                .on_hover_text("NerlWorld stays here; the bridge and the ApiServer run on the main server's host over SSH (docs/RemoteController.md)")
                .changed();
            if c.mode == ControllerMode::Ssh {
                ui.add_enabled_ui(!running, |ui| {
                    test = ui.button(format!("{} Test connection", nerl_theme::icons::ARROW_CLOCKWISE)).clicked();
                });
                if running {
                    ui.add(egui::Spinner::new());
                }
                match (&facts, &defaults) {
                    (Some(f), Some(t)) if f.label == t.label() && f.ok => {
                        let rtt = f.rtt_ms.map(|r| format!(" · {r} ms")).unwrap_or_default();
                        pill(ui, &format!("{} · connected{rtt}", f.label), palette::SUCCESS);
                    }
                    (Some(f), Some(t)) if f.label == t.label() => {
                        pill(ui, &format!("{} · see the checks below", f.label), palette::WARNING);
                    }
                    _ => {
                        pill(ui, "not checked yet", palette::INFO);
                    }
                }
            }
        });
        if let Some(url) = &override_url {
            ui.add_space(4.0);
            super::widgets::note(
                ui,
                palette::INFO,
                &format!(
                    "This session runs the main server on {url} (nerlworld --controller). The choice above is what the workspace saves; it applies again when NerlWorld starts without --controller."
                ),
            );
        }
        if c.mode == ControllerMode::Local {
            if override_url.is_none() {
                ui.label(
                    RichText::new("The main server and its API endpoint run on this computer. Pick SSH host when the main server's device is another machine.")
                        .size(11.5)
                        .color(col.text_faint),
                );
            }
            return;
        }
        let hint_host = defaults
            .as_ref()
            .map(|t| t.host.clone())
            .unwrap_or_else(|| "host or IP".into());
        let hint_user = defaults
            .as_ref()
            .map(|t| t.user.clone())
            .filter(|u| !u.is_empty())
            .unwrap_or_else(|| "ssh default".into());
        let s = &mut c.ssh;
        egui::Grid::new("controller_grid").num_columns(2).spacing([14.0, 6.0]).show(ui, |ui| {
            ui.label("Host");
            ui.horizontal(|ui| {
                changed |= ui.add(egui::TextEdit::singleline(&mut s.host).hint_text(&hint_host).desired_width(180.0))
                    .on_hover_text("Empty: the main server device's SSH host, else its IPv4")
                    .changed();
                ui.label("port");
                changed |= ui.add(egui::DragValue::new(&mut s.port).range(1..=65535)).changed();
                ui.label("user");
                changed |= ui.add(egui::TextEdit::singleline(&mut s.user).hint_text(&hint_user).desired_width(100.0)).changed();
            });
            ui.end_row();
            ui.label("Key");
            ui.horizontal(|ui| {
                changed |= ui.add(egui::TextEdit::singleline(&mut s.key).hint_text("agent / ssh config").desired_width(220.0)).changed();
                if ui.small_button("…").clicked() {
                    if let Some(p) = rfd::FileDialog::new().set_directory(crate::paths::home_dir().join(".ssh")).pick_file() {
                        s.key = p.display().to_string();
                        changed = true;
                    }
                }
                ui.label("jump host");
                changed |= ui.add(egui::TextEdit::singleline(&mut s.jump).hint_text("none").desired_width(140.0))
                    .on_hover_text("ProxyJump: [user@]host[:port], comma separated")
                    .changed();
            });
            ui.end_row();
            ui.label("Nerlnet on the host");
            ui.horizontal(|ui| {
                changed |= ui.add(egui::TextEdit::singleline(&mut s.remote_path).hint_text("installed nerlnet command").desired_width(220.0))
                    .on_hover_text("A NErlNet checkout on the host (~/ is the home directory); empty uses the `nerlnet` command (~/.local/bin/nerlnet)")
                    .changed();
                ui.label("or command");
                changed |= ui.add(egui::TextEdit::singleline(&mut s.nerlnet_command).hint_text("nerlnet").desired_width(140.0)).changed();
            });
            ui.end_row();
            ui.label("Host key");
            ui.horizontal(|ui| {
                changed |= ui.selectable_value(&mut s.host_key_policy, HostKeyPolicy::AcceptNew, "accept new")
                    .on_hover_text("Trust a host seen for the first time (a changed key still fails)").changed();
                changed |= ui.selectable_value(&mut s.host_key_policy, HostKeyPolicy::Strict, "known hosts only").changed();
            });
            ui.end_row();
            ui.label("Dataset");
            ui.horizontal(|ui| {
                changed |= ui.selectable_value(&mut s.csv_location, CsvLocation::Local, "upload from this computer")
                    .on_hover_text("Uploaded once per content (cached on the host)").changed();
                changed |= ui.selectable_value(&mut s.csv_location, CsvLocation::Remote, "already on the host")
                    .on_hover_text("The experiment's csvFilePath is used on the host as written").changed();
            });
            ui.end_row();
            ui.label("Disconnect");
            ui.horizontal(|ui| {
                changed |= ui
                    .checkbox(&mut s.detach, "keep the run going when the connection drops")
                    .on_hover_text("A run host on the host owns the run; NerlWorld reconnects, and you can detach and reattach. Off: the run is cancelled when the connection drops")
                    .changed();
                ui.label("end an idle run host after");
                changed |= ui.add(egui::DragValue::new(&mut s.idle_exit_min).range(1..=10080).suffix(" min")).changed();
            });
            ui.end_row();
            ui.label("Keep on the host");
            ui.horizontal(|ui| {
                changed |= ui.add(egui::DragValue::new(&mut s.retention.keep_runs).range(1..=1000).suffix(" runs")).changed();
                changed |= ui.add(egui::DragValue::new(&mut s.retention.keep_days).range(1..=3650).suffix(" days")).changed();
                changed |= ui.add(egui::DragValue::new(&mut s.retention.cache_max_gib).range(1..=10000).suffix(" GiB cache")).changed();
            });
            ui.end_row();
        });
        ui.label(
            RichText::new("NerlWorld logs in with your SSH keys (never a password) and starts `nerlnet bridge` on the host for each run. The inputs are uploaded to the host, the results come back into this workspace. With “keep running” the run goes on when the connection drops or NerlWorld closes (reattach from the Run page or Runs › Remote runs).")
                .size(11.5)
                .color(col.text_faint),
        );
    });
    if changed {
        app.save_workspace();
        app.configs_changed();
    }
    if test {
        app.run_doctor();
    }
}
