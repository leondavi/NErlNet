//! Cluster page: devices of the DC, reachability, and Nerlnet bring-up
//! (manual, on this machine, or over SSH) with per-device logs.

use super::hud::{self, NodeState, CYAN};
use super::widgets::{c, empty_state, fmt_duration, note, pill};
use crate::app::NerlWorldApp;
use crate::cluster::DeviceStatus;
use crate::workspace::LaunchMode;
use egui::{RichText, Ui, Vec2};
use nerl_theme::palette;
use nerl_theme::widgets::{page_header, primary_button};

fn status_color(s: &DeviceStatus) -> egui::Color32 {
    match s {
        DeviceStatus::Ready => palette::SUCCESS,
        DeviceStatus::Busy => CYAN,
        DeviceStatus::Starting | DeviceStatus::Checking | DeviceStatus::Stopping => palette::INFO,
        DeviceStatus::Reachable => palette::WARNING,
        DeviceStatus::Offline | DeviceStatus::Failed(_) => palette::ERROR,
        DeviceStatus::Unknown => egui::Color32::GRAY,
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    if app.cluster.devices.is_empty() {
        if empty_state(
            ui,
            nerl_theme::icons::SHARE_NETWORK,
            "No devices",
            "Load a DC file (Setup) – its devices appear here.",
            Some("Go to Setup"),
        ) {
            app.page = crate::app::Page::Setup;
        }
        return;
    }
    let repo = app.repo.clone();
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Cluster",
                "Bring Nerlnet up on every device and confirm it listens before running",
            );
        },
        |ui| {
            if ui
                .button(format!("{} Stop managed", nerl_theme::icons::STOP))
                .clicked()
            {
                for (name, cfg) in managed(app) {
                    app.cluster.stop(&name, &cfg, &repo);
                }
            }
            if primary_button(
                ui,
                &format!("{} Launch managed", nerl_theme::icons::ROCKET_LAUNCH),
            )
            .on_hover_text("Start Nerlnet on every device set to 'This machine' or 'SSH'")
            .clicked()
            {
                let list = managed(app);
                if list.is_empty() {
                    app.toasts
                        .info("No managed devices – set a launch mode below");
                }
                for (name, cfg) in list {
                    app.cluster.launch(&name, &cfg, &repo);
                }
            }
            if ui
                .button(format!("{} Check all", nerl_theme::icons::ARROWS_CLOCKWISE))
                .clicked()
            {
                app.cluster.check_all();
            }
        },
    );
    if app
        .cluster
        .devices
        .iter()
        .any(|d| matches!(d.status, DeviceStatus::Starting | DeviceStatus::Busy))
    {
        nerl_theme::anim::keep_alive(ui.ctx());
    }
    let total = app.cluster.devices.len();
    let ready = app.cluster.devices.iter().filter(|d| d.is_ready()).count();
    ui.horizontal(|ui| {
        hud::radial_gauge(ui, ready as f32 / total.max(1) as f32, "devices ready", &format!("{ready}/{total}"), palette::SUCCESS, 84.0);
        ui.vertical(|ui| {
            note(
                ui,
                palette::INFO,
                "Nerlnet starts with ./NerlnetRun.sh on each device and then waits on port 8484 for the configs. NerlWorld can start it on this machine, \
                 over SSH (system ssh with your keys; BatchMode, no passwords), or you start it yourself (Manual) and press Check.",
            );
        });
    });
    ui.add_space(6.0);
    let mut selected = app
        .ui
        .cluster_selected
        .clone()
        .or_else(|| app.cluster.devices.first().map(|d| d.name.clone()));
    egui::ScrollArea::vertical()
        .id_salt("cluster_scroll")
        .max_height(ui.available_height() * 0.58)
        .auto_shrink([false, true])
        .show(ui, |ui| {
            let names: Vec<String> = app.cluster.devices.iter().map(|d| d.name.clone()).collect();
            for name in names {
                device_card(app, ui, &name, &mut selected);
                ui.add_space(6.0);
            }
        });
    app.ui.cluster_selected = selected.clone();
    if let Some(name) = selected {
        if let Some(d) = app.cluster.devices.iter().find(|d| d.name == name) {
            hud::glass(ui).show(ui, |ui| {
                hud::hud_title(ui, &format!("Log · {name}"), CYAN);
                let mut f = String::new();
                let mut errs = false;
                super::console::show(
                    ui,
                    "device_log",
                    &d.log,
                    &mut f,
                    &mut errs,
                    (ui.available_height() - 40.0).max(120.0),
                );
            });
        }
    }
}

fn managed(app: &NerlWorldApp) -> Vec<(String, crate::workspace::DeviceLaunch)> {
    let Some(ws) = &app.workspace else {
        return Vec::new();
    };
    app.cluster
        .devices
        .iter()
        .map(|d| (d.name.clone(), ws.device_ref(&d.name)))
        .filter(|(_, c)| c.mode != LaunchMode::Manual)
        .collect()
}

/// Width kept for the Check / Launch / Stop / Restart buttons of a device card.
const DEVICE_BUTTONS_W: f32 = 290.0;

fn device_card(app: &mut NerlWorldApp, ui: &mut Ui, name: &str, selected: &mut Option<String>) {
    let col = c(ui);
    let repo = app.repo.clone();
    let reduce = app.settings.reduce_motion;
    let Some(d) = app.cluster.devices.iter().find(|d| d.name == name) else {
        return;
    };
    let status = d.status.clone();
    let (ip, is_local, entities, reach, pid, started) = (
        d.ip.clone(),
        d.is_local,
        d.entities.clone(),
        d.reach.clone(),
        d.pid(),
        d.started_at,
    );
    let mut cfg = app
        .workspace
        .as_ref()
        .map(|w| w.device_ref(name))
        .unwrap_or_default();
    let mut cfg_changed = false;
    let mut action: Option<&str> = None;
    let is_sel = selected.as_deref() == Some(name);
    let frame = hud::glass(ui).stroke(egui::Stroke::new(
        1.0,
        if is_sel {
            palette::CRIMSON.gamma_multiply(0.7)
        } else {
            col.border
        },
    ));
    let resp = frame
        .show(ui, |ui| {
            ui.horizontal(|ui| {
                let (rect, _) =
                    ui.allocate_exact_size(Vec2::new(200.0, 56.0), egui::Sense::hover());
                let p = ui.painter_at(rect.expand(14.0));
                let st = NodeState {
                    active: matches!(status, DeviceStatus::Starting | DeviceStatus::Busy),
                    done: false,
                    failed: matches!(status, DeviceStatus::Failed(_) | DeviceStatus::Offline),
                    selected: is_sel,
                    progress: None,
                    led: None,
                };
                hud::capsule(
                    ui,
                    &p,
                    rect.center(),
                    Vec2::new(184.0, 46.0),
                    nerl_theme::icons::DESKTOP,
                    name,
                    &ip,
                    hud::role_color("device"),
                    st,
                );
                ui.interact(rect, ui.scope_id().with(("dev_capsule", name)), egui::Sense::hover())
                    .on_hover_text(format!("{name}\n{ip}"));
                // status and entities wrap in the room the buttons leave
                let info_w = (ui.available_width() - DEVICE_BUTTONS_W).max(160.0);
                ui.allocate_ui_with_layout(Vec2::new(info_w, 0.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                    ui.set_max_width(info_w);
                    ui.horizontal(|ui| {
                        super::widgets::status_dot(
                            ui,
                            status_color(&status),
                            matches!(status, DeviceStatus::Starting | DeviceStatus::Checking)
                                && !reduce,
                        );
                        ui.label(RichText::new(status.label()).strong().color(col.text));
                        if is_local {
                            pill(ui, "this machine", palette::SUCCESS);
                        }
                        if let Some(pid) = pid {
                            pill(ui, &format!("pid {pid}"), col.text_faint);
                        }
                        if let (Some(s), DeviceStatus::Starting) = (started, &status) {
                            ui.label(
                                RichText::new(format!("{} elapsed", fmt_duration(s.elapsed())))
                                    .size(11.0)
                                    .color(col.text_weak),
                            );
                        }
                    });
                    ui.horizontal_wrapped(|ui| {
                        for e in &entities {
                            ui.label(RichText::new(e).monospace().size(11.0).color(col.text_weak));
                        }
                    });
                    if let Some(r) = &reach {
                        ui.horizontal_wrapped(|ui| {
                            let ping = match (r.ping, r.ping_ms) {
                                (Some(true), Some(ms)) => format!("ping {ms:.1} ms"),
                                (Some(true), None) => "ping ok".into(),
                                (Some(false), _) => "no ping reply".into(),
                                (None, _) => "ping n/a".into(),
                            };
                            ui.label(RichText::new(ping).size(11.0).color(col.text_weak));
                            ui.label(
                                RichText::new(format!(
                                    "· init 8484 {}",
                                    if r.init_open { "open" } else { "closed" }
                                ))
                                .size(11.0)
                                .color(if r.init_open {
                                    palette::SUCCESS
                                } else {
                                    col.text_weak
                                }),
                            );
                            ui.label(
                                RichText::new(format!(
                                    "· entity ports {}/{}",
                                    r.open_ports(),
                                    r.ports.len()
                                ))
                                .size(11.0)
                                .color(col.text_weak),
                            )
                            .on_hover_text(
                                r.ports
                                    .iter()
                                    .map(|p| {
                                        format!(
                                            "{} :{} {}",
                                            p.entity,
                                            p.port,
                                            if p.open { "open" } else { "closed" }
                                        )
                                    })
                                    .collect::<Vec<_>>()
                                    .join("\n"),
                            );
                        });
                    }
                });
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.button("Restart").clicked() {
                        action = Some("restart");
                    }
                    if ui.button("Stop").clicked() {
                        action = Some("stop");
                    }
                    if ui
                        .add_enabled(cfg.mode != LaunchMode::Manual, egui::Button::new("Launch"))
                        .clicked()
                    {
                        action = Some("launch");
                    }
                    if ui.button("Check").clicked() {
                        action = Some("check");
                    }
                });
            });
            ui.horizontal_wrapped(|ui| {
                ui.label(RichText::new("Launch").color(col.text_weak));
                for m in LaunchMode::ALL {
                    cfg_changed |= ui.selectable_value(&mut cfg.mode, m, m.label()).changed();
                }
                ui.label(RichText::new("NerlnetRun.sh args").color(col.text_weak));
                cfg_changed |= ui
                    .add(egui::TextEdit::singleline(&mut cfg.run_args).desired_width(150.0))
                    .changed();
                if cfg.mode == LaunchMode::Local && !is_local {
                    pill(ui, "this device's IP is not local", palette::WARNING);
                }
                if cfg.mode != LaunchMode::Manual {
                    ui.label(RichText::new("bind IP").color(col.text_weak));
                    let auto = if cfg.mode == LaunchMode::Local && ip == "127.0.0.1" {
                        "127.0.0.1 (auto)"
                    } else {
                        "auto"
                    };
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.device_ip)
                                .hint_text(auto)
                                .desired_width(110.0),
                        )
                        .on_hover_text("Address Nerlnet binds to on this device (passed as --device-ip); empty picks it automatically")
                        .changed();
                }
            });
            if cfg.mode == LaunchMode::Ssh {
                ui.horizontal_wrapped(|ui| {
                    ui.label("user");
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.ssh_user)
                                .hint_text("pi")
                                .desired_width(80.0),
                        )
                        .changed();
                    ui.label("host");
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.ssh_host)
                                .hint_text(ip.as_str())
                                .desired_width(120.0),
                        )
                        .changed();
                    ui.label("port");
                    cfg_changed |= ui
                        .add(egui::DragValue::new(&mut cfg.ssh_port).range(1..=65535))
                        .changed();
                    ui.label("key");
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.ssh_key)
                                .hint_text("~/.ssh/id_ed25519")
                                .desired_width(160.0),
                        )
                        .changed();
                    if ui.small_button("…").clicked() {
                        if let Some(p) = rfd::FileDialog::new()
                            .set_directory(crate::paths::home_dir().join(".ssh"))
                            .pick_file()
                        {
                            cfg.ssh_key = p.display().to_string();
                            cfg_changed = true;
                        }
                    }
                    ui.label("remote NErlNet");
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.remote_path)
                                .hint_text("installed nerlnet command")
                                .desired_width(240.0),
                        )
                        .on_hover_text("Nerlnet folder on the device; empty runs the per-user `nerlnet` command (~/.local/bin/nerlnet)")
                        .changed();
                });
            }
        })
        .response;
    if resp.interact(egui::Sense::click()).clicked() {
        *selected = Some(name.to_string());
    }
    if cfg_changed {
        if let Some(ws) = &mut app.workspace {
            *ws.device(name) = cfg.clone();
        }
        app.save_workspace();
    }
    match action {
        Some("check") => app.cluster.check(name),
        Some("launch") => {
            app.cluster.launch(name, &cfg, &repo);
            *selected = Some(name.to_string());
        }
        Some("stop") => app.cluster.stop(name, &cfg, &repo),
        Some("restart") => app.cluster.restart(name, &cfg, &repo),
        _ => {}
    }
}
