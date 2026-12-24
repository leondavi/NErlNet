//! Cluster page: devices of the DC, reachability, and Nerlnet bring-up
//! (manual, on this machine, or over SSH) with per-device logs.

use super::hud::{self, NodeState, CYAN};
use super::widgets::{c, empty_state, fmt_duration, note, pill};
use crate::app::NerlWorldApp;
use crate::cluster::hosts::SessionView;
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
    session_card(app, ui);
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

pub fn session_color(v: &SessionView) -> egui::Color32 {
    match v {
        SessionView::Active { ours: true, .. } => palette::INFO,
        SessionView::Active { ours: false, .. } => palette::WARNING,
        SessionView::Idle => palette::SUCCESS,
        SessionView::Unsupported | SessionView::Unknown => egui::Color32::GRAY,
    }
}

/// One line describing the cluster's session state.
pub fn session_summary(views: &[(String, String, SessionView)]) -> (String, egui::Color32) {
    let total = views.len();
    let unsupported: Vec<&str> = views
        .iter()
        .filter(|(_, _, v)| matches!(v, SessionView::Unsupported))
        .map(|(n, _, _)| n.as_str())
        .collect();
    let mut active: Vec<(&str, String)> = Vec::new();
    for (_, _, v) in views {
        if let SessionView::Active { info, .. } = v {
            if !active.iter().any(|(id, _)| *id == info.id) {
                active.push((info.id.as_str(), info.short()));
            }
        }
    }
    let running = views
        .iter()
        .filter(|(_, _, v)| matches!(v, SessionView::Active { .. }))
        .count();
    let known = views
        .iter()
        .filter(|(_, _, v)| !matches!(v, SessionView::Unknown))
        .count();
    if known == 0 {
        return (
            "Session state unknown: the devices have not answered yet".into(),
            egui::Color32::GRAY,
        );
    }
    let mut text = match active.len() {
        0 => "No session runs: the devices wait for configs".to_string(),
        1 => format!(
            "Session {} on {running} of {}",
            active[0].1,
            nerl_theme::text::plural(total, "device")
        ),
        n => format!("{n} different sessions run on the devices"),
    };
    if !unsupported.is_empty() {
        text.push_str(&format!(
            " · sessions unsupported on {} (Nerlnet before 1.7.2: restart instead)",
            unsupported.join(", ")
        ));
    }
    let foreign = views
        .iter()
        .any(|(_, _, v)| matches!(v, SessionView::Active { ours: false, .. }));
    if foreign && active.len() == 1 {
        text.push_str(" (started elsewhere)");
    }
    let color = match active.len() {
        0 => palette::SUCCESS,
        1 if !foreign => palette::INFO,
        _ => palette::WARNING,
    };
    (text, color)
}

/// What the session confirmation dialog asks about.
#[derive(Clone, Debug, PartialEq)]
pub enum SessionConfirm {
    /// End: these devices run sessions NerlWorld did not start.
    End(Vec<String>),
    Reset,
}

/// Per-cluster session controls: New session, End session, Reset (and the
/// daemon restart as a recovery step), with the state of every device.
fn session_card(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let views = app.session_views();
    let (summary, color) = session_summary(&views);
    let busy = app.runs.is_busy();
    let acting = app.session_task.is_some();
    hud::glass(ui).show(ui, |ui| {
        ui.set_width(ui.available_width());
        egui::Sides::new().shrink_left().show(
            ui,
            |ui| {
                ui.vertical(|ui| {
                    hud::hud_title(ui, "Session", CYAN);
                    ui.horizontal(|ui| {
                        super::widgets::status_dot(ui, color, false);
                        let w = (ui.available_width() - 8.0).max(120.0);
                        nerl_theme::text::fitted_label(ui, &summary, egui::FontId::proportional(13.0), col.text, w);
                    });
                });
            },
            |ui| {
                if ui
                    .add_enabled(!busy, egui::Button::new(format!("{} Restart managed", nerl_theme::icons::ARROW_CLOCKWISE)))
                    .on_hover_text("Recovery: restart Nerlnet on the devices NerlWorld manages, when a device does not recover from End session or Reset")
                    .clicked()
                {
                    let repo = app.repo.clone();
                    let list = managed(app);
                    if list.is_empty() {
                        app.toasts.info("No managed devices – set a launch mode below");
                    }
                    for (name, cfg) in list {
                        app.cluster.restart(&name, &cfg, &repo);
                    }
                }
                if ui
                    .add_enabled(!busy && !acting, egui::Button::new(format!("{} Reset", nerl_theme::icons::ARROW_COUNTER_CLOCKWISE)))
                    .on_hover_text("POST /reset on every device: tears the deployment down, whatever session runs")
                    .clicked()
                {
                    app.ui.hosts.confirm = Some(SessionConfirm::Reset);
                }
                let any_active = views.iter().any(|(_, _, v)| matches!(v, SessionView::Active { .. }));
                if ui
                    .add_enabled(!busy && !acting && any_active, egui::Button::new(format!("{} End session", nerl_theme::icons::STOP)))
                    .on_hover_text("POST /session/end on every device: entities, models and links are torn down, Nerlnet keeps running and waits for the next run")
                    .clicked()
                {
                    let foreign: Vec<String> = views
                        .iter()
                        .filter_map(|(n, _, v)| match v {
                            SessionView::Active { info, ours: false } => Some(format!("{n} ({})", info.short())),
                            _ => None,
                        })
                        .collect();
                    if foreign.is_empty() {
                        app.end_sessions(true);
                    } else {
                        app.ui.hosts.confirm = Some(SessionConfirm::End(foreign));
                    }
                }
                let new = ui
                    .add_enabled_ui(!busy, |ui| {
                        primary_button(ui, &format!("{} New session", nerl_theme::icons::PLAY))
                    })
                    .inner;
                if new
                    .on_hover_text("Send the configs to every device and stop before the first phase (step mode; continue on the Run step)")
                    .on_disabled_hover_text("A run is in progress (Run step)")
                    .clicked()
                {
                    app.new_session();
                }
                if acting {
                    ui.spinner();
                }
            },
        );
        if !app.session_reports.is_empty() {
            ui.add_space(2.0);
            ui.horizontal_wrapped(|ui| {
                ui.label(RichText::new("Last action:").size(11.5).color(col.text_weak));
                for r in &app.session_reports {
                    let color = if r.outcome.ok() {
                        palette::SUCCESS
                    } else if matches!(r.outcome, crate::cluster::hosts::DeviceOutcome::Unsupported) {
                        egui::Color32::GRAY
                    } else {
                        palette::WARNING
                    };
                    pill(ui, &format!("{}: {}", r.device, r.outcome.short()), color)
                        .on_hover_text(format!("{} ({})", r.outcome.text(), r.ip));
                }
            });
        }
    });
    session_confirm(app, ui.ctx());
}

fn session_confirm(app: &mut NerlWorldApp, ctx: &egui::Context) {
    let Some(pending) = app.ui.hosts.confirm.clone() else {
        return;
    };
    let mut decision: Option<Option<bool>> = None; // Some(None) = cancel, Some(Some(only_ours))
    egui::Modal::new(egui::Id::unique("nerlworld_session_confirm")).show(ctx, |ui| {
        ui.set_width(420.0);
        match &pending {
            SessionConfirm::End(foreign) => {
                ui.label(RichText::new("End sessions NerlWorld did not start?").size(16.0).strong());
                ui.label(format!(
                    "{} run a session started elsewhere (another NerlWorld, a notebook). Ending it interrupts that experiment.",
                    foreign.join(", ")
                ));
                ui.add_space(8.0);
                ui.horizontal(|ui| {
                    if primary_button(ui, "Only NerlWorld's sessions").clicked() {
                        decision = Some(Some(true));
                    }
                    if ui.button("End every session").clicked() {
                        decision = Some(Some(false));
                    }
                    if ui.button("Cancel").clicked() {
                        decision = Some(None);
                    }
                });
            }
            SessionConfirm::Reset => {
                ui.label(RichText::new("Reset every device?").size(16.0).strong());
                ui.label("Every device drops its deployment, whatever session runs, and waits for new configs.");
                ui.add_space(8.0);
                ui.horizontal(|ui| {
                    if primary_button(ui, "Reset").clicked() {
                        decision = Some(Some(false));
                    }
                    if ui.button("Cancel").clicked() {
                        decision = Some(None);
                    }
                });
            }
        }
    });
    if let Some(d) = decision {
        app.ui.hosts.confirm = None;
        match (pending, d) {
            (SessionConfirm::End(_), Some(only_ours)) => app.end_sessions(only_ours),
            (SessionConfirm::Reset, Some(_)) => app.reset_sessions(),
            _ => {}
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
    let sessions = app.session_views();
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
                    offline: matches!(status, DeviceStatus::Offline),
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
                        if let Some((_, _, v)) = sessions.iter().find(|(n, _, _)| n == name) {
                            if !matches!(v, SessionView::Unknown) {
                                let r = pill(ui, &v.label(), session_color(v));
                                if let SessionView::Active { info, ours } = v {
                                    r.on_hover_text(format!(
                                        "Session {}{}\nstate {} · started {}\n{}",
                                        info.id,
                                        if info.name.is_empty() { String::new() } else { format!(" ({})", info.name) },
                                        info.state,
                                        if info.started_at.is_empty() { "-" } else { &info.started_at },
                                        if *ours { "Deployed by NerlWorld" } else { "Deployed elsewhere (another NerlWorld or a notebook)" }
                                    ));
                                }
                            }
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
                        // the API endpoint is part of the main server, not an entity of its own
                        for e in device_entity_labels(&entities) {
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
                    // Stop / Restart only when Nerlnet may be running there
                    let may_run = pid.is_some()
                        || matches!(status, DeviceStatus::Starting | DeviceStatus::Ready | DeviceStatus::Busy | DeviceStatus::Failed(_));
                    let why = "Nothing to stop: press Check to see whether Nerlnet runs on this device";
                    if ui.add_enabled(may_run, egui::Button::new("Restart")).on_disabled_hover_text(why).clicked() {
                        action = Some("restart");
                    }
                    if ui.add_enabled(may_run, egui::Button::new("Stop")).on_disabled_hover_text(why).clicked() {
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
                ui.label(RichText::new("Start options").color(col.text_weak)).on_hover_text("Arguments passed to NerlnetRun.sh on this device");
                cfg_changed |= ui
                    .add(egui::TextEdit::singleline(&mut cfg.run_args).desired_width(150.0))
                    .changed();
                if cfg.mode == LaunchMode::Local && !is_local {
                    pill(ui, "this device's IP is not local", palette::WARNING);
                }
                if cfg.mode != LaunchMode::Manual {
                    ui.label(RichText::new("Bind address").color(col.text_weak));
                    let auto = if cfg.mode == LaunchMode::Local && ip == "127.0.0.1" {
                        "127.0.0.1 (auto)"
                    } else {
                        "auto"
                    };
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.device_ip)
                                .hint_text(auto)
                                .desired_width(130.0),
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
                    ui.label("jump");
                    cfg_changed |= ui
                        .add(
                            egui::TextEdit::singleline(&mut cfg.ssh_jump)
                                .hint_text("none")
                                .desired_width(110.0),
                        )
                        .on_hover_text("ProxyJump host for reaching this device: [user@]host[:port], comma separated")
                        .changed();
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
    let resp = resp.interact(egui::Sense::click());
    nerl_theme::widgets::focus_ring(ui, &resp, 14.0);
    if resp.clicked() {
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

#[cfg(test)]
mod session_tests {
    use super::*;
    use nerl_model::discovery::SessionInfo;

    fn active(id: &str, ours: bool) -> SessionView {
        SessionView::Active {
            info: SessionInfo {
                id: id.into(),
                state: "deployed".into(),
                ..Default::default()
            },
            ours,
        }
    }

    #[test]
    fn summary_of_the_cluster_sessions() {
        let row = |n: &str, v: SessionView| (n.to_string(), "127.0.0.1".to_string(), v);
        assert!(session_summary(&[row("a", SessionView::Unknown)])
            .0
            .contains("unknown"));
        let (t, c) = session_summary(&[
            row("a", SessionView::Idle),
            row("b", SessionView::Unsupported),
        ]);
        assert!(
            t.starts_with("No session runs") && t.contains("unsupported on b"),
            "{t}"
        );
        assert_eq!(c, palette::SUCCESS);
        let (t, c) = session_summary(&[row("a", active("s-1", true)), row("b", SessionView::Idle)]);
        assert_eq!(
            (t.as_str(), c),
            ("Session s-1 on 1 of 2 devices", palette::INFO)
        );
        let (t, c) = session_summary(&[row("a", active("s-1", false))]);
        assert!(
            t.ends_with("(started elsewhere)") && c == palette::WARNING,
            "{t}"
        );
        let (t, _) =
            session_summary(&[row("a", active("s-1", true)), row("b", active("s-2", true))]);
        assert_eq!(t, "2 different sessions run on the devices");
    }
}

/// Entity names of a device card: `apiServer` is shown as part of the main
/// server (`mainServer + API`); alone on a device (a hand-written file) it
/// reads `API of mainServer`.
fn device_entity_labels(entities: &[String]) -> Vec<String> {
    let has_main = entities.iter().any(|e| e == crate::network::MAIN_SERVER);
    entities
        .iter()
        .filter_map(|e| match e.as_str() {
            crate::network::API_SERVER if has_main => None,
            crate::network::API_SERVER => Some(format!("API of {}", crate::network::MAIN_SERVER)),
            crate::network::MAIN_SERVER => Some(format!("{} + API", crate::network::MAIN_SERVER)),
            _ => Some(e.clone()),
        })
        .collect()
}

#[cfg(test)]
mod device_card_tests {
    use super::device_entity_labels;

    #[test]
    fn api_server_is_part_of_the_main_server() {
        let v = |xs: &[&str]| xs.iter().map(|s| s.to_string()).collect::<Vec<_>>();
        assert_eq!(
            device_entity_labels(&v(&["mainServer", "apiServer", "router_1"])),
            v(&["mainServer + API", "router_1"])
        );
        assert_eq!(
            device_entity_labels(&v(&["apiServer", "client_1"])),
            v(&["API of mainServer", "client_1"])
        );
    }
}
