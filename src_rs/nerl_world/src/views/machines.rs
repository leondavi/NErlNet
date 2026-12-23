//! Execution step 2 – Machines & network: live reachability of every device
//! and the connection map with live overlays (see `views::network`).

use super::led::{led_color, paint_led};
use super::monitor::{confirm_dialog, run_daemon, Pending};
use super::widgets::{c, empty_state, fmt_duration, pill};
use crate::app::{NerlWorldApp, Page};
use crate::cluster::hosts::SessionView;
use crate::monitor::daemon;
use crate::monitor::machines::{machine_rows, MachineState};
use crate::nav::Led;
use crate::workspace::LaunchMode;
use egui::{RichText, Ui};
use nerl_theme::widgets::{card, page_header};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tab {
    #[default]
    Machines,
    Network,
    /// Discover & map: Nerlnet hosts of the LAN and the device → host mapping.
    Hosts,
}

pub fn state_led(s: MachineState) -> Led {
    match s {
        MachineState::Reachable => Led::Green,
        MachineState::Degraded => Led::Amber,
        MachineState::Unreachable => Led::Red,
        MachineState::Unknown => Led::Off,
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    if app.monitor.devices.is_empty() {
        if empty_state(
            ui,
            nerl_theme::icons::SHARE_NETWORK,
            "No machines",
            "Load a DC file (Prepare → Setup) – its devices appear here.",
            Some("Go to Setup"),
        ) {
            app.page = Page::Setup;
        }
        return;
    }
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Machines & network",
                "Which machines answer, and how the entities are connected",
            )
        },
        |ui| {
            if ui
                .button(format!("{} Probe now", nerl_theme::icons::ARROWS_CLOCKWISE))
                .on_hover_text("F5")
                .clicked()
            {
                app.monitor.probe_now();
            }
            if let Some(n) = app.monitor.next_probe_in() {
                ui.label(
                    RichText::new(format!("next probe {:.0}s", n.as_secs_f64().ceil()))
                        .size(11.0)
                        .color(c(ui).text_faint),
                );
            }
        },
    );
    if ui.input(|i| i.key_pressed(egui::Key::F5)) {
        app.monitor.probe_now();
    }
    super::widgets::segmented(
        ui,
        &mut app.ui.machines_tab,
        &[
            (Tab::Machines, "Machines"),
            (Tab::Network, "Network map"),
            (Tab::Hosts, "Discover & map"),
        ],
    );
    ui.add_space(6.0);
    match app.ui.machines_tab {
        Tab::Machines => machines(app, ui),
        Tab::Network => super::network::show(app, ui),
        Tab::Hosts => super::hosts::show(app, ui),
    }
    confirm_dialog(app, ui.ctx());
}

fn machines(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let rows = machine_rows(&app.monitor);
    let sessions = app.session_views();
    let up = rows
        .iter()
        .filter(|r| matches!(r.state, MachineState::Reachable | MachineState::Degraded))
        .count();
    ui.horizontal_wrapped(|ui| {
        super::hud::radial_gauge(
            ui,
            up as f32 / rows.len().max(1) as f32,
            "machines up",
            &format!("{up}/{}", rows.len()),
            nerl_theme::palette::SUCCESS,
            84.0,
        );
        for (label, s) in [
            ("reachable", MachineState::Reachable),
            ("degraded", MachineState::Degraded),
            ("unreachable", MachineState::Unreachable),
            ("unknown", MachineState::Unknown),
        ] {
            let n = rows.iter().filter(|r| r.state == s).count();
            super::hud::hud_tile(
                ui,
                label,
                &n.to_string(),
                "",
                led_color(state_led(s), dark),
                &[],
            );
        }
    });
    ui.add_space(6.0);
    let mut action: Option<(String, &'static str)> = None;
    egui::ScrollArea::vertical()
        .auto_shrink([false, false])
        .show(ui, |ui| {
            for r in &rows {
                card(ui, None, |ui| {
                    egui::Sides::new().shrink_left().show(
                        ui,
                        |ui| {
                            let (rect, _) = ui
                                .allocate_exact_size(egui::vec2(14.0, 14.0), egui::Sense::hover());
                            paint_led(ui, rect.center(), 5.0, state_led(r.state));
                            ui.vertical(|ui| {
                                ui.horizontal(|ui| {
                                    ui.label(
                                        RichText::new(&r.name).strong().size(15.0).color(col.text),
                                    );
                                    ui.label(RichText::new(&r.ip).monospace().color(col.text_weak));
                                    pill(ui, r.state.label(), led_color(state_led(r.state), dark));
                                    if let Some(st) = &r.init_state {
                                        pill(ui, st, nerl_theme::palette::CYAN)
                                            .on_hover_text("Initiator GET /status");
                                    }
                                    if let Some(v) = sessions
                                        .iter()
                                        .find(|(n, _, _)| *n == r.name)
                                        .map(|(_, _, v)| v)
                                        .filter(|v| !matches!(v, SessionView::Unknown))
                                    {
                                        pill(ui, &v.label(), super::cluster::session_color(v))
                                            .on_hover_text(
                                                "Session reported by the device (GET /status)",
                                            );
                                    }
                                    if let Some(v) = &r.version {
                                        ui.label(
                                            RichText::new(format!("Nerlnet {v}"))
                                                .size(11.5)
                                                .color(col.text_faint),
                                        );
                                    }
                                });
                                ui.label(
                                    RichText::new(r.entities.join(" · "))
                                        .size(11.5)
                                        .color(col.text_weak),
                                );
                                let mut facts = vec![
                                    format!("ports {}/{}", r.ports_open, r.ports_expected),
                                    r.latency_p50
                                        .map(|l| format!("p50 {l:.1} ms"))
                                        .unwrap_or_else(|| "latency —".into()),
                                    r.last_seen
                                        .map(|d| format!("seen {} ago", fmt_duration(d)))
                                        .unwrap_or_else(|| "never seen".into()),
                                ];
                                facts.extend(r.reasons.iter().cloned());
                                ui.label(
                                    RichText::new(facts.join(" · "))
                                        .size(11.5)
                                        .color(col.text_faint),
                                );
                                if let Some(e) = &r.last_error {
                                    ui.label(
                                        RichText::new(format!("last error: {e}"))
                                            .size(11.5)
                                            .color(nerl_theme::palette::ERROR),
                                    );
                                }
                            });
                        },
                        |ui| {
                            for (label, act) in [
                                ("Reset", "reset"),
                                ("Restart", "restart"),
                                ("Stop", "stop"),
                                ("Start", "start"),
                                ("Logs", "logs"),
                                ("Probe", "probe"),
                            ] {
                                if ui.small_button(label).clicked() {
                                    action = Some((r.name.clone(), act));
                                }
                            }
                            let (rect, _) = ui
                                .allocate_exact_size(egui::vec2(120.0, 30.0), egui::Sense::hover());
                            let values: Vec<f32> = r
                                .latency
                                .iter()
                                .rev()
                                .take(60)
                                .rev()
                                .map(|v| *v as f32)
                                .collect();
                            if values.len() >= 2 {
                                nerl_theme::paint::sparkline(
                                    ui.painter(),
                                    rect,
                                    &values,
                                    nerl_theme::palette::CYAN,
                                );
                            } else {
                                ui.painter().text(
                                    rect.center(),
                                    egui::Align2::CENTER_CENTER,
                                    "no latency yet",
                                    egui::FontId::proportional(10.0),
                                    col.text_faint,
                                );
                            }
                        },
                    );
                });
                ui.add_space(6.0);
            }
        });
    if let Some((device, act)) = action {
        let cfg = app
            .workspace
            .as_ref()
            .map(|w| w.device_ref(&device))
            .unwrap_or_default();
        let ip = app
            .monitor
            .devices
            .iter()
            .find(|d| d.name == device)
            .map(|d| d.ip.clone())
            .unwrap_or_default();
        let local = app.local_ips.contains(&ip);
        let can_control = local || cfg.mode == LaunchMode::Ssh;
        match act {
            "probe" => app.monitor.probe_now(),
            "logs" => {
                app.ui.monitor.log_device = Some(device);
                app.ui.monitor.tab = super::monitor::Tab::Logs;
                app.page = Page::Monitor;
            }
            "reset" => app.ui.monitor.confirm = Some(Pending::ResetDevice(device)),
            _ if !can_control => app.toasts.warn(format!(
                "{device} is remote: set it to SSH on the Cluster step to control it"
            )),
            "start" => run_daemon(app, &device, daemon::Action::Start),
            "stop" => {
                app.ui.monitor.confirm = Some(Pending::Daemon {
                    device,
                    action: daemon::Action::Stop,
                })
            }
            "restart" => {
                app.ui.monitor.confirm = Some(Pending::Daemon {
                    device,
                    action: daemon::Action::Restart,
                })
            }
            _ => {}
        }
    }
}
