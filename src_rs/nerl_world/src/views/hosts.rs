//! Machines & network › Discover & map: the Nerlnet hosts found on the LAN
//! (UDP discovery, TCP `/status` sweep as fallback) and the device → host
//! mapping used for runs. The mapping only changes the run's copy of the DC.

use super::widgets::{c, fmt_duration, note, pill};
use crate::app::NerlWorldApp;
use crate::cluster::hosts::{host_for_ip, SessionView};
use crate::monitor::Health;
use egui::{FontId, RichText, Ui};
use nerl_model::discovery::Host;
use nerl_theme::palette;
use nerl_theme::text::fitted_label;
use nerl_theme::widgets::card;
use std::collections::HashMap;

/// Text being edited in the "Address for runs" fields, per device.
#[derive(Default)]
pub struct HostsUi {
    pub edits: HashMap<String, String>,
    /// Pending End session / Reset confirmation (Cluster step).
    pub confirm: Option<super::cluster::SessionConfirm>,
}

/// One row of the mapping table.
#[derive(Clone, Debug, PartialEq)]
pub struct MapRow {
    pub device: String,
    pub dc_ip: String,
    /// The address runs use (the mapping, else the DC's).
    pub ip: String,
    pub mapped: bool,
    /// The discovered host answering `ip`.
    pub host: Option<usize>,
}

/// The mapping table rows: DC devices with their effective address and the host answering it.
pub fn map_rows(app: &NerlWorldApp) -> Vec<MapRow> {
    let Some(dc) = app.configs.dc.as_ref() else {
        return Vec::new();
    };
    let map = app.workspace.as_ref().map(|w| &w.file.host_map);
    dc.value
        .devices
        .iter()
        .map(|d| {
            let mapped_ip = map
                .and_then(|m| m.get(&d.name))
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty() && *s != d.ipv4.trim());
            let ip = mapped_ip
                .clone()
                .unwrap_or_else(|| d.ipv4.trim().to_string());
            MapRow {
                device: d.name.clone(),
                dc_ip: d.ipv4.clone(),
                host: host_for_ip(&app.discovery.hosts, &ip),
                ip,
                mapped: mapped_ip.is_some(),
            }
        })
        .collect()
}

/// Version check of one host against this checkout (`None` when unknown).
pub fn version_ok(host: &Host, expected: &str) -> Option<bool> {
    (!expected.trim().is_empty() && !host.version.trim().is_empty())
        .then(|| host.version.trim() == expected.trim())
}

use super::cluster::session_color;

fn host_session(h: &Host) -> String {
    match &h.session {
        Some(s) if s.active() => s.short(),
        Some(_) => "none".into(),
        None if h.legacy => "unsupported".into(),
        None => "-".into(),
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let expected = app.build.nerlnet_version.trim().to_string();
    // ---- toolbar
    ui.horizontal_wrapped(|ui| {
        let running = app.discovery.running();
        let label = if running {
            format!("{} Discovering…", nerl_theme::icons::BROADCAST)
        } else {
            format!("{} Discover Nerlnet hosts", nerl_theme::icons::BROADCAST)
        };
        if ui
            .add_enabled(!running, egui::Button::new(label))
            .on_hover_text("UDP broadcast on port 8484 (protocol v1); falls back to a TCP sweep of the local network when nothing answers")
            .clicked()
        {
            app.start_discovery();
        }
        if running {
            ui.spinner();
            nerl_theme::anim::keep_alive(ui.ctx());
        }
        ui.checkbox(&mut app.discovery.sweep, "Also sweep the local network (TCP)")
            .on_hover_text("Ask GET /status on every address of the local /24 networks, also when the broadcast found hosts");
        ui.label(RichText::new("Other subnets").size(12.0).color(col.text_weak));
        ui.add(
            egui::TextEdit::singleline(&mut app.discovery.extra)
                .hint_text("10.0.4.7, 10.0.5.0/24")
                .desired_width(170.0),
        )
        .on_hover_text("Addresses are asked by unicast UDP, ranges are swept over TCP (broadcasts do not cross routers)");
        let status = match (&app.discovery.error, app.discovery.finished_at) {
            (Some(e), _) => format!("discovery failed: {e}"),
            (None, Some(t)) => format!(
                "{} found {} ago",
                nerl_theme::text::plural(app.discovery.hosts.len(), "host"),
                fmt_duration(t.elapsed())
            ),
            (None, None) if running => String::new(),
            (None, None) => "not run yet".into(),
        };
        if !status.is_empty() {
            fitted_label(ui, &status, FontId::proportional(11.5), col.text_faint, 320.0);
        }
    });
    ui.add_space(4.0);

    // ---- warnings
    let rows = map_rows(app);
    let views = app.session_views();
    let mismatched: Vec<String> =
        nerl_model::discovery::version_mismatch(&app.discovery.hosts, &expected)
            .into_iter()
            .map(|h| format!("{} runs {}", h.label(), h.version))
            .collect();
    if !mismatched.is_empty() {
        note(
            ui,
            palette::WARNING,
            &format!(
                "Version mismatch: this checkout is Nerlnet {expected}; {}. Mixed versions may refuse configs that use newer keys.",
                mismatched.join(", ")
            ),
        );
    }
    let foreign: Vec<String> = views
        .iter()
        .filter_map(|(name, _, v)| match v {
            SessionView::Active { info, ours: false } => Some(format!("{name} ({})", info.short())),
            _ => None,
        })
        .collect();
    if !foreign.is_empty() {
        note(
            ui,
            palette::WARNING,
            &format!(
                "Another session runs on {}. A run replaces it; End session on the Cluster step frees the devices first.",
                foreign.join(", ")
            ),
        );
    }

    egui::ScrollArea::vertical()
        .id_salt("hosts_scroll")
        .auto_shrink([false, false])
        .show(ui, |ui| {
            mapping_card(app, ui, &rows, &views, &expected);
            ui.add_space(6.0);
            hosts_card(app, ui, &expected);
        });
}

fn mapping_card(
    app: &mut NerlWorldApp,
    ui: &mut Ui,
    rows: &[MapRow],
    views: &[(String, String, SessionView)],
    expected: &str,
) {
    let col = c(ui);
    let mut set: Vec<(String, String)> = Vec::new();
    card(ui, Some("DC devices and the hosts they run on"), |ui| {
        ui.label(
            RichText::new(
                "Each device is matched to the discovered host answering its address. Pick another host or type an address: \
                 runs use it in their copy of the DC file (your file is not changed).",
            )
            .size(12.0)
            .color(col.text_weak),
        );
        ui.add_space(4.0);
        let font = FontId::proportional(12.5);
        egui::Grid::new("host_map_grid").num_columns(7).striped(true).spacing([14.0, 6.0]).show(ui, |ui| {
            for h in ["Device", "DC address", "Host", "Address for runs", "Reachable", "Nerlnet", "Session"] {
                ui.label(RichText::new(h).size(11.5).strong().color(col.text_weak));
            }
            ui.end_row();
            for r in rows {
                fitted_label(ui, &r.device, font.clone(), col.text, 150.0);
                fitted_label(ui, &r.dc_ip, FontId::monospace(12.0), col.text_weak, 120.0);
                // host picker
                let current = r.host.map(|i| app.discovery.hosts[i].label()).unwrap_or_else(|| "not discovered".into());
                egui::ComboBox::from_id_salt(("host_pick", &r.device))
                    .selected_text(nerl_theme::text::elide_start_chars(&current, 22))
                    .width(170.0)
                    .show_ui(ui, |ui| {
                        if ui.selectable_label(!r.mapped, format!("DC address ({})", r.dc_ip)).clicked() {
                            set.push((r.device.clone(), String::new()));
                        }
                        for (i, h) in app.discovery.hosts.iter().enumerate() {
                            let text = format!("{} · {}", h.label(), h.ip);
                            if ui.selectable_label(r.host == Some(i), text).clicked() && r.host != Some(i) {
                                let ip = h.candidate_ips().into_iter().next().unwrap_or_else(|| h.ip.clone());
                                set.push((r.device.clone(), ip));
                            }
                        }
                    });
                // address for runs (editable)
                ui.horizontal(|ui| {
                    let buf = app.ui.hosts.edits.entry(r.device.clone()).or_insert_with(|| r.ip.clone());
                    let resp = ui.add(egui::TextEdit::singleline(buf).font(egui::TextStyle::Monospace).desired_width(118.0));
                    if resp.lost_focus() {
                        set.push((r.device.clone(), buf.clone()));
                    } else if !resp.has_focus() && *buf != r.ip {
                        *buf = r.ip.clone();
                    }
                    if r.mapped {
                        pill(ui, "mapped", palette::INFO).on_hover_text(format!("The DC file says {}", r.dc_ip));
                    }
                    if let Some(h) = r.host.map(|i| &app.discovery.hosts[i]) {
                        let ips = h.candidate_ips();
                        if ips.len() > 1 {
                            ui.menu_button(nerl_theme::icons::CARET_DOWN, |ui| {
                                ui.label(RichText::new("Addresses of this host").size(11.0).color(col.text_weak));
                                for ip in ips {
                                    if ui.selectable_label(ip == r.ip, &ip).clicked() {
                                        set.push((r.device.clone(), ip));
                                        ui.close();
                                    }
                                }
                            })
                            .response
                            .on_hover_text("This host has several network interfaces: pick the address the cluster uses");
                        }
                    }
                });
                // reachability (live probe of the address for runs)
                let health = app.monitor.devices.iter().find(|d| d.name == r.device).map(|d| d.health).unwrap_or(Health::Unknown);
                let (text, color) = match health {
                    Health::Unknown => ("not probed", egui::Color32::GRAY),
                    Health::Down => ("unreachable", palette::ERROR),
                    Health::Degraded => ("degraded", palette::WARNING),
                    _ => ("reachable", palette::SUCCESS),
                };
                pill(ui, text, color);
                // version
                match r.host.map(|i| &app.discovery.hosts[i]) {
                    Some(h) => {
                        let (text, color) = match version_ok(h, expected) {
                            Some(true) => (h.version.clone(), palette::SUCCESS),
                            Some(false) => (format!("{} (expected {expected})", h.version), palette::WARNING),
                            None if h.version.is_empty() => ("unknown".to_string(), egui::Color32::GRAY),
                            None => (h.version.clone(), egui::Color32::GRAY),
                        };
                        pill(ui, &text, color);
                    }
                    None => {
                        let v = app
                            .monitor
                            .devices
                            .iter()
                            .find(|d| d.name == r.device)
                            .and_then(|d| d.init.as_ref())
                            .map(|s| s.version.clone())
                            .filter(|v| !v.is_empty());
                        match v {
                            Some(v) if !expected.is_empty() && v != expected => {
                                pill(ui, &format!("{v} (expected {expected})"), palette::WARNING)
                            }
                            Some(v) => pill(ui, &v, palette::SUCCESS),
                            None => pill(ui, "unknown", egui::Color32::GRAY),
                        };
                    }
                }
                let view = views.iter().find(|(n, _, _)| *n == r.device).map(|(_, _, v)| v.clone()).unwrap_or(SessionView::Unknown);
                pill(ui, &view.label(), session_color(&view));
                ui.end_row();
            }
        });
        ui.add_space(4.0);
        ui.horizontal(|ui| {
            let any_mapped = rows.iter().any(|r| r.mapped);
            if ui
                .add_enabled(
                    any_mapped,
                    egui::Button::new(format!(
                        "{} Use the DC addresses",
                        nerl_theme::icons::ARROW_COUNTER_CLOCKWISE
                    )),
                )
                .clicked()
            {
                for r in rows.iter().filter(|r| r.mapped) {
                    set.push((r.device.clone(), String::new()));
                }
            }
            let unmatched = rows.iter().filter(|r| r.host.is_none()).count();
            if unmatched > 0 && !app.discovery.hosts.is_empty() {
                ui.label(
                    RichText::new(format!(
                        "{} not matched to a discovered host",
                        nerl_theme::text::plural(unmatched, "device")
                    ))
                    .size(11.5)
                    .color(col.text_faint),
                );
            }
        });
    });
    for (device, ip) in set {
        app.ui.hosts.edits.remove(&device);
        app.set_device_host(&device, &ip);
    }
}

fn hosts_card(app: &mut NerlWorldApp, ui: &mut Ui, expected: &str) {
    let col = c(ui);
    card(ui, Some("Nerlnet hosts on the network"), |ui| {
        if app.discovery.hosts.is_empty() {
            let text = if app.discovery.running() {
                "Looking for Nerlnet hosts…"
            } else if app.discovery.finished_at.is_some() {
                "No Nerlnet host answered. Is NerlnetRun.sh running on the devices? UDP port 8484 may be blocked by a firewall: \
                 tick “Also sweep the local network” or name the hosts under Other subnets."
            } else {
                "Press “Discover Nerlnet hosts” to find the devices running Nerlnet on this network."
            };
            ui.label(RichText::new(text).color(col.text_weak));
            return;
        }
        let font = FontId::proportional(12.5);
        let mono = FontId::monospace(12.0);
        egui::Grid::new("hosts_grid")
            .num_columns(8)
            .striped(true)
            .spacing([14.0, 6.0])
            .show(ui, |ui| {
                for h in [
                    "Host", "Address", "Version", "State", "Session", "Backends", "System",
                    "Found by",
                ] {
                    ui.label(RichText::new(h).size(11.5).strong().color(col.text_weak));
                }
                ui.end_row();
                for h in &app.discovery.hosts {
                    let name = if h.legacy {
                        format!("{} (before 1.7.2)", h.label())
                    } else {
                        h.label()
                    };
                    fitted_label(ui, &name, font.clone(), col.text, 170.0).on_hover_text(format!(
                        "Interfaces: {}\nAnswered from: {}{}",
                        if h.ips.is_empty() {
                            "-".to_string()
                        } else {
                            h.ips.join(", ")
                        },
                        h.addrs.join(", "),
                        h.device
                            .as_ref()
                            .map(|d| format!("\nDC device: {d}"))
                            .unwrap_or_default()
                    ));
                    fitted_label(ui, &h.ip, mono.clone(), col.text_weak, 120.0);
                    let version = if h.release.is_empty() {
                        h.version.clone()
                    } else {
                        format!("{} {}", h.version, h.release)
                    };
                    let vcolor = match version_ok(h, expected) {
                        Some(false) => palette::WARNING,
                        _ => col.text,
                    };
                    fitted_label(ui, &version, font.clone(), vcolor, 140.0);
                    fitted_label(ui, &h.state, font.clone(), col.text_weak, 100.0);
                    let session = host_session(h);
                    let scolor = if h.busy() {
                        palette::WARNING
                    } else {
                        col.text_weak
                    };
                    fitted_label(ui, &session, font.clone(), scolor, 160.0);
                    let backends = if h.backends.is_empty() {
                        "-".to_string()
                    } else {
                        h.backends.join(", ")
                    };
                    fitted_label(ui, &backends, font.clone(), col.text_weak, 100.0);
                    let system = [h.os.as_str(), h.arch.as_str()]
                        .iter()
                        .filter(|s| !s.is_empty())
                        .copied()
                        .collect::<Vec<_>>()
                        .join(" ");
                    fitted_label(
                        ui,
                        if system.is_empty() { "-" } else { &system },
                        font.clone(),
                        col.text_weak,
                        120.0,
                    );
                    let via = match (h.via_udp, h.via_http) {
                        (true, true) => "broadcast, sweep",
                        (true, false) => "broadcast",
                        _ => "sweep",
                    };
                    fitted_label(ui, via, font.clone(), col.text_faint, 110.0);
                    ui.end_row();
                }
            });
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn version_check() {
        let h = Host {
            version: "1.7.2".into(),
            ..Default::default()
        };
        assert_eq!(version_ok(&h, "1.7.2"), Some(true));
        assert_eq!(version_ok(&h, "1.8.0"), Some(false));
        assert_eq!(version_ok(&h, ""), None);
        assert_eq!(
            host_session(&Host {
                legacy: true,
                ..Default::default()
            }),
            "unsupported"
        );
    }

    /// Long host names and sessions stay inside their cells.
    #[test]
    fn long_values_fit_their_cells() {
        nerl_theme::text::headless(true, |ui| {
            let long = "edge_device_rack_A_shelf_07_jetson_orin_nano_with_a_very_long_name";
            for w in [100.0f32, 120.0, 170.0] {
                let r = fitted_label(
                    ui,
                    long,
                    FontId::proportional(12.5),
                    egui::Color32::WHITE,
                    w,
                );
                assert!(r.rect.width() <= w + 0.5, "{} > {w}", r.rect.width());
            }
        });
    }
}
