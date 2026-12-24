//! Monitor page: live cluster health map, entity inspector with sparklines,
//! event timeline, alerts (with rules), daemon logs and cluster controls.

use super::hud::{self, NodeState, AMBER, CRIMSON, CYAN, VIOLET};
use super::widgets::{c, empty_state, fmt_duration, pill};
use crate::app::NerlWorldApp;
use crate::console::Level;
use crate::monitor::{daemon, probe, Endpoint, Health};
use crate::task::Task;
use crate::workspace::LaunchMode;
use egui::{Pos2, Rect, RichText, Ui, Vec2};
use nerl_theme::palette;
use nerl_theme::widgets::{card, page_header, primary_button};
use std::time::{Duration, Instant};

/// Monitor UI state.
#[derive(Default)]
pub struct MonitorUi {
    pub tab: Tab,
    pub log_device: Option<String>,
    pub log_lines: u32,
    pub log_filter: String,
    pub log_errors_only: bool,
    pub event_filter: String,
    pub confirm: Option<Pending>,
    pub rec_started: Option<Instant>,
    /// Metric charted in the inspector.
    pub metric: Option<String>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tab {
    #[default]
    Events,
    Alerts,
    Logs,
    Controls,
}

/// An action waiting for confirmation.
#[derive(Clone, Debug, PartialEq)]
pub enum Pending {
    Daemon {
        device: String,
        action: daemon::Action,
    },
    ResetCluster,
    ResetDevice(String),
}

fn health_color(h: Health) -> egui::Color32 {
    match h {
        Health::Running => palette::SUCCESS,
        Health::Waiting => CYAN,
        Health::Starting => palette::INFO,
        Health::Degraded => AMBER,
        Health::Down => palette::ERROR,
        Health::Unknown => egui::Color32::GRAY,
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    if app.monitor.devices.is_empty() {
        if empty_state(
            ui,
            nerl_theme::icons::HEARTBEAT,
            "Nothing to monitor",
            "Load a DC file (Setup) – its devices and entities are monitored here.",
            Some("Go to Setup"),
        ) {
            app.page = crate::app::Page::Setup;
        }
        return;
    }
    if app.ui.monitor.log_lines == 0 {
        app.ui.monitor.log_lines = 300;
    }
    header(app, ui);
    egui::ScrollArea::vertical()
        .auto_shrink([false, false])
        .show(ui, |ui| {
            hud_row(app, ui);
            ui.add_space(8.0);
            // the map gets most of the width; the inspector a side column
            // (stacked below on narrow windows)
            let w = ui.available_width();
            let side = (w * 0.3).clamp(260.0, 380.0);
            if w >= 820.0 {
                ui.horizontal_top(|ui| {
                    let map_w = w - side - ui.spacing().item_spacing.x;
                    ui.allocate_ui_with_layout(
                        Vec2::new(map_w, 0.0),
                        egui::Layout::top_down(egui::Align::Min),
                        |ui| {
                            ui.set_width(map_w);
                            hud::glass(ui).show(ui, |ui| {
                                hud::hud_title(ui, "Live cluster", CYAN);
                                map(app, ui);
                            });
                        },
                    );
                    ui.allocate_ui_with_layout(
                        Vec2::new(side, 0.0),
                        egui::Layout::top_down(egui::Align::Min),
                        |ui| {
                            ui.set_width(side);
                            hud::glass(ui).show(ui, |ui| {
                                hud::hud_title(ui, "Inspector", CRIMSON);
                                inspector(app, ui);
                            });
                        },
                    );
                });
            } else {
                hud::glass(ui).show(ui, |ui| {
                    hud::hud_title(ui, "Live cluster", CYAN);
                    map(app, ui);
                });
                ui.add_space(8.0);
                hud::glass(ui).show(ui, |ui| {
                    hud::hud_title(ui, "Inspector", CRIMSON);
                    inspector(app, ui);
                });
            }
            ui.add_space(8.0);
            super::widgets::segmented(
                ui,
                &mut app.ui.monitor.tab,
                &[
                    (Tab::Events, "Events"),
                    (Tab::Alerts, "Alerts"),
                    (Tab::Logs, "Daemon logs"),
                    (Tab::Controls, "Controls"),
                ],
            );
            ui.add_space(4.0);
            match app.ui.monitor.tab {
                Tab::Events => events(app, ui),
                Tab::Alerts => alerts(app, ui),
                Tab::Logs => logs(app, ui),
                Tab::Controls => controls(app, ui),
            }
        });
    confirm_dialog(app, ui.ctx());
}

fn header(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Monitor",
                "Health, traffic, events and logs of the Nerlnet cluster",
            );
        },
        |ui| {
            // Recording
            if let Some(rec) = &app.monitor.recording {
                let label = format!(
                    "{} Stop recording ({} samples)",
                    nerl_theme::icons::STOP,
                    rec.samples.len()
                );
                if ui
                    .button(RichText::new(label).color(palette::ERROR))
                    .clicked()
                {
                    stop_recording(app);
                }
                if let Some(t) = app.ui.monitor.rec_started {
                    ui.label(
                        RichText::new(format!("REC {}", fmt_duration(t.elapsed())))
                            .monospace()
                            .color(palette::ERROR),
                    );
                }
            } else if ui
                .button(format!("{} Record", nerl_theme::icons::RECORD))
                .on_hover_text("Record metrics and events; saved next to the current run's results")
                .clicked()
            {
                app.monitor.recording = Some(crate::monitor::recorder::Recording::new());
                app.ui.monitor.rec_started = Some(Instant::now());
                app.monitor
                    .event("record", "", "recording started", Level::Info);
            }
            if ui
                .button(format!("{} Probe now", nerl_theme::icons::MAGNIFYING_GLASS))
                .clicked()
            {
                app.monitor.probe_now();
            }
            let mut secs = app.monitor.interval.as_secs() as u32;
            if ui
                .add(
                    egui::Slider::new(&mut secs, 1..=30)
                        .suffix(" s")
                        .text("every"),
                )
                .changed()
            {
                app.monitor.interval = Duration::from_secs(secs as u64);
            }
            ui.checkbox(&mut app.monitor.auto_refresh, "auto");
            if let Some(n) = app.monitor.next_probe_in() {
                ui.label(
                    RichText::new(format!("next probe {:.0}s", n.as_secs_f64().ceil()))
                        .size(11.0)
                        .color(col.text_faint),
                );
            }
        },
    );
}

fn stop_recording(app: &mut NerlWorldApp) {
    let Some(rec) = app.monitor.recording.take() else {
        return;
    };
    app.ui.monitor.rec_started = None;
    let dir = match app.runs.run.as_ref() {
        Some(r) => r.prepared.dir.join("monitor"),
        None => app
            .workspace
            .as_ref()
            .map(|w| w.results_dir().join("monitor"))
            .unwrap_or_else(|| crate::paths::home_dir().join("NerlWorld").join("monitor")),
    };
    match rec.save(&dir) {
        Ok([csv, _]) => app.toasts.ok(format!(
            "Recording saved to {}",
            crate::paths::display(&csv)
        )),
        Err(e) => app.toasts.error(e),
    }
}

fn hud_row(app: &mut NerlWorldApp, ui: &mut Ui) {
    let m = &app.monitor;
    let dev_up = m
        .devices
        .iter()
        .filter(|d| !matches!(d.health, Health::Down | Health::Unknown))
        .count();
    let ported: Vec<_> = m.entities.iter().filter(|e| e.port.is_some()).collect();
    let ent_up = ported
        .iter()
        .filter(|e| e.health == Health::Running)
        .count();
    let lat: Vec<f64> = m
        .devices
        .first()
        .and_then(|d| m.series_of(&d.name, "init_latency_ms"))
        .map(|s| s.values())
        .unwrap_or_default();
    ui.horizontal_wrapped(|ui| {
        hud::radial_gauge(
            ui,
            dev_up as f32 / m.devices.len().max(1) as f32,
            "devices up",
            &format!("{dev_up}/{}", m.devices.len()),
            palette::SUCCESS,
            84.0,
        );
        hud::radial_gauge(
            ui,
            ent_up as f32 / ported.len().max(1) as f32,
            "entities up",
            &format!("{ent_up}/{}", ported.len()),
            CYAN,
            84.0,
        );
        hud::hud_tile(
            ui,
            "Alerts",
            &m.active_alerts().to_string(),
            "active",
            if m.active_alerts() > 0 {
                AMBER
            } else {
                palette::SUCCESS
            },
            &[],
        );
        hud::hud_tile(ui, "Events", &m.events.len().to_string(), "", VIOLET, &[]);
        let last = lat.last().copied();
        hud::hud_tile(
            ui,
            "Response time",
            &last
                .map(|l| format!("{l:.1}"))
                .unwrap_or_else(|| "—".into()),
            if last.is_some() { "ms" } else { "" },
            CYAN,
            &lat,
        );
        let status = m.devices.iter().find_map(|d| {
            d.init
                .as_ref()
                .map(|s| (s.state.clone(), s.version.clone()))
        });
        match status {
            Some((state, version)) => hud::hud_tile(
                ui,
                "Start-up service",
                &state,
                &version,
                palette::role::ROUTER,
                &[],
            ),
            None => hud::hud_tile(
                ui,
                "Start-up service",
                if m.devices
                    .iter()
                    .any(|d| d.status_endpoint == Endpoint::Absent)
                {
                    "no /status"
                } else {
                    "—"
                },
                "",
                palette::role::ROUTER,
                &[],
            ),
        }
    });
}

/// Physical view: one column per device, its entities stacked below it.
fn map(app: &mut NerlWorldApp, ui: &mut Ui) {
    let t = hud::clock(ui);
    let devices = app.monitor.devices.clone();
    let entities = app.monitor.entities.clone();
    let edges = app
        .configs
        .conn
        .as_ref()
        .map(|c| c.value.edges())
        .unwrap_or_default();
    let running_run = app.runs.is_busy();
    // Each device gets a column; its entities fill a grid of up to MAX_ROWS rows.
    const MAX_ROWS: usize = 6;
    let per_device: Vec<usize> = devices
        .iter()
        .map(|d| entities.iter().filter(|e| e.device == d.name).count())
        .collect();
    let rows = per_device
        .iter()
        .copied()
        .max()
        .unwrap_or(1)
        .clamp(1, MAX_ROWS);
    let height = 110.0 + rows as f32 * 54.0;
    let total_subcols: usize = per_device
        .iter()
        .map(|n| n.div_ceil(MAX_ROWS).max(1))
        .sum::<usize>()
        .max(1);
    // never narrower than MAP_MIN_COL per column: a dense cluster scrolls
    // sideways instead of piling capsules on top of each other
    let width = ui.available_width().max(total_subcols as f32 * MAP_MIN_COL);
    egui::ScrollArea::horizontal()
        .id_salt("monitor_map_scroll")
        .auto_shrink([false, true])
        .show(ui, |ui| {
            map_body(
                app,
                ui,
                width,
                height,
                rows,
                &devices,
                &entities,
                &per_device,
                total_subcols,
                &edges,
                running_run,
                t,
            )
        });
}

/// Narrowest column of the live map (one capsule wide).
const MAP_MIN_COL: f32 = 132.0;
/// Narrowest capsule of the live map.
const MAP_MIN_NODE: f32 = 110.0;

#[allow(clippy::too_many_arguments)]
fn map_body(
    app: &mut NerlWorldApp,
    ui: &mut Ui,
    width: f32,
    height: f32,
    rows: usize,
    devices: &[crate::monitor::DeviceHealth],
    entities: &[crate::monitor::EntityHealth],
    per_device: &[usize],
    total_subcols: usize,
    edges: &[(String, String)],
    running_run: bool,
    t: f32,
) {
    const MAX_ROWS: usize = 6;
    let _ = rows;
    let fusers = super::widgets::fusers(app);
    let (rect, resp) = ui.allocate_exact_size(Vec2::new(width, height), egui::Sense::click());
    nerl_theme::widgets::focus_ring(ui, &resp, 12.0);
    let p = ui.painter_at(rect);
    hud::backdrop(ui, &p, rect, t);
    let sub_w = rect.width() / total_subcols as f32;
    let node = Vec2::new((sub_w - 14.0).clamp(MAP_MIN_NODE, 190.0), 42.0);
    let mut rects: Vec<(String, Rect)> = Vec::new();
    let mut x0 = rect.left();
    for (di, d) in devices.iter().enumerate() {
        let subcols = per_device[di].div_ceil(MAX_ROWS).max(1);
        let width = sub_w * subcols as f32;
        let dr = Rect::from_center_size(
            Pos2::new(x0 + width / 2.0, rect.top() + 36.0),
            Vec2::new((width - 10.0).clamp(110.0, 220.0), 46.0),
        );
        rects.push((d.name.clone(), dr));
        let ents: Vec<_> = entities.iter().filter(|e| e.device == d.name).collect();
        let per_col = per_device[di].div_ceil(subcols).max(1);
        for (i, e) in ents.iter().enumerate() {
            let (cx, cy) = (i / per_col, i % per_col);
            let center = Pos2::new(
                x0 + sub_w * (cx as f32 + 0.5),
                rect.top() + 104.0 + cy as f32 * 52.0,
            );
            rects.push((e.name.clone(), Rect::from_center_size(center, node)));
        }
        x0 += width;
    }
    let rect_of = |n: &str| rects.iter().find(|(k, _)| k == n).map(|(_, r)| *r);
    let health = |n: &str| app.monitor.health_of(n);
    // Containment (device → entity) and connection-map links.
    for e in entities {
        if let (Some(a), Some(b)) = (rect_of(&e.device), rect_of(&e.name)) {
            p.line_segment(
                [a.center_bottom(), Pos2::new(b.center().x, b.top())],
                egui::Stroke::new(1.0, palette::alpha(hud::role_color("device"), 50)),
            );
        }
    }
    for (a, b) in edges {
        if let (Some(ra), Some(rb)) = (rect_of(a), rect_of(b)) {
            let link_traffic = app
                .monitor
                .links_of(a)
                .get(b.as_str())
                .is_some_and(|m| m.values().any(|v| *v > 0.0));
            let live = running_run
                && (link_traffic || (health(a) == Health::Running && health(b) == Health::Running));
            hud::flow_edge(ui, &p, ra, rb, CYAN, live);
        }
    }
    let selected = app.monitor.selected.clone();
    let mut clicked: Option<String> = None;
    let pointer = resp.interact_pointer_pos();
    for d in devices {
        let Some(r) = rect_of(&d.name) else { continue };
        let st = NodeState {
            active: d.health == Health::Starting,
            failed: d.health == Health::Down,
            offline: d.health == Health::Down && !running_run,
            selected: selected.as_deref() == Some(&d.name),
            ..Default::default()
        };
        let sub = format!("{} · {}", d.ip, d.health.label());
        hud::capsule(
            ui,
            &p,
            r.center(),
            r.size(),
            nerl_theme::icons::DESKTOP,
            &d.name,
            &sub,
            health_color(d.health),
            st,
        );
        if ui.rect_contains_pointer(r) {
            resp.clone()
                .on_hover_text_at_pointer(format!("{}\n{sub}", d.name));
        }
        if pointer.is_some_and(|q| r.contains(q)) {
            clicked = Some(d.name.clone());
        }
    }
    for e in entities {
        let Some(r) = rect_of(&e.name) else { continue };
        let st = NodeState {
            active: running_run && e.health == Health::Running,
            failed: e.health == Health::Down,
            offline: e.health == Health::Down && !running_run,
            selected: selected.as_deref() == Some(&e.name),
            // one status light: the entity's health
            led: Some(health_color(e.health)),
            ..Default::default()
        };
        let sub = match (e.port, e.latency_ms) {
            (Some(port), Some(l)) => format!(":{port} · {l:.1} ms"),
            (Some(port), None) => format!(":{port} · {}", e.health.label()),
            (None, _) => e.health.label().to_string(),
        };
        let sub = if fusers.contains(&e.name) {
            format!("fused · {sub}")
        } else {
            sub
        };
        hud::capsule(
            ui,
            &p,
            r.center(),
            r.size(),
            hud::role_icon(e.role),
            &e.name,
            &sub,
            hud::role_color(e.role),
            st,
        );
        let hover = ui.rect_contains_pointer(r);
        if hover {
            resp.clone()
                .on_hover_text_at_pointer(format!("{} ({})\n{sub}", e.name, e.role));
        }
        if pointer.is_some_and(|q| r.contains(q)) {
            clicked = Some(e.name.clone());
        }
    }
    if resp.clicked() {
        if let Some(n) = clicked {
            app.monitor.selected = Some(n);
        }
    }
    if running_run {
        nerl_theme::anim::keep_alive(ui.ctx());
    }
}

fn inspector(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let Some(name) = app.monitor.selected.clone() else {
        ui.label(RichText::new("Click a device or entity on the map.").color(col.text_faint));
        return;
    };
    let dev = app.monitor.devices.iter().find(|d| d.name == name).cloned();
    let ent = app
        .monitor
        .entities
        .iter()
        .find(|e| e.name == name)
        .cloned();
    ui.horizontal(|ui| {
        ui.label(RichText::new(&name).size(17.0).strong().color(col.text));
        let h = app.monitor.health_of(&name);
        pill(ui, h.label(), health_color(h));
    });
    let mut rows: Vec<(&str, String)> = Vec::new();
    if let Some(d) = &dev {
        rows.push(("Role", "device".into()));
        rows.push(("IPv4", d.ip.clone()));
        rows.push((
            "Init 8484",
            d.latency_ms
                .map(|l| format!("open · {l:.1} ms"))
                .unwrap_or_else(|| "closed".into()),
        ));
        rows.push((
            "/status",
            match d.status_endpoint {
                Endpoint::Present => d
                    .init
                    .as_ref()
                    .map(|s| format!("{} (Nerlnet {})", s.state, s.version))
                    .unwrap_or_default(),
                Endpoint::Absent => "not available in this Nerlnet version".into(),
                Endpoint::Unknown => "—".into(),
            },
        ));
        if let Some(s) = d.down_since {
            rows.push(("Down for", fmt_duration(s.elapsed())));
        }
        if !d.last_error.is_empty() {
            rows.push(("Last error", d.last_error.clone()));
        }
    }
    if let Some(e) = &ent {
        rows.push(("Role", e.role.to_string()));
        rows.push(("Device", e.device.clone()));
        if let Some(p) = e.port {
            rows.push(("Port", p.to_string()));
        }
        if e.role == "mainServer" {
            if let Some(dc) = app.configs.dc.as_ref().map(|d| &d.value) {
                rows.push((
                    "API endpoint",
                    format!(
                        ":{} · the Python ApiServer, hosted by NerlWorld",
                        dc.api_endpoint().port
                    ),
                ));
            }
        }
        if let Some(l) = e.latency_ms {
            rows.push(("Latency", format!("{l:.1} ms")));
        }
        if let Some(dc) = app.configs.dc.as_ref().map(|d| &d.value) {
            if e.role == "worker" {
                if let Some(w) = dc.workers.iter().find(|w| w.name == name) {
                    let b = crate::config::backend::Backend::of(&w.model);
                    rows.push(("Backend", b.label().into()));
                    if b == crate::config::backend::Backend::Onnx {
                        rows.push((
                            "Execution provider",
                            crate::config::backend::onnx_provider(&w.model),
                        ));
                    }
                    rows.push(("Model", w.model.summary()));
                }
                if let Some(r) = app
                    .runs
                    .run
                    .as_ref()
                    .and_then(|r| r.entities.rows.iter().find(|x| x.name == name))
                {
                    rows.push(("State", r.state.label().into()));
                }
            }
            if e.role == "source" {
                if let Some(s) = dc.sources.iter().find(|s| s.name == name) {
                    rows.push((
                        "Type",
                        nerl_model::defs::label(nerl_model::defs::SOURCE_TYPES, &s.source_type),
                    ));
                    rows.push((
                        "Policy",
                        nerl_model::defs::label(nerl_model::defs::SOURCE_POLICIES, &s.policy),
                    ));
                    rows.push(("Frequency", format!("{} batches/s", s.frequency)));
                    if !s.args.is_empty() {
                        rows.push(("Driver", s.args.clone()));
                    }
                }
            }
        }
    }
    super::widgets::kv_grid(ui, "inspector_kv", &rows);
    let links = app.monitor.links_of(&name);
    if !links.is_empty() {
        ui.add_space(4.0);
        hud::hud_title(ui, "Links", CYAN);
        for (peer, m) in &links {
            let parts: Vec<String> = m
                .iter()
                .map(|(k, v)| format!("{} {v:.0}", k.replace('_', " ")))
                .collect();
            ui.label(
                RichText::new(format!("→ {peer}: {}", parts.join(" · ")))
                    .size(11.5)
                    .color(col.text_weak),
            );
        }
    }
    ui.add_space(6.0);
    let metrics = app.monitor.metrics_of(&name);
    if metrics.is_empty() {
        ui.label(
            RichText::new(
                "No metrics yet – they arrive with probes, phase statistics and FL rounds.",
            )
            .size(11.5)
            .color(col.text_faint),
        );
        return;
    }
    // Time-series chart of one metric, with phase boundaries.
    let chosen = app
        .ui
        .monitor
        .metric
        .clone()
        .filter(|m| metrics.contains(m))
        .unwrap_or_else(|| metrics[0].clone());
    ui.horizontal(|ui| {
        ui.label(RichText::new("Chart").size(12.0).color(col.text_weak));
        egui::ComboBox::from_id_salt("inspector_metric")
            .selected_text(chosen.replace('_', " "))
            .width(200.0)
            .show_ui(ui, |ui| {
                for m in &metrics {
                    if ui
                        .selectable_label(*m == chosen, m.replace('_', " "))
                        .clicked()
                    {
                        app.ui.monitor.metric = Some(m.clone());
                    }
                }
            });
    });
    if let Some(s) = app.monitor.series_of(&name, &chosen) {
        let series = vec![super::charts::Series {
            name: chosen.replace('_', " "),
            points: s.points.iter().copied().collect(),
        }];
        let markers = app.monitor.phase_markers();
        super::charts::series_chart(
            ui,
            &format!("mon_{name}_{chosen}"),
            &format!("{name} · {}", chosen.replace('_', " ")),
            "Time since monitoring started (s)",
            &chosen.replace('_', " "),
            &series,
            &markers,
            180.0,
            None,
            true,
        );
    }
    egui::ScrollArea::vertical()
        .id_salt("inspector_metrics")
        .max_height(260.0)
        .show(ui, |ui| {
            ui.horizontal_wrapped(|ui| {
                for (i, m) in metrics.iter().enumerate().take(12) {
                    if let Some(s) = app.monitor.series_of(&name, m) {
                        let v = s.last().unwrap_or(0.0);
                        let txt = if v.abs() >= 1000.0 {
                            crate::config::precision::human_bytes(v).replace(" B", "")
                        } else {
                            format!("{v:.2}")
                        };
                        let accent = [CYAN, AMBER, VIOLET, CRIMSON, palette::SUCCESS][i % 5];
                        hud::hud_tile(ui, &m.replace('_', " "), &txt, "", accent, &s.values());
                    }
                }
            });
        });
}

fn events(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    card(ui, None, |ui| {
        ui.horizontal(|ui| {
            ui.add(
                egui::TextEdit::singleline(&mut app.ui.monitor.event_filter)
                    .hint_text("filter events…")
                    .desired_width(200.0),
            );
            ui.label(
                RichText::new(format!("{} events", app.monitor.events.len()))
                    .size(11.0)
                    .color(col.text_faint),
            );
        });
        let needle = app.ui.monitor.event_filter.to_lowercase();
        egui::ScrollArea::vertical()
            .id_salt("events")
            .max_height(260.0)
            .stick_to_bottom(true)
            .auto_shrink([false, false])
            .show(ui, |ui| {
                for e in app.monitor.events.iter() {
                    if !needle.is_empty()
                        && !format!("{} {} {}", e.kind, e.entity, e.text)
                            .to_lowercase()
                            .contains(&needle)
                    {
                        continue;
                    }
                    ui.horizontal(|ui| {
                        ui.label(
                            RichText::new(&e.time)
                                .monospace()
                                .size(11.0)
                                .color(col.text_faint),
                        );
                        let color = match e.level {
                            Level::Error => palette::ERROR,
                            Level::Warn => palette::WARNING,
                            Level::Ok => palette::SUCCESS,
                            _ => CYAN,
                        };
                        pill(ui, &e.kind, color);
                        if !e.entity.is_empty() {
                            ui.label(RichText::new(&e.entity).strong().color(col.text));
                        }
                        ui.label(RichText::new(&e.text).color(col.text_weak));
                    });
                }
                if app.monitor.events.is_empty() {
                    ui.label(RichText::new("No events yet.").color(col.text_faint));
                }
            });
    });
}

fn alerts(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let mut rules_changed = false;
    ui.columns(2, |cols| {
        card(&mut cols[0], Some("Alerts"), |ui| {
            if app.monitor.alerts.is_empty() {
                ui.label(
                    RichText::new("No alerts.").color(super::widgets::ink(ui, palette::SUCCESS)),
                );
            }
            egui::ScrollArea::vertical()
                .id_salt("alerts_list")
                .max_height(240.0)
                .show(ui, |ui| {
                    for a in app.monitor.alerts.iter().rev() {
                        ui.horizontal(|ui| {
                            ui.label(
                                RichText::new(&a.time)
                                    .monospace()
                                    .size(11.0)
                                    .color(col.text_faint),
                            );
                            pill(
                                ui,
                                a.rule.label(),
                                if a.active { AMBER } else { col.text_faint },
                            );
                            ui.label(RichText::new(&a.message).color(if a.active {
                                col.text
                            } else {
                                col.text_faint
                            }));
                            if !a.active {
                                ui.label(
                                    RichText::new("resolved")
                                        .size(11.0)
                                        .color(super::widgets::ink(ui, palette::SUCCESS)),
                                );
                            }
                        });
                    }
                });
            if !app.monitor.alerts.is_empty() && ui.button("Clear resolved").clicked() {
                app.monitor.alerts.retain(|a| a.active);
            }
        });
        card(&mut cols[1], Some("Rules"), |ui| {
            let r = &mut app.monitor.rules;
            egui::Grid::new("rules")
                .num_columns(2)
                .spacing([12.0, 6.0])
                .show(ui, |ui| {
                    ui.label("Entity / device down for more than");
                    rules_changed |= ui
                        .add(
                            egui::DragValue::new(&mut r.down_after_s)
                                .range(1..=3600)
                                .suffix(" s"),
                        )
                        .changed();
                    ui.end_row();
                    ui.label("Batch drop rate above");
                    rules_changed |= ui
                        .add(
                            egui::DragValue::new(&mut r.drop_rate_pct)
                                .range(0.0..=100.0)
                                .speed(0.5)
                                .suffix(" %"),
                        )
                        .changed();
                    ui.end_row();
                    ui.label("Stragglers per FL round ≥ (0 = off)");
                    rules_changed |= ui
                        .add(egui::DragValue::new(&mut r.stragglers).range(0..=1000))
                        .changed();
                    ui.end_row();
                    rules_changed |= ui
                        .checkbox(&mut r.main_server_errors, "Main server errors")
                        .changed();
                    rules_changed |= ui
                        .checkbox(&mut r.nif_timeouts, "Worker NIF timeouts")
                        .changed();
                    ui.end_row();
                    rules_changed |= ui
                        .checkbox(&mut r.desktop_notifications, "Desktop notifications")
                        .changed();
                    ui.end_row();
                });
        });
    });
    if rules_changed {
        if let Some(ws) = &mut app.workspace {
            ws.file.alerts = app.monitor.rules.clone();
        }
        app.save_workspace();
    }
}

fn logs(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let names: Vec<String> = app.monitor.devices.iter().map(|d| d.name.clone()).collect();
    let device = app
        .ui
        .monitor
        .log_device
        .clone()
        .filter(|d| names.contains(d))
        .or_else(|| names.first().cloned());
    let Some(device) = device else { return };
    app.ui.monitor.log_device = Some(device.clone());
    let mut fetch = false;
    ui.horizontal(|ui| {
        egui::ComboBox::from_id_salt("log_dev")
            .selected_text(&device)
            .show_ui(ui, |ui| {
                for n in &names {
                    if ui.selectable_label(*n == device, n).clicked() {
                        app.ui.monitor.log_device = Some(n.clone());
                        fetch = true;
                    }
                }
            });
        ui.add(
            egui::DragValue::new(&mut app.ui.monitor.log_lines)
                .range(20..=5000)
                .suffix(" lines"),
        );
        fetch |= primary_button(ui, &format!("{} Fetch", nerl_theme::icons::TERMINAL)).clicked();
        ui.checkbox(&mut app.monitor.log_follow, "follow (every 3 s)");
        ui.label(
            RichText::new("./NerlnetRun.sh daemon logs – locally, or over SSH for remote devices")
                .size(11.0)
                .color(col.text_faint),
        );
    });
    if fetch || app.monitor.wants_log_refresh() {
        let d = app
            .monitor
            .devices
            .iter()
            .find(|d| d.name == device)
            .cloned();
        if let Some(d) = d {
            let is_local = app.local_ips.contains(&d.ip);
            let cfg = app
                .workspace
                .as_ref()
                .map(|w| w.device_ref(&d.name))
                .unwrap_or_default();
            let lines = app.ui.monitor.log_lines;
            let repo = app.repo.clone();
            app.monitor
                .fetch_logs(&d.name, &d.ip, is_local, &cfg, &repo, lines);
        }
    }
    match app.monitor.logs.get(&device) {
        Some(buf) => super::console::show(
            ui,
            "daemon_log",
            buf,
            &mut app.ui.monitor.log_filter,
            &mut app.ui.monitor.log_errors_only,
            280.0,
        ),
        None => {
            ui.label(RichText::new("Press Fetch to read the daemon log.").color(col.text_faint));
        }
    }
}

fn controls(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    ui.columns(2, |cols| {
        card(&mut cols[0], Some("Daemon"), |ui| {
            ui.label(RichText::new("Local devices use ./NerlnetRun.sh daemon …; remote devices the same over SSH (Cluster page → SSH settings).").size(11.5).color(col.text_weak));
            let devices = app.monitor.devices.clone();
            egui::Grid::new("daemon_grid").num_columns(2).spacing([10.0, 6.0]).show(ui, |ui| {
                for d in devices {
                    let is_local = app.local_ips.contains(&d.ip);
                    let cfg = app.workspace.as_ref().map(|w| w.device_ref(&d.name)).unwrap_or_default();
                    let reachable = is_local || cfg.mode == LaunchMode::Ssh;
                    ui.horizontal(|ui| {
                        super::widgets::status_dot(ui, health_color(d.health), false);
                        ui.label(RichText::new(&d.name).strong());
                        ui.label(RichText::new(if is_local { "local" } else if cfg.mode == LaunchMode::Ssh { "ssh" } else { "manual" }).size(11.0).color(col.text_faint));
                    });
                    ui.add_enabled_ui(reachable, |ui| {
                        ui.horizontal(|ui| {
                            for action in [daemon::Action::Status, daemon::Action::Start, daemon::Action::Restart, daemon::Action::Stop] {
                                if ui.button(action.label()).clicked() {
                                    if action == daemon::Action::Status {
                                        run_daemon(app, &d.name, action);
                                    } else {
                                        app.ui.monitor.confirm = Some(Pending::Daemon { device: d.name.clone(), action });
                                    }
                                }
                            }
                        });
                    });
                    ui.end_row();
                }
            });
        });
        card(&mut cols[1], Some("Cluster"), |ui| {
            if ui.button(format!("{} Reset cluster", nerl_theme::icons::ARROWS_SPLIT)).on_hover_text("POST /reset to every initiator (Nerlnet returns to waiting for configs)").clicked() {
                app.ui.monitor.confirm = Some(Pending::ResetCluster);
            }
            let paused = app.runs.run.as_ref().is_some_and(|r| r.state == crate::run::RunState::Paused);
            ui.add_enabled_ui(paused, |ui| {
                if ui.button(format!("{} Collect statistics", nerl_theme::icons::HEARTBEAT)).on_hover_text("Ask the main server for communication statistics (between phases of a step-mode run)").clicked() {
                    if let Err(e) = app.runs.request_statistics() {
                        app.toasts.warn(e);
                    }
                }
            });
            if !paused {
                ui.label(RichText::new("Statistics can be collected between phases of a step-mode run.").size(11.0).color(col.text_faint));
            }
            ui.add_enabled_ui(app.runs.is_busy(), |ui| {
                if ui.button(format!("{} Stop the run", nerl_theme::icons::STOP)).on_hover_text("Cancels the running experiment (the ApiServer stops waiting; restart Nerlnet afterwards)").clicked() {
                    app.runs.cancel();
                }
            });
        });
    });
}

pub fn run_daemon(app: &mut NerlWorldApp, device: &str, action: daemon::Action) {
    let Some(d) = app
        .monitor
        .devices
        .iter()
        .find(|d| d.name == device)
        .cloned()
    else {
        return;
    };
    let is_local = app.local_ips.contains(&d.ip);
    let cfg = app
        .workspace
        .as_ref()
        .map(|w| w.device_ref(device))
        .unwrap_or_default();
    let cmd = if is_local {
        daemon::local(&app.repo, action)
    } else {
        daemon::remote(&d.ip, &cfg, action)
    };
    let label = format!("{device}: daemon {}", action.label());
    app.monitor.event(
        "control",
        device,
        format!("daemon {} requested", action.label()),
        Level::Info,
    );
    app.control_tasks
        .push(Task::spawn(app.waker.clone(), move || {
            let r = crate::monitor::run_command(&cmd, Duration::from_secs(120));
            // `daemon status` exits 3 when Nerlnet is stopped: that is an answer, not a failure.
            let r = match (action, r) {
                (daemon::Action::Status, Err(e))
                    if e.starts_with(&format!("exit {}", daemon::STATUS_STOPPED)) =>
                {
                    Ok("stopped".to_string())
                }
                (_, r) => r,
            };
            (label, r)
        }));
}

fn reset_cluster(app: &mut NerlWorldApp) {
    let ips: Vec<(String, String)> = app
        .monitor
        .devices
        .iter()
        .map(|d| (d.name.clone(), d.ip.clone()))
        .collect();
    app.monitor
        .event("control", "", "cluster reset requested", Level::Warn);
    app.control_tasks
        .push(Task::spawn(app.waker.clone(), move || {
            let mut ok = Vec::new();
            let mut errs = Vec::new();
            for (name, ip) in ips {
                match probe::reset_device(&ip, Duration::from_secs(5)) {
                    Ok(m) => ok.push(format!("{name}: {m}")),
                    Err(e) => errs.push(format!("{name}: {e}")),
                }
            }
            let r = if errs.is_empty() {
                Ok(ok.join("; "))
            } else {
                Err(errs.join("; "))
            };
            ("Reset cluster".to_string(), r)
        }));
}

/// `POST /reset` on one device (background).
pub fn reset_device(app: &mut NerlWorldApp, device: &str) {
    let Some(ip) = app
        .monitor
        .devices
        .iter()
        .find(|d| d.name == device)
        .map(|d| d.ip.clone())
    else {
        return;
    };
    app.monitor
        .event("control", device, "reset requested", Level::Warn);
    let label = format!("Reset {device}");
    app.control_tasks
        .push(Task::spawn(app.waker.clone(), move || {
            (label, probe::reset_device(&ip, Duration::from_secs(5)))
        }));
}

pub fn confirm_dialog(app: &mut NerlWorldApp, ctx: &egui::Context) {
    let Some(pending) = app.ui.monitor.confirm.clone() else {
        return;
    };
    let (title, body) = match &pending {
        Pending::Daemon { device, action } => (
            format!("{} Nerlnet on {device}?", action.label()),
            "Running experiments on this device are interrupted.".to_string(),
        ),
        Pending::ResetCluster => (
            "Reset the whole cluster?".to_string(),
            "Every device drops its experiment state and waits for new configs.".to_string(),
        ),
        Pending::ResetDevice(d) => (
            format!("Reset Nerlnet on {d}?"),
            "The device drops its experiment state and waits for new configs.".to_string(),
        ),
    };
    let mut decision: Option<bool> = None;
    egui::Modal::new(egui::Id::unique("nerlworld_confirm")).show(ctx, |ui| {
        ui.set_width(380.0);
        ui.label(RichText::new(title).size(16.0).strong());
        ui.label(body);
        ui.add_space(8.0);
        ui.horizontal(|ui| {
            if primary_button(ui, "Confirm").clicked() {
                decision = Some(true);
            }
            if ui.button("Cancel").clicked() {
                decision = Some(false);
            }
        });
    });
    if let Some(yes) = decision {
        app.ui.monitor.confirm = None;
        if yes {
            match pending {
                Pending::Daemon { device, action } => run_daemon(app, &device, action),
                Pending::ResetCluster => reset_cluster(app),
                Pending::ResetDevice(d) => reset_device(app, &d),
            }
        }
    }
}

#[cfg(test)]
mod layout_tests {
    use super::*;

    /// Neighbouring capsules of the live map never overlap: a column always
    /// holds the narrowest capsule plus a gap, and a dense map scrolls.
    #[test]
    fn live_map_columns_fit_their_capsules() {
        const { assert!(MAP_MIN_NODE + 12.0 <= MAP_MIN_COL) };
        for cols in [1usize, 3, 10, 30] {
            let width = 700f32.max(cols as f32 * MAP_MIN_COL);
            let sub_w = width / cols as f32;
            let node = (sub_w - 14.0).clamp(MAP_MIN_NODE, 190.0);
            assert!(
                node < sub_w,
                "{cols} columns: node {node} >= column {sub_w}"
            );
        }
    }
}
