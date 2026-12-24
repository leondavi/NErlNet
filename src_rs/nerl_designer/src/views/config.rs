//! Configuration page: every field of the distributed config, laid out as a
//! responsive grid of glass cards (cluster settings, servers, devices, routers,
//! sources, clients, workers, models, collaborations) with compact editable
//! rows, friendly labels, per-row validation and a sticky section index.

use super::cluster::inspector::short;
use super::source_form;
use crate::state::{ModelTarget, Selection, State, View};
use crate::widgets::{self, code_combo, field_label, text_field};
use egui::{Color32, RichText, Ui};
use nerl_model::validate::{is_placeholder_ip, valid_ipv4, valid_name, valid_port};
use nerl_model::{defs, labels, Client, Collaboration, DcWorker, Device, DistributedConfig, Loc, Router, Severity, Source, Worker};
use nerl_theme::{icons, palette, widgets as tw, Role};
use std::collections::HashMap;

/// Draws one of the top settings cards.
type SettingsCard = dyn Fn(&mut Ui, &mut DistributedConfig);

/// Sections of the page (also the jump index).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Section {
    Settings,
    Devices,
    Routers,
    Sources,
    Clients,
    Workers,
    Models,
    Collaborations,
    Json,
}

impl Section {
    const ALL: [Section; 9] = [
        Section::Settings,
        Section::Devices,
        Section::Routers,
        Section::Sources,
        Section::Clients,
        Section::Workers,
        Section::Models,
        Section::Collaborations,
        Section::Json,
    ];

    fn title(self) -> &'static str {
        match self {
            Section::Settings => "Cluster",
            Section::Devices => "Devices",
            Section::Routers => "Routers",
            Section::Sources => "Sources",
            Section::Clients => "Clients",
            Section::Workers => "Workers",
            Section::Models => "Models",
            Section::Collaborations => "Collaborations",
            Section::Json => "JSON",
        }
    }

    fn icon(self) -> &'static str {
        match self {
            Section::Settings => icons::SLIDERS_HORIZONTAL,
            Section::Devices => Role::Device.icon(),
            Section::Routers => Role::Router.icon(),
            Section::Sources => Role::Source.icon(),
            Section::Clients => Role::Client.icon(),
            Section::Workers => Role::Worker.icon(),
            Section::Models => icons::KEY,
            Section::Collaborations => icons::HANDSHAKE,
            Section::Json => icons::BRACKETS_CURLY,
        }
    }

    fn color(self) -> Color32 {
        match self {
            Section::Settings => palette::CYAN,
            Section::Devices => Role::Device.color(),
            Section::Routers => Role::Router.color(),
            Section::Sources => Role::Source.color(),
            Section::Clients => Role::Client.color(),
            Section::Workers => Role::Worker.color(),
            Section::Models => palette::CRIMSON_GLOW,
            Section::Collaborations => palette::VIOLET,
            Section::Json => palette::INFO,
        }
    }
}

#[derive(Default)]
pub struct ConfigView {
    filter: String,
    /// (original name, edit buffer) of the name field being edited.
    rename: Option<(String, String)>,
    jump: Option<Section>,
}

/// Highest severity + messages per element.
#[derive(Default)]
struct Problems {
    by_name: HashMap<String, (Severity, Vec<String>)>,
    by_device: HashMap<usize, (Severity, Vec<String>)>,
}

impl Problems {
    fn collect(st: &mut State) -> Problems {
        let mut p = Problems::default();
        for i in st.issues().iter().filter(|i| i.severity != Severity::Info) {
            let slot = match &i.loc {
                Loc::Entity(n) | Loc::Worker(n) => Some(p.by_name.entry(n.clone()).or_insert((Severity::Info, Vec::new()))),
                Loc::Device(d) => Some(p.by_device.entry(*d).or_insert((Severity::Info, Vec::new()))),
                _ => None,
            };
            if let Some((sev, msgs)) = slot {
                *sev = (*sev).min(i.severity);
                msgs.push(i.message.clone());
            }
        }
        p
    }
}

fn severity_stroke(p: Option<&(Severity, Vec<String>)>, c: &nerl_theme::Colors) -> egui::Stroke {
    match p.map(|x| x.0) {
        Some(Severity::Error) => egui::Stroke::new(1.4, palette::ERROR),
        Some(Severity::Warning) => egui::Stroke::new(1.2, palette::WARNING),
        _ => egui::Stroke::new(1.0, c.hairline),
    }
}

/// A compact editable row with a validation-coloured border and tooltip.
fn row<R>(ui: &mut Ui, problems: Option<&(Severity, Vec<String>)>, add: impl FnOnce(&mut Ui) -> R) -> R {
    let c = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui));
    let r = egui::Frame::new()
        .fill(c.glass)
        .stroke(severity_stroke(problems, &c))
        .corner_radius(10)
        .inner_margin(egui::Margin::symmetric(10, 6))
        .show(ui, |ui| {
            ui.set_width(ui.available_width());
            add(ui)
        });
    if let Some((_, msgs)) = problems {
        r.response.on_hover_text(msgs.join("\n"));
    }
    ui.add_space(4.0);
    r.inner
}

/// A coloured chip; returns `true` when clicked.
fn chip(ui: &mut Ui, text: &str, color: Color32) -> bool {
    // the label reaches 4.5:1 in both themes (raw role colours are too light on white)
    let ink = palette::ink(nerl_theme::ThemeMode::of_ui(ui), color);
    ui.add(
        egui::Button::new(RichText::new(text).small().color(ink))
            .fill(palette::alpha(color, 26))
            .stroke(egui::Stroke::new(1.0, palette::alpha(color, 120)))
            .corner_radius(10),
    )
    .clicked()
}

fn small_label(ui: &mut Ui, key: &str) {
    ui.label(RichText::new(labels::title(key)).small().weak()).on_hover_text(labels::tooltip(key));
}

impl ConfigView {
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        let c = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui));
        if st.project.dc.is_none() {
            super::page(ui, "config-empty", |ui| {
                tw::page_header(ui, "Configuration", "No distributed config in this project yet");
                ui.label("Create a default single-machine cluster, then refine it here or on the Cluster canvas.");
                if tw::primary_button(ui, &format!("{} Create a distributed config", icons::PLUS)).clicked() {
                    st.project.dc = Some(DistributedConfig::new_default());
                }
            });
            return;
        }
        // sticky header: title, filter and section index
        egui::Panel::top("config-index").frame(egui::Frame::new().fill(c.panel).inner_margin(egui::Margin::symmetric(24, 10))).show(
            ui,
            |ui| {
                ui.horizontal(|ui| {
                    // the same header as the other pages (crimson bar, title, subtitle)
                    ui.vertical(|ui| tw::page_header(ui, "Configuration", "Every field of the distributed config"));
                    ui.add_space(12.0);
                    ui.add(
                        egui::TextEdit::singleline(&mut self.filter)
                            .hint_text(format!("{} Filter by name…", icons::MAGNIFYING_GLASS))
                            .desired_width(200.0),
                    );
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        ui.add(egui::TextEdit::singleline(&mut st.project.dc_file).desired_width(220.0))
                            .on_hover_text("File name of the distributed config");
                        ui.label(RichText::new("File").small().weak());
                    });
                });
                // section index on its own line, wrapping on narrow windows
                ui.horizontal_wrapped(|ui| {
                    let mode = nerl_theme::ThemeMode::of_ui(ui);
                    for s in Section::ALL {
                        // each section's colour, made readable for the theme
                        let col = palette::ink(mode, s.color());
                        if ui.add(egui::Button::new(RichText::new(format!("{} {}", s.icon(), s.title())).color(col)).frame(false)).clicked()
                        {
                            self.jump = Some(s);
                        }
                    }
                });
            },
        );
        let problems = Problems::collect(st);
        let width = ui.available_width();
        let cols = if width > 1500.0 {
            3
        } else if width > 980.0 {
            2
        } else {
            1
        };
        super::page(ui, "config", |ui| {
            self.anchor(ui, Section::Settings);
            // the two settings cards are compact: keep them on one row when they fit
            self.settings_row(ui, st, if width > 980.0 { 2 } else { 1 });
            let reveal = std::mem::take(&mut st.reveal_advanced_settings);
            if reveal {
                ui.scroll_to_cursor(Some(egui::Align::TOP));
            }
            if let Some(dc) = st.project.dc.as_mut() {
                let focus = st.reveal_settings_group.take();
                tw::card_full(ui, None, |ui| super::advanced_settings::collapsible_focus(ui, "config", &mut dc.settings, reveal, focus));
            }
            ui.add_space(12.0);
            let sections = [
                Section::Devices,
                Section::Routers,
                Section::Sources,
                Section::Clients,
                Section::Workers,
                Section::Models,
                Section::Collaborations,
            ];
            for chunk in sections.chunks(cols) {
                ui.columns(cols, |colz| {
                    for (i, s) in chunk.iter().enumerate() {
                        self.anchor(&mut colz[i], *s);
                        self.section(&mut colz[i], st, *s, &problems);
                    }
                });
                ui.add_space(12.0);
            }
            self.anchor(ui, Section::Json);
            tw::card(ui, Some("JSON preview"), |ui| {
                let text = st.project.dc.as_ref().map(|d| d.to_json_string(st.settings.documentation)).unwrap_or_default();
                super::json_preview::show(ui, "dc-json", &text, 380.0);
            });
            let extras = st.project.dc.as_ref().map(|d| d.extras.clone()).unwrap_or_default();
            if !extras.is_empty() {
                ui.add_space(12.0);
                tw::card(ui, Some("Other keys (kept as they are)"), |ui| {
                    for (k, v) in &extras {
                        ui.horizontal(|ui| {
                            ui.monospace(k);
                            ui.label(RichText::new(v.to_string()).monospace().weak());
                        });
                    }
                });
            }
        });
    }

    /// Scroll here when the section was picked in the index.
    fn anchor(&mut self, ui: &mut Ui, s: Section) {
        if self.jump == Some(s) {
            ui.scroll_to_cursor(Some(egui::Align::TOP));
            self.jump = None;
        }
    }

    fn shown(&self, name: &str) -> bool {
        self.filter.is_empty() || name.to_lowercase().contains(&self.filter.to_lowercase())
    }

    fn settings_row(&mut self, ui: &mut Ui, st: &mut State, cols: usize) {
        let dc = st.project.dc.as_mut().expect("dc");
        let cards: [&SettingsCard; 2] = [
            &|ui, dc| {
                header(ui, Section::Settings.icon(), Section::Settings.color(), "Cluster settings", None);
                widgets::form_grid(ui, "cs", |ui| {
                    field_label(ui, "settings.frequency");
                    widgets::checked_field(
                        ui,
                        &mut dc.settings.frequency,
                        120.0,
                        widgets::positive_int,
                        &widgets::example("settings.frequency"),
                    );
                    ui.end_row();
                    field_label(ui, "settings.batchSize");
                    widgets::checked_field(
                        ui,
                        &mut dc.settings.batch_size,
                        120.0,
                        widgets::positive_int,
                        &widgets::example("settings.batchSize"),
                    );
                    ui.end_row();
                });
                ui.label(RichText::new("Defaults for every source and worker; sources can override the sending rate.").small().weak());
            },
            &|ui, dc| {
                header(ui, Role::MainServer.icon(), Role::MainServer.color(), "Main Server", None);
                server_form(ui, "ms", &mut dc.main_server);
                ui.label(RichText::new(labels::field("mainServer").help).small().weak());
                ui.add_space(6.0);
                egui::Frame::new()
                    .fill(palette::alpha(Role::ApiServer.color(), 14))
                    .stroke(egui::Stroke::new(1.0, palette::alpha(Role::ApiServer.color(), 90)))
                    .corner_radius(8)
                    .inner_margin(8)
                    .show(ui, |ui| {
                        ui.label(
                            RichText::new(format!("{} {}", Role::ApiServer.icon(), labels::title("apiServer")))
                                .strong()
                                .color(Role::ApiServer.color()),
                        );
                        ui.label(RichText::new(super::cluster::inspector::API_EXPLANATION).small().weak());
                        widgets::form_grid(ui, "api", |ui| {
                            field_label(ui, "api.port");
                            let ok = valid_port(&dc.api_endpoint().port);
                            text_field(ui, &mut dc.api_endpoint_mut().port, 100.0, ok, "8082");
                            ui.end_row();
                            field_label(ui, "api.args");
                            ui.add(egui::TextEdit::singleline(&mut dc.api_endpoint_mut().args).desired_width(180.0).hint_text("optional"));
                            ui.end_row();
                        });
                        super::cluster::inspector::api_split_notice(ui, dc);
                    });
            },
        ];
        let per_row = cols.max(1);
        for chunk in cards.chunks(per_row) {
            ui.columns(per_row, |colz| {
                for (i, f) in chunk.iter().enumerate() {
                    tw::card_full(&mut colz[i], None, |ui| f(ui, dc));
                }
            });
            ui.add_space(12.0);
        }
    }

    fn section(&mut self, ui: &mut Ui, st: &mut State, s: Section, problems: &Problems) {
        tw::card_full(ui, None, |ui| {
            let dc = st.project.dc.as_ref().expect("dc");
            let count = match s {
                Section::Devices => dc.devices.len(),
                Section::Routers => dc.routers.len(),
                Section::Sources => dc.sources.len(),
                Section::Clients => dc.clients.len(),
                Section::Workers => dc.workers.len(),
                Section::Models => dc.models().len(),
                Section::Collaborations => dc.collaborations.len(),
                _ => 0,
            };
            let add = header(ui, s.icon(), s.color(), s.title(), Some(count)) && s != Section::Models;
            if add {
                add_entity(st, s);
            }
            if count == 0 && s != Section::Models {
                ui.add_space(4.0);
                ui.label(RichText::new(empty_hint(s)).weak());
                if tw::primary_button(ui, &format!("{} Add {}", icons::PLUS, s.title().trim_end_matches('s').to_lowercase())).clicked() {
                    add_entity(st, s);
                }
                return;
            }
            match s {
                Section::Devices => self.devices(ui, st, problems),
                Section::Routers => self.routers(ui, st, problems),
                Section::Sources => self.sources(ui, st, problems),
                Section::Clients => self.clients(ui, st, problems),
                Section::Workers => self.workers(ui, st, problems),
                Section::Models => models(ui, st),
                Section::Collaborations => collaborations(ui, st),
                _ => {}
            }
        });
    }

    /// Name field that renames everywhere when editing ends.
    fn name_cell(&mut self, ui: &mut Ui, st: &mut State, current: &str, device: Option<usize>) {
        let buf = match &mut self.rename {
            Some((orig, b)) if orig == current => b,
            _ => {
                self.rename = Some((current.to_string(), current.to_string()));
                &mut self.rename.as_mut().expect("set").1
            }
        };
        let ok = valid_name(buf);
        let r = text_field(ui, buf, 110.0, ok, "name").on_hover_text(labels::tooltip("name"));
        let new = buf.clone();
        if r.lost_focus() && new != current {
            let dc = st.project.dc.as_ref().expect("dc");
            let taken = match device {
                Some(_) => dc.devices.iter().any(|d| d.name == new),
                None => dc.all_names().contains(&new) || defs::RESERVED_NAMES.contains(&new.as_str()),
            };
            if !ok || taken {
                st.toasts.error(format!("'{new}' is {}", if taken { "already used" } else { "not a valid name" }));
            } else if let Some(i) = device {
                if let Some(dc) = st.project.dc.as_mut() {
                    dc.devices[i].name = new;
                }
            } else {
                st.rename(current, &new);
            }
            self.rename = None;
        }
    }

    fn devices(&mut self, ui: &mut Ui, st: &mut State, problems: &Problems) {
        let n = st.project.dc.as_ref().map(|d| d.devices.len()).unwrap_or(0);
        let mut delete = None;
        for i in 0..n {
            let d = st.project.dc.as_ref().expect("dc").devices[i].clone();
            if !self.shown(&d.name) && !d.entities.iter().any(|e| self.shown(e)) {
                continue;
            }
            row(ui, problems.by_device.get(&i), |ui| {
                ui.horizontal(|ui| {
                    ui.label(RichText::new(Role::Device.icon()).color(Role::Device.color()));
                    self.name_cell(ui, st, &d.name, Some(i));
                    let dc = st.project.dc.as_mut().expect("dc");
                    let ip = &mut dc.devices[i].ipv4;
                    let placeholder = is_placeholder_ip(ip);
                    let r = text_field(ui, ip, 120.0, valid_ipv4(ip) || placeholder, &widgets::example("ipv4"))
                        .on_hover_text(labels::tooltip("ipv4"));
                    if placeholder {
                        ui.painter().rect_stroke(
                            r.rect.expand(1.0),
                            7,
                            egui::Stroke::new(1.2, palette::WARNING),
                            egui::StrokeKind::Outside,
                        );
                        ui.label(RichText::new("placeholder").small().color(palette::WARNING))
                            .on_hover_text("Set the real address before deploying");
                    }
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if ui.small_button(icons::TRASH).on_hover_text("Delete device").clicked() {
                            delete = Some(i);
                        }
                    });
                });
                ui.horizontal_wrapped(|ui| {
                    small_label(ui, "entities");
                    let dc = st.project.dc.as_ref().expect("dc");
                    let mut select = None;
                    for e in &d.entities {
                        let k = dc.entity_kind(e);
                        let (icon, col) = k
                            .map(|k| (super::cluster::model_kind_icon(k), super::cluster::model_kind_color(k)))
                            .unwrap_or((icons::QUESTION, palette::ERROR));
                        // the API endpoint is part of the main server's chip (flagged when a file splits them)
                        let text = if e == defs::API_SERVER {
                            if !dc.api_split() {
                                continue;
                            }
                            format!("{} API of the main server", icons::WARNING)
                        } else if e == defs::MAIN_SERVER && dc.api_device() == Some(i) {
                            format!("{icon} {e} + API")
                        } else {
                            format!("{icon} {e}")
                        };
                        let col = if e == defs::API_SERVER { palette::WARNING } else { col };
                        if chip(ui, &text, col) {
                            select = Some(if e == defs::API_SERVER { defs::MAIN_SERVER.to_string() } else { e.clone() });
                        }
                    }
                    let unplaced: Vec<String> = dc.node_names().into_iter().filter(|e| dc.device_of(e).is_none()).collect();
                    let mut place = None;
                    egui::ComboBox::from_id_salt(("place", i)).selected_text(format!("{} place", icons::PLUS)).width(90.0).show_ui(
                        ui,
                        |ui| {
                            for e in &unplaced {
                                if ui.selectable_label(false, e).clicked() {
                                    place = Some(e.clone());
                                }
                            }
                            if unplaced.is_empty() {
                                ui.weak("every entity is placed");
                            }
                        },
                    );
                    if let Some(e) = select {
                        st.selection = Selection::Entity(e);
                        st.view = View::Cluster;
                    }
                    if let Some(e) = place {
                        if let Some(dc) = st.project.dc.as_mut() {
                            dc.assign_entity(&e, i);
                        }
                    }
                });
            });
        }
        if let Some(i) = delete {
            if let Some(dc) = st.project.dc.as_mut() {
                dc.devices.remove(i);
            }
        }
    }

    fn placement(ui: &mut Ui, st: &mut State, name: &str) {
        let dc = st.project.dc.as_mut().expect("dc");
        let cur = dc.device_of(name);
        let mut choice = cur;
        egui::ComboBox::from_id_salt(("dev", name))
            .selected_text(
                cur.map(|i| format!("{} {}", Role::Device.icon(), dc.devices[i].name))
                    .unwrap_or_else(|| format!("{} unplaced", icons::WARNING)),
            )
            .width(110.0)
            .show_ui(ui, |ui| {
                for (i, d) in dc.devices.iter().enumerate() {
                    ui.selectable_value(&mut choice, Some(i), format!("{} ({})", d.name, d.ipv4));
                }
                ui.selectable_value(&mut choice, None, "unplaced");
            })
            .response
            .on_hover_text("Device that runs this entity");
        if choice != cur {
            match choice {
                Some(i) => dc.assign_entity(name, i),
                None => dc.unassign_entity(name),
            }
        }
    }

    fn routers(&mut self, ui: &mut Ui, st: &mut State, problems: &Problems) {
        let names: Vec<String> = st.project.dc.as_ref().expect("dc").routers.iter().map(|r| r.name.clone()).collect();
        let mut delete = None;
        let visible: Vec<String> = names.iter().filter(|n| self.shown(n)).cloned().collect();
        for name in &visible {
            row(ui, problems.by_name.get(name), |ui| {
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new(Role::Router.icon()).color(Role::Router.color()));
                    self.name_cell(ui, st, name, None);
                    let dc = st.project.dc.as_mut().expect("dc");
                    if let Some(r) = dc.routers.iter_mut().find(|r| &r.name == name) {
                        small_label(ui, "port");
                        let ok = valid_port(&r.port);
                        text_field(ui, &mut r.port, 64.0, ok, "port");
                        code_combo(ui, ("rp", name), "router.policy", defs::ROUTER_POLICIES, &mut r.policy);
                        let mut fo = nerl_model::routing::router_failover(r);
                        if ui
                            .checkbox(&mut fo, nerl_model::labels::title("router.failover"))
                            .on_hover_text(nerl_model::labels::tooltip("router.failover"))
                            .changed()
                        {
                            nerl_model::routing::set_router_failover(r, fo);
                        }
                    }
                    Self::placement(ui, st, name);
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if ui.small_button(icons::TRASH).on_hover_text("Delete router").clicked() {
                            delete = Some(name.clone());
                        }
                    });
                });
            });
        }
        if let Some(n) = delete {
            st.project.remove_entity(&n);
        }
    }

    fn sources(&mut self, ui: &mut Ui, st: &mut State, problems: &Problems) {
        let names: Vec<String> = st.project.dc.as_ref().expect("dc").sources.iter().map(|r| r.name.clone()).collect();
        let mut delete = None;
        let visible: Vec<String> = names.iter().filter(|n| self.shown(n)).cloned().collect();
        for name in &visible {
            row(ui, problems.by_name.get(name), |ui| {
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new(Role::Source.icon()).color(Role::Source.color()));
                    self.name_cell(ui, st, name, None);
                    let dc = st.project.dc.as_mut().expect("dc");
                    if let Some(s) = dc.sources.iter_mut().find(|r| &r.name == name) {
                        small_label(ui, "port");
                        let ok = valid_port(&s.port);
                        text_field(ui, &mut s.port, 64.0, ok, "port");
                    }
                    Self::placement(ui, st, name);
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if ui.small_button(icons::TRASH).on_hover_text("Delete source").clicked() {
                            delete = Some(name.clone());
                        }
                    });
                });
                let dc = st.project.dc.as_mut().expect("dc");
                if let Some(s) = dc.sources.iter_mut().find(|r| &r.name == name) {
                    ui.horizontal_wrapped(|ui| {
                        code_combo(ui, ("st", name), "source.type", defs::SOURCE_TYPES, &mut s.source_type);
                        code_combo(ui, ("sp", name), "source.policy", defs::SOURCE_POLICIES, &mut s.policy);
                    });
                    ui.horizontal(|ui| {
                        small_label(ui, "source.frequency");
                        widgets::checked_field(ui, &mut s.frequency, 56.0, widgets::positive_int, "100");
                        ui.add_space(8.0);
                        small_label(ui, "source.epochs");
                        widgets::checked_field(ui, &mut s.epochs, 40.0, widgets::positive_int, "1");
                    });
                    let sensor = s.source_type == defs::SOURCE_TYPE_SENSOR;
                    if sensor || !s.args.is_empty() {
                        egui::CollapsingHeader::new(
                            RichText::new(format!("{} {}", icons::BROADCAST, labels::title("source.args"))).small(),
                        )
                        .id_salt(("args", name))
                        .default_open(sensor && s.args.is_empty())
                        .show(ui, |ui| {
                            source_form::args_form(ui, &format!("cfg-args-{name}"), &mut s.args, sensor);
                        });
                    }
                }
            });
        }
        if let Some(n) = delete {
            st.project.remove_entity(&n);
        }
    }

    fn clients(&mut self, ui: &mut Ui, st: &mut State, problems: &Problems) {
        let names: Vec<String> = st.project.dc.as_ref().expect("dc").clients.iter().map(|r| r.name.clone()).collect();
        let mut delete = None;
        let visible: Vec<String> = names.iter().filter(|n| self.shown(n)).cloned().collect();
        for name in &visible {
            row(ui, problems.by_name.get(name), |ui| {
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new(Role::Client.icon()).color(Role::Client.color()));
                    self.name_cell(ui, st, name, None);
                    let dc = st.project.dc.as_mut().expect("dc");
                    if let Some(cl) = dc.clients.iter_mut().find(|r| &r.name == name) {
                        small_label(ui, "port");
                        let ok = valid_port(&cl.port);
                        text_field(ui, &mut cl.port, 64.0, ok, "port");
                    }
                    Self::placement(ui, st, name);
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if ui.small_button(icons::TRASH).on_hover_text("Delete client").clicked() {
                            delete = Some(name.clone());
                        }
                    });
                });
                ui.horizontal_wrapped(|ui| {
                    small_label(ui, "workers");
                    let dc = st.project.dc.as_ref().expect("dc");
                    let ci = dc.clients.iter().position(|c| &c.name == name).expect("client");
                    let hosted = dc.clients[ci].workers.clone();
                    let mut open = None;
                    for w in &hosted {
                        let (_, col) = super::cluster::model_worker_role(dc, w);
                        if chip(ui, &format!("{} {w}", icons::BRAIN), col) {
                            open = Some(w.clone());
                        }
                    }
                    let others: Vec<String> = dc.workers.iter().map(|w| w.name.clone()).filter(|w| !hosted.contains(w)).collect();
                    let mut host = None;
                    egui::ComboBox::from_id_salt(("host", name)).selected_text(format!("{} host", icons::PLUS)).width(80.0).show_ui(
                        ui,
                        |ui| {
                            for w in &others {
                                if ui.selectable_label(false, w).clicked() {
                                    host = Some(w.clone());
                                }
                            }
                            if others.is_empty() {
                                ui.weak("no other workers");
                            }
                        },
                    );
                    if let Some(w) = open {
                        st.model_target = Some(ModelTarget::Dc(w));
                        st.view = View::Workers;
                    }
                    if let Some(w) = host {
                        if let Some(dc) = st.project.dc.as_mut() {
                            dc.assign_worker(&w, ci);
                        }
                    }
                });
            });
        }
        if let Some(n) = delete {
            st.project.remove_entity(&n);
        }
    }

    fn workers(&mut self, ui: &mut Ui, st: &mut State, problems: &Problems) {
        let names: Vec<String> = st.project.dc.as_ref().expect("dc").workers.iter().map(|w| w.name.clone()).collect();
        let mut delete = None;
        let visible: Vec<String> = names.iter().filter(|n| self.shown(n)).cloned().collect();
        for name in &visible {
            row(ui, problems.by_name.get(name), |ui| {
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new(Role::Worker.icon()).color(Role::Worker.color()));
                    self.name_cell(ui, st, name, None);
                    let dc = st.project.dc.as_mut().expect("dc");
                    let cur = dc.owner_client(name);
                    let mut choice = cur;
                    egui::ComboBox::from_id_salt(("owner", name))
                        .selected_text(
                            cur.map(|i| format!("{} {}", Role::Client.icon(), dc.clients[i].name))
                                .unwrap_or_else(|| format!("{} no client", icons::WARNING)),
                        )
                        .width(100.0)
                        .show_ui(ui, |ui| {
                            for (i, cl) in dc.clients.iter().enumerate() {
                                ui.selectable_value(&mut choice, Some(i), &cl.name);
                            }
                        })
                        .response
                        .on_hover_text("Client that runs this worker");
                    if let (Some(i), true) = (choice, choice != cur) {
                        dc.assign_worker(name, i);
                    }
                    let w = &dc.workers[dc.worker_index(name).expect("worker")];
                    let (backend, col) = if w.model.is_torch() {
                        ("libtorch", palette::CRIMSON_GLOW)
                    } else if w.model.is_onnx() {
                        ("ONNX", palette::CYAN)
                    } else {
                        ("legacy", palette::WARNING)
                    };
                    tw::badge(ui, backend, col);
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if ui.small_button(icons::TRASH).on_hover_text("Delete worker").clicked() {
                            delete = Some(name.clone());
                        }
                        if ui.small_button(icons::PENCIL_SIMPLE).on_hover_text("Edit model").clicked() {
                            st.model_target = Some(ModelTarget::Dc(name.clone()));
                            st.view = View::Workers;
                        }
                    });
                });
                let dc = st.project.dc.as_ref().expect("dc");
                let w = &dc.workers[dc.worker_index(name).expect("worker")];
                ui.add(
                    egui::Label::new(RichText::new(format!("{} · {}", short(&w.model.sha()), w.model.summary())).small().weak()).truncate(),
                )
                .on_hover_text(format!("{}: {}", labels::title("model_sha"), w.model.sha()));
            });
        }
        if let Some(n) = delete {
            if let Some(dc) = st.project.dc.as_mut() {
                dc.remove_worker(&n);
            }
        }
    }
}

/// Section header: role icon, title, count chip and an "+ Add" button.
/// Returns `true` when "+ Add" was clicked.
fn header(ui: &mut Ui, icon: &str, color: Color32, title: &str, count: Option<usize>) -> bool {
    let mut add = false;
    ui.horizontal(|ui| {
        ui.label(RichText::new(icon).size(18.0).color(color));
        ui.label(RichText::new(title).font(egui::FontId::new(15.0, nerl_theme::fonts::heading_family())));
        if let Some(n) = count {
            tw::badge(ui, &n.to_string(), color);
            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                if !matches!(title, "Models") && ui.small_button(format!("{} Add", icons::PLUS)).clicked() {
                    add = true;
                }
            });
        }
    });
    ui.add_space(6.0);
    add
}

fn server_form(ui: &mut Ui, id: &str, cfg: &mut nerl_model::ServerCfg) {
    widgets::form_grid(ui, id, |ui| {
        field_label(ui, "port");
        let ok = valid_port(&cfg.port);
        text_field(ui, &mut cfg.port, 100.0, ok, "8081");
        ui.end_row();
        field_label(ui, "server.args");
        ui.add(egui::TextEdit::singleline(&mut cfg.args).desired_width(180.0).hint_text("optional"));
        ui.end_row();
    });
}

fn empty_hint(s: Section) -> &'static str {
    match s {
        Section::Devices => "No devices yet. A device is a host (by IP) that runs the main server, routers, sources and clients.",
        Section::Routers => "No routers yet. Routers forward messages between entities; most clusters need one.",
        Section::Sources => "No sources yet. Sources stream data (CSV, synthetic or a live sensor) to workers.",
        Section::Clients => "No clients yet. A client hosts one or more workers on a device.",
        Section::Workers => "No workers yet. Workers train and predict with a libtorch or ONNX model.",
        Section::Collaborations => "No collaborations. Use the FL wizard on the Cluster page, or add one here.",
        _ => "",
    }
}

fn add_entity(st: &mut State, s: Section) {
    let Some(dc) = st.project.dc.as_mut() else { return };
    match s {
        Section::Devices => {
            let name = dc.next_free_name("device_");
            dc.devices.push(Device { name, ipv4: format!("192.168.1.{}", 10 + dc.devices.len()), ..Default::default() });
        }
        Section::Routers => {
            let name = dc.next_free_name("router_");
            let port = dc.next_free_port(8086);
            dc.routers.push(Router { name, port, policy: "0".into(), ..Default::default() });
        }
        Section::Sources => {
            let name = dc.next_free_name("source_");
            let port = dc.next_free_port(8085);
            let frequency = dc.settings.frequency.clone();
            dc.sources.push(Source {
                name,
                port,
                frequency,
                policy: "0".into(),
                epochs: "1".into(),
                source_type: "0".into(),
                ..Default::default()
            });
        }
        Section::Clients => {
            let name = dc.next_free_name("client_");
            let port = dc.next_free_port(8083);
            dc.clients.push(Client { name, port, ..Default::default() });
        }
        Section::Workers => {
            let name = dc.next_free_name("worker_");
            let model = dc.workers.first().map(|w| w.model.clone()).unwrap_or_else(Worker::new_torch_default);
            dc.workers.push(DcWorker { name, model, ..Default::default() });
        }
        Section::Collaborations => {
            let n = dc.collaborations.len() + 1;
            dc.collaborations.push(Collaboration::new(&format!("collab{n}"), "federated"));
            st.selection = Selection::Collab(n - 1);
            st.view = View::Cluster;
        }
        _ => {}
    }
}

fn models(ui: &mut Ui, st: &mut State) {
    let dc = st.project.dc.as_ref().expect("dc");
    let mut open = None;
    for (sha, idx) in dc.models() {
        let w = &dc.workers[idx[0]];
        row(ui, None, |ui| {
            ui.horizontal(|ui| {
                ui.label(RichText::new(short(&sha)).monospace()).on_hover_text(&sha);
                ui.label(RichText::new(idx.iter().map(|i| dc.workers[*i].name.clone()).collect::<Vec<_>>().join(", ")).small());
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.small_button(format!("{} Edit", icons::BRAIN)).clicked() {
                        open = Some(w.name.clone());
                    }
                });
            });
            ui.add(egui::Label::new(RichText::new(w.model.summary()).small().weak()).truncate());
        });
    }
    if !dc.unreferenced_models.is_empty() {
        ui.label(
            RichText::new(match dc.unreferenced_models.len() {
                1 => "1 model is not used by any worker; it is kept on save.".to_string(),
                n => format!("{n} models are not used by any worker; they are kept on save."),
            })
            .small()
            .color(palette::ink(nerl_theme::ThemeMode::of_ui(ui), palette::WARNING)),
        );
    }
    if let Some(w) = open {
        st.model_target = Some(ModelTarget::Dc(w));
        st.view = View::Workers;
    }
}

fn collaborations(ui: &mut Ui, st: &mut State) {
    let dc = st.project.dc.as_ref().expect("dc");
    let mut open = None;
    for (i, c) in dc.collaborations.iter().enumerate() {
        row(ui, None, |ui| {
            ui.horizontal(|ui| {
                tw::badge(ui, &labels::value("paradigm", &c.paradigm), super::cluster::collab_panel::paradigm_color(&c.paradigm));
                ui.label(RichText::new(&c.name).strong());
                ui.label(
                    RichText::new(format!(
                        "{} members · {}",
                        c.members().len(),
                        c.strategy.as_ref().map(|s| labels::value("strategy", &s.name)).unwrap_or_else(|| "—".into())
                    ))
                    .small()
                    .weak(),
                );
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.small_button("Open ›").clicked() {
                        open = Some(i);
                    }
                });
            });
        });
    }
    if let Some(i) = open {
        st.selection = Selection::Collab(i);
        st.view = View::Cluster;
    }
}
