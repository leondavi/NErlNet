//! Property editors for every cluster element. Used by the inspector panel of
//! the cluster canvas and by the Configuration page.

use super::model::{kind_color, kind_icon, worker_role};
use crate::scanner::{self, Scanner};
use crate::state::{ModelTarget, Selection, State, View};
use crate::views::source_form;
use crate::widgets::{self, checked_field, enum_combo, form_grid, row_label, text_field};
use egui::{RichText, Ui};
use nerl_model::validate::{valid_ipv4, valid_name, valid_port};
use nerl_model::{defs, display_name, DcWorker, DistributedConfig, EntityKind, ServerCfg, Worker};
use nerl_theme::{icons, palette, widgets as tw, Role};
use std::net::Ipv4Addr;

#[derive(Default)]
pub struct Inspector {
    /// (original name, edit buffer) of the name field being edited.
    name_edit: Option<(String, String)>,
    scanner: Option<Scanner>,
    cidr: String,
    /// A wide range waiting for confirmation: (cidr, hosts).
    confirm_scan: Option<(String, usize)>,
    /// This machine's LAN address, looked up once.
    local_ip: Option<Ipv4Addr>,
    new_link: String,
    links: super::link_props::LinkEditor,
    router: super::router_panel::RouterPanel,
}

/// What a name field renames.
enum NameTarget {
    Entity,
    Worker,
    Device(usize),
}

pub fn dc_mut(st: &mut State) -> Option<&mut DistributedConfig> {
    st.project.dc.as_mut()
}

/// Settings + special servers.
pub fn settings_editor(ui: &mut Ui, dc: &mut DistributedConfig) {
    settings_basic(ui, dc);
    ui.add_space(6.0);
    crate::views::advanced_settings::collapsible(ui, "inspector", &mut dc.settings, false);
}

fn settings_basic(ui: &mut Ui, dc: &mut DistributedConfig) {
    form_grid(ui, "settings", |ui| {
        crate::widgets::field_label(ui, "settings.frequency");
        checked_field(ui, &mut dc.settings.frequency, 120.0, widgets::positive_float, "e.g. 100");
        ui.end_row();
        crate::widgets::field_label(ui, "settings.batchSize");
        checked_field(ui, &mut dc.settings.batch_size, 120.0, widgets::positive_int, "e.g. 50");
        ui.end_row();
    });
    ui.add_space(6.0);
    ui.label(RichText::new(format!("{} Main Server (cluster controller)", Role::MainServer.icon())).strong());
    server_editor(ui, "main-server", &mut dc.main_server);
    api_endpoint_editor(ui, "settings", dc);
}

/// The main server's API endpoint: explanation, port and extra arguments.
pub fn api_endpoint_editor(ui: &mut Ui, id: &str, dc: &mut DistributedConfig) {
    ui.add_space(4.0);
    ui.label(RichText::new(format!("{} API endpoint", Role::ApiServer.icon())).strong().color(Role::ApiServer.color()));
    ui.label(RichText::new(API_EXPLANATION).small().weak());
    form_grid(ui, (id, "api"), |ui| {
        crate::widgets::field_label(ui, "api.port");
        checked_field(ui, &mut dc.api_endpoint_mut().port, 120.0, valid_port, "port");
        ui.end_row();
        crate::widgets::field_label(ui, "api.args");
        ui.add(
            egui::TextEdit::singleline(&mut dc.api_endpoint_mut().args).desired_width(ui.spacing().text_edit_width).hint_text("optional"),
        );
        ui.end_row();
    });
}

/// One line on what the API endpoint is.
pub const API_EXPLANATION: &str =
    "The Python ApiServer talks to the main server through this endpoint (its own process and port, on the main server's device).";

/// Warning and quick fix when a file put the API endpoint on another device
/// than the main server (or on none). Returns `true` when the fix was applied.
pub fn api_split_notice(ui: &mut Ui, dc: &mut DistributedConfig) -> bool {
    if !dc.api_split() {
        return false;
    }
    let main = dc.main_server_device().map(|i| dc.devices[i].name.clone()).unwrap_or_default();
    let text = match dc.api_device() {
        Some(i) => format!(
            "{} The API endpoint is on device {}, not with the main server on {main}. They are one unit.",
            icons::WARNING,
            dc.devices[i].name
        ),
        None => format!("{} The API endpoint is not placed on a device. It belongs with the main server on {main}.", icons::WARNING),
    };
    ui.label(RichText::new(text).small().color(palette::WARNING));
    if ui
        .button(format!("{} Move the API endpoint to {main}", icons::WRENCH))
        .on_hover_text("Place the API endpoint on the main server's device")
        .clicked()
    {
        return dc.colocate_api_with_main_server();
    }
    false
}

pub fn server_editor(ui: &mut Ui, id: &str, cfg: &mut ServerCfg) {
    form_grid(ui, (id, "srv"), |ui| {
        row_label(ui, "Port", "HTTP port (1-65535)");
        checked_field(ui, &mut cfg.port, 120.0, valid_port, "port");
        ui.end_row();
        row_label(ui, "Args", "Extra arguments");
        ui.add(egui::TextEdit::singleline(&mut cfg.args).desired_width(ui.spacing().text_edit_width).hint_text("optional"));
        ui.end_row();
    });
}

impl Inspector {
    /// The inspector for the current selection.
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        if st.project.dc.is_none() {
            ui.weak("No distributed config loaded.");
            if ui.button("Create a default cluster").clicked() {
                st.project.dc = Some(DistributedConfig::new_default());
            }
            return;
        }
        match st.selection.clone() {
            Selection::None => self.overview(ui, st),
            Selection::Settings => {
                tw::caption(ui, "Cluster settings");
                if let Some(dc) = dc_mut(st) {
                    settings_editor(ui, dc);
                }
            }
            Selection::Device(i) => self.device_panel(ui, st, i),
            Selection::Entity(e) => self.entity_panel(ui, st, &e),
            Selection::Worker(w) => self.worker_panel(ui, st, &w),
            Selection::Link(a, b) => self.link_panel(ui, st, &a, &b),
            Selection::Collab(i) => super::collab_panel::show(ui, st, i),
        }
    }

    fn overview(&mut self, ui: &mut Ui, st: &mut State) {
        tw::caption(ui, "Inspector");
        ui.label("Select a device, entity, worker chip, link or collaboration on the canvas to edit it.");
        ui.add_space(8.0);
        if ui.button("\u{E270} Cluster settings & main server").clicked() {
            st.selection = Selection::Settings;
        }
        ui.add_space(8.0);
        tw::caption(ui, "Tips");
        for t in [
            "Drag entities between device boxes to move them.",
            "Drag a worker chip onto another client to re-host it.",
            "Hold Shift and drag from one entity to another, or press L, to draw a router link.",
            "Scroll to zoom, drag the background to pan, F to fit.",
        ] {
            ui.label(RichText::new(format!("• {t}")).small());
        }
    }

    /// A name field that renames everywhere when editing finishes.
    fn name_row(&mut self, ui: &mut Ui, st: &mut State, current: &str, target: NameTarget) {
        row_label(ui, "Name", "Lower-case first letter, then letters, digits or _ (names become Erlang atoms)");
        let buf = match &mut self.name_edit {
            Some((orig, b)) if orig == current => b,
            _ => {
                self.name_edit = Some((current.to_string(), current.to_string()));
                &mut self.name_edit.as_mut().expect("set").1
            }
        };
        let valid = valid_name(buf);
        let r = text_field(ui, buf, 180.0, valid, "name");
        let new = buf.clone();
        if r.lost_focus() && new != current {
            let taken = match &target {
                NameTarget::Device(_) => st.project.dc.as_ref().is_some_and(|d| d.devices.iter().any(|x| x.name == new)),
                _ => st.project.dc.as_ref().is_some_and(|d| d.all_names().contains(&new)) || defs::RESERVED_NAMES.contains(&new.as_str()),
            };
            if !valid || taken {
                st.toasts.error(format!("'{new}' is {}", if taken { "already used" } else { "not a valid name" }));
                self.name_edit = None;
            } else {
                match target {
                    NameTarget::Device(i) => {
                        if let Some(dc) = dc_mut(st) {
                            let old = std::mem::replace(&mut dc.devices[i].name, new.clone());
                            st.layout.rename(
                                &crate::layout_store::LayoutStore::device_key(&old),
                                crate::layout_store::LayoutStore::device_key(&new),
                            );
                        }
                    }
                    NameTarget::Entity | NameTarget::Worker => st.rename(current, &new),
                }
                self.name_edit = None;
            }
        }
        ui.end_row();
    }

    pub fn device_panel(&mut self, ui: &mut Ui, st: &mut State, i: usize) {
        let Some(dc) = st.project.dc.as_ref() else { return };
        let Some(d) = dc.devices.get(i).cloned() else {
            st.selection = Selection::None;
            return;
        };
        ui.horizontal(|ui| {
            ui.label(RichText::new("\u{E562}").size(18.0));
            ui.label(RichText::new(format!("Device {}", d.name)).strong().size(16.0));
        });
        ui.add_space(4.0);
        form_grid(ui, ("dev", i), |ui| {
            self.name_row(ui, st, &d.name, NameTarget::Device(i));
            row_label(ui, "IPv4", "Address other devices reach this host at");
            let host = self.this_host();
            // the "This host" button wraps under the field in a narrow inspector
            ui.horizontal_wrapped(|ui| {
                if let Some(dc) = dc_mut(st) {
                    let ip = &mut dc.devices[i].ipv4;
                    let ok = valid_ipv4(ip);
                    text_field(ui, ip, ui.spacing().text_edit_width.min(140.0), ok, "e.g. 192.168.1.10");
                    let label = if host.is_loopback() { format!("This host ({host}, no network)") } else { format!("This host ({host})") };
                    if ui
                        .add_enabled(*ip != host.to_string(), egui::Button::new(format!("{} {label}", icons::DESKTOP)).small())
                        .on_hover_text("Use the address of the machine running NerlDesigner")
                        .clicked()
                    {
                        *ip = host.to_string();
                    }
                }
            });
            ui.end_row();
        });
        self.device_port_conflicts(ui, st, i);
        super::discover_panel::device_section(ui, st, i);
        self.scanner_ui(ui, st, i);
        ui.add_space(6.0);
        tw::caption(ui, "Hosted entities");
        let dc = st.project.dc.as_ref().expect("dc");
        let mut remove = None;
        let mut colocate = false;
        for e in &d.entities {
            if e == defs::API_SERVER {
                // part of the main server: listed with it, or flagged when split
                if dc.api_split() {
                    ui.horizontal(|ui| {
                        widgets::dot(ui, palette::WARNING);
                        if ui.link(format!("{} API endpoint of the main server", Role::ApiServer.icon())).clicked() {
                            st.selection = Selection::Entity(defs::MAIN_SERVER.to_string());
                        }
                        ui.weak(format!(":{}", dc.api_endpoint().port));
                        if ui.small_button(format!("{} move to the main server", icons::WRENCH)).clicked() {
                            colocate = true;
                        }
                    });
                }
                continue;
            }
            ui.horizontal(|ui| {
                let k = dc.entity_kind(e);
                widgets::dot(ui, k.map(kind_color).unwrap_or(palette::ERROR));
                if ui.link(format!("{} {e}", k.map(kind_icon).unwrap_or("?"))).clicked() {
                    st.selection = Selection::Entity(e.clone());
                }
                if let Some(p) = dc.entity_port(e) {
                    ui.weak(format!(":{p}"));
                }
                if e == defs::MAIN_SERVER && dc.api_device() == Some(i) {
                    ui.weak(format!("+ API :{}", dc.api_endpoint().port));
                }
                if ui.small_button("\u{E4F8}").on_hover_text("Remove from this device").clicked() {
                    remove = Some(e.clone());
                }
            });
        }
        let candidates: Vec<String> = dc.node_names().into_iter().filter(|e| !d.entities.contains(e)).collect();
        let mut add = None;
        egui::ComboBox::from_id_salt(("dev-add", i)).selected_text("\u{E3D4} place entity…").show_ui(ui, |ui| {
            for e in &candidates {
                let on = dc.device_of(e).map(|j| format!(" (on {})", dc.devices[j].name)).unwrap_or_default();
                if ui.selectable_label(false, format!("{e}{on}")).clicked() {
                    add = Some(e.clone());
                }
            }
        });
        if let Some(dc) = dc_mut(st) {
            if colocate {
                dc.colocate_api_with_main_server();
            }
            if let Some(e) = remove {
                dc.unassign_entity(&e);
            }
            if let Some(e) = add {
                dc.assign_entity(&e, i);
            }
        }
        ui.add_space(10.0);
        if ui.button(RichText::new("\u{E4A6} Delete device").color(palette::ERROR)).clicked() {
            if let Some(dc) = dc_mut(st) {
                dc.devices.remove(i);
            }
            st.selection = Selection::None;
        }
    }

    fn scanner_ui(&mut self, ui: &mut Ui, st: &mut State, dev: usize) {
        egui::CollapsingHeader::new("\u{E30C} Scan the LAN for hosts").id_salt(("scan", dev)).show(ui, |ui| {
            if self.cidr.is_empty() {
                self.cidr = scanner::default_cidr();
            }
            ui.horizontal(|ui| {
                ui.add(egui::TextEdit::singleline(&mut self.cidr).desired_width(150.0).hint_text("192.168.1.0/24"));
                let running = self.scanner.as_ref().is_some_and(|s| !s.finished());
                if running {
                    if ui.button("Cancel").clicked() {
                        if let Some(s) = &self.scanner {
                            s.cancel();
                        }
                    }
                } else if ui.button("Scan").clicked() {
                    match scanner::host_count(&self.cidr) {
                        Ok(n) if n > scanner::CONFIRM_HOSTS => self.confirm_scan = Some((self.cidr.clone(), n)),
                        Ok(_) => self.start_scan(st),
                        Err(e) => st.toasts.error(e),
                    }
                }
            });
            if let Some((cidr, n)) = self.confirm_scan.clone() {
                if cidr != self.cidr {
                    self.confirm_scan = None;
                } else {
                    ui.label(
                        RichText::new(format!(
                            "{} {cidr} has {n} addresses; scanning them may take up to {:.0} minutes and pings every host of the range.",
                            icons::WARNING,
                            scanner::estimate_minutes(n).ceil()
                        ))
                        .small()
                        .color(palette::WARNING),
                    );
                    ui.horizontal(|ui| {
                        if ui.button("Scan anyway").clicked() {
                            self.confirm_scan = None;
                            self.start_scan(st);
                        }
                        if ui.button("Cancel").clicked() {
                            self.confirm_scan = None;
                        }
                    });
                }
            }
            if let Some(s) = &self.scanner {
                ui.add(egui::ProgressBar::new(s.progress()).show_percentage().desired_width(ui.available_width().min(220.0)));
                if !s.finished() {
                    ui.ctx().request_repaint_after(std::time::Duration::from_millis(150));
                }
                let used: Vec<String> =
                    st.project.dc.as_ref().map(|d| d.devices.iter().map(|x| x.ipv4.clone()).collect()).unwrap_or_default();
                for ip in s.found() {
                    let ip = ip.to_string();
                    ui.horizontal(|ui| {
                        ui.monospace(&ip);
                        if used.contains(&ip) {
                            ui.weak("in use");
                        } else if ui.small_button("use for this device").clicked() {
                            if let Some(dc) = dc_mut(st) {
                                dc.devices[dev].ipv4 = ip.clone();
                            }
                        }
                    });
                }
                if s.finished() && s.found().is_empty() {
                    ui.weak("No hosts answered.");
                }
            }
        });
    }

    fn this_host(&mut self) -> Ipv4Addr {
        *self.local_ip.get_or_insert_with(|| scanner::local_ip().unwrap_or(Ipv4Addr::LOCALHOST))
    }

    fn start_scan(&mut self, st: &mut State) {
        match Scanner::start(&self.cidr) {
            Ok(s) => self.scanner = Some(s),
            Err(e) => st.toasts.error(e),
        }
    }

    /// Port conflicts of a device, each with a quick fix.
    fn device_port_conflicts(&mut self, ui: &mut Ui, st: &mut State, dev: usize) {
        let Some(dc) = st.project.dc.as_ref() else { return };
        let conflicts = dc.port_conflicts(dev);
        if conflicts.is_empty() {
            return;
        }
        ui.add_space(4.0);
        let mut fix = None;
        for c in &conflicts {
            ui.label(
                RichText::new(format!(
                    "{} Port {} is used by {}",
                    icons::WARNING,
                    c.port,
                    c.entities.iter().map(|e| display_name(e)).collect::<Vec<_>>().join(", ")
                ))
                .small()
                .color(palette::ERROR),
            );
            ui.horizontal_wrapped(|ui| {
                for e in c.entities.iter().skip(1) {
                    if ui.small_button(format!("{} Use free port for {}", icons::WRENCH, display_name(e))).clicked() {
                        fix = Some(e.clone());
                    }
                }
            });
        }
        if let Some(e) = fix {
            Self::apply_free_port(st, &e);
        }
    }

    fn apply_free_port(st: &mut State, entity: &str) {
        if let Some(p) = dc_mut(st).and_then(|dc| dc.use_free_port(entity)) {
            st.toasts.info(format!("{} now listens on port {p}", display_name(entity)));
        }
    }

    /// The conflict of one entity with a "Use free port" quick fix.
    fn entity_port_conflict(ui: &mut Ui, st: &mut State, name: &str) {
        let Some(dc) = st.project.dc.as_ref() else { return };
        let Some(c) = dc.port_conflict_of(name) else { return };
        let others: Vec<String> = c.entities.iter().filter(|e| e.as_str() != name).map(|e| display_name(e)).collect();
        let device = dc.device_of(name).map(|i| dc.devices[i].name.clone()).unwrap_or_default();
        let next = dc.entity_port(name).and_then(|p| p.trim().parse::<u16>().ok()).and_then(|p| p.checked_add(1)).unwrap_or(8081);
        let free = dc.next_free_port(next);
        ui.add_space(4.0);
        ui.label(
            RichText::new(format!("{} Port {} is also used by {} on device {device}", icons::WARNING, c.port, others.join(", ")))
                .small()
                .color(palette::ERROR),
        );
        let what = if name == defs::API_SERVER { "API endpoint: use" } else { "Use" };
        if ui
            .button(format!("{} {what} free port ({free})", icons::WRENCH))
            .on_hover_text("Move this entity to the next port no other entity of the cluster uses")
            .clicked()
        {
            Self::apply_free_port(st, name);
        }
    }

    pub fn entity_panel(&mut self, ui: &mut Ui, st: &mut State, name: &str) {
        // the API endpoint is edited in the main server's panel
        let api_focus = name == defs::API_SERVER;
        let name = if api_focus { defs::MAIN_SERVER } else { name };
        let Some(dc) = st.project.dc.as_ref() else { return };
        let Some(kind) = dc.entity_kind(name) else {
            st.selection = Selection::None;
            return;
        };
        ui.horizontal(|ui| {
            ui.label(RichText::new(kind_icon(kind)).size(18.0));
            ui.label(RichText::new(name).strong().size(16.0));
            tw::badge(ui, kind.label(), kind_color(kind));
        });
        ui.add_space(4.0);
        let special = matches!(kind, EntityKind::MainServer | EntityKind::ApiServer);
        if kind == EntityKind::MainServer {
            ui.label(
                RichText::new("The cluster controller. Its API endpoint is part of it and always runs on the same device.").small().weak(),
            );
        }
        form_grid(ui, ("ent", name), |ui| {
            if !special {
                self.name_row(ui, st, name, NameTarget::Entity);
            }
            let dc = st.project.dc.as_mut().expect("dc");
            match kind {
                EntityKind::MainServer | EntityKind::ApiServer => {
                    let cfg = &mut dc.main_server;
                    row_label(ui, "Port", "HTTP port");
                    checked_field(ui, &mut cfg.port, 120.0, valid_port, "port");
                    ui.end_row();
                    row_label(ui, "Args", "Extra arguments");
                    ui.text_edit_singleline(&mut cfg.args);
                    ui.end_row();
                }
                EntityKind::Router => {
                    if let Some(r) = dc.routers.iter_mut().find(|r| r.name == name) {
                        row_label(ui, "Port", "HTTP port");
                        checked_field(ui, &mut r.port, 120.0, valid_port, "port");
                        ui.end_row();
                        crate::widgets::field_label(ui, "router.policy");
                        crate::widgets::code_combo(ui, ("rp", name), "router.policy", defs::ROUTER_POLICIES, &mut r.policy);
                        ui.end_row();
                    }
                }
                EntityKind::Source => {
                    if let Some(s) = dc.sources.iter_mut().find(|r| r.name == name) {
                        source_fields(ui, s);
                    }
                }
                EntityKind::Client => {
                    if let Some(c) = dc.clients.iter_mut().find(|r| r.name == name) {
                        row_label(ui, "Port", "HTTP port");
                        checked_field(ui, &mut c.port, 120.0, valid_port, "port");
                        ui.end_row();
                    }
                }
            }
            // placement (the main server moves with its API endpoint)
            if kind == EntityKind::MainServer {
                row_label(ui, "Device", "The host the main server and its API endpoint run on");
            } else {
                row_label(ui, "Device", "The host this entity runs on");
            }
            let cur = dc.device_of(name);
            let mut choice = cur;
            egui::ComboBox::from_id_salt(("place", name))
                .selected_text(cur.map(|i| dc.devices[i].name.clone()).unwrap_or_else(|| "\u{E4E0} unplaced".into()))
                .show_ui(ui, |ui| {
                    for (i, d) in dc.devices.iter().enumerate() {
                        ui.selectable_value(&mut choice, Some(i), format!("{} ({})", d.name, d.ipv4));
                    }
                    ui.selectable_value(&mut choice, None, "unplaced");
                });
            if choice != cur {
                match choice {
                    Some(i) => dc.assign_entity(name, i),
                    None => dc.unassign_entity(name),
                }
            }
            ui.end_row();
        });
        Self::entity_port_conflict(ui, st, name);
        if kind == EntityKind::Router {
            self.router.ui(ui, st, name);
        }
        if kind == EntityKind::MainServer {
            ui.add_space(6.0);
            let frame = egui::Frame::new()
                .fill(palette::alpha(Role::ApiServer.color(), if api_focus { 30 } else { 14 }))
                .stroke(egui::Stroke::new(1.0, palette::alpha(Role::ApiServer.color(), if api_focus { 200 } else { 90 })))
                .corner_radius(8)
                .inner_margin(8);
            frame.show(ui, |ui| {
                if let Some(dc) = dc_mut(st) {
                    api_endpoint_editor(ui, "inspector", dc);
                    if api_split_notice(ui, dc) {
                        st.toasts.success("The API endpoint now runs with the main server");
                    }
                }
            });
            if st.project.dc.as_ref().is_some_and(|d| d.port_conflict_of(defs::API_SERVER).is_some()) {
                Self::entity_port_conflict(ui, st, defs::API_SERVER);
            }
        }
        if kind == EntityKind::Source {
            if let Some(dc) = dc_mut(st) {
                if let Some(s) = dc.sources.iter_mut().find(|r| r.name == name) {
                    let sensor = s.source_type == defs::SOURCE_TYPE_SENSOR;
                    egui::CollapsingHeader::new(if sensor { "\u{E0F2} Sensor driver" } else { "Driver arguments (optional)" })
                        .default_open(sensor)
                        .show(ui, |ui| {
                            source_form::args_form(ui, &format!("args-{name}"), &mut s.args, sensor);
                        });
                }
            }
        }
        if kind == EntityKind::Client {
            self.client_workers(ui, st, name);
        }
        self.links_ui(ui, st, name, kind);
        if !special {
            ui.add_space(10.0);
            if ui.button(RichText::new(format!("\u{E4A6} Delete {name}")).color(palette::ERROR)).clicked() {
                st.project.remove_entity(name);
                st.selection = Selection::None;
            }
        }
    }

    fn client_workers(&mut self, ui: &mut Ui, st: &mut State, client: &str) {
        ui.add_space(6.0);
        tw::caption(ui, "Hosted workers");
        let Some(dc) = st.project.dc.as_ref() else { return };
        let Some(ci) = dc.clients.iter().position(|c| c.name == client) else { return };
        let hosted = dc.clients[ci].workers.clone();
        let mut action: Option<(&str, String)> = None;
        for w in &hosted {
            let (role, col) = worker_role(dc, w);
            ui.horizontal(|ui| {
                widgets::dot(ui, col);
                if ui.link(w).clicked() {
                    action = Some(("select", w.clone()));
                }
                ui.weak(role);
                if ui.small_button("\u{E4F8}").on_hover_text("Stop hosting this worker").clicked() {
                    action = Some(("unhost", w.clone()));
                }
            });
        }
        let others: Vec<String> = dc.workers.iter().map(|w| w.name.clone()).filter(|w| !hosted.contains(w)).collect();
        ui.horizontal(|ui| {
            egui::ComboBox::from_id_salt(("host", client)).selected_text("\u{E3D4} host worker…").show_ui(ui, |ui| {
                for w in &others {
                    let owner = dc.owner_client(w).map(|i| format!(" (on {})", dc.clients[i].name)).unwrap_or_default();
                    if ui.selectable_label(false, format!("{w}{owner}")).clicked() {
                        action = Some(("host", w.clone()));
                    }
                }
            });
            if ui.button("\u{E3D4} New worker").on_hover_text("Create a worker with the same model as the first hosted worker").clicked() {
                action = Some(("new", String::new()));
            }
        });
        let Some(dc) = dc_mut(st) else { return };
        match action {
            Some(("select", w)) => st.selection = Selection::Worker(w),
            Some(("unhost", w)) => dc.clients[ci].workers.retain(|x| *x != w),
            Some(("host", w)) => dc.assign_worker(&w, ci),
            Some(("new", _)) => {
                let name = dc.next_free_name("worker_");
                let model = hosted
                    .first()
                    .and_then(|h| dc.workers.iter().find(|w| &w.name == h))
                    .map(|w| w.model.clone())
                    .or_else(|| dc.workers.first().map(|w| w.model.clone()))
                    .unwrap_or_else(Worker::new_default);
                dc.workers.push(DcWorker { name: name.clone(), model, ..Default::default() });
                dc.clients[ci].workers.push(name);
            }
            _ => {}
        }
    }

    fn links_ui(&mut self, ui: &mut Ui, st: &mut State, name: &str, kind: EntityKind) {
        ui.add_space(6.0);
        tw::caption(ui, "Router links");
        let Some(dc) = st.project.dc.as_ref() else { return };
        let conn = st.project.conn.clone().unwrap_or_default();
        let neigh: Vec<String> = conn.adjacency().get(name).map(|s| s.iter().cloned().collect()).unwrap_or_default();
        let mut remove = None;
        for n in &neigh {
            ui.horizontal(|ui| {
                ui.label("\u{E0A0}");
                if ui.link(n).clicked() {
                    st.selection = Selection::Entity(n.clone());
                }
                if ui.small_button("\u{E4F8}").clicked() {
                    remove = Some(n.clone());
                }
            });
        }
        if neigh.is_empty() {
            ui.label(RichText::new("not linked — it cannot reach the main server").small().color(palette::WARNING));
        }
        let is_router = |n: &str| dc.entity_kind(n) == Some(EntityKind::Router);
        let candidates: Vec<String> = dc
            .node_names()
            .into_iter()
            .filter(|n| n != name && !neigh.contains(n) && (kind == EntityKind::Router || is_router(n)))
            .collect();
        let mut add = None;
        egui::ComboBox::from_id_salt(("link", name)).selected_text("\u{E3D4} link to…").show_ui(ui, |ui| {
            for c in &candidates {
                if ui.selectable_label(false, c).clicked() {
                    add = Some(c.clone());
                }
            }
        });
        let routers: Vec<String> = dc.routers.iter().map(|r| r.name.clone()).collect();
        let cm = st.project.conn.get_or_insert_with(Default::default);
        if let Some(r) = remove {
            cm.disconnect(name, &r);
        }
        if let Some(c) = add {
            if let Err(e) = cm.connect(name, &c, |n| routers.iter().any(|r| r == n)) {
                st.toasts.error(e);
            }
        }
        let _ = &self.new_link;
    }

    pub fn worker_panel(&mut self, ui: &mut Ui, st: &mut State, name: &str) {
        let Some(dc) = st.project.dc.as_ref() else { return };
        let Some(wi) = dc.worker_index(name) else {
            st.selection = Selection::None;
            return;
        };
        let (role, col) = worker_role(dc, name);
        // backends of each client's host (from the last discovery)
        let backends_of: Vec<Option<String>> = dc
            .clients
            .iter()
            .map(|c| {
                let h = dc.device_of(&c.name).and_then(|d| st.discovery.host_for_ip(&dc.devices[d].ipv4))?;
                Some(if h.legacy {
                    "backends unknown".into()
                } else if h.backends.is_empty() {
                    "no backend".into()
                } else {
                    h.backends.join(", ")
                })
            })
            .collect();
        ui.horizontal(|ui| {
            ui.label(RichText::new("\u{E74E}").size(18.0));
            ui.label(RichText::new(name).strong().size(16.0));
            tw::badge(ui, &role, col);
        });
        ui.label(RichText::new(dc.workers[wi].model.summary()).small().weak());
        ui.label(RichText::new(format!("Model ID {}", short(&dc.workers[wi].model.sha()))).small().monospace().weak());
        ui.add_space(4.0);
        form_grid(ui, ("wk", name), |ui| {
            self.name_row(ui, st, name, NameTarget::Worker);
            let dc = st.project.dc.as_mut().expect("dc");
            row_label(ui, "Hosted by", "The client entity that runs this worker");
            let cur = dc.owner_client(name);
            let mut choice = cur;
            egui::ComboBox::from_id_salt(("owner", name))
                .selected_text(cur.map(|i| dc.clients[i].name.clone()).unwrap_or_else(|| "\u{E4E0} no client".into()))
                .show_ui(ui, |ui| {
                    for (i, c) in dc.clients.iter().enumerate() {
                        let label = match backends_of.get(i).cloned().flatten() {
                            Some(b) => format!("{} \u{00B7} {b}", c.name),
                            None => c.name.clone(),
                        };
                        ui.selectable_value(&mut choice, Some(i), label);
                    }
                });
            if choice != cur {
                if let Some(i) = choice {
                    dc.assign_worker(name, i);
                }
            }
            ui.end_row();
            if dc.collaboration_of(name).is_none() {
                let m = &mut dc.workers[wi].model;
                row_label(ui, "Distributed (legacy)", defs::distributed_help(&m.distributed_system_type));
                enum_combo(ui, ("dst", name), defs::DISTRIBUTED_SYSTEM_TYPES, &mut m.distributed_system_type);
                ui.end_row();
                if m.distributed_system_type != "0" {
                    row_label(ui, "Token", "Workers of one federated group share a 5-character token");
                    ui.text_edit_singleline(&mut m.distributed_system_token);
                    ui.end_row();
                }
            }
        });
        super::discover_panel::worker_backends(ui, st, name);
        if let Some(ci) = st.project.dc.as_ref().and_then(|d| d.collaboration_of(name)) {
            let cname = st.project.dc.as_ref().map(|d| d.collaborations[ci].name.clone()).unwrap_or_default();
            if ui.link(format!("\u{E582} member of collaboration {cname}")).clicked() {
                st.selection = Selection::Collab(ci);
            }
        }
        ui.add_space(8.0);
        ui.horizontal(|ui| {
            if tw::primary_button(ui, "\u{E74E} Edit model").clicked() {
                st.model_target = Some(ModelTarget::Dc(name.to_string()));
                st.view = View::Workers;
            }
            if ui.button("Duplicate").clicked() {
                if let Some(dc) = dc_mut(st) {
                    let new = dc.next_free_name("worker_");
                    let mut w = dc.workers[wi].clone();
                    w.name = new.clone();
                    dc.workers.push(w);
                    if let Some(ci) = dc.owner_client(name) {
                        dc.clients[ci].workers.push(new.clone());
                    }
                    st.selection = Selection::Worker(new);
                }
            }
            if ui.button(RichText::new("\u{E4A6} Delete").color(palette::ERROR)).clicked() {
                if let Some(dc) = dc_mut(st) {
                    dc.remove_worker(name);
                }
                st.selection = Selection::None;
            }
        });
    }

    fn link_panel(&mut self, ui: &mut Ui, st: &mut State, a: &str, b: &str) {
        ui.label(RichText::new(format!("\u{E2E2} {a} \u{E0A0} {b}")).strong().size(16.0));
        ui.label("A router link of the connection map. Nerlnet routes HTTP traffic along these links.");
        ui.add_space(8.0);
        ui.horizontal(|ui| {
            if ui.link(a).clicked() {
                st.selection = Selection::Entity(a.to_string());
            }
            ui.label("\u{E0A0}");
            if ui.link(b).clicked() {
                st.selection = Selection::Entity(b.to_string());
            }
        });
        ui.add_space(8.0);
        self.links.ui(ui, st, a, b);
        ui.add_space(8.0);
        if ui.button(RichText::new("\u{E4A6} Remove link").color(palette::ERROR)).clicked() {
            if let Some(c) = st.project.conn.as_mut() {
                c.disconnect(a, b);
            }
            st.selection = Selection::None;
        }
    }
}

/// Source fields (inside a form grid).
pub fn source_fields(ui: &mut Ui, s: &mut nerl_model::Source) {
    let id = s.name.clone();
    row_label(ui, "Port", "HTTP port");
    checked_field(ui, &mut s.port, 120.0, valid_port, "port");
    ui.end_row();
    crate::widgets::field_label(ui, "source.type");
    crate::widgets::code_combo(ui, ("st", &id), "source.type", defs::SOURCE_TYPES, &mut s.source_type);
    ui.end_row();
    crate::widgets::field_label(ui, "source.policy");
    crate::widgets::code_combo(ui, ("sp", &id), "source.policy", defs::SOURCE_POLICIES, &mut s.policy);
    ui.end_row();
    crate::widgets::field_label(ui, "source.frequency");
    checked_field(ui, &mut s.frequency, 120.0, widgets::positive_float, "e.g. 100");
    ui.end_row();
    crate::widgets::field_label(ui, "source.epochs");
    checked_field(ui, &mut s.epochs, 120.0, widgets::positive_int, "e.g. 1");
    ui.end_row();
}

/// A model id for display: a long hexadecimal hash becomes `7de4288c…d265`;
/// a custom key (`local_mlp_torch`) is shown as written (labels elide it by
/// width when they must).
pub fn short(sha: &str) -> String {
    let chars: Vec<char> = sha.chars().collect();
    if chars.len() > 14 && chars.iter().all(|c| c.is_ascii_hexdigit()) {
        format!("{}…{}", chars[..8].iter().collect::<String>(), chars[chars.len() - 4..].iter().collect::<String>())
    } else {
        sha.to_string()
    }
}

#[cfg(test)]
mod short_tests {
    use super::short;

    /// A-10: only hashes are shortened; readable model keys stay readable.
    #[test]
    fn only_hashes_are_shortened() {
        assert_eq!(short("7de4288c18d24f0a47bc0637cafa489e69b0fa0b6f3c03f27167ec28dc3ed265"), "7de4288c…d265");
        assert_eq!(short("local_mlp_torch"), "local_mlp_torch");
        assert_eq!(short("a_very_long_custom_model_key_name"), "a_very_long_custom_model_key_name");
        assert_eq!(short("abc123"), "abc123");
    }
}
