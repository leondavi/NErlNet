//! Cluster designer page: toolbar, interactive canvas and inspector.

mod canvas;
pub mod collab_panel;
pub mod discover_panel;
pub mod tiles_panel;
mod export;
pub mod inspector;
mod layout;
mod link_props;
mod model;
mod router_panel;
mod wizard;

use crate::state::{Selection, State};
use egui::{RichText, Ui};
use nerl_model::{collab, defs, Client, Collaboration, DcWorker, Device, DistributedConfig, Router, Source, Worker};
use nerl_theme::{palette, widgets as tw, ThemeMode};

/// Role icon of an entity kind (re-exported for other pages).
pub fn model_kind_icon(k: nerl_model::EntityKind) -> &'static str {
    model::kind_icon(k)
}

/// Role colour of an entity kind (re-exported for other pages).
pub fn model_kind_color(k: nerl_model::EntityKind) -> egui::Color32 {
    model::kind_color(k)
}

/// Distributed role label and colour of a worker (re-exported for other pages).
pub fn model_worker_role(dc: &nerl_model::DistributedConfig, w: &str) -> (String, egui::Color32) {
    model::worker_role(dc, w)
}

#[derive(Default)]
pub struct ClusterView {
    canvas: canvas::Canvas,
    inspector: inspector::Inspector,
    wizard: Option<wizard::Wizard>,
}

/// Link a new entity to the first router (or the main server for routers)
/// so it stays reachable.
fn auto_link(st: &mut State, name: &str, is_router: bool) {
    let routers: Vec<String> = st.project.dc.as_ref().map(|d| d.routers.iter().map(|r| r.name.clone()).collect()).unwrap_or_default();
    let target = if is_router {
        routers.iter().find(|r| r.as_str() != name).cloned().unwrap_or_else(|| defs::MAIN_SERVER.to_string())
    } else {
        match routers.first() {
            Some(r) => r.clone(),
            None => return,
        }
    };
    let cm = st.project.conn.get_or_insert_with(Default::default);
    let _ = cm.connect(name, &target, |n| routers.iter().any(|r| r == n));
}

/// Device the selection lives on (new entities go there).
fn target_device(st: &State) -> Option<usize> {
    let dc = st.project.dc.as_ref()?;
    match &st.selection {
        Selection::Device(i) => Some(*i),
        Selection::Entity(e) => dc.device_of(e),
        _ => (!dc.devices.is_empty()).then_some(0),
    }
}

impl ClusterView {
    /// Close the wizard without applying.
    pub fn close_wizard(&mut self) {
        self.wizard = None;
    }

    /// Fit the canvas to the cluster on the next frame.
    pub fn request_fit(&mut self) {
        self.canvas.fit_request = true;
    }

    /// Open the federated / collaborative cluster wizard.
    pub fn open_wizard(&mut self, st: &State) {
        self.wizard = Some(wizard::Wizard::new(st));
    }

    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        let mode = if st.settings.dark { ThemeMode::Dark } else { ThemeMode::Light };
        let c = nerl_theme::colors(mode);
        if st.project.dc.is_none() {
            super::page(ui, "cluster-empty", |ui| {
                tw::page_header(ui, "Cluster", "No distributed config in this project yet");
                // a centred empty state instead of two buttons on a blank page
                ui.vertical_centered(|ui| {
                    ui.add_space((ui.available_height() * 0.12).clamp(16.0, 90.0));
                    ui.label(RichText::new("\u{EB58}").size(46.0).color(c.text_faint));
                    ui.add_space(6.0);
                    ui.label(RichText::new("No cluster yet").size(19.0).strong().color(c.text));
                    ui.add(
                        egui::Label::new(
                            RichText::new(
                                "A cluster is the set of machines (devices) and the Nerlnet entities they run: the main server, routers, sources that stream the data and clients that host the workers.",
                            )
                            .color(c.text_weak),
                        )
                        .wrap(),
                    );
                    ui.add_space(14.0);
                    if tw::primary_button(ui, "\u{E3D4}  Create a single-machine cluster").on_hover_text("One device on 127.0.0.1 with a main server, a router, a source, a client and a worker").clicked() {
                        let dc = DistributedConfig::new_default();
                        st.project.conn = Some(nerl_model::ConnectionMap::star(&dc));
                        st.project.dc = Some(dc);
                    }
                    ui.add_space(6.0);
                    if ui.button("\u{E582}  Federated / collaborative wizard…").clicked() {
                        self.wizard = Some(wizard::Wizard::new(st));
                    }
                    ui.add_space(10.0);
                    ui.label(RichText::new("Or open one of the examples from the Overview.").small().color(c.text_weak));
                });
            });
            self.show_wizard(ui, st);
            return;
        }
        egui::Panel::top("cluster-toolbar").frame(egui::Frame::new().fill(c.panel).inner_margin(egui::Margin::symmetric(12, 7))).show(
            ui,
            |ui| {
                // the right-hand group (zoom, View, Export) keeps its own space: the left group
                // wraps inside the rest instead of running under it
                ui.horizontal_top(|ui| {
                    let left_w = (ui.available_width() - TOOLBAR_RIGHT_W).max(240.0);
                    ui.allocate_ui_with_layout(
                        egui::vec2(left_w, 0.0),
                        egui::Layout::left_to_right(egui::Align::Center).with_main_wrap(true),
                        |ui| self.toolbar(ui, st),
                    );
                    // one button row high, on the first row of the toolbar
                    let h = ui.spacing().interact_size.y;
                    ui.allocate_ui_with_layout(
                        egui::vec2(ui.available_width(), h),
                        egui::Layout::right_to_left(egui::Align::Center),
                        |ui| self.toolbar_right(ui, st),
                    );
                });
            },
        );
        egui::Panel::right("inspector")
            .default_size(340.0)
            .min_size(280.0)
            // never wider than this, whatever the content (long names scroll / elide)
            .max_size((ui.available_width() * 0.4).clamp(300.0, 440.0))
            .resizable(true)
            .frame(egui::Frame::new().fill(c.panel).inner_margin(14).stroke(egui::Stroke::new(1.0, c.border)))
            .show(ui, |ui| {
                // vertical only: a horizontal scroll bar hides cut-off values; the forms size from the width instead
                egui::ScrollArea::vertical().auto_shrink([false, false]).show(ui, |ui| {
                    fit_forms_to_width(ui);
                    self.inspector.ui(ui, st)
                });
            });
        egui::CentralPanel::default().frame(egui::Frame::new()).show(ui, |ui| {
            self.canvas.ui(ui, st, mode);
        });
        discover_panel::window(ui.ctx(), st);
        self.show_wizard(ui, st);
    }

    fn show_wizard(&mut self, ui: &mut Ui, st: &mut State) {
        if let Some(w) = &mut self.wizard {
            if !w.show(ui.ctx(), st) {
                if w.applied {
                    self.canvas.fit_request = true;
                }
                self.wizard = None;
            }
        }
    }

    fn toolbar(&mut self, ui: &mut Ui, st: &mut State) {
        ui.menu_button("\u{E3D4} Add", |ui| {
            if ui.button("\u{E562} Device").clicked() {
                if let Some(dc) = st.project.dc.as_mut() {
                    let name = dc.next_free_name("device_");
                    let n = dc.devices.len() + 10;
                    dc.devices.push(Device { name: name.clone(), ipv4: format!("192.168.1.{}", n.min(254)), ..Default::default() });
                    st.selection = Selection::Device(dc.devices.len() - 1);
                }
            }
            ui.separator();
            for (label, prefix, kind) in
                [("\u{E408} Router", "router_", 0), ("\u{E0F2} Source", "source_", 1), ("\u{E610} Client", "client_", 2)]
            {
                if ui.button(label).clicked() {
                    let dev = target_device(st);
                    if let Some(dc) = st.project.dc.as_mut() {
                        let name = dc.next_free_name(prefix);
                        let port = dc.next_free_port(8083);
                        match kind {
                            0 => dc.routers.push(Router { name: name.clone(), port, policy: "0".into(), ..Default::default() }),
                            1 => dc.sources.push(Source {
                                name: name.clone(),
                                port,
                                frequency: dc.settings.frequency.clone(),
                                policy: "0".into(),
                                epochs: "1".into(),
                                source_type: "0".into(),
                                ..Default::default()
                            }),
                            _ => dc.clients.push(Client { name: name.clone(), port, ..Default::default() }),
                        }
                        if let Some(d) = dev {
                            dc.assign_entity(&name, d);
                        }
                        auto_link(st, &name, kind == 0);
                        st.selection = Selection::Entity(name);
                    }
                }
            }
            if ui.button("\u{E74E} Worker").on_hover_text("Added to the selected client (or the first client)").clicked() {
                if let Some(dc) = st.project.dc.as_mut() {
                    let name = dc.next_free_name("worker_");
                    let model = dc.workers.first().map(|w| w.model.clone()).unwrap_or_else(Worker::new_default);
                    dc.workers.push(DcWorker { name: name.clone(), model, ..Default::default() });
                    let ci = match &st.selection {
                        Selection::Entity(e) => dc.clients.iter().position(|c| &c.name == e),
                        _ => None,
                    }
                    .or((!dc.clients.is_empty()).then_some(0));
                    if let Some(ci) = ci {
                        dc.clients[ci].workers.push(name.clone());
                    }
                    st.selection = Selection::Worker(name);
                }
            }
            ui.separator();
            ui.menu_button("\u{E582} Collaboration", |ui| {
                for p in collab::PARADIGMS {
                    if ui.button(*p).on_hover_text(collab::paradigm_help(p)).clicked() {
                        if let Some(dc) = st.project.dc.as_mut() {
                            let mut i = dc.collaborations.len() + 1;
                            while dc.collaborations.iter().any(|c| c.name == format!("collab{i}")) {
                                i += 1;
                            }
                            dc.collaborations.push(Collaboration::new(&format!("collab{i}"), p));
                            st.selection = Selection::Collab(dc.collaborations.len() - 1);
                        }
                    }
                }
            });
        });
        if tw::primary_button(ui, "\u{E582} FL wizard").on_hover_text("Generate a federated / collaborative cluster").clicked() {
            self.wizard = Some(wizard::Wizard::new(st));
        }
        ui.separator();
        let lm = ui
            .toggle_value(&mut self.canvas.link_mode, "\u{E2E2} Link mode")
            .on_hover_text("Click two entities to link them (L). Shift-drag also works.");
        if lm.changed() && !self.canvas.link_mode {
            st.toasts.info("Link mode off");
        }
        ui.menu_button("\u{E464} Arrange", |ui| {
            if ui.button("By device").on_hover_text("Devices on a grid, entities grouped by role").clicked() {
                if let Some(dc) = &st.project.dc {
                    layout::arrange_by_device(dc, st.project.conn.as_ref(), &mut st.layout);
                    self.canvas.fit_request = true;
                }
            }
            if ui.button("By topology").on_hover_text("Columns by hop distance from the main server").clicked() {
                if let Some(dc) = &st.project.dc {
                    layout::arrange_topology(dc, st.project.conn.as_ref(), &mut st.layout);
                    self.canvas.fit_request = true;
                }
            }
        });
        if ui.button("\u{E0A2} Fit").on_hover_text("Fit the view (F)").clicked() {
            self.canvas.fit_request = true;
        }
        routes_combo(ui, st);
        let found = st.discovery.hosts.len();
        let text = if found > 0 {
            format!("{} Hosts \u{00B7} {found}", nerl_theme::icons::BROADCAST)
        } else {
            format!("{} Hosts", nerl_theme::icons::BROADCAST)
        };
        if ui
            .selectable_label(st.discovery.window_open, text)
            .on_hover_text("Find the machines of the LAN that run Nerlnet and add them as devices")
            .clicked()
        {
            st.discovery.window_open = !st.discovery.window_open;
            if st.discovery.window_open && st.discovery.finished.is_none() && !st.discovery.running() {
                st.discovery.start(ui.ctx());
            }
        }
        ui.separator();
        if ui.button("Place all on one device").on_hover_text("Run the whole cluster on the first device").clicked() {
            if let Some(dc) = st.project.dc.as_mut() {
                dc.place_all_on_one_device();
                layout::arrange_by_device(dc, st.project.conn.as_ref(), &mut st.layout);
                self.canvas.fit_request = true;
            }
        }
        if ui.button("Auto-link (star)").on_hover_text("Replace the links with one router connected to everything").clicked() {
            if let Some(dc) = &st.project.dc {
                st.project.conn = Some(nerl_model::ConnectionMap::star(dc));
            }
        }
        let legacy = st.project.dc.as_ref().is_some_and(|d| {
            d.workers.iter().any(|w| matches!(w.model.distributed_system_type.as_str(), "1" | "2" | "3" | "4" | "5" | "6"))
        });
        let legacy_tiles = st.project.dc.as_ref().is_some_and(|d| d.workers.iter().any(|w| w.model.distributed_system_type.trim() == "7"));
        if legacy_tiles
            && ui
                .button(RichText::new("Convert legacy tiles → fusion with tiles").color(palette::ink(nerl_theme::ThemeMode::of_ui(ui), palette::WARNING)))
                .on_hover_text("Each legacy tile group (workers of the old tiles type that share a token) becomes a fusion collaboration that votes, with a generated fuser worker")
                .clicked()
        {
            if let Some(dc) = st.project.dc.as_mut() {
                let notes = collab::convert_legacy_tiles(dc);
                st.toasts.success(format!("Created {}", nerl_theme::text::plural(notes.len(), "fusion collaboration")));
                for n in notes.iter().take(4) {
                    st.toasts.info(n.clone());
                }
            }
        }
        if legacy && ui.button(RichText::new("Convert legacy FL → collaborations").color(palette::WARNING)).clicked() {
            if let Some(dc) = st.project.dc.as_mut() {
                let n = collab::convert_legacy(dc);
                st.toasts.success(format!("Created {} from legacy federated workers", nerl_theme::text::plural(n, "collaboration")));
            }
        }
    }

    /// Export, View and the zoom level, right-aligned (laid out right to left).
    fn toolbar_right(&mut self, ui: &mut Ui, st: &mut State) {
        ui.menu_button("\u{EAF0} Export", |ui| {
            if ui.button("Graphviz DOT…").clicked() {
                if let Some(dc) = &st.project.dc {
                    let text = export::to_dot(dc, st.project.conn.as_ref());
                    save_text(st, "nerlnet_cluster.dot", "dot", text);
                }
            }
            if ui.button("SVG image…").clicked() {
                if let Some(dc) = &st.project.dc {
                    let scene = model::build(dc, &st.layout, None);
                    let text = export::to_svg(dc, st.project.conn.as_ref(), &scene, st.settings.dark);
                    save_text(st, "nerlnet_cluster.svg", "svg", text);
                }
            }
        });
        ui.menu_button("\u{E220} View", |ui| {
            ui.checkbox(&mut self.canvas.show_hulls, "Collaboration hulls");
            ui.checkbox(&mut self.canvas.show_sync, "Sync edges (dashed)");
            ui.checkbox(&mut st.settings.show_legend, "Legend");
            ui.checkbox(&mut st.settings.show_minimap, "Minimap");
        });
        ui.label(RichText::new(format!("{:.0}%", self.canvas.zoom * 100.0)).small().weak());
    }
}

/// Room of the toolbar's right-hand group (Export, View, zoom level).
const TOOLBAR_RIGHT_W: f32 = 212.0;

/// Default widths of text fields and combo boxes that fit a two-column
/// form (label column + control) into the inspector's width.
pub fn fit_forms_to_width(ui: &mut Ui) {
    let w = form_control_width(ui.available_width());
    ui.spacing_mut().text_edit_width = w;
    ui.spacing_mut().combo_width = w;
}

/// Padding and arrow a text field or combo box adds to its set width.
const CONTROL_CHROME: f32 = 14.0;

/// Width of a form control in the inspector's (narrow) form grid.
pub fn form_control_width(panel_w: f32) -> f32 {
    if panel_w < crate::widgets::NARROW_FORM {
        // text fields and combo boxes add their frame padding (and the arrow) to this width
        (crate::widgets::narrow_col_width(panel_w) - CONTROL_CHROME).min(220.0)
    } else {
        (panel_w - 120.0 - 14.0 - 4.0).clamp(90.0, 220.0)
    }
}

/// The "Routes" overlay picker: off, or a destination.
fn routes_combo(ui: &mut Ui, st: &mut State) {
    let Some(r) = st.routing() else { return };
    if st.routes_to.as_ref().is_some_and(|d| !r.vertices.contains(d)) {
        st.routes_to = None;
    }
    let shown = match &st.routes_to {
        Some(d) => format!("{} Routes to {d}", nerl_theme::icons::PATH),
        None => format!("{} Routes", nerl_theme::icons::PATH),
    };
    let text = if st.routes_to.is_some() { RichText::new(shown).color(palette::SUCCESS) } else { RichText::new(shown) };
    egui::ComboBox::from_id_salt("routes-overlay")
        .selected_text(text)
        .width(130.0)
        .show_ui(ui, |ui| {
            if ui.selectable_label(st.routes_to.is_none(), "Off").clicked() {
                st.routes_to = None;
            }
            ui.separator();
            for v in &r.vertices {
                let label = nerl_model::display_name(v);
                if ui.selectable_label(st.routes_to.as_deref() == Some(v.as_str()), label).clicked() {
                    st.routes_to = Some(v.clone());
                }
            }
        })
        .response
        .on_hover_text("Show every entity's next hop towards one destination: solid next hops, dashed equal-cost candidates, dotted failover alternates");
}

fn save_text(st: &mut State, name: &str, ext: &str, text: String) {
    if let Some(p) = rfd::FileDialog::new().set_file_name(name).add_filter(ext, &[ext]).save_file() {
        match std::fs::write(&p, text) {
            Ok(_) => st.toasts.success(format!("Exported {}", p.display())),
            Err(e) => st.toasts.error(e.to_string()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A-05: Export, View and the zoom level fit the room the toolbar keeps
    /// for them, so they never overlap the other buttons.
    #[test]
    fn toolbar_right_group_fits_its_room() {
        let mut view = ClusterView::default();
        let mut st = State::new(crate::settings::Settings::default());
        let w = nerl_theme::text::headless_frames(true, egui::vec2(1440.0, 900.0), 3, |ui| {
            let h = ui.spacing().interact_size.y;
            let mut w = 0.0;
            ui.allocate_ui_with_layout(egui::vec2(600.0, h), egui::Layout::right_to_left(egui::Align::Center), |ui| {
                let right = ui.max_rect().right();
                view.toolbar_right(ui, &mut st);
                w = right - ui.min_rect().left();
            });
            w
        });
        assert!(w <= TOOLBAR_RIGHT_W, "the right group needs {w}, TOOLBAR_RIGHT_W is {TOOLBAR_RIGHT_W}");
    }

    #[test]
    fn inspector_controls_leave_room_for_labels() {
        for panel in [280.0f32, 312.0, 440.0] {
            assert!(form_control_width(panel) + 14.0 + 60.0 <= panel, "{panel}");
        }
    }
}
