//! Router options of the inspector: failover with its coverage, traffic
//! shaping (QoS), static routes, the predicted routing table and the routing
//! messages of the router. Rules, tables and storage live in
//! `nerl_model::routing`; labels in `nerl_model::labels`.

use crate::state::State;
use crate::widgets::{field_label, form_grid, text_field};
use egui::{RichText, Ui};
use nerl_model::routing::{self, Routing};
use nerl_model::validate::{self, Severity};
use nerl_model::{labels, Issue};
use nerl_theme::{icons, palette, widgets as tw, ThemeMode};

/// Pending static route row: (destination, next hop).
#[derive(Default)]
pub struct RouterPanel {
    new_dest: String,
    new_hop: String,
}

fn severity_style(s: Severity) -> (&'static str, egui::Color32) {
    match s {
        Severity::Error => (icons::X_CIRCLE, palette::ERROR),
        Severity::Warning => (icons::WARNING, palette::WARNING),
        Severity::Info => (icons::INFO, palette::INFO),
    }
}

/// Routing messages of one element with their quick fixes (applied here).
pub fn issues_with_fixes(ui: &mut Ui, st: &mut State, issues: &[Issue]) {
    let mut fix = None;
    let dc = st.project.dc.clone();
    for i in issues {
        let (icon, col) = severity_style(i.severity);
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new(icon).color(col));
            ui.label(RichText::new(&i.message).small().color(col));
            if let Some(q) = dc.as_ref().and_then(|d| validate::quick_fix(d, i)) {
                if ui.small_button(format!("{} {}", icons::WRENCH, q.label())).clicked() {
                    fix = Some(q);
                }
            }
        });
    }
    if let Some(q) = fix {
        let p = &mut st.project;
        if p.dc.as_mut().is_some_and(|d| q.apply(d, p.conn.as_mut())) {
            st.toasts.success("Fixed");
        }
    }
}

/// Coverage bar: the share of destinations with a loop-free alternate.
fn coverage_bar(ui: &mut Ui, c: routing::Coverage) {
    let col = if c.pct >= 80 {
        palette::SUCCESS
    } else if c.pct >= 40 {
        palette::WARNING
    } else {
        palette::ERROR
    };
    let mode = ThemeMode::of_ui(ui);
    let tip = "A destination is covered when a neighbour can take over without sending the frame back here (loop-free alternate). Static routes are never failed over.";
    ui.horizontal_wrapped(|ui| {
        ui.label(RichText::new(format!("{}%", c.pct)).strong().color(palette::ink(mode, col)));
        ui.label(RichText::new(format!("of destinations have a failover alternate ({} of {})", c.covered, c.total)).small().weak());
    })
    .response
    .on_hover_text(tip);
    let w = ui.available_width().min(260.0);
    let (rect, resp) = ui.allocate_exact_size(egui::vec2(w, 6.0), egui::Sense::hover());
    let p = ui.painter();
    p.rect_filled(rect, 3.0, palette::alpha(col, 40));
    let mut fill = rect;
    fill.set_width(rect.width() * c.pct as f32 / 100.0);
    p.rect_filled(fill, 3.0, palette::alpha(col, 200));
    resp.on_hover_text(tip);
}

impl RouterPanel {
    /// Everything below the router's form grid.
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State, name: &str) {
        let Some(r) = st.routing() else { return };
        let Some(router) = st.project.dc.as_ref().and_then(|d| d.routers.iter().find(|x| x.name == name).cloned()) else { return };
        ui.add_space(6.0);
        ui.horizontal(|ui| {
            tw::caption(ui, "Routing");
            tw::help(ui, "A router forwards every message towards its destination. Shortest path picks one best route; ECMP spreads traffic over equal-cost routes; failover keeps a backup next hop for when a link goes down.", "Router-Policies");
        });
        // ---- failover
        let mut failover = routing::router_failover(&router);
        ui.horizontal(|ui| {
            if ui.checkbox(&mut failover, labels::title("router.failover")).on_hover_text(labels::tooltip("router.failover")).changed() {
                if let Some(x) = st.project.dc.as_mut().and_then(|d| d.routers.iter_mut().find(|x| x.name == name)) {
                    routing::set_router_failover(x, failover);
                }
            }
        });
        if let Some(c) = r.coverage.get(name) {
            coverage_bar(ui, *c);
        } else if !r.ok && r.is_router(name) {
            ui.label(RichText::new("Coverage is shown once the routing configuration is valid.").small().weak());
        }
        // ---- QoS
        self.qos(ui, st, name, &router);
        // ---- static routes
        self.static_routes(ui, st, name, &r);
        // ---- predicted table
        let small_table = r.next_hops.get(name).is_some_and(|t| t.len() <= 12);
        egui::CollapsingHeader::new(format!("{} Routing table (predicted)", icons::SIGNPOST))
            .id_salt(("rtable", name))
            .default_open(small_table)
            .show(ui, |ui| {
                routing_table(ui, &r, name);
            });
        ui.horizontal_wrapped(|ui| {
            if ui
                .button(format!("{} Show the routes to {name}", icons::PATH))
                .on_hover_text("Every entity's next hop towards this router, on the canvas")
                .clicked()
            {
                st.routes_to = Some(name.to_string());
            }
            if ui.link("Hop limit and failover timing").on_hover_text("Cluster-wide routing settings (Configuration page)").clicked() {
                st.view = crate::state::View::Config;
                st.reveal_advanced_settings = true;
                st.reveal_settings_group = Some("routing");
            }
        });
        // ---- messages of this router
        let mine: Vec<Issue> = validate::routing_issues(&r, false)
            .into_iter()
            .chain(
                st.project
                    .dc
                    .as_ref()
                    .map(validate::validate_dc)
                    .unwrap_or_default()
                    .into_iter()
                    .filter(|i| i.message.starts_with("router ")),
            )
            .filter(|i| i.loc == nerl_model::Loc::Entity(name.to_string()))
            // the coverage is shown as a bar above
            .filter(|i| !i.message.starts_with(&format!("router {name}: failover covers")))
            .collect();
        if !mine.is_empty() {
            ui.add_space(4.0);
            issues_with_fixes(ui, st, &mine);
        }
    }

    fn qos(&mut self, ui: &mut Ui, st: &mut State, name: &str, router: &nerl_model::Router) {
        let custom = routing::has_qos(router);
        let title = if custom {
            format!("{} {}  ·  custom", icons::SLIDERS_HORIZONTAL, labels::title("router.qos"))
        } else {
            format!("{} {}", icons::SLIDERS_HORIZONTAL, labels::title("router.qos"))
        };
        egui::CollapsingHeader::new(title).id_salt(("qos", name)).default_open(custom).show(ui, |ui| {
            ui.label(RichText::new(labels::field("router.qos").help).small().weak());
            let Some(x) = st.project.dc.as_mut().and_then(|d| d.routers.iter_mut().find(|x| x.name == name)) else { return };
            form_grid(ui, ("qos-grid", name), |ui| {
                ui.label(RichText::new(labels::title("qos.classWeights")).strong()).on_hover_text(labels::tooltip("qos.classWeights"));
                ui.end_row();
                for (class, default) in routing::DEFAULT_CLASS_WEIGHTS {
                    let key = format!("qos.classWeights.{class}");
                    field_label(ui, &key);
                    int_cell(ui, x, "classWeights", class, &default.to_string(), |n| (1..=routing::MAX_CLASS_WEIGHT).contains(&n));
                    ui.end_row();
                }
                ui.label(RichText::new(labels::title("qos.dropPolicy")).strong()).on_hover_text(labels::tooltip("qos.dropPolicy"));
                ui.end_row();
                for class in routing::DROPPABLE_CLASSES {
                    let key = format!("qos.dropPolicy.{class}");
                    field_label(ui, &key);
                    let cur = routing::qos_text(x, "dropPolicy", class).map(|v| v.trim().to_lowercase());
                    let valid = cur.as_deref().is_none_or(|v| routing::DROP_POLICIES.contains(&v));
                    let shown = match &cur {
                        None => format!("Default ({})", labels::value("qos.dropPolicy", "tail")),
                        Some(v) if valid => labels::value("qos.dropPolicy", v),
                        Some(v) => format!("? {v}"),
                    };
                    let text = if valid { RichText::new(shown) } else { RichText::new(shown).color(palette::ERROR) };
                    egui::ComboBox::from_id_salt(("drop", name, *class))
                        .selected_text(text)
                        .width(ui.available_width().min(200.0))
                        .truncate()
                        .show_ui(ui, |ui| {
                            if ui
                                .selectable_label(cur.is_none(), format!("Default ({})", labels::value("qos.dropPolicy", "tail")))
                                .clicked()
                            {
                                routing::set_qos(x, "dropPolicy", class, "");
                            }
                            for p in routing::DROP_POLICIES {
                                if ui
                                    .selectable_label(cur.as_deref() == Some(*p), labels::value("qos.dropPolicy", p))
                                    .on_hover_text(format!("JSON value: {p}"))
                                    .clicked()
                                {
                                    routing::set_qos(x, "dropPolicy", class, p);
                                }
                            }
                        });
                    ui.end_row();
                }
                ui.label(RichText::new(labels::title("qos.maxQueueDelayMs")).strong())
                    .on_hover_text(labels::tooltip("qos.maxQueueDelayMs"));
                ui.end_row();
                for class in routing::DROPPABLE_CLASSES {
                    let key = format!("qos.maxQueueDelayMs.{class}");
                    field_label(ui, &key);
                    int_cell(ui, x, "maxQueueDelayMs", class, "0", |n| n >= 0);
                    ui.end_row();
                }
            });
            if routing::has_qos(x) && ui.small_button(format!("{} Back to the defaults", icons::ARROW_COUNTER_CLOCKWISE)).clicked() {
                x.extras.shift_remove("qos");
            }
        });
    }

    fn static_routes(&mut self, ui: &mut Ui, st: &mut State, name: &str, r: &Routing) {
        let Some(cm) = st.project.conn.as_ref() else { return };
        let stored = routing::static_routes_of(cm, name);
        let title = if stored.is_empty() {
            format!("{} {}", icons::PUSH_PIN, labels::title("routing.staticRoutes"))
        } else {
            format!("{} {}  ·  {}", icons::PUSH_PIN, labels::title("routing.staticRoutes"), stored.len())
        };
        let neighbours: Vec<String> = r.out.get(name).cloned().unwrap_or_default().into_iter().filter(|n| n != name).collect();
        // a next hop must be a router neighbour, or the destination itself
        let hops_for = |dest: &str| -> Vec<String> {
            let mut v: Vec<String> = neighbours.iter().filter(|n| n.as_str() == dest || r.is_router(n)).cloned().collect();
            v.sort();
            v.dedup();
            v
        };
        let mut edits: Vec<(String, String)> = Vec::new();
        egui::CollapsingHeader::new(title).id_salt(("static", name)).default_open(!stored.is_empty()).show(ui, |ui| {
            ui.label(RichText::new(labels::field("routing.staticRoutes").help).small().weak());
            if !stored.is_empty() {
                egui::Grid::new(("static-grid", name)).num_columns(4).spacing([8.0, 4.0]).striped(true).show(ui, |ui| {
                    ui.label(RichText::new(labels::title("route.destination")).small().strong());
                    ui.label("");
                    ui.label(RichText::new(labels::title("route.nextHop")).small().strong());
                    ui.label("");
                    ui.end_row();
                    for (dest, hop) in &stored {
                        tw::badge(ui, dest, palette::INFO);
                        ui.label(icons::ARROW_RIGHT);
                        let mut choice = hop.clone();
                        let valid = hops_for(dest).contains(hop);
                        let text = if valid { RichText::new(hop) } else { RichText::new(format!("? {hop}")).color(palette::ERROR) };
                        egui::ComboBox::from_id_salt(("sr-hop", name, dest))
                            .selected_text(text)
                            .width(ui.available_width().min(130.0))
                            .truncate()
                            .show_ui(ui, |ui| {
                                for n in hops_for(dest) {
                                    ui.selectable_value(&mut choice, n.clone(), n);
                                }
                            });
                        if &choice != hop {
                            edits.push((dest.clone(), choice));
                        }
                        if ui.small_button(icons::TRASH).on_hover_text("Remove this static route").clicked() {
                            edits.push((dest.clone(), String::new()));
                        }
                        ui.end_row();
                    }
                });
            }
            // new route
            let pinned: Vec<&String> = stored.iter().map(|(d, _)| d).collect();
            let dests: Vec<String> = r.vertices.iter().filter(|v| v.as_str() != name && !pinned.contains(v)).cloned().collect();
            if dests.is_empty() {
                return;
            }
            ui.horizontal_wrapped(|ui| {
                let shown = if self.new_dest.is_empty() { "destination…".to_string() } else { self.new_dest.clone() };
                egui::ComboBox::from_id_salt(("sr-new-dest", name))
                    .selected_text(shown)
                    .width(ui.available_width().min(130.0))
                    .truncate()
                    .show_ui(ui, |ui| {
                        for d in &dests {
                            if ui.selectable_label(self.new_dest == *d, d).clicked() {
                                self.new_dest = d.clone();
                                self.new_hop = r.next_hop(name, d).map(str::to_string).unwrap_or_default();
                            }
                        }
                    });
                ui.label(icons::ARROW_RIGHT);
                let hops = if self.new_dest.is_empty() { Vec::new() } else { hops_for(&self.new_dest) };
                if !hops.contains(&self.new_hop) {
                    self.new_hop.clear();
                }
                let shown = if self.new_hop.is_empty() { "next hop…".to_string() } else { self.new_hop.clone() };
                ui.add_enabled_ui(!hops.is_empty(), |ui| {
                    egui::ComboBox::from_id_salt(("sr-new-hop", name))
                        .selected_text(shown)
                        .width(ui.available_width().min(130.0))
                        .truncate()
                        .show_ui(ui, |ui| {
                            for n in &hops {
                                ui.selectable_value(&mut self.new_hop, n.clone(), n);
                            }
                        });
                });
                let ready = !self.new_dest.is_empty() && !self.new_hop.is_empty();
                if ui.add_enabled(ready, egui::Button::new(format!("{} Pin", icons::PLUS))).on_hover_text("Add the static route").clicked()
                {
                    edits.push((std::mem::take(&mut self.new_dest), std::mem::take(&mut self.new_hop)));
                }
            });
            if !self.new_dest.is_empty() && hops_for(&self.new_dest).is_empty() {
                ui.label(
                    RichText::new(format!("{name} has no neighbour that can carry traffic to {}", self.new_dest))
                        .small()
                        .color(palette::WARNING),
                );
            }
        });
        if !edits.is_empty() {
            if let Some(cm) = st.project.conn.as_mut() {
                for (d, h) in edits {
                    routing::set_static_route(cm, name, &d, &h);
                }
            }
        }
    }
}

/// An integer QoS field (empty = default).
fn int_cell(ui: &mut Ui, x: &mut nerl_model::Router, field: &str, class: &str, default: &str, ok: impl Fn(i64) -> bool) {
    let stored = routing::qos_text(x, field, class);
    let mut buf = stored.clone().unwrap_or_default();
    let valid = buf.trim().is_empty() || routing::to_integer(&serde_json::Value::String(buf.clone())).is_some_and(&ok);
    ui.horizontal(|ui| {
        if text_field(ui, &mut buf, 90.0, valid, &format!("default {default}")).changed() {
            routing::set_qos(x, field, class, &buf);
        }
        if stored.is_some() && ui.small_button(icons::ARROW_COUNTER_CLOCKWISE).on_hover_text("Back to the default").clicked() {
            routing::set_qos(x, field, class, "");
        }
    });
}

/// The predicted table of one entity: destination, next hop, candidates, alternate.
pub fn routing_table(ui: &mut Ui, r: &Routing, name: &str) {
    if !r.ok && r.next_hops.get(name).is_none_or(|t| t.is_empty()) {
        ui.label(RichText::new("Fix the routing errors to see the table.").small().color(palette::WARNING));
        return;
    }
    let Some(table) = r.next_hops.get(name) else { return };
    let policy = r.policy(name);
    ui.label(
        RichText::new(format!(
            "{}  ·  {}",
            labels::value("router.policy", &policy.to_string()),
            nerl_theme::text::plural(table.len(), "destination")
        ))
        .small()
        .weak(),
    );
    let mode = ThemeMode::of_ui(ui);
    egui::Grid::new(("rt", name)).num_columns(4).spacing([10.0, 3.0]).striped(true).show(ui, |ui| {
        for h in ["Destination", "Next hop", "Equal-cost", "Alternate"] {
            ui.label(RichText::new(h).small().strong());
        }
        ui.end_row();
        for (dest, hop) in table {
            ui.label(RichText::new(dest).small());
            ui.horizontal(|ui| {
                ui.label(RichText::new(hop).small().color(palette::ink(mode, palette::SUCCESS)));
                if r.is_static(name, dest) {
                    ui.label(RichText::new(icons::PUSH_PIN).small()).on_hover_text("Static route");
                }
            });
            let c = r.candidates_of(name, dest);
            ui.label(RichText::new(if c.len() > 1 { c.join(", ") } else { "-".into() }).small().weak());
            match r.alternate(name, dest) {
                Some((via, p)) => ui
                    .label(RichText::new(format!("{via} ({})", p.as_str())).small().color(palette::ink(mode, palette::WARNING)))
                    .on_hover_text(match p {
                        routing::Protection::Node => "Avoids the next hop entirely (node protecting)",
                        routing::Protection::Link => "Avoids only the link to the next hop (link protecting)",
                    }),
                None => ui.label(RichText::new("-").small().weak()),
            };
            ui.end_row();
        }
    });
}
