//! Inspector for a collaboration (federated / hierarchical / gossip / fusion).

use crate::state::{Selection, State};
use crate::widgets::{chip_multiselect, form_grid, row_label};
use egui::{RichText, Ui};
use indexmap::IndexMap;
use nerl_model::collab::{self, default_token, Collaboration, FieldKind, Strategy};
use nerl_model::pyjson::scalar_to_string;
use nerl_theme::{palette, widgets as tw};
use serde_json::Value;

/// Paradigm → accent colour of its hull on the canvas.
pub fn paradigm_color(p: &str) -> egui::Color32 {
    match p {
        "hierarchical" => palette::role::API_SERVER,
        "gossip" => palette::role::SOURCE,
        "fusion" => palette::WARNING,
        _ => palette::role::FED_SERVER,
    }
}

/// Write `text` into a JSON value of the right type.
fn typed(kind: FieldKind, text: &str) -> Value {
    match kind {
        FieldKind::Int => text.trim().parse::<i64>().map(Value::from).unwrap_or_else(|_| Value::from(text)),
        FieldKind::Float => {
            text.trim().parse::<f64>().ok().and_then(serde_json::Number::from_f64).map(Value::Number).unwrap_or_else(|| Value::from(text))
        }
        FieldKind::Bool => Value::Bool(text == "true"),
        FieldKind::Choice(_) => Value::from(text),
    }
}

/// Edit one section; absent keys show their default and are written on edit.
pub fn section_editor(ui: &mut Ui, id: &str, name: &str, sections: &mut IndexMap<String, IndexMap<String, Value>>) {
    let fields = collab::section_fields(name);
    let present = sections.contains_key(name);
    let title = if present {
        format!("{}  ·  set", collab::section_title(name))
    } else {
        format!("{}  ·  runtime defaults", collab::section_title(name))
    };
    egui::CollapsingHeader::new(RichText::new(title).strong()).id_salt((id, name)).default_open(present).show(ui, |ui| {
        ui.label(RichText::new(format!("JSON section “{name}”")).small().weak());
        form_grid(ui, (id, name, "g"), |ui| {
            for f in fields {
                // labels by "section.key" first: round.mode and privacy.mode are both "mode"
                let label_key = format!("{name}.{}", f.key);
                crate::widgets::field_label(ui, &label_key);
                let cur = sections.get(name).and_then(|s| s.get(f.key)).map(scalar_to_string);
                let shown = cur.clone().unwrap_or_else(|| f.default.to_string());
                let mut new: Option<String> = None;
                match f.kind {
                    FieldKind::Bool => {
                        let mut b = shown == "true";
                        if ui.checkbox(&mut b, "").on_hover_text(f.help).changed() {
                            new = Some(b.to_string());
                        }
                    }
                    FieldKind::Choice(opts) => {
                        let label = nerl_model::labels::value(&label_key, &shown);
                        egui::ComboBox::from_id_salt((id, name, f.key)).selected_text(label).truncate().show_ui(ui, |ui| {
                            for o in opts {
                                if ui
                                    .selectable_label(shown == *o, nerl_model::labels::value(&label_key, o))
                                    .on_hover_text(format!("JSON value: {o}"))
                                    .clicked()
                                {
                                    new = Some(o.to_string());
                                }
                            }
                        });
                    }
                    _ => {
                        let mut t = cur.clone().unwrap_or_default();
                        if ui
                            .add(egui::TextEdit::singleline(&mut t).desired_width(110.0).hint_text(format!("{} (default)", f.default)))
                            .on_hover_text(f.help)
                            .changed()
                        {
                            new = Some(t);
                        }
                    }
                }
                if let Some(v) = new {
                    let sec = sections.entry(name.to_string()).or_default();
                    if v.is_empty() {
                        sec.shift_remove(f.key);
                    } else {
                        sec.insert(f.key.to_string(), typed(f.kind, &v));
                    }
                }
                ui.end_row();
            }
        });
        if present
            && ui.small_button("Use the runtime defaults").on_hover_text(format!("Remove the “{name}” section from the file")).clicked()
        {
            sections.shift_remove(name);
        }
    });
}

/// Strategy chooser with parameter form.
pub fn strategy_editor(ui: &mut Ui, id: &str, paradigm: &str, strategy: &mut Option<Strategy>) {
    let options = collab::strategies_for(paradigm);
    let s = strategy.get_or_insert_with(|| Strategy { name: options[0].into(), ..Default::default() });
    form_grid(ui, (id, "strategy"), |ui| {
        row_label(ui, "Strategy", "How the server combines client updates");
        egui::ComboBox::from_id_salt((id, "strat"))
            .selected_text(nerl_model::labels::value("strategy", &s.name))
            .width(ui.available_width().min(180.0))
            .truncate()
            .show_ui(ui, |ui| {
                for n in options {
                    if ui
                        .selectable_label(s.name == *n, nerl_model::labels::value("strategy", n))
                        .on_hover_text(collab::strategy_help(n))
                        .clicked()
                    {
                        s.name = n.to_string();
                    }
                }
            });
        ui.end_row();
        for (k, d, h) in collab::strategy_params(&s.name) {
            let _ = h;
            crate::widgets::field_label(ui, &format!("strategy.{k}"));
            let mut t = s.params.get(*k).map(scalar_to_string).unwrap_or_default();
            if ui.add(egui::TextEdit::singleline(&mut t).desired_width(110.0).hint_text(format!("{d} (default)"))).changed() {
                if t.is_empty() {
                    s.params.shift_remove(*k);
                } else {
                    // f and m are counts: the runtime wants integers
                    let kind = if matches!(*k, "f" | "m") { FieldKind::Int } else { FieldKind::Float };
                    s.params.insert(k.to_string(), typed(kind, &t));
                }
            }
            ui.end_row();
        }
    });
    ui.label(RichText::new(collab::strategy_help(&s.name)).small().weak());
}

fn single_select(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, all: &[String], slot: &mut Option<Vec<String>>) {
    let cur = slot.as_ref().and_then(|v| v.first()).cloned().unwrap_or_default();
    egui::ComboBox::from_id_salt(id).selected_text(if cur.is_empty() { "— choose —".into() } else { cur.clone() }).show_ui(ui, |ui| {
        for w in all {
            if ui.selectable_label(&cur == w, w).clicked() {
                *slot = Some(vec![w.clone()]);
            }
        }
    });
}

pub fn show(ui: &mut Ui, st: &mut State, idx: usize) {
    let reveal_tiles = std::mem::take(&mut st.reveal_tiles);
    let Some(dc) = st.project.dc.as_mut() else { return };
    if idx >= dc.collaborations.len() {
        st.selection = Selection::None;
        return;
    }
    let workers: Vec<String> = dc.workers.iter().map(|w| w.name.clone()).collect();
    let c: &mut Collaboration = &mut dc.collaborations[idx];
    let color = paradigm_color(&c.paradigm);
    ui.horizontal(|ui| {
        ui.label(RichText::new("\u{E582}").size(18.0));
        ui.label(RichText::new(&c.name).strong().size(16.0));
        tw::badge(ui, &c.paradigm, color);
    });
    ui.label(RichText::new(collab::paradigm_help(&c.paradigm)).small().weak());
    ui.add_space(4.0);
    form_grid(ui, ("collab", idx), |ui| {
        row_label(ui, "Name", "Unique collaboration name");
        ui.text_edit_singleline(&mut c.name);
        ui.end_row();
        row_label(ui, "Paradigm", "federated · hierarchical · gossip · fusion");
        let before = c.paradigm.clone();
        egui::ComboBox::from_id_salt(("par", idx)).selected_text(nerl_model::labels::value("paradigm", &c.paradigm)).show_ui(ui, |ui| {
            for p in collab::PARADIGMS {
                ui.selectable_value(&mut c.paradigm, p.to_string(), nerl_model::labels::value("paradigm", p))
                    .on_hover_text(collab::paradigm_help(p));
            }
        });
        if c.paradigm != before {
            // keep members, re-shape roles for the new paradigm
            let members = c.trainers();
            let fresh = Collaboration::new(&c.name, &c.paradigm);
            c.roles = fresh.roles;
            match c.paradigm.as_str() {
                "federated" => c.roles.clients = Some(members),
                "gossip" => c.roles.peers = Some(members),
                "fusion" => c.roles.members = Some(members),
                _ => {}
            }
            if c.strategy.is_none() {
                c.strategy = fresh.strategy;
            }
        }
        ui.end_row();
        row_label(
            ui,
            "Group id",
            "Tags the messages of this collaboration (JSON key token). Default: the first 5 hex characters of sha256(name)",
        );
        let mut t = c.token.clone().unwrap_or_default();
        if ui.add(egui::TextEdit::singleline(&mut t).desired_width(110.0).hint_text(format!("{} (auto)", default_token(&c.name)))).changed()
        {
            c.token = if t.is_empty() { None } else { Some(t) };
        }
        ui.end_row();
    });
    ui.add_space(6.0);
    tw::caption(ui, "Roles");
    let r = &mut c.roles;
    match c.paradigm.as_str() {
        "federated" => {
            ui.horizontal(|ui| {
                ui.label("Server");
                single_select(ui, ("srv", idx), &workers, &mut r.server);
            });
            ui.label("Clients");
            let server = r.server.as_ref().and_then(|s| s.first()).cloned().unwrap_or_default();
            let candidates: Vec<String> = workers.iter().filter(|w| **w != server).cloned().collect();
            let mut l = r.clients.clone().unwrap_or_default();
            if chip_multiselect(ui, &candidates, &mut l, palette::role::FED_CLIENT) {
                r.clients = Some(l);
            }
        }
        "hierarchical" => {
            ui.horizontal(|ui| {
                ui.label("Global server");
                single_select(ui, ("gsrv", idx), &workers, &mut r.server);
            });
            let aggs = r.aggregators.get_or_insert_with(IndexMap::new);
            let mut remove = None;
            for (agg, kids) in aggs.iter_mut() {
                egui::Frame::new().stroke(egui::Stroke::new(1.0, color.gamma_multiply(0.5))).corner_radius(8).inner_margin(8).show(
                    ui,
                    |ui| {
                        ui.horizontal(|ui| {
                            ui.label(RichText::new(format!("Aggregator {agg}")).strong());
                            if ui.small_button("\u{E4F8}").clicked() {
                                remove = Some(agg.clone());
                            }
                        });
                        chip_multiselect(ui, &workers, kids, palette::role::FED_CLIENT);
                    },
                );
            }
            if let Some(a) = remove {
                aggs.shift_remove(&a);
            }
            let free: Vec<String> = workers.iter().filter(|w| !aggs.contains_key(*w)).cloned().collect();
            egui::ComboBox::from_id_salt(("addagg", idx)).selected_text("\u{E3D4} add aggregator…").show_ui(ui, |ui| {
                for w in free {
                    if ui.selectable_label(false, &w).clicked() {
                        aggs.insert(w, Vec::new());
                    }
                }
            });
        }
        "gossip" => {
            ui.label("Peers");
            let mut l = r.peers.clone().unwrap_or_default();
            if chip_multiselect(ui, &workers, &mut l, palette::role::FED_CLIENT) {
                r.peers = Some(l);
            }
        }
        "fusion" => {
            ui.label("Members");
            let mut l = r.members.clone().unwrap_or_default();
            if chip_multiselect(ui, &workers, &mut l, palette::role::FED_CLIENT) {
                r.members = Some(l);
            }
            ui.horizontal(|ui| {
                ui.label("Fuser");
                single_select(ui, ("fuser", idx), &workers, &mut r.fuser);
            });
        }
        _ => {}
    }
    if c.paradigm != "gossip" {
        ui.add_space(6.0);
        tw::caption(ui, if c.paradigm == "fusion" { "Fusion method" } else { "Aggregation" });
        let paradigm = c.paradigm.clone();
        strategy_editor(ui, &format!("cs{idx}"), &paradigm, &mut c.strategy);
    }
    ui.add_space(6.0);
    tw::caption(ui, "Rounds & policies");
    for s in collab::sections_for(&c.paradigm) {
        if s == nerl_model::tiles::KEY {
            if reveal_tiles {
                ui.scroll_to_cursor(Some(egui::Align::TOP));
            }
            super::tiles_panel::editor(ui, idx, c);
        } else {
            section_editor(ui, &format!("sec{idx}"), s, &mut c.sections);
        }
    }
    ui.add_space(10.0);
    if ui.button(RichText::new("\u{E4A6} Delete collaboration").color(palette::ERROR)).clicked() {
        dc.collaborations.remove(idx);
        st.selection = Selection::None;
    }
}
