//! Step 2 – the optional data split (`partitioning`): how the rows of a phase
//! are divided between its sources. Keys the user does not touch are kept
//! exactly as loaded (types included).

use super::common::{self, faint, field_label, muted};
use egui::{CornerRadius, Frame, Margin, RichText, Sense, Stroke, Ui};
use indexmap::IndexMap;
use nerl_model::exp::PARTITION_METHODS;
use nerl_model::pyjson::scalar_to_string;
use nerl_model::Experiment;
use nerl_theme::palette::{self, alpha};
use nerl_theme::{colors, icons, widgets as tw, ThemeMode};
use serde_json::Value;

fn method_icon(m: &str) -> &'static str {
    match m {
        "contiguous" => icons::ROWS,
        "iid" => icons::SHUFFLE,
        "dirichlet" => icons::CHART_BAR,
        _ => icons::SQUARES_FOUR,
    }
}

/// Friendly description of a split method.
fn method_help(m: &str) -> &'static str {
    match m {
        "contiguous" => "Each source streams exactly the rows of its own slice",
        "iid" => "Rows are shuffled and dealt evenly: every source sees the same label mix",
        "dirichlet" => "Each source gets a different label mix (non-IID, tuned by α)",
        _ => "Rows sorted by label and dealt in shards: each source sees only a few labels",
    }
}

fn get(p: &IndexMap<String, Value>, k: &str) -> String {
    p.get(k).map(scalar_to_string).unwrap_or_default()
}

/// The data split card.
pub fn card(ui: &mut Ui, e: &mut Experiment) {
    let c = colors(ThemeMode::of_ui(ui));
    tw::card(ui, None, |ui| {
        ui.set_min_width(ui.available_width());
        let mut on = e.partitioning.is_some();
        ui.horizontal(|ui| {
            if toggle(ui, &mut on).on_hover_text(common::tip("partitioning")).changed() {
                e.partitioning =
                    on.then(|| IndexMap::from([("method".to_string(), Value::from("iid")), ("seed".to_string(), Value::from(7))]));
            }
            ui.label(RichText::new("Split the rows of each phase between its sources").color(c.text));
        });
        let Some(p) = &mut e.partitioning else {
            ui.add_space(4.0);
            ui.label(muted(ui, "Off: every source streams exactly the rows set on its data slices (first sample + number of batches)."));
            ui.add_space(2.0);
            ui.label(faint(
                ui,
                "Turn it on to shuffle the phase's rows or give each source a different label mix (federated learning experiments).",
            ));
            return;
        };
        ui.add_space(6.0);
        let method = get(p, "method");
        let w = ((ui.available_width() - 8.0) / 2.0).floor();
        egui::Grid::new("exp-split-methods").num_columns(2).spacing([8.0, 8.0]).show(ui, |ui| {
            for (i, (m, _)) in PARTITION_METHODS.iter().enumerate() {
                if method_card(ui, w, m, method_help(m), method == *m) {
                    p.insert("method".into(), Value::from(*m));
                }
                if i % 2 == 1 {
                    ui.end_row();
                }
            }
        });
        if !PARTITION_METHODS.iter().any(|(m, _)| *m == method) {
            ui.label(RichText::new(format!("{} Unknown method '{method}' — choose one above", icons::WARNING)).color(palette::ERROR));
        }
        ui.add_space(8.0);
        egui::Grid::new("exp-split-params").num_columns(2).spacing([14.0, 8.0]).min_col_width(130.0).show(ui, |ui| {
            if method == "dirichlet" {
                field_label(ui, "alpha");
                let mut a = get(p, "alpha").parse::<f64>().unwrap_or(0.5);
                ui.horizontal(|ui| {
                    if ui.add(egui::DragValue::new(&mut a).range(0.01..=100.0).speed(0.01).max_decimals(3)).changed() {
                        p.insert("alpha".into(), serde_json::Number::from_f64(a).map(Value::Number).unwrap_or(Value::from(0.5)));
                    }
                    ui.label(faint(
                        ui,
                        if a < 0.3 {
                            "very uneven label mix"
                        } else if a < 1.5 {
                            "uneven label mix"
                        } else {
                            "close to IID"
                        },
                    ));
                });
                ui.end_row();
            }
            if method == "shards" {
                field_label(ui, "shards_per_source");
                let mut n = get(p, "shards_per_source").parse::<u64>().unwrap_or(2);
                if ui.add(egui::DragValue::new(&mut n).range(1..=1000)).changed() {
                    p.insert("shards_per_source".into(), Value::from(n));
                }
                ui.end_row();
            }
            if method != "contiguous" {
                field_label(ui, "label_columns");
                ui.horizontal(|ui| {
                    let list = matches!(p.get("label_columns"), Some(Value::Array(_)));
                    let mut t = match p.get("label_columns") {
                        Some(Value::Array(a)) => a.iter().map(scalar_to_string).collect::<Vec<_>>().join(","),
                        Some(v) => scalar_to_string(v),
                        None => String::new(),
                    };
                    if ui
                        .add(egui::TextEdit::singleline(&mut t).desired_width(140.0).hint_text("auto"))
                        .on_hover_text("auto = the label columns; or column numbers / label names, comma separated")
                        .changed()
                    {
                        if t.trim().is_empty() {
                            p.shift_remove("label_columns");
                        } else if list {
                            let items = t
                                .split(',')
                                .map(str::trim)
                                .filter(|s| !s.is_empty())
                                .map(|s| s.parse::<i64>().map(Value::from).unwrap_or_else(|_| Value::from(s)))
                                .collect();
                            p.insert("label_columns".into(), Value::Array(items));
                        } else {
                            p.insert("label_columns".into(), Value::from(t.clone()));
                        }
                    }
                });
                ui.end_row();
                field_label(ui, "seed");
                ui.horizontal(|ui| {
                    let mut s = get(p, "seed").parse::<i64>().ok();
                    match &mut s {
                        Some(n) => {
                            if ui.add(egui::DragValue::new(n).range(0..=i64::MAX)).changed() {
                                p.insert("seed".into(), Value::from(*n));
                            }
                        }
                        None => {
                            ui.label(faint(ui, "random each run"));
                        }
                    }
                    if common::icon_button(ui, icons::DICE_FIVE, "Pick a new seed").clicked() {
                        let t = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.subsec_nanos()).unwrap_or(7);
                        p.insert("seed".into(), Value::from((t % 100_000) as i64));
                    }
                });
                ui.end_row();
                field_label(ui, "apply_to");
                let mut a = get(p, "apply_to");
                let shown = if a.is_empty() { common::value("apply_to", "training") } else { common::value("apply_to", &a) };
                egui::ComboBox::from_id_salt("exp-apply-to").selected_text(shown).show_ui(ui, |ui| {
                    for v in ["training", "all"] {
                        if ui.selectable_label(a == v || (a.is_empty() && v == "training"), common::value("apply_to", v)).clicked() {
                            a = v.to_string();
                            p.insert("apply_to".into(), Value::from(v));
                        }
                    }
                });
                ui.end_row();
                field_label(ui, "keep_order");
                let mut k = p.get("keep_order").and_then(Value::as_bool).unwrap_or(false);
                if ui.checkbox(&mut k, "").on_hover_text(common::tip("keep_order")).changed() {
                    p.insert("keep_order".into(), Value::from(k));
                }
                ui.end_row();
            }
        });
        if method != "contiguous" {
            ui.add_space(4.0);
            ui.label(faint(
                ui,
                "The rows of all data slices of a phase are pooled, then dealt to its sources; the dataset map shows the pool.",
            ));
        }
    });
}

/// Selectable method card.
fn method_card(ui: &mut Ui, w: f32, m: &str, help: &str, on: bool) -> bool {
    let c = colors(ThemeMode::of_ui(ui));
    let accent = c.accent_ink;
    let r = Frame::new()
        .fill(if on { alpha(accent, 24) } else { c.raised })
        .stroke(Stroke::new(if on { 1.4 } else { 1.0 }, if on { alpha(accent, 170) } else { c.hairline }))
        .corner_radius(CornerRadius::same(10))
        .inner_margin(Margin::symmetric(10, 8))
        .show(ui, |ui| {
            ui.set_width(w - 26.0);
            ui.set_height(52.0);
            ui.horizontal(|ui| {
                ui.label(RichText::new(method_icon(m)).size(16.0).color(if on { accent } else { c.text_weak }));
                ui.label(RichText::new(common::value("method", m)).strong().color(c.text));
            });
            ui.add(egui::Label::new(RichText::new(help).size(11.0).color(c.text_faint)).wrap());
        })
        .response;
    let r = ui.interact(r.rect, ui.scope_id().with(("split-method", m)), Sense::click()).on_hover_text(help);
    nerl_theme::widgets::focus_ring(ui, &r, 10.0);
    r.clicked()
}

/// A small switch.
fn toggle(ui: &mut Ui, on: &mut bool) -> egui::Response {
    let c = colors(ThemeMode::of_ui(ui));
    let size = egui::vec2(34.0, 18.0);
    let (rect, mut resp) = ui.allocate_exact_size(size, Sense::click());
    nerl_theme::widgets::focus_ring(ui, &resp, 9.0);
    if resp.clicked() {
        *on = !*on;
        resp.mark_changed();
    }
    let t = ui.ctx().animate_bool(resp.id, *on);
    let fill = nerl_theme::palette::mix(c.raised, c.accent, t);
    ui.painter().rect(rect, CornerRadius::same(9), fill, Stroke::new(1.0, c.border), egui::StrokeKind::Inside);
    let x = egui::lerp(rect.left() + 9.0..=rect.right() - 9.0, t);
    ui.painter().circle_filled(egui::pos2(x, rect.center().y), 6.5, palette::WHITE);
    resp
}
