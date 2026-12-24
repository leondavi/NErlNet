//! Form helpers used across views.
//!
//! Icons in UI strings throughout the app are Phosphor codepoints
//! (`\u{E…}` escapes, see `nerl_theme::icons` for their names).

use egui::{Color32, Response, RichText, Ui};
use nerl_model::defs::{self, EnumMap};
use nerl_theme::palette;

/// A combo box over an enum map, editing the code string.
/// Unknown codes are shown as `? (code)` and preserved.
pub fn enum_combo(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, map: EnumMap, code: &mut String) -> Response {
    let mut changed = false;
    let shown = defs::label(map, code);
    let mut r = egui::ComboBox::from_id_salt(id)
        .selected_text(shown.clone())
        .truncate()
        .show_ui(ui, |ui| {
            for (name, c) in map {
                if ui.selectable_label(code == c, format!("{name} ({c})")).clicked() && code != c {
                    *code = c.to_string();
                    changed = true;
                }
            }
        })
        .response;
    if changed {
        r.mark_changed();
    }
    r.on_hover_text(shown)
}

/// A single-line text edit that turns its border orange-red when `valid` is false.
pub fn text_field(ui: &mut Ui, value: &mut String, width: f32, valid: bool, hint: &str) -> Response {
    let mut te = egui::TextEdit::singleline(value).desired_width(width).hint_text(hint);
    if !valid {
        te = te.text_color(palette::ERROR);
    }
    let r = ui.add(te);
    if !valid {
        ui.painter().rect_stroke(
            r.rect.expand(1.0),
            egui::CornerRadius::same(7),
            egui::Stroke::new(1.2, palette::ERROR),
            egui::StrokeKind::Outside,
        );
    }
    r
}

/// [`text_field`] validated by `check`.
pub fn checked_field(ui: &mut Ui, value: &mut String, width: f32, check: fn(&str) -> bool, hint: &str) -> Response {
    let ok = check(value);
    text_field(ui, value, width, ok, hint)
}

/// A two-column form grid.
///
/// In a narrow container (the inspector) both columns are capped at half
/// the width: labels wrap and controls shrink instead of running past the
/// edge.
pub fn form_grid(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, add: impl FnOnce(&mut Ui)) {
    let w = ui.available_width();
    let narrow = w < NARROW_FORM;
    let mut g = egui::Grid::new(id).num_columns(2).spacing([14.0, 8.0]);
    if narrow {
        let col = narrow_col_width(w);
        g = g.min_col_width(col.min(120.0)).max_col_width(col);
    } else {
        g = g.min_col_width(120.0);
    }
    // field labels wrap at the column width only inside a narrow grid (elsewhere they
    // keep their natural width)
    let key = egui::Id::unique("nerl-narrow-form");
    let before = ui.ctx().data(|d| d.get_temp::<f32>(key)).unwrap_or(0.0);
    ui.ctx().data_mut(|d| d.insert_temp(key, if narrow { narrow_col_width(w) } else { 0.0 }));
    g.show(ui, add);
    ui.ctx().data_mut(|d| d.insert_temp(key, before));
}

/// Column width of the narrow form grid being laid out (see [`form_grid`]).
fn narrow_form_col(ui: &Ui) -> Option<f32> {
    ui.ctx().data(|d| d.get_temp::<f32>(egui::Id::unique("nerl-narrow-form"))).filter(|w| *w > 0.0)
}

/// Below this width [`form_grid`] caps its columns.
pub const NARROW_FORM: f32 = 400.0;

/// Width of each column of a narrow [`form_grid`].
pub fn narrow_col_width(available: f32) -> f32 {
    ((available - 14.0) / 2.0).max(60.0)
}

/// A form row label with optional tooltip.
pub fn row_label(ui: &mut Ui, text: &str, tooltip: &str) {
    let label = egui::Label::new(RichText::new(text).color(ui.visuals().widgets.noninteractive.fg_stroke.color));
    let r = match narrow_form_col(ui) {
        Some(w) => {
            ui.scope(|ui| {
                ui.set_max_width(w);
                ui.add(label.wrap())
            })
            .inner
        }
        None => ui.add(label.extend()),
    };
    if !tooltip.is_empty() {
        r.on_hover_text(tooltip);
    }
}

/// Coloured dot.
pub fn dot(ui: &mut Ui, color: Color32) {
    let (rect, _) = ui.allocate_exact_size(egui::vec2(10.0, 10.0), egui::Sense::hover());
    ui.painter().circle_filled(rect.center(), 4.5, color);
}

pub fn positive_int(s: &str) -> bool {
    s.trim().parse::<u64>().map(|n| n > 0).unwrap_or(false)
}

pub fn positive_float(s: &str) -> bool {
    s.trim().parse::<f64>().map(|n| n > 0.0).unwrap_or(false)
}

/// Multi-select of names shown as toggle chips; edits a list in place. Each
/// chip stays on one line (elided to the row width, full name on hover).
pub fn chip_multiselect(ui: &mut Ui, all: &[String], selected: &mut Vec<String>, color: Color32) -> bool {
    let mut changed = false;
    let mode = nerl_theme::ThemeMode::of_ui(ui);
    ui.horizontal_wrapped(|ui| {
        let row_w = ui.max_rect().width();
        for name in all {
            let on = selected.contains(name);
            let fill = if on { color.gamma_multiply(0.85) } else { Color32::TRANSPARENT };
            let text_col =
                if on { palette::on_accent(palette::mix(ui.visuals().panel_fill, color, 0.85)) } else { palette::ink(mode, color) };
            let font = egui::TextStyle::Button.resolve(ui.style());
            let need = ui.painter().layout_no_wrap(name.clone(), font, text_col).size().x + ui.spacing().button_padding.x * 2.0 + 2.0;
            if need > ui.available_width() && ui.available_width() < row_w - 1.0 {
                ui.end_row();
            }
            let w = need.min(ui.available_width().max(40.0));
            let b = egui::Button::new(RichText::new(name).color(text_col))
                .fill(fill)
                .stroke(egui::Stroke::new(1.0, color.gamma_multiply(0.7)))
                .corner_radius(egui::CornerRadius::same(10))
                .truncate();
            let r = ui.allocate_ui(egui::vec2(w, ui.spacing().interact_size.y), |ui| ui.add(b)).inner;
            if r.on_hover_text(name).clicked() {
                if on {
                    selected.retain(|x| x != name);
                } else {
                    selected.push(name.clone());
                }
                changed = true;
            }
        }
        if all.is_empty() {
            ui.weak("nothing to select");
        }
    });
    changed
}

/// A form label from the shared friendly-label table: title, muted unit,
/// tooltip with help and the JSON key.
pub fn field_label(ui: &mut Ui, key: &str) {
    let l = nerl_model::labels::field(key);
    let title = nerl_model::labels::title(key);
    // a wrapping label (not a wrapping layout, which would take the whole cell width):
    // it wraps only when a narrow form grid caps the column
    let col = narrow_form_col(ui);
    let r = ui.horizontal(|ui| {
        ui.spacing_mut().item_spacing.x = 4.0;
        let label = egui::Label::new(RichText::new(title).color(ui.visuals().widgets.noninteractive.fg_stroke.color));
        match col {
            Some(w) => {
                // title and unit share the column; the title wraps
                let unit_w = if l.unit.is_empty() { 0.0 } else { 40.0 };
                ui.set_max_width(w);
                ui.scope(|ui| {
                    ui.set_max_width((w - unit_w).max(40.0));
                    ui.add(label.wrap())
                });
            }
            None => {
                ui.add(label.extend());
            }
        }
        if !l.unit.is_empty() {
            ui.label(RichText::new(l.unit).small().weak());
        }
    });
    r.response.on_hover_text(nerl_model::labels::tooltip(key));
}

/// Placeholder text for a field (`e.g. 0.001`).
pub fn example(key: &str) -> String {
    let e = nerl_model::labels::field(key).example;
    if e.is_empty() {
        String::new()
    } else {
        format!("e.g. {e}")
    }
}

/// Combo over raw string choices displayed with friendly labels (raw value in the tooltip).
pub fn value_combo(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, field: &str, choices: &[&str], value: &mut String) -> Response {
    let mut changed = false;
    let shown = if value.is_empty() { "—".to_string() } else { nerl_model::labels::value(field, value) };
    let mut r = egui::ComboBox::from_id_salt(id)
        .selected_text(shown.clone())
        .truncate()
        .show_ui(ui, |ui| {
            for c in choices {
                let label = nerl_model::labels::value(field, c);
                if ui.selectable_label(value == c, label).on_hover_text(format!("JSON value: {c}")).clicked() && value != c {
                    *value = c.to_string();
                    changed = true;
                }
            }
        })
        .response;
    if changed {
        r.mark_changed();
    }
    r.on_hover_text(format!("{shown}\nJSON value: {value}"))
}

/// Combo over an enum map (codes) displayed with friendly labels.
pub fn code_combo(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, field: &str, map: EnumMap, code: &mut String) -> Response {
    let codes: Vec<&str> = map.iter().map(|(_, c)| *c).collect();
    value_combo(ui, id, field, &codes, code)
}

/// A selectable chip that stays on one line: it moves to the next row of a
/// wrapping layout when it does not fit, and is elided to the row width
/// (never wrapped onto several lines).
pub fn one_line_chip(ui: &mut Ui, selected: bool, text: &str) -> Response {
    let row_w = ui.max_rect().width();
    let font = egui::TextStyle::Button.resolve(ui.style());
    let pad = ui.spacing().button_padding.x * 2.0 + 2.0;
    let need = ui.painter().layout_no_wrap(text.to_owned(), font, Color32::WHITE).size().x + pad;
    if need > ui.available_width() && ui.available_width() < row_w - 1.0 {
        ui.end_row();
    }
    let w = need.min(ui.available_width().max(40.0));
    ui.allocate_ui(egui::vec2(w, ui.spacing().interact_size.y), |ui| ui.add(egui::Button::selectable(selected, text).truncate())).inner
}

#[cfg(test)]
mod layout_tests {
    use super::*;

    const LONG: &str = "worker_c0_00_convolutional_residual_network_v2_with_a_very_long_suffix";

    /// Chips never wrap onto several lines nor leave their column.
    #[test]
    fn chips_stay_on_one_line_inside_their_column() {
        nerl_theme::text::headless(true, |ui| {
            ui.allocate_ui(egui::vec2(260.0, 600.0), |ui| {
                ui.set_width(260.0);
                let left = ui.max_rect().left();
                let names: Vec<String> = vec![LONG.into(), "w1".into(), LONG.into(), "w2".into()];
                let mut sel = vec![names[0].clone()];
                ui.horizontal_wrapped(|ui| {
                    for n in &names {
                        let r = one_line_chip(ui, false, n);
                        assert!(r.rect.height() <= ui.spacing().interact_size.y + 1.0, "{n}: {:?}", r.rect);
                        assert!(r.rect.right() <= left + 261.0, "{n}: {:?}", r.rect);
                    }
                });
                let before = ui.cursor().top();
                chip_multiselect(ui, &names, &mut sel, palette::role::FED_CLIENT);
                // four chips: at most four single-line rows
                assert!(ui.cursor().top() - before <= 4.0 * (ui.spacing().interact_size.y + 8.0));
            });
        });
    }

    /// A-01: a narrow form grid (the inspector) never gets wider than its
    /// panel, even with long labels, units and a third cell; frames settle.
    #[test]
    fn narrow_form_grids_fit_their_panel() {
        for panel in [280.0f32, 312.0, 340.0] {
            let w = nerl_theme::text::headless_frames(true, egui::vec2(1100.0, 700.0), 5, |ui| {
                let mut out = 0.0;
                ui.allocate_ui(egui::vec2(panel, 600.0), |ui| {
                    ui.set_max_width(panel);
                    crate::views::cluster::fit_forms_to_width(ui);
                    let left = ui.max_rect().left();
                    form_grid(ui, "narrow", |ui| {
                        for key in ["rounds", "local_steps", "weighting", "on_wait", "buffer_batches"] {
                            field_label(ui, key);
                            let mut v = "By number of samples, a long selected value".to_string();
                            ui.add(egui::TextEdit::singleline(&mut v));
                            ui.end_row();
                        }
                        row_label(ui, "Local training steps per round", "");
                        let mut v = String::new();
                        value_combo(ui, "c", "weighting", &["num_samples", "uniform"], &mut v);
                        ui.end_row();
                    });
                    out = ui.min_rect().right() - left;
                });
                out
            });
            assert!(w <= panel + 0.5, "panel {panel}: form is {w} wide");
        }
    }

    /// A-01: the collaboration policy sections fit the inspector.
    #[test]
    fn collaboration_sections_fit_the_inspector() {
        let w = nerl_theme::text::headless_frames(true, egui::vec2(1100.0, 900.0), 5, |ui| {
            let mut out = 0.0;
            ui.allocate_ui(egui::vec2(312.0, 900.0), |ui| {
                ui.set_max_width(312.0);
                crate::views::cluster::fit_forms_to_width(ui);
                let left = ui.max_rect().left();
                let mut sections = indexmap::IndexMap::new();
                for name in nerl_model::collab::sections_for("federated") {
                    sections.insert(name.to_string(), indexmap::IndexMap::new());
                }
                for name in nerl_model::collab::sections_for("federated") {
                    crate::views::cluster::collab_panel::section_editor(ui, "t", name, &mut sections);
                }
                out = ui.min_rect().right() - left;
            });
            out
        });
        assert!(w <= 312.5, "collaboration sections are {w} wide in a 312-point inspector");
    }
}
