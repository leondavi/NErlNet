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
    let mut r = egui::ComboBox::from_id_salt(id)
        .selected_text(defs::label(map, code))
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
    r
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
pub fn form_grid(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, add: impl FnOnce(&mut Ui)) {
    egui::Grid::new(id).num_columns(2).spacing([14.0, 8.0]).min_col_width(120.0).show(ui, add);
}

/// A form row label with optional tooltip.
pub fn row_label(ui: &mut Ui, text: &str, tooltip: &str) {
    let r = ui.label(RichText::new(text).color(ui.visuals().widgets.noninteractive.fg_stroke.color));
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

/// Multi-select of names shown as toggle chips; edits a list in place.
pub fn chip_multiselect(ui: &mut Ui, all: &[String], selected: &mut Vec<String>, color: Color32) -> bool {
    let mut changed = false;
    ui.horizontal_wrapped(|ui| {
        for name in all {
            let on = selected.contains(name);
            let text = RichText::new(name).color(if on { palette::WHITE } else { color });
            let b = egui::Button::new(text)
                .fill(if on { color.gamma_multiply(0.85) } else { Color32::TRANSPARENT })
                .stroke(egui::Stroke::new(1.0, color.gamma_multiply(0.7)))
                .corner_radius(egui::CornerRadius::same(10));
            if ui.add(b).clicked() {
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
    let r = ui.horizontal(|ui| {
        ui.spacing_mut().item_spacing.x = 4.0;
        ui.label(RichText::new(title).color(ui.visuals().widgets.noninteractive.fg_stroke.color));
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
        .selected_text(shown)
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
    r.on_hover_text(format!("JSON value: {value}"))
}

/// Combo over an enum map (codes) displayed with friendly labels.
pub fn code_combo(ui: &mut Ui, id: impl std::hash::Hash + std::fmt::Debug, field: &str, map: EnumMap, code: &mut String) -> Response {
    let codes: Vec<&str> = map.iter().map(|(_, c)| *c).collect();
    value_combo(ui, id, field, &codes, code)
}
