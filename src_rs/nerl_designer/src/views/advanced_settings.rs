//! Advanced cluster settings (`nerlnetSettings` transport, flow control,
//! queue limits, results, worker batch timeout, routing and failover). The schema, defaults and
//! rules come from `nerl_model::nerl_settings`; labels from `nerl_model::labels`.
//! An empty field means "use the runtime default" and removes the key.

use crate::widgets::form_grid;
use egui::{RichText, Ui};
use nerl_model::labels;
use nerl_model::nerl_settings::{self as ns, Kind, Spec};
use nerl_model::Settings;
use nerl_theme::{icons, palette};

/// A collapsible "Advanced cluster settings" section. `open` forces the
/// state for one frame (`Some(true)` to reveal it).
pub fn collapsible(ui: &mut Ui, id: &str, settings: &mut Settings, open: bool) {
    collapsible_focus(ui, id, settings, open, None);
}

/// [`collapsible`] that scrolls to one group (`routing`, `transport`, …) when `open`.
pub fn collapsible_focus(ui: &mut Ui, id: &str, settings: &mut Settings, open: bool, focus: Option<&str>) {
    let set = ns::SPECS.iter().filter(|s| ns::get(&settings.extras, s.path).is_some()).count();
    let errors = ns::errors(&settings.extras).len();
    let mut title = format!("{} Advanced cluster settings", icons::SLIDERS);
    if set > 0 {
        title.push_str(&format!("  ·  {set} changed"));
    }
    if errors > 0 {
        title.push_str(&format!("  ·  {errors} invalid"));
    }
    let mut header = egui::CollapsingHeader::new(RichText::new(title).strong()).id_salt((id, "advanced-settings"));
    if open {
        header = header.open(Some(true));
    }
    header.show(ui, |ui| form(ui, id, settings, if open { focus } else { None }));
}

/// The full form, grouped like `nerlSettings:schema/0`.
/// `focus` scrolls to one group.
pub fn form(ui: &mut Ui, id: &str, settings: &mut Settings, focus: Option<&str>) {
    ui.label(
        RichText::new(
            "Transport, flow control, results and routing tuning of the runtime. Leave a field empty to use the default shown in grey.",
        )
        .small()
        .weak(),
    );
    ui.add_space(4.0);
    // one grid for every group: the value column lines up across the page
    form_grid(ui, (id, "advanced"), |ui| {
        for (gid, gtitle) in ns::GROUPS.iter() {
            let r = ui.label(RichText::new(*gtitle).strong());
            if focus == Some(*gid) {
                r.scroll_to_me(Some(egui::Align::TOP));
            }
            ui.end_row();
            for spec in ns::SPECS.iter().filter(|s| s.group == *gid) {
                row(ui, id, &mut settings.extras, spec);
            }
        }
    });
    for (path, why) in ns::errors(&settings.extras) {
        ui.label(RichText::new(format!("{} {path}: {why}", icons::WARNING)).small().color(palette::ERROR));
    }
    let unknown = ns::unknown_keys(&settings.extras);
    if !unknown.is_empty() {
        ui.label(
            RichText::new(format!("Other settings (ignored by the runtime, kept in the file): {}", unknown.join(", "))).small().weak(),
        );
    }
}

fn label(ui: &mut Ui, spec: &Spec) {
    let key = spec.label_key();
    let l = labels::field(&key);
    let r = ui.horizontal(|ui| {
        ui.spacing_mut().item_spacing.x = 4.0;
        ui.label(RichText::new(labels::title(&key)).color(ui.visuals().widgets.noninteractive.fg_stroke.color));
        if !l.unit.is_empty() {
            ui.label(RichText::new(l.unit).small().weak());
        }
    });
    let mut tip = String::from(l.help);
    if !l.unit.is_empty() {
        tip.push_str(&format!(" ({})", l.unit));
    }
    tip.push_str(&format!("\nDefault: {}\nJSON key: {}", shown_value(spec, spec.default), spec.json_path()));
    r.response.on_hover_text(tip);
}

/// A value as shown to the user (friendly enum labels, on/off).
fn shown_value(spec: &Spec, raw: &str) -> String {
    match spec.kind {
        Kind::Bool => if raw == "true" { "on" } else { "off" }.to_string(),
        Kind::Enum(_) => labels::value(&spec.label_key(), raw),
        _ => raw.to_string(),
    }
}

fn row(ui: &mut Ui, id: &str, extras: &mut nerl_model::dc::Extras, spec: &Spec) {
    label(ui, spec);
    let stored = ns::get_text(extras, spec.path);
    let valid = ns::get(extras, spec.path).is_none_or(|v| ns::convert(spec.kind, v).is_ok());
    let key = spec.label_key();
    ui.horizontal(|ui| {
        match spec.kind {
            Kind::PosInt | Kind::NonNegInt | Kind::IntRange(..) => {
                let mut buf = stored.clone().unwrap_or_default();
                let hint = format!("default {}", spec.default);
                if crate::widgets::text_field(ui, &mut buf, 150.0, valid, &hint).changed() {
                    // refused only when a parent key is not an object (listed under the form)
                    ns::set(extras, spec, &buf);
                }
            }
            Kind::Bool | Kind::Enum(_) => {
                let choices: Vec<&str> = match spec.kind {
                    Kind::Enum(values) => values.to_vec(),
                    _ => vec!["true", "false"],
                };
                let current = stored.as_deref().map(|v| v.trim().to_lowercase());
                let selected = match &current {
                    None => format!("Default ({})", shown_value(spec, spec.default)),
                    Some(v) if choices.contains(&v.as_str()) => shown_value(spec, v),
                    Some(v) => format!("? {v}"),
                };
                let text = if valid { RichText::new(selected) } else { RichText::new(selected).color(palette::ERROR) };
                egui::ComboBox::from_id_salt((id, key.as_str())).selected_text(text).width(200.0).show_ui(ui, |ui| {
                    if ui.selectable_label(current.is_none(), format!("Default ({})", shown_value(spec, spec.default))).clicked() {
                        ns::reset(extras, spec);
                    }
                    for c in &choices {
                        if ui
                            .selectable_label(current.as_deref() == Some(*c), shown_value(spec, c))
                            .on_hover_text(format!("JSON value: {c}"))
                            .clicked()
                        {
                            ns::set(extras, spec, c);
                        }
                    }
                });
            }
        }
        if stored.is_some() && ui.small_button(icons::ARROW_COUNTER_CLOCKWISE).on_hover_text("Back to the default").clicked() {
            ns::reset(extras, spec);
        }
    });
    ui.end_row();
}
