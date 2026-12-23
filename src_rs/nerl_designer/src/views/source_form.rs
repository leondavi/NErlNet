//! Form for a source's driver arguments (`driver=udp;port=5555;shape=1x5x1`).

use crate::widgets;
use egui::{RichText, Ui};
use nerl_model::sensor::{self, SourceArgs};
use nerl_theme::palette;

/// Edit `args` in place. Returns `true` when changed.
pub fn args_form(ui: &mut Ui, id: &str, args: &mut String, sensor_type: bool) -> bool {
    let mut a = SourceArgs::parse(args);
    let before = a.clone();
    widgets::form_grid(ui, (id, "drv"), |ui| {
        widgets::row_label(ui, "Driver", "How the source obtains samples on its device");
        let mut drv = a.driver().unwrap_or("").to_string();
        let resp = egui::ComboBox::from_id_salt((id, "driver"))
            .selected_text(sensor::driver(&drv).map(|d| d.title).unwrap_or(if drv.is_empty() { "— choose —" } else { drv.as_str() }))
            .width(220.0)
            .show_ui(ui, |ui| {
                let mut ch = false;
                for d in sensor::DRIVERS {
                    if ui
                        .selectable_label(drv == d.name, d.title)
                        .on_hover_text(format!("{}\nJSON value: driver={}", d.help, d.name))
                        .clicked()
                    {
                        drv = d.name.to_string();
                        ch = true;
                    }
                }
                ch
            });
        if resp.inner == Some(true) {
            a.set("driver", &drv);
        }
        ui.end_row();
        if let Some(def) = sensor::driver(&drv) {
            for (k, default, help) in def.fields.iter().chain(sensor::COMMON_FIELDS.iter()) {
                let _ = help;
                widgets::field_label(ui, k);
                let mut v = a.get(k).to_string();
                let hint = if default.is_empty() { "required".to_string() } else { format!("default {default}") };
                if ui.add(egui::TextEdit::singleline(&mut v).desired_width(220.0).hint_text(hint)).on_hover_text(*help).changed() {
                    a.set(k, &v);
                }
                if (*k == "file" || *k == "path") && ui.small_button("…").on_hover_text("Browse").clicked() {
                    if let Some(p) = rfd::FileDialog::new().pick_file() {
                        a.set(k, &p.display().to_string());
                    }
                }
                ui.end_row();
            }
        }
    });
    // keys that are not part of the selected driver's form
    let known: Vec<&str> = sensor::driver(a.driver().unwrap_or(""))
        .map(|d| d.fields.iter().chain(sensor::COMMON_FIELDS.iter()).map(|f| f.0).collect())
        .unwrap_or_default();
    let extras: Vec<String> = a.values.keys().filter(|k| *k != "driver" && !known.contains(&k.as_str())).cloned().collect();
    if !extras.is_empty() {
        ui.label(RichText::new("Additional keys").small().weak());
        for k in extras {
            ui.horizontal(|ui| {
                ui.monospace(&k);
                let mut v = a.get(&k).to_string();
                if ui.text_edit_singleline(&mut v).changed() {
                    a.set(&k, &v);
                }
                if ui.small_button("\u{E4F8}").clicked() {
                    a.values.shift_remove(&k);
                }
            });
        }
    }
    ui.horizontal(|ui| {
        if ui.small_button("\u{E3D4} custom key").on_hover_text("Plugins can read any key=value").clicked() {
            let mut i = 1;
            while a.values.contains_key(&format!("key{i}")) {
                i += 1;
            }
            a.set(&format!("key{i}"), "value");
        }
    });
    if before != a {
        *args = a.format();
    }
    let mut raw = args.clone();
    ui.horizontal(|ui| {
        ui.label(RichText::new("args").small().weak());
        if ui.add(egui::TextEdit::singleline(&mut raw).font(egui::TextStyle::Monospace).desired_width(f32::INFINITY)).changed() {
            *args = raw.clone();
        }
    });
    if sensor_type || !args.trim().is_empty() {
        for p in SourceArgs::parse(args).problems() {
            if !sensor_type && p.contains("needs a 'driver'") {
                continue;
            }
            ui.label(RichText::new(format!("\u{E4E0} {p}")).small().color(palette::WARNING));
        }
    }
    ui.label(
        RichText::new("Wire precision is chosen per source piece in the experiment flow; the data type here only documents the driver.")
            .small()
            .weak(),
    );
    before.format() != SourceArgs::parse(args).format()
}
