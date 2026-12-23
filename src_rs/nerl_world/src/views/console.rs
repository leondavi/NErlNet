//! A filterable, auto-scrolling log console.

use super::widgets::c;
use crate::console::{Level, LogBuffer};
use egui::{RichText, Ui};
use nerl_theme::palette;

fn level_color(l: Level, weak: egui::Color32) -> egui::Color32 {
    match l {
        Level::Error => palette::ERROR,
        Level::Warn => palette::WARNING,
        Level::Ok => palette::SUCCESS,
        Level::Debug => weak,
        Level::Info => weak,
    }
}

/// Draw `log` with a text filter and an errors-only toggle.
pub fn show(
    ui: &mut Ui,
    id: &str,
    log: &LogBuffer,
    filter: &mut String,
    errors_only: &mut bool,
    height: f32,
) {
    let col = c(ui);
    ui.horizontal(|ui| {
        ui.add(
            egui::TextEdit::singleline(filter)
                .hint_text("filter…")
                .desired_width(180.0),
        );
        ui.checkbox(errors_only, "warnings & errors only");
        ui.label(
            RichText::new(format!("{} lines", log.len()))
                .size(11.0)
                .color(col.text_faint),
        );
        ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
            if ui.small_button("Copy all").clicked() {
                ui.ctx().copy_text(log.to_text());
            }
        });
    });
    let needle = filter.to_lowercase();
    egui::Frame::new()
        .fill(col.bg)
        .corner_radius(egui::CornerRadius::same(8))
        .inner_margin(egui::Margin::same(8))
        .show(ui, |ui| {
            egui::ScrollArea::vertical()
                .id_salt(id)
                .max_height(height)
                .auto_shrink([false, false])
                .stick_to_bottom(true)
                .show(ui, |ui| {
                    for line in log.lines() {
                        if *errors_only && line.level < Level::Warn {
                            continue;
                        }
                        if !needle.is_empty()
                            && !line.text.to_lowercase().contains(&needle)
                            && !line.source.to_lowercase().contains(&needle)
                        {
                            continue;
                        }
                        ui.horizontal_wrapped(|ui| {
                            ui.spacing_mut().item_spacing.x = 6.0;
                            ui.label(
                                RichText::new(&line.time)
                                    .monospace()
                                    .size(11.0)
                                    .color(col.text_faint),
                            );
                            ui.label(
                                RichText::new(format!("{:>9}", line.source))
                                    .monospace()
                                    .size(11.0)
                                    .color(col.text_faint),
                            );
                            let color = if line.level == Level::Info {
                                col.text
                            } else {
                                level_color(line.level, col.text_weak)
                            };
                            ui.label(
                                RichText::new(&line.text)
                                    .monospace()
                                    .size(11.5)
                                    .color(color),
                            );
                        });
                    }
                    if log.is_empty() {
                        ui.label(RichText::new("No output yet.").color(col.text_faint));
                    }
                });
        });
}
