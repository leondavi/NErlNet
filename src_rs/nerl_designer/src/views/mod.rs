//! One module per page of the app.

pub mod advanced_settings;
pub mod cluster;
pub mod config;
pub mod diff;
pub mod experiment;
pub mod home;
pub mod json_preview;
pub mod library;
pub mod run;
pub mod source_form;
pub mod validation;
pub mod worker;

/// Standard page body: vignette background, padded, scrollable. Content
/// that is wider than the window (long names, small windows) scrolls
/// horizontally instead of being cut off.
pub fn page<R>(ui: &mut egui::Ui, id: &str, add: impl FnOnce(&mut egui::Ui) -> R) -> R {
    let mode = nerl_theme::ThemeMode::of_ui(ui);
    nerl_theme::paint::vignette(ui.painter(), ui.available_rect_before_wrap(), &nerl_theme::colors(mode), mode.is_dark());
    egui::ScrollArea::both()
        .id_salt(id)
        .auto_shrink([false, false])
        .show(ui, |ui| egui::Frame::new().inner_margin(egui::Margin::symmetric(26, 20)).show(ui, |ui| add(ui)).inner)
        .inner
}
