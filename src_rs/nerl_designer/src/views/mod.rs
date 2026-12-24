//! One module per page of the app.

pub mod advanced_settings;
pub mod cluster;
pub mod config;
pub mod diff;
pub mod example_copy;
pub mod experiment;
pub mod home;
pub mod json_preview;
pub mod library;
pub mod new_cluster;
pub mod run;
pub mod source_form;
pub mod validation;
pub mod worker;

/// Standard page body: vignette background, padded, scrolling vertically.
/// The content width is the window's width every frame: views lay out to it
/// (wrap, elide, stack) instead of growing the page.
/// Horizontal padding of a [`page`].
pub const PAGE_MARGIN_X: f32 = 26.0;

pub fn page<R>(ui: &mut egui::Ui, id: &str, add: impl FnOnce(&mut egui::Ui) -> R) -> R {
    let mode = nerl_theme::ThemeMode::of_ui(ui);
    // the vignette's ellipses are larger than the page: clip them so they never wash over
    // panels above it (the sticky header of the Configuration page)
    let rect = ui.available_rect_before_wrap();
    nerl_theme::paint::vignette(&ui.painter().with_clip_rect(rect), rect, &nerl_theme::colors(mode), mode.is_dark());
    // vertical only: with horizontal scrolling the content width followed the widest
    // content of the previous frame, so a card that overflowed once pushed the page wider
    // for good (cards in columns ran past the window edge)
    egui::ScrollArea::vertical()
        .id_salt(id)
        .auto_shrink([false, false])
        .show(ui, |ui| {
            egui::Frame::new()
                .inner_margin(egui::Margin::symmetric(26, 20))
                .show(ui, |ui| {
                    // from the viewport, not from last frame's content: one overflowing
                    // widget must not widen every later row
                    ui.set_max_width((rect.width() - 2.0 * PAGE_MARGIN_X - 12.0).max(200.0));
                    add(ui)
                })
                .inner
        })
        .inner
}
