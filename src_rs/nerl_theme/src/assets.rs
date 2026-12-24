//! Embedded brand assets (generated from `NerlnetLogo.png` into `src_rs/assets/`).

use crate::ThemeMode;

pub const LOGO: &[u8] = include_bytes!("../../assets/nerlnet_logo.png");
/// The original logo on a white rounded card: the original colours stay
/// readable on dark backgrounds (the wordmark's "NERL" is black).
pub const LOGO_CARD: &[u8] = include_bytes!("../../assets/nerlnet_logo_card.png");
/// The circular "N" mark with a thin black outer ring: it keeps its outline
/// on light and dark backgrounds alike, so one image serves both themes.
pub const MARK_64: &[u8] = include_bytes!("../../assets/nerlnet_mark_64.png");
pub const MARK_128: &[u8] = include_bytes!("../../assets/nerlnet_mark_128.png");
pub const MARK_256: &[u8] = include_bytes!("../../assets/nerlnet_mark_256.png");
pub const APP_ICON: &[u8] = include_bytes!("../../assets/nerlnet_app_icon.png");

/// The full logo (mark + wordmark) in its original colours, on any background.
pub fn logo(mode: ThemeMode) -> egui::Image<'static> {
    match mode {
        ThemeMode::Dark => egui::Image::from_bytes("bytes://nerlnet_logo_card.png", LOGO_CARD),
        ThemeMode::Light => egui::Image::from_bytes("bytes://nerlnet_logo.png", LOGO),
    }
}

/// The circular "N" mark in its original colours (black outer ring), on any background.
pub fn mark(_mode: ThemeMode) -> egui::Image<'static> {
    egui::Image::from_bytes("bytes://nerlnet_mark_128.png", MARK_128)
}

/// Window/app icon (RGBA) for `egui::ViewportBuilder::with_icon`.
pub fn app_icon() -> egui::IconData {
    let img = image::load_from_memory_with_format(APP_ICON, image::ImageFormat::Png).expect("embedded icon decodes").into_rgba8();
    let (width, height) = img.dimensions();
    egui::IconData { rgba: img.into_raw(), width, height }
}
