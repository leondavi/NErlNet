//! Embedded brand assets (generated from `NerlnetLogo.png` into `src_rs/assets/`).

use crate::ThemeMode;

pub const LOGO: &[u8] = include_bytes!("../../assets/nerlnet_logo.png");
pub const LOGO_DARK: &[u8] = include_bytes!("../../assets/nerlnet_logo_dark.png");
pub const MARK_64: &[u8] = include_bytes!("../../assets/nerlnet_mark_64.png");
pub const MARK_128: &[u8] = include_bytes!("../../assets/nerlnet_mark_128.png");
pub const MARK_256: &[u8] = include_bytes!("../../assets/nerlnet_mark_256.png");
pub const MARK_DARK_64: &[u8] = include_bytes!("../../assets/nerlnet_mark_dark_64.png");
pub const MARK_DARK_128: &[u8] = include_bytes!("../../assets/nerlnet_mark_dark_128.png");
pub const MARK_DARK_256: &[u8] = include_bytes!("../../assets/nerlnet_mark_dark_256.png");
pub const APP_ICON: &[u8] = include_bytes!("../../assets/nerlnet_app_icon.png");

/// The full logo (mark + wordmark) suitable for the mode's background.
pub fn logo(mode: ThemeMode) -> egui::Image<'static> {
    match mode {
        ThemeMode::Dark => egui::Image::from_bytes("bytes://nerlnet_logo_dark.png", LOGO_DARK),
        ThemeMode::Light => egui::Image::from_bytes("bytes://nerlnet_logo.png", LOGO),
    }
}

/// The circular "N" mark suitable for the mode's background.
pub fn mark(mode: ThemeMode) -> egui::Image<'static> {
    match mode {
        ThemeMode::Dark => egui::Image::from_bytes("bytes://nerlnet_mark_dark_128.png", MARK_DARK_128),
        ThemeMode::Light => egui::Image::from_bytes("bytes://nerlnet_mark_128.png", MARK_128),
    }
}

/// Window/app icon (RGBA) for `egui::ViewportBuilder::with_icon`.
pub fn app_icon() -> egui::IconData {
    let img = image::load_from_memory_with_format(APP_ICON, image::ImageFormat::Png).expect("embedded icon decodes").into_rgba8();
    let (width, height) = img.dimensions();
    egui::IconData { rgba: img.into_raw(), width, height }
}
