//! Bundled typefaces (all open licensed, see `src_rs/assets/fonts/*LICENSE*`):
//!
//! * Inter (Regular / SemiBold) — UI text, with tabular figures;
//! * JetBrains Mono — code, JSON and metrics;
//! * Phosphor — icon font, merged as a fallback so icons mix with text.

use egui::{FontData, FontDefinitions, FontFamily};
use std::sync::Arc;

pub const INTER_REGULAR: &[u8] = include_bytes!("../../assets/fonts/Inter-Regular.otf");
pub const INTER_SEMIBOLD: &[u8] = include_bytes!("../../assets/fonts/Inter-SemiBold.otf");
pub const JETBRAINS_MONO: &[u8] = include_bytes!("../../assets/fonts/JetBrainsMono-Regular.ttf");

/// Family for headings and emphasised labels.
pub fn heading_family() -> FontFamily {
    FontFamily::Name("semibold".into())
}

/// Install the Nerlnet font stack.
pub fn install(ctx: &egui::Context) {
    let mut fonts = FontDefinitions::default();
    fonts.font_data.insert("inter".into(), Arc::new(FontData::from_static(INTER_REGULAR)));
    fonts.font_data.insert("inter-semibold".into(), Arc::new(FontData::from_static(INTER_SEMIBOLD)));
    fonts.font_data.insert("jetbrains".into(), Arc::new(FontData::from_static(JETBRAINS_MONO)));
    fonts.families.entry(FontFamily::Proportional).or_default().insert(0, "inter".into());
    fonts.families.entry(FontFamily::Monospace).or_default().insert(0, "jetbrains".into());
    // semibold family: Inter SemiBold, then the proportional fallbacks
    let mut semi = vec!["inter-semibold".to_string()];
    semi.extend(fonts.families.get(&FontFamily::Proportional).cloned().unwrap_or_default().into_iter().filter(|f| f != "inter"));
    fonts.families.insert(heading_family(), semi);
    egui_phosphor::add_to_fonts(&mut fonts, egui_phosphor::Variant::Regular);
    // Icons right after the primary face of every family. (The bundled Inter
    // and JetBrains Mono have their private-use-area mappings removed, so they
    // never shadow Phosphor codepoints.)
    for fam in [FontFamily::Proportional, FontFamily::Monospace, heading_family()] {
        if let Some(list) = fonts.families.get_mut(&fam) {
            list.retain(|f| f != "phosphor");
            list.insert(1.min(list.len()), "phosphor".into());
        }
    }
    ctx.set_fonts(fonts);
}
