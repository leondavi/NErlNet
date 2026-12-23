//! Icon rendering guard: the bundled text fonts must not map Private Use Area
//! codepoints (they would shadow Phosphor icons), and Phosphor must provide the
//! icons both apps use.

use nerl_theme::fonts::{INTER_REGULAR, INTER_SEMIBOLD, JETBRAINS_MONO};
use nerl_theme::icons;

fn first_char(s: &str) -> char {
    s.chars().next().expect("icon")
}

#[test]
fn text_fonts_have_no_private_use_glyphs() {
    for (name, bytes) in [("Inter Regular", INTER_REGULAR), ("Inter SemiBold", INTER_SEMIBOLD), ("JetBrains Mono", JETBRAINS_MONO)] {
        let face = ttf_parser::Face::parse(bytes, 0).expect("font parses");
        let pua: Vec<u32> = (0xE000u32..=0xF8FF).filter(|cp| char::from_u32(*cp).and_then(|c| face.glyph_index(c)).is_some()).collect();
        assert!(pua.is_empty(), "{name} maps {} PUA codepoints (first U+{:04X}); they would shadow Phosphor icons", pua.len(), pua[0]);
    }
}

#[test]
fn phosphor_provides_the_icons_we_use() {
    let face = ttf_parser::Face::parse(egui_phosphor::Variant::Regular.font_bytes(), 0).expect("phosphor parses");
    for icon in [
        icons::ARROW_CLOCKWISE,
        icons::ARROWS_CLOCKWISE,
        icons::ARROW_COUNTER_CLOCKWISE,
        icons::CHART_LINE,
        icons::GRAPH,
        icons::BRAIN,
        icons::HANDSHAKE,
        icons::HARD_DRIVES,
        icons::DESKTOP_TOWER,
    ] {
        assert!(face.glyph_index(first_char(icon)).is_some(), "Phosphor lacks U+{:04X}", first_char(icon) as u32);
    }
}

/// Icons laid out in the Proportional family resolve to non-empty glyphs.
#[test]
fn icons_lay_out_in_ui_text() {
    let ctx = egui::Context::default();
    nerl_theme::fonts::install(&ctx);
    let text = format!("{}{}{}", icons::ARROW_CLOCKWISE, icons::ARROWS_CLOCKWISE, icons::CHART_LINE);
    let mut width = 0.0;
    for _ in 0..2 {
        // the first frame only loads the fonts
        let mut out = ctx.run_ui(Default::default(), |ui| {
            let g = ui.ctx().fonts_mut(|f| f.layout_no_wrap(text.clone(), egui::FontId::proportional(16.0), egui::Color32::WHITE));
            width = g.size().x;
        });
        out.textures_delta.clear();
    }
    assert!(width > 30.0, "icons collapsed to empty glyphs: width {width}");
}
