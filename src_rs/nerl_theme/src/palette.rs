//! Brand palette — "mission control" edition.
//!
//! Nerlnet crimson (`#A90533`, from the logo) is the primary accent and glow.
//! Cool secondary accents carry meaning: cyan = data flow, violet = federated
//! synchronisation, amber = warnings. Errors use an orange-red distinct from
//! the brand crimson. Dark is the hero theme; light is fully supported.

use egui::Color32;

/// Nerlnet crimson (logo).
pub const CRIMSON: Color32 = Color32::from_rgb(0xA9, 0x05, 0x33);
pub const CRIMSON_HOVER: Color32 = Color32::from_rgb(0xC4, 0x12, 0x3F);
pub const CRIMSON_PRESSED: Color32 = Color32::from_rgb(0x8A, 0x04, 0x29);
/// The brand crimson lightened (mixed with white, same hue) to 5:1 on the
/// dark card surface: crimson text and thin lines in dark mode.
pub const CRIMSON_INK_DARK: Color32 = Color32::from_rgb(0xCB, 0x69, 0x85);
/// Card surface of the dark theme (glass over the background), the
/// reference for readable text colours.
pub const DARK_CARD: Color32 = Color32::from_rgb(0x16, 0x16, 0x1C);
/// Bright crimson used only for glows and highlights (never text).
pub const CRIMSON_GLOW: Color32 = Color32::from_rgb(0xFF, 0x33, 0x66);
pub const BLACK: Color32 = Color32::from_rgb(0, 0, 0);
pub const WHITE: Color32 = Color32::from_rgb(0xFF, 0xFF, 0xFF);

/// Data flow (batches, streams).
pub const CYAN: Color32 = Color32::from_rgb(0x22, 0xD3, 0xEE);
/// Federated / collaborative synchronisation.
pub const VIOLET: Color32 = Color32::from_rgb(0x8B, 0x5C, 0xF6);
pub const AMBER: Color32 = Color32::from_rgb(0xF5, 0x9E, 0x0B);

pub const SUCCESS: Color32 = Color32::from_rgb(0x34, 0xD3, 0x99);
pub const WARNING: Color32 = AMBER;
pub const ERROR: Color32 = Color32::from_rgb(0xFB, 0x70, 0x3C);
pub const INFO: Color32 = Color32::from_rgb(0x60, 0xA5, 0xFA);

/// Colours of Nerlnet roles, used consistently in every diagram.
pub mod role {
    use egui::Color32;
    /// The cluster authority: the official Nerlnet crimson (the only red on
    /// the cluster canvas).
    pub const MAIN_SERVER: Color32 = super::CRIMSON;
    pub const API_SERVER: Color32 = Color32::from_rgb(0xA7, 0x8B, 0xFA);
    pub const ROUTER: Color32 = Color32::from_rgb(0x94, 0xA3, 0xB8);
    pub const SOURCE: Color32 = super::CYAN;
    pub const CLIENT: Color32 = Color32::from_rgb(0x60, 0xA5, 0xFA);
    /// Client spheres: a deeper blue than the UI's client colour, so a client
    /// never looks like a source (cyan) or the API endpoint (violet), also
    /// under deuteranopia, protanopia and tritanopia (CIELAB distance >= 20
    /// to every other sphere colour in all four visions).
    pub const CLIENT_SPHERE: Color32 = Color32::from_rgb(0x1F, 0x5B, 0xE0);
    pub const WORKER: Color32 = super::AMBER;
    pub const FED_SERVER: Color32 = Color32::from_rgb(0xF4, 0x72, 0xB6);
    pub const FED_CLIENT: Color32 = Color32::from_rgb(0xC0, 0x84, 0xFC);
    pub const AGGREGATOR: Color32 = Color32::from_rgb(0x81, 0x8C, 0xF8);
    pub const DEVICE: Color32 = Color32::from_rgb(0x64, 0x74, 0x8B);
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum ThemeMode {
    #[default]
    Dark,
    Light,
}

impl ThemeMode {
    pub fn toggled(self) -> ThemeMode {
        match self {
            ThemeMode::Dark => ThemeMode::Light,
            ThemeMode::Light => ThemeMode::Dark,
        }
    }

    pub fn is_dark(self) -> bool {
        self == ThemeMode::Dark
    }

    pub fn of(ctx: &egui::Context) -> ThemeMode {
        if ctx.global_style().visuals.dark_mode {
            ThemeMode::Dark
        } else {
            ThemeMode::Light
        }
    }

    pub fn of_ui(ui: &egui::Ui) -> ThemeMode {
        if ui.visuals().dark_mode {
            ThemeMode::Dark
        } else {
            ThemeMode::Light
        }
    }
}

/// Resolved surface / text colours for a mode.
#[derive(Clone, Copy, Debug)]
pub struct Colors {
    /// Deepest background (canvas, window).
    pub bg: Color32,
    /// Background at the vignette centre.
    pub bg_center: Color32,
    /// Opaque panel colour.
    pub panel: Color32,
    /// Translucent "glass" surface.
    pub glass: Color32,
    /// Stronger glass for raised elements (inputs, hovered rows).
    pub raised: Color32,
    pub border: Color32,
    /// Very faint hairline.
    pub hairline: Color32,
    pub text: Color32,
    pub text_weak: Color32,
    pub text_faint: Color32,
    pub accent: Color32,
    pub accent_hover: Color32,
    pub accent_pressed: Color32,
    pub glow: Color32,
    /// Subtle crimson tint for selected rows.
    pub accent_soft: Color32,
    /// The brand crimson as text or a thin line: `CRIMSON` on light
    /// surfaces, a tint of it that reaches 4.5:1 on dark ones (crimson
    /// itself is 2.4:1 there). Never `CRIMSON_GLOW`, which is for glows only.
    pub accent_ink: Color32,
    pub grid: Color32,
    pub shadow: Color32,
}

pub fn colors(mode: ThemeMode) -> Colors {
    match mode {
        ThemeMode::Dark => Colors {
            bg: Color32::from_rgb(0x07, 0x07, 0x0A),
            bg_center: Color32::from_rgb(0x12, 0x12, 0x1A),
            panel: Color32::from_rgb(0x0E, 0x0E, 0x14),
            glass: Color32::from_rgba_unmultiplied(255, 255, 255, 11),
            raised: Color32::from_rgba_unmultiplied(255, 255, 255, 18),
            border: Color32::from_rgba_unmultiplied(255, 255, 255, 30),
            hairline: Color32::from_rgba_unmultiplied(255, 255, 255, 16),
            text: Color32::from_rgb(0xEE, 0xEF, 0xF4),
            text_weak: Color32::from_rgb(0xA6, 0xA9, 0xB8),
            // 5.6:1 on dark cards (WCAG AA for small text)
            text_faint: Color32::from_rgb(0x8A, 0x8F, 0xA3),
            accent: CRIMSON,
            accent_hover: CRIMSON_HOVER,
            accent_pressed: CRIMSON_PRESSED,
            glow: CRIMSON_GLOW,
            accent_soft: Color32::from_rgba_unmultiplied(0xA9, 0x05, 0x33, 90),
            accent_ink: CRIMSON_INK_DARK,
            grid: Color32::from_rgba_unmultiplied(0x8C, 0x9C, 0xFF, 26),
            shadow: Color32::from_black_alpha(150),
        },
        ThemeMode::Light => Colors {
            bg: Color32::from_rgb(0xF1, 0xF2, 0xF6),
            bg_center: Color32::from_rgb(0xFC, 0xFC, 0xFE),
            panel: Color32::from_rgb(0xFF, 0xFF, 0xFF),
            glass: Color32::from_rgba_unmultiplied(255, 255, 255, 200),
            raised: Color32::from_rgba_unmultiplied(20, 24, 40, 12),
            border: Color32::from_rgba_unmultiplied(20, 24, 40, 34),
            hairline: Color32::from_rgba_unmultiplied(20, 24, 40, 18),
            text: Color32::from_rgb(0x12, 0x13, 0x1A),
            text_weak: Color32::from_rgb(0x4A, 0x4E, 0x5E),
            // 4.9:1 on the light background
            text_faint: Color32::from_rgb(0x64, 0x69, 0x79),
            accent: CRIMSON,
            accent_hover: CRIMSON_HOVER,
            accent_pressed: CRIMSON_PRESSED,
            glow: CRIMSON,
            accent_soft: Color32::from_rgba_unmultiplied(0xA9, 0x05, 0x33, 26),
            accent_ink: CRIMSON,
            grid: Color32::from_rgba_unmultiplied(40, 50, 90, 30),
            shadow: Color32::from_black_alpha(40),
        },
    }
}

/// Mix two colours (`t` = 0 → `a`, 1 → `b`), alpha included.
pub fn mix(a: Color32, b: Color32, t: f32) -> Color32 {
    let t = t.clamp(0.0, 1.0);
    let l = |x: u8, y: u8| (x as f32 + (y as f32 - x as f32) * t).round() as u8;
    Color32::from_rgba_unmultiplied(l(a.r(), b.r()), l(a.g(), b.g()), l(a.b(), b.b()), l(a.a(), b.a()))
}

/// The colour with a new (unmultiplied) alpha.
pub fn alpha(c: Color32, a: u8) -> Color32 {
    Color32::from_rgba_unmultiplied(c.r(), c.g(), c.b(), a)
}

/// Relative luminance (WCAG) of an opaque colour.
pub fn luminance(c: Color32) -> f32 {
    let ch = |v: u8| {
        let s = v as f32 / 255.0;
        if s <= 0.03928 {
            s / 12.92
        } else {
            ((s + 0.055) / 1.055).powf(2.4)
        }
    };
    0.2126 * ch(c.r()) + 0.7152 * ch(c.g()) + 0.0722 * ch(c.b())
}

/// WCAG contrast ratio of two opaque colours (1 … 21).
pub fn contrast(a: Color32, b: Color32) -> f32 {
    let (la, lb) = (luminance(a), luminance(b));
    (la.max(lb) + 0.05) / (la.min(lb) + 0.05)
}

/// `c` darkened (on a light background) or lightened (on a dark one) just
/// enough to reach `ratio` contrast against `bg`.
pub fn readable_on(bg: Color32, c: Color32, ratio: f32) -> Color32 {
    let c = Color32::from_rgb(c.r(), c.g(), c.b());
    let target = if luminance(bg) > 0.4 { BLACK } else { WHITE };
    let mut t = 0.0;
    let mut out = c;
    while contrast(out, bg) < ratio && t < 1.0 {
        t += 0.05;
        out = mix(c, target, t);
    }
    out
}

/// A readable text colour for an accent (role colour, status colour) on the
/// panels of `mode`: lightened on dark cards and darkened on white until it
/// reaches 4.5:1 (unchanged when it already does). The hue stays the same,
/// so the brand crimson stays crimson.
pub fn ink(mode: ThemeMode, c: Color32) -> Color32 {
    match mode {
        ThemeMode::Dark => readable_on(DARK_CARD, c, 4.5),
        ThemeMode::Light => readable_on(WHITE, c, 4.5),
    }
}

/// Text colour for a label drawn on a solid `fill` (white or near-black,
/// whichever contrasts more).
pub fn on_accent(fill: Color32) -> Color32 {
    let dark_text = Color32::from_rgb(0x12, 0x13, 0x1A);
    if contrast(WHITE, fill) >= contrast(dark_text, fill) {
        WHITE
    } else {
        dark_text
    }
}

#[cfg(test)]
mod contrast_tests {
    use super::*;

    #[test]
    fn ink_reaches_readable_contrast_on_white() {
        for c in [CYAN, SUCCESS, AMBER, WARNING, VIOLET, role::FED_CLIENT, role::API_SERVER, INFO, ERROR] {
            let i = ink(ThemeMode::Light, c);
            assert!(contrast(i, WHITE) >= 4.5, "{c:?} -> {i:?}: {}", contrast(i, WHITE));
            let d = ink(ThemeMode::Dark, c);
            assert!(contrast(d, DARK_CARD) >= 4.5, "{c:?} -> {d:?}: {}", contrast(d, DARK_CARD));
            if contrast(c, DARK_CARD) >= 4.5 {
                assert_eq!(d, Color32::from_rgb(c.r(), c.g(), c.b()));
            }
        }
    }

    #[test]
    fn crimson_ink_is_readable_on_dark_panels() {
        let i = ink(ThemeMode::Dark, CRIMSON);
        assert!(contrast(i, colors(ThemeMode::Dark).panel) >= 4.5);
    }

    #[test]
    fn on_accent_picks_the_readable_text() {
        assert_eq!(on_accent(CRIMSON), WHITE);
        assert_ne!(on_accent(Color32::from_rgb(0xF1, 0xE8, 0xFF)), WHITE);
    }
}
