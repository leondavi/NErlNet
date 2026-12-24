//! Chart colors shared by the on-screen plots and the SVG exports.
//!
//! Categorical series use a fixed, colour-vision-deficiency validated order
//! (separate steps for light and dark surfaces); colours follow the entity
//! (worker / variant), never its rank. Magnitudes (confusion matrices,
//! participation) use a single-hue crimson ramp from the surface to the
//! Nerlnet brand colour.

/// Categorical slots on light surfaces (blue, orange, aqua, yellow, magenta, green, violet, crimson).
/// The only red is the Nerlnet crimson (#A90533; a tint of it on dark surfaces).
pub const SERIES_LIGHT: [[u8; 3]; 8] = [
    [0x25, 0x7d, 0xe0],
    [0xf4, 0x72, 0x30],
    [0x00, 0xb8, 0x94],
    [0xf2, 0xa6, 0x00],
    [0xee, 0x7f, 0xac],
    [0x00, 0x8a, 0x17],
    [0x6a, 0x4c, 0xe2],
    [0xa9, 0x05, 0x33],
];

/// Same hues stepped for dark surfaces.
pub const SERIES_DARK: [[u8; 3]; 8] = [
    [0x33, 0x8c, 0xed],
    [0xe7, 0x66, 0x24],
    [0x00, 0xa8, 0x88],
    [0xd2, 0x8e, 0x05],
    [0xe2, 0x4d, 0x8b],
    [0x0a, 0xac, 0x23],
    [0x98, 0x87, 0xef],
    [0xcb, 0x69, 0x85],
];

/// Neutral used once the eight slots are exhausted ("other").
pub const OTHER: [u8; 3] = [0x8e, 0x93, 0xa0];

/// Colour of the `i`-th series (by stable entity order, not rank).
pub fn series_rgb(i: usize, dark: bool) -> [u8; 3] {
    let table = if dark { &SERIES_DARK } else { &SERIES_LIGHT };
    table.get(i).copied().unwrap_or(OTHER)
}

pub fn series_color(i: usize, dark: bool) -> egui::Color32 {
    let [r, g, b] = series_rgb(i, dark);
    egui::Color32::from_rgb(r, g, b)
}

/// The legend drawn inside a plot: an almost opaque background so the
/// labels stay readable over the curves.
pub fn legend() -> egui_plot::Legend {
    egui_plot::Legend::default()
        .background_alpha(0.92)
        .follow_insertion_order(true)
}

pub fn hex(rgb: [u8; 3]) -> String {
    format!("#{:02x}{:02x}{:02x}", rgb[0], rgb[1], rgb[2])
}

/// Single-hue sequential ramp: `t` in 0..=1 from the surface to Nerlnet crimson.
pub fn sequential_rgb(t: f64, dark: bool) -> [u8; 3] {
    let t = t.clamp(0.0, 1.0);
    let low: [u8; 3] = if dark {
        [0x26, 0x1c, 0x21]
    } else {
        [0xfb, 0xe9, 0xee]
    };
    let high: [u8; 3] = if dark {
        [0xcb, 0x69, 0x85]
    } else {
        [0xa9, 0x05, 0x33]
    };
    let mix = |a: u8, b: u8| (a as f64 + (b as f64 - a as f64) * t).round() as u8;
    [
        mix(low[0], high[0]),
        mix(low[1], high[1]),
        mix(low[2], high[2]),
    ]
}

pub fn sequential_color(t: f64, dark: bool) -> egui::Color32 {
    let [r, g, b] = sequential_rgb(t, dark);
    egui::Color32::from_rgb(r, g, b)
}

/// Readable text colour on top of a sequential cell.
pub fn on_sequential(t: f64, dark: bool) -> egui::Color32 {
    if dark || t > 0.55 {
        egui::Color32::WHITE
    } else {
        egui::Color32::from_rgb(0x15, 0x15, 0x18)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fixed_order_and_overflow() {
        assert_eq!(hex(series_rgb(0, false)), "#257de0");
        assert_eq!(hex(series_rgb(0, true)), "#338ced");
        assert_eq!(series_rgb(42, true), OTHER);
        assert_eq!(sequential_rgb(1.0, false), [0xa9, 0x05, 0x33]);
    }
}
