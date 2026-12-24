//! Fitting text into shapes.
//!
//! Every custom-painted shape (capsules, chips, pills, badges, tiles, table
//! cells) lays its text out through these helpers: the text is measured, and
//! when it does not fit the given width it is elided with `…`. Callers get a
//! `truncated` flag so they can show the full text in a tooltip.
//!
//! [`headless`] runs a closure inside a real egui frame with the Nerlnet
//! fonts; the layout-audit tests of both apps use it to check that long
//! strings stay inside their shapes.

use egui::text::{LayoutJob, TextWrapping};
use egui::{Align2, Color32, FontId, Galley, Painter, Pos2, Rect, Response, Sense, Ui, Vec2};
use std::sync::Arc;

/// A single-line galley that fits a width.
#[derive(Clone)]
pub struct Fitted {
    pub galley: Arc<Galley>,
    /// The text was shortened (show the full text in a tooltip).
    pub truncated: bool,
}

impl Fitted {
    pub fn size(&self) -> Vec2 {
        self.galley.size()
    }

    pub fn width(&self) -> f32 {
        self.galley.size().x
    }
}

/// Lay out `text` on one line, elided with `…` so it is at most `max_width`
/// wide. When not even the ellipsis fits, the galley is empty.
pub fn fit_galley(painter: &Painter, text: &str, font: FontId, color: Color32, max_width: f32) -> Fitted {
    let max_width = if max_width.is_finite() { max_width.max(0.0) } else { f32::INFINITY };
    let full = painter.layout_no_wrap(text.to_owned(), font.clone(), color);
    if full.size().x <= max_width {
        return Fitted { galley: full, truncated: false };
    }
    let ellipsis = painter.layout_no_wrap("…".to_owned(), font.clone(), color);
    if ellipsis.size().x > max_width {
        return Fitted { galley: painter.layout_no_wrap(String::new(), font, color), truncated: !text.is_empty() };
    }
    let mut job = LayoutJob::simple_singleline(text.to_owned(), font, color);
    job.wrap = TextWrapping::truncate_at_width(max_width);
    let galley = painter.layout_job(job);
    Fitted { galley, truncated: true }
}

/// Like [`fit_galley`], but keeps the end of the text (`…/deep/folder`):
/// for paths, where the last components matter most.
pub fn fit_galley_tail(painter: &Painter, text: &str, font: FontId, color: Color32, max_width: f32) -> Fitted {
    let full = painter.layout_no_wrap(text.to_owned(), font.clone(), color);
    if full.size().x <= max_width {
        return Fitted { galley: full, truncated: false };
    }
    let chars: Vec<char> = text.chars().collect();
    // binary search the longest suffix that fits after the ellipsis
    let (mut lo, mut hi) = (0usize, chars.len());
    while lo < hi {
        let mid = (lo + hi).div_ceil(2);
        let s: String = std::iter::once('…').chain(chars[chars.len() - mid..].iter().copied()).collect();
        if painter.layout_no_wrap(s, font.clone(), color).size().x <= max_width {
            lo = mid;
        } else {
            hi = mid - 1;
        }
    }
    if lo == 0 {
        return fit_galley(painter, text, font, color, max_width);
    }
    let s: String = std::iter::once('…').chain(chars[chars.len() - lo..].iter().copied()).collect();
    Fitted { galley: painter.layout_no_wrap(s, font, color), truncated: true }
}

/// Like [`fit_galley`], but first shrinks the font from `size` down to
/// `min_size` (1 pt steps) before eliding. `font(size)` builds the font.
pub fn shrink_to_fit(
    painter: &Painter,
    text: &str,
    font: impl Fn(f32) -> FontId,
    size: f32,
    min_size: f32,
    color: Color32,
    max_width: f32,
) -> Fitted {
    let mut s = size;
    loop {
        let g = painter.layout_no_wrap(text.to_owned(), font(s), color);
        if g.size().x <= max_width || s - 1.0 < min_size {
            break;
        }
        s -= 1.0;
    }
    fit_galley(painter, text, font(s), color, max_width)
}

/// Paint `text` anchored at `pos` with `align`, at most `max_width` wide.
/// Returns the painted rect and whether the text was shortened.
pub fn fit_text(painter: &Painter, pos: Pos2, align: Align2, text: &str, font: FontId, color: Color32, max_width: f32) -> (Rect, bool) {
    let f = fit_galley(painter, text, font, color, max_width);
    let rect = align.anchor_size(pos, f.size());
    let truncated = f.truncated;
    painter.galley(rect.min, f.galley, color);
    (rect, truncated)
}

/// A one-line label at most `max_width` wide; the full text is the tooltip
/// when it had to be shortened.
pub fn fitted_label(ui: &mut Ui, text: &str, font: FontId, color: Color32, max_width: f32) -> Response {
    let f = fit_galley(ui.painter(), text, font, color, max_width);
    let (rect, resp) = ui.allocate_exact_size(f.size(), Sense::hover());
    let truncated = f.truncated;
    ui.painter().galley(rect.min, f.galley, color);
    if truncated {
        resp.on_hover_text(text)
    } else {
        resp
    }
}

/// Like [`fitted_label`], but keeps the end of the text (paths).
pub fn fitted_label_tail(ui: &mut Ui, text: &str, font: FontId, color: Color32, max_width: f32) -> Response {
    let f = fit_galley_tail(ui.painter(), text, font, color, max_width);
    let (rect, resp) = ui.allocate_exact_size(f.size(), Sense::hover());
    let truncated = f.truncated;
    ui.painter().galley(rect.min, f.galley, color);
    if truncated {
        resp.on_hover_text(text)
    } else {
        resp
    }
}

/// Width (points) of `text` on one line at `size` points in Inter
/// (`semibold`: the heading family), from the bundled font's advances.
///
/// Pure (no egui context), so geometry that depends on text (sphere radii
/// sized to the names inside them, side labels) is the same on the canvas,
/// in layouts, hit-testing and the SVG export. It ignores kerning, so it is
/// at least the width egui lays out (within about 2 %); characters missing
/// from Inter (egui falls back to another face) count 0.62 em.
pub fn text_width(text: &str, size: f32, semibold: bool) -> f32 {
    type Memo = std::cell::RefCell<std::collections::HashMap<(String, bool), f32>>;
    thread_local! {
        /// Width in em per (text, semibold), bounded.
        static MEMO: Memo = Default::default();
    }
    static FACES: std::sync::OnceLock<[Option<ttf_parser::Face<'static>>; 2]> = std::sync::OnceLock::new();
    let em = MEMO.with(|m| {
        if let Some(w) = m.borrow().get(&(text.to_owned(), semibold)) {
            return *w;
        }
        let faces = FACES.get_or_init(|| {
            [ttf_parser::Face::parse(crate::fonts::INTER_REGULAR, 0).ok(), ttf_parser::Face::parse(crate::fonts::INTER_SEMIBOLD, 0).ok()]
        });
        let w = match &faces[usize::from(semibold)] {
            Some(face) => {
                let upem = f32::from(face.units_per_em().max(1));
                text.chars()
                    .map(|ch| face.glyph_index(ch).and_then(|g| face.glyph_hor_advance(g)).map_or(0.62, |a| f32::from(a) / upem))
                    .sum()
            }
            None => 0.62 * text.chars().count() as f32,
        };
        let mut m = m.borrow_mut();
        if m.len() > 4096 {
            m.clear();
        }
        m.insert((text.to_owned(), semibold), w);
        w
    });
    em * size
}

/// `text` shortened in the middle with `…` (keeping its last 3 characters,
/// so indices stay readable) to at most `max_w` wide by [`text_width`]: for
/// text drawn without an egui painter (SVG export).
pub fn elide_middle(text: &str, size: f32, semibold: bool, max_w: f32) -> String {
    if text_width(text, size, semibold) <= max_w {
        return text.to_owned();
    }
    let chars: Vec<char> = text.chars().collect();
    let tail: String = chars[chars.len().saturating_sub(3)..].iter().collect();
    let head_max = chars.len().saturating_sub(3);
    (0..head_max)
        .rev()
        .map(|k| chars[..k].iter().collect::<String>() + "\u{2026}" + &tail)
        .find(|s| text_width(s, size, semibold) <= max_w)
        .unwrap_or_else(|| "\u{2026}".to_owned())
}

/// `n` with thousands separators (`12,000`).
pub fn thousands(n: u64) -> String {
    let s = n.to_string();
    let mut out = String::new();
    for (i, ch) in s.chars().enumerate() {
        if i > 0 && (s.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(ch);
    }
    out
}

/// A number written plainly (`0.001`, `250`, `12.5`) rather than in
/// scientific notation, for values between 1e-4 and 1e6; outside that
/// range, scientific notation with three significant digits.
pub fn plain_number(v: f64) -> String {
    if v == 0.0 || !v.is_finite() {
        return format!("{v}");
    }
    let a = v.abs();
    if !(1e-4..1e6).contains(&a) {
        return format!("{v:.2e}");
    }
    // three significant digits, trailing zeros removed
    let decimals = (2 - a.log10().floor() as i32).max(0) as usize;
    let s = format!("{v:.decimals$}");
    if s.contains('.') {
        s.trim_end_matches('0').trim_end_matches('.').to_string()
    } else {
        s
    }
}

/// `text` cut to its last `max` characters behind a leading `…` (paths,
/// where only a character budget is known).
pub fn elide_start_chars(text: &str, max: usize) -> String {
    let n = text.chars().count();
    if n <= max {
        text.to_string()
    } else {
        std::iter::once('…').chain(text.chars().skip(n - max.saturating_sub(1))).collect()
    }
}

/// `"1 error"`, `"3 errors"`.
pub fn plural(n: usize, word: &str) -> String {
    if n == 1 {
        format!("{n} {word}")
    } else if let Some(stem) = word.strip_suffix('y').filter(|s| !s.ends_with(['a', 'e', 'o', 'u'])) {
        format!("{n} {stem}ies")
    } else if word.ends_with('s') || word.ends_with("sh") || word.ends_with("ch") || word.ends_with('x') {
        format!("{n} {word}es")
    } else {
        format!("{n} {word}s")
    }
}

/// Run `f` inside a real egui frame with the Nerlnet fonts installed and the
/// given theme applied (for tests and offline layout checks).
/// Run `frames` frames of a headless context of `size` points and return
/// what `f` returned in the last one (layout tests: grids and columns settle
/// over a few frames, so overflow shows up after the first).
pub fn headless_frames<R>(dark: bool, size: Vec2, frames: usize, mut f: impl FnMut(&mut Ui) -> R) -> R {
    let ctx = egui::Context::default();
    crate::fonts::install(&ctx);
    crate::visuals::apply(&ctx, if dark { crate::ThemeMode::Dark } else { crate::ThemeMode::Light });
    let input = || egui::RawInput { screen_rect: Some(Rect::from_min_size(Pos2::ZERO, size)), ..Default::default() };
    let mut first = ctx.run_ui(input(), |_| {});
    first.textures_delta.clear();
    let mut out = None;
    for _ in 0..frames.max(1) {
        let mut o = ctx.run_ui(input(), |ui| out = Some(f(ui)));
        o.textures_delta.clear();
    }
    out.expect("the frames ran")
}

pub fn headless<R>(dark: bool, f: impl FnOnce(&mut Ui) -> R) -> R {
    let ctx = egui::Context::default();
    crate::fonts::install(&ctx);
    crate::visuals::apply(&ctx, if dark { crate::ThemeMode::Dark } else { crate::ThemeMode::Light });
    let input = || egui::RawInput { screen_rect: Some(Rect::from_min_size(Pos2::ZERO, Vec2::new(1440.0, 900.0))), ..Default::default() };
    // the first frame only loads the fonts
    let mut first = ctx.run_ui(input(), |_| {});
    first.textures_delta.clear();
    let mut f = Some(f);
    let mut out = None;
    let mut last = ctx.run_ui(input(), |ui| {
        if let Some(f) = f.take() {
            out = Some(f(ui));
        }
    });
    last.textures_delta.clear();
    out.expect("the frame ran")
}

#[cfg(test)]
mod tests {
    use super::*;

    const LONG: &str = "client_federated_participant_0_extremely_long_descriptive_identifier";

    #[test]
    fn short_text_is_untouched_and_long_text_is_elided() {
        headless(true, |ui| {
            let p = ui.painter();
            let short = fit_galley(p, "c1", FontId::proportional(13.0), Color32::WHITE, 100.0);
            assert!(!short.truncated);
            assert_eq!(short.galley.text(), "c1");
            for w in [8.0, 40.0, 120.0, 300.0] {
                let f = fit_galley(p, LONG, FontId::proportional(13.0), Color32::WHITE, w);
                assert!(f.truncated);
                assert!(f.width() <= w + 0.5, "{} > {w}", f.width());
            }
            let f = fit_galley(p, LONG, FontId::proportional(13.0), Color32::WHITE, 120.0);
            assert!(f.galley.elided);
            // narrower than the ellipsis: nothing is drawn
            let none = fit_galley(p, LONG, FontId::proportional(13.0), Color32::WHITE, 2.0);
            assert_eq!(none.width(), 0.0);
            assert!(none.truncated);
        });
    }

    #[test]
    fn shrink_prefers_a_smaller_font_before_eliding() {
        headless(true, |ui| {
            let p = ui.painter();
            let wide = p.layout_no_wrap("0.97831".into(), FontId::monospace(21.0), Color32::WHITE).size().x;
            let f = shrink_to_fit(p, "0.97831", FontId::monospace, 21.0, 13.0, Color32::WHITE, wide - 10.0);
            assert!(!f.truncated && f.width() <= wide - 10.0);
            let f = shrink_to_fit(p, LONG, FontId::monospace, 21.0, 13.0, Color32::WHITE, 100.0);
            assert!(f.truncated && f.width() <= 100.5);
        });
    }

    #[test]
    fn start_elision_keeps_the_end() {
        assert_eq!(elide_start_chars("/a/b/project", 20), "/a/b/project");
        assert_eq!(elide_start_chars("/very/long/path/to/project", 9), "…/project");
    }

    #[test]
    fn plurals() {
        assert_eq!(plural(1, "error"), "1 error");
        assert_eq!(plural(0, "warning"), "0 warnings");
        assert_eq!(plural(2, "entity"), "2 entities");
        assert_eq!(plural(3, "key"), "3 keys");
        assert_eq!(plural(2, "pass"), "2 passes");
    }
}

#[cfg(test)]
mod number_tests {
    use super::*;

    #[test]
    fn thousands_separators() {
        assert_eq!(thousands(0), "0");
        assert_eq!(thousands(999), "999");
        assert_eq!(thousands(12000), "12,000");
        assert_eq!(thousands(1234567), "1,234,567");
    }

    #[test]
    fn plain_numbers() {
        assert_eq!(plain_number(0.001), "0.001");
        assert_eq!(plain_number(1.0e-3), "0.001");
        assert_eq!(plain_number(0.00123456), "0.00123");
        assert_eq!(plain_number(250.0), "250");
        assert_eq!(plain_number(12.5), "12.5");
        assert_eq!(plain_number(2.0e-6), "2.00e-6");
    }
}
