//! Branded building blocks shared by NerlDesigner and NerlWorld.

use crate::assets;
use crate::fonts::heading_family;
use crate::paint;
use crate::palette::{self, alpha, colors, ThemeMode};
use egui::{Color32, CornerRadius, FontId, Frame, Margin, Response, RichText, Sense, Stroke, Ui, Vec2};

/// Letter-spaced text (thin spaces between characters) for HUD captions.
pub fn spaced(text: &str) -> String {
    let mut out = String::new();
    for (i, ch) in text.chars().enumerate() {
        if i > 0 {
            out.push('\u{2009}');
        }
        out.push(ch);
    }
    out
}

/// A glass card with an optional title.
pub fn card<R>(ui: &mut Ui, title: Option<&str>, add: impl FnOnce(&mut Ui) -> R) -> R {
    let mode = ThemeMode::of_ui(ui);
    let c = colors(mode);
    let fill =
        if mode.is_dark() { Color32::from_rgba_unmultiplied(22, 22, 34, 200) } else { Color32::from_rgba_unmultiplied(255, 255, 255, 235) };
    let inner = Frame::new()
        .fill(fill)
        .stroke(Stroke::new(1.0, c.border))
        .corner_radius(CornerRadius::same(14))
        .inner_margin(Margin::same(16))
        .shadow(egui::Shadow { offset: [0, 6], blur: 22, spread: 0, color: c.shadow.gamma_multiply(0.6) })
        .show(ui, |ui| {
            ui.vertical(|ui| {
                if let Some(t) = title {
                    ui.label(RichText::new(t).font(FontId::new(14.5, heading_family())).color(c.text));
                    ui.add_space(6.0);
                }
                add(ui)
            })
            .inner
        });
    // sheen line along the top edge
    let r = inner.response.rect;
    ui.painter().hline(
        (r.min.x + 16.0)..=(r.max.x - 16.0),
        r.min.y + 1.0,
        Stroke::new(1.0, alpha(Color32::WHITE, if mode.is_dark() { 26 } else { 140 })),
    );
    inner.inner
}

/// A glass card that fills the available width (for grids of equal cards).
///
/// The card's outer width (content, 2 x 16 margin, 2 x 1 stroke) equals the
/// available width, so cards in `ui.columns` never run into the next column.
pub fn card_full<R>(ui: &mut Ui, title: Option<&str>, add: impl FnOnce(&mut Ui) -> R) -> R {
    let w = (ui.available_width() - CARD_CHROME).max(0.0);
    card(ui, title, |ui| {
        ui.set_min_width(w);
        ui.set_max_width(w);
        add(ui)
    })
}

/// Horizontal space a [`card`] adds around its content (margins and stroke).
pub const CARD_CHROME: f32 = 34.0;

/// Size of section captions (uppercase, letter-spaced).
pub const CAPTION_SIZE: f32 = 10.5;
/// Size of HUD tile captions.
pub const HUD_CAPTION_SIZE: f32 = 10.0;

/// An uppercase, letter-spaced section caption.
pub fn caption(ui: &mut Ui, text: &str) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.add(egui::Label::new(RichText::new(spaced(&text.to_uppercase())).size(CAPTION_SIZE).color(c.text_faint).strong()).truncate())
        .on_hover_text(text);
}

/// A page title with a glowing crimson bar and subtitle.
pub fn page_header(ui: &mut Ui, title: &str, subtitle: &str) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.horizontal(|ui| {
        let (rect, _) = ui.allocate_exact_size(Vec2::new(4.0, 38.0), Sense::hover());
        paint::glow_rect(ui.painter(), rect, 2.0, c.glow, 0.8);
        ui.painter().rect_filled(rect, CornerRadius::same(2), c.accent);
        ui.add_space(4.0);
        ui.vertical(|ui| {
            ui.label(RichText::new(title).font(FontId::new(23.0, heading_family())).color(c.text));
            if !subtitle.is_empty() {
                ui.label(RichText::new(subtitle).size(12.5).color(c.text_weak));
            }
        });
    });
    ui.add_space(10.0);
}

/// A small glowing pill label. Its size comes from the measured text (it
/// never stretches with the surrounding layout); text wider than
/// [`BADGE_MAX_WIDTH`] is elided and shown in full on hover.
pub fn badge(ui: &mut Ui, text: &str, color: Color32) -> Response {
    let mode = ThemeMode::of_ui(ui);
    let ink = palette::ink(mode, color);
    let font = FontId::new(11.0, heading_family());
    let f = crate::text::fit_galley(ui.painter(), text, font, ink, BADGE_MAX_WIDTH - 16.0);
    let size = Vec2::new(f.width() + 16.0, BADGE_HEIGHT);
    let (rect, resp) = ui.allocate_exact_size(size, Sense::hover());
    if ui.is_rect_visible(rect) {
        let p = ui.painter();
        p.rect(
            rect,
            CornerRadius::same(9),
            alpha(color, if mode.is_dark() { 30 } else { 26 }),
            Stroke::new(1.0, alpha(color, if mode.is_dark() { 120 } else { 160 })),
            egui::StrokeKind::Inside,
        );
        p.galley(egui::pos2(rect.min.x + 8.0, rect.center().y - f.size().y / 2.0), f.galley.clone(), ink);
    }
    if f.truncated {
        resp.on_hover_text(text)
    } else {
        resp
    }
}

/// Height of a [`badge`].
pub const BADGE_HEIGHT: f32 = 18.0;
/// Widest a [`badge`] gets before its text is elided.
pub const BADGE_MAX_WIDTH: f32 = 240.0;

/// Filled crimson call-to-action button with a soft glow on hover.
pub fn primary_button(ui: &mut Ui, text: &str) -> Response {
    let r = ui.add(
        egui::Button::new(RichText::new(text).color(palette::WHITE).strong())
            .fill(palette::CRIMSON)
            .stroke(Stroke::new(1.0, palette::CRIMSON_HOVER))
            .corner_radius(CornerRadius::same(10)),
    );
    if r.hovered() {
        paint::glow_rect(ui.painter(), r.rect, 10.0, palette::CRIMSON_GLOW, 0.9);
    }
    // its own stroke hides egui's focus look
    focus_ring(ui, &r, 10.0);
    r
}

/// A 2-point ring around a focused custom-painted widget, so keyboard focus
/// (Tab / Shift-Tab, then Enter or Space) is always visible. Call it for
/// every hand-painted `Sense::click()` widget.
pub fn focus_ring(ui: &Ui, resp: &Response, radius: f32) {
    if resp.has_focus() {
        let c = colors(ThemeMode::of_ui(ui));
        ui.painter().rect_stroke(
            resp.rect.expand(FOCUS_RING_GAP),
            CornerRadius::same((radius + FOCUS_RING_GAP).round().clamp(0.0, 255.0) as u8),
            Stroke::new(FOCUS_RING_WIDTH, c.accent_ink),
            egui::StrokeKind::Outside,
        );
    }
}

/// Width of the [`focus_ring`].
pub const FOCUS_RING_WIDTH: f32 = 2.0;
/// Gap between a widget and its [`focus_ring`].
pub const FOCUS_RING_GAP: f32 = 2.0;

/// Quiet, borderless button.
pub fn ghost_button(ui: &mut Ui, text: &str) -> Response {
    ui.add(egui::Button::new(text).frame(false))
}

/// HUD metric tile: corner brackets, big number, caption, optional sparkline.
/// The value shrinks (then elides) and the caption elides to the tile width.
pub fn hud_tile(ui: &mut Ui, value: &str, label: &str, color: Color32, spark: Option<&[f32]>) {
    let mode = ThemeMode::of_ui(ui);
    let c = colors(mode);
    let (rect, resp) = ui.allocate_exact_size(Vec2::new(150.0, if spark.is_some() { 86.0 } else { 70.0 }), Sense::hover());
    let p = ui.painter();
    paint::glass(p, rect, 12.0, &c, mode.is_dark());
    paint::hud_brackets(p, rect.shrink(4.0), alpha(color, 170), 9.0);
    let inner = rect.width() - 28.0;
    let ink = palette::ink(mode, color);
    let v = crate::text::shrink_to_fit(p, value, |s| FontId::new(s, heading_family()), 26.0, 15.0, ink, inner);
    p.galley(rect.min + egui::vec2(14.0, 12.0 + (26.0 * 1.2 - v.size().y) / 2.0), v.galley.clone(), ink);
    let caption = spaced(&label.to_uppercase());
    let (_, cut) = crate::text::fit_text(
        p,
        rect.min + egui::vec2(14.0, 46.0),
        egui::Align2::LEFT_TOP,
        &caption,
        FontId::proportional(HUD_CAPTION_SIZE),
        c.text_faint,
        inner,
    );
    if v.truncated || cut {
        resp.on_hover_text(format!("{label}: {value}"));
    }
    if let Some(v) = spark {
        paint::sparkline(
            p,
            egui::Rect::from_min_max(rect.left_bottom() + egui::vec2(12.0, -24.0), rect.right_bottom() - egui::vec2(12.0, 8.0)),
            v,
            color,
        );
    }
}

/// A HUD tile without sparkline.
pub fn stat_tile(ui: &mut Ui, value: &str, label: &str, color: Color32) {
    hud_tile(ui, value, label, color, None);
}

/// Brand header: logo mark + app name + tagline.
pub fn brand_header(ui: &mut Ui, app_name: &str, tagline: &str) {
    let mode = ThemeMode::of_ui(ui);
    let c = colors(mode);
    ui.horizontal(|ui| {
        // the mark with a soft shadow (and a brand halo on dark), all inside its room
        crate::logo::with_depth(ui, assets::mark(mode), Vec2::splat(30.0), crate::logo::LogoShape::Mark);
        ui.vertical(|ui| {
            ui.spacing_mut().item_spacing.y = 0.0;
            ui.label(RichText::new(app_name).font(FontId::new(16.0, heading_family())).color(c.text));
            ui.label(RichText::new(spaced(&tagline.to_uppercase())).size(9.5).color(c.text_faint));
        });
    });
}

/// Colour for a severity level name ("error", "warning", "info", "ok").
pub fn severity_color(level: &str) -> Color32 {
    match level {
        "error" => palette::ERROR,
        "warning" => palette::WARNING,
        "info" => palette::INFO,
        _ => palette::SUCCESS,
    }
}

/// Base address of the Nerlnet wiki (append a page name, e.g. `"Quick-Start"`).
pub const WIKI: &str = "https://github.com/leondavi/NErlNet/wiki/";

/// A small "what is this?" button: hovering explains `text` in plain words,
/// a click opens the wiki page `page` (a name under [`WIKI`]).
pub fn help(ui: &mut Ui, text: &str, page: &str) -> Response {
    let c = crate::colors(crate::ThemeMode::of_ui(ui));
    let r = ui.add(egui::Button::new(RichText::new(crate::icons::QUESTION).size(13.0).color(c.text_weak)).frame(false)).on_hover_ui(|ui| {
        ui.set_max_width(340.0);
        ui.label(text);
        ui.add_space(4.0);
        ui.label(RichText::new("Click to read more in the wiki").size(11.5).color(c.text_weak));
    });
    if r.clicked() {
        ui.ctx().open_url(egui::OpenUrl::new_tab(format!("{WIKI}{page}")));
    }
    r
}
