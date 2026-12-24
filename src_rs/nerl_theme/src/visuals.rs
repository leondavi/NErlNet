//! egui style installation.

use crate::palette::{self, alpha, colors, ThemeMode};
use egui::theme::{DefaultStyle, StyleProvider};
use egui::widget_style::{CheckboxStyle, StyleArgs, WidgetState};
use egui::{Color32, CornerRadius, FontFamily, FontId, Margin, Shadow, Stroke, TextStyle};

/// One-time setup: fonts and image loaders for the embedded assets.
pub fn install(ctx: &egui::Context) {
    egui_extras::install_image_loaders(ctx);
    crate::fonts::install(ctx);
}

/// Apply the Nerlnet style for `mode`.
pub fn apply(ctx: &egui::Context, mode: ThemeMode) {
    let c = colors(mode);
    let dark = mode.is_dark();
    let mut v = if dark { egui::Visuals::dark() } else { egui::Visuals::light() };
    v.panel_fill = if dark { egui::Color32::from_rgb(0x0B, 0x0B, 0x11) } else { egui::Color32::from_rgb(0xFA, 0xFA, 0xFC) };
    v.window_fill = if dark {
        egui::Color32::from_rgba_unmultiplied(16, 16, 24, 246)
    } else {
        egui::Color32::from_rgba_unmultiplied(255, 255, 255, 250)
    };
    v.extreme_bg_color = if dark { egui::Color32::from_rgb(0x06, 0x06, 0x0A) } else { egui::Color32::from_rgb(0xF4, 0xF5, 0xF8) };
    v.faint_bg_color = c.raised;
    v.code.bg_color = if dark { egui::Color32::from_rgb(0x08, 0x08, 0x0E) } else { egui::Color32::from_rgb(0xF4, 0xF5, 0xF8) };
    v.window_stroke = Stroke::new(1.0, c.border);
    v.window_corner_radius = CornerRadius::same(16);
    v.menu_corner_radius = CornerRadius::same(12);
    v.window_shadow = Shadow { offset: [0, 14], blur: 40, spread: 0, color: egui::Color32::from_black_alpha(if dark { 170 } else { 50 }) };
    v.popup_shadow = Shadow { offset: [0, 8], blur: 24, spread: 0, color: egui::Color32::from_black_alpha(if dark { 150 } else { 36 }) };
    v.hyperlink_color = if dark { palette::CYAN } else { palette::CRIMSON };
    // selected tabs and choices: crimson fill, readable label (the bright glow red is
    // for glows only, never text)
    v.selection.bg_fill = c.accent_soft;
    v.selection.stroke = Stroke::new(1.0, if dark { c.text } else { palette::CRIMSON });
    v.warn_fg_color = palette::WARNING;
    v.error_fg_color = palette::ERROR;

    let r = CornerRadius::same(9);
    let input_bg =
        if dark { egui::Color32::from_rgba_unmultiplied(255, 255, 255, 14) } else { egui::Color32::from_rgba_unmultiplied(20, 24, 40, 10) };
    let w = &mut v.widgets;
    w.noninteractive.bg_fill = egui::Color32::TRANSPARENT;
    w.noninteractive.weak_bg_fill = egui::Color32::TRANSPARENT;
    w.noninteractive.bg_stroke = Stroke::new(1.0, c.hairline);
    w.noninteractive.fg_stroke = Stroke::new(1.0, c.text_weak);
    w.noninteractive.corner_radius = r;

    w.inactive.bg_fill = input_bg;
    w.inactive.weak_bg_fill = input_bg;
    // on white the hairline vanishes: buttons, fields and radio rings get a
    // defined edge in the light theme
    w.inactive.bg_stroke = Stroke::new(1.0, if dark { c.hairline } else { light_edge() });
    w.inactive.fg_stroke = Stroke::new(1.0, c.text);
    w.inactive.corner_radius = r;

    w.hovered.bg_fill = c.raised;
    w.hovered.weak_bg_fill = c.raised;
    w.hovered.bg_stroke = Stroke::new(1.0, alpha(c.accent_ink, 200));
    w.hovered.fg_stroke = Stroke::new(1.5, c.text);
    w.hovered.corner_radius = r;
    w.hovered.expansion = 1.0;

    w.active.bg_fill = c.accent_pressed;
    w.active.weak_bg_fill = c.accent_pressed;
    w.active.bg_stroke = Stroke::new(1.0, c.accent_ink);
    // also drives `strong_text_color()`: keep it readable in light mode
    w.active.fg_stroke = Stroke::new(1.5, if dark { palette::WHITE } else { c.text });
    w.active.corner_radius = r;
    w.active.expansion = -0.5;

    w.open.bg_fill = c.raised;
    w.open.weak_bg_fill = c.raised;
    w.open.bg_stroke = Stroke::new(1.0, c.accent_ink);
    w.open.fg_stroke = Stroke::new(1.0, c.text);
    w.open.corner_radius = r;

    let theme = if dark { egui::Theme::Dark } else { egui::Theme::Light };
    ctx.set_theme(theme);
    ctx.set_visuals_of(theme, v);
    ctx.replace_widget_theme::<CheckboxStyle>(NerlCheckbox);
    ctx.all_styles_mut(|s| {
        s.spacing.item_spacing = egui::vec2(8.0, 8.0);
        s.spacing.button_padding = egui::vec2(12.0, 6.0);
        s.spacing.interact_size.y = 28.0;
        s.spacing.window_margin = Margin::same(16);
        s.spacing.menu_margin = Margin::same(8);
        s.spacing.indent = 16.0;
        s.spacing.combo_width = 160.0;
        // thin scroll bars that stay visible: cut-off content always shows that it scrolls
        let mut scroll = egui::style::ScrollStyle::thin();
        scroll.dormant_background_opacity = 0.0;
        scroll.dormant_handle_opacity = 0.55;
        s.spacing.scroll = scroll;
        s.text_styles = [
            (TextStyle::Heading, FontId::new(21.0, crate::fonts::heading_family())),
            (TextStyle::Body, FontId::new(13.5, FontFamily::Proportional)),
            (TextStyle::Monospace, FontId::new(12.5, FontFamily::Monospace)),
            (TextStyle::Button, FontId::new(13.5, FontFamily::Proportional)),
            (TextStyle::Small, FontId::new(11.0, FontFamily::Proportional)),
        ]
        .into();
    });
}

/// Edge of inactive widgets on white (buttons, fields, radio rings).
fn light_edge() -> Color32 {
    Color32::from_rgba_unmultiplied(20, 24, 40, 64)
}

/// Checkbox look of both themes: a box with an edge of at least 3:1 against
/// the panels and cards (WCAG non-text contrast) and the check mark in the
/// accent ink, so a checked box reads at a glance in the light theme too.
#[derive(Clone, Copy, Debug)]
pub struct NerlCheckbox;

impl NerlCheckbox {
    /// Box fill, box edge and check-mark colour of `state` in a theme.
    pub fn colors(dark: bool, state: WidgetState) -> (Color32, Stroke, Stroke) {
        let c = colors(if dark { ThemeMode::Dark } else { ThemeMode::Light });
        let edge = if dark { Color32::from_rgb(0x7C, 0x80, 0x92) } else { Color32::from_rgb(0x84, 0x89, 0x99) };
        let fill = if dark { Color32::from_rgba_unmultiplied(255, 255, 255, 12) } else { palette::WHITE };
        let check = Stroke::new(2.0, c.accent_ink);
        match state {
            WidgetState::Noninteractive => (fill, Stroke::new(1.0, alpha(edge, 120)), Stroke::new(2.0, alpha(c.accent_ink, 140))),
            WidgetState::Inactive => (fill, Stroke::new(1.5, edge), check),
            WidgetState::Hovered => (fill, Stroke::new(1.5, c.accent_ink), check),
            WidgetState::Active => (c.accent_soft, Stroke::new(1.5, c.accent_ink), check),
        }
    }
}

impl StyleProvider<CheckboxStyle> for NerlCheckbox {
    fn style(&mut self, args: &StyleArgs<'_>) -> CheckboxStyle {
        let mut st: CheckboxStyle = DefaultStyle.style(args);
        let (fill, edge, check) = NerlCheckbox::colors(args.style.visuals.dark_mode, args.state);
        st.checkbox_frame.fill = fill;
        st.checkbox_frame.stroke = edge;
        st.check_stroke = check;
        st
    }
}
