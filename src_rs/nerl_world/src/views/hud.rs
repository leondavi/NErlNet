//! Mission-control ("HUD") building blocks for NerlWorld, implemented on
//! top of the shared `nerl_theme::paint` primitives so NerlWorld and
//! NerlDesigner draw entities, edges, glass and gauges identically.

use egui::{
    Color32, CornerRadius, Frame, Margin, Painter, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2,
};
use nerl_theme::paint::{self, Capsule, Dash, Edge};
use nerl_theme::palette;
use nerl_theme::{colors, ThemeMode};

pub const CYAN: Color32 = palette::CYAN;
pub const VIOLET: Color32 = palette::VIOLET;
pub const AMBER: Color32 = palette::AMBER;
pub const CRIMSON: Color32 = palette::CRIMSON;

/// Animation clock (seconds); frozen at 0 when reduce-motion is on.
pub fn clock(ui: &Ui) -> f32 {
    nerl_theme::anim::time(ui.ctx()) as f32
}

fn mode(ui: &Ui) -> ThemeMode {
    ThemeMode::of_ui(ui)
}

/// A glass container frame for layout (translucent fill, hairline border).
pub fn glass(ui: &Ui) -> Frame {
    let c = colors(mode(ui));
    let dark = mode(ui).is_dark();
    Frame::new()
        .fill(if dark {
            Color32::from_rgba_unmultiplied(18, 18, 28, 225)
        } else {
            Color32::from_rgba_unmultiplied(255, 255, 255, 235)
        })
        .stroke(Stroke::new(1.0, c.border))
        .corner_radius(CornerRadius::same(12))
        .inner_margin(Margin::same(12))
}

/// Deep-space backdrop with a slowly drifting dot grid.
pub fn backdrop(ui: &Ui, painter: &Painter, rect: Rect, t: f32) {
    let m = mode(ui);
    paint::space_background(
        painter,
        rect,
        &colors(m),
        Vec2::new(t * 6.0, t * 2.0),
        1.0,
        m.is_dark(),
    );
}

/// HUD metric tile: label, big monospace value, unit and optional sparkline.
pub fn hud_tile(ui: &mut Ui, label: &str, value: &str, unit: &str, accent: Color32, spark: &[f64]) {
    let m = mode(ui);
    let c = colors(m);
    let (rect, resp) = ui.allocate_exact_size(Vec2::new(176.0, 86.0), Sense::hover());
    let p = ui.painter_at(rect.expand(8.0));
    paint::glass(&p, rect, 12.0, &c, m.is_dark());
    paint::hud_brackets(&p, rect.shrink(4.0), palette::alpha(accent, 170), 9.0);
    nerl_theme::text::fit_text(
        &p,
        rect.left_top() + Vec2::new(14.0, 11.0),
        egui::Align2::LEFT_TOP,
        &nerl_theme::widgets::spaced(&label.to_uppercase()),
        egui::FontId::proportional(9.5),
        c.text_faint,
        rect.width() - 28.0,
    );
    // readable on light panels too
    let ink = palette::ink(m, accent);
    // Fit the value (and unit) into the tile: shrink the font, move the unit
    // to a second line, and as a last resort elide; the tooltip has it all.
    let inner = rect.width() - 28.0;
    let unit_w = if unit.is_empty() {
        0.0
    } else {
        p.layout_no_wrap(
            unit.to_string(),
            egui::FontId::proportional(10.5),
            c.text_weak,
        )
        .size()
        .x + 4.0
    };
    let mut size = 21.0;
    let mut galley = p.layout_no_wrap(value.to_string(), egui::FontId::monospace(size), ink);
    while galley.size().x + unit_w > inner && size > 13.0 {
        size -= 1.0;
        galley = p.layout_no_wrap(value.to_string(), egui::FontId::monospace(size), ink);
    }
    let unit_below = galley.size().x + unit_w > inner;
    if galley.size().x > inner {
        let mut shown: String = value.to_string();
        while !shown.is_empty()
            && p.layout_no_wrap(format!("{shown}…"), egui::FontId::monospace(size), ink)
                .size()
                .x
                > inner
        {
            shown.pop();
        }
        galley = p.layout_no_wrap(format!("{shown}…"), egui::FontId::monospace(size), ink);
    }
    let vw = galley.size().x;
    let vh = galley.size().y;
    p.galley(
        rect.left_top() + Vec2::new(14.0, 27.0 + (21.0 - size) * 0.5),
        galley,
        ink,
    );
    let unit_pos = if unit_below {
        rect.left_top() + Vec2::new(14.0, 29.0 + vh)
    } else {
        rect.left_top() + Vec2::new(18.0 + vw, 36.0)
    };
    p.text(
        unit_pos,
        egui::Align2::LEFT_TOP,
        unit,
        egui::FontId::proportional(10.5),
        c.text_weak,
    );
    resp.on_hover_text(format!("{label}: {value} {unit}"));
    let values: Vec<f32> = spark
        .iter()
        .filter(|v| v.is_finite())
        .map(|v| *v as f32)
        .collect();
    if values.len() >= 2 && !unit_below {
        paint::sparkline(
            &p,
            Rect::from_min_max(
                rect.left_bottom() + Vec2::new(12.0, -24.0),
                rect.right_bottom() + Vec2::new(-12.0, -8.0),
            ),
            &values,
            accent,
        );
    }
}

/// A radial gauge (0..1) with a centre value and a caption below.
pub fn radial_gauge(
    ui: &mut Ui,
    fraction: f32,
    title: &str,
    center: &str,
    color: Color32,
    size: f32,
) {
    let c = colors(mode(ui));
    let (rect, _) = ui.allocate_exact_size(Vec2::new(size, size + 14.0), Sense::hover());
    let p = ui.painter_at(rect);
    let centre = Pos2::new(rect.center().x, rect.top() + size / 2.0);
    paint::gauge(
        &p,
        centre,
        size / 2.0 - 10.0,
        fraction,
        color,
        c.border,
        center,
        c.text,
    );
    p.text(
        Pos2::new(centre.x, rect.bottom() - 7.0),
        egui::Align2::CENTER_CENTER,
        nerl_theme::widgets::spaced(&title.to_uppercase()),
        egui::FontId::proportional(9.0),
        c.text_faint,
    );
}

/// Visual state of an entity node.
#[derive(Clone, Copy, Debug, Default)]
pub struct NodeState {
    pub active: bool,
    pub done: bool,
    pub failed: bool,
    pub selected: bool,
    /// Optional progress arc (0..1).
    pub progress: Option<f32>,
    /// Explicit status-light colour (health); wins over the derived one.
    pub led: Option<Color32>,
}

/// Role colour for an entity role label.
pub fn role_color(role_label: &str) -> Color32 {
    nerl_theme::role_color(role_label)
}

/// Phosphor icon for an entity role label (shared mapping, `nerl_theme::roles`).
pub fn role_icon(role_label: &str) -> &'static str {
    nerl_theme::role_icon(role_label)
}

/// An ellipse "energy capsule" node (shared NerlDesigner style). Returns its rect.
#[allow(clippy::too_many_arguments)]
pub fn capsule(
    ui: &Ui,
    p: &Painter,
    centre: Pos2,
    size: Vec2,
    icon: &str,
    title: &str,
    subtitle: &str,
    color: Color32,
    st: NodeState,
) -> Rect {
    capsule_scaled(ui, p, centre, size, icon, title, subtitle, color, st, 1.0)
}

/// [`capsule`] inside a transformed layer (an `egui::Scene` at `lod_scale`
/// on-screen scale): text too small to read at that scale is hidden.
#[allow(clippy::too_many_arguments)]
pub fn capsule_scaled(
    ui: &Ui,
    p: &Painter,
    centre: Pos2,
    size: Vec2,
    icon: &str,
    title: &str,
    subtitle: &str,
    color: Color32,
    st: NodeState,
    lod_scale: f32,
) -> Rect {
    let m = mode(ui);
    let rect = Rect::from_center_size(centre, size);
    let status = if let Some(led) = st.led {
        Some(led)
    } else if st.failed {
        Some(palette::ERROR)
    } else if st.active {
        Some(palette::SUCCESS)
    } else if st.done {
        Some(palette::alpha(color, 140))
    } else {
        None
    };
    let pulse = st.active.then(|| nerl_theme::anim::pulse(ui.ctx(), 1.6));
    paint::capsule(
        p,
        rect,
        &colors(m),
        m.is_dark(),
        &Capsule {
            role: color,
            icon,
            title,
            subtitle,
            hover: 0.0,
            selected: st.selected,
            pulse,
            status,
            progress: st.progress,
            dashed: false,
            zoom: 1.0,
            lod_scale,
        },
    );
    rect
}

/// A Bézier edge between two node rects (attached at the ellipse perimeter);
/// particles flow while `active`.
pub fn flow_edge(ui: &Ui, p: &Painter, from: Rect, to: Rect, color: Color32, active: bool) {
    let a = paint::ellipse_boundary(from, to.center());
    let b = paint::ellipse_boundary(to, from.center());
    let flow = active.then(|| (nerl_theme::anim::phase(ui.ctx(), 1.8), 3usize));
    let e = Edge {
        color: if active {
            color
        } else {
            palette::alpha(color, 90)
        },
        width: if active { 1.8 } else { 1.2 },
        dash: Dash::Solid,
        arrow: false,
        flow,
        bidirectional: false,
        glow: active,
    };
    paint::edge(p, paint::curve(a, b), &e);
}

/// A horizontal strip of steps — the run timeline at a glance.
/// `state`: 0 pending, 1 running, 2 done, 3 failed, 4 skipped.
pub fn step_strip(ui: &mut Ui, steps: &[(String, u8)]) {
    let c = colors(mode(ui));
    let n = steps.len().max(1);
    let w = ui.available_width();
    let (rect, resp) = ui.allocate_exact_size(Vec2::new(w, 22.0), Sense::hover());
    let p = ui.painter_at(rect);
    let seg = w / n as f32;
    let pulse = nerl_theme::anim::pulse(ui.ctx(), 1.2);
    let mut hovered: Option<&str> = None;
    for (i, (name, st)) in steps.iter().enumerate() {
        let r = Rect::from_min_size(
            Pos2::new(rect.left() + i as f32 * seg + 1.0, rect.top() + 7.0),
            Vec2::new(seg - 2.0, 8.0),
        );
        let color = match st {
            2 => palette::alpha(CYAN, 210),
            1 => palette::mix(CRIMSON, palette::CRIMSON_GLOW, pulse),
            3 => palette::ERROR,
            4 => c.border,
            _ => c.raised,
        };
        p.rect_filled(r, CornerRadius::same(3), color);
        if *st == 1 {
            paint::glow_rect(&p, r, 3.0, palette::CRIMSON_GLOW, 0.6);
        }
        if resp
            .hover_pos()
            .is_some_and(|h| h.x >= r.left() && h.x <= r.right())
        {
            hovered = Some(name.as_str());
        }
    }
    if let Some(h) = hovered {
        resp.on_hover_text(h);
    }
}

/// Section title in HUD style.
pub fn hud_title(ui: &mut Ui, text: &str, accent: Color32) {
    let c = colors(mode(ui));
    ui.horizontal(|ui| {
        let (r, _) = ui.allocate_exact_size(Vec2::new(3.0, 14.0), Sense::hover());
        ui.painter().rect_filled(r, CornerRadius::same(1), accent);
        ui.label(
            RichText::new(nerl_theme::widgets::spaced(&text.to_uppercase()))
                .size(10.5)
                .strong()
                .color(c.text_weak),
        );
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use nerl_theme::{icons, palette::role};

    #[test]
    fn role_mapping() {
        assert_eq!(role_color("source"), role::SOURCE);
        assert_eq!(role_icon("worker"), icons::BRAIN);
        assert_eq!(role_color("unknown"), role::DEVICE);
    }
}
