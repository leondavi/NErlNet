//! Mission-control ("HUD") building blocks for NerlWorld, implemented on
//! top of the shared `nerl_theme::paint` primitives so NerlWorld and
//! NerlDesigner draw entities, edges, glass and gauges identically.

use egui::{
    Color32, CornerRadius, Frame, Margin, Painter, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2,
};
use nerl_theme::paint::{self, LabelPlace, SphereNode, SphereStyle, TubeKind, TubeStyle};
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
        // a visible track (about 3:1 against the page), so an empty gauge still reads as a gauge
        nerl_theme::palette::alpha(c.text_faint, 170),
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
    /// Not answering outside a run: drawn offline (desaturated, no light).
    pub offline: bool,
}

/// Role colour for an entity role label.
pub fn role_color(role_label: &str) -> Color32 {
    nerl_theme::role_color(role_label)
}

/// Phosphor icon for an entity role label (shared mapping, `nerl_theme::roles`).
pub fn role_icon(role_label: &str) -> &'static str {
    nerl_theme::role_icon(role_label)
}

/// Sphere of a compact node drawn in `rect` (live maps, cards): a glass
/// sphere at the left of the rect, the label right of it.
pub fn node_sphere(rect: Rect) -> (Pos2, f32) {
    let r = (rect.height() / 2.0 - 3.0).clamp(8.0, 18.0);
    (Pos2::new(rect.min.x + r + 4.0, rect.center().y), r)
}

/// A compact entity node: a glass sphere with its name and a status line on
/// the right (shared NerlDesigner look). Returns its rect.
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
/// on-screen scale).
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
    let (c, r) = node_sphere(rect);
    let s = SphereStyle::for_theme(m.is_dark());
    // colour means kind: a machine keeps the device colour and shows its
    // health on the light instead of tinting the sphere
    let device_health =
        (icon == nerl_theme::icons::DESKTOP && color != palette::role::DEVICE).then_some(color);
    let color = if device_health.is_some() {
        palette::role::DEVICE
    } else {
        color
    };
    let led = if let Some(led) = st.led.or(device_health) {
        Some(led)
    } else if st.failed {
        Some(palette::ERROR)
    } else if st.active {
        Some(palette::SUCCESS)
    } else if st.done {
        Some(s.text_faint)
    } else {
        None
    };
    let reduce = nerl_theme::anim::reduce_motion(ui.ctx());
    // the sphere colour of the role (official crimson, deep client blue …)
    let base = if color == palette::CRIMSON_GLOW {
        palette::CRIMSON
    } else {
        nerl_theme::roles::sphere_color_of(color)
    };
    let fam = nerl_theme::fonts::heading_family();
    let mut n = SphereNode::new(base, icon, "", "", 1.0, LabelPlace::Hidden);
    n.lod_scale = lod_scale;
    n.selected = st.selected;
    n.led = led;
    n.badge = (st.failed && !st.offline).then_some(paint::Badge::Error);
    n.offline = st.offline;
    n.activity = st
        .active
        .then(|| (!reduce).then(|| nerl_theme::anim::phase(ui.ctx(), 2.4)));
    paint::sphere_node(p, c, r, &colors(m), m.is_dark(), &n);
    if let Some(pr) = st.progress {
        paint::arc(
            p,
            c,
            r + 5.0,
            r + 5.0,
            -std::f32::consts::TAU / 4.0,
            pr.clamp(0.0, 1.0) * std::f32::consts::TAU,
            Stroke::new(2.0, base),
        );
    }
    // name and status line right of the sphere, inside the rect
    let x0 = c.x + r + 8.0;
    let room = capsule_text_room(size);
    let ts = (12.0 * lod_scale).clamp(10.0, 15.0) / lod_scale.max(0.01);
    let ss = (10.5 * lod_scale).clamp(9.5, 13.0) / lod_scale.max(0.01);
    if 12.0 * lod_scale >= paint::MIN_CANVAS_FONT * 0.9 {
        let (tg, _) = paint::fit_middle(p, title, egui::FontId::new(ts, fam), s.text, room);
        let lines = if !subtitle.is_empty() && 10.5 * lod_scale >= paint::MIN_CANVAS_FONT {
            let two = rect.height() >= ts * 1.25 + 2.0 * ss * 1.2 + 6.0;
            status_lines(subtitle, ss, room, if two { 2 } else { 1 })
        } else {
            Vec::new()
        };
        // the name and its status line(s), centred on the sphere
        let total = ts * 1.25 + lines.len() as f32 * ss * 1.2;
        let mut y = c.y - total / 2.0;
        let tpos = Pos2::new(x0, y + (ts * 1.25 - tg.size().y) / 2.0);
        y += ts * 1.25;
        let mut plate = Rect::from_min_size(tpos, tg.size());
        let subs: Vec<(Pos2, std::sync::Arc<egui::Galley>)> = lines
            .iter()
            .map(|line| {
                let (sg, _) =
                    paint::fit_middle(p, line, egui::FontId::proportional(ss), s.text_weak, room);
                let spos = Pos2::new(x0, y + (ss * 1.2 - sg.size().y) / 2.0);
                y += ss * 1.2;
                plate = plate.union(Rect::from_min_size(spos, sg.size()));
                (spos, sg)
            })
            .collect();
        // a plate under the text: links never cross the labels
        paint::label_plate(p, plate.expand2(Vec2::new(4.0, 1.0)), &s);
        p.galley(tpos, tg, s.text);
        for (spos, sg) in subs {
            p.galley(spos, sg, s.text_weak);
        }
    }
    rect
}

/// Narrowest run page that shows the run's cluster map and its timeline
/// side by side: each half then still leaves the map's capsules room for
/// typical names and stats (`mainServer`, `15 batches dropped`) without
/// eliding them. Narrower pages (every common window up to about 1,980
/// points wide) give the map the full width and put the timeline below it.
pub const MAP_SIDE_BY_SIDE_W: f32 = 1700.0;

/// Capsule size on the run's four-column cluster map of `width` points:
/// as wide as the column pitch allows (never wider: neighbours never
/// overlap), up to 240 points.
pub fn map_node(width: f32) -> Vec2 {
    // 52 high: room for a name and a status line broken over two lines
    Vec2::new(((width - 40.0) / 4.0 - 16.0).clamp(60.0, 240.0), 52.0)
}

/// The status line of a compact capsule, as at most `max_lines` lines of at
/// most `room` points at `size`: whole when it fits, else broken at a ` · `
/// where both lines fit (counters such as `1200 batches · 15 dropped`), or
/// at the last one whose first line fits; a part that still does not fit is
/// elided when drawn (the tooltip has the whole text).
pub fn status_lines(status: &str, size: f32, room: f32, max_lines: usize) -> Vec<String> {
    let fits = |t: &str| nerl_theme::text::text_width(t, size, false) <= room;
    if fits(status) || max_lines < 2 {
        return vec![status.to_string()];
    }
    let split = |i: usize| {
        (
            status[..i + " ·".len()].to_string(),
            status[i + " · ".len()..].to_string(),
        )
    };
    let cuts: Vec<(String, String)> = status.match_indices(" · ").map(|(i, _)| split(i)).collect();
    // a break where both lines fit, else the last one whose first line fits
    let both = cuts.iter().find(|(a, b)| fits(a) && fits(b));
    match both.or_else(|| cuts.iter().rev().find(|(a, _)| fits(a))) {
        Some((a, b)) => vec![a.clone(), b.clone()],
        None => vec![status.to_string()],
    }
}

/// Width left for the name and status line right of the sphere of a
/// compact capsule of `size` (see [`capsule`]).
pub fn capsule_text_room(size: Vec2) -> f32 {
    let r = node_sphere(Rect::from_min_size(Pos2::ZERO, size)).1;
    (size.x - 2.0 * r - 14.0).max(0.0)
}

/// Centre x of column `ci` (0..4) of the run's cluster map in `rect`.
pub fn map_column_x(rect: Rect, node: Vec2, ci: usize) -> f32 {
    rect.left() + 20.0 + node.x / 2.0 + ci as f32 * (rect.width() - 40.0 - node.x) / 3.0
}

/// A tube between two compact nodes (sphere to sphere); traffic dots run
/// while `active`.
pub fn flow_edge(ui: &Ui, p: &Painter, from: Rect, to: Rect, _color: Color32, active: bool) {
    let dark = mode(ui).is_dark();
    let t = TubeStyle::for_theme(dark);
    let ((a, ra), (b, rb)) = (node_sphere(from), node_sphere(to));
    let cp = paint::curve_with_bend(a, ra, b, rb, 0.0);
    let body = if active {
        None
    } else {
        Some((palette::alpha(t.conn, 153), false))
    };
    paint::tube(p, cp, TubeKind::Conn, &t, 0.8, body);
    if active {
        let now =
            (!nerl_theme::anim::reduce_motion(ui.ctx())).then(|| nerl_theme::anim::time(ui.ctx()));
        paint::traffic_dots(p, &cp, ra, rb, 0.8, &t, now, None);
    }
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

    /// The run map's capsules never overlap their neighbours and stay inside
    /// the map at every width the run page gives it (side by side from
    /// MAP_SIDE_BY_SIDE_W, stacked below).
    #[test]
    fn run_map_capsules_never_overlap() {
        // the map's share of a run page of `page` points (glass frame margins)
        let map_w = |page: f32| {
            if page >= MAP_SIDE_BY_SIDE_W {
                (page - 8.0) / 2.0 - 24.0
            } else {
                page - 24.0
            }
        };
        for page in (700..=2600).step_by(20) {
            let w = map_w(page as f32);
            let rect = Rect::from_min_size(Pos2::ZERO, Vec2::new(w, 400.0));
            let node = map_node(w);
            assert!(
                node.x >= 96.0,
                "page {page}: capsules {} wide leave no room for names",
                node.x
            );
            for ci in 0..4 {
                let x = map_column_x(rect, node, ci);
                assert!(
                    x - node.x / 2.0 >= rect.left() && x + node.x / 2.0 <= rect.right(),
                    "page {page}: column {ci} leaves the map"
                );
                if ci > 0 {
                    let gap = x - map_column_x(rect, node, ci - 1) - node.x;
                    assert!(
                        gap >= 4.0,
                        "page {page}: columns {} and {ci} overlap ({gap})",
                        ci - 1
                    );
                }
            }
        }
    }

    /// At the common window sizes (the run page is the window less about 280
    /// points of sidebar and margins), the run map's capsules show typical
    /// names and stats whole: nothing is elided (the 1.7.3 map showed
    /// "main…ver", "293 m…out", "15 bat…ped" at 1440x900).
    #[test]
    fn run_map_shows_typical_names_and_stats_whole() {
        let names = [
            "mainServer",
            "router_1",
            "router_12",
            "client_1",
            "client_12",
            "source_1",
            "worker_1",
            "worker_12",
            "fed_server",
        ];
        // the run's live counters (run/entities.rs) and states
        let stats = [
            "293 msgs in · 293 out",
            "12000 msgs in · 11999 out",
            "1200 batches · 15 dropped",
            "250 batches · 0 dropped",
            "91.0 batches/s",
            "fused · 250 batches · 0 dropped",
            "configured",
        ];
        for window in [1024.0f32, 1280.0, 1440.0, 1680.0, 1920.0, 2560.0] {
            let page = window - 280.0;
            let map_w = if page >= MAP_SIDE_BY_SIDE_W {
                (page - 8.0) / 2.0 - 24.0
            } else {
                page - 24.0
            };
            let node = map_node(map_w);
            let room = capsule_text_room(node);
            // the capsule fonts at 100 %: name 12 pt semibold, status 10.5 pt
            for n in names {
                let w = nerl_theme::text::text_width(n, 12.0, true);
                assert!(
                    w <= room,
                    "{window} pt window: {n} ({w:.0}) does not fit {room:.0}"
                );
            }
            // two status lines fit the capsule's height
            assert!(node.y >= 12.0 * 1.25 + 2.0 * 10.5 * 1.2 + 6.0);
            for st in stats {
                // the fuser's longer status fits on one line from 1280 points
                // up; narrower, its tail is elided (the tooltip has it)
                if window < 1280.0 && st.starts_with("fused") {
                    continue;
                }
                let lines = status_lines(st, 10.5, room, 2);
                for l in &lines {
                    let w = nerl_theme::text::text_width(l, 10.5, false);
                    assert!(
                        w <= room,
                        "{window} pt window: {st:?} line {l:?} ({w:.0}) does not fit {room:.0}"
                    );
                }
                assert_eq!(lines.join(" "), st, "nothing is lost");
                if window >= 1280.0 {
                    assert_eq!(lines.len(), 1, "{window} pt window: {st} on one line");
                }
            }
        }
    }

    #[test]
    fn role_mapping() {
        assert_eq!(role_color("source"), role::SOURCE);
        assert_eq!(role_icon("worker"), icons::BRAIN);
        assert_eq!(role_color("unknown"), role::DEVICE);
    }
}
