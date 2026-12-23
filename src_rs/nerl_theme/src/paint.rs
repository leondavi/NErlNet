//! Low-level painting primitives of the Nerlnet look: energy-capsule nodes,
//! glows, Bézier edges with flowing particles, glass panels, HUD brackets,
//! gauges, sparklines and the deep-space canvas background.

use crate::palette::{alpha, mix, Colors};
use egui::epaint::{Mesh, PathShape, PathStroke, Vertex};
use egui::{pos2, vec2, Align2, Color32, CornerRadius, FontId, Painter, Pos2, Rect, Shape, Stroke, StrokeKind, Vec2};
use std::f32::consts::TAU;

/// Points on the perimeter of the ellipse inscribed in `rect`.
pub fn ellipse_points(rect: Rect, n: usize) -> Vec<Pos2> {
    let c = rect.center();
    let (rx, ry) = (rect.width() / 2.0, rect.height() / 2.0);
    (0..n)
        .map(|i| {
            let a = i as f32 / n as f32 * TAU;
            pos2(c.x + rx * a.cos(), c.y + ry * a.sin())
        })
        .collect()
}

/// Ellipse filled with a vertical gradient (`top` → `bottom`).
pub fn gradient_ellipse(painter: &Painter, rect: Rect, top: Color32, bottom: Color32) {
    let pts = ellipse_points(rect, 72);
    let mut mesh = Mesh::default();
    let col = |p: Pos2| mix(top, bottom, ((p.y - rect.min.y) / rect.height().max(1.0)).clamp(0.0, 1.0));
    mesh.vertices.push(Vertex { pos: rect.center(), uv: egui::epaint::WHITE_UV, color: col(rect.center()) });
    for p in &pts {
        mesh.vertices.push(Vertex { pos: *p, uv: egui::epaint::WHITE_UV, color: col(*p) });
    }
    let n = pts.len() as u32;
    for i in 0..n {
        mesh.add_triangle(0, 1 + i, 1 + (i + 1) % n);
    }
    painter.add(Shape::mesh(mesh));
}

/// Rounded rect filled with a vertical gradient.
pub fn gradient_rect(painter: &Painter, rect: Rect, top: Color32, bottom: Color32) {
    let mut mesh = Mesh::default();
    mesh.colored_vertex(rect.left_top(), top);
    mesh.colored_vertex(rect.right_top(), top);
    mesh.colored_vertex(rect.right_bottom(), bottom);
    mesh.colored_vertex(rect.left_bottom(), bottom);
    mesh.add_triangle(0, 1, 2);
    mesh.add_triangle(0, 2, 3);
    painter.add(Shape::mesh(mesh));
}

pub fn ellipse_stroke(painter: &Painter, rect: Rect, stroke: Stroke) {
    let pts = ellipse_points(rect, 72);
    painter.add(PathShape::closed_line(pts, PathStroke::new(stroke.width, stroke.color)));
}

pub fn ellipse_fill(painter: &Painter, rect: Rect, color: Color32) {
    painter.add(Shape::convex_polygon(ellipse_points(rect, 64), color, Stroke::NONE));
}

/// Soft glow: several expanding translucent strokes.
pub fn glow_ellipse(painter: &Painter, rect: Rect, color: Color32, strength: f32) {
    for (i, a) in [(1.0, 70.0), (3.5, 38.0), (7.0, 18.0)] {
        ellipse_stroke(painter, rect.expand(i), Stroke::new(2.5 + i * 0.4, alpha(color, (a * strength).clamp(0.0, 255.0) as u8)));
    }
}

pub fn glow_rect(painter: &Painter, rect: Rect, radius: f32, color: Color32, strength: f32) {
    for (i, a) in [(1.0, 60.0), (3.0, 32.0), (6.0, 14.0)] {
        painter.rect_stroke(
            rect.expand(i),
            CornerRadius::same((radius + i) as u8),
            Stroke::new(2.0 + i * 0.4, alpha(color, (a * strength) as u8)),
            StrokeKind::Outside,
        );
    }
}

/// Stacked translucent ellipses below `rect` (drop shadow).
pub fn shadow_ellipse(painter: &Painter, rect: Rect, lift: f32, color: Color32) {
    for (i, a) in [(2.0, 0.35), (4.0, 0.22), (7.0, 0.12)] {
        let off = vec2(0.0, i + lift * 3.0);
        ellipse_fill(painter, rect.translate(off).expand(i * 0.6), alpha(color, (color.a() as f32 * a) as u8));
    }
}

/// Where the ray from the ellipse centre towards `toward` leaves the ellipse.
pub fn ellipse_boundary(rect: Rect, toward: Pos2) -> Pos2 {
    let c = rect.center();
    let d = toward - c;
    if d.length_sq() < 1e-6 {
        return c;
    }
    let (rx, ry) = (rect.width() / 2.0, rect.height() / 2.0);
    let t = 1.0 / ((d.x / rx).powi(2) + (d.y / ry).powi(2)).sqrt();
    c + d * t
}

/// Visual content of an energy-capsule node.
pub struct Capsule<'a> {
    pub role: Color32,
    pub icon: &'a str,
    pub title: &'a str,
    pub subtitle: &'a str,
    /// 0..1 hover lift.
    pub hover: f32,
    pub selected: bool,
    /// 0..1 activity pulse (glow breathing); `None` = idle.
    pub pulse: Option<f32>,
    /// Status dot colour (online / error …).
    pub status: Option<Color32>,
    /// Progress arc 0..1 (training / round progress).
    pub progress: Option<f32>,
    pub dashed: bool,
    pub zoom: f32,
    /// Extra on-screen scale applied by a surrounding transform (e.g. an
    /// `egui::Scene`); only used for the level-of-detail decision. 1.0 when
    /// `zoom` already is the on-screen scale.
    pub lod_scale: f32,
}

/// Draw an elliptical "energy capsule" node in `rect`.
pub fn capsule(painter: &Painter, rect: Rect, c: &Colors, dark: bool, n: &Capsule<'_>) -> CapsuleOut {
    let z = n.zoom;
    let rect = Rect::from_center_size(rect.center() - vec2(0.0, 2.0 * n.hover * z), rect.size() * (1.0 + 0.03 * n.hover));
    shadow_ellipse(painter, rect, n.hover, c.shadow);
    if let Some(p) = n.pulse {
        glow_ellipse(painter, rect, n.role, 0.35 + 0.55 * p);
    }
    if n.selected {
        glow_ellipse(painter, rect.expand(2.0), c.glow, 1.2);
    }
    let (top, bottom) = if dark {
        (mix(Color32::from_rgb(0x1E, 0x1F, 0x2B), n.role, 0.20), mix(Color32::from_rgb(0x0B, 0x0B, 0x12), n.role, 0.06))
    } else {
        (Color32::WHITE, mix(Color32::from_rgb(0xF1, 0xF2, 0xF7), n.role, 0.10))
    };
    gradient_ellipse(painter, rect, top, bottom);
    // inner highlight on the upper half
    let hl = Rect::from_min_max(rect.min + vec2(rect.width() * 0.12, 2.0 * z), pos2(rect.max.x - rect.width() * 0.12, rect.center().y));
    painter.add(PathShape::line(
        ellipse_points(rect.shrink(1.5 * z), 72).into_iter().filter(|p| p.y < rect.center().y - rect.height() * 0.18).collect(),
        PathStroke::new(1.0, alpha(Color32::WHITE, if dark { 30 } else { 120 })),
    ));
    let _ = hl;
    let border = Stroke::new((1.5 + 0.5 * n.hover) * z.max(0.6), if n.selected { c.glow } else { alpha(n.role, 210) });
    if n.dashed {
        let mut pts = ellipse_points(rect, 72);
        pts.push(pts[0]);
        painter.extend(Shape::dashed_line(&pts, border, 6.0 * z, 4.0 * z));
    } else {
        ellipse_stroke(painter, rect, border);
    }
    if let Some(pr) = n.progress {
        arc(
            painter,
            rect.center(),
            rect.width() / 2.0 + 4.0 * z,
            rect.height() / 2.0 + 4.0 * z,
            -TAU / 4.0,
            pr.clamp(0.0, 1.0) * TAU,
            Stroke::new(2.5 * z, n.role),
        );
    }
    let lay = capsule_layout(painter, rect, c, n);
    if let Some((ic, r, icon)) = lay.icon {
        painter.circle(ic, r, alpha(n.role, if dark { 48 } else { 36 }), Stroke::new(1.0 * z, alpha(n.role, 160)));
        painter.galley(ic - icon.size() / 2.0, icon, n.role);
    }
    if let Some((pos, g)) = lay.title {
        painter.galley(pos, g, c.text);
    }
    if let Some((pos, g)) = lay.subtitle {
        painter.galley(pos, g, c.text_faint);
    }
    if let (Some(s), Some((p, r))) = (n.status, lay.status) {
        painter.circle_filled(p, r * 1.85, alpha(s, 50));
        painter.circle_filled(p, r, s);
    }
    CapsuleOut { truncated: lay.truncated, text_shown: lay.title_shown }
}

/// What [`capsule`] drew.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct CapsuleOut {
    /// The title or subtitle was shortened (or hidden at this zoom): show
    /// the full text in a tooltip.
    pub truncated: bool,
    /// The title is drawn (false below the zoom level of detail).
    pub text_shown: bool,
}

/// Where the parts of a capsule go (pure layout, used by [`capsule`] and the
/// layout tests).
pub struct CapsuleLayout {
    /// Icon disc centre, radius and glyph.
    pub icon: Option<(Pos2, f32, std::sync::Arc<egui::Galley>)>,
    pub title: Option<(Pos2, std::sync::Arc<egui::Galley>)>,
    pub subtitle: Option<(Pos2, std::sync::Arc<egui::Galley>)>,
    /// Status dot centre and radius (inner dot).
    pub status: Option<(Pos2, f32)>,
    pub truncated: bool,
    pub title_shown: bool,
}

/// Smallest font size (points) drawn on a canvas; smaller text is hidden
/// (level of detail) and left to the tooltip.
pub const MIN_CANVAS_FONT: f32 = 6.5;

/// Half-width of the ellipse inscribed in `rect` at vertical offset `dy`
/// from its centre.
pub fn ellipse_half_width(rect: Rect, dy: f32) -> f32 {
    let (a, b) = (rect.width() / 2.0, rect.height() / 2.0);
    let t = (dy.abs() / b).min(1.0);
    a * (1.0 - t * t).max(0.0).sqrt()
}

/// Lay out a capsule's icon, title, subtitle and status dot inside `rect`:
/// text is elided so it stays inside the ellipse and clear of the status
/// dot; below [`MIN_CANVAS_FONT`] the subtitle, then the title, are hidden.
pub fn capsule_layout(painter: &Painter, rect: Rect, c: &Colors, n: &Capsule<'_>) -> CapsuleLayout {
    let z = n.zoom;
    let fam = crate::fonts::heading_family();
    let (title_size, sub_size) = (13.5 * z, 10.5 * z);
    let lod = if n.lod_scale > 0.0 { n.lod_scale } else { 1.0 };
    let show_title = title_size * lod >= MIN_CANVAS_FONT && !n.title.is_empty();
    let show_sub = sub_size * lod >= MIN_CANVAS_FONT && !n.subtitle.is_empty();
    let mut truncated = (!show_title && !n.title.is_empty()) || (!show_sub && !n.subtitle.is_empty());
    let cy = rect.center().y;
    let pad = 5.0 * z.max(0.5);
    // status dot
    let status = n.status.map(|_| (pos2(rect.max.x - rect.height() * 0.42, cy), 3.5 * z));
    let status_left = status.map(|(p, r)| p.x - r * 1.85 - 3.0 * z);
    // the right edge of a text row: inside the ellipse and left of the dot
    let right_at = |dy: f32, h: f32| {
        // the glyphs' ink spans about the middle 64 % of the row height
        let e = rect.center().x + ellipse_half_width(rect, dy.abs() + h * 0.32) - pad;
        status_left.map_or(e, |s| e.min(s))
    };
    let (title_dy, sub_dy) = if show_sub { (-7.5 * z, 9.0 * z) } else { (0.0, 0.0) };
    let mut out = CapsuleLayout { icon: None, title: None, subtitle: None, status, truncated: false, title_shown: show_title };
    if n.icon.is_empty() {
        // centred text
        let (title_dy, sub_dy) = if show_sub { (-7.0 * z, 9.0 * z) } else { (0.0, 0.0) };
        if show_title {
            let h = title_size * 1.25;
            let half = (right_at(title_dy, h) - rect.center().x).max(0.0);
            let f = crate::text::fit_galley(painter, n.title, FontId::new(title_size, fam.clone()), c.text, 2.0 * half);
            truncated |= f.truncated;
            out.title = Some((pos2(rect.center().x - f.width() / 2.0, cy + title_dy - f.size().y / 2.0), f.galley));
        }
        if show_sub {
            let h = sub_size * 1.25;
            let half = (right_at(sub_dy, h) - rect.center().x).max(0.0);
            let f = crate::text::fit_galley(painter, n.subtitle, FontId::proportional(sub_size), c.text_faint, 2.0 * half);
            truncated |= f.truncated;
            out.subtitle = Some((pos2(rect.center().x - f.width() / 2.0, cy + sub_dy - f.size().y / 2.0), f.galley));
        }
        out.truncated = truncated;
        return out;
    }
    let ic = pos2(rect.min.x + rect.height() * 0.62, cy);
    let r = rect.height() * 0.30;
    let icon_size = 15.0 * z;
    if icon_size * lod >= MIN_CANVAS_FONT * 0.8 {
        out.icon = Some((ic, r, painter.layout_no_wrap(n.icon.to_owned(), FontId::proportional(icon_size), n.role)));
    }
    let tx = ic.x + r + 9.0 * z;
    if show_title {
        let f = crate::text::fit_galley(painter, n.title, FontId::new(title_size, fam), c.text, right_at(title_dy, title_size * 1.25) - tx);
        truncated |= f.truncated;
        out.title = Some((pos2(tx, cy + title_dy - f.size().y / 2.0), f.galley));
    }
    if show_sub {
        let f = crate::text::fit_galley(
            painter,
            n.subtitle,
            FontId::proportional(sub_size),
            c.text_faint,
            right_at(sub_dy, sub_size * 1.25) - tx,
        );
        truncated |= f.truncated;
        out.subtitle = Some((pos2(tx, cy + sub_dy - f.size().y / 2.0), f.galley));
    }
    out.truncated = truncated;
    out
}

/// A rounded pill (chip) with text, sized from the measured text between
/// `min_w` and `max_w`; the text is elided beyond that. `rect.min` and the
/// height come from `at`. Returns the drawn rect and whether the text was
/// shortened.
pub struct Pill<'a> {
    pub text: &'a str,
    pub font: FontId,
    pub text_color: Color32,
    pub fill: Color32,
    pub stroke: Stroke,
    pub min_w: f32,
    pub max_w: f32,
    pub pad: f32,
}

/// Draw a [`Pill`] with its left edge at `left_center`.
pub fn pill(painter: &Painter, left_center: Pos2, height: f32, p: &Pill<'_>) -> (Rect, bool) {
    let f = crate::text::fit_galley(painter, p.text, p.font.clone(), p.text_color, (p.max_w - 2.0 * p.pad).max(0.0));
    let w = (f.width() + 2.0 * p.pad).clamp(p.min_w, p.max_w.max(p.min_w));
    let rect = Rect::from_min_size(pos2(left_center.x, left_center.y - height / 2.0), vec2(w, height));
    let rr = CornerRadius::same((height / 2.0).min(255.0) as u8);
    painter.rect_filled(rect, rr, p.fill);
    if p.stroke.width > 0.0 {
        painter.rect_stroke(rect, rr, p.stroke, StrokeKind::Inside);
    }
    let truncated = f.truncated;
    painter.galley(pos2(rect.min.x + p.pad, rect.center().y - f.size().y / 2.0), f.galley, p.text_color);
    (rect, truncated)
}

/// The main server's API endpoint, drawn as part of the main server node: a
/// socket on the capsule's rim, a short stem and a docked pill with the port.
pub struct ApiPort<'a> {
    /// Port of the endpoint (shown as `:port`).
    pub port: &'a str,
    /// Extra note on the right of the pill (e.g. "on pc2" for a split file).
    pub note: Option<&'a str>,
    /// Draw in the warning colour (the endpoint is not with the main server).
    pub warn: bool,
    pub hover: bool,
    pub selected: bool,
    pub zoom: f32,
}

/// Where the API pill docks under a main server capsule `capsule` (same
/// units as `capsule`; `zoom` scales the gap and height). The compact pill
/// sits right of centre so links reaching the capsule from below stay clear;
/// `wide` spans the capsule (room for a note).
pub fn api_port_rect(capsule: Rect, zoom: f32, wide: bool) -> Rect {
    let h = 21.0 * zoom;
    let y = capsule.max.y + 6.0 * zoom;
    let (x0, x1) = if wide {
        let inset = capsule.width() * 0.09;
        (capsule.min.x + inset, capsule.max.x - inset)
    } else {
        let x0 = capsule.center().x + 6.0 * zoom;
        // room for "API :65535" even under a narrow capsule
        (x0, (capsule.max.x - 2.0 * zoom).max(x0 + 86.0 * zoom))
    };
    Rect::from_min_max(pos2(x0, y), pos2(x1, y + h))
}

/// Draw the API endpoint pill `pill` docked under the main server capsule
/// `capsule` (both in screen coordinates). The pill grows to the right when
/// its text needs more room; the rect actually drawn is returned.
pub fn api_port(painter: &Painter, capsule: Rect, pill: Rect, c: &Colors, dark: bool, p: &ApiPort<'_>) -> Rect {
    let z = p.zoom;
    let col = if p.warn { crate::palette::WARNING } else { crate::palette::role::API_SERVER };
    let (pad, gap) = (8.0 * z, 5.0 * z);
    let label = painter.layout_no_wrap(format!("{} API", crate::icons::PLUGS_CONNECTED), FontId::proportional((10.5 * z).max(5.0)), col);
    let port = painter.layout_no_wrap(format!(":{}", p.port), FontId::monospace((10.0 * z).max(5.0)), c.text);
    let note = p
        .note
        .map(|n| painter.layout_no_wrap(n.to_string(), FontId::proportional((9.0 * z).max(5.0)), if p.warn { col } else { c.text_faint }));
    let need = pad + label.size().x + gap + port.size().x + note.as_ref().map_or(0.0, |g| 2.0 * gap + g.size().x) + pad;
    let pill = Rect::from_min_size(pill.min, vec2(pill.width().max(need), pill.height()));
    // the socket sits on the capsule's rim straight above the pill
    let (cx, rx, ry) = (capsule.center().x, capsule.width() / 2.0, capsule.height() / 2.0);
    let sx = pill.center().x.clamp(capsule.min.x + rx * 0.2, capsule.max.x - rx * 0.2);
    let socket = pos2(sx, capsule.center().y + ry * (1.0 - ((sx - cx) / rx).powi(2)).max(0.0).sqrt());
    let stem = Stroke::new(1.4 * z.max(0.6), alpha(col, 170));
    painter.line_segment([socket, pos2(socket.x, pill.min.y)], stem);
    painter.circle(socket, 3.6 * z.max(0.6), if dark { c.panel } else { Color32::WHITE }, Stroke::new(1.3 * z.max(0.6), col));
    let r = pill.height() / 2.0;
    if p.selected || p.hover {
        glow_rect(painter, pill, r, if p.selected { c.glow } else { col }, if p.selected { 1.0 } else { 0.5 });
    }
    let rr = CornerRadius::same(r.min(255.0) as u8);
    painter.rect_filled(pill, rr, alpha(col, if dark { 34 } else { 30 }));
    let border = if p.selected { c.glow } else { alpha(col, 190) };
    painter.rect_stroke(pill, rr, Stroke::new(1.1, border), StrokeKind::Inside);
    let cy = pill.center().y;
    let lx = pill.min.x + pad;
    let port_x = lx + label.size().x + gap;
    painter.galley(pos2(lx, cy - label.size().y / 2.0), label.clone(), col);
    painter.galley(pos2(port_x, cy - port.size().y / 2.0), port.clone(), c.text);
    if let Some(g) = note {
        painter.galley(pos2(pill.max.x - pad - g.size().x, cy - g.size().y / 2.0), g, col);
    }
    pill
}

/// Elliptical arc from `start` spanning `sweep` radians.
pub fn arc(painter: &Painter, c: Pos2, rx: f32, ry: f32, start: f32, sweep: f32, stroke: Stroke) {
    let n = ((sweep.abs() / TAU) * 72.0).ceil().max(2.0) as usize;
    let pts: Vec<Pos2> = (0..=n)
        .map(|i| {
            let a = start + sweep * i as f32 / n as f32;
            pos2(c.x + rx * a.cos(), c.y + ry * a.sin())
        })
        .collect();
    painter.add(PathShape::line(pts, PathStroke::new(stroke.width, stroke.color)));
}

/// Line style of an edge.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Dash {
    Solid,
    Dashed,
    Dotted,
}

/// Visual description of an edge.
pub struct Edge {
    pub color: Color32,
    pub width: f32,
    pub dash: Dash,
    /// Arrowhead at the end.
    pub arrow: bool,
    /// Flowing particles: phase (0..1) and count; `None` = static.
    pub flow: Option<(f32, usize)>,
    /// Particles flow both ways.
    pub bidirectional: bool,
    pub glow: bool,
}

fn bezier(p0: Pos2, p1: Pos2, p2: Pos2, p3: Pos2, t: f32) -> Pos2 {
    let u = 1.0 - t;
    let v = p0.to_vec2() * (u * u * u) + p1.to_vec2() * (3.0 * u * u * t) + p2.to_vec2() * (3.0 * u * t * t) + p3.to_vec2() * (t * t * t);
    v.to_pos2()
}

/// Control points of a gentle S-curve between `a` and `b`.
pub fn curve(a: Pos2, b: Pos2) -> [Pos2; 4] {
    let d = b - a;
    let bend = if d.x.abs() > d.y.abs() { vec2(d.x * 0.45, 0.0) } else { vec2(0.0, d.y * 0.45) };
    [a, a + bend, b - bend, b]
}

/// Sample a cubic Bézier.
pub fn sample(cp: [Pos2; 4], n: usize) -> Vec<Pos2> {
    (0..=n).map(|i| bezier(cp[0], cp[1], cp[2], cp[3], i as f32 / n as f32)).collect()
}

/// Draw a smooth edge with optional glow, dashes, arrowhead and particles.
pub fn edge(painter: &Painter, cp: [Pos2; 4], e: &Edge) {
    let pts = sample(cp, 40);
    if e.glow {
        painter.add(PathShape::line(pts.clone(), PathStroke::new(e.width * 4.0, alpha(e.color, 28))));
    }
    match e.dash {
        Dash::Solid => {
            painter.add(PathShape::line(pts.clone(), PathStroke::new(e.width, e.color)));
        }
        Dash::Dashed => painter.extend(Shape::dashed_line(&pts, Stroke::new(e.width, e.color), 7.0, 5.0)),
        Dash::Dotted => painter.extend(Shape::dotted_line(&pts, e.color, 6.0, e.width * 0.8)),
    }
    if e.arrow {
        let tip = pts[pts.len() - 1];
        let back = pts[pts.len() - 4];
        let dir = (tip - back).normalized();
        let n = vec2(-dir.y, dir.x);
        let s = 6.0 + e.width;
        painter.add(Shape::convex_polygon(
            vec![tip, tip - dir * s * 1.6 + n * s * 0.75, tip - dir * s * 1.6 - n * s * 0.75],
            e.color,
            Stroke::NONE,
        ));
    }
    if let Some((ph, count)) = e.flow {
        for k in 0..count {
            let mut t = (ph + k as f32 / count as f32).fract();
            if e.bidirectional && k % 2 == 1 {
                t = 1.0 - t;
            }
            let p = bezier(cp[0], cp[1], cp[2], cp[3], t);
            painter.circle_filled(p, e.width * 2.6, alpha(e.color, 50));
            painter.circle_filled(p, e.width * 1.2, mix(e.color, Color32::WHITE, 0.4));
        }
    }
}

/// Glassmorphism panel: translucent fill, top sheen, hairline border, inner glow.
pub fn glass(painter: &Painter, rect: Rect, radius: f32, c: &Colors, dark: bool) {
    let r = CornerRadius::same(radius as u8);
    painter.rect_filled(rect.translate(vec2(0.0, 6.0)).expand(2.0), r, alpha(Color32::BLACK, if dark { 60 } else { 18 }));
    painter.rect_filled(
        rect,
        r,
        if dark { Color32::from_rgba_unmultiplied(18, 18, 28, 225) } else { Color32::from_rgba_unmultiplied(255, 255, 255, 235) },
    );
    painter.rect_filled(rect, r, c.glass);
    // sheen on the upper part
    let sheen = Rect::from_min_max(rect.min + vec2(radius * 0.5, 1.0), pos2(rect.max.x - radius * 0.5, rect.min.y + 1.6));
    painter.rect_filled(sheen, 1, alpha(Color32::WHITE, if dark { 40 } else { 160 }));
    painter.rect_stroke(rect, r, Stroke::new(1.0, c.border), StrokeKind::Inside);
    painter.rect_stroke(
        rect.shrink(1.0),
        CornerRadius::same((radius - 1.0).max(0.0) as u8),
        Stroke::new(1.0, alpha(Color32::WHITE, if dark { 7 } else { 60 })),
        StrokeKind::Inside,
    );
}

/// HUD corner brackets.
pub fn hud_brackets(painter: &Painter, rect: Rect, color: Color32, len: f32) {
    let s = Stroke::new(1.5, color);
    for (corner, dx, dy) in
        [(rect.left_top(), 1.0, 1.0), (rect.right_top(), -1.0, 1.0), (rect.left_bottom(), 1.0, -1.0), (rect.right_bottom(), -1.0, -1.0)]
    {
        painter.line_segment([corner, corner + vec2(len * dx, 0.0)], s);
        painter.line_segment([corner, corner + vec2(0.0, len * dy)], s);
    }
}

/// Radial gauge (270° sweep) with centred label.
#[allow(clippy::too_many_arguments)]
pub fn gauge(painter: &Painter, center: Pos2, radius: f32, frac: f32, color: Color32, track: Color32, label: &str, text: Color32) {
    let start = TAU * 0.375;
    let sweep = TAU * 0.75;
    arc(painter, center, radius, radius, start, sweep, Stroke::new(radius * 0.16, track));
    arc(painter, center, radius, radius, start, sweep * frac.clamp(0.0, 1.0), Stroke::new(radius * 0.16, color));
    painter.text(center, Align2::CENTER_CENTER, label, FontId::monospace(radius * 0.42), text);
}

/// Sparkline of `values` inside `rect`.
pub fn sparkline(painter: &Painter, rect: Rect, values: &[f32], color: Color32) {
    if values.len() < 2 {
        return;
    }
    let (lo, hi) = values.iter().fold((f32::INFINITY, f32::NEG_INFINITY), |(a, b), v| (a.min(*v), b.max(*v)));
    let span = (hi - lo).max(1e-6);
    let pts: Vec<Pos2> = values
        .iter()
        .enumerate()
        .map(|(i, v)| pos2(rect.min.x + rect.width() * i as f32 / (values.len() - 1) as f32, rect.max.y - rect.height() * (v - lo) / span))
        .collect();
    let mut area = pts.clone();
    area.push(rect.right_bottom());
    area.push(rect.left_bottom());
    let mut mesh = Mesh::default();
    for p in &pts {
        mesh.colored_vertex(*p, alpha(color, 60));
        mesh.colored_vertex(pos2(p.x, rect.max.y), alpha(color, 0));
    }
    for i in 0..pts.len() as u32 - 1 {
        let b = i * 2;
        mesh.add_triangle(b, b + 1, b + 2);
        mesh.add_triangle(b + 1, b + 3, b + 2);
    }
    painter.add(Shape::mesh(mesh));
    painter.add(PathShape::line(pts, PathStroke::new(1.6, color)));
}

/// Radial vignette only (page backgrounds behind forms).
pub fn vignette(painter: &Painter, rect: Rect, c: &Colors, dark: bool) {
    painter.rect_filled(rect, 0, c.bg);
    let center = rect.center_top() + vec2(0.0, rect.height() * 0.25);
    for i in (1..=8).rev() {
        let f = i as f32 / 8.0;
        let r = Rect::from_center_size(center, vec2(rect.width() * (0.5 + f), rect.height() * (0.4 + f)));
        ellipse_fill(painter, r, alpha(c.bg_center, ((1.0 - f) * if dark { 60.0 } else { 110.0 }) as u8));
    }
}

/// Deep-space background: radial vignette, parallax dot grid, faint scanlines.
pub fn space_background(painter: &Painter, rect: Rect, c: &Colors, pan: Vec2, zoom: f32, dark: bool) {
    painter.rect_filled(rect, 0, c.bg);
    // radial vignette: concentric ellipses fading out
    let center = rect.center();
    for i in (1..=10).rev() {
        let f = i as f32 / 10.0;
        let r = Rect::from_center_size(center, rect.size() * (0.45 + f * 0.9));
        ellipse_fill(painter, r, alpha(c.bg_center, ((1.0 - f) * if dark { 70.0 } else { 120.0 }) as u8));
    }
    // two parallax layers of dots
    for (layer, step, size, a) in [(0.55f32, 64.0f32, 1.0f32, 0.55f32), (1.0, 32.0, 1.15, 1.0)] {
        let s = step * zoom.max(0.35);
        if s < 9.0 {
            continue;
        }
        let off = vec2((pan.x * layer).rem_euclid(s), (pan.y * layer).rem_euclid(s));
        let col = alpha(c.grid, (c.grid.a() as f32 * a * 1.6).min(255.0) as u8);
        let mut y = rect.min.y + off.y;
        while y < rect.max.y {
            let mut x = rect.min.x + off.x;
            while x < rect.max.x {
                painter.circle_filled(pos2(x, y), size, col);
                x += s;
            }
            y += s;
        }
    }
    if dark {
        let mut y = rect.min.y;
        while y < rect.max.y {
            painter.hline(rect.x_range(), y, Stroke::new(1.0, alpha(Color32::WHITE, 3)));
            y += 4.0;
        }
    }
}
