//! The Nerlnet logo with depth, after the shared logo-depth spec (the values
//! of the website's CSS and SVG masters, `docs/tools/gen_logo_glow.py`): a
//! four-layer brand halo behind the mark (crimson bloom, a brighter crimson
//! top-left, violet right, teal below), a tight edge glow, a soft drop shadow
//! (plus a warm ambient one on light grounds) and a rim highlight on dark
//! grounds. The bright crimson is a lighter tint of the brand crimson (same
//! hue), not another red. The logo image is drawn last, untouched and crisp.
//! Everything is painted inside the room [`with_depth`] allocates, so nothing
//! is clipped by the layout, and nothing animates.

use crate::palette::{alpha, mix, ThemeMode, CRIMSON, WHITE};
use egui::epaint::{Mesh, PathShape, PathStroke, Shadow};
use egui::{pos2, vec2, Color32, CornerRadius, Pos2, Rect, Response, Sense, Ui, Vec2};

/// Which part of the image casts the shadow.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum LogoShape {
    /// The round mark filling the image.
    Mark,
    /// The logo on its rounded card (the card casts the shadow).
    Card,
    /// Mark above the wordmark on a transparent background.
    Stacked,
}

/// Violet and teal of the brand halo, per ground.
pub const HALO_VIOLET_DARK: Color32 = Color32::from_rgb(0xA7, 0x8B, 0xFA);
pub const HALO_VIOLET_LIGHT: Color32 = Color32::from_rgb(0x8B, 0x5C, 0xF6);
pub const HALO_TEAL_DARK: Color32 = Color32::from_rgb(0x22, 0xD3, 0xEE);
pub const HALO_TEAL_LIGHT: Color32 = Color32::from_rgb(0x08, 0x91, 0xB2);

/// The bright crimson of the halo and the edge glow: the brand crimson
/// lightened toward white (same hue), stronger on dark grounds.
pub fn bright_crimson(dark: bool) -> Color32 {
    mix(CRIMSON, WHITE, if dark { 0.33 } else { 0.15 })
}

/// Stops (fraction of the layer radius) of the halo falloff `(1 − t²)^1.5`.
const STOPS: [f32; 7] = [0.0, 0.2, 0.4, 0.6, 0.75, 0.9, 1.0];

/// One halo layer: colour, centre offset and radius (in R), alphas at [`STOPS`].
struct Layer {
    color: Color32,
    dx: f32,
    dy: f32,
    rad: f32,
    a: [u8; 7],
}

fn layers(dark: bool) -> [Layer; 4] {
    let bright = bright_crimson(dark);
    if dark {
        [
            Layer { color: CRIMSON, dx: 0.0, dy: 0.0, rad: 1.85, a: [158, 149, 122, 81, 46, 13, 0] },
            Layer { color: bright, dx: -0.22, dy: -0.20, rad: 1.60, a: [204, 192, 157, 104, 59, 17, 0] },
            Layer { color: HALO_VIOLET_DARK, dx: 0.30, dy: -0.04, rad: 1.50, a: [178, 168, 137, 91, 52, 15, 0] },
            Layer { color: HALO_TEAL_DARK, dx: 0.06, dy: 0.40, rad: 1.45, a: [178, 168, 137, 91, 52, 15, 0] },
        ]
    } else {
        [
            Layer { color: CRIMSON, dx: 0.0, dy: 0.0, rad: 1.80, a: [56, 53, 43, 29, 16, 5, 0] },
            Layer { color: bright, dx: -0.22, dy: -0.20, rad: 1.55, a: [112, 106, 86, 57, 32, 9, 0] },
            Layer { color: HALO_VIOLET_LIGHT, dx: 0.30, dy: -0.04, rad: 1.45, a: [102, 96, 79, 52, 30, 8, 0] },
            Layer { color: HALO_TEAL_LIGHT, dx: 0.06, dy: 0.40, rad: 1.40, a: [102, 96, 79, 52, 30, 8, 0] },
        ]
    }
}

/// Mark diameter below which the compact halo is used.
pub const COMPACT_BELOW: f32 = 64.0;

/// The circle (centre, ring radius R) of the mark inside a logo image `rect`.
pub fn mark_circle(rect: Rect, shape: LogoShape) -> (Pos2, f32) {
    match shape {
        LogoShape::Mark => (rect.center(), rect.width().min(rect.height()) / 2.0),
        // the mark sits in the upper part of the original logo artwork
        LogoShape::Card | LogoShape::Stacked => (pos2(rect.center().x, rect.top() + rect.height() * 0.39), rect.width() * 0.31),
    }
}

/// Room kept on every side of a logo image of `size` for its halo: 0.475 of
/// the mark's diameter, 0.275 for a compact halo (mark under 64 pt).
pub fn margin(size: Vec2, shape: LogoShape) -> f32 {
    let (_, r) = mark_circle(Rect::from_min_size(Pos2::ZERO, size), shape);
    let d = 2.0 * r;
    ((if d < COMPACT_BELOW { 0.275 } else { 0.475 }) * d).ceil()
}

/// Paint the halo, edge glow, shadows and rim of a logo drawn in `logo`.
/// Everything stays inside `room` (the halo shrinks when `room` is tighter
/// than the spec's clear space).
pub fn paint_depth(painter: &egui::Painter, logo: Rect, room: Rect, shape: LogoShape, mode: ThemeMode) {
    let dark = mode.is_dark();
    let (mc, r) = mark_circle(logo, shape);
    if r <= 0.0 {
        return;
    }
    let mut k: f32 = if 2.0 * r < COMPACT_BELOW { 0.8 } else { 1.0 };
    let overflow = |k: f32| {
        layers(dark).iter().fold(f32::MIN, |m, l| {
            let c = mc + vec2(l.dx, l.dy) * r * k;
            let room_left = (c.x - room.left()).min(room.right() - c.x).min(c.y - room.top()).min(room.bottom() - c.y);
            m.max(l.rad * r * k - room_left)
        })
    };
    while k > 0.3 && overflow(k) > 0.0 {
        k -= 0.02;
    }
    // 1. halo
    for l in layers(dark) {
        let c = mc + vec2(l.dx, l.dy) * r * k;
        let stops: Vec<(Vec2, Color32)> = STOPS.iter().zip(l.a).map(|(t, a)| (Vec2::splat(t * l.rad * r * k), alpha(l.color, a))).collect();
        painter.add(radial_mesh(c, &stops, 64));
    }
    let circle = Rect::from_center_size(mc, Vec2::splat(2.0 * r));
    let round = CornerRadius::same(r.round().min(255.0) as u8);
    let px = |v: f32| v.round().clamp(0.0, 127.0) as i8;
    let blur = |v: f32| v.round().clamp(0.0, 255.0) as u8;
    // 2. edge glow hugging the ring (an opaque card would hide it)
    if shape != LogoShape::Card {
        let color = if dark { alpha(bright_crimson(true), 140) } else { alpha(CRIMSON, 66) };
        painter.add(Shadow { offset: [0, 0], blur: blur(0.25 * r), spread: 0, color }.as_shape(circle, round));
    }
    // 3. drop shadows: the card casts them for a card logo, the mark otherwise
    let (body, body_round) = match shape {
        LogoShape::Card => (logo, CornerRadius::same((logo.height() * 0.12).round().min(255.0) as u8)),
        _ => (circle, round),
    };
    let shadows: Vec<Shadow> = if dark {
        vec![Shadow { offset: [0, px(0.05 * r)], blur: blur(0.175 * r), spread: 0, color: Color32::from_black_alpha(115) }]
    } else {
        vec![
            Shadow { offset: [0, px(0.04 * r)], blur: blur(0.09 * r), spread: 0, color: Color32::from_rgba_unmultiplied(20, 24, 40, 76) },
            Shadow { offset: [0, px(0.12 * r)], blur: blur(0.40 * r), spread: 0, color: alpha(CRIMSON, 56) },
        ]
    };
    for s in shadows {
        painter.add(s.as_shape(body, body_round));
    }
    // 4. rim highlight (dark, R >= 12): a glassy top arc just outside the ring
    if dark && r >= 12.0 && shape != LogoShape::Card {
        let n = 24;
        for i in 0..n {
            let a0 = std::f32::consts::PI * (1.0 + i as f32 / n as f32);
            let a1 = std::f32::consts::PI * (1.0 + (i + 1) as f32 / n as f32);
            let w = (-((a0 + a1) / 2.0).sin()).max(0.0); // 1 at the top, 0 at the sides
            let col = Color32::from_white_alpha((76.0 * w * w) as u8);
            let pts = vec![mc + vec2(a0.cos(), a0.sin()) * (r + 0.5), mc + vec2(a1.cos(), a1.sin()) * (r + 0.5)];
            painter.add(PathShape::line(pts, PathStroke::new(1.0, col)));
        }
    }
}

/// A triangle-fan ellipse whose colour goes through `stops` (radii, colour).
fn radial_mesh(c: Pos2, stops: &[(Vec2, Color32)], segments: usize) -> Mesh {
    let mut mesh = Mesh::default();
    mesh.colored_vertex(c, stops[0].1);
    for &(r, col) in &stops[1..] {
        for i in 0..segments {
            let a = i as f32 / segments as f32 * std::f32::consts::TAU;
            mesh.colored_vertex(c + vec2(a.cos() * r.x, a.sin() * r.y), col);
        }
    }
    let ring = |k: usize, i: usize| (1 + k * segments + i % segments) as u32;
    for i in 0..segments {
        mesh.add_triangle(0, ring(0, i), ring(0, i + 1));
    }
    for k in 0..stops.len() - 2 {
        for i in 0..segments {
            mesh.add_triangle(ring(k, i), ring(k + 1, i), ring(k + 1, i + 1));
            mesh.add_triangle(ring(k, i), ring(k + 1, i + 1), ring(k, i + 1));
        }
    }
    mesh
}

/// The shape of [`crate::assets::logo`] in `mode`: on its card in dark mode,
/// mark above the wordmark in light mode.
pub fn logo_shape(mode: ThemeMode) -> LogoShape {
    if mode.is_dark() {
        LogoShape::Card
    } else {
        LogoShape::Stacked
    }
}

/// Allocate the logo `image` at `size` with room for its halo and shadow,
/// paint the depth and then the image, crisp and unchanged.
pub fn with_depth(ui: &mut Ui, image: egui::Image<'static>, size: Vec2, shape: LogoShape) -> Response {
    let m = margin(size, shape);
    let (room, resp) = ui.allocate_exact_size(size + Vec2::splat(2.0 * m), Sense::hover());
    let logo = Rect::from_center_size(room.center(), size);
    if ui.is_rect_visible(room) {
        paint_depth(ui.painter(), logo, room, shape, ThemeMode::of_ui(ui));
        image.paint_at(ui, logo);
    }
    resp
}

/// The full logo of `mode` with depth (see [`with_depth`]).
pub fn logo(ui: &mut Ui, size: Vec2) -> Response {
    let mode = ThemeMode::of_ui(ui);
    with_depth(ui, crate::assets::logo(mode), size, logo_shape(mode))
}

/// The round mark with depth (see [`with_depth`]).
pub fn mark(ui: &mut Ui, side: f32) -> Response {
    let mode = ThemeMode::of_ui(ui);
    with_depth(ui, crate::assets::mark(mode), Vec2::splat(side), LogoShape::Mark)
}
