//! Connected bubble spheres: the entities of a cluster diagram and the
//! tubes that join them (NerlDesigner's cluster canvas, NerlWorld's network
//! map).
//!
//! A sphere is a bubble: a half-transparent body (the canvas, grid and tube
//! ends show through it), denser towards a thin, bright Fresnel rim with a
//! gentle iridescent film, a window highlight along the upper-left rim, a
//! small glint at the lower right, a faint inner reflection and a soft,
//! light, floating shadow. A denser inner disc backs the glyph so it stays
//! readable. Every layer is a radial gradient or an arc strip built as a
//! mesh with per-vertex alpha, so the look matches the SVG export layer for
//! layer. Tubes are four strokes (shadow, body, underside, sheen) that run
//! behind the bubble to the edge of the glyph backing and bend only when a
//! sphere is in the way.
//!
//! All visual parameters live in [`SphereStyle`] and [`TubeStyle`] (one value
//! per theme), so the look is tuned in one place.

use crate::paint::{self, Edge};
use crate::palette::{self, alpha, mix, Colors};
use egui::epaint::{Mesh, PathShape, PathStroke, Vertex, WHITE_UV};
use egui::{pos2, vec2, Color32, CornerRadius, FontId, Galley, Painter, Pos2, Rect, Shape, Stroke, Vec2};
use std::f32::consts::{PI, TAU};
use std::sync::Arc;

/// Glyph size as a fraction of the sphere radius (it sits on the backing).
pub const GLYPH: f32 = 0.66;

/// Ink black that keeps shading from going muddy.
pub const INK: Color32 = Color32::from_rgb(0x0A, 0x0B, 0x10);
const W: Color32 = Color32::WHITE;
/// Text colour on badges.
const BADGE_INK: Color32 = Color32::from_rgb(0x12, 0x13, 0x1A);

// ---------------------------------------------------------------------------
// Styles
// ---------------------------------------------------------------------------

/// Visual parameters of a bubble sphere (one value per theme). Alphas are
/// 0..1; lengths are fractions of the radius unless noted otherwise.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SphereStyle {
    pub dark: bool,
    /// Colour under the labels (device frame over the canvas): label plates,
    /// LED and badge cut-outs, glyph contrast.
    pub surface: Color32,
    /// Half-transparent body: alpha at the centre, at 0.70 r and at the rim
    /// (denser towards the rim, like a soap film seen edge-on).
    pub body_c: f32,
    pub body_m: f32,
    pub body_e: f32,
    /// Rim colour of the body: the hue mixed this much towards white.
    pub rim_tint: f32,
    /// Fresnel rim: peak alpha and how far its colour mixes towards white.
    pub fresnel_a: f32,
    pub fresnel_white: f32,
    /// Iridescent film on the rim: alpha and the largest hue drift (degrees).
    pub irid_a: f32,
    pub irid_deg: f32,
    /// Faint inner reflection of the far wall (lower half): peak alpha.
    pub inner_a: f32,
    /// Window highlight along the upper-left rim and the lower-right glint.
    pub window_a: f32,
    pub glint_a: f32,
    /// Glyph backing: alpha of the denser inner disc (the glyph's contrast is
    /// measured on it) and its radius.
    pub core_a: f32,
    pub back_r: f32,
    /// Outline (1 px): mix towards white (dark) or ink (light) and alpha.
    pub outline_mix: f32,
    pub outline_a: f32,
    /// Soft floating shadow (hue-tinted) and a faint contact shadow.
    pub shadow_ink: Color32,
    pub shadow_hue: f32,
    pub shadow_a: f32,
    pub contact_a: f32,
    /// Label plates: alpha of `surface`.
    pub plate_a: f32,
    /// Neutral selection ring colour.
    pub select: Color32,
    /// Violet ink of federated markings (tags, hull border).
    pub violet_ink: Color32,
    /// Tag colour of an FL server worker and hull pill text.
    pub fl_tag: Color32,
    pub text: Color32,
    pub text_weak: Color32,
    pub text_faint: Color32,
}

impl SphereStyle {
    pub fn dark() -> SphereStyle {
        SphereStyle {
            dark: true,
            // a device frame over the vignette near the canvas centre, where
            // clusters sit: label plates match it instead of showing as boxes
            surface: Color32::from_rgb(0x17, 0x17, 0x1E),
            body_c: 0.30,
            body_m: 0.36,
            body_e: 0.62,
            rim_tint: 0.18,
            fresnel_a: 0.78,
            fresnel_white: 0.62,
            irid_a: 0.28,
            irid_deg: 26.0,
            inner_a: 0.16,
            window_a: 0.92,
            glint_a: 0.50,
            core_a: 0.88,
            back_r: 0.56,
            outline_mix: 0.50,
            outline_a: 0.70,
            shadow_ink: Color32::BLACK,
            shadow_hue: 0.35,
            shadow_a: 0.30,
            contact_a: 0.10,
            plate_a: 0.80,
            select: Color32::from_rgb(0xEE, 0xEF, 0xF4),
            violet_ink: Color32::from_rgb(0xA7, 0x8B, 0xFA),
            fl_tag: Color32::from_rgb(0xC4, 0xB5, 0xFD),
            text: Color32::from_rgb(0xEE, 0xEF, 0xF4),
            text_weak: Color32::from_rgb(0xA6, 0xA9, 0xB8),
            text_faint: Color32::from_rgb(0x70, 0x74, 0x86),
        }
    }

    pub fn light() -> SphereStyle {
        SphereStyle {
            dark: false,
            surface: Color32::from_rgb(0xFC, 0xFC, 0xFE),
            body_c: 0.24,
            body_m: 0.30,
            body_e: 0.58,
            rim_tint: 0.10,
            fresnel_a: 0.70,
            fresnel_white: 1.0,
            irid_a: 0.24,
            irid_deg: 26.0,
            inner_a: 0.30,
            window_a: 0.96,
            glint_a: 0.60,
            core_a: 0.88,
            back_r: 0.56,
            // a defined edge on white: at least 3:1 against the surface
            outline_mix: 0.46,
            outline_a: 0.75,
            shadow_ink: Color32::from_rgb(0x14, 0x18, 0x28),
            shadow_hue: 0.45,
            shadow_a: 0.12,
            contact_a: 0.06,
            plate_a: 0.85,
            select: Color32::from_rgb(0x12, 0x13, 0x1A),
            violet_ink: Color32::from_rgb(0x6D, 0x28, 0xD9),
            fl_tag: Color32::from_rgb(0x6D, 0x28, 0xD9),
            text: Color32::from_rgb(0x12, 0x13, 0x1A),
            text_weak: Color32::from_rgb(0x4A, 0x4E, 0x5E),
            text_faint: Color32::from_rgb(0x84, 0x88, 0x98),
        }
    }

    pub fn for_theme(dark: bool) -> SphereStyle {
        if dark {
            SphereStyle::dark()
        } else {
            SphereStyle::light()
        }
    }

    /// The label plate colour.
    pub fn plate(&self) -> Color32 {
        fa(self.surface, self.plate_a)
    }
}

/// Kind of a tube (width and colour).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TubeKind {
    /// Router to main server, source or client.
    Conn,
    /// Router to router.
    Backbone,
    /// Main server to its API satellite (always straight).
    Control,
}

/// Visual parameters of tubes (one value per theme).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct TubeStyle {
    pub conn: Color32,
    pub conn_sheen: Color32,
    pub backbone: Color32,
    pub backbone_sheen: Color32,
    pub sheen_a: f32,
    pub shadow: Color32,
    pub shadow_a: f32,
    /// Hosting stems (client to workers).
    pub stem: Color32,
    /// Federated sync arcs.
    pub sync: Color32,
    /// Traffic dots: core colour, halo (dark) or ring (light).
    pub dot: Color32,
    pub dot_halo: Option<Color32>,
    pub dot_ring: Option<Color32>,
    /// Clearance (canvas units) a tube keeps from spheres it passes.
    pub clearance: f32,
    pub dark: bool,
}

impl TubeStyle {
    pub fn dark() -> TubeStyle {
        TubeStyle {
            conn: Color32::from_rgb(0x5A, 0x63, 0x78),
            conn_sheen: Color32::from_rgb(0x8F, 0x98, 0xAE),
            backbone: Color32::from_rgb(0x6B, 0x74, 0x89),
            backbone_sheen: Color32::from_rgb(0xA3, 0xAC, 0xC0),
            sheen_a: 0.55,
            shadow: Color32::BLACK,
            shadow_a: 0.45,
            stem: fa(W, 0.24),
            sync: Color32::from_rgb(0x8B, 0x5C, 0xF6),
            dot: Color32::from_rgb(0x59, 0xDE, 0xF2),
            dot_halo: Some(fa(palette::CYAN, 0.22)),
            dot_ring: None,
            clearance: 8.0,
            dark: true,
        }
    }

    pub fn light() -> TubeStyle {
        TubeStyle {
            conn: Color32::from_rgb(0x8C, 0x93, 0xA6),
            conn_sheen: W,
            backbone: Color32::from_rgb(0x7A, 0x82, 0x96),
            backbone_sheen: W,
            sheen_a: 0.75,
            shadow: Color32::from_rgb(0x14, 0x18, 0x28),
            shadow_a: 0.10,
            stem: fa(Color32::from_rgb(0x14, 0x18, 0x28), 0.30),
            sync: fa(Color32::from_rgb(0x6D, 0x28, 0xD9), 0.9),
            dot: Color32::from_rgb(0x0E, 0x74, 0x90),
            dot_halo: None,
            dot_ring: Some(W),
            clearance: 8.0,
            dark: false,
        }
    }

    pub fn for_theme(dark: bool) -> TubeStyle {
        if dark {
            TubeStyle::dark()
        } else {
            TubeStyle::light()
        }
    }

    /// Body colour of a tube kind.
    pub fn body(&self, k: TubeKind) -> Color32 {
        if k == TubeKind::Backbone {
            self.backbone
        } else {
            self.conn
        }
    }
}

/// Colour with alpha `a` (0..1).
fn fa(c: Color32, a: f32) -> Color32 {
    alpha(c, (a.clamp(0.0, 1.0) * 255.0).round() as u8)
}

/// `fg` at alpha `a` composited over the opaque `bg`.
pub fn over(fg: Color32, a: f32, bg: Color32) -> Color32 {
    mix(bg, Color32::from_rgb(fg.r(), fg.g(), fg.b()), a)
}

// ---------------------------------------------------------------------------
// Sizes
// ---------------------------------------------------------------------------

/// Sphere radii at 100 % zoom (canvas units).
pub mod radius {
    pub const MAIN: f32 = 32.0;
    pub const ROUTER: f32 = 26.0;
    pub const CLIENT: f32 = 24.0;
    pub const SOURCE: f32 = 22.0;
    pub const API: f32 = 14.0;
    pub const WORKER: f32 = 14.0;
}

/// Below this on-screen radius in physical pixels a sphere is a flat disc
/// (compare `r * pixels_per_point`, see [`is_flat`]).
pub const LOD_FLAT_PX: f32 = 7.0;

/// Whether a sphere of radius `r` (points) is drawn as a flat disc at `ppp`
/// pixels per point.
pub fn is_flat(r: f32, ppp: f32) -> bool {
    r * ppp < LOD_FLAT_PX
}

/// Hit radius of a sphere of on-screen radius `r` (points).
pub fn hit_radius(r: f32) -> f32 {
    (r + 4.0).max(10.0)
}

// ---------------------------------------------------------------------------
// Geometry
// ---------------------------------------------------------------------------

/// Where the ray from `center` towards `toward` leaves the circle of radius `r`.
pub fn circle_boundary(center: Pos2, r: f32, toward: Pos2) -> Pos2 {
    let d = toward - center;
    let len = d.length();
    if len < 1e-6 {
        return center;
    }
    center + d * (r / len)
}

/// Whether `p` lies inside (or on) the circle.
pub fn in_circle(center: Pos2, r: f32, p: Pos2) -> bool {
    (p - center).length_sq() <= r * r
}

fn bez(cp: &[Pos2; 4], t: f32) -> Pos2 {
    let u = 1.0 - t;
    (cp[0].to_vec2() * (u * u * u)
        + cp[1].to_vec2() * (3.0 * u * u * t)
        + cp[2].to_vec2() * (3.0 * u * t * t)
        + cp[3].to_vec2() * (t * t * t))
        .to_pos2()
}

/// Fraction of the radius at which tubes stop inside a sphere: they run
/// behind the half-transparent bubble (visible through it) and end at the
/// edge of the glyph backing, never under the glyph.
pub const TUBE_CUT: f32 = 0.60;

/// Control points (a cubic carrying a quadratic) of the tube between the
/// spheres (`a`, `ra`) and (`b`, `rb`). Straight by default; when the line
/// would pass within `r + clearance` of a sphere of `obstacles` (centre,
/// radius) it is bent into a quadratic with its control point at the
/// midpoint plus `min(0.18 · length, 40 · zoom)` along the normal, on the
/// side that clears. Both ends are cut at [`TUBE_CUT`]` · r`. Obstacles at
/// either end are ignored.
pub fn link_curve(a: Pos2, ra: f32, b: Pos2, rb: f32, obstacles: &[(Pos2, f32)], clearance: f32, zoom: f32) -> [Pos2; 4] {
    let bend = link_bend(a, ra, b, rb, obstacles, clearance, zoom);
    curve_with_bend(a, ra, b, rb, bend)
}

/// The signed control-point offset [`link_curve`] uses (0 = straight).
pub fn link_bend(a: Pos2, ra: f32, b: Pos2, rb: f32, obstacles: &[(Pos2, f32)], clearance: f32, zoom: f32) -> f32 {
    let d = b - a;
    let len = d.length();
    if len < 1e-3 {
        return 0.0;
    }
    let near: Vec<(Pos2, f32)> = obstacles
        .iter()
        .filter(|(c, r)| (*c - a).length() > (ra * 0.5).max(1.0) && (*c - b).length() > (rb * 0.5).max(1.0) && *r > 0.0)
        .filter(|(c, r)| seg_dist(*c, a, b) < r + clearance + 0.18 * len)
        .copied()
        .collect();
    let clears = |bend: f32| {
        let cp = curve_with_bend(a, 0.0, b, 0.0, bend);
        let pts = if bend == 0.0 { vec![a, b] } else { sample_curve(&cp, 16) };
        near.iter().all(|(c, r)| {
            let m = r + clearance;
            pts.windows(2).all(|s| seg_dist(*c, s[0], s[1]) >= m - 0.5)
        })
    };
    if near.is_empty() || clears(0.0) {
        return 0.0;
    }
    let off = (0.18 * len).min(40.0 * zoom);
    // the side away from the nearest obstacle first
    let n = vec2(-d.y, d.x) / len;
    let nearest =
        near.iter().min_by(|x, y| seg_dist(x.0, a, b).total_cmp(&seg_dist(y.0, a, b))).map(|(c, _)| (*c - a).dot(n)).unwrap_or(0.0);
    let first = if nearest > 0.0 { -off } else { off };
    // the spec's bend first; a deeper one only when that does not clear
    let cap = 0.5 * len;
    for k in [1.0f32, 1.8, 2.6] {
        for cand in [first * k, -first * k] {
            if cand.abs() <= cap.max(off) && clears(cand) {
                return cand;
            }
        }
    }
    first
}

fn seg_dist(p: Pos2, a: Pos2, b: Pos2) -> f32 {
    let ab = b - a;
    let t = ((p - a).dot(ab) / ab.length_sq().max(1e-6)).clamp(0.0, 1.0);
    (a + ab * t - p).length()
}

/// The tube curve for a given control-point offset `bend` (see [`link_curve`]).
pub fn curve_with_bend(a: Pos2, ra: f32, b: Pos2, rb: f32, bend: f32) -> [Pos2; 4] {
    let d = b - a;
    let len = d.length().max(1e-3);
    let n = vec2(-d.y, d.x) / len;
    let ctrl = a + d * 0.5 + n * bend;
    let p0 = circle_boundary(a, ra * TUBE_CUT, if bend == 0.0 { b } else { ctrl });
    let p1 = circle_boundary(b, rb * TUBE_CUT, if bend == 0.0 { a } else { ctrl });
    if bend == 0.0 {
        return [p0, p0 + (p1 - p0) / 3.0, p0 + (p1 - p0) * (2.0 / 3.0), p1];
    }
    [p0, p0 + (ctrl - p0) * (2.0 / 3.0), p1 + (ctrl - p1) * (2.0 / 3.0), p1]
}

/// Sample a link's control points.
pub fn sample_curve(cp: &[Pos2; 4], n: usize) -> Vec<Pos2> {
    (0..=n).map(|i| bez(cp, i as f32 / n as f32)).collect()
}

/// Point at parameter `t` of a link's control points.
pub fn curve_point(cp: &[Pos2; 4], t: f32) -> Pos2 {
    bez(cp, t.clamp(0.0, 1.0))
}

/// Distance from `p` to the curve (sampled), for hit-testing links.
pub fn curve_distance(cp: &[Pos2; 4], p: Pos2) -> f32 {
    sample_curve(cp, 20).windows(2).map(|s| seg_dist(p, s[0], s[1])).fold(f32::INFINITY, f32::min)
}

fn is_straight(cp: &[Pos2; 4]) -> bool {
    let d = cp[3] - cp[0];
    if d.length_sq() < 1e-6 {
        return true;
    }
    let n = vec2(-d.y, d.x).normalized();
    (cp[1] - cp[0]).dot(n).abs() < 0.05 && (cp[2] - cp[0]).dot(n).abs() < 0.05
}

// ---------------------------------------------------------------------------
// Mesh building
// ---------------------------------------------------------------------------

fn segments_for(r_px: f32) -> usize {
    if r_px < 16.0 {
        32
    } else if r_px < 40.0 {
        48
    } else {
        64
    }
}

/// Unit-circle direction tables per segment count.
type DirTables = std::cell::RefCell<std::collections::HashMap<usize, Arc<Vec<(f32, f32)>>>>;

thread_local! {
    /// Unit-circle direction tables per segment count (built once).
    static DIRS: DirTables = Default::default();
}

fn dirs(n: usize) -> Arc<Vec<(f32, f32)>> {
    DIRS.with(|d| {
        d.borrow_mut()
            .entry(n)
            .or_insert_with(|| {
                Arc::new(
                    (0..n)
                        .map(|i| {
                            let t = i as f32 / n as f32 * TAU;
                            (t.cos(), t.sin())
                        })
                        .collect(),
                )
            })
            .clone()
    })
}

/// A radial gradient as a fan: rim point j = `c + rot(rx cos θ, ry sin θ)`;
/// ring k = `origin + t_k (rim_j - origin)`. `stops` start at t = 0.
/// `feather`: one extra transparent ring this far (points) outside the rim.
#[allow(clippy::too_many_arguments)]
fn fan(mesh: &mut Mesh, c: Pos2, rx: f32, ry: f32, rot: f32, origin: Pos2, stops: &[(f32, Color32)], d: &[(f32, f32)], feather: f32) {
    let n = d.len() as u32;
    let (sr, cr) = rot.sin_cos();
    let rim = |j: usize, extra: f32| {
        let (x, y) = (d[j].0 * (rx + extra), d[j].1 * (ry + extra));
        c + vec2(x * cr - y * sr, x * sr + y * cr)
    };
    let base = mesh.vertices.len() as u32;
    mesh.vertices.push(Vertex { pos: origin, uv: WHITE_UV, color: stops[0].1 });
    let mut rings = 0u32;
    for (t, col) in stops.iter().skip(1) {
        for j in 0..d.len() {
            let p = origin + (rim(j, 0.0) - origin) * *t;
            mesh.vertices.push(Vertex { pos: p, uv: WHITE_UV, color: *col });
        }
        rings += 1;
    }
    if feather > 0.0 {
        for j in 0..d.len() {
            mesh.vertices.push(Vertex { pos: rim(j, feather), uv: WHITE_UV, color: Color32::TRANSPARENT });
        }
        rings += 1;
    }
    for i in 0..n {
        mesh.add_triangle(base, base + 1 + i, base + 1 + (i + 1) % n);
    }
    for k in 0..rings.saturating_sub(1) {
        let (r0, r1) = (base + 1 + k * n, base + 1 + (k + 1) * n);
        for i in 0..n {
            let j = (i + 1) % n;
            mesh.add_triangle(r0 + i, r1 + i, r1 + j);
            mesh.add_triangle(r0 + i, r1 + j, r0 + j);
        }
    }
}

/// Shadow under a bubble: a soft, light, hue-tinted shadow offset below it
/// (bubbles float) and a faint contact shadow (draw every shadow before every
/// sphere). `lifted`: dragged.
pub fn sphere_shadow(painter: &Painter, c: Pos2, r: f32, base: Color32, s: &SphereStyle, lifted: bool, offline: bool) {
    let ppp = painter.pixels_per_point();
    if is_flat(r, ppp) {
        return;
    }
    let d = dirs(segments_for(r * ppp).min(48));
    let mut m = Mesh::default();
    m.reserve_vertices(2 + 6 * d.len());
    let dim = if offline { 0.5 } else { 1.0 };
    let base = if offline { offline_base(base) } else { base };
    let ink = mix(s.shadow_ink, base, s.shadow_hue);
    let lift = if lifted { 1.6 } else { 1.0 };
    let sa = s.shadow_a * dim * if lifted { 0.8 } else { 1.0 };
    let sc = c + vec2(0.10 * r * lift, 0.62 * r * lift);
    fan(&mut m, sc, 1.05 * r, 0.62 * r, 0.0, sc, &[(0.0, fa(ink, sa)), (0.5, fa(ink, sa * 0.6)), (1.0, fa(ink, 0.0))], &d, 0.0);
    if !lifted && s.contact_a > 0.0 {
        let cc = c + vec2(0.0, 1.04 * r);
        fan(&mut m, cc, 0.62 * r, 0.12 * r, 0.0, cc, &[(0.0, fa(ink, s.contact_a * dim)), (1.0, fa(ink, 0.0))], &d, 0.0);
    }
    painter.add(Shape::mesh(m));
}

/// Base colour of an offline sphere: desaturated 80 % towards its own grey.
pub fn offline_base(base: Color32) -> Color32 {
    let g = (palette::luminance(base).powf(1.0 / 2.2) * 255.0).round() as u8;
    mix(base, Color32::from_rgb(g, g, g), 0.80)
}

/// `c` with its hue turned by `deg` degrees and its saturation scaled by
/// `sat` (HSL), for the bubble's iridescent film.
pub fn hue_shift(c: Color32, deg: f32, sat: f32) -> Color32 {
    let (r, g, b) = (c.r() as f32 / 255.0, c.g() as f32 / 255.0, c.b() as f32 / 255.0);
    let (mx, mn) = (r.max(g).max(b), r.min(g).min(b));
    let l = (mx + mn) / 2.0;
    let dlt = mx - mn;
    if dlt < 1e-5 {
        return c;
    }
    let s = if l > 0.5 { dlt / (2.0 - mx - mn) } else { dlt / (mx + mn) };
    let h = if mx == r {
        ((g - b) / dlt).rem_euclid(6.0)
    } else if mx == g {
        (b - r) / dlt + 2.0
    } else {
        (r - g) / dlt + 4.0
    } / 6.0;
    let h = (h + deg / 360.0).rem_euclid(1.0);
    let s = (s * sat).clamp(0.0, 1.0);
    let q = if l < 0.5 { l * (1.0 + s) } else { l + s - l * s };
    let p = 2.0 * l - q;
    let ch = |t: f32| {
        let t = t.rem_euclid(1.0);
        let v = if t < 1.0 / 6.0 {
            p + (q - p) * 6.0 * t
        } else if t < 0.5 {
            q
        } else if t < 2.0 / 3.0 {
            p + (q - p) * (2.0 / 3.0 - t) * 6.0
        } else {
            p
        };
        (v * 255.0).round().clamp(0.0, 255.0) as u8
    };
    Color32::from_rgb(ch(h + 1.0 / 3.0), ch(h), ch(h - 1.0 / 3.0))
}

/// Number of vertices of a bubble body of radius `r` (points) at `ppp`
/// pixels per point (for the performance report and tests).
pub fn sphere_vertex_count(r: f32, ppp: f32) -> usize {
    if is_flat(r, ppp) {
        return 24;
    }
    let s = segments_for(r * ppp);
    let body = 1 + 5 * s; // 4 stops + feather
    let irid = 3 * s;
    let backing = 1 + 2 * s;
    let inner = 34;
    let fresnel = 1 + 3 * s;
    let window = 4 * 21;
    let glint = 1 + 2 * 24;
    body + irid + backing + inner + fresnel + window + glint
}

/// A strip along an arc (`a0`..`a1` degrees) between radii `r0` and `r1`
/// with alpha `profile(s)` (s = 0..1 along the arc) of `col`; `feather`
/// (points) adds transparent edge rows so the strip stays anti-aliased.
#[allow(clippy::too_many_arguments)]
fn arc_strip(
    m: &mut Mesh,
    c: Pos2,
    r0: f32,
    r1: f32,
    a0: f32,
    a1: f32,
    n: usize,
    col: Color32,
    feather: f32,
    profile: impl Fn(f32) -> f32,
) {
    let rows: Vec<(f32, bool)> = if feather > 0.0 {
        vec![(r0 - feather, false), (r0, true), (r1, true), (r1 + feather, false)]
    } else {
        vec![(r0, true), (r1, true)]
    };
    let base = m.vertices.len() as u32;
    let k = rows.len() as u32;
    for i in 0..=n {
        let s01 = i as f32 / n as f32;
        let a = (a0 + (a1 - a0) * s01).to_radians();
        let dir = vec2(a.cos(), a.sin());
        let al = profile(s01).clamp(0.0, 1.0);
        for (rr, on) in &rows {
            m.colored_vertex(c + dir * *rr, if *on { fa(col, al) } else { Color32::TRANSPARENT });
        }
    }
    for i in 0..n as u32 {
        for j in 0..k - 1 {
            let (p, q) = (base + i * k + j, base + (i + 1) * k + j);
            m.add_triangle(p, q, q + 1);
            m.add_triangle(p, q + 1, p + 1);
        }
    }
}

/// The bubble: layers 2 to 9 (half-transparent body, iridescent film, glyph
/// backing, inner reflection, Fresnel rim, window highlight, glint, outline).
/// `hover` raises the outline; `offline` keeps only the body, a lighter
/// backing and a dashed outline.
pub fn sphere_body(painter: &Painter, c: Pos2, r: f32, base: Color32, s: &SphereStyle, hover: bool, offline: bool) {
    let ppp = painter.pixels_per_point();
    let r_px = r * ppp;
    let base = if offline { offline_base(base) } else { base };
    let group = if offline { 0.62 } else { 1.0 };
    let g = |col: Color32, a: f32| fa(col, a * group);
    if is_flat(r, ppp) {
        // level of detail: a flat disc (at least 4 px) and the outline
        let rr = r.max(4.0);
        painter.circle_filled(c, rr, g(base, 0.85));
        painter.circle_stroke(c, rr - 0.5, Stroke::new(1.0, outline_color(base, s, false)));
        return;
    }
    let d = dirs(segments_for(r_px));
    let feather = 0.5 / ppp;
    let rb = r - feather;
    let mut m = Mesh::default();
    m.reserve_vertices(sphere_vertex_count(r, ppp));
    // 2. half-transparent body, denser towards the rim
    let rim = mix(base, W, s.rim_tint);
    fan(
        &mut m,
        c,
        rb,
        rb,
        0.0,
        c,
        &[(0.0, g(base, s.body_c)), (0.70, g(base, s.body_m)), (0.92, g(rim, s.body_e * 0.8)), (1.0, g(rim, s.body_e))],
        &d,
        feather * 2.0,
    );
    if !offline {
        // 3. iridescent film: a gentle hue drift around the rim (the entity's
        // hue stays dominant), flat across the band, fading at both edges
        let n = d.len() as u32;
        let base_i = m.vertices.len() as u32;
        for &(rr, on) in &[(0.86f32, 0.0f32), (0.93, 1.0), (0.99, 0.55)] {
            for (j, (dx, dy)) in d.iter().enumerate() {
                let th = j as f32 / n as f32 * TAU;
                let col = mix(hue_shift(base, s.irid_deg * (2.0 * th + 0.6).sin(), 0.75), W, 0.35);
                m.colored_vertex(c + vec2(*dx, *dy) * rr * r, fa(col, s.irid_a * on));
            }
        }
        for k in 0..2u32 {
            let (r0, r1) = (base_i + k * n, base_i + (k + 1) * n);
            for i in 0..n {
                let j = (i + 1) % n;
                m.add_triangle(r0 + i, r1 + i, r1 + j);
                m.add_triangle(r0 + i, r1 + j, r0 + j);
            }
        }
    }
    // 4. glyph backing: a denser inner disc with a soft edge
    let back = if offline { s.core_a * 0.7 } else { s.core_a };
    let br = s.back_r * r;
    fan(&mut m, c, br, br, 0.0, c, &[(0.0, g(base, back)), (0.72, g(base, back)), (1.0, fa(base, 0.0))], &d, 0.0);
    if !offline {
        // 5. faint inner reflection of the far wall, lower half
        let w = (0.07 * r).max(1.0 / ppp);
        arc_strip(&mut m, c, 0.80 * r - w / 2.0, 0.80 * r + w / 2.0, 30.0, 150.0, 16, W, 0.0, |t| s.inner_a * (PI * t).sin());
        // 6. bright, crisp Fresnel rim
        let fcol = mix(base, W, s.fresnel_white);
        fan(
            &mut m,
            c,
            rb,
            rb,
            0.0,
            c,
            &[(0.0, fa(fcol, 0.0)), (0.86, fa(fcol, 0.0)), (0.965, fa(fcol, s.fresnel_a)), (1.0, fa(fcol, s.fresnel_a * 0.55))],
            &d,
            0.0,
        );
        // 7. window highlight: a curved pane along the upper-left rim with
        // crisp (feathered, not blurred) edges and short fades at its ends
        let (rw, ww) = (0.76 * r, 0.13 * r);
        arc_strip(&mut m, c, rw - ww / 2.0, rw + ww / 2.0, 196.0, 252.0, 20, W, feather, |t| {
            s.window_a * (t / 0.18).min((1.0 - t) / 0.18).min(1.0)
        });
        // 8. small secondary glint, lower right
        let sd = dirs(24);
        let gc = c + vec2(0.50 * r, 0.50 * r);
        fan(
            &mut m,
            gc,
            0.13 * r,
            0.06 * r,
            (-45.0f32).to_radians(),
            gc,
            &[(0.0, fa(W, s.glint_a)), (0.6, fa(W, s.glint_a * 0.6)), (1.0, fa(W, 0.0))],
            &sd,
            0.0,
        );
    }
    painter.add(Shape::mesh(m));
    if !offline {
        // a small round glint beside the window pane (egui feathers circles)
        painter.circle_filled(c + vec2(-0.28 * r, -0.46 * r), (0.045 * r).max(0.6), fa(W, s.window_a * 0.85));
    }
    // 9. outline: 1 px that does not scale with the canvas zoom
    let w = 1.0;
    if offline {
        let pts: Vec<Pos2> = (0..=72)
            .map(|i| {
                let t = i as f32 / 72.0 * TAU;
                c + vec2(t.cos(), t.sin()) * (r - 0.5 * w)
            })
            .collect();
        painter.extend(Shape::dashed_line(&pts, Stroke::new(1.0, s.text_faint), 3.0, 3.0));
    } else {
        painter.circle_stroke(c, r - 0.5 * w, Stroke::new(w, outline_color(base, s, hover)));
    }
}

fn outline_color(base: Color32, s: &SphereStyle, hover: bool) -> Color32 {
    let col = if s.dark { mix(base, W, s.outline_mix) } else { mix(base, INK, s.outline_mix) };
    fa(col, (s.outline_a * if hover { 1.25 } else { 1.0 }).min(1.0))
}

/// What the glyph backing of a bubble of `base` looks like on the canvas
/// surface (the backing over the half-transparent body).
pub fn backing_color(base: Color32, s: &SphereStyle) -> Color32 {
    over(base, s.core_a, over(base, s.body_c, s.surface))
}

/// Glyph colour on a bubble of `base`: opaque white when it reaches 4.5:1 on
/// the glyph backing, else whichever of white and a deep tone of the backing
/// contrasts more (mid-dark blues read better in white).
pub fn glyph_color(base: Color32, s: &SphereStyle) -> Color32 {
    let core = backing_color(base, s);
    let white = palette::contrast(W, core);
    let deep = mix(core, INK, 0.78);
    if white >= 4.5 || white >= palette::contrast(deep, core) {
        W
    } else {
        deep
    }
}

/// A whole sphere (shadow, body, glyph) without labels or decorations.
pub fn sphere(painter: &Painter, c: Pos2, r: f32, base: Color32, icon: &str, s: &SphereStyle) {
    sphere_shadow(painter, c, r, base, s, false, false);
    sphere_body(painter, c, r, base, s, false, false);
    glyph(painter, c, r, base, icon, s, 9.0);
}

/// `min_px`: smallest glyph worth drawing, in physical pixels (a 2x display
/// keeps the glyphs of small spheres that a 1x display drops).
fn glyph(painter: &Painter, c: Pos2, r: f32, base: Color32, icon: &str, s: &SphereStyle, min_px: f32) {
    let size = GLYPH * r;
    if icon.is_empty() || size * painter.pixels_per_point() < min_px {
        return;
    }
    painter.text(c, egui::Align2::CENTER_CENTER, icon, FontId::proportional(size), glyph_color(base, s));
}

// ---------------------------------------------------------------------------
// Decorations
// ---------------------------------------------------------------------------

/// Neutral selection ring: 1.5 px in the text colour at `r + 4 √zoom`, with
/// a 4 px halo in the base colour.
pub fn selection_ring(painter: &Painter, c: Pos2, r: f32, base: Color32, s: &SphereStyle, zoom: f32, strength: f32) {
    // a precise thin ring with a quiet halo in the hue (no heavy outline)
    let rr = r + 4.0 * zoom.max(0.25).sqrt();
    painter.circle_stroke(c, rr + 2.5, Stroke::new(4.0, fa(base, 0.16 * strength)));
    painter.circle_stroke(c, rr, Stroke::new(1.5, fa(s.select, 0.88 * strength)));
}

/// A coloured focus ring (route destination …) in the selection geometry.
pub fn focus_ring(painter: &Painter, c: Pos2, r: f32, color: Color32, zoom: f32) {
    let rr = r + 4.0 * zoom.max(0.25).sqrt();
    painter.circle_stroke(c, rr + 3.0, Stroke::new(6.0, fa(color, 0.22)));
    painter.circle_stroke(c, rr, Stroke::new(2.0, color));
}

/// Federated markings: one violet ring (FL client) or two (FL server).
pub fn fl_rings(painter: &Painter, c: Pos2, r: f32, server: bool, zoom: f32) {
    let q = zoom.max(0.25).sqrt();
    let col = fa(palette::VIOLET, 0.85);
    painter.circle_stroke(c, r + 3.0 * q, Stroke::new(1.5, col));
    if server {
        painter.circle_stroke(c, r + 6.0 * q, Stroke::new(1.5, col));
    }
}

/// Activity: one thin ring expanding from `r + 3` to `r + 12` (u · √zoom),
/// `p` = 0..1 of the period; `None` = reduce motion (a static ring).
pub fn activity_ring(painter: &Painter, c: Pos2, r: f32, base: Color32, zoom: f32, p: Option<f32>) {
    let q = zoom.max(0.25).sqrt();
    match p {
        Some(p) => {
            let e = 1.0 - (1.0 - p).powi(2); // ease-out
            painter.circle_stroke(c, r + (3.0 + 9.0 * e) * q, Stroke::new(1.5, fa(base, 0.45 * (1.0 - e))));
        }
        None => {
            painter.circle_stroke(c, r + 5.0 * q, Stroke::new(1.5, fa(base, 0.30)));
        }
    }
}

/// Health LED at the lower right of a sphere (NerlWorld).
pub fn led(painter: &Painter, c: Pos2, r: f32, color: Color32, s: &SphereStyle) {
    // small spheres (workers, compact maps) get a smaller light and cut-out,
    // so the light never covers the glyph
    let lr = (0.13 * r).clamp(2.0, 4.5);
    let cut = if r < 14.0 { 1.0 } else { 1.5 };
    let p = c + vec2(0.707, 0.707) * 0.80 * r;
    painter.circle_filled(p, lr + cut, s.surface);
    painter.circle_filled(p, lr, color);
}

/// Kind of a badge at the upper right of a sphere.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Badge {
    /// Amber circle with `!`.
    Warning,
    /// Orange-red diamond with `×` (differs from a warning by shape).
    Error,
}

/// Badge position and radius on a sphere.
pub fn badge_anchor(c: Pos2, r: f32, zoom: f32) -> (Pos2, f32) {
    // never more than 0.42 r, so a badge on a worker leaves its glyph visible
    (c + vec2(0.707, -0.707) * r, (7.0 * zoom.clamp(1.0, 1.4)).min((0.42 * r).max(3.5)))
}

/// Draw a warning or error badge.
pub fn badge(painter: &Painter, c: Pos2, r: f32, b: Badge, s: &SphereStyle, zoom: f32) {
    let (p, br) = badge_anchor(c, r, zoom);
    match b {
        Badge::Warning => {
            painter.circle_filled(p, br + 1.5, s.surface);
            painter.circle_filled(p, br, palette::AMBER);
            painter.text(
                p + vec2(0.0, 0.5),
                egui::Align2::CENTER_CENTER,
                "!",
                FontId::new(br * 1.45, crate::fonts::heading_family()),
                BADGE_INK,
            );
        }
        Badge::Error => {
            let q = br * 1.18;
            let dia = |k: f32| vec![p + vec2(0.0, -k), p + vec2(k, 0.0), p + vec2(0.0, k), p + vec2(-k, 0.0)];
            painter.add(Shape::convex_polygon(dia(q + 2.1), s.surface, Stroke::new(1.0, s.surface)));
            painter.add(Shape::convex_polygon(dia(q), palette::ERROR, Stroke::new(1.5, palette::ERROR)));
            let x = br * 0.38;
            let st = Stroke::new(1.6, BADGE_INK);
            painter.line_segment([p + vec2(-x, -x), p + vec2(x, x)], st);
            painter.line_segment([p + vec2(x, -x), p + vec2(-x, x)], st);
        }
    }
}

// ---------------------------------------------------------------------------
// Labels
// ---------------------------------------------------------------------------

/// Middle ellipsis that keeps the last 3 characters (`very_long_cl…_12`), so
/// indices stay readable. Returns the galley and whether it was shortened.
pub fn fit_middle(painter: &Painter, text: &str, font: FontId, color: Color32, max_w: f32) -> (Arc<Galley>, bool) {
    let full = painter.layout_no_wrap(text.to_owned(), font.clone(), color);
    if full.size().x <= max_w {
        return (full, false);
    }
    let chars: Vec<char> = text.chars().collect();
    if chars.len() > 4 {
        let tail: String = chars[chars.len() - 3..].iter().collect();
        // binary search the longest head that fits
        let (mut lo, mut hi) = (0usize, chars.len() - 3);
        while lo < hi {
            let mid = (lo + hi).div_ceil(2);
            let s: String = chars[..mid].iter().collect::<String>() + "\u{2026}" + &tail;
            if painter.layout_no_wrap(s, font.clone(), color).size().x <= max_w {
                lo = mid;
            } else {
                hi = mid - 1;
            }
        }
        if lo > 0 {
            let s: String = chars[..lo].iter().collect::<String>() + "\u{2026}" + &tail;
            return (painter.layout_no_wrap(s, font, color), true);
        }
    }
    let f = crate::text::fit_galley(painter, text, font, color, max_w);
    (f.galley, true)
}

/// A label plate: the surface colour behind the text with soft (blurred)
/// edges, so it hides the tubes under the text without showing as a box
/// where the canvas vignette or a device frame differs from `surface`.
pub fn label_plate(painter: &Painter, rect: Rect, s: &SphereStyle) {
    // the blur fades half inside and half outside the shape: grow it by half
    // the blur so `rect` itself stays fully covered
    let blur = (rect.height() * 0.45).clamp(4.0, 8.0);
    let shape = egui::epaint::RectShape::filled(rect.expand(blur * 0.5), CornerRadius::same(4 + (blur * 0.5) as u8), s.plate());
    painter.add(shape.with_blur_width(blur));
}

/// Where the name and kind/status text go.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum LabelPlace {
    /// Centred below the sphere (main server, routers, sources, clients);
    /// `radius_u` is the sphere radius at 100 % (for the maximum width).
    Below { radius_u: f32 },
    /// Right of the sphere (workers, the API satellite): name and a tag.
    Right,
    /// No text (minimaps): the tooltip carries it.
    Hidden,
}

/// Visual content of an entity sphere.
pub struct SphereNode<'a> {
    pub base: Color32,
    pub icon: &'a str,
    pub title: &'a str,
    /// Kind/status line (below) or tag (right).
    pub subtitle: &'a str,
    /// Tag colour (default text_weak).
    pub subtitle_color: Option<Color32>,
    /// Hover (0..1): scale 1.06 and a stronger outline.
    pub hover: f32,
    pub dragging: bool,
    pub selected: bool,
    /// Coloured focus ring instead of the neutral selection ring.
    pub focus: Option<Color32>,
    /// Activity ring phase (0..1); `Some(None)` = static ring (reduce motion).
    pub activity: Option<Option<f32>>,
    /// Health LED colour (NerlWorld).
    pub led: Option<Color32>,
    pub badge: Option<Badge>,
    /// Federated markings: `Some(false)` one ring, `Some(true)` two.
    pub fl: Option<bool>,
    pub offline: bool,
    pub zoom: f32,
    /// Extra on-screen scale of a surrounding transform (an `egui::Scene`);
    /// font sizes are clamped in on-screen points.
    pub lod_scale: f32,
    pub label: LabelPlace,
    /// Keep this node's name when zoomed far out (main server, routers).
    pub important: bool,
    /// Draw the shadow (false when the caller drew all shadows first).
    pub shadow: bool,
}

impl<'a> SphereNode<'a> {
    pub fn new(base: Color32, icon: &'a str, title: &'a str, subtitle: &'a str, zoom: f32, label: LabelPlace) -> SphereNode<'a> {
        SphereNode {
            base,
            icon,
            title,
            subtitle,
            subtitle_color: None,
            hover: 0.0,
            dragging: false,
            selected: false,
            focus: None,
            activity: None,
            led: None,
            badge: None,
            fl: None,
            offline: false,
            zoom,
            lod_scale: 1.0,
            label,
            important: false,
            shadow: true,
        }
    }

    fn lod(&self) -> f32 {
        if self.lod_scale > 0.0 {
            self.lod_scale
        } else {
            1.0
        }
    }

    /// The on-screen scale used for the level of detail.
    fn scale(&self) -> f32 {
        self.zoom * self.lod()
    }
}

/// Where the parts of an entity sphere's label go (pure layout).
pub struct SphereLayout {
    pub title: Option<(Pos2, Arc<Galley>)>,
    pub subtitle: Option<(Pos2, Arc<Galley>)>,
    /// The plate behind the text (`Rect::NOTHING` without text).
    pub plate: Rect,
    pub truncated: bool,
}

/// Name and kind-line font sizes (on-screen points) below a sphere at `scale`.
pub fn below_sizes(scale: f32) -> (f32, f32) {
    ((12.0 * scale).clamp(10.0, 15.0), (10.5 * scale).clamp(9.5, 13.0))
}

/// Name and tag font sizes (on-screen points) right of a sphere at `scale`.
pub fn right_sizes(scale: f32) -> (f32, f32) {
    ((11.0 * scale).clamp(9.5, 14.0), (10.0 * scale).clamp(9.0, 12.5))
}

/// Lay out the label of a sphere at `c` with radius `r` (painter units).
pub fn sphere_layout(painter: &Painter, c: Pos2, r: f32, s: &SphereStyle, n: &SphereNode<'_>) -> SphereLayout {
    let scale = n.scale();
    let lod = n.lod();
    let z = n.zoom;
    let fam = crate::fonts::heading_family();
    let mut out = SphereLayout { title: None, subtitle: None, plate: Rect::NOTHING, truncated: false };
    match n.label {
        LabelPlace::Hidden => {
            out.truncated = !n.title.is_empty() || !n.subtitle.is_empty();
        }
        LabelPlace::Below { radius_u } => {
            let (ts, ss) = below_sizes(scale);
            let (ts, ss) = (ts / lod, ss / lod);
            let show_title = !n.title.is_empty() && (scale >= 0.5 || n.important);
            let show_sub = !n.subtitle.is_empty() && scale >= 0.75;
            out.truncated = (!show_title && !n.title.is_empty()) || (!show_sub && !n.subtitle.is_empty());
            // never narrower than the clamped font needs
            let max_w = 96.0f32.max(5.2 * radius_u) * scale.min(1.25).max(ts * lod / 12.0) / lod;
            let mut y = c.y + r + 8.0 * z;
            let top = y;
            let mut w: f32 = 0.0;
            if show_title {
                let (g, cut) = fit_middle(painter, n.title, FontId::new(ts, fam.clone()), s.text, max_w);
                out.truncated |= cut;
                w = w.max(g.size().x);
                out.title = Some((pos2(c.x - g.size().x / 2.0, y + (ts * 1.25 - g.size().y) / 2.0), g));
                y += ts * 1.25;
            }
            if show_sub {
                let col = n.subtitle_color.unwrap_or(s.text_weak);
                let (g, cut) = fit_middle(painter, n.subtitle, FontId::proportional(ss), col, max_w);
                out.truncated |= cut;
                w = w.max(g.size().x);
                out.subtitle = Some((pos2(c.x - g.size().x / 2.0, y + (ss * 1.25 - g.size().y) / 2.0), g));
                y += ss * 1.25;
            }
            if w > 0.0 {
                let pad = 4.0 * z;
                out.plate = Rect::from_min_max(pos2(c.x - w / 2.0 - pad, top - 1.0), pos2(c.x + w / 2.0 + pad, y + 1.0));
            }
        }
        LabelPlace::Right => {
            let (ts, ss) = right_sizes(scale);
            let (ts, ss) = (ts / lod, ss / lod);
            if n.title.is_empty() || scale < 0.5 {
                out.truncated = !n.title.is_empty();
                return out;
            }
            let x0 = c.x + r + 6.0 * z;
            let (g, cut) = fit_middle(painter, n.title, FontId::new(ts, fam), s.text, 72.0 * scale.min(1.25).max(ts * lod / 11.0) / lod);
            out.truncated |= cut;
            let mut w = g.size().x;
            let gh = g.size().y;
            out.title = Some((pos2(x0, c.y - gh / 2.0), g));
            if !n.subtitle.is_empty() && scale >= 0.75 {
                let col = n.subtitle_color.unwrap_or(s.text_weak);
                let tg = painter.layout_no_wrap(format!("  {}", n.subtitle), FontId::proportional(ss), col);
                // share the name's baseline
                let y = c.y - gh / 2.0 + (gh - tg.size().y) * 0.75;
                out.subtitle = Some((pos2(x0 + w, y), tg.clone()));
                w += tg.size().x;
            } else if !n.subtitle.is_empty() {
                out.truncated = true;
            }
            out.plate = Rect::from_min_max(pos2(x0 - 4.0 * z, c.y - ts * 0.75), pos2(x0 + w + 4.0 * z, c.y + ts * 0.75));
        }
    }
    out
}

/// What [`sphere_node`] drew.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SphereOut {
    /// Centre and radius actually drawn (hover and drag scale the sphere).
    pub center: Pos2,
    pub radius: f32,
    /// The label plate (`Rect::NOTHING` without text).
    pub label_rect: Rect,
    /// Text was shortened or hidden: show it in a tooltip.
    pub truncated: bool,
}

/// Draw an entity sphere centred at `c` with radius `r`: shadow (unless the
/// caller drew it), glass body, glyph, decorations and label.
pub fn sphere_node(painter: &Painter, c: Pos2, r: f32, _colors: &Colors, dark: bool, n: &SphereNode<'_>) -> SphereOut {
    let s = SphereStyle::for_theme(dark);
    let k = if n.dragging { 1.08 } else { 1.0 + 0.06 * n.hover.clamp(0.0, 1.0) };
    let r = r * k;
    if n.shadow {
        sphere_shadow(painter, c, r, n.base, &s, n.dragging, n.offline);
    }
    sphere_body(painter, c, r, n.base, &s, n.hover > 0.5 || n.dragging, n.offline);
    let min_px = if matches!(n.label, LabelPlace::Right) { 8.0 } else { 9.0 };
    let ppp = painter.pixels_per_point();
    if !is_flat(r, ppp) {
        if n.offline {
            let size = GLYPH * r;
            if !n.icon.is_empty() && size * ppp >= min_px {
                painter.text(c, egui::Align2::CENTER_CENTER, n.icon, FontId::proportional(size), fa(s.text_weak, 0.9));
            }
        } else {
            glyph(painter, c, r, n.base, n.icon, &s, min_px);
        }
    }
    sphere_decorations(painter, c, r, &s, n);
    let lay = sphere_layout(painter, c, r, &s, n);
    if lay.plate.is_positive() {
        label_plate(painter, lay.plate, &s);
    }
    if let Some((p, g)) = &lay.title {
        painter.galley(*p, g.clone(), s.text);
    }
    if let Some((p, g)) = &lay.subtitle {
        painter.galley(*p, g.clone(), s.text_weak);
    }
    SphereOut { center: c, radius: r, label_rect: lay.plate, truncated: lay.truncated }
}

/// FL rings, selection / focus, activity, LED and badge of a sphere.
pub fn sphere_decorations(painter: &Painter, c: Pos2, r: f32, s: &SphereStyle, n: &SphereNode<'_>) {
    let z = n.zoom;
    if let Some(server) = n.fl {
        fl_rings(painter, c, r, server, z);
    }
    if let Some(col) = n.focus {
        focus_ring(painter, c, r, col, z);
    } else if n.selected {
        selection_ring(painter, c, r, n.base, s, z, 1.0);
    }
    if let (Some(p), false) = (n.activity, n.offline) {
        activity_ring(painter, c, r, n.base, z, p);
    }
    if let (Some(col), false) = (n.led, n.offline) {
        led(painter, c, r, col, s);
    }
    if let Some(b) = n.badge {
        badge(painter, c, r, b, s, z);
    }
}

// ---------------------------------------------------------------------------
// The main server's API endpoint: a satellite docked to it
// ---------------------------------------------------------------------------

/// Angle of the API satellite around the main server: -35° (up-right).
pub const API_ANGLE_DEG: f32 = -35.0;

/// Centre and radius of the API satellite of a main server sphere at
/// (`main`, `main_r`), both on screen; `zoom` scales the satellite.
pub fn api_satellite_geom(main: Pos2, main_r: f32, zoom: f32) -> (Pos2, f32) {
    let r = radius::API * zoom;
    let d = main_r + r + 10.0 * zoom;
    let a = API_ANGLE_DEG.to_radians();
    (main + vec2(a.cos(), a.sin()) * d, r)
}

/// The main server's API endpoint, drawn docked to the main server sphere.
pub struct ApiSatellite<'a> {
    /// Port of the endpoint (the tag `:port`).
    pub port: &'a str,
    /// Tag replacing the port when the file puts it on another device
    /// (`on <device>`).
    pub note: Option<&'a str>,
    /// Warning badge (the endpoint is not with the main server).
    pub warn: bool,
    pub hover: bool,
    pub selected: bool,
    pub zoom: f32,
    pub lod_scale: f32,
    /// The main server is offline: the satellite is drawn offline too.
    pub offline: bool,
}

/// Width (canvas units at zoom 1) the satellite's label takes right of it.
pub const API_LABEL_W: f32 = 112.0;

/// Draw the control rod and the API satellite of the main server sphere
/// (`main`, `main_r`); returns the satellite's hit rect (sphere and label).
pub fn api_satellite(painter: &Painter, main: Pos2, main_r: f32, colors: &Colors, dark: bool, a: &ApiSatellite<'_>) -> Rect {
    let t = TubeStyle::for_theme(dark);
    let (sc, sr) = api_satellite_geom(main, main_r, a.zoom);
    // control rod: straight, cut at 0.88 r at both ends
    let cp = curve_with_bend(main, main_r, sc, sr, 0.0);
    let rod = a.offline.then(|| (alpha(t.conn, 150), false));
    tube(painter, cp, TubeKind::Control, &t, a.zoom, rod);
    let port_tag = format!(":{}", a.port);
    let mut n = SphereNode::new(
        palette::role::API_SERVER,
        crate::icons::PLUGS_CONNECTED,
        nerl_model::defs::API_SERVER,
        a.note.unwrap_or(&port_tag),
        a.zoom,
        LabelPlace::Right,
    );
    n.hover = if a.hover { 1.0 } else { 0.0 };
    n.selected = a.selected;
    n.lod_scale = a.lod_scale;
    n.badge = a.warn.then_some(Badge::Warning);
    n.offline = a.offline;
    if a.warn {
        n.subtitle_color = Some(palette::ink(if dark { crate::ThemeMode::Dark } else { crate::ThemeMode::Light }, palette::WARNING));
    }
    let out = sphere_node(painter, sc, sr, colors, dark, &n);
    let sq = Rect::from_center_size(sc, Vec2::splat(2.0 * hit_radius(sr)));
    if out.label_rect.is_positive() {
        sq.union(out.label_rect)
    } else {
        sq
    }
}

// ---------------------------------------------------------------------------
// Tubes, stems, traffic dots, chevrons
// ---------------------------------------------------------------------------

/// Width (points) of a tube kind at `zoom`.
pub fn tube_width(k: TubeKind, zoom: f32) -> f32 {
    let w = match k {
        TubeKind::Conn => 3.0,
        TubeKind::Backbone => 4.0,
        TubeKind::Control => 2.0,
    };
    w * zoom.clamp(0.6, 1.6)
}

fn sample_for(cp: &[Pos2; 4]) -> Vec<Pos2> {
    if is_straight(cp) {
        vec![cp[0], cp[3]]
    } else {
        sample_curve(cp, 24)
    }
}

/// Draw a tube along `cp`: shadow, body and sheen (towards the light).
/// `color`: (body colour, dashed) overriding the kind's body (link down:
/// dashed, no sheen; waiting: the neutral body at lower alpha).
pub fn tube(painter: &Painter, cp: [Pos2; 4], k: TubeKind, t: &TubeStyle, zoom: f32, color: Option<(Color32, bool)>) {
    let w = tube_width(k, zoom);
    let pts = sample_for(&cp);
    let (body, dashed) = color.unwrap_or((t.body(k), false));
    let a = body.a() as f32 / 255.0;
    // 1. shadow
    let off = vec2(0.0, 1.2 * zoom);
    let sh: Vec<Pos2> = pts.iter().map(|p| *p + off).collect();
    stroke_path(painter, sh, w + 2.5, fa(t.shadow, t.shadow_a * a));
    if dashed {
        painter.extend(Shape::dashed_line(&pts, Stroke::new(w, body), 6.0 * zoom.max(0.5), 4.0 * zoom.max(0.5)));
        return;
    }
    // 2. body
    stroke_path(painter, pts.clone(), w, body);
    // 3. a darker underside and 4. a sheen on the side facing the light: a
    // subtle gradient across the tube
    let d = cp[3] - cp[0];
    let mut n = vec2(-d.y, d.x).normalized();
    if n.dot(vec2(-0.6, -0.8)) < 0.0 {
        n = -n;
    }
    let under: Vec<Pos2> = pts.iter().map(|p| *p - n * 0.24 * w).collect();
    stroke_path(painter, under, (0.30 * w).max(0.6), fa(mix(body, INK, 0.30), 0.55 * a));
    let sheen_col = if k == TubeKind::Backbone { t.backbone_sheen } else { t.conn_sheen };
    let sheen: Vec<Pos2> = pts.iter().map(|p| *p + n * 0.22 * w).collect();
    stroke_path(painter, sheen, (0.30 * w).max(0.8), fa(sheen_col, t.sheen_a * a));
}

fn stroke_path(painter: &Painter, pts: Vec<Pos2>, w: f32, col: Color32) {
    let (first, last) = (pts[0], pts[pts.len() - 1]);
    if pts.len() == 2 {
        painter.line_segment([first, last], Stroke::new(w, col));
    } else {
        painter.add(PathShape::line(pts, PathStroke::new(w, col)));
    }
    // round caps
    painter.circle_filled(first, w / 2.0, col);
    painter.circle_filled(last, w / 2.0, col);
}

/// A hosting stem polyline (client to workers): thin, no shadow or sheen.
pub fn stem(painter: &Painter, pts: &[Pos2], t: &TubeStyle, zoom: f32) {
    let w = 1.5 * zoom.clamp(0.8, 1.4);
    painter.add(PathShape::line(pts.to_vec(), PathStroke::new(w, t.stem)));
}

/// Traffic dots on the tube `cp` between the two sphere surfaces plus 3 u.
/// `ra`, `rb`: radii; `time`: seconds (`anim::time`); `count` `None` = from
/// the length. With `time = None` (reduce motion) one static chevron at the
/// midpoint points along `cp`.
#[allow(clippy::too_many_arguments)]
pub fn traffic_dots(
    painter: &Painter,
    cp: &[Pos2; 4],
    ra: f32,
    rb: f32,
    zoom: f32,
    t: &TubeStyle,
    time: Option<f64>,
    count: Option<usize>,
) {
    let len = (cp[3] - cp[0]).length().max(1.0);
    let ga = ((1.0 - TUBE_CUT) * ra + 3.0 * zoom) / len;
    let gb = ((1.0 - TUBE_CUT) * rb + 3.0 * zoom) / len;
    if ga + gb >= 0.95 {
        return;
    }
    let Some(time) = time else {
        let mid = curve_point(cp, 0.5);
        let dir = (curve_point(cp, 0.55) - curve_point(cp, 0.45)).normalized();
        chevron(painter, mid + dir * 4.0, dir, 6.0, Stroke::new(1.6, t.dot));
        return;
    };
    let span_u = len / zoom.max(0.1);
    let n = count.unwrap_or_else(|| ((span_u / 90.0).round() as usize).clamp(1, 4));
    let speed = 70.0 * zoom; // points per second
    let phase = ((time as f32 * speed / len) % 1.0 + 1.0) % 1.0;
    let dr = (2.2 * zoom).clamp(1.7, 3.2);
    let glow = t.dot_halo.map_or(t.dot, |h| Color32::from_rgb(h.r(), h.g(), h.b()));
    let glow = if t.dark { palette::CYAN } else { glow };
    let step = 3.0 * zoom.max(0.5) / len; // trail sample spacing (curve parameter)
    for k in 0..n {
        let u = ga + (1.0 - ga - gb) * ((phase + k as f32 / n as f32) % 1.0);
        // a short trail behind the head: six samples, thinning and fading
        for q in (1..=6).rev() {
            let uu = u - q as f32 * step;
            if uu < ga {
                continue;
            }
            let f = 1.0 - q as f32 / 7.0;
            painter.circle_filled(curve_point(cp, uu), dr * (0.45 + 0.45 * f), fa(glow, 0.10 + 0.30 * f));
        }
        let p = curve_point(cp, u);
        soft_disc(painter, p, dr * 2.6, fa(glow, if t.dark { 0.35 } else { 0.22 }));
        if let Some(ring) = t.dot_ring {
            painter.circle_filled(p, dr + 1.0, ring);
        }
        painter.circle_filled(p, dr, t.dot);
    }
}

/// A disc fading from `col` at the centre to transparent at radius `r` (soft
/// glow without a hard edge).
pub fn soft_disc(painter: &Painter, c: Pos2, r: f32, col: Color32) {
    let d = dirs(16);
    let mut m = Mesh::default();
    fan(&mut m, c, r, r, 0.0, c, &[(0.0, col), (1.0, Color32::TRANSPARENT)], &d, 0.0);
    painter.add(Shape::mesh(m));
}

/// An open chevron with its tip at `tip`, pointing along `dir`: two strokes
/// of length `len`, ±28° from the reversed direction.
pub fn chevron(painter: &Painter, tip: Pos2, dir: Vec2, len: f32, stroke: Stroke) {
    let d = if dir.length_sq() > 1e-6 { dir.normalized() } else { vec2(1.0, 0.0) };
    let back = -d;
    let a = 28.0f32.to_radians();
    let rot = |v: Vec2, t: f32| vec2(v.x * t.cos() - v.y * t.sin(), v.x * t.sin() + v.y * t.cos());
    let l = tip + rot(back, a) * len;
    let r = tip + rot(back, -a) * len;
    painter.add(PathShape::line(vec![l, tip, r], PathStroke::new(stroke.width, stroke.color)));
    painter.circle_filled(tip, stroke.width / 2.0, stroke.color);
}

/// An overlay line on a tube (routes): `e.color`, `e.width`, dashed or
/// dotted per `e.dash`, shifted by `lane` lanes of 3.5 u, from the source's
/// band to `rb + tip_gap` before the target centre, ending in an open
/// chevron when `e.arrow`; flow particles per `e.flow`.
#[allow(clippy::too_many_arguments)]
pub fn overlay(painter: &Painter, a: (Pos2, f32), b: (Pos2, f32), bend: f32, e: &Edge, lane: f32, zoom: f32, tip_gap: f32) {
    let d = b.0 - a.0;
    let len = d.length().max(1e-3);
    let n = vec2(-d.y, d.x) / len * 3.5 * zoom.max(0.5) * lane;
    let raw = curve_with_bend(a.0, 0.0, b.0, 0.0, bend);
    let shifted = raw.map(|p| p + n);
    let pts = sample_curve(&shifted, 40);
    let stop = b.1 + tip_gap;
    let start = a.1 * TUBE_CUT;
    let kept: Vec<Pos2> = pts.into_iter().filter(|p| (*p - b.0).length() >= stop && (*p - a.0).length() >= start).collect();
    if kept.len() < 2 {
        return;
    }
    let col = e.color;
    match e.dash {
        paint::Dash::Solid => {
            painter.add(PathShape::line(kept.clone(), PathStroke::new(e.width, col)));
        }
        paint::Dash::Dashed => {
            painter.extend(Shape::dashed_line(&kept, Stroke::new(e.width, col), 6.0 * zoom.max(0.5), 4.0 * zoom.max(0.5)))
        }
        paint::Dash::Dotted => painter.extend(Shape::dotted_line(&kept, col, 5.0 * zoom.max(0.5), e.width * 0.75)),
    }
    if e.arrow {
        let tip = kept[kept.len() - 1];
        let back = kept[kept.len().saturating_sub(3)];
        chevron(painter, tip, tip - back, 6.0 + e.width, Stroke::new(e.width.max(1.4), col));
    }
    if let Some((ph, count)) = e.flow {
        for k in 0..count {
            let i = (((ph + k as f32 / count as f32) % 1.0) * (kept.len() - 1) as f32) as usize;
            painter.circle_filled(kept[i.min(kept.len() - 1)], e.width * 1.3, mix(col, W, 0.35));
        }
    }
}

/// Federated sync arc from a worker at (`a`, `ra`) to the server worker at
/// (`b`, `rb`): a dashed cubic under the worker row whose depth grows with
/// the horizontal distance (arcs nest instead of crossing), a chevron up
/// into the server and an optional travelling dot (`phase`). Returns the
/// control points.
#[allow(clippy::too_many_arguments)]
pub fn sync_arc(
    painter: &Painter,
    a: Pos2,
    ra: f32,
    b: Pos2,
    rb: f32,
    zoom: f32,
    t: &TubeStyle,
    s: &SphereStyle,
    phase: Option<f32>,
) -> [Pos2; 4] {
    let cp = sync_arc_points(a, ra, b, rb, zoom);
    let w = 1.6 * zoom.clamp(0.8, 1.4);
    let pts = sample_curve(&cp, 32);
    painter.extend(Shape::dashed_line(&pts, Stroke::new(w, t.sync), 6.0 * zoom.max(0.5), 4.0 * zoom.max(0.5)));
    chevron(painter, cp[3], vec2(0.0, -1.0), 6.0 + w, Stroke::new(w, t.sync));
    if let Some(p) = phase {
        let q = curve_point(&cp, p);
        let dr = 2.6 * zoom.clamp(0.8, 1.4);
        painter.circle_filled(q, dr + 1.0, s.surface);
        painter.circle_filled(q, dr, t.sync);
    }
    cp
}

/// Control points of a sync arc (see [`sync_arc`]).
pub fn sync_arc_points(a: Pos2, ra: f32, b: Pos2, rb: f32, zoom: f32) -> [Pos2; 4] {
    let s0 = a + vec2(0.0, ra + 3.0 * zoom);
    let s1 = b + vec2(0.0, rb + 9.0 * zoom);
    let depth = 22.0 * zoom + 0.18 * (b.x - a.x).abs();
    let yd = s0.y.max(s1.y) + depth;
    [s0, pos2(s0.x, yd), pos2(s1.x, yd), s1]
}

/// Worker comb geometry (canvas units): bus and first worker row below the
/// client centre, row pitch, worker pitch, workers per row.
pub mod comb {
    pub const BUS: f32 = 80.0;
    pub const ROW: f32 = 108.0;
    pub const ROW_PITCH: f32 = 62.0;
    pub const PITCH: f32 = 124.0;
    pub const PER_ROW: usize = 4;
}

/// Centre of worker `i` of `n` on the comb under a client centred at `c`
/// (canvas units): at most [`comb::PER_ROW`] per row, the sphere-and-label
/// units centred under the client.
pub fn comb_worker(c: Pos2, n: usize, i: usize) -> Pos2 {
    let per = comb::PER_ROW;
    let (row, col) = (i / per, i % per);
    let full_rows = n / per;
    let in_row = if row < full_rows { per } else { n % per };
    let in_row = if in_row == 0 { per } else { in_row };
    // a lone worker sits straight under its client (a straight stem); a row
    // shifts left so the sphere-and-label units centre under the client
    let shift = if n == 1 { 0.0 } else { 24.0 };
    pos2(c.x + (col as f32 - (in_row as f32 - 1.0) / 2.0) * comb::PITCH - shift, c.y + comb::ROW + row as f32 * comb::ROW_PITCH)
}

/// The hosting comb under a client at (`c`, `r`) with workers (radius `wr`)
/// at `pts`: the trunk from the client's band down to the bus, one bus per
/// row (`bus_gap` above the row) with rounded ends at the workers, and a
/// drop to each worker's band. Polylines in the units of the inputs.
pub fn comb_lines(c: Pos2, r: f32, pts: &[Pos2], wr: f32, bus_gap: f32) -> Vec<Vec<Pos2>> {
    let mut out = Vec::new();
    if pts.is_empty() {
        return out;
    }
    let wcut = wr * TUBE_CUT;
    let mut rows: Vec<f32> = pts.iter().map(|p| p.y).collect();
    rows.dedup_by(|a, b| (*a - *b).abs() < 0.5);
    let last_bus = rows.last().copied().unwrap_or(c.y) - bus_gap;
    out.push(vec![pos2(c.x, c.y + r * TUBE_CUT), pos2(c.x, last_bus)]);
    for y in rows {
        let bus = y - bus_gap;
        let row: Vec<Pos2> = pts.iter().copied().filter(|p| (p.y - y).abs() < 0.5).collect();
        let (x0, x1) = (row.first().map_or(c.x, |p| p.x), row.last().map_or(c.x, |p| p.x));
        let (lo, hi) = (x0.min(c.x), x1.max(c.x));
        let k = (bus_gap * 0.2).min(6.0).min((hi - lo) / 2.0);
        let worker_at = |x: f32| row.iter().any(|p| (p.x - x).abs() < 0.5);
        let mut bus_line = Vec::new();
        if worker_at(lo) {
            bus_line.extend([pos2(lo, bus + k), pos2(lo + k * 0.3, bus + k * 0.3), pos2(lo + k, bus)]);
        } else {
            bus_line.push(pos2(lo, bus));
        }
        if worker_at(hi) {
            bus_line.extend([pos2(hi - k, bus), pos2(hi - k * 0.3, bus + k * 0.3), pos2(hi, bus + k)]);
        } else {
            bus_line.push(pos2(hi, bus));
        }
        if hi - lo > 0.5 {
            out.push(bus_line);
        }
        for p in &row {
            let end = (p.x - lo).abs() < 0.5 || (p.x - hi).abs() < 0.5;
            let top = if end && hi - lo > 0.5 { bus + k } else { bus };
            out.push(vec![pos2(p.x, top), pos2(p.x, p.y - wcut)]);
        }
    }
    out
}

/// Dashed rounded rect (collaboration hulls).
pub fn dashed_round_rect(painter: &Painter, r: Rect, radius: f32, stroke: Stroke, dash: f32, gap: f32) {
    let rad = radius.min(r.width() / 2.0).min(r.height() / 2.0);
    let mut pts = Vec::new();
    let corners = [
        (pos2(r.max.x - rad, r.min.y + rad), -90.0f32),
        (pos2(r.max.x - rad, r.max.y - rad), 0.0),
        (pos2(r.min.x + rad, r.max.y - rad), 90.0),
        (pos2(r.min.x + rad, r.min.y + rad), 180.0),
    ];
    for (c, a0) in corners {
        for i in 0..=6 {
            let a = (a0 + 15.0 * i as f32).to_radians();
            pts.push(c + vec2(a.cos(), a.sin()) * rad);
        }
    }
    pts.push(pts[0]);
    painter.extend(Shape::dashed_line(&pts, stroke, dash, gap));
}
