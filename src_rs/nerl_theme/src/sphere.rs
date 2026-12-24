//! Connected bubble spheres: the entities of a cluster diagram and the
//! tubes that join them (NerlDesigner's cluster canvas, NerlWorld's network
//! map).
//!
//! A sphere is a bubble: a half-transparent body, denser towards a thin,
//! bright Fresnel rim with a gentle iridescent film, a window highlight along
//! the upper-left rim, a small glint at the lower right, a faint inner
//! reflection and a soft, light, floating shadow. A dense coloured core backs
//! what the sphere holds: the entity's name (the sphere grows to fit it, see
//! [`size`] and [`group_fit`]) or, for a name too long for its role's largest
//! sphere, the role glyph with the name in a side label beside the sphere
//! ([`side_label`], placed clear of everything by [`place_side_label`]).
//! Every layer is a radial gradient or an arc strip built as a mesh with
//! per-vertex alpha, so the look matches the SVG export layer for layer.
//! Tubes are four strokes (shadow, body, underside, sheen) that plug into the
//! glass rim and bend only when a sphere is in the way.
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

/// Smallest sphere radii at 100 % zoom (canvas units). A sphere grows from
/// its role's smallest radius to fit the name inside it (see [`size`]).
pub mod radius {
    pub const MAIN: f32 = super::size::MAIN.min_r;
    pub const ROUTER: f32 = super::size::ROUTER.min_r;
    pub const CLIENT: f32 = super::size::CLIENT.min_r;
    pub const SOURCE: f32 = super::size::SOURCE.min_r;
    pub const API: f32 = super::size::API.min_r;
    pub const WORKER: f32 = super::size::WORKER.min_r;
}

/// Size class of an entity sphere (canvas units at 100 %): the font of the
/// name drawn inside it and the range its radius grows in to fit that name.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SphereSize {
    /// Name font size (semibold).
    pub font: f32,
    pub min_r: f32,
    /// Names that need more than this go beside the sphere (a side label).
    pub max_r: f32,
}

/// The size class of every role.
pub mod size {
    use super::SphereSize;
    pub const MAIN: SphereSize = SphereSize { font: 13.0, min_r: 34.0, max_r: 52.0 };
    pub const ROUTER: SphereSize = SphereSize { font: 12.0, min_r: 28.0, max_r: 46.0 };
    pub const CLIENT: SphereSize = SphereSize { font: 12.0, min_r: 28.0, max_r: 46.0 };
    pub const SOURCE: SphereSize = SphereSize { font: 12.0, min_r: 26.0, max_r: 46.0 };
    pub const WORKER: SphereSize = SphereSize { font: 10.5, min_r: 22.0, max_r: 38.0 };
    /// The main server's API endpoint (a satellite docked to the main server).
    pub const API: SphereSize = SphereSize { font: 10.0, min_r: 18.0, max_r: 34.0 };
}

/// A name inside a sphere keeps its ink box (with side padding) within this
/// fraction of the radius: on the glyph backing, clear of the glass rim.
pub const NAME_INNER: f32 = 0.80;

/// The dense core of every entity sphere on a diagram reaches at least this
/// fraction of the radius (a sphere showing its glyph matches its named
/// neighbours).
pub const ENTITY_CORE: f32 = 0.74;

/// Circumscribed radius of the ink box of `name` (semibold, `font`) with a
/// little padding at both ends; same units as `font`.
pub fn name_extent(name: &str, font: f32) -> f32 {
    let hw = crate::text::text_width(name, font, true) / 2.0 + 0.12 * font;
    let hh = 0.5 * font;
    (hw * hw + hh * hh).sqrt()
}

/// Radius a sphere of class `sz` needs to hold `name` (at least `min_r`; it
/// may exceed `max_r`, and then the name does not fit, see [`name_fits`]).
pub fn fit_radius(name: &str, sz: SphereSize) -> f32 {
    (name_extent(name, sz.font) / NAME_INNER).max(sz.min_r)
}

/// Whether `name` (at `font`) fits inside a sphere of radius `r` (same units).
pub fn name_fits(name: &str, font: f32, r: f32) -> bool {
    !name.is_empty() && name_extent(name, font) <= NAME_INNER * r + 1e-3
}

/// Radius and name font shared by the spheres of a role.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct RoleFit {
    pub r: f32,
    /// Font of the names inside (at least the class font; short names such
    /// as `r1` are drawn larger, up to [`SHORT_NAME_SCALE`] times).
    pub font: f32,
}

/// Largest scale of the class font for the short names of a role.
pub const SHORT_NAME_SCALE: f32 = 1.4;

/// Smallest scale of the class font a role's names shrink to (all of them,
/// one size per role) so a name a little too long for the largest sphere
/// still fits inside it.
pub const MIN_NAME_SCALE: f32 = 0.85;

/// Radius and name font of a role (one of each, so a row of clients does not
/// wobble). The radius is the largest any of `names` needs at the class font
/// within `max_r` (at least `min_r`), or `max_r` when a name fits there only
/// at a smaller font (down to [`MIN_NAME_SCALE`]). The font is the largest
/// (up to [`SHORT_NAME_SCALE`] × the class font) at which every name inside
/// still fits: short names fill their spheres and stay readable on a
/// zoomed-out canvas. Names that fit nowhere get a side label (see
/// [`RoleFit::inside`]).
pub fn group_fit<'a>(names: impl IntoIterator<Item = &'a str>, sz: SphereSize) -> RoleFit {
    let names: Vec<&str> = names.into_iter().collect();
    let squeezable = |n: &str| name_extent(n, MIN_NAME_SCALE * sz.font) <= NAME_INNER * sz.max_r + 1e-3;
    let mut r = names.iter().map(|n| fit_radius(n, sz)).filter(|r| *r <= sz.max_r).fold(sz.min_r, f32::max);
    if names.iter().any(|n| fit_radius(n, sz) > sz.max_r && squeezable(n)) {
        r = sz.max_r;
    }
    let font = names
        .iter()
        .filter(|n| fit_radius(n, sz) <= sz.max_r || squeezable(n))
        .map(|n| NAME_INNER * r / name_extent(n, 1.0))
        .fold(SHORT_NAME_SCALE * sz.font, f32::min);
    RoleFit { r, font }
}

impl RoleFit {
    /// Whether `name` is drawn inside the role's spheres (else: a side label).
    pub fn inside(&self, name: &str) -> bool {
        name_fits(name, self.font, self.r)
    }
}

/// The radius of [`group_fit`].
pub fn group_radius<'a>(names: impl IntoIterator<Item = &'a str>, sz: SphereSize) -> f32 {
    group_fit(names, sz).r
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

/// Fraction of the radius at which tubes stop inside a sphere: they plug
/// into the glass rim and never run behind the name inside the sphere.
pub const TUBE_CUT: f32 = 0.92;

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
    sphere_body_core(painter, c, r, base, s, hover, offline, 0.0);
}

/// Solid and outer radius of the glyph backing of a bubble of radius `r`
/// whose content (a name) reaches `core` from the centre (0: a glyph). The
/// backing is fully dense up to `solid` and fades out at `outer`.
pub fn backing_radii(r: f32, core: f32, s: &SphereStyle) -> (f32, f32) {
    let br = s.back_r * r;
    let solid = (0.72 * br).max(core + 1.0).min(0.88 * r);
    let outer = br.max(solid + 0.10 * r).min(0.96 * r);
    (solid.min(outer - 0.04 * r), outer)
}

/// [`sphere_body`] whose glyph backing is dense out to `core` (points from
/// the centre): the extent of a name drawn inside the sphere.
#[allow(clippy::too_many_arguments)]
pub fn sphere_body_core(painter: &Painter, c: Pos2, r: f32, base: Color32, s: &SphereStyle, hover: bool, offline: bool, core: f32) {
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
    let (solid, br) = backing_radii(r, core, s);
    fan(&mut m, c, br, br, 0.0, c, &[(0.0, g(base, back)), (solid / br, g(base, back)), (1.0, fa(base, 0.0))], &d, 0.0);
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

/// Where the name and the kind/status line of an entity sphere go.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum LabelPlace {
    /// The name inside the sphere at [`SphereNode::name_font`]; the
    /// kind/status line below the sphere, or right of it (`caption_right`:
    /// workers and the API satellite, whose sync arcs and rod run below).
    Inside { caption_right: bool },
    /// The name is too long for the sphere: the role glyph inside, the name
    /// in a side label at `pill` (painter units, from [`place_side_label`]),
    /// the kind/status line below the sphere or, with `caption_right`, after
    /// the name in the side label.
    Side { pill: Rect, caption_right: bool },
    /// No text (compact maps, minimaps): the tooltip carries it.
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
    /// Font of the name inside the sphere or in its side label (painter
    /// units: the size class font times the canvas zoom).
    pub name_font: f32,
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
            name_font: 0.0,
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

/// Kind-line font size (on-screen points) below a sphere at `scale`.
pub fn caption_size(scale: f32) -> f32 {
    (10.5 * scale).clamp(9.5, 13.0)
}

/// Tag font size (on-screen points) right of a sphere at `scale`.
pub fn tag_size(scale: f32) -> f32 {
    (10.0 * scale).clamp(9.0, 12.5)
}

/// Gap (canvas units) between a sphere and the text beside or below it.
pub const LABEL_GAP: f32 = 7.0;

/// Where the kind/status line of a sphere at `c` (radius `r`, painter
/// units) goes: its rect, from the text's measured width. `zoom`: canvas
/// zoom; `lod`: extra on-screen scale. Pure, for layouts and placement.
pub fn caption_rect(c: Pos2, r: f32, caption: &str, right: bool, zoom: f32, lod: f32) -> Rect {
    if caption.is_empty() {
        return Rect::NOTHING;
    }
    let lod = if lod > 0.0 { lod } else { 1.0 };
    let scale = zoom * lod;
    if right {
        let ts = tag_size(scale) / lod;
        let w = crate::text::text_width(caption, ts, false);
        let x0 = c.x + r + LABEL_GAP * zoom;
        Rect::from_min_max(pos2(x0, c.y - ts * 0.72), pos2(x0 + w, c.y + ts * 0.72))
    } else {
        let ss = caption_size(scale) / lod;
        let w = crate::text::text_width(caption, ss, false);
        let top = c.y + r + LABEL_GAP * zoom;
        Rect::from_min_max(pos2(c.x - w / 2.0, top), pos2(c.x + w / 2.0, top + ss * 1.25))
    }
}

/// Proportions of a side label, in units of the name font.
mod pill {
    /// Height.
    pub const H: f32 = 2.0;
    /// Left padding, hue dot diameter, gap after the dot, right padding.
    pub const PAD_L: f32 = 0.78;
    pub const DOT: f32 = 0.46;
    pub const DOT_GAP: f32 = 0.50;
    pub const PAD_R: f32 = 0.86;
    /// Gap before the caption and its font (fraction of the name font).
    pub const CAP_GAP: f32 = 0.55;
    pub const CAP_FONT: f32 = 0.88;
    /// Widest side label (long names are elided in the middle).
    pub const MAX_W: f32 = 21.0;
}

/// Size of the side label of `name` (and `caption`, empty for none) at name
/// font `font` (any units; the result is in the same units). Pure.
pub fn side_label_size(name: &str, caption: &str, font: f32) -> Vec2 {
    let tw = crate::text::text_width(name, font, true);
    let cw = if caption.is_empty() { 0.0 } else { pill::CAP_GAP * font + crate::text::text_width(caption, pill::CAP_FONT * font, false) };
    let w = (pill::PAD_L + pill::DOT + pill::DOT_GAP + pill::PAD_R) * font + tw + cw;
    vec2(w.min(pill::MAX_W * font), pill::H * font)
}

/// What a side label shows (laid out in [`sphere_layout`]).
pub struct SidePill {
    pub rect: Rect,
    pub font: f32,
    pub dot: Pos2,
    pub name: (Pos2, Arc<Galley>),
    pub caption: Option<(Pos2, Arc<Galley>)>,
}

/// Where the parts of an entity sphere's text go (pure layout).
pub struct SphereLayout {
    /// The name inside the sphere (`None`: the role glyph is drawn).
    pub title: Option<(Pos2, Arc<Galley>)>,
    /// The kind/status line.
    pub subtitle: Option<(Pos2, Arc<Galley>)>,
    /// The plate behind the kind/status line (`Rect::NOTHING` without it).
    pub plate: Rect,
    /// The side label of a name too long for the sphere.
    pub pill: Option<SidePill>,
    /// How far the name inside reaches from the centre (0 without one): the
    /// dense glyph backing covers it.
    pub core: f32,
    /// Text was shortened or hidden: show it in a tooltip.
    pub truncated: bool,
}

/// A side label `p` of the sphere (`c`, `r`) moved into the visible `clip`
/// rect: kept where it is when it fits, else on the other side, else above
/// the sphere or below its kind line (`below_y`), else on the side with the
/// most room and narrower (its name is then elided further; the tooltip has
/// it). It never covers its own sphere; `Rect::NOTHING` when there is no
/// room for a readable label at all.
pub fn keep_side_label_in_view(p: Rect, c: Pos2, r: f32, gap: f32, below_y: Option<f32>, clip: Rect) -> Rect {
    if !clip.is_positive() || clip.contains_rect(p) {
        return p;
    }
    let (w, h) = (p.width(), p.height());
    let mirrored = p.translate(vec2(2.0 * c.x - p.min.x - p.max.x, 0.0));
    let above = Rect::from_min_size(pos2(c.x - w / 2.0, c.y - r - gap - h), p.size());
    let under = Rect::from_min_size(pos2(c.x - w / 2.0, below_y.map_or(c.y + r + gap, |y| y + gap * 0.5)), p.size());
    // slid horizontally into view, clear of the sphere
    let slide = |q: Rect| {
        let dx = (clip.min.x - q.min.x).max(0.0) + (clip.max.x - q.max.x).min(0.0);
        q.translate(vec2(dx, 0.0))
    };
    for q in [mirrored, above, under, slide(above), slide(under)] {
        if clip.contains_rect(q) {
            return q;
        }
    }
    // the side with the most room, narrower, vertically in view
    let left_room = c.x - r - gap - clip.min.x;
    let right_room = clip.max.x - (c.x + r + gap);
    let y0 = p.min.y.clamp(clip.min.y, (clip.max.y - h).max(clip.min.y));
    let room = left_room.max(right_room).min(w);
    if room < 3.0 * h {
        return Rect::NOTHING;
    }
    if right_room >= left_room {
        Rect::from_min_size(pos2(c.x + r + gap, y0), vec2(room, h))
    } else {
        Rect::from_min_size(pos2(c.x - r - gap - room, y0), vec2(room, h))
    }
}

/// Lay out the text of a sphere at `c` with radius `r` (painter units).
pub fn sphere_layout(painter: &Painter, c: Pos2, r: f32, s: &SphereStyle, n: &SphereNode<'_>) -> SphereLayout {
    let scale = n.scale();
    let lod = n.lod();
    let z = n.zoom;
    let fam = crate::fonts::heading_family();
    let mut out = SphereLayout { title: None, subtitle: None, plate: Rect::NOTHING, pill: None, core: 0.0, truncated: false };
    let (pill_rect, caption_right) = match n.label {
        LabelPlace::Hidden => {
            out.truncated = !n.title.is_empty() || !n.subtitle.is_empty();
            return out;
        }
        LabelPlace::Inside { caption_right } => (None, caption_right),
        LabelPlace::Side { pill, caption_right } => (Some(pill), caption_right),
    };
    let readable = |font: f32| font * lod >= crate::paint::MIN_CANVAS_FONT;
    let show_caption = !n.subtitle.is_empty() && scale >= 0.6;
    let cap_col = n.subtitle_color.unwrap_or(s.text_weak);
    match pill_rect {
        None if !n.title.is_empty() && readable(n.name_font) => {
            // the name inside: on the glyph backing, within NAME_INNER · r
            let mut nf = n.name_font;
            // placeholder colour: painted in the glyph colour of the sphere
            let mut g = painter.layout_no_wrap(n.title.to_owned(), FontId::new(nf, fam.clone()), Color32::PLACEHOLDER);
            let room = |f: f32| ((NAME_INNER * r).powi(2) - (0.5 * f).powi(2)).max(0.0).sqrt() - 0.12 * f;
            if g.size().x / 2.0 > room(nf) {
                // a measuring difference of a few per cent: a slightly smaller font
                nf *= (room(nf) * 2.0 / g.size().x).max(0.0);
                g = painter.layout_no_wrap(n.title.to_owned(), FontId::new(nf, fam.clone()), Color32::PLACEHOLDER);
            }
            if nf >= 0.85 * n.name_font && readable(nf) {
                out.core = name_extent(n.title, nf);
                out.title = Some((c - g.size() / 2.0, g));
            } else {
                out.truncated = true;
            }
        }
        None => out.truncated |= !n.title.is_empty(),
        Some(p) => {
            // inside the visible canvas and never over its own sphere
            let below =
                if caption_right { None } else { Some(caption_rect(c, r, n.subtitle, false, z, lod).max.y).filter(|y| y.is_finite()) };
            let p = keep_side_label_in_view(p, c, r, LABEL_GAP * z, below, painter.clip_rect());
            let font = p.height() / pill::H;
            if p.is_positive() && readable(font) {
                let dot = pos2(p.min.x + (pill::PAD_L + pill::DOT / 2.0) * font, p.center().y);
                let x0 = p.min.x + (pill::PAD_L + pill::DOT + pill::DOT_GAP) * font;
                let room = p.max.x - pill::PAD_R * font - x0;
                let cap = (caption_right && !n.subtitle.is_empty())
                    .then(|| painter.layout_no_wrap(n.subtitle.to_owned(), FontId::proportional(pill::CAP_FONT * font), cap_col));
                let cap_w = cap.as_ref().map_or(0.0, |g| g.size().x + pill::CAP_GAP * font);
                let (g, cut) = fit_middle(painter, n.title, FontId::new(font, fam.clone()), s.text, (room - cap_w).max(font));
                out.truncated |= cut;
                let name_pos = pos2(x0, p.center().y - g.size().y / 2.0);
                let caption = cap.map(|cg| {
                    // shares the name's baseline
                    let y = p.center().y - g.size().y / 2.0 + (g.size().y - cg.size().y) * 0.75;
                    (pos2(x0 + g.size().x + pill::CAP_GAP * font, y), cg)
                });
                out.pill = Some(SidePill { rect: p, font, dot, name: (name_pos, g), caption });
            } else {
                out.truncated = true;
            }
        }
    }
    let caption_in_pill = caption_right && out.pill.is_some();
    if !n.subtitle.is_empty() && !caption_in_pill {
        if show_caption {
            let size = if caption_right { tag_size(scale) } else { caption_size(scale) } / lod;
            let max_w = if caption_right { 120.0 * z } else { (2.0 * r + 64.0 * z).max(110.0 * z) }.max(size * 6.0);
            let (g, cut) = fit_middle(painter, n.subtitle, FontId::proportional(size), cap_col, max_w);
            out.truncated |= cut;
            let pos = if caption_right {
                pos2(c.x + r + LABEL_GAP * z, c.y - g.size().y / 2.0)
            } else {
                pos2(c.x - g.size().x / 2.0, c.y + r + LABEL_GAP * z + (size * 1.25 - g.size().y) / 2.0)
            };
            let tr = Rect::from_min_size(pos, g.size());
            out.plate = tr.expand2(vec2(4.0 * z.min(1.0), 1.0));
            out.subtitle = Some((pos, g));
        } else {
            out.truncated = true;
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
    /// The text outside the sphere: its plates and side label
    /// (`Rect::NOTHING` without any).
    pub label_rect: Rect,
    /// Text was shortened or hidden: show it in a tooltip.
    pub truncated: bool,
}

/// A side label: a soft glass pill on a light floating shadow with a hairline
/// tinted by the entity's hue, a hue dot that ties it to its sphere, the name
/// in the heading face and an optional tag after it.
pub fn side_label(painter: &Painter, p: &SidePill, base: Color32, s: &SphereStyle, emphasis: bool) {
    let r = p.rect;
    let rad = CornerRadius::same((r.height() / 2.0).min(255.0) as u8);
    let blur = (r.height() * 0.55).clamp(3.0, 14.0);
    let shadow = fa(mix(s.shadow_ink, base, 0.25), if s.dark { 0.55 } else { 0.16 });
    painter.add(egui::epaint::RectShape::filled(r.translate(vec2(0.0, 0.14 * r.height())), rad, shadow).with_blur_width(blur));
    painter.rect_filled(r, rad, fa(s.surface, if s.dark { 0.94 } else { 0.97 }));
    // a faint sheen along the top edge: glass, not a flat box
    let sheen = Rect::from_min_max(r.min + vec2(r.height() * 0.4, 1.0), pos2(r.max.x - r.height() * 0.4, r.min.y + 1.6));
    painter.rect_filled(sheen, CornerRadius::same(1), fa(W, if s.dark { 0.07 } else { 0.55 }));
    let edge = if s.dark { mix(base, W, 0.35) } else { mix(base, INK, 0.15) };
    let ea = if emphasis {
        0.85
    } else if s.dark {
        0.42
    } else {
        0.38
    };
    painter.rect_stroke(r, rad, Stroke::new(1.0, fa(edge, ea)), egui::StrokeKind::Inside);
    let dr = pill::DOT / 2.0 * p.font;
    painter.circle_filled(p.dot, dr, base);
    painter.circle_stroke(p.dot, dr, Stroke::new(0.8, fa(outline_color(base, s, false), 0.8)));
    painter.galley(p.name.0, p.name.1.clone(), s.text);
    if let Some((pos, g)) = &p.caption {
        painter.galley(*pos, g.clone(), s.text_weak);
    }
}

/// Draw an entity sphere centred at `c` with radius `r`: shadow (unless the
/// caller drew it), glass body, the name (or glyph) inside, decorations and
/// the text beside or below it.
pub fn sphere_node(painter: &Painter, c: Pos2, r: f32, _colors: &Colors, dark: bool, n: &SphereNode<'_>) -> SphereOut {
    let s = SphereStyle::for_theme(dark);
    let k = if n.dragging { 1.08 } else { 1.0 + 0.06 * n.hover.clamp(0.0, 1.0) };
    let r = r * k;
    if n.shadow {
        sphere_shadow(painter, c, r, n.base, &s, n.dragging, n.offline);
    }
    let lay = sphere_layout(painter, c, r, &s, n);
    // every entity sphere of a diagram has the same dense core, whether it
    // holds its name or (a long name) its glyph
    let core = if matches!(n.label, LabelPlace::Hidden) { lay.core } else { lay.core.max(ENTITY_CORE * r) };
    sphere_body_core(painter, c, r, n.base, &s, n.hover > 0.5 || n.dragging, n.offline, core);
    let ppp = painter.pixels_per_point();
    let min_px = if r < 20.0 { 8.0 } else { 9.0 };
    if !is_flat(r, ppp) {
        let ink = if n.offline { fa(s.text_weak, 0.9) } else { glyph_color(n.base, &s) };
        match &lay.title {
            Some((p, g)) => {
                // an offline name stays readable on its desaturated core
                painter.galley(*p, g.clone(), if n.offline { fa(s.text, 0.82) } else { ink });
            }
            None if n.offline => {
                let size = GLYPH * r;
                if !n.icon.is_empty() && size * ppp >= min_px {
                    painter.text(c, egui::Align2::CENTER_CENTER, n.icon, FontId::proportional(size), ink);
                }
            }
            None => glyph(painter, c, r, n.base, n.icon, &s, min_px),
        }
    }
    sphere_decorations(painter, c, r, &s, n);
    if lay.plate.is_positive() {
        label_plate(painter, lay.plate, &s);
    }
    if let Some((p, g)) = &lay.subtitle {
        painter.galley(*p, g.clone(), s.text_weak);
    }
    let mut label_rect = lay.plate;
    if let Some(p) = &lay.pill {
        side_label(painter, p, if n.offline { offline_base(n.base) } else { n.base }, &s, n.selected || n.hover > 0.5);
        label_rect = label_rect.union(p.rect);
    }
    SphereOut { center: c, radius: r, label_rect, truncated: lay.truncated }
}

// ---------------------------------------------------------------------------
// Side label placement
// ---------------------------------------------------------------------------

/// What a side label must not cover: spheres (centre, radius), text rects
/// (captions, other side labels, headers) and tubes (polylines).
#[derive(Clone, Debug, Default)]
pub struct LabelObstacles {
    pub circles: Vec<(Pos2, f32)>,
    pub rects: Vec<Rect>,
    pub paths: Vec<Vec<Pos2>>,
}

/// Whether the segment `a`-`b` crosses (or lies in) `r`.
fn segment_hits_rect(a: Pos2, b: Pos2, r: Rect) -> bool {
    if r.contains(a) || r.contains(b) {
        return true;
    }
    // Liang-Barsky clipping
    let d = b - a;
    let (mut t0, mut t1) = (0.0f32, 1.0f32);
    for (p, q) in [(-d.x, a.x - r.min.x), (d.x, r.max.x - a.x), (-d.y, a.y - r.min.y), (d.y, r.max.y - a.y)] {
        if p.abs() < 1e-6 {
            if q < 0.0 {
                return false;
            }
        } else {
            let t = q / p;
            if p < 0.0 {
                t0 = t0.max(t);
            } else {
                t1 = t1.min(t);
            }
            if t0 > t1 {
                return false;
            }
        }
    }
    true
}

/// How badly `rect` collides with `obs` and leaves `bounds` (0 = clear).
pub fn label_collision(rect: Rect, obs: &LabelObstacles, bounds: Option<Rect>) -> f32 {
    let mut cost = 0.0;
    for (c, r) in &obs.circles {
        let near = pos2(c.x.clamp(rect.min.x, rect.max.x), c.y.clamp(rect.min.y, rect.max.y));
        let d = (near - *c).length();
        let m = r + 3.0;
        if d < m {
            cost += 1000.0 + (m - d) * 40.0;
        }
    }
    for o in &obs.rects {
        let i = rect.intersect(*o);
        if i.is_positive() {
            cost += 1000.0 + i.area() * 3.0;
        }
    }
    let grown = rect.expand(2.0);
    for path in &obs.paths {
        if path.windows(2).any(|w| segment_hits_rect(w[0], w[1], grown)) {
            cost += 600.0;
        }
    }
    if let Some(b) = bounds {
        let inside = rect.intersect(b);
        let out = rect.area() - if inside.is_positive() { inside.area() } else { 0.0 };
        if out > 0.5 {
            cost += 500.0 + out * 4.0;
        }
    }
    cost
}

/// The places a side label of `size` may take around the sphere (`c`, `r`),
/// in order of preference: right, left (both centred on the sphere), the four
/// diagonals, above, and below `below_y` (under the kind line, if any).
pub fn side_label_candidates(c: Pos2, r: f32, size: Vec2, gap: f32, below_y: Option<f32>) -> [Rect; 8] {
    let (w, h) = (size.x, size.y);
    let q = std::f32::consts::FRAC_1_SQRT_2 * (r + gap);
    let below = below_y.map_or(c.y + r + gap, |y| y + gap * 0.5);
    [
        Rect::from_min_size(pos2(c.x + r + gap, c.y - h / 2.0), size),
        Rect::from_min_size(pos2(c.x - r - gap - w, c.y - h / 2.0), size),
        Rect::from_min_size(pos2(c.x + q, c.y - q - h), size),
        Rect::from_min_size(pos2(c.x + q, c.y + q), size),
        Rect::from_min_size(pos2(c.x - q - w, c.y - q - h), size),
        Rect::from_min_size(pos2(c.x - q - w, c.y + q), size),
        Rect::from_min_size(pos2(c.x - w / 2.0, c.y - r - gap - h), size),
        Rect::from_min_size(pos2(c.x - w / 2.0, below), size),
    ]
}

/// Smallest on-screen font (points) of a side label: on a zoomed-out canvas
/// the label keeps its place beside the sphere and grows past its canvas
/// size rather than turning unreadable.
pub const MIN_SIDE_FONT: f32 = 9.0;

/// A placed side label: its rect (canvas units at 100 %) and which of the
/// [`side_label_candidates`] it took.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SidePlace {
    pub rect: Rect,
    pub slot: usize,
}

impl SidePlace {
    /// The label in painter units for its sphere drawn at (`c`, `r`), with
    /// the name at `font` × `zoom` but never under [`MIN_SIDE_FONT`]
    /// on-screen points (`lod`: extra on-screen scale). `below_y`: bottom of
    /// the sphere's kind line, if any. Returns the rect and the font.
    #[allow(clippy::too_many_arguments)]
    pub fn on_screen(
        &self,
        c: Pos2,
        r: f32,
        name: &str,
        caption: &str,
        font: f32,
        zoom: f32,
        lod: f32,
        below_y: Option<f32>,
    ) -> (Rect, f32) {
        let lod = if lod > 0.0 { lod } else { 1.0 };
        let f = (font * zoom).max(MIN_SIDE_FONT / lod);
        let size = side_label_size(name, caption, f);
        (side_label_candidates(c, r, size, LABEL_GAP * zoom, below_y)[self.slot.min(7)], f)
    }
}

/// Place a side label of `size` beside the sphere (`c`, `r`): the first
/// place (see [`side_label_candidates`]) that collides with nothing in `obs`
/// and stays inside `bounds`, else the least colliding one. The sphere's
/// own circle in `obs` is ignored. Add the result to `obs` before placing
/// the next label.
pub fn place_side_label(c: Pos2, r: f32, size: Vec2, gap: f32, below_y: Option<f32>, obs: &LabelObstacles, bounds: Option<Rect>) -> Rect {
    place_side_label_slot(c, r, size, gap, below_y, obs, bounds).rect
}

/// [`place_side_label`] that also tells which candidate it took.
pub fn place_side_label_slot(
    c: Pos2,
    r: f32,
    size: Vec2,
    gap: f32,
    below_y: Option<f32>,
    obs: &LabelObstacles,
    bounds: Option<Rect>,
) -> SidePlace {
    let own = |o: &(Pos2, f32)| (o.0 - c).length() < 0.5;
    let others = LabelObstacles {
        circles: obs.circles.iter().filter(|o| !own(o)).copied().collect(),
        rects: obs.rects.clone(),
        paths: obs.paths.clone(),
    };
    let mut best = (f32::INFINITY, SidePlace { rect: Rect::NOTHING, slot: 0 });
    for (i, cand) in side_label_candidates(c, r, size, gap, below_y).into_iter().enumerate() {
        let cost = label_collision(cand, &others, bounds) + i as f32 * 0.01;
        if cost < 1.0 {
            return SidePlace { rect: cand, slot: i };
        }
        if cost < best.0 {
            best = (cost, SidePlace { rect: cand, slot: i });
        }
    }
    best.1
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
    let r = api_radius() * zoom;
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

/// Radius (canvas units at zoom 1) of the API satellite: it holds its name.
pub fn api_radius() -> f32 {
    group_radius([nerl_model::defs::API_SERVER], size::API)
}

/// Width (canvas units at zoom 1) the satellite's tag (`:port`, `on device`)
/// takes right of it.
pub const API_LABEL_W: f32 = 84.0;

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
        LabelPlace::Inside { caption_right: true },
    );
    n.name_font = size::API.font * a.zoom;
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

/// Room (canvas units) a worker's tag (backend, `FL server`) takes right of
/// its sphere on a comb.
pub const WORKER_TAG_W: f32 = 58.0;

/// Worker comb geometry (canvas units) under a client of radius `client_r`
/// whose workers have radius `worker_r`: bus and first worker row below the
/// client centre, row pitch and worker pitch. The bus runs under the
/// client's kind line; each worker unit is its sphere and its tag.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Comb {
    pub bus: f32,
    pub row: f32,
    pub row_pitch: f32,
    pub pitch: f32,
    pub worker_r: f32,
}

impl Comb {
    /// Workers per row.
    pub const PER_ROW: usize = 4;

    pub fn new(client_r: f32, worker_r: f32) -> Comb {
        // the client's kind line: gap and one line of caption_size(1.0)
        let bus = client_r + LABEL_GAP + 13.5 + 12.0;
        Comb {
            bus,
            row: bus + 14.0 + worker_r,
            row_pitch: 2.0 * worker_r + 20.0,
            pitch: 2.0 * worker_r + LABEL_GAP + WORKER_TAG_W + 20.0,
            worker_r,
        }
    }

    /// Horizontal shift of a row so the sphere-and-tag units centre under
    /// the client (a lone worker sits straight under it: a straight stem).
    pub fn shift(&self, n: usize) -> f32 {
        if n == 1 {
            0.0
        } else {
            (LABEL_GAP + WORKER_TAG_W) / 2.0
        }
    }

    /// Centre of worker `i` of `n` under a client centred at `c`: at most
    /// [`Comb::PER_ROW`] per row.
    pub fn worker(&self, c: Pos2, n: usize, i: usize) -> Pos2 {
        let per = Comb::PER_ROW;
        let (row, col) = (i / per, i % per);
        let full_rows = n / per;
        let in_row = if row < full_rows { per } else { n % per };
        let in_row = if in_row == 0 { per } else { in_row };
        pos2(c.x + (col as f32 - (in_row as f32 - 1.0) / 2.0) * self.pitch - self.shift(n), c.y + self.row + row as f32 * self.row_pitch)
    }

    /// Gap between the bus and the worker row below it.
    pub fn bus_gap(&self) -> f32 {
        self.row - self.bus
    }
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
