//! Layout audit: long strings laid out in every shared shape must stay inside
//! the shape (text escaping capsules, pills and badges fails here).

use egui::{pos2, vec2, Color32, FontId, Rect, Stroke};
use nerl_theme::paint::{self, Capsule};
use nerl_theme::text::headless;
use nerl_theme::{colors, ThemeMode};

const LONG: &str = "client_federated_participant_0_extremely_long_descriptive_identifier";
const SUB: &str = ":8209 · Client · on edge_device_rack_A_shelf_07_jetson_orin_nano";

fn capsule<'a>(title: &'a str, subtitle: &'a str, icon: &'a str, zoom: f32, status: bool) -> Capsule<'a> {
    Capsule {
        role: Color32::from_rgb(0x60, 0xA5, 0xFA),
        icon,
        title,
        subtitle,
        hover: 0.0,
        selected: false,
        pulse: None,
        status: status.then_some(Color32::GREEN),
        progress: None,
        dashed: false,
        zoom,
        lod_scale: 1.0,
    }
}

/// Every text rect is inside the ellipse (checked at its four corners) and
/// clear of the status dot.
fn assert_inside_ellipse(rect: Rect, text: Rect, dot: Option<(egui::Pos2, f32)>, what: &str) {
    let (cx, cy, a, b) = (rect.center().x, rect.center().y, rect.width() / 2.0, rect.height() / 2.0);
    for p in [text.left_top(), text.right_top(), text.left_bottom(), text.right_bottom()] {
        let v = ((p.x - cx) / a).powi(2) + ((p.y - cy) / b).powi(2);
        assert!(v <= 1.0 + 1e-3, "{what}: corner {p:?} of {text:?} is outside the capsule {rect:?} ({v})");
    }
    if let Some((c, r)) = dot {
        assert!(text.max.x <= c.x - r, "{what}: text {text:?} runs under the status dot at {c:?}");
    }
}

#[test]
fn capsule_text_stays_inside_at_every_zoom() {
    headless(true, |ui| {
        let p = ui.painter();
        let c = colors(ThemeMode::Dark);
        for zoom in [0.3f32, 0.45, 0.63, 0.8, 1.0, 1.35, 1.8] {
            for (w, h) in [(250.0, 70.0), (184.0, 46.0), (150.0, 42.0), (92.0, 42.0)] {
                let rect = Rect::from_center_size(pos2(500.0, 400.0), vec2(w * zoom, h * zoom));
                for (icon, status) in [(nerl_theme::icons::CPU, true), (nerl_theme::icons::CPU, false), ("", false)] {
                    let lay = paint::capsule_layout(p, rect, &c, &capsule(LONG, SUB, icon, zoom, status));
                    let what = format!("zoom {zoom} size {w}x{h} icon {} status {status}", !icon.is_empty());
                    assert!(lay.truncated, "{what}: a 68-char title cannot fit");
                    for (pos, g) in lay.title.iter().chain(lay.subtitle.iter()) {
                        if g.size().x > 0.0 {
                            // the glyphs' ink band (middle 64 % of the row)
                            let ink = Rect::from_min_max(*pos + vec2(0.0, g.size().y * 0.18), *pos + vec2(g.size().x, g.size().y * 0.82));
                            assert_inside_ellipse(rect, ink, lay.status, &what);
                        }
                    }
                    if zoom < 0.45 {
                        assert!(lay.title.is_none(), "{what}: text below the readable size is hidden");
                    }
                }
            }
        }
    });
}

#[test]
fn short_capsule_names_are_not_elided() {
    headless(true, |ui| {
        let lay = paint::capsule_layout(
            ui.painter(),
            Rect::from_center_size(pos2(300.0, 300.0), vec2(250.0, 70.0)),
            &colors(ThemeMode::Dark),
            &capsule("mainServer", ":8081 · Main Server", nerl_theme::icons::CPU, 1.0, true),
        );
        assert!(!lay.truncated);
    });
}

#[test]
fn pills_size_from_their_text_and_elide_past_max() {
    headless(true, |ui| {
        let p = ui.painter();
        let mk = |text| paint::Pill {
            text,
            font: FontId::proportional(11.0),
            text_color: Color32::WHITE,
            fill: Color32::DARK_GRAY,
            stroke: Stroke::NONE,
            min_w: 40.0,
            max_w: 170.0,
            pad: 8.0,
        };
        let (short, cut) = paint::pill(p, pos2(10.0, 10.0), 20.0, &mk("w1"));
        assert!(!cut && short.width() == 40.0);
        let (long, cut) = paint::pill(p, pos2(10.0, 10.0), 20.0, &mk(LONG));
        assert!(cut && long.width() <= 170.0);
    });
}

#[test]
fn badges_keep_their_height_in_grids_and_centred_rows() {
    for dark in [true, false] {
        headless(dark, |ui| {
            let mut heights = Vec::new();
            ui.horizontal_centered(|ui| {
                heights.push(nerl_theme::widgets::badge(ui, "valid", Color32::GREEN).rect.height());
            });
            egui::Grid::new("g").show(ui, |ui| {
                for _ in 0..3 {
                    ui.label("x\ny\nz\nw");
                    heights.push(nerl_theme::widgets::badge(ui, "DC", Color32::GREEN).rect.height());
                    ui.end_row();
                }
            });
            let wide = nerl_theme::widgets::badge(ui, LONG, Color32::GREEN).rect;
            assert!(wide.width() <= nerl_theme::widgets::BADGE_MAX_WIDTH + 0.5);
            for h in heights {
                assert_eq!(h, nerl_theme::widgets::BADGE_HEIGHT);
            }
        });
    }
}

#[test]
fn hud_tile_caption_and_value_fit() {
    headless(true, |ui| {
        let before = ui.cursor().min;
        nerl_theme::widgets::stat_tile(ui, "123456789012345", "a very long caption for a tile", Color32::GREEN);
        let after = ui.min_rect();
        assert!(after.max.x - before.x <= 151.0);
    });
}

// ---------------------------------------------------------------------------
// Glass spheres
// ---------------------------------------------------------------------------

use nerl_theme::paint::{LabelPlace, SphereNode, SphereStyle};

#[test]
fn circle_boundary_and_hit_testing() {
    let c = pos2(100.0, 100.0);
    let p = paint::circle_boundary(c, 20.0, pos2(200.0, 100.0));
    assert!((p - pos2(120.0, 100.0)).length() < 1e-4);
    let p = paint::circle_boundary(c, 10.0, pos2(100.0, 0.0));
    assert!((p - pos2(100.0, 90.0)).length() < 1e-4);
    // degenerate: the centre itself
    assert_eq!(paint::circle_boundary(c, 10.0, c), c);
    assert!(paint::in_circle(c, 10.0, pos2(107.0, 107.0)));
    assert!(!paint::in_circle(c, 10.0, pos2(108.0, 108.0)), "a capsule's old corner no longer hits");
    // hit target: r + 4, at least 10
    assert_eq!(paint::hit_radius(3.0), 10.0);
    assert_eq!(paint::hit_radius(20.0), 24.0);
}

#[test]
fn tubes_stop_inside_the_band_and_bend_around_spheres() {
    let (a, b) = (pos2(0.0, 0.0), pos2(400.0, 0.0));
    let cp = paint::link_curve(a, 26.0, b, 24.0, &[], 8.0, 1.0);
    // straight, cut at 0.88 r
    assert!((cp[0] - pos2(26.0 * paint::TUBE_CUT, 0.0)).length() < 1e-3);
    assert!((cp[3] - pos2(400.0 - 24.0 * paint::TUBE_CUT, 0.0)).length() < 1e-3);
    // a sphere in the way: the tube bends and clears it by r + 8
    let obstacle = (pos2(200.0, 4.0), 26.0);
    let bend = paint::link_bend(a, 26.0, b, 24.0, &[obstacle], 8.0, 1.0);
    assert!(bend != 0.0);
    let cp = paint::curve_with_bend(a, 26.0, b, 24.0, bend);
    let closest = paint::sample_curve(&cp, 64).iter().map(|p| (*p - obstacle.0).length()).fold(f32::INFINITY, f32::min);
    assert!(closest >= obstacle.1 + 8.0 - 1.0, "clears the sphere: {closest}");
    // the obstacle at an end is ignored
    assert_eq!(paint::link_bend(a, 26.0, b, 24.0, &[(a, 26.0)], 8.0, 1.0), 0.0);
}

#[test]
fn sphere_labels_stay_below_or_right_and_never_inside() {
    for dark in [true, false] {
        headless(dark, |ui| {
            let p = ui.painter();
            let c = colors(if dark { ThemeMode::Dark } else { ThemeMode::Light });
            let s = SphereStyle::for_theme(dark);
            for zoom in [0.5f32, 0.75, 1.0, 1.4, 2.0] {
                for (r_u, place) in [(32.0, LabelPlace::Below { radius_u: 32.0 }), (14.0, LabelPlace::Right)] {
                    let r = r_u * zoom;
                    let center = pos2(400.0, 300.0);
                    let n = SphereNode::new(Color32::from_rgb(0x60, 0xA5, 0xFA), nerl_theme::icons::CPU, LONG, SUB, zoom, place);
                    let lay = paint::sphere_layout(p, center, r, &s, &n);
                    let what = format!("zoom {zoom} r {r_u} dark {dark}");
                    if let Some((pos, g)) = &lay.title {
                        let tr = Rect::from_min_size(*pos, g.size());
                        // never over the sphere
                        let nearest = pos2(center.x.clamp(tr.min.x, tr.max.x), center.y.clamp(tr.min.y, tr.max.y));
                        assert!((nearest - center).length() >= r, "{what}: title {tr:?} overlaps the sphere");
                        assert!(lay.truncated, "{what}: a 68-char name cannot fit");
                        // the trailing index survives the middle ellipsis
                        assert!(g.text().ends_with(&LONG[LONG.len() - 3..]), "{what}: {}", g.text());
                        assert!(lay.plate.contains_rect(tr.shrink(0.5)), "{what}: the plate covers the text");
                    }
                    let _ = c;
                }
            }
            // short names are not elided
            let n = SphereNode::new(Color32::GRAY, "", "router_1", ":8086 · Router", 1.0, LabelPlace::Below { radius_u: 26.0 });
            assert!(!paint::sphere_layout(p, pos2(0.0, 0.0), 26.0, &s, &n).truncated);
            let n = SphereNode::new(Color32::GRAY, "", "worker_12", "torch", 1.0, LabelPlace::Right);
            assert!(!paint::sphere_layout(p, pos2(0.0, 0.0), 14.0, &s, &n).truncated);
        });
    }
}

#[test]
fn label_text_reaches_readable_contrast_on_the_surface() {
    for dark in [true, false] {
        let s = SphereStyle::for_theme(dark);
        let plate = paint::over(s.surface, s.plate_a, s.surface);
        assert!(nerl_theme::palette::contrast(s.text, plate) >= 7.0);
        assert!(nerl_theme::palette::contrast(s.text_weak, plate) >= 4.5, "the kind line (text_weak) is at least 4.5:1");
        // glyphs on every kind's composited core
        for base in [
            nerl_theme::palette::CRIMSON,
            nerl_theme::palette::role::API_SERVER,
            nerl_theme::palette::role::ROUTER,
            nerl_theme::palette::role::SOURCE,
            nerl_theme::palette::role::CLIENT,
            nerl_theme::palette::role::CLIENT_SPHERE,
            nerl_theme::palette::role::WORKER,
        ] {
            let core = paint::backing_color(base, &s);
            let g = paint::glyph_color(base, &s);
            let g = Color32::from_rgb(g.r(), g.g(), g.b());
            assert!(nerl_theme::palette::contrast(g, core) >= 4.4, "{base:?}: {}", nerl_theme::palette::contrast(g, core));
        }
    }
}

#[test]
fn sphere_mesh_budget() {
    // SPEC 13: about 1,150 vertices at 48 segments; a flat disc below 7 px
    assert!(paint::sphere_vertex_count(15.0, 2.0) <= 1300, "{}", paint::sphere_vertex_count(15.0, 2.0));
    // the level of detail counts physical pixels: 5 pt is a disc at 1x, glass at 2x
    assert_eq!(paint::sphere_vertex_count(5.0, 1.0), 24);
    assert_eq!(paint::sphere_vertex_count(3.0, 2.0), 24);
    assert!(paint::sphere_vertex_count(5.0, 2.0) > 24);
}

/// Sphere colours of the entity kinds stay apart for colour-blind users:
/// CIELAB distance between composited glass cores under normal vision and
/// simulated deuteranopia, protanopia and tritanopia (Machado et al. 2009,
/// severity 1). Size and glyph add redundancy; this guards the hue itself.
#[test]
fn sphere_kinds_distinguishable_for_colour_blind_users() {
    use nerl_theme::palette::{role, CRIMSON};
    fn lin(v: u8) -> f32 {
        let s = v as f32 / 255.0;
        if s <= 0.04045 {
            s / 12.92
        } else {
            ((s + 0.055) / 1.055).powf(2.4)
        }
    }
    fn lab(c: [f32; 3]) -> [f32; 3] {
        let x = (0.4124 * c[0] + 0.3576 * c[1] + 0.1805 * c[2]) / 0.95047;
        let y = 0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2];
        let z = (0.0193 * c[0] + 0.1192 * c[1] + 0.9505 * c[2]) / 1.08883;
        let f = |t: f32| if t > 0.008856 { t.cbrt() } else { 7.787 * t + 16.0 / 116.0 };
        [116.0 * f(y) - 16.0, 500.0 * (f(x) - f(y)), 200.0 * (f(y) - f(z))]
    }
    let sims: [[[f32; 3]; 3]; 4] = [
        [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
        [[0.367322, 0.860646, -0.227968], [0.280085, 0.672501, 0.047413], [-0.011820, 0.042940, 0.968881]],
        [[0.152286, 1.052583, -0.204868], [0.114503, 0.786281, 0.099216], [-0.003882, -0.048116, 1.051998]],
        [[1.255528, -0.076749, -0.178779], [-0.078411, 0.930809, 0.147602], [0.004733, 0.691367, 0.303900]],
    ];
    let kinds = [CRIMSON, role::API_SERVER, role::ROUTER, role::SOURCE, role::CLIENT_SPHERE, role::WORKER];
    for dark in [true, false] {
        let s = paint::SphereStyle::for_theme(dark);
        let cores: Vec<[f32; 3]> = kinds
            .iter()
            .map(|b| {
                let c = paint::backing_color(*b, &s);
                [lin(c.r()), lin(c.g()), lin(c.b())]
            })
            .collect();
        for m in &sims {
            let sim = |c: &[f32; 3]| {
                let v = |r: usize| (m[r][0] * c[0] + m[r][1] * c[1] + m[r][2] * c[2]).clamp(0.0, 1.0);
                lab([v(0), v(1), v(2)])
            };
            for i in 0..kinds.len() {
                for j in i + 1..kinds.len() {
                    let (a, b) = (sim(&cores[i]), sim(&cores[j]));
                    let d = ((a[0] - b[0]).powi(2) + (a[1] - b[1]).powi(2) + (a[2] - b[2]).powi(2)).sqrt();
                    // >= 10 for every pair (the API satellite and the router are
                    // the closest under tritanopia; they also differ in size and
                    // the satellite is always docked to the main server)
                    assert!(d >= 10.0, "dark={dark} {:?} vs {:?}: dE {d:.1}", kinds[i], kinds[j]);
                }
            }
        }
    }
}
