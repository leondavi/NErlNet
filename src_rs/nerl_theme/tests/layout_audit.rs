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

/// Names an audit checks: long, unicode, one character, default.
const NAMES: [&str; 6] =
    ["experiment_source_with_long_name_17", "client_αβγ", "s", "router_1", "mainServer", "edge_client_raspberry_pi_rack_04"];

#[test]
fn spheres_grow_to_fit_their_names_within_their_class() {
    use paint::{size, SphereSize};
    let classes: [SphereSize; 6] = [size::MAIN, size::ROUTER, size::CLIENT, size::SOURCE, size::WORKER, size::API];
    for sz in classes {
        assert!(sz.min_r < sz.max_r);
        for n in NAMES {
            let r = paint::fit_radius(n, sz);
            assert!(r >= sz.min_r, "{n}: {r}");
            // the radius it needs holds it, a smaller one does not
            assert!(paint::name_fits(n, sz.font, r), "{n} at {r}");
            if r > sz.min_r + 0.5 {
                assert!(!paint::name_fits(n, sz.font, r - 0.5), "{n}: {r} is the smallest");
            }
        }
        // a one-character name keeps the class's smallest radius
        assert_eq!(paint::fit_radius("s", sz), sz.min_r);
    }
    // every default name fits its class; the 35-character name does not
    assert!(paint::fit_radius("mainServer", size::MAIN) <= size::MAIN.max_r);
    assert!(paint::fit_radius("apiServer", size::API) <= size::API.max_r);
    for (n, sz) in [
        ("router_12", size::ROUTER),
        ("client_12", size::CLIENT),
        ("source_12", size::SOURCE),
        ("worker_12", size::WORKER),
        ("fed_server", size::WORKER),
        ("device_12", size::CLIENT),
    ] {
        assert!(paint::fit_radius(n, sz) <= sz.max_r, "{n}");
    }
    assert!(paint::fit_radius(NAMES[0], size::SOURCE) > size::SOURCE.max_r);
    // one radius per role: the largest fitting name, long names ignored
    let r = paint::group_radius(["client_1", "client_αβγ", NAMES[0]], size::CLIENT);
    assert_eq!(r, paint::fit_radius("client_αβγ", size::CLIENT).max(paint::fit_radius("client_1", size::CLIENT)));
    assert!(r <= size::CLIENT.max_r);
    // short names fill their spheres (one font per role), long ones keep the class font
    let short = paint::group_fit(["r1", "r2", "r12"], size::ROUTER);
    assert_eq!(short.r, size::ROUTER.min_r);
    assert!(short.font > size::ROUTER.font && short.font <= paint::SHORT_NAME_SCALE * size::ROUTER.font + 1e-3);
    for n in ["r1", "r2", "r12"] {
        assert!(paint::name_fits(n, short.font, short.r), "{n}");
    }
    // a name a little too long for the largest sphere: every name of the role
    // a bit smaller (never under MIN_NAME_SCALE), all inside the largest sphere
    let squeezed = paint::group_fit(["client_1", "server_client", "client_12"], size::CLIENT);
    assert!(paint::fit_radius("server_client", size::CLIENT) > size::CLIENT.max_r);
    assert_eq!(squeezed.r, size::CLIENT.max_r);
    assert!(squeezed.font < size::CLIENT.font && squeezed.font >= paint::MIN_NAME_SCALE * size::CLIENT.font - 1e-3);
    for n in ["client_1", "server_client", "client_12"] {
        assert!(squeezed.inside(n), "{n}");
    }
    assert!(!paint::group_fit(["client_1", NAMES[0]], size::CLIENT).inside(NAMES[0]));
    let mixed = paint::group_fit(["r1", "router_1", NAMES[0]], size::ROUTER);
    assert!((mixed.font - size::ROUTER.font).abs() < 1e-3 && paint::name_fits("router_1", mixed.font, mixed.r));
}

#[test]
fn names_inside_spheres_stay_inside_and_side_labels_beside() {
    for dark in [true, false] {
        headless(dark, |ui| {
            let p = ui.painter();
            let s = SphereStyle::for_theme(dark);
            let sz = paint::size::CLIENT;
            for zoom in [0.6f32, 0.8, 1.0, 1.4, 2.0] {
                for n in NAMES {
                    let r = paint::fit_radius(n, sz).min(sz.max_r) * zoom;
                    let center = pos2(400.0, 300.0);
                    let font = sz.font * zoom;
                    let what = format!("{n} zoom {zoom} dark {dark}");
                    let place = if paint::name_fits(n, font, r) {
                        LabelPlace::Inside { caption_right: false }
                    } else {
                        let size = paint::side_label_size(n, "", font);
                        LabelPlace::Side {
                            pill: Rect::from_min_size(center + vec2(r + 7.0 * zoom, -size.y / 2.0), size),
                            caption_right: false,
                        }
                    };
                    let mut node = SphereNode::new(Color32::from_rgb(0x25, 0x63, 0xEB), nerl_theme::icons::CPU, n, SUB, zoom, place);
                    node.name_font = font;
                    let lay = paint::sphere_layout(p, center, r, &s, &node);
                    match place {
                        LabelPlace::Inside { .. } => {
                            let (pos, g) = lay.title.as_ref().expect(&what);
                            assert_eq!(g.text(), n, "{what}: the whole name, never elided inside");
                            // the ink band of the name inside NAME_INNER · r
                            let ink = Rect::from_min_max(*pos + vec2(0.0, g.size().y * 0.18), *pos + vec2(g.size().x, g.size().y * 0.82));
                            for c in [ink.left_top(), ink.right_top(), ink.left_bottom(), ink.right_bottom()] {
                                assert!((c - center).length() <= paint::NAME_INNER * r + 0.5, "{what}: {c:?} leaves the sphere core");
                            }
                            assert!(lay.core >= (ink.right_top() - center).length() - 0.5, "{what}: the dense backing covers the name");
                            assert!(lay.pill.is_none());
                        }
                        LabelPlace::Side { pill, .. } => {
                            assert!(lay.title.is_none(), "{what}: the glyph inside");
                            let sp = lay.pill.as_ref().expect(&what);
                            let tr = Rect::from_min_size(sp.name.0, sp.name.1.size());
                            assert!(pill.expand(0.5).contains_rect(tr), "{what}: name {tr:?} outside its side label {pill:?}");
                            assert!(sp.name.1.text().ends_with(&n[n.len() - 3..]), "{what}: the index survives: {}", sp.name.1.text());
                            // never over the sphere
                            let near = pos2(center.x.clamp(pill.min.x, pill.max.x), center.y.clamp(pill.min.y, pill.max.y));
                            assert!((near - center).length() >= r, "{what}: side label over the sphere");
                        }
                        LabelPlace::Hidden => unreachable!(),
                    }
                    // the kind line below, clear of the sphere
                    if let Some((pos, _)) = &lay.subtitle {
                        assert!(pos.y >= center.y + r, "{what}: kind line over the sphere");
                        assert!(lay.plate.is_positive());
                    }
                }
            }
            // short names: nothing is elided or hidden
            let mut n = SphereNode::new(Color32::GRAY, "", "router_1", ":8086 · Router", 1.0, LabelPlace::Inside { caption_right: false });
            n.name_font = paint::size::ROUTER.font;
            let r = paint::fit_radius("router_1", paint::size::ROUTER);
            assert!(!paint::sphere_layout(p, pos2(0.0, 0.0), r, &s, &n).truncated);
        });
    }
}

#[test]
fn side_labels_take_the_free_side_and_avoid_everything() {
    let c = pos2(300.0, 300.0);
    let r = 30.0;
    let size = vec2(160.0, 24.0);
    let own = paint::LabelObstacles { circles: vec![(c, r)], ..Default::default() };
    // nothing around: right of the sphere, centred on it
    let p = paint::place_side_label(c, r, size, 7.0, None, &own, None);
    assert_eq!(p.min.x, c.x + r + 7.0);
    assert!((p.center().y - c.y).abs() < 1e-3);
    // a neighbour on the right: the left side
    let mut obs = own.clone();
    obs.circles.push((pos2(c.x + 110.0, c.y), 28.0));
    let p = paint::place_side_label(c, r, size, 7.0, None, &obs, None);
    assert!(p.max.x <= c.x - r, "{p:?}");
    assert_eq!(paint::label_collision(p, &obs, None), 0.0);
    // a tube through the left too, and a label above: a free diagonal or below
    obs.paths.push(vec![pos2(0.0, c.y + 4.0), pos2(c.x - r, c.y + 4.0)]);
    obs.rects.push(Rect::from_min_size(pos2(c.x - 100.0, c.y - r - 40.0), vec2(200.0, 32.0)));
    let p = paint::place_side_label(c, r, size, 7.0, Some(c.y + r + 22.0), &obs, None);
    let others = paint::LabelObstacles { circles: obs.circles[1..].to_vec(), ..obs.clone() };
    assert_eq!(paint::label_collision(p, &others, None), 0.0, "{p:?}");
    // bounds keep it on the canvas
    let b = Rect::from_min_max(pos2(0.0, 0.0), pos2(c.x + r + 40.0, 1000.0));
    let p = paint::place_side_label(c, r, size, 7.0, None, &own, Some(b));
    assert!(b.contains_rect(p), "{p:?}");
    // every candidate keeps clear of its own sphere
    for cand in paint::side_label_candidates(c, r, size, 7.0, Some(c.y + r + 22.0)) {
        let near = pos2(c.x.clamp(cand.min.x, cand.max.x), c.y.clamp(cand.min.y, cand.max.y));
        assert!((near - c).length() >= r + 4.0, "{cand:?}");
    }
}

#[test]
fn side_label_size_follows_the_text_and_caps_long_names() {
    let f = 12.0;
    let a = paint::side_label_size("router_1", "", f);
    let b = paint::side_label_size("router_12", "", f);
    assert!(b.x > a.x && a.y == b.y);
    assert!(paint::side_label_size("x", "torch", f).x > paint::side_label_size("x", "", f).x);
    let long = paint::side_label_size(&"very_long_name_".repeat(8), "", f);
    assert!(long.x <= 21.0 * f + 1e-3, "capped: {}", long.x);
    // pure elision for the SVG export keeps the index
    let e = nerl_theme::text::elide_middle(NAMES[0], f, true, 120.0);
    assert!(e.ends_with("_17") && e.contains('\u{2026}') && nerl_theme::text::text_width(&e, f, true) <= 120.0, "{e}");
    assert_eq!(nerl_theme::text::elide_middle("router_1", f, true, 200.0), "router_1");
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

#[test]
fn pure_text_width_matches_the_laid_out_width() {
    headless(true, |ui| {
        let p = ui.painter();
        for (text, size, semi) in [
            ("mainServer", 12.5f32, true),
            ("router_1", 11.5, true),
            ("experiment_source_with_long_name_17", 11.5, true),
            ("client_αβγ", 11.5, true),
            ("s", 11.5, true),
            ("worker_12", 10.5, true),
            (":8086 · Router", 10.5, false),
        ] {
            let fam = if semi { nerl_theme::fonts::heading_family() } else { egui::FontFamily::Proportional };
            let g = p.layout_no_wrap(text.to_owned(), FontId::new(size, fam), Color32::WHITE);
            let est = nerl_theme::text::text_width(text, size, semi);
            let real = g.size().x;
            println!("{text:40} {size:5} est {est:7.2} real {real:7.2}");
            assert!(est >= real - 0.75 && est <= real * 1.04 + 0.75, "{text}: estimate {est} vs laid out {real}");
        }
    });
}

#[test]
fn side_labels_stay_inside_the_visible_canvas() {
    headless(false, |ui| {
        let clip = Rect::from_min_max(pos2(0.0, 0.0), pos2(600.0, 400.0));
        let p = ui.painter().with_clip_rect(clip);
        let s = SphereStyle::light();
        let font = 12.0;
        let name = "edge_client_raspberry_pi_rack_04";
        let size = paint::side_label_size(name, "", font);
        for c in [pos2(560.0, 200.0), pos2(30.0, 200.0), pos2(300.0, 390.0)] {
            let r = 30.0;
            // placed right of the sphere, past the right edge
            let pill = Rect::from_min_size(pos2(c.x + r + 7.0, c.y - size.y / 2.0), size);
            let mut n =
                SphereNode::new(Color32::GRAY, nerl_theme::icons::CPU, name, "", 1.0, LabelPlace::Side { pill, caption_right: false });
            n.name_font = font;
            let lay = paint::sphere_layout(&p, c, r, &s, &n);
            let sp = lay.pill.expect("a side label");
            assert!(clip.contains_rect(sp.rect), "{c:?}: {:?} leaves the canvas", sp.rect);
            if c.x > 500.0 {
                // flipped to the free left side, clear of its sphere
                assert!(sp.rect.max.x <= c.x - r, "{:?}", sp.rect);
            }
            let near = pos2(c.x.clamp(sp.rect.min.x, sp.rect.max.x), c.y.clamp(sp.rect.min.y, sp.rect.max.y));
            assert!((near - c).length() >= r, "{c:?}: side label over its own sphere");
        }
    });
}

/// Zoomed out (45 %), a long name near both edges of a narrow canvas: the
/// side label (at the smallest side-label font, so larger than its place)
/// never covers its own sphere and never leaves the canvas; it goes above or
/// below, or narrows with its name elided (index kept), or gives way to the
/// tooltip.
#[test]
fn zoomed_out_side_labels_never_cover_their_own_sphere() {
    headless(true, |ui| {
        let s = SphereStyle::dark();
        let zoom = 0.45;
        let name = "experiment_source_with_long_name_17";
        let font = paint::size::SOURCE.font;
        for (clip_w, clip_h, cx) in [(260.0f32, 400.0f32, 40.0f32), (260.0, 400.0, 220.0), (200.0, 90.0, 100.0), (900.0, 300.0, 20.0)] {
            let clip = Rect::from_min_max(pos2(0.0, 0.0), pos2(clip_w, clip_h));
            let p = ui.painter().with_clip_rect(clip);
            let c = pos2(cx, clip_h / 2.0);
            let r = paint::size::SOURCE.max_r * zoom;
            for slot in 0..8 {
                let place = paint::SidePlace { rect: Rect::NOTHING, slot };
                let (pill, _) = place.on_screen(c, r, name, "", font, zoom, 1.0, Some(c.y + r + 20.0));
                let mut n = SphereNode::new(
                    Color32::GRAY,
                    nerl_theme::icons::BROADCAST,
                    name,
                    ":8087 · Source",
                    zoom,
                    LabelPlace::Side { pill, caption_right: false },
                );
                n.name_font = font * zoom;
                let lay = paint::sphere_layout(&p, c, r, &s, &n);
                let what = format!("clip {clip_w}x{clip_h} sphere at {cx} slot {slot}");
                match lay.pill {
                    Some(sp) => {
                        assert!(clip.expand(0.5).contains_rect(sp.rect), "{what}: {:?} leaves the canvas", sp.rect);
                        let near = pos2(c.x.clamp(sp.rect.min.x, sp.rect.max.x), c.y.clamp(sp.rect.min.y, sp.rect.max.y));
                        assert!((near - c).length() >= r, "{what}: {:?} covers its own sphere", sp.rect);
                        let tr = Rect::from_min_size(sp.name.0, sp.name.1.size());
                        assert!(sp.rect.expand(0.5).contains_rect(tr), "{what}: the name leaves its label");
                        if sp.name.1.text() != name {
                            assert!(sp.name.1.text().ends_with("_17") && lay.truncated, "{what}: elided, index kept: {}", sp.name.1.text());
                        }
                    }
                    None => assert!(lay.truncated, "{what}: no room: the tooltip carries the name"),
                }
            }
        }
    });
}
