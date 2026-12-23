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
