//! Rules the two apps must keep (from the UI audit of release 1.7.2):
//! layout (cards inside their columns, focus rings), colour (contrast, one
//! red), and wording (no raw JSON keys as labels, real plurals). The source
//! scans read the sources of NerlDesigner, NerlWorld and this crate.

use egui::{vec2, Color32};
use nerl_theme::palette::{self, contrast, ink, on_accent, role, ThemeMode};
use nerl_theme::{colors, widgets};
use std::path::{Path, PathBuf};

// ----- helpers --------------------------------------------------------------

fn sources() -> Vec<(PathBuf, String)> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut out = Vec::new();
    for dir in ["nerl_designer/src", "nerl_world/src", "nerl_theme/src"] {
        walk(&root.join(dir), &mut out);
    }
    assert!(out.len() > 40, "sources not found under {}", root.display());
    out
}

fn walk(dir: &Path, out: &mut Vec<(PathBuf, String)>) {
    for e in std::fs::read_dir(dir).unwrap().flatten() {
        let p = e.path();
        if p.is_dir() {
            walk(&p, out);
        } else if p.extension().is_some_and(|x| x == "rs") {
            out.push((p.clone(), std::fs::read_to_string(&p).unwrap()));
        }
    }
}

fn name(p: &Path) -> String {
    let s = p.display().to_string();
    s.split("src_rs/").last().unwrap_or(&s).replace("../", "")
}

/// Code lines only: `//` comments and `#[cfg(test)]` modules removed.
fn code_lines(text: &str) -> Vec<(usize, String)> {
    let body = text.split("#[cfg(test)]").next().unwrap_or(text);
    body.lines().enumerate().map(|(i, l)| (i + 1, l.split("//").next().unwrap_or("").to_string())).collect()
}

/// Every `0xRR, 0xGG, 0xBB` triple in a line.
fn hex_triples(l: &str) -> Vec<(u8, u8, u8)> {
    let parts: Vec<&str> = l.split("0x").collect();
    let byte = |s: &str| -> Option<u8> {
        let h: String = s.chars().take(2).collect();
        (h.len() == 2).then(|| u8::from_str_radix(&h, 16).ok()).flatten()
    };
    let sep = |s: &str| s.get(2..).is_some_and(|t| t.trim_start().starts_with(',') && t.trim_start()[1..].trim().is_empty());
    let mut out = Vec::new();
    for k in 1..parts.len().saturating_sub(2) {
        if let (Some(r), Some(g), Some(b)) = (byte(parts[k]), byte(parts[k + 1]), byte(parts[k + 2])) {
            if sep(parts[k]) && sep(parts[k + 1]) {
                out.push((r, g, b));
            }
        }
    }
    out
}

/// String literals passed straight to `ui.label(` or `RichText::new(`.
fn label_literals(l: &str) -> Vec<String> {
    let mut out = Vec::new();
    for pat in ["ui.label(\"", "RichText::new(\""] {
        let mut rest = l;
        while let Some(i) = rest.find(pat) {
            let after = &rest[i + pat.len()..];
            if let Some(j) = after.find('"') {
                if after[j + 1..].starts_with(')') {
                    out.push(after[..j].to_string());
                }
                rest = &after[j..];
            } else {
                break;
            }
        }
    }
    out
}

/// `camelCase` with no spaces: a JSON key.
fn is_json_key(s: &str) -> bool {
    let mut chars = s.chars();
    chars.next().is_some_and(|c| c.is_ascii_lowercase())
        && s.chars().all(|c| c.is_ascii_alphanumeric())
        && s.chars().any(|c| c.is_ascii_uppercase())
}

// ----- A-01: cards stay inside their columns --------------------------------

#[test]
fn cards_in_columns_stay_inside_their_column() {
    for width in [520.0f32, 760.0, 1100.0] {
        let (cols, cards) = nerl_theme::text::headless_frames(true, vec2(width + 40.0, 800.0), 4, |ui| {
            ui.set_max_width(width);
            let mut col_rects = Vec::new();
            let mut card_rects = Vec::new();
            ui.columns(2, |c| {
                for (i, col) in c.iter_mut().enumerate() {
                    col_rects.push(col.max_rect());
                    let before = col.cursor().min;
                    widgets::card_full(col, Some("Card"), |ui| {
                        // a widget that wants all the room there is, and a bit more text
                        let w = ui.available_width();
                        ui.allocate_exact_size(vec2(w, 20.0), egui::Sense::hover());
                        ui.label(format!("column {i}"));
                    });
                    card_rects.push(egui::Rect::from_min_max(before, col.min_rect().max));
                }
            });
            (col_rects, card_rects)
        });
        for (c, k) in cols.iter().zip(&cards) {
            assert!(k.max.x <= c.max.x + 0.5, "width {width}: card {k:?} runs past its column {c:?}");
        }
    }
}

// ----- A-03: contrast -------------------------------------------------------

/// Card surface of each theme (glass over the background, as painted).
fn card(mode: ThemeMode) -> Color32 {
    match mode {
        ThemeMode::Dark => palette::DARK_CARD,
        ThemeMode::Light => Color32::WHITE,
    }
}

#[test]
fn source_scanners_work() {
    assert_eq!(hex_triples("Color32::from_rgb(0xEC, 0x46, 0x47)"), vec![(0xEC, 0x46, 0x47)]);
    assert_eq!(hex_triples("[0xa9, 0x05, 0x33],"), vec![(0xA9, 0x05, 0x33)]);
    assert!(other_red(0xEC, 0x46, 0x47) && other_red(0xFF, 0x33, 0x66) && other_red(0xE0, 0x3A, 0x3A));
    assert!(!other_red(0xE2, 0x4D, 0x8B) && !other_red(0xF4, 0x72, 0xB6));
    assert!(!other_red(0xA9, 0x05, 0x33) && !other_red(0xF5, 0x9E, 0x0B) && !other_red(0x8B, 0x5C, 0xF6));
    assert_eq!(label_literals(r#"ui.label("csvFilePath"); RichText::new("ok text")"#), vec!["csvFilePath", "ok text"]);
    assert!(is_json_key("numOfFeatures") && !is_json_key("Batch size") && !is_json_key("batch"));
}

#[test]
fn faint_text_meets_wcag_aa_on_backgrounds_and_cards() {
    for mode in [ThemeMode::Dark, ThemeMode::Light] {
        let c = colors(mode);
        for (what, bg) in [("background", c.bg), ("card", card(mode)), ("panel", c.panel)] {
            for (tname, t) in [("text", c.text), ("text_weak", c.text_weak), ("text_faint", c.text_faint), ("accent_ink", c.accent_ink)] {
                let r = contrast(t, bg);
                assert!(r >= 4.5, "{mode:?}: {tname} on {what} is {r:.2}:1");
            }
        }
    }
}

#[test]
fn accent_colours_as_text_reach_4_5_in_both_themes() {
    let accents = [
        palette::CRIMSON,
        palette::CYAN,
        palette::VIOLET,
        palette::AMBER,
        palette::SUCCESS,
        palette::WARNING,
        palette::ERROR,
        palette::INFO,
        role::ROUTER,
        role::CLIENT,
        role::WORKER,
        role::DEVICE,
        role::API_SERVER,
        role::FED_SERVER,
        role::FED_CLIENT,
        role::AGGREGATOR,
    ];
    for mode in [ThemeMode::Dark, ThemeMode::Light] {
        for a in accents {
            let i = ink(mode, a);
            let r = contrast(i, card(mode));
            assert!(r >= 4.5, "{mode:?}: ink({a:?}) = {i:?} is {r:.2}:1 on cards");
        }
    }
}

#[test]
fn labels_on_solid_fills_are_readable() {
    for fill in [palette::CRIMSON, palette::WARNING, palette::ERROR, palette::SUCCESS, palette::INFO, palette::AMBER] {
        let r = contrast(on_accent(fill), fill);
        assert!(r >= 4.5, "label on {fill:?} is {r:.2}:1");
    }
}

// ----- A-04: one red ----------------------------------------------------------

/// Files still being redesigned (spheres); they join the rule once that work lands.
const RED_EXEMPT: &[&str] = &[];

fn hsv(r: u8, g: u8, b: u8) -> (f32, f32, f32) {
    let (r, g, b) = (r as f32 / 255.0, g as f32 / 255.0, b as f32 / 255.0);
    let max = r.max(g).max(b);
    let min = r.min(g).min(b);
    let d = max - min;
    let h = if d == 0.0 {
        0.0
    } else if max == r {
        60.0 * (((g - b) / d) % 6.0)
    } else if max == g {
        60.0 * ((b - r) / d + 2.0)
    } else {
        60.0 * ((r - g) / d + 4.0)
    };
    let h = if h < 0.0 { h + 360.0 } else { h };
    (h, if max == 0.0 { 0.0 } else { d / max }, max)
}

/// A saturated red that is not the brand crimson or its dark-mode tint.
fn other_red(r: u8, g: u8, b: u8) -> bool {
    let (h, s, v) = hsv(r, g, b);
    // reds: hue above 338° (the crimson is at 343°) or below 12°; pinks and magentas sit lower
    let red = !(12.0..=338.0).contains(&h) && s > 0.55 && v > 0.35;
    red && (r, g, b) != (0xA9, 0x05, 0x33) && (r, g, b) != (0xCB, 0x69, 0x85)
}

#[test]
fn glow_red_is_never_text_and_crimson_is_the_only_red() {
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        if n.ends_with("palette.rs") || RED_EXEMPT.iter().any(|e| n.ends_with(e)) {
            continue;
        }
        for (i, l) in code_lines(&text) {
            if l.contains(".color(") && (l.contains("CRIMSON_GLOW") || l.contains(".glow)")) {
                bad.push(format!("{n}:{i}: glow red used as text: {}", l.trim()));
            }
            for (r, g, b) in hex_triples(&l) {
                if other_red(r, g, b) {
                    bad.push(format!("{n}:{i}: a red other than #A90533: {}", l.trim()));
                }
            }
        }
    }
    assert!(bad.is_empty(), "\n{}", bad.join("\n"));
}

// ----- A-06: focus rings ------------------------------------------------------

/// Click areas that are canvases or pointer-only surfaces (keyboard access
/// goes through their own controls), by file and a snippet of the line.
const FOCUS_EXEMPT: &[(&str, &str)] = &[
    ("canvas.rs", ""),
    ("network.rs", ""),
    ("dataset_map.rs", "allocate_exact_size(Vec2::new(avail, height)"),
    ("mapping.rs", "allocate_exact_size(Vec2::new(avail, height)"),
    ("mapping.rs", ".sense(Sense::click())"),
    ("toasts.rs", ""),
    ("palette_cmd.rs", ""),
    ("app.rs", "tw::badge(ui, &txt, col).interact"),
    ("led.rs", "ui.interact(rect, id, Sense::click())"),
];

#[test]
fn every_custom_clickable_draws_a_focus_ring() {
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        let lines = code_lines(&text);
        for (k, (i, l)) in lines.iter().enumerate() {
            if !l.contains("Sense::click()") || l.contains("fn ") {
                continue;
            }
            if FOCUS_EXEMPT.iter().any(|(f, snip)| n.ends_with(f) && l.contains(snip)) {
                continue;
            }
            let window: String = lines[k..(k + 20).min(lines.len())].iter().map(|(_, l)| l.as_str()).collect();
            let before: String = lines[k.saturating_sub(3)..k].iter().map(|(_, l)| l.as_str()).collect();
            if !(window.contains("focus_ring") || window.contains("has_focus") || before.contains("focus_ring")) {
                bad.push(format!("{n}:{i}: {}", l.trim()));
            }
        }
    }
    assert!(bad.is_empty(), "custom clickables without a focus ring (nerl_theme::widgets::focus_ring):\n{}", bad.join("\n"));
}

#[test]
fn focus_ring_paints_only_when_focused() {
    let shapes = |focus: bool| {
        nerl_theme::text::headless_frames(true, vec2(400.0, 300.0), 2, |ui| {
            let (_, resp) = ui.allocate_exact_size(vec2(80.0, 30.0), egui::Sense::click());
            if focus {
                resp.request_focus();
            }
            let before = ui.ctx().graphics(|g| g.get(ui.layer_id()).map(|l| l.next_idx().0).unwrap_or(0));
            widgets::focus_ring(ui, &resp, 8.0);
            ui.ctx().graphics(|g| g.get(ui.layer_id()).map(|l| l.next_idx().0).unwrap_or(0)) - before
        })
    };
    assert_eq!(shapes(false), 0);
    assert_eq!(shapes(true), 1);
}

// ----- A-07 / A-08: wording ---------------------------------------------------

#[test]
fn no_raw_json_keys_as_visible_labels() {
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        for (i, l) in code_lines(&text) {
            for lit in label_literals(&l).into_iter().filter(|s| is_json_key(s)) {
                bad.push(format!("{n}:{i}: \"{lit}\" (use nerl_model::labels)"));
            }
        }
    }
    assert!(bad.is_empty(), "\n{}", bad.join("\n"));
}

#[test]
fn counts_use_real_plurals() {
    // nouns only ("runs" and "hosts" are verbs as often as nouns)
    const WORDS: &[&str] = &["errors", "warnings", "notes", "workers", "devices", "files", "clients", "layers"];
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        for (i, l) in code_lines(&text) {
            let hit = WORDS.iter().any(|w| {
                l.match_indices(&format!("}} {w}")).any(|(k, _)| {
                    let end = k + 2 + w.len();
                    !l[end..].starts_with(|c: char| c.is_ascii_alphanumeric())
                })
            });
            if l.contains("format!") && hit {
                bad.push(format!("{n}:{i}: {} (use nerl_theme::text::plural)", l.trim()));
            }
        }
    }
    assert!(bad.is_empty(), "\n{}", bad.join("\n"));
}

#[test]
fn no_parenthesised_plurals_in_messages() {
    // "3 run(s)" reads as unfinished: nerl_theme::text::plural says "3 runs" / "1 run"
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        for (i, l) in code_lines(&text) {
            // inside a string literal: an odd number of quotes before it
            let hit = l
                .match_indices("(s)")
                .any(|(k, _)| k > 0 && l.as_bytes()[k - 1].is_ascii_alphabetic() && l[..k].matches('"').count() % 2 == 1);
            if hit {
                bad.push(format!("{n}:{i}: {} (use nerl_theme::text::plural)", l.trim()));
            }
        }
    }
    assert!(bad.is_empty(), "\n{}", bad.join("\n"));
}

// ----- A-11: page backgrounds stay on the page ---------------------------------

#[test]
fn vignettes_are_clipped_to_their_page() {
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        for (i, l) in code_lines(&text) {
            if l.contains("paint::vignette(") && !l.contains("with_clip_rect") && !n.ends_with("paint.rs") {
                bad.push(format!("{n}:{i}: {}", l.trim()));
            }
        }
    }
    assert!(bad.is_empty(), "vignettes painted without a clip rect wash over panels above them:\n{}", bad.join("\n"));
}

// ----- LEDs: room for the glow ------------------------------------------------

/// A NerlWorld LED is painted through `led::led_slot` / `led_button` (they
/// allocate the whole glow) or at a position whose room is tested
/// (step bar, sidebar, the map's device header): a bare `paint_led` in a
/// small allocation had its glow cut by the clip of the row or scroll area.
#[test]
fn leds_are_painted_with_room_for_their_glow() {
    let mut bad = Vec::new();
    for (p, text) in sources() {
        let n = name(&p);
        if !n.contains("nerl_world") || n.ends_with("led.rs") {
            continue;
        }
        let lines = code_lines(&text);
        for (k, (i, l)) in lines.iter().enumerate() {
            // the call with its arguments (cargo fmt may break it over lines)
            let call: String = lines[k..(k + 4).min(lines.len())].iter().map(|(_, l)| l.as_str()).collect();
            if l.contains("paint_led(")
                && !l.contains("fn paint_led")
                && !(call.contains("STEP_LED_OFFSET") || call.contains("STEP_LED_INSET") || n.ends_with("views/network.rs"))
            {
                bad.push(format!("{n}:{i}: {} (use led::led_slot)", l.trim()));
            }
        }
    }
    assert!(bad.is_empty(), "\n{}", bad.join("\n"));
}

// ----- Logo depth: halo and shadow inside the logo's room ---------------------

#[test]
fn logo_halo_and_shadow_fit_their_room() {
    use nerl_theme::logo::{margin, paint_depth, LogoShape};
    for mode in [ThemeMode::Dark, ThemeMode::Light] {
        for (size, shape) in [
            (vec2(30.0, 30.0), LogoShape::Mark),
            (vec2(64.0, 64.0), LogoShape::Mark),
            (vec2(96.0, 86.0), LogoShape::Card),
            (vec2(132.0, 120.0), LogoShape::Stacked),
            (vec2(260.0, 235.0), LogoShape::Card),
        ] {
            let ctx = egui::Context::default();
            let input = || egui::RawInput {
                screen_rect: Some(egui::Rect::from_min_size(egui::Pos2::ZERO, vec2(800.0, 600.0))),
                ..Default::default()
            };
            let m = margin(size, shape);
            let room = egui::Rect::from_min_size(egui::pos2(100.0, 100.0), size + egui::Vec2::splat(2.0 * m));
            let logo = egui::Rect::from_center_size(room.center(), size);
            let mut out = ctx.run_ui(input(), |ui| paint_depth(ui.painter(), logo, room, shape, mode));
            out.textures_delta.clear(); // headless: never uploaded (egui asserts in debug builds)
            let painted = out.shapes.iter().fold(egui::Rect::NOTHING, |r, s| r.union(s.shape.visual_bounding_rect()));
            assert!(!out.shapes.is_empty(), "{mode:?} {size:?}: nothing painted");
            assert!(room.expand(0.6).contains_rect(painted), "{mode:?} {size:?} {shape:?}: paints {painted:?} outside its room {room:?}");
        }
    }
}

#[test]
fn help_buttons_stay_small_in_both_themes() {
    for dark in [true, false] {
        let w = nerl_theme::text::headless_frames(dark, vec2(600.0, 200.0), 2, |ui| {
            widgets::help(ui, "A plain explanation.", "Glossary").rect.width()
        });
        assert!(w > 4.0 && w <= 26.0, "help button is {w} wide");
    }
}

// ----- Checkboxes and radio buttons: visible in both themes --------------------

/// A checkbox's edge reaches 3:1 (WCAG non-text contrast) against the page,
/// the panels and the cards of both themes; the check mark is in the accent
/// ink, readable on the box; radio rings and button edges are visible on white.
#[test]
fn checkboxes_and_radio_rings_are_visible_in_both_themes() {
    use egui::widget_style::WidgetState;
    use nerl_theme::visuals::NerlCheckbox;
    let over = |fg: Color32, bg: Color32| palette::mix(bg, Color32::from_rgb(fg.r(), fg.g(), fg.b()), fg.a() as f32 / 255.0);
    for mode in [ThemeMode::Dark, ThemeMode::Light] {
        let c = colors(mode);
        let dark = mode.is_dark();
        for bg in [c.panel, card(mode), if dark { Color32::from_rgb(0x0B, 0x0B, 0x11) } else { Color32::from_rgb(0xFA, 0xFA, 0xFC) }] {
            for state in [WidgetState::Inactive, WidgetState::Hovered] {
                let (fill, edge, check) = NerlCheckbox::colors(dark, state);
                let boxc = over(fill, bg);
                assert!(
                    contrast(over(edge.color, bg), bg) >= 3.0,
                    "{mode:?} {state:?}: box edge {:.2}",
                    contrast(over(edge.color, bg), bg)
                );
                assert!(contrast(over(check.color, boxc), boxc) >= 3.0, "{mode:?} {state:?}: check mark");
                assert!(check.width >= 2.0 && edge.width >= 1.5);
            }
        }
        // the check mark is the accent (crimson ink), not the text colour
        assert_eq!(NerlCheckbox::colors(dark, WidgetState::Inactive).2.color, c.accent_ink);
    }
    // radio rings (and button edges) on white use the inactive edge
    let ctx = egui::Context::default();
    nerl_theme::apply(&ctx, ThemeMode::Light);
    let edge = ctx.style_of(egui::Theme::Light).visuals.widgets.inactive.bg_stroke.color;
    let white = Color32::WHITE;
    assert!(contrast(over(edge, white), white) >= 1.6, "light inactive edge {:.2}", contrast(over(edge, white), white));
}
