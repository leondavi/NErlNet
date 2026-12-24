//! The "Image tiles" group of a fusion collaboration (`docs/ImageTiles.md`):
//! image size, grid, overlap and the member of every tile, with a live
//! preview of the tiles over the image.

use crate::widgets::{form_grid, row_label};
use egui::{pos2, vec2, Color32, CornerRadius, FontId, Rect, RichText, Sense, Stroke, Ui};
use indexmap::IndexMap;
use nerl_model::collab::Collaboration;
use nerl_model::tiles::{self, TilesSpec};
use nerl_theme::palette;
use nerl_theme::widgets as tw;
use serde_json::Value;

/// Edit the `tiles` section of collaboration `c` (index `idx`).
pub fn editor(ui: &mut Ui, idx: usize, c: &mut Collaboration) {
    let mode = nerl_theme::ThemeMode::of_ui(ui);
    let col = nerl_theme::colors(mode);
    let present = c.sections.contains_key(tiles::KEY);
    let title = if present { "Image tiles  ·  set" } else { "Image tiles  ·  off" };
    egui::CollapsingHeader::new(RichText::new(title).strong()).id_salt(("tiles", idx)).default_open(present).show(ui, |ui| {
        ui.horizontal_wrapped(|ui| {
            ui.add(
                egui::Label::new(
                    RichText::new("Cut every image into a grid of tiles: each member learns from one tile, the fuser fuses their predictions.")
                        .small()
                        .color(col.text_weak),
                )
                .wrap(),
            );
            tw::help(ui, "Each member worker sees only its own tile of every image (for example the top-left quarter). A fuser worker combines the members' predictions into one answer. Overlap shares a border of pixels between neighbouring tiles.", "Image-Tiles-and-Fusion");
        });
        if !present {
            if ui.button("\u{E3D4} Use image tiles").on_hover_text("Adds a tiles section (1x28x28 image, one tile per member)").clicked() {
                let n = c.roles.members.as_ref().map(Vec::len).unwrap_or(0).max(1) as u32;
                let (r, k) = grid_for(n);
                let sec = IndexMap::from([
                    ("image".to_string(), Value::from("1x28x28")),
                    ("grid".to_string(), Value::from(format!("{r}x{k}"))),
                    ("overlap".to_string(), Value::from(0)),
                ]);
                c.sections.insert(tiles::KEY.into(), sec);
            }
            return;
        }
        let members = c.roles.members.clone().unwrap_or_default();
        let sec = c.sections.entry(tiles::KEY.to_string()).or_default();
        form_grid(ui, ("tiles-grid", idx), |ui| {
            row_label(ui, "Image (C×H×W)", "Size of one sample's image: the first C·H·W values of every row (JSON key image)");
            text_dims(ui, sec, "image", "1x28x28");
            ui.end_row();
            row_label(ui, "Grid (rows×cols)", "Number of tile rows and columns (JSON key grid)");
            text_dims(ui, sec, "grid", "2x2");
            ui.end_row();
            row_label(ui, "Overlap (pixels)", "Pixels shared by neighbouring tiles (JSON key overlap)");
            let mut t = sec.get("overlap").map(scalar).unwrap_or_default();
            if ui.add(egui::TextEdit::singleline(&mut t).hint_text("0 (default)")).changed() {
                match t.trim().parse::<u64>() {
                    Ok(v) => {
                        sec.insert("overlap".into(), Value::from(v));
                    }
                    Err(_) if t.trim().is_empty() => {
                        sec.shift_remove("overlap");
                    }
                    Err(_) => {
                        sec.insert("overlap".into(), Value::from(t.trim()));
                    }
                }
            }
            ui.end_row();
        });
        // assignment: member i takes tile i unless set
        let spec_now = tiles::parse(&Value::Object(sec.iter().map(|(k, v)| (k.clone(), v.clone())).collect()), &members, &c.name);
        let num = tile_count(sec);
        let custom = sec.contains_key("assignment");
        let mut use_custom = custom;
        if ui
            .checkbox(&mut use_custom, "Choose the tile of every member")
            .on_hover_text("Off: member i takes tile i (JSON key assignment)")
            .changed()
        {
            if use_custom {
                let a: serde_json::Map<String, Value> =
                    members.iter().enumerate().map(|(i, m)| (m.clone(), Value::from(i.min(num.saturating_sub(1))))).collect();
                sec.insert("assignment".into(), Value::Object(a));
            } else {
                sec.shift_remove("assignment");
            }
        }
        if use_custom {
            let mut a = sec.get("assignment").and_then(Value::as_object).cloned().unwrap_or_default();
            let mut changed = false;
            form_grid(ui, ("tiles-assign", idx), |ui| {
                for m in &members {
                    row_label(ui, m, "");
                    let cur = a.get(m).and_then(Value::as_u64).map(|v| v as usize);
                    let shown = cur.map(|t| format!("tile {t}")).unwrap_or_else(|| "— choose —".into());
                    egui::ComboBox::from_id_salt(("tile-of", idx, m)).selected_text(shown).truncate().show_ui(ui, |ui| {
                        for t in 0..num {
                            if ui.selectable_label(cur == Some(t), format!("tile {t}")).clicked() {
                                a.insert(m.clone(), Value::from(t));
                                changed = true;
                            }
                        }
                    });
                    ui.end_row();
                }
            });
            if changed {
                sec.insert("assignment".into(), Value::Object(a));
            }
        }
        match &spec_now {
            Ok(spec) => {
                let (th, tw) = spec.tile();
                ui.label(
                    RichText::new(format!(
                        "{} tiles of {}×{} px · member models take input_tensor_shape [batch, {}, {th}, {tw}]",
                        spec.rects.len(),
                        th,
                        tw,
                        spec.image[0]
                    ))
                    .small()
                    .color(col.text_weak),
                );
                preview(ui, spec);
            }
            Err(e) => {
                ui.add(egui::Label::new(RichText::new(format!("\u{E4F8} {e}")).small().color(palette::ink(mode, palette::ERROR))).wrap());
            }
        }
        if ui.small_button("Remove image tiles").on_hover_text("Removes the tiles section: members receive whole images").clicked() {
            c.sections.shift_remove(tiles::KEY);
        }
    });
}

/// A grid of at least `n` tiles, as square as possible (rows ≤ cols).
pub fn grid_for(n: u32) -> (u32, u32) {
    let r = (n as f64).sqrt().floor().max(1.0) as u32;
    let r = (1..=r).rev().find(|r| n.is_multiple_of(*r)).unwrap_or(1);
    (r, n / r)
}

fn scalar(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        other => other.to_string(),
    }
}

fn tile_count(sec: &IndexMap<String, Value>) -> usize {
    let g = sec.get("grid").map(tiles::dims_text).and_then(|t| tiles::parse_dims_text(&t)).unwrap_or_default();
    match g.as_slice() {
        [r, c] => (*r as usize) * (*c as usize),
        _ => 0,
    }
}

/// `image` / `grid` as text; written back as a string ("1x16x16").
fn text_dims(ui: &mut Ui, sec: &mut IndexMap<String, Value>, key: &str, hint: &str) {
    let mut t = sec.get(key).map(tiles::dims_text).unwrap_or_default();
    let ok = t.trim().is_empty() || tiles::parse_dims_text(&t).is_some();
    let w = ui.spacing().text_edit_width;
    if crate::widgets::text_field(ui, &mut t, w, ok, hint).changed() {
        if t.trim().is_empty() {
            sec.shift_remove(key);
        } else {
            sec.insert(key.into(), Value::from(t.trim().to_string()));
        }
    }
}

/// The image with its tiles: overlaps shade darker, every tile names its
/// member(s), tiles without a member are amber.
fn preview(ui: &mut Ui, spec: &TilesSpec) {
    let mode = nerl_theme::ThemeMode::of_ui(ui);
    let c = nerl_theme::colors(mode);
    let [_ch, h, w] = spec.image;
    let max = vec2(ui.available_width().min(260.0), 200.0);
    let scale = (max.x / w as f32).min(max.y / h as f32);
    let size = vec2(w as f32 * scale, h as f32 * scale);
    let (rect, _) = ui.allocate_exact_size(size + vec2(0.0, 2.0), Sense::hover());
    let img = Rect::from_min_size(rect.min, size);
    let p = ui.painter_at(rect.expand(2.0));
    p.rect(img, CornerRadius::same(4), c.raised, Stroke::new(1.0, c.border), egui::StrokeKind::Inside);
    let tile_col = palette::role::FED_CLIENT;
    for (i, r) in spec.rects.iter().enumerate() {
        let tr = Rect::from_min_size(
            pos2(img.min.x + r.x0 as f32 * scale, img.min.y + r.y0 as f32 * scale),
            vec2(r.w as f32 * scale, r.h as f32 * scale),
        );
        let members = spec.members_of_tile(i);
        let colr = if members.is_empty() { palette::WARNING } else { tile_col };
        p.rect(
            tr.shrink(1.0),
            CornerRadius::same(3),
            palette::alpha(colr, 36),
            Stroke::new(1.2, palette::alpha(colr, 200)),
            egui::StrokeKind::Inside,
        );
        let label = if members.is_empty() { format!("{i}: no member") } else { format!("{i}: {}", members.join(", ")) };
        let ink = palette::ink(mode, colr);
        let fitted = nerl_theme::text::fit_galley(&p, &label, FontId::proportional(10.5), ink, (tr.width() - 6.0).max(10.0));
        p.galley(tr.center() - fitted.size() / 2.0, fitted.galley, Color32::PLACEHOLDER);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The tiles group (fields, member tiles, preview) fits a 312-point inspector.
    #[test]
    fn the_tiles_group_fits_the_inspector() {
        let path =
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/tiles_fusion_synthetic/dc_tiles_fusion_s1_w5.json");
        let (dc, _) = nerl_model::DistributedConfig::from_json_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        let mut c = dc.collaborations[0].clone();
        // choose the tile of every member too
        if let Some(sec) = c.sections.get_mut(tiles::KEY) {
            sec.insert("assignment".into(), serde_json::json!({"tile_0": 0, "tile_1": 1, "tile_2": 2, "tile_3": 3}));
        }
        let w = nerl_theme::text::headless_frames(true, egui::vec2(1100.0, 1400.0), 4, |ui| {
            let mut out = 0.0;
            ui.allocate_ui(egui::vec2(312.0, 1400.0), |ui| {
                ui.set_max_width(312.0);
                crate::views::cluster::fit_forms_to_width(ui);
                let left = ui.max_rect().left();
                egui::CollapsingHeader::new("x").default_open(true).show(ui, |ui| editor(ui, 0, &mut c));
                out = ui.min_rect().right() - left;
            });
            out
        });
        assert!(w <= 312.5, "the tiles group is {w} wide");
        assert!(c.tiles_spec().unwrap().is_ok());
    }

    #[test]
    fn grids_for_member_counts() {
        assert_eq!(grid_for(4), (2, 2));
        assert_eq!(grid_for(3), (1, 3));
        assert_eq!(grid_for(6), (2, 3));
        assert_eq!(grid_for(9), (3, 3));
        assert_eq!(grid_for(1), (1, 1));
    }
}
