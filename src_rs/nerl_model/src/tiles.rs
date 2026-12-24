//! Image tiles of a fusion collaboration (`docs/ImageTiles.md`).
//!
//! Mirrors `src_erl/NerlnetApp/src/Bridge/Federated/nerlTiles.erl` and
//! `src_py/apiServer/tiles.py`: the same geometry, the same validation
//! rules and the same messages, checked against the shared golden vectors
//! `src_erl/NerlnetApp/test/data/tiles/geometry_golden.json`.
//!
//! ```json
//! "tiles": { "image": "1x16x16", "grid": "2x2", "overlap": 0, "assignment": { "tile_0": 0 } }
//! ```
//!
//! Every member learns from one tile (the source crops each batch it sends to
//! a member); the fuser combines the members' predictions of the same batch.

use crate::dc::DistributedConfig;
use indexmap::IndexMap;
use serde_json::Value;

/// The section's key in a collaboration.
pub const KEY: &str = "tiles";
/// Keys a `tiles` section may hold.
pub const KEYS: &[&str] = &["image", "grid", "overlap", "assignment"];

/// One tile: top row, left column, height, width (pixels).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TileRect {
    pub y0: u32,
    pub x0: u32,
    pub h: u32,
    pub w: u32,
}

/// A parsed, valid `tiles` section.
#[derive(Clone, Debug, PartialEq)]
pub struct TilesSpec {
    /// (C, H, W)
    pub image: [u32; 3],
    /// (rows, cols)
    pub grid: [u32; 2],
    pub overlap: u32,
    /// Row-major.
    pub rects: Vec<TileRect>,
    /// member -> tile index
    pub assignment: IndexMap<String, usize>,
}

impl TilesSpec {
    /// Tile height and width (all tiles have the same size).
    pub fn tile(&self) -> (u32, u32) {
        self.rects.first().map(|r| (r.h, r.w)).unwrap_or((0, 0))
    }

    /// Values of one tile (C x TH x TW).
    pub fn tile_size(&self) -> u64 {
        let (h, w) = self.tile();
        self.image[0] as u64 * h as u64 * w as u64
    }

    /// Values of one image (C x H x W).
    pub fn image_size(&self) -> u64 {
        self.image.iter().map(|&v| v as u64).product()
    }

    /// `input_tensor_shape` of a member model, without the batch: [C, TH, TW].
    pub fn member_input_shape(&self) -> [u32; 3] {
        let (h, w) = self.tile();
        [self.image[0], h, w]
    }

    pub fn rect_of(&self, member: &str) -> Option<TileRect> {
        self.assignment.get(member).and_then(|&i| self.rects.get(i).copied())
    }

    /// Members per tile index (several members may share a tile).
    pub fn members_of_tile(&self, tile: usize) -> Vec<&str> {
        self.assignment.iter().filter(|(_, &t)| t == tile).map(|(m, _)| m.as_str()).collect()
    }
}

fn ceil_div(a: u32, b: u32) -> u32 {
    a.div_ceil(b)
}

/// Start of tile `i` of `n` along a side of `size` pixels with tiles of
/// `tile` pixels: round half up of i * (size - tile) / (n - 1).
fn start(i: u32, n: u32, size: u32, tile: u32) -> u32 {
    if n == 1 {
        return 0;
    }
    (2 * i * (size - tile) + (n - 1)) / (2 * (n - 1))
}

/// Tiles of an image (C, H, W) cut by a grid (rows, cols), row-major.
pub fn geometry(image: [u32; 3], grid: [u32; 2], overlap: u32) -> Vec<TileRect> {
    let [_c, h, w] = image;
    let [rows, cols] = grid;
    if rows == 0 || cols == 0 {
        return Vec::new();
    }
    let th = h.min(ceil_div(h + (rows - 1) * overlap, rows));
    let tw = w.min(ceil_div(w + (cols - 1) * overlap, cols));
    let mut out = Vec::new();
    for r in 0..rows {
        for c in 0..cols {
            out.push(TileRect { y0: start(r, rows, h, th), x0: start(c, cols, w, tw), h: th, w: tw });
        }
    }
    out
}

fn show(v: &Value) -> String {
    // Python's repr of the value, as the messages of tiles.py print it
    match v {
        Value::String(s) => format!("'{s}'"),
        Value::Bool(true) => "True".into(),
        Value::Bool(false) => "False".into(),
        Value::Null => "None".into(),
        other => other.to_string(),
    }
}

fn non_neg_int(v: &Value, name: &str, field: &str) -> Result<u32, String> {
    let bad = || format!("collaboration {name}: {field} must be a non negative integer, got {}", show(v));
    match v {
        Value::Number(n) => n.as_u64().and_then(|x| u32::try_from(x).ok()).ok_or_else(bad),
        Value::String(s) if !s.trim().is_empty() && s.trim().chars().all(|c| c.is_ascii_digit()) => s.trim().parse().map_err(|_| bad()),
        _ => Err(bad()),
    }
}

fn pos_int(v: &Value, name: &str, field: &str) -> Result<u32, String> {
    let n = non_neg_int(v, name, field)?;
    if n == 0 {
        return Err(format!("collaboration {name}: {field} must hold positive integers, got {}", show(v)));
    }
    Ok(n)
}

fn dims(v: Option<&Value>, name: &str, field: &str) -> Result<Vec<u32>, String> {
    match v {
        None | Some(Value::Null) => Err(format!("collaboration {name}: {field} is missing")),
        Some(Value::String(s)) => {
            let parts: Vec<&str> = s.split(['x', 'X']).filter(|p| !p.is_empty()).collect();
            if parts.is_empty() {
                return Err(format!("collaboration {name}: {field} must be like 1x28x28, got {}", show(&Value::String(s.clone()))));
            }
            parts.iter().map(|p| pos_int(&Value::String(p.to_string()), name, field)).collect()
        }
        Some(Value::Array(a)) if !a.is_empty() => a.iter().map(|p| pos_int(p, name, field)).collect(),
        Some(other) => Err(format!("collaboration {name}: {field} must be a string like 1x28x28 or a list, got {}", show(other))),
    }
}

fn py_list(items: &[String]) -> String {
    format!("[{}]", items.iter().map(|s| format!("'{s}'")).collect::<Vec<_>>().join(", "))
}

fn py_dims(d: &[u32]) -> String {
    format!("[{}]", d.iter().map(u32::to_string).collect::<Vec<_>>().join(", "))
}

/// Parse and validate a `tiles` section for the given members (the rules
/// and messages of `tiles.parse` / `nerlTiles:parse/3`).
pub fn parse(tiles: &Value, members: &[String], name: &str) -> Result<TilesSpec, String> {
    let Some(o) = tiles.as_object() else {
        return Err(format!("collaboration {name}: tiles must be an object, got {}", show(tiles)));
    };
    let unknown: Vec<String> = o.keys().filter(|k| !KEYS.contains(&k.as_str())).cloned().collect();
    if !unknown.is_empty() {
        let expected: Vec<String> = KEYS.iter().map(|s| s.to_string()).collect();
        return Err(format!("collaboration {name}: unknown key(s) {} in tiles (expected {})", py_list(&unknown), py_list(&expected)));
    }
    let mut image = dims(o.get("image"), name, "tiles.image")?;
    if image.len() == 2 {
        image.insert(0, 1);
    } else if image.len() != 3 {
        return Err(format!("collaboration {name}: tiles.image must be CxHxW or HxW, got {}", py_dims(&image)));
    }
    let grid = dims(o.get("grid"), name, "tiles.grid")?;
    if grid.len() != 2 {
        return Err(format!("collaboration {name}: tiles.grid must be RowsxCols, got {}", py_dims(&grid)));
    }
    let overlap = match o.get("overlap") {
        None => 0,
        Some(v) => non_neg_int(v, name, "tiles.overlap")?,
    };
    let (h, w) = (image[1], image[2]);
    let (rows, cols) = (grid[0], grid[1]);
    if rows > h || cols > w {
        return Err(format!("collaboration {name}: tiles.grid {rows}x{cols} has more tiles than image pixels {h}x{w}"));
    }
    if overlap > 0 && rows == 1 && cols == 1 {
        return Err(format!("collaboration {name}: tiles.overlap needs more than one tile"));
    }
    let image = [image[0], h, w];
    let grid = [rows, cols];
    let rects = geometry(image, grid, overlap);
    let num = (rows * cols) as usize;
    let assignment = match o.get("assignment") {
        None | Some(Value::Null) => {
            if members.len() != num {
                return Err(format!(
                    "collaboration {name}: tiles.grid has {num} tiles but there are {} members; list one member per tile (member i takes tile i) or give tiles.assignment",
                    members.len()
                ));
            }
            members.iter().enumerate().map(|(i, m)| (m.clone(), i)).collect()
        }
        Some(Value::Object(a)) => {
            let mut out = IndexMap::new();
            for (m, idx) in a {
                let i = non_neg_int(idx, name, "tiles.assignment index")? as usize;
                if i >= num {
                    return Err(format!("collaboration {name}: tiles.assignment index {i} is out of range [0, {}]", num - 1));
                }
                out.insert(m.trim().to_string(), i);
            }
            let mut not_members: Vec<String> = out.keys().filter(|m| !members.contains(m)).cloned().collect();
            not_members.sort();
            if !not_members.is_empty() {
                return Err(format!(
                    "collaboration {name}: tiles.assignment names worker(s) {} that are not members",
                    py_list(&not_members)
                ));
            }
            let missing: Vec<String> = members.iter().filter(|m| !out.contains_key(*m)).cloned().collect();
            if !missing.is_empty() {
                return Err(format!("collaboration {name}: tiles.assignment has no tile for member(s) {}", py_list(&missing)));
            }
            out
        }
        Some(other) => {
            return Err(format!("collaboration {name}: tiles.assignment must be an object {{member: tile index}}, got {}", show(other)));
        }
    };
    Ok(TilesSpec { image, grid, overlap, rects, assignment })
}

/// `input_tensor_shape` of a train params value (`[50, 1, 8, 8]`, `"50x1x8x8"`, `"[50,1,8,8]"`).
pub fn shape_list(v: &Value) -> Option<Vec<u64>> {
    match v {
        Value::Array(a) => a.iter().map(|x| x.as_f64().map(|f| f as u64).or_else(|| x.as_str()?.trim().parse().ok())).collect(),
        Value::String(s) => {
            let t = s.trim().trim_start_matches('[').trim_end_matches(']');
            let parts: Vec<&str> = t.split([',', 'x']).map(str::trim).filter(|p| !p.is_empty()).collect();
            if parts.is_empty() {
                return None;
            }
            parts.iter().map(|p| p.parse::<f64>().ok().map(|f| f as u64)).collect()
        }
        _ => None,
    }
}

/// (collaboration, message)
pub type Finding = (String, String);

/// Errors and warnings of the `tiles` sections of a distributed config, as
/// (collaboration, message) pairs: the rules of `tiles.validate`.
pub fn validate(dc: &DistributedConfig) -> (Vec<Finding>, Vec<Finding>) {
    let mut errors = Vec::new();
    let mut warnings = Vec::new();
    for c in &dc.collaborations {
        let Some(t) = c.tiles() else { continue };
        let name = c.name.clone();
        if c.paradigm != "fusion" {
            errors.push((
                name.clone(),
                format!("collaboration {name}: tiles are supported by the fusion paradigm only (paradigm is {})", c.paradigm),
            ));
            continue;
        }
        let members = c.roles.members.clone().unwrap_or_default();
        let spec = match parse(&t, &members, &name) {
            Ok(s) => s,
            Err(e) => {
                errors.push((name.clone(), e));
                continue;
            }
        };
        let expected = spec.member_input_shape();
        let exp_text = expected.iter().map(u32::to_string).collect::<Vec<_>>();
        for m in &members {
            let Some(w) = dc.workers.iter().find(|w| &w.name == m) else { continue };
            let Some(shape) = w.model.train_params.get("input_tensor_shape").and_then(shape_list) else { continue };
            if shape.is_empty() {
                continue;
            }
            let per_sample: u64 = if shape.len() > 1 { shape[1..].iter().product() } else { 1 };
            let shown = format!("[{}]", shape.iter().map(u64::to_string).collect::<Vec<_>>().join(", "));
            if shape.len() == 4 && shape[1..] != [expected[0] as u64, expected[1] as u64, expected[2] as u64] {
                warnings.push((
                    name.clone(),
                    format!(
                        "collaboration {name}: member {m} has input_tensor_shape {shown} but its tile is {} (expected [batch, {}])",
                        exp_text.join("x"),
                        exp_text.join(", ")
                    ),
                ));
            } else if shape.len() != 4 && per_sample != spec.tile_size() {
                warnings.push((
                    name.clone(),
                    format!(
                        "collaboration {name}: member {m} takes {per_sample} values per sample (input_tensor_shape {shown}) but its tile has {} ({})",
                        spec.tile_size(),
                        exp_text.join("x")
                    ),
                ));
            }
        }
    }
    (errors, warnings)
}

/// Parse `"CxHxW"` / `"HxW"` / `"RxC"` text for an editor (None when invalid).
pub fn parse_dims_text(s: &str) -> Option<Vec<u32>> {
    let parts: Vec<&str> = s.split(['x', 'X']).map(str::trim).filter(|p| !p.is_empty()).collect();
    if parts.is_empty() {
        return None;
    }
    parts.iter().map(|p| p.parse::<u32>().ok().filter(|v| *v > 0)).collect()
}

/// `image` / `grid` written as `"1x16x16"` (lists are accepted on load).
pub fn dims_text(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        Value::Array(a) => a.iter().map(|x| x.to_string().trim_matches('"').to_string()).collect::<Vec<_>>().join("x"),
        Value::Null => String::new(),
        other => other.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn golden() -> Value {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../src_erl/NerlnetApp/test/data/tiles/geometry_golden.json");
        serde_json::from_str(&std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))).unwrap()
    }

    #[test]
    fn geometry_matches_the_shared_golden_vectors() {
        let g = golden();
        let cases = g["cases"].as_array().unwrap();
        assert!(cases.len() > 10);
        for case in cases {
            let d = |k: &str| case[k].as_array().unwrap().iter().map(|v| v.as_u64().unwrap() as u32).collect::<Vec<_>>();
            let (img, grid) = (d("image"), d("grid"));
            let overlap = case["overlap"].as_u64().unwrap() as u32;
            let rects: Vec<[u32; 4]> =
                geometry([img[0], img[1], img[2]], [grid[0], grid[1]], overlap).iter().map(|r| [r.y0, r.x0, r.h, r.w]).collect();
            let want: Vec<[u32; 4]> = case["rects"]
                .as_array()
                .unwrap()
                .iter()
                .map(|r| {
                    let r: Vec<u32> = r.as_array().unwrap().iter().map(|v| v.as_u64().unwrap() as u32).collect();
                    [r[0], r[1], r[2], r[3]]
                })
                .collect();
            assert_eq!(rects, want, "{case}");
        }
    }

    #[test]
    fn documented_examples() {
        // docs/ImageTiles.md: 28x28 in 3 rows -> 10x28 strips at 0, 9, 18; 16x16 2x2 overlap 2 -> 9x9 at 0 and 7
        let s = geometry([1, 28, 28], [3, 1], 0);
        assert_eq!(s.iter().map(|r| (r.y0, r.h, r.w)).collect::<Vec<_>>(), vec![(0, 10, 28), (9, 10, 28), (18, 10, 28)]);
        let o = geometry([1, 16, 16], [2, 2], 2);
        assert_eq!(o.iter().map(|r| (r.y0, r.x0, r.h)).collect::<Vec<_>>(), vec![(0, 0, 9), (0, 7, 9), (7, 0, 9), (7, 7, 9)]);
    }

    fn members(n: usize) -> Vec<String> {
        (0..n).map(|i| format!("tile_{i}")).collect()
    }

    #[test]
    fn parse_accepts_text_and_lists_and_defaults() {
        let s = parse(&json!({"image": "1x16x16", "grid": "2x2"}), &members(4), "q").unwrap();
        assert_eq!(s.tile(), (8, 8));
        assert_eq!(s.member_input_shape(), [1, 8, 8]);
        assert_eq!(s.assignment["tile_3"], 3);
        let l = parse(&json!({"image": [28, 28], "grid": [2, 2], "overlap": "1"}), &members(4), "q").unwrap();
        assert_eq!(l.image, [1, 28, 28]);
        assert_eq!(l.tile(), (15, 15));
        let shared =
            parse(&json!({"image": "1x8x8", "grid": "1x2", "assignment": {"tile_0": 0, "tile_1": 1, "tile_2": 1}}), &members(3), "q")
                .unwrap();
        assert_eq!(shared.members_of_tile(1), vec!["tile_1", "tile_2"]);
    }

    #[test]
    fn messages_match_the_python_validator() {
        let e = |t: Value, n: usize| parse(&t, &members(n), "q").unwrap_err();
        assert_eq!(
            e(json!({"image": "1x16x16", "grid": "2x2"}), 3),
            "collaboration q: tiles.grid has 4 tiles but there are 3 members; list one member per tile (member i takes tile i) or give tiles.assignment"
        );
        assert_eq!(e(json!({"image": "1x4x4", "grid": "8x8"}), 64), "collaboration q: tiles.grid 8x8 has more tiles than image pixels 4x4");
        assert_eq!(e(json!({"image": "1x4x4", "grid": "1x1", "overlap": 1}), 1), "collaboration q: tiles.overlap needs more than one tile");
        assert_eq!(
            e(json!({"image": "1x4x4", "grid": "2x2", "size": 3}), 4),
            "collaboration q: unknown key(s) ['size'] in tiles (expected ['image', 'grid', 'overlap', 'assignment'])"
        );
        assert_eq!(e(json!({"grid": "2x2"}), 4), "collaboration q: tiles.image is missing");
        assert_eq!(e(json!({"image": "1x0x4", "grid": "2x2"}), 4), "collaboration q: tiles.image must hold positive integers, got '0'");
        assert_eq!(
            e(json!({"image": "1x4x4", "grid": "1x2", "assignment": {"tile_0": 0, "tile_1": 2}}), 2),
            "collaboration q: tiles.assignment index 2 is out of range [0, 1]"
        );
        assert_eq!(
            e(json!({"image": "1x4x4", "grid": "1x2", "assignment": {"tile_0": 0, "x": 1}}), 2),
            "collaboration q: tiles.assignment names worker(s) ['x'] that are not members"
        );
        assert_eq!(
            e(json!({"image": "1x4x4", "grid": "1x2", "assignment": {"tile_0": 0}}), 2),
            "collaboration q: tiles.assignment has no tile for member(s) ['tile_1']"
        );
        assert_eq!(
            e(json!({"image": "1x4x4x4x4", "grid": "1x2"}), 2),
            "collaboration q: tiles.image must be CxHxW or HxW, got [1, 4, 4, 4, 4]"
        );
    }

    #[test]
    fn the_example_project_validates() {
        let path =
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/tiles_fusion_synthetic/dc_tiles_fusion_s1_w5.json");
        let (dc, _) = DistributedConfig::from_json_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        let (errors, warnings) = validate(&dc);
        assert!(errors.is_empty(), "{errors:?}");
        assert!(warnings.is_empty(), "{warnings:?}");
        let c = dc.collaborations.iter().find(|c| c.tiles().is_some()).unwrap();
        let spec = parse(&c.tiles().unwrap(), c.roles.members.as_deref().unwrap_or_default(), &c.name).unwrap();
        assert_eq!(spec.tile(), (8, 8));
    }

    #[test]
    fn shapes_from_lists_and_text() {
        assert_eq!(shape_list(&json!([50, 1, 8, 8])), Some(vec![50, 1, 8, 8]));
        assert_eq!(shape_list(&json!("[50,1,8,8]")), Some(vec![50, 1, 8, 8]));
        assert_eq!(shape_list(&json!("50x64")), Some(vec![50, 64]));
        assert_eq!(parse_dims_text("1x16x16"), Some(vec![1, 16, 16]));
        assert_eq!(parse_dims_text("2x0"), None);
        assert_eq!(dims_text(&json!([1, 16, 16])), "1x16x16");
    }
}
