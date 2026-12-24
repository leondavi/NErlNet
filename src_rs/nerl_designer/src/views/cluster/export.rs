//! Export the cluster diagram as Graphviz DOT or SVG (the SVG draws the
//! canvas's glass spheres layer for layer).

use super::model::{kind_color, kind_sphere_color, worker_role, Scene};
use egui::Color32;
use nerl_model::{defs, ConnectionMap, DistributedConfig};

/// The node a link end is drawn at: `apiServer` is part of the main server
/// unless a hand-written file put it on another device.
fn dot_node(dc: &DistributedConfig, name: &str) -> String {
    if name == defs::API_SERVER && !dc.api_split() {
        defs::MAIN_SERVER.to_string()
    } else {
        name.to_string()
    }
}

fn hex(c: Color32) -> String {
    format!("#{:02X}{:02X}{:02X}", c.r(), c.g(), c.b())
}

fn esc(s: &str) -> String {
    s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;").replace('"', "&quot;")
}

/// Graphviz DOT: one cluster per device, nodes coloured by role.
pub fn to_dot(dc: &DistributedConfig, conn: Option<&ConnectionMap>) -> String {
    let mut s = String::from("graph nerlnet {\n  graph [fontname=\"Helvetica\", rankdir=LR, bgcolor=\"white\"];\n  node [fontname=\"Helvetica\", shape=box, style=\"rounded,filled\", fontcolor=white];\n");
    for (i, d) in dc.devices.iter().enumerate() {
        s += &format!("  subgraph cluster_{i} {{\n    label=\"{} ({})\"; color=\"#5C606C\"; style=rounded;\n", d.name, d.ipv4);
        for e in &d.entities {
            let color = dc.entity_kind(e).map(kind_color).unwrap_or(Color32::GRAY);
            if e == defs::MAIN_SERVER {
                // one node: the main server with its API endpoint
                s += &format!("    \"{e}\" [fillcolor=\"{}\", label=\"{e}\\nAPI :{}\"];\n", hex(color), dc.api_endpoint().port);
            } else if e == defs::API_SERVER {
                if dc.api_split() {
                    s += &format!(
                        "    \"{e}\" [fillcolor=\"{}\", style=\"rounded,filled,dashed\", label=\"API of mainServer\\n:{}\"];\n",
                        hex(color),
                        dc.api_endpoint().port
                    );
                }
            } else {
                s += &format!("    \"{e}\" [fillcolor=\"{}\"];\n", hex(color));
            }
        }
        s += "  }\n";
    }
    for c in &dc.clients {
        for w in &c.workers {
            let (_, col) = worker_role(dc, w);
            s += &format!(
                "  \"{w}\" [shape=ellipse, fillcolor=\"{}\", fontcolor=black];\n  \"{}\" -- \"{w}\" [style=dashed];\n",
                hex(col),
                c.name
            );
        }
    }
    if let Some(cm) = conn {
        for (a, b) in cm.edges() {
            s += &format!("  \"{}\" -- \"{}\" [penwidth=2];\n", dot_node(dc, &a), dot_node(dc, &b));
        }
    }
    if dc.api_split() {
        s += &format!("  \"{}\" -- \"{}\" [style=dashed];\n", defs::MAIN_SERVER, defs::API_SERVER);
    }
    for c in &dc.collaborations {
        for (a, b) in c.sync_edges() {
            s += &format!("  \"{a}\" -- \"{b}\" [style=dotted, color=\"#E04F7A\", label=\"{}\"];\n", c.name);
        }
    }
    s += "}\n";
    s
}

/// SVG of the current canvas layout, drawn like the canvas: glass spheres
/// (the same layers as the meshes, as `radialGradient`s), tubes cut at
/// `0.88 r`, worker combs, sync arcs, hulls and labels on plates.
pub fn to_svg(dc: &DistributedConfig, conn: Option<&ConnectionMap>, scene: &Scene, dark: bool) -> String {
    use nerl_theme::paint::{self, SphereStyle, TubeStyle, INK};
    let s = SphereStyle::for_theme(dark);
    let t = TubeStyle::for_theme(dark);
    let c = nerl_theme::colors(if dark { nerl_theme::ThemeMode::Dark } else { nerl_theme::ThemeMode::Light });
    let b = scene.bounds().expand(40.0);
    let mut svg = Svg::default();
    let w = Color32::WHITE;
    // background: vignette
    let vg = svg.grad(&[(0.0, c.bg_center, 1.0), (1.0, c.bg, 1.0)], None, Some((0.5, 0.42, 0.75)));
    svg.add(
        L::Bg,
        format!("<rect x=\"{}\" y=\"{}\" width=\"{}\" height=\"{}\" fill=\"url(#{vg})\"/>", b.min.x, b.min.y, b.width(), b.height()),
    );
    // device frames
    let (ff, fb) = if dark { ((w, 0.022), (w, 0.10)) } else { ((w, 0.55), (Color32::from_rgb(0x14, 0x18, 0x28), 0.12)) };
    for (i, r) in scene.devices.iter().enumerate() {
        let d = &dc.devices[i];
        let ipc = if dark { nerl_theme::palette::CYAN } else { Color32::from_rgb(0x0E, 0x74, 0x90) };
        svg.add(
            L::Frame,
            format!(
                "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"{:.1}\" rx=\"16\" fill=\"{}\" fill-opacity=\"{}\" stroke=\"{}\" stroke-opacity=\"{}\"/>\
                 <text x=\"{:.1}\" y=\"{:.1}\" font-size=\"12\" font-weight=\"600\" fill=\"{}\" dominant-baseline=\"central\">{}<tspan font-family=\"JetBrains Mono, monospace\" font-size=\"11\" font-weight=\"400\" fill=\"{}\">  {}</tspan></text>",
                r.min.x, r.min.y, r.width(), r.height(), hex(ff.0), ff.1, hex(fb.0), fb.1,
                r.min.x + 14.0, r.min.y + 22.0, hex(s.text), esc(&d.name), hex(ipc), esc(&d.ipv4)
            ),
        );
    }
    // collaboration hulls
    for cl in &dc.collaborations {
        if let Some(h) = super::model::hull_rect(cl, &scene.chips) {
            let ink = if dark { nerl_theme::palette::VIOLET } else { s.violet_ink };
            svg.add(
                L::Hull,
                format!(
                    "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"{:.1}\" rx=\"14\" fill=\"#8B5CF6\" fill-opacity=\"{}\" stroke=\"{}\" stroke-opacity=\"0.55\" stroke-dasharray=\"5 4\"/>",
                    h.min.x, h.min.y, h.width(), h.height(), if dark { 0.06 } else { 0.05 }, hex(ink)
                ),
            );
            let label = esc(&format!("{} · {}", cl.name, cl.paradigm));
            svg.add(
                L::Label,
                format!(
                    "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"18\" rx=\"9\" fill=\"{}\"/><rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"18\" rx=\"9\" fill=\"#8B5CF6\" fill-opacity=\"0.16\" stroke=\"{}\" stroke-opacity=\"0.45\"/>\
                     <text x=\"{:.1}\" y=\"{:.1}\" font-size=\"10.5\" font-weight=\"600\" fill=\"{}\" dominant-baseline=\"central\">{label}</text>",
                    h.min.x + 12.0, h.max.y - 9.0, label.len() as f32 * 6.0 + 16.0, hex(s.surface),
                    h.min.x + 12.0, h.max.y - 9.0, label.len() as f32 * 6.0 + 16.0, hex(ink),
                    h.min.x + 20.0, h.max.y, hex(s.fl_tag)
                ),
            );
        }
    }
    // tubes
    let obstacles = scene.obstacles();
    let routers: Vec<&str> = dc.routers.iter().map(|r| r.name.as_str()).collect();
    if let Some(cm) = conn {
        for (a, bn) in cm.edges() {
            let (Some((ca, ra)), Some((cb, rb))) = (scene.sphere(&a), scene.sphere(&bn)) else { continue };
            let bend = paint::link_bend(ca, ra, cb, rb, &obstacles, t.clearance, 1.0);
            let cp = paint::curve_with_bend(ca, ra, cb, rb, bend);
            let backbone = routers.contains(&a.as_str()) && routers.contains(&bn.as_str());
            let kind = if backbone { paint::TubeKind::Backbone } else { paint::TubeKind::Conn };
            svg.tube(&cp, kind, &t);
        }
    }
    // the API satellite's control rod
    if let (Some((mc, mr)), Some((ac, ar))) = (scene.sphere(defs::MAIN_SERVER), scene.api_sphere) {
        svg.tube(&paint::curve_with_bend(mc, mr, ac, ar, 0.0), paint::TubeKind::Control, &t);
    }
    // worker combs
    for cl in &dc.clients {
        if let Some((cc, cr)) = scene.sphere(&cl.name) {
            let pts: Vec<egui::Pos2> = (0..cl.workers.len()).map(|i| super::model::worker_center(cc, cl.workers.len(), i)).collect();
            for line in paint::comb_lines(cc, cr, &pts, super::model::WORKER_R, super::model::COMB_ROW - super::model::COMB_BUS) {
                let d: Vec<String> = line.iter().map(|p| format!("{:.1},{:.1}", p.x, p.y)).collect();
                svg.add(
                    L::Stem,
                    format!(
                        "<polyline points=\"{}\" fill=\"none\" stroke=\"{}\" stroke-opacity=\"{:.2}\" stroke-width=\"1.5\" stroke-linejoin=\"round\"/>",
                        d.join(" "),
                        hex(t.stem),
                        t.stem.a() as f32 / 255.0
                    ),
                );
            }
        }
    }
    // spheres and labels
    for ((name, _), (sc, sr)) in scene.nodes.iter().zip(&scene.spheres) {
        let Some(kind) = dc.entity_kind(name) else { continue };
        let base = kind_sphere_color(kind);
        svg.sphere(*sc, *sr, base, &s);
        let port = dc.entity_port(name).unwrap_or_default();
        svg.label_below(*sc, *sr, name, &format!(":{port} · {}", kind.label()), &s);
    }
    if let (Some((ac, ar)), true) = (scene.api_sphere, scene.sphere(defs::MAIN_SERVER).is_some()) {
        svg.sphere(ac, ar, nerl_theme::palette::role::API_SERVER, &s);
        svg.label_right(ac, ar, defs::API_SERVER, &format!(":{}", dc.api_endpoint().port), None, &s);
    }
    for (_, wname, chip) in &scene.chips {
        let (wc, wr) = super::model::worker_sphere(*chip);
        svg.sphere(wc, wr, nerl_theme::palette::role::WORKER, &s);
        let fl = super::model::worker_fl(dc, wname);
        if let Some(server) = fl {
            for k in if server { vec![3.0, 6.0] } else { vec![3.0] } {
                svg.add(L::Deco, format!("<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"none\" stroke=\"#8B5CF6\" stroke-opacity=\"0.85\" stroke-width=\"1.5\"/>", wc.x, wc.y, wr + k));
            }
        }
        let (tag, tag_col) = if fl == Some(true) {
            ("FL server".to_string(), Some(s.fl_tag))
        } else {
            (super::model::worker_backend(dc, wname).to_string(), None)
        };
        svg.label_right(wc, wr, wname, &tag, tag_col, &s);
    }
    // sync arcs
    for cl in &dc.collaborations {
        for (a, bw) in cl.sync_edges() {
            let (a, bw) = if super::model::worker_fl(dc, &a) == Some(true) { (bw, a) } else { (a, bw) };
            if let (Some(ra), Some(rb)) = (scene.chip(&a), scene.chip(&bw)) {
                let ((ca, wa), (cb, wbr)) = (super::model::worker_sphere(ra), super::model::worker_sphere(rb));
                let cp = paint::sync_arc_points(ca, wa, cb, wbr, 1.0);
                svg.add(
                    L::Deco,
                    format!(
                        "<path d=\"M{:.1},{:.1} C{:.1},{:.1} {:.1},{:.1} {:.1},{:.1}\" fill=\"none\" stroke=\"{}\" stroke-opacity=\"0.9\" stroke-width=\"1.6\" stroke-dasharray=\"6 4\"/>",
                        cp[0].x, cp[0].y, cp[1].x, cp[1].y, cp[2].x, cp[2].y, cp[3].x, cp[3].y, hex(t.sync)
                    ),
                );
            }
        }
    }
    let _ = INK;
    svg.render(b)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum L {
    Bg,
    Frame,
    Hull,
    Tube,
    Stem,
    Shadow,
    Sphere,
    Deco,
    Label,
}

#[derive(Default)]
struct Svg {
    defs: Vec<String>,
    layers: Vec<(L, String)>,
    gid: usize,
}

impl Svg {
    fn add(&mut self, l: L, s: String) {
        self.layers.push((l, s));
    }

    /// A radial gradient (stops: offset, colour, alpha); `focal` = SVG fx/fy;
    /// `centre` = cx, cy, r for a non-default ellipse.
    fn grad(&mut self, stops: &[(f32, Color32, f32)], focal: Option<(f32, f32)>, centre: Option<(f32, f32, f32)>) -> String {
        self.gid += 1;
        let id = format!("g{}", self.gid);
        let (cx, cy, r) = centre.unwrap_or((0.5, 0.5, 0.5));
        let f = focal.map(|(x, y)| format!(" fx=\"{x}\" fy=\"{y}\"")).unwrap_or_default();
        let st: String =
            stops.iter().map(|(o, c, a)| format!("<stop offset=\"{o}\" stop-color=\"{}\" stop-opacity=\"{:.3}\"/>", hex(*c), a)).collect();
        self.defs.push(format!("<radialGradient id=\"{id}\" cx=\"{cx}\" cy=\"{cy}\" r=\"{r}\"{f}>{st}</radialGradient>"));
        id
    }

    /// The glass sphere layers 1 to 8 (see `nerl_theme::sphere`).
    fn sphere(&mut self, c: egui::Pos2, r: f32, base: Color32, s: &nerl_theme::paint::SphereStyle) {
        use nerl_theme::paint::INK;
        use nerl_theme::palette::mix;
        let w = Color32::WHITE;
        let ink = mix(s.shadow_ink, base, s.shadow_hue);
        let g = self.grad(&[(0.0, ink, s.shadow_a), (0.62, ink, s.shadow_a * 0.55), (1.0, ink, 0.0)], None, None);
        self.add(
            L::Shadow,
            format!("<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"url(#{g})\"/>", c.x + 0.12 * r, c.y + 0.30 * r, 1.18 * r),
        );
        let g = self.grad(&[(0.0, ink, s.contact_a), (1.0, ink, 0.0)], None, None);
        self.add(
            L::Shadow,
            format!(
                "<ellipse cx=\"{:.1}\" cy=\"{:.1}\" rx=\"{:.1}\" ry=\"{:.1}\" fill=\"url(#{g})\"/>",
                c.x,
                c.y + 0.90 * r,
                0.78 * r,
                0.20 * r
            ),
        );
        let cc = mix(base, w, 0.35);
        let g = self.grad(&[(0.0, cc, s.caustic_a), (1.0, cc, 0.0)], None, None);
        self.add(
            L::Shadow,
            format!(
                "<ellipse cx=\"{:.1}\" cy=\"{:.1}\" rx=\"{:.1}\" ry=\"{:.1}\" fill=\"url(#{g})\"/>",
                c.x + 0.34 * r,
                c.y + 1.02 * r,
                0.42 * r,
                0.13 * r
            ),
        );
        let edge = mix(base, INK, s.edge_k);
        let body = self.grad(
            &[(0.0, base, s.core_a), (0.62, base, s.core_a), (0.90, mix(base, w, 0.10), s.band_a), (1.0, edge, s.edge_a)],
            None,
            None,
        );
        let vol = self.grad(
            &[(0.0, w, s.vol_hi), (0.28, w, s.vol_hi * 0.2), (0.55, INK, 0.0), (0.86, INK, s.vol_k1), (1.0, INK, s.vol_k2)],
            Some((0.34, 0.31)),
            None,
        );
        let rc = mix(base, w, 0.40);
        let refr = self.grad(&[(0.0, rc, s.refr_a), (1.0, rc, 0.0)], None, None);
        let fc = if s.fresnel_hue { mix(base, w, 0.55) } else { w };
        let fres = self.grad(&[(0.0, fc, 0.0), (0.80, fc, 0.0), (0.95, fc, s.fresnel_a), (1.0, fc, s.fresnel_a * 0.55)], None, None);
        let spec = self.grad(&[(0.0, w, s.spec_a), (0.55, w, s.spec_a * 0.80), (1.0, w, 0.0)], None, None);
        let mut out = format!(
            "<circle cx=\"{x:.1}\" cy=\"{y:.1}\" r=\"{r:.1}\" fill=\"url(#{body})\"/><circle cx=\"{x:.1}\" cy=\"{y:.1}\" r=\"{r:.1}\" fill=\"url(#{vol})\"/>\
             <circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"url(#{refr})\"/><circle cx=\"{x:.1}\" cy=\"{y:.1}\" r=\"{r:.1}\" fill=\"url(#{fres})\"/>",
            c.x + 0.14 * r,
            c.y + 0.18 * r,
            0.60 * r,
            x = c.x,
            y = c.y,
            r = r
        );
        // lower reflection: an arc band from 35° to 145°
        let rr = 0.88 * r;
        for i in 0..16 {
            let (u0, u1) = ((35.0 + 110.0 * i as f32 / 16.0).to_radians(), (35.0 + 110.0 * (i + 1) as f32 / 16.0).to_radians());
            let a = s.lower_a * (std::f32::consts::PI * (i as f32 + 0.5) / 16.0).sin();
            out += &format!(
                "<path d=\"M{:.2},{:.2} A{rr:.2},{rr:.2} 0 0 1 {:.2},{:.2}\" stroke=\"#FFFFFF\" stroke-opacity=\"{a:.3}\" stroke-width=\"{:.2}\" fill=\"none\"/>",
                c.x + rr * u0.cos(),
                c.y + rr * u0.sin(),
                c.x + rr * u1.cos(),
                c.y + rr * u1.sin(),
                (0.08 * r).max(1.0)
            );
        }
        let (sx, sy) = (c.x - 0.34 * r, c.y - 0.46 * r);
        out += &format!(
            "<ellipse cx=\"{sx:.1}\" cy=\"{sy:.1}\" rx=\"{:.1}\" ry=\"{:.1}\" transform=\"rotate(-32 {sx:.1} {sy:.1})\" fill=\"url(#{spec})\"/>",
            0.26 * r,
            0.14 * r
        );
        let (oc, oa) = if s.dark {
            if nerl_theme::palette::contrast(base, s.surface) < 3.0 {
                (mix(base, w, 0.55), 0.70)
            } else {
                (mix(base, w, s.outline_mix), s.outline_a)
            }
        } else {
            (mix(base, INK, s.outline_mix), s.outline_a)
        };
        out += &format!(
            "<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"none\" stroke=\"{}\" stroke-opacity=\"{oa}\" stroke-width=\"1\"/>",
            c.x,
            c.y,
            r - 0.5,
            hex(oc)
        );
        self.add(L::Sphere, out);
    }

    fn tube(&mut self, cp: &[egui::Pos2; 4], k: nerl_theme::paint::TubeKind, t: &nerl_theme::paint::TubeStyle) {
        let w = nerl_theme::paint::tube_width(k, 1.0);
        let path = |dx: f32, dy: f32| {
            format!(
                "M{:.1},{:.1} C{:.1},{:.1} {:.1},{:.1} {:.1},{:.1}",
                cp[0].x + dx,
                cp[0].y + dy,
                cp[1].x + dx,
                cp[1].y + dy,
                cp[2].x + dx,
                cp[2].y + dy,
                cp[3].x + dx,
                cp[3].y + dy
            )
        };
        let body = t.body(k);
        let sheen = if k == nerl_theme::paint::TubeKind::Backbone { t.backbone_sheen } else { t.conn_sheen };
        let d = cp[3] - cp[0];
        let mut n = egui::vec2(-d.y, d.x).normalized();
        if n.dot(egui::vec2(-0.6, -0.8)) < 0.0 {
            n = -n;
        }
        self.add(
            L::Tube,
            format!(
                "<path d=\"{}\" stroke=\"{}\" stroke-opacity=\"{}\" stroke-width=\"{:.1}\" fill=\"none\" stroke-linecap=\"round\"/>\
                 <path d=\"{}\" stroke=\"{}\" stroke-width=\"{:.1}\" fill=\"none\" stroke-linecap=\"round\"/>\
                 <path d=\"{}\" stroke=\"{}\" stroke-opacity=\"{}\" stroke-width=\"{:.2}\" fill=\"none\" stroke-linecap=\"round\"/>",
                path(0.0, 1.2),
                hex(t.shadow),
                t.shadow_a,
                w + 2.5,
                path(0.0, 0.0),
                hex(body),
                w,
                path(n.x * 0.22 * w, n.y * 0.22 * w),
                hex(sheen),
                t.sheen_a,
                (0.35 * w).max(0.8)
            ),
        );
    }

    fn label_below(&mut self, c: egui::Pos2, r: f32, name: &str, sub: &str, s: &nerl_theme::paint::SphereStyle) {
        let top = c.y + r + 8.0;
        let w = name.len().max(sub.len()) as f32 * 6.4 + 8.0;
        self.add(
            L::Label,
            format!(
                "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{w:.1}\" height=\"30\" rx=\"4\" fill=\"{}\" fill-opacity=\"{}\"/>\
                 <text x=\"{:.1}\" y=\"{:.1}\" font-size=\"12\" font-weight=\"600\" fill=\"{}\" text-anchor=\"middle\">{}</text>\
                 <text x=\"{:.1}\" y=\"{:.1}\" font-size=\"10.5\" fill=\"{}\" text-anchor=\"middle\">{}</text>",
                c.x - w / 2.0,
                top - 1.0,
                hex(s.surface),
                s.plate_a,
                c.x,
                top + 11.4,
                hex(s.text),
                esc(name),
                c.x,
                top + 25.0,
                hex(s.text_weak),
                esc(sub)
            ),
        );
    }

    fn label_right(&mut self, c: egui::Pos2, r: f32, name: &str, tag: &str, tag_col: Option<Color32>, s: &nerl_theme::paint::SphereStyle) {
        let x0 = c.x + r + 6.0;
        let w = (name.len() as f32 * 6.0) + (tag.len() as f32 * 5.4) + 18.0;
        self.add(
            L::Label,
            format!(
                "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{w:.1}\" height=\"16.5\" rx=\"4\" fill=\"{}\" fill-opacity=\"{}\"/>\
                 <text x=\"{x0:.1}\" y=\"{:.1}\" dominant-baseline=\"central\" font-size=\"11\" font-weight=\"600\" fill=\"{}\">{}<tspan font-size=\"10\" font-weight=\"400\" fill=\"{}\">  {}</tspan></text>",
                x0 - 4.0,
                c.y - 8.25,
                hex(s.surface),
                s.plate_a,
                c.y,
                hex(s.text),
                esc(name),
                hex(tag_col.unwrap_or(s.text_weak)),
                esc(tag)
            ),
        );
    }

    fn render(&self, b: egui::Rect) -> String {
        let mut out = format!(
            "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"{} {} {} {}\" font-family=\"Inter, Helvetica, Arial, sans-serif\">\n<defs>{}</defs>\n",
            b.min.x,
            b.min.y,
            b.width(),
            b.height(),
            self.defs.join("")
        );
        for l in [L::Bg, L::Frame, L::Hull, L::Tube, L::Stem, L::Shadow, L::Sphere, L::Deco, L::Label] {
            for (k, s) in &self.layers {
                if *k == l {
                    out += s;
                    out.push('\n');
                }
            }
        }
        out += "</svg>\n";
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::layout_store::LayoutStore;

    fn ring() -> (DistributedConfig, ConnectionMap) {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/routing_ring");
        let (dc, _) = DistributedConfig::from_json_str(&std::fs::read_to_string(root.join("dc_ring4_ecmp.json")).unwrap()).unwrap();
        let conn: serde_json::Value = serde_json::from_str(&std::fs::read_to_string(root.join("conn_ring4.json")).unwrap()).unwrap();
        (dc, ConnectionMap::from_value(&conn).unwrap())
    }

    #[test]
    fn svg_draws_glass_spheres_and_tubes() {
        let (dc, cm) = ring();
        let mut layout = LayoutStore::default();
        super::super::layout::arrange_by_device(&dc, Some(&cm), &mut layout);
        let scene = super::super::model::build(&dc, &layout, None);
        for dark in [true, false] {
            let svg = to_svg(&dc, Some(&cm), &scene, dark);
            assert!(svg.starts_with("<svg") && svg.trim_end().ends_with("</svg>"));
            // every sphere: body, volume, refraction, Fresnel, specular and shadow gradients
            let spheres = scene.nodes.len() + scene.chips.len() + 1;
            assert!(svg.matches("<radialGradient").count() >= spheres * 8, "{}", svg.matches("<radialGradient").count());
            assert!(svg.contains("#A90533"), "the main server is the official crimson");
            assert!(!svg.contains("#FF3366") && !svg.contains("#F472B6"), "no other reds or pinks");
            for n in ["router_1", "client_2", "worker_4", "apiServer"] {
                assert!(svg.contains(n), "{n}");
            }
            if let Ok(dir) = std::env::var("NERL_SVG_OUT") {
                let _ = std::fs::write(std::path::Path::new(&dir).join(format!("ring_{}.svg", if dark { "dark" } else { "light" })), &svg);
            }
        }
    }
}
