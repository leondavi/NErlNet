//! Export the cluster diagram as Graphviz DOT or SVG (the SVG draws the
//! canvas's bubble spheres layer for layer).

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
/// (the same layers as the meshes, as `radialGradient`s) with the names
/// inside them, tubes plugged into the rims, worker combs, sync arcs, hulls,
/// kind lines on plates and the side labels of names too long for their
/// spheres.
pub fn to_svg(dc: &DistributedConfig, conn: Option<&ConnectionMap>, scene: &Scene, dark: bool) -> String {
    use nerl_theme::paint::{self, SphereStyle, TubeStyle};
    // the side labels clear of the tubes, as on the canvas
    let mut scene = scene.clone();
    scene.place_labels(dc, conn, 1.0, None);
    let scene = &scene;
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
                 <path d=\"{}\" transform=\"translate({:.1} {:.1}) scale(13)\" fill=\"{}\"/>\
                 <text x=\"{:.1}\" y=\"{:.1}\" font-size=\"12\" font-weight=\"600\" fill=\"{}\" dominant-baseline=\"central\">{}<tspan font-family=\"JetBrains Mono, monospace\" font-size=\"11\" font-weight=\"400\" fill=\"{}\" dx=\"8\">{}</tspan></text>",
                r.min.x, r.min.y, r.width(), r.height(), hex(ff.0), ff.1, hex(fb.0), fb.1,
                glyph_path(nerl_theme::icons::DESKTOP_TOWER).unwrap_or_default(), r.min.x + 20.5, r.min.y + 22.0, hex(s.text_weak),
                r.min.x + 33.0, r.min.y + 22.0, hex(s.text), esc(&d.name), hex(ipc), esc(&d.ipv4)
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
            let comb = scene.radii.comb();
            let pts: Vec<egui::Pos2> = (0..cl.workers.len()).map(|i| comb.worker(cc, cl.workers.len(), i)).collect();
            for line in paint::comb_lines(cc, cr, &pts, scene.radii.worker, comb.bus_gap()) {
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
    for (i, ((name, _), (sc, sr))) in scene.nodes.iter().zip(&scene.spheres).enumerate() {
        let Some(kind) = dc.entity_kind(name) else { continue };
        let base = kind_sphere_color(kind);
        let font = super::model::size_class(Some(kind)).font;
        let caption = super::model::caption_of(dc, name);
        match scene.pills[i] {
            Some(p) => {
                svg.sphere(*sc, *sr, base, Inner::Glyph(super::model::kind_icon(kind)), &s);
                svg.side_label(p.rect, name, "", None, font, base, &s);
            }
            None => svg.sphere(*sc, *sr, base, Inner::Name(name, scene.radii.font_of_kind(Some(kind))), &s),
        }
        svg.caption(*sc, *sr, &caption, false, None, &s);
    }
    if let (Some((ac, ar)), true) = (scene.api_sphere, scene.sphere(defs::MAIN_SERVER).is_some()) {
        let base = nerl_theme::palette::role::API_SERVER;
        svg.sphere(ac, ar, base, Inner::Name(defs::API_SERVER, paint::size::API.font), &s);
        svg.caption(ac, ar, &format!(":{}", dc.api_endpoint().port), true, None, &s);
    }
    for (k, (_, wname, chip)) in scene.chips.iter().enumerate() {
        let (wc, wr) = super::model::worker_sphere(*chip);
        let fl = super::model::worker_fl(dc, wname);
        let icon = if fl == Some(true) { nerl_theme::icons::TREE_STRUCTURE } else { nerl_theme::icons::BRAIN };
        let base = nerl_theme::palette::role::WORKER;
        let font = paint::size::WORKER.font;
        let tag = super::model::worker_tag(dc, wname);
        let tag_col = (fl == Some(true)).then_some(s.fl_tag);
        match scene.chip_pills[k] {
            Some(p) => {
                svg.sphere(wc, wr, base, Inner::Glyph(icon), &s);
                svg.side_label(p.rect, wname, &tag, tag_col, font, base, &s);
            }
            None => {
                svg.sphere(wc, wr, base, Inner::Name(wname, scene.radii.worker_font()), &s);
                svg.caption(wc, wr, &tag, true, tag_col, &s);
            }
        }
        if let Some(server) = fl {
            for k in if server { vec![3.0, 6.0] } else { vec![3.0] } {
                svg.add(L::Deco, format!("<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"none\" stroke=\"#8B5CF6\" stroke-opacity=\"0.85\" stroke-width=\"1.5\"/>", wc.x, wc.y, wr + k));
            }
        }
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
    svg.render(b)
}

/// What is drawn inside a sphere.
#[derive(Clone, Copy)]
enum Inner<'a> {
    /// A name at a font size.
    Name(&'a str, f32),
    /// A role glyph (its name is in a side label).
    Glyph(&'a str),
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

    /// A stroked arc band (`a0`..`a1` degrees) at radius `rr`, width `w`, in
    /// `n` segments whose colour and alpha come from `seg(s)` (s = 0..1).
    #[allow(clippy::too_many_arguments)]
    fn arc_band(c: egui::Pos2, rr: f32, w: f32, a0: f32, a1: f32, n: usize, seg: impl Fn(f32) -> (Color32, f32)) -> String {
        let mut out = String::new();
        for i in 0..n {
            let (u0, u1) = ((a0 + (a1 - a0) * i as f32 / n as f32).to_radians(), (a0 + (a1 - a0) * (i + 1) as f32 / n as f32).to_radians());
            let (col, a) = seg((i as f32 + 0.5) / n as f32);
            if a <= 0.001 {
                continue;
            }
            out += &format!(
                "<path d=\"M{:.2},{:.2} A{rr:.2},{rr:.2} 0 0 1 {:.2},{:.2}\" stroke=\"{}\" stroke-opacity=\"{a:.3}\" stroke-width=\"{w:.2}\" fill=\"none\"/>",
                c.x + rr * u0.cos(),
                c.y + rr * u0.sin(),
                c.x + rr * u1.cos(),
                c.y + rr * u1.sin(),
                hex(col)
            );
        }
        out
    }

    /// The bubble layers 1 to 10 (see `nerl_theme::sphere`).
    fn sphere(&mut self, c: egui::Pos2, r: f32, base: Color32, inner: Inner<'_>, s: &nerl_theme::paint::SphereStyle) {
        use nerl_theme::paint::INK;
        use nerl_theme::palette::mix;
        let w = Color32::WHITE;
        // 1. soft floating shadow and a faint contact shadow
        let ink = mix(s.shadow_ink, base, s.shadow_hue);
        let g = self.grad(&[(0.0, ink, s.shadow_a), (0.5, ink, s.shadow_a * 0.6), (1.0, ink, 0.0)], None, None);
        self.add(
            L::Shadow,
            format!(
                "<ellipse cx=\"{:.1}\" cy=\"{:.1}\" rx=\"{:.1}\" ry=\"{:.1}\" fill=\"url(#{g})\"/>",
                c.x + 0.10 * r,
                c.y + 0.62 * r,
                1.05 * r,
                0.62 * r
            ),
        );
        let g = self.grad(&[(0.0, ink, s.contact_a), (1.0, ink, 0.0)], None, None);
        self.add(
            L::Shadow,
            format!(
                "<ellipse cx=\"{:.1}\" cy=\"{:.1}\" rx=\"{:.1}\" ry=\"{:.1}\" fill=\"url(#{g})\"/>",
                c.x,
                c.y + 1.04 * r,
                0.62 * r,
                0.12 * r
            ),
        );
        // 2. half-transparent body
        let rim = mix(base, w, s.rim_tint);
        let body =
            self.grad(&[(0.0, base, s.body_c), (0.70, base, s.body_m), (0.92, rim, s.body_e * 0.8), (1.0, rim, s.body_e)], None, None);
        let mut out = format!("<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{r:.1}\" fill=\"url(#{body})\"/>", c.x, c.y);
        // 3. iridescent film
        out += &Self::arc_band(c, 0.93 * r, (0.11 * r).max(1.0), 0.0, 360.0, 48, |t| {
            let th = t * std::f32::consts::TAU;
            (mix(nerl_theme::paint::hue_shift(base, s.irid_deg * (2.0 * th + 0.6).sin(), 0.75), w, 0.35), s.irid_a)
        });
        // 4. glyph backing (dense under the whole name)
        let core = match inner {
            Inner::Name(n, f) => nerl_theme::paint::name_extent(n, f),
            Inner::Glyph(_) => 0.0,
        };
        let (solid, br) = nerl_theme::paint::backing_radii(r, core, s);
        let back = self.grad(&[(0.0, base, s.core_a), (solid / br, base, s.core_a), (1.0, base, 0.0)], None, None);
        out += &format!("<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"url(#{back})\"/>", c.x, c.y, br);
        // 5. inner reflection
        out += &Self::arc_band(c, 0.80 * r, (0.07 * r).max(1.0), 30.0, 150.0, 16, |t| (w, s.inner_a * (std::f32::consts::PI * t).sin()));
        // 6. Fresnel rim
        let fc = mix(base, w, s.fresnel_white);
        let fres = self.grad(&[(0.0, fc, 0.0), (0.86, fc, 0.0), (0.965, fc, s.fresnel_a), (1.0, fc, s.fresnel_a * 0.55)], None, None);
        out += &format!("<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{r:.1}\" fill=\"url(#{fres})\"/>", c.x, c.y);
        // 7. window highlight and its glint
        out += &Self::arc_band(c, 0.76 * r, 0.13 * r, 196.0, 252.0, 20, |t| (w, s.window_a * (t / 0.18).min((1.0 - t) / 0.18).min(1.0)));
        out += &format!(
            "<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.2}\" fill=\"#FFFFFF\" fill-opacity=\"{:.3}\"/>",
            c.x - 0.28 * r,
            c.y - 0.46 * r,
            (0.045 * r).max(0.6),
            s.window_a * 0.85
        );
        // 8. secondary glint, lower right
        let gl = self.grad(&[(0.0, w, s.glint_a), (0.6, w, s.glint_a * 0.6), (1.0, w, 0.0)], None, None);
        let (sx, sy) = (c.x + 0.50 * r, c.y + 0.50 * r);
        out += &format!(
            "<ellipse cx=\"{sx:.1}\" cy=\"{sy:.1}\" rx=\"{:.1}\" ry=\"{:.1}\" transform=\"rotate(-45 {sx:.1} {sy:.1})\" fill=\"url(#{gl})\"/>",
            0.13 * r,
            0.06 * r
        );
        // 9. outline
        let oc = if s.dark { mix(base, w, s.outline_mix) } else { mix(base, INK, s.outline_mix) };
        out += &format!(
            "<circle cx=\"{:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"none\" stroke=\"{}\" stroke-opacity=\"{}\" stroke-width=\"1\"/>",
            c.x,
            c.y,
            r - 0.5,
            hex(oc),
            s.outline_a
        );
        // 10. the name (or the glyph) on its backing, as on the canvas
        let gc = nerl_theme::paint::glyph_color(base, s);
        match inner {
            Inner::Name(n, f) => {
                out += &format!(
                    "<text x=\"{:.1}\" y=\"{:.1}\" font-size=\"{f}\" font-weight=\"600\" fill=\"{}\" text-anchor=\"middle\" dominant-baseline=\"central\">{}</text>",
                    c.x,
                    c.y,
                    hex(gc),
                    esc(n)
                );
            }
            Inner::Glyph(icon) => {
                if let Some(d) = glyph_path(icon) {
                    out += &format!(
                        "<path d=\"{d}\" transform=\"translate({:.2} {:.2}) scale({:.3})\" fill=\"{}\" fill-opacity=\"{:.2}\"/>",
                        c.x,
                        c.y,
                        nerl_theme::paint::GLYPH * r,
                        hex(gc),
                        gc.a() as f32 / 255.0
                    );
                }
            }
        }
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
                 <path d=\"{}\" stroke=\"{}\" stroke-opacity=\"0.55\" stroke-width=\"{:.2}\" fill=\"none\" stroke-linecap=\"round\"/>\
                 <path d=\"{}\" stroke=\"{}\" stroke-opacity=\"{}\" stroke-width=\"{:.2}\" fill=\"none\" stroke-linecap=\"round\"/>",
                path(0.0, 1.2),
                hex(t.shadow),
                t.shadow_a,
                w + 2.5,
                path(0.0, 0.0),
                hex(body),
                w,
                path(-n.x * 0.24 * w, -n.y * 0.24 * w),
                hex(nerl_theme::palette::mix(body, nerl_theme::paint::INK, 0.30)),
                (0.30 * w).max(0.6),
                path(n.x * 0.22 * w, n.y * 0.22 * w),
                hex(sheen),
                t.sheen_a,
                (0.30 * w).max(0.8)
            ),
        );
    }

    /// The kind line below a sphere (or its tag right of it) on a soft plate.
    fn caption(&mut self, c: egui::Pos2, r: f32, text: &str, right: bool, color: Option<Color32>, s: &nerl_theme::paint::SphereStyle) {
        if text.is_empty() {
            return;
        }
        let rect = nerl_theme::paint::caption_rect(c, r, text, right, 1.0, 1.0);
        let size = if right { nerl_theme::paint::tag_size(1.0) } else { nerl_theme::paint::caption_size(1.0) };
        let (x, anchor) = if right { (rect.min.x, "start") } else { (rect.center().x, "middle") };
        self.add(
            L::Label,
            format!(
                "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"{:.1}\" rx=\"4\" fill=\"{}\" fill-opacity=\"{}\" filter=\"url(#plate)\"/>\
                 <text x=\"{x:.1}\" y=\"{:.1}\" font-size=\"{size}\" fill=\"{}\" text-anchor=\"{anchor}\" dominant-baseline=\"central\">{}</text>",
                rect.min.x - 4.0,
                rect.min.y - 1.0,
                rect.width() + 8.0,
                rect.height() + 2.0,
                hex(s.surface),
                s.plate_a,
                rect.center().y,
                hex(color.unwrap_or(s.text_weak)),
                esc(text)
            ),
        );
    }

    /// The side label of a name too long for its sphere (as
    /// `nerl_theme::paint::side_label`): glass pill, hue hairline and dot,
    /// the name and an optional tag.
    #[allow(clippy::too_many_arguments)]
    fn side_label(
        &mut self,
        p: egui::Rect,
        name: &str,
        tag: &str,
        tag_col: Option<Color32>,
        font: f32,
        base: Color32,
        s: &nerl_theme::paint::SphereStyle,
    ) {
        use nerl_theme::palette::mix;
        let h = p.height();
        let edge = if s.dark { mix(base, Color32::WHITE, 0.35) } else { mix(base, nerl_theme::paint::INK, 0.15) };
        let dot_x = p.min.x + 1.01 * font;
        let x0 = p.min.x + 1.74 * font;
        let tag_w = if tag.is_empty() { 0.0 } else { 0.55 * font + nerl_theme::text::text_width(tag, 0.88 * font, false) };
        let name = nerl_theme::text::elide_middle(name, font, true, p.width() - 2.6 * font - tag_w);
        self.add(
            L::Label,
            format!(
                "<rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"{h:.1}\" rx=\"{:.1}\" fill=\"{}\" fill-opacity=\"{}\" filter=\"url(#pill)\"/>\
                 <rect x=\"{:.1}\" y=\"{:.1}\" width=\"{:.1}\" height=\"{h:.1}\" rx=\"{:.1}\" fill=\"{}\" fill-opacity=\"{}\" stroke=\"{}\" stroke-opacity=\"{}\"/>\
                 <circle cx=\"{dot_x:.1}\" cy=\"{:.1}\" r=\"{:.1}\" fill=\"{}\"/>\
                 <text x=\"{x0:.1}\" y=\"{:.1}\" font-size=\"{font}\" font-weight=\"600\" fill=\"{}\" dominant-baseline=\"central\">{}<tspan font-size=\"{:.1}\" font-weight=\"400\" fill=\"{}\" dx=\"{:.1}\">{}</tspan></text>",
                p.min.x,
                p.min.y + 0.14 * h,
                p.width(),
                h / 2.0,
                hex(nerl_theme::palette::mix(s.shadow_ink, base, 0.25)),
                if s.dark { 0.55 } else { 0.16 },
                p.min.x + 0.5,
                p.min.y + 0.5,
                p.width() - 1.0,
                h / 2.0,
                hex(s.surface),
                if s.dark { 0.94 } else { 0.97 },
                hex(edge),
                if s.dark { 0.42 } else { 0.38 },
                p.center().y,
                0.23 * font,
                hex(base),
                p.center().y,
                hex(s.text),
                esc(&name),
                0.88 * font,
                hex(tag_col.unwrap_or(s.text_weak)),
                0.55 * font,
                esc(tag)
            ),
        );
    }

    fn render(&self, b: egui::Rect) -> String {
        let mut out = format!(
            "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"{} {} {} {}\" font-family=\"Inter, Helvetica, Arial, sans-serif\">\n<defs><filter id=\"plate\" color-interpolation-filters=\"sRGB\" x=\"-20%\" y=\"-40%\" width=\"140%\" height=\"180%\"><feGaussianBlur stdDeviation=\"1.6\"/></filter><filter id=\"pill\" color-interpolation-filters=\"sRGB\" x=\"-20%\" y=\"-60%\" width=\"140%\" height=\"220%\"><feGaussianBlur stdDeviation=\"3\"/></filter>{}</defs>\n",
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

/// Phosphor (regular) outlines of the role glyphs, so an exported SVG shows
/// the same icons without the icon font. Unit em box centred on the origin
/// (x and y in em, y down); scale by the glyph size.
fn glyph_path(icon: &str) -> Option<&'static str> {
    use nerl_theme::icons as i;
    Some(match icon {
        x if x == i::HARD_DRIVES => "M0.312 0.031H-0.312Q-0.339 0.031 -0.357 0.049Q-0.375 0.067 -0.375 0.094V0.281Q-0.375 0.308 -0.357 0.326Q-0.339 0.344 -0.312 0.344H0.312Q0.339 0.344 0.357 0.326Q0.375 0.308 0.375 0.281V0.094Q0.375 0.067 0.357 0.049Q0.339 0.031 0.312 0.031ZM0.312 0.281H-0.312V0.094H0.312ZM0.312 -0.344H-0.312Q-0.339 -0.344 -0.357 -0.326Q-0.375 -0.308 -0.375 -0.281V-0.094Q-0.375 -0.067 -0.357 -0.049Q-0.339 -0.031 -0.312 -0.031H0.312Q0.339 -0.031 0.357 -0.049Q0.375 -0.067 0.375 -0.094V-0.281Q0.375 -0.308 0.357 -0.326Q0.339 -0.344 0.312 -0.344ZM0.312 -0.094H-0.312V-0.281H0.312ZM0.25 -0.188Q0.25 -0.168 0.236 -0.154Q0.223 -0.141 0.203 -0.141Q0.184 -0.141 0.17 -0.154Q0.156 -0.168 0.156 -0.188Q0.156 -0.207 0.17 -0.221Q0.184 -0.234 0.203 -0.234Q0.223 -0.234 0.236 -0.221Q0.25 -0.207 0.25 -0.188ZM0.25 0.188Q0.25 0.207 0.236 0.221Q0.223 0.234 0.203 0.234Q0.184 0.234 0.17 0.221Q0.156 0.207 0.156 0.188Q0.156 0.168 0.17 0.154Q0.184 0.141 0.203 0.141Q0.223 0.141 0.236 0.154Q0.25 0.168 0.25 0.188Z",
        x if x == i::PLUGS_CONNECTED => "M0.429 -0.429Q0.424 -0.433 0.418 -0.435Q0.413 -0.438 0.406 -0.438Q0.399 -0.438 0.394 -0.435Q0.389 -0.433 0.384 -0.429L0.18 -0.224L0.158 -0.245Q0.142 -0.262 0.119 -0.271Q0.096 -0.281 0.07 -0.281Q0.044 -0.281 0.021 -0.271Q-0.001 -0.262 -0.019 -0.245L-0.109 -0.153L-0.134 -0.179Q-0.139 -0.183 -0.144 -0.185Q-0.149 -0.188 -0.156 -0.188Q-0.169 -0.188 -0.178 -0.178Q-0.188 -0.169 -0.188 -0.156Q-0.188 -0.149 -0.185 -0.144Q-0.183 -0.139 -0.179 -0.134L-0.153 -0.109L-0.245 -0.019Q-0.262 -0.001 -0.271 0.021Q-0.281 0.044 -0.281 0.07Q-0.281 0.096 -0.271 0.119Q-0.262 0.142 -0.245 0.158L-0.224 0.18L-0.429 0.384Q-0.433 0.389 -0.435 0.394Q-0.438 0.399 -0.438 0.406Q-0.438 0.419 -0.428 0.428Q-0.419 0.438 -0.406 0.438Q-0.399 0.438 -0.394 0.435Q-0.389 0.433 -0.384 0.429L-0.18 0.224L-0.158 0.245Q-0.142 0.262 -0.119 0.271Q-0.096 0.281 -0.07 0.281Q-0.044 0.281 -0.021 0.271Q0.001 0.262 0.019 0.245L0.109 0.153L0.134 0.179Q0.139 0.183 0.144 0.185Q0.149 0.188 0.156 0.188Q0.169 0.188 0.178 0.178Q0.188 0.169 0.188 0.156Q0.188 0.149 0.185 0.144Q0.183 0.139 0.179 0.134L0.153 0.109L0.245 0.019Q0.262 0.001 0.271 -0.021Q0.281 -0.044 0.281 -0.07Q0.281 -0.096 0.271 -0.119Q0.262 -0.142 0.245 -0.158L0.224 -0.18L0.429 -0.384Q0.433 -0.389 0.435 -0.394Q0.438 -0.399 0.438 -0.406Q0.438 -0.413 0.435 -0.418Q0.433 -0.424 0.429 -0.429ZM-0.026 0.2Q-0.034 0.209 -0.046 0.214Q-0.058 0.219 -0.07 0.219Q-0.083 0.219 -0.094 0.214Q-0.105 0.209 -0.114 0.2L-0.2 0.114Q-0.209 0.105 -0.214 0.094Q-0.219 0.083 -0.219 0.07Q-0.219 0.058 -0.214 0.046Q-0.209 0.034 -0.2 0.026L-0.109 -0.065L0.065 0.109ZM0.2 -0.025 0.109 0.065 -0.065 -0.109 0.026 -0.2Q0.034 -0.209 0.046 -0.214Q0.058 -0.219 0.07 -0.219Q0.083 -0.219 0.094 -0.214Q0.105 -0.209 0.114 -0.2L0.2 -0.114Q0.209 -0.106 0.214 -0.095Q0.219 -0.083 0.219 -0.07Q0.219 -0.058 0.214 -0.046Q0.209 -0.034 0.2 -0.026ZM-0.154 -0.363Q-0.155 -0.366 -0.156 -0.369Q-0.156 -0.372 -0.156 -0.375Q-0.156 -0.388 -0.147 -0.397Q-0.138 -0.406 -0.125 -0.406Q-0.115 -0.406 -0.107 -0.401Q-0.1 -0.396 -0.096 -0.387L-0.064 -0.309Q-0.063 -0.306 -0.063 -0.303Q-0.062 -0.3 -0.062 -0.297Q-0.062 -0.284 -0.072 -0.275Q-0.081 -0.266 -0.094 -0.266Q-0.104 -0.266 -0.111 -0.271Q-0.119 -0.276 -0.123 -0.285ZM-0.404 -0.137Q-0.4 -0.146 -0.393 -0.151Q-0.385 -0.156 -0.375 -0.156Q-0.372 -0.156 -0.369 -0.156Q-0.366 -0.155 -0.363 -0.154L-0.285 -0.123Q-0.276 -0.119 -0.271 -0.111Q-0.266 -0.104 -0.266 -0.094Q-0.266 -0.081 -0.275 -0.072Q-0.284 -0.062 -0.297 -0.062Q-0.3 -0.062 -0.303 -0.063Q-0.306 -0.063 -0.309 -0.064L-0.387 -0.096Q-0.396 -0.1 -0.401 -0.107Q-0.406 -0.115 -0.406 -0.125Q-0.406 -0.128 -0.406 -0.131Q-0.405 -0.134 -0.404 -0.137ZM0.404 0.137Q0.4 0.146 0.393 0.151Q0.385 0.156 0.375 0.156Q0.372 0.156 0.369 0.156Q0.366 0.155 0.363 0.154L0.285 0.123Q0.276 0.119 0.271 0.111Q0.266 0.104 0.266 0.094Q0.266 0.081 0.275 0.072Q0.284 0.062 0.297 0.062Q0.3 0.062 0.303 0.063Q0.306 0.063 0.309 0.064L0.387 0.096Q0.396 0.1 0.401 0.107Q0.406 0.115 0.406 0.125Q0.406 0.128 0.406 0.131Q0.405 0.134 0.404 0.137ZM0.154 0.363Q0.155 0.366 0.156 0.369Q0.156 0.372 0.156 0.375Q0.156 0.388 0.147 0.397Q0.138 0.406 0.125 0.406Q0.115 0.406 0.107 0.401Q0.1 0.396 0.096 0.387L0.064 0.309Q0.063 0.306 0.063 0.303Q0.062 0.3 0.062 0.297Q0.062 0.284 0.072 0.275Q0.081 0.266 0.094 0.266Q0.104 0.266 0.111 0.271Q0.119 0.276 0.123 0.285Z",
        x if x == i::SHARE_NETWORK => "M0.188 0.125Q0.188 0.125 0.188 0.125Q0.188 0.125 0.188 0.125Q0.154 0.125 0.125 0.138Q0.097 0.15 0.076 0.172L-0.104 0.057Q-0.1 0.044 -0.097 0.03Q-0.094 0.016 -0.094 0Q-0.094 -0.016 -0.097 -0.03Q-0.1 -0.044 -0.104 -0.058V-0.057L0.076 -0.172Q0.097 -0.15 0.125 -0.138Q0.154 -0.125 0.188 -0.125Q0.252 -0.125 0.298 -0.171Q0.344 -0.217 0.344 -0.281Q0.344 -0.346 0.298 -0.392Q0.252 -0.438 0.188 -0.438Q0.123 -0.438 0.077 -0.392Q0.031 -0.346 0.031 -0.281Q0.031 -0.266 0.034 -0.251Q0.037 -0.237 0.042 -0.224V-0.225L-0.139 -0.109Q-0.159 -0.131 -0.188 -0.144Q-0.217 -0.156 -0.25 -0.156Q-0.314 -0.156 -0.36 -0.11Q-0.406 -0.064 -0.406 0Q-0.406 0.064 -0.36 0.11Q-0.314 0.156 -0.25 0.156Q-0.217 0.156 -0.188 0.144Q-0.159 0.131 -0.139 0.109L0.042 0.225Q0.037 0.237 0.034 0.251Q0.031 0.266 0.031 0.281Q0.031 0.346 0.077 0.392Q0.123 0.438 0.188 0.438Q0.252 0.438 0.298 0.392Q0.344 0.346 0.344 0.281Q0.344 0.217 0.298 0.171Q0.252 0.125 0.188 0.125Q0.188 0.125 0.188 0.125Q0.188 0.125 0.188 0.125ZM0.188 -0.375Q0.227 -0.375 0.254 -0.348Q0.281 -0.32 0.281 -0.281Q0.281 -0.242 0.254 -0.215Q0.227 -0.188 0.188 -0.188Q0.148 -0.188 0.121 -0.215Q0.094 -0.242 0.094 -0.281Q0.094 -0.32 0.121 -0.348Q0.148 -0.375 0.188 -0.375ZM-0.25 0.094Q-0.289 0.094 -0.316 0.066Q-0.344 0.039 -0.344 0Q-0.344 -0.039 -0.316 -0.066Q-0.289 -0.094 -0.25 -0.094Q-0.211 -0.094 -0.184 -0.066Q-0.156 -0.039 -0.156 0Q-0.156 0.039 -0.184 0.066Q-0.211 0.094 -0.25 0.094ZM0.188 0.375Q0.148 0.375 0.121 0.348Q0.094 0.32 0.094 0.281Q0.094 0.242 0.121 0.215Q0.148 0.188 0.188 0.188Q0.227 0.188 0.254 0.215Q0.281 0.242 0.281 0.281Q0.281 0.32 0.254 0.348Q0.227 0.375 0.188 0.375Z",
        x if x == i::BROADCAST => "M0 -0.156Q-0.064 -0.156 -0.11 -0.11Q-0.156 -0.064 -0.156 0Q-0.156 0.064 -0.11 0.11Q-0.064 0.156 0 0.156Q0.064 0.156 0.11 0.11Q0.156 0.064 0.156 0Q0.156 -0.064 0.11 -0.11Q0.064 -0.156 0 -0.156ZM0 0.094Q-0.039 0.094 -0.066 0.066Q-0.094 0.039 -0.094 0Q-0.094 -0.039 -0.066 -0.066Q-0.039 -0.094 0 -0.094Q0.039 -0.094 0.066 -0.066Q0.094 -0.039 0.094 0Q0.094 0.039 0.066 0.066Q0.039 0.094 0 0.094ZM0.288 0.122Q0.277 0.146 0.264 0.168Q0.25 0.189 0.232 0.209L0.233 0.208Q0.229 0.213 0.223 0.216Q0.217 0.219 0.21 0.219Q0.197 0.219 0.188 0.209Q0.179 0.2 0.179 0.188Q0.179 0.182 0.181 0.176Q0.183 0.171 0.187 0.167Q0.216 0.134 0.233 0.091Q0.25 0.048 0.25 0Q0.25 -0.048 0.233 -0.091Q0.216 -0.134 0.187 -0.167Q0.183 -0.171 0.18 -0.176Q0.178 -0.182 0.178 -0.188Q0.178 -0.201 0.187 -0.21Q0.196 -0.219 0.209 -0.219Q0.217 -0.219 0.223 -0.216Q0.229 -0.213 0.232 -0.208H0.233Q0.27 -0.167 0.291 -0.113Q0.312 -0.06 0.312 0Q0.312 0.033 0.306 0.064Q0.3 0.096 0.287 0.124L0.288 0.122ZM-0.23 -0.098Q-0.24 -0.076 -0.245 -0.051Q-0.25 -0.026 -0.25 0Q-0.25 0.048 -0.233 0.091Q-0.216 0.134 -0.187 0.167Q-0.183 0.171 -0.181 0.176Q-0.179 0.182 -0.179 0.188Q-0.179 0.2 -0.188 0.209Q-0.197 0.219 -0.21 0.219Q-0.217 0.219 -0.223 0.216Q-0.229 0.213 -0.233 0.208Q-0.271 0.167 -0.292 0.114Q-0.312 0.061 -0.312 0Q-0.312 -0.061 -0.292 -0.114Q-0.271 -0.167 -0.232 -0.209L-0.233 -0.208Q-0.229 -0.213 -0.223 -0.216Q-0.217 -0.219 -0.21 -0.219Q-0.196 -0.219 -0.188 -0.209Q-0.179 -0.2 -0.179 -0.188Q-0.179 -0.182 -0.181 -0.176Q-0.183 -0.171 -0.187 -0.167Q-0.2 -0.151 -0.211 -0.135Q-0.222 -0.118 -0.229 -0.099L-0.23 -0.098ZM0.469 0Q0.469 0 0.469 0Q0.469 0.001 0.469 0.001Q0.469 0.049 0.459 0.094Q0.45 0.139 0.433 0.181Q0.415 0.223 0.391 0.26Q0.366 0.297 0.335 0.328Q0.33 0.333 0.324 0.335Q0.318 0.338 0.312 0.338Q0.299 0.338 0.29 0.329Q0.28 0.319 0.28 0.307Q0.28 0.3 0.283 0.294Q0.286 0.289 0.29 0.284Q0.317 0.257 0.339 0.225Q0.36 0.192 0.375 0.156Q0.391 0.12 0.398 0.081Q0.406 0.042 0.406 0Q0.406 -0.041 0.398 -0.081Q0.391 -0.12 0.375 -0.156Q0.36 -0.192 0.339 -0.225Q0.317 -0.257 0.29 -0.284Q0.286 -0.288 0.284 -0.294Q0.281 -0.3 0.281 -0.307Q0.281 -0.319 0.291 -0.329Q0.3 -0.338 0.312 -0.338Q0.319 -0.338 0.325 -0.335Q0.33 -0.332 0.335 -0.328Q0.366 -0.297 0.391 -0.26Q0.415 -0.223 0.433 -0.181Q0.45 -0.139 0.459 -0.094Q0.469 -0.049 0.469 -0.001Q0.469 -0.001 0.469 -0Q0.469 0 0.469 0ZM-0.29 0.284Q-0.286 0.288 -0.284 0.294Q-0.281 0.3 -0.281 0.307Q-0.281 0.319 -0.291 0.329Q-0.3 0.338 -0.312 0.338Q-0.319 0.338 -0.325 0.335Q-0.33 0.332 -0.335 0.328Q-0.366 0.297 -0.391 0.259Q-0.416 0.222 -0.433 0.18Q-0.45 0.139 -0.46 0.094Q-0.469 0.048 -0.469 0Q-0.469 -0.048 -0.46 -0.094Q-0.45 -0.139 -0.433 -0.18Q-0.416 -0.222 -0.391 -0.259Q-0.366 -0.297 -0.335 -0.328Q-0.33 -0.333 -0.324 -0.335Q-0.318 -0.338 -0.312 -0.338Q-0.299 -0.338 -0.29 -0.329Q-0.28 -0.319 -0.28 -0.307Q-0.28 -0.3 -0.283 -0.294Q-0.286 -0.289 -0.29 -0.284Q-0.317 -0.257 -0.339 -0.225Q-0.36 -0.192 -0.375 -0.156Q-0.391 -0.12 -0.398 -0.081Q-0.406 -0.042 -0.406 0Q-0.406 0.041 -0.398 0.081Q-0.391 0.12 -0.375 0.156Q-0.36 0.192 -0.339 0.225Q-0.317 0.257 -0.29 0.284Z",
        x if x == i::CPU => "M0.094 -0.125H-0.094Q-0.106 -0.125 -0.116 -0.116Q-0.125 -0.106 -0.125 -0.094V0.094Q-0.125 0.106 -0.116 0.116Q-0.106 0.125 -0.094 0.125H0.094Q0.106 0.125 0.116 0.116Q0.125 0.106 0.125 0.094V-0.094Q0.125 -0.106 0.116 -0.116Q0.106 -0.125 0.094 -0.125ZM0.062 0.062H-0.062V-0.062H0.062ZM0.406 0.062H0.344V-0.062H0.406Q0.419 -0.062 0.428 -0.072Q0.438 -0.081 0.438 -0.094Q0.438 -0.106 0.428 -0.116Q0.419 -0.125 0.406 -0.125H0.344V-0.281Q0.344 -0.308 0.326 -0.326Q0.308 -0.344 0.281 -0.344H0.125V-0.406Q0.125 -0.419 0.116 -0.428Q0.106 -0.438 0.094 -0.438Q0.081 -0.438 0.072 -0.428Q0.062 -0.419 0.062 -0.406V-0.344H-0.062V-0.406Q-0.062 -0.419 -0.072 -0.428Q-0.081 -0.438 -0.094 -0.438Q-0.106 -0.438 -0.116 -0.428Q-0.125 -0.419 -0.125 -0.406V-0.344H-0.281Q-0.308 -0.344 -0.326 -0.326Q-0.344 -0.308 -0.344 -0.281V-0.125H-0.406Q-0.419 -0.125 -0.428 -0.116Q-0.438 -0.106 -0.438 -0.094Q-0.438 -0.081 -0.428 -0.072Q-0.419 -0.062 -0.406 -0.062H-0.344V0.062H-0.406Q-0.419 0.062 -0.428 0.072Q-0.438 0.081 -0.438 0.094Q-0.438 0.106 -0.428 0.116Q-0.419 0.125 -0.406 0.125H-0.344V0.281Q-0.344 0.308 -0.326 0.326Q-0.308 0.344 -0.281 0.344H-0.125V0.406Q-0.125 0.419 -0.116 0.428Q-0.106 0.438 -0.094 0.438Q-0.081 0.438 -0.072 0.428Q-0.062 0.419 -0.062 0.406V0.344H0.062V0.406Q0.062 0.419 0.072 0.428Q0.081 0.438 0.094 0.438Q0.106 0.438 0.116 0.428Q0.125 0.419 0.125 0.406V0.344H0.281Q0.308 0.344 0.326 0.326Q0.344 0.308 0.344 0.281V0.125H0.406Q0.419 0.125 0.428 0.116Q0.438 0.106 0.438 0.094Q0.438 0.081 0.428 0.072Q0.419 0.062 0.406 0.062ZM0.281 0.281H-0.281V-0.281H0.281V0.093Q0.281 0.093 0.281 0.093Q0.281 0.094 0.281 0.094Q0.281 0.094 0.281 0.094Q0.281 0.094 0.281 0.095Z",
        x if x == i::BRAIN => "M0.469 -0.016Q0.469 -0.081 0.435 -0.134Q0.4 -0.187 0.345 -0.213H0.344V-0.219Q0.344 -0.296 0.289 -0.351Q0.233 -0.406 0.156 -0.406Q0.107 -0.406 0.066 -0.383Q0.025 -0.36 0 -0.323V-0.322Q-0.025 -0.36 -0.066 -0.383Q-0.107 -0.406 -0.156 -0.406Q-0.233 -0.406 -0.289 -0.351Q-0.344 -0.296 -0.344 -0.219V-0.213Q-0.399 -0.187 -0.434 -0.134Q-0.469 -0.081 -0.469 -0.016Q-0.469 0.05 -0.435 0.103Q-0.4 0.155 -0.345 0.182H-0.344V0.188Q-0.344 0.265 -0.289 0.32Q-0.233 0.375 -0.156 0.375Q-0.107 0.375 -0.066 0.352Q-0.025 0.329 0 0.292V0.291Q0.025 0.329 0.066 0.352Q0.107 0.375 0.156 0.375Q0.233 0.375 0.289 0.32Q0.344 0.265 0.344 0.188V0.182Q0.399 0.155 0.434 0.103Q0.469 0.05 0.469 -0.016ZM-0.156 0.312Q-0.204 0.312 -0.24 0.28Q-0.275 0.248 -0.28 0.201Q-0.273 0.202 -0.266 0.203Q-0.258 0.203 -0.25 0.203H-0.219Q-0.206 0.203 -0.197 0.194Q-0.188 0.185 -0.188 0.172Q-0.188 0.159 -0.197 0.15Q-0.206 0.141 -0.219 0.141H-0.25Q-0.25 0.141 -0.25 0.141Q-0.25 0.141 -0.25 0.141Q-0.314 0.141 -0.36 0.095Q-0.406 0.049 -0.406 -0.016Q-0.406 -0.066 -0.377 -0.106Q-0.349 -0.146 -0.303 -0.163H-0.302Q-0.293 -0.166 -0.287 -0.174Q-0.281 -0.183 -0.281 -0.192V-0.219Q-0.281 -0.271 -0.245 -0.307Q-0.208 -0.344 -0.156 -0.344Q-0.104 -0.344 -0.068 -0.307Q-0.031 -0.271 -0.031 -0.219V0.048Q-0.056 0.025 -0.088 0.013Q-0.12 0 -0.156 0Q-0.156 0 -0.156 0Q-0.156 0 -0.156 0Q-0.169 0 -0.178 0.009Q-0.188 0.019 -0.188 0.031Q-0.188 0.044 -0.178 0.053Q-0.169 0.062 -0.156 0.062Q-0.104 0.062 -0.068 0.099Q-0.031 0.136 -0.031 0.188Q-0.031 0.239 -0.068 0.276Q-0.104 0.312 -0.156 0.312ZM0.25 0.141H0.219Q0.206 0.141 0.197 0.15Q0.188 0.159 0.188 0.172Q0.188 0.185 0.197 0.194Q0.206 0.203 0.219 0.203H0.25Q0.258 0.203 0.266 0.203Q0.274 0.202 0.281 0.201H0.28Q0.275 0.248 0.24 0.28Q0.204 0.312 0.156 0.312Q0.104 0.312 0.068 0.276Q0.031 0.239 0.031 0.188Q0.031 0.136 0.068 0.099Q0.104 0.062 0.156 0.062Q0.156 0.062 0.156 0.062Q0.156 0.062 0.156 0.062Q0.169 0.062 0.178 0.053Q0.188 0.044 0.188 0.031Q0.188 0.019 0.178 0.009Q0.169 0 0.156 0Q0.156 0 0.156 0Q0.156 0 0.156 0Q0.12 0 0.088 0.013Q0.056 0.025 0.031 0.048V-0.219Q0.031 -0.271 0.068 -0.307Q0.104 -0.344 0.156 -0.344Q0.208 -0.344 0.245 -0.307Q0.281 -0.271 0.281 -0.219V-0.192Q0.281 -0.183 0.287 -0.174Q0.293 -0.166 0.302 -0.163Q0.348 -0.146 0.377 -0.106Q0.406 -0.066 0.406 -0.016Q0.406 0.049 0.36 0.095Q0.314 0.141 0.25 0.141Q0.25 0.141 0.25 0.141Q0.25 0.141 0.25 0.141ZM0.312 -0.062Q0.312 -0.05 0.303 -0.041Q0.294 -0.031 0.281 -0.031H0.266Q0.207 -0.031 0.166 -0.072Q0.125 -0.113 0.125 -0.172V-0.188Q0.125 -0.2 0.134 -0.209Q0.144 -0.219 0.156 -0.219Q0.169 -0.219 0.178 -0.209Q0.188 -0.2 0.188 -0.188V-0.172Q0.188 -0.14 0.21 -0.117Q0.233 -0.094 0.266 -0.094H0.281Q0.294 -0.094 0.303 -0.084Q0.312 -0.075 0.312 -0.062ZM-0.266 -0.031H-0.281Q-0.294 -0.031 -0.303 -0.041Q-0.312 -0.05 -0.312 -0.062Q-0.312 -0.075 -0.303 -0.084Q-0.294 -0.094 -0.281 -0.094H-0.266Q-0.233 -0.094 -0.21 -0.117Q-0.188 -0.14 -0.188 -0.172V-0.188Q-0.188 -0.2 -0.178 -0.209Q-0.169 -0.219 -0.156 -0.219Q-0.144 -0.219 -0.134 -0.209Q-0.125 -0.2 -0.125 -0.188V-0.172Q-0.125 -0.113 -0.166 -0.072Q-0.207 -0.031 -0.266 -0.031Z",
        x if x == i::TREE_STRUCTURE => "M0.125 -0.062H0.312Q0.339 -0.062 0.357 -0.081Q0.375 -0.099 0.375 -0.125V-0.312Q0.375 -0.339 0.357 -0.357Q0.339 -0.375 0.312 -0.375H0.125Q0.099 -0.375 0.081 -0.357Q0.062 -0.339 0.062 -0.312V-0.25H0Q-0.039 -0.25 -0.066 -0.223Q-0.094 -0.195 -0.094 -0.156V-0.031H-0.219V-0.062Q-0.219 -0.089 -0.237 -0.107Q-0.255 -0.125 -0.281 -0.125H-0.406Q-0.433 -0.125 -0.451 -0.107Q-0.469 -0.089 -0.469 -0.062V0.062Q-0.469 0.089 -0.451 0.107Q-0.433 0.125 -0.406 0.125H-0.281Q-0.255 0.125 -0.237 0.107Q-0.219 0.089 -0.219 0.062V0.031H-0.094V0.156Q-0.094 0.195 -0.066 0.223Q-0.039 0.25 0 0.25H0.062V0.312Q0.062 0.339 0.081 0.357Q0.099 0.375 0.125 0.375H0.312Q0.339 0.375 0.357 0.357Q0.375 0.339 0.375 0.312V0.125Q0.375 0.099 0.357 0.081Q0.339 0.062 0.312 0.062H0.125Q0.099 0.062 0.081 0.081Q0.062 0.099 0.062 0.125V0.188H0Q-0.013 0.188 -0.022 0.178Q-0.031 0.169 -0.031 0.156V-0.156Q-0.031 -0.169 -0.022 -0.178Q-0.013 -0.188 0 -0.188H0.062V-0.125Q0.062 -0.099 0.081 -0.081Q0.099 -0.062 0.125 -0.062ZM-0.281 0.062H-0.406V-0.062H-0.281ZM0.125 0.125H0.312V0.312H0.125ZM0.125 -0.312H0.312V-0.125H0.125Z",
        x if x == i::DESKTOP_TOWER => "M0.344 -0.219Q0.344 -0.206 0.334 -0.197Q0.325 -0.188 0.312 -0.188H0.188Q0.175 -0.188 0.166 -0.197Q0.156 -0.206 0.156 -0.219Q0.156 -0.231 0.166 -0.241Q0.175 -0.25 0.188 -0.25H0.312Q0.325 -0.25 0.334 -0.241Q0.344 -0.231 0.344 -0.219ZM0.312 -0.125H0.188Q0.175 -0.125 0.166 -0.116Q0.156 -0.106 0.156 -0.094Q0.156 -0.081 0.166 -0.072Q0.175 -0.062 0.188 -0.062H0.312Q0.325 -0.062 0.334 -0.072Q0.344 -0.081 0.344 -0.094Q0.344 -0.106 0.334 -0.116Q0.325 -0.125 0.312 -0.125ZM0.469 -0.312V0.312Q0.469 0.339 0.451 0.357Q0.433 0.375 0.406 0.375H0.094Q0.067 0.375 0.049 0.357Q0.031 0.339 0.031 0.312V0.25H-0.125V0.312H-0.062Q-0.05 0.312 -0.041 0.322Q-0.031 0.331 -0.031 0.344Q-0.031 0.356 -0.041 0.366Q-0.05 0.375 -0.062 0.375H-0.25Q-0.263 0.375 -0.272 0.366Q-0.281 0.356 -0.281 0.344Q-0.281 0.331 -0.272 0.322Q-0.263 0.312 -0.25 0.312H-0.188V0.25H-0.375Q-0.414 0.25 -0.441 0.223Q-0.469 0.195 -0.469 0.156V-0.125Q-0.469 -0.164 -0.441 -0.191Q-0.414 -0.219 -0.375 -0.219H0.031V-0.312Q0.031 -0.339 0.049 -0.357Q0.067 -0.375 0.094 -0.375H0.406Q0.433 -0.375 0.451 -0.357Q0.469 -0.339 0.469 -0.312ZM0.031 0.188V-0.156H-0.375Q-0.388 -0.156 -0.397 -0.147Q-0.406 -0.138 -0.406 -0.125V0.156Q-0.406 0.169 -0.397 0.178Q-0.388 0.188 -0.375 0.188ZM0.406 0.312V-0.312H0.094V0.312ZM0.25 0.156Q0.23 0.156 0.217 0.17Q0.203 0.184 0.203 0.203Q0.203 0.223 0.217 0.236Q0.23 0.25 0.25 0.25Q0.27 0.25 0.283 0.236Q0.297 0.223 0.297 0.203Q0.297 0.184 0.283 0.17Q0.27 0.156 0.25 0.156Z",
        x if x == i::STACK => "M0.402 0.172Q0.404 0.175 0.405 0.179Q0.406 0.184 0.406 0.188Q0.406 0.196 0.402 0.203Q0.397 0.21 0.391 0.215L0.016 0.434Q0.013 0.436 0.008 0.437Q0.004 0.438 0 0.438Q-0.005 0.438 -0.009 0.437Q-0.013 0.436 -0.016 0.434L-0.391 0.215Q-0.397 0.21 -0.402 0.203Q-0.406 0.196 -0.406 0.188Q-0.406 0.175 -0.397 0.166Q-0.388 0.156 -0.375 0.156Q-0.37 0.156 -0.366 0.157Q-0.362 0.158 -0.359 0.16L0 0.37L0.359 0.16Q0.362 0.158 0.367 0.157Q0.371 0.156 0.375 0.156Q0.384 0.156 0.391 0.161Q0.397 0.165 0.402 0.172ZM0.359 -0.027 0 0.183 -0.359 -0.027Q-0.362 -0.028 -0.366 -0.029Q-0.369 -0.03 -0.373 -0.03Q-0.387 -0.03 -0.396 -0.021Q-0.404 -0.012 -0.404 0.001Q-0.404 0.009 -0.401 0.016Q-0.397 0.022 -0.391 0.027L-0.016 0.246Q-0.013 0.248 -0.008 0.249Q-0.004 0.25 0 0.25Q0.005 0.25 0.009 0.249Q0.013 0.248 0.016 0.246L0.391 0.027Q0.398 0.022 0.402 0.016Q0.406 0.009 0.406 0Q0.406 -0.013 0.397 -0.022Q0.389 -0.031 0.375 -0.031Q0.371 -0.031 0.367 -0.03Q0.362 -0.029 0.359 -0.027ZM-0.406 -0.188Q-0.406 -0.196 -0.402 -0.203Q-0.397 -0.21 -0.391 -0.215L-0.016 -0.434Q-0.013 -0.436 -0.008 -0.437Q-0.004 -0.438 0 -0.438Q0.005 -0.438 0.009 -0.437Q0.013 -0.436 0.016 -0.434L0.391 -0.215Q0.397 -0.21 0.402 -0.203Q0.406 -0.196 0.406 -0.188Q0.406 -0.179 0.402 -0.172Q0.397 -0.165 0.391 -0.16L0.016 0.059Q0.013 0.061 0.009 0.062Q0.005 0.062 0 0.062Q-0.004 0.062 -0.008 0.062Q-0.013 0.061 -0.016 0.059L-0.391 -0.16Q-0.397 -0.165 -0.402 -0.172Q-0.406 -0.179 -0.406 -0.188ZM-0.312 -0.188 0 -0.005 0.312 -0.188 0 -0.37Z",
        _ => return None,
    })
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
    fn svg_draws_bubble_spheres_and_tubes() {
        let (dc, cm) = ring();
        let mut layout = LayoutStore::default();
        super::super::layout::arrange_by_device(&dc, Some(&cm), &mut layout);
        let scene = super::super::model::build(&dc, &layout, None);
        for dark in [true, false] {
            let svg = to_svg(&dc, Some(&cm), &scene, dark);
            assert!(svg.starts_with("<svg") && svg.trim_end().ends_with("</svg>"));
            // every bubble: shadow, contact, body, backing, Fresnel and glint gradients
            let spheres = scene.nodes.len() + scene.chips.len() + 1;
            assert!(svg.matches("<radialGradient").count() >= spheres * 6, "{}", svg.matches("<radialGradient").count());
            // every bubble carries its name inside (or, a long name, its glyph as an
            // outline: no icon font needed)
            let inside = svg.matches("text-anchor=\"middle\" dominant-baseline=\"central\">").count();
            let glyphs = svg.matches(") scale(").count() - scene.devices.len();
            assert!(inside + glyphs >= spheres, "names {inside} + glyphs {glyphs} < {spheres}");
            assert!(svg.contains("#A90533"), "the main server is the official crimson");
            assert!(!svg.contains("#FF3366") && !svg.contains("#F472B6"), "no other reds or pinks");
            for n in ["router_1", "client_2", "worker_4", "apiServer", "mainServer"] {
                assert!(svg.contains(&format!("dominant-baseline=\"central\">{n}</text>")), "{n} inside its sphere");
            }
            if let Ok(dir) = std::env::var("NERL_SVG_OUT") {
                let _ = std::fs::write(std::path::Path::new(&dir).join(format!("ring_{}.svg", if dark { "dark" } else { "light" })), &svg);
            }
        }
    }

    /// A DC with long, unicode and one-letter names (`long_names` in the
    /// model tests): long names go to side labels in the SVG as on the canvas.
    #[test]
    fn svg_puts_long_names_in_side_labels() {
        let (dc, cm) = super::super::model::tests::long_names();
        let mut layout = LayoutStore::default();
        super::super::layout::arrange_by_device(&dc, Some(&cm), &mut layout);
        let scene = super::super::model::build(&dc, &layout, None);
        let svg = to_svg(&dc, Some(&cm), &scene, false);
        // the side label: a pill with the elided name keeping its index
        assert!(svg.contains("url(#pill)"));
        assert!(svg.contains("experiment_source_with_long_n") && svg.contains("\u{2026}_17"), "elided in the middle");
        for n in ["s", "client_αβγ", "w"] {
            assert!(svg.contains(&format!("dominant-baseline=\"central\">{n}</text>")), "{n} inside its sphere");
        }
    }
}
