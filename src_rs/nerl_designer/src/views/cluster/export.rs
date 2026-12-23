//! Export the cluster diagram as Graphviz DOT or SVG.

use super::model::{kind_color, worker_role, Scene};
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

/// SVG of the current canvas layout.
pub fn to_svg(dc: &DistributedConfig, conn: Option<&ConnectionMap>, scene: &Scene) -> String {
    let b = scene.bounds().expand(30.0);
    let mut s = format!(
        "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"{} {} {} {}\" font-family=\"Helvetica, Arial, sans-serif\">\n<rect x=\"{}\" y=\"{}\" width=\"{}\" height=\"{}\" fill=\"#0E0E10\"/>\n",
        b.min.x, b.min.y, b.width(), b.height(), b.min.x, b.min.y, b.width(), b.height()
    );
    for (i, r) in scene.devices.iter().enumerate() {
        let d = &dc.devices[i];
        s += &format!(
            "<rect x=\"{}\" y=\"{}\" width=\"{}\" height=\"{}\" rx=\"14\" fill=\"#16161A\" stroke=\"#2A2A31\" stroke-width=\"1.5\"/>\n<text x=\"{}\" y=\"{}\" fill=\"#A4A6AE\" font-size=\"13\" font-weight=\"bold\">{} · {}</text>\n",
            r.min.x, r.min.y, r.width(), r.height(), r.min.x + 14.0, r.min.y + 20.0, esc(&d.name), esc(&d.ipv4)
        );
    }
    if let Some(cm) = conn {
        for (a, bn) in cm.edges() {
            if let (Some(ra), Some(rb)) = (scene.node_of(&a), scene.node_of(&bn)) {
                s += &format!(
                    "<line x1=\"{}\" y1=\"{}\" x2=\"{}\" y2=\"{}\" stroke=\"#A90533\" stroke-width=\"2\" stroke-opacity=\"0.8\"/>\n",
                    ra.center().x,
                    ra.center().y,
                    rb.center().x,
                    rb.center().y
                );
            }
        }
    }
    for (name, r) in &scene.nodes {
        let col = dc.entity_kind(name).map(kind_color).unwrap_or(Color32::GRAY);
        s += &format!(
            "<rect x=\"{}\" y=\"{}\" width=\"{}\" height=\"{}\" rx=\"10\" fill=\"#1F1F24\" stroke=\"{}\" stroke-width=\"2\"/>\n<text x=\"{}\" y=\"{}\" fill=\"#ECECEF\" font-size=\"14\" font-weight=\"bold\">{}</text>\n",
            r.min.x, r.min.y, r.width(), r.height(), hex(col), r.min.x + 12.0, r.min.y + 22.0, esc(name)
        );
        if let Some(p) = dc.entity_port(name) {
            s +=
                &format!("<text x=\"{}\" y=\"{}\" fill=\"#A4A6AE\" font-size=\"11\">:{}</text>\n", r.min.x + 12.0, r.min.y + 39.0, esc(&p));
        }
    }
    if let Some(r) = scene.api {
        let col = hex(nerl_theme::palette::role::API_SERVER);
        s += &format!(
            "<rect x=\"{}\" y=\"{}\" width=\"{}\" height=\"{}\" rx=\"{}\" fill=\"{col}\" fill-opacity=\"0.25\" stroke=\"{col}\"/>\n<text x=\"{}\" y=\"{}\" fill=\"#ECECEF\" font-size=\"11\">API :{}</text>\n",
            r.min.x, r.min.y, r.width(), r.height(), r.height() / 2.0, r.min.x + 10.0, r.center().y + 4.0, esc(&dc.api_endpoint().port)
        );
    }
    for (_, w, r) in &scene.chips {
        let (_, col) = worker_role(dc, w);
        s += &format!(
            "<rect x=\"{}\" y=\"{}\" width=\"{}\" height=\"{}\" rx=\"8\" fill=\"{}\" fill-opacity=\"0.25\" stroke=\"{}\"/>\n<text x=\"{}\" y=\"{}\" fill=\"#ECECEF\" font-size=\"11\">{}</text>\n",
            r.min.x, r.min.y, r.width(), r.height(), hex(col), hex(col), r.min.x + 8.0, r.min.y + 13.0, esc(w)
        );
    }
    s += "</svg>\n";
    s
}
