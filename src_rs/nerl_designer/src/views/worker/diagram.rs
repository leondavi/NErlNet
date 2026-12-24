//! Layer-stack diagram: capsule chips joined by arrows annotated with the
//! tensor shape flowing between layers.

use egui::{pos2, vec2, Align2, Color32, FontId, Rect, Sense, Stroke, Ui};
use nerl_theme::paint::{self, Capsule, Dash, Edge};
use nerl_theme::{palette, ThemeMode};

/// One block of the diagram.
pub struct Block {
    pub title: String,
    pub shape: String,
    pub color: Color32,
    pub warn: bool,
    /// Small note shown on the incoming arrow (e.g. "flatten").
    pub note: Option<String>,
}

pub fn opennn_color(layer_type: &str) -> Color32 {
    use palette::role;
    match layer_type {
        "1" | "8" | "10" => palette::CYAN,
        "2" | "19" | "20" => role::API_SERVER,
        "3" | "11" => role::CLIENT,
        "4" | "15" | "9" => role::ROUTER,
        "5" => palette::CRIMSON,
        "6" | "7" => palette::AMBER,
        "12" | "13" | "17" | "18" => palette::VIOLET,
        "14" | "16" => role::FED_CLIENT,
        _ => role::DEVICE,
    }
}

pub fn torch_color(cat: nerl_model::torch_spec::Category) -> Color32 {
    use nerl_model::torch_spec::Category::*;
    use palette::role;
    match cat {
        Linear => role::CLIENT,
        Convolution => role::API_SERVER,
        Pooling => role::ROUTER,
        Normalization => palette::CYAN,
        Dropout => role::DEVICE,
        Reshape => role::DEVICE,
        Embedding => palette::AMBER,
        Recurrent => palette::AMBER,
        Attention => palette::VIOLET,
        Activation => role::FED_CLIENT,
    }
}

/// Draw the diagram; returns the clicked block.
pub fn show(ui: &mut Ui, input: &str, blocks: &[Block], selected: Option<usize>) -> Option<usize> {
    let mode = ThemeMode::of_ui(ui);
    let c = nerl_theme::colors(mode);
    let (bw, bh, gap) = (132.0, 46.0, 58.0);
    let width = (90.0 + blocks.len() as f32 * (bw + gap)).max(ui.available_width());
    let mut clicked = None;
    egui::ScrollArea::horizontal().id_salt("diagram").show(ui, |ui| {
        let (rect, _) = ui.allocate_exact_size(vec2(width, bh + 44.0), Sense::hover());
        let p = ui.painter();
        let y = rect.min.y + 14.0 + bh / 2.0;
        // input marker
        let inp = Rect::from_center_size(pos2(rect.min.x + 36.0, y), vec2(56.0, 26.0));
        p.rect(inp, 13, palette::alpha(palette::CYAN, 26), Stroke::new(1.0, palette::alpha(palette::CYAN, 140)), egui::StrokeKind::Inside);
        p.text(inp.center(), Align2::CENTER_CENTER, "input", FontId::proportional(10.5), palette::ink(mode, palette::CYAN));
        p.text(pos2(inp.center().x, inp.max.y + 14.0), Align2::CENTER_CENTER, input, FontId::monospace(10.0), c.text_faint);
        let mut prev = inp;
        let phase = nerl_theme::anim::phase(ui.ctx(), 2.4);
        for (i, b) in blocks.iter().enumerate() {
            let x = rect.min.x + 90.0 + i as f32 * (bw + gap) + gap * 0.5;
            let r = Rect::from_min_size(pos2(x, y - bh / 2.0), vec2(bw, bh));
            let a = pos2(prev.max.x + 4.0, y);
            let z = pos2(r.min.x - 4.0, y);
            paint::edge(
                p,
                [a, a + vec2(14.0, 0.0), z - vec2(14.0, 0.0), z],
                &Edge {
                    color: palette::alpha(palette::CYAN, 160),
                    width: 1.4,
                    dash: Dash::Solid,
                    arrow: true,
                    flow: Some((phase, 1)),
                    bidirectional: false,
                    glow: false,
                },
            );
            if let Some(n) = &b.note {
                p.text(pos2((a.x + z.x) / 2.0, y - 10.0), Align2::CENTER_CENTER, n, FontId::proportional(9.0), palette::INFO);
            }
            let resp = ui.interact(r, ui.scope_id().with(("blk", i)), Sense::click());
            nerl_theme::widgets::focus_ring(ui, &resp, r.height() / 2.0);
            let hover = nerl_theme::anim::hover(ui.ctx(), resp.id, resp.hovered());
            let out = paint::capsule(
                p,
                r,
                &c,
                mode.is_dark(),
                &Capsule {
                    role: if b.warn { palette::ERROR } else { b.color },
                    icon: "",
                    title: &b.title,
                    subtitle: "",
                    hover,
                    selected: selected == Some(i),
                    pulse: None,
                    status: None,
                    progress: None,
                    dashed: false,
                    zoom: 0.85,
                    lod_scale: 1.0,
                },
            );
            let (_, cut) = nerl_theme::text::fit_text(
                p,
                pos2(r.center().x, r.max.y + 13.0),
                Align2::CENTER_CENTER,
                &b.shape,
                FontId::monospace(10.5),
                c.text_weak,
                bw + gap - 10.0,
            );
            let resp = if out.truncated || cut { resp.on_hover_text(format!("{}  →  {}", b.title, b.shape)) } else { resp };
            if resp.clicked() {
                clicked = Some(i);
            }
            prev = r;
        }
    });
    clicked
}
