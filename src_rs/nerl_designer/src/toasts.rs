//! Transient notifications shown in the bottom-right corner.

use nerl_theme::palette;
use std::time::{Duration, Instant};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    Success,
    Info,
    Warning,
    Error,
}

struct Toast {
    kind: Kind,
    text: String,
    born: Instant,
}

#[derive(Default)]
pub struct Toasts {
    items: Vec<Toast>,
}

impl Toasts {
    pub fn push(&mut self, kind: Kind, text: impl Into<String>) {
        self.items.push(Toast { kind, text: text.into(), born: Instant::now() });
        if self.items.len() > 6 {
            self.items.remove(0);
        }
    }

    pub fn success(&mut self, t: impl Into<String>) {
        self.push(Kind::Success, t)
    }
    pub fn info(&mut self, t: impl Into<String>) {
        self.push(Kind::Info, t)
    }
    pub fn warn(&mut self, t: impl Into<String>) {
        self.push(Kind::Warning, t)
    }
    pub fn error(&mut self, t: impl Into<String>) {
        self.push(Kind::Error, t)
    }

    /// Draw the stack in the bottom-right corner, `inset` away from the
    /// window's right and bottom edges (so it never covers side panels).
    pub fn show(&mut self, ctx: &egui::Context, inset: egui::Vec2) {
        let life = |k: Kind| Duration::from_millis(if k == Kind::Error { 6000 } else { 3000 });
        self.items.retain(|t| t.born.elapsed() < life(t.kind));
        if self.items.is_empty() {
            return;
        }
        let c = nerl_theme::colors(if ctx.global_style().visuals.dark_mode {
            nerl_theme::ThemeMode::Dark
        } else {
            nerl_theme::ThemeMode::Light
        });
        egui::Area::new(egui::Id::unique("toasts"))
            .anchor(egui::Align2::RIGHT_BOTTOM, -inset)
            .order(egui::Order::Foreground)
            .interactable(false)
            .show(ctx, |ui| {
                for t in &self.items {
                    // fade out during the last 400 ms
                    let left = life(t.kind).saturating_sub(t.born.elapsed()).as_secs_f32();
                    ui.set_opacity((left / 0.4).clamp(0.0, 1.0));
                    let (icon, color) = match t.kind {
                        Kind::Success => ("\u{E182}", palette::SUCCESS),
                        Kind::Info => ("\u{E2CE}", palette::INFO),
                        Kind::Warning => ("\u{E4E0}", palette::WARNING),
                        Kind::Error => ("\u{E4F8}", palette::ERROR),
                    };
                    egui::Frame::new()
                        .fill(c.raised)
                        .stroke(egui::Stroke::new(1.0, color.gamma_multiply(0.6)))
                        .corner_radius(egui::CornerRadius::same(9))
                        .inner_margin(egui::Margin::symmetric(12, 8))
                        .show(ui, |ui| {
                            ui.set_max_width(420.0);
                            ui.horizontal(|ui| {
                                ui.label(egui::RichText::new(icon).color(color).strong());
                                ui.label(egui::RichText::new(&t.text).color(c.text));
                            });
                        });
                    ui.add_space(6.0);
                }
            });
        ctx.request_repaint_after(Duration::from_millis(40));
    }
}
