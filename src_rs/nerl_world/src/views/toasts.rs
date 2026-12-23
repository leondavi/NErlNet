//! Transient notifications in the top-right corner.

use egui::{Color32, CornerRadius, Frame, Margin, RichText, Stroke};
use nerl_theme::palette;
use std::time::{Duration, Instant};

/// Seconds of fade-out at the end of a notification's life.
const FADE_S: f32 = 0.6;

struct Toast {
    text: String,
    color: Color32,
    icon: &'static str,
    until: Instant,
}

#[derive(Default)]
pub struct Toasts {
    items: Vec<Toast>,
}

impl Toasts {
    fn push(&mut self, text: String, color: Color32, icon: &'static str, secs: u64) {
        self.items.push(Toast {
            text,
            color,
            icon,
            until: Instant::now() + Duration::from_secs(secs),
        });
        if self.items.len() > 5 {
            self.items.remove(0);
        }
    }

    pub fn info(&mut self, t: impl Into<String>) {
        self.push(t.into(), palette::INFO, nerl_theme::icons::INFO, 3);
    }
    pub fn ok(&mut self, t: impl Into<String>) {
        self.push(
            t.into(),
            palette::SUCCESS,
            nerl_theme::icons::CHECK_CIRCLE,
            3,
        );
    }
    pub fn warn(&mut self, t: impl Into<String>) {
        self.push(t.into(), palette::WARNING, nerl_theme::icons::WARNING, 5);
    }
    pub fn error(&mut self, t: impl Into<String>) {
        self.push(t.into(), palette::ERROR, nerl_theme::icons::X_CIRCLE, 8);
    }

    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }

    /// Draw the newest notification inline (status bar). It fades out and is
    /// never drawn over page content; click to dismiss.
    pub fn show_inline(&mut self, ui: &mut egui::Ui) {
        let now = Instant::now();
        self.items.retain(|t| t.until > now);
        let Some(t) = self.items.last() else { return };
        let left = t.until.saturating_duration_since(now).as_secs_f32();
        let fade = (left / FADE_S).clamp(0.0, 1.0);
        let c = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui));
        let more = self.items.len() - 1;
        let resp = Frame::new()
            .fill(t.color.gamma_multiply(0.14 * fade))
            .stroke(Stroke::new(1.0, t.color.gamma_multiply(0.6 * fade)))
            .corner_radius(CornerRadius::same(8))
            .inner_margin(Margin::symmetric(8, 1))
            .show(ui, |ui| {
                ui.horizontal(|ui| {
                    ui.label(
                        RichText::new(t.icon)
                            .color(t.color.gamma_multiply(fade))
                            .size(12.0),
                    );
                    // long messages are elided (full text on hover)
                    let room = (ui.ctx().content_rect().width() * 0.35).clamp(160.0, 460.0);
                    nerl_theme::text::fitted_label(
                        ui,
                        &t.text,
                        egui::FontId::proportional(11.5),
                        c.text.gamma_multiply(fade),
                        room,
                    );
                    if more > 0 {
                        ui.label(
                            RichText::new(format!("+{more}"))
                                .color(c.text_faint)
                                .size(11.0),
                        );
                    }
                });
            })
            .response
            .interact(egui::Sense::click())
            .on_hover_text(format!("{}\n(click to dismiss)", t.text));
        if resp.clicked() {
            self.items.pop();
        }
        ui.ctx().request_repaint_after(Duration::from_millis(60));
    }
}
