//! NerlWorld-specific widgets built on top of `nerl_theme`.

use egui::{Color32, CornerRadius, Frame, Margin, Response, RichText, Sense, Stroke, Ui, Vec2};
use nerl_theme::palette;
use nerl_theme::{colors, Colors, ThemeMode};
use std::path::Path;
use std::time::Duration;

/// The active theme of a `Ui`.
pub fn mode(ui: &Ui) -> ThemeMode {
    if ui.visuals().dark_mode {
        ThemeMode::Dark
    } else {
        ThemeMode::Light
    }
}

pub fn c(ui: &Ui) -> Colors {
    colors(mode(ui))
}

/// Colour of a validation severity.
pub fn severity_color(s: nerl_model::Severity) -> Color32 {
    match s {
        nerl_model::Severity::Error => palette::ERROR,
        nerl_model::Severity::Warning => palette::WARNING,
        nerl_model::Severity::Info => palette::INFO,
    }
}

pub fn severity_label(s: nerl_model::Severity) -> &'static str {
    match s {
        nerl_model::Severity::Error => "error",
        nerl_model::Severity::Warning => "warning",
        nerl_model::Severity::Info => "info",
    }
}

/// A filled status dot; `pulse` animates it for active states.
///
/// The allocation holds the whole pulse ([`STATUS_DOT_EXTENT`] from the
/// centre), so a dot at the edge of a clipped row keeps its full ring.
pub fn status_dot(ui: &mut Ui, color: Color32, pulse: bool) -> Response {
    let (rect, resp) = ui.allocate_exact_size(Vec2::splat(2.0 * STATUS_DOT_EXTENT), Sense::hover());
    let center = rect.center();
    if pulse {
        let p = nerl_theme::anim::pulse(ui.ctx(), 1.6);
        let r = STATUS_DOT_R + 2.5 * p;
        ui.painter()
            .circle_filled(center, r + 1.5, color.gamma_multiply(0.25));
        nerl_theme::anim::keep_alive(ui.ctx());
    }
    ui.painter().circle_filled(center, STATUS_DOT_R, color);
    resp
}

/// Radius of a [`status_dot`].
pub const STATUS_DOT_R: f32 = 4.0;
/// How far a pulsing [`status_dot`] paints from its centre (+1 of margin).
pub const STATUS_DOT_EXTENT: f32 = STATUS_DOT_R + 2.5 + 1.5 + 1.0;

/// A small pill.
pub fn pill(ui: &mut Ui, text: &str, color: Color32) -> Response {
    nerl_theme::widgets::badge(ui, text, color)
}

/// Section caption with optional help on hover.
pub fn section(ui: &mut Ui, title: &str) {
    ui.add_space(4.0);
    nerl_theme::widgets::caption(ui, title);
}

/// A centered "nothing here yet" panel. Returns true if the action was clicked.
pub fn empty_state(ui: &mut Ui, icon: &str, title: &str, body: &str, action: Option<&str>) -> bool {
    let col = c(ui);
    let mut clicked = false;
    ui.vertical_centered(|ui| {
        ui.add_space(40.0);
        ui.label(RichText::new(icon).size(40.0).color(col.text_faint));
        ui.add_space(6.0);
        ui.label(RichText::new(title).size(17.0).strong().color(col.text));
        ui.label(RichText::new(body).color(col.text_weak));
        if let Some(a) = action {
            ui.add_space(10.0);
            clicked = nerl_theme::widgets::primary_button(ui, a).clicked();
        }
    });
    clicked
}

/// An error card with message, suggested fix and optional details.
pub fn error_card(ui: &mut Ui, title: &str, message: &str, hint: &str, details: Option<&str>) {
    let col = c(ui);
    Frame::new()
        .fill(palette::ERROR.gamma_multiply(0.10))
        .stroke(Stroke::new(1.0, palette::ERROR.gamma_multiply(0.6)))
        .corner_radius(CornerRadius::same(10))
        .inner_margin(Margin::same(12))
        .show(ui, |ui| {
            ui.set_width(ui.available_width());
            ui.horizontal(|ui| {
                ui.label(
                    RichText::new(nerl_theme::icons::WARNING)
                        .size(16.0)
                        .color(palette::ERROR),
                );
                ui.label(RichText::new(title).strong().color(col.text));
            });
            if !message.is_empty() {
                ui.label(RichText::new(message).color(col.text));
            }
            if !hint.is_empty() {
                ui.add_space(4.0);
                ui.horizontal_wrapped(|ui| {
                    ui.label(
                        RichText::new("Suggested fix:")
                            .strong()
                            .color(ink(ui, palette::SUCCESS)),
                    );
                    ui.label(RichText::new(hint).color(col.text));
                });
            }
            if let Some(d) = details.filter(|d| !d.trim().is_empty()) {
                ui.collapsing("Details", |ui| {
                    egui::ScrollArea::vertical()
                        .max_height(220.0)
                        .show(ui, |ui| {
                            ui.label(RichText::new(d).monospace().size(11.5));
                        });
                    if ui.small_button("Copy").clicked() {
                        ui.ctx().copy_text(d.to_string());
                    }
                });
            }
        });
}

/// A gentle note box (info / warning).
pub fn note(ui: &mut Ui, color: Color32, text: &str) {
    let col = c(ui);
    Frame::new()
        .fill(color.gamma_multiply(0.10))
        .stroke(Stroke::new(1.0, color.gamma_multiply(0.45)))
        .corner_radius(CornerRadius::same(8))
        .inner_margin(Margin::symmetric(10, 7))
        .show(ui, |ui| {
            ui.set_width(ui.available_width());
            ui.label(RichText::new(text).color(col.text).size(12.5));
        });
}

/// Two-column key/value grid.
pub fn kv_grid(ui: &mut Ui, id: &str, rows: &[(&str, String)]) {
    let col = c(ui);
    egui::Grid::new(id)
        .num_columns(2)
        .spacing([16.0, 5.0])
        .show(ui, |ui| {
            for (k, v) in rows {
                ui.label(RichText::new(*k).color(col.text_weak));
                ui.label(RichText::new(v).color(col.text));
                ui.end_row();
            }
        });
}

/// A path shown compactly with the full path on hover.
///
/// Long paths keep their end (`…/scratch/my_workspace`) and leave room for
/// a couple of buttons after them in the row.
pub fn path_label(ui: &mut Ui, path: &Path) -> Response {
    let col = c(ui);
    let w = (ui.available_width() - PATH_ROW_RESERVE).max(120.0);
    nerl_theme::text::fitted_label_tail(
        ui,
        &crate::paths::display(path),
        egui::FontId::monospace(12.0),
        col.text,
        w,
    )
    .on_hover_text(path.display().to_string())
}

/// A form label for a JSON field: plain title and unit, with the help text
/// and the JSON key on hover (shared labels of `nerl_model::labels`).
pub fn field_label(ui: &mut Ui, key: &str) -> Response {
    let col = c(ui);
    let l = nerl_model::labels::field(key);
    ui.horizontal(|ui| {
        ui.spacing_mut().item_spacing.x = 4.0;
        ui.label(RichText::new(nerl_model::labels::title(key)).color(col.text));
        if !l.unit.is_empty() {
            ui.label(RichText::new(l.unit).size(11.0).color(col.text_weak));
        }
    })
    .response
    .on_hover_text(nerl_model::labels::tooltip(key))
}

/// Fusers of the workspace's fusion collaborations: their predictions are
/// the fused ones (labelled "fused" on the maps and in the results).
pub fn fusers(app: &crate::app::NerlWorldApp) -> std::collections::HashSet<String> {
    app.configs
        .dc
        .as_ref()
        .map(|d| {
            d.value
                .collaborations
                .iter()
                .filter(|c| c.paradigm == "fusion")
                .flat_map(|c| c.roles.fuser.clone().unwrap_or_default())
                .collect()
        })
        .unwrap_or_default()
}

/// Room kept after a [`path_label`] for the row's buttons.
pub const PATH_ROW_RESERVE: f32 = 130.0;

/// A copyable command line.
pub fn command_line(ui: &mut Ui, cmd: &str) {
    let col = c(ui);
    ui.horizontal(|ui| {
        Frame::new()
            .fill(col.raised)
            .corner_radius(CornerRadius::same(6))
            .inner_margin(Margin::symmetric(8, 4))
            .show(ui, |ui| {
                ui.label(RichText::new(cmd).monospace().size(12.0).color(col.text));
            });
        if ui
            .small_button("Copy")
            .on_hover_text("Copy to clipboard")
            .clicked()
        {
            ui.ctx().copy_text(cmd.to_string());
        }
    });
}

/// "1h 02m 05s" / "3m 07s" / "12.4s".
pub fn fmt_duration(d: Duration) -> String {
    let s = d.as_secs_f64();
    if s >= 3600.0 {
        format!(
            "{}h {:02}m {:02}s",
            (s / 3600.0) as u64,
            ((s % 3600.0) / 60.0) as u64,
            (s % 60.0) as u64
        )
    } else if s >= 60.0 {
        format!("{}m {:02}s", (s / 60.0) as u64, (s % 60.0) as u64)
    } else {
        format!("{s:.1}s")
    }
}

/// Optional metric formatting ("—" when missing).
pub fn fmt_opt(v: Option<f64>, digits: usize) -> String {
    v.map(|x| format!("{x:.digits$}"))
        .unwrap_or_else(|| "—".into())
}

/// A horizontal segmented control. Returns true when the value changed.
pub fn segmented<T: PartialEq + Copy>(ui: &mut Ui, value: &mut T, options: &[(T, &str)]) -> bool {
    let mut changed = false;
    ui.horizontal(|ui| {
        ui.spacing_mut().item_spacing.x = 2.0;
        for (v, label) in options {
            if ui.selectable_label(*value == *v, *label).clicked() && *value != *v {
                *value = *v;
                changed = true;
            }
        }
    });
    changed
}

/// Open a folder or file with the OS (Finder / xdg-open), detached.
pub fn open_in_os(path: &Path) {
    let opener = if cfg!(target_os = "macos") {
        "open"
    } else {
        "xdg-open"
    };
    let _ = std::process::Command::new(opener).arg(path).spawn();
}

/// A thin progress bar with label.
pub fn progress(ui: &mut Ui, fraction: f32, label: &str) {
    let col = c(ui);
    ui.add(
        egui::ProgressBar::new(fraction.clamp(0.0, 1.0))
            .desired_height(8.0)
            .fill(col.accent)
            .corner_radius(CornerRadius::same(4)),
    );
    if !label.is_empty() {
        ui.label(RichText::new(label).size(11.5).color(col.text_weak));
    }
}

/// A readable text colour for an accent on the current theme's panels.
pub fn ink(ui: &Ui, color: Color32) -> Color32 {
    nerl_theme::palette::ink(nerl_theme::ThemeMode::of_ui(ui), color)
}

/// A small modal asking before a destructive action. `Some(true)`: confirmed,
/// `Some(false)`: cancelled (button, Esc or a click outside), `None`: still open.
pub fn confirm(
    ctx: &egui::Context,
    id: &str,
    title: &str,
    body: &str,
    action: &str,
) -> Option<bool> {
    let col = nerl_theme::colors(nerl_theme::ThemeMode::of(ctx));
    let mut answer = None;
    let r = egui::Modal::new(egui::Id::unique(id))
        .backdrop_color(Color32::from_black_alpha(150))
        .show(ctx, |ui| {
            ui.set_width(420.0);
            ui.label(RichText::new(title).size(17.0).strong().color(col.text));
            ui.add_space(6.0);
            ui.add(egui::Label::new(RichText::new(body).color(col.text_weak)).wrap());
            ui.add_space(12.0);
            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                if nerl_theme::widgets::primary_button(ui, action).clicked() {
                    answer = Some(true);
                }
                if ui.button("Keep it running").clicked() {
                    answer = Some(false);
                }
            });
        });
    if answer.is_none() && r.should_close() {
        answer = Some(false);
    }
    answer
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn durations() {
        assert_eq!(fmt_duration(Duration::from_millis(12_400)), "12.4s");
        assert_eq!(fmt_duration(Duration::from_secs(187)), "3m 07s");
        assert_eq!(fmt_duration(Duration::from_secs(3725)), "1h 02m 05s");
        assert_eq!(fmt_opt(None, 2), "—");
        assert_eq!(fmt_opt(Some(0.12345), 3), "0.123");
    }

    #[test]
    fn confirm_stays_open_until_answered() {
        for dark in [true, false] {
            let answer =
                nerl_theme::text::headless_frames(dark, egui::vec2(1440.0, 900.0), 3, |ui| {
                    confirm(
                        ui.ctx(),
                        "t-confirm",
                        "Stop the run on the host?",
                        "This cannot be undone.",
                        "Stop on host",
                    )
                });
            assert_eq!(answer, None);
        }
    }
}
