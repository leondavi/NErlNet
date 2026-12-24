//! Shared pieces of the experiment page: friendly labels, number formatting,
//! the colour of every source piece and a few small widgets.
//!
//! Field titles and values come from the shared [`nerl_model::labels`] layer.

use egui::{Color32, CornerRadius, FontId, Frame, Margin, Response, RichText, Sense, Stroke, Ui, Vec2};
use nerl_model::labels;
use nerl_model::Severity;
use nerl_theme::palette::{self, alpha};
use nerl_theme::{colors, icons, ThemeMode};

/// Display title of a JSON key (shared labels; `piece.*` keys are the
/// experiment-slice context, e.g. `piece.workers` = "Target workers").
pub fn title(key: &str) -> String {
    labels::title(key)
}

/// Tooltip of a JSON key: help text, then the key itself in small print.
pub fn tip(key: &str) -> String {
    labels::tooltip(key)
}

/// Friendly label of an enum value.
pub fn value(field: &str, raw: &str) -> String {
    labels::value(field, raw)
}

/// Friendly transmission precision (`float` → `Float32`).
pub fn precision(raw: &str) -> String {
    labels::value("nerltensorType", raw)
}

/// `12345` → `12,345`.
pub fn int(n: u64) -> String {
    let s = n.to_string();
    let mut out = String::new();
    for (i, ch) in s.chars().enumerate() {
        if i > 0 && (s.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(ch);
    }
    out
}

/// A float count: `≈ 52.5` style, integer when whole.
pub fn count(x: f64) -> String {
    if (x - x.round()).abs() < 1e-9 {
        int(x.round() as u64)
    } else {
        format!("≈{}", int(x.round() as u64))
    }
}

/// Seconds → `45 s`, `3 min 20 s`, `1 h 05 min`.
pub fn duration(secs: f64) -> String {
    let s = secs.round() as u64;
    if s < 60 {
        format!("{s} s")
    } else if s < 3600 {
        format!("{} min {:02} s", s / 60, s % 60)
    } else {
        format!("{} h {:02} min", s / 3600, (s % 3600) / 60)
    }
}

/// Bytes → `812 KB`, `1.4 GB`.
pub fn bytes(b: u64) -> String {
    let f = b as f64;
    if f < 1e3 {
        format!("{b} B")
    } else if f < 1e6 {
        format!("{:.0} KB", f / 1e3)
    } else if f < 1e9 {
        format!("{:.1} MB", f / 1e6)
    } else {
        format!("{:.2} GB", f / 1e9)
    }
}

/// Percentage of `part` in `whole` (`33%`, `0.4%`).
pub fn pct(part: u64, whole: u64) -> String {
    if whole == 0 {
        return "—".into();
    }
    let p = part as f64 * 100.0 / whole as f64;
    if p >= 10.0 || p == 0.0 {
        format!("{p:.0}%")
    } else {
        format!("{p:.1}%")
    }
}

/// Distinct hues for sources (blue and green are kept for the phase types).
const SOURCE_HUES: [Color32; 9] = [
    Color32::from_rgb(0x22, 0xD3, 0xEE),
    Color32::from_rgb(0xF4, 0x72, 0xB6),
    Color32::from_rgb(0xA3, 0xE6, 0x35),
    Color32::from_rgb(0xFB, 0x92, 0x3C),
    Color32::from_rgb(0xA7, 0x8B, 0xFA),
    Color32::from_rgb(0x2D, 0xD4, 0xBF),
    Color32::from_rgb(0xFA, 0xCC, 0x15),
    Color32::from_rgb(0xFB, 0x71, 0x85),
    Color32::from_rgb(0xE8, 0x79, 0xF9),
];

/// Colour of a source (index in the DC); a second slice of the same source
/// in a phase gets a lighter shade.
pub fn source_color(index: usize, repeat: usize) -> Color32 {
    SOURCE_HUES[(index + repeat * 4) % SOURCE_HUES.len()]
}

/// A readable text colour for an accent on the current background.
pub fn ink(ui: &Ui, c: Color32) -> Color32 {
    nerl_theme::palette::ink(nerl_theme::ThemeMode::of_ui(ui), c)
}

pub fn training_color() -> Color32 {
    palette::INFO
}

pub fn prediction_color() -> Color32 {
    palette::SUCCESS
}

pub fn phase_color(phase_type: &str) -> Color32 {
    if phase_type == "training" {
        training_color()
    } else if phase_type == "prediction" {
        prediction_color()
    } else {
        palette::ERROR
    }
}

pub fn phase_icon(phase_type: &str) -> &'static str {
    if phase_type == "prediction" {
        icons::TARGET
    } else {
        icons::BRAIN
    }
}

pub fn severity_color(s: Severity) -> Color32 {
    match s {
        Severity::Error => palette::ERROR,
        Severity::Warning => palette::WARNING,
        Severity::Info => palette::INFO,
    }
}

pub fn severity_icon(s: Severity) -> &'static str {
    match s {
        Severity::Error => icons::WARNING_OCTAGON,
        Severity::Warning => icons::WARNING,
        Severity::Info => icons::INFO,
    }
}

/// Icon of a source `type` code.
pub fn source_type_icon(code: &str) -> &'static str {
    match code {
        "1" => icons::WAVE_SINE,
        "2" => icons::BROADCAST,
        _ => icons::FILE_CSV,
    }
}

/// Short backend name of a worker model.
pub fn backend(w: &nerl_model::Worker) -> &'static str {
    if w.is_torch() {
        "libtorch"
    } else if w.is_onnx() {
        "ONNX"
    } else {
        "OpenNN (legacy)"
    }
}

/// Muted text.
pub fn muted(ui: &Ui, text: impl Into<String>) -> RichText {
    RichText::new(text.into()).color(colors(ThemeMode::of_ui(ui)).text_weak)
}

/// Faint small text.
pub fn faint(ui: &Ui, text: impl Into<String>) -> RichText {
    RichText::new(text.into()).size(11.5).color(colors(ThemeMode::of_ui(ui)).text_faint)
}

/// A form label with the friendly title of `key` and its tooltip.
pub fn field_label(ui: &mut Ui, key: &str) -> Response {
    let c = colors(ThemeMode::of_ui(ui));
    ui.label(RichText::new(title(key)).color(c.text_weak)).on_hover_text(tip(key))
}

/// Numbered section heading: `③ Phases — help`.
pub fn section_heading(ui: &mut Ui, n: usize, text: &str, help: &str) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.horizontal(|ui| {
        step_circle(ui, n, c.accent_ink, true, 22.0);
        ui.add_space(2.0);
        ui.label(RichText::new(text).font(FontId::new(17.0, nerl_theme::fonts::heading_family())).color(c.text));
        if !help.is_empty() {
            ui.add_space(6.0);
            ui.label(RichText::new(help).size(12.5).color(c.text_faint));
        }
    });
    ui.add_space(6.0);
}

/// A numbered circle (filled when `on`).
pub fn step_circle(ui: &mut Ui, n: usize, color: Color32, on: bool, size: f32) -> Response {
    let (rect, resp) = ui.allocate_exact_size(Vec2::splat(size), Sense::hover());
    let p = ui.painter();
    if on {
        p.circle_filled(rect.center(), size * 0.5, alpha(color, 40));
    }
    p.circle_stroke(rect.center(), size * 0.5 - 0.5, Stroke::new(1.3, color));
    p.text(rect.center(), egui::Align2::CENTER_CENTER, n.to_string(), FontId::proportional(size * 0.52), color);
    resp
}

/// Small rounded pill (non-interactive).
///
/// Painted as a single widget so wrapping layouts move it as a whole.
pub fn pill(ui: &mut Ui, text: &str, color: Color32) -> Response {
    let ink = ink(ui, color);
    let g = ui.painter().layout_no_wrap(text.to_string(), FontId::proportional(11.0), ink);
    let (rect, resp) = ui.allocate_exact_size(g.size() + Vec2::new(14.0, 5.0), Sense::hover());
    let p = ui.painter();
    p.rect(rect, CornerRadius::same(9), alpha(color, 26), Stroke::new(1.0, alpha(color, 110)), egui::StrokeKind::Inside);
    p.galley(rect.min + Vec2::new(7.0, 2.5), g, ink);
    resp
}

/// A removable chip; returns true when its × was clicked.
pub fn chip(ui: &mut Ui, text: &str, color: Color32) -> bool {
    let c = colors(ThemeMode::of_ui(ui));
    let ink = ink(ui, color);
    let g = ui.painter().layout_no_wrap(text.to_string(), FontId::proportional(12.0), ink);
    let (rect, _) = ui.allocate_exact_size(g.size() + Vec2::new(30.0, 6.0), Sense::hover());
    let x = egui::Rect::from_center_size(egui::pos2(rect.max.x - 11.0, rect.center().y), Vec2::splat(16.0));
    let xr = ui.interact(x, ui.scope_id().with(("chip-x", text, rect.min.x as i32)), Sense::click()).on_hover_text("Remove");
    nerl_theme::widgets::focus_ring(ui, &xr, 8.0);
    let p = ui.painter();
    p.rect(rect, CornerRadius::same(10), alpha(color, 26), Stroke::new(1.0, alpha(color, 110)), egui::StrokeKind::Inside);
    p.galley(rect.min + Vec2::new(9.0, 3.0), g, ink);
    if xr.hovered() {
        p.circle_filled(x.center(), 7.0, alpha(color, 50));
    }
    p.text(x.center(), egui::Align2::CENTER_CENTER, icons::X, FontId::proportional(10.0), if xr.hovered() { c.text } else { c.text_faint });
    xr.clicked()
}

/// A segmented control over `(value, label)` choices; returns true when changed.
pub fn segmented(ui: &mut Ui, value: &mut String, choices: &[(&str, String)]) -> bool {
    let mut changed = false;
    let c = colors(ThemeMode::of_ui(ui));
    Frame::new().fill(c.raised).corner_radius(CornerRadius::same(9)).inner_margin(Margin::same(2)).show(ui, |ui| {
        ui.spacing_mut().item_spacing.x = 2.0;
        ui.horizontal(|ui| {
            for (v, label) in choices {
                let on = value == v;
                let b = egui::Button::new(RichText::new(label).color(if on { palette::WHITE } else { c.text_weak }))
                    .fill(if on { c.accent } else { Color32::TRANSPARENT })
                    .stroke(Stroke::NONE)
                    .corner_radius(CornerRadius::same(7));
                if ui.add(b).clicked() && !on {
                    *value = v.to_string();
                    changed = true;
                }
            }
        });
    });
    changed
}

/// Quiet icon button with a tooltip.
pub fn icon_button(ui: &mut Ui, icon: &str, tip: &str) -> Response {
    ui.add(egui::Button::new(RichText::new(icon).size(15.0)).frame(false).min_size(Vec2::splat(24.0))).on_hover_text(tip)
}

/// A secondary button with an icon and text.
pub fn action_button(ui: &mut Ui, icon: &str, text: &str, tip: &str) -> Response {
    ui.add(egui::Button::new(format!("{icon}  {text}")).corner_radius(CornerRadius::same(8))).on_hover_text(tip)
}

/// A numeric stepper editing an integer stored as a string. Text that is not
/// a number is shown as an editable red field so nothing is lost.
pub fn int_field(ui: &mut Ui, value: &mut String, min: u64, width: f32, invalid: Option<&str>) -> Response {
    let resp = match value.trim().parse::<u64>() {
        Ok(mut n) => {
            let speed = ((n as f64) / 200.0).max(1.0);
            let r = ui.add_sized(
                [width, 24.0],
                egui::DragValue::new(&mut n)
                    .range(min..=u64::MAX)
                    .speed(speed)
                    .custom_formatter(|v, _| int(v as u64))
                    .custom_parser(|s| s.replace([',', '_', ' '], "").parse::<f64>().ok()),
            );
            if r.changed() {
                *value = n.to_string();
            }
            r
        }
        Err(_) => ui.add_sized([width, 24.0], egui::TextEdit::singleline(value).text_color(palette::ERROR)),
    };
    let bad = invalid.is_some() || value.trim().parse::<u64>().map(|n| n < min).unwrap_or(true);
    if bad {
        let col = if value.trim().parse::<u64>().is_ok() && invalid.is_some() { palette::WARNING } else { palette::ERROR };
        ui.painter().rect_stroke(resp.rect.expand(1.0), CornerRadius::same(6), Stroke::new(1.3, col), egui::StrokeKind::Outside);
    }
    match invalid {
        Some(t) => resp.on_hover_text(t),
        None => resp,
    }
}

/// An empty-state block: icon, title, explanation.
pub fn empty_state(ui: &mut Ui, icon: &str, title: &str, text: &str) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.vertical_centered(|ui| {
        ui.add_space(10.0);
        ui.label(RichText::new(icon).size(30.0).color(c.text_faint));
        ui.label(RichText::new(title).size(15.0).color(c.text));
        ui.label(RichText::new(text).size(12.5).color(c.text_weak));
        ui.add_space(10.0);
    });
}

/// A positive integer string.
pub fn int_ok(s: &str) -> bool {
    s.trim().parse::<u64>().is_ok_and(|n| n > 0)
}

/// `2 errors · 1 warning` (zero counts left out).
pub fn problems(errors: usize, warnings: usize) -> String {
    let plural = |n: usize, w: &str| format!("{n} {w}{}", if n == 1 { "" } else { "s" });
    match (errors, warnings) {
        (0, 0) => "no problems".into(),
        (e, 0) => plural(e, "error"),
        (0, w) => plural(w, "warning"),
        (e, w) => format!("{} · {}", plural(e, "error"), plural(w, "warning")),
    }
}
