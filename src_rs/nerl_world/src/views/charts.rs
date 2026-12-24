//! On-screen charts (egui_plot + custom painters) shared by Results, Run and Compare.
//!
//! Rules: one y axis per chart, 2px lines, legend when there are two or more
//! series, colours follow the entity in a fixed order (see `chart_style`).

use super::widgets::c;
use crate::chart_style::{on_sequential, sequential_color, series_color};
use crate::results::model::PhaseResults;
use egui::{CornerRadius, RichText, Sense, Ui, Vec2};
use egui_plot::{Bar, BarChart, Line, Plot, PlotPoints};

/// Options of the loss chart.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct LossOptions {
    /// Moving-average window (1 = raw).
    pub smoothing: usize,
    pub log_y: bool,
    pub mean_only: bool,
}

impl Default for LossOptions {
    fn default() -> Self {
        LossOptions {
            smoothing: 1,
            log_y: false,
            mean_only: false,
        }
    }
}

/// Trailing moving average that skips missing values.
pub fn smooth(values: &[Option<f64>], window: usize) -> Vec<[f64; 2]> {
    let w = window.max(1);
    let mut out = Vec::new();
    for i in 0..values.len() {
        let lo = i.saturating_sub(w - 1);
        let win: Vec<f64> = values[lo..=i].iter().flatten().copied().collect();
        if values[i].is_some() && !win.is_empty() {
            out.push([i as f64, win.iter().sum::<f64>() / win.len() as f64]);
        }
    }
    out
}

/// Mean loss across workers per batch index.
pub fn mean_curve(phase: &PhaseResults) -> Vec<Option<f64>> {
    let len = phase.loss.values().map(Vec::len).max().unwrap_or(0);
    (0..len)
        .map(|i| {
            let v: Vec<f64> = phase
                .loss
                .values()
                .filter_map(|s| s.get(i).copied().flatten())
                .collect();
            (!v.is_empty()).then(|| v.iter().sum::<f64>() / v.len() as f64)
        })
        .collect()
}

fn log_transform(points: Vec<[f64; 2]>, log: bool) -> Vec<[f64; 2]> {
    if !log {
        return points;
    }
    points
        .into_iter()
        .filter(|p| p[1] > 0.0)
        .map(|p| [p[0], p[1].log10()])
        .collect()
}

/// Loss per batch for every worker of a training phase.
pub fn loss_plot(ui: &mut Ui, id: &str, phase: &PhaseResults, opts: &LossOptions, height: f32) {
    let dark = ui.visuals().dark_mode;
    let log = opts.log_y;
    let shown: Vec<(String, egui::Color32)> = if opts.mean_only {
        vec![("mean of workers".to_string(), series_color(0, dark))]
    } else {
        phase
            .loss
            .keys()
            .enumerate()
            .map(|(i, w)| (w.clone(), series_color(i, dark)))
            .collect()
    };
    let inline_legend = legend_fits(&shown);
    let mut plot = Plot::new(id).height(if inline_legend {
        height
    } else {
        (height - KEY_MAX_H - 8.0).max(140.0)
    });
    if inline_legend {
        plot = plot.legend(crate::chart_style::legend());
    }
    plot.x_axis_label("Batch")
        .y_axis_label(if log { "log₁₀ loss" } else { "Loss" })
        .allow_scroll(false)
        .show(ui, |plot| {
            if opts.mean_only {
                let pts = log_transform(smooth(&mean_curve(phase), opts.smoothing), log);
                plot.line(
                    Line::new("mean of workers", PlotPoints::from(pts))
                        .color(series_color(0, dark))
                        .width(2.0),
                );
            } else {
                for (i, (worker, values)) in phase.loss.iter().enumerate() {
                    let pts = log_transform(smooth(values, opts.smoothing), log);
                    plot.line(
                        Line::new(worker.clone(), PlotPoints::from(pts))
                            .color(series_color(i, dark))
                            .width(2.0),
                    );
                }
            }
        });
    if !inline_legend {
        series_key(ui, id, &shown);
    }
}

/// Most entries the plot's own legend shows; past that (or with long
/// names) the series are listed in a compact key under the plot instead, so
/// the legend never covers the plot or spills out of its card.
pub const LEGEND_MAX: usize = 8;
/// Longest name the plot's own legend shows.
pub const LEGEND_MAX_CHARS: usize = 28;
/// Height of the key under a plot.
pub const KEY_MAX_H: f32 = 58.0;

/// Whether the plot's own legend fits (few, short names).
pub fn legend_fits(series: &[(String, egui::Color32)]) -> bool {
    series.len() <= LEGEND_MAX
        && series
            .iter()
            .all(|(n, _)| n.chars().count() <= LEGEND_MAX_CHARS)
}

/// A compact, scrollable key of `series` (colour dot + elided name, full
/// name on hover) under a plot.
pub fn series_key(ui: &mut Ui, id: &str, series: &[(String, egui::Color32)]) {
    let faint = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui)).text_weak;
    egui::ScrollArea::vertical()
        .id_salt((id, "key"))
        .max_height(KEY_MAX_H)
        .auto_shrink([false, true])
        .show(ui, |ui| {
            ui.horizontal_wrapped(|ui| {
                ui.spacing_mut().item_spacing = egui::vec2(12.0, 4.0);
                for (name, color) in series {
                    // one measured widget per entry (dot + elided name) so the row wraps
                    let f = nerl_theme::text::fit_galley(
                        ui.painter(),
                        name,
                        egui::FontId::proportional(11.0),
                        faint,
                        200.0,
                    );
                    let (r, resp) = ui.allocate_exact_size(
                        egui::vec2(12.0 + f.width(), f.size().y.max(12.0)),
                        egui::Sense::hover(),
                    );
                    ui.painter().circle_filled(
                        egui::pos2(r.min.x + 4.0, r.center().y),
                        3.5,
                        *color,
                    );
                    let truncated = f.truncated;
                    ui.painter().galley(
                        egui::pos2(r.min.x + 12.0, r.center().y - f.size().y / 2.0),
                        f.galley,
                        faint,
                    );
                    if truncated {
                        resp.on_hover_text(name);
                    }
                }
            });
        });
}

/// Category axis labels shortened to the slot each category gets on a plot
/// as wide as `ui` (about 7 px per character of the tick font).
fn category_labels(ui: &Ui, categories: &[String]) -> Vec<String> {
    let slot = (ui.available_width() - 70.0).max(60.0) / categories.len().max(1) as f32;
    let max_chars = ((slot - 12.0) / 7.0).floor().max(3.0) as usize;
    categories
        .iter()
        .map(|c| elide_chars(c, max_chars))
        .collect()
}

/// `text` cut to `max` characters with a trailing `…`.
pub fn elide_chars(text: &str, max: usize) -> String {
    if text.chars().count() <= max {
        text.to_string()
    } else {
        let mut s: String = text.chars().take(max.saturating_sub(1)).collect();
        s.push('…');
        s
    }
}

/// Grouped bars: one group per category, one bar per series (fixed colours).
pub fn grouped_bars(
    ui: &mut Ui,
    id: &str,
    categories: &[String],
    series: &[(&str, Vec<f64>)],
    y_label: &str,
    height: f32,
) {
    let dark = ui.visuals().dark_mode;
    let n = series.len().max(1) as f64;
    let width = 0.8 / n;
    Plot::new(id)
        .height(height)
        .legend(crate::chart_style::legend())
        .y_axis_label(y_label)
        .allow_scroll(false)
        .allow_zoom(false)
        .allow_drag(false)
        .x_axis_formatter({
            // each label gets its own slot (elided, full name on the bar's hover)
            let cats = category_labels(ui, categories);
            move |m, _| {
                let i = m.value.round();
                if (m.value - i).abs() < 1e-6 && i >= 0.0 {
                    cats.get(i as usize).cloned().unwrap_or_default()
                } else {
                    String::new()
                }
            }
        })
        .show(ui, |plot| {
            for (si, (name, values)) in series.iter().enumerate() {
                let offset = (si as f64 - (n - 1.0) / 2.0) * width;
                let bars: Vec<Bar> = values
                    .iter()
                    .enumerate()
                    .map(|(i, v)| {
                        Bar::new(i as f64 + offset, *v)
                            .width(width * 0.92)
                            .name(categories.get(i).cloned().unwrap_or_default())
                    })
                    .collect();
                plot.bar_chart(BarChart::new(name.to_string(), bars).color(series_color(si, dark)));
            }
        });
}

/// One bar per category, coloured like that category's series elsewhere
/// (e.g. the run's dot in the comparison table). `fmt` formats y ticks.
pub fn category_bars(
    ui: &mut Ui,
    id: &str,
    categories: &[String],
    values: &[f64],
    y_label: &str,
    height: f32,
    fmt: fn(f64) -> String,
) {
    let dark = ui.visuals().dark_mode;
    Plot::new(id)
        .height(height)
        .y_axis_label(y_label)
        .allow_scroll(false)
        .allow_zoom(false)
        .allow_drag(false)
        .include_y(0.0)
        .y_grid_spacer(bar_grid_spacer)
        .y_axis_formatter(move |m, _| fmt(m.value))
        .x_axis_formatter({
            // each label gets its own slot (elided, full name on the bar's hover)
            let cats = category_labels(ui, categories);
            move |m, _| {
                let i = m.value.round();
                if (m.value - i).abs() < 1e-6 && i >= 0.0 {
                    cats.get(i as usize).cloned().unwrap_or_default()
                } else {
                    String::new()
                }
            }
        })
        .show(ui, |plot| {
            for (i, (cat, v)) in categories.iter().zip(values).enumerate() {
                plot.bar_chart(
                    BarChart::new(
                        cat.clone(),
                        vec![Bar::new(i as f64, *v).width(0.6).name(cat.clone())],
                    )
                    .color(series_color(i, dark)),
                );
            }
        });
}

/// Y grid of the bar charts: one "nice" step (1, 2, 2.5 or 5 × 10ⁿ) giving
/// about five labelled lines. egui_plot's default spacer labels only steps
/// that are far enough apart on screen, which on a short chart leaves a
/// 0..1 accuracy axis with the single label "0.00".
fn bar_grid_spacer(input: egui_plot::GridInput) -> Vec<egui_plot::GridMark> {
    nice_marks(input.bounds.0, input.bounds.1, 5.0)
}

/// Grid marks between `lo` and `hi` at a nice step of about `(hi - lo) / target`.
fn nice_marks(lo: f64, hi: f64, target: f64) -> Vec<egui_plot::GridMark> {
    let span = hi - lo;
    if !span.is_finite() || span <= 0.0 {
        return Vec::new();
    }
    let raw = span / target.max(1.0);
    let mag = 10f64.powf(raw.log10().floor());
    let step = [1.0, 2.0, 2.5, 5.0, 10.0]
        .iter()
        .map(|m| m * mag)
        .find(|s| *s >= raw)
        .unwrap_or(10.0 * mag);
    let (first, last) = ((lo / step).ceil() as i64, (hi / step).floor() as i64);
    (first..=last)
        .map(|i| egui_plot::GridMark {
            value: i as f64 * step,
            step_size: step,
        })
        .collect()
}

/// 2×2 confusion matrices, one small multiple per (worker, class).
pub fn confusion_grid(ui: &mut Ui, phase: &PhaseResults) {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let mut workers: Vec<String> = phase.confusion.iter().map(|e| e.worker.clone()).collect();
    workers.sort();
    workers.dedup();
    let mut classes: Vec<String> = phase.confusion.iter().map(|e| e.class.clone()).collect();
    classes.sort();
    classes.dedup();
    let cell = 40.0;
    egui::ScrollArea::horizontal().id_salt("confusion_scroll").show(ui, |ui| {
        egui::Grid::new("confusion_grid").spacing([18.0, 14.0]).show(ui, |ui| {
            ui.label("");
            for cl in &classes {
                ui.label(RichText::new(cl).strong().color(col.text));
            }
            ui.end_row();
            for w in &workers {
                ui.label(RichText::new(w).strong().color(col.text));
                for cl in &classes {
                    match phase.confusion.iter().find(|e| &e.worker == w && &e.class == cl) {
                        Some(entry) => {
                            let total: f64 = entry.matrix.iter().flatten().sum::<f64>().max(1.0);
                            let (rect, resp) = ui.allocate_exact_size(Vec2::splat(cell * 2.0 + 2.0), Sense::hover());
                            let p = ui.painter_at(rect);
                            for (r, row) in entry.matrix.iter().enumerate().take(2) {
                                for (k, v) in row.iter().enumerate().take(2) {
                                    let t = v / total;
                                    let cr = egui::Rect::from_min_size(rect.min + Vec2::new(k as f32 * (cell + 2.0), r as f32 * (cell + 2.0)), Vec2::splat(cell));
                                    p.rect_filled(cr, CornerRadius::same(4), sequential_color(t, dark));
                                    p.text(cr.center(), egui::Align2::CENTER_CENTER, format!("{v:.0}"), egui::FontId::monospace(12.0), on_sequential(t, dark));
                                }
                            }
                            if let Some((tn, fp, fn_, tp)) = entry.counts() {
                                resp.on_hover_text(format!("{w} · class {cl}\nTN {tn:.0}   FP {fp:.0}\nFN {fn_:.0}   TP {tp:.0}\nrows: true 0/1 · columns: predicted 0/1"));
                            }
                        }
                        None => {
                            ui.label("—");
                        }
                    }
                }
                ui.end_row();
            }
        });
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn series_key_wraps_inside_its_width() {
        let names: Vec<(String, egui::Color32)> = (0..25)
            .map(|i| {
                (
                    format!("worker_c{i}_convolutional_residual_network_v2"),
                    egui::Color32::RED,
                )
            })
            .collect();
        let width = nerl_theme::text::headless(true, |ui| {
            ui.allocate_ui(egui::vec2(600.0, 400.0), |ui| {
                ui.set_width(600.0);
                series_key(ui, "k", &names);
                ui.min_rect().width()
            })
            .inner
        });
        assert!(width <= 601.0, "key is {width} wide");
        assert!(!legend_fits(&names));
    }

    #[test]
    fn long_category_labels_are_elided() {
        assert_eq!(elide_chars("baseline", 10), "baseline");
        assert_eq!(
            elide_chars("fp16_wire_bf16_model_long_variant_label", 8),
            "fp16_wi…"
        );
        let labels = nerl_theme::text::headless(true, |ui| {
            category_labels(
                ui,
                &[
                    "fp16_wire_bf16_model_long_variant_label".into(),
                    "baseline".into(),
                    "x".repeat(60),
                ],
            )
        });
        // three categories on a 1440 px wide ui: each label fits its slot
        let slot = (1440.0 - 70.0) / 3.0;
        for l in labels {
            assert!(l.chars().count() as f32 * 7.0 <= slot, "{l}");
        }
    }
    use indexmap::IndexMap;

    #[test]
    fn smoothing_and_mean() {
        let v = vec![Some(4.0), None, Some(2.0), Some(0.0)];
        assert_eq!(smooth(&v, 1), vec![[0.0, 4.0], [2.0, 2.0], [3.0, 0.0]]);
        assert_eq!(smooth(&v, 2), vec![[0.0, 4.0], [2.0, 2.0], [3.0, 1.0]]);
        let mut loss = IndexMap::new();
        loss.insert("a".to_string(), vec![Some(1.0), Some(3.0)]);
        loss.insert("b".to_string(), vec![Some(3.0)]);
        let p = PhaseResults {
            loss,
            ..Default::default()
        };
        assert_eq!(mean_curve(&p), vec![Some(2.0), Some(3.0)]);
    }
}

// ---------------------------------------------------------------------------
// Premium line chart: toolbar (smoothing, raw overlay, log scale, series
// selection, reset), hover tooltips with exact values, crosshair, markers
// (e.g. phase boundaries) and exports (CSV / SVG / PNG of just this chart).
// ---------------------------------------------------------------------------

/// Smoothing applied to every series.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
pub enum Smooth {
    #[default]
    Raw,
    /// Exponential moving average.
    Ema,
    /// Trailing moving window.
    Window,
}

/// Per-chart view options (kept in egui memory, keyed by the chart id).
#[derive(Clone, Debug, PartialEq)]
pub struct ChartOpts {
    pub smooth: Smooth,
    /// EMA alpha (0..1, smaller = smoother) or window length.
    pub strength: f32,
    pub show_raw: bool,
    pub log_y: bool,
    pub hidden: Vec<String>,
}

impl Default for ChartOpts {
    fn default() -> Self {
        ChartOpts {
            smooth: Smooth::Raw,
            strength: 0.3,
            show_raw: true,
            log_y: false,
            hidden: Vec::new(),
        }
    }
}

/// One named series of (x, y) points.
#[derive(Clone, Debug, PartialEq)]
pub struct Series {
    pub name: String,
    pub points: Vec<[f64; 2]>,
}

/// Exponential moving average of the y values.
pub fn ema(points: &[[f64; 2]], alpha: f64) -> Vec<[f64; 2]> {
    let a = alpha.clamp(0.01, 1.0);
    let mut acc: Option<f64> = None;
    points
        .iter()
        .map(|p| {
            let v = match acc {
                None => p[1],
                Some(prev) => prev + a * (p[1] - prev),
            };
            acc = Some(v);
            [p[0], v]
        })
        .collect()
}

/// Trailing moving-window average of the y values.
pub fn window(points: &[[f64; 2]], len: usize) -> Vec<[f64; 2]> {
    let w = len.max(1);
    (0..points.len())
        .map(|i| {
            let lo = i.saturating_sub(w - 1);
            let slice = &points[lo..=i];
            [
                points[i][0],
                slice.iter().map(|p| p[1]).sum::<f64>() / slice.len() as f64,
            ]
        })
        .collect()
}

/// Apply the chart's smoothing.
pub fn smoothed(points: &[[f64; 2]], opts: &ChartOpts) -> Vec<[f64; 2]> {
    match opts.smooth {
        Smooth::Raw => points.to_vec(),
        Smooth::Ema => ema(points, opts.strength as f64),
        Smooth::Window => window(points, (opts.strength * 50.0).round().max(2.0) as usize),
    }
}

/// Series as CSV (`x,<series…>`; union of x values).
pub fn series_csv(x_label: &str, series: &[Series]) -> String {
    let mut xs: Vec<f64> = series
        .iter()
        .flat_map(|s| s.points.iter().map(|p| p[0]))
        .collect();
    xs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    xs.dedup();
    let mut out = format!(
        "{},{}\n",
        crate::results::export::csv_field(x_label),
        series
            .iter()
            .map(|s| crate::results::export::csv_field(&s.name))
            .collect::<Vec<_>>()
            .join(",")
    );
    for x in xs {
        let row: Vec<String> = series
            .iter()
            .map(|s| {
                s.points
                    .iter()
                    .find(|p| p[0] == x)
                    .map(|p| p[1].to_string())
                    .unwrap_or_default()
            })
            .collect();
        out.push_str(&format!("{x},{}\n", row.join(",")));
    }
    out
}

/// Save a PNG of `rect` (logical points) from the next rendered frame.
pub fn screenshot_region(ctx: &egui::Context, rect: egui::Rect, path: std::path::PathBuf) {
    let ppp = ctx.pixels_per_point();
    ctx.request_screenshot(move |img| {
        let [w, h] = img.resolution();
        let x0 = ((rect.min.x * ppp).max(0.0) as usize).min(w);
        let y0 = ((rect.min.y * ppp).max(0.0) as usize).min(h);
        let x1 = ((rect.max.x * ppp) as usize).min(w);
        let y1 = ((rect.max.y * ppp) as usize).min(h);
        if x1 <= x0 || y1 <= y0 {
            return;
        }
        let mut bytes = Vec::with_capacity((x1 - x0) * (y1 - y0) * 4);
        for y in y0..y1 {
            for x in x0..x1 {
                bytes.extend_from_slice(&img.pixels()[y * w + x].to_array());
            }
        }
        if let Some(buf) = image::RgbaImage::from_raw((x1 - x0) as u32, (y1 - y0) as u32, bytes) {
            if let Some(dir) = path.parent() {
                let _ = std::fs::create_dir_all(dir);
            }
            let _ = buf.save(&path);
        }
    });
}

/// A titled line chart with toolbar, tooltips, markers and exports.
/// `export_dir` is where "PNG"/"SVG"/"CSV" are written (a save dialog is used when `None`).
#[allow(clippy::too_many_arguments)]
pub fn series_chart(
    ui: &mut Ui,
    id: &str,
    title: &str,
    x_label: &str,
    y_label: &str,
    series: &[Series],
    markers: &[(f64, String)],
    height: f32,
    export_dir: Option<&std::path::Path>,
    allow_smoothing: bool,
) {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let mem_id = egui::Id::unique(("nerlworld_chart", id));
    let mut opts: ChartOpts = ui.ctx().data(|d| d.get_temp(mem_id)).unwrap_or_default();
    let mut reset = false;
    let mut export: Option<&str> = None;
    ui.horizontal_wrapped(|ui| {
        ui.label(RichText::new(title).strong().color(col.text));
        ui.add_space(8.0);
        if allow_smoothing {
            egui::ComboBox::from_id_salt((id, "smooth"))
                .selected_text(match opts.smooth {
                    Smooth::Raw => "raw",
                    Smooth::Ema => "EMA",
                    Smooth::Window => "moving window",
                })
                .width(110.0)
                .show_ui(ui, |ui| {
                    ui.selectable_value(&mut opts.smooth, Smooth::Raw, "raw");
                    ui.selectable_value(&mut opts.smooth, Smooth::Ema, "EMA");
                    ui.selectable_value(&mut opts.smooth, Smooth::Window, "moving window");
                });
            if opts.smooth != Smooth::Raw {
                let label = if opts.smooth == Smooth::Ema {
                    "α"
                } else {
                    "window"
                };
                ui.add(
                    egui::Slider::new(&mut opts.strength, 0.02..=1.0)
                        .show_value(false)
                        .text(label),
                )
                .on_hover_text(match opts.smooth {
                    Smooth::Ema => format!("EMA α = {:.2} (smaller is smoother)", opts.strength),
                    _ => format!(
                        "window = {} points",
                        (opts.strength * 50.0).round().max(2.0)
                    ),
                });
                ui.checkbox(&mut opts.show_raw, "raw");
            }
        }
        ui.checkbox(&mut opts.log_y, "log");
        if series.len() > 1 {
            ui.menu_button(
                format!(
                    "series {}/{}",
                    series.len() - opts.hidden.len().min(series.len()),
                    series.len()
                ),
                |ui| {
                    for s in series {
                        let mut on = !opts.hidden.contains(&s.name);
                        if ui.checkbox(&mut on, &s.name).changed() {
                            if on {
                                opts.hidden.retain(|h| h != &s.name);
                            } else {
                                opts.hidden.push(s.name.clone());
                            }
                        }
                    }
                    ui.separator();
                    if ui.button("all").clicked() {
                        opts.hidden.clear();
                    }
                },
            );
        }
        reset = ui
            .small_button("reset view")
            .on_hover_text("Also: double-click the chart")
            .clicked();
        ui.menu_button("export", |ui| {
            for kind in ["PNG", "SVG", "CSV"] {
                if ui.button(kind).clicked() {
                    export = Some(kind);
                    ui.close();
                }
            }
        });
    });
    let transform = |p: [f64; 2]| -> Option<[f64; 2]> {
        if opts.log_y {
            (p[1] > 0.0).then(|| [p[0], p[1].log10()])
        } else {
            Some(p)
        }
    };
    let y_axis = if opts.log_y {
        format!("log₁₀ {y_label}")
    } else {
        y_label.to_string()
    };
    let log = opts.log_y;
    let shown: Vec<(String, egui::Color32)> = series
        .iter()
        .enumerate()
        .filter(|(_, s)| !opts.hidden.contains(&s.name))
        .map(|(i, s)| (s.name.clone(), crate::chart_style::series_color(i, dark)))
        .collect();
    let inline_legend = legend_fits(&shown);
    let key_h = if inline_legend { 0.0 } else { KEY_MAX_H + 8.0 };
    let mut plot = Plot::new(id)
        .height((height.min(ui.available_height().max(160.0)) - key_h).max(140.0))
        .x_axis_label(x_label)
        .y_axis_label(y_axis.clone())
        .show_crosshair(true)
        .allow_scroll(false)
        .label_formatter(move |pos| {
            let (name, p) = match pos {
                egui_plot::HoverPosition::NearDataPoint {
                    plot_name,
                    position,
                    ..
                } => (Some(*plot_name), position),
                egui_plot::HoverPosition::Elsewhere { position } => (None, position),
            };
            let y = if log { 10f64.powf(p.y) } else { p.y };
            Some(match name {
                Some(n) if !n.is_empty() => format!("{n}\nx = {:.3}\ny = {:.5}", p.x, y),
                _ => format!("x = {:.3}\ny = {:.5}", p.x, y),
            })
        });
    if inline_legend {
        plot = plot.legend(crate::chart_style::legend());
    }
    if reset {
        plot = plot.reset();
    }
    let resp = plot.show(ui, |pu| {
        for (x, label) in markers {
            pu.vline(
                egui_plot::VLine::new(label.clone(), *x)
                    .color(col.text_faint.gamma_multiply(0.8))
                    .width(1.0)
                    .style(egui_plot::LineStyle::dashed_loose()),
            );
        }
        for (i, s) in series.iter().enumerate() {
            if opts.hidden.contains(&s.name) {
                continue;
            }
            let color = crate::chart_style::series_color(i, dark);
            if opts.smooth != Smooth::Raw && opts.show_raw {
                let raw: Vec<[f64; 2]> = s.points.iter().filter_map(|p| transform(*p)).collect();
                pu.line(
                    Line::new(format!("{} (raw)", s.name), PlotPoints::from(raw))
                        .color(color.gamma_multiply(0.25))
                        .width(1.0)
                        .allow_hover(false),
                );
            }
            let pts: Vec<[f64; 2]> = smoothed(&s.points, &opts)
                .into_iter()
                .filter_map(transform)
                .collect();
            pu.line(
                Line::new(s.name.clone(), PlotPoints::from(pts))
                    .color(color)
                    .width(2.0),
            );
        }
    });
    if !inline_legend {
        series_key(ui, id, &shown);
    }
    if let Some(kind) = export {
        let stem: String = id
            .chars()
            .map(|ch| if ch.is_ascii_alphanumeric() { ch } else { '_' })
            .collect();
        let target = |ext: &str| -> Option<std::path::PathBuf> {
            match export_dir {
                Some(d) => Some(d.join(format!("{stem}.{ext}"))),
                None => rfd::FileDialog::new()
                    .set_file_name(format!("{stem}.{ext}"))
                    .save_file(),
            }
        };
        let visible: Vec<Series> = series
            .iter()
            .filter(|s| !opts.hidden.contains(&s.name))
            .cloned()
            .collect();
        match kind {
            "PNG" => {
                if let Some(p) = target("png") {
                    screenshot_region(ui.ctx(), resp.response.rect.expand(4.0), p);
                }
            }
            "SVG" => {
                if let Some(p) = target("svg") {
                    let data: Vec<(String, Vec<[f64; 2]>)> = visible
                        .iter()
                        .map(|s| (s.name.clone(), smoothed(&s.points, &opts)))
                        .collect();
                    let _ = crate::config::write_atomic(
                        &p,
                        &crate::results::export::line_chart_svg(title, x_label, y_label, &data),
                    );
                }
            }
            _ => {
                if let Some(p) = target("csv") {
                    let _ = crate::config::write_atomic(&p, &series_csv(x_label, &visible));
                }
            }
        }
    }
    ui.ctx().data_mut(|d| d.insert_temp(mem_id, opts));
}

#[cfg(test)]
mod chart_tests {
    use super::*;

    #[test]
    fn ema_window_and_csv() {
        let pts = vec![[0.0, 0.0], [1.0, 10.0], [2.0, 10.0]];
        assert_eq!(ema(&pts, 0.5), vec![[0.0, 0.0], [1.0, 5.0], [2.0, 7.5]]);
        assert_eq!(window(&pts, 2), vec![[0.0, 0.0], [1.0, 5.0], [2.0, 10.0]]);
        let opts = ChartOpts {
            smooth: Smooth::Raw,
            ..Default::default()
        };
        assert_eq!(smoothed(&pts, &opts), pts);
        let csv = series_csv(
            "batch",
            &[
                Series {
                    name: "w1".into(),
                    points: vec![[0.0, 1.0], [1.0, 2.0]],
                },
                Series {
                    name: "w,2".into(),
                    points: vec![[1.0, 3.0]],
                },
            ],
        );
        assert_eq!(csv, "batch,w1,\"w,2\"\n0,1,\n1,2,3\n");
    }

    #[test]
    fn bar_grid_has_a_few_nice_labelled_steps() {
        let values = |m: Vec<egui_plot::GridMark>| m.iter().map(|g| g.value).collect::<Vec<_>>();
        // accuracy axis 0..~1: 0, 0.25, 0.5, 0.75, 1
        let acc = nice_marks(-0.05, 1.0, 5.0);
        assert_eq!(values(acc.clone()), vec![0.0, 0.25, 0.5, 0.75, 1.0]);
        assert!(acc.iter().all(|g| g.step_size == 0.25));
        // bytes 0..1.7 MB: steps of 0.5 MB
        assert_eq!(
            values(nice_marks(0.0, 1.7e6, 5.0)),
            vec![0.0, 5e5, 1e6, 1.5e6]
        );
        assert!(nice_marks(1.0, 1.0, 4.0).is_empty());
        assert!(nice_marks(0.0, f64::NAN, 4.0).is_empty());
    }
}
