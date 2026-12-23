//! Step 1 – the dataset card: CSV file with a background scan (rows, columns,
//! header row, numeric check, preview), features / labels with suggestions
//! from the scan, label names as chips, experiment type and batch size.

use super::common::{self, faint, field_label, int, muted, pill};
use super::{Env, ExperimentView};
use egui::{Align, CornerRadius, Frame, Layout, Margin, RichText, Ui};
use nerl_model::experiment_plan::{scan_csv, CsvScan};
use nerl_model::{defs, Experiment, Scalar};
use nerl_theme::palette;
use nerl_theme::{colors, icons, widgets as tw, ThemeMode};
use std::sync::mpsc::{channel, Receiver, TryRecvError};
use std::time::{Duration, SystemTime};

const PREVIEW_ROWS: usize = 5;
/// Width of the label column of the form grids (column + spacing).
const LABEL_COL: f32 = 166.0;

/// Background CSV scan, cached per path and modification time.
#[derive(Default)]
pub struct Scanner {
    path: String,
    stamp: Option<(SystemTime, u64)>,
    rx: Option<Receiver<Result<CsvScan, String>>>,
    result: Option<Result<CsvScan, String>>,
    checked: Option<std::time::Instant>,
}

fn stamp(path: &str) -> Option<(SystemTime, u64)> {
    let m = std::fs::metadata(path).ok()?;
    m.is_file().then(|| (m.modified().unwrap_or(SystemTime::UNIX_EPOCH), m.len()))
}

impl Scanner {
    /// Start / refresh the scan for `path` and collect a finished result.
    pub fn poll(&mut self, ctx: &egui::Context, path: &str) {
        let p = path.trim();
        let recheck = self.checked.is_none_or(|t| t.elapsed() > Duration::from_secs(2));
        if p != self.path || (recheck && self.rx.is_none()) {
            self.checked = Some(std::time::Instant::now());
            let st = stamp(p);
            if p != self.path || st != self.stamp {
                self.path = p.to_string();
                self.stamp = st;
                self.result = None;
                self.rx = None;
                if st.is_some() {
                    self.start();
                }
            }
        }
        if let Some(rx) = &self.rx {
            match rx.try_recv() {
                Ok(r) => {
                    self.result = Some(r);
                    self.rx = None;
                }
                Err(TryRecvError::Empty) => ctx.request_repaint_after(Duration::from_millis(80)),
                Err(TryRecvError::Disconnected) => self.rx = None,
            }
        }
    }

    fn start(&mut self) {
        let (tx, rx) = channel();
        let path = self.path.clone();
        std::thread::spawn(move || {
            let _ = tx.send(scan_csv(std::path::Path::new(&path), PREVIEW_ROWS).map_err(|e| e.to_string()));
        });
        self.rx = Some(rx);
    }

    pub fn rescan(&mut self) {
        self.stamp = stamp(&self.path);
        self.result = None;
        if self.stamp.is_some() {
            self.start();
        }
    }

    pub fn scan(&self) -> Option<&CsvScan> {
        self.result.as_ref().and_then(|r| r.as_ref().ok())
    }

    pub fn busy(&self) -> bool {
        self.rx.is_some()
    }

    pub fn error(&self) -> Option<&str> {
        self.result.as_ref().and_then(|r| r.as_ref().err()).map(String::as_str)
    }

    pub fn exists(&self) -> bool {
        self.stamp.is_some()
    }
}

fn label_names(e: &Experiment) -> Vec<String> {
    e.headers_names.split(',').map(|s| s.trim().to_string()).filter(|s| !s.is_empty()).collect()
}

/// The dataset card.
pub fn card(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment, env: &Env) {
    tw::card(ui, None, |ui| {
        ui.set_min_width(ui.available_width());
        let full = ui.available_width();
        let field_w = (full - 190.0).clamp(160.0, 520.0);
        egui::Grid::new("exp-dataset").num_columns(2).spacing([16.0, 10.0]).min_col_width(150.0).show(ui, |ui| {
            field_label(ui, "experimentName");
            ui.add(egui::TextEdit::singleline(&mut e.name).desired_width(field_w).hint_text("my_experiment"));
            ui.end_row();

            field_label(ui, "experimentType");
            let shown = if e.experiment_type.is_empty() { "—".to_string() } else { common::value("experimentType", &e.experiment_type) };
            egui::ComboBox::from_id_salt("exp-type").selected_text(shown).width(220.0).show_ui(ui, |ui| {
                for t in defs::EXPERIMENT_TYPES {
                    if ui.selectable_label(e.experiment_type == *t, common::value("experimentType", t)).clicked() {
                        e.experiment_type = t.to_string();
                        e.has_experiment_type = true;
                    }
                }
            });
            ui.end_row();

            field_label(ui, "batchSize");
            ui.horizontal(|ui| {
                let mismatch = !env.dc_batch.is_empty() && e.batch_size.text.trim() != env.dc_batch.trim();
                let warn = mismatch.then(|| format!("The cluster batch size is {} — both must match", env.dc_batch));
                common::int_field(ui, &mut e.batch_size.text, 1, 90.0, warn.as_deref());
                ui.label(faint(ui, "samples per batch"));
                if mismatch && ui.small_button(format!("Use cluster value {}", env.dc_batch)).clicked() {
                    e.batch_size = Scalar { text: env.dc_batch.clone(), numeric: e.batch_size.numeric || e.batch_size.text.is_empty() };
                }
            });
            ui.end_row();

            field_label(ui, "csvFilePath");
            ui.horizontal(|ui| {
                ui.add(
                    egui::TextEdit::singleline(&mut e.csv_file_path)
                        .desired_width((field_w - 140.0).max(140.0))
                        .hint_text("/data/train.csv"),
                );
                if ui.button(format!("{} Browse", icons::FOLDER_OPEN)).on_hover_text("Choose the CSV file").clicked() {
                    if let Some(p) = rfd::FileDialog::new().add_filter("CSV", &["csv", "txt"]).pick_file() {
                        e.csv_file_path = p.display().to_string();
                    }
                }
                if v.scanner.exists() && common::icon_button(ui, icons::ARROWS_CLOCKWISE, "Scan the file again").clicked() {
                    v.scanner.rescan();
                }
            });
            ui.end_row();
        });
        // outside the grid so the status pills can wrap freely
        ui.add_space(6.0);
        ui.horizontal(|ui| {
            ui.add_space(LABEL_COL);
            ui.vertical(|ui| scan_status(v, ui, e));
        });
        ui.add_space(10.0);
        egui::Grid::new("exp-dataset-2").num_columns(2).spacing([16.0, 10.0]).min_col_width(150.0).show(ui, |ui| {
            field_label(ui, "numOfFeatures");
            ui.horizontal(|ui| {
                common::int_field(ui, &mut e.num_of_features, 1, 70.0, None);
                ui.add_space(14.0);
                field_label(ui, "numOfLabels");
                common::int_field(ui, &mut e.num_of_labels, 1, 70.0, None);
            });
            ui.end_row();

            if let Some(s) = v.scanner.scan() {
                let f = e.num_of_features.trim().parse::<usize>().unwrap_or(0);
                let l = e.num_of_labels.trim().parse::<usize>().unwrap_or(0);
                ui.label("");
                ui.horizontal_wrapped(|ui| {
                    if f + l == s.columns {
                        ui.label(
                            RichText::new(format!("{} {} + {} = {} columns of the file", icons::CHECK, f, l, s.columns))
                                .size(12.0)
                                .color(common::ink(ui, palette::SUCCESS)),
                        );
                    } else if f + l > s.columns {
                        ui.label(
                            RichText::new(format!("{} {} + {} columns needed but the file has {}", icons::WARNING, f, l, s.columns))
                                .size(12.0)
                                .color(palette::ERROR),
                        );
                    } else {
                        ui.label(
                            RichText::new(format!("{} {} of {} columns used — the rest is ignored", icons::INFO, f + l, s.columns))
                                .size(12.0)
                                .color(common::ink(ui, palette::WARNING)),
                        );
                    }
                    if f + l != s.columns
                        && l > 0
                        && s.columns > l
                        && ui.small_button(format!("Use {} features + {} labels", s.columns - l, l)).clicked()
                    {
                        e.num_of_features = (s.columns - l).to_string();
                    }
                });
                ui.end_row();
            }

            field_label(ui, "headersNames");
            label_chips(v, ui, e);
            ui.end_row();
        });
        if let Some(s) = v.scanner.scan().cloned() {
            ui.add_space(8.0);
            preview(ui, e, &s);
        }
    });
}

fn scan_status(v: &mut ExperimentView, ui: &mut Ui, e: &Experiment) {
    let path = e.csv_file_path.trim();
    ui.horizontal_wrapped(|ui| {
        if path.is_empty() {
            ui.label(faint(ui, "Pick the dataset: numeric columns, features first, then labels."));
        } else if v.scanner.busy() {
            ui.spinner();
            ui.label(faint(ui, "Scanning the file…"));
        } else if let Some(err) = v.scanner.error() {
            ui.label(RichText::new(format!("{} Could not read the file: {err}", icons::WARNING)).size(12.0).color(palette::ERROR));
        } else if let Some(s) = v.scanner.scan() {
            pill(ui, &format!("{} data rows", int(s.data_rows)), palette::CYAN);
            pill(ui, &format!("{} columns", s.columns), palette::CYAN);
            if s.has_header {
                pill(ui, "header row detected", palette::INFO)
                    .on_hover_text("The first row has names; rows are counted from the first data row (row 0)");
            } else {
                pill(ui, "no header row", palette::INFO).on_hover_text("Row 0 is the first line of the file");
            }
            if s.all_numeric() {
                pill(ui, &format!("{} numeric", icons::CHECK), palette::SUCCESS)
                    .on_hover_text(format!("First {} rows checked", int(s.inspected_rows as u64)));
            } else {
                pill(ui, &format!("{} non-numeric cells", s.non_numeric_cells), palette::ERROR)
                    .on_hover_text("Nerlnet streams numbers only — clean the dataset first");
            }
            if s.ragged_rows > 0 {
                pill(ui, &format!("{} rows with a different column count", s.ragged_rows), palette::WARNING);
            }
        } else {
            ui.label(
                RichText::new(format!("{} Not found on this computer", icons::INFO)).size(12.0).color(common::ink(ui, palette::WARNING)),
            )
            .on_hover_text(
                "The path is read on the machine running the API server. Enter the number of data rows to plan the phases anyway.",
            );
            ui.label(faint(ui, "Data rows:"));
            ui.add(egui::DragValue::new(&mut v.manual_rows).speed(100.0).range(0..=u64::MAX))
                .on_hover_text("Number of data rows of the file (header excluded), used for the dataset map and Auto-plan");
        }
    });
}

fn label_chips(v: &mut ExperimentView, ui: &mut Ui, e: &mut Experiment) {
    let mut names = label_names(e);
    let mut changed = false;
    ui.vertical(|ui| {
        ui.horizontal_wrapped(|ui| {
            ui.spacing_mut().item_spacing = egui::vec2(5.0, 5.0);
            let mut remove = None;
            for (i, n) in names.iter().enumerate() {
                if common::chip(ui, n, palette::AMBER) {
                    remove = Some(i);
                }
            }
            if let Some(i) = remove {
                names.remove(i);
                changed = true;
            }
            let r = ui.add(egui::TextEdit::singleline(&mut v.new_label).desired_width(110.0).hint_text("+ add name"));
            if r.lost_focus() && ui.input(|i| i.key_pressed(egui::Key::Enter)) {
                for n in v.new_label.split(',').map(str::trim).filter(|s| !s.is_empty()) {
                    names.push(n.to_string());
                }
                v.new_label.clear();
                changed = true;
                r.request_focus();
            }
        });
        let l = e.num_of_labels.trim().parse::<usize>().unwrap_or(0);
        ui.horizontal_wrapped(|ui| {
            if names.len() == l && l > 0 {
                ui.label(faint(ui, format!("{} one name per label column", icons::CHECK)));
            } else if !names.is_empty() {
                ui.label(
                    RichText::new(format!("{} names for {} label columns", names.len(), l))
                        .size(11.5)
                        .color(common::ink(ui, palette::WARNING)),
                );
            } else {
                ui.label(faint(ui, "Names of the label columns (used in statistics and plots)"));
            }
            if let Some(s) = v.scanner.scan() {
                if s.has_header && l > 0 && s.header.len() >= l {
                    let from_csv: Vec<String> = s.header[s.header.len() - l..].to_vec();
                    if from_csv != names && ui.small_button("Use the CSV header names").on_hover_text(from_csv.join(", ")).clicked() {
                        names = from_csv;
                        changed = true;
                    }
                }
            }
        });
    });
    if changed {
        e.headers_names = names.join(",");
    }
}

fn preview(ui: &mut Ui, e: &Experiment, s: &CsvScan) {
    let c = colors(ThemeMode::of_ui(ui));
    let f = e.num_of_features.trim().parse::<usize>().unwrap_or(0);
    let l = e.num_of_labels.trim().parse::<usize>().unwrap_or(0);
    let feature_col = palette::CYAN;
    let label_col = palette::AMBER;
    ui.horizontal(|ui| {
        ui.label(muted(ui, format!("{}  First rows", icons::TABLE)));
        ui.with_layout(Layout::right_to_left(Align::Center), |ui| {
            if s.columns > f + l {
                pill(ui, &format!("ignored {}", s.columns - f - l), c.text_faint);
            }
            pill(ui, &format!("labels {l}"), label_col);
            pill(ui, &format!("features {f}"), feature_col);
        });
    });
    let max_cols = 14.min(s.columns);
    Frame::new().fill(c.raised).corner_radius(CornerRadius::same(10)).inner_margin(Margin::same(8)).show(ui, |ui| {
        ui.set_min_width(ui.available_width());
        egui::ScrollArea::horizontal().id_salt("exp-preview").show(ui, |ui| {
            egui::Grid::new("exp-preview-grid").striped(true).spacing([14.0, 4.0]).show(ui, |ui| {
                ui.label(faint(ui, "row"));
                for ci in 0..max_cols {
                    let name = s.header.get(ci).cloned().unwrap_or_else(|| format!("col {}", ci + 1));
                    let col = if ci < f {
                        feature_col
                    } else if ci < f + l {
                        label_col
                    } else {
                        c.text_faint
                    };
                    ui.label(RichText::new(trunc(&name, 12)).size(11.5).strong().color(common::ink(ui, col))).on_hover_text(name);
                }
                if s.columns > max_cols {
                    ui.label(faint(ui, format!("+{}", s.columns - max_cols)));
                }
                ui.end_row();
                for (ri, row) in s.preview.iter().enumerate() {
                    ui.label(faint(ui, ri.to_string()));
                    for ci in 0..max_cols {
                        let cell = row.get(ci).map(String::as_str).unwrap_or("");
                        let col = if ci >= f + l { c.text_faint } else { c.text_weak };
                        ui.label(RichText::new(trunc(cell, 10)).monospace().size(11.5).color(col));
                    }
                    ui.end_row();
                }
            });
        });
    });
}

fn trunc(s: &str, n: usize) -> String {
    if s.chars().count() <= n {
        s.to_string()
    } else {
        format!("{}…", s.chars().take(n - 1).collect::<String>())
    }
}
