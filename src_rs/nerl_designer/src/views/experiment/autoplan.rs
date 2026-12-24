//! The Auto-plan dialog: choose the train / prediction split, the sources and
//! how they feed the workers, and get phases whose slices are made of whole
//! batches and never overlap. Also hosts the simpler "Regenerate from
//! cluster" template, with an explanation of what it does.

use super::common::{self, faint, int, pct};
use super::Env;
use egui::{CornerRadius, Pos2, Rect, RichText, Sense, Stroke, Ui, Vec2};
use nerl_model::experiment_plan::{self as plan, AutoPlanSpec, PlanSource};
use nerl_model::{defs, Experiment};
use nerl_theme::palette::{self, alpha};
use nerl_theme::{colors, icons, widgets as tw, ThemeMode};

/// How the sources of a phase feed the workers.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Assign {
    AllWorkers,
    PerClient,
    Split,
}

impl Assign {
    fn label(self) -> &'static str {
        match self {
            Assign::AllWorkers => "Every source → all workers",
            Assign::PerClient => "One source per client",
            Assign::Split => "Workers split evenly across sources",
        }
    }
}

/// Dialog state.
pub struct AutoPlan {
    rows: u64,
    rows_from_scan: bool,
    skip: u64,
    train_pct: u32,
    do_train: bool,
    do_pred: bool,
    train_sources: Vec<String>,
    pred_sources: Vec<String>,
    pred_same: bool,
    train_mode: Assign,
    pred_mode: Assign,
    precision: String,
    template_batches: u64,
    show_template: bool,
    /// Set when the user applied a plan.
    pub applied: bool,
}

impl AutoPlan {
    pub fn new(e: &Experiment, env: &Env, manual_rows: u64) -> AutoPlan {
        let csv: Vec<String> =
            env.sources.iter().filter(|s| s.type_code == "0" || s.type_code.is_empty()).map(|s| s.name.clone()).collect();
        let srcs = if csv.is_empty() { env.sources.iter().map(|s| s.name.clone()).collect() } else { csv };
        let precision = e.phases.iter().flat_map(|p| &p.pieces).find_map(|sp| sp.nerltensor_type.clone()).unwrap_or_else(|| "float".into());
        AutoPlan {
            rows: env.total_rows.unwrap_or(manual_rows),
            rows_from_scan: env.total_rows.is_some() && manual_rows == 0,
            skip: 0,
            train_pct: 80,
            do_train: true,
            do_pred: true,
            train_sources: srcs.clone(),
            pred_sources: srcs,
            pred_same: true,
            train_mode: if env.clients.len() > 1 && env.sources.len() > 1 { Assign::PerClient } else { Assign::AllWorkers },
            pred_mode: Assign::AllWorkers,
            precision,
            template_batches: 100,
            show_template: false,
            applied: false,
        }
    }

    /// Rows to remember as "entered by hand" after applying.
    pub fn rows_for_manual(&self, current: u64, scanned: bool) -> u64 {
        if scanned {
            current
        } else {
            self.rows
        }
    }

    fn sources_for(&self, names: &[String], mode: Assign, env: &Env) -> Vec<PlanSource> {
        let n = names.len();
        let mut out: Vec<PlanSource> = names.iter().map(|s| PlanSource { source: s.clone(), workers: Vec::new() }).collect();
        if n == 0 {
            return out;
        }
        match mode {
            Assign::AllWorkers => out.iter_mut().for_each(|p| p.workers = env.workers.clone()),
            Assign::PerClient => {
                for (k, (_, ws)) in env.clients.iter().enumerate() {
                    out[k % n].workers.extend(ws.iter().cloned());
                }
            }
            Assign::Split => {
                let per = env.workers.len().div_ceil(n).max(1);
                for (i, p) in out.iter_mut().enumerate() {
                    p.workers = env.workers.iter().skip(i * per).take(per).cloned().collect();
                }
            }
        }
        out
    }

    fn spec(&self, e: &Experiment, env: &Env) -> AutoPlanSpec {
        let pred_names = if self.pred_same { &self.train_sources } else { &self.pred_sources };
        let pred_mode = if self.pred_same { self.train_mode } else { self.pred_mode };
        AutoPlanSpec {
            total_rows: self.rows,
            skip_rows: self.skip,
            batch_size: plan::batch_size(e).unwrap_or(0),
            train_percent: if self.do_pred { self.train_pct } else { 100 },
            training: if self.do_train { self.sources_for(&self.train_sources, self.train_mode, env) } else { Vec::new() },
            prediction: if self.do_pred { self.sources_for(pred_names, pred_mode, env) } else { Vec::new() },
            nerltensor_type: self.precision.clone(),
            training_name: "training_phase".into(),
            prediction_name: "prediction_phase".into(),
        }
    }

    /// Show the dialog; returns false once it should close.
    pub fn show(&mut self, ctx: &egui::Context, e: &mut Experiment, env: &Env) -> bool {
        let mut keep = true;
        let r = egui::Modal::new(egui::Id::unique("exp-autoplan")).backdrop_color(egui::Color32::from_black_alpha(150)).show(ctx, |ui| {
            let c = colors(ThemeMode::of_ui(ui));
            ui.set_width(640.0_f32.min(ctx.content_rect().width() - 80.0));
            ui.horizontal(|ui| {
                ui.label(RichText::new(icons::MAGIC_WAND).size(20.0).color(c.accent_ink));
                ui.label(RichText::new("Auto-plan the phases").size(18.0).strong());
            });
            ui.label(faint(ui, "Creates a training and a prediction phase over consecutive, non-overlapping rows made of whole batches. The current phases are replaced (undo with Ctrl/⌘+Z)."));
            ui.add_space(8.0);
            egui::ScrollArea::vertical().max_height(ctx.content_rect().height() - 220.0).show(ui, |ui| {
                self.form(ui, e, env);
            });
            ui.add_space(8.0);
            let spec = self.spec(e, env);
            let ok = spec.batch_size > 0 && spec.total_rows > spec.skip_rows && (self.do_train || self.do_pred) && plan::auto_plan_batches(&spec) != (0, 0);
            ui.horizontal(|ui| {
                ui.add_enabled_ui(ok, |ui| {
                    if tw::primary_button(ui, &format!("{}  Replace phases", icons::CHECK)).clicked() {
                        e.phases = plan::auto_plan(&spec);
                        self.applied = true;
                        keep = false;
                    }
                });
                if ui.button("Cancel").clicked() {
                    keep = false;
                }
                if !ok {
                    ui.label(RichText::new("Enter the dataset rows and pick at least one source").size(12.0).color(common::ink(ui, palette::WARNING)));
                }
            });
        });
        if r.should_close() {
            keep = false;
        }
        keep
    }

    fn form(&mut self, ui: &mut Ui, e: &mut Experiment, env: &Env) {
        let c = colors(ThemeMode::of_ui(ui));
        let bs = plan::batch_size(e).unwrap_or(0);
        egui::Grid::new("exp-ap-grid").num_columns(2).spacing([16.0, 10.0]).min_col_width(150.0).show(ui, |ui| {
            ui.label(RichText::new("Data rows").color(c.text_weak));
            ui.horizontal(|ui| {
                if ui.add(egui::DragValue::new(&mut self.rows).speed(100.0).custom_formatter(|v, _| int(v as u64))).changed() {
                    self.rows_from_scan = false;
                }
                ui.label(faint(ui, if self.rows_from_scan { "from the CSV scan" } else { "header row excluded" }));
            });
            ui.end_row();
            ui.label(RichText::new("Skip the first").color(c.text_weak));
            ui.horizontal(|ui| {
                ui.add(egui::DragValue::new(&mut self.skip).speed(10.0).range(0..=self.rows));
                ui.label(faint(ui, "rows"));
            });
            ui.end_row();
            ui.label(RichText::new("Batch size").color(c.text_weak));
            let avail = self.rows.saturating_sub(self.skip).checked_div(bs).unwrap_or(0);
            ui.label(faint(ui, format!("{bs} samples → {} whole batches available", int(avail))));
            ui.end_row();
            ui.label(RichText::new("Phases").color(c.text_weak));
            ui.horizontal(|ui| {
                ui.checkbox(&mut self.do_train, RichText::new("Training").color(common::ink(ui, common::training_color())));
                ui.checkbox(&mut self.do_pred, RichText::new("Prediction").color(common::ink(ui, common::prediction_color())));
            });
            ui.end_row();
            if self.do_train && self.do_pred {
                ui.label(RichText::new("Training / prediction").color(c.text_weak));
                ui.horizontal(|ui| {
                    ui.add(egui::Slider::new(&mut self.train_pct, 50..=95).step_by(5.0).suffix("% training"));
                    for p in [70u32, 80, 90] {
                        if ui.selectable_label(self.train_pct == p, format!("{p}/{}", 100 - p)).clicked() {
                            self.train_pct = p;
                        }
                    }
                });
                ui.end_row();
            }
            if self.do_train {
                ui.label(RichText::new("Training sources").color(c.text_weak));
                source_picker(ui, "ap-train", env, &mut self.train_sources, &mut self.train_mode);
                ui.end_row();
            }
            if self.do_pred {
                ui.label(RichText::new("Prediction sources").color(c.text_weak));
                ui.vertical(|ui| {
                    if self.do_train {
                        ui.checkbox(&mut self.pred_same, "Same sources and workers as training");
                    }
                    if !self.pred_same || !self.do_train {
                        source_picker(ui, "ap-pred", env, &mut self.pred_sources, &mut self.pred_mode);
                    }
                });
                ui.end_row();
            }
            common::field_label(ui, "nerltensorType");
            egui::ComboBox::from_id_salt("ap-precision").selected_text(common::precision(&self.precision)).show_ui(ui, |ui| {
                for t in defs::NERLTENSOR_TYPES {
                    ui.selectable_value(&mut self.precision, t.to_string(), common::precision(t)).on_hover_text(defs::nerltensor_help(t));
                }
            });
            ui.end_row();
        });
        // preview
        ui.add_space(8.0);
        let spec = self.spec(e, env);
        let phases = plan::auto_plan(&spec);
        ui.label(RichText::new(format!("{}  Preview", icons::EYE)).color(c.text));
        let total = spec.total_rows.max(1);
        let (rect, _) = ui.allocate_exact_size(Vec2::new(ui.available_width(), 18.0), Sense::hover());
        let p = ui.painter();
        p.rect_filled(rect, CornerRadius::same(5), alpha(c.text_faint, 30));
        let x_of = |row: u64| rect.min.x + rect.width() * (row as f64 / total as f64) as f32;
        for ph in &phases {
            for (si, sp) in ph.pieces.iter().enumerate() {
                if let Some(r) = plan::piece_range(sp, bs.max(1)) {
                    let idx = env.sources.iter().position(|s| s.name == sp.source_name).unwrap_or(si);
                    let col = common::source_color(idx, 0);
                    let rr = Rect::from_min_max(Pos2::new(x_of(r.start), rect.min.y + 2.0), Pos2::new(x_of(r.end), rect.max.y - 2.0));
                    p.rect_filled(rr, CornerRadius::same(3), alpha(col, 200));
                    let pc = common::phase_color(&ph.phase_type);
                    p.line_segment([Pos2::new(rr.min.x, rect.max.y + 1.0), Pos2::new(rr.max.x, rect.max.y + 1.0)], Stroke::new(2.0, pc));
                }
            }
        }
        ui.add_space(4.0);
        for ph in &phases {
            ui.horizontal_wrapped(|ui| {
                common::pill(ui, &common::value("phaseType", &ph.phase_type), common::phase_color(&ph.phase_type));
                if ph.pieces.is_empty() {
                    ui.label(faint(ui, "no whole batch left for this phase"));
                }
            });
            for sp in &ph.pieces {
                if let Some(r) = plan::piece_range(sp, bs.max(1)) {
                    let ws = sp.worker_list();
                    let who = if ws.is_empty() {
                        "no workers".to_string()
                    } else if ws.len() == env.workers.len() && ws.len() > 2 {
                        format!("all {}", nerl_theme::text::plural(ws.len(), "worker"))
                    } else {
                        ws.join(", ")
                    };
                    ui.label(faint(
                        ui,
                        format!(
                            "     {}: rows {}–{} ({} batches, {}) → {who}",
                            sp.source_name,
                            int(r.start),
                            int(r.last()),
                            sp.num_of_batches,
                            pct(r.len(), spec.total_rows)
                        ),
                    ));
                }
            }
        }
        // the simple template
        ui.add_space(10.0);
        let hdr =
            format!("{} Simple template (no dataset size needed)", if self.show_template { icons::CARET_DOWN } else { icons::CARET_RIGHT });
        if ui.add(egui::Button::new(RichText::new(hdr).color(c.text_weak)).frame(false)).clicked() {
            self.show_template = !self.show_template;
        }
        if self.show_template {
            ui.label(faint(
                ui,
                "Regenerate from cluster: one training and one prediction phase over every source; workers are split evenly across the sources. \
                 Slice i starts at row 10,000·i (training) and 50,000 + 10,000·i (prediction) — check the dataset map afterwards.",
            ));
            ui.horizontal(|ui| {
                ui.label(RichText::new(common::title("numOfBatches")).color(c.text_weak)).on_hover_text("Batches of every generated slice");
                ui.add(egui::DragValue::new(&mut self.template_batches).range(1..=1_000_000));
                ui.add_enabled_ui(env.dc.is_some(), |ui| {
                    if ui.button(format!("{}  Regenerate from cluster", icons::ARROWS_CLOCKWISE)).clicked() {
                        if let Some(d) = &env.dc {
                            e.phases = Experiment::generate_from_dc(d, &self.template_batches.to_string()).phases;
                            self.applied = true;
                        }
                    }
                });
            });
        }
    }
}

/// Source chips + worker assignment mode.
fn source_picker(ui: &mut Ui, id: &str, env: &Env, selected: &mut Vec<String>, mode: &mut Assign) {
    ui.vertical(|ui| {
        ui.horizontal_wrapped(|ui| {
            let row_w = ui.max_rect().width();
            for (i, s) in env.sources.iter().enumerate() {
                let on = selected.contains(&s.name);
                let col = common::source_color(i, 0);
                let label = format!("{} {}", common::source_type_icon(&s.type_code), s.name);
                let text_col = if on { palette::on_accent(col) } else { common::ink(ui, col) };
                // one line per chip: elided to the row, the full name on hover
                let font = egui::TextStyle::Button.resolve(ui.style());
                let need = ui.painter().layout_no_wrap(label.clone(), font, text_col).size().x + ui.spacing().button_padding.x * 2.0 + 2.0;
                if need > ui.available_width() && ui.available_width() < row_w - 1.0 {
                    ui.end_row();
                }
                let w = need.min(ui.available_width().max(40.0));
                let b = egui::Button::new(RichText::new(label).color(text_col))
                    .fill(if on { col } else { egui::Color32::TRANSPARENT })
                    .stroke(Stroke::new(1.0, alpha(col, 160)))
                    .corner_radius(CornerRadius::same(10))
                    .truncate();
                let r = ui.allocate_ui(egui::vec2(w, ui.spacing().interact_size.y), |ui| ui.add(b)).inner;
                if r.on_hover_text(format!("{}\n{}", s.name, s.info.policy.explain())).clicked() {
                    if on {
                        selected.retain(|x| x != &s.name);
                    } else {
                        let order: Vec<&String> = env.sources.iter().map(|x| &x.name).collect();
                        selected.push(s.name.clone());
                        selected.sort_by_key(|x| order.iter().position(|o| *o == x));
                    }
                }
            }
            if env.sources.is_empty() {
                ui.label(faint(ui, "the cluster has no sources"));
            }
        });
        egui::ComboBox::from_id_salt(id).selected_text(mode.label()).width(260.0).show_ui(ui, |ui| {
            for m in [Assign::AllWorkers, Assign::PerClient, Assign::Split] {
                ui.selectable_value(mode, m, m.label());
            }
        });
    });
}
