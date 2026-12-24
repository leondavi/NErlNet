//! Experiment flow page.
//!
//! The page walks the user through four steps, shown by a sticky step bar:
//!
//! 1. **Dataset** ([`dataset`]) – CSV file with a quick scan and preview,
//!    features / labels, label names, experiment type and batch size;
//! 2. **Data split** ([`split`]) – the optional `partitioning` section;
//! 3. **Phases** ([`phases`]) – a timeline of phases; the selected phase shows
//!    its data slices (source pieces) and the source → worker mapping canvas
//!    ([`mapping`]), followed by the dataset map ([`dataset_map`]);
//! 4. **Review** ([`review`]) – batches, samples, estimated durations and
//!    bytes on the wire per phase and per worker, and every check.
//!
//! The "Auto-plan" dialog ([`autoplan`]) generates non-overlapping phases.
//! All edits go through the existing `nerl_model` experiment fields, so the
//! stored JSON keys, value types and unknown keys round-trip unchanged.

mod autoplan;
mod common;
mod dataset;
mod dataset_map;
mod mapping;
mod phases;
mod review;
mod split;

use crate::state::State;
use common::{faint, int};
use egui::{Align, Color32, CornerRadius, FontId, Layout, Margin, RichText, Sense, Stroke, Ui, Vec2};
use nerl_model::experiment_plan::{self as plan, DatasetPlan, MappingFinding, PieceStats, SourceInfo};
use nerl_model::{DistributedConfig, Experiment, Issue, Phase, Severity};
use nerl_theme::palette::{self, alpha};
use nerl_theme::{colors, icons, widgets as tw, ThemeMode};
use std::collections::HashMap;

/// The four steps of the page.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Section {
    Dataset,
    Split,
    Phases,
    Review,
}

impl Section {
    const ALL: [Section; 4] = [Section::Dataset, Section::Split, Section::Phases, Section::Review];

    fn index(self) -> usize {
        Self::ALL.iter().position(|s| *s == self).unwrap_or(0)
    }

    fn title(self) -> &'static str {
        match self {
            Section::Dataset => "Dataset",
            Section::Split => "Data split",
            Section::Phases => "Phases",
            Section::Review => "Review",
        }
    }
}

/// A source of the cluster as the page needs it.
pub(crate) struct SrcMeta {
    pub name: String,
    pub type_code: String,
    pub info: SourceInfo,
}

/// Everything derived from the project once per frame.
pub(crate) struct Env {
    pub dc: Option<DistributedConfig>,
    pub sources: Vec<SrcMeta>,
    /// Worker names in DC order.
    pub workers: Vec<String>,
    /// `(client, workers)` in DC order.
    pub clients: Vec<(String, Vec<String>)>,
    pub backends: HashMap<String, &'static str>,
    pub dc_batch: String,
    /// Data rows of the CSV (scan, or entered by hand).
    pub total_rows: Option<u64>,
    pub plan: DatasetPlan,
    pub stats: Vec<PieceStats>,
    pub mapping: Vec<MappingFinding>,
    pub issues: Vec<Issue>,
}

impl Env {
    fn new(e: &Experiment, dc: Option<DistributedConfig>, total_rows: Option<u64>, issues: Vec<Issue>) -> Env {
        let sources = dc
            .as_ref()
            .map(|d| {
                d.sources
                    .iter()
                    .map(|s| SrcMeta { name: s.name.clone(), type_code: s.source_type.clone(), info: plan::source_info(Some(d), &s.name) })
                    .collect()
            })
            .unwrap_or_default();
        let workers = dc.as_ref().map(|d| d.workers.iter().map(|w| w.name.clone()).collect()).unwrap_or_default();
        let clients = dc.as_ref().map(|d| d.clients.iter().map(|c| (c.name.clone(), c.workers.clone())).collect()).unwrap_or_default();
        let backends =
            dc.as_ref().map(|d| d.workers.iter().map(|w| (w.name.clone(), common::backend(&w.model))).collect()).unwrap_or_default();
        let dc_batch = dc.as_ref().map(|d| d.settings.batch_size.clone()).unwrap_or_default();
        let plan = plan::analyze(e, total_rows);
        let stats = plan::piece_stats(e, dc.as_ref());
        let mapping = plan::mapping_findings(e, dc.as_ref());
        Env { dc, sources, workers, clients, backends, dc_batch, total_rows, plan, stats, mapping, issues }
    }

    pub fn source(&self, name: &str) -> Option<&SrcMeta> {
        self.sources.iter().find(|s| s.name == name)
    }

    pub fn source_info(&self, name: &str) -> SourceInfo {
        plan::source_info(self.dc.as_ref(), name)
    }

    /// Colour of a piece: hue of its source, lighter for a repeated source.
    pub fn piece_color(&self, phase: &Phase, si: usize) -> Color32 {
        let name = &phase.pieces[si].source_name;
        let idx = self
            .sources
            .iter()
            .position(|s| &s.name == name)
            .unwrap_or_else(|| name.bytes().fold(7usize, |h, b| h.wrapping_mul(31).wrapping_add(b as usize)) % 9 + self.sources.len());
        let repeat = phase.pieces[..si].iter().filter(|p| &p.source_name == name).count();
        common::source_color(idx, repeat)
    }

    pub fn stats_of(&self, phase: usize, piece: usize) -> Option<&PieceStats> {
        self.stats.iter().find(|s| s.phase == phase && s.piece == piece)
    }

    /// Client hosting a worker.
    pub fn client_of(&self, worker: &str) -> Option<&str> {
        self.clients.iter().find(|(_, ws)| ws.iter().any(|w| w == worker)).map(|(c, _)| c.as_str())
    }
}

/// Page state (selection, dialogs, scan cache).
#[derive(Default)]
pub struct ExperimentView {
    pub(crate) selected_phase: usize,
    pub(crate) selected_pieces: Vec<usize>,
    pub(crate) scanner: dataset::Scanner,
    /// Data rows entered by hand when the CSV is not on this computer.
    pub(crate) manual_rows: u64,
    pub(crate) mapping: mapping::MappingState,
    pub(crate) autoplan: Option<autoplan::AutoPlan>,
    pub(crate) confirm_delete: Option<usize>,
    pub(crate) new_label: String,
    scroll_to: Option<Section>,
    /// Open the Auto-plan dialog on the next frame.
    open_autoplan: bool,
    /// Named anchor to scroll to (`map`, `mapping`).
    pub(crate) scroll_named: Option<&'static str>,
    section_y: [f32; 4],
    json_open: bool,
}

impl ExperimentView {
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        let mode = ThemeMode::of_ui(ui);
        let c = colors(mode);
        nerl_theme::paint::vignette(&ui.painter().with_clip_rect(ui.max_rect()), ui.max_rect(), &c, mode.is_dark());

        let issues: Vec<Issue> = st.issues().iter().filter(|i| i.doc == nerl_model::Doc::Exp).cloned().collect();
        if let Some((p, s)) = st.focus_phase.take() {
            self.focus(p, s);
        }
        let dc = st.project.dc.clone();
        let Some(e) = st.project.exp.as_mut() else {
            egui::Frame::new().inner_margin(Margin::symmetric(26, 20)).show(ui, |ui| {
                tw::page_header(ui, "Experiment flow", "Which source streams which rows of the dataset to which workers, phase by phase");
                self.empty_page(ui, &mut st.project.exp, dc.as_ref());
            });
            return;
        };
        // a relative csvFilePath is relative to the project folder, not the working directory
        let csv_path = nerl_model::data_path::resolve_csv(&e.csv_file_path, st.dir.as_deref(), None)
            .map(|p| p.display().to_string())
            .unwrap_or_default();
        self.scanner.poll(ui.ctx(), &csv_path);
        let total = self.scanner.scan().map(|s| s.data_rows).or((self.manual_rows > 0).then_some(self.manual_rows));
        let env = Env::new(e, dc, total, issues);
        if std::mem::take(&mut self.open_autoplan) {
            self.autoplan = Some(autoplan::AutoPlan::new(e, &env, self.manual_rows));
        }
        if self.selected_phase >= e.phases.len() {
            self.selected_phase = e.phases.len().saturating_sub(1);
        }

        // sticky header: title, file, auto-plan and the step bar
        // short windows: drop the subtitle to leave room for the content
        let compact = ui.available_height() < 860.0;
        let top = if compact { 12 } else { 18 };
        egui::Frame::new().inner_margin(Margin { left: 26, right: 26, top, bottom: 6 }).show(ui, |ui| {
            ui.horizontal(|ui| {
                ui.vertical(|ui| {
                    let sub = if compact { "" } else { "Which source streams which rows of the dataset to which workers, phase by phase" };
                    tw::page_header(ui, "Experiment flow", sub)
                });
                ui.with_layout(Layout::right_to_left(Align::Center), |ui| {
                    if tw::primary_button(ui, &format!("{}  Auto-plan…", icons::MAGIC_WAND))
                        .on_hover_text("Generate training and prediction phases with non-overlapping rows sized to whole batches")
                        .clicked()
                    {
                        self.autoplan = Some(autoplan::AutoPlan::new(e, &env, self.manual_rows));
                    }
                    ui.add_space(8.0);
                    ui.add(egui::TextEdit::singleline(&mut st.project.exp_file).desired_width(210.0))
                        .on_hover_text("File name of the experiment flow in the project folder");
                    ui.label(faint(ui, "File"));
                });
            });
            self.step_bar(ui, e, &env);
        });
        let line_y = ui.cursor().top();
        ui.painter().hline(ui.max_rect().x_range(), line_y, Stroke::new(1.0, c.hairline));

        // the body's width comes from the window every frame (one wide widget must not widen the page)
        let body_w = (ui.available_width() - 2.0 * 26.0 - 12.0).max(200.0);
        egui::ScrollArea::vertical().id_salt("experiment-body").auto_shrink([false, false]).show(ui, |ui| {
            egui::Frame::new().inner_margin(Margin { left: 26, right: 26, top: 14, bottom: 30 }).show(ui, |ui| {
                ui.set_max_width(body_w);
                self.body(ui, e, &env);
            });
        });

        if let Some(mut ap) = self.autoplan.take() {
            if ap.show(ui.ctx(), e, &env) {
                self.autoplan = Some(ap);
            } else if ap.applied {
                self.selected_phase = 0;
                self.selected_pieces.clear();
                self.manual_rows = ap.rows_for_manual(self.manual_rows, self.scanner.scan().is_some());
            }
        }
        if let Some(pi) = self.confirm_delete {
            phases::confirm_delete(self, ui.ctx(), e, pi);
        }
    }

    /// Scroll to a step on the next frame: `dataset`, `split`, `phases` or
    /// `review` (unknown names are ignored).
    pub fn show_section(&mut self, name: &str) {
        self.scroll_to = match name {
            "dataset" => Some(Section::Dataset),
            "split" => Some(Section::Split),
            "phases" => Some(Section::Phases),
            "review" => Some(Section::Review),
            _ => None,
        };
        self.scroll_named = match name {
            "map" => Some("map"),
            "mapping" => Some("mapping"),
            _ => None,
        };
    }

    /// Open the Auto-plan dialog (e.g. from a command).
    pub fn request_autoplan(&mut self) {
        self.open_autoplan = true;
    }

    /// Scroll here when the named anchor was requested.
    pub(crate) fn anchor_named(&mut self, ui: &mut Ui, name: &str) {
        if self.scroll_named == Some(name) {
            ui.scroll_to_cursor(Some(Align::TOP));
            self.scroll_named = None;
        }
    }

    fn focus(&mut self, phase: usize, piece: Option<usize>) {
        self.selected_phase = phase;
        self.selected_pieces = piece.into_iter().collect();
        self.scroll_to = Some(Section::Phases);
    }

    /// Mark the start of a section (scroll target, active step tracking).
    fn anchor(&mut self, ui: &mut Ui, s: Section) {
        self.section_y[s.index()] = ui.cursor().top();
        if self.scroll_to == Some(s) {
            ui.scroll_to_cursor(Some(Align::TOP));
            self.scroll_to = None;
        }
    }

    fn body(&mut self, ui: &mut Ui, e: &mut Experiment, env: &Env) {
        let w = ui.available_width();
        let gap = 16.0;
        if w >= 980.0 {
            let left = ((w - gap) * 0.58).floor();
            let right = w - gap - left;
            ui.horizontal_top(|ui| {
                ui.spacing_mut().item_spacing.x = gap;
                ui.allocate_ui_with_layout(Vec2::new(left, 0.0), Layout::top_down(Align::Min), |ui| {
                    ui.set_width(left);
                    self.anchor(ui, Section::Dataset);
                    common::section_heading(ui, 1, "Dataset", "the CSV file every phase reads from");
                    dataset::card(self, ui, e, env);
                });
                ui.allocate_ui_with_layout(Vec2::new(right, 0.0), Layout::top_down(Align::Min), |ui| {
                    ui.set_width(right);
                    self.anchor(ui, Section::Split);
                    common::section_heading(ui, 2, "Data split", "optional");
                    split::card(ui, e);
                    ui.add_space(18.0);
                    glance(ui, e, env);
                });
            });
        } else {
            self.anchor(ui, Section::Dataset);
            common::section_heading(ui, 1, "Dataset", "the CSV file every phase reads from");
            dataset::card(self, ui, e, env);
            ui.add_space(18.0);
            self.anchor(ui, Section::Split);
            common::section_heading(ui, 2, "Data split", "optional");
            split::card(ui, e);
        }
        ui.add_space(24.0);
        self.anchor(ui, Section::Phases);
        common::section_heading(ui, 3, "Phases", "run in order — select a phase to edit its data slices and targets");
        phases::timeline(self, ui, e, env);
        ui.add_space(12.0);
        phases::editor(self, ui, e, env);
        ui.add_space(14.0);
        self.anchor_named(ui, "map");
        dataset_map::card(self, ui, e, env);
        ui.add_space(24.0);
        self.anchor(ui, Section::Review);
        common::section_heading(ui, 4, "Review", "what will be sent, to whom, and how long it takes");
        if let Some((p, s)) = review::card(ui, e, env) {
            self.focus(p, s);
        }
        ui.add_space(14.0);
        let c = colors(ThemeMode::of_ui(ui));
        let open = self.json_open;
        let r = ui.add(
            egui::Button::new(
                RichText::new(format!("{}  {} JSON preview", if open { icons::CARET_DOWN } else { icons::CARET_RIGHT }, icons::CODE))
                    .color(c.text_weak),
            )
            .frame(false),
        );
        if r.clicked() {
            self.json_open = !open;
        }
        if self.json_open {
            tw::card(ui, None, |ui| {
                ui.set_min_width(ui.available_width());
                super::json_preview::show(ui, "exp-json", &e.to_json_string(), 360.0);
            });
        }
    }

    /// The four-step indicator; clicking a step scrolls to it.
    fn step_bar(&mut self, ui: &mut Ui, e: &Experiment, env: &Env) {
        let c = colors(ThemeMode::of_ui(ui));
        let errors = env.issues.iter().filter(|i| i.severity == Severity::Error).count()
            + env.plan.findings.iter().filter(|f| f.severity() == Severity::Error).count();
        let warnings = env.issues.iter().filter(|i| i.severity == Severity::Warning).count()
            + env.plan.findings.iter().filter(|f| f.severity() == Severity::Warning).count()
            + env.mapping.iter().filter(|f| f.severity == Severity::Warning).count();
        let pieces: usize = e.phases.iter().map(|p| p.pieces.len()).sum();
        let dataset_ok = !e.csv_file_path.trim().is_empty() && common::int_ok(&e.num_of_features) && common::int_ok(&e.num_of_labels);
        let status: [(String, bool); 4] = [
            (
                match self.scanner.scan() {
                    Some(s) => format!("{} rows · {} columns", int(s.data_rows), s.columns),
                    None if dataset_ok => "CSV not on this computer".into(),
                    None => "choose a CSV file".into(),
                },
                dataset_ok,
            ),
            (
                match &e.partitioning {
                    Some(p) => common::value("method", &p.get("method").map(nerl_model::pyjson::scalar_to_string).unwrap_or_default()),
                    None => "off · slices as set".into(),
                },
                true,
            ),
            (format!("{} phases · {} slices", e.phases.len(), pieces), !e.phases.is_empty()),
            (if errors + warnings == 0 { "no problems".into() } else { common::problems(errors, warnings) }, errors == 0),
        ];
        // active step: the last section whose top passed the top of the body
        let body_top = ui.cursor().top() + 60.0;
        let mut active = 0;
        for i in 1..self.section_y.len() {
            let y = self.section_y[i];
            if y != 0.0 && y <= body_top + 80.0 && y > self.section_y[active] + 1.0 {
                active = i;
            }
        }
        ui.add_space(2.0);
        let avail = ui.available_width();
        let (rect, _) = ui.allocate_exact_size(Vec2::new(avail, 44.0), Sense::hover());
        let n = Section::ALL.len() as f32;
        let seg = rect.width() / n;
        let p = ui.painter().clone();
        for (i, s) in Section::ALL.iter().enumerate() {
            let r = egui::Rect::from_min_size(rect.min + egui::vec2(seg * i as f32, 0.0), Vec2::new(seg - 8.0, 40.0));
            let resp = ui.interact(r, ui.scope_id().with(("exp-step", i)), Sense::click()).on_hover_text(format!("Go to {}", s.title()));
            nerl_theme::widgets::focus_ring(ui, &resp, 10.0);
            let on = i == active;
            let (text, ok) = &status[i];
            let accent = if on {
                c.accent_ink
            } else if *ok {
                palette::SUCCESS
            } else {
                c.text_faint
            };
            let fill = if on {
                alpha(c.accent, 40)
            } else if resp.hovered() {
                c.raised
            } else {
                Color32::TRANSPARENT
            };
            p.rect(
                r,
                CornerRadius::same(10),
                fill,
                Stroke::new(1.0, if on { alpha(c.accent_ink, 160) } else { c.hairline }),
                egui::StrokeKind::Inside,
            );
            let cc = egui::pos2(r.min.x + 22.0, r.center().y);
            if *ok && !on && i != 3 {
                p.circle_filled(cc, 11.0, alpha(palette::SUCCESS, 36));
                p.text(cc, egui::Align2::CENTER_CENTER, icons::CHECK, FontId::proportional(13.0), common::ink(ui, palette::SUCCESS));
            } else {
                p.circle_stroke(cc, 10.5, Stroke::new(1.3, accent));
                p.text(cc, egui::Align2::CENTER_CENTER, (i + 1).to_string(), FontId::proportional(12.0), accent);
            }
            p.text(
                egui::pos2(r.min.x + 42.0, r.min.y + 7.0),
                egui::Align2::LEFT_TOP,
                s.title(),
                FontId::new(13.5, nerl_theme::fonts::heading_family()),
                c.text,
            );
            let sub_col = if i == 3 && errors > 0 {
                palette::ERROR
            } else if i == 3 && warnings > 0 {
                common::ink(ui, palette::WARNING)
            } else {
                c.text_faint
            };
            let g = p.layout_no_wrap(text.clone(), FontId::proportional(11.0), sub_col);
            let clip = egui::Rect::from_min_max(egui::pos2(r.min.x + 42.0, r.min.y), egui::pos2(r.max.x - 6.0, r.max.y));
            p.with_clip_rect(clip).galley(egui::pos2(r.min.x + 42.0, r.min.y + 23.0), g, sub_col);
            if i + 1 < Section::ALL.len() {
                let x = r.max.x + 1.0;
                p.text(
                    egui::pos2(x + 3.0, r.center().y),
                    egui::Align2::CENTER_CENTER,
                    icons::CARET_RIGHT,
                    FontId::proportional(11.0),
                    c.text_faint,
                );
            }
            if resp.clicked() {
                self.scroll_to = Some(*s);
            }
        }
    }

    /// No experiment yet: friendly start options.
    fn empty_page(&mut self, ui: &mut Ui, exp: &mut Option<Experiment>, dc: Option<&DistributedConfig>) {
        tw::card(ui, None, |ui| {
            ui.set_min_width(ui.available_width());
            common::empty_state(
                ui,
                icons::FLOW_ARROW,
                "No experiment flow yet",
                "An experiment tells Nerlnet which rows of a CSV dataset each source streams to which workers, in training and prediction phases.",
            );
            ui.vertical_centered(|ui| {
                ui.horizontal(|ui| {
                    let w = 3.0 * 210.0;
                    ui.add_space(((ui.available_width() - w) * 0.5).max(0.0));
                    if tw::primary_button(ui, &format!("{}  Start from the cluster", icons::MAGIC_WAND))
                        .on_hover_text("A training and a prediction phase over every source and worker of the cluster")
                        .clicked()
                    {
                        *exp = Some(dc.map(|d| Experiment::generate_from_dc(d, "100")).unwrap_or_else(Experiment::new_default));
                    }
                    if ui.button(format!("{}  Empty experiment", icons::FILE_PLUS)).clicked() {
                        *exp = Some(Experiment::new_default());
                    }
                });
                ui.add_space(8.0);
                ui.label(faint(ui, "Tip: after choosing the dataset, use Auto-plan to split it into training and prediction phases."));
            });
        });
    }
}

/// "At a glance" tiles under the data split (wide layout).
fn glance(ui: &mut Ui, e: &Experiment, env: &Env) {
    let c = colors(ThemeMode::of_ui(ui));
    ui.label(RichText::new(format!("{}  At a glance", icons::GAUGE)).size(14.0).color(c.text_weak));
    ui.add_space(4.0);
    let training = e.phases.iter().filter(|p| p.phase_type == "training").count();
    let used = match env.total_rows {
        Some(t) if t > 0 => (common::pct(env.plan.used_rows, t), "of the rows used".to_string()),
        _ => (int(env.plan.used_rows), "rows used".to_string()),
    };
    let sends: u64 = env.stats.iter().map(|s| s.delivery.sends).sum();
    let secs: f64 = (0..e.phases.len()).filter_map(|p| plan::phase_duration(&env.stats, p)).sum();
    ui.horizontal_wrapped(|ui| {
        ui.spacing_mut().item_spacing = Vec2::splat(10.0);
        tw::stat_tile(ui, &used.0, &used.1, palette::CYAN);
        tw::stat_tile(ui, &format!("{training} + {}", e.phases.len() - training), "train + predict", palette::INFO);
        tw::stat_tile(ui, &int(sends), "batches sent", palette::role::WORKER);
        tw::stat_tile(ui, &if secs > 0.0 { common::duration(secs) } else { "—".into() }, "estimated time", palette::VIOLET);
    });
}
