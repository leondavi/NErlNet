//! Worker designer page: model library (cluster models + standalone worker
//! files) on the left, the model editor on the right.

mod diagram;
mod onnx;
mod opennn;
mod torch;
mod training;

use crate::state::{ModelTarget, Selection, State, View};
use egui::{RichText, Ui};
use nerl_model::presets::PRESETS;
use nerl_model::{defs, Worker, WorkerDoc};
use nerl_theme::{icons, palette, widgets as tw};

/// Shared slot filled by the background export thread.
type ExportJob = std::sync::Arc<std::sync::Mutex<Option<Result<String, String>>>>;

#[derive(Clone, Copy, PartialEq, Eq, Default)]
enum Tab {
    #[default]
    Architecture,
    Training,
    Distribution,
    Json,
}

pub struct WorkersView {
    tab: Tab,
    /// Apply edits of a cluster worker to every worker sharing its model.
    scope_all: bool,
    onn: opennn::OpennnEditor,
    torch: torch::TorchEditor,
    onnx: onnx::OnnxEditor,
    /// Result of a background "export to ONNX" run.
    export_job: Option<ExportJob>,
    show_presets: bool,
    preset_query: String,
}

impl Default for WorkersView {
    fn default() -> Self {
        WorkersView {
            tab: Tab::Architecture,
            scope_all: true,
            onn: Default::default(),
            torch: Default::default(),
            onnx: Default::default(),
            export_job: None,
            show_presets: false,
            preset_query: String::new(),
        }
    }
}

impl WorkersView {
    /// The model being edited (cloned) and its label.
    fn current(st: &State) -> Option<(Worker, String)> {
        match &st.model_target {
            Some(ModelTarget::Dc(name)) => {
                st.project.dc.as_ref()?.workers.iter().find(|w| &w.name == name).map(|w| (w.model.clone(), w.name.clone()))
            }
            Some(ModelTarget::File(i)) => st.project.workers.get(*i).map(|d| (d.worker.clone(), d.file.clone())),
            None => None,
        }
    }

    /// Write back an edited model to its target(s).
    fn commit(&self, st: &mut State, original: &Worker, edited: Worker) {
        match st.model_target.clone() {
            Some(ModelTarget::Dc(name)) => {
                if let Some(dc) = st.project.dc.as_mut() {
                    let key = original.sha();
                    for w in dc.workers.iter_mut() {
                        if w.name == name || (self.scope_all && w.model.sha() == key && w.model == *original) {
                            w.model = edited.clone();
                        }
                    }
                }
            }
            Some(ModelTarget::File(i)) => {
                if let Some(d) = st.project.workers.get_mut(i) {
                    d.worker = edited;
                }
            }
            None => {}
        }
    }

    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        if std::mem::take(&mut st.open_templates) {
            self.show_presets = true;
        }
        let c = nerl_theme::colors(if st.settings.dark { nerl_theme::ThemeMode::Dark } else { nerl_theme::ThemeMode::Light });
        // default target
        if st.model_target.is_none() || Self::current(st).is_none() {
            st.model_target = st
                .project
                .dc
                .as_ref()
                .and_then(|d| d.workers.first().map(|w| ModelTarget::Dc(w.name.clone())))
                .or_else(|| (!st.project.workers.is_empty()).then_some(ModelTarget::File(0)));
        }
        egui::Panel::left("model-library")
            .default_size((ui.available_width() * 0.26).clamp(200.0, 270.0))
            .min_size(180.0)
            .resizable(true)
            .frame(egui::Frame::new().fill(c.panel).inner_margin(12).stroke(egui::Stroke::new(1.0, c.border)))
            .show(ui, |ui| egui::ScrollArea::vertical().auto_shrink([false, false]).show(ui, |ui| self.library(ui, st)));
        egui::CentralPanel::default().frame(egui::Frame::new()).show(ui, |ui| {
            super::page(ui, "worker-editor", |ui| self.editor(ui, st));
        });
        self.presets_modal(ui.ctx(), st);
    }

    fn library(&mut self, ui: &mut Ui, st: &mut State) {
        if tw::primary_button(ui, "\u{E3D4} New model from template…").clicked() {
            self.show_presets = true;
        }
        ui.horizontal(|ui| {
            if ui.button("\u{E20C} Import worker JSON").clicked() {
                if let Some(files) = rfd::FileDialog::new().add_filter("JSON", &["json"]).pick_files() {
                    for f in files {
                        match std::fs::read_to_string(&f)
                            .map_err(|e| e.to_string())
                            .and_then(|t| Worker::from_json_str(&t).map_err(|e| e.to_string()))
                        {
                            Ok(w) => {
                                let file =
                                    f.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_else(|| "worker_imported.json".into());
                                st.project.workers.push(WorkerDoc { file, worker: w });
                                st.model_target = Some(ModelTarget::File(st.project.workers.len() - 1));
                            }
                            Err(e) => st.toasts.error(format!("{}: {e}", f.display())),
                        }
                    }
                }
            }
        });
        ui.add_space(8.0);
        tw::caption(ui, "Cluster models");
        if let Some(dc) = st.project.dc.clone() {
            for (sha, idx) in dc.models() {
                let first = &dc.workers[idx[0]];
                let (infra, col) = if first.model.is_torch() {
                    ("libtorch", palette::CRIMSON)
                } else if first.model.is_onnx() {
                    ("ONNX", palette::CYAN)
                } else {
                    ("legacy", palette::WARNING)
                };
                ui.horizontal(|ui| {
                    tw::badge(ui, infra, col);
                    // elided by width (a readable key is never cut in the middle)
                    let w = ui.available_width();
                    let col = ui.visuals().text_color();
                    nerl_theme::text::fitted_label(ui, &super::cluster::inspector::short(&sha), egui::FontId::monospace(11.0), col, w)
                        .on_hover_text(&sha);
                });
                ui.horizontal_wrapped(|ui| {
                    for i in &idx {
                        let n = &dc.workers[*i].name;
                        let sel = st.model_target == Some(ModelTarget::Dc(n.clone()));
                        if crate::widgets::one_line_chip(ui, sel, &format!("\u{E74E} {n}")).on_hover_text(n).clicked() {
                            st.model_target = Some(ModelTarget::Dc(n.clone()));
                        }
                    }
                });
                ui.add_space(4.0);
            }
            if dc.workers.is_empty() {
                ui.weak("No workers in the cluster.");
            }
        } else {
            ui.weak("No DC loaded.");
        }
        ui.add_space(8.0);
        tw::caption(ui, "Standalone worker files");
        let mut remove = None;
        for (i, d) in st.project.workers.iter().enumerate() {
            ui.horizontal(|ui| {
                let sel = st.model_target == Some(ModelTarget::File(i));
                let w = (ui.available_width() - 30.0).max(60.0);
                let r = ui
                    .allocate_ui(egui::vec2(w, 22.0), |ui| ui.add(egui::Button::selectable(sel, format!("\u{E23A} {}", d.file)).truncate()))
                    .inner;
                if r.on_hover_text(&d.file).clicked() {
                    st.model_target = Some(ModelTarget::File(i));
                }
                if ui.small_button("\u{E4F8}").on_hover_text("Remove from project").clicked() {
                    remove = Some(i);
                }
            });
        }
        if let Some(i) = remove {
            st.project.workers.remove(i);
            st.model_target = None;
        }
        if st.project.workers.is_empty() {
            ui.weak("none");
        }
    }

    fn editor(&mut self, ui: &mut Ui, st: &mut State) {
        if let Some(t) = st.request_worker_tab.take() {
            self.tab = match t {
                2 => Tab::Training,
                3 => Tab::Distribution,
                4 => Tab::Json,
                _ => Tab::Architecture,
            };
        }
        let Some((original, label)) = Self::current(st) else {
            tw::page_header(ui, "Workers", "No worker selected");
            ui.label("Create a model from a template, import a worker JSON, or add workers in the Cluster page.");
            if tw::primary_button(ui, "\u{E3D4} New model from template…").clicked() {
                self.show_presets = true;
            }
            return;
        };
        let mut w = original.clone();
        let is_dc = matches!(st.model_target, Some(ModelTarget::Dc(_)));
        let sharing: Vec<String> = match (&st.model_target, &st.project.dc) {
            (Some(ModelTarget::Dc(_)), Some(dc)) => dc.workers.iter().filter(|x| x.model == original).map(|x| x.name.clone()).collect(),
            _ => Vec::new(),
        };
        tw::page_header(ui, &format!("{} {label}", if is_dc { "\u{E74E}" } else { "\u{E23A}" }), &w.summary());
        let batch: u64 = st.project.dc.as_ref().and_then(|d| d.settings.batch_size.parse().ok()).unwrap_or(50);
        if w.is_legacy() {
            tw::card(ui, None, |ui| {
                ui.horizontal(|ui| {
                    tw::badge(ui, "Legacy (OpenNN) — will be converted to torch", palette::WARNING);
                    if tw::primary_button(ui, &format!("{} Convert to torch", icons::ARROWS_CLOCKWISE)).clicked() {
                        let conv = nerl_model::legacy::to_torch(&w, batch);
                        for n in conv.notes.iter().take(4) {
                            st.toasts.warn(n.clone());
                        }
                        st.toasts.success("Converted to a libtorch layer design — review the architecture");
                        w = conv.worker;
                    }
                });
                ui.label(
                    RichText::new("OpenNN is no longer a Nerlnet backend. The layer lists below are kept for reference until you convert.")
                        .small()
                        .weak(),
                );
            });
        }
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Backend").strong());
            for (code, label, help) in [
                (defs::INFRA_TORCH, "libtorch", "Train and predict with libtorch (layer designer or TorchScript file)"),
                (defs::INFRA_ONNX, "ONNX Runtime", "Run an .onnx model (inference; training with ORT training artifacts)"),
            ] {
                let on = (code == defs::INFRA_TORCH && w.is_torch()) || (code == defs::INFRA_ONNX && w.is_onnx());
                if ui.selectable_label(on, label).on_hover_text(help).clicked() && !on {
                    if code == defs::INFRA_TORCH {
                        if w.is_legacy() {
                            w = nerl_model::legacy::to_torch(&w, batch).worker;
                        } else {
                            let fresh = Worker::new_torch_default();
                            w.infra_type = defs::INFRA_TORCH.into();
                            if w.torch_model_spec.is_empty() && w.torch.pt_path.is_empty() {
                                w.torch_model_spec = fresh.torch_model_spec;
                            }
                            for (k, v) in fresh.train_params {
                                w.train_params.entry(k).or_insert(v);
                            }
                        }
                    } else {
                        let fresh = Worker::new_onnx_default();
                        w.infra_type = defs::INFRA_ONNX.into();
                        if w.onnx_path.is_empty() {
                            w.onnx_path = fresh.onnx_path;
                        }
                        for (k, v) in fresh.train_params {
                            w.train_params.entry(k).or_insert(v);
                        }
                    }
                }
            }
            ui.separator();
            if sharing.len() > 1 {
                ui.checkbox(
                    &mut self.scope_all,
                    format!("apply edits to all {} sharing this model", nerl_theme::text::plural(sharing.len(), "worker")),
                )
                .on_hover_text(sharing.join(", "));
            }
            if ui.button("\u{E198} Templates…").clicked() {
                self.show_presets = true;
            }
        });
        // model key
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Model ID").small().weak()).on_hover_text("How the distributed config refers to this model. Auto = a content hash (as NerlPlanner does); a custom label (e.g. torch_mnist_v2) stays stable across edits.\nJSON key: model_sha");
            let mut custom = w.model_key.is_some();
            if ui.checkbox(&mut custom, "custom key").changed() {
                w.model_key = custom.then(|| w.sha());
            }
            match &mut w.model_key {
                Some(k) => {
                    ui.add(egui::TextEdit::singleline(k).desired_width(240.0).font(egui::TextStyle::Monospace));
                }
                None => {
                    ui.label(RichText::new(w.sha()).monospace().small().weak());
                }
            }
            if w.is_pristine() {
                tw::badge(ui, "unchanged since load", palette::SUCCESS);
            }
        });
        ui.add_space(6.0);
        ui.horizontal_wrapped(|ui| {
            for (t, name) in [
                (Tab::Architecture, "\u{E466} Architecture"),
                (Tab::Training, "\u{E47C} Training"),
                (Tab::Distribution, "\u{E582} Distribution"),
                (Tab::Json, "</> JSON"),
            ] {
                ui.selectable_value(&mut self.tab, t, RichText::new(name).size(14.0));
            }
        });
        ui.separator();
        let dc_batch = st.project.dc.as_ref().map(|d| d.settings.batch_size.clone());
        match self.tab {
            Tab::Architecture => {
                if w.is_torch() {
                    self.torch.ui(ui, &mut w);
                    ui.add_space(6.0);
                    self.export_onnx_ui(ui, st, &w, &label);
                } else if w.is_onnx() {
                    let root = st.settings.nerlnet_root.clone();
                    self.onnx.ui(ui, &mut w, &root);
                } else {
                    egui::CollapsingHeader::new("Legacy OpenNN layers").default_open(true).show(ui, |ui| self.onn.ui(ui, &mut w));
                }
            }
            Tab::Training => {
                if w.is_torch() {
                    training::torch_training(ui, &mut w, dc_batch.as_deref());
                } else if w.is_onnx() {
                    training::onnx_training(ui, &mut w, dc_batch.as_deref());
                } else {
                    training::opennn_training(ui, &mut w);
                }
            }
            Tab::Distribution => self.distribution(ui, st, &mut w),
            Tab::Json => {
                let text = w.to_json_string(st.settings.documentation);
                super::json_preview::show(ui, "worker-json", &text, 480.0);
                if !w.docs.is_empty() {
                    egui::CollapsingHeader::new(format!("Documentation keys as loaded ({})", w.docs.len())).show(ui, |ui| {
                        for (k, v) in &w.docs {
                            ui.label(RichText::new(format!("{k}: {v}")).small().monospace());
                        }
                    });
                }
                ui.horizontal(|ui| {
                    if ui.button("\u{EAF0} Export as worker file…").clicked() {
                        if let Some(p) =
                            rfd::FileDialog::new().set_file_name(format!("worker_{label}.json")).add_filter("JSON", &["json"]).save_file()
                        {
                            match std::fs::write(&p, &text) {
                                Ok(_) => st.toasts.success(format!("Exported {}", p.display())),
                                Err(e) => st.toasts.error(e.to_string()),
                            }
                        }
                    }
                    if is_dc && ui.button("➕ Add to project as worker file").clicked() {
                        st.project.workers.push(WorkerDoc { file: format!("worker_{label}.json"), worker: w.clone() });
                    }
                });
            }
        }
        // issues
        let issues = nerl_model::validate::validate_worker(&w);
        if !issues.is_empty() {
            ui.add_space(8.0);
            tw::card(ui, Some("Model checks"), |ui| {
                for i in issues {
                    let col = match i.severity {
                        nerl_model::Severity::Error => palette::ERROR,
                        nerl_model::Severity::Warning => palette::WARNING,
                        nerl_model::Severity::Info => palette::INFO,
                    };
                    ui.label(RichText::new(format!("• {}", i.message)).small().color(col));
                }
            });
        }
        if w != original {
            self.commit(st, &original, w);
        }
    }

    /// "Export to ONNX" through `src_py/onnxTools/export_torch_to_onnx.py`
    /// (`--worker <worker.json> --output <model.onnx>`), run in the background.
    fn export_onnx_ui(&mut self, ui: &mut Ui, st: &mut State, w: &Worker, label: &str) {
        let script = std::path::Path::new(&st.settings.nerlnet_root).join("src_py/onnxTools/export_torch_to_onnx.py");
        ui.horizontal(|ui| {
            let running = self.export_job.as_ref().is_some_and(|j| j.lock().map(|r| r.is_none()).unwrap_or(false));
            let enabled = script.is_file() && !running && !w.torch_model_spec.is_empty();
            let r = ui.add_enabled(enabled, egui::Button::new(format!("{} Export to ONNX…", icons::EXPORT)));
            let r = if script.is_file() {
                r.on_hover_text("Builds the model from the layer design and exports it to ONNX")
            } else {
                r.on_disabled_hover_text("src_py/onnxTools/export_torch_to_onnx.py was not found in the Nerlnet folder")
            };
            if r.clicked() {
                if let Some(out) = rfd::FileDialog::new().set_file_name(format!("{label}.onnx")).add_filter("ONNX", &["onnx"]).save_file() {
                    let tmp = std::env::temp_dir().join(format!("nerldesigner_{label}.json"));
                    let _ = std::fs::write(&tmp, w.to_json_string(false));
                    let job = std::sync::Arc::new(std::sync::Mutex::new(None));
                    let j2 = job.clone();
                    let script = script.clone();
                    std::thread::spawn(move || {
                        let res =
                            std::process::Command::new("python3").arg(&script).arg("--worker").arg(&tmp).arg("--output").arg(&out).output();
                        let msg = match res {
                            Ok(o) if o.status.success() => Ok(format!("Exported {}", out.display())),
                            Ok(o) => Err(String::from_utf8_lossy(&o.stderr).lines().last().unwrap_or("export failed").to_string()),
                            Err(e) => Err(e.to_string()),
                        };
                        if let Ok(mut g) = j2.lock() {
                            *g = Some(msg);
                        }
                    });
                    self.export_job = Some(job);
                }
            }
            if running {
                ui.spinner();
                ui.ctx().request_repaint_after(std::time::Duration::from_millis(200));
            }
        });
        let done = self.export_job.as_ref().and_then(|j| j.lock().ok().and_then(|mut g| g.take()));
        if let Some(res) = done {
            match res {
                Ok(m) => st.toasts.success(m),
                Err(e) => st.toasts.error(format!("ONNX export: {e}")),
            }
            self.export_job = None;
        }
    }

    fn distribution(&mut self, ui: &mut Ui, st: &mut State, w: &mut Worker) {
        let name = match &st.model_target {
            Some(ModelTarget::Dc(n)) => Some(n.clone()),
            _ => None,
        };
        if let (Some(n), Some(dc)) = (&name, &st.project.dc) {
            if let Some(ci) = dc.collaboration_of(n) {
                let c = &dc.collaborations[ci];
                tw::card(ui, Some("Collaboration"), |ui| {
                    ui.label(format!(
                        "{n} is a {} of the {} collaboration '{}' ({} members).",
                        c.role_of(n).unwrap_or_default(),
                        c.paradigm,
                        c.name,
                        c.members().len()
                    ));
                    ui.label(
                        RichText::new("Roles, strategy, rounds, privacy and compression are edited on the collaboration.").small().weak(),
                    );
                    if tw::primary_button(ui, "Edit collaboration").clicked() {
                        st.selection = Selection::Collab(ci);
                        st.view = View::Cluster;
                    }
                });
                return;
            }
        }
        tw::card(ui, Some("Legacy distributed fields"), |ui| {
            ui.label(
                RichText::new(
                    "Prefer collaborations (Cluster › FL wizard / Add › Collaboration): members share one model and roles live in the DC.",
                )
                .small()
                .weak(),
            );
            let seed = std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_nanos() as u64).unwrap_or(7);
            training::legacy_distribution(ui, w, seed);
            if let Some(dc) = &st.project.dc {
                if w.distributed_system_type != "0" {
                    let peers: Vec<String> = dc
                        .workers
                        .iter()
                        .filter(|x| x.model.distributed_system_token == w.distributed_system_token && Some(&x.name) != name.as_ref())
                        .map(|x| {
                            format!(
                                "{} ({})",
                                x.name,
                                defs::name_of(defs::DISTRIBUTED_SYSTEM_TYPES, &x.model.distributed_system_type).unwrap_or("?")
                            )
                        })
                        .collect();
                    ui.label(
                        RichText::new(format!("Same token: {}", if peers.is_empty() { "nobody".into() } else { peers.join(", ") })).small(),
                    );
                }
            }
        });
    }

    /// Apply a template to the selected worker, or add it as a new worker file.
    fn use_preset(&mut self, st: &mut State, p: &nerl_model::presets::Preset, new_file: bool) {
        let mut w = (p.build)();
        if w.is_legacy() {
            w = nerl_model::legacy::to_torch(&w, 50).worker;
        }
        if !new_file {
            if let Some((orig, _)) = Self::current(st) {
                w.model_key = orig.model_key.clone();
                self.commit(st, &orig, w);
            }
            return;
        }
        let slug: String = p.name.to_lowercase().chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
        let base = format!("worker_{}", slug.trim_matches('_'));
        let mut file = format!("{base}.json");
        let mut n = 2;
        while st.project.workers.iter().any(|d| d.file == file) {
            file = format!("{base}_{n}.json");
            n += 1;
        }
        st.project.workers.push(WorkerDoc { file, worker: w });
        st.model_target = Some(ModelTarget::File(st.project.workers.len() - 1));
    }

    /// Template picker: fits the window (scrolling body, pinned footer) with a
    /// responsive card grid.
    /// Close the template picker (snapshot steps start without dialogs).
    pub fn close_dialogs(&mut self) {
        self.show_presets = false;
    }

    fn presets_modal(&mut self, ctx: &egui::Context, st: &mut State) {
        if !self.show_presets {
            return;
        }
        let mut close = false;
        let mut chosen: Option<(usize, bool)> = None;
        let screen = ctx.content_rect().size();
        let width = (screen.x - 96.0).clamp(320.0, 1100.0);
        let body_h = (screen.y - 260.0).max(160.0);
        let has_selected = Self::current(st).is_some();
        let r = egui::Modal::new(egui::Id::unique("presets")).show(ctx, |ui| {
            ui.set_width(width);
            ui.horizontal(|ui| {
                ui.heading("Model templates");
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    ui.add(
                        egui::TextEdit::singleline(&mut self.preset_query)
                            .hint_text(format!("{} Search…", icons::MAGNIFYING_GLASS))
                            .desired_width(200.0),
                    );
                });
            });
            ui.label(RichText::new("Apply to the selected worker (keeps its name) or create a new standalone worker file.").weak());
            ui.add_space(6.0);
            let q = self.preset_query.to_lowercase();
            let matches = |p: &nerl_model::presets::Preset| {
                q.is_empty() || p.name.to_lowercase().contains(&q) || p.description.to_lowercase().contains(&q)
            };
            egui::ScrollArea::vertical().max_height(body_h).auto_shrink([false, true]).show(ui, |ui| {
                let cols = ((ui.available_width() + 12.0) / 272.0).floor().max(1.0) as usize;
                for torch in [true, false] {
                    let list: Vec<(usize, &nerl_model::presets::Preset)> =
                        PRESETS.iter().enumerate().filter(|(_, p)| p.torch == torch && matches(p)).collect();
                    if list.is_empty() {
                        continue;
                    }
                    let mut grid = |ui: &mut Ui| {
                        for row in list.chunks(cols) {
                            ui.columns(cols, |colz| {
                                for (j, (i, p)) in row.iter().enumerate() {
                                    let ui = &mut colz[j];
                                    tw::card_full(ui, None, |ui| {
                                        // equal-height cards (three description lines fit)
                                        ui.set_min_height(98.0);
                                        ui.label(RichText::new(p.name).strong());
                                        ui.add(egui::Label::new(RichText::new(p.description).small().weak()).wrap());
                                        ui.add_space(4.0);
                                        ui.horizontal_wrapped(|ui| {
                                            if has_selected && ui.small_button("Apply to selected").clicked() {
                                                chosen = Some((*i, false));
                                            }
                                            if ui.small_button(format!("{} New file", icons::PLUS)).clicked() {
                                                chosen = Some((*i, true));
                                            }
                                        });
                                    });
                                }
                            });
                            ui.add_space(8.0);
                        }
                    };
                    if torch {
                        tw::caption(ui, "libtorch");
                        grid(ui);
                    } else {
                        ui.add_space(4.0);
                        egui::CollapsingHeader::new("Legacy OpenNN templates (converted to libtorch when applied)")
                            .default_open(!q.is_empty())
                            .show(ui, grid);
                    }
                }
            });
            ui.separator();
            ui.horizontal(|ui| {
                ui.label(RichText::new(format!("{} templates", PRESETS.len())).small().weak());
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.button("Close").clicked() {
                        close = true;
                    }
                });
            });
        });
        if let Some((i, new_file)) = chosen {
            self.use_preset(st, &PRESETS[i], new_file);
            close = true;
        }
        if close || r.should_close() {
            self.show_presets = false;
        }
    }
}
