//! Federated / collaborative cluster wizard.
//!
//! Steps: paradigm & recipe → strategy → topology → data partitioning →
//! shared model → rounds & privacy → review (diff) → apply.

use super::collab_panel::{section_editor, strategy_editor};
use crate::state::{State, View};
use crate::views::diff;
use crate::widgets::{form_grid, row_label};
use egui::{RichText, Ui};
use nerl_model::collab::{self, Strategy};
use nerl_model::exp::PARTITION_METHODS;
use nerl_model::generate::{generate, ClusterSpec, RouterTopology, COLLAB_PRESETS};
use nerl_model::presets::PRESETS;
use nerl_model::pyjson::scalar_to_string;
use nerl_model::{Project, Worker};
use nerl_theme::{palette, widgets as tw};
use serde_json::Value;

const STEPS: [&str; 7] = ["Paradigm", "Strategy", "Topology", "Data", "Model", "Rounds & privacy", "Review"];

pub struct Wizard {
    step: usize,
    spec: ClusterSpec,
    strategy: Option<Strategy>,
    model_label: String,
    preview: Option<Project>,
    pub applied: bool,
}

impl Wizard {
    pub fn new(st: &State) -> Wizard {
        let mut spec = (COLLAB_PRESETS[0].build)();
        let mut model_label = "Default MLP".to_string();
        if let Some(w) = st.project.dc.as_ref().and_then(|d| d.workers.first()) {
            spec.model = w.model.clone();
            model_label = format!("model of {}", w.name);
        }
        if let Some(dc) = &st.project.dc {
            spec.batch_size = dc.settings.batch_size.clone();
            spec.frequency = dc.settings.frequency.clone();
        }
        if let Some(e) = &st.project.exp {
            spec.csv_file_path = e.csv_file_path.clone();
            spec.num_of_features = e.num_of_features.clone();
            spec.num_of_labels = e.num_of_labels.clone();
        }
        let strategy = Some(Strategy { name: spec.strategy.clone(), params: spec.strategy_params.clone(), ..Default::default() });
        Wizard { step: 0, spec, strategy, model_label, preview: None, applied: false }
    }

    /// Returns `false` when the wizard should close.
    pub fn show(&mut self, ctx: &egui::Context, st: &mut State) -> bool {
        let mut open = true;
        let mut close = false;
        egui::Window::new("\u{E582} Federated / collaborative cluster wizard")
            .open(&mut open)
            // centred in the window, not over the app's header
            .default_pos(ctx.content_rect().center())
            .pivot(egui::Align2::CENTER_CENTER)
            .default_size([820.0, 620.0])
            .max_width(900.0)
            .max_height(ctx.content_rect().height() - 64.0)
            .collapsible(false)
            .resizable(true)
            .show(ctx, |ui| {
                // stepper
                ui.horizontal_wrapped(|ui| {
                    for (i, s) in STEPS.iter().enumerate() {
                        let done = i < self.step;
                        let cur = i == self.step;
                        let col = if cur {
                            palette::CRIMSON
                        } else if done {
                            palette::SUCCESS
                        } else {
                            ui.visuals().weak_text_color()
                        };
                        if ui
                            .add(
                                egui::Button::new(
                                    RichText::new(format!("{} {s}", if done { "\u{E182}".to_string() } else { format!("{}.", i + 1) }))
                                        .color(col),
                                )
                                .frame(cur),
                            )
                            .clicked()
                        {
                            self.step = i;
                        }
                        if i + 1 < STEPS.len() {
                            ui.weak("›");
                        }
                    }
                });
                ui.separator();
                egui::ScrollArea::vertical()
                    .max_height((ctx.content_rect().height() - 260.0).clamp(160.0, 560.0))
                    .auto_shrink([false, true])
                    .show(ui, |ui| match self.step {
                        0 => self.step_paradigm(ui),
                        1 => self.step_strategy(ui),
                        2 => self.step_topology(ui),
                        3 => self.step_data(ui),
                        4 => self.step_model(ui, st),
                        5 => self.step_rounds(ui),
                        _ => self.step_review(ui, st),
                    });
                ui.separator();
                ui.horizontal(|ui| {
                    if self.step > 0 && ui.button("‹ Back").clicked() {
                        self.step -= 1;
                    }
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if self.step + 1 < STEPS.len() {
                            if tw::primary_button(ui, "Next ›").clicked() {
                                self.step += 1;
                                if self.step == STEPS.len() - 1 {
                                    self.preview = None;
                                }
                            }
                        } else if tw::primary_button(ui, "\u{E182} Apply to project").clicked() {
                            self.apply(st);
                            close = true;
                        }
                        if ui.button("Cancel").clicked() {
                            close = true;
                        }
                    });
                });
            });
        open && !close
    }

    fn sync_strategy(&mut self) {
        if let Some(s) = &self.strategy {
            self.spec.strategy = s.name.clone();
            self.spec.strategy_params = s.params.clone();
        }
    }

    fn step_paradigm(&mut self, ui: &mut Ui) {
        ui.horizontal(|ui| {
            tw::caption(ui, "Start from a recipe");
            tw::help(ui, "A recipe fills every step with a working setup: pick the one closest to what you want and adjust it. Federated: clients train locally and a server averages their models. Fusion and tiles: members learn parts of the input and a fuser combines their predictions.", "Federated-Learning-Explained");
        });
        let mut chosen = None;
        egui::Grid::new("recipes").num_columns(3).spacing([10.0, 10.0]).show(ui, |ui| {
            for (i, p) in COLLAB_PRESETS.iter().enumerate() {
                let use_it = tw::card(ui, None, |ui| {
                    ui.set_width(232.0);
                    // equal-height cards (three description lines fit)
                    ui.set_min_height(108.0);
                    ui.label(RichText::new(p.name).strong());
                    // a fixed description block: the buttons line up across the cards
                    let line = ui.text_style_height(&egui::TextStyle::Small);
                    ui.allocate_ui_with_layout(egui::vec2(232.0, line * 3.0 + 6.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                        ui.set_min_height(line * 3.0 + 6.0);
                        ui.label(RichText::new(p.description).small().weak());
                    });
                    ui.button("Use recipe").clicked()
                });
                if use_it {
                    chosen = Some(p);
                }
                if i % 3 == 2 {
                    ui.end_row();
                }
            }
        });
        if let Some(p) = chosen {
            let model = self.spec.model.clone();
            let (csv, f, l, bs, fr) = (
                self.spec.csv_file_path.clone(),
                self.spec.num_of_features.clone(),
                self.spec.num_of_labels.clone(),
                self.spec.batch_size.clone(),
                self.spec.frequency.clone(),
            );
            self.spec = (p.build)();
            self.spec.model = model;
            self.spec.csv_file_path = csv;
            self.spec.num_of_features = f;
            self.spec.num_of_labels = l;
            self.spec.batch_size = bs;
            self.spec.frequency = fr;
            self.strategy = (!self.spec.strategy.is_empty()).then(|| Strategy {
                name: self.spec.strategy.clone(),
                params: self.spec.strategy_params.clone(),
                ..Default::default()
            });
        }
        ui.add_space(8.0);
        tw::caption(ui, "Or choose the paradigm");
        for p in collab::PARADIGMS {
            ui.horizontal(|ui| {
                if ui.radio(self.spec.paradigm == *p, RichText::new(*p).strong()).clicked() {
                    self.spec.paradigm = p.to_string();
                    if matches!(*p, "gossip" | "fusion") {
                        self.strategy = None;
                        self.spec.strategy.clear();
                    } else if self.strategy.is_none() {
                        self.strategy = Some(Strategy { name: "fedavg".into(), ..Default::default() });
                    }
                }
                ui.label(RichText::new(collab::paradigm_help(p)).weak());
            });
        }
        form_grid(ui, "wz-name", |ui| {
            row_label(ui, "Name", "Used for the collaboration and the generated file names");
            ui.text_edit_singleline(&mut self.spec.name);
            ui.end_row();
        });
    }

    fn step_strategy(&mut self, ui: &mut Ui) {
        if self.spec.paradigm == "gossip" {
            ui.label("Gossip collaborations average with neighbours; there is no server-side strategy.");
            return;
        }
        strategy_editor(ui, "wz", &self.spec.paradigm.clone(), &mut self.strategy);
        self.sync_strategy();
        if self.spec.strategy == "fedprox" && !self.spec.model.is_torch() {
            ui.label(RichText::new("\u{E4E0} FedProx μ only affects torch workers; the current model is OpenNN.").color(palette::WARNING));
        }
        if self.spec.strategy == "median" || self.spec.strategy == "trimmed_mean" || self.spec.strategy == "krum" {
            ui.label(RichText::new("Robust aggregation tolerates a minority of faulty or malicious (Byzantine) clients at the cost of statistical efficiency.").small().weak());
        }
    }

    fn step_topology(&mut self, ui: &mut Ui) {
        let mut clients = self.spec.clients as u32;
        let mut wpc = self.spec.workers_per_client as u32;
        let mut aggs = self.spec.aggregators as u32;
        let mut devs = self.spec.devices as u32;
        let mut base = self.spec.base_port as u32;
        form_grid(ui, "wz-topo", |ui| {
            row_label(ui, "Clients", "Client entities hosting training workers (one source each)");
            ui.add(egui::Slider::new(&mut clients, 1..=64));
            ui.end_row();
            row_label(ui, "Workers per client", "Training workers on each client");
            ui.add(egui::Slider::new(&mut wpc, 1..=8));
            ui.end_row();
            if self.spec.paradigm == "hierarchical" {
                row_label(ui, "Aggregators", "Regional aggregators (each gets a contiguous group of clients)");
                ui.add(egui::Slider::new(&mut aggs, 1..=clients.max(1)));
                ui.end_row();
            }
            row_label(
                ui,
                "Devices",
                "Hosts; device 1 runs the main server (with its API endpoint) and the coordinator, clients are spread over the others",
            );
            ui.add(egui::Slider::new(&mut devs, 1..=32));
            ui.end_row();
            row_label(ui, "First device IP", "Following devices increment the last octet");
            ui.text_edit_singleline(&mut self.spec.ip_base);
            ui.end_row();
            row_label(ui, "Routers", "Star: one router · Tree: a root router plus one per device");
            ui.horizontal(|ui| {
                ui.radio_value(&mut self.spec.topology, RouterTopology::Star, "Star");
                ui.radio_value(&mut self.spec.topology, RouterTopology::Tree, "2-level tree");
            });
            ui.end_row();
            row_label(ui, "First port", "Ports are allocated sequentially, so none conflict");
            ui.add(egui::DragValue::new(&mut base).range(1024..=60000));
            ui.end_row();
        });
        self.spec.clients = clients as usize;
        self.spec.workers_per_client = wpc as usize;
        self.spec.aggregators = aggs as usize;
        self.spec.devices = devs as usize;
        self.spec.base_port = base as u16;
        let workers = clients * wpc
            + matches!(self.spec.paradigm.as_str(), "federated" | "hierarchical" | "fusion") as u32
            + if self.spec.paradigm == "hierarchical" { aggs } else { 0 };
        ui.label(
            RichText::new(format!(
                "→ {} · {} · {} · {}",
                nerl_theme::text::plural(devs as usize, "device"),
                nerl_theme::text::plural(clients as usize, "client"),
                nerl_theme::text::plural(clients as usize, "source"),
                nerl_theme::text::plural(workers as usize, "worker")
            ))
            .weak(),
        );
    }

    fn step_data(&mut self, ui: &mut Ui) {
        let p = &mut self.spec.partitioning;
        let method = p.get("method").map(scalar_to_string).unwrap_or_else(|| "iid".into());
        tw::caption(ui, "How the dataset is split across sources");
        for (m, help) in PARTITION_METHODS {
            ui.horizontal(|ui| {
                if ui
                    .radio(method == *m, RichText::new(nerl_model::labels::value("method", m)).strong())
                    .on_hover_text(format!("JSON value: {m}"))
                    .clicked()
                {
                    p.insert("method".into(), Value::from(*m));
                }
                ui.label(RichText::new(*help).weak());
            });
        }
        let mut num = |key: &str, default: &str, label: &str, help: &str, ui: &mut Ui| {
            ui.horizontal(|ui| {
                ui.label(label).on_hover_text(help);
                let mut t = p.get(key).map(scalar_to_string).unwrap_or_else(|| default.into());
                if ui.add(egui::TextEdit::singleline(&mut t).desired_width(80.0)).changed() {
                    let v = t
                        .parse::<f64>()
                        .ok()
                        .and_then(|f| {
                            if f.fract() == 0.0 && !key.starts_with("alpha") {
                                Some(Value::from(f as i64))
                            } else {
                                serde_json::Number::from_f64(f).map(Value::Number)
                            }
                        })
                        .unwrap_or(Value::from(t));
                    p.insert(key.into(), v);
                }
            });
        };
        if method == "dirichlet" {
            num("alpha", "0.5", "α", "concentration: 0.1 = extreme skew, 100 ≈ IID", ui);
        }
        if method == "shards" {
            num("shards_per_source", "2", "Shards per source", "labels each source sees", ui);
        }
        num("seed", "7", "Seed", "partitioning seed", ui);
        form_grid(ui, "wz-data", |ui| {
            row_label(ui, "CSV file", "Dataset used by the experiment");
            ui.horizontal(|ui| {
                ui.text_edit_singleline(&mut self.spec.csv_file_path);
                if ui.small_button("…").clicked() {
                    if let Some(f) = rfd::FileDialog::new().add_filter("CSV", &["csv"]).pick_file() {
                        self.spec.csv_file_path = f.display().to_string();
                    }
                }
            });
            ui.end_row();
            row_label(ui, "Features / labels", "Columns of features and of labels");
            ui.horizontal(|ui| {
                ui.add(egui::TextEdit::singleline(&mut self.spec.num_of_features).desired_width(60.0));
                ui.add(egui::TextEdit::singleline(&mut self.spec.num_of_labels).desired_width(60.0));
            });
            ui.end_row();
            row_label(ui, "Batch size / batches per source", "Samples per batch and batches each source streams");
            ui.horizontal(|ui| {
                ui.add(egui::TextEdit::singleline(&mut self.spec.batch_size).desired_width(60.0));
                ui.add(egui::TextEdit::singleline(&mut self.spec.batches_per_source).desired_width(60.0));
            });
            ui.end_row();
        });
        ui.add_space(6.0);
        tw::caption(ui, "Preview: label mix per source (illustrative)");
        partition_preview(ui, &self.spec);
    }

    fn step_model(&mut self, ui: &mut Ui, st: &State) {
        ui.label("Every member shares one model. Pick where it comes from:");
        ui.add_space(4.0);
        if let Some(dc) = &st.project.dc {
            for (sha, idx) in dc.models() {
                let w = &dc.workers[idx[0]];
                if ui
                    .radio(
                        self.model_label == format!("model of {}", w.name),
                        format!(
                            "Cluster model {} (used by {})",
                            super::inspector::short(&sha),
                            idx.iter().map(|i| dc.workers[*i].name.clone()).collect::<Vec<_>>().join(",")
                        ),
                    )
                    .clicked()
                {
                    self.spec.model = w.model.clone();
                    self.model_label = format!("model of {}", w.name);
                }
            }
        }
        for d in &st.project.workers {
            if ui.radio(self.model_label == d.file, format!("Worker file {}", d.file)).clicked() {
                self.spec.model = d.worker.clone();
                self.model_label = d.file.clone();
            }
        }
        ui.add_space(6.0);
        tw::caption(ui, "Templates");
        ui.horizontal_wrapped(|ui| {
            for p in PRESETS.iter().filter(|p| p.torch && !p.name.contains("Federated")) {
                if ui.selectable_label(self.model_label == p.name, p.name).on_hover_text(p.description).clicked() {
                    self.spec.model = (p.build)();
                    self.model_label = p.name.to_string();
                }
            }
        });
        ui.add_space(6.0);
        tw::card(ui, None, |ui| {
            ui.label(RichText::new(format!("Selected: {}", self.model_label)).strong());
            ui.label(RichText::new(self.spec.model.summary()).weak());
            ui.label(RichText::new("You can refine the model later in the Workers page — all members update together.").small().weak());
        });
        let _ = Worker::new_default;
    }

    fn step_rounds(&mut self, ui: &mut Ui) {
        for s in collab::sections_for(&self.spec.paradigm) {
            section_editor(ui, "wz-sec", s, &mut self.spec.sections);
        }
    }

    fn step_review(&mut self, ui: &mut Ui, st: &State) {
        self.sync_strategy();
        if self.preview.is_none() {
            self.preview = Some(generate(&self.spec));
        }
        let Some(p) = &self.preview else { return };
        let errors: Vec<_> = p.validate().into_iter().filter(|i| i.severity == nerl_model::Severity::Error).collect();
        if errors.is_empty() {
            ui.label(RichText::new("\u{E182} The generated cluster passes validation.").color(palette::SUCCESS));
        } else {
            for e in errors.iter().take(6) {
                ui.label(RichText::new(format!("\u{E4F8} {}", e.message)).color(palette::ERROR));
            }
        }
        ui.label(RichText::new("Applying replaces the DC, connection map and experiment of the project (standalone worker files are kept). Undo is available.").small().weak());
        ui.add_space(6.0);
        let current: Vec<(String, String)> = st.project.render(st.settings.documentation);
        for (file, text) in p.render(st.settings.documentation) {
            let old = current.iter().find(|(f, _)| f.split('_').next() == file.split('_').next()).map(|(_, t)| t.as_str()).unwrap_or("");
            let d = diff::diff(old, &text);
            let (a, r) = diff::stats(&d);
            egui::CollapsingHeader::new(RichText::new(format!("{file}   +{a}  −{r}")).monospace())
                .id_salt(("diff", &file))
                .show(ui, |ui| diff::show(ui, &file, &d));
        }
        if ui.small_button("\u{E036} regenerate").clicked() {
            self.preview = None;
        }
    }

    fn apply(&mut self, st: &mut State) {
        self.sync_strategy();
        let p = generate(&self.spec);
        st.project.dc = p.dc;
        st.project.conn = p.conn;
        st.project.exp = p.exp;
        st.project.dc_file = p.dc_file;
        st.project.conn_file = p.conn_file;
        st.project.exp_file = p.exp_file;
        st.layout.positions.clear();
        st.selection = crate::state::Selection::Collab(0);
        st.view = View::Cluster;
        st.toasts.success(format!("Generated the '{}' {} cluster", self.spec.name, self.spec.paradigm));
        self.applied = true;
    }
}

/// Deterministic xorshift RNG for the preview.
struct Rng(u64);
impl Rng {
    fn next(&mut self) -> f64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 >> 11) as f64 / (1u64 << 53) as f64
    }
    fn normal(&mut self) -> f64 {
        let (u, v) = (self.next().max(1e-12), self.next());
        (-2.0 * u.ln()).sqrt() * (std::f64::consts::TAU * v).cos()
    }
    /// Marsaglia–Tsang gamma sampler.
    fn gamma(&mut self, a: f64) -> f64 {
        if a < 1.0 {
            return self.gamma(a + 1.0) * self.next().powf(1.0 / a);
        }
        let d = a - 1.0 / 3.0;
        let c = 1.0 / (9.0 * d).sqrt();
        loop {
            let x = self.normal();
            let v = (1.0 + c * x).powi(3);
            if v > 0.0 && self.next().ln() < 0.5 * x * x + d - d * v + d * v.ln() {
                return d * v;
            }
        }
    }
}

fn partition_preview(ui: &mut Ui, spec: &ClusterSpec) {
    let labels = spec.num_of_labels.parse::<usize>().unwrap_or(3).clamp(1, 12);
    let sources = spec.clients.clamp(1, 16);
    let p = &spec.partitioning;
    let method = p.get("method").map(scalar_to_string).unwrap_or_default();
    let seed = p.get("seed").map(scalar_to_string).and_then(|s| s.parse().ok()).unwrap_or(7u64);
    let mut rng = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
    let colors = [
        palette::CRIMSON,
        palette::INFO,
        palette::SUCCESS,
        palette::WARNING,
        palette::role::API_SERVER,
        palette::role::SOURCE,
        palette::role::FED_CLIENT,
        palette::ERROR,
    ];
    let rows: Vec<Vec<f64>> = (0..sources)
        .map(|s| match method.as_str() {
            "dirichlet" => {
                let alpha = p.get("alpha").map(scalar_to_string).and_then(|a| a.parse().ok()).unwrap_or(0.5f64).max(0.01);
                let g: Vec<f64> = (0..labels).map(|_| rng.gamma(alpha)).collect();
                let sum: f64 = g.iter().sum::<f64>().max(1e-9);
                g.into_iter().map(|x| x / sum).collect()
            }
            "shards" => {
                let k = p.get("shards_per_source").map(scalar_to_string).and_then(|a| a.parse().ok()).unwrap_or(2usize).clamp(1, labels);
                (0..labels).map(|l| if (0..k).any(|j| (s * k + j) % labels == l) { 1.0 / k as f64 } else { 0.0 }).collect()
            }
            "contiguous" => {
                // assumes rows are grouped by label: each source gets a window
                let start = s as f64 * labels as f64 / sources as f64;
                let end = (s + 1) as f64 * labels as f64 / sources as f64;
                (0..labels).map(|l| ((end.min(l as f64 + 1.0) - start.max(l as f64)).max(0.0)) / (end - start)).collect()
            }
            _ => vec![1.0 / labels as f64; labels],
        })
        .collect();
    let width = ui.available_width().min(560.0);
    for (s, row) in rows.iter().enumerate() {
        ui.horizontal(|ui| {
            ui.label(RichText::new(format!("source_{:<2}", s + 1)).monospace().small());
            let (rect, _) = ui.allocate_exact_size(egui::vec2(width - 80.0, 14.0), egui::Sense::hover());
            let mut x = rect.min.x;
            for (l, frac) in row.iter().enumerate() {
                let w = rect.width() * *frac as f32;
                ui.painter().rect_filled(
                    egui::Rect::from_min_size(egui::pos2(x, rect.min.y), egui::vec2(w, rect.height())),
                    2,
                    colors[l % colors.len()],
                );
                x += w;
            }
        });
    }
    ui.label(RichText::new("Each colour is a label. The real split is computed by the Python ApiServer from the CSV.").small().weak());
}
