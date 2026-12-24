//! Overview page: project summary, quick actions, examples and recent projects.

use crate::state::{State, View};
use egui::{RichText, Ui};
use nerl_model::{DocKind, Severity};
use nerl_theme::{palette, widgets as tw, ThemeMode};
use std::path::PathBuf;

/// File actions the shell performs on behalf of this page.
pub enum Action {
    New,
    Open,
    Import,
    OpenRecent(PathBuf),
    OpenExample(PathBuf),
}

#[derive(Default)]
pub struct HomeView {
    action: Option<Action>,
}

/// Example project folders shipped with Nerlnet.
fn examples(root: &str) -> Vec<(String, PathBuf)> {
    let root = PathBuf::from(root);
    [
        ("Synthetic 3-gaussians (debug, 1 device)", "inputJsonsFiles/debug"),
        ("libtorch · 1 source, 4 workers", "examples/torch/s1_w4_syntetic"),
        ("MNIST vision (3 devices)", "inputJsonsFiles/vision"),
        ("Tiles MNIST (distributed)", "examples/tiles3_mnist_example"),
        ("Synthetic 8 devices", "examples/syntetic_norm/8DevicesTest"),
    ]
    .iter()
    .map(|(n, p)| (n.to_string(), root.join(p)))
    .filter(|(_, p)| p.is_dir())
    .collect()
}

impl HomeView {
    pub fn take_action(&mut self) -> Option<Action> {
        self.action.take()
    }

    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        let mode = if st.settings.dark { ThemeMode::Dark } else { ThemeMode::Light };
        let c = nerl_theme::colors(mode);
        super::page(ui, "home", |ui| {
            // hero
            egui::Frame::new().fill(c.panel).stroke(egui::Stroke::new(1.0, c.border)).corner_radius(14).inner_margin(22).show(ui, |ui| {
                // full width, like the cards below (one right edge for the whole page)
                ui.set_width(ui.available_width());
                ui.horizontal(|ui| {
                    ui.add(nerl_theme::assets::logo(mode).fit_to_exact_size(egui::vec2(132.0, 120.0)));
                    ui.add_space(18.0);
                    ui.vertical(|ui| {
                        ui.label(RichText::new("Welcome to NerlDesigner").font(egui::FontId::new(26.0, nerl_theme::fonts::heading_family())).color(c.text));
                        ui.label(RichText::new("Design distributed machine-learning clusters for the edge: devices, the main server, routers, sources, clients, workers and experiments — then export the JSON files Nerlnet runs.").size(13.5).color(c.text_weak));
                        ui.add_space(10.0);
                        ui.horizontal_wrapped(|ui| {
                            if tw::primary_button(ui, "\u{E3D4}  New project").clicked() {
                                self.action = Some(Action::New);
                            }
                            if ui.button("\u{E256}  Open folder…").clicked() {
                                self.action = Some(Action::Open);
                            }
                            if ui.button("\u{E20C}  Import JSON…").clicked() {
                                self.action = Some(Action::Import);
                            }
                            if ui.button("\u{EB58}  Open cluster designer").clicked() {
                                st.view = View::Cluster;
                            }
                        });
                    });
                });
            });
            ui.add_space(16.0);

            // stats
            let p = &st.project;
            let dc = p.dc.as_ref();
            let n = |f: &dyn Fn(&nerl_model::DistributedConfig) -> usize| dc.map(f).unwrap_or(0).to_string();
            let models = dc.map(|d| d.models().len()).unwrap_or(0);
            let phases = p.exp.as_ref().map(|e| e.phases.len()).unwrap_or(0);
            ui.horizontal_wrapped(|ui| {
                tw::stat_tile(ui, &n(&|d| d.devices.len()), "devices", nerl_theme::palette::role::DEVICE);
                tw::stat_tile(ui, &n(&|d| d.routers.len()), "routers", nerl_theme::palette::role::ROUTER);
                tw::stat_tile(ui, &n(&|d| d.sources.len()), "sources", nerl_theme::palette::role::SOURCE);
                tw::stat_tile(ui, &n(&|d| d.clients.len()), "clients", nerl_theme::palette::role::CLIENT);
                tw::stat_tile(ui, &n(&|d| d.workers.len()), "workers", nerl_theme::palette::role::WORKER);
                tw::stat_tile(ui, &models.to_string(), "distinct models", nerl_theme::palette::VIOLET);
                tw::stat_tile(ui, &phases.to_string(), "phases", c.text);
            });
            ui.add_space(16.0);

            ui.columns(2, |cols| {
                tw::card_full(&mut cols[0], Some("Project files"), |ui| {
                    let docs: [(DocKind, bool, String, View); 3] = [
                        (DocKind::Dc, st.project.dc.is_some(), st.project.dc_file.clone(), View::Config),
                        (DocKind::Conn, st.project.conn.is_some(), st.project.conn_file.clone(), View::Cluster),
                        (DocKind::Exp, st.project.exp.is_some(), st.project.exp_file.clone(), View::Experiment),
                    ];
                    // a new project has not created its files yet: say so calmly (not "missing")
                    let new_project = st.dir.is_none();
                    for (kind, present, file, view) in docs {
                        ui.horizontal(|ui| {
                            let (state, col) = match (present, new_project) {
                                (true, _) => ("present", palette::SUCCESS),
                                (false, true) => ("not created yet", palette::INFO),
                                (false, false) => ("missing", palette::WARNING),
                            };
                            tw::badge(ui, state, col);
                            ui.label(RichText::new(kind.label()).strong());
                            // the file name gets what the Open button leaves (full name on hover),
                            // with a gap before the button
                            let room = (ui.available_width() - 64.0 - 10.0).max(40.0);
                            nerl_theme::text::fitted_label(
                                ui,
                                if file.is_empty() { "—" } else { &file },
                                egui::TextStyle::Body.resolve(ui.style()),
                                ui.visuals().weak_text_color(),
                                room,
                            );
                            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                                let label = if present { "Open ›" } else { "Set up ›" };
                                if ui.small_button(label).clicked() {
                                    st.view = view;
                                }
                            });
                        });
                    }
                    let nw = st.project.workers.len();
                    ui.horizontal(|ui| {
                        tw::badge(ui, &format!("{nw}"), if nw > 0 { palette::role::WORKER } else { palette::role::DEVICE });
                        ui.label(RichText::new("Standalone worker files").strong());
                        ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                            if ui.small_button("Open ›").clicked() {
                                st.view = View::Workers;
                            }
                        });
                    });
                    ui.add_space(6.0);
                    let (e, w) = st.issue_counts();
                    let issues: Vec<_> = st.issues().iter().filter(|i| i.severity == Severity::Error).take(4).cloned().collect();
                    ui.horizontal(|ui| {
                        tw::badge(ui, &nerl_theme::text::plural(e, "error"), if e > 0 { palette::ERROR } else { palette::SUCCESS });
                        tw::badge(ui, &nerl_theme::text::plural(w, "warning"), if w > 0 { palette::WARNING } else { palette::SUCCESS });
                        if ui.link("Show all").clicked() {
                            st.view = View::Validation;
                        }
                    });
                    for i in issues {
                        ui.label(RichText::new(format!("• {}", i.message)).small().color(palette::ERROR));
                    }
                });
                let root = st.settings.nerlnet_root.clone();
                tw::card_full(&mut cols[1], Some("Examples & recent"), |ui| {
                    let ex = examples(&root);
                    if ex.is_empty() {
                        ui.weak(super::run::examples_hint());
                    }
                    for (name, path) in ex {
                        if ui.link(format!("\u{E24A} {name}")).on_hover_text(path.display().to_string()).clicked() {
                            self.action = Some(Action::OpenExample(path));
                        }
                    }
                    if !st.settings.recent.is_empty() {
                        ui.add_space(6.0);
                        tw::caption(ui, "Recent");
                        for r in st.settings.recent.clone() {
                            // long paths keep their end (…/parent/project), full path on hover
                            let max_chars = ((ui.available_width() - 24.0) / 7.0).max(12.0) as usize;
                            let shown = nerl_theme::text::elide_start_chars(&r.display().to_string(), max_chars);
                            if ui.link(format!("\u{E1A0} {shown}")).on_hover_text(r.display().to_string()).clicked() {
                                self.action = Some(Action::OpenRecent(r));
                            }
                        }
                    }
                });
            });
            ui.add_space(16.0);
            tw::card_full(ui, Some("How it fits together"), |ui| {
                for (icon, title, text) in [
                    ("\u{EB58}", "Cluster", "Place the main server, routers, sources and clients on devices and draw router links. This writes the dc_ and conn_ files."),
                    ("\u{E74E}", "Workers", "Build libtorch models with the layer designer (shape inference, templates) or plug in ONNX models; legacy OpenNN workers convert in one click."),
                    ("\u{E79E}", "Experiment", "Split the dataset into training / prediction phases and choose which source feeds which workers, and at what precision."),
                    ("\u{E3D0}", "Run", "Build Nerlnet, start it and open JupyterLab with the generated files."),
                ] {
                    ui.horizontal(|ui| {
                        ui.label(RichText::new(icon).size(18.0));
                        ui.label(RichText::new(title).strong());
                        ui.add(egui::Label::new(RichText::new(text).color(c.text_weak)).wrap());
                    });
                }
            });
        });
    }
}
