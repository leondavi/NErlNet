//! Overview page: project summary, quick actions, examples and recent projects.

use crate::state::{State, View};
use egui::{RichText, Ui};
use nerl_model::{DocKind, Severity};
use nerl_theme::{palette, widgets as tw, ThemeMode};
use std::path::PathBuf;

/// File actions the shell performs on behalf of this page.
pub enum Action {
    New,
    NewCluster,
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
    crate::examples::listed(&PathBuf::from(root))
}

impl HomeView {
    pub fn take_action(&mut self) -> Option<Action> {
        self.action.take()
    }

    /// The first-cluster checklist: a cluster with workers, an experiment, no
    /// validation errors, saved and run in NerlWorld. Each open step has its action.
    fn welcome(&mut self, ui: &mut Ui, st: &mut State, c: &nerl_theme::Colors) {
        use crate::palette_cmd::Command;
        let dc = st.project.dc.as_ref();
        let cluster = dc.is_some_and(|d| !d.devices.is_empty() && !d.clients.is_empty() && !d.workers.is_empty());
        let experiment = st.project.exp.as_ref().is_some_and(|e| !e.phases.is_empty());
        let (errors, _) = st.issue_counts();
        let valid = cluster && errors == 0;
        let saved = st.dir.is_some() && !st.dirty();
        let steps = [
            (
                cluster,
                "Place devices, entities and workers",
                "answer four questions in the New cluster wizard, open an example, or add them on the Cluster page",
            ),
            (experiment, "Describe the experiment", "the dataset, a training and a prediction phase, which source feeds which workers"),
            (valid, "Fix what validation finds", "most messages come with a one-click fix"),
            (saved, "Save and run it in NerlWorld", "NerlWorld starts Nerlnet, runs every phase and keeps the results"),
        ];
        let done = steps.iter().filter(|s| s.0).count();
        let first_open = steps.iter().position(|s| !s.0);
        let root = st.settings.nerlnet_root.clone();
        tw::card_full(ui, None, |ui| {
            ui.horizontal(|ui| {
                ui.label(RichText::new(nerl_theme::icons::GRADUATION_CAP).size(20.0).color(c.accent_ink));
                ui.label(RichText::new("Your first cluster").size(17.0).strong().color(c.text));
                ui.label(RichText::new(format!("{done} of 4 done")).color(c.text_weak));
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui
                        .small_button("Hide")
                        .on_hover_text("Hide this checklist (View menu › Hide the first-cluster checklist brings it back)")
                        .clicked()
                    {
                        st.settings.hide_welcome = true;
                    }
                    ui.hyperlink_to("NerlDesigner guide", "https://github.com/leondavi/NErlNet/wiki/NerlDesigner");
                });
            });
            ui.add_space(4.0);
            for (i, (ok, title, detail)) in steps.iter().enumerate() {
                ui.horizontal_top(|ui| {
                    let (sym, color) =
                        if *ok { (nerl_theme::icons::CHECK_CIRCLE, palette::SUCCESS) } else { (nerl_theme::icons::CIRCLE, c.text_weak) };
                    ui.add_space(0.0);
                    ui.label(RichText::new(sym).size(16.0).color(color));
                    ui.add_space(4.0);
                    // text column, then the step's buttons at a fixed place on the right
                    let text_w = (ui.available_width() - 260.0).max(220.0);
                    ui.allocate_ui_with_layout(egui::vec2(text_w, 0.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                        ui.set_width(text_w);
                        ui.label(RichText::new(format!("{}. {title}", i + 1)).strong().color(c.text));
                        ui.add(egui::Label::new(RichText::new(*detail).size(12.0).color(c.text_weak)).wrap());
                    });
                    let current = first_open == Some(i);
                    let button = |ui: &mut Ui, text: &str| if current { tw::primary_button(ui, text) } else { ui.button(text) };
                    match i {
                        0 if !ok => {
                            if button(ui, "New cluster…")
                                .on_hover_text("Four short steps: devices, workers and model, data flow, review")
                                .clicked()
                            {
                                self.action = Some(Action::NewCluster);
                            }
                            let example = PathBuf::from(&root).join("examples/local_single_machine");
                            if example.is_dir()
                                && ui
                                    .button("Open the example")
                                    .on_hover_text(format!("{} (read-only: changes are saved as a copy)", example.display()))
                                    .clicked()
                            {
                                self.action = Some(Action::OpenExample(example));
                            }
                            if ui.button("FL wizard").on_hover_text("Generate a federated or collaborative cluster from a recipe").clicked()
                            {
                                st.request_command = Some(Command::FlWizard);
                            }
                        }
                        // the guard draws the step's button (only for its own row)
                        1 if !ok && button(ui, "Open Experiment").clicked() => st.view = View::Experiment,
                        2 if !ok && button(ui, "Show validation").clicked() => st.view = View::Validation,
                        3 if ui
                            .add_enabled_ui(valid, |ui| button(ui, "Run in NerlWorld"))
                            .inner
                            .on_disabled_hover_text("Finish the steps above first")
                            .clicked() =>
                        {
                            st.request_command = Some(Command::RunInWorld)
                        }
                        _ => {}
                    }
                });
                ui.add_space(4.0);
            }
        });
        ui.add_space(16.0);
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
                    nerl_theme::logo::logo(ui, egui::vec2(132.0, 120.0));
                    ui.add_space(18.0);
                    ui.vertical(|ui| {
                        ui.label(RichText::new("Welcome to NerlDesigner").font(egui::FontId::new(26.0, nerl_theme::fonts::heading_family())).color(c.text));
                        ui.label(RichText::new("Design distributed machine-learning clusters for the edge: devices, the main server, routers, sources, clients, workers and experiments — then export the JSON files Nerlnet runs.").size(13.5).color(c.text_weak));
                        ui.add_space(10.0);
                        ui.horizontal_wrapped(|ui| {
                            if tw::primary_button(ui, &format!("{}  New cluster…", nerl_theme::icons::MAGIC_WAND))
                                .on_hover_text("A short step-by-step wizard for a first cluster (⇧⌘N)")
                                .clicked()
                            {
                                self.action = Some(Action::NewCluster);
                            }
                            if ui.button("\u{E3D4}  New project").on_hover_text("A ready-to-run single-machine project (⌘N)").clicked() {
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
            if !st.settings.hide_welcome {
                self.welcome(ui, st, &c);
            }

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
                        if ui
                            .link(format!("\u{E24A} {name}"))
                            .on_hover_text(format!("{} (read-only: changes are saved as a copy)", path.display()))
                            .clicked()
                        {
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
