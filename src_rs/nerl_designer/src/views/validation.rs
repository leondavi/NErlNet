//! Validation page: every issue across documents, filterable, click to navigate.

use crate::state::{ModelTarget, Selection, State, View};
use egui::{RichText, Ui};
use nerl_model::validate::quick_fix;
use nerl_model::{Doc, Loc, Severity};
use nerl_theme::{icons, palette, widgets as tw};

pub struct ValidationView {
    show_errors: bool,
    show_warnings: bool,
    show_info: bool,
    filter: String,
}

impl Default for ValidationView {
    fn default() -> Self {
        ValidationView { show_errors: true, show_warnings: true, show_info: true, filter: String::new() }
    }
}

fn doc_label(d: &Doc) -> &'static str {
    match d {
        Doc::Dc => "DC",
        Doc::Conn => "Links",
        Doc::Exp => "Experiment",
        Doc::WorkerFile(_) => "Worker file",
    }
}

/// Navigate to the element an issue points at.
pub fn navigate(st: &mut State, doc: &Doc, loc: &Loc) {
    match (doc, loc) {
        (Doc::WorkerFile(i), _) => {
            st.model_target = Some(ModelTarget::File(*i));
            st.view = View::Workers;
        }
        (Doc::Exp, Loc::Phase(p)) => {
            st.focus_phase = Some((*p, None));
            st.view = View::Experiment;
        }
        (Doc::Exp, Loc::Piece(p, s)) => {
            st.focus_phase = Some((*p, Some(*s)));
            st.view = View::Experiment;
        }
        (Doc::Exp, _) => st.view = View::Experiment,
        (_, Loc::Worker(w)) => {
            st.model_target = Some(ModelTarget::Dc(w.clone()));
            st.selection = Selection::Worker(w.clone());
            st.view = View::Workers;
        }
        (_, Loc::Entity(e)) => {
            st.selection = Selection::Entity(e.clone());
            st.view = View::Cluster;
        }
        (_, Loc::Device(d)) => {
            st.selection = Selection::Device(*d);
            st.view = View::Cluster;
        }
        (_, Loc::Link(a, b)) => {
            st.selection = Selection::Link(a.clone(), b.clone());
            st.view = View::Cluster;
        }
        (_, Loc::Collaboration(name)) => {
            if let Some(i) = st.project.dc.as_ref().and_then(|d| d.collaborations.iter().position(|c| &c.name == name)) {
                st.selection = Selection::Collab(i);
            }
            st.view = View::Cluster;
        }
        (_, Loc::Settings) => {
            st.selection = Selection::Settings;
            st.view = View::Config;
        }
        _ => st.view = View::Config,
    }
}

impl ValidationView {
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        super::page(ui, "validation", |ui| {
            tw::page_header(
                ui,
                "Validation",
                "Every rule Nerlnet relies on, checked across the DC, connection map, experiment and worker files",
            );
            let issues = st.issues().to_vec();
            let count = |s: Severity| issues.iter().filter(|i| i.severity == s).count();
            ui.horizontal(|ui| {
                // "1 note", "2 warnings"; a zero count is neutral, not red or amber
                let mode = nerl_theme::ThemeMode::of_ui(ui);
                let chip = |icon: &str, n: usize, word: &str, col: egui::Color32| {
                    let text = format!("{icon} {}", nerl_theme::text::plural(n, word));
                    if n == 0 {
                        RichText::new(text).color(ui.visuals().weak_text_color())
                    } else {
                        RichText::new(text).color(palette::ink(mode, col))
                    }
                };
                let errors = chip("\u{E4F8}", count(Severity::Error), "error", palette::ERROR);
                let warnings = chip("\u{E4E0}", count(Severity::Warning), "warning", palette::WARNING);
                let notes = chip("\u{E2CE}", count(Severity::Info), "note", palette::INFO);
                ui.toggle_value(&mut self.show_errors, errors);
                ui.toggle_value(&mut self.show_warnings, warnings);
                ui.toggle_value(&mut self.show_info, notes);
                ui.add(egui::TextEdit::singleline(&mut self.filter).hint_text("\u{E30C} filter…").desired_width(220.0));
            });
            ui.add_space(8.0);
            if issues.is_empty() {
                tw::card(ui, None, |ui| {
                    ui.label(
                        RichText::new("\u{E182}  Everything checks out — the project is ready to run.").size(15.0).color(palette::SUCCESS),
                    );
                    ui.add_space(8.0);
                    ui.horizontal(|ui| {
                        if tw::primary_button(ui, &format!("{}  Run in NerlWorld", nerl_theme::icons::GLOBE_HEMISPHERE_WEST))
                            .on_hover_text("Save the project and open it in NerlWorld, which starts Nerlnet and runs the experiment")
                            .clicked()
                        {
                            st.request_command = Some(crate::palette_cmd::Command::RunInWorld);
                        }
                        if st.dirty() && ui.button(format!("{}  Save", nerl_theme::icons::FLOPPY_DISK)).clicked() {
                            st.request_command = Some(crate::palette_cmd::Command::Save);
                        }
                    });
                });
                return;
            }
            let f = self.filter.to_lowercase();
            let mut nav = None;
            let mut fix = None;
            let dc = st.project.dc.clone();
            tw::card(ui, None, |ui| {
                egui::Grid::new("issues").num_columns(3).striped(true).spacing([14.0, 6.0]).show(ui, |ui| {
                    for i in issues.iter() {
                        let show = match i.severity {
                            Severity::Error => self.show_errors,
                            Severity::Warning => self.show_warnings,
                            Severity::Info => self.show_info,
                        };
                        if !show || (!f.is_empty() && !i.message.to_lowercase().contains(&f)) {
                            continue;
                        }
                        let (icon, col) = match i.severity {
                            Severity::Error => ("\u{E4F8}", palette::ERROR),
                            Severity::Warning => ("\u{E4E0}", palette::WARNING),
                            Severity::Info => ("\u{E2CE}", palette::INFO),
                        };
                        ui.label(RichText::new(icon).color(col));
                        tw::badge(ui, doc_label(&i.doc), col);
                        ui.horizontal_wrapped(|ui| {
                            if ui.link(&i.message).on_hover_text("Go to the element").clicked() {
                                nav = Some((i.doc.clone(), i.loc.clone()));
                            }
                            if let Some(q) = dc.as_ref().and_then(|d| quick_fix(d, i)) {
                                if ui.small_button(format!("{} {}", icons::WRENCH, q.label())).clicked() {
                                    fix = Some(q);
                                }
                            }
                        });
                        ui.end_row();
                    }
                });
            });
            if let Some((d, l)) = nav {
                navigate(st, &d, &l);
            }
            if let Some(q) = fix {
                let p = &mut st.project;
                if p.dc.as_mut().is_some_and(|d| q.apply(d, p.conn.as_mut())) {
                    st.toasts.success("Fixed");
                }
            }
        });
    }
}
