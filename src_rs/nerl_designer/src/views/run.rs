//! Run page: build / run Nerlnet, launch JupyterLab, probe the cluster.

use crate::process::{open_external, Proc};
use crate::state::State;
use egui::{RichText, Ui};
use nerl_theme::{palette, widgets as tw};
use std::net::{SocketAddr, TcpStream, ToSocketAddrs};
use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use std::time::Duration;

/// Title of the Run page's card that holds the Nerlnet checkout folder (other
/// pages point the user to it by this name).
pub const NERLNET_FOLDER_CARD: &str = "Nerlnet folder";

/// Overview hint shown when no Nerlnet folder is set: names the card exactly.
pub fn examples_hint() -> String {
    format!("Set the folder in Run › {NERLNET_FOLDER_CARD} to list the bundled examples.")
}

#[derive(Clone)]
struct Probe {
    entity: String,
    addr: String,
    ok: Option<bool>,
}

#[derive(Default)]
pub struct RunView {
    procs: Vec<Proc>,
    shown: usize,
    probes: Arc<Mutex<Vec<Probe>>>,
    jupyter_url: Option<String>,
}

impl RunView {
    fn root(st: &State) -> Option<PathBuf> {
        let p = PathBuf::from(&st.settings.nerlnet_root);
        p.join("NerlnetRun.sh").is_file().then_some(p)
    }

    fn launch(&mut self, st: &mut State, title: &str, script: &str, args: &[&str]) {
        let Some(root) = Self::root(st) else {
            st.toasts.error("Set a valid Nerlnet folder first");
            return;
        };
        let path = root.join(script);
        if !path.is_file() {
            st.toasts.error(format!("{script} not found in {}", root.display()));
            return;
        }
        match Proc::spawn(
            title,
            "bash",
            &std::iter::once(path.display().to_string()).chain(args.iter().map(|a| a.to_string())).collect::<Vec<_>>(),
            &root,
        ) {
            Ok(p) => {
                self.procs.push(p);
                self.shown = self.procs.len() - 1;
                st.toasts.info(format!("Started {title}"));
            }
            Err(e) => st.toasts.error(format!("{title}: {e}")),
        }
    }

    fn probe(&mut self, st: &State) {
        let Some(dc) = &st.project.dc else { return };
        let mut list = Vec::new();
        for d in &dc.devices {
            for e in &d.entities {
                if let Some(p) = dc.entity_port(e) {
                    list.push(Probe { entity: e.clone(), addr: format!("{}:{p}", d.ipv4), ok: None });
                }
            }
        }
        *self.probes.lock().expect("probes") = list.clone();
        for (i, p) in list.into_iter().enumerate() {
            let probes = self.probes.clone();
            std::thread::spawn(move || {
                let ok = p
                    .addr
                    .to_socket_addrs()
                    .ok()
                    .and_then(|mut a| a.next())
                    .map(|a: SocketAddr| TcpStream::connect_timeout(&a, Duration::from_millis(800)).is_ok())
                    .unwrap_or(false);
                if let Ok(mut v) = probes.lock() {
                    if let Some(x) = v.get_mut(i) {
                        x.ok = Some(ok);
                    }
                }
            });
        }
    }

    pub fn ui(&mut self, ui: &mut Ui, st: &mut State) {
        super::page(ui, "run", |ui| {
            tw::page_header(ui, "Run", "Build Nerlnet, run it with this project's files, and open JupyterLab");
            // the recommended way first: NerlWorld runs the whole experiment
            tw::card_full(ui, None, |ui| {
                ui.horizontal(|ui| {
                    ui.label(RichText::new(nerl_theme::icons::GLOBE_HEMISPHERE_WEST).size(26.0).color(nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui)).accent_ink));
                    let text_w = (ui.available_width() - 200.0).max(240.0);
                    ui.allocate_ui_with_layout(egui::vec2(text_w, 0.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                        ui.set_width(text_w);
                        ui.label(RichText::new("Run the experiment in NerlWorld").size(16.0).strong());
                        ui.add(
                            egui::Label::new(
                                RichText::new("Recommended: NerlWorld never changes your files, starts Nerlnet on every device, runs each phase with live progress and keeps the results to read and compare.")
                                    .weak(),
                            )
                            .wrap(),
                        );
                    });
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if tw::primary_button(ui, &format!("{}  Run in NerlWorld", nerl_theme::icons::GLOBE_HEMISPHERE_WEST))
                            .on_hover_text("Save the project and open it in NerlWorld")
                            .clicked()
                        {
                            st.request_command = Some(crate::palette_cmd::Command::RunInWorld);
                        }
                    });
                });
            });
            ui.add_space(10.0);
            tw::card_full(ui, Some(format!("\u{E24A} {NERLNET_FOLDER_CARD}").as_str()), |ui| {
                ui.horizontal(|ui| {
                    let ok = Self::root(st).is_some();
                    ui.add(egui::TextEdit::singleline(&mut st.settings.nerlnet_root).desired_width(420.0));
                    if ui.button("…").clicked() {
                        if let Some(d) = rfd::FileDialog::new().pick_folder() {
                            st.settings.nerlnet_root = d.display().to_string();
                        }
                    }
                    if ui.button("Detect").clicked() {
                        if let Some(d) = crate::settings::detect_nerlnet_root() {
                            st.settings.nerlnet_root = d.display().to_string();
                        }
                    }
                    tw::badge(ui, if ok { "found" } else { "not found" }, if ok { palette::SUCCESS } else { palette::ERROR });
                });
                ui.label(
                    RichText::new("The folder that contains NerlnetInstall.sh, NerlnetRun.sh and NerlnetJupyterLaunch.sh.").small().weak(),
                );
            });
            ui.add_space(10.0);
            tw::card_full(ui, Some("\u{E3D0} Run by hand (notebooks and scripts)"), |ui| {
                ui.horizontal_wrapped(|ui| {
                    if ui.button("\u{E80E} Build Nerlnet").on_hover_text("Runs ./NerlnetInstall.sh build in the Nerlnet folder").clicked() {
                        self.launch(st, "Build", "NerlnetInstall.sh", &["build"]);
                    }
                    if ui
                        .button("\u{E3D0} Start Nerlnet")
                        .on_hover_text(
                            "Runs ./NerlnetRun.sh with this project's files (for notebooks and scripts; NerlWorld starts it by itself)",
                        )
                        .clicked()
                    {
                        self.launch(st, "Nerlnet", "NerlnetRun.sh", &[]);
                    }
                    if ui.button("\u{E34E} Launch JupyterLab").on_hover_text("Runs ./NerlnetJupyterLaunch.sh").clicked() {
                        self.launch(st, "JupyterLab", "NerlnetJupyterLaunch.sh", &[]);
                    }
                    if ui
                        .button("\u{E248} Save into the Nerlnet folder")
                        .on_hover_text("Writes the files into inputJsonsFiles/, where the API server's JSON directory parser finds them")
                        .clicked()
                    {
                        if let Some(root) = Self::root(st) {
                            let dir = root.join("inputJsonsFiles").join(st.project_name().replace(' ', "_"));
                            let bundled = crate::examples::bundled_example(&dir, Some(&root));
                            match bundled.map_or_else(
                                || st.project.save_to_dir(&dir, st.settings.documentation).map_err(|e| e.to_string()),
                                |name| {
                                    Err(format!(
                                        "{} holds the bundled example “{name}”, which stays unchanged: save a copy first",
                                        dir.display()
                                    ))
                                },
                            ) {
                                Ok(w) => {
                                    st.toasts.success(format!("Wrote {} to {}", nerl_theme::text::plural(w.len(), "file"), dir.display()))
                                }
                                Err(e) => st.toasts.error(e),
                            }
                        }
                    }
                });
                if let Some(url) = self.jupyter_url.clone() {
                    ui.horizontal(|ui| {
                        ui.label("JupyterLab:");
                        if ui.link(&url).clicked() {
                            open_external(&url);
                        }
                    });
                }
            });
            ui.add_space(10.0);
            tw::card_full(ui, Some("\u{E4EA} Cluster reachability"), |ui| {
                if ui
                    .button("Probe entity ports")
                    .on_hover_text("TCP connect to every entity (device IP : port) from this machine")
                    .clicked()
                {
                    self.probe(st);
                }
                if self.probes.lock().map(|p| p.is_empty()).unwrap_or(true) {
                    ui.label(
                        RichText::new(
                            "Checks from this machine that every entity's port answers (device address : port). Start Nerlnet first.",
                        )
                        .small()
                        .weak(),
                    );
                }
                let probes = self.probes.lock().map(|p| p.clone()).unwrap_or_default();
                if probes.iter().any(|p| p.ok.is_none()) {
                    ui.ctx().request_repaint_after(Duration::from_millis(200));
                }
                egui::Grid::new("probes").num_columns(3).striped(true).show(ui, |ui| {
                    for p in probes {
                        let (t, c) = match p.ok {
                            None => ("…", palette::INFO),
                            Some(true) => ("listening", palette::SUCCESS),
                            Some(false) => ("no answer", palette::ERROR),
                        };
                        ui.label(&p.entity);
                        ui.monospace(&p.addr);
                        tw::badge(ui, t, c);
                        ui.end_row();
                    }
                });
            });
            ui.add_space(10.0);
            tw::card_full(ui, Some("\u{E562} Console"), |ui| {
                if self.procs.is_empty() {
                    ui.weak("No process started yet.");
                    return;
                }
                ui.horizontal(|ui| {
                    for (i, p) in self.procs.iter_mut().enumerate() {
                        let running = p.running();
                        let label = format!("{} {}", if running { "●" } else { "○" }, p.title);
                        if ui
                            .selectable_label(
                                self.shown == i,
                                RichText::new(label).color(if running { palette::SUCCESS } else { ui.visuals().weak_text_color() }),
                            )
                            .clicked()
                        {
                            self.shown = i;
                        }
                    }
                });
                if let Some(p) = self.procs.get_mut(self.shown) {
                    let running = p.running();
                    if p.title == "JupyterLab" {
                        if let Some(u) = p.find_url() {
                            self.jupyter_url = Some(u);
                        }
                    }
                    ui.horizontal(|ui| {
                        if running && ui.button(RichText::new("\u{E46C} Stop").color(palette::ERROR)).clicked() {
                            p.kill();
                        }
                        if ui.button("\u{E198} Copy log").clicked() {
                            ui.ctx().copy_text(p.lines().join("\n"));
                        }
                    });
                    let lines = p.lines();
                    egui::ScrollArea::vertical().max_height(360.0).stick_to_bottom(true).auto_shrink([false, false]).show(ui, |ui| {
                        for l in lines.iter().rev().take(1500).rev() {
                            let col = if l.contains("ERROR") || l.contains("rror") {
                                palette::ERROR
                            } else if l.contains("WARN") {
                                palette::WARNING
                            } else {
                                ui.visuals().text_color()
                            };
                            ui.label(RichText::new(l).monospace().size(11.5).color(col));
                        }
                    });
                    if running {
                        ui.ctx().request_repaint_after(Duration::from_millis(300));
                    }
                }
            });
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The Overview hint must name the Run card exactly as it is titled.
    #[test]
    fn examples_hint_names_the_run_card() {
        let hint = examples_hint();
        assert!(hint.contains(&format!("Run › {NERLNET_FOLDER_CARD}")), "{hint}");
        assert!(!hint.contains("Settings"), "{hint}");
        assert_eq!(NERLNET_FOLDER_CARD, "Nerlnet folder");
    }
}
