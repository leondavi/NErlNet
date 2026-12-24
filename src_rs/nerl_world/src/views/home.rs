//! Workspace page: open / create a workspace, recent workspaces, examples.

use super::widgets::{c, path_label};
use crate::app::{NerlWorldApp, Page};
use crate::config::discover;
use egui::{RichText, Ui};
use nerl_theme::widgets::{card, card_full, page_header, primary_button};
use std::path::{Path, PathBuf};

/// Example folders of the checkout that contain a complete dc/conn/exp set.
fn examples(repo: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    let mut visit = |dir: PathBuf, depth: usize| {
        fn walk(dir: &Path, depth: usize, out: &mut Vec<PathBuf>, root: bool) {
            // the examples folder itself is not an example (its files are the
            // sub-folders' ones)
            // an example holds its own files (discover() also looks one level down,
            // which would list a parent folder such as examples/onnx as well)
            let found = discover(dir);
            let own = |v: &Vec<PathBuf>| v.iter().any(|p| p.parent() == Some(dir));
            if !root && found.iter().all(own) {
                out.push(dir.to_path_buf());
            }
            if depth == 0 {
                return;
            }
            if let Ok(rd) = std::fs::read_dir(dir) {
                let mut subs: Vec<PathBuf> = rd
                    .flatten()
                    .map(|e| e.path())
                    .filter(|p| p.is_dir())
                    .collect();
                subs.sort();
                for s in subs {
                    walk(&s, depth - 1, out, false);
                }
            }
        }
        walk(&dir, depth, &mut out, true);
    };
    visit(repo.join("examples"), 2);
    out.dedup();
    out
}

/// Folders of the user's library (`~/.nerlnet/settings.json` "json_dirs",
/// shared with NerlDesigner) that hold a complete dc / conn / exp set, with
/// the number of files of each kind.
fn library_folders(repo: &Path) -> Vec<(PathBuf, [usize; 3])> {
    use nerl_model::DocKind;
    let settings = nerl_model::user_dirs::UserSettings::load(Some(repo));
    let mut by_dir: std::collections::BTreeMap<PathBuf, [usize; 3]> = Default::default();
    for f in nerl_model::user_dirs::scan(&settings.json_dirs) {
        let Some(dir) = f.path.parent() else { continue };
        let slot = match f.kind {
            DocKind::Dc => 0,
            DocKind::Conn => 1,
            DocKind::Exp => 2,
            DocKind::Worker => continue,
        };
        by_dir.entry(dir.to_path_buf()).or_default()[slot] += 1;
    }
    by_dir
        .into_iter()
        .filter(|(_, n)| n.iter().all(|c| *c > 0))
        .collect()
}

/// Create a workspace folder, as a copy of the example / library folder `src`
/// when given (see [`crate::workspace::copy_example`]).
fn create_from(src: Option<&Path>, dir: &Path) -> Result<(), String> {
    match src {
        Some(src) => crate::workspace::copy_example(src, dir),
        None => std::fs::create_dir_all(dir)
            .map_err(|e| format!("cannot create {}: {e}", dir.display())),
    }
}

/// Folder of the beginner example in the checkout.
pub const FIRST_EXAMPLE: &str = "examples/local_single_machine";

/// Plain-language title of an example: the first heading of its README, or a
/// description for the bundled examples without one.
fn example_title(dir: &Path, rel: &Path) -> Option<String> {
    let rel = rel.to_string_lossy().replace('\\', "/");
    if rel == "examples/local_single_machine/fedavg" {
        return Some("Federated averaging (FedAvg) version of the single-machine example".into());
    }
    let text = std::fs::read_to_string(dir.join("README.md")).ok()?;
    let line = text.lines().find(|l| l.starts_with("# "))?;
    let title = line.trim_start_matches('#').trim();
    // "Start here: Nerlnet on a single machine" – the badge says "start here"
    let title = title.strip_prefix("Start here:").unwrap_or(title).trim();
    (!title.is_empty()).then(|| title.to_string())
}

/// Copy `ex` into a new workspace under ~/NerlWorld and open it.
fn use_example(app: &mut NerlWorldApp, ex: &Path, page: Page) {
    let name = ex
        .file_name()
        .map(|n| n.to_string_lossy().to_string())
        .unwrap_or_else(|| "example".into());
    let base = crate::paths::home_dir().join("NerlWorld");
    let dir = base.join(&name);
    let dir = if dir.exists() {
        base.join(format!("{name}-{}", chrono::Local::now().format("%H%M%S")))
    } else {
        dir
    };
    match create_from(Some(ex), &dir) {
        Ok(()) => {
            app.open_workspace(&dir);
            app.page = page;
        }
        Err(e) => app.toasts.error(e),
    }
}

/// Open the beginner example: the copy made earlier when there is one (so a
/// second click does not pile up copies), else a fresh copy; then the Run step.
pub fn open_first_example(app: &mut NerlWorldApp) {
    let ex = app.repo.join(FIRST_EXAMPLE);
    if !ex.is_dir() {
        app.toasts.error(format!("{FIRST_EXAMPLE} is not in the Nerlnet checkout ({}) – set the checkout in Doctor › Settings", app.repo.display()));
        return;
    }
    let copy = crate::paths::home_dir()
        .join("NerlWorld")
        .join("local_single_machine");
    if discover(&copy).iter().all(|v| !v.is_empty()) {
        app.open_workspace(&copy);
        app.page = Page::Run;
    } else {
        use_example(app, &ex, Page::Run);
    }
}

/// The first-run checklist: install check → open the example → run → read the results.
fn welcome(app: &mut NerlWorldApp, ui: &mut Ui) {
    use crate::doctor::CheckStatus;
    let col = c(ui);
    let checking = app.doctor_running();
    let doctor_fail = app
        .doctor_checks
        .iter()
        .filter(|c| c.status == CheckStatus::Fail)
        .count();
    let installed = !checking && app.doctor_ran_at.is_some() && doctor_fail == 0;
    let ready = app.workspace.is_some() && app.configs.is_complete();
    let completed = app.history.iter().any(|e| e.manifest.status == "completed");
    let seen = completed && app.results.record.is_some();
    let done = [installed, ready, completed, seen]
        .iter()
        .filter(|d| **d)
        .count();
    let mut action: Option<u8> = None;
    let mut hide = false;
    card_full(ui, None, |ui| {
        ui.horizontal(|ui| {
            ui.label(RichText::new(nerl_theme::icons::GRADUATION_CAP).size(20.0).color(col.accent_ink));
            ui.label(RichText::new("Your first experiment").size(17.0).strong().color(col.text));
            ui.label(RichText::new(format!("{done} of 4 done")).color(col.text_weak));
            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                if ui.small_button("Hide").on_hover_text("Hide this checklist (⌘K › Show the first-experiment checklist brings it back)").clicked() {
                    hide = true;
                }
                ui.hyperlink_to("Quick Start guide", "https://github.com/leondavi/NErlNet/wiki/Quick-Start");
            });
        });
        ui.label(
            RichText::new(if done == 4 {
                "All done. Next: open the FedAvg version of the example (Start from an example below) and compare the two runs in Results › Compare."
            } else {
                "Four steps on this computer, about ten minutes: no network and no second machine needed."
            })
            .color(col.text_weak),
        );
        ui.add_space(6.0);
        let ws_title = match &app.workspace {
            Some(ws) if ready => format!("Workspace “{}” is open", ws.name()),
            _ => "Open the single-machine example".to_string(),
        };
        let steps: [(bool, &str, String, &str, u8, bool); 4] = [
            (
                installed,
                "Nerlnet is installed",
                if checking {
                    "checking this computer…".into()
                } else if doctor_fail > 0 {
                    format!(
                        "{} – Doctor shows the fix for each",
                        nerl_theme::text::plural(doctor_fail, "problem")
                    )
                } else {
                    "Erlang, the build and Python are in place".into()
                },
                "Open Doctor",
                0,
                true,
            ),
            (
                ready,
                ws_title.as_str(),
                if ready {
                    "its files are loaded; Setup shows what the run will use".into()
                } else {
                    "4 workers learn on one computer (127.0.0.1); a copy goes to ~/NerlWorld".into()
                },
                "Open the example",
                1,
                true,
            ),
            (
                completed,
                "Run it",
                "NerlWorld starts Nerlnet, sends the files and runs training and prediction".into(),
                "Start Nerlnet & run",
                2,
                ready,
            ),
            (
                seen,
                "Read the results",
                "accuracy about 92 %, loss curves, confusion matrices, bytes per link".into(),
                "Open Results",
                3,
                completed,
            ),
        ];
        let first_open = steps.iter().position(|s| !s.0);
        for (i, (ok, title, detail, label, id, enabled)) in steps.iter().enumerate() {
            ui.horizontal_top(|ui| {
                let (sym, color) = if *ok {
                    (
                        nerl_theme::icons::CHECK_CIRCLE,
                        nerl_theme::palette::SUCCESS,
                    )
                } else {
                    (nerl_theme::icons::CIRCLE, col.text_weak)
                };
                ui.add_space(0.0);
                ui.label(RichText::new(sym).size(16.0).color(color));
                ui.add_space(4.0);
                // text column, then the step's button at a fixed place on the right
                let text_w = (ui.available_width() - 200.0).max(220.0);
                ui.allocate_ui_with_layout(
                    egui::vec2(text_w, 0.0),
                    egui::Layout::top_down(egui::Align::Min),
                    |ui| {
                        ui.set_width(text_w);
                        ui.label(
                            RichText::new(format!("{}. {title}", i + 1))
                                .strong()
                                .color(col.text),
                        );
                        ui.add(
                            egui::Label::new(RichText::new(detail).size(12.0).color(col.text_weak))
                                .wrap(),
                        );
                    },
                );
                if !*ok || *id == 3 {
                    ui.add_enabled_ui(*enabled, |ui| {
                        let current = first_open == Some(i);
                        let r = if current {
                            nerl_theme::widgets::primary_button(ui, label)
                        } else {
                            ui.button(*label)
                        };
                        if r.clicked() {
                            action = Some(*id);
                        }
                    });
                }
            });
            ui.add_space(4.0);
        }
    });
    if hide {
        app.settings.hide_welcome = true;
        app.persist_settings();
        app.toasts
            .info("Checklist hidden – ⌘K finds every step and action");
    }
    match action {
        Some(0) => {
            app.ui.doctor_filter_problems = doctor_fail > 0;
            app.page = Page::Doctor;
        }
        Some(1) => open_first_example(app),
        Some(2) => {
            app.run_now();
        }
        Some(3) => app.page = Page::Results,
        _ => {}
    }
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    egui::ScrollArea::vertical().show(ui, |ui| {
        ui.horizontal(|ui| {
            nerl_theme::logo::mark(ui, 64.0);
            ui.add_space(8.0);
            ui.vertical(|ui| {
                ui.label(RichText::new("Welcome to NerlWorld").size(26.0).strong().color(col.text));
                ui.label(
                    RichText::new("Prepare and execute Nerlnet experiments: choose the cluster files, map entities to machines, launch Nerlnet, run, and gather results.")
                        .color(col.text_weak),
                );
            });
        });
        ui.add_space(14.0);
        if !app.settings.hide_welcome {
            welcome(app, ui);
            ui.add_space(12.0);
        }

        ui.columns(2, |cols| {
            card_full(&mut cols[0], Some("Open a workspace"), |ui| {
                ui.label(
                    RichText::new("A workspace is a folder with dc_*.json, conn_*.json and exp_*.json (a NerlDesigner project folder works as-is). Runs are stored in its results/ folder.")
                        .color(col.text_weak),
                );
                ui.add_space(8.0);
                if primary_button(ui, &format!("{}  Open folder…", nerl_theme::icons::FOLDER_OPEN)).clicked() {
                    if let Some(dir) = rfd::FileDialog::new().set_title("Open NerlWorld workspace").pick_folder() {
                        app.open_workspace(&dir);
                    }
                }
                ui.add_space(10.0);
                nerl_theme::widgets::caption(ui, "Create a new empty workspace");
                ui.horizontal(|ui| {
                    ui.add(egui::TextEdit::singleline(&mut app.ui.new_workspace_name).hint_text("my_experiment").desired_width(180.0));
                    if ui.button("Create in…").clicked() {
                        let name = if app.ui.new_workspace_name.trim().is_empty() { "nerlworld_experiment".to_string() } else { app.ui.new_workspace_name.trim().to_string() };
                        if let Some(parent) = rfd::FileDialog::new().set_title("Where to create the workspace").pick_folder() {
                            let dir = parent.join(name);
                            match create_from(None, &dir) {
                                Ok(()) => app.open_workspace(&dir),
                                Err(e) => app.toasts.error(e),
                            }
                        }
                    }
                });
            });
            card_full(&mut cols[1], Some("Recent workspaces"), |ui| {
                if app.settings.recent_workspaces.is_empty() {
                    ui.label(RichText::new("Nothing yet – open a folder or start from an example below.").color(col.text_weak));
                }
                let recent = app.settings.recent_workspaces.clone();
                for dir in recent {
                    let exists = dir.is_dir();
                    ui.horizontal(|ui| {
                        let name = dir.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
                        let current = app.workspace.as_ref().is_some_and(|w| w.dir == dir);
                        let label = if current { format!("› {name}") } else { name };
                        if ui.add_enabled(exists, egui::Button::new(RichText::new(label).strong()).frame(false)).clicked() {
                            app.open_workspace(&dir);
                        }
                        path_label(ui, &dir);
                        if !exists {
                            ui.label(RichText::new("missing").color(nerl_theme::palette::WARNING));
                        }
                    });
                }
            });
        });
        ui.add_space(12.0);

        nerl_theme::widgets::card_full(ui, Some("Start from an example"), |ui| {
            ui.label(RichText::new("Copies the example folder (configs, nerlworld.json, data/, README) into a new workspace under ~/NerlWorld so the repository stays clean.").color(col.text_weak));
            ui.add_space(6.0);
            let list = examples(&app.repo);
            if list.is_empty() {
                ui.label(RichText::new("No examples found in the checkout.").color(col.text_faint));
            }
            for (i, ex) in list.into_iter().enumerate() {
                let rel = crate::paths::relative_to(&ex, &app.repo);
                let start_here = rel == Path::new(FIRST_EXAMPLE);
                let title = example_title(&ex, &rel);
                let found = discover(&ex);
                let files = found.iter().filter_map(|v| v.first()).filter_map(|p| p.file_name()).map(|n| n.to_string_lossy().to_string()).collect::<Vec<_>>().join("  ·  ");
                // one row per example: the button on the right, name and files wrap in the space left
                let fill = if i % 2 == 1 { col.raised } else { egui::Color32::TRANSPARENT };
                egui::Frame::new().fill(fill).corner_radius(6).inner_margin(egui::Margin::symmetric(8, 4)).show(ui, |ui| {
                    ui.set_width(ui.available_width());
                    ui.horizontal(|ui| {
                        let use_clicked = ui
                            .with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                                let r = if start_here {
                                    primary_button(ui, "Open a copy →")
                                } else {
                                    ui.button("Open a copy →")
                                }
                                .on_hover_text("Copy into a new workspace under ~/NerlWorld (the checkout stays clean) and open it");
                                ui.add_space(8.0);
                                ui.with_layout(egui::Layout::top_down(egui::Align::Min), |ui| {
                                    ui.horizontal(|ui| {
                                        if let Some(t) = &title {
                                            ui.add(egui::Label::new(RichText::new(t).strong().color(col.text)).truncate());
                                        }
                                        if start_here {
                                            nerl_theme::widgets::badge(ui, "start here", nerl_theme::palette::SUCCESS);
                                        }
                                    });
                                    ui.add(egui::Label::new(RichText::new(rel.display().to_string()).monospace().size(12.0).color(col.text_weak)).truncate());
                                    ui.add(egui::Label::new(RichText::new(&files).size(11.5).color(col.text_weak)).wrap());
                                });
                                r.clicked()
                            })
                            .inner;
                        if use_clicked {
                            use_example(app, &ex, Page::Setup);
                        }
                    });
                });
            }
        });
        ui.add_space(12.0);
        nerl_theme::widgets::card_full(ui, Some("Your library"), |ui| {
            ui.label(RichText::new("Folders with a complete dc / conn / exp set in your library folders (managed in NerlDesigner → Library, saved in ~/.nerlnet/settings.json). Folders inside the checkout are copied first so the repository stays clean.").color(col.text_weak));
            ui.add_space(6.0);
            let list = library_folders(&app.repo);
            if list.is_empty() {
                ui.label(RichText::new("No complete experiment folders in your library yet. New projects saved from NerlDesigner go to ~/.nerlnet/json.").color(col.text_faint));
            }
            for (dir, n) in list {
                ui.horizontal(|ui| {
                    let in_repo = dir.starts_with(&app.repo);
                    let (text, tip) = if in_repo { ("Use →", "Copy into a new workspace under ~/NerlWorld") } else { ("Open →", "Open this folder as the workspace") };
                    let clicked = ui
                        .with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                            let r = ui.button(text).on_hover_text(tip);
                            ui.label(RichText::new(format!("{} dc · {} conn · {} exp", n[0], n[1], n[2])).size(11.5).color(col.text_weak));
                            ui.with_layout(egui::Layout::left_to_right(egui::Align::Center), |ui| {
                                let w = ui.available_width();
                                nerl_theme::text::fitted_label_tail(ui, &crate::paths::display(&dir), egui::FontId::monospace(12.0), col.text, w)
                                    .on_hover_text(dir.display().to_string());
                            });
                            r.clicked()
                        })
                        .inner;
                    if clicked {
                        if in_repo {
                            let name = dir.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_else(|| "library".into());
                            let target = crate::paths::home_dir().join("NerlWorld").join(format!("{name}-{}", chrono::Local::now().format("%H%M%S")));
                            match create_from(Some(&dir), &target) {
                                Ok(()) => app.open_workspace(&target),
                                Err(e) => app.toasts.error(e),
                            }
                        } else {
                            app.open_workspace(&dir);
                        }
                    }
                });
            }
        });
        ui.add_space(12.0);
        card(ui, Some("How NerlWorld runs an experiment"), |ui| {
            for (i, (title, body)) in [
                ("Setup", "pick the DC / connection map / experiment files and tune what matters for execution: devices, sources, data slices, models."),
                ("Variants", "optionally change wire precision (FP32/FP16/BF16/INT8), federated strategy or partitioning – applied to a copy of the files."),
                ("Cluster", "check every device, start Nerlnet locally or over SSH and wait until it listens."),
                ("Run", "one click: send configs, ship data to sources, run each phase, collect statistics – with live progress."),
                ("Results / Compare", "loss curves, metrics, confusion matrices, communication and federated dashboards; compare variants side by side."),
            ]
            .iter()
            .enumerate()
            {
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new(format!("{}.", i + 1)).strong().color(col.accent_hover));
                    ui.label(RichText::new(*title).strong().color(col.text));
                    ui.label(RichText::new(*body).color(col.text_weak));
                });
            }
        });
        let _ = page_header;
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    fn repo() -> PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap()
    }

    #[test]
    fn examples_hold_their_own_files() {
        let repo = repo();
        let list: Vec<PathBuf> = examples(&repo)
            .iter()
            .map(|p| crate::paths::relative_to(p, &repo))
            .collect();
        assert!(list.contains(&PathBuf::from(FIRST_EXAMPLE)), "{list:?}");
        assert!(
            list.contains(&PathBuf::from("examples/local_single_machine/fedavg")),
            "{list:?}"
        );
        // a folder whose files are all one level down is not an example of its own
        assert!(!list.contains(&PathBuf::from("examples/onnx")), "{list:?}");
        assert!(!list.contains(&PathBuf::from("examples/torch")), "{list:?}");
    }

    #[test]
    fn example_titles_are_plain_language() {
        let repo = repo();
        let first = repo.join(FIRST_EXAMPLE);
        let t = example_title(&first, Path::new(FIRST_EXAMPLE)).unwrap();
        assert_eq!(t, "Nerlnet on a single machine");
        let fed = Path::new("examples/local_single_machine/fedavg");
        assert!(example_title(&repo.join(fed), fed)
            .unwrap()
            .contains("FedAvg"));
    }
}
