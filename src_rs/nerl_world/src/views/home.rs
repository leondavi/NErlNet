//! Workspace page: open / create a workspace, recent workspaces, examples.

use super::widgets::{c, path_label};
use crate::app::{NerlWorldApp, Page};
use crate::config::discover;
use egui::{RichText, Ui, Vec2};
use nerl_theme::widgets::{card, page_header, primary_button};
use std::path::{Path, PathBuf};

/// Example folders of the checkout that contain a complete dc/conn/exp set.
fn examples(repo: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    let mut visit = |dir: PathBuf, depth: usize| {
        fn walk(dir: &Path, depth: usize, out: &mut Vec<PathBuf>, root: bool) {
            // the examples folder itself is not an example (its files are the
            // sub-folders' ones)
            let found = discover(dir);
            if !root && found.iter().all(|v| !v.is_empty()) {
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

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let mode = app.mode;
    egui::ScrollArea::vertical().show(ui, |ui| {
        ui.horizontal(|ui| {
            ui.add(nerl_theme::assets::mark(mode).fit_to_exact_size(Vec2::splat(64.0)));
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

        ui.columns(2, |cols| {
            card(&mut cols[0], Some("Open a workspace"), |ui| {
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
            card(&mut cols[1], Some("Recent workspaces"), |ui| {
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
            egui::Grid::new("examples").num_columns(3).striped(true).spacing([14.0, 6.0]).show(ui, |ui| {
                for ex in list {
                    let rel = crate::paths::relative_to(&ex, &app.repo);
                    ui.label(RichText::new(rel.display().to_string()).monospace());
                    let found = discover(&ex);
                    ui.label(RichText::new(found.iter().filter_map(|v| v.first()).filter_map(|p| p.file_name()).map(|n| n.to_string_lossy().to_string()).collect::<Vec<_>>().join("  ·  ")).size(11.5).color(col.text_weak));
                    if ui.button("Use →").clicked() {
                        let name = ex.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_else(|| "example".into());
                        let dir = crate::paths::home_dir().join("NerlWorld").join(name);
                        let dir = if dir.exists() { crate::paths::home_dir().join("NerlWorld").join(format!("{}-{}", dir.file_name().unwrap_or_default().to_string_lossy(), chrono::Local::now().format("%H%M%S"))) } else { dir };
                        match create_from(Some(&ex), &dir) {
                            Ok(()) => {
                                app.open_workspace(&dir);
                                app.page = Page::Setup;
                            }
                            Err(e) => app.toasts.error(e),
                        }
                    }
                    ui.end_row();
                }
            });
        });
        ui.add_space(12.0);
        nerl_theme::widgets::card_full(ui, Some("Your library"), |ui| {
            ui.label(RichText::new("Folders with a complete dc / conn / exp set in your library folders (managed in NerlDesigner → Library, saved in ~/.nerlnet/settings.json). Folders inside the checkout are copied first so the repository stays clean.").color(col.text_weak));
            ui.add_space(6.0);
            let list = library_folders(&app.repo);
            if list.is_empty() {
                ui.label(RichText::new("No complete experiment folders in your library yet. New projects saved from NerlDesigner go to ~/.nerlnet/json.").color(col.text_faint));
            }
            egui::Grid::new("library").num_columns(3).striped(true).spacing([14.0, 6.0]).show(ui, |ui| {
                for (dir, n) in list {
                    path_label(ui, &dir);
                    ui.label(RichText::new(format!("{} dc · {} conn · {} exp", n[0], n[1], n[2])).size(11.5).color(col.text_weak));
                    let in_repo = dir.starts_with(&app.repo);
                    let (text, tip) = if in_repo { ("Use →", "Copy into a new workspace under ~/NerlWorld") } else { ("Open →", "Open this folder as the workspace") };
                    if ui.button(text).on_hover_text(tip).clicked() {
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
                    ui.end_row();
                }
            });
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
