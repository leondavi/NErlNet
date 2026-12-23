//! Library: all dc / conn / exp / worker files across the user's library
//! folders (`~/.nerlnet/settings.json`, shared with NerlWorld and the API
//! server), plus folder management.

use egui::{RichText, Ui};
use nerl_model::user_dirs::{self, LibraryFile, UserSettings};
use nerl_model::DocKind;
use nerl_theme::{icons, palette, widgets as tw};
use std::path::{Path, PathBuf};

#[derive(Clone, Copy, PartialEq, Eq, Default)]
enum Tab {
    #[default]
    Files,
    Folders,
}

/// What the shell should do after the user picked something.
pub enum Pick {
    /// Import one file into the current project.
    Import(PathBuf),
    /// Open a folder as the project.
    OpenFolder(PathBuf),
}

#[derive(Default)]
pub struct LibraryView {
    pub open: bool,
    tab: Tab,
    settings: Option<UserSettings>,
    files: Vec<LibraryFile>,
    query: String,
    repo: Option<PathBuf>,
}

fn kind_style(k: DocKind) -> (&'static str, egui::Color32, &'static str) {
    match k {
        DocKind::Dc => (icons::GRAPH, palette::CRIMSON_GLOW, "Distributed configs"),
        DocKind::Conn => (icons::SHARE_NETWORK, palette::CYAN, "Connection maps"),
        DocKind::Exp => (icons::FLASK, palette::VIOLET, "Experiment flows"),
        DocKind::Worker => (icons::BRAIN, palette::AMBER, "Workers"),
    }
}

impl LibraryView {
    /// Open the window (loading settings and scanning folders).
    pub fn show_window(&mut self, repo: Option<&Path>) {
        self.open = true;
        self.repo = repo.map(Path::to_path_buf);
        self.reload();
    }

    fn reload(&mut self) {
        let s = UserSettings::load(self.repo.as_deref());
        self.files = user_dirs::scan(&s.json_dirs);
        self.settings = Some(s);
    }

    /// Draw the window; returns what the user picked.
    pub fn ui(&mut self, ctx: &egui::Context) -> Option<Pick> {
        if !self.open {
            return None;
        }
        let mut pick = None;
        let mut open = self.open;
        let screen = ctx.content_rect();
        egui::Window::new(format!("{} Library", icons::BOOKS))
            .open(&mut open)
            .default_size([760.0, 560.0])
            .max_size(screen.size() - egui::vec2(48.0, 64.0))
            .resizable(true)
            .collapsible(false)
            .show(ctx, |ui| {
                ui.horizontal(|ui| {
                    ui.selectable_value(&mut self.tab, Tab::Files, format!("{} Files", icons::FILES));
                    ui.selectable_value(&mut self.tab, Tab::Folders, format!("{} Library folders", icons::FOLDERS));
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if ui.button(format!("{} Rescan", icons::ARROW_CLOCKWISE)).clicked() {
                            self.reload();
                        }
                    });
                });
                ui.separator();
                match self.tab {
                    Tab::Files => pick = self.files_tab(ui),
                    Tab::Folders => self.folders_tab(ui),
                }
            });
        self.open = open && pick.is_none();
        pick
    }

    fn files_tab(&mut self, ui: &mut Ui) -> Option<Pick> {
        let mut pick = None;
        ui.add(
            egui::TextEdit::singleline(&mut self.query)
                .hint_text(format!("{} Search files…", icons::MAGNIFYING_GLASS))
                .desired_width(f32::INFINITY),
        );
        if self.files.is_empty() {
            ui.add_space(12.0);
            ui.label(RichText::new("No Nerlnet files in your library folders yet.").weak());
            ui.label(RichText::new("Add a folder on the “Library folders” tab, or save a project into ~/.nerlnet/json.").small().weak());
            return None;
        }
        let q = self.query.to_lowercase();
        egui::ScrollArea::vertical().auto_shrink([false, false]).show(ui, |ui| {
            for kind in [DocKind::Dc, DocKind::Conn, DocKind::Exp, DocKind::Worker] {
                let list: Vec<&LibraryFile> = self
                    .files
                    .iter()
                    .filter(|f| f.kind == kind && (q.is_empty() || f.path.to_string_lossy().to_lowercase().contains(&q)))
                    .collect();
                if list.is_empty() {
                    continue;
                }
                let (icon, col, title) = kind_style(kind);
                ui.add_space(6.0);
                ui.horizontal(|ui| {
                    ui.label(RichText::new(icon).color(col));
                    ui.label(RichText::new(title).strong());
                    tw::badge(ui, &list.len().to_string(), col);
                });
                for f in list {
                    ui.horizontal(|ui| {
                        ui.add_space(18.0);
                        ui.label(RichText::new(f.name()).monospace());
                        let rel = f
                            .path
                            .parent()
                            .and_then(|p| p.strip_prefix(&f.folder).ok())
                            .map(|p| p.display().to_string())
                            .unwrap_or_default();
                        let where_ = if rel.is_empty() { f.folder.display().to_string() } else { format!("{}/{rel}", f.folder.display()) };
                        // buttons first (right to left), the path takes what is left and keeps its end
                        ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                            if ui.small_button("Import").on_hover_text("Add this file to the current project").clicked() {
                                pick = Some(Pick::Import(f.path.clone()));
                            }
                            if let Some(dir) = f.path.parent() {
                                if ui.small_button("Open folder").on_hover_text("Open the file's folder as the project").clicked() {
                                    pick = Some(Pick::OpenFolder(dir.to_path_buf()));
                                }
                            }
                            ui.add_space(8.0);
                            ui.with_layout(egui::Layout::left_to_right(egui::Align::Center), |ui| {
                                let c = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui));
                                let w = ui.available_width();
                                nerl_theme::text::fitted_label_tail(ui, &where_, egui::FontId::proportional(11.0), c.text_weak, w);
                            });
                        });
                    });
                }
            }
        });
        pick
    }

    fn folders_tab(&mut self, ui: &mut Ui) {
        ui.label(
            RichText::new("Folders searched for dc_, conn_, exp_ and worker_ files (shared with NerlWorld and the API server).")
                .small()
                .weak(),
        );
        let user = user_dirs::user_dir();
        let repo = self.repo.clone();
        let Some(s) = self.settings.as_mut() else { return };
        let mut action: Option<(&str, usize)> = None;
        let n = s.json_dirs.len();
        for (i, d) in s.json_dirs.iter().enumerate() {
            ui.horizontal(|ui| {
                ui.label(RichText::new(icons::FOLDER).color(if d.is_dir() { palette::CYAN } else { palette::WARNING }));
                ui.label(RichText::new(d.display().to_string()).monospace());
                if let Some(b) = user_dirs::badge(d, &user, repo.as_deref()) {
                    tw::badge(ui, b, palette::INFO);
                    tw::badge(ui, "Default", palette::SUCCESS);
                }
                if !d.is_dir() {
                    tw::badge(ui, "missing", palette::WARNING);
                }
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.small_button(icons::TRASH).on_hover_text("Remove from the library").clicked() {
                        action = Some(("remove", i));
                    }
                    if i + 1 < n && ui.small_button(icons::ARROW_DOWN).on_hover_text("Move down").clicked() {
                        action = Some(("down", i));
                    }
                    if i > 0 && ui.small_button(icons::ARROW_UP).on_hover_text("Move up").clicked() {
                        action = Some(("up", i));
                    }
                    if ui.small_button(icons::ARROW_SQUARE_OUT).on_hover_text("Show in Finder / file manager").clicked() {
                        crate::process::open_external(&d.display().to_string());
                    }
                });
            });
        }
        let mut changed = true;
        match action {
            Some(("remove", i)) => {
                s.json_dirs.remove(i);
            }
            Some(("up", i)) => s.json_dirs.swap(i, i - 1),
            Some(("down", i)) => s.json_dirs.swap(i, i + 1),
            _ => changed = false,
        }
        ui.add_space(8.0);
        ui.horizontal(|ui| {
            if tw::primary_button(ui, &format!("{} Add folder…", icons::PLUS)).clicked() {
                if let Some(d) = rfd::FileDialog::new().pick_folder() {
                    if !s.json_dirs.contains(&d) {
                        s.json_dirs.push(d);
                        changed = true;
                    }
                }
            }
            if ui.button("Restore defaults").clicked() {
                s.json_dirs = user_dirs::defaults_in(&user, repo.as_deref());
                changed = true;
            }
        });
        if changed {
            let _ = s.save();
            self.reload();
        }
    }
}
