//! "Save a copy" of a bundled example: the example stays as shipped and the
//! copy goes into the user's workspace (see [`crate::examples`]).

use crate::examples;
use crate::widgets::{form_grid, row_label, text_field};
use egui::{Key, RichText};
use nerl_theme::{icons, palette, widgets as tw, ThemeMode};
use std::path::{Path, PathBuf};

/// Why the dialog opened.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Reason {
    /// The first change to the example.
    FirstEdit,
    /// Save (or an action that saves first).
    Save,
}

pub enum Outcome {
    /// Save the project into this new folder.
    Save(PathBuf),
    Cancel,
}

pub struct CopyDialog {
    pub reason: Reason,
    example: String,
    example_dir: PathBuf,
    /// The folder the copy is created in (the workspace by default).
    pub parent: PathBuf,
    pub name: String,
    /// The user agreed to replace the files of an existing folder.
    replace: bool,
    focus: bool,
}

impl CopyDialog {
    /// A copy of `example_dir` (titled `example`) into `workspace`, under a
    /// name that is not taken yet.
    pub fn new(reason: Reason, example: &str, example_dir: &Path, workspace: &Path) -> CopyDialog {
        CopyDialog {
            reason,
            example: example.to_string(),
            example_dir: example_dir.to_path_buf(),
            parent: workspace.to_path_buf(),
            name: examples::free_copy_name(example_dir, workspace),
            replace: false,
            focus: true,
        }
    }

    pub fn example_dir(&self) -> &Path {
        &self.example_dir
    }

    pub fn target(&self) -> PathBuf {
        self.parent.join(self.name.trim())
    }

    /// Why Save is not possible yet (`None`: it is).
    pub fn blocker(&self, root: Option<&Path>) -> Option<String> {
        if let Err(e) = examples::valid_folder_name(&self.name) {
            return Some(e.into());
        }
        let target = self.target();
        if examples::bundled_example(&target, root).is_some() {
            return Some("That folder belongs to the bundled examples: choose a folder in your workspace".into());
        }
        if target.is_file() {
            return Some("A file with this name exists there: choose another name".into());
        }
        if examples::non_empty_dir(&target) && !self.replace {
            return Some(String::new()); // the replace checkbox says it
        }
        None
    }

    /// Draw the dialog; `Some` when it closes.
    pub fn show(&mut self, ctx: &egui::Context, root: Option<&Path>) -> Option<Outcome> {
        let mode = ThemeMode::of(ctx);
        let c = nerl_theme::colors(mode);
        let mut out = None;
        let modal = egui::Modal::new(egui::Id::unique("example-copy")).show(ctx, |ui| {
            ui.set_width(480.0);
            ui.horizontal(|ui| {
                ui.label(RichText::new(icons::COPY).size(19.0).color(c.accent_ink));
                ui.label(RichText::new("Save a copy of this example").size(18.0).strong().color(c.text));
            });
            ui.add_space(4.0);
            let why = match self.reason {
                Reason::FirstEdit => "is a bundled example, so it stays as shipped. Save a copy in your workspace to keep your changes.",
                Reason::Save => "is a bundled example, so it stays as shipped. Your changes are saved as a copy in your workspace.",
            };
            ui.add(egui::Label::new(RichText::new(format!("“{}” {why}", self.example)).color(c.text_weak)).wrap());
            ui.add_space(10.0);
            form_grid(ui, "example-copy-form", |ui| {
                row_label(ui, "Name", "The name of the new project folder");
                let ok = examples::valid_folder_name(&self.name).is_ok();
                let r = text_field(ui, &mut self.name, 260.0, ok, "my_copy");
                if r.changed() {
                    self.replace = false;
                }
                if std::mem::take(&mut self.focus) {
                    r.request_focus();
                }
                ui.end_row();
                row_label(ui, "In", "The folder the copy is created in");
                ui.horizontal(|ui| {
                    let font = egui::TextStyle::Body.resolve(ui.style());
                    nerl_theme::text::fitted_label_tail(ui, &home_relative(&self.parent), font, c.text_weak, 250.0);
                    if ui.button("Change…").on_hover_text("Choose another folder for the copy").clicked() {
                        if let Some(d) = rfd::FileDialog::new().set_title("Folder for the copy").set_directory(&self.parent).pick_folder() {
                            self.parent = d;
                            self.replace = false;
                        }
                    }
                });
                ui.end_row();
            });
            ui.add_space(4.0);
            let target = self.target();
            if examples::non_empty_dir(&target) {
                ui.label(
                    RichText::new(format!("{}  A folder named “{}” already exists there.", icons::WARNING, self.name.trim()))
                        .color(palette::ink(mode, palette::WARNING)),
                );
                ui.checkbox(&mut self.replace, "Replace its Nerlnet files with this project");
            } else {
                ui.label(RichText::new(format!("Saved as {}", home_relative(&target))).small().color(c.text_faint));
            }
            ui.label(RichText::new("The copy keeps using the example's dataset where it is.").small().color(c.text_faint));
            let blocker = self.blocker(root);
            if let Some(b) = blocker.as_deref().filter(|b| !b.is_empty()) {
                ui.label(RichText::new(b).small().color(palette::ink(mode, palette::WARNING)));
            }
            ui.add_space(12.0);
            let enter = ui.input(|i| i.key_pressed(Key::Enter) && !i.modifiers.any());
            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                let save = ui.add_enabled_ui(blocker.is_none(), |ui| tw::primary_button(ui, "Save copy")).inner;
                if save.on_hover_text("Create the copy and go on editing it (Enter)").clicked() || (enter && blocker.is_none()) {
                    out = Some(Outcome::Save(target.clone()));
                }
                let (label, tip) = match self.reason {
                    Reason::FirstEdit => {
                        ("Keep exploring", "Go on without saving: your changes stay until you close the project, and Save asks again")
                    }
                    Reason::Save => ("Cancel", "Do not save now (Esc)"),
                };
                if ui.button(label).on_hover_text(tip).clicked() {
                    out = Some(Outcome::Cancel);
                }
            });
        });
        if out.is_none() && modal.should_close() {
            out = Some(Outcome::Cancel);
        }
        out
    }
}

/// `~/…` for paths in the home folder (shorter, and the same on every account).
fn home_relative(p: &Path) -> String {
    match nerl_model::install::user_home().and_then(|h| p.strip_prefix(h).ok().map(Path::to_path_buf)) {
        Some(rest) if rest.as_os_str().is_empty() => "~".into(),
        Some(rest) => format!("~/{}", rest.display()),
        None => p.display().to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tmp(tag: &str) -> PathBuf {
        let d = std::env::temp_dir().join(format!("nerl_copy_dialog_{tag}_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&d);
        std::fs::create_dir_all(&d).unwrap();
        d
    }

    #[test]
    fn existing_folders_need_consent_and_bundled_ones_are_refused() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let ex = root.join("examples/local_single_machine");
        let ws = tmp("ws");
        let mut d = CopyDialog::new(Reason::Save, "Start here", &ex, &ws);
        assert_eq!(d.name, "local_single_machine_copy");
        assert_eq!(d.target(), ws.join("local_single_machine_copy"));
        assert_eq!(d.blocker(Some(&root)), None);
        // a folder with files: only after the user agreed
        std::fs::create_dir_all(ws.join("taken")).unwrap();
        std::fs::write(ws.join("taken/dc_x.json"), "{}").unwrap();
        d.name = "taken".into();
        assert!(d.blocker(Some(&root)).is_some());
        d.replace = true;
        assert_eq!(d.blocker(Some(&root)), None);
        // never into the bundled examples
        d.parent = root.join("examples");
        d.name = "local_single_machine".into();
        assert!(d.blocker(Some(&root)).unwrap().contains("bundled"));
        d.name = "../x".into();
        assert!(d.blocker(Some(&root)).is_some());
    }

    /// The dialog in both themes: Enter saves into the proposed folder,
    /// Escape cancels.
    #[test]
    fn enter_saves_and_escape_cancels() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let ex = root.join("examples/local_single_machine");
        let ws = tmp("keys");
        for (key, dark) in [(Key::Enter, true), (Key::Escape, false), (Key::Enter, false)] {
            let ctx = egui::Context::default();
            nerl_theme::install(&ctx);
            nerl_theme::apply(&ctx, if dark { ThemeMode::Dark } else { ThemeMode::Light });
            let mut d = CopyDialog::new(Reason::FirstEdit, "Start here", &ex, &ws);
            let mut outcome = None;
            for frame in 0..5 {
                let mut input = egui::RawInput {
                    screen_rect: Some(egui::Rect::from_min_size(egui::Pos2::ZERO, egui::vec2(1280.0, 800.0))),
                    ..Default::default()
                };
                if frame == 3 {
                    input.events.push(egui::Event::Key {
                        key,
                        physical_key: None,
                        pressed: true,
                        repeat: false,
                        modifiers: Default::default(),
                    });
                }
                let mut o = ctx.run_ui(input, |ui| {
                    if outcome.is_none() {
                        outcome = d.show(ui.ctx(), Some(&root));
                    }
                });
                o.textures_delta.clear();
            }
            match (key, outcome) {
                (Key::Enter, Some(Outcome::Save(p))) => assert_eq!(p, ws.join("local_single_machine_copy")),
                (Key::Escape, Some(Outcome::Cancel)) => {}
                (k, _) => panic!("{k:?} did not close the dialog as expected"),
            }
        }
    }
}
