//! The application shell: top bar, navigation, status bar, file handling,
//! keyboard shortcuts, drag-and-drop and undo/redo.

use crate::history::History;
use crate::settings::{self, Settings};
use crate::state::{State, View};
use crate::views;
use egui::{Key, KeyboardShortcut, Modifiers, RichText};
use nerl_model::Project;
use nerl_theme::{palette, widgets as tw, ThemeMode};
use std::path::{Path, PathBuf};

const VERSION: &str = env!("CARGO_PKG_VERSION");

/// An action that discards the current project and must be confirmed when
/// there are unsaved changes.
#[derive(Clone)]
enum Pending {
    New,
    /// A project made by the New cluster wizard (and the message to show).
    Create(Box<Project>, String),
    OpenDir(PathBuf),
    Quit,
}

/// What follows a saved copy of a bundled example.
#[derive(Clone)]
enum AfterCopy {
    Perform(Pending),
    RunInWorld,
}

pub struct DesignerApp {
    st: State,
    history: History,
    home: views::home::HomeView,
    cluster: views::cluster::ClusterView,
    config: views::config::ConfigView,
    workers: views::worker::WorkersView,
    experiment: views::experiment::ExperimentView,
    validation: views::validation::ValidationView,
    run: views::run::RunView,
    pending: Option<Pending>,
    show_about: bool,
    show_shortcuts: bool,
    applied_theme: Option<(bool, f32)>,
    allow_close: bool,
    snapshots: Option<crate::snapshot::Snapshots>,
    /// The project as opened: every snapshot step starts from it.
    snapshot_base: Option<(Project, crate::layout_store::LayoutStore)>,
    commands: crate::palette_cmd::CommandPalette,
    library: views::library::LibraryView,
    /// `--focus <file>`: page to show after opening.
    focus: Option<PathBuf>,
    new_cluster: Option<views::new_cluster::NewClusterWizard>,
    /// "Save a copy" of a bundled example, and what to do once it is saved.
    copy_dialog: Option<(views::example_copy::CopyDialog, Option<AfterCopy>)>,
    /// The first edit of the open example already asked for a copy.
    edit_prompted: bool,
}

impl DesignerApp {
    pub fn new(cc: &eframe::CreationContext<'_>, args: Vec<PathBuf>) -> DesignerApp {
        nerl_theme::install(&cc.egui_ctx);
        let settings: Settings = cc.storage.and_then(|s| eframe::get_value(s, settings::STORAGE_KEY)).unwrap_or_default();
        let st = State::new(settings);
        let history = History::new(&st.project);
        let mut app = DesignerApp {
            st,
            history,
            home: Default::default(),
            cluster: Default::default(),
            config: Default::default(),
            workers: Default::default(),
            experiment: Default::default(),
            validation: Default::default(),
            run: Default::default(),
            pending: None,
            show_about: false,
            show_shortcuts: false,
            applied_theme: None,
            allow_close: false,
            snapshots: crate::snapshot::Snapshots::from_env(),
            snapshot_base: None,
            commands: Default::default(),
            library: Default::default(),
            focus: None,
            new_cluster: None,
            copy_dialog: None,
            edit_prompted: false,
        };
        app.st.saved = app.st.project.clone();
        // `--focus <file>` selects the page of that file after opening
        let mut args = args.into_iter().peekable();
        let mut paths = Vec::new();
        while let Some(a) = args.next() {
            if a.as_os_str() == "--focus" {
                app.focus = args.next();
            } else {
                paths.push(a);
            }
        }
        for a in paths {
            if a.is_dir() {
                app.open_dir(&a);
            } else {
                app.import_file(&a);
            }
        }
        app
    }

    // ----- file operations -----

    fn open_dir(&mut self, dir: &Path) {
        match Project::open_dir(dir) {
            Ok((p, warnings)) => {
                let n = p.render(true).len();
                self.st.load_project(p, Some(dir.to_path_buf()));
                self.history.reset(&self.st.project);
                self.edit_prompted = false;
                match &self.st.read_only {
                    Some(name) => self.st.toasts.info(format!("Opened the example “{name}” (read-only): changes are saved as a copy")),
                    None => self.st.toasts.success(format!("Opened {} ({})", dir.display(), nerl_theme::text::plural(n, "file"))),
                }
                for w in warnings.iter().take(4) {
                    self.st.toasts.warn(w.clone());
                }
                self.st.view = View::Cluster;
            }
            Err(e) => self.st.toasts.error(format!("Cannot open {}: {e}", dir.display())),
        }
    }

    fn import_file(&mut self, path: &Path) {
        self.history.commit(&self.st.project);
        match self.st.project.import_file(path) {
            Ok((kind, warnings)) => {
                self.st.toasts.success(format!("Imported {} as {}", path.file_name().unwrap_or_default().to_string_lossy(), kind.label()));
                for w in warnings.iter().take(4) {
                    self.st.toasts.warn(w.clone());
                }
            }
            Err(e) => self.st.toasts.error(format!("{}: {e}", path.display())),
        }
    }

    fn save(&mut self) {
        if self.st.read_only.is_some() {
            self.open_copy(views::example_copy::Reason::Save, None);
            return;
        }
        match self.st.dir.clone() {
            Some(d) => self.save_to(&d),
            None => self.save_as(),
        }
    }

    /// Ask for a copy of the open bundled example (`after` runs once it is saved).
    fn open_copy(&mut self, reason: views::example_copy::Reason, after: Option<AfterCopy>) {
        let (Some(name), Some(dir)) = (self.st.read_only.clone(), self.st.dir.clone()) else { return };
        if let Some((d, a)) = &mut self.copy_dialog {
            // already open: a Save on top of the first-edit prompt only changes the wording
            d.reason = reason;
            if after.is_some() {
                *a = after;
            }
            return;
        }
        let workspace = nerl_model::user_dirs::ensure_default_dir().unwrap_or_else(|_| nerl_model::user_dirs::default_json_dir());
        self.copy_dialog = Some((views::example_copy::CopyDialog::new(reason, &name, &dir, &workspace), after));
    }

    /// Save the example as a copy in `target` and go on there.
    fn save_copy(&mut self, example_dir: &Path, target: &Path) -> bool {
        if self.snapshots.is_some() {
            return false; // snapshot runs never write project files
        }
        let mut copy = self.st.project.clone();
        crate::examples::rebase_for_copy(&mut copy, example_dir);
        let before = std::mem::replace(&mut self.st.project, copy);
        match self.st.save_to(target) {
            Ok(n) => {
                self.st.toasts.success(format!(
                    "Saved a copy ({}) in {}: the example is unchanged",
                    nerl_theme::text::plural(n, "file"),
                    target.display()
                ));
                true
            }
            Err(e) => {
                self.st.project = before;
                self.st.toasts.error(format!("Could not save the copy: {e}"));
                false
            }
        }
    }

    fn save_as(&mut self) {
        let start = nerl_model::user_dirs::ensure_default_dir().unwrap_or_default();
        if let Some(d) = rfd::FileDialog::new().set_title("Save Nerlnet project into folder").set_directory(start).pick_folder() {
            self.save_to(&d);
        }
    }

    fn save_to(&mut self, d: &Path) {
        if self.snapshots.is_some() {
            return; // snapshot runs never write project files
        }
        match self.st.save_to(d) {
            Ok(n) => self.st.toasts.success(format!("Saved {} to {}", nerl_theme::text::plural(n, "file"), d.display())),
            Err(e) => self.st.toasts.error(format!("Save failed: {e}")),
        }
    }

    fn request(&mut self, p: Pending) {
        if self.st.dirty() {
            self.pending = Some(p);
        } else {
            self.perform(p);
        }
    }

    fn perform(&mut self, p: Pending) {
        match p {
            Pending::New => {
                self.st.load_project(Project::new_default("nerlnet"), None);
                self.history.reset(&self.st.project);
                self.st.saved = Project::default();
                self.st.view = View::Cluster;
                self.st.toasts.info("New single-machine project created");
            }
            Pending::Create(p, message) => {
                self.st.load_project(*p, None);
                self.history.reset(&self.st.project);
                self.st.saved = Project::default();
                self.st.view = View::Cluster;
                self.cluster.request_fit();
                self.st.toasts.success(message);
            }
            Pending::OpenDir(d) => self.open_dir(&d),
            Pending::Quit => {
                self.allow_close = true;
            }
        }
    }

    fn undo(&mut self) {
        self.history.undo(&mut self.st.project);
    }

    fn redo(&mut self) {
        self.history.redo(&mut self.st.project);
    }

    // ----- chrome -----

    fn shortcuts(&mut self, ctx: &egui::Context) {
        let cmd = |k| KeyboardShortcut::new(Modifiers::COMMAND, k);
        let cmd_shift = |k| KeyboardShortcut::new(Modifiers::COMMAND | Modifiers::SHIFT, k);
        let fire = |s: KeyboardShortcut| ctx.input_mut(|i| i.consume_shortcut(&s));
        if fire(cmd_shift(Key::Z)) || fire(cmd(Key::Y)) {
            self.redo();
        }
        if fire(cmd(Key::Z)) {
            self.undo();
        }
        if fire(cmd_shift(Key::S)) {
            self.save_as();
        }
        if fire(cmd(Key::S)) {
            self.save();
        }
        if fire(cmd(Key::O)) {
            if let Some(d) = rfd::FileDialog::new().pick_folder() {
                self.request(Pending::OpenDir(d));
            }
        }
        if fire(cmd(Key::I)) {
            self.pick_import();
        }
        if fire(cmd_shift(Key::N)) {
            self.st.open_new_cluster = Some(0);
        }
        if fire(cmd(Key::N)) {
            self.request(Pending::New);
        }
        let keys = [Key::Num1, Key::Num2, Key::Num3, Key::Num4, Key::Num5, Key::Num6, Key::Num7];
        for (k, v) in keys.iter().zip(View::ALL) {
            if fire(cmd(*k)) {
                self.st.view = v;
            }
        }
        if fire(cmd(Key::L)) {
            self.open_library();
        }
        if fire(cmd(Key::K)) {
            self.commands.open = true;
        }
        if fire(KeyboardShortcut::new(Modifiers::NONE, Key::F1)) {
            self.show_shortcuts = !self.show_shortcuts;
        }
    }

    fn pick_import(&mut self) {
        if let Some(files) =
            rfd::FileDialog::new().add_filter("Nerlnet JSON", &["json"]).set_title("Import Nerlnet JSON files").pick_files()
        {
            for f in files {
                self.import_file(&f);
            }
        }
    }

    fn top_bar(&mut self, ui: &mut egui::Ui) {
        egui::Panel::top("topbar").exact_size(52.0).show(ui, |ui| {
            ui.horizontal_centered(|ui| {
                tw::brand_header(ui, "NerlDesigner", "Nerlnet cluster & model designer");
                ui.add_space(14.0);
                ui.separator();
                egui::MenuBar::new().ui(ui, |ui| self.menus(ui));
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    ui.add_space(10.0);
                    let dark = self.st.settings.dark;
                    if ui.button(if dark { "\u{E472}" } else { "\u{E330}" }).on_hover_text("Toggle light / dark theme").clicked() {
                        self.st.settings.dark = !dark;
                    }
                    let (e, w) = self.st.issue_counts();
                    let (txt, col) = if e > 0 {
                        (format!("\u{E4F8} {}", nerl_theme::text::plural(e, "error")), palette::ERROR)
                    } else if w > 0 {
                        (format!("\u{E4E0} {}", nerl_theme::text::plural(w, "warning")), palette::WARNING)
                    } else {
                        ("\u{E182} valid".to_string(), palette::SUCCESS)
                    };
                    ui.add_space(4.0);
                    if tw::badge(ui, &txt, col).interact(egui::Sense::click()).on_hover_text("Open the validation panel").clicked() {
                        self.st.view = View::Validation;
                    }
                    ui.add_space(8.0);
                    if ui
                        .button(format!("{} Run in NerlWorld", nerl_theme::icons::GLOBE_HEMISPHERE_WEST))
                        .on_hover_text("Save and open this project in NerlWorld to run and monitor it")
                        .clicked()
                    {
                        self.run_in_world();
                    }
                    let read_only = self.st.read_only.is_some();
                    let (save, tip) = if read_only {
                        ("\u{E248} Save a copy…", "This example stays unchanged: save your version into your workspace (⌘S)")
                    } else {
                        ("\u{E248} Save", "Save all files (⌘S)")
                    };
                    if tw::primary_button(ui, save).on_hover_text(tip).clicked() {
                        self.save();
                    }
                    ui.add_enabled_ui(self.history.can_redo(), |ui| {
                        if ui.button("\u{E036}").on_hover_text("Redo (⇧⌘Z)").clicked() {
                            self.redo();
                        }
                    });
                    ui.add_enabled_ui(self.history.can_undo(), |ui| {
                        if ui.button("\u{E038}").on_hover_text("Undo (⌘Z)").clicked() {
                            self.undo();
                        }
                    });
                    ui.add_space(10.0);
                    let name = self.st.project_name();
                    let dirty = self.st.dirty();
                    ui.label(RichText::new(if dirty { format!("● {name}") } else { name }).strong())
                        .on_hover_text(self.st.dir.as_ref().map(|d| d.display().to_string()).unwrap_or_else(|| "not saved yet".into()));
                    if let Some(example) = &self.st.read_only {
                        tw::badge(ui, "Example (read-only)", palette::INFO).on_hover_text(format!(
                            "“{example}” ships with Nerlnet and stays unchanged. Explore and edit freely: Save makes a copy in your workspace."
                        ));
                    }
                });
            });
        });
    }

    fn menus(&mut self, ui: &mut egui::Ui) {
        ui.menu_button("File", |ui| {
            if ui.button("New project            ⌘N").clicked() {
                self.request(Pending::New);
            }
            if ui.button("New cluster…          ⇧⌘N").on_hover_text("A short step-by-step wizard for a first cluster").clicked() {
                self.st.open_new_cluster = Some(0);
            }
            if ui.button("Open project folder…   ⌘O").clicked() {
                if let Some(d) = rfd::FileDialog::new().pick_folder() {
                    self.request(Pending::OpenDir(d));
                }
            }
            if ui.button("Import JSON files…     ⌘I").clicked() {
                self.pick_import();
            }
            if ui.button("Library…               ⌘L").clicked() {
                self.open_library();
            }
            if ui.button("Run in NerlWorld").clicked() {
                self.run_in_world();
            }
            let recent = self.st.settings.recent.clone();
            ui.add_enabled_ui(!recent.is_empty(), |ui| {
                ui.menu_button("Open recent", |ui| {
                    for r in recent {
                        if ui.button(r.display().to_string()).clicked() {
                            self.request(Pending::OpenDir(r));
                        }
                    }
                });
            });
            ui.separator();
            let save = if self.st.read_only.is_some() { "Save a copy…           ⌘S" } else { "Save                   ⌘S" };
            if ui.button(save).clicked() {
                self.save();
            }
            if ui.button("Save to folder…        ⇧⌘S").clicked() {
                self.save_as();
            }
            ui.menu_button("Export single file", |ui| {
                for (file, text) in self.st.project.render(self.st.settings.documentation) {
                    if ui.button(&file).clicked() {
                        if let Some(p) = rfd::FileDialog::new().set_file_name(&file).add_filter("JSON", &["json"]).save_file() {
                            match std::fs::write(&p, text) {
                                Ok(_) => self.st.toasts.success(format!("Exported {}", p.display())),
                                Err(e) => self.st.toasts.error(e.to_string()),
                            }
                        }
                    }
                }
            });
            ui.separator();
            if ui.button("Quit").clicked() {
                self.request(Pending::Quit);
            }
        });
        ui.menu_button("Edit", |ui| {
            if ui.add_enabled(self.history.can_undo(), egui::Button::new("Undo   ⌘Z")).clicked() {
                self.undo();
            }
            if ui.add_enabled(self.history.can_redo(), egui::Button::new("Redo   ⇧⌘Z")).clicked() {
                self.redo();
            }
            ui.separator();
            if ui.checkbox(&mut self.st.settings.documentation, "Write _doc_ fields in worker JSON").changed() {
                self.st.toasts.info(if self.st.settings.documentation {
                    "Documentation keys will be written"
                } else {
                    "Documentation keys will be omitted"
                });
            }
        });
        ui.menu_button("View", |ui| {
            for (i, v) in View::ALL.iter().enumerate() {
                if ui.button(format!("{} {}   ⌘{}", v.icon(), v.title(), i + 1)).clicked() {
                    self.st.view = *v;
                }
            }
            ui.separator();
            ui.checkbox(&mut self.st.settings.dark, "Dark theme");
            ui.checkbox(&mut self.st.settings.show_minimap, "Cluster minimap");
            ui.checkbox(&mut self.st.settings.show_legend, "Cluster legend");
            ui.checkbox(&mut self.st.settings.reduce_motion, "Reduce motion (no pulses / particles)");
            if ui.checkbox(&mut self.st.settings.hide_welcome, "Hide the first-cluster checklist").clicked()
                && !self.st.settings.hide_welcome
            {
                self.st.view = View::Home;
            }
            ui.horizontal(|ui| {
                ui.label("UI scale");
                ui.add(egui::Slider::new(&mut self.st.settings.ui_scale, 0.8..=1.6).step_by(0.05));
            });
        });
        ui.menu_button("Help", |ui| {
            if ui.button("Keyboard shortcuts   F1").clicked() {
                self.show_shortcuts = true;
            }
            if ui.button("Command palette   ⌘K").clicked() {
                self.commands.open = true;
            }
            ui.separator();
            ui.hyperlink_to("NerlDesigner guide (wiki)", "https://github.com/leondavi/NErlNet/wiki/NerlDesigner");
            ui.hyperlink_to("Quick Start", "https://github.com/leondavi/NErlNet/wiki/Quick-Start");
            ui.hyperlink_to("Glossary of terms", "https://github.com/leondavi/NErlNet/wiki/Glossary");
            ui.separator();
            if ui.button("About NerlDesigner").clicked() {
                self.show_about = true;
            }
        });
    }

    fn nav(&mut self, ui: &mut egui::Ui) {
        let c = nerl_theme::colors(self.mode());
        egui::Panel::left("nav").exact_size(196.0).resizable(false).show(ui, |ui| {
            ui.add_space(10.0);
            tw::caption(ui, "Design");
            for v in View::ALL {
                if v == View::Validation {
                    ui.add_space(6.0);
                    tw::caption(ui, "Check & run");
                }
                let selected = self.st.view == v;
                let (e, w) = self.st.issue_counts();
                let (rect, resp) = ui.allocate_exact_size(egui::vec2(ui.available_width(), 34.0), egui::Sense::click());
                let resp = resp.on_hover_text(v.hint()).on_hover_cursor(egui::CursorIcon::PointingHand);
                tw::focus_ring(ui, &resp, 8.0);
                if selected || resp.hovered() {
                    ui.painter().rect_filled(rect, egui::CornerRadius::same(8), if selected { c.accent_soft } else { c.raised });
                }
                let fg = if selected { c.text } else { c.text_weak };
                ui.painter().text(
                    rect.left_center() + egui::vec2(24.0, 0.0),
                    egui::Align2::CENTER_CENTER,
                    v.icon(),
                    egui::FontId::proportional(14.0),
                    fg,
                );
                let badge_room = if v == View::Validation && (e + w) > 0 { 30.0 } else { 8.0 };
                nerl_theme::text::fit_text(
                    ui.painter(),
                    rect.left_center() + egui::vec2(42.0, 0.0),
                    egui::Align2::LEFT_CENTER,
                    v.title(),
                    egui::FontId::proportional(14.0),
                    fg,
                    rect.width() - 42.0 - badge_room,
                );
                if selected {
                    let r = resp.rect;
                    ui.painter().rect_filled(
                        egui::Rect::from_min_size(r.left_top() + egui::vec2(0.0, 7.0), egui::vec2(3.0, r.height() - 14.0)),
                        2,
                        c.accent,
                    );
                }
                if v == View::Validation && (e + w) > 0 {
                    let p = resp.rect.right_center() - egui::vec2(18.0, 0.0);
                    let col = if e > 0 { palette::ERROR } else { palette::WARNING };
                    ui.painter().circle_filled(p, 9.0, col);
                    ui.painter().text(
                        p,
                        egui::Align2::CENTER_CENTER,
                        (if e > 0 { e } else { w }).min(99).to_string(),
                        egui::FontId::proportional(10.5),
                        palette::on_accent(col),
                    );
                }
                if resp.clicked() {
                    self.st.view = v;
                }
            }
            ui.with_layout(egui::Layout::bottom_up(egui::Align::Min), |ui| {
                ui.add_space(8.0);
                ui.label(RichText::new(format!("Nerlnet v{VERSION}")).small().color(c.text_faint));
                // the logo asset as it is (original colours), smaller rather than dimmed
                nerl_theme::logo::logo(ui, egui::vec2(96.0, 86.0));
            });
        });
    }

    fn status_bar(&mut self, ui: &mut egui::Ui) {
        egui::Panel::bottom("status").exact_size(26.0).show(ui, |ui| {
            ui.horizontal_centered(|ui| {
                let dc = self.st.project.dc.as_ref();
                let n = |f: fn(&nerl_model::DistributedConfig) -> usize| dc.map(f).unwrap_or(0);
                let left = [
                    nerl_theme::text::plural(n(|d| d.devices.len()), "device"),
                    nerl_theme::text::plural(n(|d| d.routers.len()), "router"),
                    nerl_theme::text::plural(n(|d| d.sources.len()), "source"),
                    nerl_theme::text::plural(n(|d| d.clients.len()), "client"),
                    nerl_theme::text::plural(n(|d| d.workers.len()), "worker"),
                ]
                .join("  ·  ");
                let font = egui::TextStyle::Small.resolve(ui.style());
                let col = ui.visuals().text_color();
                let left_w = ui.painter().layout_no_wrap(left.clone(), font.clone(), col).size().x;
                let mut path = self.st.dir.as_ref().map(|d| d.display().to_string()).unwrap_or_else(|| "unsaved project".into());
                if self.st.read_only.is_some() {
                    path.push_str(" (read-only example)");
                }
                let pending = self.history.pending();
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    ui.add_space(6.0);
                    ui.small(format!("NerlDesigner {VERSION}"));
                    ui.small("·");
                    // the path gets what the counts leave (at least a little)
                    let room = (ui.available_width() - left_w - if pending { 90.0 } else { 24.0 }).max(80.0);
                    nerl_theme::text::fitted_label_tail(ui, &path, font.clone(), col, room);
                    if pending {
                        ui.small("· editing…");
                    }
                    ui.with_layout(egui::Layout::left_to_right(egui::Align::Center), |ui| {
                        let w = ui.available_width();
                        nerl_theme::text::fitted_label(ui, &left, font, col, w);
                    });
                });
            });
        });
    }

    fn mode(&self) -> ThemeMode {
        if self.st.settings.dark {
            ThemeMode::Dark
        } else {
            ThemeMode::Light
        }
    }

    fn modals(&mut self, ctx: &egui::Context) {
        if let Some(p) = self.pending.clone() {
            let mut close = false;
            egui::Modal::new(egui::Id::unique("unsaved")).show(ctx, |ui| {
                ui.set_width(380.0);
                ui.heading("Unsaved changes");
                ui.label("The current project has changes that were not saved.");
                ui.add_space(10.0);
                ui.horizontal(|ui| {
                    if tw::primary_button(ui, "Save").clicked() {
                        if self.st.read_only.is_some() {
                            self.open_copy(views::example_copy::Reason::Save, Some(AfterCopy::Perform(p.clone())));
                        } else {
                            self.save();
                            if !self.st.dirty() {
                                self.perform(p.clone());
                            }
                        }
                        close = true;
                    }
                    if ui.button("Discard").clicked() {
                        self.perform(p.clone());
                        close = true;
                    }
                    if ui.button("Cancel").clicked() {
                        close = true;
                    }
                });
            });
            if close {
                self.pending = None;
            }
        }
        if self.show_about {
            let r = egui::Modal::new(egui::Id::unique("about")).show(ctx, |ui| {
                ui.set_width(420.0);
                ui.vertical_centered(|ui| {
                    nerl_theme::logo::logo(ui, egui::vec2(220.0, 200.0));
                    ui.add_space(6.0);
                    ui.heading(format!("NerlDesigner {VERSION}"));
                    ui.label("Design Nerlnet clusters, worker models and experiments.");
                    ui.label(RichText::new("Nerlnet — distributed machine learning on the edge").weak());
                    ui.add_space(6.0);
                    ui.label("© David Leon · GPL-3.0");
                    ui.hyperlink_to("github.com/leondavi/NErlNet", "https://github.com/leondavi/NErlNet");
                    ui.add_space(8.0);
                    if ui.button("Close").clicked() {
                        self.show_about = false;
                    }
                });
            });
            if r.should_close() {
                self.show_about = false;
            }
        }
        if self.show_shortcuts {
            let r = egui::Modal::new(egui::Id::unique("shortcuts")).show(ctx, |ui| {
                ui.set_width(420.0);
                ui.heading("Keyboard shortcuts");
                egui::Grid::new("sc").num_columns(2).spacing([24.0, 6.0]).show(ui, |ui| {
                    for (k, d) in [
                        ("⌘N", "New project"),
                        ("⇧⌘N", "New cluster (step by step)"),
                        ("⌘O", "Open project folder"),
                        ("⌘I", "Import JSON files"),
                        ("⌘S / ⇧⌘S", "Save / save to folder"),
                        ("⌘Z / ⇧⌘Z", "Undo / redo"),
                        ("⌘1 … ⌘7", "Switch page"),
                        ("⌘K", "Command palette"),
                        ("Cluster: L", "Toggle link mode"),
                        ("Cluster: F", "Fit view"),
                        ("Cluster: Del", "Delete selection"),
                        ("Cluster: scroll / drag", "Zoom / pan"),
                        ("F1", "This help"),
                    ] {
                        ui.monospace(k);
                        ui.label(d);
                        ui.end_row();
                    }
                });
                ui.add_space(8.0);
                if ui.button("Close").clicked() {
                    self.show_shortcuts = false;
                }
            });
            if r.should_close() {
                self.show_shortcuts = false;
            }
        }
    }

    /// The New cluster wizard, the "Save a copy" dialog of a bundled example
    /// and the copy prompt on the example's first edit.
    fn dialogs(&mut self, ctx: &egui::Context) {
        if let Some(step) = self.st.open_new_cluster.take() {
            self.new_cluster = Some(views::new_cluster::NewClusterWizard::new(step));
        }
        if let Some(w) = &mut self.new_cluster {
            match w.show(ctx) {
                Some(views::new_cluster::Outcome::Create(p, message)) => {
                    self.new_cluster = None;
                    self.request(Pending::Create(p, message));
                }
                Some(views::new_cluster::Outcome::Cancel) => self.new_cluster = None,
                None => {}
            }
        }
        // after the edit gesture: not while a field is being typed in or a value dragged
        let settled = !ctx.text_edit_focused() && !ctx.input(|i| i.pointer.any_down());
        if self.st.read_only.is_some() && self.st.dirty() && !self.edit_prompted && self.copy_dialog.is_none() && settled {
            self.edit_prompted = true;
            self.open_copy(views::example_copy::Reason::FirstEdit, None);
        }
        let root = self.st.nerlnet_root();
        let Some((d, after)) = &mut self.copy_dialog else { return };
        match d.show(ctx, root.as_deref()) {
            Some(views::example_copy::Outcome::Save(target)) => {
                let example_dir = d.example_dir().to_path_buf();
                let after = after.take();
                if self.save_copy(&example_dir, &target) {
                    self.copy_dialog = None;
                    match after {
                        Some(AfterCopy::Perform(p)) => self.perform(p),
                        Some(AfterCopy::RunInWorld) => self.run_in_world(),
                        None => {}
                    }
                } else if let Some((_, a)) = &mut self.copy_dialog {
                    *a = after; // the dialog stays open to try another name or folder
                }
            }
            Some(views::example_copy::Outcome::Cancel) => self.copy_dialog = None,
            None => {}
        }
    }

    fn open_library(&mut self) {
        let repo = crate::settings::detect_nerlnet_root();
        self.library.show_window(repo.as_deref());
    }

    /// Save (or ask where to save) and open the project in NerlWorld.
    fn run_in_world(&mut self) {
        if self.st.read_only.is_some() && self.st.dirty() {
            self.open_copy(views::example_copy::Reason::Save, Some(AfterCopy::RunInWorld));
            return;
        }
        if self.st.dir.is_none() {
            self.save_as();
        } else if self.st.dirty() {
            self.save();
        }
        let Some(dir) = self.st.dir.clone() else {
            self.st.toasts.info("Save the project first so NerlWorld can open it");
            return;
        };
        match nerl_theme::launch::launch(nerl_theme::launch::AppKind::World, &[dir.clone().into_os_string()]) {
            Ok(child) => self.st.toasts.success(format!("Opening {} in NerlWorld (pid {})", dir.display(), child.id())),
            Err(e) => self.st.toasts.error(e),
        }
    }

    fn run_command(&mut self, cmd: crate::palette_cmd::Command) {
        use crate::palette_cmd::Command as C;
        match cmd {
            C::Go(v) => self.st.view = v,
            C::NewProject => self.request(Pending::New),
            C::NewCluster => self.st.open_new_cluster = Some(0),
            C::OpenFolder => {
                if let Some(d) = rfd::FileDialog::new().pick_folder() {
                    self.request(Pending::OpenDir(d));
                }
            }
            C::Import => self.pick_import(),
            C::Save => self.save(),
            C::SaveAs => self.save_as(),
            C::FlWizard => {
                self.st.view = View::Cluster;
                self.cluster.open_wizard(&self.st);
            }
            C::ToggleTheme => self.st.settings.dark = !self.st.settings.dark,
            C::ToggleMotion => self.st.settings.reduce_motion = !self.st.settings.reduce_motion,
            C::Undo => self.undo(),
            C::Redo => self.redo(),
            C::Shortcuts => self.show_shortcuts = true,
            C::RunInWorld => self.run_in_world(),
            C::Library => self.open_library(),
        }
    }

    /// Drive the `NERLDESIGNER_SNAPSHOT` page walk (see `snapshot.rs`).
    fn run_snapshots(&mut self, ctx: &egui::Context) {
        let Some(s) = &mut self.snapshots else { return };
        let started = s.tick(ctx);
        let Some(step) = s.current().copied() else {
            self.allow_close = true;
            ctx.send_viewport_cmd(egui::ViewportCommand::Close);
            return;
        };
        // fit the canvas every frame: the window reaches its final size only after a few frames
        if step.view == View::Cluster {
            self.cluster.request_fit();
        }
        if !started {
            return;
        }
        // every step starts from the project as opened, with no dialog left over
        let base = self.snapshot_base.get_or_insert_with(|| (self.st.project.clone(), self.st.layout.clone())).clone();
        self.st.project = base.0;
        self.st.layout = base.1;
        self.st.saved = self.st.project.clone();
        self.st.selection = Default::default();
        self.st.model_target = None;
        self.st.routes_to = None;
        self.st.open_templates = false;
        self.st.discovery.window_open = false;
        self.workers.close_dialogs();
        self.show_about = false;
        self.show_shortcuts = false;
        self.commands.open = false;
        self.library.open = false;
        self.st.toasts = Default::default(); // screenshots without stale toasts
        self.new_cluster = None;
        self.copy_dialog = None;
        self.st.read_only = self.st.dir.as_deref().and_then(|d| crate::examples::bundled_example(d, self.st.nerlnet_root().as_deref()));
        self.edit_prompted = true; // steps change the project: no copy prompt unless a step asks
        self.st.view = step.view;
        self.st.settings.dark = crate::snapshot::theme_override().unwrap_or(step.dark);
        (step.prepare)(&mut self.st);
        match crate::snapshot::dialog() {
            Some(crate::snapshot::Dialog::About) => self.show_about = true,
            Some(crate::snapshot::Dialog::Shortcuts) => self.show_shortcuts = true,
            Some(crate::snapshot::Dialog::Palette) => self.commands.open = true,
            Some(crate::snapshot::Dialog::Library) => self.open_library(),
            Some(crate::snapshot::Dialog::Empty) => {
                self.st.project = Default::default();
                self.st.saved = self.st.project.clone();
                self.st.dir = None;
            }
            None => {}
        }
        if step.wizard {
            self.cluster.open_wizard(&self.st);
        } else {
            self.cluster.close_wizard();
        }
    }

    fn drag_and_drop(&mut self, ctx: &egui::Context) {
        let dropped: Vec<PathBuf> =
            ctx.input(|i| i.raw.dropped_files.iter().map(|f| f.path().to_path_buf()).filter(|p| !p.as_os_str().is_empty()).collect());
        for p in dropped {
            if p.is_dir() {
                self.request(Pending::OpenDir(p));
            } else {
                self.import_file(&p);
            }
        }
        let hovering = ctx.input(|i| !i.raw.hovered_files.is_empty());
        if hovering {
            let c = nerl_theme::colors(self.mode());
            let screen = ctx.content_rect();
            let painter = ctx.layer_painter(egui::LayerId::new(egui::Order::Foreground, egui::Id::unique("dnd")));
            painter.rect_filled(screen, 0, egui::Color32::from_black_alpha(150));
            painter.rect_stroke(screen.shrink(24.0), 16, egui::Stroke::new(2.5, c.accent), egui::StrokeKind::Inside);
            painter.text(
                screen.center(),
                egui::Align2::CENTER_CENTER,
                "Drop dc_ / conn_ / exp_ / worker_ JSON files or a project folder",
                egui::FontId::proportional(20.0),
                palette::WHITE,
            );
        }
    }
}

impl eframe::App for DesignerApp {
    /// A snapshot walk needs real frames to count and capture, also when the
    /// window is behind other windows (it used to stall until uncovered).
    fn logic(&mut self, ctx: &egui::Context, _frame: &mut eframe::Frame) {
        if self.snapshots.is_some() {
            ctx.send_viewport_cmd(egui::ViewportCommand::RequestPaintWhileHidden);
            ctx.request_repaint();
        }
    }

    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        let ctx = ui.ctx().clone();
        let theme_key = (self.st.settings.dark, self.st.settings.ui_scale);
        if self.applied_theme != Some(theme_key) {
            nerl_theme::apply(&ctx, self.mode());
            ctx.set_zoom_factor(self.st.settings.ui_scale);
            self.applied_theme = Some(theme_key);
        }
        if ctx.input(|i| i.viewport().close_requested()) && !self.allow_close && self.st.dirty() {
            ctx.send_viewport_cmd(egui::ViewportCommand::CancelClose);
            self.pending = Some(Pending::Quit);
        }
        if self.allow_close {
            ctx.send_viewport_cmd(egui::ViewportCommand::Close);
        }

        nerl_theme::anim::set_reduce_motion(&ctx, self.st.settings.reduce_motion);
        self.run_snapshots(&ctx);
        self.shortcuts(&ctx);
        self.top_bar(ui);
        self.nav(ui);
        self.status_bar(ui);
        let c = nerl_theme::colors(self.mode());
        egui::CentralPanel::default().frame(egui::Frame::new().fill(c.bg).inner_margin(egui::Margin::same(0))).show(ui, |ui| {
            match self.st.view {
                View::Home => self.home.ui(ui, &mut self.st),
                View::Cluster => self.cluster.ui(ui, &mut self.st),
                View::Config => self.config.ui(ui, &mut self.st),
                View::Workers => self.workers.ui(ui, &mut self.st),
                View::Experiment => {
                    match self.st.experiment_request.take() {
                        Some("autoplan") => self.experiment.request_autoplan(),
                        Some(section) => self.experiment.show_section(section),
                        None => {}
                    }
                    self.experiment.ui(ui, &mut self.st)
                }
                View::Validation => self.validation.ui(ui, &mut self.st),
                View::Run => self.run.ui(ui, &mut self.st),
            }
        });
        if let Some(cmd) = self.st.request_command.take() {
            self.run_command(cmd);
        }
        // views may request file actions through the home view
        if let Some(a) = self.home.take_action() {
            match a {
                views::home::Action::New => self.request(Pending::New),
                views::home::Action::NewCluster => self.st.open_new_cluster = Some(0),
                views::home::Action::Open => {
                    if let Some(d) = rfd::FileDialog::new().pick_folder() {
                        self.request(Pending::OpenDir(d));
                    }
                }
                views::home::Action::OpenRecent(p) => self.request(Pending::OpenDir(p)),
                views::home::Action::Import => self.pick_import(),
                views::home::Action::OpenExample(p) => self.request(Pending::OpenDir(p)),
            }
        }
        self.drag_and_drop(&ctx);
        self.modals(&ctx);
        self.dialogs(&ctx);
        match self.library.ui(&ctx) {
            Some(views::library::Pick::Import(p)) => self.import_file(&p),
            Some(views::library::Pick::OpenFolder(d)) => self.request(Pending::OpenDir(d)),
            None => {}
        }
        if let Some(f) = self.focus.take() {
            let name = f.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
            self.st.view = if name.starts_with("conn_") {
                View::Cluster
            } else if name.starts_with("exp_") {
                View::Experiment
            } else if name.starts_with("worker_") {
                View::Workers
            } else {
                View::Config
            };
        }
        if let Some(cmd) = self.commands.show(&ctx) {
            self.run_command(cmd);
        }
        // keep toasts clear of the cluster inspector and minimap
        let inset = if self.st.view == View::Cluster { egui::vec2(362.0, 168.0) } else { egui::vec2(18.0, 38.0) };
        self.st.toasts.show(&ctx, inset);

        let busy = ctx.input(|i| i.pointer.any_down());
        self.history.track(&self.st.project, busy);
        if self.history.pending() {
            ctx.request_repaint_after(std::time::Duration::from_millis(200));
        }
    }

    fn save(&mut self, storage: &mut dyn eframe::Storage) {
        eframe::set_value(storage, settings::STORAGE_KEY, &self.st.settings);
    }
}
