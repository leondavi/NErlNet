//! Command palette (⌘K / Ctrl+K): every step and the common actions, filtered as
//! you type; and the keyboard shortcuts window (⌘/ or from the palette).

use crate::app::{NerlWorldApp, Page};
use egui::{Key, RichText};
use nerl_theme::{icons, widgets as tw};

/// What a palette entry does.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Command {
    Go(Page),
    RunExperiment,
    StartNerlnet,
    OpenWorkspace,
    FirstExample,
    Checklist,
    RecheckDoctor,
    ToggleTheme,
    ToggleMotion,
    Shortcuts,
    Help,
    About,
}

/// (icon, title, shortcut shown on the right, command).
fn items() -> Vec<(&'static str, String, &'static str, Command)> {
    let mut v = vec![
        (
            icons::PLAY,
            "Run experiment".to_string(),
            "⌘↩",
            Command::RunExperiment,
        ),
        (
            icons::ROCKET_LAUNCH,
            "Start Nerlnet on the devices".to_string(),
            "",
            Command::StartNerlnet,
        ),
        (
            icons::GRADUATION_CAP,
            "Open the beginner example (single machine)".to_string(),
            "",
            Command::FirstExample,
        ),
        (
            icons::LIST_CHECKS,
            "Show the first-experiment checklist".to_string(),
            "",
            Command::Checklist,
        ),
        (
            icons::FOLDER_OPEN,
            "Open workspace folder…".to_string(),
            "",
            Command::OpenWorkspace,
        ),
        (
            icons::STETHOSCOPE,
            "Re-check the environment (Doctor)".to_string(),
            "",
            Command::RecheckDoctor,
        ),
    ];
    for p in Page::ALL {
        let keys = match (p.step(), p.section().number()) {
            (1, 1) => "⌘1",
            (1, 2) => "⌘2",
            (1, 3) => "⌘3",
            _ => "",
        };
        v.push((
            p.icon(),
            format!("Go to {} › {}", p.section().title(), p.title()),
            keys,
            Command::Go(p),
        ));
    }
    v.extend([
        (
            icons::MOON,
            "Toggle light / dark theme".to_string(),
            "",
            Command::ToggleTheme,
        ),
        (
            icons::SPARKLE,
            "Toggle reduce motion".to_string(),
            "",
            Command::ToggleMotion,
        ),
        (
            icons::KEYBOARD,
            "Keyboard shortcuts".to_string(),
            "⌘/",
            Command::Shortcuts,
        ),
        (
            icons::BOOK_OPEN,
            "Help: NerlWorld guide (wiki)".to_string(),
            "",
            Command::Help,
        ),
        (
            icons::INFO,
            "About NerlWorld".to_string(),
            "",
            Command::About,
        ),
    ]);
    v
}

/// Every shortcut of the window, for the shortcuts window and the docs.
pub const SHORTCUTS: &[(&str, &str)] = &[
    ("⌘K", "Command palette: steps and actions"),
    ("⌘↩", "Run experiment (starts Nerlnet first when needed)"),
    (
        "⌘1 · ⌘2 · ⌘3",
        "First step of Prepare · Execution · Results",
    ),
    ("⌘[ · ⌘]", "Previous · next step"),
    ("⌘/", "This list"),
    ("F5", "Probe now (Machines & network)"),
    ("Enter / Space on a focused LED", "Pin its status card"),
    ("Esc", "Close a window or the palette"),
];

/// Wiki page of NerlWorld.
pub const WIKI_NERLWORLD: &str = "https://github.com/leondavi/NErlNet/wiki/NerlWorld";

/// Subsequence match ("rsl" matches "results").
fn matches(hay: &str, q: &str) -> bool {
    let mut it = hay.chars().flat_map(char::to_lowercase);
    q.chars()
        .flat_map(char::to_lowercase)
        .filter(|c| !c.is_whitespace())
        .all(|c| it.any(|h| h == c))
}

/// Height of the command list: search field, list and hint fit the smallest window.
pub fn list_max_height(screen_h: f32) -> f32 {
    (screen_h - 200.0).clamp(120.0, 560.0)
}

#[derive(Default)]
pub struct CommandPalette {
    pub open: bool,
    pub shortcuts_open: bool,
    query: String,
    cursor: usize,
}

impl CommandPalette {
    /// The palette and / or the shortcuts window open (`--dialog palette|shortcuts`).
    pub fn opened(open: bool, shortcuts_open: bool) -> CommandPalette {
        CommandPalette {
            open,
            shortcuts_open,
            ..Default::default()
        }
    }

    /// Show when open; returns the chosen command.
    fn show(&mut self, ctx: &egui::Context) -> Option<Command> {
        if !self.open {
            return None;
        }
        let all = items();
        let list: Vec<&(&str, String, &str, Command)> = all
            .iter()
            .filter(|(_, t, _, _)| matches(t, &self.query))
            .collect();
        let (up, down, enter, esc) = ctx.input(|i| {
            (
                i.key_pressed(Key::ArrowUp),
                i.key_pressed(Key::ArrowDown),
                i.key_pressed(Key::Enter),
                i.key_pressed(Key::Escape),
            )
        });
        let moved = up || down;
        if down {
            self.cursor = (self.cursor + 1).min(list.len().saturating_sub(1));
        }
        if up {
            self.cursor = self.cursor.saturating_sub(1);
        }
        let mut chosen = None;
        if enter {
            chosen = list.get(self.cursor).map(|x| x.3);
        }
        let c = nerl_theme::colors(nerl_theme::ThemeMode::of(ctx));
        let r = egui::Modal::new(egui::Id::unique("nw-command-palette"))
            .backdrop_color(egui::Color32::from_black_alpha(160))
            .show(ctx, |ui| {
                let screen = ctx.content_rect();
                ui.set_width(560.0_f32.min(screen.width() - 80.0));
                ui.horizontal(|ui| {
                    ui.label(RichText::new(icons::COMMAND).size(18.0).color(c.accent_ink));
                    let te = ui.add(
                        egui::TextEdit::singleline(&mut self.query)
                            .hint_text("Type a step or an action…")
                            .desired_width(f32::INFINITY)
                            .font(egui::TextStyle::Heading),
                    );
                    te.request_focus();
                    if te.changed() {
                        self.cursor = 0;
                    }
                });
                ui.add_space(6.0);
                egui::ScrollArea::vertical()
                    .max_height(list_max_height(screen.height()))
                    .auto_shrink([false, true])
                    .show(ui, |ui| {
                        for (i, (icon, title, keys, cmd)) in list.iter().enumerate() {
                            let sel = i == self.cursor;
                            let resp = egui::Frame::new()
                                .fill(if sel {
                                    c.accent_soft
                                } else {
                                    egui::Color32::TRANSPARENT
                                })
                                .corner_radius(10)
                                .inner_margin(egui::Margin::symmetric(10, 6))
                                .show(ui, |ui| {
                                    ui.set_width(ui.available_width());
                                    ui.horizontal(|ui| {
                                        ui.label(RichText::new(*icon).color(if sel {
                                            c.text
                                        } else {
                                            c.text_weak
                                        }));
                                        ui.label(RichText::new(title.as_str()).color(c.text));
                                        if !keys.is_empty() {
                                            ui.with_layout(
                                                egui::Layout::right_to_left(egui::Align::Center),
                                                |ui| {
                                                    ui.label(
                                                        RichText::new(*keys)
                                                            .monospace()
                                                            .size(11.5)
                                                            .color(c.text_weak),
                                                    );
                                                },
                                            );
                                        }
                                    });
                                })
                                .response
                                .interact(egui::Sense::click());
                            tw::focus_ring(ui, &resp, 10.0);
                            if sel && moved {
                                resp.scroll_to_me(None);
                            }
                            if resp.clicked() {
                                chosen = Some(*cmd);
                            }
                        }
                    });
                if list.is_empty() {
                    ui.label(RichText::new("No matching step or action").color(c.text_weak));
                }
                ui.add_space(4.0);
                tw::caption(ui, "↑ ↓ to move · enter to run · esc to close");
            });
        if esc || r.should_close() || chosen.is_some() {
            self.open = false;
            self.query.clear();
            self.cursor = 0;
        }
        chosen
    }
}

/// The keyboard shortcuts window.
fn shortcuts_window(app: &mut NerlWorldApp, ctx: &egui::Context) {
    if !app.palette.shortcuts_open {
        return;
    }
    let c = nerl_theme::colors(nerl_theme::ThemeMode::of(ctx));
    let r = egui::Modal::new(egui::Id::unique("nw-shortcuts"))
        .backdrop_color(egui::Color32::from_black_alpha(160))
        .show(ctx, |ui| {
            ui.set_width(460.0);
            ui.label(
                RichText::new("Keyboard shortcuts")
                    .size(18.0)
                    .strong()
                    .color(c.text),
            );
            ui.label(RichText::new("⌘ is Ctrl on Linux.").color(c.text_weak));
            ui.add_space(8.0);
            egui::Grid::new("nw_shortcuts_grid")
                .num_columns(2)
                .spacing([18.0, 7.0])
                .show(ui, |ui| {
                    for (k, what) in SHORTCUTS {
                        ui.label(RichText::new(*k).monospace().color(c.accent_ink));
                        ui.label(RichText::new(*what).color(c.text));
                        ui.end_row();
                    }
                });
            ui.add_space(10.0);
            ui.horizontal(|ui| {
                ui.hyperlink_to("All of NerlWorld in the wiki", WIKI_NERLWORLD);
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.button("Close").clicked() {
                        app.palette.shortcuts_open = false;
                    }
                });
            });
        });
    if r.should_close() {
        app.palette.shortcuts_open = false;
    }
}

/// Draw the palette and the shortcuts window and run what was chosen.
pub fn show(app: &mut NerlWorldApp, ctx: &egui::Context) {
    shortcuts_window(app, ctx);
    let Some(cmd) = app.palette.show(ctx) else {
        return;
    };
    match cmd {
        Command::Go(p) => app.page = p,
        Command::RunExperiment => {
            if app.workspace.is_none() || !app.configs.is_complete() {
                app.toasts
                    .warn("Open a workspace with complete files first");
                app.page = Page::Home;
            } else {
                app.run_now();
            }
        }
        Command::StartNerlnet => {
            if app.start_nerlnet() == 0 {
                app.toasts.info("Nothing to start – Nerlnet already runs on every managed device (manual devices are started by you)");
            }
            app.page = Page::Cluster;
        }
        Command::FirstExample => super::home::open_first_example(app),
        Command::Checklist => {
            if app.settings.hide_welcome {
                app.settings.hide_welcome = false;
                app.persist_settings();
            }
            app.page = Page::Home;
        }
        Command::OpenWorkspace => {
            if let Some(dir) = rfd::FileDialog::new()
                .set_title("Open NerlWorld workspace")
                .pick_folder()
            {
                app.open_workspace(&dir);
            }
        }
        Command::RecheckDoctor => {
            app.run_doctor();
            app.page = Page::Doctor;
        }
        Command::ToggleTheme => app.toggle_theme(),
        Command::ToggleMotion => {
            app.settings.reduce_motion = !app.settings.reduce_motion;
            app.persist_settings();
        }
        Command::Shortcuts => app.palette.shortcuts_open = true,
        Command::Help => ctx.open_url(egui::OpenUrl::new_tab(WIKI_NERLWORLD)),
        Command::About => app.show_about = true,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_step_is_in_the_palette_once() {
        let all = items();
        for p in Page::ALL {
            assert_eq!(
                all.iter().filter(|i| i.3 == Command::Go(p)).count(),
                1,
                "{p:?}"
            );
        }
    }

    #[test]
    fn fuzzy_matching_finds_steps_and_actions() {
        assert!(matches("Go to Results › Compare", "cmp"));
        assert!(matches("Run experiment", "run exp"));
        assert!(!matches("Run experiment", "zz"));
    }

    #[test]
    fn the_palette_draws_and_waits_for_a_choice() {
        for dark in [true, false] {
            let chosen =
                nerl_theme::text::headless_frames(dark, egui::vec2(1440.0, 900.0), 3, |ui| {
                    let mut p = CommandPalette::opened(true, false);
                    p.show(ui.ctx())
                });
            assert_eq!(chosen, None);
        }
    }

    #[test]
    fn every_shortcut_of_the_window_is_listed() {
        let keys: Vec<&str> = SHORTCUTS.iter().map(|s| s.0).collect();
        for k in ["⌘K", "⌘↩", "⌘/", "⌘[ · ⌘]"] {
            assert!(keys.contains(&k), "{k}");
        }
    }

    #[test]
    fn the_palette_fits_short_windows() {
        for h in [680.0f32, 900.0, 1200.0] {
            let total = 40.0 + 6.0 + list_max_height(h) + 4.0 + 30.0 + 2.0 * 16.0;
            assert!(total <= h - 20.0, "{h}: the palette needs {total}");
        }
    }
}
