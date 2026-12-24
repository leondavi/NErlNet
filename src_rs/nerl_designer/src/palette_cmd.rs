//! Command palette (⌘K / Ctrl+K): fuzzy-filtered list of pages and actions.

use crate::state::View;
use egui::{Key, RichText};
use nerl_theme::{icons, widgets as tw};

/// What a palette entry does; executed by the app shell.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Command {
    Go(View),
    NewProject,
    NewCluster,
    OpenFolder,
    Import,
    Save,
    SaveAs,
    FlWizard,
    ToggleTheme,
    ToggleMotion,
    Undo,
    Redo,
    Shortcuts,
    RunInWorld,
    Library,
}

const ITEMS: &[(&str, &str, Command)] = &[
    (icons::HOUSE, "Go to Overview", Command::Go(View::Home)),
    (icons::GRAPH, "Go to Cluster designer", Command::Go(View::Cluster)),
    (icons::LIST_DASHES, "Go to Configuration", Command::Go(View::Config)),
    (icons::BRAIN, "Go to Workers", Command::Go(View::Workers)),
    (icons::FLASK, "Go to Experiment", Command::Go(View::Experiment)),
    (icons::CHECK, "Go to Validation", Command::Go(View::Validation)),
    (icons::PLAY, "Go to Run", Command::Go(View::Run)),
    (icons::HANDSHAKE, "Federated / collaborative cluster wizard", Command::FlWizard),
    (icons::GLOBE_HEMISPHERE_WEST, "Run in NerlWorld", Command::RunInWorld),
    (icons::BOOKS, "Library (files across your folders)", Command::Library),
    (icons::MAGIC_WAND, "New cluster (step by step)…", Command::NewCluster),
    (icons::PLUS, "New project", Command::NewProject),
    (icons::FOLDER_OPEN, "Open project folder…", Command::OpenFolder),
    (icons::DOWNLOAD_SIMPLE, "Import JSON files…", Command::Import),
    (icons::FLOPPY_DISK, "Save", Command::Save),
    (icons::FLOPPY_DISK, "Save to folder…", Command::SaveAs),
    (icons::ARROW_COUNTER_CLOCKWISE, "Undo", Command::Undo),
    (icons::ARROW_CLOCKWISE, "Redo", Command::Redo),
    (icons::MOON, "Toggle light / dark theme", Command::ToggleTheme),
    (icons::SPARKLE, "Toggle reduce motion", Command::ToggleMotion),
    (icons::KEYBOARD, "Keyboard shortcuts", Command::Shortcuts),
];

/// Subsequence match ("clsr" matches "cluster").
fn matches(hay: &str, q: &str) -> bool {
    let mut it = hay.chars().flat_map(char::to_lowercase);
    q.chars().flat_map(char::to_lowercase).filter(|c| !c.is_whitespace()).all(|c| it.any(|h| h == c))
}

/// Height of the command list: the dialog (search field, list, hint)
/// fits windows down to 480 points.
pub fn list_max_height(screen_h: f32) -> f32 {
    (screen_h - 200.0).clamp(120.0, 560.0)
}

#[derive(Default)]
pub struct CommandPalette {
    pub open: bool,
    query: String,
    cursor: usize,
}

impl CommandPalette {
    /// Show when open; returns the chosen command.
    pub fn show(&mut self, ctx: &egui::Context) -> Option<Command> {
        if !self.open {
            return None;
        }
        let list: Vec<&(&str, &str, Command)> = ITEMS.iter().filter(|(_, t, _)| matches(t, &self.query)).collect();
        let (up, down, enter, esc) = ctx
            .input(|i| (i.key_pressed(Key::ArrowUp), i.key_pressed(Key::ArrowDown), i.key_pressed(Key::Enter), i.key_pressed(Key::Escape)));
        let moved = up || down;
        if down {
            self.cursor = (self.cursor + 1).min(list.len().saturating_sub(1));
        }
        if up {
            self.cursor = self.cursor.saturating_sub(1);
        }
        let mut chosen = None;
        if enter {
            chosen = list.get(self.cursor).map(|x| x.2);
        }
        let c = nerl_theme::colors(nerl_theme::ThemeMode::of(ctx));
        let r =
            egui::Modal::new(egui::Id::unique("command-palette")).backdrop_color(egui::Color32::from_black_alpha(160)).show(ctx, |ui| {
                let screen = ctx.content_rect();
                ui.set_width(520.0_f32.min(screen.width() - 80.0));
                ui.horizontal(|ui| {
                    ui.label(RichText::new(icons::COMMAND).size(18.0).color(c.accent_ink));
                    let te = ui.add(
                        egui::TextEdit::singleline(&mut self.query)
                            .hint_text("Type a command or page…")
                            .desired_width(f32::INFINITY)
                            .font(egui::TextStyle::Heading),
                    );
                    te.request_focus();
                    if te.changed() {
                        self.cursor = 0;
                    }
                });
                ui.add_space(6.0);
                // the list scrolls: the search field stays visible in short windows
                egui::ScrollArea::vertical().max_height(list_max_height(screen.height())).auto_shrink([false, true]).show(ui, |ui| {
                    for (i, (icon, title, cmd)) in list.iter().enumerate() {
                        let sel = i == self.cursor;
                        let resp = egui::Frame::new()
                            .fill(if sel { c.accent_soft } else { egui::Color32::TRANSPARENT })
                            .corner_radius(10)
                            .inner_margin(egui::Margin::symmetric(10, 6))
                            .show(ui, |ui| {
                                ui.set_width(ui.available_width());
                                ui.horizontal(|ui| {
                                    ui.label(RichText::new(*icon).color(if sel { c.text } else { c.text_weak }));
                                    ui.label(RichText::new(*title).color(c.text));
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
                    ui.label(RichText::new("No matching command").weak());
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

#[cfg(test)]
mod tests {
    use super::*;

    /// A-02: search field (about 40), list, hint (about 30) and the modal's
    /// margins fit every window the app allows (980x640 minimum) and more.
    #[test]
    fn the_palette_fits_short_windows() {
        for h in [480.0f32, 640.0, 700.0, 900.0, 1200.0] {
            let total = 40.0 + 6.0 + list_max_height(h) + 4.0 + 30.0 + 2.0 * 16.0;
            assert!(total <= h - 20.0, "{h}: the palette needs {total}");
        }
    }
}
