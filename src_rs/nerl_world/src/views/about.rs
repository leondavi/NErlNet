//! Splash screen and About window.

use super::widgets::c;
use crate::app::NerlWorldApp;
use egui::{RichText, Ui, Vec2};

/// Full-window splash shown briefly at start-up.
pub fn splash(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let mode = app.mode;
    egui::CentralPanel::default()
        .frame(egui::Frame::new().fill(col.bg))
        .show(ui, |ui| {
            ui.vertical_centered(|ui| {
                ui.add_space((ui.available_height() / 2.0 - 190.0).max(20.0));
                ui.add(nerl_theme::assets::logo(mode).fit_to_exact_size(Vec2::new(260.0, 235.0)));
                ui.add_space(16.0);
                ui.label(
                    RichText::new("NerlWorld")
                        .size(30.0)
                        .strong()
                        .color(col.text),
                );
                ui.label(
                    RichText::new("Prepare · launch · run · understand your Nerlnet experiments")
                        .size(14.0)
                        .color(col.text_weak),
                );
                ui.add_space(18.0);
                ui.add(egui::Spinner::new().size(18.0).color(col.accent));
            });
            if ui.input(|i| i.pointer.any_click() || i.key_pressed(egui::Key::Escape)) {
                app.splash_until = None;
            }
        });
}

/// The About window.
pub fn window(app: &mut NerlWorldApp, ctx: &egui::Context) {
    let mut open = app.show_about;
    let mode = app.mode;
    egui::Window::new("About NerlWorld").open(&mut open).collapsible(false).resizable(false).default_width(420.0).show(ctx, |ui| {
        let col = c(ui);
        ui.vertical_centered(|ui| {
            ui.add(nerl_theme::assets::logo(mode).fit_to_exact_size(Vec2::new(150.0, 136.0)));
            ui.label(RichText::new("NerlWorld").size(22.0).strong().color(col.text));
            ui.label(RichText::new(format!("version {}", crate::buildinfo::NERLWORLD_VERSION)).color(col.text_weak));
        });
        ui.add_space(8.0);
        ui.label(
            "NerlWorld is the runner of the Nerlnet framework: pick the experiment files, decide which devices host \
             which entities and which sources feed which workers, bring the cluster up, run the experiment with live \
             progress and explore loss curves, confusion matrices, communication statistics and federated rounds.",
        );
        ui.add_space(6.0);
        super::widgets::kv_grid(
            ui,
            "about_kv",
            &[
                ("Nerlnet", app.build.nerlnet_version.clone()),
                ("Commit", app.build.short_commit()),
                ("Repository", crate::paths::display(&app.repo)),
                ("Python", crate::paths::display(&app.python)),
                ("Host", format!("{} ({})", app.build.host, app.build.os)),
            ],
        );
        ui.add_space(6.0);
        ui.hyperlink_to("github.com/leondavi/NErlNet", "https://github.com/leondavi/NErlNet");
        ui.label(RichText::new("© David Leon · GPL-3.0").size(11.0).color(col.text_faint));
        ui.checkbox(&mut app.settings.show_splash, "Show the splash screen at start-up");
    });
    if !open {
        app.persist_settings();
    }
    app.show_about = open;
}
