//! The window frame: brand header with the section selector and machine
//! strip, the grouped step sidebar, the step bar of the current section,
//! Back/Next navigation, the status bar and keyboard shortcuts.

use super::led::{attach_card, led_button, led_extent, led_slot, paint_led, Target};
use super::widgets::{c, fmt_duration, status_dot};
use crate::app::{NerlWorldApp, Page, Section};
use crate::monitor::Health;
use crate::nav::{section_led, step_led, Led};
use crate::run::{Outcome, RunState};
use egui::{Frame, Margin, RichText, Sense, Stroke, Ui, Vec2};
use nerl_theme::palette;
use std::time::Instant;

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let ctx = ui.ctx().clone();
    if let Some(until) = app.splash_until {
        if Instant::now() < until {
            super::about::splash(app, ui);
            return;
        }
        app.splash_until = None;
    }
    shortcuts(app, &ctx);
    let col = c(ui);
    egui::Panel::top("nw_header")
        .frame(
            Frame::new()
                .fill(col.panel)
                .inner_margin(Margin::symmetric(14, 8))
                .stroke(Stroke::new(1.0, col.border)),
        )
        .show(ui, |ui| header(app, ui));
    egui::Panel::bottom("nw_status")
        .frame(
            Frame::new()
                .fill(col.panel)
                .inner_margin(Margin::symmetric(14, 5))
                .stroke(Stroke::new(1.0, col.border)),
        )
        .show(ui, |ui| status_bar(app, ui));
    egui::Panel::left("nw_nav")
        .resizable(false)
        .exact_size(232.0)
        .frame(
            Frame::new()
                .fill(col.panel)
                .inner_margin(Margin::symmetric(10, 12))
                .stroke(Stroke::new(1.0, col.border)),
        )
        .show(ui, |ui| nav(app, ui));
    egui::CentralPanel::default()
        .frame(
            Frame::new()
                .fill(col.bg)
                .inner_margin(Margin::symmetric(22, 12)),
        )
        .show(ui, |ui| {
            step_bar(app, ui);
            egui::Panel::bottom("nw_steps_footer")
                .frame(Frame::new().inner_margin(Margin::symmetric(0, 6)))
                .show(ui, |ui| footer(app, ui));
            egui::CentralPanel::default()
                .frame(Frame::new())
                .show(ui, |ui| match app.page {
                    Page::Home => super::home::show(app, ui),
                    Page::Setup => super::setup::show(app, ui),
                    Page::Plan => super::plan::show(app, ui),
                    Page::Doctor => super::doctor::show(app, ui),
                    Page::Cluster => super::cluster::show(app, ui),
                    Page::Machines => super::machines::show(app, ui),
                    Page::Run => super::run::show(app, ui),
                    Page::Monitor => super::monitor::show(app, ui),
                    Page::Runs => super::runs::show(app, ui),
                    Page::Results => super::results::show(app, ui),
                    Page::Compare => super::compare::show(app, ui),
                    Page::Export => super::export::show(app, ui),
                });
        });
    if app.show_about {
        super::about::window(app, &ctx);
    }
    super::palette::show(app, &ctx);
    super::remote_busy::show(app, &ctx);
    if let Some(id) = app.ui.confirm_stop_on_host.clone() {
        let host = app
            .remote_target()
            .map(|(_, t)| t.label())
            .unwrap_or_else(|| "the host".into());
        let body = format!(
            "The experiment on {host} is cancelled and its run host ends. What ran so far stays on the host, and its results can still be fetched from Runs › Remote runs. This cannot be undone."
        );
        match super::widgets::confirm(
            &ctx,
            "nw-confirm-stop",
            "Stop the run on the host?",
            &body,
            "Stop on host",
        ) {
            Some(true) => {
                app.ui.confirm_stop_on_host = None;
                if id.is_empty() {
                    app.runs.cancel();
                } else {
                    app.stop_remote(&id);
                }
            }
            Some(false) => app.ui.confirm_stop_on_host = None,
            None => {}
        }
    }
}

/// ⌘1/⌘2/⌘3 sections, ⌘[ / ⌘] previous / next step, ⌘↩ run, ⌘K palette, ⌘/ shortcuts.
fn shortcuts(app: &mut NerlWorldApp, ctx: &egui::Context) {
    use egui::{Key, KeyboardShortcut, Modifiers};
    let cmd = Modifiers::COMMAND;
    let pressed = |k: Key| ctx.input_mut(|i| i.consume_shortcut(&KeyboardShortcut::new(cmd, k)));
    if pressed(Key::K) {
        app.palette.open = !app.palette.open;
    }
    if pressed(Key::Slash) {
        app.palette.shortcuts_open = !app.palette.shortcuts_open;
    }
    if app.palette.open || app.palette.shortcuts_open {
        return;
    }
    for (k, s) in [
        (Key::Num1, Section::Prepare),
        (Key::Num2, Section::Execution),
        (Key::Num3, Section::Results),
    ] {
        if pressed(k) {
            app.page = s.pages()[0];
        }
    }
    if pressed(Key::OpenBracket) {
        if let Some(p) = app.page.prev() {
            app.page = p;
        }
    }
    if pressed(Key::CloseBracket) {
        if let Some(p) = app.page.next() {
            app.page = p;
        }
    }
    if pressed(Key::Enter)
        && app.workspace.is_some()
        && app.configs.is_complete()
        && !app.runs.is_busy()
    {
        app.run_now();
    }
}

fn header(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    // Both sides need the app; the closures run one after the other.
    let cell = std::cell::RefCell::new(app);
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            let app = &mut **cell.borrow_mut();
            nerl_theme::widgets::brand_header(ui, "NerlWorld", "Run Nerlnet experiments");
            ui.add_space(14.0);
            section_selector(app, ui);
            if let Some(ws) = &app.workspace {
                ui.add_space(8.0);
                ui.label(RichText::new("›").color(col.text_faint));
                ui.add(
                    egui::Label::new(RichText::new(ws.name()).strong().color(col.text)).truncate(),
                )
                .on_hover_text(ws.dir.display().to_string());
            }
        },
        |ui| {
            let app = &mut **cell.borrow_mut();
            if ui
                .button(nerl_theme::icons::INFO)
                .on_hover_text("About NerlWorld")
                .clicked()
            {
                app.show_about = true;
            }
            if ui
                .button(nerl_theme::icons::MAGNIFYING_GLASS)
                .on_hover_text("Find a step or an action (⌘K) · keyboard shortcuts (⌘/)")
                .clicked()
            {
                app.palette.open = true;
            }
            let icon = if app.mode.is_dark() {
                nerl_theme::icons::SUN
            } else {
                nerl_theme::icons::MOON
            };
            if ui
                .button(icon)
                .on_hover_text("Toggle light / dark")
                .clicked()
            {
                app.toggle_theme();
            }
            ui.add_space(6.0);
            run_status(app, ui);
            machine_strip(app, ui);
        },
    );
}

/// Prepare / Execution / Results chips with LED and step progress.
fn section_selector(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let facts = app.nav_facts();
    let current = app.page.section();
    ui.spacing_mut().item_spacing.x = 4.0;
    for (i, s) in Section::ALL.iter().enumerate() {
        if i > 0 {
            ui.label(RichText::new("→").color(col.text_faint));
        }
        let state = section_led(*s, &facts);
        let done = s
            .pages()
            .iter()
            .filter(|p| step_led(**p, &facts).led.is_done())
            .count();
        let selected = *s == current;
        let fill = if selected {
            col.accent_soft
        } else {
            col.raised
        };
        let stroke = if selected {
            Stroke::new(1.0, col.accent)
        } else {
            Stroke::new(1.0, col.border)
        };
        let inner = Frame::new()
            .fill(fill)
            .stroke(stroke)
            .corner_radius(egui::CornerRadius::same(14))
            .inner_margin(Margin::symmetric(8, 3))
            .show(ui, |ui| {
                ui.horizontal(|ui| {
                    let led = led_button(ui, egui::Id::unique(("section_led", i)), &state, 4.0);
                    let label = ui
                        .add(
                            egui::Label::new(
                                RichText::new(format!("{} {} {}", s.icon(), s.number(), s.title()))
                                    .strong()
                                    .color(if selected { col.text } else { col.text_weak }),
                            )
                            .sense(Sense::click()),
                        )
                        .on_hover_cursor(egui::CursorIcon::PointingHand);
                    ui.label(
                        RichText::new(format!("{done}/4"))
                            .size(10.5)
                            .color(col.text_faint),
                    );
                    (led, label)
                })
                .inner
            });
        let (led, label) = inner.inner;
        let chip = inner.response.interact(Sense::click());
        nerl_theme::widgets::focus_ring(ui, &chip, 10.0);
        nerl_theme::widgets::focus_ring(ui, &label, 4.0);
        if label.clicked() || chip.clicked() {
            app.page = s.pages()[0];
        }
        if app.demo_card == Some(*s) && app.splash_until.is_none() {
            egui::Popup::open_id(ui.ctx(), egui::Popup::default_response_id(&led));
            app.demo_card = None;
        }
        attach_card(app, &led, Target::Section(*s));
    }
}

/// "3/4 machines up" — opens the Machines step.
fn machine_strip(app: &mut NerlWorldApp, ui: &mut Ui) {
    let total = app.monitor.devices.len();
    if total == 0 {
        return;
    }
    let col = c(ui);
    let up = app
        .monitor
        .devices
        .iter()
        .filter(|d| !matches!(d.health, Health::Down | Health::Unknown))
        .count();
    let probed = app
        .monitor
        .devices
        .iter()
        .any(|d| d.health != Health::Unknown);
    let led = if !probed {
        Led::Off
    } else if up == total {
        Led::Green
    } else if up > 0 {
        Led::Amber
    } else {
        Led::Red
    };
    let resp = Frame::new()
        .fill(col.raised)
        .corner_radius(egui::CornerRadius::same(12))
        .inner_margin(Margin::symmetric(8, 3))
        .show(ui, |ui| {
            ui.horizontal(|ui| {
                ui.label(
                    RichText::new(format!("{up}/{total} machines up"))
                        .size(12.0)
                        .color(col.text),
                );
                led_slot(ui, 4.0, led);
            });
        })
        .response
        .interact(Sense::click())
        .on_hover_cursor(egui::CursorIcon::PointingHand);
    nerl_theme::widgets::focus_ring(ui, &resp, 10.0);
    if resp.clicked() {
        app.page = Page::Machines;
    }
    attach_card(app, &resp, Target::Step(Page::Machines));
}

/// Compact live status of the current run (click → Run).
fn run_status(app: &mut NerlWorldApp, ui: &mut Ui) {
    let Some(run) = &app.runs.run else { return };
    let col = c(ui);
    let (color, active) = match &run.state {
        RunState::Finished(Outcome::Completed) => (palette::SUCCESS, false),
        RunState::Finished(Outcome::Failed) | RunState::PreflightFailed(_) => {
            (palette::ERROR, false)
        }
        RunState::Finished(Outcome::Cancelled) => (palette::WARNING, false),
        RunState::Paused => (palette::INFO, false),
        _ => (col.accent, true),
    };
    let resp = ui
        .horizontal(|ui| {
            if active {
                ui.add(
                    egui::ProgressBar::new(run.timeline.fraction())
                        .desired_width(80.0)
                        .desired_height(6.0)
                        .fill(col.accent),
                );
            }
            ui.label(
                RichText::new(fmt_duration(run.elapsed()))
                    .monospace()
                    .color(col.text_weak),
            );
            ui.label(RichText::new(run.state.label()).strong().color(col.text));
            status_dot(ui, color, active);
        })
        .response
        .interact(Sense::click());
    nerl_theme::widgets::focus_ring(ui, &resp, 10.0);
    if resp.on_hover_text("Open the Run step").clicked() {
        app.page = Page::Run;
    }
}

/// The current section's steps: numbered circles, connecting line, LEDs.
fn step_bar(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let section = app.page.section();
    let facts = app.nav_facts();
    let pages = section.pages();
    let width = ui.available_width();
    // the step LED sits on the circle's top-right; the bar starts low enough for its glow
    let cy = rect_top_for_step_led();
    let h = 46.0 + (cy - 14.0);
    let (rect, _) = ui.allocate_exact_size(Vec2::new(width, h), Sense::hover());
    let seg = width / pages.len() as f32;
    let cy = rect.top() + cy;
    // Connecting line behind the circles.
    let first = rect.left() + seg * 0.5;
    let last = rect.left() + seg * (pages.len() as f32 - 0.5);
    ui.painter().line_segment(
        [egui::pos2(first, cy), egui::pos2(last, cy)],
        Stroke::new(2.0, col.border),
    );
    let current_idx = pages.iter().position(|p| *p == app.page).unwrap_or(0);
    let done_until = pages.iter().take(current_idx).count();
    if done_until > 0 {
        ui.painter().line_segment(
            [
                egui::pos2(first, cy),
                egui::pos2(rect.left() + seg * (current_idx as f32 + 0.5), cy),
            ],
            Stroke::new(2.0, col.accent.gamma_multiply(0.6)),
        );
    }
    for (i, p) in pages.iter().enumerate() {
        let cx = rect.left() + seg * (i as f32 + 0.5);
        let state = step_led(*p, &facts);
        let current = *p == app.page;
        let circle = egui::Rect::from_center_size(egui::pos2(cx, cy), Vec2::splat(24.0));
        let resp = ui.interact(
            circle.expand2(Vec2::new(seg * 0.3, 18.0)),
            egui::Id::unique(("step", *p as u8)),
            Sense::click(),
        );
        nerl_theme::widgets::focus_ring(ui, &resp, 12.0);
        let dark = ui.visuals().dark_mode;
        let fill = if current {
            col.accent
        } else if state.led.is_done() {
            done_fill(dark, col.accent)
        } else {
            col.raised
        };
        let painter = ui.painter();
        painter.circle(
            circle.center(),
            12.0,
            fill,
            Stroke::new(1.5, if current { col.accent_ink } else { col.border }),
        );
        let label = if state.led.is_done() && !current {
            nerl_theme::icons::CHECK.to_string()
        } else {
            p.step().to_string()
        };
        painter.text(
            circle.center(),
            egui::Align2::CENTER_CENTER,
            label,
            egui::FontId::proportional(12.0),
            if current {
                palette::WHITE
            } else if state.led.is_done() {
                done_ink(dark, col.accent)
            } else {
                col.text_weak
            },
        );
        paint_led(ui, circle.right_top() + STEP_LED_OFFSET, 3.5, state.led);
        ui.painter().text(
            egui::pos2(cx, cy + 22.0),
            egui::Align2::CENTER_CENTER,
            p.title(),
            egui::FontId::proportional(12.0),
            if current { col.text } else { col.text_weak },
        );
        if resp.clicked() {
            app.page = *p;
        }
        let resp = resp.on_hover_cursor(egui::CursorIcon::PointingHand);
        attach_card(app, &resp, Target::Step(*p));
    }
    ui.label(
        RichText::new(format!(
            "Step {} of 4 · {}",
            app.page.step(),
            app.page.purpose()
        ))
        .size(11.5)
        .color(col.text_faint),
    );
    ui.add_space(4.0);
}

/// Back / Next step buttons.
fn footer(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let cell = std::cell::RefCell::new(app);
    egui::Sides::new().show(
        ui,
        |ui| {
            let app = &mut **cell.borrow_mut();
            if let Some(p) = app.page.prev() {
                if ui
                    .button(format!(
                        "{} Back: {}",
                        nerl_theme::icons::CARET_LEFT,
                        p.title()
                    ))
                    .on_hover_text("⌘[")
                    .clicked()
                {
                    app.page = p;
                }
            }
        },
        |ui| {
            let app = &mut **cell.borrow_mut();
            if let Some(p) = app.page.next() {
                let label = if p.section() != app.page.section() {
                    format!(
                        "Go to {} {}",
                        p.section().title(),
                        nerl_theme::icons::CARET_RIGHT
                    )
                } else {
                    format!("Next: {} {}", p.title(), nerl_theme::icons::CARET_RIGHT)
                };
                if nerl_theme::widgets::primary_button(ui, &label)
                    .on_hover_text("⌘]")
                    .clicked()
                {
                    app.page = p;
                }
            }
            ui.label(
                RichText::new("⌘K find · ⌘/ shortcuts · ⌘1/2/3 sections · ⌘[ ⌘] steps")
                    .size(10.5)
                    .color(col.text_faint),
            );
        },
    );
}

fn nav(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let facts = app.nav_facts();
    // short windows: tighter rows so every step and the run button stay visible
    let compact = ui.available_height() < 620.0;
    let row_h = if compact { 27.0 } else { 32.0 };
    egui::ScrollArea::vertical()
        .id_salt("nav_scroll")
        .show(ui, |ui| {
            if compact {
                ui.spacing_mut().item_spacing.y = 3.0;
            }
            for (si, s) in Section::ALL.iter().enumerate() {
                if si > 0 {
                    ui.add_space(if compact { 4.0 } else { 8.0 });
                }
                let state = section_led(*s, &facts);
                ui.horizontal(|ui| {
                    let led =
                        led_button(ui, egui::Id::unique(("nav_section_led", si)), &state, 3.5);
                    ui.label(
                        RichText::new(nerl_theme::widgets::spaced(&s.title().to_uppercase()))
                            .size(10.0)
                            .strong()
                            .color(col.text_faint),
                    );
                    attach_card(app, &led, Target::Section(*s));
                });
                for p in s.pages() {
                    let st = step_led(p, &facts);
                    let enabled = matches!(
                        p,
                        Page::Home
                            | Page::Doctor
                            | Page::Runs
                            | Page::Results
                            | Page::Compare
                            | Page::Export
                    ) || app.workspace.is_some();
                    let selected = app.page == p;
                    let resp = ui
                        .add_enabled_ui(enabled, |ui| step_item(ui, selected, p, st.led, row_h))
                        .inner;
                    if resp.clicked() {
                        app.page = p;
                    }
                    attach_card(app, &resp, Target::Step(p));
                }
            }
            ui.add_space(if compact { 6.0 } else { 12.0 });
            if let Some(sw) = &app.sweep {
                super::widgets::note(
                    ui,
                    col.accent,
                    &format!(
                        "Sweep {}/{} running",
                        sw.next.min(sw.variants.len()),
                        sw.variants.len()
                    ),
                );
            }
            let run_ready =
                app.workspace.is_some() && app.configs.is_complete() && !app.runs.is_busy() && app.launching_for_run.is_none();
            ui.add_enabled_ui(run_ready, |ui| {
                ui.set_width(ui.available_width());
                if nerl_theme::widgets::primary_button(
                    ui,
                    &format!("{}  Run experiment", nerl_theme::icons::PLAY),
                )
                .on_hover_text("Prepare a run folder and start the experiment; starts Nerlnet on the devices first when needed (⌘↩)")
                .clicked()
                {
                    app.run_now();
                }
            });
        });
}

/// A numbered step entry of the sidebar.
fn step_item(ui: &mut Ui, selected: bool, page: Page, led: Led, height: f32) -> egui::Response {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let (rect, resp) =
        ui.allocate_exact_size(Vec2::new(ui.available_width(), height), Sense::click());
    nerl_theme::widgets::focus_ring(ui, &resp, 8.0);
    let painter = ui.painter_at(rect);
    if selected {
        painter.rect_filled(rect, egui::CornerRadius::same(8), col.accent_soft);
        let bar = egui::Rect::from_min_size(
            rect.min + Vec2::new(0.0, 7.0),
            Vec2::new(3.0, rect.height() - 14.0),
        );
        painter.rect_filled(bar, egui::CornerRadius::same(2), col.accent);
    } else if resp.hovered() {
        painter.rect_filled(rect, egui::CornerRadius::same(8), col.raised);
    }
    let num_c = rect.left_center() + Vec2::new(18.0, 0.0);
    let done = led.is_done();
    painter.circle(
        num_c,
        9.0,
        if selected {
            col.accent
        } else if done {
            done_fill(dark, col.accent)
        } else {
            col.raised
        },
        Stroke::new(1.0, col.border),
    );
    let label = if done && !selected {
        nerl_theme::icons::CHECK.to_string()
    } else {
        page.step().to_string()
    };
    painter.text(
        num_c,
        egui::Align2::CENTER_CENTER,
        label,
        egui::FontId::proportional(10.5),
        if selected {
            palette::WHITE
        } else if done {
            done_ink(dark, col.accent)
        } else {
            col.text_weak
        },
    );
    painter.text(
        rect.left_center() + Vec2::new(36.0, 0.0),
        egui::Align2::LEFT_CENTER,
        page.icon(),
        egui::FontId::proportional(13.0),
        if selected {
            col.accent_hover
        } else {
            col.text_faint
        },
    );
    // the title stops short of the status light
    let (_, cut) = nerl_theme::text::fit_text(
        &painter,
        rect.left_center() + Vec2::new(54.0, 0.0),
        egui::Align2::LEFT_CENTER,
        page.title(),
        egui::FontId::proportional(13.0),
        if selected { col.text } else { col.text_weak },
        rect.width() - 54.0 - STEP_LED_ROOM,
    );
    paint_led(
        ui,
        rect.right_center() - Vec2::new(STEP_LED_INSET, 0.0),
        3.5,
        led,
    );
    let resp = resp.on_hover_cursor(egui::CursorIcon::PointingHand);
    if cut {
        resp.on_hover_text(page.title())
    } else {
        resp
    }
}

/// Distance of a sidebar step's status light from the row's right edge
/// (its glow stays inside the row: see [`led_extent`]).
pub(crate) const STEP_LED_INSET: f32 = 12.0;

/// Radius of the step circles of the step bar and the offset of their LED.
pub(crate) const STEP_CIRCLE_R: f32 = 12.0;
pub(crate) const STEP_LED_OFFSET: Vec2 = Vec2::new(-2.0, 2.0);

/// Height of the step circles' centre below the top of the step bar: the LED
/// on a circle's top-right corner keeps its whole glow inside the bar.
pub(crate) fn rect_top_for_step_led() -> f32 {
    (STEP_CIRCLE_R - STEP_LED_OFFSET.y + led_extent(3.5) + 1.0)
        .max(14.0)
        .ceil()
}

/// Room kept free for the status light at the right of a sidebar step.
pub(crate) const STEP_LED_ROOM: f32 = 28.0;

/// Fill of a completed step's circle: solid enough for the check to read in
/// both themes.
fn done_fill(dark: bool, accent: egui::Color32) -> egui::Color32 {
    if dark {
        accent.gamma_multiply(0.3)
    } else {
        palette::mix(palette::WHITE, accent, 0.16)
    }
}

/// Colour of a completed step's check mark.
fn done_ink(dark: bool, accent: egui::Color32) -> egui::Color32 {
    if dark {
        palette::WHITE
    } else {
        accent
    }
}

fn status_bar(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let font = egui::FontId::proportional(11.0);
    let mut left = format!(
        "NerlWorld {}  ·  Nerlnet {}",
        crate::buildinfo::NERLWORLD_VERSION,
        app.build.nerlnet_version
    );
    if !app.build.git_commit.is_empty() {
        left.push_str(&format!(" @ {}", app.build.short_commit()));
    }
    let repo = format!("repo {}", crate::paths::display(&app.repo));
    let python = format!("python {}", crate::paths::display(&app.python));
    let ips: Vec<&String> = app.local_ips.iter().filter(|i| *i != "127.0.0.1").collect();
    let host = format!(
        "this host: {}",
        if ips.is_empty() {
            "127.0.0.1".into()
        } else {
            ips.iter()
                .map(|s| s.as_str())
                .collect::<Vec<_>>()
                .join(", ")
        }
    );
    ui.horizontal(|ui| {
        // right block first (notifications, this host); the left block gets
        // what is left and elides – nothing is ever drawn over anything else
        ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
            // Notifications live in the status bar: they never cover page content.
            app.toasts.show_inline(ui);
            let room = (ui.available_width() * 0.4).max(80.0);
            nerl_theme::text::fitted_label(ui, &host, font.clone(), col.text_faint, room);
            ui.add_space(8.0);
            ui.with_layout(egui::Layout::left_to_right(egui::Align::Center), |ui| {
                let w = ui.available_width();
                let lw = ui
                    .painter()
                    .layout_no_wrap(left.clone(), font.clone(), col.text_faint)
                    .size()
                    .x;
                nerl_theme::text::fitted_label(ui, &left, font.clone(), col.text_faint, w);
                let rest = (w - lw - 20.0).max(0.0);
                if rest > 60.0 {
                    ui.label(RichText::new("·").size(11.0).color(col.text_faint));
                    nerl_theme::text::fitted_label_tail(
                        ui,
                        &repo,
                        font.clone(),
                        col.text_faint,
                        rest * 0.5 - 8.0,
                    )
                    .on_hover_text(app.repo.display().to_string());
                    ui.label(RichText::new("·").size(11.0).color(col.text_faint));
                    let w = ui.available_width();
                    nerl_theme::text::fitted_label_tail(
                        ui,
                        &python,
                        font.clone(),
                        col.text_faint,
                        w,
                    )
                    .on_hover_text("Change in Doctor → Settings");
                }
            });
        });
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A-05: a sidebar step title stops before the glow of its status light
    /// (light 12 points from the edge, glow up to 2.6 x its 3.5-point radius).
    #[test]
    fn step_titles_keep_clear_of_the_status_light() {
        let glow_reach = 12.0 + 3.5 * 2.6;
        assert!(
            STEP_LED_ROOM >= glow_reach + 6.0,
            "STEP_LED_ROOM {STEP_LED_ROOM} < {}",
            glow_reach + 6.0
        );
    }
}
