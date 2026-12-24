//! "The main server host is busy": a remote run was refused because another
//! run holds the host (`controller.lock`, one run per host; `busy_error` in
//! `src_py/nerlWorldBridge/runhost.py` answers "busy: run X started at T from H").
//!
//! The failed run's error card on the Run page, and a dialog shown once when the
//! refusal arrives, offer the ways out: reattach to the running experiment, stop
//! it on the host (asks first, see `confirm_stop_on_host`), retry, and details.

use super::widgets::{c, ink};
use crate::app::{NerlWorldApp, Page};
use crate::bridge::protocol::BridgeError;
use crate::run::{Outcome, RunState};
use egui::{Color32, CornerRadius, Frame, Margin, RichText, Stroke, Ui};
use nerl_theme::{icons, palette, widgets::primary_button};
use std::path::PathBuf;

/// Width of the dialog's button column: the longest label on one line.
const BUTTON_COLUMN: f32 = 272.0;

/// The run holding the host, from the refusal.
#[derive(Clone, Debug, PartialEq)]
pub struct RemoteBusy {
    /// Run id of the run holding the host (`None` when the host did not say).
    pub run_id: Option<String>,
    pub started_at: String,
    /// The computer that started it.
    pub from: String,
    /// The main server host.
    pub host: String,
    /// The refusal as the bridge sent it (Details).
    pub error: BridgeError,
    /// Its run folder is in this workspace: NerlWorld can reattach to it.
    pub local: bool,
    /// Run folder of the refused run (the run the card belongs to).
    pub dir: PathBuf,
}

/// What the user picked.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BusyAction {
    Reattach,
    Stop,
    Retry,
    RemoteRuns,
}

/// `(run id, started at, from)` of a busy refusal; `None` for other errors.
pub fn parse(e: &BridgeError) -> Option<(Option<String>, String, String)> {
    let rest = e.message.trim().strip_prefix("busy: run ");
    if e.kind != "Busy" && rest.is_none() {
        return None;
    }
    let known = |s: &str| Some(s.trim().to_string()).filter(|s| !s.is_empty() && s != "?");
    let Some((id, rest)) = rest.and_then(|r| r.split_once(" started at ")) else {
        return Some((None, String::new(), String::new()));
    };
    let (started, from) = rest.rsplit_once(" from ").unwrap_or((rest, ""));
    Some((
        known(id),
        known(started).unwrap_or_default(),
        known(from).unwrap_or_default(),
    ))
}

impl RemoteBusy {
    pub fn from_error(
        e: &BridgeError,
        host: &str,
        dir: PathBuf,
        local: bool,
    ) -> Option<RemoteBusy> {
        let (run_id, started_at, from) = parse(e)?;
        Some(RemoteBusy {
            run_id,
            started_at,
            from,
            host: host.to_string(),
            error: e.clone(),
            local,
            dir,
        })
    }

    /// A sample for `--dialog remote-busy` (docs / screenshots).
    pub fn sample(host: &str) -> RemoteBusy {
        let e = BridgeError {
            kind: "Busy".into(),
            message: "busy: run run-20261224-101500 started at 2026-12-24T10:15:02 from lab-laptop".into(),
            hint: "Wait until it finished, reattach to it, or stop it: nerlnet bridge kill run-20261224-101500".into(),
            command: "run_spawn".into(),
            ..Default::default()
        };
        RemoteBusy::from_error(&e, host, PathBuf::new(), true).expect("a busy error")
    }

    /// "run-… (started 2026-12-24 10:15 from lab-laptop)".
    fn holder(&self) -> String {
        let mut s = match &self.run_id {
            Some(id) => format!("run {id}"),
            None => "another run".into(),
        };
        let started = self.started_at.replacen('T', " ", 1);
        match (started.is_empty(), self.from.is_empty()) {
            (false, false) => s.push_str(&format!(", started {started} from {}", self.from)),
            (false, true) => s.push_str(&format!(", started {started}")),
            (true, false) => s.push_str(&format!(", started from {}", self.from)),
            (true, true) => {}
        }
        s
    }

    pub fn summary(&self) -> String {
        format!(
            "{} is running another experiment: {}. A host runs one experiment at a time.",
            self.host,
            self.holder()
        )
    }

    /// The actions with their label, explanation and whether they can be used now.
    fn options(&self, acting: bool) -> [(BusyAction, String, String, bool); 3] {
        let reattach_tip = if self.run_id.is_none() {
            "The host did not say which run holds it: open Runs › Remote runs to see its runs."
                .to_string()
        } else if self.local {
            "Follow it live here; its results come into this workspace.".to_string()
        } else {
            format!(
                "It was started from {}: follow it there. Runs › Remote runs fetches its results once it finished.",
                if self.from.is_empty() { "another computer" } else { &self.from }
            )
        };
        [
            (
                BusyAction::Reattach,
                "Reattach to the running experiment".into(),
                reattach_tip,
                self.local && self.run_id.is_some(),
            ),
            (
                BusyAction::Stop,
                "Stop the run on the host…".into(),
                if acting {
                    "Working on the host…".into()
                } else {
                    "End that experiment (asks first), then retry yours.".into()
                },
                self.run_id.is_some() && !acting,
            ),
            (
                BusyAction::Retry,
                "Retry".into(),
                "Start your run again, for example after the other one finished.".into(),
                true,
            ),
        ]
    }
}

fn action_button(ui: &mut Ui, primary: bool, action: BusyAction, label: &str) -> egui::Response {
    if primary {
        primary_button(ui, label)
    } else if action == BusyAction::Stop {
        ui.button(RichText::new(label).color(ink(ui, palette::ERROR)))
    } else {
        ui.button(label)
    }
}

/// The primary action: reattach when possible, retry otherwise.
fn primary(b: &RemoteBusy) -> BusyAction {
    if b.local && b.run_id.is_some() {
        BusyAction::Reattach
    } else {
        BusyAction::Retry
    }
}

fn details(ui: &mut Ui, b: &RemoteBusy, action: &mut Option<BusyAction>) {
    let col = c(ui);
    egui::CollapsingHeader::new(RichText::new("Details").color(col.text_weak))
        .id_salt(("busy-details", &b.dir))
        .show(ui, |ui| {
            let mut text = format!("{}: {}", b.error.kind, b.error.message);
            if !b.error.command.is_empty() {
                text.push_str(&format!("\ncommand: {}", b.error.command));
            }
            if !b.error.hint.is_empty() {
                text.push_str(&format!("\n{}", b.error.hint));
            }
            ui.label(RichText::new(&text).monospace().size(11.5).color(col.text));
            ui.horizontal(|ui| {
                if ui.small_button("Copy").clicked() {
                    ui.ctx().copy_text(text.clone());
                }
                if ui
                    .small_button(format!("Runs › Remote runs {}", icons::CARET_RIGHT))
                    .on_hover_text("Every run of the host: reattach, fetch results, stop")
                    .clicked()
                {
                    *action = Some(BusyAction::RemoteRuns);
                }
            });
        });
}

/// The failed run's error card (Run page), with the action buttons.
pub fn card(ui: &mut Ui, b: &RemoteBusy, acting: bool) -> Option<BusyAction> {
    let col = c(ui);
    let mut action = None;
    Frame::new()
        .fill(palette::WARNING.gamma_multiply(0.10))
        .stroke(Stroke::new(1.0, palette::WARNING.gamma_multiply(0.6)))
        .corner_radius(CornerRadius::same(10))
        .inner_margin(Margin::same(12))
        .show(ui, |ui| {
            ui.set_width(ui.available_width());
            ui.horizontal(|ui| {
                ui.label(
                    RichText::new(icons::HOURGLASS_MEDIUM)
                        .size(16.0)
                        .color(ink(ui, palette::WARNING)),
                );
                ui.label(
                    RichText::new("The main server host is busy")
                        .strong()
                        .color(col.text),
                );
            });
            ui.add(egui::Label::new(RichText::new(b.summary()).color(col.text)).wrap());
            ui.add_space(6.0);
            ui.horizontal_wrapped(|ui| {
                for (a, label, tip, enabled) in b.options(acting) {
                    let r = ui
                        .add_enabled_ui(enabled, |ui| action_button(ui, a == primary(b), a, &label))
                        .inner;
                    let r = if enabled {
                        r.on_hover_text(tip)
                    } else {
                        r.on_disabled_hover_text(tip)
                    };
                    if r.clicked() {
                        action = Some(a);
                    }
                }
                if acting {
                    ui.add(egui::Spinner::new());
                }
            });
            details(ui, b, &mut action);
        });
    action
}

/// The dialog shown once when the refusal arrives.
pub fn dialog(ctx: &egui::Context, b: &RemoteBusy, acting: bool) -> (Option<BusyAction>, bool) {
    let col = nerl_theme::colors(nerl_theme::ThemeMode::of(ctx));
    let mut action = None;
    let mut close = false;
    let r = egui::Modal::new(egui::Id::unique("nw-remote-busy"))
        .backdrop_color(Color32::from_black_alpha(150))
        .show(ctx, |ui| {
            ui.set_width(540.0);
            ui.horizontal(|ui| {
                ui.label(
                    RichText::new(icons::HOURGLASS_MEDIUM)
                        .size(18.0)
                        .color(ink(ui, palette::WARNING)),
                );
                ui.label(
                    RichText::new("The main server host is busy")
                        .size(17.0)
                        .strong()
                        .color(col.text),
                );
            });
            ui.add_space(6.0);
            ui.add(egui::Label::new(RichText::new(b.summary()).color(col.text_weak)).wrap());
            ui.add_space(12.0);
            for (a, label, tip, enabled) in b.options(acting) {
                ui.horizontal_top(|ui| {
                    ui.allocate_ui_with_layout(
                        egui::vec2(BUTTON_COLUMN, 0.0),
                        egui::Layout::top_down(egui::Align::Min),
                        |ui| {
                            ui.set_width(BUTTON_COLUMN);
                            let r = ui
                                .add_enabled_ui(enabled, |ui| {
                                    action_button(ui, a == primary(b), a, &label)
                                })
                                .inner;
                            if r.clicked() {
                                action = Some(a);
                            }
                        },
                    );
                    ui.add(
                        egui::Label::new(RichText::new(tip).size(12.0).color(if enabled {
                            col.text_weak
                        } else {
                            col.text_faint
                        }))
                        .wrap(),
                    );
                });
                ui.add_space(6.0);
            }
            details(ui, b, &mut action);
            ui.add_space(8.0);
            ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                if ui
                    .button("Close")
                    .on_hover_text("The actions stay on the Run page (Esc)")
                    .clicked()
                {
                    close = true;
                }
            });
        });
    if r.should_close() {
        close = true;
    }
    (action, close || action.is_some())
}

/// Do what the user picked.
pub fn apply(app: &mut NerlWorldApp, b: &RemoteBusy, action: BusyAction) {
    app.ui.remote_busy_dialog = false;
    match action {
        BusyAction::Reattach => {
            if let Some(id) = &b.run_id {
                app.reattach_remote(id);
            }
        }
        BusyAction::Stop => {
            if let Some(id) = &b.run_id {
                app.ui.confirm_stop_on_host = Some(id.clone());
            }
        }
        BusyAction::Retry => {
            app.run_now();
        }
        BusyAction::RemoteRuns => {
            app.page = Page::Runs;
            app.check_remote_runs();
        }
    }
}

/// Follow the current run: a refused remote run opens the dialog once.
fn sync(app: &mut NerlWorldApp) {
    let found = app.runs.run.as_ref().and_then(|r| {
        if r.state != RunState::Finished(Outcome::Failed) {
            return None;
        }
        let e = r.errors.iter().find(|e| parse(e).is_some())?;
        let host = r
            .remote
            .as_ref()
            .map(|x| x.label.clone())
            .unwrap_or_default();
        Some((e.clone(), host, r.prepared.dir.clone()))
    });
    match found {
        Some((e, host, dir)) => {
            if app.ui.remote_busy.as_ref().is_some_and(|b| b.dir == dir) {
                return;
            }
            let id = parse(&e).and_then(|p| p.0);
            let local = id.as_ref().is_some_and(|id| {
                app.local_remote_records()
                    .iter()
                    .any(|(_, r)| &r.run_id == id)
            });
            let host = if host.is_empty() {
                "The main server host".to_string()
            } else {
                host
            };
            app.ui.remote_busy = RemoteBusy::from_error(&e, &host, dir, local);
            app.ui.remote_busy_dialog = true;
        }
        None => {
            // a newer run replaced the refused one (the sample of --dialog has no run)
            if app.runs.run.as_ref().is_some_and(|r| {
                app.ui
                    .remote_busy
                    .as_ref()
                    .is_some_and(|b| b.dir != r.prepared.dir)
            }) {
                app.ui.remote_busy = None;
                app.ui.remote_busy_dialog = false;
            }
        }
    }
}

/// The dialog (once per refused run); called every frame by the shell.
pub fn show(app: &mut NerlWorldApp, ctx: &egui::Context) {
    sync(app);
    if !app.ui.remote_busy_dialog || app.ui.confirm_stop_on_host.is_some() {
        return;
    }
    let Some(b) = app.ui.remote_busy.clone() else {
        return;
    };
    let (action, close) = dialog(ctx, &b, app.remote_action_running());
    if close {
        app.ui.remote_busy_dialog = false;
    }
    if let Some(a) = action {
        apply(app, &b, a);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn busy(message: &str) -> BridgeError {
        BridgeError {
            kind: "Busy".into(),
            message: message.into(),
            hint: "Wait until it finished, reattach to it, or stop it: nerlnet bridge kill r-one"
                .into(),
            ..Default::default()
        }
    }

    #[test]
    fn busy_refusals_are_recognised() {
        let e = busy("busy: run r-one started at 2026-12-24T10:15:02 from lab-laptop");
        assert_eq!(
            parse(&e),
            Some((
                Some("r-one".into()),
                "2026-12-24T10:15:02".into(),
                "lab-laptop".into()
            ))
        );
        // the host knew nothing about the holder (no controller.json)
        assert_eq!(
            parse(&busy("busy: run ? started at ? from ?")),
            Some((None, String::new(), String::new()))
        );
        // the kind alone
        assert_eq!(
            parse(&busy("another message")),
            Some((None, String::new(), String::new()))
        );
        // the message alone (an older bridge with another kind)
        let mut other = busy("busy: run r-2 started at t from h");
        other.kind = "StagingError".into();
        assert_eq!(parse(&other).unwrap().0.as_deref(), Some("r-2"));
        // other errors
        let plain = BridgeError {
            kind: "StageError".into(),
            message: "disk full".into(),
            ..Default::default()
        };
        assert_eq!(parse(&plain), None);
        let b = RemoteBusy::from_error(&e, "gpu-box", PathBuf::from("/r"), true).unwrap();
        assert_eq!(
            b.summary(),
            "gpu-box is running another experiment: run r-one, started 2026-12-24 10:15:02 from lab-laptop. A host runs one experiment at a time."
        );
    }

    /// Reattach only for a run of this workspace; Stop needs the run id and no
    /// other host action in progress; Retry always.
    #[test]
    fn actions_follow_what_is_known() {
        let e = busy("busy: run r-one started at t from lab-laptop");
        let local = RemoteBusy::from_error(&e, "h", PathBuf::new(), true).unwrap();
        let enabled = |b: &RemoteBusy, acting: bool| b.options(acting).map(|o| o.3);
        assert_eq!(enabled(&local, false), [true, true, true]);
        assert_eq!(enabled(&local, true), [true, false, true]);
        assert_eq!(primary(&local), BusyAction::Reattach);
        let elsewhere = RemoteBusy {
            local: false,
            ..local.clone()
        };
        assert_eq!(enabled(&elsewhere, false), [false, true, true]);
        assert!(elsewhere.options(false)[0].2.contains("lab-laptop"));
        assert_eq!(primary(&elsewhere), BusyAction::Retry);
        let unknown = RemoteBusy {
            run_id: None,
            ..local
        };
        assert_eq!(enabled(&unknown, false), [false, false, true]);
    }

    /// Click the centre of the widget labelled `label` in the card (found through
    /// the accessibility tree) and return the action of that frame.
    fn click_in_card(b: &RemoteBusy, acting: bool, dark: bool, label: &str) -> Option<BusyAction> {
        let ctx = egui::Context::default();
        nerl_theme::install(&ctx);
        nerl_theme::apply(
            &ctx,
            if dark {
                nerl_theme::ThemeMode::Dark
            } else {
                nerl_theme::ThemeMode::Light
            },
        );
        ctx.enable_accesskit();
        let screen = Some(egui::Rect::from_min_size(
            egui::Pos2::ZERO,
            egui::vec2(1100.0, 700.0),
        ));
        let frame = |events: Vec<egui::Event>| {
            let mut got = None;
            let mut out = ctx.run_ui(
                egui::RawInput {
                    screen_rect: screen,
                    events,
                    ..Default::default()
                },
                |ui| {
                    got = card(ui, b, acting);
                },
            );
            out.textures_delta.clear();
            (got, out)
        };
        frame(Vec::new());
        let (_, out) = frame(Vec::new());
        let update = out
            .platform_output
            .accesskit_update
            .expect("accesskit tree");
        let node = update
            .nodes
            .iter()
            .find(|(_, n)| {
                n.label().is_some_and(|l| l == label) || n.value().is_some_and(|v| v == label)
            })
            .map(|(_, n)| n.clone())
            .unwrap_or_else(|| panic!("no widget labelled {label:?}"));
        let r = node.bounds().expect("bounds");
        let p = egui::pos2(((r.x0 + r.x1) / 2.0) as f32, ((r.y0 + r.y1) / 2.0) as f32);
        frame(vec![egui::Event::PointerMoved(p)]);
        let button = |pressed| egui::Event::PointerButton {
            pos: p,
            button: egui::PointerButton::Primary,
            pressed,
            modifiers: Default::default(),
        };
        let (a, _) = frame(vec![button(true)]);
        let (b2, _) = frame(vec![button(false)]);
        a.or(b2)
    }

    #[test]
    fn card_buttons_do_what_they_say() {
        let e = busy("busy: run r-one started at 2026-12-24T10:15:02 from lab-laptop");
        let local = RemoteBusy::from_error(&e, "gpu-box", PathBuf::from("/r"), true).unwrap();
        for dark in [true, false] {
            assert_eq!(
                click_in_card(&local, false, dark, "Reattach to the running experiment"),
                Some(BusyAction::Reattach)
            );
            assert_eq!(
                click_in_card(&local, false, dark, "Stop the run on the host…"),
                Some(BusyAction::Stop)
            );
            assert_eq!(
                click_in_card(&local, false, dark, "Retry"),
                Some(BusyAction::Retry)
            );
            // disabled while the host is busy with another action, or for a run started elsewhere
            assert_eq!(
                click_in_card(&local, true, dark, "Stop the run on the host…"),
                None
            );
            let elsewhere = RemoteBusy {
                local: false,
                ..local.clone()
            };
            assert_eq!(
                click_in_card(
                    &elsewhere,
                    false,
                    dark,
                    "Reattach to the running experiment"
                ),
                None
            );
        }
    }

    #[test]
    fn dialog_stays_open_until_answered() {
        let b = RemoteBusy::sample("gpu-box");
        for dark in [true, false] {
            let (action, close) =
                nerl_theme::text::headless_frames(dark, egui::vec2(1440.0, 900.0), 3, |ui| {
                    dialog(ui.ctx(), &b, false)
                });
            assert_eq!((action, close), (None, false));
        }
    }
}
