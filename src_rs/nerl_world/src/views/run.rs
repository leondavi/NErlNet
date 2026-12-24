//! Run page: a mission-control dashboard of the current run — readiness
//! checklist, HUD tiles and gauges, the step timeline, a live cluster map,
//! errors with suggested fixes and the console.

use super::hud::{self, NodeState, AMBER, CRIMSON, CYAN, VIOLET};
use super::widgets::{c, error_card, fmt_duration, fmt_opt, note, pill};
use crate::app::{NerlWorldApp, Page};
use crate::config::precision::human_bytes;
use crate::run::controller::ActiveRun;
use crate::run::entities::{EntityState, Role};
use crate::run::timeline::StepStatus;
use crate::run::{Outcome, RunState};
use egui::{Pos2, Rect, RichText, Ui, Vec2};
use nerl_theme::palette;
use nerl_theme::widgets::{card, page_header, primary_button};

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    controls(app, ui);
    ui.add_space(6.0);
    if app.runs.run.is_none() {
        readiness(app, ui, false);
        return;
    }
    egui::ScrollArea::vertical()
        .auto_shrink([false, false])
        .show(ui, |ui| {
            dashboard(app, ui);
        });
}

fn controls(app: &mut NerlWorldApp, ui: &mut Ui) {
    let busy = app.runs.is_busy();
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
            page_header(
                ui,
                "Run",
                "Send configs → ship data → run every phase → collect statistics, with live status",
            );
        },
        |ui| {
            if busy {
                let cancelling = app.runs.run.as_ref().is_some_and(ActiveRun::is_cancelling);
                let detached_run = app
                    .runs
                    .run
                    .as_ref()
                    .and_then(|r| r.remote.as_ref())
                    .is_some_and(|r| r.detached_mode && r.attach.spawned);
                let label = if app.sweep.is_some() {
                    format!("{} Stop sweep", nerl_theme::icons::STOP)
                } else if detached_run {
                    format!("{} Stop on host", nerl_theme::icons::STOP)
                } else {
                    format!("{} Cancel", nerl_theme::icons::STOP)
                };
                if detached_run {
                    let state = app.runs.run.as_ref().map(|r| r.state.clone());
                    let attached = app
                        .runs
                        .run
                        .as_ref()
                        .and_then(|r| r.remote.as_ref())
                        .is_some_and(|r| r.attach.attached);
                    if matches!(state, Some(RunState::Detached | RunState::Disconnected)) {
                        if primary_button(ui, "Reattach").clicked() {
                            app.runs.reattach_now();
                        }
                    } else if attached
                        && ui
                            .button("Detach")
                            .on_hover_text("Let go of the run: it continues on the host (reattach here or from Runs › Remote runs)")
                            .clicked()
                    {
                        if let Err(e) = app.runs.detach() {
                            app.toasts.warn(e);
                        }
                    }
                }
                if ui
                    .add_enabled(
                        !cancelling,
                        egui::Button::new(RichText::new(label).color(palette::ERROR)),
                    )
                    .on_hover_text(if detached_run {
                        "End the experiment on the host (asks first)"
                    } else {
                        "Stop the run; what ran so far stays in its run folder"
                    })
                    .clicked()
                {
                    if app.sweep.is_some() {
                        app.cancel_sweep();
                    } else if detached_run {
                        app.ui.confirm_stop_on_host = Some(String::new());
                    } else {
                        app.runs.cancel();
                    }
                }
                let paused = app
                    .runs
                    .run
                    .as_ref()
                    .is_some_and(|r| r.state == RunState::Paused);
                if paused {
                    if ui
                        .button("Finish & export")
                        .on_hover_text("Skip the remaining phases and export what ran")
                        .clicked()
                    {
                        app.runs.finish_now();
                    }
                    let has_next = app.runs.run.as_ref().is_some_and(|r| r.has_next_phase);
                    if has_next
                        && primary_button(
                            ui,
                            &format!("{} Run next phase", nerl_theme::icons::SKIP_FORWARD),
                        )
                        .clicked()
                    {
                        app.runs.next_phase();
                    }
                }
            } else if app.launching_for_run.is_some() {
                if ui
                    .button("Cancel")
                    .on_hover_text("Do not start the run; Nerlnet keeps starting on the devices")
                    .clicked()
                {
                    app.cancel_launch_for_run();
                }
                ui.label(RichText::new("Starting Nerlnet – the run begins when it listens").color(c(ui).text_weak));
                ui.add(egui::Spinner::new());
            } else {
                let ready = app.configs.is_complete();
                let start_first = !app.controller().is_remote() && app.managed_devices_down() > 0;
                let (label, tip) = if start_first {
                    (
                        format!("{}  Start Nerlnet & run", nerl_theme::icons::PLAY),
                        "Nerlnet does not listen on every device yet: NerlWorld starts it, then runs the experiment (⌘↩)",
                    )
                } else {
                    (
                        format!("{}  Run experiment", nerl_theme::icons::PLAY),
                        "Prepare a run folder and start the experiment (⌘↩)",
                    )
                };
                ui.add_enabled_ui(ready, |ui| {
                    if primary_button(ui, &label).on_hover_text(tip).clicked() {
                        app.run_now();
                    }
                });
                if let Some(run) = &app.runs.run {
                    let dir = run.prepared.dir.clone();
                    if ui.button("Open run folder").clicked() {
                        super::widgets::open_in_os(&dir);
                    }
                    if run.state.is_finished() && ui.button("Show results →").clicked() {
                        app.results.selected = Some(dir);
                        app.results.record = None;
                        app.page = Page::Results;
                    }
                }
            }
        },
    );
    if let Some(ws) = &mut app.workspace {
        let mut changed = false;
        egui::CollapsingHeader::new("Run options")
            .id_salt("run_opts")
            .show(ui, |ui| {
                ui.horizontal_wrapped(|ui| {
                    changed |= ui
                        .checkbox(
                            &mut ws.file.run.step_mode,
                            "Step mode (pause after each phase)",
                        )
                        .changed();
                    changed |= ui
                        .checkbox(&mut ws.file.run.preflight, "Check devices before starting")
                        .changed();
                    changed |= ui
                        .checkbox(
                            &mut ws.file.run.end_session_after_run,
                            "End the session after each run",
                        )
                        .on_hover_text("After the last phase the devices end the session and wait for the next run – sweeps and repeated runs need no daemon restart (Nerlnet 1.7.2)")
                        .changed();
                    changed |= ui
                        .checkbox(
                            &mut ws.file.run.restart_between_variants,
                            "Restart managed devices when needed between sweep runs",
                        )
                        .on_hover_text("Recovery: after a failed or cancelled run, or when the devices do not support sessions, managed devices restart before the next variant")
                        .changed();
                });
                ui.horizontal(|ui| {
                    ui.label("Config delivery timeout (s)");
                    changed |= ui
                        .add(
                            egui::DragValue::new(&mut ws.file.run.send_jsons_timeout_s)
                                .range(5..=3600),
                        )
                        .changed();
                    ui.label("Phase timeout (s, 0 = none)");
                    changed |= ui
                        .add(
                            egui::DragValue::new(&mut ws.file.run.phase_timeout_s).range(0..=86400),
                        )
                        .changed();
                });
            });
        if changed {
            app.save_workspace();
        }
    }
}

/// The ready-to-run checklist (end of Prepare, and on Run before the first run).
/// In the Doctor step the primary action leads to Execution.
pub fn readiness(app: &mut NerlWorldApp, ui: &mut Ui, in_doctor: bool) {
    let col = c(ui);
    let errors = app.error_count();
    let devices = app.cluster.devices.len();
    let ready = app.cluster.devices.iter().filter(|d| d.is_ready()).count();
    let doctor_fail = app
        .doctor_checks
        .iter()
        .filter(|c| c.status == crate::doctor::CheckStatus::Fail)
        .count();
    let remote = app.controller().is_remote();
    let checking_env = app.doctor_running();
    let can_start = !remote && app.managed_devices_down() > 0 && app.launching_for_run.is_none();
    let mut go: Option<Page> = None;
    let mut start = false;
    let mut show_problems = false;
    card(ui, Some("Ready to run?"), |ui| {
        // one row: status icon, text and, when not ok, the way to fix it
        let mut item = |ui: &mut Ui, ok: bool, warn: bool, text: String, page: Option<Page>| {
            ui.horizontal(|ui| {
                let (sym, color) = if ok {
                    (nerl_theme::icons::CHECK_CIRCLE, palette::SUCCESS)
                } else if warn {
                    (nerl_theme::icons::WARNING_CIRCLE, palette::WARNING)
                } else {
                    (nerl_theme::icons::X_CIRCLE, palette::ERROR)
                };
                ui.label(RichText::new(sym).color(color).strong());
                ui.label(RichText::new(text).color(col.text));
                let Some(p) = page.filter(|_| !ok) else {
                    return;
                };
                if p == Page::Doctor && in_doctor {
                    if ui
                        .small_button("Show them ↓")
                        .on_hover_text("Show only the checks that need attention")
                        .clicked()
                    {
                        show_problems = true;
                    }
                } else if ui.small_button(format!("{} →", p.title())).clicked() {
                    go = Some(p);
                }
            });
        };
        item(
            ui,
            app.workspace.is_some(),
            false,
            "Workspace open".into(),
            Some(Page::Home),
        );
        item(
            ui,
            app.configs.is_complete(),
            false,
            "DC, connection map and experiment flow loaded".into(),
            Some(Page::Setup),
        );
        item(
            ui,
            errors == 0,
            false,
            if errors == 0 {
                "No validation errors".into()
            } else {
                nerl_theme::text::plural(errors, "validation error")
            },
            Some(Page::Setup),
        );
        let listening = devices > 0 && ready == devices;
        item(
            ui,
            listening,
            true,
            if remote {
                format!(
                    "Nerlnet listening on {ready}/{} (the main server host checks again at run time)",
                    nerl_theme::text::plural(devices, "device")
                )
            } else {
                format!(
                    "Nerlnet listening on {ready}/{}",
                    nerl_theme::text::plural(devices, "device")
                )
            },
            Some(Page::Cluster),
        );
        if !listening && can_start {
            ui.horizontal(|ui| {
                ui.add_space(22.0);
                if ui
                    .button(format!("{} Start Nerlnet now", nerl_theme::icons::ROCKET_LAUNCH))
                    .on_hover_text("Start Nerlnet on the devices NerlWorld manages (this machine or SSH); Run experiment also does it for you")
                    .clicked()
                {
                    start = true;
                }
                ui.label(RichText::new("or just press Run: NerlWorld starts it first").size(11.5).color(col.text_weak));
            });
        }
        item(
            ui,
            doctor_fail == 0 && !checking_env,
            true,
            if checking_env {
                "Checking the environment…".into()
            } else if doctor_fail == 0 {
                "Environment checks pass".into()
            } else {
                nerl_theme::text::plural(doctor_fail, "environment problem")
            },
            Some(Page::Doctor),
        );
        ui.add_space(8.0);
        let v = app.base_variant();
        ui.label(RichText::new(format!("Variant: {}", v.label)).color(col.text_weak));
        ui.add_space(4.0);
        ui.horizontal(|ui| {
            if in_doctor {
                let next = if devices > 0 && ready == devices {
                    Page::Run
                } else {
                    Page::Cluster
                };
                if primary_button(
                    ui,
                    &format!("Go to Execution {}", nerl_theme::icons::CARET_RIGHT),
                )
                .on_hover_text(format!("Continue with {}", next.title()))
                .clicked()
                {
                    app.page = next;
                }
            }
            // on the Run step the page header already has the Run button
            if in_doctor {
                ui.add_enabled_ui(app.configs.is_complete(), |ui| {
                    let label = format!("{}  Run experiment", nerl_theme::icons::PLAY);
                    if ui
                        .button(label)
                        .on_hover_text("Starts Nerlnet on the devices first when needed (⌘↩)")
                        .clicked()
                    {
                        app.run_now();
                    }
                });
            }
        });
    });
    if let Some(p) = go {
        app.page = p;
    }
    if start {
        app.start_nerlnet();
    }
    if show_problems {
        app.ui.doctor_filter_problems = true;
    }
    if in_doctor {
        return;
    }
    ui.add_space(10.0);
    note(
        ui,
        palette::INFO,
        "A run never modifies your files: NerlWorld writes a copy of the three JSON files (with the selected variant) into a new folder under results/, \
         drives the Python ApiServer through its bridge exactly like the notebooks, and stores results, figures, the console log and a reproducibility manifest next to them.",
    );
}

fn dashboard(app: &mut NerlWorldApp, ui: &mut Ui) {
    let reduce = app.settings.reduce_motion;
    let fusers = super::widgets::fusers(app);
    let t = hud::clock(ui);
    let edges = app
        .configs
        .conn
        .as_ref()
        .map(|c| c.value.edges())
        .unwrap_or_default();
    let mut go_cluster = false;
    let mut continue_anyway = false;
    let mut abort = false;
    let mut start_continue = false;
    let mut busy_action = None;
    let waiting_launch = app.launching_for_run.is_some();
    {
        let Some(run) = &app.runs.run else { return };
        let col = c(ui);

        // Banner: state + variant.
        ui.horizontal(|ui| {
            let (color, text) = match &run.state {
                RunState::Finished(Outcome::Completed) => (palette::SUCCESS, "Completed"),
                RunState::Finished(Outcome::Failed) => (palette::ERROR, "Failed"),
                RunState::Finished(Outcome::Cancelled) => (palette::WARNING, "Cancelled"),
                s => (CRIMSON, s.label()),
            };
            super::widgets::status_dot(ui, color, !run.state.is_finished() && !reduce);
            ui.label(RichText::new(text).size(18.0).strong().color(col.text));
            pill(ui, &run.prepared.variant.label, VIOLET);
            ui.label(RichText::new(&run.prepared.experiment_name).color(col.text_weak));
            if let Some(sw) = &app.sweep {
                pill(
                    ui,
                    &format!("sweep {}/{}", sw.next, sw.variants.len()),
                    CYAN,
                );
            }
        });
        ui.add_space(6.0);
        if let Some(r) = &run.remote {
            ui.horizontal(|ui| {
                pill(ui, &format!("main server on {}", r.label), CYAN)
                    .on_hover_text("The bridge and the ApiServer run on this SSH host; the results come back into this workspace");
                if run.state == RunState::Staging {
                    let total = r.progress.total.load(std::sync::atomic::Ordering::Relaxed);
                    let done = r.progress.done.load(std::sync::atomic::Ordering::Relaxed);
                    let text = if total == 0 {
                        "hashing the inputs…".to_string()
                    } else {
                        format!("{} / {}", human_bytes(done as f64), human_bytes(total as f64))
                    };
                    ui.add(
                        egui::ProgressBar::new(if total == 0 { 0.0 } else { r.progress.fraction() })
                            .desired_width(280.0)
                            .text(text),
                    );
                } else if r.is_busy() {
                    ui.add(egui::Spinner::new());
                }
                if !r.workdir.is_empty() {
                    ui.label(RichText::new(&r.workdir).size(11.5).color(col.text_faint))
                        .on_hover_text("The run's work directory on the host");
                }
            });
            if run.state == RunState::Disconnected {
                let next = r
                    .attach
                    .next_attempt
                    .map(|t| {
                        t.saturating_duration_since(std::time::Instant::now())
                            .as_secs()
                    })
                    .unwrap_or(0);
                let text = if r.attach.gave_up {
                    format!("Connection to {} lost for 30 minutes. The run may still go on there: press Reattach to follow it again, or Stop on host to end it.", r.label)
                } else {
                    format!(
                        "Connection to {} lost. The experiment continues there and nothing is lost; NerlWorld reconnects by itself (attempt {}, next in {next} s).",
                        r.label, r.attach.attempt
                    )
                };
                ui.add_space(4.0);
                note(ui, palette::WARNING, &text);
            } else if run.state == RunState::Detached {
                ui.add_space(4.0);
                note(
                    ui,
                    palette::INFO,
                    &format!(
                        "Detached: the run continues on {} without NerlWorld. Press Reattach to follow it again (also from Runs › Remote runs); the results come back when you reattach.",
                        r.label
                    ),
                );
            }
            ui.add_space(6.0);
        }

        if let RunState::PreflightFailed(list) = &run.state {
            error_card(
                ui,
                "Some devices do not answer on the Nerlnet init port (8484)",
                &list.join(", "),
                "Nerlnet is not running there yet. NerlWorld can start it on the devices it manages and then go on with this run.",
                None,
            );
            ui.horizontal(|ui| {
                if waiting_launch {
                    ui.add(egui::Spinner::new());
                    ui.label(
                        RichText::new("Starting Nerlnet – the run goes on when it listens")
                            .color(col.text_weak),
                    );
                } else {
                    start_continue = primary_button(
                        ui,
                        &format!(
                            "{} Start Nerlnet and continue",
                            nerl_theme::icons::ROCKET_LAUNCH
                        ),
                    )
                    .clicked();
                }
                go_cluster = ui.button("Open Cluster").clicked();
                continue_anyway = ui
                    .button("Run anyway")
                    .on_hover_text("Go on without waiting: use it when Nerlnet is coming up there")
                    .clicked();
                abort = ui.button("Abort").clicked();
            });
            ui.add_space(6.0);
        }
        for (i, e) in run.errors.iter().enumerate() {
            let mut title = if e.command.is_empty() {
                e.kind.clone()
            } else {
                format!("{} during “{}”", e.kind, e.command)
            };
            if !e.reason.is_empty() {
                title.push_str(&format!(" · waiting for {}", e.reason));
            }
            if !e.timeout.is_empty() {
                title.push_str(&format!(" · timeout {}s", e.timeout));
            }
            match app
                .ui
                .remote_busy
                .as_ref()
                .filter(|b| b.dir == run.prepared.dir && super::remote_busy::parse(e).is_some())
            {
                Some(b) => {
                    let acting = app.remote_action_running();
                    if let Some(a) = ui
                        .push_id(i, |ui| super::remote_busy::card(ui, b, acting))
                        .inner
                    {
                        busy_action = Some((b.clone(), a));
                    }
                }
                None => {
                    ui.push_id(i, |ui| {
                        error_card(ui, &title, &e.message, &e.hint, Some(&e.traceback))
                    });
                }
            }
            ui.add_space(4.0);
        }

        hud_row(ui, run, t);
        ui.add_space(8.0);
        let strip: Vec<(String, u8)> = run
            .timeline
            .steps
            .iter()
            .map(|s| {
                let phase = s
                    .phase
                    .and_then(|p| run.timeline.phases.get(p))
                    .map(|p| format!("{} · ", p.name))
                    .unwrap_or_default();
                let st = match s.status {
                    StepStatus::Pending => 0,
                    StepStatus::Running => 1,
                    StepStatus::Done => 2,
                    StepStatus::Failed => 3,
                    StepStatus::Skipped => 4,
                };
                (format!("{phase}{}", s.title), st)
            })
            .collect();
        hud::step_strip(ui, &strip);
        ui.add_space(8.0);

        let map = |ui: &mut Ui| {
            hud::glass(ui).show(ui, |ui| {
                hud::hud_title(ui, "Cluster map", CYAN);
                cluster_map(ui, run, &edges, t, &fusers);
            });
        };
        let steps = |ui: &mut Ui| {
            hud::glass(ui).show(ui, |ui| {
                hud::hud_title(ui, "Timeline", CRIMSON);
                timeline(ui, run);
            });
        };
        // side by side only when half the width still gives the map's four
        // columns room for their capsules; stacked otherwise
        if ui.available_width() >= hud::MAP_SIDE_BY_SIDE_W {
            ui.columns(2, |cols| {
                map(&mut cols[0]);
                steps(&mut cols[1]);
            });
        } else {
            map(ui);
            ui.add_space(8.0);
            steps(ui);
        }
        ui.add_space(8.0);
        if let Some(train) = run
            .record
            .phases
            .iter()
            .rev()
            .find(|p| p.is_training() && !p.loss.is_empty())
        {
            hud::glass(ui).show(ui, |ui| {
                hud::hud_title(ui, &format!("Training loss · {}", train.name), AMBER);
                super::charts::loss_plot(
                    ui,
                    "run_loss",
                    train,
                    &super::charts::LossOptions::default(),
                    220.0,
                );
            });
            ui.add_space(8.0);
        }
    }
    if go_cluster {
        app.page = Page::Cluster;
    }
    if start_continue {
        app.start_nerlnet_and_continue();
    }
    if continue_anyway {
        app.launching_for_run = None;
        app.runs.continue_anyway();
    }
    if abort {
        app.launching_for_run = None;
        app.runs.cancel();
    }
    if let Some((b, a)) = busy_action {
        super::remote_busy::apply(app, &b, a);
    }
    let Some(run) = &app.runs.run else { return };
    card(ui, Some("Console"), |ui| {
        super::console::show(
            ui,
            "run_console",
            &run.console,
            &mut app.ui.run_console_filter,
            &mut app.ui.run_console_errors_only,
            260.0,
        );
    });
}

/// HUD tiles + gauges.
fn hud_row(ui: &mut Ui, run: &ActiveRun, _t: f32) {
    let phase_txt = run
        .current_phase
        .as_ref()
        .map(|(i, n, _, _)| format!("{}/{}", i + 1, n))
        .unwrap_or_else(|| "—".into());
    let step = run
        .timeline
        .current()
        .map(|s| s.title.clone())
        .unwrap_or_else(|| run.state.label().to_string());
    let train = run.record.phases.iter().rev().find(|p| p.is_training());
    let pred = run.record.phases.iter().rev().find(|p| p.is_prediction());
    let loss_curve: Vec<f64> = train
        .map(|p| super::charts::mean_curve(p).into_iter().flatten().collect())
        .unwrap_or_default();
    let bytes = run
        .record
        .phases
        .iter()
        .filter_map(|p| p.measured_bytes())
        .sum::<f64>();
    let (bytes_txt, bytes_unit) = if bytes > 0.0 {
        split_unit(&human_bytes(bytes))
    } else {
        let (v, u) = split_unit(&human_bytes(
            run.prepared.manifest.precision.wire_bytes_estimate,
        ));
        (v, format!("{u} est."))
    };
    ui.horizontal_wrapped(|ui| {
        hud::hud_tile(
            ui,
            "Elapsed",
            &fmt_duration(run.elapsed()),
            "",
            CRIMSON,
            &[],
        );
        hud::hud_tile(ui, "Phase", &phase_txt, "", CRIMSON, &[]);
        hud::hud_tile(
            ui,
            "Active entities",
            &run.entities.count_active().to_string(),
            &format!("/ {}", run.entities.rows.len()),
            CYAN,
            &[],
        );
        hud::hud_tile(
            ui,
            "Mean loss",
            &fmt_opt(train.and_then(|p| p.final_loss_mean()), 4),
            "",
            AMBER,
            &loss_curve,
        );
        hud::hud_tile(
            ui,
            "Accuracy",
            &fmt_opt(pred.and_then(|p| p.accuracy()), 3),
            "",
            palette::SUCCESS,
            &[],
        );
        hud::hud_tile(ui, "Wire volume", &bytes_txt, &bytes_unit, CYAN, &[]);
        if !run.fl_live.is_empty() {
            let last = run.fl_live.last().unwrap();
            let acc: Vec<f64> = run
                .fl_live
                .iter()
                .filter_map(|r| r.global_accuracy)
                .collect();
            hud::hud_tile(
                ui,
                "FL round",
                &last.round.to_string(),
                &last.collaboration,
                VIOLET,
                &acc,
            );
            hud::hud_tile(
                ui,
                "Stragglers",
                &last.num_stragglers().to_string(),
                "last round",
                AMBER,
                &run.fl_live
                    .iter()
                    .map(|r| r.num_stragglers() as f64)
                    .collect::<Vec<_>>(),
            );
        }
        hud::radial_gauge(
            ui,
            run.timeline.fraction(),
            "progress",
            &format!("{:.0}%", run.timeline.fraction() * 100.0),
            CRIMSON,
            86.0,
        );
        if let Some(last) = run.fl_live.last() {
            let clients = crate::results::fl::clients(&run.fl_live).len().max(1);
            let f = last.num_participants() as f32 / clients as f32;
            hud::radial_gauge(
                ui,
                f,
                "participation",
                &format!("{}/{}", last.num_participants(), clients),
                VIOLET,
                86.0,
            );
        }
    });
    let _ = step;
}

fn split_unit(s: &str) -> (String, String) {
    match s.split_once(' ') {
        Some((v, u)) => (v.to_string(), u.to_string()),
        None => (s.to_string(), String::new()),
    }
}

/// Live map: sources → routers → clients → workers, main server on top.
/// Capsules glow while their entity is active; edges carry particles while
/// data flows through them.
fn cluster_map(
    ui: &mut Ui,
    run: &ActiveRun,
    edges: &[(String, String)],
    t: f32,
    fusers: &std::collections::HashSet<String>,
) {
    let rows = &run.entities.rows;
    let cols_of = |role: Role| rows.iter().filter(|r| r.role == role).collect::<Vec<_>>();
    let columns = [
        cols_of(Role::Source),
        cols_of(Role::Router),
        cols_of(Role::Client),
        cols_of(Role::Worker),
    ];
    let tallest = columns.iter().map(Vec::len).max().unwrap_or(1).max(1);
    // a row per entity of the tallest column (capsules 44 high never overlap;
    // the page scrolls)
    let height = (110.0 + tallest as f32 * 58.0).max(240.0);
    let (rect, _) = ui.allocate_exact_size(
        Vec2::new(ui.available_width(), height),
        egui::Sense::hover(),
    );
    let p = ui.painter_at(rect);
    hud::backdrop(ui, &p, rect, t);
    // capsules never wider than the column pitch: neighbours (and their
    // names) never overlap
    let node = hud::map_node(rect.width());
    let x_of = |ci: usize| hud::map_column_x(rect, node, ci);
    let mut pos: std::collections::HashMap<&str, Pos2> = std::collections::HashMap::new();
    let top = rect.top() + 86.0;
    for (ci, col_rows) in columns.iter().enumerate() {
        let n = col_rows.len().max(1) as f32;
        let span = rect.bottom() - 16.0 - top;
        for (i, r) in col_rows.iter().enumerate() {
            pos.insert(
                r.name.as_str(),
                Pos2::new(x_of(ci), top + span * (i as f32 + 0.5) / n),
            );
        }
    }
    if let Some(ms) = rows.iter().find(|r| r.role == Role::MainServer) {
        pos.insert(
            ms.name.as_str(),
            Pos2::new(rect.center().x, rect.top() + 34.0),
        );
    }
    let state_of = |name: &str| rows.iter().find(|r| r.name == name).map(|r| r.state);
    let active = |name: &str| state_of(name).is_some_and(EntityState::is_active);
    let rect_of = |name: &str| pos.get(name).map(|c| Rect::from_center_size(*c, node));
    let mut links: Vec<(String, String)> = edges.to_vec();
    // Client → worker containment links (not part of the connection map).
    for w in rows.iter().filter(|r| r.role == Role::Worker) {
        if let Some(client) = run
            .prepared
            .dc
            .owner_client(&w.name)
            .and_then(|i| run.prepared.dc.clients.get(i))
        {
            links.push((client.name.clone(), w.name.clone()));
        }
    }
    for (a, b) in &links {
        if let (Some(ra), Some(rb)) = (rect_of(a), rect_of(b)) {
            hud::flow_edge(ui, &p, ra, rb, CYAN, active(a) || active(b));
        }
    }
    let hover = ui.input(|i| i.pointer.hover_pos());
    let mut tooltip: Option<String> = None;
    for r in rows {
        let Some(center) = pos.get(r.name.as_str()) else {
            continue;
        };
        let st = NodeState {
            active: r.state.is_active(),
            done: r.state == EntityState::Done,
            failed: r.state == EntityState::Failed,
            selected: false,
            progress: None,
            led: None,
            offline: false,
        };
        let sub = if r.detail.is_empty() {
            r.state.label().to_string()
        } else {
            r.detail.clone()
        };
        let sub = if fusers.contains(&r.name) {
            format!("fused · {sub}")
        } else {
            sub
        };
        let label = r.role.label();
        let nr = hud::capsule(
            ui,
            &p,
            *center,
            node,
            hud::role_icon(label),
            &r.name,
            &sub,
            hud::role_color(label),
            st,
        );
        if hover.is_some_and(|h| nr.contains(h)) {
            tooltip = Some(format!(
                "{} · {}\ndevice {}\nstate: {}\n{}",
                r.name,
                label,
                r.device,
                r.state.label(),
                r.detail
            ));
        }
    }
    for (i, role) in [Role::Source, Role::Router, Role::Client, Role::Worker]
        .iter()
        .enumerate()
    {
        p.text(
            Pos2::new(x_of(i), rect.top() + 68.0),
            egui::Align2::CENTER_CENTER,
            nerl_theme::widgets::spaced(&format!("{}s", role.label()).to_uppercase()),
            egui::FontId::proportional(9.0),
            hud::role_color(role.label()),
        );
    }
    if run.entities.count_active() > 0 {
        nerl_theme::anim::keep_alive(ui.ctx());
    }
    if let Some(tip) = tooltip {
        egui::Tooltip::always_open(
            ui.ctx().clone(),
            ui.layer_id(),
            egui::Id::unique("nerlworld_map_tip"),
            egui::PopupAnchor::Pointer,
        )
        .show(|ui| {
            ui.label(tip);
        });
    }
}

fn timeline(ui: &mut Ui, run: &ActiveRun) {
    let col = c(ui);
    let mut last_phase: Option<Option<usize>> = None;
    egui::ScrollArea::vertical()
        .id_salt("timeline_scroll")
        .max_height(460.0)
        .show(ui, |ui| {
            for s in &run.timeline.steps {
                if last_phase != Some(s.phase) {
                    last_phase = Some(s.phase);
                    if let Some(p) = s
                        .phase
                        .and_then(|i| run.timeline.phases.get(i).map(|ph| (i, ph)))
                    {
                        ui.add_space(4.0);
                        ui.label(
                            RichText::new(format!(
                                "PHASE {} · {} · {}",
                                p.0 + 1,
                                p.1.name,
                                p.1.phase_type
                            ))
                            .size(10.5)
                            .strong()
                            .color(col.text_faint),
                        );
                    }
                }
                ui.horizontal(|ui| {
                    let (sym, color) = match s.status {
                        StepStatus::Done => (nerl_theme::icons::CHECK_CIRCLE, palette::SUCCESS),
                        StepStatus::Running => (nerl_theme::icons::RECORD, CRIMSON),
                        StepStatus::Failed => (nerl_theme::icons::X_CIRCLE, palette::ERROR),
                        StepStatus::Skipped => (nerl_theme::icons::MINUS_CIRCLE, col.text_faint),
                        StepStatus::Pending => (nerl_theme::icons::CIRCLE, col.text_faint),
                    };
                    ui.label(RichText::new(sym).color(color).strong());
                    let text_color = if s.status == StepStatus::Pending {
                        col.text_faint
                    } else {
                        col.text
                    };
                    ui.label(RichText::new(&s.title).color(text_color))
                        .on_hover_text(&s.detail);
                    ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                        if let Some(e) = s.elapsed() {
                            ui.label(
                                RichText::new(fmt_duration(e))
                                    .monospace()
                                    .size(11.0)
                                    .color(col.text_weak),
                            );
                        }
                    });
                });
                if s.status == StepStatus::Running {
                    if let Some(f) = s.progress {
                        super::widgets::progress(ui, f, &format!("{:.0}%", f * 100.0));
                    } else {
                        ui.add(
                            egui::ProgressBar::new(0.0)
                                .animate(true)
                                .desired_height(4.0),
                        );
                    }
                }
            }
        });
}
