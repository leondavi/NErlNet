//! Variants page: precision (wire type / torch model dtype), federated
//! learning knobs and partitioning, and the sweep builder. Everything here is
//! applied to the *copy* of the configs written for each run.

use super::hud::{CYAN, VIOLET};
use super::widgets::{c, empty_state, note, pill};
use crate::app::NerlWorldApp;
use crate::config::federated::{
    collaborations, strategy_help, DOWNLINK_COMPRESSIONS, PARTITION_METHODS, PRIVACY_MODES,
    STRATEGIES, UPLINK_COMPRESSIONS,
};
use crate::config::precision::{
    apply, estimate_wire, human_bytes, model_dtypes, piece_key, wire_label, wire_types,
    PrecisionPlan,
};
use crate::config::Kind;
use egui::{RichText, Ui};
use nerl_model::defs::nerltensor_help;
use nerl_theme::palette;
use nerl_theme::widgets::{card, page_header, primary_button};

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    if app.workspace.is_none() || !app.configs.is_complete() {
        if empty_state(
            ui,
            nerl_theme::icons::ARROWS_SPLIT,
            "Load an experiment first",
            "Variants are built on top of the files chosen in Setup.",
            Some("Go to Setup"),
        ) {
            app.page = crate::app::Page::Setup;
        }
        return;
    }
    page_header(
        ui,
        "Variants",
        "Precision, federated strategy and sweeps – applied to a copy of the configs for each run",
    );
    let mut changed = false;
    egui::ScrollArea::vertical()
        .auto_shrink([false, false])
        .show(ui, |ui| {
            changed |= precision_card(app, ui);
            ui.add_space(10.0);
            changed |= federated_card(app, ui);
            ui.add_space(10.0);
            changed |= sweep_card(app, ui);
        });
    if changed {
        app.save_workspace();
    }
}

fn precision_card(app: &mut NerlWorldApp, ui: &mut Ui) -> bool {
    let col = c(ui);
    let mut changed = false;
    let (Some(exp), Some(dc)) = (
        app.configs.exp.as_ref().map(|e| e.value.clone()),
        app.configs.dc.as_ref().map(|d| d.value.clone()),
    ) else {
        return false;
    };
    let has_workers = !dc.workers.is_empty();
    let Some(ws) = app.workspace.as_mut() else {
        return false;
    };
    card(ui, Some("Precision"), |ui| {
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Sources can stream compact tensors (FP16 / BF16 / 8-bit) to cut bandwidth; libtorch and ONNX workers can compute in the matching dtype.").color(col.text_weak));
            nerl_theme::widgets::help(ui, "Wire precision is the number format of the data sent between entities. FP32 is exact; FP16 and BF16 halve the bytes; 8-bit cuts them to a quarter at a small cost in accuracy. Your files are not changed: the variant applies to the run's copy.", "Quantization-and-Wire-Precision");
        });
        ui.add_space(6.0);
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Wire type for all pieces").strong());
            let current = ws.file.precision.wire.clone();
            if ui
                .selectable_label(current.is_none(), "as configured")
                .clicked()
            {
                ws.file.precision.wire = None;
                changed = true;
            }
            for t in wire_types() {
                let r = ui
                    .selectable_label(current.as_deref() == Some(t), wire_label(t))
                    .on_hover_text(nerltensor_help(t));
                if r.clicked() {
                    ws.file.precision.wire = Some(t.to_string());
                    changed = true;
                }
            }
        });
        egui::CollapsingHeader::new("Per source piece")
            .id_salt("per_piece")
            .show(ui, |ui| {
                egui::Grid::new("per_piece_grid")
                    .num_columns(3)
                    .striped(true)
                    .show(ui, |ui| {
                        for phase in &exp.phases {
                            for piece in &phase.pieces {
                                let key = piece_key(&phase.name, &piece.source_name);
                                ui.label(RichText::new(&key).monospace());
                                ui.label(
                                    RichText::new(format!(
                                        "file: {}",
                                        piece
                                            .nerltensor_type
                                            .clone()
                                            .unwrap_or_else(|| "float".into())
                                    ))
                                    .color(col.text_faint),
                                );
                                let cur = ws.file.precision.per_piece.get(&key).cloned();
                                egui::ComboBox::from_id_salt(("pp", &key))
                                    .selected_text(
                                        cur.as_deref().map(wire_label).unwrap_or("(plan default)"),
                                    )
                                    .show_ui(ui, |ui| {
                                        if ui
                                            .selectable_label(cur.is_none(), "(plan default)")
                                            .clicked()
                                        {
                                            ws.file.precision.per_piece.shift_remove(&key);
                                            changed = true;
                                        }
                                        for t in wire_types() {
                                            if ui
                                                .selectable_label(
                                                    cur.as_deref() == Some(t),
                                                    format!("{} – {t}", wire_label(t)),
                                                )
                                                .clicked()
                                            {
                                                ws.file
                                                    .precision
                                                    .per_piece
                                                    .insert(key.clone(), t.to_string());
                                                changed = true;
                                            }
                                        }
                                    });
                                ui.end_row();
                            }
                        }
                    });
            });
        ui.horizontal(|ui| {
            ui.label(RichText::new("Model dtype").strong())
                .on_hover_text("Model precision of every worker (libtorch and ONNX Runtime)");
            ui.add_enabled_ui(has_workers, |ui| {
                let cur = ws.file.precision.model_dtype.clone();
                if ui
                    .selectable_label(cur.is_none(), "as configured")
                    .clicked()
                {
                    ws.file.precision.model_dtype = None;
                    changed = true;
                }
                for d in model_dtypes() {
                    if ui
                        .selectable_label(cur.as_deref() == Some(*d), *d)
                        .clicked()
                    {
                        ws.file.precision.model_dtype = Some(d.to_string());
                        changed = true;
                    }
                }
            });
            if !has_workers {
                ui.label(RichText::new("(no workers)").color(col.text_faint));
            }
        });
        // Effect preview on copies.
        let mut e2 = exp.clone();
        let mut d2 = dc.clone();
        let before = estimate_wire(&exp, &dc);
        let applied = apply(&ws.file.precision, &mut e2, &mut d2);
        let after = estimate_wire(&e2, &d2);
        ui.add_space(6.0);
        ui.horizontal(|ui| {
            pill(ui, &applied.label(), VIOLET);
            ui.label(
                RichText::new(format!(
                    "Estimated wire volume {} → {}",
                    human_bytes(before.bytes),
                    human_bytes(after.bytes)
                ))
                .color(col.text),
            );
            if before.bytes > 0.0 && after.bytes < before.bytes {
                pill(
                    ui,
                    &format!("−{:.0}%", 100.0 * (1.0 - after.bytes / before.bytes)),
                    palette::SUCCESS,
                );
            }
        });
        for n in &applied.notes {
            note(ui, palette::INFO, n);
        }
        ui.horizontal(|ui| {
            if ui.button("Reset precision").clicked() {
                ws.file.precision = PrecisionPlan::default();
                changed = true;
            }
        });
    });
    // Explicit write-back to the user's experiment file.
    let write_back = ui
        .button("Write wire types into the experiment file…")
        .on_hover_text("Changes your exp_*.json (otherwise only run copies change)")
        .clicked();
    if write_back {
        if let (Some(e), Some(d), Some(ws)) = (
            app.configs.exp.as_mut(),
            app.configs.dc.as_mut(),
            app.workspace.as_ref(),
        ) {
            let plan = PrecisionPlan {
                model_dtype: None,
                ..ws.file.precision.clone()
            };
            apply(&plan, &mut e.value, &mut d.value);
            app.configs.touch(Kind::Exp);
            app.configs_changed();
            app.toasts
                .info("Wire types applied to the experiment – Save in Setup to write the file");
        }
    }
    changed
}

fn opt_f64(
    ui: &mut Ui,
    label: &str,
    value: &mut Option<f64>,
    default: f64,
    range: std::ops::RangeInclusive<f64>,
    speed: f64,
) -> bool {
    let mut changed = false;
    let mut on = value.is_some();
    if ui.checkbox(&mut on, label).changed() {
        *value = if on { Some(default) } else { None };
        changed = true;
    }
    if let Some(v) = value {
        changed |= ui
            .add(egui::DragValue::new(v).range(range).speed(speed))
            .changed();
    } else {
        // keep the grid's columns aligned: the default, greyed out
        ui.add_enabled(false, egui::DragValue::new(&mut default.clone()));
    }
    changed
}

fn opt_u32(
    ui: &mut Ui,
    label: &str,
    value: &mut Option<u32>,
    default: u32,
    range: std::ops::RangeInclusive<u32>,
) -> bool {
    let mut changed = false;
    let mut on = value.is_some();
    if ui.checkbox(&mut on, label).changed() {
        *value = if on { Some(default) } else { None };
        changed = true;
    }
    if let Some(v) = value {
        changed |= ui.add(egui::DragValue::new(v).range(range)).changed();
    } else {
        // keep the grid's columns aligned: the default, greyed out
        ui.add_enabled(false, egui::DragValue::new(&mut default.clone()));
    }
    changed
}

fn opt_choice(
    ui: &mut Ui,
    id: &str,
    label: &str,
    value: &mut Option<String>,
    options: &[&str],
) -> bool {
    let mut changed = false;
    ui.label(label);
    egui::ComboBox::from_id_salt(id)
        .selected_text(value.clone().unwrap_or_else(|| "(as configured)".into()))
        .show_ui(ui, |ui| {
            if ui
                .selectable_label(value.is_none(), "(as configured)")
                .clicked()
            {
                *value = None;
                changed = true;
            }
            for o in options {
                if ui
                    .selectable_label(value.as_deref() == Some(*o), *o)
                    .on_hover_text(strategy_help(o))
                    .clicked()
                {
                    *value = Some(o.to_string());
                    changed = true;
                }
            }
        });
    changed
}

fn federated_card(app: &mut NerlWorldApp, ui: &mut Ui) -> bool {
    let col = c(ui);
    let mut changed = false;
    let dc_value = app
        .configs
        .dc
        .as_ref()
        .map(|d| d.value.to_value(false))
        .unwrap_or_default();
    let collabs = collaborations(&dc_value);
    let Some(ws) = app.workspace.as_mut() else {
        return false;
    };
    card(ui, Some("Federated learning & data partitioning"), |ui| {
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Change how the clients' models are combined and how the dataset is split between them, for this run only.").color(col.text_weak));
            nerl_theme::widgets::help(ui, "In federated learning every client trains on its own data and a server averages their models each round (FedAvg and its variants). Partitioning decides which rows each client sees: IID gives everyone a similar mix, Dirichlet with a small alpha gives each client a skewed mix of classes.", "Federated-Learning-Explained");
        });
        ui.add_space(4.0);
        if collabs.is_empty() {
            note(ui, palette::INFO, "This DC declares no collaborations (create a federated cluster in NerlDesigner). Partitioning still applies to how sources split the dataset.");
        } else {
            ui.horizontal_wrapped(|ui| {
                ui.label(RichText::new("Collaborations:").strong());
                for cb in &collabs {
                    pill(
                        ui,
                        &format!(
                            "{} · {} · {}",
                            cb.name,
                            cb.paradigm,
                            if cb.strategy.is_empty() {
                                "fedavg"
                            } else {
                                &cb.strategy
                            }
                        ),
                        VIOLET,
                    );
                }
            });
            ui.horizontal(|ui| {
                ui.label("Apply to");
                egui::ComboBox::from_id_salt("fl_target")
                    .selected_text(
                        ws.file
                            .fl
                            .collaboration
                            .clone()
                            .unwrap_or_else(|| "all collaborations".into()),
                    )
                    .show_ui(ui, |ui| {
                        if ui
                            .selectable_label(
                                ws.file.fl.collaboration.is_none(),
                                "all collaborations",
                            )
                            .clicked()
                        {
                            ws.file.fl.collaboration = None;
                            changed = true;
                        }
                        for cb in &collabs {
                            if ui
                                .selectable_label(
                                    ws.file.fl.collaboration.as_deref() == Some(cb.name.as_str()),
                                    &cb.name,
                                )
                                .clicked()
                            {
                                ws.file.fl.collaboration = Some(cb.name.clone());
                                changed = true;
                            }
                        }
                    });
            });
        }
        ui.add_space(4.0);
        let fl = &mut ws.file.fl;
        egui::Grid::new("fl_grid")
            .num_columns(4)
            .spacing([14.0, 8.0])
            .show(ui, |ui| {
                changed |= opt_choice(ui, "fl_strategy", "Strategy", &mut fl.strategy, STRATEGIES);
                changed |= opt_u32(ui, "local steps", &mut fl.local_steps, 10, 1..=100_000);
                ui.end_row();
                if fl.strategy.as_deref() == Some("fedprox") {
                    ui.label("FedProx μ");
                    let mut mu = fl
                        .strategy_params
                        .get("mu")
                        .and_then(|v| v.as_f64())
                        .unwrap_or(0.01);
                    if ui
                        .add(egui::DragValue::new(&mut mu).range(0.0..=10.0).speed(0.001))
                        .changed()
                    {
                        fl.strategy_params
                            .insert("mu".into(), serde_json::json!(mu));
                        changed = true;
                    }
                    ui.label("");
                    ui.label("");
                    ui.end_row();
                }
                changed |= opt_f64(
                    ui,
                    "client fraction",
                    &mut fl.fraction,
                    1.0,
                    0.01..=1.0,
                    0.01,
                );
                changed |= opt_u32(ui, "min clients", &mut fl.min_clients, 2, 1..=10_000);
                ui.end_row();
                changed |= opt_u32(
                    ui,
                    "Round deadline (ms)",
                    &mut fl.deadline_ms,
                    30_000,
                    100..=3_600_000,
                );
                changed |= opt_choice(
                    ui,
                    "fl_privacy",
                    "Privacy",
                    &mut fl.privacy_mode,
                    PRIVACY_MODES,
                );
                ui.end_row();
                changed |= opt_f64(ui, "clip norm", &mut fl.clip_norm, 1.0, 0.0..=1000.0, 0.05);
                changed |= opt_f64(
                    ui,
                    "noise multiplier",
                    &mut fl.noise_multiplier,
                    1.0,
                    0.0..=100.0,
                    0.05,
                );
                ui.end_row();
                changed |= opt_choice(
                    ui,
                    "fl_up",
                    "Uplink compression",
                    &mut fl.compression_uplink,
                    UPLINK_COMPRESSIONS,
                );
                changed |= opt_choice(
                    ui,
                    "fl_down",
                    "Downlink compression",
                    &mut fl.compression_downlink,
                    DOWNLINK_COMPRESSIONS,
                );
                ui.end_row();
                changed |= opt_choice(
                    ui,
                    "fl_part",
                    "Partitioning",
                    &mut fl.partition_method,
                    PARTITION_METHODS,
                );
                changed |= opt_f64(
                    ui,
                    "Dirichlet α",
                    &mut fl.partition_alpha,
                    0.5,
                    0.001..=1000.0,
                    0.01,
                );
                ui.end_row();
                ui.label("Seed");
                let mut on = fl.seed.is_some();
                ui.horizontal(|ui| {
                    if ui.checkbox(&mut on, "").changed() {
                        fl.seed = if on { Some(1) } else { None };
                        changed = true;
                    }
                    if let Some(s) = &mut fl.seed {
                        changed |= ui.add(egui::DragValue::new(s)).changed();
                    }
                });
                ui.end_row();
            });
        ui.horizontal(|ui| {
            let label = fl.label();
            if !label.is_empty() {
                pill(ui, &label, VIOLET);
            }
            if ui.button("Reset federated overrides").clicked() {
                *fl = Default::default();
                changed = true;
            }
        });
        ui.label(
            RichText::new(
                "Lower α = more non-IID data per source; FedProx / FedAdam usually help there.",
            )
            .size(11.5)
            .color(col.text_faint),
        );
    });
    changed
}

fn sweep_card(app: &mut NerlWorldApp, ui: &mut Ui) -> bool {
    let col = c(ui);
    let mut changed = false;
    let has_collabs = app
        .configs
        .dc
        .as_ref()
        .is_some_and(|d| !collaborations(&d.value.to_value(false)).is_empty());
    let base = app.base_variant();
    let (Some(exp), Some(dc)) = (
        app.configs.exp.as_ref().map(|e| e.value.clone()),
        app.configs.dc.as_ref().map(|d| d.value.clone()),
    ) else {
        return false;
    };
    let Some(ws) = app.workspace.as_mut() else {
        return false;
    };
    let mut start = false;
    card(ui, Some("Sweep"), |ui| {
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Run the same experiment for several variants back-to-back, then compare them side by side.").color(col.text_weak));
            nerl_theme::widgets::help(ui, "A sweep is a list of runs that differ in one or two settings (wire type, strategy, alpha, seed). NerlWorld runs them one after the other and opens Compare when they are done.", "NerlWorld#prepare-variants-and-sweeps");
        });
        ui.add_space(4.0);
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Wire types").strong());
            for t in wire_types() {
                let mut on = ws.file.sweep.wires.iter().any(|w| w == t);
                if ui
                    .checkbox(&mut on, wire_label(t))
                    .on_hover_text(nerltensor_help(t))
                    .changed()
                {
                    if on {
                        ws.file.sweep.wires.push(t.to_string());
                    } else {
                        ws.file.sweep.wires.retain(|w| w != t);
                    }
                    changed = true;
                }
            }
            changed |= ui
                .checkbox(
                    &mut ws.file.sweep.model_dtype_follows_wire,
                    "model dtype = match_input",
                )
                .changed();
        });
        ui.add_enabled_ui(has_collabs, |ui| {
            ui.horizontal_wrapped(|ui| {
                ui.label(RichText::new("Strategies").strong());
                for s in STRATEGIES {
                    let mut on = ws.file.sweep.strategies.iter().any(|x| x == s);
                    if ui
                        .checkbox(&mut on, *s)
                        .on_hover_text(strategy_help(s))
                        .changed()
                    {
                        if on {
                            ws.file.sweep.strategies.push(s.to_string());
                        } else {
                            ws.file.sweep.strategies.retain(|x| x != s);
                        }
                        changed = true;
                    }
                }
            });
        });
        ui.horizontal(|ui| {
            ui.label(RichText::new("Dirichlet α values").strong());
            changed |= ui
                .add(
                    egui::TextEdit::singleline(&mut ws.file.sweep.alphas)
                        .hint_text("0.1, 1.0")
                        .desired_width(120.0),
                )
                .changed();
            ui.label(RichText::new("Seeds").strong());
            changed |= ui
                .add(egui::DragValue::new(&mut ws.file.sweep.seeds).range(0..=50))
                .changed();
        });
        let variants = ws.file.sweep.variants(&base);
        ui.add_space(4.0);
        ui.label(
            RichText::new(ws.file.sweep.describe())
                .strong()
                .color(col.text),
        );
        egui::Grid::new("sweep_preview")
            .num_columns(3)
            .striped(true)
            .show(ui, |ui| {
                for v in variants.iter().take(24) {
                    let mut e2 = exp.clone();
                    let mut d2 = dc.clone();
                    apply(&v.precision, &mut e2, &mut d2);
                    ui.label(RichText::new(&v.label).color(col.text));
                    ui.label(
                        RichText::new(human_bytes(estimate_wire(&e2, &d2).bytes))
                            .monospace()
                            .color(col.text_weak),
                    );
                    ui.label(RichText::new("est. wire").size(11.0).color(col.text_faint));
                    ui.end_row();
                }
            });
        if variants.len() > 24 {
            ui.label(
                RichText::new(format!("… and {} more", variants.len() - 24)).color(col.text_faint),
            );
        }
        if variants.len() > 1 {
            note(
                ui,
                palette::INFO,
                match (ws.file.run.end_session_after_run, ws.file.run.restart_between_variants) {
                    (true, true) => "Each sweep run ends its session on the devices, which then take the next variant without a restart; managed devices restart only after a failed run or on devices without sessions (Run options).",
                    (true, false) => "Each sweep run ends its session on the devices, which then take the next variant without a restart (Run options).",
                    (false, true) => "Managed devices restart between sweep runs (Run options) – turn on “End the session after each run” to keep Nerlnet running between variants.",
                    (false, false) => "Each sweep run redeploys the running cluster with its configs; “End the session after each run” (Run options) gives every run a clean start without a restart.",
                },
            );
        }
        ui.add_space(6.0);
        ui.add_enabled_ui(variants.len() > 1, |ui| {
            if primary_button(
                ui,
                &format!(
                    "{} Run sweep ({} runs)",
                    nerl_theme::icons::PLAY,
                    variants.len()
                ),
            )
            .clicked()
            {
                start = true;
            }
        });
        let _ = CYAN;
    });
    if start {
        let variants = app
            .workspace
            .as_ref()
            .map(|w| w.file.sweep.variants(&base))
            .unwrap_or_default();
        app.save_workspace();
        app.start_sweep(variants);
    }
    changed
}
