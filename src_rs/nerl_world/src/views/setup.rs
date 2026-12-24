//! Setup page: choose the experiment files and edit the execution-relevant
//! knobs (devices ↔ entities, sources, worker models, phases and data slices).
//! Deep structural editing (layers, topology, new entities) is NerlDesigner's job.

use super::widgets::{
    c, empty_state, note, path_label, pill, section, severity_color, severity_label,
};
use crate::app::NerlWorldApp;
use crate::config::backend::{onnx_inference_only, onnx_provider, Backend};
use crate::config::precision::{wire_label, wire_types};
use crate::config::{discover, Kind};
use egui::{RichText, Ui};
use nerl_model::defs::{
    self, nerltensor_help, EXPERIMENT_TYPES, PHASE_TYPES, SOURCE_POLICIES, SOURCE_TYPES,
};
use nerl_model::{Phase, SourcePiece};
use nerl_theme::palette;
use nerl_theme::widgets::{card, page_header, primary_button};
use std::path::PathBuf;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tab {
    #[default]
    Files,
    Devices,
    Sources,
    Workers,
    Phases,
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    if app.workspace.is_none() {
        if empty_state(
            ui,
            nerl_theme::icons::SLIDERS_HORIZONTAL,
            "No workspace",
            "Open a workspace folder first.",
            Some("Go to Workspace"),
        ) {
            app.page = crate::app::Page::Home;
        }
        return;
    }
    egui::Sides::new().shrink_left().show(
        ui,
        |ui| {
        page_header(ui, "Setup", "Which files, which machines, which data – everything that decides how the experiment executes");
        },
        |ui| {
            let dirty = app.configs.any_dirty();
            if ui.add_enabled(dirty, egui::Button::new("Revert")).on_hover_text("Reload the files from disk, dropping edits").clicked() {
                app.reload_configs();
                app.toasts.info("Edits reverted");
            }
            let save = ui.add_enabled(dirty, egui::Button::new(RichText::new(format!("{} Save to files", nerl_theme::icons::FLOPPY_DISK)).strong()));
            if save.on_hover_text("Write the edits back to the JSON files").clicked() {
                save_all(app);
            }
            if let Some(p) = app.configs.path(Kind::Dc).map(PathBuf::from) {
                if ui.button("Open in NerlDesigner").on_hover_text("Deep editing: layers, topology, new entities").clicked() {
                    open_designer(app, p.parent().map(PathBuf::from).unwrap_or(p));
                }
            }
        },
    );
    super::widgets::segmented(
        ui,
        &mut app.ui.setup_tab,
        &[
            (Tab::Files, "Files & dataset"),
            (Tab::Devices, "Devices"),
            (Tab::Sources, "Sources"),
            (Tab::Workers, "Workers & models"),
            (Tab::Phases, "Phases & data slices"),
        ],
    );
    ui.add_space(6.0);
    egui::Panel::right("setup_validation")
        .resizable(true)
        .default_size(330.0)
        .min_size(240.0)
        .frame(egui::Frame::new().inner_margin(egui::Margin::symmetric(12, 0)))
        .show(ui, |ui| validation_panel(app, ui));
    egui::CentralPanel::default()
        .frame(egui::Frame::new())
        .show(ui, |ui| {
            egui::ScrollArea::both()
                .auto_shrink([false, false])
                .show(ui, |ui| match app.ui.setup_tab {
                    Tab::Files => files_tab(app, ui),
                    Tab::Devices => devices_tab(app, ui),
                    Tab::Sources => sources_tab(app, ui),
                    Tab::Workers => workers_tab(app, ui),
                    Tab::Phases => phases_tab(app, ui),
                });
        });
}

fn save_all(app: &mut NerlWorldApp) {
    let errors = app.error_count();
    if errors > 0 {
        app.toasts.warn(format!(
            "Saved with {} – see the panel on the right",
            nerl_theme::text::plural(errors, "validation error")
        ));
    }
    match app.configs.save_dirty() {
        Ok(files) => {
            app.toasts.ok(format!(
                "Saved {}",
                nerl_theme::text::plural(files.len(), "file")
            ));
            for f in files {
                app.app_log.info("config", format!("saved {}", f.display()));
            }
        }
        Err(e) => app.toasts.error(e),
    }
}

/// Launch NerlDesigner on a folder (detached; it is an independent app).
/// Resolution is shared with NerlDesigner's "Run in NerlWorld" (`nerl_theme::launch`).
pub fn open_designer(app: &mut NerlWorldApp, target: PathBuf) {
    use nerl_theme::launch::{launch, AppKind};
    match launch(AppKind::Designer, &[target.into_os_string()]) {
        Ok(child) => app.toasts.info(format!(
            "NerlDesigner opened (pid {}) – press Revert here after saving there",
            child.id()
        )),
        Err(e) => app.toasts.error(e),
    }
}

// ----------------------------------------------------------------------------
// Files & dataset
// ----------------------------------------------------------------------------

fn files_tab(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let ws_dir = app
        .workspace
        .as_ref()
        .map(|w| w.dir.clone())
        .unwrap_or_default();
    let found = discover(&ws_dir);
    // the file pickers shrink with the window (names elided, full name on
    // hover) so Browse / status / preview stay reachable
    let combo_w = (ui.available_width() - 360.0).clamp(140.0, 300.0);
    card(ui, Some("Experiment files"), |ui| {
        egui::Grid::new("files_grid")
            .num_columns(4)
            .spacing([12.0, 8.0])
            .show(ui, |ui| {
                for (i, kind) in Kind::ALL.iter().enumerate() {
                    ui.label(RichText::new(kind.label()).strong());
                    let current = app
                        .configs
                        .path(*kind)
                        .map(PathBuf::from)
                        .or_else(|| app.workspace.as_ref().and_then(|w| w.config_path(*kind)));
                    let shown = current
                        .as_ref()
                        .and_then(|p| p.file_name())
                        .map(|n| n.to_string_lossy().to_string())
                        .unwrap_or_else(|| "— choose —".into());
                    let mut chosen: Option<PathBuf> = None;
                    let full = shown.clone();
                    egui::ComboBox::from_id_salt(("file", i))
                        .selected_text(shown)
                        .width(combo_w)
                        .truncate()
                        .show_ui(ui, |ui| {
                            for f in &found[i] {
                                let name =
                                    crate::paths::relative_to(f, &ws_dir).display().to_string();
                                if ui
                                    .selectable_label(current.as_ref() == Some(f), name)
                                    .clicked()
                                {
                                    chosen = Some(f.clone());
                                }
                            }
                            if found[i].is_empty() {
                                ui.label(
                                    RichText::new(format!(
                                        "no {}*.json in the workspace",
                                        kind.prefix()
                                    ))
                                    .color(col.text_faint),
                                );
                            }
                        })
                        .response
                        .on_hover_text(full);
                    if ui.button("Browse…").clicked() {
                        chosen = rfd::FileDialog::new()
                            .add_filter("JSON", &["json"])
                            .set_directory(&ws_dir)
                            .pick_file();
                    }
                    ui.horizontal(|ui| {
                        if let Some(err) = app
                            .configs
                            .load_errors
                            .iter()
                            .find(|(k, _)| k == kind)
                            .map(|(_, e)| e.clone())
                        {
                            pill(ui, "invalid", palette::ERROR).on_hover_text(err);
                        } else if app.configs.is_dirty(*kind) {
                            pill(ui, "edited", palette::WARNING);
                        } else if app.configs.is_loaded(*kind) {
                            pill(ui, "loaded", palette::SUCCESS);
                        } else {
                            pill(ui, "missing", col.text_faint);
                        }
                        if app.configs.is_loaded(*kind)
                            && ui
                                .small_button("{ }")
                                .on_hover_text("Preview the JSON as it will be saved")
                                .clicked()
                        {
                            app.ui.preview_kind = if app.ui.preview_kind == Some(*kind) {
                                None
                            } else {
                                Some(*kind)
                            };
                        }
                    });
                    ui.end_row();
                    if let Some(p) = chosen {
                        if let Some(ws) = &mut app.workspace {
                            ws.set_config_path(*kind, &p);
                        }
                        app.save_workspace();
                        if let Err(e) = app.configs.load_kind(*kind, &p) {
                            app.configs.load_errors.push((*kind, e.clone()));
                            app.toasts.error(e);
                        }
                        app.configs_changed();
                    }
                }
            });
        if let Some(kind) = app.ui.preview_kind {
            if let Some(text) = app.configs.render(kind) {
                ui.add_space(6.0);
                section(ui, &format!("{} preview", kind.label()));
                egui::ScrollArea::vertical()
                    .id_salt("json_preview")
                    .max_height(260.0)
                    .show(ui, |ui| {
                        ui.add(
                            egui::TextEdit::multiline(&mut text.as_str())
                                .code_editor()
                                .desired_width(f32::INFINITY),
                        );
                    });
            }
        }
    });
    ui.add_space(10.0);

    let mut changed = false;
    card(ui, Some("Dataset"), |ui| {
        let Some(exp) = app.configs.exp.as_mut().map(|e| &mut e.value) else {
            ui.label(
                RichText::new("Load an experiment flow file to configure the dataset.")
                    .color(col.text_weak),
            );
            return;
        };
        // wide fields shrink with the card (small windows) instead of running under the side panel
        let wide = (ui.available_width() - 260.0).clamp(160.0, 380.0);
        egui::Grid::new("dataset_grid")
            .num_columns(2)
            .spacing([12.0, 8.0])
            .show(ui, |ui| {
                super::widgets::field_label(ui, "csvFilePath");
                ui.horizontal(|ui| {
                    changed |= ui
                        .add(egui::TextEdit::singleline(&mut exp.csv_file_path).desired_width(wide))
                        .changed();
                    if ui.button("Browse…").clicked() {
                        if let Some(p) = rfd::FileDialog::new()
                            .add_filter("CSV", &["csv"])
                            .pick_file()
                        {
                            exp.csv_file_path = p.display().to_string();
                            changed = true;
                        }
                    }
                });
                ui.end_row();
                super::widgets::field_label(ui, "numOfFeatures");
                changed |= ui
                    .add(egui::TextEdit::singleline(&mut exp.num_of_features).desired_width(80.0))
                    .changed();
                ui.end_row();
                super::widgets::field_label(ui, "numOfLabels");
                changed |= ui
                    .add(egui::TextEdit::singleline(&mut exp.num_of_labels).desired_width(80.0))
                    .changed();
                ui.end_row();
                super::widgets::field_label(ui, "headersNames");
                changed |= ui
                    .add(egui::TextEdit::singleline(&mut exp.headers_names).desired_width(wide))
                    .changed();
                ui.end_row();
                super::widgets::field_label(ui, "experimentType");
                egui::ComboBox::from_id_salt("exp_type")
                    .selected_text(nerl_model::labels::value(
                        "experimentType",
                        &exp.experiment_type,
                    ))
                    .show_ui(ui, |ui| {
                        for t in EXPERIMENT_TYPES {
                            if ui
                                .selectable_value(
                                    &mut exp.experiment_type,
                                    t.to_string(),
                                    nerl_model::labels::value("experimentType", t),
                                )
                                .clicked()
                            {
                                exp.has_experiment_type = true;
                                changed = true;
                            }
                        }
                    });
                ui.end_row();
            });
    });
    if changed {
        app.configs.touch(Kind::Exp);
        app.configs_changed();
    }
    ui.add_space(10.0);
    batch_size_card(app, ui);
    ui.add_space(10.0);

    let mut override_changed = false;
    card(ui, Some("Run-time overrides"), |ui| {
        ui.label(RichText::new("Use another CSV file for the runs without changing the experiment file.").color(col.text_weak))
            .on_hover_text("Passed to ApiServer.initialization as csv_path; the csvFilePath in the experiment file stays as it is.");
        let Some(ws) = app.workspace.as_mut() else {
            return;
        };
        ui.horizontal(|ui| {
            match ws.csv_override() {
                Some(p) => {
                    path_label(ui, &p);
                    if ui.small_button(nerl_theme::icons::X).clicked() {
                        ws.file.csv_override = None;
                        override_changed = true;
                    }
                }
                None => {
                    ui.label(
                        RichText::new("No other file: the runs use the dataset file above")
                            .color(col.text_faint),
                    );
                }
            }
            if ui.button("Choose CSV…").clicked() {
                if let Some(p) = rfd::FileDialog::new()
                    .add_filter("CSV", &["csv"])
                    .pick_file()
                {
                    let stored = ws.store(&p);
                    ws.file.csv_override = Some(stored);
                    override_changed = true;
                }
            }
        });
        ui.horizontal(|ui| {
            ui.label("Experiment name for runs:");
            if ui
                .add(
                    egui::TextEdit::singleline(&mut ws.file.run.experiment_name)
                        .hint_text("(experimentName)")
                        .desired_width(220.0),
                )
                .changed()
            {
                override_changed = true;
            }
        });
        ui.add_space(4.0);
        match (&app.csv_info, &app.csv_error) {
            (Some(info), _) => {
                ui.label(
                    RichText::new(format!(
                        "Dataset: {} rows × {} columns · values {:.3} … {:.3}{} · {}",
                        nerl_theme::text::thousands(info.rows),
                        info.columns,
                        info.min,
                        info.max,
                        if info.all_integer { " (integers)" } else { "" },
                        crate::config::precision::human_bytes(info.size_bytes as f64)
                    ))
                    .color(col.text_weak),
                );
            }
            (None, Some(e)) => {
                ui.label(RichText::new(e).color(palette::ERROR));
            }
            _ => {
                ui.label(
                    RichText::new("Dataset not scanned (file missing or scan in progress)")
                        .color(col.text_faint),
                );
            }
        }
    });
    if override_changed {
        app.save_workspace();
        app.configs_changed();
    }
}

fn batch_size_card(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let (Some(dc), Some(exp)) = (app.configs.dc.as_mut(), app.configs.exp.as_mut()) else {
        return;
    };
    let mut changed = false;
    card(ui, Some("Batches"), |ui| {
        egui::Grid::new("batch_grid").num_columns(2).spacing([12.0, 8.0]).show(ui, |ui| {
            ui.label("Batch size").on_hover_text("Samples per batch – written to both the DC (nerlnetSettings) and the experiment flow, which must match");
            let mut bs = exp.value.batch_size.text.clone();
            if ui.add(egui::TextEdit::singleline(&mut bs).desired_width(80.0)).changed() {
                exp.value.batch_size.text = bs.clone();
                dc.value.settings.batch_size = bs;
                changed = true;
            }
            ui.end_row();
            ui.label("Default frequency").on_hover_text("Batches per second sent by each source (JSON key nerlnetSettings.frequency); sources may override it");
            changed |= ui.add(egui::TextEdit::singleline(&mut dc.value.settings.frequency).desired_width(80.0)).changed();
            ui.end_row();
        });
        if dc.value.settings.batch_size.trim() != exp.value.batch_size.text.trim() {
            ui.label(
                RichText::new(format!(
                    "The distributed config's batch size is {} – editing above sets both",
                    dc.value.settings.batch_size
                ))
                .color(super::widgets::ink(ui, palette::WARNING)),
            );
        } else {
            ui.label(
                RichText::new("DC and experiment agree.")
                    .size(11.5)
                    .color(col.text_faint),
            );
        }
    });
    if changed {
        app.configs.touch(Kind::Dc);
        app.configs.touch(Kind::Exp);
        app.configs_changed();
    }
}

// ----------------------------------------------------------------------------
// Devices
// ----------------------------------------------------------------------------

fn devices_tab(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let local_ips = app.local_ips.clone();
    let Some(dc) = app.configs.dc.as_mut().map(|d| &mut d.value) else {
        ui.label("Load a DC file first.");
        return;
    };
    let mut changed = false;
    card(ui, Some("Machines"), |ui| {
        ui.label(RichText::new("The IPv4 of each device decides where its entities run. NerlWorld hosts the main server's API endpoint (the Python ApiServer) itself, so the main server's device must be this computer.").color(col.text_weak));
        ui.add_space(6.0);
        let primary = local_ips
            .iter()
            .find(|i| *i != "127.0.0.1")
            .cloned()
            .unwrap_or_else(|| "127.0.0.1".into());
        egui::Grid::new("devices_grid")
            .num_columns(4)
            .striped(true)
            .spacing([14.0, 8.0])
            .show(ui, |ui| {
                for h in ["Device", "IPv4", "", "Entities"] {
                    ui.label(RichText::new(h).strong());
                }
                ui.end_row();
                let hosted: Vec<String> = (0..dc.devices.len())
                    .map(|i| hosted_entities(dc, i))
                    .collect();
                for (d, hosted) in dc.devices.iter_mut().zip(hosted) {
                    ui.label(RichText::new(&d.name).strong());
                    ui.horizontal(|ui| {
                        changed |= ui
                            .add(egui::TextEdit::singleline(&mut d.ipv4).desired_width(130.0))
                            .changed();
                        if ui
                            .small_button("this host")
                            .on_hover_text(format!("Set to {primary}"))
                            .clicked()
                        {
                            d.ipv4 = primary.clone();
                            changed = true;
                        }
                    });
                    if local_ips.iter().any(|ip| *ip == d.ipv4.trim()) {
                        pill(ui, "local", palette::SUCCESS);
                    } else if nerl_model::validate::valid_ipv4(&d.ipv4) {
                        pill(ui, "remote", palette::INFO);
                    } else {
                        pill(ui, "invalid IP", palette::ERROR);
                    }
                    ui.label(RichText::new(hosted).size(12.0).color(col.text_weak));
                    ui.end_row();
                }
            });
    });
    ui.add_space(10.0);
    card(ui, Some("Entity placement"), |ui| {
        ui.label(
            RichText::new("Move an entity to another machine. Ports stay as configured. The main server's API endpoint is part of it and moves with it.")
                .color(col.text_weak),
        );
        if dc.api_split() {
            ui.horizontal_wrapped(|ui| {
                ui.label(
                    RichText::new(format!(
                        "{} The DC places the main server's API endpoint on another device than the main server.",
                        nerl_theme::icons::WARNING
                    ))
                    .color(super::widgets::ink(ui, palette::WARNING)),
                );
                if ui.small_button("Move it to the main server's device").clicked() {
                    changed |= dc.colocate_api_with_main_server();
                }
            });
        }
        if ui
            .button("Place everything on one device")
            .on_hover_text("Handy for a single-machine run")
            .clicked()
        {
            dc.place_all_on_one_device();
            changed = true;
        }
        ui.add_space(4.0);
        let device_names: Vec<String> = dc.devices.iter().map(|d| d.name.clone()).collect();
        // the API endpoint is shown with (and moves with) the main server
        let entities = dc.node_names();
        egui::Grid::new("placement_grid")
            .num_columns(4)
            .striped(true)
            .spacing([14.0, 6.0])
            .show(ui, |ui| {
                for e in &entities {
                    let kind = dc.entity_kind(e).map(|k| k.label()).unwrap_or("?");
                    ui.label(RichText::new(e).strong());
                    ui.label(RichText::new(kind).color(col.text_weak));
                    let current = dc.device_of(e);
                    let text = current
                        .and_then(|d| device_names.get(d))
                        .cloned()
                        .unwrap_or_else(|| "— unassigned —".into());
                    egui::ComboBox::from_id_salt(("place", e))
                        .selected_text(text)
                        .width(150.0)
                        .show_ui(ui, |ui| {
                            for (di, dn) in device_names.iter().enumerate() {
                                if ui.selectable_label(current == Some(di), dn).clicked()
                                    && current != Some(di)
                                {
                                    dc.assign_entity(e, di);
                                    changed = true;
                                }
                            }
                        });
                    ui.label(
                        RichText::new(
                            dc.entity_port(e)
                                .map(|p| {
                                    if e == nerl_model::defs::MAIN_SERVER {
                                        format!("port {p} · API {}", dc.api_endpoint().port)
                                    } else {
                                        format!("port {p}")
                                    }
                                })
                                .unwrap_or_default(),
                        )
                        .size(11.5)
                        .color(col.text_faint),
                    );
                    ui.end_row();
                }
            });
    });
    if changed {
        app.configs.touch(Kind::Dc);
        app.configs_changed();
    }
}

/// Entities of device `i` as the Machines table lists them: the API endpoint
/// is part of the main server ("mainServer + API"), flagged when a file put it
/// on another device.
fn hosted_entities(dc: &nerl_model::DistributedConfig, i: usize) -> String {
    use nerl_model::defs::{API_SERVER, MAIN_SERVER};
    dc.devices[i]
        .entities
        .iter()
        .filter_map(|e| {
            if e == API_SERVER {
                dc.api_split()
                    .then(|| "API endpoint of the main server (should be with it)".to_string())
            } else if e == MAIN_SERVER && dc.api_device() == Some(i) {
                Some("mainServer + API".to_string())
            } else {
                Some(e.clone())
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

// ----------------------------------------------------------------------------
// Sources
// ----------------------------------------------------------------------------

fn enum_combo(
    ui: &mut Ui,
    id: impl std::hash::Hash + std::fmt::Debug,
    value: &mut String,
    map: defs::EnumMap,
) -> bool {
    let mut changed = false;
    egui::ComboBox::from_id_salt(id)
        .selected_text(defs::label(map, value))
        .width(130.0)
        .show_ui(ui, |ui| {
            for (name, code) in map {
                if ui
                    .selectable_label(value == code, format!("{name} ({code})"))
                    .clicked()
                {
                    *value = code.to_string();
                    changed = true;
                }
            }
        });
    changed
}

fn sources_tab(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let Some(dc) = app.configs.dc.as_mut().map(|d| &mut d.value) else {
        ui.label("Load a DC file first.");
        return;
    };
    let mut changed = false;
    card(ui, Some("Sources"), |ui| {
        ui.label(
            RichText::new("How each source streams: policy (casting = every target worker gets every batch, round-robin = batches alternate), rate, epochs and type.")
                .color(col.text_weak),
        );
        ui.add_space(6.0);
        egui::Grid::new("sources_grid")
            .num_columns(6)
            .striped(true)
            .spacing([12.0, 8.0])
            .show(ui, |ui| {
                for h in [
                    "Source",
                    "Type",
                    "Policy",
                    "Frequency [batch/s]",
                    "Epochs",
                    "Driver args (sensor)",
                ] {
                    ui.label(RichText::new(h).strong());
                }
                ui.end_row();
                for (i, s) in dc.sources.iter_mut().enumerate() {
                    ui.label(RichText::new(&s.name).strong());
                    changed |= enum_combo(ui, ("stype", i), &mut s.source_type, SOURCE_TYPES);
                    changed |= enum_combo(ui, ("spol", i), &mut s.policy, SOURCE_POLICIES);
                    changed |= ui
                        .add(egui::TextEdit::singleline(&mut s.frequency).desired_width(70.0))
                        .changed();
                    changed |= ui
                        .add(egui::TextEdit::singleline(&mut s.epochs).desired_width(50.0))
                        .changed();
                    let sensor = s.source_type == defs::SOURCE_TYPE_SENSOR;
                    ui.add_enabled_ui(sensor, |ui| {
                        changed |= ui
                            .add(
                                egui::TextEdit::singleline(&mut s.args)
                                    .hint_text("driver=udp;port=5555")
                                    .desired_width(200.0),
                            )
                            .changed();
                    });
                    ui.end_row();
                }
            });
    });
    if changed {
        app.configs.touch(Kind::Dc);
        app.configs_changed();
    }
}

// ----------------------------------------------------------------------------
// Workers & models
// ----------------------------------------------------------------------------

fn workers_tab(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let Some(dc) = app.configs.dc.as_mut().map(|d| &mut d.value) else {
        ui.label("Load a DC file first.");
        return;
    };
    let models = dc.models();
    let model_names: Vec<(String, usize, String)> = models
        .iter()
        .enumerate()
        .map(|(i, (sha, idx))| {
            let w = &dc.workers[idx[0]].model;
            (
                sha.clone(),
                idx[0],
                format!(
                    "Model {} · {} · {}",
                    i + 1,
                    Backend::of(w).label(),
                    w.summary()
                ),
            )
        })
        .collect();
    let mut assign: Option<(usize, usize)> = None;
    card(ui, Some("Which model each worker runs"), |ui| {
        ui.label(RichText::new("Pick one of the models defined in this DC (create new architectures in NerlDesigner).").color(col.text_weak));
        ui.add_space(6.0);
        egui::Grid::new("workers_grid")
            .num_columns(5)
            .striped(true)
            .spacing([12.0, 8.0])
            .show(ui, |ui| {
                for h in ["Worker", "Client", "Model", "Backend", "model_sha"] {
                    ui.label(RichText::new(h).strong());
                }
                ui.end_row();
                for (wi, w) in dc.workers.iter().enumerate() {
                    ui.label(RichText::new(&w.name).strong());
                    let client = dc
                        .owner_client(&w.name)
                        .and_then(|ci| dc.clients.get(ci))
                        .map(|c| c.name.clone())
                        .unwrap_or_else(|| "—".into());
                    ui.label(client);
                    let sha = w.model.sha();
                    let current = model_names
                        .iter()
                        .find(|m| m.0 == sha)
                        .map(|m| m.2.clone())
                        .unwrap_or_default();
                    egui::ComboBox::from_id_salt(("wmodel", wi))
                        .selected_text(current)
                        .width(360.0)
                        .show_ui(ui, |ui| {
                            for (msha, rep, label) in &model_names {
                                if ui.selectable_label(*msha == sha, label).clicked()
                                    && *msha != sha
                                {
                                    assign = Some((wi, *rep));
                                }
                            }
                        });
                    backend_cell(ui, &w.model);
                    let short: String = sha.chars().take(14).collect();
                    ui.label(
                        RichText::new(short)
                            .monospace()
                            .size(11.0)
                            .color(col.text_faint),
                    )
                    .on_hover_text(sha);
                    ui.end_row();
                }
            });
    });
    let changed = assign.is_some();
    if let Some((wi, rep)) = assign {
        let model = dc.workers[rep].model.clone();
        dc.workers[wi].model = model;
    }
    ui.add_space(10.0);
    card(ui, Some("Models"), |ui| {
        for (sha, idx) in &models {
            let w = &dc.workers[idx[0]].model;
            ui.horizontal(|ui| {
                backend_cell(ui, w);
                ui.label(RichText::new(w.summary()).color(col.text));
                ui.label(
                    RichText::new(format!(
                        "× {}",
                        nerl_theme::text::plural(idx.len(), "worker")
                    ))
                    .color(col.text_weak),
                );
                let dtype = w.train_param_str("model_dtype");
                if !dtype.is_empty() {
                    pill(
                        ui,
                        &format!(
                            "model precision {}",
                            nerl_model::labels::value("model_dtype", &dtype.to_string())
                        ),
                        col.text_faint,
                    );
                }
                ui.label(
                    RichText::new(sha.chars().take(10).collect::<String>())
                        .monospace()
                        .size(11.0)
                        .color(col.text_faint),
                );
            });
        }
    });
    if changed {
        app.configs.touch(Kind::Dc);
        app.configs_changed();
    }
}

/// Backend pill (+ execution provider and inference-only flag for ONNX workers).
fn backend_cell(ui: &mut Ui, w: &nerl_model::Worker) {
    ui.horizontal(|ui| match Backend::of(w) {
        Backend::Torch => {
            pill(ui, "libtorch", palette::AMBER);
        }
        Backend::Onnx => {
            pill(ui, "ONNX Runtime", palette::VIOLET);
            pill(ui, &format!("EP {}", onnx_provider(w)), palette::CYAN)
                .on_hover_text("ONNX execution provider: auto | cpu | coreml | cuda");
            if onnx_inference_only(w) {
                pill(ui, "inference-only", palette::INFO)
                    .on_hover_text("Training phases do not update this worker");
            }
        }
    });
}

// ----------------------------------------------------------------------------
// Phases & data slices
// ----------------------------------------------------------------------------

fn phases_tab(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    let rows = app.csv_info.as_ref().map(|i| i.rows);
    let (sources, workers): (Vec<String>, Vec<String>) = match &app.configs.dc {
        Some(d) => (
            d.value.sources.iter().map(|s| s.name.clone()).collect(),
            d.value.workers.iter().map(|w| w.name.clone()).collect(),
        ),
        None => (Vec::new(), Vec::new()),
    };
    let Some(exp) = app.configs.exp.as_mut().map(|e| &mut e.value) else {
        ui.label("Load an experiment flow file first.");
        return;
    };
    let batch: u64 = exp.batch_size.text.trim().parse().unwrap_or(0);
    let mut changed = false;
    let mut remove_phase = None;
    note(
        ui,
        palette::INFO,
        &format!(
            "Each phase streams slices of the dataset: a source sends number of batches × batch size ({batch}) samples, from the starting sample on, to the listed workers.{}",
            rows.map(|r| format!(" The CSV has {r} rows.")).unwrap_or_default()
        ),
    );
    ui.add_space(8.0);
    let n_phases = exp.phases.len();
    for (pi, phase) in exp.phases.iter_mut().enumerate() {
        let title = format!("Phase {} · {} ({})", pi + 1, phase.name, phase.phase_type);
        card(ui, Some(&title), |ui| {
            ui.horizontal(|ui| {
                ui.label("Name");
                changed |= ui.add(egui::TextEdit::singleline(&mut phase.name).desired_width(180.0)).changed();
                ui.label("Type");
                egui::ComboBox::from_id_salt(("ptype", pi)).selected_text(phase.phase_type.clone()).show_ui(ui, |ui| {
                    for t in PHASE_TYPES {
                        changed |= ui.selectable_value(&mut phase.phase_type, t.to_string(), *t).changed();
                    }
                });
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    if ui.add_enabled(n_phases > 1, egui::Button::new(format!("{} Remove phase", nerl_theme::icons::TRASH))).clicked() {
                        remove_phase = Some(pi);
                    }
                    if ui.button("Lay out back-to-back").on_hover_text("Set the starting sample so the pieces cover consecutive, non-overlapping slices").clicked() {
                        let mut start: u64 = phase.pieces.first().and_then(|p| p.starting_sample.trim().parse().ok()).unwrap_or(0);
                        for p in &mut phase.pieces {
                            p.starting_sample = start.to_string();
                            start += p.num_of_batches.trim().parse::<u64>().unwrap_or(0) * batch;
                        }
                        changed = true;
                    }
                });
            });
            ui.add_space(4.0);
            changed |= pieces_grid(ui, pi, phase, &sources, &workers, batch, rows);
            if ui
                .button(format!("{} Add source piece", nerl_theme::icons::PLUS))
                .clicked()
            {
                phase.pieces.push(SourcePiece {
                    source_name: sources.first().cloned().unwrap_or_default(),
                    starting_sample: "0".into(),
                    num_of_batches: "100".into(),
                    workers: workers.join(","),
                    nerltensor_type: Some("float".into()),
                    ..Default::default()
                });
                changed = true;
            }
        });
        ui.add_space(8.0);
    }
    if let Some(pi) = remove_phase {
        exp.phases.remove(pi);
        changed = true;
    }
    ui.horizontal(|ui| {
        if primary_button(ui, &format!("{} Add phase", nerl_theme::icons::PLUS)).clicked() {
            let ptype = if exp
                .phases
                .last()
                .is_some_and(|p| p.phase_type == "training")
            {
                "prediction"
            } else {
                "training"
            };
            exp.phases.push(Phase {
                name: format!("{ptype}_phase_{}", exp.phases.len() + 1),
                phase_type: ptype.into(),
                ..Default::default()
            });
            changed = true;
        }
        ui.label(
            RichText::new(
                "Training phases fit the models; prediction phases produce the confusion matrices.",
            )
            .color(col.text_faint),
        );
    });
    if changed {
        app.configs.touch(Kind::Exp);
        app.configs_changed();
    }
}

fn pieces_grid(
    ui: &mut Ui,
    pi: usize,
    phase: &mut Phase,
    sources: &[String],
    workers: &[String],
    batch: u64,
    rows: Option<u64>,
) -> bool {
    let col = c(ui);
    let mut changed = false;
    let mut remove = None;
    egui::Grid::new(("pieces", pi))
        .num_columns(7)
        .striped(true)
        .spacing([10.0, 6.0])
        .show(ui, |ui| {
            for h in [
                "Source",
                "startingSample",
                "numOfBatches",
                "Workers",
                "Wire type",
                "Samples",
                "",
            ] {
                ui.label(RichText::new(h).strong().size(12.0));
            }
            ui.end_row();
            for (si, p) in phase.pieces.iter_mut().enumerate() {
                egui::ComboBox::from_id_salt(("psrc", pi, si))
                    .selected_text(p.source_name.clone())
                    .width(80.0)
                    .show_ui(ui, |ui| {
                        for s in sources {
                            changed |= ui
                                .selectable_value(&mut p.source_name, s.clone(), s)
                                .changed();
                        }
                    });
                changed |= ui
                    .add(egui::TextEdit::singleline(&mut p.starting_sample).desired_width(70.0))
                    .changed();
                changed |= ui
                    .add(egui::TextEdit::singleline(&mut p.num_of_batches).desired_width(60.0))
                    .changed();
                let selected = p.worker_list();
                let hover = p.workers.clone();
                ui.menu_button(
                    format!("{} ⌄", nerl_theme::text::plural(selected.len(), "worker")),
                    |ui| {
                        let mut set = selected.clone();
                        for w in workers {
                            let mut on = set.contains(w);
                            if ui.checkbox(&mut on, w).changed() {
                                if on {
                                    set.push(w.clone());
                                } else {
                                    set.retain(|x| x != w);
                                }
                                // Keep the DC order for stable files.
                                let ordered: Vec<String> = workers
                                    .iter()
                                    .filter(|x| set.contains(x))
                                    .cloned()
                                    .collect();
                                p.workers = ordered.join(",");
                                changed = true;
                            }
                        }
                        ui.separator();
                        if ui.button("All").clicked() {
                            p.workers = workers.join(",");
                            changed = true;
                        }
                    },
                )
                .response
                .on_hover_text(hover);
                let current = p.nerltensor_type.clone().unwrap_or_else(|| "float".into());
                egui::ComboBox::from_id_salt(("pwire", pi, si))
                    .selected_text(format!("{} ({current})", wire_label(&current)))
                    .width(130.0)
                    .show_ui(ui, |ui| {
                        for t in wire_types() {
                            if ui
                                .selectable_label(current == t, format!("{} – {t}", wire_label(t)))
                                .on_hover_text(nerltensor_help(t))
                                .clicked()
                            {
                                p.nerltensor_type = Some(t.to_string());
                                changed = true;
                            }
                        }
                    });
                let start: u64 = p.starting_sample.trim().parse().unwrap_or(0);
                let end = start + p.num_of_batches.trim().parse::<u64>().unwrap_or(0) * batch;
                let over = rows.is_some_and(|r| end > r);
                ui.label(
                    RichText::new(format!("{start} … {end}"))
                        .monospace()
                        .size(11.5)
                        .color(if over { palette::ERROR } else { col.text_weak }),
                )
                .on_hover_text(if over {
                    "beyond the end of the CSV"
                } else {
                    "sample range sent by this piece"
                });
                if ui
                    .small_button(nerl_theme::icons::X)
                    .on_hover_text("Remove piece")
                    .clicked()
                {
                    remove = Some(si);
                }
                ui.end_row();
            }
        });
    if let Some(si) = remove {
        phase.pieces.remove(si);
        changed = true;
    }
    changed
}

// ----------------------------------------------------------------------------
// Validation
// ----------------------------------------------------------------------------

fn validation_panel(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    ui.add_space(4.0);
    let errors = app
        .findings
        .iter()
        .filter(|f| f.severity == nerl_model::Severity::Error)
        .count();
    let warnings = app
        .findings
        .iter()
        .filter(|f| f.severity == nerl_model::Severity::Warning)
        .count();
    ui.horizontal(|ui| {
        ui.label(
            RichText::new("Validation")
                .strong()
                .size(15.0)
                .color(col.text),
        );
        if errors == 0 && warnings == 0 {
            pill(ui, "ready to run", palette::SUCCESS);
        } else {
            if errors > 0 {
                pill(
                    ui,
                    &nerl_theme::text::plural(errors, "error"),
                    palette::ERROR,
                );
            }
            if warnings > 0 {
                pill(
                    ui,
                    &nerl_theme::text::plural(warnings, "warning"),
                    palette::WARNING,
                );
            }
        }
    });
    ui.label(
        RichText::new(
            "Checks the files and what the run needs on this machine (dataset, model files).",
        )
        .size(11.0)
        .color(col.text_faint),
    );
    ui.add_space(6.0);
    egui::ScrollArea::vertical()
        .id_salt("findings")
        .show(ui, |ui| {
            if app.findings.is_empty() {
                ui.label(
                    RichText::new(format!(
                        "{} No problems found.",
                        nerl_theme::icons::CHECK_CIRCLE
                    ))
                    .color(super::widgets::ink(ui, palette::SUCCESS)),
                );
            }
            for f in &app.findings {
                ui.horizontal_wrapped(|ui| {
                    ui.label(
                        RichText::new(nerl_theme::icons::CIRCLE).color(severity_color(f.severity)),
                    );
                    ui.label(
                        RichText::new(format!("{} ", f.doc))
                            .monospace()
                            .size(11.0)
                            .color(col.text_faint),
                    );
                    ui.label(RichText::new(&f.message).color(col.text))
                        .on_hover_text(severity_label(f.severity));
                });
                if !f.hint.is_empty() {
                    ui.label(
                        RichText::new(format!("   ↳ {}", f.hint))
                            .size(11.5)
                            .color(col.text_weak),
                    );
                }
                ui.add_space(2.0);
            }
        });
}

#[cfg(test)]
mod tests {
    use super::hosted_entities;
    use nerl_model::defs::API_SERVER;
    use nerl_model::{Device, DistributedConfig};

    #[test]
    fn machines_list_the_api_with_the_main_server() {
        let mut dc = DistributedConfig::new_default();
        assert_eq!(
            hosted_entities(&dc, 0),
            "client_1, router_1, source_1, mainServer + API"
        );
        dc.devices.push(Device {
            name: "pc2".into(),
            ipv4: "10.0.0.2".into(),
            ..Default::default()
        });
        dc.devices[0].entities.retain(|e| e != API_SERVER);
        dc.devices[1].entities.push(API_SERVER.into());
        assert_eq!(
            hosted_entities(&dc, 0),
            "client_1, router_1, source_1, mainServer"
        );
        assert!(hosted_entities(&dc, 1).starts_with("API endpoint of the main server"));
    }
}
