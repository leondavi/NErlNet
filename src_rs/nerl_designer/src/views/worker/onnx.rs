//! ONNX Runtime worker editor: model file, checksum, built-in model
//! inspector (inputs / outputs / opset) and optional training artifacts.

use super::torch::shape_value;
use crate::widgets::form_grid;
use egui::{RichText, Ui};
use indexmap::IndexMap;
use nerl_model::onnx_info::{self, OnnxInfo};
use nerl_model::{defs, OnnxArtifacts, Worker};
use nerl_theme::{icons, palette, widgets as tw};
use serde_json::Value;

#[derive(Default)]
pub struct OnnxEditor {
    info: Option<Result<OnnxInfo, String>>,
    inspected: String,
}

fn sha256_file(path: &str) -> Option<String> {
    use sha2::Digest;
    let bytes = std::fs::read(path).ok()?;
    Some(sha2::Sha256::digest(&bytes).iter().map(|b| format!("{b:02x}")).collect())
}

/// A plain message for a model file that is not on this machine.
pub fn missing_model_text(path: &str, root: &str) -> String {
    if std::path::Path::new(path).is_absolute() || root.is_empty() {
        format!("Model file not found on this machine: {path}")
    } else {
        format!("Model file not found: {path} (looked in {root}). Relative paths start at the Nerlnet folder on each device.")
    }
}

impl OnnxEditor {
    pub fn ui(&mut self, ui: &mut Ui, w: &mut Worker, root: &str) {
        let resolve = |p: &str| {
            let pb = std::path::PathBuf::from(p);
            if pb.is_absolute() || root.is_empty() {
                pb
            } else {
                std::path::Path::new(root).join(pb)
            }
        };
        tw::card(ui, Some("Model file"), |ui| {
            form_grid(ui, "onnx", |ui| {
                crate::widgets::field_label(ui, "onnx_path");
                ui.horizontal(|ui| {
                    ui.add(egui::TextEdit::singleline(&mut w.onnx_path).desired_width(380.0));
                    if ui.small_button(icons::FOLDER_OPEN).on_hover_text("Browse").clicked() {
                        if let Some(p) = rfd::FileDialog::new().add_filter("ONNX", &["onnx", "ort"]).pick_file() {
                            w.onnx_path = p.display().to_string();
                        }
                    }
                });
                ui.end_row();
                crate::widgets::field_label(ui, "onnx_fp16_path");
                ui.horizontal(|ui| {
                    ui.add(egui::TextEdit::singleline(&mut w.onnx_fp16_path).desired_width(380.0).hint_text("optional"));
                    if ui.small_button(icons::FOLDER_OPEN).on_hover_text("Browse").clicked() {
                        if let Some(p) = rfd::FileDialog::new().add_filter("ONNX", &["onnx", "ort"]).pick_file() {
                            w.onnx_fp16_path = p.display().to_string();
                        }
                    }
                });
                ui.end_row();
                crate::widgets::field_label(ui, "onnx_checksum");
                ui.horizontal(|ui| {
                    ui.add(egui::TextEdit::singleline(&mut w.onnx_checksum).desired_width(380.0).font(egui::TextStyle::Monospace));
                    if ui.small_button("compute").clicked() {
                        match sha256_file(&resolve(&w.onnx_path).display().to_string()) {
                            Some(h) => w.onnx_checksum = h,
                            None => self.info = Some(Err("cannot read the model file from this machine".into())),
                        }
                    }
                });
                ui.end_row();
            });
            ui.horizontal(|ui| {
                if tw::primary_button(ui, &format!("{} Inspect model", icons::MAGNIFYING_GLASS)).clicked()
                    || (self.inspected != w.onnx_path && self.info.is_none() && !w.onnx_path.is_empty())
                {
                    self.inspected = w.onnx_path.clone();
                    let path = resolve(&w.onnx_path);
                    self.info = Some(if path.exists() {
                        onnx_info::inspect_file(&path)
                    } else {
                        Err(missing_model_text(&w.onnx_path, root))
                    });
                }
                ui.label(RichText::new("Reads opset, inputs and outputs directly from the file.").small().weak());
            });
            match &self.info {
                Some(Ok(info)) => {
                    let info = info.clone();
                    ui.add_space(6.0);
                    ui.label(
                        RichText::new(format!(
                            "IR {} · producer {} · {} nodes · {} initializers · opset {}",
                            info.ir_version,
                            if info.producer.is_empty() { "?" } else { &info.producer },
                            info.nodes,
                            info.initializers,
                            info.opsets.iter().map(|(d, v)| format!("{d} {v}")).collect::<Vec<_>>().join(", ")
                        ))
                        .small(),
                    );
                    egui::Grid::new("onnx-io").striped(true).num_columns(4).spacing([14.0, 4.0]).show(ui, |ui| {
                        for h in ["", "name", "dtype", "shape"] {
                            ui.label(RichText::new(h).small().strong());
                        }
                        ui.end_row();
                        for (kind, list) in [("input", &info.inputs), ("output", &info.outputs)] {
                            for t in list.iter() {
                                tw::badge(ui, kind, if kind == "input" { palette::CYAN } else { palette::VIOLET });
                                ui.monospace(&t.name);
                                ui.label(&t.elem_type);
                                ui.monospace(format!("[{}]", t.dims.join(", ")));
                                ui.end_row();
                            }
                        }
                    });
                    if let Some(first) = info.inputs.first() {
                        if ui.button(format!("{} Use the first input/output for training", icons::ARROW_DOWN)).clicked() {
                            let batch = w.train_param_str("batch_size");
                            let dims: Vec<String> = first
                                .dims
                                .iter()
                                .enumerate()
                                .map(|(i, d)| {
                                    if d.parse::<u64>().is_ok() {
                                        d.clone()
                                    } else if i == 0 && !batch.is_empty() {
                                        batch.clone()
                                    } else {
                                        "1".into()
                                    }
                                })
                                .collect();
                            if let Some(v) = shape_value(&dims.join("x")) {
                                w.train_params.insert("input_tensor_shape".into(), v);
                            }
                            w.train_params.insert("input_name".into(), Value::from(first.name.clone()));
                            if let Some(o) = info.outputs.first() {
                                w.train_params.insert("output_name".into(), Value::from(o.name.clone()));
                            }
                        }
                    }
                }
                Some(Err(e)) => {
                    let ink = palette::ink(nerl_theme::ThemeMode::of_ui(ui), palette::WARNING);
                    ui.label(RichText::new(format!("{} {e}", icons::WARNING)).small().color(ink));
                }
                None => {}
            }
        });
        ui.add_space(10.0);
        tw::card(ui, Some("Training artifacts (optional)"), |ui| artifacts_ui(ui, w));
    }
}

/// Standard file names inside an artifacts folder (`onnx_artifact_params/2`).
const DIR_FILES: &[(&str, &str)] = &[
    ("training_model", "training_model.onnx"),
    ("eval_model", "eval_model.onnx"),
    ("optimizer_model", "optimizer_model.onnx"),
    ("checkpoint", "checkpoint"),
];

/// The folder shared by every listed file (empty when they differ).
fn common_folder(files: &IndexMap<String, String>) -> String {
    let parents: Vec<&str> =
        files.values().filter(|v| !v.trim().is_empty()).map(|v| v.trim().rsplit_once('/').map(|x| x.0).unwrap_or("")).collect();
    match parents.first() {
        Some(first) if parents.iter().all(|p| p == first) => first.to_string(),
        _ => String::new(),
    }
}

/// The artifact files of a folder.
fn files_in(dir: &str) -> IndexMap<String, String> {
    let dir = dir.trim().trim_end_matches('/');
    DIR_FILES.iter().map(|(k, f)| (k.to_string(), if dir.is_empty() { String::new() } else { format!("{dir}/{f}") })).collect()
}

/// Training artifacts: off, a folder, or the files one by one. Each form is
/// written back as it is shown.
fn artifacts_ui(ui: &mut Ui, w: &mut Worker) {
    let mut on = w.onnx_training_artifacts.is_some();
    if ui.checkbox(&mut on, "This worker trains with ONNX Runtime training artifacts").changed() {
        w.onnx_training_artifacts = on.then(|| OnnxArtifacts::Directory(String::new()));
    }
    let Some(art) = w.onnx_training_artifacts.as_mut() else {
        ui.label(
            RichText::new(format!(
                "{} Inference only: without training artifacts (and a training-enabled ONNX Runtime build) the worker skips training phases and only predicts.",
                icons::INFO
            ))
            .small()
            .color(palette::INFO),
        );
        return;
    };
    let is_dir = matches!(art, OnnxArtifacts::Directory(_));
    ui.horizontal(|ui| {
        ui.label(RichText::new("Given as").small().weak());
        if ui
            .selectable_label(is_dir, format!("{} Directory", icons::FOLDER_OPEN))
            .on_hover_text("One folder with the four generated files")
            .clicked()
            && !is_dir
        {
            let dir = match art {
                OnnxArtifacts::Files(f) => common_folder(f),
                OnnxArtifacts::Directory(d) => d.clone(),
            };
            *art = OnnxArtifacts::Directory(dir);
        }
        if ui.selectable_label(!is_dir, "Explicit files").on_hover_text("Each artifact file on its own").clicked() && is_dir {
            let files = match art {
                OnnxArtifacts::Directory(d) => files_in(d),
                OnnxArtifacts::Files(f) => f.clone(),
            };
            *art = OnnxArtifacts::Files(files);
        }
    });
    ui.add_space(4.0);
    match art {
        OnnxArtifacts::Directory(dir) => {
            form_grid(ui, "artifacts-dir", |ui| {
                crate::widgets::field_label(ui, "onnx_training_artifacts.directory");
                ui.horizontal(|ui| {
                    let missing = dir.trim().is_empty();
                    crate::widgets::text_field(ui, dir, 320.0, !missing, &crate::widgets::example("onnx_training_artifacts.directory"));
                    if ui.small_button(icons::FOLDER_OPEN).on_hover_text("Browse").clicked() {
                        if let Some(p) = rfd::FileDialog::new().pick_folder() {
                            *dir = p.display().to_string();
                        }
                    }
                });
                ui.end_row();
            });
            ui.label(
                RichText::new(
                    "The devices read training_model.onnx, eval_model.onnx, optimizer_model.onnx and checkpoint from this folder.",
                )
                .small()
                .weak(),
            );
        }
        OnnxArtifacts::Files(files) => {
            form_grid(ui, "artifacts", |ui| {
                for (k, _) in defs::ONNX_TRAINING_ARTIFACTS {
                    crate::widgets::field_label(ui, k);
                    ui.horizontal(|ui| {
                        let mut v = files.get(*k).cloned().unwrap_or_default();
                        let optional = *k == "eval_model";
                        let missing = v.trim().is_empty() && !optional;
                        let hint = if optional { "optional (needed to predict after training)" } else { "required" };
                        if crate::widgets::text_field(ui, &mut v, 320.0, !missing, hint).changed() {
                            files.insert(k.to_string(), v);
                        }
                        if ui.small_button(icons::FOLDER_OPEN).on_hover_text("Browse").clicked() {
                            if let Some(p) = rfd::FileDialog::new().pick_file() {
                                files.insert(k.to_string(), p.display().to_string());
                            }
                        }
                    });
                    ui.end_row();
                }
            });
        }
    }
    ui.label(RichText::new("Generate them with onnxruntime.training.artifacts.generate_artifacts from the exported model.").small().weak());
}
