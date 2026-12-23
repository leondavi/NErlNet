//! ONNX Runtime worker editor: model file, checksum, built-in model
//! inspector (inputs / outputs / opset) and optional training artifacts.

use super::torch::shape_value;
use crate::widgets::form_grid;
use egui::{RichText, Ui};
use nerl_model::onnx_info::{self, OnnxInfo};
use nerl_model::{defs, Worker};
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
                    self.info = Some(onnx_info::inspect_file(&resolve(&w.onnx_path)));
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
                    ui.label(RichText::new(format!("{} {e}", icons::WARNING)).small().color(palette::WARNING));
                }
                None => {}
            }
        });
        ui.add_space(10.0);
        tw::card(ui, Some("Training artifacts (optional)"), |ui| {
            let mut on = w.has_training_artifacts || !w.onnx_training_artifacts.is_empty();
            if ui.checkbox(&mut on, "This worker trains with ONNX Runtime training artifacts").changed() {
                w.has_training_artifacts = on;
                if !on {
                    w.onnx_training_artifacts.clear();
                }
            }
            if !on {
                ui.label(RichText::new(format!("{} Inference only: without training artifacts (and a training-enabled ONNX Runtime build) the worker skips training phases and only predicts.", icons::INFO)).small().color(palette::INFO));
                return;
            }
            form_grid(ui, "artifacts", |ui| {
                for (k, help) in defs::ONNX_TRAINING_ARTIFACTS {
                    let _ = help;
                    crate::widgets::field_label(ui, k);
                    ui.horizontal(|ui| {
                        let mut v = w.onnx_training_artifacts.get(*k).cloned().unwrap_or_default();
                        let missing = v.trim().is_empty();
                        if crate::widgets::text_field(ui, &mut v, 320.0, !missing, "required").changed() {
                            w.onnx_training_artifacts.insert(k.to_string(), v.clone());
                        }
                        if ui.small_button(icons::FOLDER_OPEN).clicked() {
                            if let Some(p) = rfd::FileDialog::new().pick_file() {
                                w.onnx_training_artifacts.insert(k.to_string(), p.display().to_string());
                            }
                        }
                    });
                    ui.end_row();
                }
            });
            ui.label(
                RichText::new("Generate them with onnxruntime.training.artifacts.generate_artifacts from the exported model.")
                    .small()
                    .weak(),
            );
        });
    }
}
