//! libtorch model designer: searchable layer palette, drag-to-reorder layer
//! list with typed parameter forms, live shape inference and parameter
//! counts, a DSL code view, and the TorchScript `.pt` alternative.

use super::diagram::{self, Block};
use super::opennn::fmt_count;
use egui::{RichText, Ui};
use nerl_model::torch_spec::{self, Category, Kind, TorchLayer, CATALOG};
use nerl_model::validate::torch_input_shape;
use nerl_model::{defs, Worker};
use nerl_theme::{icons, palette, widgets as tw};
use serde_json::Value;
use std::collections::HashSet;

/// Width of the fixed columns at the right of a layer row (shape, parameter
/// count, duplicate, remove) with their spacing.
const LAYER_ROW_FIXED_W: f32 = 58.0 + 104.0 + 2.0 * 26.0 + 6.0 * 8.0;
/// Narrowest the layer list gets (it scrolls horizontally below that).
const LAYER_ROW_MIN_W: f32 = 380.0;

/// Whether the layer palette goes above the layer list (too narrow for both
/// side by side).
pub fn stack_palette(available: f32, palette_w: f32) -> bool {
    available < palette_w + 12.0 + LAYER_ROW_MIN_W
}

/// Drag payload: a palette entry or an existing row.
#[derive(Clone)]
enum Dnd {
    New(&'static str),
    Row(usize),
}

#[derive(Default)]
pub struct TorchEditor {
    search: String,
    code_view: bool,
    code: String,
    code_error: Option<String>,
    expanded: HashSet<usize>,
    selected: Option<usize>,
}

fn shape_to_string(v: Option<&Value>) -> String {
    match v {
        Some(Value::Array(a)) => a.iter().map(nerl_model::pyjson::scalar_to_string).collect::<Vec<_>>().join("x"),
        Some(other) => nerl_model::pyjson::scalar_to_string(other),
        None => String::new(),
    }
}

/// Parse `50x5` / `[50, 5]` into a JSON array of integers.
pub fn shape_value(text: &str) -> Option<Value> {
    torch_spec::parse_shape(text).map(|v| Value::Array(v.into_iter().map(Value::from).collect()))
}

impl TorchEditor {
    pub fn ui(&mut self, ui: &mut Ui, w: &mut Worker) {
        // model source
        let mut use_pt = !w.torch.pt_path.is_empty() && w.torch_model_spec.is_empty();
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Model source").strong());
            if ui.radio(!use_pt, "Layer designer").clicked() {
                use_pt = false;
                if w.torch_model_spec.is_empty() {
                    w.torch_model_spec = Worker::new_torch_default().torch_model_spec;
                }
                w.torch.pt_path.clear();
            }
            if ui.radio(use_pt, "TorchScript model file").on_hover_text("JSON key: pt_path").clicked() {
                use_pt = true;
                w.torch_model_spec.clear();
                if w.torch.pt_format.is_empty() {
                    w.torch.pt_format = "torchscript".into();
                }
            }
        });
        ui.add_space(6.0);
        if use_pt {
            self.pt_ui(ui, w);
            return;
        }
        let original = match torch_spec::parse(&w.torch_model_spec) {
            Ok(l) => l,
            Err(e) => {
                // never rebuild a spec this editor cannot read: show it as text with the error
                ui.label(
                    RichText::new(format!(
                        "{} The model layers cannot be read: {e}. Fix the text below; nothing is changed until it parses.",
                        icons::WARNING
                    ))
                    .color(palette::ERROR),
                );
                ui.add(egui::TextEdit::multiline(&mut w.torch_model_spec).code_editor().desired_rows(10).desired_width(f32::INFINITY));
                return;
            }
        };
        let mut layers = original.clone();
        // input shape (train_params.input_tensor_shape, incl. batch)
        let mut input_text = shape_to_string(w.train_params.get("input_tensor_shape"));
        let mut autofill = false;
        ui.horizontal_wrapped(|ui| {
            ui.label(RichText::new("Input tensor shape").strong()).on_hover_text(
                "Shape of one input batch, including the batch dimension, e.g. 50x1x28x28\nJSON key: train_params.input_tensor_shape",
            );
            if ui.add(egui::TextEdit::singleline(&mut input_text).desired_width(140.0).hint_text("50x5")).changed() {
                if let Some(v) = shape_value(&input_text) {
                    w.train_params.insert("input_tensor_shape".into(), v);
                }
            }
            if ui
                .button("\u{E6A2} Auto-fill input sizes")
                .on_hover_text("Set in=/features=/d_model= of every layer from the inferred incoming shape")
                .clicked()
            {
                autofill = true;
            }
            ui.toggle_value(&mut self.code_view, "</> Code view");
        });
        let input = torch_input_shape(w);
        if autofill {
            torch_spec::autofill(&mut layers, &input);
        }
        let shapes = torch_spec::infer(&layers, &input);
        // diagram
        let blocks: Vec<Block> = layers
            .iter()
            .enumerate()
            .map(|(i, l)| Block {
                title: l.name.chars().take(9).collect(),
                shape: shapes[i].output.as_ref().map(|s| torch_spec::format_shape(s)).unwrap_or_else(|| "?".into()),
                color: l.def().map(|d| diagram::torch_color(d.category)).unwrap_or(palette::ERROR),
                warn: !shapes[i].issues.is_empty(),
                note: None,
            })
            .collect();
        tw::card(ui, None, |ui| {
            if let Some(i) = diagram::show(ui, &torch_spec::format_shape(&input), &blocks, self.selected) {
                self.selected = Some(i);
                self.expanded.insert(i);
            }
            let total: u64 = shapes.iter().map(|s| s.params).sum();
            let out = shapes.last().and_then(|s| s.output.clone()).map(|s| torch_spec::format_shape(&s)).unwrap_or_else(|| "—".into());
            let n_issues: usize = shapes.iter().map(|s| s.issues.len()).sum();
            let mem = memory_estimate(w, &shapes);
            ui.horizontal_wrapped(|ui| {
                ui.label(
                    RichText::new(format!(
                        "{} layers · {} parameters · input {} → output {}",
                        layers.len(),
                        fmt_count(total),
                        torch_spec::format_shape(&input),
                        out
                    ))
                    .small()
                    .weak(),
                );
                ui.label(RichText::new(format!("· ≈ {} weights · ≈ {} activations per batch", fmt_bytes(mem.0), fmt_bytes(mem.1))).small().weak())
                    .on_hover_text("Estimate: parameters × bytes of the model precision; activations = every layer output for one batch (training keeps them for the backward pass; optimizer state such as Adam's adds about 2× the weights).");
                if n_issues > 0 {
                    tw::badge(ui, &format!("{n_issues} shape issues"), palette::WARNING);
                }
            });
        });
        ui.add_space(8.0);
        if self.code_view {
            if self.code.is_empty() || self.code_error.is_none() && torch_spec::parse(&self.code).map(|l| l != layers).unwrap_or(true) {
                self.code = torch_spec::format_multiline(&layers);
            }
            if nerl_theme::code::code_view(ui, "dsl-code", &mut self.code, nerl_theme::code::Lang::TorchDsl, true, 360.0) {
                match torch_spec::parse(&self.code) {
                    Ok(l) => {
                        layers = l;
                        self.code_error = None;
                    }
                    Err(e) => self.code_error = Some(e.to_string()),
                }
            }
            if let Some(e) = &self.code_error {
                ui.label(RichText::new(format!("\u{E4F8} {e}")).color(palette::ERROR));
            }
            ui.label(
                RichText::new("Grammar: layers separated by ';' or new lines, each name(key=value, …); shapes use x (e.g. shape=1x28x28).")
                    .small()
                    .weak(),
            );
        } else {
            // palette at a fixed width, the layer list gets the rest; when both do not fit
            // side by side the palette goes above the list
            let palette_w = (ui.available_width() * 0.36).clamp(220.0, 330.0);
            if stack_palette(ui.available_width(), palette_w) {
                ui.allocate_ui_with_layout(egui::vec2(ui.available_width(), 300.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                    self.palette(ui, &mut layers);
                });
                ui.add_space(10.0);
                self.layer_list(ui, &mut layers, &shapes);
            } else {
                ui.horizontal_top(|ui| {
                    ui.allocate_ui_with_layout(egui::vec2(palette_w, 460.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                        ui.set_width(palette_w);
                        self.palette(ui, &mut layers);
                    });
                    ui.add_space(12.0);
                    ui.vertical(|ui| {
                        ui.set_min_width((ui.available_width()).max(LAYER_ROW_MIN_W));
                        self.layer_list(ui, &mut layers, &shapes);
                    });
                });
            }
        }
        // write back only real edits: an untouched spec keeps its comments and layout
        if layers != original && (self.code_error.is_none() || !self.code_view) {
            w.torch_model_spec = torch_spec::format(&layers);
        }
    }

    fn palette(&mut self, ui: &mut Ui, layers: &mut Vec<TorchLayer>) {
        tw::caption(ui, "Layer palette");
        ui.add(egui::TextEdit::singleline(&mut self.search).hint_text("\u{E30C} search layers…").desired_width(f32::INFINITY));
        let q = self.search.to_lowercase();
        egui::ScrollArea::vertical()
            .id_salt("palette")
            .max_height(ui.available_height().clamp(160.0, 420.0))
            .auto_shrink([false, true])
            .show(ui, |ui| {
                for cat in Category::ALL {
                    let items: Vec<_> = CATALOG
                        .iter()
                        .filter(|d| d.category == cat && (q.is_empty() || d.name.contains(&q) || d.help.to_lowercase().contains(&q)))
                        .collect();
                    if items.is_empty() {
                        continue;
                    }
                    egui::CollapsingHeader::new(
                        RichText::new(cat.label())
                            .strong()
                            .color(palette::ink(nerl_theme::ThemeMode::of_ui(ui), diagram::torch_color(cat))),
                    )
                    .id_salt(("cat", cat.label()))
                    .default_open(!q.is_empty() || matches!(cat, Category::Linear | Category::Activation | Category::Convolution))
                    .show(ui, |ui| {
                        ui.horizontal_wrapped(|ui| {
                            let row_w = ui.available_width();
                            for d in items {
                                let id = ui.scope_id().with(("pal", d.name));
                                let title = nerl_model::labels::layer(d.name);
                                // a chip keeps its natural one-line width so the row wraps
                                // before it; only a chip wider than the column is truncated
                                let natural = ui.fonts_mut(|f| {
                                    f.layout_no_wrap(title.to_string(), egui::TextStyle::Small.resolve(ui.style()), egui::Color32::WHITE)
                                        .size()
                                        .x
                                }) + 2.0 * ui.spacing().button_padding.x;
                                let mode = if natural > row_w { egui::TextWrapMode::Truncate } else { egui::TextWrapMode::Extend };
                                // the drag source is a child scope, which the wrapping layout
                                // cannot measure in advance: start a new row ourselves
                                if natural.min(row_w) > ui.available_size_before_wrap().x {
                                    ui.end_row();
                                }
                                let r = ui.dnd_drag_source(id, Dnd::New(d.name), |ui| {
                                    ui.add_sized(
                                        [natural.min(row_w), ui.spacing().interact_size.y],
                                        egui::Button::new(RichText::new(title).small()).wrap_mode(mode).corner_radius(8),
                                    );
                                });
                                let r = r.response.on_hover_text(format!(
                                    "{}\n{}\nclick or drag into the list\nDSL name: {}",
                                    nerl_model::labels::layer(d.name),
                                    d.help,
                                    d.name
                                ));
                                if r.clicked() {
                                    layers.push(TorchLayer::new(d.name));
                                }
                            }
                        });
                    });
                }
            });
    }

    fn layer_list(&mut self, ui: &mut Ui, layers: &mut Vec<TorchLayer>, shapes: &[torch_spec::LayerShape]) {
        tw::caption(ui, "Layers");
        ui.label(RichText::new("Drag \u{EAE2} to reorder · right-click a layer for more").small().weak());
        let c = nerl_theme::colors(if ui.visuals().dark_mode { nerl_theme::ThemeMode::Dark } else { nerl_theme::ThemeMode::Light });
        let mut drop: Option<(Dnd, usize)> = None;
        let mut remove = None;
        let mut duplicate = None;
        let mut insert: Option<(usize, &'static str)> = None;
        let mut swap: Option<(usize, usize)> = None;
        #[allow(clippy::needless_range_loop)] // rows mutate `layers[i]` and read `shapes[i]`
        for i in 0..layers.len() {
            let def = layers[i].def();
            let col =
                palette::ink(nerl_theme::ThemeMode::of_ui(ui), def.map(|d| diagram::torch_color(d.category)).unwrap_or(palette::ERROR));
            let issues = shapes.get(i).map(|s| s.issues.clone()).unwrap_or_default();
            let frame = egui::Frame::new()
                .fill(if self.selected == Some(i) { c.accent_soft } else { c.panel })
                .stroke(egui::Stroke::new(1.0, if issues.is_empty() { c.border } else { palette::WARNING }))
                .corner_radius(9)
                .inner_margin(egui::Margin::symmetric(8, 6));
            let resp = frame
                .show(ui, |ui| {
                    ui.horizontal(|ui| {
                        let handle = ui.dnd_drag_source(ui.scope_id().with(("row", i)), Dnd::Row(i), |ui| {
                            ui.label(RichText::new("\u{EAE2}").color(c.text_faint));
                        });
                        handle.response.on_hover_text("drag to reorder");
                        ui.label(RichText::new(format!("{:>2}", i + 1)).monospace().color(col));
                        let open = self.expanded.contains(&i);
                        let title = match nerl_model::labels::layer(&layers[i].name) {
                            "" => layers[i].name.as_str(),
                            t => t,
                        };
                        // the name never runs into the fixed columns on the right
                        let name_w = (ui.available_width() - LAYER_ROW_FIXED_W).max(40.0);
                        let name_resp = ui
                            .allocate_ui(egui::vec2(name_w, 20.0), |ui| {
                                ui.add(egui::Button::selectable(open, RichText::new(title).strong().color(col)).truncate())
                            })
                            .inner;
                        if name_resp.on_hover_text(format!("{title} — {}", def.map(|d| d.help).unwrap_or("unknown layer"))).clicked() {
                            if open {
                                self.expanded.remove(&i);
                            } else {
                                self.expanded.insert(i);
                            }
                            self.selected = Some(i);
                        }
                        let args: Vec<String> =
                            layers[i].params.iter().filter(|(_, v)| !v.is_empty()).map(|(k, v)| format!("{k}={v}")).collect();
                        // fixed-width columns on the right; the parameter summary
                        // takes what is left and is truncated with an ellipsis
                        ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                            if ui.small_button("\u{E4F8}").on_hover_text("Remove").clicked() {
                                remove = Some(i);
                            }
                            if ui.small_button("\u{E1CA}").on_hover_text("Duplicate").clicked() {
                                duplicate = Some(i);
                            }
                            let (shape, params) = match shapes.get(i) {
                                Some(s) => (
                                    format!("→ {}", s.output.as_ref().map(|o| torch_spec::format_shape(o)).unwrap_or_else(|| "?".into())),
                                    if s.params > 0 { fmt_count(s.params) } else { String::new() },
                                ),
                                None => (String::new(), String::new()),
                            };
                            ui.add_sized([58.0, 18.0], egui::Label::new(RichText::new(params).small().weak()).truncate());
                            ui.add_sized([104.0, 18.0], egui::Label::new(RichText::new(shape).small().monospace()).truncate());
                            // the parameter summary only when there is room for more than an ellipsis
                            if ui.available_width() >= 36.0 && !args.is_empty() {
                                ui.with_layout(egui::Layout::left_to_right(egui::Align::Center), |ui| {
                                    ui.add(egui::Label::new(RichText::new(args.join(", ")).small().monospace().weak()).truncate())
                                        .on_hover_text(args.join(", "));
                                });
                            }
                        });
                    });
                    if self.expanded.contains(&i) {
                        param_form(ui, i, &mut layers[i]);
                    }
                    for m in &issues {
                        ui.label(RichText::new(format!("\u{E4E0} {m}")).small().color(palette::WARNING));
                    }
                })
                .response;
            let n = layers.len();
            resp.context_menu(|ui| {
                for (label, at) in [("Insert above", i), ("Insert below", i + 1)] {
                    ui.menu_button(format!("{} {label}", icons::PLUS), |ui| {
                        for cat in torch_spec::Category::ALL {
                            ui.menu_button(cat.label(), |ui| {
                                for d in torch_spec::CATALOG.iter().filter(|d| d.category == cat) {
                                    let title = match nerl_model::labels::layer(d.name) {
                                        "" => d.name,
                                        t => t,
                                    };
                                    if ui.button(title).on_hover_text(d.help).clicked() {
                                        insert = Some((at, d.name));
                                        ui.close();
                                    }
                                }
                            });
                        }
                    });
                }
                ui.separator();
                if i > 0 && ui.button(format!("{} Move up", icons::ARROW_UP)).clicked() {
                    swap = Some((i, i - 1));
                    ui.close();
                }
                if i + 1 < n && ui.button(format!("{} Move down", icons::ARROW_DOWN)).clicked() {
                    swap = Some((i, i + 1));
                    ui.close();
                }
                if ui.button(format!("{} Duplicate", icons::COPY)).clicked() {
                    duplicate = Some(i);
                    ui.close();
                }
                if ui.button(format!("{} Remove", icons::TRASH)).clicked() {
                    remove = Some(i);
                    ui.close();
                }
            });
            if let Some(p) = resp.dnd_hover_payload::<Dnd>() {
                let y = resp.rect.top();
                ui.painter().hline(resp.rect.x_range(), y - 2.0, egui::Stroke::new(2.0, c.accent_hover));
                let _ = p;
            }
            if let Some(p) = resp.dnd_release_payload::<Dnd>() {
                drop = Some(((*p).clone(), i));
            }
            ui.add_space(3.0);
        }
        // drop zone at the end
        let (_, end) = ui.dnd_drop_zone::<Dnd, ()>(
            egui::Frame::new().inner_margin(8).stroke(egui::Stroke::new(1.0, c.border)).corner_radius(9),
            |ui| {
                ui.set_min_width(ui.available_width());
                ui.label(RichText::new("\u{E20C} drop here to append").small().weak());
            },
        );
        if let Some(p) = end {
            drop = Some(((*p).clone(), layers.len()));
        }
        if let Some((payload, at)) = drop {
            match payload {
                Dnd::New(name) => layers.insert(at.min(layers.len()), TorchLayer::new(name)),
                Dnd::Row(from) if from < layers.len() => {
                    let l = layers.remove(from);
                    let to = if at > from { at - 1 } else { at };
                    layers.insert(to.min(layers.len()), l);
                }
                _ => {}
            }
            self.expanded.clear();
        }
        if let Some(i) = duplicate {
            let l = layers[i].clone();
            layers.insert(i + 1, l);
        }
        if let Some((at, name)) = insert {
            layers.insert(at.min(layers.len()), TorchLayer::new(name));
            self.expanded.clear();
            self.expanded.insert(at.min(layers.len() - 1));
            self.selected = Some(at.min(layers.len() - 1));
        }
        if let Some((a, b)) = swap {
            layers.swap(a, b);
            self.expanded.clear();
        }
        if let Some(i) = remove {
            layers.remove(i);
            self.expanded.clear();
        }
        if layers.is_empty() {
            ui.weak("Empty model — click a layer in the palette to start.");
        }
    }

    fn pt_ui(&mut self, ui: &mut Ui, w: &mut Worker) {
        crate::widgets::form_grid(ui, "pt", |ui| {
            crate::widgets::field_label(ui, "pt_path");
            ui.horizontal(|ui| {
                ui.add(egui::TextEdit::singleline(&mut w.torch.pt_path).desired_width(360.0));
                if ui.small_button("…").clicked() {
                    if let Some(p) = rfd::FileDialog::new().add_filter("TorchScript", &["pt", "pth", "ts"]).pick_file() {
                        w.torch.pt_path = p.display().to_string();
                    }
                }
            });
            ui.end_row();
            crate::widgets::field_label(ui, "pt_format");
            crate::widgets::value_combo(ui, "ptf", "pt_format", defs::TORCH_PT_FORMATS, &mut w.torch.pt_format);
            ui.end_row();
            crate::widgets::field_label(ui, "pt_checksum");
            ui.horizontal(|ui| {
                ui.add(egui::TextEdit::singleline(&mut w.torch.pt_checksum).desired_width(360.0).font(egui::TextStyle::Monospace));
                if ui
                    .small_button("compute")
                    .on_hover_text("Checksum (sha256) of the TorchScript file, as seen from this machine")
                    .clicked()
                {
                    if let Ok(bytes) = std::fs::read(&w.torch.pt_path) {
                        use sha2::Digest;
                        w.torch.pt_checksum = sha2::Sha256::digest(&bytes).iter().map(|b| format!("{b:02x}")).collect();
                    }
                }
            });
            ui.end_row();
            crate::widgets::field_label(ui, "pt_description");
            ui.add(egui::TextEdit::singleline(&mut w.torch.pt_description).desired_width(360.0));
            ui.end_row();
        });
        if !w.torch.pt_path.is_empty() && !std::path::Path::new(&w.torch.pt_path).exists() {
            ui.label(RichText::new("\u{E2CE} the file does not exist on this machine (it may exist on the worker devices)").small().weak());
        }
    }
}

/// Typed form for the parameters of one layer.
fn param_form(ui: &mut Ui, idx: usize, l: &mut TorchLayer) {
    let Some(def) = l.def() else {
        ui.label(RichText::new("Unknown layer — it is kept as written.").small().color(palette::WARNING));
        return;
    };
    egui::Grid::new(("pf", idx)).num_columns(3).spacing([10.0, 4.0]).show(ui, |ui| {
        for p in def.params {
            let req = p.default.is_none();
            ui.label(
                RichText::new(format!("{}{}", nerl_model::labels::title(&format!("dsl.{}", p.key)), if req { " *" } else { "" })).small(),
            )
            .on_hover_text(format!("{}\nDSL key: {}", p.help, p.key));
            let cur = l.params.get(p.key).cloned().unwrap_or_default();
            let default = p.default.unwrap_or("");
            let mut new: Option<String> = None;
            match p.kind {
                Kind::Bool => {
                    let mut b = if cur.is_empty() { default == "1" } else { cur == "1" || cur == "true" };
                    if ui.checkbox(&mut b, "").changed() {
                        new = Some(if b { "1".into() } else { "0".into() });
                    }
                }
                Kind::Choice(opts) => {
                    let shown = if cur.is_empty() { default.to_string() } else { cur.clone() };
                    egui::ComboBox::from_id_salt(("pc", idx, p.key)).selected_text(&shown).width(90.0).show_ui(ui, |ui| {
                        for o in opts {
                            if ui.selectable_label(shown == *o, *o).clicked() {
                                new = Some(o.to_string());
                            }
                        }
                    });
                }
                _ => {
                    let mut t = cur.clone();
                    let valid = t.is_empty()
                        || match p.kind {
                            Kind::Int => t.parse::<i64>().is_ok(),
                            Kind::Float => t.parse::<f64>().is_ok(),
                            Kind::Shape => torch_spec::parse_shape(&t).is_some(),
                            _ => true,
                        };
                    let hint = if req {
                        "required".to_string()
                    } else if default.is_empty() {
                        "auto".into()
                    } else {
                        default.to_string()
                    };
                    let ok = valid && !(req && t.is_empty());
                    if crate::widgets::text_field(ui, &mut t, 90.0, ok, &hint).changed() {
                        new = Some(t);
                    }
                }
            }
            ui.label(RichText::new(p.help).small().weak());
            if let Some(v) = new {
                if v.is_empty() || (Some(v.as_str()) == p.default && !req) {
                    l.params.shift_remove(p.key);
                } else {
                    l.params.insert(p.key.to_string(), v);
                }
            }
            ui.end_row();
        }
    });
    let unknown: Vec<String> = l.params.keys().filter(|k| !def.params.iter().any(|p| p.key == *k)).cloned().collect();
    for k in unknown {
        ui.horizontal(|ui| {
            ui.label(RichText::new(format!("unknown key {k}={}", l.params[&k])).small().color(palette::WARNING));
            if ui.small_button("remove").clicked() {
                l.params.shift_remove(&k);
            }
        });
    }
}

/// Bytes per value of the worker's model precision (`train_params.model_dtype`).
fn dtype_bytes(w: &Worker) -> u64 {
    match w.train_param_str("model_dtype").as_str() {
        "float16" | "fp16" | "half" | "bfloat16" | "bf16" => 2,
        "float64" | "fp64" | "double" => 8,
        "int8" | "uint8" => 1,
        _ => 4,
    }
}

/// (weight bytes, activation bytes for one batch) of a torch model.
fn memory_estimate(w: &Worker, shapes: &[torch_spec::LayerShape]) -> (u64, u64) {
    let b = dtype_bytes(w);
    let params: u64 = shapes.iter().map(|s| s.params).sum();
    // batch = first dimension of train_params.input_tensor_shape (else the batch size)
    let shape = shape_to_string(w.train_params.get("input_tensor_shape"));
    let batch = shape
        .split(['x', ','])
        .next()
        .and_then(|d| d.trim().parse::<u64>().ok())
        .or_else(|| w.train_param_str("batch_size").parse().ok())
        .unwrap_or(1)
        .max(1);
    let acts: u64 = shapes.iter().filter_map(|s| s.output.as_ref()).map(|o| o.iter().map(|d| (*d).max(1) as u64).product::<u64>()).sum();
    (params * b, acts * batch * b)
}

/// Human-readable byte count.
fn fmt_bytes(n: u64) -> String {
    const UNITS: [&str; 5] = ["B", "KB", "MB", "GB", "TB"];
    let mut v = n as f64;
    let mut u = 0;
    while v >= 1024.0 && u + 1 < UNITS.len() {
        v /= 1024.0;
        u += 1;
    }
    if u == 0 {
        format!("{n} B")
    } else {
        format!("{v:.1} {}", UNITS[u])
    }
}
