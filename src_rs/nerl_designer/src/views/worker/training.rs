//! Training settings of a worker, as grouped cards with friendly labels:
//! optimizer, learning-rate schedule (with a live preview), loss,
//! regularisation & stability, precision & device, data shapes and
//! initialisation. Values are written back to `train_params` keeping the JSON
//! type each key already had.

use super::torch::shape_value;
use crate::widgets::{self, enum_combo, field_label, form_grid, text_field, value_combo};
use egui::{RichText, Ui};
use nerl_model::{defs, labels, Worker};
use nerl_theme::{palette, widgets as tw};
use serde_json::Value;

/// Legacy OpenNN training fields (shown until the worker is converted).
pub fn opennn_training(ui: &mut Ui, w: &mut Worker) {
    form_grid(ui, "train", |ui| {
        field_label(ui, "modelType");
        enum_combo(ui, "mt", defs::MODEL_TYPES, &mut w.model_type);
        ui.end_row();
        field_label(ui, "modelArgs");
        ui.add(egui::TextEdit::singleline(&mut w.model_args).desired_width(280.0).hint_text("e.g. k=0.5,alpha=0.4"));
        ui.end_row();
        field_label(ui, "optimizer");
        enum_combo(ui, "opt", defs::OPTIMIZERS, &mut w.optimizer);
        ui.end_row();
        field_label(ui, "optimizerArgs");
        ui.add(egui::TextEdit::singleline(&mut w.optimizer_args).desired_width(280.0));
        ui.end_row();
        field_label(ui, "lossMethod");
        enum_combo(ui, "loss", defs::LOSS_METHODS, &mut w.loss_method);
        ui.end_row();
        field_label(ui, "lossArgs");
        ui.add(egui::TextEdit::singleline(&mut w.loss_args).desired_width(280.0).hint_text(widgets::example("lossArgs")));
        ui.end_row();
        field_label(ui, "lr");
        widgets::checked_field(ui, &mut w.lr, 120.0, widgets::positive_float, &widgets::example("lr"));
        ui.end_row();
        field_label(ui, "train.epochs");
        widgets::checked_field(ui, &mut w.epochs, 120.0, widgets::positive_int, &widgets::example("train.epochs"));
        ui.end_row();
    });
}

/// Write `text` back keeping the JSON type the key already had.
/// Rewrite `key` inside an `optimizer_args` / `lr_scheduler_args` list when it
/// is defined there (those entries win over flat keys). Returns `true` if done.
fn set_in_args(w: &mut Worker, key: &str, text: &str) -> bool {
    for args in ["optimizer_args", "lr_scheduler_args"] {
        let Some(Value::String(list)) = w.train_params.get(args) else { continue };
        let entries: Vec<String> = list.split([',', ';']).map(|e| e.trim().to_string()).filter(|e| !e.is_empty()).collect();
        if !entries.iter().any(|e| e.split_once('=').is_some_and(|(k, _)| k.trim() == key)) {
            continue;
        }
        let kept: Vec<String> = entries
            .into_iter()
            .filter_map(|e| match e.split_once('=') {
                Some((k, _)) if k.trim() == key => (!text.is_empty()).then(|| format!("{key}={text}")),
                _ => Some(e),
            })
            .collect();
        w.train_params.insert(args.into(), Value::String(kept.join(",")));
        return true;
    }
    false
}

fn set_param(w: &mut Worker, key: &str, text: &str, shape: bool) {
    if set_in_args(w, key, text) {
        return;
    }
    if text.is_empty() {
        w.train_params.shift_remove(key);
        return;
    }
    let v = if shape {
        shape_value(text).unwrap_or_else(|| Value::from(text))
    } else {
        match w.train_params.get(key) {
            Some(Value::Number(_)) => {
                text.parse::<i64>().map(Value::from).or_else(|_| text.parse::<f64>().map(Value::from)).unwrap_or_else(|_| Value::from(text))
            }
            Some(Value::Bool(_)) => Value::Bool(text.eq_ignore_ascii_case("true")),
            _ => Value::from(text),
        }
    };
    w.train_params.insert(key.to_string(), v);
}

/// A parameter's current text: `optimizer_args` / `lr_scheduler_args` entries
/// win over flat keys, and aliases (wd, epsilon) are read too.
fn get(w: &Worker, key: &str) -> String {
    // shapes stored as JSON arrays are edited as "50x1x28x28"
    if let Some(Value::Array(a)) = w.train_params.get(key) {
        return a.iter().map(nerl_model::pyjson::scalar_to_string).collect::<Vec<_>>().join("x");
    }
    nerl_model::validate::torch_param(w, key)
}

/// What a parameter must parse as / how it is edited.
#[derive(Clone, Copy)]
enum Kind {
    Float,
    Int,
    Shape,
    Text,
    Bool,
    Choice(&'static [&'static str]),
}

/// One labelled text row of the form grid.
fn text_row(ui: &mut Ui, w: &mut Worker, key: &str, label_key: &str, kind: Kind) {
    if let Kind::Choice(c) = kind {
        return choice_row(ui, w, key, c);
    }
    field_label(ui, label_key);
    if let Kind::Bool = kind {
        let mut on = matches!(get(w, key).to_ascii_lowercase().as_str(), "true" | "1" | "yes");
        if ui.checkbox(&mut on, "").on_hover_text(labels::tooltip(label_key)).changed() {
            set_param(w, key, if on { "true" } else { "false" }, false);
        }
        ui.end_row();
        return;
    }
    let mut t = get(w, key);
    let ok = t.is_empty()
        || match kind {
            Kind::Float => t.parse::<f64>().is_ok(),
            Kind::Int => t.parse::<u64>().is_ok(),
            Kind::Shape => nerl_model::torch_spec::parse_shape(&t).is_some(),
            Kind::Text | Kind::Bool | Kind::Choice(_) => true,
        };
    if text_field(ui, &mut t, 150.0, ok, &widgets::example(label_key)).changed() {
        set_param(w, key, &t, matches!(kind, Kind::Shape));
    }
    ui.end_row();
}

/// Default of a parameter when it is absent (shown, not written).
fn param_default(key: &str) -> &'static str {
    match key {
        "lr_scheduler" => "none",
        "lr_scheduler_step" => "batch",
        _ => defs::TORCH_TRAIN_PARAMS.iter().chain(defs::ONNX_TRAIN_PARAMS).find(|x| x.0 == key).map(|x| x.2).unwrap_or(""),
    }
}

/// One labelled choice row of the form grid (absent keys show their default).
fn choice_row(ui: &mut Ui, w: &mut Worker, key: &str, choices: &[&str]) {
    field_label(ui, key);
    let mut t = get(w, key);
    let absent = t.is_empty();
    if absent {
        t = param_default(key).to_string();
    }
    // combo and the "default" note share the control cell (a third grid column made
    // the grid wider than its card)
    ui.horizontal(|ui| {
        let r = value_combo(ui, ("tp", key), key, choices, &mut t);
        if absent && !r.changed() {
            ui.label(RichText::new("default").small().weak());
        }
        if r.changed() {
            set_param(w, key, &t, false);
        }
    });
    ui.end_row();
}

/// Hyper-parameters of each optimizer (keys of `src_cpp/torchBridge/Readme.md`).
fn optimizer_params(opt: &str) -> &'static [(&'static str, &'static str, Kind)] {
    use Kind::*;
    const B: (&str, &str, Kind) = ("betas", "betas", Text);
    const E: (&str, &str, Kind) = ("eps", "eps", Float);
    const WD: (&str, &str, Kind) = ("weight_decay", "weight_decay", Float);
    match opt {
        "sgd" => &[("momentum", "momentum", Float), ("dampening", "dampening", Float), ("nesterov", "nesterov", Bool), WD],
        "adam" | "adamw" => &[B, E, WD, ("amsgrad", "amsgrad", Bool)],
        "rmsprop" => &[("alpha", "opt.alpha", Float), E, ("momentum", "momentum", Float), ("centered", "centered", Bool), WD],
        "adagrad" => &[("lr_decay", "lr_decay", Float), ("initial_accumulator_value", "initial_accumulator_value", Float), E, WD],
        "lbfgs" => &[
            ("history_size", "history_size", Int),
            ("max_iter", "max_iter", Int),
            ("line_search_fn", "line_search_fn", Choice(&["none", "strong_wolfe"])),
        ],
        "adamax" => &[B, E, WD],
        "nadam" => &[B, E, WD, ("momentum_decay", "momentum_decay", Float), ("decoupled_weight_decay", "decoupled_weight_decay", Bool)],
        "radam" => &[B, E, WD, ("decoupled_weight_decay", "decoupled_weight_decay", Bool)],
        "adadelta" => &[("rho", "rho", Float), E, WD],
        "lion" => &[B, WD],
        _ => &[],
    }
}

/// Parameters of each learning-rate schedule.
fn schedule_params(s: &str) -> &'static [(&'static str, Kind)] {
    use Kind::*;
    match s {
        "step" => &[("step_size", Int), ("gamma", Float)],
        "multistep" => &[("milestones", Text), ("gamma", Float)],
        "exponential" => &[("gamma", Float)],
        "cosine" => &[("t_max", Int), ("eta_min", Float)],
        "cosine_warm_restarts" => &[("t_0", Int), ("t_mult", Int), ("eta_min", Float)],
        "onecycle" => &[("total_steps", Int), ("max_lr", Float), ("pct_start", Float), ("div_factor", Float), ("final_div_factor", Float)],
        "plateau" => &[("factor", Float), ("patience", Int), ("threshold", Float), ("min_lr", Float)],
        _ => &[],
    }
}

fn optimizer_help(opt: &str) -> &'static str {
    match opt {
        "sgd" => "Classic gradient descent; add momentum for faster convergence.",
        "adam" => "Adaptive moments; a strong default for most models.",
        "adamw" => "Adam with decoupled weight decay; preferred for transformers.",
        "rmsprop" => "Adaptive learning rate per weight; good for recurrent networks.",
        "adagrad" => "Accumulates squared gradients; suits sparse features.",
        "lbfgs" => "Quasi-Newton optimizer for small models; use a learning rate around 0.1–1.",
        "adamax" => "Adam variant based on the infinity norm.",
        "nadam" => "Adam with Nesterov momentum.",
        "radam" => "Rectified Adam; stable without a warm-up.",
        "adadelta" => "Adaptive method; a learning rate around 1.0 is typical.",
        "lion" => "Sign-based and memory efficient; use a learning rate 3–10× smaller than Adam.",
        _ => "",
    }
}

/// Schedule parameters for the preview (defaults as in the torch bridge).
struct Sched {
    kind: String,
    base: f64,
    warmup: usize,
    p: std::collections::HashMap<&'static str, f64>,
    milestones: Vec<usize>,
}

impl Sched {
    fn from(w: &Worker) -> Sched {
        let mut p = std::collections::HashMap::new();
        for k in [
            "step_size",
            "gamma",
            "t_max",
            "eta_min",
            "t_0",
            "t_mult",
            "total_steps",
            "max_lr",
            "pct_start",
            "div_factor",
            "final_div_factor",
        ] {
            if let Ok(v) = get(w, k).parse::<f64>() {
                p.insert(k, v);
            }
        }
        Sched {
            kind: get(w, "lr_scheduler"),
            base: get(w, "lr").parse().unwrap_or(0.001),
            warmup: get(w, "warmup_steps").parse().unwrap_or(0),
            milestones: get(w, "milestones").split(['x', ',']).filter_map(|m| m.trim().parse().ok()).collect(),
            p,
        }
    }

    fn g(&self, k: &str, d: f64) -> f64 {
        self.p.get(k).copied().unwrap_or(d)
    }

    /// Steps shown in the preview.
    fn horizon(&self) -> usize {
        match self.kind.as_str() {
            "onecycle" => self.g("total_steps", 200.0) as usize,
            "cosine" => (2.0 * self.g("t_max", 100.0)) as usize,
            _ => 200,
        }
        .clamp(10, 5000)
    }

    /// Learning rate at step `t` (torch formulas; warm-up multiplies).
    fn lr(&self, t: usize) -> f64 {
        let b = self.base;
        let tf = t as f64;
        let pi = std::f64::consts::PI;
        let v = match self.kind.as_str() {
            "step" => b * self.g("gamma", 0.1).powf((tf / self.g("step_size", 30.0).max(1.0)).floor()),
            "multistep" => b * self.g("gamma", 0.1).powi(self.milestones.iter().filter(|m| **m <= t).count() as i32),
            "exponential" => b * self.g("gamma", 0.95).powf(tf),
            "cosine" => {
                let (em, tm) = (self.g("eta_min", 0.0), self.g("t_max", 100.0).max(1.0));
                em + (b - em) * (1.0 + (pi * tf / tm).cos()) / 2.0
            }
            "cosine_warm_restarts" => {
                let (em, t0, tmult) = (self.g("eta_min", 0.0), self.g("t_0", 50.0).max(1.0), self.g("t_mult", 1.0).max(1.0));
                let (tcur, ti) = if tmult == 1.0 {
                    (tf % t0, t0)
                } else {
                    let n = ((tf / t0) * (tmult - 1.0) + 1.0).log(tmult).floor();
                    (tf - t0 * (tmult.powf(n) - 1.0) / (tmult - 1.0), t0 * tmult.powf(n))
                };
                em + (b - em) * (1.0 + (pi * tcur / ti).cos()) / 2.0
            }
            "onecycle" => {
                let total = self.g("total_steps", 200.0).max(2.0);
                let max_lr = self.g("max_lr", b);
                let initial = max_lr / self.g("div_factor", 25.0);
                let min_lr = initial / self.g("final_div_factor", 1e4);
                let up = self.g("pct_start", 0.3) * total - 1.0;
                let anneal = |start: f64, end: f64, pct: f64| end + (start - end) / 2.0 * (1.0 + (pi * pct).cos());
                if tf <= up {
                    anneal(initial, max_lr, tf / up.max(1.0))
                } else {
                    anneal(max_lr, min_lr, (tf - up) / (total - 1.0 - up).max(1.0))
                }
            }
            _ => b, // none, linear_warmup, plateau (loss driven: constant in the preview)
        };
        if self.warmup > 0 && t < self.warmup {
            v * (t + 1) as f64 / self.warmup as f64
        } else {
            v
        }
    }
}

/// libtorch training settings as grouped cards.
pub fn torch_training(ui: &mut Ui, w: &mut Worker, dc_batch: Option<&str>) {
    let dc_batch = dc_batch.map(str::to_string);
    let wide = ui.available_width() > 900.0;
    let cols = if wide { 2 } else { 1 };
    let mut cards: Vec<Card<'_>> = Vec::new();
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Optimizer"), |ui| {
            form_grid(ui, "opt", |ui| {
                choice_row(ui, w, "optimizer", defs::TORCH_OPTIMIZERS);
                text_row(ui, w, "lr", "lr", Kind::Float);
                text_row(ui, w, "epochs", "train.epochs", Kind::Int);
                let opt = get(w, "optimizer");
                for (k, label, kind) in optimizer_params(&opt) {
                    text_row(ui, w, k, label, *kind);
                }
            });
            let opt = get(w, "optimizer");
            ui.label(RichText::new(optimizer_help(&opt)).small().weak());
        });
    }));
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Learning-rate schedule"), |ui| {
            form_grid(ui, "sched", |ui| {
                choice_row(ui, w, "lr_scheduler", defs::TORCH_LR_SCHEDULERS);
                let sched = get(w, "lr_scheduler");
                for (k, kind) in schedule_params(&sched) {
                    text_row(ui, w, k, k, *kind);
                }
                text_row(ui, w, "warmup_steps", "warmup_steps", Kind::Int);
                choice_row(ui, w, "lr_scheduler_step", &["batch", "epoch"]);
            });
            let unit = if get(w, "lr_scheduler_step") == "epoch" { "epochs" } else { "batches" };
            ui.label(RichText::new(format!("Step counts are in {unit} (schedule step).")).small().weak());
            let sc = Sched::from(w);
            let n = sc.horizon();
            let pts: Vec<f32> = (0..n).map(|t| sc.lr(t) as f32).collect();
            let (rect, _) = ui.allocate_exact_size(egui::vec2(ui.available_width().clamp(60.0, 420.0), 70.0), egui::Sense::hover());
            nerl_theme::paint::sparkline(ui.painter(), rect, &pts, palette::CYAN);
            let peak = pts.iter().cloned().fold(0.0f32, f32::max);
            let note = if sc.kind == "plateau" { " · reduces when the training loss stops improving" } else { "" };
            ui.label(
                RichText::new(format!("Preview over {n} {unit} · peak {}{note}", nerl_theme::text::plain_number(peak as f64)))
                    .small()
                    .weak(),
            );
        });
    }));
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Loss"), |ui| {
            form_grid(ui, "loss", |ui| {
                choice_row(ui, w, "loss", defs::TORCH_LOSSES);
                let loss = get(w, "loss");
                if loss == "cross_entropy" || loss.is_empty() {
                    text_row(ui, w, "label_smoothing", "label_smoothing", Kind::Float);
                }
                if loss == "cross_entropy" || loss == "nll" || loss.is_empty() {
                    text_row(ui, w, "class_weights", "class_weights", Kind::Text);
                }
            });
            if get(w, "loss") == "nll" && !w.torch_model_spec.contains("log_softmax") && !w.torch_model_spec.is_empty() {
                ui.label(RichText::new("Negative log-likelihood expects a log-softmax output layer.").small().color(palette::WARNING));
            }
        });
    }));
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Regularization & stability"), |ui| {
            form_grid(ui, "reg", |ui| {
                if !optimizer_params(&get(w, "optimizer")).iter().any(|(k, _, _)| *k == "weight_decay") {
                    text_row(ui, w, "weight_decay", "weight_decay", Kind::Float);
                }
                // max_grad_norm and grad_clip are aliases: edit whichever exists
                let clip_key = if w.train_params.contains_key("grad_clip") { "grad_clip" } else { "max_grad_norm" };
                text_row(ui, w, clip_key, "max_grad_norm", Kind::Float);
                text_row(ui, w, "grad_accum_steps", "grad_accum_steps", Kind::Int);
                text_row(ui, w, "fl_reset_optimizer", "fl_reset_optimizer", Kind::Bool);
            });
        });
    }));
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Precision & device"), |ui| {
            form_grid(ui, "dev", |ui| {
                choice_row(ui, w, "device", defs::TORCH_DEVICES);
                choice_row(ui, w, "model_dtype", defs::TORCH_MODEL_DTYPES);
                text_row(ui, w, "num_threads", "num_threads", Kind::Int);
                text_row(ui, w, "input_scale", "input_scale", Kind::Float);
            });
        });
    }));
    cards.push(Box::new(move |ui, w| {
        tw::card_full(ui, Some("Data shapes"), |ui| {
            form_grid(ui, "shapes", |ui| {
                text_row(ui, w, "batch_size", "batch_size", Kind::Int);
                text_row(ui, w, "input_tensor_shape", "input_tensor_shape", Kind::Shape);
                text_row(ui, w, "labels_shape", "labels_shape", Kind::Shape);
                text_row(ui, w, "labels_offset", "labels_offset", Kind::Text);
            });
            if let (Some(b), tb) = (dc_batch.as_deref(), get(w, "batch_size")) {
                if !tb.is_empty() && b != tb {
                    ui.label(
                        RichText::new(format!("Batch size {tb} differs from the cluster batch size {b}.")).small().color(palette::WARNING),
                    );
                }
            }
        });
    }));
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Initialization"), |ui| {
            form_grid(ui, "init", |ui| {
                choice_row(ui, w, "w_init_rand", &["True", "False"]);
                choice_row(ui, w, "init", defs::TORCH_INITS);
            });
        });
    }));
    grid(ui, w, cols, cards);
    custom_params(ui, w, &known_torch_keys());
}

fn known_torch_keys() -> Vec<&'static str> {
    let mut k: Vec<&str> = defs::TORCH_TRAIN_PARAMS.iter().map(|x| x.0).collect();
    k.extend([
        "lr_scheduler",
        "lr_scheduler_step",
        "warmup_steps",
        "grad_accum_steps",
        "label_smoothing",
        "class_weights",
        "init",
        "input_scale",
        "max_grad_norm",
        "grad_clip",
        "fl_reset_optimizer",
    ]);
    for o in defs::TORCH_OPTIMIZERS {
        k.extend(optimizer_params(o).iter().map(|x| x.0));
    }
    for s in defs::TORCH_LR_SCHEDULERS {
        k.extend(schedule_params(s).iter().map(|x| x.0));
    }
    k
}

/// ONNX Runtime settings as grouped cards.
pub fn onnx_training(ui: &mut Ui, w: &mut Worker, dc_batch: Option<&str>) {
    let dc_batch = dc_batch.map(str::to_string);
    let cols = if ui.available_width() > 900.0 { 2 } else { 1 };
    let mut cards: Vec<Card<'_>> = Vec::new();
    cards.push(Box::new(|ui, w| {
        tw::card_full(ui, Some("Runtime"), |ui| {
            form_grid(ui, "rt", |ui| {
                choice_row(ui, w, "execution_provider", defs::ONNX_EXECUTION_PROVIDERS);
                choice_row(ui, w, "graph_optimization", defs::ONNX_GRAPH_OPTIMIZATION);
                text_row(ui, w, "intra_op_threads", "intra_op_threads", Kind::Int);
                text_row(ui, w, "inter_op_threads", "inter_op_threads", Kind::Int);
                choice_row(ui, w, "model_dtype", defs::TORCH_MODEL_DTYPES);
            });
        });
    }));
    cards.push(Box::new(move |ui, w| {
        tw::card_full(ui, Some("Model inputs & outputs"), |ui| {
            form_grid(ui, "io", |ui| {
                text_row(ui, w, "input_name", "input_name", Kind::Text);
                text_row(ui, w, "output_name", "output_name", Kind::Text);
                text_row(ui, w, "batch_size", "batch_size", Kind::Int);
                text_row(ui, w, "input_tensor_shape", "input_tensor_shape", Kind::Shape);
                text_row(ui, w, "labels_shape", "labels_shape", Kind::Shape);
                text_row(ui, w, "labels_offset", "labels_offset", Kind::Text);
                text_row(ui, w, "lr", "lr", Kind::Float);
            });
            if let (Some(b), tb) = (dc_batch.as_deref(), get(w, "batch_size")) {
                if !tb.is_empty() && b != tb {
                    ui.label(
                        RichText::new(format!("Batch size {tb} differs from the cluster batch size {b}.")).small().color(palette::WARNING),
                    );
                }
            }
        });
    }));
    grid(ui, w, cols, cards);
    let known: Vec<&str> = defs::ONNX_TRAIN_PARAMS.iter().map(|x| x.0).collect();
    custom_params(ui, w, &known);
}

/// One card of the form: draws into a column and edits the worker.
type Card<'a> = Box<dyn FnOnce(&mut Ui, &mut Worker) + 'a>;

/// Lay out cards in `cols` equal columns.
fn grid(ui: &mut Ui, w: &mut Worker, cols: usize, cards: Vec<Card>) {
    let mut it = cards.into_iter();
    loop {
        let row: Vec<_> = it.by_ref().take(cols).collect();
        if row.is_empty() {
            break;
        }
        ui.columns(cols, |c| {
            for (i, card) in row.into_iter().enumerate() {
                card(&mut c[i], w);
            }
        });
        ui.add_space(8.0);
    }
}

/// Keys not covered by the forms, editable as raw JSON.
fn custom_params(ui: &mut Ui, w: &mut Worker, known: &[&str]) {
    let custom: Vec<String> = w.train_params.keys().filter(|k| !known.contains(&k.as_str())).cloned().collect();
    egui::CollapsingHeader::new(format!("Additional settings ({})", custom.len())).show(ui, |ui| {
        ui.label(RichText::new("Settings without a form above, edited as JSON values.").small().weak());
        for k in custom {
            ui.horizontal(|ui| {
                ui.label(labels::title(&k)).on_hover_text(labels::tooltip(&k));
                let mut t = w.train_params[&k].to_string();
                if ui.add(egui::TextEdit::singleline(&mut t).font(egui::TextStyle::Monospace).desired_width(260.0)).changed() {
                    let v = serde_json::from_str(&t).unwrap_or(Value::from(t));
                    w.train_params.insert(k.clone(), v);
                }
                if ui.small_button(nerl_theme::icons::TRASH).on_hover_text("Remove").clicked() {
                    w.train_params.shift_remove(&k);
                }
            });
        }
        if ui.small_button(format!("{} Add setting", nerl_theme::icons::PLUS)).clicked() {
            let mut i = 1;
            while w.train_params.contains_key(&format!("param{i}")) {
                i += 1;
            }
            w.train_params.insert(format!("param{i}"), Value::from(""));
        }
    });
}

/// Legacy distributed fields (`distributedSystemType/Args/Token`).
pub fn legacy_distribution(ui: &mut Ui, w: &mut Worker, seed: u64) {
    form_grid(ui, "dist", |ui| {
        field_label(ui, "distributedSystemType");
        widgets::code_combo(ui, "dst", "distributedSystemType", defs::DISTRIBUTED_SYSTEM_TYPES, &mut w.distributed_system_type);
        ui.end_row();
        field_label(ui, "distributedSystemToken");
        ui.horizontal(|ui| {
            let ok =
                w.distributed_system_type == "0" || w.distributed_system_type == "7" || w.distributed_system_token.chars().count() == 5;
            text_field(ui, &mut w.distributed_system_token, 120.0, ok, "none");
            if ui.small_button(format!("{} Generate", nerl_theme::icons::DICE_FIVE)).clicked() {
                w.distributed_system_token = nerl_model::worker::generate_token(seed);
            }
        });
        ui.end_row();
        field_label(ui, "distributedSystemArgs");
        ui.add(
            egui::TextEdit::singleline(&mut w.distributed_system_args)
                .desired_width(220.0)
                .hint_text(widgets::example("distributedSystemArgs")),
        );
        ui.end_row();
    });
    ui.label(RichText::new(defs::distributed_help(&w.distributed_system_type)).small().weak());
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn args_entries_are_edited_in_place() {
        let mut w = Worker::new_torch_default();
        w.train_params.insert("optimizer_args".into(), Value::from("momentum=0.5, nesterov=true"));
        set_param(&mut w, "momentum", "0.9", false);
        assert_eq!(w.train_params["optimizer_args"], "momentum=0.9,nesterov=true");
        assert!(!w.train_params.contains_key("momentum"));
        assert_eq!(get(&w, "momentum"), "0.9");
        set_param(&mut w, "dampening", "0", false);
        assert_eq!(w.train_params["dampening"], "0", "new keys are flat");
    }

    #[test]
    fn schedules_match_torch() {
        let mk = |kind: &str, p: &[(&'static str, f64)]| Sched {
            kind: kind.into(),
            base: 0.1,
            warmup: 0,
            p: p.iter().cloned().collect(),
            milestones: vec![10, 20],
        };
        let s = mk("step", &[("step_size", 10.0), ("gamma", 0.5)]);
        assert!((s.lr(9) - 0.1).abs() < 1e-12 && (s.lr(10) - 0.05).abs() < 1e-12);
        let s = mk("multistep", &[("gamma", 0.1)]);
        assert!((s.lr(15) - 0.01).abs() < 1e-12 && (s.lr(20) - 0.001).abs() < 1e-12);
        let s = mk("cosine", &[("t_max", 100.0)]);
        assert!((s.lr(0) - 0.1).abs() < 1e-12 && s.lr(100).abs() < 1e-12 && (s.lr(50) - 0.05).abs() < 1e-9);
        let s = mk("cosine_warm_restarts", &[("t_0", 10.0), ("t_mult", 2.0)]);
        assert!((s.lr(10) - 0.1).abs() < 1e-9, "restart at T_0: {}", s.lr(10));
        assert!((s.lr(30) - 0.1).abs() < 1e-9, "second restart at T_0 + 2·T_0: {}", s.lr(30));
        let s = mk("onecycle", &[("total_steps", 100.0)]);
        assert!((s.lr(0) - 0.1 / 25.0).abs() < 1e-12);
        assert!((s.lr(29) - 0.1).abs() < 1e-9, "peak at pct_start·total − 1");
        let mut s = mk("none", &[]);
        s.warmup = 4;
        assert!((s.lr(0) - 0.025).abs() < 1e-12 && (s.lr(4) - 0.1).abs() < 1e-12);
    }

    #[test]
    fn every_shown_key_has_a_label() {
        for k in known_torch_keys().iter().chain(defs::ONNX_TRAIN_PARAMS.iter().map(|x| &x.0)) {
            assert!(labels::has(k) || labels::has(&format!("train.{k}")), "{k}");
        }
    }
}
