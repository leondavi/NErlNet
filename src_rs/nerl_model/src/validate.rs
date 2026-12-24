//! Cross-file validation of a Nerlnet project.
//!
//! Every rule produces an [`Issue`] that names the document and the element it
//! concerns, so a UI can navigate to it.

use crate::conn::ConnectionMap;
use crate::dc::{display_name, DistributedConfig, EntityKind};
use crate::defs;
use crate::exp::Experiment;
use crate::layers;
use crate::sensor::SourceArgs;
use crate::torch_spec;
use crate::worker::{OnnxArtifacts, Worker};
use std::collections::{HashMap, HashSet};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Severity {
    Error,
    Warning,
    Info,
}

/// The document an issue belongs to.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Doc {
    Dc,
    Conn,
    Exp,
    /// A standalone worker file (index into `Project::workers`).
    WorkerFile(usize),
}

/// The element an issue points at.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Loc {
    Document,
    Settings,
    Entity(String),
    Device(usize),
    Worker(String),
    Layer(usize),
    Link(String, String),
    Phase(usize),
    Piece(usize, usize),
    Collaboration(String),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Issue {
    pub severity: Severity,
    pub doc: Doc,
    pub loc: Loc,
    pub message: String,
}

/// Start of every message about the main server's API endpoint placement.
const API_SPLIT_PREFIX: &str = "The main server's API endpoint";

/// A one-click repair a UI can offer next to an issue.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum QuickFix {
    /// Put the API endpoint on the main server's device
    /// ([`DistributedConfig::colocate_api_with_main_server`]).
    ColocateApi,
    /// Set `nerlnetSettings.routing.ttl` (the frame hop limit) to this value.
    RaiseTtl(i64),
    /// Set `nerlnetSettings.transport.wire` to `frame` (failover needs frames).
    UseFrameWire,
    /// Set the router's policy to 0 (shortest path).
    UseShortestPath(String),
    /// Remove the static route `router → destination` from the connection map.
    RemoveStaticRoute(String, String),
}

impl QuickFix {
    /// Button text.
    pub fn label(&self) -> String {
        match self {
            QuickFix::ColocateApi => "Move the API endpoint to the main server's device".into(),
            QuickFix::RaiseTtl(h) => format!("Raise the frame hop limit to {h}"),
            QuickFix::UseFrameWire => "Switch the transport to binary frames".into(),
            QuickFix::UseShortestPath(r) => format!("Use shortest path routing on {r}"),
            QuickFix::RemoveStaticRoute(r, d) => format!("Remove the static route {r} \u{2192} {d}"),
        }
    }

    /// Apply the repair; `false` when there was nothing to change (or the
    /// connection map it needs is missing).
    pub fn apply(&self, dc: &mut DistributedConfig, conn: Option<&mut ConnectionMap>) -> bool {
        use crate::nerl_settings as ns;
        match self {
            QuickFix::ColocateApi => dc.colocate_api_with_main_server(),
            QuickFix::RaiseTtl(h) => ns::spec_of(&["routing", "ttl"]).is_some_and(|s| ns::set(&mut dc.settings.extras, s, &h.to_string())),
            QuickFix::UseFrameWire => ns::spec_of(&["transport", "wire"]).is_some_and(|s| ns::set(&mut dc.settings.extras, s, "frame")),
            QuickFix::UseShortestPath(r) => match dc.routers.iter_mut().find(|x| &x.name == r) {
                Some(x) if x.policy != "0" => {
                    x.policy = "0".into();
                    true
                }
                _ => false,
            },
            QuickFix::RemoveStaticRoute(r, d) => match conn {
                Some(cm) if crate::routing::static_routes_of(cm, r).iter().any(|(x, _)| x == d) => {
                    crate::routing::set_static_route(cm, r, d, "")
                }
                _ => false,
            },
        }
    }
}

/// `R` and `D` of a message starting with `static route R → D`.
fn static_route_of(message: &str) -> Option<(String, String)> {
    let rest = message.strip_prefix("static route ")?;
    let (r, rest) = rest.split_once(" \u{2192} ")?;
    let d = rest.split([' ', ':']).next()?;
    (!r.is_empty() && !d.is_empty()).then(|| (r.to_string(), d.to_string()))
}

/// The repair a UI can offer for `issue`, if there is one.
pub fn quick_fix(dc: &DistributedConfig, issue: &Issue) -> Option<QuickFix> {
    let m = issue.message.as_str();
    if issue.doc == Doc::Dc && issue.loc == Loc::Entity(defs::MAIN_SERVER.into()) && m.starts_with(API_SPLIT_PREFIX) && dc.api_split() {
        return Some(QuickFix::ColocateApi);
    }
    if let Some(rest) = m.strip_prefix("nerlnetSettings.routing.ttl ") {
        // "T must be at least the longest forwarding path (H hops: ...)" (error) or
        // "T should be at least H, the longest path with one failover detour (...)" (warning)
        let hops = match rest.split_once(" should be at least ") {
            Some((_, h)) => h.split(',').next()?,
            None => rest.split_once('(')?.1.split_whitespace().next()?,
        };
        let hops = hops.parse::<i64>().ok()?;
        return (crate::routing::MIN_TTL..=crate::routing::MAX_TTL).contains(&hops).then_some(QuickFix::RaiseTtl(hops));
    }
    if m.ends_with("failover has no effect with transport wire legacy (frames only)") {
        return Some(QuickFix::UseFrameWire);
    }
    if let Some((r, rest)) = m.strip_prefix("router ").and_then(|x| x.split_once(": ")) {
        if rest.starts_with("unknown policy ") && dc.routers.iter().any(|x| x.name == r) {
            return Some(QuickFix::UseShortestPath(r.to_string()));
        }
    }
    if issue.severity == Severity::Error {
        if let Some((r, d)) = static_route_of(m) {
            return Some(QuickFix::RemoveStaticRoute(r, d));
        }
    }
    None
}

/// A worker-level finding (`layer` set when it concerns one layer).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct WorkerIssue {
    pub severity: Severity,
    pub layer: Option<usize>,
    pub message: String,
}

fn positive_int(s: &str) -> bool {
    s.trim().parse::<u64>().map(|n| n > 0).unwrap_or(false)
}

fn positive_float(s: &str) -> bool {
    s.trim().parse::<f64>().map(|n| n > 0.0 && n.is_finite()).unwrap_or(false)
}

pub fn valid_port(s: &str) -> bool {
    s.trim().parse::<u32>().map(|p| (1..=65535).contains(&p)).unwrap_or(false)
}

/// `Ipv4.validate_ip` from NerlPlanner.
pub fn valid_ipv4(s: &str) -> bool {
    let parts: Vec<&str> = s.split('.').collect();
    parts.len() == 4
        && parts
            .iter()
            .all(|p| !p.is_empty() && p.chars().all(|c| c.is_ascii_digit()) && p.parse::<u32>().map(|n| n <= 255).unwrap_or(false))
}

/// Placeholder addresses such as `x.x.x.x` (replaced by the deploy scripts).
pub fn is_placeholder_ip(s: &str) -> bool {
    let parts: Vec<&str> = s.split('.').collect();
    parts.len() == 4
        && parts.iter().any(|p| p.eq_ignore_ascii_case("x"))
        && parts.iter().all(|p| p.eq_ignore_ascii_case("x") || p.parse::<u8>().is_ok())
}

/// Names become Erlang atoms: lower-case first letter, alphanumerics and `_`.
pub fn valid_name(s: &str) -> bool {
    let mut c = s.chars();
    matches!(c.next(), Some(f) if f.is_ascii_lowercase()) && c.all(|x| x.is_ascii_alphanumeric() || x == '_')
}

/// Validate a single worker model.
pub fn validate_worker(w: &Worker) -> Vec<WorkerIssue> {
    let mut out = Vec::new();
    let mut err = |sev: Severity, layer: Option<usize>, m: String| out.push(WorkerIssue { severity: sev, layer, message: m });
    if !defs::contains_code(defs::DISTRIBUTED_SYSTEM_TYPES, &w.distributed_system_type) {
        err(Severity::Error, None, format!("unknown distributedSystemType '{}'", w.distributed_system_type));
    } else if w.distributed_system_type != "0" {
        let t = w.distributed_system_token.trim();
        if t.is_empty() || t == "none" {
            err(Severity::Error, None, "distributed workers need a distributedSystemToken shared by their group".into());
        }
    }
    if w.is_onnx() {
        let trainable = w.onnx_trainable();
        if w.onnx_path.trim().is_empty() {
            if trainable {
                // OnnxTrainConfig accepts a model given by complete training artifacts alone
                err(Severity::Info, None, "no ONNX model file (onnx_path): the worker is built from its training artifacts".into());
            } else {
                err(Severity::Error, None, "ONNX worker needs an ONNX model file (onnx_path)".into());
            }
        } else if !w.onnx_path.ends_with(".onnx") && !w.onnx_path.ends_with(".ort") {
            err(Severity::Warning, None, format!("onnx_path '{}' does not end with .onnx", w.onnx_path));
        }
        let fp16 = w.onnx_fp16_path.trim();
        let dtype = w.train_param_str("model_dtype");
        if !fp16.is_empty() && !fp16.ends_with(".onnx") && !fp16.ends_with(".ort") {
            err(Severity::Warning, None, format!("half-precision model file (onnx_fp16_path) '{fp16}' does not end with .onnx"));
        }
        if fp16.is_empty() && dtype == "float16" {
            err(
                Severity::Error,
                None,
                "model precision float16 runs the half-precision model file (onnx_fp16_path), which is not set".into(),
            );
        } else if fp16.is_empty() && dtype == "match_input" {
            err(
                Severity::Warning,
                None,
                "model precision match_input runs half-precision batches on the half-precision model file (onnx_fp16_path), which is not set".into(),
            );
        }
        match &w.onnx_training_artifacts {
            _ if !trainable => {
                err(
                    Severity::Info,
                    None,
                    "ONNX worker is inference-only (no onnx_training_artifacts); it will skip training phases".into(),
                );
            }
            Some(OnnxArtifacts::Files(files)) => {
                let given = |k: &str| files.get(k).is_some_and(|v| !v.trim().is_empty());
                // OnnxTrainConfig: training_model, optimizer_model and checkpoint are required together
                let missing: Vec<&str> =
                    defs::ONNX_TRAINING_ARTIFACTS.iter().map(|x| x.0).filter(|k| *k != "eval_model" && !given(k)).collect();
                if !missing.is_empty() {
                    err(Severity::Error, None, format!("onnx_training_artifacts is missing {}", missing.join(", ")));
                }
                if !given("eval_model") {
                    err(
                        Severity::Warning,
                        None,
                        "onnx_training_artifacts has no eval_model: predicting after training needs it to export the trained model".into(),
                    );
                }
                for k in files.keys().filter(|k| !defs::ONNX_TRAINING_ARTIFACTS.iter().any(|x| x.0 == k.as_str())) {
                    err(Severity::Warning, None, format!("onnx_training_artifacts: unknown artifact '{k}' (ignored by the runtime)"));
                }
            }
            Some(OnnxArtifacts::Directory(dir)) => {
                let d = dir.trim();
                if d.ends_with(".onnx") || d.ends_with(".ort") {
                    err(
                        Severity::Warning,
                        None,
                        format!("onnx_training_artifacts '{d}' looks like a file: the directory form expects the folder holding training_model.onnx, eval_model.onnx, optimizer_model.onnx and checkpoint"),
                    );
                }
            }
            None => {}
        }
        let tp = |k: &str| w.train_param_str(k);
        for (key, allowed) in [
            ("execution_provider", defs::ONNX_EXECUTION_PROVIDERS),
            ("graph_optimization", defs::ONNX_GRAPH_OPTIMIZATION),
            ("model_dtype", defs::TORCH_MODEL_DTYPES),
        ] {
            let v = tp(key);
            if !v.is_empty() && !allowed.contains(&v.as_str()) {
                err(Severity::Warning, None, format!("{} '{v}' is not one of {}", crate::labels::named(key), allowed.join(", ")));
            }
        }
        for key in ["intra_op_threads", "inter_op_threads"] {
            let v = tp(key);
            if !v.is_empty() && v.parse::<u32>().is_err() {
                err(Severity::Error, None, format!("{} '{v}' must be a non-negative whole number", crate::labels::named(key)));
            }
        }
        if !tp("lr").is_empty() && !positive_float(&tp("lr")) {
            err(Severity::Error, None, format!("{} '{}' must be a positive number", crate::labels::named("lr"), tp("lr")));
        }
        return out;
    }
    if w.is_legacy() {
        err(Severity::Warning, None, "legacy OpenNN worker — it will be converted to libtorch (Workers › Convert to torch)".into());
    }
    if w.is_torch() {
        let has_pt = !w.torch.pt_path.trim().is_empty();
        let has_spec = !w.torch_model_spec.trim().is_empty();
        if !has_pt && !has_spec {
            err(
                Severity::Error,
                None,
                "libtorch worker needs model layers (torch_model_spec) or a TorchScript model file (pt_path)".into(),
            );
        }
        if has_pt && has_spec {
            err(Severity::Warning, None, "both pt_path and torch_model_spec are set; pt_path takes precedence".into());
        }
        if has_pt && !w.torch.pt_format.is_empty() && !defs::TORCH_PT_FORMATS.contains(&w.torch.pt_format.as_str()) {
            err(Severity::Warning, None, format!("unusual pt_format '{}'", w.torch.pt_format));
        }
        if has_spec {
            match torch_spec::parse(&w.torch_model_spec) {
                Err(e) => err(Severity::Error, Some(e.index), format!("torch_model_spec: {e}")),
                Ok(layers) => {
                    let input = torch_input_shape(w);
                    for (i, s) in torch_spec::infer(&layers, &input).iter().enumerate() {
                        for m in &s.issues {
                            err(Severity::Warning, Some(i), format!("{} #{}: {m}", layers[i].name, i + 1));
                        }
                    }
                }
            }
        }
        let tp = |k: &str| w.train_param_str(k);
        if !tp("lr").is_empty() && !positive_float(&tp("lr")) {
            err(Severity::Error, None, format!("{} '{}' must be a positive number", crate::labels::named("lr"), tp("lr")));
        }
        if !tp("epochs").is_empty() && !positive_int(&tp("epochs")) {
            err(
                Severity::Error,
                None,
                format!("{} '{}' must be a positive whole number", crate::labels::named("train.epochs"), tp("epochs")),
            );
        }
        for (key, allowed) in [("optimizer", defs::TORCH_OPTIMIZERS), ("loss", defs::TORCH_LOSSES)] {
            let v = tp(key).to_ascii_lowercase();
            let alias = key == "optimizer" && v == "l-bfgs";
            if !v.is_empty() && !alias && !allowed.contains(&v.as_str()) {
                err(Severity::Warning, None, format!("{} '{v}' is not one of {}", crate::labels::named(key), allowed.join(", ")));
            }
        }
        for (sev, m) in torch_training_issues(w) {
            err(sev, None, m);
        }
        let md = tp("model_dtype");
        if !md.is_empty() && !defs::TORCH_MODEL_DTYPES.contains(&md.as_str()) {
            err(
                Severity::Warning,
                None,
                format!("{} '{md}' is not one of {}", crate::labels::named("model_dtype"), defs::TORCH_MODEL_DTYPES.join(", ")),
            );
        }
        let dev = tp("device");
        let known_device =
            matches!(dev.as_str(), "auto" | "cpu" | "mps" | "cuda") || dev.strip_prefix("cuda:").is_some_and(|n| n.parse::<u32>().is_ok());
        if !dev.is_empty() && !known_device {
            err(Severity::Warning, None, format!("{} '{dev}' is not auto, cpu, cuda, cuda:N or mps", crate::labels::named("device")));
        }
        if !w.uses_opennn_fields() {
            return out;
        }
    }
    if w.train_params.contains_key("model_dtype") {
        err(
            Severity::Warning,
            None,
            "model_dtype applies to torch workers only: OpenNN always computes in float (compact inputs are dequantized)".into(),
        );
    }
    let (a, b, c) = w.list_lengths();
    if a != b || b != c {
        err(Severity::Error, None, format!("layer lists differ in length: sizes={a}, types={b}, functions={c}"));
    }
    if a == 0 {
        err(Severity::Error, None, "worker has no layers".into());
    }
    let ls = w.layers();
    for (i, l) in ls.iter().enumerate() {
        if !defs::contains_code(defs::LAYER_TYPES, &l.layer_type) {
            err(Severity::Error, Some(i), format!("layer {}: unknown layer type '{}'", i + 1, l.layer_type));
            continue;
        }
        if let Some(map) = defs::layer_functions(&l.layer_type) {
            if !defs::contains_code(map, &l.function) {
                // Flatten ignores its function code; repository files use "1".
                let sev = if l.layer_type == "9" { Severity::Info } else { Severity::Error };
                err(
                    sev,
                    Some(i),
                    format!(
                        "layer {}: function '{}' is invalid for {} (expected {})",
                        i + 1,
                        l.function,
                        defs::name_of(defs::LAYER_TYPES, &l.layer_type).unwrap_or("?"),
                        defs::doc_print(map).trim()
                    ),
                );
            } else if let Some(m) = defs::is_legacy_function(&l.layer_type, &l.function) {
                err(Severity::Info, Some(i), format!("layer {}: {m}", i + 1));
            }
        }
        if let Err(m) = layers::validate_size(&l.size, &l.layer_type) {
            err(Severity::Error, Some(i), format!("layer {}: {m}", i + 1));
        }
    }
    // shape inference (OpenNN 26 rules)
    let sizes: Vec<String> = ls.iter().map(|l| l.size.clone()).collect();
    let types: Vec<String> = ls.iter().map(|l| l.layer_type.clone()).collect();
    for (i, sh) in layers::infer(&sizes, &types).iter().enumerate() {
        for (is_err, m) in &sh.issues {
            let msg = format!("layer {}: {m}", i + 1);
            if !out.iter().any(|x| x.message == msg) {
                out.push(WorkerIssue { severity: if *is_err { Severity::Error } else { Severity::Warning }, layer: Some(i), message: msg });
            }
        }
    }
    let mut err = |sev: Severity, layer: Option<usize>, m: String| out.push(WorkerIssue { severity: sev, layer, message: m });
    if w.loss_method == "8" && w.model_type != "6" {
        err(Severity::Warning, None, "CEE3D (token cross entropy) is meant for text_generation models".into());
    }
    for (code, map, what) in [
        (&w.model_type, defs::MODEL_TYPES, "modelType"),
        (&w.optimizer, defs::OPTIMIZERS, "optimizer"),
        (&w.loss_method, defs::LOSS_METHODS, "lossMethod"),
    ] {
        if !defs::contains_code(map, code) {
            err(Severity::Error, None, format!("unknown {what} '{code}'"));
        }
    }
    if !defs::contains_code(defs::INFRA_ALL, &w.infra_type) && !w.is_torch() {
        err(Severity::Warning, None, format!("unknown infraType '{}'", w.infra_type));
    }
    if !positive_float(&w.lr) {
        err(Severity::Error, None, format!("learning rate '{}' must be a positive float", w.lr));
    }
    if !positive_int(&w.epochs) {
        err(Severity::Error, None, format!("epochs '{}' must be a positive integer", w.epochs));
    }
    out
}

/// Keys accepted inside `optimizer_args` (`optimizer_keys()` in
/// `src_cpp/torchBridge/TorchTrainConfig.cpp`).
pub const TORCH_OPTIMIZER_ARG_KEYS: &[&str] = &[
    "alpha",
    "amsgrad",
    "beta1",
    "beta2",
    "betas",
    "centered",
    "dampening",
    "decoupled_weight_decay",
    "eps",
    "epsilon",
    "grad_clip",
    "history_size",
    "initial_accumulator_value",
    "line_search_fn",
    "lr_decay",
    "max_grad_norm",
    "max_iter",
    "momentum",
    "momentum_decay",
    "nesterov",
    "rho",
    "wd",
    "weight_decay",
];

/// Keys accepted inside `lr_scheduler_args` (`scheduler_keys()`).
pub const TORCH_SCHEDULER_ARG_KEYS: &[&str] = &[
    "div_factor",
    "eta_min",
    "factor",
    "final_div_factor",
    "gamma",
    "max_lr",
    "milestones",
    "min_lr",
    "patience",
    "pct_start",
    "step_size",
    "t_0",
    "t_max",
    "t_mult",
    "threshold",
    "total_steps",
    "warmup_steps",
];

/// Split an `optimizer_args` / `lr_scheduler_args` text like the bridge's
/// `apply_args`: pairs separated by `,`, `;` or spaces, lower-cased and
/// trimmed, empty items and `none` skipped. Items without `=` are returned
/// as `Err(item)`.
pub fn torch_args(text: &str) -> Vec<Result<(String, String), String>> {
    text.split([',', ';', ' '])
        .map(|raw| raw.trim().to_lowercase())
        .filter(|p| !p.is_empty() && p != "none")
        .map(|p| match p.split_once('=') {
            Some((k, v)) => Ok((k.trim().to_string(), v.trim().to_string())),
            None => Err(p),
        })
        .collect()
}

/// A torch hyper-parameter: `optimizer_args` / `lr_scheduler_args` entries
/// ("key=value" lists) win over flat `train_params` keys; aliases included.
pub fn torch_param(w: &Worker, key: &str) -> String {
    let aliases: &[&str] = match key {
        "weight_decay" => &["weight_decay", "wd"],
        "eps" => &["eps", "epsilon"],
        "max_grad_norm" => &["max_grad_norm", "grad_clip"],
        _ => &[],
    };
    let keys: Vec<&str> = if aliases.is_empty() { vec![key] } else { aliases.to_vec() };
    for args in ["optimizer_args", "lr_scheduler_args"] {
        // the bridge applies the pairs in order: the last one wins
        if let Some((_, v)) = torch_args(&w.train_param_str(args)).into_iter().flatten().rfind(|(k, _)| keys.contains(&k.as_str())) {
            return v;
        }
    }
    keys.iter().map(|k| w.train_param_str(k)).find(|v| !v.is_empty()).unwrap_or_default()
}

/// Checks of the torch bridge's optimizer, schedule and training controls
/// (rules of `src_cpp/torchBridge/Readme.md`).
pub fn torch_training_issues(w: &Worker) -> Vec<(Severity, String)> {
    use crate::labels::named;
    let mut out = Vec::new();
    // apply_args refuses items without '=' and unknown keys
    for (field, known) in [("optimizer_args", TORCH_OPTIMIZER_ARG_KEYS), ("lr_scheduler_args", TORCH_SCHEDULER_ARG_KEYS)] {
        for item in torch_args(&w.train_param_str(field)) {
            match item {
                Err(raw) => out.push((Severity::Error, format!("{}: expected key=value, got '{raw}'", named(field)))),
                Ok((k, _)) if !known.contains(&k.as_str()) => {
                    out.push((Severity::Error, format!("{}: unknown key '{k}' (known: {})", named(field), known.join(", "))))
                }
                Ok(_) => {}
            }
        }
    }
    let p = |k: &str| torch_param(w, k);
    let num = |k: &str| p(k).parse::<f64>().ok();
    let opt = p("optimizer").to_ascii_lowercase();
    if opt == "sgd" && matches!(p("nesterov").to_ascii_lowercase().as_str(), "true" | "1" | "yes") {
        if num("momentum").is_some_and(|m| m <= 0.0) {
            out.push((Severity::Error, format!("{} needs {} greater than 0", named("nesterov"), named("momentum"))));
        }
        if num("dampening").is_some_and(|d| d != 0.0) {
            out.push((Severity::Error, format!("{} needs {} 0", named("nesterov"), named("dampening"))));
        }
    }
    let betas = p("betas");
    if !betas.is_empty() {
        let parts: Vec<Option<f64>> = betas.split(['x', ',']).map(|b| b.trim().parse::<f64>().ok()).collect();
        if parts.len() != 2 || parts.iter().any(|b| !b.is_some_and(|b| (0.0..1.0).contains(&b))) {
            out.push((Severity::Error, format!("{} '{betas}' must be two numbers in [0, 1), e.g. 0.9x0.999", named("betas"))));
        }
    }
    for k in ["beta1", "beta2"] {
        if let Some(b) = num(k) {
            if !(0.0..1.0).contains(&b) {
                out.push((Severity::Error, format!("{k} '{b}' must be in [0, 1)")));
            }
        }
    }
    let ls = p("line_search_fn");
    if !ls.is_empty() && !matches!(ls.as_str(), "none" | "strong_wolfe") {
        out.push((Severity::Error, format!("{} '{ls}' must be none or strong_wolfe", named("line_search_fn"))));
    }
    let sched = p("lr_scheduler").to_ascii_lowercase();
    if !sched.is_empty() && !defs::TORCH_LR_SCHEDULERS.contains(&sched.as_str()) {
        out.push((
            Severity::Warning,
            format!("{} '{sched}' is not one of {}", named("lr_scheduler"), defs::TORCH_LR_SCHEDULERS.join(", ")),
        ));
    }
    let required: &[&str] = match sched.as_str() {
        "step" => &["step_size"],
        "multistep" => &["milestones"],
        "cosine" => &["t_max"],
        "cosine_warm_restarts" => &["t_0"],
        "onecycle" => &["total_steps"],
        _ => &[],
    };
    for k in required {
        if p(k).is_empty() {
            out.push((Severity::Error, format!("the {} schedule needs {}", crate::labels::value("lr_scheduler", &sched), named(k))));
        }
    }
    if sched == "onecycle" && num("total_steps").is_some_and(|t| t < 2.0) {
        out.push((Severity::Error, format!("{} must be at least 2", named("total_steps"))));
    }
    let ms = p("milestones");
    if !ms.is_empty() {
        let v: Vec<Option<u64>> = ms.split(['x', ',']).map(|m| m.trim().parse().ok()).collect();
        if v.iter().any(Option::is_none) || v.windows(2).any(|w| w[0] >= w[1]) {
            out.push((Severity::Error, format!("{} '{ms}' must be increasing whole numbers, e.g. 10x20x30", named("milestones"))));
        }
    }
    let step = p("lr_scheduler_step");
    if !step.is_empty() && !matches!(step.as_str(), "batch" | "epoch") {
        out.push((Severity::Error, format!("{} '{step}' must be batch or epoch", named("lr_scheduler_step"))));
    }
    if let Some(s) = num("label_smoothing") {
        if !(0.0..1.0).contains(&s) {
            out.push((Severity::Error, format!("{} '{s}' must be in [0, 1)", named("label_smoothing"))));
        }
    }
    let init = p("init");
    if !init.is_empty() && !defs::TORCH_INITS.contains(&init.as_str()) {
        out.push((Severity::Warning, format!("{} '{init}' is not one of {}", named("init"), defs::TORCH_INITS.join(", "))));
    }
    for k in ["grad_accum_steps", "warmup_steps"] {
        let v = p(k);
        if !v.is_empty() && v.parse::<u64>().is_err() {
            out.push((Severity::Error, format!("{} '{v}' must be a whole number", named(k))));
        }
    }
    out
}

/// Per-sample input shape of a torch worker, from `train_params.input_tensor_shape`
/// (the batch dimension is dropped).
pub fn torch_input_shape(w: &Worker) -> Vec<i64> {
    let v = match w.train_params.get("input_tensor_shape") {
        Some(serde_json::Value::Array(a)) => {
            a.iter().filter_map(|x| x.as_i64().or_else(|| x.as_str().and_then(|s| s.parse().ok()))).collect()
        }
        Some(other) => torch_spec::parse_shape(&crate::pyjson::scalar_to_string(other)).unwrap_or_default(),
        None => Vec::new(),
    };
    if v.len() > 1 {
        v[1..].to_vec()
    } else {
        v
    }
}

fn short_key(k: &str) -> String {
    if k.len() > 12 {
        format!("{}…", &k[..12])
    } else {
        k.to_string()
    }
}

/// Validate a DC.
pub fn validate_dc(dc: &DistributedConfig) -> Vec<Issue> {
    let mut out = Vec::new();
    let mut add = |severity, loc, message: String| out.push(Issue { severity, doc: Doc::Dc, loc, message });
    use Severity::*;
    // jsonParser reads it with list_to_integer: a float crashes the runtime
    if !positive_int(&dc.settings.frequency) {
        add(Error, Loc::Settings, format!("Sending rate (frequency) '{}' must be a positive whole number", dc.settings.frequency));
    }
    if !positive_int(&dc.settings.batch_size) {
        add(Error, Loc::Settings, format!("Batch size (batchSize) '{}' must be a positive whole number", dc.settings.batch_size));
    }
    for (path, why) in crate::nerl_settings::errors(&dc.settings.extras) {
        add(Error, Loc::Settings, format!("advanced setting {path}: {why} (the runtime refuses to start)"));
    }
    for key in crate::nerl_settings::unknown_keys(&dc.settings.extras) {
        add(Info, Loc::Settings, format!("unknown setting nerlnetSettings.{key} is ignored by Nerlnet (kept in the file)"));
    }
    if !valid_port(&dc.main_server.port) {
        add(Error, Loc::Entity(defs::MAIN_SERVER.into()), format!("main server port '{}' must be 1-65535", dc.main_server.port));
    }
    if !valid_port(&dc.api_endpoint().port) {
        add(
            Error,
            Loc::Entity(defs::MAIN_SERVER.into()),
            format!("API endpoint port '{}' of the main server must be 1-65535", dc.api_endpoint().port),
        );
    }
    // names
    let mut seen: HashMap<String, usize> = HashMap::new();
    for n in dc.all_names() {
        *seen.entry(n).or_default() += 1;
    }
    for (n, c) in &seen {
        if *c > 1 {
            add(Error, Loc::Entity(n.clone()), format!("name '{n}' is used {c} times (names must be unique)"));
        }
    }
    let specials = |n: &str| defs::RESERVED_NAMES.contains(&n);
    for r in &dc.routers {
        if specials(&r.name) {
            add(Error, Loc::Entity(r.name.clone()), format!("'{}' is a reserved name", r.name));
        }
        if !valid_name(&r.name) {
            add(Warning, Loc::Entity(r.name.clone()), format!("router name '{}' should start lower-case and use [a-z0-9_]", r.name));
        }
        if !valid_port(&r.port) {
            add(Error, Loc::Entity(r.name.clone()), format!("router {} port '{}' must be 1-65535", r.name, r.port));
        }
        // same texts as nerlRouting / router_policies.py (validate_conn skips them)
        if !r.policy.trim().is_empty() {
            match crate::routing::to_integer(&serde_json::Value::String(r.policy.clone())) {
                None => add(Error, Loc::Entity(r.name.clone()), format!("router {}: policy must be an integer", r.name)),
                Some(p) if !crate::routing::KNOWN_POLICIES.contains(&p) => {
                    add(Warning, Loc::Entity(r.name.clone()), format!("router {}: unknown policy {p}, using 0 (shortest path)", r.name))
                }
                Some(_) => {}
            }
        }
    }
    for s in &dc.sources {
        let loc = || Loc::Entity(s.name.clone());
        if specials(&s.name) {
            add(Error, loc(), format!("'{}' is a reserved name", s.name));
        }
        if !valid_name(&s.name) {
            add(Warning, loc(), format!("source name '{}' should start lower-case and use [a-z0-9_]", s.name));
        }
        if !valid_port(&s.port) {
            add(Error, loc(), format!("source {} port '{}' must be 1-65535", s.name, s.port));
        }
        if !positive_int(&s.frequency) {
            add(Error, loc(), format!("source {} frequency '{}' must be a positive integer", s.name, s.frequency));
        }
        if !positive_int(&s.epochs) {
            add(Error, loc(), format!("source {} epochs '{}' must be a positive integer", s.name, s.epochs));
        }
        if s.policy.trim().parse::<i64>().is_err() {
            add(Error, loc(), format!("source {} policy '{}' must be an integer", s.name, s.policy));
        } else if !defs::contains_code(defs::SOURCE_POLICIES, &s.policy) {
            add(Warning, loc(), format!("source {} has unknown policy '{}' (accepted, falls back to casting)", s.name, s.policy));
        }
        if !defs::contains_code(defs::SOURCE_TYPES, &s.source_type) {
            add(Warning, loc(), format!("source {} has unknown type '{}'", s.name, s.source_type));
        }
        if s.source_type == defs::SOURCE_TYPE_SENSOR {
            for p in SourceArgs::parse(&s.args).problems() {
                add(Error, loc(), format!("source {}: {p}", s.name));
            }
        } else if !s.args.trim().is_empty() {
            for p in SourceArgs::parse(&s.args).problems().into_iter().filter(|p| !p.contains("needs a 'driver'")) {
                add(Warning, loc(), format!("source {} args: {p}", s.name));
            }
        }
    }
    let worker_names: HashSet<&str> = dc.workers.iter().map(|w| w.name.as_str()).collect();
    let mut owners: HashMap<&str, Vec<&str>> = HashMap::new();
    for c in &dc.clients {
        let loc = || Loc::Entity(c.name.clone());
        if specials(&c.name) {
            add(Error, loc(), format!("'{}' is a reserved name", c.name));
        }
        if !valid_name(&c.name) {
            add(Warning, loc(), format!("client name '{}' should start lower-case and use [a-z0-9_]", c.name));
        }
        if !valid_port(&c.port) {
            add(Error, loc(), format!("client {} port '{}' must be 1-65535", c.name, c.port));
        }
        if c.workers.is_empty() {
            add(Warning, loc(), format!("client {} hosts no workers", c.name));
        }
        for w in &c.workers {
            if !worker_names.contains(w.as_str()) {
                add(Error, loc(), format!("client {} references unknown worker '{w}'", c.name));
            }
            owners.entry(w.as_str()).or_default().push(&c.name);
        }
    }
    for w in &dc.workers {
        let loc = || Loc::Worker(w.name.clone());
        if !valid_name(&w.name) {
            add(Warning, loc(), format!("worker name '{}' should start lower-case and use [a-z0-9_]", w.name));
        }
        match owners.get(w.name.as_str()).map(Vec::len).unwrap_or(0) {
            0 => add(Warning, loc(), format!("worker {} is not hosted by any client", w.name)),
            1 => {}
            n => add(Error, loc(), format!("worker {} is hosted by {n} clients", w.name)),
        }
        if let Some(k) = w.unresolved_key() {
            let why = if dc.invalid_models.contains_key(k) { "cannot be read" } else { "is missing from model_sha" };
            add(Error, loc(), format!("worker {}: its model '{k}' {why}; the reference is kept as written until you pick a model", w.name));
            continue;
        }
        for wi in validate_worker(&w.model) {
            add(wi.severity, loc(), format!("worker {}: {}", w.name, wi.message));
        }
    }
    // model key collisions (custom keys shared by different models): resolved on save
    for (w, key) in dc.workers.iter().zip(dc.model_keys()) {
        let k = w.model.sha();
        if key != k {
            add(
                Warning,
                Loc::Worker(w.name.clone()),
                format!(
                    "model key '{k}' is shared by workers with different models; worker {} is saved under its own key {}",
                    w.name,
                    short_key(&key)
                ),
            );
        }
    }
    // federated groups
    // token -> (client workers, (server worker, server type))
    type Group<'a> = (Vec<&'a str>, Vec<(&'a str, &'a str)>);
    let mut groups: HashMap<&str, Group> = HashMap::new();
    for w in &dc.workers {
        let t = w.model.distributed_system_type.as_str();
        let token = w.model.distributed_system_token.trim();
        if defs::federated_peer(t).is_some() {
            groups.entry(token).or_default().0.push(&w.name);
        } else if defs::is_federated_server(t) {
            groups.entry(token).or_default().1.push((&w.name, t));
        }
    }
    for (token, (clients, servers)) in &groups {
        if !clients.is_empty() && servers.len() != 1 {
            add(
                Error,
                Loc::Worker(clients[0].to_string()),
                format!("federated group '{token}' ({}) needs exactly one server, found {}", clients.join(","), servers.len()),
            );
        }
        if clients.is_empty() {
            for (s, _) in servers {
                add(Warning, Loc::Worker(s.to_string()), format!("federated server {s} (token '{token}') has no clients"));
            }
        }
        if let (Some(c0), [(s, st)]) = (clients.first(), servers.as_slice()) {
            let ct = dc.workers.iter().find(|w| w.name == *c0).map(|w| w.model.distributed_system_type.as_str()).unwrap_or("");
            if defs::federated_peer(ct) != Some(*st) {
                add(Warning, Loc::Worker(s.to_string()), format!("server {s} type does not match its clients' federated algorithm"));
            }
        }
    }
    // devices
    let mut ips: HashMap<&str, usize> = HashMap::new();
    let mut dev_names: HashSet<&str> = HashSet::new();
    let entity_set: HashSet<String> = dc.entity_names().into_iter().collect();
    for (i, d) in dc.devices.iter().enumerate() {
        if !dev_names.insert(&d.name) {
            add(Error, Loc::Device(i), format!("device name '{}' is duplicated", d.name));
        }
        if is_placeholder_ip(&d.ipv4) {
            add(Warning, Loc::Device(i), format!("device {}: placeholder address '{}' — set before deploying", d.name, d.ipv4));
        } else if !valid_ipv4(&d.ipv4) {
            add(Error, Loc::Device(i), format!("device {} has invalid IPv4 '{}'", d.name, d.ipv4));
        } else if let Some(j) = ips.insert(&d.ipv4, i) {
            add(Error, Loc::Device(i), format!("devices {} and {} share IP {}", dc.devices[j].name, d.name, d.ipv4));
        }
        for e in &d.entities {
            if !entity_set.contains(e) {
                add(Warning, Loc::Device(i), format!("device {} lists unknown entity '{e}' (ignored by the runtime)", d.name));
            }
        }
        for c in dc.port_conflicts(i) {
            let (first, rest) = c.entities.split_first().expect("a conflict has two entities");
            for e in rest {
                add(
                    Error,
                    Loc::Device(i),
                    format!("port {} is used by both {} and {} on device {}", c.port, display_name(first), display_name(e), d.name),
                );
            }
        }
    }
    for e in dc.node_names() {
        let n = dc.devices.iter().filter(|d| d.entities.contains(&e)).count();
        match n {
            0 => add(Error, Loc::Entity(e.clone()), format!("{e} is not placed on any device")),
            1 => {}
            _ => add(Error, Loc::Entity(e.clone()), format!("{e} is placed on {n} devices")),
        }
    }
    // the API endpoint is part of the main server: same device
    let main_loc = || Loc::Entity(defs::MAIN_SERVER.into());
    let api_hosts: Vec<usize> = (0..dc.devices.len()).filter(|&i| dc.devices[i].entities.iter().any(|e| e == defs::API_SERVER)).collect();
    if api_hosts.len() > 1 {
        add(Error, main_loc(), format!("{API_SPLIT_PREFIX} is placed on {} devices", api_hosts.len()));
    } else if let Some(m) = dc.main_server_device().filter(|_| dc.api_split()) {
        let main_dev = &dc.devices[m].name;
        let msg = match api_hosts.first() {
            Some(&a) => format!(
                "{API_SPLIT_PREFIX} is on device {} but the main server is on {main_dev}: they are one unit (the Python ApiServer talks to the main server through this endpoint). Move the API endpoint to {main_dev}",
                dc.devices[a].name
            ),
            None => format!(
                "{API_SPLIT_PREFIX} is not placed on any device: it is part of the main server, place it on {main_dev} with the main server"
            ),
        };
        add(Warning, main_loc(), msg);
    }
    if dc.clients.is_empty() {
        add(Warning, Loc::Document, "cluster has no clients".into());
    }
    if dc.sources.is_empty() {
        add(Warning, Loc::Document, "cluster has no sources".into());
    }
    if dc.routers.is_empty() {
        add(Warning, Loc::Document, "cluster has no routers".into());
    }
    out
}

/// Validate a connection map against its DC.
pub fn validate_conn(cm: &ConnectionMap, dc: &DistributedConfig) -> Vec<Issue> {
    let mut out = Vec::new();
    let mut add = |severity, loc, message: String| out.push(Issue { severity, doc: Doc::Conn, loc, message });
    for (r, list) in &cm.routers {
        match dc.entity_kind(r) {
            None => add(Severity::Error, Loc::Entity(r.clone()), format!("connectionsMap key '{r}' is not an entity of the DC")),
            Some(EntityKind::Router) => {}
            // jsonParser:connectRouters adds a bidirectional edge for every key → entity pair
            Some(_) => add(
                Severity::Info,
                Loc::Entity(r.clone()),
                format!("connectionsMap key '{r}' is not a router: redundant reverse entry (accepted)"),
            ),
        }
        if list.is_empty() {
            add(Severity::Warning, Loc::Entity(r.clone()), format!("router {r} has no links"));
        }
        let mut dup = HashSet::new();
        for e in list {
            if dc.entity_kind(e).is_none() {
                add(
                    Severity::Warning,
                    Loc::Link(r.clone(), e.clone()),
                    format!("{r} links to unknown entity '{e}' (ignored by the runtime)"),
                );
            }
            if !dup.insert(e) {
                add(Severity::Warning, Loc::Link(r.clone(), e.clone()), format!("router {r} lists '{e}' twice"));
            }
        }
    }
    let placed: Vec<String> = dc.devices.iter().flat_map(|d| d.entities.iter().cloned()).collect();
    for (key, message) in crate::links::parse(cm, &placed).errors {
        let loc = match crate::links::split_key(&key) {
            Some((a, b, _)) => Loc::Link(a, b),
            None => Loc::Document,
        };
        // nerlLinksProperties refuses the whole file on the first invalid entry
        add(Severity::Error, loc, message);
    }
    let disconnected = cm.runtime_disconnected(dc);
    for e in &disconnected {
        add(Severity::Error, Loc::Entity(e.clone()), format!("{e} is not connected to the cluster graph (the runtime refuses to start)"));
    }
    for e in cm.unreachable_from_main(dc).into_iter().filter(|e| !disconnected.contains(e)) {
        add(Severity::Warning, Loc::Entity(e.clone()), format!("{e} reaches mainServer only through non-router entities"));
    }
    for key in crate::links::keys_with_outages(cm) {
        let loc = match crate::links::split_key(&key) {
            Some((a, b, _)) => Loc::Link(a, b),
            None => Loc::Document,
        };
        add(
            Severity::Warning,
            loc,
            format!("link {key} uses outages: devices running a Nerlnet release before 1.7.2 refuse this connection map"),
        );
    }
    out.extend(routing_issues(&crate::routing::for_project(dc, cm), !disconnected.is_empty()));
    out
}

/// Issues of the routing engine ([`crate::routing`]), each attached to the
/// document and element it concerns. Router policy messages are reported by
/// [`validate_dc`]; "no route" errors are left out when the graph is
/// disconnected (already reported).
pub fn routing_issues(r: &crate::routing::Routing, disconnected: bool) -> Vec<Issue> {
    let mut out = Vec::new();
    for (severity, m) in r.messages() {
        if let Some((_, rest)) = m.strip_prefix("router ").and_then(|x| x.split_once(": ")) {
            if rest == "policy must be an integer" || rest.starts_with("unknown policy ") {
                continue;
            }
        }
        if disconnected && (m.starts_with("no route from ") || m.ends_with(" is not in the communication graph")) {
            continue;
        }
        let (doc, loc) = routing_loc(m);
        out.push(Issue { severity, doc, loc, message: m.to_string() });
    }
    out
}

/// The document and element a routing message concerns.
fn routing_loc(m: &str) -> (Doc, Loc) {
    let first_word = |s: &str| s.split([' ', ':', '.']).next().unwrap_or("").to_string();
    if m.starts_with("nerlnetSettings.") {
        return (Doc::Dc, Loc::Settings);
    }
    if m.starts_with("routers:") {
        return (Doc::Dc, Loc::Document);
    }
    if let Some(rest) = m.strip_prefix("router ") {
        return (Doc::Dc, Loc::Entity(first_word(rest)));
    }
    if let Some(rest) = m.strip_prefix("linkCosts \"") {
        let key = rest.split('"').next().unwrap_or("");
        return match crate::links::split_key(key) {
            Some((a, b, _)) => (Doc::Conn, Loc::Link(a, b)),
            None => (Doc::Conn, Loc::Document),
        };
    }
    if let Some((r, _)) = static_route_of(m) {
        return (Doc::Conn, Loc::Entity(r));
    }
    for prefix in ["staticRoutes.", "nextHopWeights.", "route ", "no route from "] {
        if let Some(rest) = m.strip_prefix(prefix) {
            return (Doc::Conn, Loc::Entity(first_word(rest)));
        }
    }
    if let Some(rest) = m.strip_prefix("staticRoutes: ").or_else(|| m.strip_prefix("nextHopWeights: ")) {
        let name = rest.strip_prefix("unknown entity ").unwrap_or(rest);
        return (Doc::Conn, Loc::Entity(first_word(name)));
    }
    (Doc::Conn, Loc::Document)
}

/// Validate an experiment flow against its DC.
pub fn validate_exp(e: &Experiment, dc: Option<&DistributedConfig>) -> Vec<Issue> {
    validate_exp_in(e, dc, None)
}

/// [`validate_exp`] with the folder of the experiment file, against which a
/// relative `csvFilePath` is resolved (see [`crate::data_path`]).
pub fn validate_exp_in(e: &Experiment, dc: Option<&DistributedConfig>, exp_dir: Option<&std::path::Path>) -> Vec<Issue> {
    let mut out = Vec::new();
    let mut add = |severity, loc, message: String| out.push(Issue { severity, doc: Doc::Exp, loc, message });
    use Severity::*;
    if e.name.trim().is_empty() {
        add(Error, Loc::Document, "experimentName is empty".into());
    }
    if !positive_int(&e.batch_size.text) {
        add(Error, Loc::Document, format!("batchSize '{}' must be a positive integer", e.batch_size.text));
    }
    if let Some(dc) = dc {
        if e.batch_size.text.trim() != dc.settings.batch_size.trim() {
            add(
                Warning,
                Loc::Document,
                format!("batchSize {} differs from the DC batchSize {}", e.batch_size.text, dc.settings.batch_size),
            );
        }
    }
    if e.csv_file_path.trim().is_empty() {
        add(Warning, Loc::Document, "csvFilePath is empty".into());
    } else if let Some(p) = crate::data_path::resolve_csv(&e.csv_file_path, exp_dir, None).filter(|p| !p.exists()) {
        add(Info, Loc::Document, format!("csvFilePath '{}' does not exist on this machine ({})", e.csv_file_path.trim(), p.display()));
    }
    for (k, v) in [("numOfFeatures", &e.num_of_features), ("numOfLabels", &e.num_of_labels)] {
        if !positive_int(v) {
            add(Error, Loc::Document, format!("{k} '{v}' must be a positive integer"));
        }
    }
    if let (Ok(f), Ok(l)) = (e.num_of_features.trim().parse::<usize>(), e.num_of_labels.trim().parse::<usize>()) {
        let headers = e.headers_names.split(',').filter(|s| !s.trim().is_empty()).count();
        if headers != 0 && headers != l && headers != f + l {
            add(Info, Loc::Document, format!("headersNames has {headers} names (labels={l}, features={f})"));
        }
    }
    if let Some(p) = &e.partitioning {
        let method = p.get("method").map(crate::pyjson::scalar_to_string).unwrap_or_default();
        if !crate::exp::PARTITION_METHODS.iter().any(|(m, _)| *m == method) {
            add(Error, Loc::Document, format!("partitioning.method '{method}' must be contiguous|iid|dirichlet|shards"));
        }
        if method == "dirichlet" && !p.get("alpha").map(crate::pyjson::scalar_to_string).is_some_and(|a| positive_float(&a)) {
            add(Error, Loc::Document, "partitioning.alpha must be a positive number for dirichlet".into());
        }
    }
    if e.phases.is_empty() {
        add(Warning, Loc::Document, "experiment has no phases".into());
    }
    let mut names = HashSet::new();
    for (pi, p) in e.phases.iter().enumerate() {
        if !names.insert(&p.name) {
            add(Error, Loc::Phase(pi), format!("phase name '{}' is duplicated", p.name));
        }
        if !defs::PHASE_TYPES.contains(&p.phase_type.as_str()) {
            add(Error, Loc::Phase(pi), format!("phase {} type '{}' must be training|prediction", p.name, p.phase_type));
        }
        if p.pieces.is_empty() {
            add(Warning, Loc::Phase(pi), format!("phase {} has no source pieces", p.name));
        }
        for (si, sp) in p.pieces.iter().enumerate() {
            let loc = || Loc::Piece(pi, si);
            if sp.starting_sample.trim().parse::<u64>().is_err() {
                add(Error, loc(), format!("startingSample '{}' must be a non-negative integer", sp.starting_sample));
            }
            if !positive_int(&sp.num_of_batches) {
                add(Error, loc(), format!("numOfBatches '{}' must be a positive integer", sp.num_of_batches));
            }
            match &sp.nerltensor_type {
                None => add(Info, loc(), "nerltensorType is missing (defaults to float)".into()),
                Some(t) if !defs::NERLTENSOR_TYPES.contains(&t.as_str()) => add(Error, loc(), format!("unknown nerltensorType '{t}'")),
                _ => {}
            }
            if sp.worker_list().is_empty() {
                add(Error, loc(), format!("source piece of {} has no workers", sp.source_name));
            }
            if let Some(dc) = dc {
                if dc.entity_kind(&sp.source_name) != Some(EntityKind::Source) {
                    add(Error, loc(), format!("'{}' is not a source in the DC", sp.source_name));
                }
                for w in sp.worker_list() {
                    if dc.worker_index(&w).is_none() {
                        add(Error, loc(), format!("worker '{w}' is not defined in the DC"));
                    }
                }
            }
        }
    }
    out
}

/// Architecture fingerprint used to check that collaboration members match.
fn architecture(w: &Worker) -> String {
    if w.is_torch() {
        if !w.torch_model_spec.trim().is_empty() {
            torch_spec::parse(&w.torch_model_spec).map(|l| torch_spec::format(&l)).unwrap_or_else(|_| w.torch_model_spec.clone())
        } else {
            format!("pt:{}", w.torch.pt_path)
        }
    } else {
        format!("{}|{}|{}", w.infra_type, w.layers_sizes, w.layer_types)
    }
}

/// Validate the `collaborations` section (and legacy federated tokens).
pub fn validate_collaborations(dc: &DistributedConfig, exp: Option<&Experiment>) -> Vec<Issue> {
    use crate::collab::{self, PARADIGMS};
    let mut out = Vec::new();
    let mut add = |severity, loc, message: String| out.push(Issue { severity, doc: Doc::Dc, loc, message });
    use Severity::*;
    // legacy federated tokens
    for w in &dc.workers {
        let t = w.model.distributed_system_type.as_str();
        if matches!(t, "1" | "2" | "3" | "4" | "5" | "6") && w.model.distributed_system_token.trim().chars().count() != 5 {
            add(Error, Loc::Worker(w.name.clone()), format!("worker {}: legacy federated tokens must be exactly 5 characters", w.name));
        }
    }
    let loc = |c: &collab::Collaboration| Loc::Collaboration(c.name.clone());
    let mut names = HashSet::new();
    let mut membership: HashMap<String, Vec<String>> = HashMap::new();
    for c in &dc.collaborations {
        if c.name.trim().is_empty() {
            add(Error, loc(c), "a collaboration has no name".into());
        } else if !names.insert(c.name.clone()) {
            add(Error, loc(c), format!("collaboration name '{}' is duplicated", c.name));
        }
        if !PARADIGMS.contains(&c.paradigm.as_str()) {
            add(Error, loc(c), format!("collaboration {}: unknown paradigm '{}'", c.name, c.paradigm));
        }
        if let Some(s) = &c.strategy {
            let allowed = collab::strategies_for(&c.paradigm);
            if !allowed.contains(&s.name.as_str()) {
                add(Error, loc(c), format!("collaboration {}: unknown strategy '{}' (expected {})", c.name, s.name, allowed.join("|")));
            }
            if s.name == "fedprox" {
                let onn: Vec<String> =
                    c.members().into_iter().filter(|m| dc.workers.iter().any(|w| &w.name == m && !w.model.is_torch())).collect();
                if !onn.is_empty() {
                    add(
                        Warning,
                        loc(c),
                        format!("collaboration {}: FedProx μ applies to torch workers only ({} use OpenNN)", c.name, onn.join(",")),
                    );
                }
            }
            // the parameter rules and messages of the runtime (nerlFedConfig, collaboration_params.py)
            if c.paradigm != "fusion" && collab::STRATEGIES.contains(&s.name.as_str()) {
                let chk = collab::check_strategy_params(&s.name, &s.params);
                if let Some(e) = chk.error {
                    add(Error, loc(c), format!("collaboration {}: {e}", c.name));
                }
                // round.mode buffered reads server_lr of fedavg / fedprox (checked with the round mode)
                let buffered = c.get("round", "mode").is_some_and(|m| m.trim().eq_ignore_ascii_case("buffered"));
                let read_when_buffered: Vec<String> =
                    collab::buffered_params(&s.name).iter().map(|k| format!("strategy.params {k} is not used by {}", s.name)).collect();
                for w in chk.warnings.into_iter().filter(|w| !(buffered && read_when_buffered.contains(w))) {
                    add(Warning, loc(c), format!("collaboration {}: {w}", c.name));
                }
            }
            if s.name == "krum" || s.name == "multi_krum" {
                let n = c.trainers().len() as i64;
                let fz = s.params.get("f").map(crate::pyjson::scalar_to_string).and_then(|v| v.parse::<i64>().ok()).unwrap_or(1);
                if n <= 2 * fz + 2 {
                    add(Warning, loc(c), format!("collaboration {}: Krum needs n > 2f + 2 clients (n={n}, f={fz})", c.name));
                }
            }
        }
        if let Some(e) = c.sections.get("participation").and_then(|p| collab::check_participation(p).error) {
            add(Error, loc(c), format!("collaboration {}: {e}", c.name));
        }
        if let Some(e) = collab::check_topology_consensus(c).error {
            add(Error, loc(c), format!("collaboration {}: {e}", c.name));
        }
        let round = collab::check_round_mode(c);
        if let Some(e) = round.error {
            add(Error, loc(c), format!("collaboration {}: {e}", c.name));
        }
        for w in round.warnings {
            add(Warning, loc(c), format!("collaboration {}: {w}", c.name));
        }
        let r = &c.roles;
        let len = |l: &Option<Vec<String>>| l.as_ref().map(Vec::len).unwrap_or(0);
        match c.paradigm.as_str() {
            "federated" => {
                if len(&r.server) != 1 {
                    add(Error, loc(c), format!("federated collaboration {} needs exactly one server (has {})", c.name, len(&r.server)));
                }
                if len(&r.clients) == 0 {
                    add(Error, loc(c), format!("federated collaboration {} has no clients", c.name));
                }
            }
            "hierarchical" => {
                if len(&r.server) != 1 {
                    add(Error, loc(c), format!("hierarchical collaboration {} needs exactly one global server", c.name));
                }
                let aggs = r.aggregators.clone().unwrap_or_default();
                if aggs.is_empty() {
                    add(Error, loc(c), format!("hierarchical collaboration {} lists no aggregators", c.name));
                }
                let server = r.server.as_ref().and_then(|s| s.first()).cloned().unwrap_or_default();
                let mut seen_kids = HashSet::new();
                for (agg, kids) in &aggs {
                    if kids.is_empty() {
                        add(Warning, loc(c), format!("aggregator {agg} of {} has no clients", c.name));
                    }
                    for k in kids {
                        if k == agg || *k == server || aggs.contains_key(k) {
                            add(Error, loc(c), format!("hierarchy of {} is not a tree: {k} appears above itself", c.name));
                        }
                        if !seen_kids.insert(k.clone()) {
                            add(Error, loc(c), format!("{k} belongs to more than one aggregator in {}", c.name));
                        }
                    }
                    if *agg == server {
                        add(Error, loc(c), format!("the server of {} cannot also be an aggregator", c.name));
                    }
                }
            }
            "gossip" => {
                let peers = r.peers.clone().unwrap_or_default();
                if peers.len() < 2 {
                    add(Error, loc(c), format!("gossip collaboration {} needs at least two peers", c.name));
                }
                let graph = c.get("topology", "graph").unwrap_or_default();
                let degree = c.get("topology", "degree").and_then(|d| d.parse::<usize>().ok()).unwrap_or(2);
                if graph == "k_regular" && degree >= peers.len().max(1) {
                    add(
                        Error,
                        loc(c),
                        format!("gossip {}: degree {degree} must be lower than the number of peers ({})", c.name, peers.len()),
                    );
                }
                if graph != "connection_map" && peers.len() >= 2 && !collab::connected(&peers, &c.sync_edges()) {
                    add(Error, loc(c), format!("gossip graph of {} is not connected", c.name));
                }
            }
            "fusion" => {
                if len(&r.members) == 0 {
                    add(Error, loc(c), format!("fusion collaboration {} has no members", c.name));
                }
                if len(&r.fuser) != 1 {
                    add(Error, loc(c), format!("fusion collaboration {} needs exactly one fuser", c.name));
                }
            }
            _ => {}
        }
        for (m, role) in c.members_with_roles() {
            if dc.worker_index(&m).is_none() {
                add(Error, loc(c), format!("collaboration {} references unknown worker '{m}'", c.name));
            }
            if !(c.paradigm == "hierarchical" && role == "aggregator") {
                membership.entry(m).or_default().push(c.name.clone());
            }
        }
        if c.paradigm != "fusion" {
            let archs: HashSet<String> =
                c.members().iter().filter_map(|m| dc.workers.iter().find(|w| &w.name == m)).map(|w| architecture(&w.model)).collect();
            if archs.len() > 1 {
                add(Error, loc(c), format!("members of {} do not share the same model architecture", c.name));
            }
        }
        let n = c.trainers().len() as f64;
        if let (Some(fr), Some(mc)) = (c.get("participation", "fraction"), c.get("participation", "min_clients")) {
            if let (Ok(fr), Ok(mc)) = (fr.parse::<f64>(), mc.parse::<f64>()) {
                if !(0.0..=1.0).contains(&fr) || fr == 0.0 {
                    add(Error, loc(c), format!("collaboration {}: participation.fraction must be in (0, 1]", c.name));
                } else if (fr * n).floor() < mc {
                    add(Error, loc(c), format!("collaboration {}: fraction × clients = {:.1} < min_clients {mc}", c.name, fr * n));
                }
            }
        }
        if c.get("privacy", "mode").is_some_and(|m| m != "none")
            && c.get("privacy", "noise_multiplier").and_then(|v| v.parse::<f64>().ok()).unwrap_or(0.0) == 0.0
        {
            add(Warning, loc(c), format!("collaboration {}: differential privacy is on but noise_multiplier is 0", c.name));
        }
        if let Some(t) = &c.token {
            if t.trim().chars().count() != 5 {
                add(
                    Warning,
                    loc(c),
                    format!("collaboration {}: tokens are 5 characters (default: {})", c.name, collab::default_token(&c.name)),
                );
            }
        }
        // a casting source feeding several FL clients sends them identical data
        if let Some(e) = exp {
            let trainers: HashSet<String> = c.trainers().into_iter().collect();
            for p in e.phases.iter().filter(|p| p.phase_type == "training") {
                for sp in &p.pieces {
                    let fed: Vec<String> = sp.worker_list().into_iter().filter(|w| trainers.contains(w)).collect();
                    let casting = dc.sources.iter().any(|s| s.name == sp.source_name && s.policy == "0");
                    if casting && fed.len() > 1 {
                        add(
                            Warning,
                            loc(c),
                            format!(
                                "source {} casts identical data to {} clients of {} ({}); use one source per client or roundRobin",
                                sp.source_name,
                                fed.len(),
                                c.name,
                                fed.join(",")
                            ),
                        );
                    }
                }
            }
        }
    }
    for (w, cs) in membership {
        if cs.len() > 1 {
            add(Error, Loc::Worker(w.clone()), format!("worker {w} is in several collaborations ({})", cs.join(", ")));
        }
    }
    // image tiles of fusion collaborations: the rules and messages of src_py/apiServer/tiles.py
    let (tile_errors, tile_warnings) = crate::tiles::validate(dc);
    for (c, m) in tile_errors {
        add(Error, Loc::Collaboration(c), m);
    }
    for (c, m) in tile_warnings {
        add(Warning, Loc::Collaboration(c), m);
    }
    // the fuser combines the members' predictions: a source piece aimed at it sends data nobody uses
    if let Some(e) = exp {
        for c in dc.collaborations.iter().filter(|c| c.paradigm == "fusion") {
            for f in c.roles.fuser.iter().flatten() {
                for p in &e.phases {
                    for sp in p.pieces.iter().filter(|sp| sp.worker_list().iter().any(|w| w == f)) {
                        add(
                            Warning,
                            Loc::Collaboration(c.name.clone()),
                            format!(
                                "source {} sends phase {} data to {f}, the fuser of {}: the fuser combines the members' predictions and needs no source",
                                sp.source_name, p.name, c.name
                            ),
                        );
                    }
                }
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn api_endpoint_on_another_device_warns_with_a_fix() {
        let mut dc = DistributedConfig::new_default();
        dc.devices.push(crate::Device { name: "pc2".into(), ipv4: "10.0.0.2".into(), ..Default::default() });
        assert!(validate_dc(&dc).iter().all(|i| quick_fix(&dc, i).is_none()));
        dc.devices[0].entities.retain(|e| e != defs::API_SERVER);
        dc.devices[1].entities.push(defs::API_SERVER.into());
        let issues = validate_dc(&dc);
        let split: Vec<&Issue> = issues.iter().filter(|i| quick_fix(&dc, i).is_some()).collect();
        assert_eq!(split.len(), 1, "{issues:?}");
        let i = split[0];
        assert_eq!((i.severity, &i.loc), (Severity::Warning, &Loc::Entity(defs::MAIN_SERVER.into())));
        assert!(i.message.contains("on device pc2 but the main server is on device_1"), "{}", i.message);
        assert!(i.message.contains("one unit"), "{}", i.message);
        assert!(issues.iter().all(|i| i.severity != Severity::Error), "{issues:?}");
        let fix = quick_fix(&dc, i).unwrap();
        assert!(fix.apply(&mut dc, None));
        assert!(!dc.api_split());
        assert!(validate_dc(&dc).iter().all(|i| !i.message.starts_with(API_SPLIT_PREFIX)));
        assert!(!fix.apply(&mut dc, None));
        // an unplaced API endpoint gets the same warning and fix
        dc.devices[0].entities.retain(|e| e != defs::API_SERVER);
        let issues = validate_dc(&dc);
        let i = issues.iter().find(|i| quick_fix(&dc, i).is_some()).expect("warning");
        assert!(i.message.contains("not placed on any device"), "{}", i.message);
        // the port check names the endpoint, not the JSON key
        dc.set_api_port("0");
        assert!(validate_dc(&dc).iter().any(|i| i.severity == Severity::Error && i.message.starts_with("API endpoint port '0'")));
    }

    #[test]
    fn torch_args_like_the_bridge() {
        let mut w = Worker::new_torch_default();
        w.train_params.insert("optimizer".into(), "sgd".into());
        w.train_params.insert("optimizer_args".into(), "Momentum=0.9 nesterov=true;WD=0.01".into());
        assert_eq!(torch_param(&w, "momentum"), "0.9", "space separated, keys lower-cased");
        assert_eq!(torch_param(&w, "weight_decay"), "0.01");
        assert!(torch_training_issues(&w).is_empty(), "{:?}", torch_training_issues(&w));
        w.train_params.insert("optimizer_args".into(), "momentum=0.9, colour=red, nesterov".into());
        let issues = torch_training_issues(&w);
        assert!(issues.iter().any(|(s, m)| *s == Severity::Error && m.contains("unknown key 'colour'")), "{issues:?}");
        assert!(issues.iter().any(|(s, m)| *s == Severity::Error && m.contains("expected key=value, got 'nesterov'")));
        w.train_params.insert("optimizer_args".into(), "none".into());
        w.train_params.insert("lr_scheduler_args".into(), "step_size=3 gamma=0.5".into());
        w.train_params.insert("lr_scheduler".into(), "step".into());
        assert!(torch_training_issues(&w).is_empty(), "{:?}", torch_training_issues(&w));
        w.train_params.insert("lr_scheduler_args".into(), "momentum=0.9".into());
        assert!(torch_training_issues(&w).iter().any(|(_, m)| m.contains("unknown key 'momentum'")));
    }

    #[test]
    fn torch_training_rules() {
        let mut w = Worker::new_torch_default();
        let set = |w: &mut Worker, k: &str, v: &str| {
            w.train_params.insert(k.into(), serde_json::Value::String(v.into()));
        };
        assert!(torch_training_issues(&w).is_empty(), "{:?}", torch_training_issues(&w));
        set(&mut w, "optimizer", "sgd");
        set(&mut w, "nesterov", "true");
        set(&mut w, "momentum", "0");
        assert_eq!(torch_training_issues(&w).len(), 1);
        set(&mut w, "optimizer_args", "momentum=0.9");
        assert!(torch_training_issues(&w).is_empty(), "optimizer_args wins over the flat key");
        set(&mut w, "betas", "0.9x1.0");
        set(&mut w, "lr_scheduler", "multistep");
        set(&mut w, "milestones", "20x10");
        set(&mut w, "label_smoothing", "1");
        assert_eq!(torch_training_issues(&w).len(), 3);
        set(&mut w, "epsilon", "1e-8");
        assert_eq!(torch_param(&w, "eps"), "1e-8");
    }

    #[test]
    fn onnx_artifacts_and_fp16_rules() {
        let msgs = |w: &Worker| validate_worker(w).into_iter().map(|i| (i.severity, i.message)).collect::<Vec<_>>();
        let has = |w: &Worker, sev: Severity, part: &str| msgs(w).iter().any(|(s, m)| *s == sev && m.contains(part));
        let mut w = Worker::new_onnx_default();
        assert!(has(&w, Severity::Info, "inference-only"));
        // a non-empty directory form is trainable
        w.onnx_training_artifacts = Some(OnnxArtifacts::Directory("models/artifacts".into()));
        assert!(!has(&w, Severity::Info, "inference-only"));
        assert!(!msgs(&w).iter().any(|(s, _)| *s == Severity::Error));
        w.onnx_training_artifacts = Some(OnnxArtifacts::Directory("  ".into()));
        assert!(has(&w, Severity::Info, "inference-only"));
        w.onnx_training_artifacts = Some(OnnxArtifacts::Directory("models/training_model.onnx".into()));
        assert!(has(&w, Severity::Warning, "looks like a file"));
        // explicit files: eval_model is optional, the others are required together
        let files =
            |pairs: &[(&str, &str)]| Some(OnnxArtifacts::Files(pairs.iter().map(|(k, v)| (k.to_string(), v.to_string())).collect()));
        w.onnx_training_artifacts = files(&[("training_model", "t.onnx")]);
        assert!(has(&w, Severity::Error, "missing optimizer_model, checkpoint"));
        w.onnx_training_artifacts = files(&[("training_model", "t"), ("optimizer_model", "o"), ("checkpoint", "c"), ("extra", "x")]);
        assert!(!msgs(&w).iter().any(|(s, _)| *s == Severity::Error));
        assert!(has(&w, Severity::Warning, "no eval_model"));
        assert!(has(&w, Severity::Warning, "unknown artifact 'extra'"));
        // the inference model file may be left out when the artifacts define the model
        w.onnx_path.clear();
        assert!(!msgs(&w).iter().any(|(s, _)| *s == Severity::Error));
        w.onnx_training_artifacts = None;
        assert!(has(&w, Severity::Error, "needs an ONNX model file"));
        // FP16 variant
        let mut w = Worker::new_onnx_default();
        w.train_params.insert("model_dtype".into(), "float16".into());
        assert!(has(&w, Severity::Error, "half-precision model file"));
        w.train_params.insert("model_dtype".into(), "match_input".into());
        assert!(has(&w, Severity::Warning, "half-precision model file"));
        w.onnx_fp16_path = "m16.onnx".into();
        assert!(!has(&w, Severity::Warning, "half-precision model file"));
        w.onnx_fp16_path = "m16.bin".into();
        assert!(has(&w, Severity::Warning, "does not end with .onnx"));
    }

    #[test]
    fn link_properties_are_validated() {
        let dc = DistributedConfig::new_default();
        let mut cm = ConnectionMap::star(&dc);
        assert!(validate_conn(&cm, &dc).is_empty());
        crate::links::set_number(&mut cm, "router_1<->client_1", "lossPct", "150");
        crate::links::set_number(&mut cm, "client_1->source_1", "latencyMs", "5");
        let errs: Vec<Issue> = validate_conn(&cm, &dc).into_iter().filter(|i| i.severity == Severity::Error).collect();
        assert_eq!(errs.len(), 2, "{errs:?}");
        assert!(errs
            .iter()
            .any(|i| i.loc == Loc::Link("router_1".into(), "client_1".into()) && i.message.contains("lossPct must be <= 100")));
        assert!(errs.iter().any(|i| i.message.contains("client_1 and source_1 are not adjacent")));
        // removing the link removes its properties
        cm.disconnect("client_1", "router_1");
        assert!(crate::links::keys_for(&cm, "router_1", "client_1").is_empty());
        cm.remove_entity("source_1");
        assert!(crate::links::section(&cm).is_none());
    }

    #[test]
    fn routing_is_validated_with_quick_fixes() {
        let mut dc = DistributedConfig::new_default();
        dc.routers.push(crate::dc::Router { name: "r2".into(), port: "8090".into(), policy: "7".into(), ..Default::default() });
        dc.routers.push(crate::dc::Router { name: "r3".into(), port: "8091".into(), policy: "0".into(), ..Default::default() });
        dc.routers[0].extras.insert("failover".into(), serde_json::json!("true"));
        let mut cm = ConnectionMap::star(&dc);
        cm.connect("router_1", "r2", |n| n.starts_with('r')).unwrap();
        cm.connect("r2", "r3", |n| n.starts_with('r')).unwrap();
        cm.disconnect("router_1", "r3"); // a chain r1 - r2 - r3: c1 reaches r3 in 3 hops
        let wire_spec = crate::nerl_settings::spec_of(&["transport", "wire"]).unwrap();
        crate::nerl_settings::set(&mut dc.settings.extras, wire_spec, "legacy"); // failover needs frames
                                                                                 // the DC reports the policy once
        let dc_issues = validate_dc(&dc);
        let unknown =
            dc_issues.iter().find(|i| i.message == "router r2: unknown policy 7, using 0 (shortest path)").expect("policy warning");
        assert_eq!(quick_fix(&dc, unknown), Some(QuickFix::UseShortestPath("r2".into())));
        let issues = validate_conn(&cm, &dc);
        assert!(!issues.iter().any(|i| i.message.contains("unknown policy")), "{issues:?}");
        let wire = issues.iter().find(|i| i.message.contains("failover has no effect")).expect("failover warning");
        assert_eq!((wire.doc.clone(), wire.loc.clone()), (Doc::Dc, Loc::Entity("router_1".into())));
        assert_eq!(quick_fix(&dc, wire), Some(QuickFix::UseFrameWire));
        assert!(issues.iter().any(|i| i.severity == Severity::Info && i.message.starts_with("router router_1: failover covers")));
        // a hop limit below the longest path
        let ttl = crate::nerl_settings::spec_of(&["routing", "ttl"]).unwrap();
        crate::nerl_settings::set(&mut dc.settings.extras, ttl, "2");
        let issues = validate_conn(&cm, &dc);
        let e = issues.iter().find(|i| i.message.starts_with("nerlnetSettings.routing.ttl 2")).expect("ttl error");
        assert_eq!(e.loc, Loc::Settings);
        let fix = quick_fix(&dc, e).expect("ttl fix");
        assert_eq!(fix, QuickFix::RaiseTtl(3));
        assert!(fix.apply(&mut dc, None));
        assert!(!validate_conn(&cm, &dc).iter().any(|i| i.severity == Severity::Error));
        // a hop limit enough for every forwarding path but not for a failover detour
        let detour = Issue {
            severity: Severity::Warning,
            doc: Doc::Conn,
            loc: Loc::Settings,
            message: "nerlnetSettings.routing.ttl 4 should be at least 5, the longest path with one failover detour \
                      (a \u{2192} r1 \u{2192} r4 \u{2192} r3 \u{2192} r2 \u{2192} b, detour at r1 via r4); frames on that detour would expire"
                .into(),
        };
        assert_eq!(quick_fix(&dc, &detour), Some(QuickFix::RaiseTtl(5)));
        // an invalid static route is removed by its fix
        crate::routing::set_static_route(&mut cm, "router_1", "source_1", "client_1");
        let issues = validate_conn(&cm, &dc);
        let e = issues.iter().find(|i| i.message.starts_with("static route router_1")).expect("static route error");
        assert_eq!(e.loc, Loc::Entity("router_1".into()));
        let fix = quick_fix(&dc, e).expect("static fix");
        assert_eq!(fix, QuickFix::RemoveStaticRoute("router_1".into(), "source_1".into()));
        assert!(fix.apply(&mut dc, Some(&mut cm)));
        assert!(crate::routing::routing_section(&cm).is_none());
        // outages warn about older devices
        crate::links::set_outages(&mut cm, "router_1->client_1", Some(&[(1000.0, 2000.0)]));
        assert!(validate_conn(&cm, &dc).iter().any(|i| i.message.starts_with("link router_1->client_1 uses outages")));
    }

    #[test]
    fn advanced_settings_are_validated() {
        let mut dc = DistributedConfig::new_default();
        let wire = crate::nerl_settings::spec_of(&["transport", "wire"]).unwrap();
        crate::nerl_settings::set(&mut dc.settings.extras, wire, "udp");
        dc.settings.extras.insert("futureKey".into(), serde_json::json!(1));
        let issues = validate_dc(&dc);
        assert!(issues.iter().any(|i| i.severity == Severity::Error && i.message.contains("nerlnetSettings.transport.wire")));
        assert!(issues.iter().any(|i| i.severity == Severity::Info && i.message.contains("futureKey")));
        crate::nerl_settings::set(&mut dc.settings.extras, wire, "frame");
        assert!(!validate_dc(&dc).iter().any(|i| i.severity == Severity::Error));
    }

    #[test]
    fn default_project_is_clean() {
        let dc = DistributedConfig::new_default();
        let errs: Vec<_> = validate_dc(&dc).into_iter().filter(|i| i.severity == Severity::Error).collect();
        assert!(errs.is_empty(), "{errs:?}");
        let cm = ConnectionMap::star(&dc);
        assert!(validate_conn(&cm, &dc).is_empty());
    }

    #[test]
    fn detects_problems() {
        let mut dc = DistributedConfig::new_default();
        dc.routers[0].port = dc.clients[0].port.clone();
        dc.workers[0].model = crate::worker::Worker::new_default();
        dc.workers[0].model.layer_types = "1,3,3".into();
        let issues = validate_dc(&dc);
        assert!(issues.iter().any(|i| i.message.contains("port")));
        assert!(issues.iter().any(|i| i.message.contains("differ in length")));
        assert!(valid_ipv4("10.0.0.1") && !valid_ipv4("10.0.0") && !valid_ipv4("x.x.x.x"));
    }

    #[test]
    fn federated_groups() {
        let mut dc = DistributedConfig::new_default();
        dc.workers[0].model.distributed_system_type = "1".into();
        dc.workers[0].model.distributed_system_token = "9922u".into();
        assert!(validate_dc(&dc).iter().any(|i| i.message.contains("exactly one server")));
    }
}
