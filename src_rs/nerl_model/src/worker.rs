//! Worker (ML model) definition.
//!
//! Two JSON flavours are supported:
//! * the OpenNN-style entry produced by NerlPlanner (`JsonElementWorker.py`),
//! * the libtorch entry (`infraType: "torch"`) with `pt_*` metadata or a
//!   `torch_model_spec` DSL, plus a `train_params` object.
//!
//! Unchanged workers are written back byte-for-byte as they were read, and
//! keep the `model_sha` key they were stored under.

use crate::defs::{self, docs, keys};
use crate::pyjson;
use crate::ModelError;
use indexmap::IndexMap;
use serde_json::{Map, Value};

#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct Layer {
    pub size: String,
    pub layer_type: String,
    pub function: String,
}

/// libtorch artifact metadata consumed by `jsonParser:maybe_add_torch_metadata/4`.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct TorchMeta {
    pub pt_path: String,
    pub pt_format: String,
    pub pt_checksum: String,
    pub pt_description: String,
}

impl TorchMeta {
    pub fn is_empty(&self) -> bool {
        self.pt_path.is_empty() && self.pt_format.is_empty() && self.pt_checksum.is_empty() && self.pt_description.is_empty()
    }
}

/// Where a worker came from; never affects equality.
#[derive(Clone, Debug, Default)]
pub struct Origin(Option<Box<OriginData>>);

#[derive(Clone, Debug)]
struct OriginData {
    snapshot: Worker,
    raw: Map<String, Value>,
    sha: Option<String>,
}

impl PartialEq for Origin {
    fn eq(&self, _other: &Self) -> bool {
        true
    }
}

/// Which set of OpenNN keys were present when loaded (torch entries omit them).
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct PresentKeys {
    pub opennn_fields: bool,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Worker {
    pub model_type: String,
    pub model_args: String,
    pub layers_sizes: String,
    pub layer_types: String,
    pub layers_functions: String,
    pub loss_method: String,
    pub loss_args: String,
    pub lr: String,
    pub epochs: String,
    pub optimizer: String,
    pub optimizer_args: String,
    pub infra_type: String,
    pub distributed_system_type: String,
    pub distributed_system_args: String,
    pub distributed_system_token: String,
    pub torch: TorchMeta,
    /// Layer DSL for libtorch workers built from a spec instead of a `.pt`.
    pub torch_model_spec: String,
    /// ONNX Runtime model file.
    pub onnx_path: String,
    pub onnx_checksum: String,
    /// Optional ORT training artifacts (`training_model`, `eval_model`, …).
    pub onnx_training_artifacts: IndexMap<String, String>,
    /// Whether `onnx_training_artifacts` was present (possibly empty).
    pub has_training_artifacts: bool,
    /// libtorch / ONNX training parameters; values keep their JSON type.
    pub train_params: IndexMap<String, Value>,
    /// Documentation keys as loaded (`_doc_*`), regenerated on change.
    pub docs: IndexMap<String, String>,
    /// Unknown keys, preserved in order.
    pub extras: IndexMap<String, Value>,
    /// A custom `model_sha` key (e.g. `torch_s1w4_v160`). `None` means the key
    /// is the sha256 computed like NerlPlanner.
    pub model_key: Option<String>,
    pub present: PresentKeys,
    pub origin: Origin,
}

pub fn is_sha256_hex(s: &str) -> bool {
    s.len() == 64 && s.chars().all(|c| c.is_ascii_hexdigit())
}

impl Worker {
    /// A sensible OpenNN starting model (the synthetic 3-gaussians MLP).
    pub fn new_default() -> Worker {
        Worker {
            model_type: "2".into(),
            model_args: String::new(),
            layers_sizes: "5,16,8,3".into(),
            layer_types: "1,3,3,5".into(),
            layers_functions: "1,6,6,4".into(),
            loss_method: "6".into(),
            loss_args: String::new(),
            lr: "0.001".into(),
            epochs: "1".into(),
            optimizer: "5".into(),
            optimizer_args: String::new(),
            infra_type: "0".into(),
            distributed_system_type: "0".into(),
            distributed_system_args: String::new(),
            distributed_system_token: "none".into(),
            present: PresentKeys { opennn_fields: true },
            ..Default::default()
        }
    }

    /// A libtorch model defined by a layer spec.
    pub fn new_torch_default() -> Worker {
        let mut w = Worker {
            infra_type: defs::INFRA_TORCH.into(),
            distributed_system_type: "0".into(),
            distributed_system_token: "none".into(),
            torch_model_spec: "linear(in=5,out=16); relu(); linear(in=16,out=3); log_softmax(dim=1)".into(),
            ..Default::default()
        };
        for (k, v) in [
            ("lr", Value::from("0.001")),
            ("epochs", Value::from("1")),
            ("optimizer", Value::from("adam")),
            ("loss", Value::from("nll")),
            ("batch_size", Value::from("50")),
            ("input_tensor_shape", serde_json::json!([50, 5])),
            ("labels_shape", serde_json::json!([50, 3])),
            ("labels_offset", Value::from("default")),
            ("w_init_rand", Value::from("True")),
            ("device", Value::from("auto")),
        ] {
            w.train_params.insert(k.into(), v);
        }
        w
    }

    pub fn from_json_str(text: &str) -> Result<Worker, ModelError> {
        let v: Value = serde_json::from_str(text)?;
        Worker::from_value(&v)
    }

    pub fn from_value(v: &Value) -> Result<Worker, ModelError> {
        Self::from_value_with_sha(v, None)
    }

    /// Parse a worker object; `sha` is the key it was stored under in a DC.
    pub fn from_value_with_sha(v: &Value, sha: Option<&str>) -> Result<Worker, ModelError> {
        let obj = v.as_object().ok_or_else(|| ModelError::Format("worker must be a JSON object".into()))?;
        let has_any = obj.contains_key(keys::LAYER_SIZES) || obj.contains_key(keys::INFRA_TYPE);
        if !has_any {
            return Err(ModelError::Format(format!("worker has neither '{}' nor '{}'", keys::LAYER_SIZES, keys::INFRA_TYPE)));
        }
        let mut w = Worker::default();
        let mut legacy_loss_args: Option<String> = None;
        let mut has_loss_args = false;
        for (k, val) in obj {
            let s = || pyjson::scalar_to_string(val);
            match k.as_str() {
                keys::MODEL_TYPE => w.model_type = s(),
                keys::MODEL_ARGS => w.model_args = s(),
                keys::LAYER_SIZES => {
                    w.present.opennn_fields = true;
                    w.layers_sizes = s()
                }
                keys::LAYER_TYPES => w.layer_types = s(),
                keys::LAYERS_FUNCTIONS => w.layers_functions = s(),
                keys::LOSS_METHOD => w.loss_method = s(),
                keys::LOSS_ARGS => {
                    has_loss_args = true;
                    w.loss_args = s()
                }
                keys::LOSS_ARGS_LEGACY => legacy_loss_args = Some(s()),
                keys::LEARNING_RATE => w.lr = s(),
                keys::EPOCHS => w.epochs = s(),
                keys::OPTIMIZER => w.optimizer = s(),
                keys::OPTIMIZER_ARGS => w.optimizer_args = s(),
                keys::INFRA_TYPE => {
                    let t = s();
                    // numeric codes are accepted; "torch" / "onnx" are canonical
                    w.infra_type = match t.as_str() {
                        defs::INFRA_TORCH_CODE => defs::INFRA_TORCH.into(),
                        defs::INFRA_ONNX_CODE => defs::INFRA_ONNX.into(),
                        _ => t,
                    };
                }
                keys::ONNX_PATH => w.onnx_path = s(),
                keys::ONNX_CHECKSUM => w.onnx_checksum = s(),
                keys::ONNX_TRAINING_ARTIFACTS if val.is_object() => {
                    w.has_training_artifacts = true;
                    for (ak, av) in val.as_object().into_iter().flatten() {
                        w.onnx_training_artifacts.insert(ak.clone(), pyjson::scalar_to_string(av));
                    }
                }
                keys::DISTRIBUTED_SYSTEM_TYPE => w.distributed_system_type = s(),
                keys::DISTRIBUTED_SYSTEM_ARGS => w.distributed_system_args = s(),
                keys::DISTRIBUTED_SYSTEM_TOKEN => w.distributed_system_token = s(),
                keys::PT_PATH => w.torch.pt_path = s(),
                keys::PT_FORMAT => w.torch.pt_format = s(),
                keys::PT_CHECKSUM => w.torch.pt_checksum = s(),
                keys::PT_DESCRIPTION => w.torch.pt_description = s(),
                keys::TORCH_MODEL_SPEC => w.torch_model_spec = s(),
                keys::TRAIN_PARAMS if val.is_object() => {
                    for (pk, pv) in val.as_object().into_iter().flatten() {
                        w.train_params.insert(pk.clone(), pv.clone());
                    }
                }
                other if other.starts_with(keys::DOC_PREFIX) => {
                    w.docs.insert(other.to_string(), s());
                }
                _ => {
                    w.extras.insert(k.clone(), val.clone());
                }
            }
        }
        if !has_loss_args {
            if let Some(l) = legacy_loss_args {
                w.loss_args = l;
            }
        }
        if let Some(key) = sha {
            if !is_sha256_hex(key) {
                w.model_key = Some(key.to_string());
            }
        }
        let snapshot = w.clone();
        w.origin = Origin(Some(Box::new(OriginData { snapshot, raw: obj.clone(), sha: sha.map(str::to_string) })));
        Ok(w)
    }

    pub fn is_pristine(&self) -> bool {
        matches!(&self.origin.0, Some(o) if o.snapshot == *self)
    }

    pub fn detach(&mut self) {
        self.origin = Origin(None);
    }

    pub fn is_torch(&self) -> bool {
        self.infra_type.eq_ignore_ascii_case(defs::INFRA_TORCH) || self.infra_type == defs::INFRA_TORCH_CODE
    }

    pub fn is_onnx(&self) -> bool {
        self.infra_type.eq_ignore_ascii_case(defs::INFRA_ONNX) || self.infra_type == defs::INFRA_ONNX_CODE
    }

    pub fn is_opennn(&self) -> bool {
        self.infra_type == "0"
    }

    /// A legacy OpenNN / Wolfram worker (imported, to be converted to torch).
    pub fn is_legacy(&self) -> bool {
        !self.is_torch() && !self.is_onnx()
    }

    /// Whether the OpenNN layer fields are part of this worker's JSON.
    pub fn uses_opennn_fields(&self) -> bool {
        self.is_legacy() || self.present.opennn_fields || !self.layers_sizes.is_empty()
    }

    /// An ONNX Runtime worker (inference unless training artifacts are given).
    pub fn new_onnx_default() -> Worker {
        let mut w = Worker {
            infra_type: defs::INFRA_ONNX.into(),
            distributed_system_type: "0".into(),
            distributed_system_token: "none".into(),
            onnx_path: "models/model.onnx".into(),
            ..Default::default()
        };
        for (k, v) in [
            ("execution_provider", Value::from("auto")),
            ("graph_optimization", Value::from("all")),
            ("input_tensor_shape", serde_json::json!([50, 5])),
            ("labels_shape", serde_json::json!([50, 3])),
            ("batch_size", Value::from("50")),
        ] {
            w.train_params.insert(k.into(), v);
        }
        w
    }

    /// Canonical `(key, value)` pairs. OpenNN workers follow the exact order of
    /// `Worker.get_as_dict()` in NerlPlanner; torch workers follow the v1.7.0
    /// torch contract. Nerlnet extensions and unknown keys follow.
    pub fn canonical_pairs(&self, documentation: bool) -> Vec<(String, Value)> {
        let s = |x: &str| Value::String(x.to_string());
        let mut pairs: Vec<(String, Value)> = Vec::new();
        let mut push = |k: &str, v: Value| pairs.push((k.to_string(), v));
        if self.uses_opennn_fields() {
            push(keys::MODEL_TYPE, s(&self.model_type));
            push(keys::MODEL_TYPE_DOC, s(&docs::model_type()));
            push(keys::MODEL_ARGS, s(&self.model_args));
            push(keys::MODEL_ARGS_DOC, s(docs::MODEL_ARGS));
            push(keys::LAYER_SIZES, s(&self.layers_sizes));
            push(keys::LAYER_SIZES_DOC, s(docs::LAYER_SIZES));
            push(keys::LAYER_TYPES, s(&self.layer_types));
            push(keys::LAYER_TYPES_DOC, s(&docs::layer_types()));
            push(keys::LAYERS_FUNCTIONS, s(&self.layers_functions));
            push(keys::LAYERS_FUNCTIONS_ACTIVATION_DOC, s(&docs::activation()));
            push(keys::LAYERS_FUNCTIONS_POOLING_DOC, s(&docs::pooling()));
            push(keys::LAYERS_FUNCTIONS_PROBABILISTIC_DOC, s(&docs::probabilistic()));
            push(keys::LAYERS_FUNCTIONS_SCALER_DOC, s(&docs::scaler()));
            push(keys::LOSS_METHOD, s(&self.loss_method));
            push(keys::LOSS_METHOD_DOC, s(&docs::loss_method()));
            push(keys::LOSS_ARGS, s(&self.loss_args));
            push(keys::LOSS_ARGS_DOC, s(docs::LOSS_ARGS));
            push(keys::LEARNING_RATE, s(self.lr.trim()));
            push(keys::LEARNING_RATE_DOC, s(docs::LEARNING_RATE));
            push(keys::EPOCHS, s(self.epochs.trim()));
            push(keys::EPOCHS_DOC, s(docs::EPOCHS));
            push(keys::OPTIMIZER, s(&self.optimizer));
            push(keys::OPTIMIZER_DOC, s(&docs::optimizer()));
            push(keys::OPTIMIZER_ARGS, s(&self.optimizer_args));
            push(keys::OPTIMIZER_ARGS_DOC, s(docs::OPTIMIZER_ARGS));
            push(keys::INFRA_TYPE, s(&self.infra_type));
            push(keys::INFRA_TYPE_DOC, s(&docs::infra_type()));
            push(keys::DISTRIBUTED_SYSTEM_TYPE, s(&self.distributed_system_type));
            push(keys::DISTRIBUTED_SYSTEM_TYPE_DOC, s(&docs::distributed_system_type()));
            push(keys::DISTRIBUTED_SYSTEM_ARGS, s(&self.distributed_system_args));
            push(keys::DISTRIBUTED_SYSTEM_ARGS_DOC, s(docs::DISTRIBUTED_SYSTEM_ARGS));
            push(keys::DISTRIBUTED_SYSTEM_TOKEN, s(&self.distributed_system_token));
            push(keys::DISTRIBUTED_SYSTEM_TOKEN_DOC, s(docs::DISTRIBUTED_SYSTEM_TOKEN));
        } else {
            push(keys::INFRA_TYPE, s(&self.infra_type));
            push(keys::INFRA_TYPE_DOC, s(&docs::infra_type()));
            push(keys::DISTRIBUTED_SYSTEM_TYPE, s(&self.distributed_system_type));
            push(keys::DISTRIBUTED_SYSTEM_ARGS, s(&self.distributed_system_args));
            push(keys::DISTRIBUTED_SYSTEM_TOKEN, s(&self.distributed_system_token));
        }
        let t = &self.torch;
        for (k, v) in [
            (keys::PT_PATH, &t.pt_path),
            (keys::PT_FORMAT, &t.pt_format),
            (keys::PT_CHECKSUM, &t.pt_checksum),
            (keys::PT_DESCRIPTION, &t.pt_description),
            (keys::TORCH_MODEL_SPEC, &self.torch_model_spec),
            (keys::ONNX_PATH, &self.onnx_path),
            (keys::ONNX_CHECKSUM, &self.onnx_checksum),
        ] {
            if !v.is_empty() {
                push(k, s(v));
            }
        }
        if self.has_training_artifacts || !self.onnx_training_artifacts.is_empty() {
            let m: Map<String, Value> = self.onnx_training_artifacts.iter().map(|(k, v)| (k.clone(), s(v))).collect();
            push(keys::ONNX_TRAINING_ARTIFACTS, Value::Object(m));
        }
        if !self.train_params.is_empty() {
            let m: Map<String, Value> = self.train_params.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
            push(keys::TRAIN_PARAMS, Value::Object(m));
        }
        if !documentation {
            pairs.retain(|(k, _)| !k.starts_with(keys::DOC_PREFIX));
        } else {
            // documentation keys that we do not generate are kept verbatim
            for (k, v) in &self.docs {
                if !pairs.iter().any(|(pk, _)| pk == k) {
                    pairs.push((k.clone(), s(v)));
                }
            }
        }
        for (k, v) in &self.extras {
            pairs.push((k.clone(), v.clone()));
        }
        pairs
    }

    pub fn to_value(&self, documentation: bool) -> Value {
        if self.is_pristine() {
            if let Some(o) = &self.origin.0 {
                let mut raw = o.raw.clone();
                if !documentation {
                    raw.retain(|k, _| !k.starts_with(keys::DOC_PREFIX));
                }
                return Value::Object(raw);
            }
        }
        Value::Object(self.canonical_pairs(documentation).into_iter().collect())
    }

    pub fn to_json_string(&self, documentation: bool) -> String {
        pyjson::dumps(&self.to_value(documentation))
    }

    /// The key this worker's model is stored under in `model_sha`.
    ///
    /// * a custom key (non-sha label) is kept as is;
    /// * unchanged workers keep the key they were loaded with;
    /// * otherwise sha256 of `repr(OrderedDict(...))` of the documented dict,
    ///   exactly like `Worker.get_sha()` in NerlPlanner.
    pub fn sha(&self) -> String {
        if let Some(k) = &self.model_key {
            if !k.trim().is_empty() {
                return k.trim().to_string();
            }
        }
        if self.is_pristine() {
            if let Some(OriginData { sha: Some(sha), .. }) = self.origin.0.as_deref() {
                return sha.clone();
            }
        }
        let v = self.to_value(true);
        sha_of_object(v.as_object().expect("worker is an object"))
    }

    // ----- OpenNN layer helpers -----

    pub fn layers(&self) -> Vec<Layer> {
        let split = |s: &str| -> Vec<String> {
            if s.trim().is_empty() {
                Vec::new()
            } else {
                s.split(',').map(|x| x.trim().to_string()).collect()
            }
        };
        let sizes = split(&self.layers_sizes);
        let types = split(&self.layer_types);
        let funcs = split(&self.layers_functions);
        let n = sizes.len().max(types.len()).max(funcs.len());
        (0..n)
            .map(|i| Layer {
                size: sizes.get(i).cloned().unwrap_or_default(),
                layer_type: types.get(i).cloned().unwrap_or_default(),
                function: funcs.get(i).cloned().unwrap_or_default(),
            })
            .collect()
    }

    pub fn set_layers(&mut self, layers: &[Layer]) {
        self.layers_sizes = layers.iter().map(|l| l.size.as_str()).collect::<Vec<_>>().join(",");
        self.layer_types = layers.iter().map(|l| l.layer_type.as_str()).collect::<Vec<_>>().join(",");
        self.layers_functions = layers.iter().map(|l| l.function.as_str()).collect::<Vec<_>>().join(",");
    }

    pub fn list_lengths(&self) -> (usize, usize, usize) {
        let c = |s: &str| if s.trim().is_empty() { 0 } else { s.split(',').count() };
        (c(&self.layers_sizes), c(&self.layer_types), c(&self.layers_functions))
    }

    pub fn train_param_str(&self, key: &str) -> String {
        self.train_params.get(key).map(pyjson::scalar_to_string).unwrap_or_default()
    }

    pub fn summary(&self) -> String {
        use crate::labels::value;
        let lr = |v: &str| if v.is_empty() { String::new() } else { format!(" · learning rate {v}") };
        if self.is_onnx() {
            let file = self.onnx_path.rsplit('/').next().unwrap_or("");
            let mode = if self.onnx_training_artifacts.is_empty() { "inference only" } else { "trainable" };
            let ep = self.train_param_str("execution_provider");
            return format!(
                "ONNX Runtime · {} · {mode}{}",
                if file.is_empty() { "no model file".to_string() } else { format!("model file: {file}") },
                if ep.is_empty() { String::new() } else { format!(" · {}", value("execution_provider", &ep)) }
            );
        }
        if self.is_torch() {
            let src = if !self.torch_model_spec.is_empty() {
                format!("Layer designer · {} layers", crate::torch_spec::parse(&self.torch_model_spec).map(|l| l.len()).unwrap_or(0))
            } else if !self.torch.pt_path.is_empty() {
                format!("TorchScript file: {}", self.torch.pt_path.rsplit('/').next().unwrap_or(""))
            } else {
                "no model source".into()
            };
            let opt = self.train_param_str("optimizer");
            let opt = if opt.is_empty() { String::new() } else { format!(" · {}", value("optimizer", &opt.to_ascii_lowercase())) };
            format!("libtorch · {src}{opt}{}", lr(&self.train_param_str("lr")))
        } else {
            format!(
                "legacy {} · {} · {} layers · {} · {}{}",
                defs::name_of(defs::INFRA_TYPES, &self.infra_type).unwrap_or("?"),
                defs::name_of(defs::MODEL_TYPES, &self.model_type).unwrap_or("?"),
                self.layers().len(),
                defs::name_of(defs::OPTIMIZERS, &self.optimizer).unwrap_or("?"),
                defs::name_of(defs::LOSS_METHODS, &self.loss_method).unwrap_or("?"),
                lr(&self.lr)
            )
        }
    }
}

/// sha256 of `repr(OrderedDict)` of a stored worker object (values stringified).
pub fn sha_of_object(obj: &Map<String, Value>) -> String {
    let pairs: Vec<(String, String)> = obj
        .iter()
        .map(|(k, v)| {
            let s = match v {
                Value::Object(_) | Value::Array(_) => v.to_string(),
                other => pyjson::scalar_to_string(other),
            };
            (k.clone(), s)
        })
        .collect();
    pyjson::sha256_hex(&pyjson::ordered_dict_repr(pairs.iter().map(|(k, v)| (k.as_str(), v.as_str()))))
}

/// A random distributed-system token: four digits and a letter (e.g. `9922u`).
pub fn generate_token(seed: u64) -> String {
    let mut x = seed ^ 0x9E37_79B9_7F4A_7C15;
    let mut next = || {
        x ^= x << 13;
        x ^= x >> 7;
        x ^= x << 17;
        x
    };
    let digits: String = (0..4).map(|_| char::from(b'0' + (next() % 10) as u8)).collect();
    let letters = b"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ";
    let letter = letters[(next() % letters.len() as u64) as usize] as char;
    format!("{digits}{letter}")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn layers_roundtrip() {
        let mut w = Worker::new_default();
        let mut l = w.layers();
        assert_eq!(l.len(), 4);
        l.push(Layer { size: "2".into(), layer_type: "3".into(), function: "6".into() });
        w.set_layers(&l);
        assert_eq!(w.layers_sizes, "5,16,8,3,2");
        assert_eq!(w.list_lengths(), (5, 5, 5));
    }

    #[test]
    fn pristine_and_modified() {
        let w0 = Worker::new_default();
        let text = w0.to_json_string(true);
        let mut w = Worker::from_json_str(&text).unwrap();
        assert!(w.is_pristine());
        assert_eq!(w.to_json_string(true), text);
        w.lr = "0.01".into();
        assert!(!w.is_pristine());
        assert!(w.to_json_string(true).contains("\"lr\": \"0.01\""));
    }

    #[test]
    fn torch_code_two_is_canonicalised() {
        let mut w = Worker::from_json_str(r#"{"infraType": "2", "torch_model_spec": "linear(in=2,out=1)"}"#).unwrap();
        assert!(w.is_torch());
        w.distributed_system_type = "0".into();
        let v = w.to_value(true);
        assert_eq!(v["infraType"], "torch");
        assert!(v.get("layersSizes").is_none());
    }

    #[test]
    fn custom_model_key_is_kept() {
        let v = serde_json::json!({"infraType": "torch", "pt_path": "a.pt"});
        let mut w = Worker::from_value_with_sha(&v, Some("torch_v1")).unwrap();
        w.torch.pt_path = "b.pt".into();
        assert_eq!(w.sha(), "torch_v1");
    }

    #[test]
    fn token_shape() {
        let t = generate_token(42);
        assert_eq!(t.len(), 5);
        assert!(t[..4].chars().all(|c| c.is_ascii_digit()));
        assert!(t.chars().last().unwrap().is_ascii_alphabetic());
    }
}

#[cfg(test)]
mod summary_tests {
    use super::*;

    /// Summaries are shown as subtitles and table rows: friendly terms only.
    #[test]
    fn summaries_have_no_raw_tokens() {
        let mut workers: Vec<Worker> = crate::presets::PRESETS.iter().map(|p| (p.build)()).collect();
        workers.push(Worker::new_torch_default());
        workers.push(Worker::new_onnx_default());
        let mut pt = Worker::new_torch_default();
        pt.torch_model_spec.clear();
        pt.torch.pt_path = "/models/net.pt".into();
        workers.push(pt);
        for w in &workers {
            let s = w.summary();
            for raw in [" lr ", "spec", " pt ", "pt_path", "model_sha", "infraType", "onnx_path", "nerltensorType", "distributedSystem"] {
                assert!(!s.contains(raw), "summary '{s}' contains raw '{}'", raw.trim());
            }
            if w.is_torch() {
                let opt = w.train_param_str("optimizer");
                if !opt.is_empty() {
                    assert!(s.contains(&crate::labels::value("optimizer", &opt.to_ascii_lowercase())), "{s}");
                }
            }
        }
    }
}
