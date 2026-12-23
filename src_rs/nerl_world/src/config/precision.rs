//! Precision of a run: the wire type of streamed tensors (`nerltensorType`
//! per source piece) and the compute dtype of torch workers
//! (`train_params.model_dtype`).
//!
//! A [`PrecisionPlan`] is applied to *copies* of the configuration used for a
//! run; the user's originals change only when they explicitly save. The same
//! module estimates how many bytes the sources put on the wire so that
//! precision variants can be compared even when the cluster does not report
//! byte counters.

use indexmap::IndexMap;
use nerl_model::defs::{nerltensor_bytes, NERLTENSOR_TYPES, TORCH_MODEL_DTYPES};
use nerl_model::{DistributedConfig, Experiment};
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Wire type used when a source piece does not specify one.
pub const DEFAULT_WIRE: &str = "float";

/// Elements in a NerlTensor header (the dimensions travel with the data).
const NERLTENSOR_HEADER_ELEMS: f64 = 3.0;

/// Friendly label of a nerltensor type ("float16" → "FP16").
pub fn wire_label(t: &str) -> &'static str {
    match t {
        "float" => "FP32",
        "double" => "FP64",
        "float16" => "FP16",
        "bfloat16" => "BF16",
        "int32" => "INT32",
        "int16" => "INT16",
        "uint8" => "UINT8",
        "int8" => "INT8",
        _ => "?",
    }
}

/// All wire types, in UI order (most useful first).
pub fn wire_types() -> Vec<&'static str> {
    let order = [
        "float", "float16", "bfloat16", "uint8", "int8", "int16", "int32", "double",
    ];
    let mut v: Vec<&'static str> = order
        .iter()
        .copied()
        .filter(|t| NERLTENSOR_TYPES.contains(t))
        .collect();
    v.extend(
        NERLTENSOR_TYPES
            .iter()
            .copied()
            .filter(|t| !order.contains(t)),
    );
    v
}

/// Model dtypes accepted by the libtorch and ONNX Runtime bridges.
pub fn model_dtypes() -> &'static [&'static str] {
    TORCH_MODEL_DTYPES
}

/// Key of a source piece inside a plan: `"<phase name>/<source name>"`.
pub fn piece_key(phase: &str, source: &str) -> String {
    format!("{phase}/{source}")
}

/// What to change for a run. Everything is optional: an empty plan keeps the files as they are.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct PrecisionPlan {
    /// Wire type for every source piece (overridden by `per_piece`).
    #[serde(default)]
    pub wire: Option<String>,
    /// Wire type per piece key (see [`piece_key`]).
    #[serde(default)]
    pub per_piece: IndexMap<String, String>,
    /// `model_dtype` for every torch worker.
    #[serde(default)]
    pub model_dtype: Option<String>,
}

impl PrecisionPlan {
    /// A plan that sets one wire type everywhere.
    #[cfg(test)]
    pub fn uniform(wire: &str, model_dtype: Option<&str>) -> PrecisionPlan {
        PrecisionPlan {
            wire: Some(wire.to_string()),
            per_piece: IndexMap::new(),
            model_dtype: model_dtype.map(str::to_string),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.wire.is_none() && self.per_piece.is_empty() && self.model_dtype.is_none()
    }

    /// Short label used for variant folder names and charts.
    pub fn label(&self) -> String {
        let mut s = match (&self.wire, self.per_piece.is_empty()) {
            (Some(w), true) => wire_label(w).to_string(),
            (Some(w), false) => format!("{}+custom", wire_label(w)),
            (None, false) => "custom".to_string(),
            (None, true) => "as-configured".to_string(),
        };
        if let Some(d) = &self.model_dtype {
            s.push_str(&format!(" · model {d}"));
        }
        s
    }
}

/// The outcome of applying a plan.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Applied {
    /// Effective wire type per piece key.
    pub wire_types: IndexMap<String, String>,
    /// model_dtype written per torch worker.
    pub model_dtypes: IndexMap<String, String>,
    /// Human-readable remarks (e.g. compact inputs are dequantized).
    pub notes: Vec<String>,
}

impl Applied {
    /// A single label for the run: "FP16", or "mixed" when pieces differ.
    pub fn label(&self) -> String {
        let mut types: Vec<&String> = self.wire_types.values().collect();
        types.dedup();
        match types.as_slice() {
            [] => wire_label(DEFAULT_WIRE).to_string(),
            [one] => wire_label(one).to_string(),
            _ => "mixed".to_string(),
        }
    }
}

/// Apply `plan` to the documents in place (call it on copies).
pub fn apply(plan: &PrecisionPlan, exp: &mut Experiment, dc: &mut DistributedConfig) -> Applied {
    let mut applied = Applied::default();
    for phase in &mut exp.phases {
        for piece in &mut phase.pieces {
            let key = piece_key(&phase.name, &piece.source_name);
            if let Some(t) = plan.per_piece.get(&key).or(plan.wire.as_ref()) {
                piece.nerltensor_type = Some(t.clone());
            }
            let effective = piece
                .nerltensor_type
                .clone()
                .unwrap_or_else(|| DEFAULT_WIRE.to_string());
            applied.wire_types.insert(key, effective);
        }
    }
    // model_dtype applies to every worker (libtorch and ONNX Runtime backends).
    if let Some(dtype) = &plan.model_dtype {
        for w in &mut dc.workers {
            w.model
                .train_params
                .insert("model_dtype".into(), Value::String(dtype.clone()));
            applied.model_dtypes.insert(w.name.clone(), dtype.clone());
        }
    }
    let compact = applied
        .wire_types
        .values()
        .any(|t| t != "float" && t != "double");
    if compact && plan.model_dtype.as_deref().is_none_or(|d| d == "float32") {
        applied.notes.push("Workers keep computing in float32: compact inputs are dequantized on arrival, so only the wire gets smaller (set model dtype to match_input to compute in the wire precision).".into());
    }
    if applied
        .wire_types
        .values()
        .any(|t| t == "uint8" || t == "int8")
    {
        applied.notes.push("8-bit wire types carry integers only: make sure the dataset is already quantized (e.g. pixels 0..255).".into());
    }
    applied
}

/// Wire volume estimate for one source piece.
#[derive(Clone, Debug, PartialEq)]
pub struct PieceEstimate {
    pub key: String,
    pub wire: String,
    /// Samples delivered (batches × batch size × epochs × fan-out).
    pub samples: f64,
    pub bytes: f64,
}

/// Wire volume estimate for a whole experiment.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct WireEstimate {
    pub samples: f64,
    pub bytes: f64,
    pub pieces: Vec<PieceEstimate>,
}

fn num(s: &str) -> f64 {
    s.trim().parse::<f64>().unwrap_or(0.0)
}

/// Estimate bytes on the wire: for every piece,
/// `batches × epochs × fan-out × (batch_size × width + header) × element size`,
/// where width = features (+ labels while training) and fan-out is the number
/// of target workers for the casting policy (1 for round-robin/random).
pub fn estimate_wire(exp: &Experiment, dc: &DistributedConfig) -> WireEstimate {
    let batch = num(&exp.batch_size.text);
    let features = num(&exp.num_of_features);
    let labels = num(&exp.num_of_labels);
    let mut est = WireEstimate::default();
    for phase in &exp.phases {
        let training = phase.phase_type == "training";
        for piece in &phase.pieces {
            let source = dc.sources.iter().find(|s| s.name == piece.source_name);
            let epochs = if training {
                source
                    .map(|s| num(&s.epochs))
                    .filter(|e| *e > 0.0)
                    .unwrap_or(1.0)
            } else {
                1.0
            };
            let casting = source.map(|s| s.policy.trim() == "0").unwrap_or(true);
            let fanout = if casting {
                piece.worker_list().len().max(1) as f64
            } else {
                1.0
            };
            let wire = piece
                .nerltensor_type
                .clone()
                .unwrap_or_else(|| DEFAULT_WIRE.to_string());
            let elem = nerltensor_bytes(&wire).unwrap_or(4) as f64;
            let width = features + if training { labels } else { 0.0 };
            let batches = num(&piece.num_of_batches) * epochs * fanout;
            let samples = batches * batch;
            let bytes = batches * (batch * width + NERLTENSOR_HEADER_ELEMS) * elem;
            est.samples += samples;
            est.bytes += bytes;
            est.pieces.push(PieceEstimate {
                key: piece_key(&phase.name, &piece.source_name),
                wire,
                samples,
                bytes,
            });
        }
    }
    est
}

/// Human-friendly byte count ("12.4 MB").
pub fn human_bytes(b: f64) -> String {
    const UNITS: [&str; 5] = ["B", "KB", "MB", "GB", "TB"];
    let mut v = b.max(0.0);
    let mut i = 0;
    while v >= 1000.0 && i < UNITS.len() - 1 {
        v /= 1000.0;
        i += 1;
    }
    if i == 0 {
        format!("{v:.0} {}", UNITS[i])
    } else {
        format!("{v:.1} {}", UNITS[i])
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::tests::example_set;

    #[test]
    fn labels() {
        assert_eq!(wire_label("bfloat16"), "BF16");
        assert_eq!(PrecisionPlan::uniform("float16", None).label(), "FP16");
        assert_eq!(PrecisionPlan::default().label(), "as-configured");
        assert!(wire_types().starts_with(&["float", "float16", "bfloat16"]));
    }

    #[test]
    fn apply_sets_wire_and_model_dtype_on_copies() {
        let set = example_set();
        let mut exp = set.exp.as_ref().unwrap().value.clone();
        let mut dc = set.dc.as_ref().unwrap().value.clone();
        let mut plan = PrecisionPlan::uniform("float16", Some("float16"));
        plan.per_piece
            .insert(piece_key("prediction_phase", "s1"), "bfloat16".into());
        let applied = apply(&plan, &mut exp, &mut dc);
        assert_eq!(
            exp.phases[0].pieces[0].nerltensor_type.as_deref(),
            Some("float16")
        );
        assert_eq!(
            exp.phases[1].pieces[0].nerltensor_type.as_deref(),
            Some("bfloat16")
        );
        assert_eq!(applied.label(), "mixed");
        assert_eq!(applied.model_dtypes.len(), 4); // the example has four torch workers
        assert_eq!(
            dc.workers[0].model.train_params["model_dtype"],
            Value::String("float16".into())
        );
        // The originals are untouched.
        assert_eq!(
            set.exp.as_ref().unwrap().value.phases[0].pieces[0]
                .nerltensor_type
                .as_deref(),
            Some("float")
        );
    }

    #[test]
    fn wire_estimate_scales_with_element_size() {
        let set = example_set();
        let dc = set.dc.as_ref().unwrap().value.clone();
        let mut exp = set.exp.as_ref().unwrap().value.clone();
        let fp32 = estimate_wire(&exp, &dc);
        // 200 batches × 4 workers (casting) × 50 samples per phase.
        assert_eq!(fp32.samples, 2.0 * 200.0 * 4.0 * 50.0);
        // training width 5+3, prediction width 5, +3 header elements per batch, 4 bytes each.
        let expected = 800.0 * (50.0 * 8.0 + 3.0) * 4.0 + 800.0 * (50.0 * 5.0 + 3.0) * 4.0;
        assert_eq!(fp32.bytes, expected);
        apply(
            &PrecisionPlan::uniform("float16", None),
            &mut exp,
            &mut dc.clone(),
        );
        let fp16 = estimate_wire(&exp, &dc);
        assert_eq!(fp16.bytes * 2.0, fp32.bytes);
    }

    #[test]
    fn human_bytes_format() {
        assert_eq!(human_bytes(512.0), "512 B");
        assert_eq!(human_bytes(1_250_000.0), "1.2 MB");
    }
}
