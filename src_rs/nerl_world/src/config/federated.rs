//! Federated-learning / collaboration knobs for a run.
//!
//! Collaborations live in the DC file (`"collaborations": [...]`) and data
//! partitioning in the experiment flow (`"partitioning": {...}`). NerlWorld
//! edits them at the JSON level so it keeps working whether or not
//! `nerl_model` has typed support for these sections: the documents are
//! rendered to JSON, patched, and parsed back.

use serde::{Deserialize, Serialize};
use serde_json::{json, Map, Value};

/// Aggregation strategies understood by the Nerlnet FL backend.
pub const STRATEGIES: &[&str] = &[
    "fedavg",
    "fedavgm",
    "fedprox",
    "fedadam",
    "fedyogi",
    "fedadagrad",
    "median",
    "trimmed_mean",
    "krum",
];
/// Data partitioning methods across sources.
pub const PARTITION_METHODS: &[&str] = &["contiguous", "iid", "dirichlet", "shards"];
/// Differential-privacy modes.
pub const PRIVACY_MODES: &[&str] = &["none", "central_dp", "local_dp"];
/// Client → server compression codecs (the runtime's compression.uplink).
pub const UPLINK_COMPRESSIONS: &[&str] = nerl_model::collab::UPLINK_CODECS;
/// Server → client compression codecs (the runtime's compression.downlink).
pub const DOWNLINK_COMPRESSIONS: &[&str] = nerl_model::collab::DOWNLINK_CODECS;

/// One-line description of a strategy (tooltips).
pub fn strategy_help(s: &str) -> &'static str {
    match s {
        "fedavg" => "FedAvg: sample-weighted average of client models",
        "fedavgm" => "FedAvgM: FedAvg with server momentum",
        "fedprox" => "FedProx: proximal term (mu) limits client drift on non-IID data",
        "fedadam" => "FedAdam: adaptive server optimizer (Adam)",
        "fedyogi" => "FedYogi: adaptive server optimizer (Yogi)",
        "fedadagrad" => "FedAdagrad: adaptive server optimizer (Adagrad)",
        "median" => "Coordinate-wise median: robust to outliers",
        "trimmed_mean" => "Trimmed mean: drops extreme updates before averaging",
        "krum" => "Krum: Byzantine-robust selection of the most central update",
        _ => "",
    }
}

/// Summary of a collaboration declared in the DC file.
#[derive(Clone, Debug, PartialEq)]
pub struct CollabSummary {
    pub name: String,
    pub paradigm: String,
    pub strategy: String,
    pub local_steps: String,
    pub fraction: String,
    pub raw: Value,
}

/// Collaborations of a DC JSON value.
pub fn collaborations(dc: &Value) -> Vec<CollabSummary> {
    let Some(list) = dc.get("collaborations").and_then(Value::as_array) else {
        return Vec::new();
    };
    list.iter()
        .filter_map(|c| {
            let o = c.as_object()?;
            let s = |path: &[&str]| -> String {
                let mut v = c;
                for k in path {
                    match v.get(*k) {
                        Some(x) => v = x,
                        None => return String::new(),
                    }
                }
                match v {
                    Value::String(s) => s.clone(),
                    Value::Null => String::new(),
                    other => other.to_string(),
                }
            };
            Some(CollabSummary {
                name: o
                    .get("name")
                    .and_then(Value::as_str)
                    .unwrap_or("collaboration")
                    .to_string(),
                paradigm: s(&["paradigm"]),
                strategy: s(&["strategy", "name"]),
                local_steps: s(&["round", "local_steps"]),
                fraction: s(&["participation", "fraction"]),
                raw: c.clone(),
            })
        })
        .collect()
}

/// Overrides applied to the run copy. `None` keeps the value from the files.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct FlPlan {
    /// Restrict to one collaboration by name (`None` = all).
    #[serde(default)]
    pub collaboration: Option<String>,
    #[serde(default)]
    pub strategy: Option<String>,
    /// Extra strategy parameters (e.g. `{"mu": 0.01}` for FedProx), merged into `strategy.params`.
    #[serde(default)]
    pub strategy_params: Map<String, Value>,
    #[serde(default)]
    pub local_steps: Option<u32>,
    #[serde(default)]
    pub fraction: Option<f64>,
    #[serde(default)]
    pub min_clients: Option<u32>,
    #[serde(default)]
    pub deadline_ms: Option<u32>,
    #[serde(default)]
    pub privacy_mode: Option<String>,
    #[serde(default)]
    pub clip_norm: Option<f64>,
    #[serde(default)]
    pub noise_multiplier: Option<f64>,
    #[serde(default)]
    pub compression_uplink: Option<String>,
    #[serde(default)]
    pub compression_downlink: Option<String>,
    #[serde(default)]
    pub partition_method: Option<String>,
    #[serde(default)]
    pub partition_alpha: Option<f64>,
    /// Seed for partitioning and client sampling.
    #[serde(default)]
    pub seed: Option<u64>,
}

impl FlPlan {
    pub fn is_empty(&self) -> bool {
        *self
            == FlPlan {
                collaboration: self.collaboration.clone(),
                ..Default::default()
            }
    }

    /// Compact label for variants ("fedprox · α=0.1 · seed 2").
    pub fn label(&self) -> String {
        let mut parts = Vec::new();
        if let Some(s) = &self.strategy {
            parts.push(s.clone());
        }
        if let Some(m) = &self.partition_method {
            if m != "dirichlet" || self.partition_alpha.is_none() {
                parts.push(m.clone());
            }
        }
        if let Some(a) = self.partition_alpha {
            parts.push(format!("α={a}"));
        }
        if let Some(f) = self.fraction {
            parts.push(format!("C={f}"));
        }
        if let Some(s) = self.seed {
            parts.push(format!("seed {s}"));
        }
        parts.join(" · ")
    }
}

fn obj<'a>(parent: &'a mut Map<String, Value>, key: &str) -> &'a mut Map<String, Value> {
    if !parent.get(key).is_some_and(Value::is_object) {
        parent.insert(key.to_string(), json!({}));
    }
    parent
        .get_mut(key)
        .and_then(Value::as_object_mut)
        .expect("just inserted an object")
}

/// Patch the DC and experiment JSON values in place. Returns notes for the UI/manifest.
pub fn apply_json(plan: &FlPlan, dc: &mut Value, exp: &mut Value) -> Vec<String> {
    let mut notes = Vec::new();
    let mut touched = 0;
    if let Some(list) = dc.get_mut("collaborations").and_then(Value::as_array_mut) {
        for c in list.iter_mut() {
            let Some(o) = c.as_object_mut() else { continue };
            let name = o
                .get("name")
                .and_then(Value::as_str)
                .unwrap_or_default()
                .to_string();
            if plan
                .collaboration
                .as_ref()
                .is_some_and(|only| *only != name)
            {
                continue;
            }
            touched += 1;
            if let Some(s) = &plan.strategy {
                obj(o, "strategy").insert("name".into(), json!(s));
            }
            if !plan.strategy_params.is_empty() {
                let params = obj(obj(o, "strategy"), "params");
                for (k, v) in &plan.strategy_params {
                    params.insert(k.clone(), v.clone());
                }
            }
            if let Some(n) = plan.local_steps {
                obj(o, "round").insert("local_steps".into(), json!(n));
            }
            for (key, val) in [
                ("fraction", plan.fraction.map(|v| json!(v))),
                ("min_clients", plan.min_clients.map(|v| json!(v))),
                ("deadline_ms", plan.deadline_ms.map(|v| json!(v))),
                ("seed", plan.seed.map(|v| json!(v))),
            ] {
                if let Some(v) = val {
                    obj(o, "participation").insert(key.into(), v);
                }
            }
            for (key, val) in [
                ("mode", plan.privacy_mode.as_ref().map(|v| json!(v))),
                ("clip_norm", plan.clip_norm.map(|v| json!(v))),
                ("noise_multiplier", plan.noise_multiplier.map(|v| json!(v))),
            ] {
                if let Some(v) = val {
                    obj(o, "privacy").insert(key.into(), v);
                }
            }
            for (key, val) in [
                ("uplink", &plan.compression_uplink),
                ("downlink", &plan.compression_downlink),
            ] {
                if let Some(v) = val {
                    obj(o, "compression").insert(key.into(), json!(v));
                }
            }
        }
    }
    let wants_collab_change = plan.strategy.is_some()
        || plan.local_steps.is_some()
        || plan.fraction.is_some()
        || plan.min_clients.is_some()
        || plan.deadline_ms.is_some()
        || plan.privacy_mode.is_some()
        || plan.compression_uplink.is_some()
        || plan.compression_downlink.is_some();
    if wants_collab_change && touched == 0 {
        notes.push(
            "Collaboration overrides were ignored: the DC file declares no matching collaboration."
                .into(),
        );
    }
    if plan.partition_method.is_some() || plan.partition_alpha.is_some() || plan.seed.is_some() {
        if let Some(e) = exp.as_object_mut() {
            let p = obj(e, "partitioning");
            if let Some(m) = &plan.partition_method {
                p.insert("method".into(), json!(m));
            }
            if let Some(a) = plan.partition_alpha {
                p.insert("alpha".into(), json!(a));
                if !p.contains_key("method") {
                    p.insert("method".into(), json!("dirichlet"));
                }
            }
            if let Some(s) = plan.seed {
                p.insert("seed".into(), json!(s));
            }
        }
    }
    if plan.privacy_mode.as_deref().is_some_and(|m| m != "none") && plan.clip_norm.is_none() {
        notes.push(
            "Differential privacy without clip_norm uses the backend default clipping.".into(),
        );
    }
    notes
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dc() -> Value {
        json!({
            "devices": [],
            "collaborations": [
                {"name": "fl1", "paradigm": "federated", "strategy": {"name": "fedavg", "params": {"lr": 1.0}},
                 "round": {"local_steps": 10}, "participation": {"fraction": 1.0}},
                {"name": "fl2", "paradigm": "gossip"}
            ]
        })
    }

    #[test]
    fn lists_collaborations() {
        let c = collaborations(&dc());
        assert_eq!(c.len(), 2);
        assert_eq!(
            (
                c[0].strategy.as_str(),
                c[0].local_steps.as_str(),
                c[0].fraction.as_str()
            ),
            ("fedavg", "10", "1.0")
        );
        assert_eq!(c[1].paradigm, "gossip");
        assert!(collaborations(&json!({})).is_empty());
    }

    #[test]
    fn applies_overrides_to_selected_collaboration_and_partitioning() {
        let mut d = dc();
        let mut e = json!({"experimentName": "x"});
        let mut plan = FlPlan {
            collaboration: Some("fl1".into()),
            strategy: Some("fedprox".into()),
            local_steps: Some(5),
            fraction: Some(0.5),
            seed: Some(7),
            partition_alpha: Some(0.1),
            compression_uplink: Some("int8".into()),
            ..Default::default()
        };
        plan.strategy_params.insert("mu".into(), json!(0.01));
        let notes = apply_json(&plan, &mut d, &mut e);
        assert!(notes.is_empty(), "{notes:?}");
        let fl1 = &d["collaborations"][0];
        assert_eq!(fl1["strategy"]["name"], "fedprox");
        assert_eq!(fl1["strategy"]["params"], json!({"lr": 1.0, "mu": 0.01}));
        assert_eq!(fl1["round"]["local_steps"], 5);
        assert_eq!(fl1["participation"], json!({"fraction": 0.5, "seed": 7}));
        assert_eq!(fl1["compression"]["uplink"], "int8");
        assert_eq!(
            d["collaborations"][1],
            json!({"name": "fl2", "paradigm": "gossip"})
        );
        assert_eq!(
            e["partitioning"],
            json!({"alpha": 0.1, "method": "dirichlet", "seed": 7})
        );
        assert_eq!(plan.label(), "fedprox · α=0.1 · C=0.5 · seed 7");
    }

    #[test]
    fn notes_when_no_collaboration_matches() {
        let mut d = json!({});
        let mut e = json!({});
        let notes = apply_json(
            &FlPlan {
                strategy: Some("krum".into()),
                ..Default::default()
            },
            &mut d,
            &mut e,
        );
        assert_eq!(notes.len(), 1);
        assert!(FlPlan::default().is_empty());
    }
}
