//! Experiment flow (`exp_*.json`), as read by `src_py/apiServer/experiment_flow.py`.

use crate::dc::{DistributedConfig, Extras};
use crate::pyjson::{self, scalar_to_string};
use crate::ModelError;
use indexmap::IndexMap;
use serde_json::{Map, Value};

/// A scalar that remembers whether it was written as a JSON number
/// (`batchSize` is a number in the repository examples, the rest are strings).
#[derive(Clone, Debug, PartialEq, Default)]
pub struct Scalar {
    pub text: String,
    pub numeric: bool,
}

impl Scalar {
    pub fn number(text: &str) -> Scalar {
        Scalar { text: text.into(), numeric: true }
    }

    fn from_value(v: Option<&Value>) -> Scalar {
        match v {
            Some(v @ Value::Number(_)) => Scalar { text: scalar_to_string(v), numeric: true },
            Some(v) => Scalar { text: scalar_to_string(v), numeric: false },
            None => Scalar::default(),
        }
    }

    fn to_value(&self) -> Value {
        if self.numeric {
            let t = self.text.trim();
            if let Ok(i) = t.parse::<i64>() {
                return Value::from(i);
            }
            if let Ok(f) = t.parse::<f64>() {
                if let Some(n) = serde_json::Number::from_f64(f) {
                    return Value::Number(n);
                }
            }
        }
        Value::String(self.text.clone())
    }
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct SourcePiece {
    pub source_name: String,
    pub starting_sample: String,
    pub num_of_batches: String,
    /// Comma separated worker names.
    pub workers: String,
    /// `None` when the key is absent (older files).
    pub nerltensor_type: Option<String>,
    pub extras: Extras,
}

impl SourcePiece {
    pub fn worker_list(&self) -> Vec<String> {
        self.workers.split(',').map(|x| x.trim().to_string()).filter(|x| !x.is_empty()).collect()
    }
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Phase {
    pub name: String,
    pub phase_type: String,
    pub pieces: Vec<SourcePiece>,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Experiment {
    pub name: String,
    pub experiment_type: String,
    /// Whether `experimentType` was present when loaded (older files omit it).
    pub has_experiment_type: bool,
    pub batch_size: Scalar,
    pub csv_file_path: String,
    pub num_of_features: String,
    pub num_of_labels: String,
    pub headers_names: String,
    pub phases: Vec<Phase>,
    /// Optional data partitioning across sources (`method`, `alpha`, …).
    pub partitioning: Option<IndexMap<String, Value>>,
    pub extras: Extras,
}

/// Partitioning methods and their help.
pub const PARTITION_METHODS: &[(&str, &str)] = &[
    ("contiguous", "each source streams a contiguous slice of the CSV (startingSample ranges)"),
    ("iid", "rows are shuffled, then split evenly: every source sees the same label distribution"),
    ("dirichlet", "label proportions per source drawn from Dir(α): small α → highly non-IID"),
    ("shards", "rows sorted by label and dealt in shards: each source sees only a few labels"),
];

const TOP: &[&str] = &[
    "experimentName",
    "experimentType",
    "batchSize",
    "csvFilePath",
    "numOfFeatures",
    "numOfLabels",
    "headersNames",
    "Phases",
    "partitioning",
];
const PHASE: &[&str] = &["phaseName", "phaseType", "sourcePieces"];
const PIECE: &[&str] = &["sourceName", "startingSample", "numOfBatches", "workers", "nerltensorType"];

fn extras(o: &Map<String, Value>, known: &[&str]) -> Extras {
    o.iter().filter(|(k, _)| !known.contains(&k.as_str())).map(|(k, v)| (k.clone(), v.clone())).collect()
}

fn f(o: &Map<String, Value>, k: &str) -> String {
    o.get(k).map(scalar_to_string).unwrap_or_default()
}

impl Experiment {
    pub fn new_default() -> Experiment {
        Experiment {
            name: "my_experiment".into(),
            experiment_type: "classification".into(),
            has_experiment_type: true,
            batch_size: Scalar::number("50"),
            num_of_features: "5".into(),
            num_of_labels: "3".into(),
            ..Default::default()
        }
    }

    /// Training + prediction phases covering every source and worker of a DC.
    pub fn generate_from_dc(dc: &DistributedConfig, batches: &str) -> Experiment {
        let mut e = Experiment::new_default();
        e.batch_size = Scalar::number(&dc.settings.batch_size);
        let all_workers: Vec<String> = dc.workers.iter().map(|w| w.name.clone()).collect();
        let n_src = dc.sources.len().max(1);
        let per = all_workers.len().div_ceil(n_src).max(1);
        let pieces = |start_offset: usize| -> Vec<SourcePiece> {
            dc.sources
                .iter()
                .enumerate()
                .map(|(i, s)| SourcePiece {
                    source_name: s.name.clone(),
                    starting_sample: (start_offset + i * 10_000).to_string(),
                    num_of_batches: batches.into(),
                    workers: all_workers.iter().skip(i * per).take(per).cloned().collect::<Vec<_>>().join(","),
                    nerltensor_type: Some("float".into()),
                    ..Default::default()
                })
                .collect()
        };
        e.phases = vec![
            Phase { name: "training_phase".into(), phase_type: "training".into(), pieces: pieces(0), ..Default::default() },
            Phase { name: "prediction_phase".into(), phase_type: "prediction".into(), pieces: pieces(50_000), ..Default::default() },
        ];
        e
    }

    pub fn from_json_str(text: &str) -> Result<Experiment, ModelError> {
        Experiment::from_value(&serde_json::from_str(text)?)
    }

    pub fn from_value(v: &Value) -> Result<Experiment, ModelError> {
        let o = v.as_object().ok_or_else(|| ModelError::Format("experiment must be an object".into()))?;
        if !o.contains_key("Phases") && !o.contains_key("experimentName") {
            return Err(ModelError::Format("not an experiment flow (no Phases/experimentName)".into()));
        }
        let mut e = Experiment {
            name: f(o, "experimentName"),
            experiment_type: f(o, "experimentType"),
            has_experiment_type: o.contains_key("experimentType"),
            batch_size: Scalar::from_value(o.get("batchSize")),
            csv_file_path: f(o, "csvFilePath"),
            num_of_features: f(o, "numOfFeatures"),
            num_of_labels: f(o, "numOfLabels"),
            headers_names: f(o, "headersNames"),
            partitioning: o.get("partitioning").and_then(Value::as_object).map(|m| m.iter().map(|(k, v)| (k.clone(), v.clone())).collect()),
            extras: extras(o, TOP),
            ..Default::default()
        };
        for p in o.get("Phases").and_then(Value::as_array).into_iter().flatten().filter_map(Value::as_object) {
            let mut phase =
                Phase { name: f(p, "phaseName"), phase_type: f(p, "phaseType"), extras: extras(p, PHASE), ..Default::default() };
            for s in p.get("sourcePieces").and_then(Value::as_array).into_iter().flatten().filter_map(Value::as_object) {
                phase.pieces.push(SourcePiece {
                    source_name: f(s, "sourceName"),
                    starting_sample: f(s, "startingSample"),
                    num_of_batches: f(s, "numOfBatches"),
                    workers: f(s, "workers"),
                    nerltensor_type: s.get("nerltensorType").map(scalar_to_string),
                    extras: extras(s, PIECE),
                });
            }
            e.phases.push(phase);
        }
        Ok(e)
    }

    pub fn to_value(&self) -> Value {
        let s = |x: &str| Value::String(x.to_string());
        let mut o = Map::new();
        o.insert("experimentName".into(), s(&self.name));
        if self.has_experiment_type || !self.experiment_type.is_empty() {
            o.insert("experimentType".into(), s(&self.experiment_type));
        }
        o.insert("batchSize".into(), self.batch_size.to_value());
        o.insert("csvFilePath".into(), s(&self.csv_file_path));
        o.insert("numOfFeatures".into(), s(&self.num_of_features));
        o.insert("numOfLabels".into(), s(&self.num_of_labels));
        o.insert("headersNames".into(), s(&self.headers_names));
        let phases = self
            .phases
            .iter()
            .map(|p| {
                let mut m = Map::new();
                m.insert("phaseName".into(), s(&p.name));
                m.insert("phaseType".into(), s(&p.phase_type));
                let pieces = p
                    .pieces
                    .iter()
                    .map(|sp| {
                        let mut pm = Map::new();
                        pm.insert("sourceName".into(), s(&sp.source_name));
                        pm.insert("startingSample".into(), s(&sp.starting_sample));
                        pm.insert("numOfBatches".into(), s(&sp.num_of_batches));
                        pm.insert("workers".into(), s(&sp.workers));
                        if let Some(t) = &sp.nerltensor_type {
                            pm.insert("nerltensorType".into(), s(t));
                        }
                        pm.extend(sp.extras.iter().map(|(k, v)| (k.clone(), v.clone())));
                        Value::Object(pm)
                    })
                    .collect();
                m.insert("sourcePieces".into(), Value::Array(pieces));
                m.extend(p.extras.iter().map(|(k, v)| (k.clone(), v.clone())));
                Value::Object(m)
            })
            .collect();
        o.insert("Phases".into(), Value::Array(phases));
        if let Some(p) = &self.partitioning {
            o.insert("partitioning".into(), Value::Object(p.iter().map(|(k, v)| (k.clone(), v.clone())).collect()));
        }
        o.extend(self.extras.iter().map(|(k, v)| (k.clone(), v.clone())));
        Value::Object(o)
    }

    pub fn to_json_string(&self) -> String {
        pyjson::dumps(&self.to_value())
    }

    pub fn rename(&mut self, old: &str, new: &str) {
        for p in &mut self.phases {
            for sp in &mut p.pieces {
                if sp.source_name == old {
                    sp.source_name = new.into();
                }
                let ws: Vec<String> = sp.worker_list().into_iter().map(|w| if w == old { new.to_string() } else { w }).collect();
                if ws.iter().any(|w| w == new) {
                    sp.workers = ws.join(",");
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn batch_size_number_preserved() {
        let e = Experiment::from_json_str(r#"{"experimentName":"x","batchSize":10,"Phases":[]}"#).unwrap();
        assert!(e.batch_size.numeric);
        assert_eq!(e.to_value()["batchSize"], 10);
    }

    #[test]
    fn generate() {
        let dc = DistributedConfig::new_default();
        let e = Experiment::generate_from_dc(&dc, "10");
        assert_eq!(e.phases.len(), 2);
        assert_eq!(e.phases[0].pieces[0].workers, "worker_1");
    }
}
