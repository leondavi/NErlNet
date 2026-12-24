//! Result records produced by the bridge (`results.json`) and NerlWorld's
//! reproducibility manifest (`manifest.json`).
//!
//! The shapes mirror `src_py/nerlWorldBridge/results.py`; every field has a
//! default so that older or partial files still load.

use indexmap::IndexMap;
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// One cell block of a per-class confusion matrix (`[[TN, FP], [FN, TP]]`).
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ConfusionEntry {
    #[serde(default)]
    pub worker: String,
    #[serde(default)]
    pub class: String,
    #[serde(default)]
    pub matrix: Vec<Vec<f64>>,
}

impl ConfusionEntry {
    /// (TN, FP, FN, TP) when the matrix is 2x2.
    pub fn counts(&self) -> Option<(f64, f64, f64, f64)> {
        match self.matrix.as_slice() {
            [a, b] if a.len() == 2 && b.len() == 2 => Some((a[0], a[1], b[0], b[1])),
            _ => None,
        }
    }
}

/// Batches received / dropped by one worker.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct BatchCount {
    #[serde(default)]
    pub worker: String,
    #[serde(default)]
    pub received: u64,
    #[serde(default)]
    pub dropped: u64,
}

/// Everything collected for one experiment phase.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct PhaseResults {
    #[serde(default)]
    pub index: usize,
    #[serde(default)]
    pub name: String,
    #[serde(default)]
    pub phase_type: String,
    #[serde(default)]
    pub duration_s: f64,
    /// worker → loss per batch (None where a batch is missing).
    #[serde(default)]
    pub loss: IndexMap<String, Vec<Option<f64>>>,
    #[serde(default)]
    pub min_loss: IndexMap<String, Option<f64>>,
    #[serde(default)]
    pub confusion: Vec<ConfusionEntry>,
    /// Rows of the model-performance table (Worker, Class, TN, FP, ..., F1).
    #[serde(default)]
    pub performance: Vec<IndexMap<String, Value>>,
    /// group (main_server/routers/clients/workers/sources) → stats.
    #[serde(default)]
    pub comm: IndexMap<String, Value>,
    #[serde(default)]
    pub perf_clients: IndexMap<String, Value>,
    #[serde(default)]
    pub frequencies: IndexMap<String, Option<f64>>,
    #[serde(default)]
    pub batches: Vec<BatchCount>,
    /// Federated round records (raw; see `results::fl`).
    #[serde(default)]
    pub fl_rounds: Vec<Value>,
    /// Gossip mix records (raw; see `results::gossip`).
    #[serde(default)]
    pub gossip_mixes: Vec<Value>,
    #[serde(default)]
    pub warnings: Vec<String>,
    /// A results chunk of this phase never reached the API server: the
    /// statistics use the received batches only (set by the ApiServer).
    #[serde(default)]
    pub results_partial: bool,
    /// Ids of the results chunks that never arrived.
    #[serde(default)]
    pub missing_results_chunks: Vec<u64>,
}

/// "results chunks 1, 3 never arrived" (or the singular form).
pub fn missing_chunks_text(chunks: &[u64]) -> String {
    match chunks {
        [] => "a results chunk never arrived".into(),
        [one] => format!("results chunk {one} never arrived"),
        many => format!(
            "results chunks {} never arrived",
            many.iter()
                .map(u64::to_string)
                .collect::<Vec<_>>()
                .join(", ")
        ),
    }
}

impl PhaseResults {
    /// Why this phase's results are partial (`None` when complete).
    pub fn partial_reason(&self) -> Option<String> {
        self.results_partial.then(|| {
            format!(
                "Phase “{}”: {}",
                self.name,
                missing_chunks_text(&self.missing_results_chunks)
            )
        })
    }

    pub fn is_training(&self) -> bool {
        self.phase_type == "training"
    }

    pub fn is_prediction(&self) -> bool {
        self.phase_type == "prediction"
    }

    /// Numeric value of `column` in every performance row.
    pub fn performance_column(&self, column: &str) -> Vec<f64> {
        self.performance
            .iter()
            .filter_map(|row| row.get(column).and_then(Value::as_f64))
            .collect()
    }

    /// Mean of a performance column (e.g. "Accuracy", "F1").
    pub fn mean_metric(&self, column: &str) -> Option<f64> {
        mean(&self.performance_column(column))
    }

    /// Workers of the performance table, sorted.
    pub fn performance_workers(&self) -> Vec<String> {
        let mut w: Vec<String> = self
            .performance
            .iter()
            .filter_map(|r| r.get("Worker").and_then(Value::as_str).map(String::from))
            .collect();
        w.sort();
        w.dedup();
        w
    }

    /// Accuracy of one worker over all its samples. With several classes:
    /// ΣTP / Σ(TP + FN) over the classes (each sample is a positive of exactly
    /// one class). With a single class (one binary label column) the negatives
    /// are samples too: (TP + TN) / (TP + TN + FP + FN). The per-class
    /// "Accuracy" column is one-vs-rest – its mean overstates a multi-class
    /// result (≈ 0.95 for a model that classifies 92 % right with 3 classes) –
    /// so it is only the fallback when TP / FN are missing.
    /// Same numbers as `accuracy_per_worker` in `src_py/apiServer/stats.py`.
    pub fn worker_accuracy(&self, worker: &str) -> Option<f64> {
        let rows: Vec<_> = self
            .performance
            .iter()
            .filter(|r| r.get("Worker").and_then(Value::as_str) == Some(worker))
            .collect();
        let count = |r: &IndexMap<String, Value>, k: &str| r.get(k).and_then(Value::as_f64);
        if let [row] = rows.as_slice() {
            if let (Some(tn), Some(fp), Some(fn_), Some(tp)) = (
                count(row, "TN"),
                count(row, "FP"),
                count(row, "FN"),
                count(row, "TP"),
            ) {
                let n = tn + fp + fn_ + tp;
                return (n > 0.0).then_some((tp + tn) / n);
            }
        }
        let counts: Option<Vec<(f64, f64)>> = rows
            .iter()
            .map(|r| Some((count(r, "TP")?, count(r, "FN")?)))
            .collect();
        match counts {
            Some(c) if !c.is_empty() => {
                let tp: f64 = c.iter().map(|x| x.0).sum();
                let n: f64 = c.iter().map(|x| x.0 + x.1).sum();
                (n > 0.0).then_some(tp / n)
            }
            _ => mean(
                &rows
                    .iter()
                    .filter_map(|r| count(r, "Accuracy"))
                    .collect::<Vec<_>>(),
            ),
        }
    }

    /// Mean over workers of [`Self::worker_accuracy`].
    ///
    /// (See also [`RunRecord::worker_prediction_accuracy`].)
    pub fn accuracy(&self) -> Option<f64> {
        let workers = self.performance_workers();
        if workers.is_empty() {
            return self.mean_metric("Accuracy");
        }
        mean(
            &workers
                .iter()
                .filter_map(|w| self.worker_accuracy(w))
                .collect::<Vec<_>>(),
        )
    }

    /// Mean over workers of the last available loss value.
    pub fn final_loss_mean(&self) -> Option<f64> {
        let last: Vec<f64> = self
            .loss
            .values()
            .filter_map(|v| v.iter().rev().flatten().next().copied())
            .collect();
        mean(&last)
    }

    /// Mean loss across workers per batch index (batches without any value are skipped).
    pub fn mean_loss_curve(&self) -> Vec<[f64; 2]> {
        let len = self.loss.values().map(Vec::len).max().unwrap_or(0);
        (0..len)
            .filter_map(|i| {
                let v: Vec<f64> = self
                    .loss
                    .values()
                    .filter_map(|s| s.get(i).copied().flatten())
                    .collect();
                mean(&v).map(|m| [i as f64, m])
            })
            .collect()
    }

    /// Mean over workers of the minimum loss.
    pub fn min_loss_mean(&self) -> Option<f64> {
        let mins: Vec<f64> = self.min_loss.values().flatten().copied().collect();
        mean(&mins)
    }

    /// Entities of a communication-statistics group as (name, stat map) rows.
    pub fn comm_rows(&self, group: &str) -> Vec<(String, IndexMap<String, Value>)> {
        let Some(v) = self.comm.get(group) else {
            return Vec::new();
        };
        if group == "main_server" {
            if let Some(obj) = v.as_object() {
                return vec![(
                    "mainServer".to_string(),
                    obj.iter().map(|(k, v)| (k.clone(), v.clone())).collect(),
                )];
            }
            return Vec::new();
        }
        v.as_object()
            .map(|entities| {
                entities
                    .iter()
                    .filter_map(|(name, stats)| {
                        stats.as_object().map(|o| {
                            (
                                name.clone(),
                                o.iter().map(|(k, v)| (k.clone(), v.clone())).collect(),
                            )
                        })
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Total bytes sent+received reported by sources, routers, clients and the main server.
    pub fn measured_bytes(&self) -> Option<f64> {
        let mut total = 0.0;
        let mut seen = false;
        for group in ["main_server", "routers", "clients", "sources"] {
            for (_, stats) in self.comm_rows(group) {
                for key in ["bytes_sent", "bytes_received"] {
                    if let Some(v) = stats.get(key).and_then(Value::as_f64) {
                        total += v;
                        seen = true;
                    }
                }
            }
        }
        (seen && total > 0.0).then_some(total)
    }
}

/// Arithmetic mean, `None` for an empty slice.
pub fn mean(values: &[f64]) -> Option<f64> {
    (!values.is_empty()).then(|| values.iter().sum::<f64>() / values.len() as f64)
}

/// `results.json` as written by the bridge.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct RunRecord {
    #[serde(default)]
    pub experiment_name: String,
    #[serde(default)]
    pub started_at: Option<String>,
    #[serde(default)]
    pub finished_at: Option<String>,
    #[serde(default)]
    pub nerlnet_path: String,
    #[serde(default)]
    pub python: String,
    #[serde(default)]
    pub files: IndexMap<String, String>,
    #[serde(default)]
    pub cancelled: bool,
    #[serde(default)]
    pub errors: Vec<String>,
    #[serde(default)]
    pub phases: Vec<PhaseResults>,
    #[serde(default)]
    pub precision: Value,
    #[serde(default)]
    pub variant: String,
}

impl RunRecord {
    /// Insert or replace the results of a phase (phases arrive incrementally).
    pub fn upsert_phase(&mut self, phase: PhaseResults) {
        match self.phases.iter_mut().find(|p| p.index == phase.index) {
            Some(slot) => *slot = phase,
            None => {
                self.phases.push(phase);
                self.phases.sort_by_key(|p| p.index);
            }
        }
    }

    /// Accuracy of `worker` in the first prediction phase that evaluated it –
    /// for a federated server worker this is the global model's accuracy.
    pub fn worker_prediction_accuracy(&self, worker: &str) -> Option<f64> {
        if worker.is_empty() {
            return None;
        }
        self.phases
            .iter()
            .filter(|p| p.is_prediction())
            .find_map(|p| p.worker_accuracy(worker))
    }

    pub fn total_duration_s(&self) -> f64 {
        self.phases.iter().map(|p| p.duration_s).sum()
    }

    /// One line per phase with partial results (empty when all are complete).
    pub fn partial_reasons(&self) -> Vec<String> {
        self.phases
            .iter()
            .filter_map(PhaseResults::partial_reason)
            .collect()
    }
}

/// A config file captured in the manifest.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ManifestFile {
    pub kind: String,
    /// The user's file the run was prepared from.
    pub source: String,
    /// The copy actually sent to the cluster (relative to the run folder).
    pub copy: String,
    pub sha256: String,
}

/// Precision settings used by a run.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ManifestPrecision {
    /// Short label (e.g. "FP16").
    #[serde(default)]
    pub label: String,
    /// nerltensorType per "phase/source" piece.
    #[serde(default)]
    pub wire_types: IndexMap<String, String>,
    /// Torch `model_dtype` per worker (empty when unchanged).
    #[serde(default)]
    pub model_dtypes: IndexMap<String, String>,
    #[serde(default)]
    pub notes: Vec<String>,
    /// Estimated bytes on the wire for all source pieces.
    #[serde(default)]
    pub wire_bytes_estimate: f64,
    /// Samples streamed by all source pieces (including epochs and fan-out).
    #[serde(default)]
    pub samples: f64,
}

/// `manifest.json`: everything needed to reproduce and identify a run.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct Manifest {
    #[serde(default)]
    pub nerlworld_version: String,
    #[serde(default)]
    pub nerlnet_version: String,
    #[serde(default)]
    pub git_commit: String,
    #[serde(default)]
    pub git_dirty: bool,
    #[serde(default)]
    pub host: String,
    #[serde(default)]
    pub os: String,
    #[serde(default)]
    pub python: String,
    #[serde(default)]
    pub experiment_name: String,
    #[serde(default)]
    pub variant: String,
    /// Runs started together by a precision sweep share this id.
    #[serde(default)]
    pub sweep_id: String,
    #[serde(default)]
    pub created_at: String,
    #[serde(default)]
    pub finished_at: String,
    /// "running", "completed", "failed" or "cancelled".
    #[serde(default)]
    pub status: String,
    #[serde(default)]
    pub duration_s: f64,
    #[serde(default)]
    pub configs: Vec<ManifestFile>,
    #[serde(default)]
    pub csv: String,
    /// SHA-256 over the three config copies, a quick identity of the setup.
    #[serde(default)]
    pub configs_hash: String,
    #[serde(default)]
    pub precision: ManifestPrecision,
    /// Federated / partitioning overrides of this run (the FlPlan), if any.
    #[serde(default)]
    pub federated: Value,
    /// Collaborations declared in the DC copy used by the run.
    #[serde(default)]
    pub collaborations: Value,
    /// Notes produced while preparing the run copy.
    #[serde(default)]
    pub notes: Vec<String>,
    #[serde(default)]
    pub errors: Vec<String>,
    /// Phases whose results are partial (lost results chunks), one line each.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub partial_results: Vec<String>,
    /// Remote runs: {mode, host, user, run_id, remote_workdir, remote_nerlnet_version,
    /// remote_python, uploaded_bytes, cached_files} (absent for runs on this computer).
    #[serde(default, skip_serializing_if = "Value::is_null")]
    pub controller: Value,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn partial_results_are_read_and_explained() {
        let rec: RunRecord = serde_json::from_str(
            r#"{"phases": [
                {"index": 0, "name": "train", "phase_type": "training", "results_partial": true, "missing_results_chunks": [1, 3]},
                {"index": 1, "name": "predict", "phase_type": "prediction"}]}"#,
        )
        .unwrap();
        assert!(rec.phases[0].results_partial && !rec.phases[1].results_partial);
        assert_eq!(
            rec.partial_reasons(),
            vec!["Phase “train”: results chunks 1, 3 never arrived".to_string()]
        );
        assert_eq!(missing_chunks_text(&[2]), "results chunk 2 never arrived");
        // older results.json files without the flags still load as complete
        let old: PhaseResults = serde_json::from_str(r#"{"index": 0, "name": "t"}"#).unwrap();
        assert_eq!(old.partial_reason(), None);
    }

    const SAMPLE: &str = r#"{
      "experiment_name": "unit", "phases": [
        {"index": 0, "name": "train", "phase_type": "training", "duration_s": 3.5,
         "loss": {"w1": [1.0, 0.5, null], "w2": [0.9, 0.4, 0.2]},
         "min_loss": {"w1": 0.5, "w2": 0.2},
         "comm": {"main_server": {"bytes_sent": 10, "bytes_received": 5},
                  "routers": {"r1": {"bytes_sent": 100, "bytes_received": 100}}},
         "frequencies": {"s1": 59.5}, "batches": [{"worker": "w1", "received": 3, "dropped": 1}],
         "some_future_field": 1},
        {"index": 1, "name": "predict", "phase_type": "prediction",
         "confusion": [{"worker": "w1", "class": "A", "matrix": [[5, 1], [0, 4]]}],
         "performance": [{"Worker": "w1", "Class": "A", "Accuracy": 0.9, "F1": 0.8},
                         {"Worker": "w2", "Class": "A", "Accuracy": 0.7, "F1": 0.6}]}
      ]}"#;

    #[test]
    fn parses_bridge_results_and_computes_aggregates() {
        let rec: RunRecord = serde_json::from_str(SAMPLE).unwrap();
        let train = &rec.phases[0];
        assert!(train.is_training());
        assert_eq!(train.final_loss_mean(), Some((0.5 + 0.2) / 2.0));
        assert_eq!(train.min_loss_mean(), Some(0.35));
        assert_eq!(train.measured_bytes(), Some(215.0));
        assert_eq!(train.comm_rows("routers")[0].0, "r1");
        let predict = &rec.phases[1];
        assert!((predict.mean_metric("Accuracy").unwrap() - 0.8).abs() < 1e-9);
        // no TP / FN in the sample: the one-vs-rest column is the fallback
        assert!((predict.accuracy().unwrap() - 0.8).abs() < 1e-9);
        assert_eq!(predict.confusion[0].counts(), Some((5.0, 1.0, 0.0, 4.0)));
    }

    #[test]
    fn accuracy_counts_every_sample_once() {
        // 3 classes, 100 samples per worker: w1 gets 90 right, w2 80.
        let row = |w: &str, c: &str, tp: u32, fn_: u32, fp: u32| {
            let tn = 100 - tp - fn_ - fp;
            let acc = f64::from(tp + tn) / 100.0;
            format!(
                r#"{{"Worker": "{w}", "Class": "{c}", "TN": {tn}, "FP": {fp}, "FN": {fn_}, "TP": {tp}, "Accuracy": {acc}}}"#
            )
        };
        let rows = [
            row("w1", "a", 30, 3, 4),
            row("w1", "b", 30, 4, 3),
            row("w1", "c", 30, 3, 3),
            row("w2", "a", 25, 8, 6),
            row("w2", "b", 27, 7, 7),
            row("w2", "c", 28, 5, 7),
        ];
        let p: PhaseResults = serde_json::from_str(&format!(
            r#"{{"index": 1, "name": "p", "phase_type": "prediction", "performance": [{}]}}"#,
            rows.join(",")
        ))
        .unwrap();
        assert!((p.worker_accuracy("w1").unwrap() - 0.90).abs() < 1e-9);
        assert!((p.worker_accuracy("w2").unwrap() - 0.80).abs() < 1e-9);
        assert!((p.accuracy().unwrap() - 0.85).abs() < 1e-9);
        // the one-vs-rest mean is higher than the real accuracy
        assert!(p.mean_metric("Accuracy").unwrap() > 0.89);
        assert_eq!(p.performance_workers(), vec!["w1", "w2"]);
    }

    #[test]
    fn binary_accuracy_counts_true_negatives() {
        // one binary label column: TP 9, FN 3, TN 4, FP 4 -> 13 / 20 (the recall would be 9 / 12)
        let p: PhaseResults = serde_json::from_str(
            r#"{"index": 1, "name": "p", "phase_type": "prediction", "performance": [
                {"Worker": "w1", "Class": "label", "TN": 4, "FP": 4, "FN": 3, "TP": 9, "Accuracy": 0.65},
                {"Worker": "w2", "Class": "label", "TN": 0, "FP": 0, "FN": 0, "TP": 0, "Accuracy": 0}]}"#,
        )
        .unwrap();
        assert!((p.worker_accuracy("w1").unwrap() - 0.65).abs() < 1e-9);
        assert_eq!(p.worker_accuracy("w2"), None); // no samples
        assert!((p.accuracy().unwrap() - 0.65).abs() < 1e-9);
    }

    #[test]
    fn upsert_keeps_phases_sorted() {
        let mut rec = RunRecord::default();
        rec.upsert_phase(PhaseResults {
            index: 1,
            ..Default::default()
        });
        rec.upsert_phase(PhaseResults {
            index: 0,
            ..Default::default()
        });
        rec.upsert_phase(PhaseResults {
            index: 1,
            name: "again".into(),
            ..Default::default()
        });
        assert_eq!(
            rec.phases.iter().map(|p| p.index).collect::<Vec<_>>(),
            vec![0, 1]
        );
        assert_eq!(rec.phases[1].name, "again");
    }

    #[test]
    fn manifest_round_trips() {
        let m = Manifest {
            experiment_name: "e".into(),
            status: "completed".into(),
            ..Default::default()
        };
        let text = serde_json::to_string(&m).unwrap();
        assert_eq!(serde_json::from_str::<Manifest>(&text).unwrap(), m);
        // Unknown/missing keys are tolerated.
        let m2: Manifest = serde_json::from_str(r#"{"status": "failed", "extra": true}"#).unwrap();
        assert_eq!(m2.status, "failed");
    }
}
