//! Side-by-side comparison of runs (precision variants, FL strategies, seeds).

use super::export::csv_field;
use super::fl::{collab_stats, time_to_target, FlRound, XAxis};
use super::history::RunEntry;
use super::model::{mean, RunRecord};
use crate::config::precision::human_bytes;
use std::fmt::Write as _;
use std::path::PathBuf;

/// One row of the comparison table.
#[derive(Clone, Debug, PartialEq)]
pub struct CompareRow {
    pub dir: PathBuf,
    pub label: String,
    pub status: String,
    pub wire: String,
    /// Mean accuracy / F1 over the prediction phases' performance rows.
    pub accuracy: Option<f64>,
    pub f1: Option<f64>,
    /// Mean final / minimum training loss over workers.
    pub final_loss: Option<f64>,
    pub min_loss: Option<f64>,
    /// Sum of phase durations (seconds).
    pub duration_s: f64,
    pub bytes_measured: Option<f64>,
    pub bytes_estimated: f64,
    pub samples: f64,
    /// Federated: final global accuracy (first collaboration) – from the
    /// rounds when they carry it, else the server worker's prediction accuracy.
    pub fl_final_accuracy: Option<f64>,
    pub fl_rounds: Vec<FlRound>,
    /// Mean training loss per batch of the first training phase.
    pub loss_curve: Vec<[f64; 2]>,
}

impl CompareRow {
    pub fn build(entry: &RunEntry, record: &RunRecord) -> CompareRow {
        let m = &entry.manifest;
        let pred: Vec<_> = record.phases.iter().filter(|p| p.is_prediction()).collect();
        let train: Vec<_> = record.phases.iter().filter(|p| p.is_training()).collect();
        let acc: Vec<f64> = pred.iter().filter_map(|p| p.accuracy()).collect();
        let f1: Vec<f64> = pred.iter().filter_map(|p| p.mean_metric("F1")).collect();
        let fl: Vec<f64> = train.iter().filter_map(|p| p.final_loss_mean()).collect();
        let ml: Vec<f64> = train.iter().filter_map(|p| p.min_loss_mean()).collect();
        let measured: Vec<f64> = record
            .phases
            .iter()
            .filter_map(|p| p.measured_bytes())
            .collect();
        let rounds = FlRound::parse_all(
            &record
                .phases
                .iter()
                .flat_map(|p| p.fl_rounds.clone())
                .collect::<Vec<_>>(),
        );
        let first_collab: Vec<FlRound> = rounds
            .first()
            .map(|r| {
                rounds
                    .iter()
                    .filter(|x| x.collaboration == r.collaboration)
                    .cloned()
                    .collect()
            })
            .unwrap_or_default();
        CompareRow {
            dir: entry.dir.clone(),
            label: if m.variant.is_empty() {
                entry.folder_name()
            } else {
                m.variant.clone()
            },
            status: m.status.clone(),
            wire: m.precision.label.clone(),
            accuracy: mean(&acc),
            f1: mean(&f1),
            final_loss: mean(&fl),
            min_loss: mean(&ml),
            duration_s: record.total_duration_s(),
            bytes_measured: (!measured.is_empty()).then(|| measured.iter().sum()),
            bytes_estimated: m.precision.wire_bytes_estimate,
            samples: m.precision.samples,
            fl_final_accuracy: collab_stats(&first_collab).final_accuracy.or_else(|| {
                first_collab
                    .first()
                    .and_then(|r| record.worker_prediction_accuracy(&r.server))
            }),
            fl_rounds: first_collab,
            loss_curve: train
                .first()
                .map(|p| p.mean_loss_curve())
                .unwrap_or_default(),
        }
    }

    /// Bytes to show: measured when the cluster reported them, else the estimate.
    pub fn bytes(&self) -> (f64, bool) {
        match self.bytes_measured {
            Some(b) => (b, true),
            None => (self.bytes_estimated, false),
        }
    }

    /// Samples per second over the whole run.
    pub fn throughput(&self) -> Option<f64> {
        (self.duration_s > 0.0 && self.samples > 0.0).then_some(self.samples / self.duration_s)
    }

    pub fn time_to_target(&self, axis: XAxis, target: f64) -> Option<f64> {
        time_to_target(&self.fl_rounds, axis, target)
    }
}

/// Comparison table as CSV.
pub fn comparison_csv(rows: &[CompareRow], target_accuracy: f64) -> String {
    let mut s = String::from(
        "run,variant,status,wire,accuracy,f1,final_loss,min_loss,duration_s,bytes,bytes_source,samples,throughput_samples_s,fl_final_accuracy,fl_rounds_to_target\n",
    );
    let f = |v: Option<f64>| v.map(|x| format!("{x:.6}")).unwrap_or_default();
    for r in rows {
        let (bytes, measured) = r.bytes();
        let _ = writeln!(
            s,
            "{},{},{},{},{},{},{},{},{:.3},{:.0},{},{:.0},{},{},{}",
            csv_field(
                &r.dir
                    .file_name()
                    .map(|n| n.to_string_lossy().to_string())
                    .unwrap_or_default()
            ),
            csv_field(&r.label),
            r.status,
            r.wire,
            f(r.accuracy),
            f(r.f1),
            f(r.final_loss),
            f(r.min_loss),
            r.duration_s,
            bytes,
            if measured { "measured" } else { "estimated" },
            r.samples,
            f(r.throughput()),
            f(r.fl_final_accuracy),
            f(r.time_to_target(XAxis::Round, target_accuracy)),
        );
    }
    s
}

/// "1.2 MB (est.)".
pub fn bytes_label(row: &CompareRow) -> String {
    let (b, measured) = row.bytes();
    if measured {
        human_bytes(b)
    } else {
        format!("{} (est.)", human_bytes(b))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::results::model::{Manifest, ManifestPrecision, PhaseResults};
    use indexmap::IndexMap;
    use serde_json::json;

    #[test]
    fn builds_rows_and_csv() {
        let entry = RunEntry {
            dir: "/r/run1".into(),
            manifest: Manifest {
                variant: "FP16".into(),
                status: "completed".into(),
                precision: ManifestPrecision {
                    label: "FP16".into(),
                    wire_bytes_estimate: 2000.0,
                    samples: 100.0,
                    ..Default::default()
                },
                ..Default::default()
            },
            has_results: true,
        };
        let mut loss = IndexMap::new();
        loss.insert("w1".into(), vec![Some(1.0), Some(0.4)]);
        let mut perf = IndexMap::new();
        perf.insert("Accuracy".to_string(), json!(0.9));
        perf.insert("F1".to_string(), json!(0.8));
        let rec = RunRecord {
            phases: vec![
                PhaseResults {
                    phase_type: "training".into(),
                    duration_s: 4.0,
                    loss,
                    fl_rounds: vec![
                        json!({"round": 1, "global_accuracy": 0.6}),
                        json!({"round": 2, "global_accuracy": 0.85}),
                    ],
                    ..Default::default()
                },
                PhaseResults {
                    phase_type: "prediction".into(),
                    duration_s: 1.0,
                    performance: vec![perf],
                    ..Default::default()
                },
            ],
            ..Default::default()
        };
        let row = CompareRow::build(&entry, &rec);
        assert_eq!(row.accuracy, Some(0.9));
        // Rounds without a global accuracy: the server worker's prediction
        // accuracy stands for the global model.
        let mut fl_only = rec.clone();
        fl_only.phases[0].fl_rounds =
            vec![json!({"round": 0, "server": "ws", "participants": ["w1"]})];
        let ws_row = |class: &str, tp: u64, fn_: u64| {
            serde_json::from_value::<IndexMap<String, serde_json::Value>>(json!(
                {"Worker": "ws", "Class": class, "TP": tp, "FN": fn_, "Accuracy": 0.99}
            ))
            .unwrap()
        };
        fl_only.phases[1].performance = vec![ws_row("a", 45, 5), ws_row("b", 48, 2)];
        let fl_row = CompareRow::build(&entry, &fl_only);
        assert_eq!(fl_row.fl_final_accuracy, Some(0.93));
        assert_eq!(fl_row.accuracy, Some(0.93));
        assert_eq!(row.final_loss, Some(0.4));
        assert_eq!(row.duration_s, 5.0);
        assert_eq!(row.bytes(), (2000.0, false));
        assert_eq!(row.throughput(), Some(20.0));
        assert_eq!(row.fl_final_accuracy, Some(0.85));
        assert_eq!(row.time_to_target(XAxis::Round, 0.8), Some(2.0));
        assert_eq!(bytes_label(&row), "2.0 KB (est.)");
        let csv = comparison_csv(&[row], 0.8);
        assert!(csv
            .lines()
            .nth(1)
            .unwrap()
            .starts_with("run1,FP16,completed,FP16,0.900000,0.800000,0.400000"));
        assert!(csv.contains(",estimated,"));
    }
}
