//! Recording of monitoring sessions: metric samples and events, exported as
//! a tidy CSV (`t_s,entity,metric,value`) and a JSON document.

use crate::results::export::csv_field;
use serde::Serialize;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct Sample {
    pub t_s: f64,
    pub entity: String,
    pub metric: String,
    pub value: f64,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct RecordedEvent {
    pub t_s: f64,
    pub time: String,
    pub kind: String,
    pub entity: String,
    pub text: String,
}

/// An in-progress (or finished) recording.
#[derive(Clone, Debug, Default, PartialEq, Serialize)]
pub struct Recording {
    pub started_at: String,
    pub samples: Vec<Sample>,
    pub events: Vec<RecordedEvent>,
}

impl Recording {
    pub fn new() -> Recording {
        Recording {
            started_at: chrono::Local::now().to_rfc3339(),
            ..Default::default()
        }
    }

    pub fn to_csv(&self) -> String {
        let mut s = String::from("t_s,entity,metric,value\n");
        for x in &self.samples {
            let _ = writeln!(
                s,
                "{:.3},{},{},{}",
                x.t_s,
                csv_field(&x.entity),
                csv_field(&x.metric),
                x.value
            );
        }
        s
    }

    /// Write `monitor_<stamp>.csv` / `.json` into `dir`; returns both paths.
    pub fn save(&self, dir: &Path) -> Result<[PathBuf; 2], String> {
        std::fs::create_dir_all(dir)
            .map_err(|e| format!("cannot create {}: {e}", dir.display()))?;
        let stamp = chrono::Local::now().format("%Y%m%d-%H%M%S");
        let csv = dir.join(format!("monitor_{stamp}.csv"));
        let json = dir.join(format!("monitor_{stamp}.json"));
        crate::config::write_atomic(&csv, &self.to_csv())?;
        crate::config::write_atomic(
            &json,
            &serde_json::to_string_pretty(self).map_err(|e| e.to_string())?,
        )?;
        Ok([csv, json])
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exports_csv_and_json() {
        let mut r = Recording::new();
        r.samples.push(Sample {
            t_s: 1.5,
            entity: "r,1".into(),
            metric: "latency_ms".into(),
            value: 0.7,
        });
        r.events.push(RecordedEvent {
            t_s: 2.0,
            time: "10:00:00".into(),
            kind: "health".into(),
            entity: "pc1".into(),
            text: "up".into(),
        });
        assert_eq!(
            r.to_csv(),
            "t_s,entity,metric,value\n1.500,\"r,1\",latency_ms,0.7\n"
        );
        let tmp = tempfile::tempdir().unwrap();
        let [csv, json] = r.save(tmp.path()).unwrap();
        assert!(csv.is_file());
        let v: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(json).unwrap()).unwrap();
        assert_eq!(v["events"][0]["kind"], "health");
    }
}
