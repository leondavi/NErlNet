//! The run history: every folder under the results root with a manifest.

use super::model::{Manifest, RunRecord};
use std::path::{Path, PathBuf};

/// One past run.
#[derive(Clone, Debug, PartialEq)]
pub struct RunEntry {
    pub dir: PathBuf,
    pub manifest: Manifest,
    pub has_results: bool,
}

impl RunEntry {
    pub fn folder_name(&self) -> String {
        self.dir
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_default()
    }

    /// "2026-12-23 14:05".
    pub fn when(&self) -> String {
        chrono::DateTime::parse_from_rfc3339(&self.manifest.created_at)
            .map(|d| d.format("%Y-%m-%d %H:%M").to_string())
            .unwrap_or_else(|_| self.manifest.created_at.clone())
    }
}

/// Scan `root` (one level). Newest first. Blocking but cheap (small JSON files).
pub fn scan(root: &Path) -> Vec<RunEntry> {
    let Ok(entries) = std::fs::read_dir(root) else {
        return Vec::new();
    };
    let mut runs: Vec<RunEntry> = entries
        .flatten()
        .filter(|e| e.path().is_dir())
        .filter_map(|e| {
            let dir = e.path();
            let text = std::fs::read_to_string(dir.join("manifest.json")).ok()?;
            let manifest: Manifest = serde_json::from_str(&text).ok()?;
            let has_results = dir.join("results.json").is_file();
            Some(RunEntry {
                dir,
                manifest,
                has_results,
            })
        })
        .collect();
    runs.sort_by(|a, b| {
        b.manifest
            .created_at
            .cmp(&a.manifest.created_at)
            .then_with(|| b.dir.cmp(&a.dir))
    });
    runs
}

/// Load `results.json` of a run folder.
pub fn load_record(dir: &Path) -> Result<RunRecord, String> {
    let path = dir.join("results.json");
    let text = std::fs::read_to_string(&path)
        .map_err(|e| format!("cannot read {}: {e}", path.display()))?;
    serde_json::from_str(&text).map_err(|e| format!("{} is invalid: {e}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::results::export::write_manifest;

    #[test]
    fn scans_runs_newest_first() {
        let tmp = tempfile::tempdir().unwrap();
        for (name, created) in [
            ("a", "2026-01-01T10:00:00+00:00"),
            ("b", "2026-02-01T10:00:00+00:00"),
        ] {
            let dir = tmp.path().join(name);
            std::fs::create_dir_all(&dir).unwrap();
            write_manifest(
                &dir,
                &Manifest {
                    created_at: created.into(),
                    status: "completed".into(),
                    ..Default::default()
                },
            )
            .unwrap();
        }
        std::fs::create_dir_all(tmp.path().join("not_a_run")).unwrap();
        std::fs::write(
            tmp.path().join("b/results.json"),
            r#"{"experiment_name": "x", "phases": []}"#,
        )
        .unwrap();
        let runs = scan(tmp.path());
        assert_eq!(runs.len(), 2);
        assert_eq!(runs[0].folder_name(), "b");
        assert!(runs[0].has_results && !runs[1].has_results);
        assert_eq!(runs[0].when(), "2026-02-01 10:00");
        assert_eq!(load_record(&runs[0].dir).unwrap().experiment_name, "x");
        assert!(load_record(&runs[1].dir).is_err());
    }
}
