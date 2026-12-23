//! A Nerlnet project: a folder holding `dc_*.json`, `conn_*.json`,
//! `exp_*.json` and `worker_*.json` files, loaded and saved together.

use crate::conn::ConnectionMap;
use crate::dc::DistributedConfig;
use crate::exp::Experiment;
use crate::validate::{self, Doc, Issue, Loc, Severity};
use crate::worker::Worker;
use crate::ModelError;
use serde_json::Value;
use std::path::{Path, PathBuf};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum DocKind {
    Dc,
    Conn,
    Exp,
    Worker,
}

impl DocKind {
    pub fn prefix(self) -> &'static str {
        match self {
            DocKind::Dc => "dc_",
            DocKind::Conn => "conn_",
            DocKind::Exp => "exp_",
            DocKind::Worker => "worker_",
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            DocKind::Dc => "Distributed config",
            DocKind::Conn => "Connection map",
            DocKind::Exp => "Experiment flow",
            DocKind::Worker => "Worker",
        }
    }
}

/// Detect a document kind from its file name prefix, falling back to content.
pub fn detect_kind(file_name: &str, v: &Value) -> Option<DocKind> {
    // NerlWorld workspace files (`nerlworld.json`) reference the documents;
    // their `devices` object is not a distributed config.
    if file_name.eq_ignore_ascii_case(NERLWORLD_FILE) {
        return None;
    }
    let by_content = || {
        let o = v.as_object()?;
        if o.contains_key("connectionsMap") {
            Some(DocKind::Conn)
        } else if o.contains_key("nerlnetSettings") || o.get("devices").is_some_and(Value::is_array) {
            Some(DocKind::Dc)
        } else if o.contains_key("Phases") || o.contains_key("experimentName") {
            Some(DocKind::Exp)
        } else if o.contains_key("layersSizes") || o.contains_key("infraType") {
            Some(DocKind::Worker)
        } else {
            None
        }
    };
    let content = by_content();
    let name = file_name.to_ascii_lowercase();
    let by_prefix = if name.starts_with("dc_") {
        Some(DocKind::Dc)
    } else if name.starts_with("conn_") || name.starts_with("comm_") {
        Some(DocKind::Conn)
    } else if name.starts_with("exp_") {
        Some(DocKind::Exp)
    } else if name.starts_with("worker_") || name.starts_with("distributed_worker") {
        Some(DocKind::Worker)
    } else {
        None
    };
    // content wins when the prefix lies
    match (by_prefix, content) {
        (Some(p), Some(c)) if p != c => Some(c),
        (p, c) => p.or(c),
    }
}

/// NerlWorld's workspace file name (never a Nerlnet document).
pub const NERLWORLD_FILE: &str = "nerlworld.json";

/// A standalone worker file.
#[derive(Clone, Debug, PartialEq)]
pub struct WorkerDoc {
    /// File name, e.g. `worker_mnist.json`.
    pub file: String,
    pub worker: Worker,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Project {
    pub dc: Option<DistributedConfig>,
    pub dc_file: String,
    pub conn: Option<ConnectionMap>,
    pub conn_file: String,
    pub exp: Option<Experiment>,
    pub exp_file: String,
    pub workers: Vec<WorkerDoc>,
}

impl Project {
    /// A ready-to-run single-machine project.
    pub fn new_default(name: &str) -> Project {
        let dc = DistributedConfig::new_default();
        let conn = ConnectionMap::star(&dc);
        let mut exp = Experiment::generate_from_dc(&dc, "100");
        exp.name = name.into();
        Project {
            dc_file: format!("dc_{name}.json"),
            conn_file: format!("conn_{name}.json"),
            exp_file: format!("exp_{name}.json"),
            dc: Some(dc),
            conn: Some(conn),
            exp: Some(exp),
            workers: Vec::new(),
        }
    }

    /// Load every recognised JSON file of a directory (non-recursive).
    pub fn open_dir(dir: &Path) -> Result<(Project, Vec<String>), ModelError> {
        let mut p = Project::default();
        let mut warnings = Vec::new();
        let mut entries: Vec<PathBuf> = std::fs::read_dir(dir)?
            .filter_map(|e| e.ok().map(|e| e.path()))
            .filter(|p| p.extension().is_some_and(|e| e.eq_ignore_ascii_case("json")))
            .filter(|p| !p.file_name().is_some_and(|n| n.to_string_lossy().starts_with('.')))
            .collect();
        entries.sort();
        let mut first: Vec<(DocKind, String)> = Vec::new();
        for path in entries {
            let name = path.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
            // one dc / conn / exp per project: the first (by name) is kept, never silently replaced
            let kind = std::fs::read_to_string(&path)
                .ok()
                .and_then(|t| serde_json::from_str::<Value>(&t).ok())
                .and_then(|v| detect_kind(&name, &v));
            if let Some(k) = kind.filter(|k| *k != DocKind::Worker) {
                if let Some((_, kept)) = first.iter().find(|(fk, _)| *fk == k) {
                    warnings.push(format!("{name}: ignored, the folder has several {} files and {kept} is used", k.prefix()));
                    continue;
                }
            }
            match p.import_file(&path) {
                Ok((k, w)) => {
                    warnings.extend(w);
                    first.push((k, name));
                }
                Err(e) => warnings.push(format!("{}: {e}", path.display())),
            }
        }
        Ok((p, warnings))
    }

    /// Import one file, replacing the document of its kind (workers are added).
    pub fn import_file(&mut self, path: &Path) -> Result<(DocKind, Vec<String>), ModelError> {
        let text = std::fs::read_to_string(path)?;
        let name = path.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
        self.import_text(&name, &text)
    }

    pub fn import_text(&mut self, file_name: &str, text: &str) -> Result<(DocKind, Vec<String>), ModelError> {
        let v: Value = serde_json::from_str(text)?;
        let kind = detect_kind(file_name, &v).ok_or_else(|| ModelError::Format(format!("{file_name}: unrecognised Nerlnet JSON")))?;
        let mut warnings = Vec::new();
        match kind {
            DocKind::Dc => {
                let (dc, w) = DistributedConfig::from_value(&v)?;
                warnings.extend(w.into_iter().map(|m| format!("{file_name}: {m}")));
                self.dc = Some(dc);
                self.dc_file = file_name.into();
            }
            DocKind::Conn => {
                self.conn = Some(ConnectionMap::from_value(&v)?);
                self.conn_file = file_name.into();
            }
            DocKind::Exp => {
                self.exp = Some(Experiment::from_value(&v)?);
                self.exp_file = file_name.into();
            }
            DocKind::Worker => {
                let worker = Worker::from_value(&v)?;
                match self.workers.iter_mut().find(|d| d.file == file_name) {
                    Some(d) => d.worker = worker,
                    None => self.workers.push(WorkerDoc { file: file_name.into(), worker }),
                }
            }
        }
        Ok((kind, warnings))
    }

    /// Serialised documents: `(file name, json text)`.
    pub fn render(&self, documentation: bool) -> Vec<(String, String)> {
        let mut out = Vec::new();
        let name = |f: &str, k: DocKind| if f.is_empty() { format!("{}nerlnet.json", k.prefix()) } else { f.to_string() };
        if let Some(dc) = &self.dc {
            out.push((name(&self.dc_file, DocKind::Dc), dc.to_json_string(documentation)));
        }
        if let Some(c) = &self.conn {
            out.push((name(&self.conn_file, DocKind::Conn), c.to_json_string()));
        }
        if let Some(e) = &self.exp {
            out.push((name(&self.exp_file, DocKind::Exp), e.to_json_string()));
        }
        for w in &self.workers {
            out.push((name(&w.file, DocKind::Worker), w.worker.to_json_string(documentation)));
        }
        out
    }

    /// Write every document into `dir`. Returns the written paths.
    pub fn save_to_dir(&self, dir: &Path, documentation: bool) -> Result<Vec<PathBuf>, ModelError> {
        std::fs::create_dir_all(dir)?;
        let mut written = Vec::new();
        for (file, text) in self.render(documentation) {
            let path = dir.join(file);
            std::fs::write(&path, text)?;
            written.push(path);
        }
        Ok(written)
    }

    /// Rename an entity or worker in the DC, connection map and experiment.
    pub fn rename(&mut self, old: &str, new: &str) {
        if let Some(dc) = &mut self.dc {
            dc.rename(old, new);
        }
        if let Some(c) = &mut self.conn {
            c.rename(old, new);
        }
        if let Some(e) = &mut self.exp {
            e.rename(old, new);
        }
    }

    /// Remove an entity everywhere (DC + links).
    pub fn remove_entity(&mut self, name: &str) {
        if let Some(dc) = &mut self.dc {
            dc.remove_entity(name);
        }
        if let Some(c) = &mut self.conn {
            c.remove_entity(name);
        }
    }

    /// Validate all documents together.
    pub fn validate(&self) -> Vec<Issue> {
        self.validate_in(None)
    }

    /// [`Project::validate`] for a project stored in `dir` (relative dataset
    /// paths are resolved against it).
    pub fn validate_in(&self, dir: Option<&Path>) -> Vec<Issue> {
        let mut out = Vec::new();
        if let Some(dc) = &self.dc {
            out.extend(validate::validate_dc(dc));
            out.extend(validate::validate_collaborations(dc, self.exp.as_ref()));
            match &self.conn {
                Some(c) => out.extend(validate::validate_conn(c, dc)),
                None => {
                    out.push(Issue { severity: Severity::Warning, doc: Doc::Conn, loc: Loc::Document, message: "no connection map".into() })
                }
            }
        } else {
            out.push(Issue { severity: Severity::Warning, doc: Doc::Dc, loc: Loc::Document, message: "no distributed config".into() });
        }
        if let Some(e) = &self.exp {
            out.extend(validate::validate_exp_in(e, self.dc.as_ref(), dir));
        }
        for (i, w) in self.workers.iter().enumerate() {
            for wi in validate::validate_worker(&w.worker) {
                out.push(Issue {
                    severity: wi.severity,
                    doc: Doc::WorkerFile(i),
                    loc: wi.layer.map(Loc::Layer).unwrap_or(Loc::Document),
                    message: format!("{}: {}", w.file, wi.message),
                });
            }
        }
        out.sort_by_key(|i| i.severity);
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn open_dir_keeps_the_first_of_each_kind() {
        let dir = std::env::temp_dir().join(format!("nerl_open_dir_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        let p = Project::new_default("x");
        p.save_to_dir(&dir, false).unwrap();
        let dc = p.dc.as_ref().unwrap().to_json_string(false);
        std::fs::write(dir.join("dc_a.json"), &dc).unwrap();
        std::fs::write(dir.join("dc_z.json"), &dc).unwrap();
        let (q, warnings) = Project::open_dir(&dir).unwrap();
        assert_eq!(q.dc_file, "dc_a.json");
        assert_eq!(warnings.iter().filter(|w| w.contains("several dc_ files")).count(), 2, "{warnings:?}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn detect() {
        let v: Value = serde_json::json!({"connectionsMap": {}});
        assert_eq!(detect_kind("conn_x.json", &v), Some(DocKind::Conn));
        assert_eq!(detect_kind("dc_x.json", &v), Some(DocKind::Conn)); // content wins
        assert_eq!(detect_kind("random.json", &serde_json::json!({"layersSizes": "1"})), Some(DocKind::Worker));
        let ws = serde_json::json!({"dc": "dc_a.json", "devices": {"local": {}}});
        assert_eq!(detect_kind("nerlworld.json", &ws), None);
        assert_eq!(detect_kind("other.json", &ws), None, "a devices object is not a DC");
    }

    #[test]
    fn default_project_roundtrip() {
        let p = Project::new_default("demo");
        let mut q = Project::default();
        for (f, t) in p.render(true) {
            q.import_text(&f, &t).unwrap();
        }
        assert_eq!(q.render(true), p.render(true));
        assert!(p.validate().iter().all(|i| i.severity != Severity::Error), "{:?}", p.validate());
    }
}
