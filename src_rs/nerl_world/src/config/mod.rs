//! The three configuration documents of an experiment (DC, connection map,
//! experiment flow), loaded with `nerl_model` so that unknown keys and the
//! exact NerlPlanner formatting survive a round trip.
//!
//! Editors in the Setup view mutate the typed documents and call
//! [`ConfigSet::touch`]; saving renders them back through `nerl_model`.

pub mod backend;
pub mod csv_info;
pub mod exec_checks;
pub mod federated;
pub mod precision;

use nerl_model::validate::{validate_conn, validate_dc, validate_exp_in};
use nerl_model::{ConnectionMap, DistributedConfig, Experiment, Severity};
use std::fs;
use std::path::{Path, PathBuf};

/// Which document.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Kind {
    Dc,
    Conn,
    Exp,
}

impl Kind {
    pub const ALL: [Kind; 3] = [Kind::Dc, Kind::Conn, Kind::Exp];

    pub fn label(self) -> &'static str {
        match self {
            Kind::Dc => "Distributed config",
            Kind::Conn => "Connection map",
            Kind::Exp => "Experiment flow",
        }
    }

    pub fn short(self) -> &'static str {
        match self {
            Kind::Dc => "DC",
            Kind::Conn => "CONN",
            Kind::Exp => "EXP",
        }
    }

    /// File-name prefix used by NerlPlanner/JsonDirParser.
    pub fn prefix(self) -> &'static str {
        match self {
            Kind::Dc => "dc_",
            Kind::Conn => "conn_",
            Kind::Exp => "exp_",
        }
    }
}

/// A loaded document plus bookkeeping.
#[derive(Clone, Debug)]
pub struct Doc<T> {
    pub path: PathBuf,
    pub value: T,
    /// Whether the file contained `_doc_*` keys (re-emitted on save).
    pub documentation: bool,
    /// Non-fatal remarks from the parser.
    pub load_warnings: Vec<String>,
    revision: u64,
    saved_revision: u64,
}

impl<T> Doc<T> {
    fn new(path: &Path, value: T, documentation: bool, load_warnings: Vec<String>) -> Doc<T> {
        Doc {
            path: path.to_path_buf(),
            value,
            documentation,
            load_warnings,
            revision: 0,
            saved_revision: 0,
        }
    }

    pub fn is_dirty(&self) -> bool {
        self.revision != self.saved_revision
    }
}

/// A finding shown in the validation panel.
#[derive(Clone, Debug, PartialEq)]
pub struct Finding {
    pub severity: Severity,
    /// "DC", "CONN", "EXP", "CSV", "HOST".
    pub doc: &'static str,
    pub message: String,
    /// Optional suggested fix.
    pub hint: String,
}

impl Finding {
    pub fn new(
        severity: Severity,
        doc: &'static str,
        message: impl Into<String>,
        hint: impl Into<String>,
    ) -> Finding {
        Finding {
            severity,
            doc,
            message: message.into(),
            hint: hint.into(),
        }
    }
}

/// The experiment's documents. Any of them may be missing while the user sets things up.
#[derive(Clone, Debug, Default)]
pub struct ConfigSet {
    pub dc: Option<Doc<DistributedConfig>>,
    pub conn: Option<Doc<ConnectionMap>>,
    pub exp: Option<Doc<Experiment>>,
    /// Errors from the last load attempt, per document.
    pub load_errors: Vec<(Kind, String)>,
}

fn read(path: &Path) -> Result<String, String> {
    fs::read_to_string(path).map_err(|e| format!("cannot read {}: {e}", path.display()))
}

impl ConfigSet {
    /// Load whichever paths are given; errors are collected in `load_errors`.
    pub fn load(dc: Option<&Path>, conn: Option<&Path>, exp: Option<&Path>) -> ConfigSet {
        let mut set = ConfigSet::default();
        for (kind, path) in [(Kind::Dc, dc), (Kind::Conn, conn), (Kind::Exp, exp)] {
            if let Some(p) = path {
                if let Err(e) = set.load_kind(kind, p) {
                    set.load_errors.push((kind, e));
                }
            }
        }
        set
    }

    /// (Re)load one document from disk.
    pub fn load_kind(&mut self, kind: Kind, path: &Path) -> Result<(), String> {
        let text = read(path)?;
        let documentation = text.contains("\"_doc_");
        let err = |e: nerl_model::ModelError| format!("{}: {e}", path.display());
        match kind {
            Kind::Dc => {
                let (dc, warnings) = DistributedConfig::from_json_str(&text).map_err(err)?;
                self.dc = Some(Doc::new(path, dc, documentation, warnings));
            }
            Kind::Conn => {
                let cm = ConnectionMap::from_json_str(&text).map_err(err)?;
                self.conn = Some(Doc::new(path, cm, documentation, Vec::new()));
            }
            Kind::Exp => {
                let exp = Experiment::from_json_str(&text).map_err(err)?;
                self.exp = Some(Doc::new(path, exp, documentation, Vec::new()));
            }
        }
        self.load_errors.retain(|(k, _)| *k != kind);
        Ok(())
    }

    pub fn path(&self, kind: Kind) -> Option<&Path> {
        match kind {
            Kind::Dc => self.dc.as_ref().map(|d| d.path.as_path()),
            Kind::Conn => self.conn.as_ref().map(|d| d.path.as_path()),
            Kind::Exp => self.exp.as_ref().map(|d| d.path.as_path()),
        }
    }

    pub fn is_loaded(&self, kind: Kind) -> bool {
        self.path(kind).is_some()
    }

    pub fn is_complete(&self) -> bool {
        self.dc.is_some() && self.conn.is_some() && self.exp.is_some()
    }

    /// Mark a document as edited.
    pub fn touch(&mut self, kind: Kind) {
        match kind {
            Kind::Dc => {
                if let Some(d) = &mut self.dc {
                    d.revision += 1
                }
            }
            Kind::Conn => {
                if let Some(d) = &mut self.conn {
                    d.revision += 1
                }
            }
            Kind::Exp => {
                if let Some(d) = &mut self.exp {
                    d.revision += 1
                }
            }
        }
    }

    pub fn is_dirty(&self, kind: Kind) -> bool {
        match kind {
            Kind::Dc => self.dc.as_ref().is_some_and(Doc::is_dirty),
            Kind::Conn => self.conn.as_ref().is_some_and(Doc::is_dirty),
            Kind::Exp => self.exp.as_ref().is_some_and(Doc::is_dirty),
        }
    }

    pub fn any_dirty(&self) -> bool {
        Kind::ALL.iter().any(|k| self.is_dirty(*k))
    }

    /// Render a document exactly as it would be saved.
    pub fn render(&self, kind: Kind) -> Option<String> {
        match kind {
            Kind::Dc => self
                .dc
                .as_ref()
                .map(|d| d.value.to_json_string(d.documentation)),
            Kind::Conn => self.conn.as_ref().map(|d| d.value.to_json_string()),
            Kind::Exp => self.exp.as_ref().map(|d| d.value.to_json_string()),
        }
    }

    /// Save one document back to its own file (atomic replace).
    pub fn save(&mut self, kind: Kind) -> Result<PathBuf, String> {
        let text = self.render(kind).ok_or("document is not loaded")?;
        let path = self
            .path(kind)
            .ok_or("document is not loaded")?
            .to_path_buf();
        write_atomic(&path, &text)?;
        match kind {
            Kind::Dc => self.dc.as_mut().map(|d| d.saved_revision = d.revision),
            Kind::Conn => self.conn.as_mut().map(|d| d.saved_revision = d.revision),
            Kind::Exp => self.exp.as_mut().map(|d| d.saved_revision = d.revision),
        };
        Ok(path)
    }

    /// Save every dirty document.
    pub fn save_dirty(&mut self) -> Result<Vec<PathBuf>, String> {
        let mut saved = Vec::new();
        for kind in Kind::ALL {
            if self.is_dirty(kind) {
                saved.push(self.save(kind)?);
            }
        }
        Ok(saved)
    }

    /// Write copies of all three documents into `dir`, keeping their file
    /// names (so JsonDirParser prefixes still match). Returns the new paths in
    /// DC, CONN, EXP order. The user's originals are not touched.
    /// (Runs use `run::prepare`, which also applies the variant.)
    #[cfg(test)]
    pub fn write_copies(&self, dir: &Path) -> Result<[PathBuf; 3], String> {
        fs::create_dir_all(dir).map_err(|e| format!("cannot create {}: {e}", dir.display()))?;
        let mut out: Vec<PathBuf> = Vec::new();
        for kind in Kind::ALL {
            let text = self
                .render(kind)
                .ok_or_else(|| format!("{} is not loaded", kind.label()))?;
            let name = self
                .path(kind)
                .and_then(|p| p.file_name())
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_else(|| format!("{}nerlworld.json", kind.prefix()));
            let target = dir.join(name);
            write_atomic(&target, &text)?;
            out.push(target);
        }
        Ok([out[0].clone(), out[1].clone(), out[2].clone()])
    }

    /// Structural validation from `nerl_model` (all documents, cross-checked).
    pub fn model_findings(&self) -> Vec<Finding> {
        let mut out = Vec::new();
        for (kind, err) in &self.load_errors {
            out.push(Finding::new(
                Severity::Error,
                kind.short(),
                err.clone(),
                "Fix the JSON syntax or pick another file.",
            ));
        }
        let dc = self.dc.as_ref().map(|d| &d.value);
        if let Some(d) = &self.dc {
            for w in &d.load_warnings {
                out.push(Finding::new(Severity::Info, "DC", w.clone(), ""));
            }
            out.extend(
                validate_dc(&d.value)
                    .into_iter()
                    .map(|i| Finding::new(i.severity, "DC", i.message, "")),
            );
        }
        if let (Some(c), Some(dc)) = (&self.conn, dc) {
            out.extend(
                validate_conn(&c.value, dc)
                    .into_iter()
                    .map(|i| Finding::new(i.severity, "CONN", i.message, "")),
            );
        }
        if let Some(e) = &self.exp {
            out.extend(
                validate_exp_in(&e.value, dc, e.path.parent())
                    .into_iter()
                    .map(|i| Finding::new(i.severity, "EXP", i.message, "")),
            );
        }
        out
    }
}

/// Write `text` to `path` via a temporary file + rename, so a crash never
/// leaves a half-written JSON behind.
pub fn write_atomic(path: &Path, text: &str) -> Result<(), String> {
    let dir = path.parent().unwrap_or(Path::new("."));
    fs::create_dir_all(dir).map_err(|e| format!("cannot create {}: {e}", dir.display()))?;
    let tmp = dir.join(format!(
        ".{}.nerlworld.tmp",
        path.file_name()
            .map(|n| n.to_string_lossy())
            .unwrap_or_default()
    ));
    fs::write(&tmp, text).map_err(|e| format!("cannot write {}: {e}", tmp.display()))?;
    fs::rename(&tmp, path).map_err(|e| format!("cannot replace {}: {e}", path.display()))
}

/// Find `dc_*.json`, `conn_*.json` and `exp_*.json` files in `dir` (and one
/// level below), sorted by name.
pub fn discover(dir: &Path) -> [Vec<PathBuf>; 3] {
    let mut found: [Vec<PathBuf>; 3] = Default::default();
    let mut visit = |d: &Path| {
        let Ok(entries) = fs::read_dir(d) else { return };
        for e in entries.flatten() {
            let p = e.path();
            let name = e.file_name().to_string_lossy().to_string();
            if !p.is_file() || !name.ends_with(".json") {
                continue;
            }
            for (i, kind) in Kind::ALL.iter().enumerate() {
                if name.starts_with(kind.prefix()) {
                    found[i].push(p.clone());
                }
            }
        }
    };
    visit(dir);
    if let Ok(entries) = fs::read_dir(dir) {
        for e in entries.flatten() {
            let p = e.path();
            let hidden = e.file_name().to_string_lossy().starts_with('.');
            if p.is_dir() && !hidden && e.file_name() != "results" {
                visit(&p);
            }
        }
    }
    for list in &mut found {
        list.sort();
    }
    found
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    /// The torch example shipped with the repository.
    pub fn example_dir() -> PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/torch/s1_w4_syntetic")
    }

    pub fn example_set() -> ConfigSet {
        let d = example_dir();
        ConfigSet::load(
            Some(&d.join("dc_torch_s1_w4.json")),
            Some(&d.join("conn_torch_s1_w4.json")),
            Some(&d.join("exp_torch_s1_w4.json")),
        )
    }

    #[test]
    fn loads_and_round_trips_unchanged_documents() {
        let set = example_set();
        assert!(set.load_errors.is_empty(), "{:?}", set.load_errors);
        assert!(set.is_complete());
        assert!(!set.any_dirty());
        let tmp = tempfile::tempdir().unwrap();
        let copies = set.write_copies(tmp.path()).unwrap();
        let reloaded = ConfigSet::load(Some(&copies[0]), Some(&copies[1]), Some(&copies[2]));
        assert!(reloaded.load_errors.is_empty());
        for kind in Kind::ALL {
            assert_eq!(
                set.render(kind),
                reloaded.render(kind),
                "{kind:?} changed on round trip"
            );
        }
        assert_eq!(copies[0].file_name().unwrap(), "dc_torch_s1_w4.json");
    }

    #[test]
    fn edits_round_trip_through_disk() {
        let tmp = tempfile::tempdir().unwrap();
        let src = example_set();
        let copies = src.write_copies(tmp.path()).unwrap();
        let mut set = ConfigSet::load(Some(&copies[0]), Some(&copies[1]), Some(&copies[2]));

        // Execution knobs: device IP, source frequency/epochs, batch counts, wire type, CSV path.
        {
            let dc = &mut set.dc.as_mut().unwrap().value;
            dc.devices[0].ipv4 = "10.0.0.7".into();
            dc.sources[0].frequency = "120".into();
            dc.sources[0].epochs = "3".into();
        }
        set.touch(Kind::Dc);
        {
            let exp = &mut set.exp.as_mut().unwrap().value;
            exp.csv_file_path = "/data/x.csv".into();
            exp.phases[0].pieces[0].num_of_batches = "50".into();
            exp.phases[0].pieces[0].nerltensor_type = Some("float16".into());
            exp.phases[0].pieces[0].workers = "w1,w3".into();
        }
        set.touch(Kind::Exp);
        assert!(set.is_dirty(Kind::Dc) && set.is_dirty(Kind::Exp) && !set.is_dirty(Kind::Conn));
        let saved = set.save_dirty().unwrap();
        assert_eq!(saved.len(), 2);
        assert!(!set.any_dirty());

        let again = ConfigSet::load(Some(&copies[0]), Some(&copies[1]), Some(&copies[2]));
        let dc = &again.dc.as_ref().unwrap().value;
        assert_eq!(dc.devices[0].ipv4, "10.0.0.7");
        assert_eq!(
            (
                dc.sources[0].frequency.as_str(),
                dc.sources[0].epochs.as_str()
            ),
            ("120", "3")
        );
        let exp = &again.exp.as_ref().unwrap().value;
        assert_eq!(exp.csv_file_path, "/data/x.csv");
        let piece = &exp.phases[0].pieces[0];
        assert_eq!(
            (piece.num_of_batches.as_str(), piece.workers.as_str()),
            ("50", "w1,w3")
        );
        assert_eq!(piece.nerltensor_type.as_deref(), Some("float16"));
        // Untouched content (torch model, train params) survives.
        let raw = std::fs::read_to_string(&copies[0]).unwrap();
        assert!(raw.contains("synthetic_torch_example.pt"));
        assert!(raw.contains("\"train_params\""));
    }

    #[test]
    fn discovers_prefixed_files() {
        let found = discover(&example_dir());
        assert_eq!(found[0].len(), 1);
        assert_eq!(found[1].len(), 1);
        assert_eq!(found[2].len(), 1);
    }

    #[test]
    fn bad_json_is_reported_not_fatal() {
        let tmp = tempfile::tempdir().unwrap();
        let p = tmp.path().join("dc_bad.json");
        std::fs::write(&p, "{ nope").unwrap();
        let set = ConfigSet::load(Some(&p), None, None);
        assert!(set.dc.is_none());
        assert_eq!(set.load_errors.len(), 1);
        assert!(set
            .model_findings()
            .iter()
            .any(|f| f.severity == Severity::Error));
    }
}
