//! Staging a run on the main server's host: the bundle of files the run needs
//! there, and its upload into the host's content-addressed cache.
//!
//! [`plan`] reads the run's config copies, finds every model file the DC names
//! (`model_sha.<sha>`: `pt_path` for torch models, `onnx_path`,
//! `onnx_fp16_path` and `onnx_training_artifacts` for ONNX models) the way the
//! ApiServer does (absolute; relative to the user's DC folder, then the
//! checkout), adds the external-data files an `.onnx` model names, and the
//! dataset. The configs are rewritten so every path points into the work
//! directory (`inputs/models/<id>/<file>`, `inputs/data/<file>`); the configs
//! sit at the work directory's root, where the ApiServer resolves relative
//! model paths first. [`upload`] sends what the cache does not hold yet in
//! base64 chunks (resumable, verified by sha256 on the host).

use super::base64;
use super::CsvLocation;
use crate::bridge::client::{Reply, Requester};
use crate::bridge::BridgeError;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use std::collections::{HashMap, VecDeque};
use std::io::{Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::mpsc::Receiver;
use std::time::Duration;

/// Names of the rewritten configs at the work directory's root.
pub const CONFIG_NAMES: [&str; 3] = ["dc.json", "conn.json", "exp.json"];

/// How long one transfer request may take.
const REQUEST_TIMEOUT: Duration = Duration::from_secs(180);

/// A file the run needs on the host.
#[derive(Clone, Debug, PartialEq)]
pub struct StageFile {
    /// Path inside the work directory.
    pub rel: String,
    pub sha256: String,
    pub size: u64,
    /// Where it is on this computer.
    pub source: PathBuf,
}

/// Everything a remote run needs, ready to upload.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Bundle {
    pub files: Vec<StageFile>,
    /// (work-dir path, text): the rewritten dc / conn / exp.
    pub texts: Vec<(String, String)>,
    /// The `csv_path` of `init` (work-dir relative); empty: the experiment's csvFilePath.
    pub csv_rel: String,
    pub notes: Vec<String>,
}

impl Bundle {
    /// Each content once (the cache is keyed by sha256).
    pub fn unique(&self) -> Vec<&StageFile> {
        let mut seen = std::collections::HashSet::new();
        self.files
            .iter()
            .filter(|f| seen.insert(f.sha256.clone()))
            .collect()
    }

    pub fn total_bytes(&self) -> u64 {
        self.unique().iter().map(|f| f.size).sum()
    }

    /// `bundle.json`: what was staged and from where.
    pub fn manifest(&self) -> Value {
        json!({
            "files": self.files.iter().map(|f| json!({
                "path": f.rel, "sha256": f.sha256, "size": f.size, "source": f.source.display().to_string(),
            })).collect::<Vec<_>>(),
            "configs": self.texts.iter().map(|(p, _)| p.clone()).collect::<Vec<_>>(),
            "csv_path": self.csv_rel,
            "total_bytes": self.total_bytes(),
            "notes": self.notes,
        })
    }

    /// The `files` argument of `workdir_create`.
    pub fn workdir_files(&self) -> Value {
        let mut v: Vec<Value> = self
            .texts
            .iter()
            .map(|(p, t)| json!({"path": p, "text": t}))
            .collect();
        v.extend(
            self.files
                .iter()
                .map(|f| json!({"path": f.rel, "sha256": f.sha256})),
        );
        Value::Array(v)
    }
}

/// Inputs of [`plan`].
pub struct StageInput<'a> {
    /// The run's DC, CONN and EXP copies (variant applied).
    pub configs: &'a [PathBuf; 3],
    /// Folder of the user's DC file (relative model paths resolve against it first).
    pub dc_source_dir: Option<&'a Path>,
    /// This computer's checkout (the second base of relative model paths).
    pub repo: &'a Path,
    /// The dataset resolved on this computer (override or csvFilePath).
    pub csv: Option<&'a Path>,
    pub csv_location: CsvLocation,
}

/// sha256 and size of a file, read once.
pub fn hash_file(path: &Path) -> Result<(String, u64), String> {
    let mut f =
        std::fs::File::open(path).map_err(|e| format!("cannot read {}: {e}", path.display()))?;
    let mut h = Sha256::new();
    let mut buf = vec![0u8; 1 << 20];
    let mut size = 0u64;
    loop {
        let n = f
            .read(&mut buf)
            .map_err(|e| format!("cannot read {}: {e}", path.display()))?;
        if n == 0 {
            break;
        }
        size += n as u64;
        h.update(&buf[..n]);
    }
    Ok((
        h.finalize().iter().map(|b| format!("{b:02x}")).collect(),
        size,
    ))
}

/// Folder name of a model in the work directory: 12 hex digits of the sha256
/// of its `model_sha` key (keys are free text; this keeps paths plain).
pub fn model_dir(key: &str) -> String {
    let mut h = Sha256::new();
    h.update(key.as_bytes());
    let hex: String = h.finalize().iter().map(|b| format!("{b:02x}")).collect();
    format!("inputs/models/{}", &hex[..12])
}

/// A file name usable inside a work-dir path (the host refuses control characters and backslashes).
fn plain_name(path: &Path) -> Result<String, String> {
    let name = path
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .ok_or_else(|| format!("{} has no file name", path.display()))?;
    if name.chars().any(|c| c.is_control() || c == '\\') || name == "." || name == ".." {
        return Err(format!(
            "the file name of {} cannot be staged (rename it)",
            path.display()
        ));
    }
    Ok(name)
}

struct Planner<'a> {
    input: &'a StageInput<'a>,
    files: Vec<StageFile>,
    hashed: HashMap<PathBuf, (String, u64)>,
}

impl Planner<'_> {
    fn bases(&self) -> Vec<PathBuf> {
        let mut b = Vec::new();
        if let Some(d) = self.input.dc_source_dir {
            b.push(d.to_path_buf());
        }
        b.push(self.input.repo.to_path_buf());
        b
    }

    /// Candidates of a model path as the ApiServer tries them (`~`, `$VARS`; absolute; DC folder, checkout).
    fn candidates(&self, raw: &str) -> Vec<PathBuf> {
        let env = nerl_model::data_path::DataPathEnv::system();
        let expanded = nerl_model::data_path::expand(raw.trim(), &env);
        let p = PathBuf::from(&expanded);
        if p.is_absolute() {
            return vec![nerl_model::data_path::normalize(&p)];
        }
        self.bases()
            .iter()
            .map(|b| nerl_model::data_path::normalize(&b.join(&p)))
            .collect()
    }

    fn resolve_file(&self, what: &str, raw: &str) -> Result<PathBuf, String> {
        let c = self.candidates(raw);
        c.iter().find(|p| p.is_file()).cloned().ok_or_else(|| {
            format!(
                "{what}: {raw} not found on this computer (tried {})",
                c.iter()
                    .map(|p| p.display().to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        })
    }

    fn resolve_dir(&self, raw: &str) -> Option<PathBuf> {
        self.candidates(raw).into_iter().find(|p| p.is_dir())
    }

    fn add(&mut self, rel: String, source: &Path) -> Result<(), String> {
        let (sha, size) = match self.hashed.get(source) {
            Some(x) => x.clone(),
            None => {
                let x = hash_file(source)?;
                self.hashed.insert(source.to_path_buf(), x.clone());
                x
            }
        };
        if let Some(existing) = self.files.iter().find(|f| f.rel == rel) {
            if existing.sha256 == sha {
                return Ok(());
            }
            return Err(format!(
                "two different files would be staged as {rel} ({} and {}): give them different names",
                existing.source.display(),
                source.display()
            ));
        }
        self.files.push(StageFile {
            rel,
            sha256: sha,
            size,
            source: source.to_path_buf(),
        });
        Ok(())
    }

    /// Stage one model file into `dir`; returns its work-dir path.
    fn model_file(
        &mut self,
        key: &str,
        field: &str,
        raw: &str,
        dir: &str,
    ) -> Result<String, String> {
        let local = self.resolve_file(&format!("model {key}: {field}"), raw)?;
        let rel = format!("{dir}/{}", plain_name(&local)?);
        self.add(rel.clone(), &local)?;
        if local
            .extension()
            .is_some_and(|e| e.eq_ignore_ascii_case("onnx"))
        {
            for loc in onnx_external_data(&local)? {
                let sibling = local.parent().unwrap_or(Path::new(".")).join(&loc);
                if !sibling.is_file() {
                    return Err(format!(
                        "model {key}: the external data file '{loc}' of {} was not found next to it",
                        local.display()
                    ));
                }
                self.add(format!("{dir}/{loc}"), &sibling)?;
            }
        }
        Ok(rel)
    }

    fn rewrite_models(&mut self, dc: &mut Value) -> Result<(), String> {
        let Some(models) = dc.get_mut("model_sha").and_then(Value::as_object_mut) else {
            return Ok(());
        };
        for (key, payload) in models.iter_mut() {
            let Some(obj) = payload.as_object_mut() else {
                continue;
            };
            let infra = obj
                .get("infraType")
                .map(|v| match v {
                    Value::String(s) => s.to_ascii_lowercase(),
                    other => other.to_string(),
                })
                .unwrap_or_default();
            let dir = model_dir(key);
            let fields: &[&str] = match infra.as_str() {
                "torch" | "2" => &["pt_path"],
                "onnx" | "3" => &["onnx_path", "onnx_fp16_path"],
                _ => &[],
            };
            for field in fields {
                let raw = obj
                    .get(*field)
                    .and_then(Value::as_str)
                    .unwrap_or("")
                    .trim()
                    .to_string();
                if raw.is_empty() {
                    continue;
                }
                let rel = self.model_file(key, field, &raw, &dir)?;
                obj.insert((*field).to_string(), Value::String(rel));
            }
            if !matches!(infra.as_str(), "onnx" | "3") {
                continue;
            }
            match obj.get("onnx_training_artifacts").cloned() {
                Some(Value::Object(map)) => {
                    let mut out = serde_json::Map::new();
                    for (k, v) in map {
                        match v.as_str().map(str::trim).filter(|s| !s.is_empty()) {
                            Some(raw) => {
                                let rel = self.model_file(
                                    key,
                                    &format!("onnx_training_artifacts.{k}"),
                                    raw,
                                    &dir,
                                )?;
                                out.insert(k, Value::String(rel));
                            }
                            None => {
                                out.insert(k, v);
                            }
                        }
                    }
                    obj.insert("onnx_training_artifacts".into(), Value::Object(out));
                }
                Some(Value::String(raw)) if !raw.trim().is_empty() => {
                    let rel = if let Some(folder) = self.resolve_dir(&raw) {
                        let sub = format!("{dir}/{}", plain_name(&folder)?);
                        let mut names: Vec<PathBuf> = std::fs::read_dir(&folder)
                            .map_err(|e| format!("cannot read {}: {e}", folder.display()))?
                            .filter_map(Result::ok)
                            .filter(|e| e.file_type().is_ok_and(|t| t.is_file()))
                            .map(|e| e.path())
                            .filter(|p| {
                                !p.file_name()
                                    .is_some_and(|n| n.to_string_lossy().starts_with('.'))
                            })
                            .collect();
                        names.sort();
                        for f in names {
                            let rel = format!("{sub}/{}", plain_name(&f)?);
                            self.add(rel, &f)?;
                        }
                        sub
                    } else {
                        self.model_file(key, "onnx_training_artifacts", &raw, &dir)?
                    };
                    obj.insert("onnx_training_artifacts".into(), Value::String(rel));
                }
                _ => {}
            }
        }
        Ok(())
    }
}

fn read_json(path: &Path) -> Result<Value, String> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| format!("cannot read {}: {e}", path.display()))?;
    serde_json::from_str(&text).map_err(|e| format!("{} is invalid JSON: {e}", path.display()))
}

/// Build the bundle of a remote run (reads and hashes every file: call it from a background thread).
pub fn plan(input: &StageInput) -> Result<Bundle, String> {
    let mut dc = read_json(&input.configs[0])?;
    let conn = read_json(&input.configs[1])?;
    let mut exp = read_json(&input.configs[2])?;
    let mut p = Planner {
        input,
        files: Vec::new(),
        hashed: HashMap::new(),
    };
    p.rewrite_models(&mut dc)?;
    let mut notes = Vec::new();
    let mut csv_rel = String::new();
    let csv_field = exp
        .get("csvFilePath")
        .and_then(Value::as_str)
        .unwrap_or("")
        .to_string();
    match input.csv_location {
        CsvLocation::Local => match input.csv {
            Some(csv) if csv.is_file() => {
                let rel = format!("inputs/data/{}", plain_name(csv)?);
                p.add(rel.clone(), csv)?;
                if let Some(o) = exp.as_object_mut() {
                    o.insert("csvFilePath".into(), Value::String(rel.clone()));
                }
                csv_rel = rel;
            }
            Some(csv) => return Err(format!("the dataset {} was not found on this computer", csv.display())),
            None if !csv_field.trim().is_empty() => {
                return Err(format!(
                    "the dataset {csv_field} was not found on this computer (set the dataset location to \"on the main server host\" if it is there)"
                ))
            }
            None => {}
        },
        CsvLocation::Remote => {
            notes.push(format!(
                "dataset used on the main server host as written: {csv_field}"
            ));
        }
    }
    let pretty = |v: &Value| serde_json::to_string_pretty(v).unwrap_or_default();
    Ok(Bundle {
        files: p.files,
        texts: vec![
            (CONFIG_NAMES[0].into(), pretty(&dc)),
            (CONFIG_NAMES[1].into(), pretty(&conn)),
            (CONFIG_NAMES[2].into(), pretty(&exp)),
        ],
        csv_rel,
        notes,
    })
}

/// Keep what was sent in the local run folder: `<run>/remote/{dc,conn,exp}.json` and `bundle.json`
/// (the run's `configs/` stay as prepared).
pub fn write_local_copy(run_dir: &Path, bundle: &Bundle) -> Result<PathBuf, String> {
    let dir = run_dir.join("remote");
    std::fs::create_dir_all(&dir).map_err(|e| format!("cannot create {}: {e}", dir.display()))?;
    for (name, text) in &bundle.texts {
        crate::config::write_atomic(&dir.join(name), text)?;
    }
    let manifest = serde_json::to_string_pretty(&bundle.manifest()).unwrap_or_default();
    crate::config::write_atomic(&dir.join("bundle.json"), &manifest)?;
    Ok(dir)
}

/// The external-data file names an `.onnx` model refers to: the values of its
/// `location` entries (`StringStringEntryProto { key: "location", value }`).
/// The file is scanned in blocks, so large models are never loaded at once.
pub fn onnx_external_data(path: &Path) -> Result<Vec<String>, String> {
    const PATTERN: &[u8] = b"\x0a\x08location\x12";
    const BLOCK: usize = 4 << 20;
    const OVERLAP: usize = 4096 + PATTERN.len() + 8;
    let mut f =
        std::fs::File::open(path).map_err(|e| format!("cannot read {}: {e}", path.display()))?;
    let mut found: Vec<String> = Vec::new();
    let mut buf: Vec<u8> = Vec::new();
    let mut block = vec![0u8; BLOCK];
    let mut eof = false;
    while !eof {
        let n = f
            .read(&mut block)
            .map_err(|e| format!("cannot read {}: {e}", path.display()))?;
        eof = n == 0;
        buf.extend_from_slice(&block[..n]);
        let mut i = 0;
        // matches whose value lies in the overlap are handled with the next block
        let limit = if eof {
            buf.len()
        } else {
            buf.len().saturating_sub(OVERLAP)
        };
        while i + PATTERN.len() <= buf.len() && i < limit {
            if buf[i] == PATTERN[0] && buf[i..].starts_with(PATTERN) {
                let mut j = i + PATTERN.len();
                let (mut len, mut shift) = (0usize, 0u32);
                while j < buf.len() && shift < 35 {
                    let b = buf[j];
                    len |= ((b & 0x7f) as usize) << shift;
                    j += 1;
                    shift += 7;
                    if b & 0x80 == 0 {
                        break;
                    }
                }
                if len > 0 && len <= 4096 && j + len <= buf.len() {
                    let name = String::from_utf8_lossy(&buf[j..j + len]).into_owned();
                    if name.contains('/')
                        || name.contains('\\')
                        || name == "."
                        || name == ".."
                        || Path::new(&name).is_absolute()
                    {
                        return Err(format!(
                            "{} keeps weights in the external data file '{name}': it must be a file in the model's folder",
                            path.display()
                        ));
                    }
                    if !found.contains(&name) {
                        found.push(name);
                    }
                }
            }
            i += 1;
        }
        let keep_from = i.min(buf.len());
        buf.drain(..keep_from);
    }
    Ok(found)
}

/// Upload progress shared with the UI.
#[derive(Debug, Default)]
pub struct Progress {
    /// Bytes on the host so far (cached + uploaded).
    pub done: AtomicU64,
    pub total: AtomicU64,
    /// Bytes actually sent in this run.
    pub sent: AtomicU64,
}

impl Progress {
    pub fn fraction(&self) -> f32 {
        let t = self.total.load(Ordering::Relaxed);
        if t == 0 {
            1.0
        } else {
            (self.done.load(Ordering::Relaxed) as f64 / t as f64).min(1.0) as f32
        }
    }
}

/// What an upload did.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct UploadReport {
    pub files: usize,
    pub cached: usize,
    pub bytes_sent: u64,
}

fn cancelled() -> BridgeError {
    BridgeError {
        kind: "Cancelled".into(),
        message: "the upload was cancelled".into(),
        ..Default::default()
    }
}

/// Upload every file the host's cache lacks, `window` chunks of `chunk` bytes in flight.
pub fn upload(
    req: &Requester,
    bundle: &Bundle,
    chunk: usize,
    window: usize,
    progress: &Progress,
    cancel: &AtomicBool,
) -> Result<UploadReport, BridgeError> {
    let chunk = chunk.clamp(1024, 4 << 20);
    let window = window.clamp(1, 64);
    let unique = bundle.unique();
    let query = json!({"files": unique.iter().map(|f| json!({"sha256": f.sha256, "size": f.size})).collect::<Vec<_>>()});
    let answer = req.request("stage_query", query, REQUEST_TIMEOUT)?;
    let mut present: HashMap<String, (u64, bool)> = HashMap::new();
    for f in answer["files"].as_array().into_iter().flatten() {
        if let Some(sha) = f["sha256"].as_str() {
            present.insert(
                sha.to_string(),
                (
                    f["present_bytes"].as_u64().unwrap_or(0),
                    f["complete"].as_bool().unwrap_or(false),
                ),
            );
        }
    }
    let total: u64 = unique.iter().map(|f| f.size).sum();
    progress.total.store(total, Ordering::Relaxed);
    let mut done: u64 = unique
        .iter()
        .map(|f| {
            present
                .get(&f.sha256)
                .map(|(b, _)| (*b).min(f.size))
                .unwrap_or(0)
        })
        .sum();
    progress.done.store(done, Ordering::Relaxed);
    let mut report = UploadReport {
        files: unique.len(),
        ..Default::default()
    };
    for f in unique {
        let (start, complete) = present.get(&f.sha256).copied().unwrap_or((0, false));
        if complete {
            report.cached += 1;
            continue;
        }
        let mut offset = start.min(f.size);
        let mut attempts = 0;
        loop {
            match upload_file(
                req,
                f,
                offset,
                chunk,
                window,
                progress,
                cancel,
                &mut done,
                &mut report,
            ) {
                Ok(()) => break,
                Err(e) if e.kind == "OffsetMismatch" && attempts < 3 => {
                    attempts += 1;
                    let a = req.request(
                        "stage_query",
                        json!({"files": [{"sha256": f.sha256, "size": f.size}]}),
                        REQUEST_TIMEOUT,
                    )?;
                    let now = a["files"][0]["present_bytes"]
                        .as_u64()
                        .unwrap_or(0)
                        .min(f.size);
                    done = done.saturating_sub(offset.saturating_sub(now));
                    offset = now;
                }
                Err(e) => return Err(e),
            }
        }
    }
    Ok(report)
}

#[allow(clippy::too_many_arguments)]
fn upload_file(
    req: &Requester,
    f: &StageFile,
    mut offset: u64,
    chunk: usize,
    window: usize,
    progress: &Progress,
    cancel: &AtomicBool,
    done: &mut u64,
    report: &mut UploadReport,
) -> Result<(), BridgeError> {
    let io_err = |e: std::io::Error| BridgeError {
        kind: "StageError".into(),
        message: format!("cannot read {}: {e}", f.source.display()),
        hint: "The file must stay readable until the upload finished.".into(),
        ..Default::default()
    };
    let mut file = std::fs::File::open(&f.source).map_err(io_err)?;
    file.seek(SeekFrom::Start(offset)).map_err(io_err)?;
    let mut pending: VecDeque<(u64, Receiver<Reply>)> = VecDeque::new();
    let mut buf = vec![0u8; chunk];
    let mut finished_sending = false;
    while !finished_sending || !pending.is_empty() {
        if cancel.load(Ordering::Relaxed) {
            return Err(cancelled());
        }
        if !finished_sending && pending.len() < window {
            let mut n = 0;
            while n < buf.len() {
                let r = file.read(&mut buf[n..]).map_err(io_err)?;
                if r == 0 {
                    break;
                }
                n += r;
            }
            let last = offset + n as u64 >= f.size;
            let args = json!({
                "sha256": f.sha256, "offset": offset, "data": base64::encode(&buf[..n]),
                "last": last, "size": f.size,
            });
            let (_, rx) = req.submit("stage_put", args)?;
            pending.push_back((n as u64, rx));
            offset += n as u64;
            if last {
                finished_sending = true;
            } else if n == 0 {
                return Err(BridgeError {
                    kind: "StageError".into(),
                    message: format!(
                        "{} became shorter while it was uploaded",
                        f.source.display()
                    ),
                    hint: "Start the run again once the file is complete.".into(),
                    ..Default::default()
                });
            }
            continue;
        }
        let (bytes, rx) = pending.pop_front().expect("pending is not empty");
        Requester::wait(&rx, REQUEST_TIMEOUT)?;
        *done += bytes;
        report.bytes_sent += bytes;
        progress.done.store(*done, Ordering::Relaxed);
        progress.sent.fetch_add(bytes, Ordering::Relaxed);
    }
    Ok(())
}

/// Create the run's work directory on the host; returns its absolute path there.
pub fn create_workdir(
    req: &Requester,
    run_id: &str,
    bundle: &Bundle,
) -> Result<String, BridgeError> {
    let a = req.request(
        "workdir_create",
        json!({"run_id": run_id, "files": bundle.workdir_files()}),
        REQUEST_TIMEOUT,
    )?;
    a["workdir"]
        .as_str()
        .map(String::from)
        .ok_or_else(|| BridgeError {
            kind: "StageError".into(),
            message: "the host did not report the work directory".into(),
            ..Default::default()
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write(p: &Path, bytes: &[u8]) {
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, bytes).unwrap();
    }

    /// A minimal ONNX-like file with two external-data entries.
    fn onnx_with(locations: &[&str]) -> Vec<u8> {
        let mut v = b"\x08\x07junk-header".to_vec();
        for loc in locations {
            v.extend_from_slice(b"\x0a\x08location\x12");
            v.push(loc.len() as u8);
            v.extend_from_slice(loc.as_bytes());
            v.extend_from_slice(b"\x0a\x06offset\x12\x010");
        }
        v
    }

    #[test]
    fn finds_onnx_external_data_and_refuses_paths() {
        let dir = tempfile::tempdir().unwrap();
        let m = dir.path().join("m.onnx");
        write(&m, &onnx_with(&["m.onnx.data", "w2.bin", "m.onnx.data"]));
        assert_eq!(
            onnx_external_data(&m).unwrap(),
            vec!["m.onnx.data", "w2.bin"]
        );
        write(&m, &onnx_with(&["../etc/passwd"]));
        assert!(onnx_external_data(&m).is_err());
        write(&m, b"no external data here");
        assert!(onnx_external_data(&m).unwrap().is_empty());
        // an entry across the block boundary is found as well
        let mut big = vec![0u8; (4 << 20) - 5];
        big.extend_from_slice(&onnx_with(&["edge.data"]));
        write(&m, &big);
        assert_eq!(onnx_external_data(&m).unwrap(), vec!["edge.data"]);
    }

    fn dc_with(models: Value) -> Value {
        json!({"nerlnetSettings": {"frequency": "5", "batchSize": "10"}, "model_sha": models})
    }

    #[test]
    fn rewrites_every_model_field_form_and_the_dataset() {
        let user = tempfile::tempdir().unwrap();
        let repo = tempfile::tempdir().unwrap();
        let run = tempfile::tempdir().unwrap();
        // relative to the user's DC folder, relative to the checkout, absolute
        write(&user.path().join("models/net.pt"), b"torchscript");
        write(
            &repo.path().join("onnx/m.onnx"),
            &onnx_with(&["m.onnx.data"]),
        );
        write(&repo.path().join("onnx/m.onnx.data"), b"weights");
        let abs16 = user.path().join("fp16/m16.onnx");
        write(&abs16, b"fp16 model");
        write(&user.path().join("art/train.onnx"), b"t");
        write(&user.path().join("art/eval.onnx"), b"e");
        write(&user.path().join("art/.DS_Store"), b"x");
        write(&user.path().join("ckpt/checkpoint"), b"c");
        let csv = user.path().join("data/train set.csv");
        write(&csv, b"a,b\n1,2\n");
        let dc = dc_with(json!({
            "t1": {"infraType": "torch", "pt_path": "models/net.pt"},
            "o1": {"infraType": "onnx", "onnx_path": "onnx/m.onnx", "onnx_fp16_path": abs16.display().to_string(),
                   "onnx_training_artifacts": "art"},
            "o2": {"infraType": "3", "onnx_path": "onnx/m.onnx", "onnx_training_artifacts": {"checkpoint": "ckpt/checkpoint"}},
            "s1": {"infraType": "torch", "torch_model_spec": "x"},
            "x1": {"infraType": "opennn", "pt_path": "missing/never.pt"}
        }));
        let cfg = [
            run.path().join("dc.json"),
            run.path().join("conn.json"),
            run.path().join("exp.json"),
        ];
        std::fs::write(&cfg[0], dc.to_string()).unwrap();
        std::fs::write(&cfg[1], "{}").unwrap();
        std::fs::write(
            &cfg[2],
            json!({"csvFilePath": "data/train set.csv", "experimentName": "e"}).to_string(),
        )
        .unwrap();
        let input = StageInput {
            configs: &cfg,
            dc_source_dir: Some(user.path()),
            repo: repo.path(),
            csv: Some(&csv),
            csv_location: CsvLocation::Local,
        };
        let b = plan(&input).unwrap();
        let dc2: Value = serde_json::from_str(&b.texts[0].1).unwrap();
        let ms = &dc2["model_sha"];
        let (t, o1, o2) = (model_dir("t1"), model_dir("o1"), model_dir("o2"));
        assert_eq!(ms["t1"]["pt_path"], format!("{t}/net.pt"));
        assert_eq!(ms["o1"]["onnx_path"], format!("{o1}/m.onnx"));
        assert_eq!(ms["o1"]["onnx_fp16_path"], format!("{o1}/m16.onnx"));
        assert_eq!(ms["o1"]["onnx_training_artifacts"], format!("{o1}/art"));
        assert_eq!(
            ms["o2"]["onnx_training_artifacts"]["checkpoint"],
            format!("{o2}/checkpoint")
        );
        assert_eq!(ms["x1"]["pt_path"], "missing/never.pt"); // not a torch/onnx model: untouched
        let rels: Vec<&str> = b.files.iter().map(|f| f.rel.as_str()).collect();
        for want in [
            format!("{t}/net.pt"),
            format!("{o1}/m.onnx"),
            format!("{o1}/m.onnx.data"),
            format!("{o1}/m16.onnx"),
            format!("{o1}/art/train.onnx"),
            format!("{o1}/art/eval.onnx"),
            format!("{o2}/m.onnx"),
            format!("{o2}/m.onnx.data"),
            format!("{o2}/checkpoint"),
            "inputs/data/train set.csv".to_string(),
        ] {
            assert!(rels.contains(&want.as_str()), "{want} missing in {rels:?}");
        }
        assert!(!rels.iter().any(|r| r.contains(".DS_Store")));
        // the same model file in two models is uploaded once
        assert_eq!(b.unique().len(), b.files.len() - 2);
        let exp2: Value = serde_json::from_str(&b.texts[2].1).unwrap();
        assert_eq!(exp2["csvFilePath"], "inputs/data/train set.csv");
        assert_eq!(b.csv_rel, "inputs/data/train set.csv");
        let wf = b.workdir_files();
        assert_eq!(wf.as_array().unwrap().len(), 3 + b.files.len());
        let dir = write_local_copy(run.path(), &b).unwrap();
        assert!(dir.join("bundle.json").is_file() && dir.join("dc.json").is_file());
    }

    #[test]
    fn missing_models_and_datasets_are_explained() {
        let run = tempfile::tempdir().unwrap();
        let cfg = [
            run.path().join("dc.json"),
            run.path().join("conn.json"),
            run.path().join("exp.json"),
        ];
        std::fs::write(
            &cfg[0],
            dc_with(json!({"t": {"infraType": "torch", "pt_path": "nope.pt"}})).to_string(),
        )
        .unwrap();
        std::fs::write(&cfg[1], "{}").unwrap();
        std::fs::write(
            &cfg[2],
            json!({"csvFilePath": "/remote/only.csv"}).to_string(),
        )
        .unwrap();
        let input = StageInput {
            configs: &cfg,
            dc_source_dir: None,
            repo: run.path(),
            csv: None,
            csv_location: CsvLocation::Local,
        };
        let e = plan(&input).unwrap_err();
        assert!(e.contains("model t: pt_path: nope.pt not found"), "{e}");
        std::fs::write(&cfg[0], dc_with(json!({})).to_string()).unwrap();
        assert!(plan(&input).unwrap_err().contains("/remote/only.csv"));
        let remote = StageInput {
            csv_location: CsvLocation::Remote,
            ..input
        };
        let b = plan(&remote).unwrap();
        assert!(b.csv_rel.is_empty() && b.files.is_empty());
        let exp: Value = serde_json::from_str(&b.texts[2].1).unwrap();
        assert_eq!(exp["csvFilePath"], "/remote/only.csv");
    }
}
