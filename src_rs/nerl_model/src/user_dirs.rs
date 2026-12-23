//! Library folders: where users keep their dc / conn / exp / worker files.
//!
//! Shared contract with the Python API server (`src_py/apiServer/nerl_user_config.py`):
//! * settings file `~/.nerlnet/settings.json` (directory overridable with the
//!   `NERLNET_USER_DIR` environment variable), key `"json_dirs"`: ordered list
//!   of absolute directories; unknown keys are preserved on write;
//! * defaults when absent: `[<repo>/inputJsonsFiles, ~/.nerlnet/json]`, the
//!   latter created on first use; directories listed in the legacy
//!   `<repo>/config/jsonsDir.nerlconfig` (one per line, `#` comments) are
//!   appended when not already present;
//! * scanning is recursive for `dc_*.json`, `conn_*.json`, `exp_*.json` and
//!   `worker_*.json`, skipping hidden directories, `results/` and `target/`.

use crate::project::DocKind;
use serde_json::{Map, Value};
use std::io;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

pub const SETTINGS_FILE: &str = "settings.json";
pub const JSON_DIRS_KEY: &str = "json_dirs";

/// The per-user Nerlnet directory (`$NERLNET_USER_DIR` or `~/.nerlnet`).
pub fn user_dir() -> PathBuf {
    if let Some(d) = std::env::var_os("NERLNET_USER_DIR") {
        return PathBuf::from(d);
    }
    let home =
        std::env::var_os("HOME").or_else(|| std::env::var_os("USERPROFILE")).map(PathBuf::from).unwrap_or_else(|| PathBuf::from("."));
    home.join(".nerlnet")
}

/// `~/.nerlnet/json`, the default folder for new projects and exports.
pub fn default_json_dir_in(user_dir: &Path) -> PathBuf {
    user_dir.join("json")
}

pub fn default_json_dir() -> PathBuf {
    default_json_dir_in(&user_dir())
}

/// Create `~/.nerlnet/json` if needed and return it.
pub fn ensure_default_dir_in(user_dir: &Path) -> io::Result<PathBuf> {
    let d = default_json_dir_in(user_dir);
    std::fs::create_dir_all(&d)?;
    Ok(d)
}

pub fn ensure_default_dir() -> io::Result<PathBuf> {
    ensure_default_dir_in(&user_dir())
}

/// Directories listed in `<repo>/config/jsonsDir.nerlconfig`.
pub fn legacy_dirs(repo: &Path) -> Vec<PathBuf> {
    let Ok(text) = std::fs::read_to_string(repo.join("config/jsonsDir.nerlconfig")) else { return Vec::new() };
    text.lines()
        .map(|l| l.split('#').next().unwrap_or("").trim())
        .filter(|l| !l.is_empty())
        .map(|l| {
            let p = PathBuf::from(l);
            if p.is_absolute() {
                p
            } else {
                repo.join(p)
            }
        })
        .collect()
}

/// Default folder list for a user directory and repository.
pub fn defaults_in(user_dir: &Path, repo: Option<&Path>) -> Vec<PathBuf> {
    let mut v = Vec::new();
    if let Some(r) = repo {
        v.push(r.join("inputJsonsFiles"));
    }
    v.push(default_json_dir_in(user_dir));
    v
}

/// Library settings with unknown keys preserved.
#[derive(Clone, Debug, PartialEq, Default)]
pub struct UserSettings {
    pub json_dirs: Vec<PathBuf>,
    pub other: Map<String, Value>,
}

impl UserSettings {
    /// Load from `<user_dir>/settings.json` (defaults when absent), creating
    /// the default json folder and appending legacy directories.
    pub fn load_from(user_dir: &Path, repo: Option<&Path>) -> UserSettings {
        let mut s = UserSettings::default();
        if let Ok(text) = std::fs::read_to_string(user_dir.join(SETTINGS_FILE)) {
            if let Ok(Value::Object(mut m)) = serde_json::from_str::<Value>(&text) {
                if let Some(Value::Array(a)) = m.remove(JSON_DIRS_KEY) {
                    s.json_dirs = a.iter().filter_map(Value::as_str).map(PathBuf::from).collect();
                }
                s.other = m;
            }
        }
        if s.json_dirs.is_empty() {
            s.json_dirs = defaults_in(user_dir, repo);
        }
        if let Some(r) = repo {
            for d in legacy_dirs(r) {
                if !s.json_dirs.contains(&d) {
                    s.json_dirs.push(d);
                }
            }
        }
        let _ = ensure_default_dir_in(user_dir);
        s
    }

    pub fn load(repo: Option<&Path>) -> UserSettings {
        Self::load_from(&user_dir(), repo)
    }

    /// Write `<user_dir>/settings.json` keeping unknown keys.
    pub fn save_to(&self, user_dir: &Path) -> io::Result<()> {
        std::fs::create_dir_all(user_dir)?;
        let mut m = self.other.clone();
        m.insert(JSON_DIRS_KEY.into(), Value::Array(self.json_dirs.iter().map(|d| Value::String(d.display().to_string())).collect()));
        let text = serde_json::to_string_pretty(&Value::Object(m)).map_err(io::Error::other)?;
        std::fs::write(user_dir.join(SETTINGS_FILE), text)
    }

    pub fn save(&self) -> io::Result<()> {
        self.save_to(&user_dir())
    }
}

/// How a library folder relates to the defaults.
pub fn badge(dir: &Path, user_dir: &Path, repo: Option<&Path>) -> Option<&'static str> {
    if repo.is_some_and(|r| dir == r.join("inputJsonsFiles")) {
        Some("Repo")
    } else if dir == default_json_dir_in(user_dir) {
        Some("Home")
    } else {
        None
    }
}

/// A Nerlnet JSON file found in a library folder.
#[derive(Clone, Debug, PartialEq)]
pub struct LibraryFile {
    pub path: PathBuf,
    pub kind: DocKind,
    /// The library folder it was found under.
    pub folder: PathBuf,
    pub modified: Option<SystemTime>,
}

impl LibraryFile {
    pub fn name(&self) -> String {
        self.path.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default()
    }
}

fn kind_of(name: &str) -> Option<DocKind> {
    if !name.ends_with(".json") {
        return None;
    }
    [DocKind::Dc, DocKind::Conn, DocKind::Exp, DocKind::Worker].into_iter().find(|k| name.starts_with(k.prefix()))
}

/// Recursively list library files under `dirs` (de-duplicated, sorted by kind then name).
pub fn scan(dirs: &[PathBuf]) -> Vec<LibraryFile> {
    fn walk(dir: &Path, folder: &Path, out: &mut Vec<LibraryFile>, depth: usize) {
        if depth > 12 {
            return;
        }
        let Ok(rd) = std::fs::read_dir(dir) else { return };
        for e in rd.flatten() {
            let p = e.path();
            let name = e.file_name().to_string_lossy().to_string();
            if p.is_dir() {
                if name.starts_with('.') || name == "results" || name == "target" {
                    continue;
                }
                walk(&p, folder, out, depth + 1);
            } else if let Some(kind) = kind_of(&name) {
                out.push(LibraryFile {
                    modified: e.metadata().ok().and_then(|m| m.modified().ok()),
                    path: p,
                    kind,
                    folder: folder.to_path_buf(),
                });
            }
        }
    }
    let mut out = Vec::new();
    for d in dirs {
        walk(d, d, &mut out, 0);
    }
    let mut seen = std::collections::HashSet::new();
    out.retain(|f| seen.insert(f.path.clone()));
    out.sort_by_key(|f| (f.kind as u8, f.name()));
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tmp(tag: &str) -> PathBuf {
        let d = std::env::temp_dir().join(format!("nerl_user_dirs_{tag}_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&d);
        std::fs::create_dir_all(&d).unwrap();
        d
    }

    #[test]
    fn defaults_legacy_and_unknown_keys() {
        let user = tmp("user");
        let repo = tmp("repo");
        std::fs::create_dir_all(repo.join("config")).unwrap();
        std::fs::write(repo.join("config/jsonsDir.nerlconfig"), "# comment\n/abs/legacy\nrel/legacy\n").unwrap();
        let s = UserSettings::load_from(&user, Some(&repo));
        assert_eq!(s.json_dirs[0], repo.join("inputJsonsFiles"));
        assert_eq!(s.json_dirs[1], user.join("json"));
        assert!(s.json_dirs.contains(&PathBuf::from("/abs/legacy")));
        assert!(s.json_dirs.contains(&repo.join("rel/legacy")));
        assert!(user.join("json").is_dir(), "default folder is created");
        // unknown keys survive a save
        std::fs::write(user.join(SETTINGS_FILE), r#"{"theme": "dark", "json_dirs": ["/x"]}"#).unwrap();
        let mut s = UserSettings::load_from(&user, None);
        assert_eq!(s.json_dirs, vec![PathBuf::from("/x")]);
        s.json_dirs.push(PathBuf::from("/y"));
        s.save_to(&user).unwrap();
        let v: Value = serde_json::from_str(&std::fs::read_to_string(user.join(SETTINGS_FILE)).unwrap()).unwrap();
        assert_eq!(v["theme"], "dark");
        assert_eq!(v["json_dirs"][1], "/y");
        assert_eq!(badge(&user.join("json"), &user, None), Some("Home"));
        let _ = std::fs::remove_dir_all(&user);
        let _ = std::fs::remove_dir_all(&repo);
    }

    #[test]
    fn scan_finds_kinds_and_skips_noise() {
        let d = tmp("scan");
        for f in [
            "dc_a.json",
            "sub/conn_a.json",
            "sub/deeper/exp_a.json",
            "worker_w.json",
            "notes.json",
            ".hidden/dc_h.json",
            "results/dc_r.json",
            "target/dc_t.json",
        ] {
            let p = d.join(f);
            std::fs::create_dir_all(p.parent().unwrap()).unwrap();
            std::fs::write(p, "{}").unwrap();
        }
        let files = scan(&[d.clone(), d.clone()]);
        let names: Vec<String> = files.iter().map(LibraryFile::name).collect();
        assert_eq!(names, vec!["dc_a.json", "conn_a.json", "exp_a.json", "worker_w.json"]);
        let _ = std::fs::remove_dir_all(&d);
    }
}
