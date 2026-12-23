//! Dataset paths of experiment files (`csvFilePath`), resolved like
//! `nerl_paths.resolve_data_path` in `src_py/apiServer/nerl_paths.py`:
//!
//! * `$NERLNET_DATA_DIR` / `${NERLNET_DATA_DIR}` expand to the data directory
//!   ([`crate::install::data_dir`]) even when the variable is not set;
//! * `~` / `~/…` and `$VAR` / `${VAR}` are expanded (unset variables stay as
//!   written, like `os.path.expandvars`);
//! * an absolute path is used as is (normalised);
//! * a relative path is tried against each base folder in order — the
//!   experiment file's folder, then the workspace / project root, then the
//!   working directory — and the first one that exists wins (the first base
//!   is reported when none exists);
//! * the legacy `/tmp/nerlnet/data/<rest>` maps to `<data dir>/<rest>`,
//!   unless only the old file exists (then it is used).
//!
//! The tools only read the path (scans, checks, previews); nothing is created.

use std::path::{Component, Path, PathBuf};

pub const DATA_DIR_ENV: &str = "NERLNET_DATA_DIR";
pub const LEGACY_DATA_PREFIX: &str = "/tmp/nerlnet/data";

/// Inputs of the resolver (explicit for tests).
pub struct DataPathEnv<'a> {
    /// Environment lookup.
    pub var: &'a dyn Fn(&str) -> Option<String>,
    pub home: Option<PathBuf>,
    pub data_dir: PathBuf,
}

impl DataPathEnv<'static> {
    /// The process environment.
    pub fn system() -> DataPathEnv<'static> {
        static VAR: fn(&str) -> Option<String> = |k| std::env::var(k).ok();
        DataPathEnv { var: &VAR, home: crate::install::user_home(), data_dir: crate::install::data_dir() }
    }
}

/// Lexical normalisation (`os.path.normpath`): drops `.`, folds `..`.
pub fn normalize(p: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for c in p.components() {
        match c {
            Component::CurDir => {}
            Component::ParentDir => {
                if !out.pop() && !p.is_absolute() {
                    out.push("..");
                }
            }
            other => out.push(other.as_os_str()),
        }
    }
    if out.as_os_str().is_empty() {
        PathBuf::from(".")
    } else {
        out
    }
}

/// `os.path.expandvars`: `$NAME` and `${NAME}` (NAME = `[A-Za-z0-9_]+`);
/// unknown variables are left unchanged.
fn expand_vars(s: &str, var: &dyn Fn(&str) -> Option<String>) -> String {
    let is_name = |c: char| c.is_ascii_alphanumeric() || c == '_';
    let mut out = String::new();
    let mut rest = s;
    while let Some(i) = rest.find('$') {
        out.push_str(&rest[..i]);
        let after = &rest[i + 1..];
        let (name, consumed) = if let Some(body) = after.strip_prefix('{') {
            match body.find('}') {
                Some(j) if j > 0 => (&body[..j], j + 2),
                _ => ("", 0),
            }
        } else {
            let n = after.find(|c: char| !is_name(c)).unwrap_or(after.len());
            (&after[..n], n)
        };
        match (consumed, var(name)) {
            (c, Some(v)) if c > 0 && !name.is_empty() => {
                out.push_str(&v);
                rest = &after[consumed..];
            }
            _ => {
                out.push('$');
                rest = after;
            }
        }
    }
    out.push_str(rest);
    out
}

/// `~`, `$NERLNET_DATA_DIR` and `$VARS` expanded (no file-system access).
pub fn expand(raw: &str, env: &DataPathEnv) -> String {
    let mut s = raw.trim().to_string();
    if (env.var)(DATA_DIR_ENV).is_none() {
        let dir = env.data_dir.display().to_string();
        for token in [format!("${{{DATA_DIR_ENV}}}"), format!("${DATA_DIR_ENV}")] {
            s = s.replace(&token, &dir);
        }
    }
    if let Some(home) = &env.home {
        if s == "~" {
            s = home.display().to_string();
        } else if let Some(rest) = s.strip_prefix("~/") {
            s = home.join(rest).display().to_string();
        }
    }
    expand_vars(&s, env.var)
}

/// Map the legacy shared data folder to the data directory.
fn map_legacy(p: PathBuf, env: &DataPathEnv) -> PathBuf {
    let Ok(rest) = p.strip_prefix(LEGACY_DATA_PREFIX) else { return p };
    let mapped = normalize(&env.data_dir.join(rest));
    // the old file is used only when it alone exists (a regular file, not a link)
    let old_is_file = std::fs::symlink_metadata(&p).is_ok_and(|m| m.is_file());
    if !mapped.exists() && old_is_file {
        p
    } else {
        mapped
    }
}

/// Resolve `raw` against `bases` (in order). `None` for an empty path.
pub fn resolve_with(raw: &str, bases: &[PathBuf], env: &DataPathEnv) -> Option<PathBuf> {
    let expanded = expand(raw, env);
    if expanded.is_empty() {
        return None;
    }
    let p = PathBuf::from(&expanded);
    if p.is_absolute() {
        return Some(map_legacy(normalize(&p), env));
    }
    let candidates: Vec<PathBuf> = bases.iter().map(|b| map_legacy(normalize(&b.join(&p)), env)).collect();
    candidates.iter().find(|c| c.exists()).or(candidates.first()).cloned().or_else(|| Some(normalize(&p)))
}

/// Base folders for a dataset path: the experiment file's folder, the
/// workspace / project root, then the working directory (duplicates dropped).
pub fn csv_bases(exp_dir: Option<&Path>, workspace: Option<&Path>) -> Vec<PathBuf> {
    let mut v: Vec<PathBuf> = Vec::new();
    for b in [exp_dir.map(Path::to_path_buf), workspace.map(Path::to_path_buf), std::env::current_dir().ok()].into_iter().flatten() {
        if !b.as_os_str().is_empty() && !v.contains(&b) {
            v.push(b);
        }
    }
    v
}

/// The local file an experiment's `csvFilePath` names (see the module docs).
/// `exp_dir` is the folder of the experiment file, `workspace` the project /
/// workspace root.
pub fn resolve_csv(raw: &str, exp_dir: Option<&Path>, workspace: Option<&Path>) -> Option<PathBuf> {
    resolve_with(raw, &csv_bases(exp_dir, workspace), &DataPathEnv::system())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashMap;

    struct TempDir(PathBuf);

    impl TempDir {
        fn new(tag: &str) -> TempDir {
            use std::sync::atomic::{AtomicUsize, Ordering};
            static N: AtomicUsize = AtomicUsize::new(0);
            let p = std::env::temp_dir().join(format!("nerl_data_{tag}_{}_{}", std::process::id(), N.fetch_add(1, Ordering::SeqCst)));
            let _ = std::fs::remove_dir_all(&p);
            std::fs::create_dir_all(&p).unwrap();
            TempDir(p.canonicalize().unwrap())
        }
    }

    impl Drop for TempDir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    fn touch(p: &Path) {
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, "1,2\n").unwrap();
    }

    #[test]
    fn expansion_matches_nerl_paths() {
        let vars: HashMap<&str, &str> = [("DATA", "/srv/data"), ("X", "x")].into_iter().collect();
        let var = |k: &str| vars.get(k).map(|v| v.to_string());
        let env = DataPathEnv { var: &var, home: Some("/home/u".into()), data_dir: "/cache/nerlnet/data".into() };
        assert_eq!(expand("  ~/d/a.csv ", &env), "/home/u/d/a.csv");
        assert_eq!(expand("~", &env), "/home/u");
        assert_eq!(expand("~other/a.csv", &env), "~other/a.csv");
        assert_eq!(expand("$DATA/a.csv", &env), "/srv/data/a.csv");
        assert_eq!(expand("${DATA}/${X}_$X.csv", &env), "/srv/data/x_x.csv");
        assert_eq!(expand("$UNSET/a.csv", &env), "$UNSET/a.csv");
        assert_eq!(expand("cost$/a${}.csv", &env), "cost$/a${}.csv");
        // $NERLNET_DATA_DIR always means the data directory
        assert_eq!(expand("$NERLNET_DATA_DIR/m.csv", &env), "/cache/nerlnet/data/m.csv");
        assert_eq!(expand("${NERLNET_DATA_DIR}/m.csv", &env), "/cache/nerlnet/data/m.csv");
        let set = |k: &str| (k == DATA_DIR_ENV).then(|| "/mine".to_string());
        let env2 = DataPathEnv { var: &set, home: None, data_dir: "/cache/nerlnet/data".into() };
        assert_eq!(expand("$NERLNET_DATA_DIR/m.csv", &env2), "/mine/m.csv");
        assert_eq!(normalize(Path::new("/a/./b/../c.csv")), PathBuf::from("/a/c.csv"));
        assert_eq!(normalize(Path::new("../x/./y")), PathBuf::from("../x/y"));
    }

    #[test]
    fn relative_paths_follow_the_experiment_then_the_workspace() {
        let t = TempDir::new("rel");
        let exp_dir = t.0.join("ws/experiments");
        let ws = t.0.join("ws");
        std::fs::create_dir_all(&exp_dir).unwrap();
        let none = |_: &str| None;
        let env = DataPathEnv { var: &none, home: None, data_dir: t.0.join("data") };
        let bases = vec![exp_dir.clone(), ws.clone(), t.0.join("elsewhere")];
        // nothing exists: the experiment folder is reported
        assert_eq!(resolve_with("data/a.csv", &bases, &env), Some(exp_dir.join("data/a.csv")));
        // only below the workspace root
        touch(&ws.join("data/a.csv"));
        assert_eq!(resolve_with("data/a.csv", &bases, &env), Some(ws.join("data/a.csv")));
        // next to the experiment file wins
        touch(&exp_dir.join("data/a.csv"));
        assert_eq!(resolve_with("./data/../data/a.csv", &bases, &env), Some(exp_dir.join("data/a.csv")));
        // absolute paths are kept, empty is none
        assert_eq!(resolve_with("/abs/b.csv", &bases, &env), Some(PathBuf::from("/abs/b.csv")));
        assert_eq!(resolve_with("   ", &bases, &env), None);
        assert_eq!(resolve_with("x.csv", &[], &env), Some(PathBuf::from("x.csv")));
    }

    #[test]
    fn legacy_prefix_maps_to_the_data_dir() {
        let t = TempDir::new("legacy");
        let none = |_: &str| None;
        let env = DataPathEnv { var: &none, home: None, data_dir: t.0.join("data") };
        assert_eq!(resolve_with("/tmp/nerlnet/data/NerlnetData-master/s.csv", &[], &env), Some(t.0.join("data/NerlnetData-master/s.csv")));
        assert_eq!(resolve_with("/tmp/nerlnet/database.csv", &[], &env), Some(PathBuf::from("/tmp/nerlnet/database.csv")));
    }

    /// The real resolver uses the experiment folder even when the process
    /// runs from another working directory.
    #[test]
    fn resolve_csv_ignores_an_unrelated_cwd() {
        let t = TempDir::new("cwd");
        let exp_dir = t.0.join("examples/local_single_machine");
        touch(&exp_dir.join("data/train.csv"));
        // the test process' cwd is the crate folder, which has no data/train.csv
        assert!(!Path::new("data/train.csv").exists());
        assert_eq!(resolve_csv("data/train.csv", Some(&exp_dir), None), Some(exp_dir.join("data/train.csv")));
        assert_eq!(resolve_csv("data/train.csv", None, Some(&exp_dir)), Some(exp_dir.join("data/train.csv")));
        let bases = csv_bases(Some(&exp_dir), Some(&exp_dir));
        assert_eq!(bases[0], exp_dir);
        assert_eq!(bases.len(), 2, "duplicates dropped, cwd last");
    }
}
