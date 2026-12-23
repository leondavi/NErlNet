//! Locating the Nerlnet checkout, Python interpreters and NerlWorld folders.

use std::env;
use std::path::{Path, PathBuf};

/// Where the Nerlnet scripts and the Erlang runtime expect the checkout.
pub const SYSTEM_LINK: &str = "/usr/local/lib/nerlnet-lib/NErlNet";
/// Port of the Nerlnet initiator (`NERLNET_INIT_PORT` in nerl_tools.hrl).
pub const NERLNET_INIT_PORT: u16 = 8484;
/// Default venv created by `tests/set_env.sh`.
pub const TEST_VENV: &str = "/tmp/nerlnet/virtualenv";

/// True if `dir` looks like the root of a NErlNet checkout.
pub fn is_repo_root(dir: &Path) -> bool {
    dir.join("NerlnetRun.sh").is_file() && dir.join("src_py").join("apiServer").is_dir()
}

/// Find the NErlNet checkout: `$NERLNET_PATH`, the ancestors of the executable
/// and of the working directory, then the system link.
pub fn find_repo_root() -> Option<PathBuf> {
    let mut candidates: Vec<PathBuf> = Vec::new();
    if let Ok(p) = env::var("NERLNET_PATH") {
        candidates.push(PathBuf::from(p));
    }
    if let Ok(exe) = env::current_exe() {
        candidates.extend(exe.ancestors().map(Path::to_path_buf));
    }
    if let Ok(cwd) = env::current_dir() {
        candidates.extend(cwd.ancestors().map(Path::to_path_buf));
    }
    candidates.push(PathBuf::from(SYSTEM_LINK));
    candidates
        .into_iter()
        .find(|c| is_repo_root(c))
        .map(|c| c.canonicalize().unwrap_or(c))
}

/// A Python interpreter NerlWorld may use for the bridge.
#[derive(Clone, Debug, PartialEq)]
pub struct PythonCandidate {
    pub path: PathBuf,
    pub label: String,
}

/// Interpreters in order of preference: `$NERLNET_VENV_PATH`, the repo `.venv`
/// (NerlnetJupyterLaunch.sh), the test venv, `$NERLNET_PYTHON`, `python3` on PATH.
pub fn python_candidates(repo: &Path) -> Vec<PythonCandidate> {
    let mut out = Vec::new();
    let mut push = |path: PathBuf, label: &str| {
        if path.is_file() && !out.iter().any(|c: &PythonCandidate| c.path == path) {
            out.push(PythonCandidate {
                path,
                label: label.to_string(),
            });
        }
    };
    if let Ok(v) = env::var("NERLNET_VENV_PATH") {
        push(
            Path::new(&v).join("bin").join("python3"),
            "$NERLNET_VENV_PATH",
        );
    }
    push(
        repo.join(".venv").join("bin").join("python3"),
        "Nerlnet venv (.venv)",
    );
    push(
        Path::new(TEST_VENV).join("bin").join("python3"),
        "test venv (/tmp/nerlnet/virtualenv)",
    );
    if let Ok(p) = env::var("NERLNET_PYTHON") {
        push(PathBuf::from(p), "$NERLNET_PYTHON");
    }
    if let Some(p) = which("python3") {
        push(p, "system python3");
    }
    out
}

/// The interpreter used when the user has not picked one.
pub fn default_python(repo: &Path) -> PathBuf {
    python_candidates(repo)
        .into_iter()
        .next()
        .map(|c| c.path)
        .unwrap_or_else(|| PathBuf::from("python3"))
}

/// Path of the bridge script inside the checkout.
pub fn bridge_script(repo: &Path) -> PathBuf {
    repo.join("src_py")
        .join("nerlWorldBridge")
        .join("bridge.py")
}

/// Path of the environment-report helper inside the checkout.
pub fn env_check_script(repo: &Path) -> PathBuf {
    repo.join("src_py")
        .join("nerlWorldBridge")
        .join("env_check.py")
}

/// The NerlDesigner binary built by `cargo build --release`.
pub fn nerldesigner_binary(repo: &Path) -> PathBuf {
    repo.join("src_rs")
        .join("target")
        .join("release")
        .join("nerldesigner")
}

/// `~/.config/nerlworld` (or `$XDG_CONFIG_HOME/nerlworld`).
pub fn config_dir() -> PathBuf {
    if let Ok(x) = env::var("XDG_CONFIG_HOME") {
        if !x.is_empty() {
            return PathBuf::from(x).join("nerlworld");
        }
    }
    home_dir().join(".config").join("nerlworld")
}

pub fn home_dir() -> PathBuf {
    env::var("HOME")
        .map(PathBuf::from)
        .unwrap_or_else(|_| PathBuf::from("/tmp"))
}

/// Search `$PATH` for an executable.
pub fn which(cmd: &str) -> Option<PathBuf> {
    let path = env::var_os("PATH")?;
    env::split_paths(&path)
        .map(|d| d.join(cmd))
        .find(|p| p.is_file())
}

/// Shorten a path for display by replacing `$HOME` with `~`.
pub fn display(path: &Path) -> String {
    let home = home_dir();
    match path.strip_prefix(&home) {
        Ok(rest) if home.as_os_str().len() > 1 => format!("~/{}", rest.display()),
        _ => path.display().to_string(),
    }
}

/// Express `path` relative to `base` when it lives below it.
pub fn relative_to(path: &Path, base: &Path) -> PathBuf {
    path.strip_prefix(base)
        .map(Path::to_path_buf)
        .unwrap_or_else(|_| path.to_path_buf())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn display_uses_tilde() {
        let p = home_dir().join("x").join("y");
        assert_eq!(display(&p), "~/x/y");
    }

    #[test]
    fn repo_root_detection() {
        let tmp = tempfile::tempdir().unwrap();
        assert!(!is_repo_root(tmp.path()));
        std::fs::create_dir_all(tmp.path().join("src_py/apiServer")).unwrap();
        std::fs::write(tmp.path().join("NerlnetRun.sh"), "").unwrap();
        assert!(is_repo_root(tmp.path()));
    }
}
