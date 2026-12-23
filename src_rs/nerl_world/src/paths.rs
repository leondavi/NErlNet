//! Locating the Nerlnet checkout, Python interpreters and NerlWorld folders.
//!
//! The checkout and the virtualenv follow the per-user install contract of
//! [`nerl_model::install`] (`$NERLNET_HOME`, `$NERLNET_PATH`, the executable's
//! and the working directory's ancestors, then `~/.nerlnet/install.conf`).

use nerl_model::install;
use std::env;
use std::path::{Path, PathBuf};

/// Port of the Nerlnet initiator (`NERLNET_INIT_PORT` in nerl_tools.hrl).
pub const NERLNET_INIT_PORT: u16 = 8484;

/// True if `dir` looks like the root of a NErlNet checkout.
pub fn is_repo_root(dir: &Path) -> bool {
    install::is_nerlnet_root(dir)
}

/// Find the NErlNet checkout (see [`install::find_nerlnet_home`]).
pub fn find_repo_root() -> Option<PathBuf> {
    install::find_nerlnet_home()
}

/// A Python interpreter NerlWorld may use for the bridge.
#[derive(Clone, Debug, PartialEq)]
pub struct PythonCandidate {
    pub path: PathBuf,
    pub label: String,
}

/// Interpreters in order of preference: `$NERLNET_VENV_PATH`, the venv of
/// `install.conf`, `<prefix>/lib/nerlnet/venv`, the repo `.venv`,
/// `$NERLNET_PYTHON`, `python3` on PATH.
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
    let conf = install::read_install_conf();
    if let Some(v) = conf.as_ref().and_then(|c| c.venv_path()) {
        push(v.join("bin").join("python3"), "install venv (install.conf)");
    }
    let prefix = install::prefix_with(
        env::var_os("NERLNET_PREFIX")
            .filter(|v| !v.is_empty())
            .map(PathBuf::from),
        conf.as_ref(),
        Some(&home_dir()),
    );
    for (venv, label) in install::venv_candidates(&prefix, Some(repo))
        .into_iter()
        .zip(["Nerlnet install venv", "Nerlnet venv (.venv)"])
    {
        push(venv.join("bin").join("python3"), label);
    }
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
