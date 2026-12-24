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

/// The bridge interpreter at start-up: an explicit `--python` wins over
/// everything (the user's interpreter picked in Settings, `$NERLNET_VENV_PATH`
/// and the detected venvs); then the saved pick; then [`default_python`].
/// Saved picks that no longer exist are skipped.
pub fn startup_python(explicit: Option<&Path>, saved: Option<&Path>, repo: &Path) -> PathBuf {
    explicit
        .filter(|p| p.is_file())
        .or_else(|| saved.filter(|p| p.is_file()))
        .map(Path::to_path_buf)
        .unwrap_or_else(|| default_python(repo))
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
/// Works whether `$HOME` or `path` went through a symlink (`/tmp` and
/// `/private/tmp` on macOS), so a canonicalized path still reads `~/…`.
pub fn display(path: &Path) -> String {
    display_with_home(path, &home_dir())
}

fn display_with_home(path: &Path, home: &Path) -> String {
    if home.as_os_str().len() <= 1 {
        return path.display().to_string();
    }
    let homes = [Some(home.to_path_buf()), home.canonicalize().ok()];
    let paths = [Some(path.to_path_buf()), path.canonicalize().ok()];
    for h in homes.iter().flatten() {
        for p in paths.iter().flatten() {
            if let Ok(rest) = p.strip_prefix(h) {
                return if rest.as_os_str().is_empty() {
                    "~".to_string()
                } else {
                    format!("~/{}", rest.display())
                };
            }
        }
    }
    path.display().to_string()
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

    /// A home reached through a symlink (macOS `/tmp` -> `/private/tmp`) and a
    /// canonicalized path below it still read `~/…` (Doctor and the Prepare
    /// card showed `/private/tmp/…` while the footer showed `~/…`).
    #[cfg(unix)]
    #[test]
    fn display_sees_through_symlinked_home() {
        let base = std::env::temp_dir().join(format!("nw_disp_{}", std::process::id()));
        let real = base.join("real_home");
        std::fs::create_dir_all(real.join("ws")).unwrap();
        let link = base.join("link_home");
        let _ = std::fs::remove_file(&link);
        std::os::unix::fs::symlink(&real, &link).unwrap();
        let canonical_ws = real.join("ws").canonicalize().unwrap();
        assert_eq!(display_with_home(&canonical_ws, &link), "~/ws");
        assert_eq!(display_with_home(&link.join("ws"), &real), "~/ws");
        assert_eq!(display_with_home(&link, &link), "~");
        assert_eq!(display_with_home(Path::new("/opt/x"), &link), "/opt/x");
        let _ = std::fs::remove_dir_all(&base);
    }

    /// `NerlWorld.sh --python` must win over a detected venv and the saved pick.
    #[test]
    fn explicit_python_wins_over_detection() {
        let tmp = tempfile::tempdir().unwrap();
        let repo = tmp.path().join("repo");
        let touch = |p: &Path| {
            std::fs::create_dir_all(p.parent().unwrap()).unwrap();
            std::fs::write(p, "").unwrap();
        };
        let venv_py = repo.join(".venv/bin/python3");
        let saved = tmp.path().join("saved/bin/python3");
        let explicit = tmp.path().join("mine/bin/python3");
        for p in [&venv_py, &saved, &explicit] {
            touch(p);
        }
        // the repo venv is a detected candidate…
        assert!(python_candidates(&repo).iter().any(|c| c.path == venv_py));
        // …but the explicit interpreter wins, over the saved pick too
        assert_eq!(
            startup_python(Some(&explicit), Some(&saved), &repo),
            explicit
        );
        assert_eq!(startup_python(Some(&explicit), None, &repo), explicit);
        // then the saved pick, then detection
        assert_eq!(startup_python(None, Some(&saved), &repo), saved);
        let missing = tmp.path().join("gone/python3");
        assert_eq!(startup_python(Some(&missing), Some(&saved), &repo), saved);
        assert_eq!(
            startup_python(None, Some(&missing), &repo),
            default_python(&repo)
        );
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
