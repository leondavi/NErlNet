//! Where Nerlnet is installed: the per-user, sudo-free install contract.
//!
//! * `install.conf` lives in `$NERLNET_USER_DIR` (default `~/.nerlnet`). It is
//!   a plain `KEY=value` file (`#` comments, optional `export ` and quotes);
//!   it is parsed, never executed. A leading `~/`, `$HOME/` or `${HOME}/` is
//!   expanded.
//! * [`find_nerlnet_home`]: `$NERLNET_HOME`, then `$NERLNET_PATH` (each only
//!   when it is a Nerlnet root), the ancestors of the running executable,
//!   the ancestors of the working directory, then `NERLNET_HOME` of
//!   `install.conf`.
//! * [`venv_path`]: `$NERLNET_VENV_PATH`, `install.conf`, then the first
//!   existing of `<prefix>/lib/nerlnet/venv` and `<home>/.venv`.
//! * [`prefix`]: `$NERLNET_PREFIX`, `install.conf`, then `~/.local`.
//! * [`runtime_dir`]: `$NERLNET_RUNTIME_DIR`, else
//!   `~/Library/Caches/nerlnet/run` on macOS and
//!   `${XDG_CACHE_HOME:-~/.cache}/nerlnet/run` elsewhere.
//!
//! Every resolver has a `*_with` form taking its inputs explicitly (tests).

use indexmap::IndexMap;
use std::path::{Path, PathBuf};

/// Keys of `install.conf` known to the tools.
pub const INSTALL_CONF_KEYS: &[&str] = &[
    "NERLNET_INSTALL_SCHEMA",
    "NERLNET_VERSION",
    "NERLNET_INSTALL_MODE",
    "NERLNET_HOME",
    "NERLNET_PREFIX",
    "NERLNET_INFRA",
    "NERLNET_VENV_PATH",
    "NERLNET_TORCH_ROOT",
    "NERLNET_ONNX_ROOT",
];

/// Parsed `install.conf` (every key kept, known or not, in file order).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct InstallConf {
    pub values: IndexMap<String, String>,
}

impl InstallConf {
    /// A non-empty value.
    pub fn get(&self, key: &str) -> Option<&str> {
        self.values.get(key).map(String::as_str).filter(|v| !v.is_empty())
    }

    pub fn schema(&self) -> Option<&str> {
        self.get("NERLNET_INSTALL_SCHEMA")
    }
    pub fn version(&self) -> Option<&str> {
        self.get("NERLNET_VERSION")
    }
    pub fn mode(&self) -> Option<&str> {
        self.get("NERLNET_INSTALL_MODE")
    }
    pub fn home(&self) -> Option<PathBuf> {
        self.get("NERLNET_HOME").map(PathBuf::from)
    }
    pub fn prefix(&self) -> Option<PathBuf> {
        self.get("NERLNET_PREFIX").map(PathBuf::from)
    }
    pub fn infra(&self) -> Option<&str> {
        self.get("NERLNET_INFRA")
    }
    pub fn venv_path(&self) -> Option<PathBuf> {
        self.get("NERLNET_VENV_PATH").map(PathBuf::from)
    }
    pub fn torch_root(&self) -> Option<PathBuf> {
        self.get("NERLNET_TORCH_ROOT").map(PathBuf::from)
    }
    pub fn onnx_root(&self) -> Option<PathBuf> {
        self.get("NERLNET_ONNX_ROOT").map(PathBuf::from)
    }
}

fn unquote(v: &str) -> &str {
    let b = v.as_bytes();
    if b.len() >= 2 && (b[0] == b'"' || b[0] == b'\'') && b[b.len() - 1] == b[0] {
        &v[1..v.len() - 1]
    } else {
        v
    }
}

fn expand_home(v: &str, home: Option<&Path>) -> String {
    let Some(home) = home else { return v.to_string() };
    for prefix in ["~/", "$HOME/", "${HOME}/"] {
        if let Some(rest) = v.strip_prefix(prefix) {
            return home.join(rest).display().to_string();
        }
    }
    if matches!(v, "~" | "$HOME" | "${HOME}") {
        return home.display().to_string();
    }
    v.to_string()
}

/// Parse `install.conf` text; `home` expands `~` / `$HOME`.
pub fn parse_install_conf(text: &str, home: Option<&Path>) -> InstallConf {
    let mut conf = InstallConf::default();
    for line in text.lines() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let line = line.strip_prefix("export ").map(str::trim_start).unwrap_or(line);
        let Some((k, v)) = line.split_once('=') else { continue };
        let k = k.trim();
        if k.is_empty() || !k.chars().all(|c| c.is_ascii_alphanumeric() || c == '_') {
            continue;
        }
        let mut v = v.trim();
        // a trailing comment after an unquoted value
        if !v.starts_with(['"', '\'']) {
            if let Some(i) = v.find(" #") {
                v = v[..i].trim_end();
            }
        }
        conf.values.insert(k.to_string(), expand_home(unquote(v), home));
    }
    conf
}

fn env_path(key: &str) -> Option<PathBuf> {
    std::env::var_os(key).filter(|v| !v.is_empty()).map(PathBuf::from)
}

/// The user's home directory (`$HOME`).
pub fn user_home() -> Option<PathBuf> {
    env_path("HOME")
}

/// `$NERLNET_USER_DIR` or `~/.nerlnet`.
pub fn user_dir() -> Option<PathBuf> {
    env_path("NERLNET_USER_DIR").or_else(|| user_home().map(|h| h.join(".nerlnet")))
}

/// Path of `install.conf` (it may not exist).
pub fn install_conf_path() -> Option<PathBuf> {
    user_dir().map(|d| d.join("install.conf"))
}

/// Read and parse `install.conf`; `None` when there is none.
pub fn read_install_conf() -> Option<InstallConf> {
    let text = std::fs::read_to_string(install_conf_path()?).ok()?;
    Some(parse_install_conf(&text, user_home().as_deref()))
}

/// Whether `dir` is the root of a Nerlnet tree (checkout or installed copy).
pub fn is_nerlnet_root(dir: &Path) -> bool {
    dir.join("NerlnetRun.sh").is_file() && dir.join("src_py").join("apiServer").is_dir()
}

/// Inputs of [`find_nerlnet_home_with`].
#[derive(Clone, Debug, Default)]
pub struct HomeInputs {
    pub nerlnet_home: Option<PathBuf>,
    pub nerlnet_path: Option<PathBuf>,
    pub exe: Option<PathBuf>,
    pub cwd: Option<PathBuf>,
    pub conf: Option<InstallConf>,
}

/// Testable form of [`find_nerlnet_home`].
pub fn find_nerlnet_home_with(i: &HomeInputs) -> Option<PathBuf> {
    let explicit = [&i.nerlnet_home, &i.nerlnet_path].into_iter().flatten().find(|p| is_nerlnet_root(p)).cloned();
    let walked =
        || [&i.exe, &i.cwd].into_iter().flatten().find_map(|start| start.ancestors().find(|d| is_nerlnet_root(d)).map(Path::to_path_buf));
    let from_conf = || i.conf.as_ref().and_then(InstallConf::home).filter(|p| is_nerlnet_root(p));
    explicit.or_else(walked).or_else(from_conf).map(|p| p.canonicalize().unwrap_or(p))
}

/// The Nerlnet root of this machine (see the module docs for the order).
pub fn find_nerlnet_home() -> Option<PathBuf> {
    find_nerlnet_home_with(&HomeInputs {
        nerlnet_home: env_path("NERLNET_HOME"),
        nerlnet_path: env_path("NERLNET_PATH"),
        exe: std::env::current_exe().ok(),
        cwd: std::env::current_dir().ok(),
        conf: read_install_conf(),
    })
}

/// Testable form of [`prefix`].
pub fn prefix_with(env_prefix: Option<PathBuf>, conf: Option<&InstallConf>, home: Option<&Path>) -> PathBuf {
    env_prefix
        .or_else(|| conf.and_then(InstallConf::prefix))
        .unwrap_or_else(|| home.map(|h| h.join(".local")).unwrap_or_else(|| PathBuf::from(".local")))
}

/// The install prefix (`bin/nerlnet`, `lib/nerlnet/…`).
pub fn prefix() -> PathBuf {
    prefix_with(env_path("NERLNET_PREFIX"), read_install_conf().as_ref(), user_home().as_deref())
}

/// Virtualenv candidates after the explicit settings: `<prefix>/lib/nerlnet/venv`
/// and `<home>/.venv`.
pub fn venv_candidates(prefix: &Path, nerlnet_home: Option<&Path>) -> Vec<PathBuf> {
    let mut v = vec![prefix.join("lib").join("nerlnet").join("venv")];
    if let Some(h) = nerlnet_home {
        v.push(h.join(".venv"));
    }
    v
}

/// Testable form of [`venv_path`].
pub fn venv_path_with(
    env_venv: Option<PathBuf>,
    conf: Option<&InstallConf>,
    prefix: &Path,
    nerlnet_home: Option<&Path>,
) -> Option<PathBuf> {
    env_venv
        .or_else(|| conf.and_then(InstallConf::venv_path))
        .or_else(|| venv_candidates(prefix, nerlnet_home).into_iter().find(|p| p.is_dir()))
}

/// The Python virtualenv of the install, if any.
pub fn venv_path() -> Option<PathBuf> {
    let conf = read_install_conf();
    let prefix = prefix_with(env_path("NERLNET_PREFIX"), conf.as_ref(), user_home().as_deref());
    venv_path_with(env_path("NERLNET_VENV_PATH"), conf.as_ref(), &prefix, find_nerlnet_home().as_deref())
}

/// Testable form of [`runtime_dir`].
pub fn runtime_dir_with(env_runtime: Option<PathBuf>, macos: bool, xdg_cache: Option<PathBuf>, home: Option<&Path>) -> PathBuf {
    if let Some(p) = env_runtime {
        return p;
    }
    let home = home.map(Path::to_path_buf).unwrap_or_else(std::env::temp_dir);
    if macos {
        home.join("Library").join("Caches").join("nerlnet").join("run")
    } else {
        xdg_cache.unwrap_or_else(|| home.join(".cache")).join("nerlnet").join("run")
    }
}

/// Testable form of [`cache_dir`]: `$NERLNET_CACHE_DIR`, else
/// `${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet` (also on macOS, like the
/// installer), else `<runtime dir>/cache` when there is no usable home.
pub fn cache_dir_with(env_cache: Option<PathBuf>, xdg_cache: Option<PathBuf>, home: Option<&Path>, runtime: &Path) -> PathBuf {
    if let Some(p) = env_cache {
        return p;
    }
    match home.filter(|h| h.is_dir()) {
        Some(h) => xdg_cache.unwrap_or_else(|| h.join(".cache")).join("nerlnet"),
        None => runtime.join("cache"),
    }
}

/// The installer's cache directory (`nerl_paths.cache_dir`).
pub fn cache_dir() -> PathBuf {
    cache_dir_with(env_path("NERLNET_CACHE_DIR"), env_path("XDG_CACHE_HOME"), user_home().as_deref(), &runtime_dir())
}

/// Testable form of [`data_dir`]: `$NERLNET_DATA_DIR`, else `<cache>/data`.
pub fn data_dir_with(env_data: Option<PathBuf>, cache: &Path) -> PathBuf {
    env_data.unwrap_or_else(|| cache.join("data"))
}

/// Datasets folder (`nerl_paths.data_dir`).
pub fn data_dir() -> PathBuf {
    data_dir_with(env_path("NERLNET_DATA_DIR"), &cache_dir())
}

/// Runtime root of the Nerlnet scripts (logs, staged models, generated files).
pub fn runtime_dir() -> PathBuf {
    runtime_dir_with(env_path("NERLNET_RUNTIME_DIR"), cfg!(target_os = "macos"), env_path("XDG_CACHE_HOME"), user_home().as_deref())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A unique, empty temporary directory removed on drop.
    struct TempDir(PathBuf);

    impl TempDir {
        fn new(tag: &str) -> TempDir {
            use std::sync::atomic::{AtomicUsize, Ordering};
            static N: AtomicUsize = AtomicUsize::new(0);
            let p = std::env::temp_dir().join(format!("nerl_install_{tag}_{}_{}", std::process::id(), N.fetch_add(1, Ordering::SeqCst)));
            let _ = std::fs::remove_dir_all(&p);
            std::fs::create_dir_all(&p).unwrap();
            TempDir(p)
        }
    }

    impl Drop for TempDir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    fn make_root(dir: &Path) -> PathBuf {
        std::fs::create_dir_all(dir.join("src_py/apiServer")).unwrap();
        std::fs::write(dir.join("NerlnetRun.sh"), "#!/bin/bash\n").unwrap();
        dir.canonicalize().unwrap()
    }

    #[test]
    fn parses_install_conf_without_executing_it() {
        let text = "# Nerlnet install\nNERLNET_INSTALL_SCHEMA=1\nexport NERLNET_VERSION=\"1.7.0\"\n\
                    NERLNET_INSTALL_MODE='user'\nNERLNET_HOME=~/nerlnet/NErlNet\nNERLNET_PREFIX=${HOME}/.local # comment\n\
                    NERLNET_INFRA=torch\nNERLNET_VENV_PATH=$HOME/.local/lib/nerlnet/venv\nNERLNET_TORCH_ROOT=\n\
                    not a line\nNERLNET_ONNX_ROOT=$(rm -rf /)\nBAD KEY=x\n";
        let c = parse_install_conf(text, Some(Path::new("/home/u")));
        assert_eq!(c.schema(), Some("1"));
        assert_eq!(c.version(), Some("1.7.0"));
        assert_eq!(c.mode(), Some("user"));
        assert_eq!(c.home(), Some(PathBuf::from("/home/u/nerlnet/NErlNet")));
        assert_eq!(c.prefix(), Some(PathBuf::from("/home/u/.local")));
        assert_eq!(c.infra(), Some("torch"));
        assert_eq!(c.venv_path(), Some(PathBuf::from("/home/u/.local/lib/nerlnet/venv")));
        assert_eq!(c.torch_root(), None, "empty values are unset");
        // command substitutions are plain text
        assert_eq!(c.onnx_root(), Some(PathBuf::from("$(rm -rf /)")));
        assert!(!c.values.contains_key("BAD KEY"));
        for k in INSTALL_CONF_KEYS {
            assert!(c.values.contains_key(*k), "{k}");
        }
    }

    #[test]
    fn home_precedence() {
        let t = TempDir::new("home");
        let env_home = make_root(&t.0.join("env_home"));
        let env_path = make_root(&t.0.join("env_path"));
        let exe_root = make_root(&t.0.join("exe_root"));
        let cwd_root = make_root(&t.0.join("cwd_root"));
        let conf_root = make_root(&t.0.join("conf_root"));
        let not_root = t.0.join("nothing");
        std::fs::create_dir_all(not_root.join("bin")).unwrap();
        let exe = exe_root.join("src_rs/target/release/nerlworld");
        let cwd = cwd_root.join("examples");
        let conf = parse_install_conf(&format!("NERLNET_HOME={}\n", conf_root.display()), None);
        let mut i = HomeInputs {
            nerlnet_home: Some(env_home.clone()),
            nerlnet_path: Some(env_path.clone()),
            exe: Some(exe),
            cwd: Some(cwd),
            conf: Some(conf),
        };
        assert_eq!(find_nerlnet_home_with(&i), Some(env_home));
        // an env value that is not a Nerlnet root is skipped
        i.nerlnet_home = Some(not_root.clone());
        assert_eq!(find_nerlnet_home_with(&i), Some(env_path));
        i.nerlnet_path = None;
        assert_eq!(find_nerlnet_home_with(&i), Some(exe_root));
        i.exe = Some(not_root.join("bin/nerlworld"));
        assert_eq!(find_nerlnet_home_with(&i), Some(cwd_root));
        i.cwd = Some(not_root.clone());
        assert_eq!(find_nerlnet_home_with(&i), Some(conf_root));
        i.conf = Some(parse_install_conf(&format!("NERLNET_HOME={}\n", not_root.display()), None));
        assert_eq!(find_nerlnet_home_with(&i), None);
        assert!(!is_nerlnet_root(&not_root));
    }

    #[test]
    fn prefix_venv_and_runtime() {
        let t = TempDir::new("venv");
        let home = t.0.join("home");
        let conf = parse_install_conf("NERLNET_PREFIX=/opt/n\nNERLNET_VENV_PATH=/opt/n/venv\n", None);
        assert_eq!(prefix_with(Some("/env".into()), Some(&conf), Some(&home)), PathBuf::from("/env"));
        assert_eq!(prefix_with(None, Some(&conf), Some(&home)), PathBuf::from("/opt/n"));
        assert_eq!(prefix_with(None, None, Some(&home)), home.join(".local"));

        let prefix = t.0.join("prefix");
        let root = make_root(&t.0.join("root"));
        assert_eq!(venv_path_with(Some("/e/venv".into()), Some(&conf), &prefix, Some(&root)), Some(PathBuf::from("/e/venv")));
        assert_eq!(venv_path_with(None, Some(&conf), &prefix, Some(&root)), Some(PathBuf::from("/opt/n/venv")));
        assert_eq!(venv_path_with(None, None, &prefix, Some(&root)), None, "no candidate exists yet");
        std::fs::create_dir_all(root.join(".venv")).unwrap();
        assert_eq!(venv_path_with(None, None, &prefix, Some(&root)), Some(root.join(".venv")));
        std::fs::create_dir_all(prefix.join("lib/nerlnet/venv")).unwrap();
        assert_eq!(venv_path_with(None, None, &prefix, Some(&root)), Some(prefix.join("lib/nerlnet/venv")));

        let h = Path::new("/home/u");
        assert_eq!(runtime_dir_with(Some("/r".into()), true, None, Some(h)), PathBuf::from("/r"));
        assert_eq!(runtime_dir_with(None, true, None, Some(h)), PathBuf::from("/home/u/Library/Caches/nerlnet/run"));
        assert_eq!(runtime_dir_with(None, false, None, Some(h)), PathBuf::from("/home/u/.cache/nerlnet/run"));
        assert_eq!(runtime_dir_with(None, false, Some("/x".into()), Some(h)), PathBuf::from("/x/nerlnet/run"));

        assert_eq!(cache_dir_with(Some("/c".into()), None, Some(&t.0), Path::new("/r")), PathBuf::from("/c"));
        assert_eq!(cache_dir_with(None, None, Some(&t.0), Path::new("/r")), t.0.join(".cache/nerlnet"));
        assert_eq!(cache_dir_with(None, Some("/x".into()), Some(&t.0), Path::new("/r")), PathBuf::from("/x/nerlnet"));
        assert_eq!(cache_dir_with(None, None, Some(Path::new("/no/such/home")), Path::new("/r")), PathBuf::from("/r/cache"));
        assert_eq!(data_dir_with(None, Path::new("/c")), PathBuf::from("/c/data"));
        assert_eq!(data_dir_with(Some("/d".into()), Path::new("/c")), PathBuf::from("/d"));
    }
}
