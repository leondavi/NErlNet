//! Launch NerlDesigner from NerlWorld and vice versa.
//!
//! Resolution order for an app binary:
//! 1. a sibling executable next to the current executable (same target dir);
//! 2. `$NERLNET_HOME` / `$NERLNET_PATH`: `src_rs/target/{release,debug}/<bin>`;
//! 3. the NErlNet checkout found above the current executable;
//! 4. the per-user install: `<prefix>/lib/nerlnet/apps/<bin>` (prefix from
//!    `$NERLNET_PREFIX`, `~/.nerlnet/install.conf`, else `~/.local`);
//! 5. the checkout named by `NERLNET_HOME` in `install.conf`;
//! 6. the `PATH`.
//!
//! When no binary is found, the repository launcher script (`NerlWorld.sh` /
//! `NerlDesigner.sh`, which builds on first use) is run instead. Launched apps
//! are detached into their own process group so closing the caller does not
//! close them.

use std::ffi::{OsStr, OsString};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AppKind {
    Designer,
    World,
}

impl AppKind {
    pub fn bin(self) -> &'static str {
        match self {
            AppKind::Designer => "nerldesigner",
            AppKind::World => "nerlworld",
        }
    }

    pub fn script(self) -> &'static str {
        match self {
            AppKind::Designer => "NerlDesigner.sh",
            AppKind::World => "NerlWorld.sh",
        }
    }

    pub fn title(self) -> &'static str {
        match self {
            AppKind::Designer => "NerlDesigner",
            AppKind::World => "NerlWorld",
        }
    }
}

fn exe_name(bin: &str) -> String {
    if cfg!(windows) {
        format!("{bin}.exe")
    } else {
        bin.to_string()
    }
}

/// The NErlNet checkout containing `start` (a directory with `NerlnetRun.sh`).
pub fn repo_above(start: &Path) -> Option<PathBuf> {
    start.ancestors().find(|d| d.join("NerlnetRun.sh").is_file()).map(Path::to_path_buf)
}

/// Where to look for an app (explicit inputs, see [`find_app_in`]).
#[derive(Clone, Debug, Default)]
pub struct AppSearch<'a> {
    /// The running executable.
    pub exe: Option<&'a Path>,
    /// `$NERLNET_HOME`, `$NERLNET_PATH` (in that order).
    pub homes: Vec<PathBuf>,
    /// Install prefix (`<prefix>/lib/nerlnet/apps`).
    pub prefix: Option<PathBuf>,
    /// `NERLNET_HOME` of `install.conf`.
    pub conf_home: Option<PathBuf>,
    pub path_var: Option<&'a OsStr>,
}

/// Testable resolution with explicit inputs.
pub fn find_app_in(kind: AppKind, s: &AppSearch) -> Option<PathBuf> {
    let name = exe_name(kind.bin());
    let mut candidates: Vec<PathBuf> = Vec::new();
    if let Some(dir) = s.exe.and_then(Path::parent) {
        candidates.push(dir.join(&name));
    }
    let in_repo = |root: &Path| [root.join("src_rs/target/release").join(&name), root.join("src_rs/target/debug").join(&name)];
    for home in &s.homes {
        candidates.extend(in_repo(home));
    }
    if let Some(repo) = s.exe.and_then(repo_above) {
        candidates.extend(in_repo(&repo));
    }
    if let Some(prefix) = &s.prefix {
        candidates.push(prefix.join("lib").join("nerlnet").join("apps").join(&name));
    }
    if let Some(home) = &s.conf_home {
        candidates.extend(in_repo(home));
    }
    if let Some(p) = s.path_var {
        candidates.extend(std::env::split_paths(p).map(|d| d.join(&name)));
    }
    candidates.into_iter().find(|c| c.is_file())
}

fn env_homes() -> Vec<PathBuf> {
    ["NERLNET_HOME", "NERLNET_PATH"].iter().filter_map(std::env::var_os).filter(|v| !v.is_empty()).map(PathBuf::from).collect()
}

/// Locate an app binary for the running process.
pub fn find_app(kind: AppKind) -> Option<PathBuf> {
    let exe = std::env::current_exe().ok();
    let path = std::env::var_os("PATH");
    let conf = nerl_model::install::read_install_conf();
    find_app_in(
        kind,
        &AppSearch {
            exe: exe.as_deref(),
            homes: env_homes(),
            prefix: Some(nerl_model::install::prefix()),
            conf_home: conf.as_ref().and_then(|c| c.home()),
            path_var: path.as_deref(),
        },
    )
}

/// The launcher script of an app in the checkout, if any.
pub fn find_script(kind: AppKind) -> Option<PathBuf> {
    let roots: Vec<PathBuf> = env_homes()
        .into_iter()
        .chain(std::env::current_exe().ok().and_then(|e| repo_above(&e)))
        .chain(std::env::current_dir().ok().and_then(|d| repo_above(&d)))
        .chain(nerl_model::install::read_install_conf().and_then(|c| c.home()))
        .collect();
    roots.into_iter().map(|r| r.join(kind.script())).find(|s| s.is_file())
}

fn detach(cmd: &mut Command) {
    cmd.stdin(Stdio::null()).stdout(Stdio::null()).stderr(Stdio::null());
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        cmd.process_group(0);
    }
}

/// Launch an app detached with `args`. On failure the error explains how to
/// start it manually.
pub fn launch(kind: AppKind, args: &[OsString]) -> Result<Child, String> {
    if let Some(bin) = find_app(kind) {
        let mut cmd = Command::new(&bin);
        cmd.args(args);
        if let Some(home) = env_homes().into_iter().next() {
            cmd.env("NERLNET_HOME", home);
        }
        detach(&mut cmd);
        return cmd.spawn().map_err(|e| format!("cannot start {}: {e}", bin.display()));
    }
    if let Some(script) = find_script(kind) {
        let mut cmd = Command::new("bash");
        cmd.arg(&script).arg("--").args(args);
        if let Some(root) = script.parent() {
            cmd.current_dir(root).env("NERLNET_HOME", root);
        }
        detach(&mut cmd);
        return cmd.spawn().map_err(|e| format!("cannot run {}: {e}", script.display()));
    }
    Err(format!("{} was not found. Build it with ./{} from the NErlNet folder.", kind.title(), kind.script()))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn touch(p: &Path) {
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, b"#!/bin/sh\n").unwrap();
    }

    #[test]
    fn resolution_order() {
        let root = std::env::temp_dir().join(format!("nerl_launch_test_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        // repo layout: <root>/repo/NerlnetRun.sh, target/release/{nerldesigner,nerlworld}
        let repo = root.join("repo");
        touch(&repo.join("NerlnetRun.sh"));
        let designer = repo.join("src_rs/target/release/nerldesigner");
        touch(&designer);
        // 3. found through the repository above the executable
        let world_in_repo = repo.join("src_rs/target/release").join(exe_name("nerlworld"));
        touch(&world_in_repo);
        let other_exe = repo.join("tools/bin/somebinary");
        touch(&other_exe);
        fn with_exe(exe: &Path) -> AppSearch<'_> {
            AppSearch { exe: Some(exe), ..Default::default() }
        }
        assert_eq!(find_app_in(AppKind::World, &with_exe(&other_exe)), Some(world_in_repo.clone()));
        // 1. a sibling wins
        let sibling_dir = root.join("bundle");
        let sibling = sibling_dir.join(exe_name("nerlworld"));
        touch(&sibling);
        assert_eq!(find_app_in(AppKind::World, &with_exe(&sibling_dir.join("nerldesigner"))), Some(sibling));
        // 2. NERLNET_HOME / NERLNET_PATH (the first existing wins)
        let homes = |h: Vec<PathBuf>| AppSearch { homes: h, ..Default::default() };
        assert_eq!(find_app_in(AppKind::Designer, &homes(vec![root.join("nowhere"), repo.clone()])), Some(designer.clone()));
        // 4. the per-user install prefix, 5. the install.conf checkout
        let prefix = root.join("prefix");
        let installed = prefix.join("lib/nerlnet/apps").join(exe_name("nerldesigner"));
        touch(&installed);
        let installs = AppSearch { prefix: Some(prefix.clone()), conf_home: Some(repo.clone()), ..Default::default() };
        assert_eq!(find_app_in(AppKind::Designer, &installs), Some(installed));
        let conf_only = AppSearch { prefix: Some(root.join("empty")), conf_home: Some(repo.clone()), ..Default::default() };
        assert_eq!(find_app_in(AppKind::Designer, &conf_only), Some(designer));
        // 4. PATH
        let pathdir = root.join("path");
        let on_path = pathdir.join(exe_name("nerldesigner"));
        touch(&on_path);
        let pv = std::env::join_paths([pathdir]).unwrap();
        assert_eq!(find_app_in(AppKind::Designer, &AppSearch { path_var: Some(&pv), ..Default::default() }), Some(on_path));
        assert_eq!(find_app_in(AppKind::Designer, &AppSearch::default()), None);
        let _ = std::fs::remove_dir_all(&root);
    }
}
