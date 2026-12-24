//! An experiment workspace: a folder holding (or pointing to) the dc/conn/exp
//! files, NerlWorld's per-experiment settings (`nerlworld.json`) and the
//! `results/` of every run.

use crate::config::federated::FlPlan;
use crate::config::precision::PrecisionPlan;
use crate::config::{discover, Kind};
use crate::run::sweep::SweepSpec;
use indexmap::IndexMap;
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};

/// File name of the workspace settings inside the folder.
pub const WORKSPACE_FILE: &str = "nerlworld.json";

/// How NerlWorld brings Nerlnet up on a device.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum LaunchMode {
    /// The user starts NerlnetRun.sh themselves; NerlWorld only checks reachability.
    #[default]
    Manual,
    /// NerlWorld runs NerlnetRun.sh on this machine.
    Local,
    /// NerlWorld runs NerlnetRun.sh over SSH.
    Ssh,
}

impl LaunchMode {
    pub const ALL: [LaunchMode; 3] = [LaunchMode::Manual, LaunchMode::Local, LaunchMode::Ssh];

    pub fn label(self) -> &'static str {
        match self {
            LaunchMode::Manual => "Manual",
            LaunchMode::Local => "This machine",
            LaunchMode::Ssh => "SSH",
        }
    }
}

fn default_ssh_port() -> u16 {
    22
}
/// Remote path written by NerlWorld before 1.7.0 (the retired system-wide
/// install); read as "" (use the `nerlnet` command of the device).
pub const LEGACY_REMOTE_PATH: &str = "/usr/local/lib/nerlnet-lib/NErlNet";

/// Empty: run the device's installed `nerlnet` command.
fn default_remote_path() -> String {
    String::new()
}

fn remote_path_compat<'de, D: serde::Deserializer<'de>>(d: D) -> Result<String, D::Error> {
    let s = String::deserialize(d)?;
    Ok(if s.trim().trim_end_matches('/') == LEGACY_REMOTE_PATH {
        String::new()
    } else {
        s
    })
}
fn default_run_args() -> String {
    "--run-mode release".to_string()
}

/// Launch settings of one device (keyed by device name).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct DeviceLaunch {
    #[serde(default)]
    pub mode: LaunchMode,
    #[serde(default)]
    pub ssh_user: String,
    /// Host for SSH; empty means "use the device IPv4".
    #[serde(default)]
    pub ssh_host: String,
    #[serde(default = "default_ssh_port")]
    pub ssh_port: u16,
    #[serde(default)]
    pub ssh_key: String,
    /// `ProxyJump` for reaching the device (`[user@]host[:port]`, comma separated).
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub ssh_jump: String,
    /// NErlNet checkout on the remote device; empty runs the device's
    /// installed `nerlnet` command (`~/.local/bin/nerlnet`).
    #[serde(
        default = "default_remote_path",
        deserialize_with = "remote_path_compat"
    )]
    pub remote_path: String,
    /// Arguments passed to NerlnetRun.sh.
    #[serde(default = "default_run_args")]
    pub run_args: String,
    /// IP the device's Nerlnet binds to (`--device-ip`); empty: 127.0.0.1 for
    /// local devices on the loopback address, else NerlnetRun.sh decides.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub device_ip: String,
}

impl Default for DeviceLaunch {
    fn default() -> Self {
        DeviceLaunch {
            mode: LaunchMode::Manual,
            ssh_user: String::new(),
            ssh_host: String::new(),
            ssh_port: default_ssh_port(),
            ssh_key: String::new(),
            ssh_jump: String::new(),
            remote_path: default_remote_path(),
            run_args: default_run_args(),
            device_ip: String::new(),
        }
    }
}

fn default_send_timeout() -> u32 {
    60
}

pub(crate) fn yes() -> bool {
    true
}

/// Options of the Run view.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct RunOptions {
    /// Name passed to ApiServer.initialization (defaults to experimentName).
    #[serde(default)]
    pub experiment_name: String,
    /// Seconds to wait for the devices to acknowledge the JSON files.
    #[serde(default = "default_send_timeout")]
    pub send_jsons_timeout_s: u32,
    /// Per-phase timeout (0 = none).
    #[serde(default)]
    pub phase_timeout_s: u32,
    /// Pause after each phase (like running notebook cells one by one).
    #[serde(default)]
    pub step_mode: bool,
    /// Check that every device answers on the init port before starting.
    #[serde(default = "yes")]
    pub preflight: bool,
    /// Restart managed devices between sweep variants. Not required (a running
    /// Nerlnet redeploys on new configs); a fresh start per variant is an
    /// optional safety step that isolates the runs from each other.
    #[serde(default = "yes")]
    pub restart_between_variants: bool,
    /// End the session on every device after the last phase (bridge 1.1 /
    /// Nerlnet 1.7.2): the devices keep running and take the next run without
    /// a daemon restart. Older bridges ignore it (the restart above applies).
    #[serde(default = "yes")]
    pub end_session_after_run: bool,
}

impl Default for RunOptions {
    fn default() -> Self {
        RunOptions {
            experiment_name: String::new(),
            send_jsons_timeout_s: default_send_timeout(),
            phase_timeout_s: 0,
            step_mode: false,
            preflight: true,
            restart_between_variants: true,
            end_session_after_run: true,
        }
    }
}

/// Contents of `nerlworld.json`.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct WorkspaceFile {
    #[serde(default)]
    pub dc: Option<PathBuf>,
    #[serde(default)]
    pub conn: Option<PathBuf>,
    #[serde(default)]
    pub exp: Option<PathBuf>,
    /// Use this CSV instead of the experiment's csvFilePath.
    #[serde(default)]
    pub csv_override: Option<PathBuf>,
    /// Where runs are stored (default `<workspace>/results`).
    #[serde(default)]
    pub results_dir: Option<PathBuf>,
    #[serde(default)]
    pub devices: IndexMap<String, DeviceLaunch>,
    #[serde(default)]
    pub run: RunOptions,
    /// Precision applied to the run copy of the configs.
    #[serde(default)]
    pub precision: PrecisionPlan,
    /// Federated-learning / partitioning overrides applied to the run copy.
    #[serde(default)]
    pub fl: FlPlan,
    /// Dimensions of the next sweep.
    #[serde(default)]
    pub sweep: SweepSpec,
    /// Monitor alert rules.
    #[serde(default)]
    pub alerts: crate::monitor::alerts::AlertRules,
    /// Device name -> IPv4 used for runs instead of the DC's (Machines ›
    /// Discover & map). Applied to the run's copy of the DC only.
    #[serde(default, skip_serializing_if = "IndexMap::is_empty")]
    pub host_map: IndexMap<String, String>,
    /// Where the bridge and the main server's API endpoint run: this computer
    /// (default) or the main server's host over SSH (docs/RemoteController.md).
    #[serde(
        default,
        skip_serializing_if = "crate::remote::ControllerSettings::is_default"
    )]
    pub controller: crate::remote::ControllerSettings,
}

/// An opened workspace.
#[derive(Clone, Debug)]
pub struct Workspace {
    pub dir: PathBuf,
    pub file: WorkspaceFile,
}

impl Workspace {
    /// Open `dir`; when it has no `nerlworld.json` yet, pick up the first
    /// dc/conn/exp files found inside.
    pub fn open(dir: &Path) -> Result<Workspace, String> {
        if !dir.is_dir() {
            return Err(format!("{} is not a folder", dir.display()));
        }
        let dir = dir.canonicalize().unwrap_or_else(|_| dir.to_path_buf());
        let path = dir.join(WORKSPACE_FILE);
        let file = if path.is_file() {
            let text = std::fs::read_to_string(&path)
                .map_err(|e| format!("cannot read {}: {e}", path.display()))?;
            serde_json::from_str(&text)
                .map_err(|e| format!("{} is invalid: {e}", path.display()))?
        } else {
            let found = discover(&dir);
            WorkspaceFile {
                dc: found[0].first().map(|p| crate::paths::relative_to(p, &dir)),
                conn: found[1].first().map(|p| crate::paths::relative_to(p, &dir)),
                exp: found[2].first().map(|p| crate::paths::relative_to(p, &dir)),
                ..Default::default()
            }
        };
        Ok(Workspace { dir, file })
    }

    pub fn save(&self) -> Result<(), String> {
        let text = serde_json::to_string_pretty(&self.file).map_err(|e| e.to_string())?;
        crate::config::write_atomic(&self.dir.join(WORKSPACE_FILE), &text)
    }

    /// Absolute path of a (possibly workspace-relative) path.
    pub fn resolve(&self, p: &Path) -> PathBuf {
        if p.is_absolute() {
            p.to_path_buf()
        } else {
            self.dir.join(p)
        }
    }

    /// Store a path relative to the workspace when it lives inside it.
    pub fn store(&self, p: &Path) -> PathBuf {
        crate::paths::relative_to(p, &self.dir)
    }

    pub fn config_path(&self, kind: Kind) -> Option<PathBuf> {
        let p = match kind {
            Kind::Dc => self.file.dc.as_ref(),
            Kind::Conn => self.file.conn.as_ref(),
            Kind::Exp => self.file.exp.as_ref(),
        }?;
        Some(self.resolve(p))
    }

    pub fn set_config_path(&mut self, kind: Kind, p: &Path) {
        let stored = Some(self.store(p));
        match kind {
            Kind::Dc => self.file.dc = stored,
            Kind::Conn => self.file.conn = stored,
            Kind::Exp => self.file.exp = stored,
        }
    }

    /// The CSV override (`~` / `$VARS` expanded, relative to the workspace).
    pub fn csv_override(&self) -> Option<PathBuf> {
        let p = self.file.csv_override.as_ref()?;
        nerl_model::data_path::resolve_with(
            &p.to_string_lossy(),
            std::slice::from_ref(&self.dir),
            &nerl_model::data_path::DataPathEnv::system(),
        )
    }

    pub fn results_dir(&self) -> PathBuf {
        self.file
            .results_dir
            .as_ref()
            .map(|p| self.resolve(p))
            .unwrap_or_else(|| self.dir.join("results"))
    }

    /// Launch settings of a device, created with defaults on first access.
    pub fn device(&mut self, name: &str) -> &mut DeviceLaunch {
        self.file.devices.entry(name.to_string()).or_default()
    }

    pub fn device_ref(&self, name: &str) -> DeviceLaunch {
        self.file.devices.get(name).cloned().unwrap_or_default()
    }

    /// Display name: the folder name.
    pub fn name(&self) -> String {
        self.dir
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_else(|| self.dir.display().to_string())
    }
}

/// Entries of an example folder that are not copied into a new workspace:
/// past runs, hidden files and Python caches.
fn skip_when_copying(name: &str) -> bool {
    name.starts_with('.') || name == "results" || name == "__pycache__"
}

fn copy_tree(src: &Path, dst: &Path) -> Result<(), String> {
    std::fs::create_dir_all(dst).map_err(|e| format!("cannot create {}: {e}", dst.display()))?;
    let entries =
        std::fs::read_dir(src).map_err(|e| format!("cannot read {}: {e}", src.display()))?;
    for entry in entries {
        let entry = entry.map_err(|e| format!("cannot read {}: {e}", src.display()))?;
        let name = entry.file_name();
        if skip_when_copying(&name.to_string_lossy()) {
            continue;
        }
        // file_type() does not follow symlinks: links are skipped, never followed
        let Ok(kind) = entry.file_type() else {
            continue;
        };
        let (from, to) = (entry.path(), dst.join(&name));
        if kind.is_dir() {
            copy_tree(&from, &to)?;
        } else if kind.is_file() {
            std::fs::copy(&from, &to)
                .map_err(|e| format!("cannot copy {}: {e}", from.display()))?;
        }
    }
    Ok(())
}

/// Start a workspace from an example (or library) folder: copy the whole
/// folder – configs, `nerlworld.json`, `data/`, README… – into `dst`, so a
/// relative `csvFilePath` or CSV override still resolves. Skips `results/`,
/// hidden entries and `__pycache__`, and never follows symlinks. Paths of
/// the copied `nerlworld.json` that pointed into `src` now point into `dst`,
/// and its runs go to the new workspace.
pub fn copy_example(src: &Path, dst: &Path) -> Result<(), String> {
    let given = src.to_path_buf();
    let src = src
        .canonicalize()
        .map_err(|e| format!("cannot open {}: {e}", src.display()))?;
    if !src.is_dir() {
        return Err(format!("{} is not a folder", src.display()));
    }
    std::fs::create_dir_all(dst).map_err(|e| format!("cannot create {}: {e}", dst.display()))?;
    let dst = dst.canonicalize().unwrap_or_else(|_| dst.to_path_buf());
    if dst.starts_with(&src) {
        return Err(format!(
            "cannot copy {} into its own subfolder {}",
            src.display(),
            dst.display()
        ));
    }
    copy_tree(&src, &dst)?;
    let file_path = dst.join(WORKSPACE_FILE);
    if file_path.is_file() {
        let Ok(mut file) = std::fs::read_to_string(&file_path)
            .map_err(|e| e.to_string())
            .and_then(|t| serde_json::from_str::<WorkspaceFile>(&t).map_err(|e| e.to_string()))
        else {
            return Ok(()); // an unreadable nerlworld.json is reported when it is opened
        };
        let rebase = |p: &mut Option<PathBuf>| {
            let rest = p.as_ref().and_then(|p| {
                p.strip_prefix(&src)
                    .or_else(|_| p.strip_prefix(&given))
                    .ok()
            });
            if let Some(rest) = rest {
                *p = Some(rest.to_path_buf());
            }
        };
        for p in [
            &mut file.dc,
            &mut file.conn,
            &mut file.exp,
            &mut file.csv_override,
        ] {
            rebase(p);
        }
        if file.results_dir.as_ref().is_some_and(|p| p.is_absolute()) {
            file.results_dir = None; // runs of the copy stay in the copy
        }
        let text = serde_json::to_string_pretty(&file).map_err(|e| e.to_string())?;
        crate::config::write_atomic(&file_path, &text)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// "Start from an example" copies the whole folder (nerlworld.json, data/,
    /// README), not only the JSON configs, and leaves runs, hidden files and
    /// symlinks behind.
    #[test]
    fn copy_example_copies_the_whole_folder() {
        let tmp = tempfile::tempdir().unwrap();
        let src = tmp.path().join("examples/local");
        let cfg = crate::config::tests::example_dir();
        std::fs::create_dir_all(src.join("data")).unwrap();
        for f in [
            "dc_torch_s1_w4.json",
            "conn_torch_s1_w4.json",
            "exp_torch_s1_w4.json",
        ] {
            std::fs::copy(cfg.join(f), src.join(f)).unwrap();
        }
        std::fs::write(src.join("data/train.csv"), "1,2\n").unwrap();
        std::fs::write(src.join("README.md"), "# example\n").unwrap();
        let ws_file = WorkspaceFile {
            exp: Some(src.join("exp_torch_s1_w4.json")), // absolute, inside the example
            csv_override: Some("data/train.csv".into()),
            results_dir: Some(src.join("results")),
            ..Default::default()
        };
        std::fs::write(
            src.join(WORKSPACE_FILE),
            serde_json::to_string(&ws_file).unwrap(),
        )
        .unwrap();
        std::fs::create_dir_all(src.join("results/run1")).unwrap();
        std::fs::write(src.join("results/run1/stats.json"), "{}").unwrap();
        std::fs::write(src.join(".hidden"), "x").unwrap();
        std::fs::create_dir_all(src.join("__pycache__")).unwrap();
        let outside = tmp.path().join("outside");
        std::fs::create_dir_all(&outside).unwrap();
        std::fs::write(outside.join("secret.txt"), "x").unwrap();
        #[cfg(unix)]
        std::os::unix::fs::symlink(&outside, src.join("linked")).unwrap();

        let dst = tmp.path().join("NerlWorld/local");
        copy_example(&src, &dst).unwrap();
        for f in [
            "dc_torch_s1_w4.json",
            "conn_torch_s1_w4.json",
            "exp_torch_s1_w4.json",
            "data/train.csv",
            "README.md",
            WORKSPACE_FILE,
        ] {
            assert!(dst.join(f).is_file(), "{f} not copied");
        }
        for f in ["results", ".hidden", "__pycache__", "linked"] {
            assert!(!dst.join(f).exists(), "{f} copied");
        }
        let ws = Workspace::open(&dst).unwrap();
        assert_eq!(
            ws.file.exp.as_deref(),
            Some(Path::new("exp_torch_s1_w4.json"))
        );
        assert_eq!(ws.results_dir(), ws.dir.join("results"));
        assert_eq!(ws.csv_override(), Some(ws.dir.join("data/train.csv")));
        // a relative csvFilePath resolves against the copied experiment folder
        let exp = ws.dir.join("exp_torch_s1_w4.json");
        assert_eq!(
            nerl_model::data_path::resolve_csv("data/train.csv", exp.parent(), None),
            Some(ws.dir.join("data/train.csv"))
        );
        // never into itself
        assert!(copy_example(&src, &src.join("data/copy")).is_err());
    }

    #[test]
    fn legacy_remote_path_reads_as_auto() {
        let old: DeviceLaunch = serde_json::from_str(
            r#"{"mode": "ssh", "remote_path": "/usr/local/lib/nerlnet-lib/NErlNet"}"#,
        )
        .unwrap();
        assert_eq!(old.remote_path, "");
        let missing: DeviceLaunch = serde_json::from_str(r#"{"mode": "ssh"}"#).unwrap();
        assert_eq!(missing.remote_path, "");
        let custom: DeviceLaunch =
            serde_json::from_str(r#"{"remote_path": "/home/pi/NErlNet", "device_ip": "10.0.0.5"}"#)
                .unwrap();
        assert_eq!(custom.remote_path, "/home/pi/NErlNet");
        assert_eq!(custom.device_ip, "10.0.0.5");
        // an empty override is not written back
        let text = serde_json::to_string(&DeviceLaunch::default()).unwrap();
        assert!(!text.contains("device_ip"), "{text}");
    }

    #[test]
    fn open_discovers_files_and_round_trips() {
        let tmp = tempfile::tempdir().unwrap();
        let src = crate::config::tests::example_dir();
        for f in [
            "dc_torch_s1_w4.json",
            "conn_torch_s1_w4.json",
            "exp_torch_s1_w4.json",
        ] {
            std::fs::copy(src.join(f), tmp.path().join(f)).unwrap();
        }
        let mut ws = Workspace::open(tmp.path()).unwrap();
        assert_eq!(
            ws.file.dc.as_deref(),
            Some(Path::new("dc_torch_s1_w4.json"))
        );
        assert!(ws.config_path(Kind::Exp).unwrap().is_file());
        ws.device("pc1").mode = LaunchMode::Local;
        ws.file.precision = PrecisionPlan::uniform("float16", None);
        ws.file.fl.strategy = Some("fedprox".into());
        ws.file.sweep.wires = vec!["float".into(), "float16".into()];
        ws.save().unwrap();
        let again = Workspace::open(tmp.path()).unwrap();
        assert_eq!(again.file, ws.file);
        assert_eq!(again.device_ref("pc1").mode, LaunchMode::Local);
        assert_eq!(again.device_ref("unknown").run_args, "--run-mode release");
        assert!(again.results_dir().ends_with("results"));
    }

    #[test]
    fn open_rejects_non_directories() {
        assert!(Workspace::open(Path::new("/definitely/missing/dir")).is_err());
    }
}
