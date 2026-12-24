//! Remote controller: NerlWorld on this computer, the main server and the
//! bridge (with the Python ApiServer) on another host, reached over SSH.
//!
//! NerlWorld uploads the inputs into the host's content-addressed cache
//! ([`stage`]), the run's configs point into a work directory there, the events
//! stream as for a local bridge, and the results are fetched back into the local
//! run folder ([`fetch`]) so Results, Compare and Export work unchanged. With
//! `detach` (default) a run host on the host owns the run (src_py/nerlWorldBridge/
//! runhost.py): the run survives a dropped connection and NerlWorld reattaches
//! (run/controller.rs); without it the run is attached to the connection and a
//! dropped connection cancels it, as for a local bridge.
//! See docs/RemoteController.md.
// BridgeError (the protocol's error payload, kept by value in the UI) is the error type here
#![allow(clippy::result_large_err)]

pub mod base64;
#[cfg(test)]
mod e2e_tests;
pub mod fetch;
pub mod ssh;
pub mod ssh_errors;
pub mod stage;

use crate::workspace::DeviceLaunch;
use serde::{Deserialize, Serialize};
use ssh::{HostKeyPolicy, RemoteNerlnet, SshTarget};

/// Where the bridge (and with it the main server's API endpoint) runs.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ControllerMode {
    /// On this computer (the main server is a device of this machine).
    #[default]
    Local,
    /// On the main server's host, over SSH.
    Ssh,
}

/// Where the dataset of a remote run comes from.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum CsvLocation {
    /// This computer: uploaded with the run (cached by content on the host).
    #[default]
    Local,
    /// Already on the main server's host: the experiment's csvFilePath is used there as written.
    Remote,
}

/// Retention of remote work directories and cached inputs (applied at the start of each run).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Retention {
    #[serde(default = "d_keep_runs")]
    pub keep_runs: u32,
    #[serde(default = "d_keep_days")]
    pub keep_days: u32,
    #[serde(default = "d_cache_gib")]
    pub cache_max_gib: u32,
}

/// Upload chunking.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Upload {
    #[serde(default = "d_chunk_kib")]
    pub chunk_kib: u32,
    /// Chunks in flight.
    #[serde(default = "d_window")]
    pub window: u32,
}

fn d_keep_runs() -> u32 {
    10
}
fn d_keep_days() -> u32 {
    14
}
fn d_cache_gib() -> u32 {
    10
}
fn d_chunk_kib() -> u32 {
    256
}
fn d_window() -> u32 {
    8
}
fn d_port() -> u16 {
    22
}
fn d_timeout() -> u32 {
    10
}
fn d_keepalive() -> u32 {
    15
}
fn d_keepalive_max() -> u32 {
    4
}
fn yes() -> bool {
    true
}
fn d_idle_exit_min() -> u32 {
    30
}

impl Default for Retention {
    fn default() -> Self {
        Retention {
            keep_runs: d_keep_runs(),
            keep_days: d_keep_days(),
            cache_max_gib: d_cache_gib(),
        }
    }
}

impl Default for Upload {
    fn default() -> Self {
        Upload {
            chunk_kib: d_chunk_kib(),
            window: d_window(),
        }
    }
}

/// The `controller.ssh` settings of `nerlworld.json`.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct SshSettings {
    /// Empty: the main server device's SSH host, else its IPv4.
    #[serde(default)]
    pub host: String,
    #[serde(default = "d_port")]
    pub port: u16,
    /// Empty: the main server device's SSH user, else ssh's default.
    #[serde(default)]
    pub user: String,
    #[serde(default)]
    pub key: String,
    /// `ProxyJump` (`[user@]host[:port]`, comma separated).
    #[serde(default)]
    pub jump: String,
    /// NErlNet checkout on the host; empty: the installed `nerlnet` command.
    #[serde(default)]
    pub remote_path: String,
    /// Explicit nerlnet command on the host (wins over remote_path).
    #[serde(default)]
    pub nerlnet_command: String,
    #[serde(default = "d_timeout")]
    pub connect_timeout_s: u32,
    #[serde(default = "d_keepalive")]
    pub keepalive_interval_s: u32,
    #[serde(default = "d_keepalive_max")]
    pub keepalive_count_max: u32,
    #[serde(default)]
    pub host_key_policy: HostKeyPolicy,
    /// Share one SSH connection between the bridge and the Doctor (read, not used yet).
    #[serde(default = "yes")]
    pub multiplex: bool,
    /// Keep the run going when the connection drops: a run host on the host owns the run and
    /// NerlWorld reconnects / reattaches (bridge 1.3). Off: the run is attached to the
    /// connection and cancelled when it drops, as a local run.
    #[serde(default = "yes")]
    pub detach: bool,
    /// A run host whose run finished ends after this many minutes without NerlWorld attached.
    #[serde(default = "d_idle_exit_min")]
    pub idle_exit_min: u32,
    #[serde(default)]
    pub retention: Retention,
    #[serde(default)]
    pub upload: Upload,
    #[serde(default)]
    pub csv_location: CsvLocation,
}

impl Default for SshSettings {
    fn default() -> Self {
        SshSettings {
            host: String::new(),
            port: d_port(),
            user: String::new(),
            key: String::new(),
            jump: String::new(),
            remote_path: String::new(),
            nerlnet_command: String::new(),
            connect_timeout_s: d_timeout(),
            keepalive_interval_s: d_keepalive(),
            keepalive_count_max: d_keepalive_max(),
            host_key_policy: HostKeyPolicy::AcceptNew,
            multiplex: true,
            detach: true,
            idle_exit_min: d_idle_exit_min(),
            retention: Retention::default(),
            upload: Upload::default(),
            csv_location: CsvLocation::Local,
        }
    }
}

/// The `controller` section of `nerlworld.json`.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ControllerSettings {
    #[serde(default)]
    pub mode: ControllerMode,
    #[serde(default)]
    pub ssh: SshSettings,
}

impl ControllerSettings {
    /// Not written to `nerlworld.json` while untouched.
    pub fn is_default(&self) -> bool {
        *self == ControllerSettings::default()
    }

    pub fn is_remote(&self) -> bool {
        self.mode == ControllerMode::Ssh
    }

    /// `--controller ssh://[user@]host[:port]`: SSH mode with that destination.
    pub fn apply_url(&mut self, url: &str) -> Result<(), String> {
        let rest = url
            .trim()
            .strip_prefix("ssh://")
            .ok_or_else(|| format!("--controller expects ssh://[user@]host[:port], got '{url}'"))?;
        let rest = rest.trim_end_matches('/');
        let (user, hostport) = match rest.rsplit_once('@') {
            Some((u, h)) => (u, h),
            None => ("", rest),
        };
        let (host, port) = if let Some(stripped) = hostport.strip_prefix('[') {
            // [ipv6]:port
            let (h, after) = stripped
                .split_once(']')
                .ok_or_else(|| format!("unclosed '[' in '{url}'"))?;
            (format!("[{h}]"), after.strip_prefix(':').unwrap_or(""))
        } else {
            match hostport.rsplit_once(':') {
                Some((h, p)) => (h.to_string(), p),
                None => (hostport.to_string(), ""),
            }
        };
        let port: u16 = if port.is_empty() {
            22
        } else {
            port.parse()
                .ok()
                .filter(|p| *p > 0)
                .ok_or_else(|| format!("invalid port '{port}' in '{url}'"))?
        };
        ssh::validate_host(&host)?;
        ssh::validate_user(user)?;
        self.mode = ControllerMode::Ssh;
        self.ssh.host = host;
        self.ssh.user = user.to_string();
        self.ssh.port = port;
        Ok(())
    }

    /// The SSH target, with the defaults taken from the main server's device
    /// (`device_ip` and its launch settings) when host / user / key are empty.
    pub fn target(&self, main_server: Option<(&str, &DeviceLaunch)>) -> SshTarget {
        let s = &self.ssh;
        let mut t = SshTarget {
            host: s.host.trim().to_string(),
            port: s.port,
            user: s.user.trim().to_string(),
            key: s.key.trim().to_string(),
            jump: s.jump.trim().to_string(),
            connect_timeout_s: s.connect_timeout_s,
            keepalive_interval_s: s.keepalive_interval_s,
            keepalive_count_max: s.keepalive_count_max,
            host_key: s.host_key_policy,
            ..Default::default()
        };
        if let Some((ip, dev)) = main_server {
            if t.host.is_empty() {
                t.host = if dev.ssh_host.trim().is_empty() {
                    ip.trim().to_string()
                } else {
                    dev.ssh_host.trim().to_string()
                };
                if s.port == 22 {
                    t.port = dev.ssh_port;
                }
                if t.jump.is_empty() {
                    t.jump = dev.ssh_jump.trim().to_string();
                }
            }
            if t.user.is_empty() {
                t.user = dev.ssh_user.trim().to_string();
            }
            if t.key.is_empty() {
                t.key = dev.ssh_key.trim().to_string();
            }
        }
        t
    }

    pub fn remote_nerlnet(&self) -> RemoteNerlnet {
        RemoteNerlnet::from_settings(&self.ssh.remote_path, &self.ssh.nerlnet_command)
    }

    /// Validate the settings as they will be used (Ok carries warnings).
    pub fn validate(&self, target: &SshTarget) -> Result<Vec<String>, String> {
        let warnings = target.validate()?;
        self.remote_nerlnet().validate()?;
        if self.ssh.upload.chunk_kib == 0 || self.ssh.upload.chunk_kib > 4096 {
            return Err("upload.chunk_kib must be 1-4096".into());
        }
        if self.ssh.upload.window == 0 || self.ssh.upload.window > 64 {
            return Err("upload.window must be 1-64".into());
        }
        Ok(warnings)
    }
}

/// Everything the run controller needs to drive a remote bridge.
#[derive(Clone, Debug)]
pub struct RemoteSpec {
    pub target: SshTarget,
    pub nerlnet: RemoteNerlnet,
    pub settings: SshSettings,
    /// This computer's repository (relative model paths resolve against it, as in local runs).
    pub repo: std::path::PathBuf,
}

impl RemoteSpec {
    /// `ssh … -- user@host "sh -c '…' nerlnet-bridge <args>"`.
    pub fn command(&self, bridge_args: &[&str]) -> std::process::Command {
        self.target
            .controller_command(&self.nerlnet.remote_command(bridge_args))
    }

    /// The bridge command line for the console (no secrets in it).
    pub fn describe(&self, bridge_args: &[&str]) -> String {
        self.target.describe(
            &self
                .target
                .controller_args(&self.nerlnet.remote_command(bridge_args)),
        )
    }
}

/// `nerlnet bridge <args>` on the host in one ssh call (`runs --json`, `kill <id>`, `gc`):
/// the JSON object it prints, or the ssh failure explained.
pub fn admin(
    spec: &RemoteSpec,
    args: &[&str],
    timeout: std::time::Duration,
) -> Result<serde_json::Value, String> {
    let ssh_args = spec
        .target
        .controller_args(&spec.nerlnet.remote_command(args));
    let refs: Vec<&str> = ssh_args.iter().map(String::as_str).collect();
    let program = spec.target.program.to_string_lossy().into_owned();
    let (code, out, err) = crate::proc::run_capture(&program, &refs, None, timeout)
        .ok_or_else(|| format!("cannot run {program}"))?;
    let parsed = out
        .lines()
        .rev()
        .find_map(|l| serde_json::from_str::<serde_json::Value>(l.trim()).ok());
    match parsed {
        Some(v) if code == 0 => Ok(v),
        Some(v) if v.get("error").is_some() => Err(format!(
            "{} {}",
            v["error"].as_str().unwrap_or(""),
            v["hint"].as_str().unwrap_or("")
        )
        .trim()
        .to_string()),
        _ => {
            let e = ssh_errors::error_for(Some(code), &err, &spec.target);
            Err(format!("{} – {}", e.message, e.hint))
        }
    }
}

/// The run id of a local run folder on the remote host: the folder name
/// reduced to the allowed characters, plus a random suffix.
pub fn run_id_for(dir: &std::path::Path) -> String {
    let name = dir
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_default();
    let mut base: String = name
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || "._-".contains(c) {
                c
            } else {
                '_'
            }
        })
        .collect();
    base = base.trim_start_matches(['.', '_', '-']).to_string();
    base.truncate(80);
    if base.is_empty() {
        base = "run".into();
    }
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.subsec_nanos())
        .unwrap_or(0);
    format!("{base}-{:06x}", (nanos ^ std::process::id()) & 0xff_ffff)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn untouched_settings_are_not_written() {
        let c = ControllerSettings::default();
        assert!(c.is_default());
        let parsed: ControllerSettings =
            serde_json::from_str(r#"{"mode":"ssh","ssh":{"host":"h"}}"#).unwrap();
        assert!(parsed.is_remote());
        assert_eq!(parsed.ssh.port, 22);
        assert_eq!(parsed.ssh.upload.window, 8);
        assert_eq!(parsed.ssh.retention.keep_runs, 10);
        let strict: SshSettings =
            serde_json::from_str(r#"{"host_key_policy":"strict","csv_location":"remote"}"#)
                .unwrap();
        assert_eq!(strict.host_key_policy, HostKeyPolicy::Strict);
        assert_eq!(strict.csv_location, CsvLocation::Remote);
    }

    #[test]
    fn controller_url() {
        let mut c = ControllerSettings::default();
        c.apply_url("ssh://pi@edge-1:2222").unwrap();
        assert!(c.is_remote());
        assert_eq!(
            (c.ssh.user.as_str(), c.ssh.host.as_str(), c.ssh.port),
            ("pi", "edge-1", 2222)
        );
        c.apply_url("ssh://10.0.0.5").unwrap();
        assert_eq!(
            (c.ssh.user.as_str(), c.ssh.host.as_str(), c.ssh.port),
            ("", "10.0.0.5", 22)
        );
        c.apply_url("ssh://me@[fe80::1]:22").unwrap();
        assert_eq!(c.ssh.host, "[fe80::1]");
        for bad in [
            "edge-1",
            "ssh://-oProxyCommand=x",
            "ssh://h:0",
            "ssh://h:x",
            "ssh://a b",
        ] {
            assert!(
                ControllerSettings::default().apply_url(bad).is_err(),
                "{bad}"
            );
        }
    }

    #[test]
    fn target_defaults_come_from_the_main_server_device() {
        let dev = DeviceLaunch {
            ssh_user: "pi".into(),
            ssh_port: 2200,
            ssh_key: "/k".into(),
            ..Default::default()
        };
        let c = ControllerSettings {
            mode: ControllerMode::Ssh,
            ..Default::default()
        };
        let t = c.target(Some(("10.0.0.5", &dev)));
        assert_eq!(
            (t.host.as_str(), t.port, t.user.as_str(), t.key.as_str()),
            ("10.0.0.5", 2200, "pi", "/k")
        );
        let mut c2 = c.clone();
        c2.ssh.host = "gpu-box".into();
        c2.ssh.user = "me".into();
        let t = c2.target(Some(("10.0.0.5", &dev)));
        assert_eq!(
            (t.host.as_str(), t.port, t.user.as_str()),
            ("gpu-box", 22, "me")
        );
    }

    #[test]
    fn run_ids_are_valid() {
        let id = run_id_for(std::path::Path::new("/r/20261224-120000_my exp_lr=0.1"));
        assert!(ssh::valid_run_id(&id), "{id}");
        assert!(id.starts_with("20261224-120000_my_exp_lr_0.1-"));
        assert!(ssh::valid_run_id(&run_id_for(std::path::Path::new("/"))));
    }
}
