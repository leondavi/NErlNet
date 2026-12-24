//! The one place that builds `ssh` command lines: device bring-up (Cluster,
//! Monitor) and the remote controller (the bridge on the main server's host).
//!
//! Every value that reaches the command line is validated first: host, user and
//! jump host are tokens without whitespace, control characters or a leading
//! `-`, and `--` always separates the options from the destination. Secrets
//! never go on the command line (the cluster token travels over the bridge's
//! stdin); BatchMode is always on, so ssh never asks for a password.

use crate::workspace::DeviceLaunch;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Host key policy of the remote controller.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum HostKeyPolicy {
    /// Trust the key of a host seen for the first time (`StrictHostKeyChecking=accept-new`);
    /// a changed key still fails.
    #[default]
    AcceptNew,
    /// Only hosts already in known_hosts (`StrictHostKeyChecking=yes`).
    Strict,
}

impl HostKeyPolicy {
    pub fn option(self) -> &'static str {
        match self {
            HostKeyPolicy::AcceptNew => "StrictHostKeyChecking=accept-new",
            HostKeyPolicy::Strict => "StrictHostKeyChecking=yes",
        }
    }
}

/// Where and how to reach a host over SSH.
#[derive(Clone, Debug, PartialEq)]
pub struct SshTarget {
    pub host: String,
    pub port: u16,
    /// Empty: ssh's default (the ssh config's `User`, else the local user name).
    pub user: String,
    /// Private key (`-i`, `~` expanded); empty: the agent / ssh config.
    pub key: String,
    /// `ProxyJump` value (`[user@]host[:port]`, comma separated); empty: direct.
    pub jump: String,
    pub connect_timeout_s: u32,
    pub keepalive_interval_s: u32,
    pub keepalive_count_max: u32,
    pub host_key: HostKeyPolicy,
    /// The ssh program (tests put a fake ssh here).
    pub program: PathBuf,
}

impl Default for SshTarget {
    fn default() -> Self {
        SshTarget {
            host: String::new(),
            port: 22,
            user: String::new(),
            key: String::new(),
            jump: String::new(),
            connect_timeout_s: 10,
            keepalive_interval_s: 15,
            keepalive_count_max: 4,
            host_key: HostKeyPolicy::AcceptNew,
            program: PathBuf::from("ssh"),
        }
    }
}

fn bad_char(c: char) -> bool {
    c.is_whitespace() || c.is_control() || c == '\'' || c == '"' || c == '\\' || c == '`'
}

/// A host name, IPv4 or bracketed IPv6 address.
pub fn validate_host(host: &str) -> Result<(), String> {
    let h = host;
    if h.is_empty() {
        return Err("the SSH host is empty".into());
    }
    if h.starts_with('-') {
        return Err(format!("SSH host '{h}' must not start with '-'"));
    }
    let ok = |c: char| c.is_ascii_alphanumeric() || "._-:[]%".contains(c);
    if h.len() > 255 || !h.chars().all(ok) {
        return Err(format!(
            "SSH host '{h}' may only hold a host name or address (letters, digits, '.', '-', '_', ':', '[]')"
        ));
    }
    Ok(())
}

/// A remote user name (empty is allowed: ssh picks the default).
pub fn validate_user(user: &str) -> Result<(), String> {
    let u = user;
    if u.starts_with('-') {
        return Err(format!("SSH user '{u}' must not start with '-'"));
    }
    if u.len() > 64
        || u.chars()
            .any(|c| bad_char(c) || c == '@' || c == ':' || c == '/')
    {
        return Err(format!(
            "SSH user '{u}' may not contain spaces, quotes, '@', ':' or '/'"
        ));
    }
    Ok(())
}

/// `ProxyJump`: `[user@]host[:port]` entries separated by commas.
pub fn validate_jump(jump: &str) -> Result<(), String> {
    let j = jump.trim();
    if j.is_empty() {
        return Ok(());
    }
    let ok_char = |c: char| c.is_ascii_alphanumeric() || "._@:%[]-".contains(c);
    for part in j.split(',') {
        if part.is_empty() || part.starts_with('-') || !part.chars().all(ok_char) {
            return Err(format!(
                "jump host '{j}' must be [user@]host[:port] entries separated by commas"
            ));
        }
    }
    Ok(())
}

/// A remote path or command used as a shell word (`remote_path`, `nerlnet_command`):
/// no newline, quote or backslash (they would not survive every login shell).
pub fn validate_remote_word(what: &str, value: &str) -> Result<(), String> {
    if value.len() > 1024
        || value
            .chars()
            .any(|c| c.is_control() || "'\"\\`".contains(c))
    {
        return Err(format!(
            "{what} '{value}' may not contain quotes, backslashes or control characters"
        ));
    }
    Ok(())
}

/// Run ids name the remote work directory: `^[A-Za-z0-9][A-Za-z0-9._-]{0,95}$`.
pub fn valid_run_id(id: &str) -> bool {
    let mut chars = id.chars();
    matches!(chars.next(), Some(c) if c.is_ascii_alphanumeric())
        && id.len() <= 96
        && chars.all(|c| c.is_ascii_alphanumeric() || "._-".contains(c))
}

/// `~/x` -> `$HOME/x` (for local key files).
pub fn expand_home(p: &str) -> PathBuf {
    let p = p.trim();
    if let Some(rest) = p.strip_prefix("~/") {
        crate::paths::home_dir().join(rest)
    } else if p == "~" {
        crate::paths::home_dir()
    } else {
        PathBuf::from(p)
    }
}

impl SshTarget {
    /// The target NerlWorld uses for a device's bring-up (`DeviceLaunch` SSH fields).
    pub fn for_device(ip: &str, cfg: &DeviceLaunch) -> SshTarget {
        let host = if cfg.ssh_host.trim().is_empty() {
            ip.trim()
        } else {
            cfg.ssh_host.trim()
        };
        SshTarget {
            host: host.to_string(),
            port: cfg.ssh_port,
            user: cfg.ssh_user.trim().to_string(),
            key: cfg.ssh_key.trim().to_string(),
            jump: cfg.ssh_jump.trim().to_string(),
            connect_timeout_s: 8,
            ..Default::default()
        }
    }

    /// Check every field; Ok carries warnings (e.g. a key readable by others).
    pub fn validate(&self) -> Result<Vec<String>, String> {
        validate_host(&self.host)?;
        validate_user(&self.user)?;
        validate_jump(&self.jump)?;
        if self.port == 0 {
            return Err("the SSH port must be 1-65535".into());
        }
        let mut warnings = Vec::new();
        if !self.key.trim().is_empty() {
            let key = expand_home(&self.key);
            let Ok(meta) = std::fs::metadata(&key) else {
                return Err(format!("SSH key {} not found", key.display()));
            };
            if !meta.is_file() {
                return Err(format!("SSH key {} is not a file", key.display()));
            }
            use std::os::unix::fs::PermissionsExt;
            if meta.permissions().mode() & 0o077 != 0 {
                warnings.push(format!(
                    "SSH key {} is readable by other users (ssh refuses it): chmod 600 {}",
                    key.display(),
                    key.display()
                ));
            }
        }
        Ok(warnings)
    }

    /// `user@host` (or `host`).
    pub fn destination(&self) -> String {
        let host = self.host.trim();
        if self.user.trim().is_empty() {
            host.to_string()
        } else {
            format!("{}@{host}", self.user.trim())
        }
    }

    /// `user@host:port` for messages.
    pub fn label(&self) -> String {
        if self.port == 22 {
            self.destination()
        } else {
            format!("{}:{}", self.destination(), self.port)
        }
    }

    fn port_key_jump(&self, a: &mut Vec<String>, identities_only: bool) {
        if self.port != 22 {
            a.push("-p".into());
            a.push(self.port.to_string());
        }
        if !self.key.trim().is_empty() {
            a.push("-i".into());
            a.push(self.key.trim().to_string()); // ssh expands a leading ~ itself
            if identities_only {
                a.push("-o".into());
                a.push("IdentitiesOnly=yes".into());
            }
        }
        if !self.jump.trim().is_empty() {
            a.push("-o".into());
            a.push(format!("ProxyJump={}", self.jump.trim()));
        }
    }

    /// Hardened arguments of a remote-controller connection running `remote`
    /// (one string, parsed by the remote login shell): no TTY, no X11, agent
    /// or port forwarding, batch mode, keepalives.
    pub fn controller_args(&self, remote: &str) -> Vec<String> {
        let mut a: Vec<String> = vec!["-T".into(), "-x".into()];
        for opt in [
            "BatchMode=yes".to_string(),
            format!("ConnectTimeout={}", self.connect_timeout_s.max(1)),
            format!("ServerAliveInterval={}", self.keepalive_interval_s.max(1)),
            format!("ServerAliveCountMax={}", self.keepalive_count_max.max(1)),
            self.host_key.option().to_string(),
            "ClearAllForwardings=yes".to_string(),
            "ForwardAgent=no".to_string(),
        ] {
            a.push("-o".into());
            a.push(opt);
        }
        self.port_key_jump(&mut a, true);
        a.push("--".into());
        a.push(self.destination());
        a.push(remote.to_string());
        a
    }

    /// Arguments of a device bring-up command (`tty` forces a pseudo terminal
    /// so that closing the connection also stops the remote process).
    pub fn device_args(&self, remote: &str, tty: bool) -> Vec<String> {
        let mut a: Vec<String> = Vec::new();
        if tty {
            a.push("-tt".into());
        }
        for opt in [
            "BatchMode=yes".to_string(),
            format!("ConnectTimeout={}", self.connect_timeout_s.max(1)),
            "StrictHostKeyChecking=accept-new".to_string(),
            format!("ServerAliveInterval={}", self.keepalive_interval_s.max(1)),
        ] {
            a.push("-o".into());
            a.push(opt);
        }
        self.port_key_jump(&mut a, false);
        a.push("--".into());
        a.push(self.destination());
        a.push(remote.to_string());
        a
    }

    /// `ssh <controller_args>` as a command.
    pub fn controller_command(&self, remote: &str) -> Command {
        let mut cmd = Command::new(&self.program);
        cmd.args(self.controller_args(remote));
        cmd
    }

    /// The command line as text for logs (no secrets ever appear in it).
    pub fn describe(&self, args: &[String]) -> String {
        let mut parts = vec![self.program.to_string_lossy().into_owned()];
        parts.extend(args.iter().map(|a| shell_quote(a)));
        parts.join(" ")
    }
}

/// Single-quote a value for a POSIX shell.
pub fn shell_quote(s: &str) -> String {
    if !s.is_empty()
        && s.chars()
            .all(|c| c.is_ascii_alphanumeric() || "/._-~:=@%+,".contains(c))
    {
        return s.to_string();
    }
    format!("'{}'", s.replace('\'', "'\\''"))
}

/// How the remote host starts the bridge.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RemoteNerlnet {
    /// The `nerlnet` on PATH, else `~/.local/bin/nerlnet` (the per-user install).
    Auto,
    /// A checkout: `<path>/bin/nerlnet` (a leading `~/` is relative to the home directory).
    Checkout(String),
    /// An explicit command (`/opt/x/bin/nerlnet`).
    Command(String),
}

impl RemoteNerlnet {
    pub fn from_settings(remote_path: &str, nerlnet_command: &str) -> RemoteNerlnet {
        if !nerlnet_command.trim().is_empty() {
            RemoteNerlnet::Command(nerlnet_command.trim().to_string())
        } else if !remote_path.trim().is_empty() {
            let p = remote_path.trim();
            let p = p.strip_prefix("~/").unwrap_or(p);
            RemoteNerlnet::Checkout(if p.is_empty() { ".".into() } else { p.into() })
        } else {
            RemoteNerlnet::Auto
        }
    }

    pub fn validate(&self) -> Result<(), String> {
        match self {
            RemoteNerlnet::Auto => Ok(()),
            RemoteNerlnet::Checkout(p) => validate_remote_word("remote Nerlnet folder", p),
            RemoteNerlnet::Command(c) => validate_remote_word("remote nerlnet command", c),
        }
    }

    /// The one-line remote command: `sh -c '<script>' nerlnet-bridge [<path>] <args>`.
    /// The script never contains a single quote or backslash, and the arguments
    /// are validated tokens, so it reads the same in sh, bash, zsh, fish and csh.
    pub fn remote_command(&self, bridge_args: &[&str]) -> String {
        let (script, lead): (&str, Option<&str>) = match self {
            RemoteNerlnet::Auto => (
                "if command -v nerlnet >/dev/null 2>&1; then exec nerlnet bridge \"$@\"; elif [ -x \"$HOME/.local/bin/nerlnet\" ]; then exec \"$HOME/.local/bin/nerlnet\" bridge \"$@\"; else echo \"nerlnet not found on $(hostname)\" >&2; exit 127; fi",
                None,
            ),
            RemoteNerlnet::Checkout(p) => (
                "cd \"$1\" && shift && exec ./bin/nerlnet bridge \"$@\"",
                Some(p.as_str()),
            ),
            RemoteNerlnet::Command(c) => ("p=\"$1\"; shift; exec \"$p\" bridge \"$@\"", Some(c.as_str())),
        };
        let mut out = format!("sh -c '{script}' nerlnet-bridge");
        for a in lead.into_iter().chain(bridge_args.iter().copied()) {
            out.push(' ');
            out.push_str(&shell_quote(a));
        }
        out
    }
}

/// Is `p` an absolute path whose file exists (used for ssh program overrides in tests).
pub fn program_exists(p: &Path) -> bool {
    if p.components().count() > 1 {
        p.is_file()
    } else {
        crate::paths::which(&p.to_string_lossy()).is_some()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn target() -> SshTarget {
        SshTarget {
            host: "edge-1".into(),
            port: 2222,
            user: "pi".into(),
            ..Default::default()
        }
    }

    #[test]
    fn controller_arguments_are_hardened_and_end_with_the_destination() {
        let mut t = target();
        t.jump = "bastion@gw:2200".into();
        t.host_key = HostKeyPolicy::Strict;
        let a = t.controller_args("sh -c 'x' nerlnet-bridge");
        assert_eq!(&a[..2], ["-T", "-x"]);
        for opt in [
            "BatchMode=yes",
            "ConnectTimeout=10",
            "ServerAliveInterval=15",
            "ServerAliveCountMax=4",
            "StrictHostKeyChecking=yes",
            "ClearAllForwardings=yes",
            "ForwardAgent=no",
            "ProxyJump=bastion@gw:2200",
        ] {
            assert!(
                a.windows(2).any(|w| w == ["-o", opt]),
                "{opt} missing in {a:?}"
            );
        }
        assert!(a.windows(2).any(|w| w == ["-p", "2222"]));
        let n = a.len();
        assert_eq!(&a[n - 3..], ["--", "pi@edge-1", "sh -c 'x' nerlnet-bridge"]);
        assert!(!a.iter().any(|x| x == "-tt"));
    }

    #[test]
    fn identities_only_comes_with_a_key() {
        let mut t = target();
        t.key = "~/.ssh/id_ed25519".into();
        let a = t.controller_args("true");
        let i = a.iter().position(|x| x == "-i").unwrap();
        assert_eq!(a[i + 1], "~/.ssh/id_ed25519");
        assert!(a.windows(2).any(|w| w == ["-o", "IdentitiesOnly=yes"]));
        assert!(!target()
            .controller_args("true")
            .iter()
            .any(|x| x == "IdentitiesOnly=yes"));
    }

    #[test]
    fn validation_refuses_option_injection_and_odd_values() {
        for bad in [
            "",
            "-oProxyCommand=x",
            "a b",
            "host;rm",
            "u@h",
            "h\n",
            "a'b",
            "a,b",
        ] {
            assert!(validate_host(bad).is_err(), "{bad:?}");
        }
        for ok in ["edge-1", "10.0.0.5", "[fe80::1]", "node.lan"] {
            assert!(validate_host(ok).is_ok(), "{ok}");
        }
        for bad in ["-l", "a b", "a@b", "x:y"] {
            assert!(validate_user(bad).is_err(), "{bad:?}");
        }
        assert!(validate_user("").is_ok());
        for bad in ["-J x", "a b", "a,,b", "x;y", "a,-b"] {
            assert!(validate_jump(bad).is_err(), "{bad:?}");
        }
        assert!(validate_jump("me@gw:2200,gw2").is_ok());
        let mut t = target();
        t.port = 0;
        assert!(t.validate().is_err());
        let mut t = target();
        t.key = "/definitely/missing/key".into();
        assert!(t.validate().unwrap_err().contains("not found"));
        for bad in ["a'b", "a\\b", "a\nb", "a\"b"] {
            assert!(validate_remote_word("x", bad).is_err(), "{bad:?}");
        }
    }

    #[test]
    fn a_key_readable_by_others_is_a_warning() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let key = dir.path().join("id");
        std::fs::write(&key, "k").unwrap();
        std::fs::set_permissions(&key, std::fs::Permissions::from_mode(0o644)).unwrap();
        let mut t = target();
        t.key = key.display().to_string();
        assert_eq!(t.validate().unwrap().len(), 1);
        std::fs::set_permissions(&key, std::fs::Permissions::from_mode(0o600)).unwrap();
        assert!(t.validate().unwrap().is_empty());
    }

    #[test]
    fn run_ids() {
        assert!(valid_run_id("20261224-120000_mnist_lr0.01-ab12"));
        for bad in ["", "-x", ".x", "a/b", "a b", &"x".repeat(97)] {
            assert!(!valid_run_id(bad), "{bad:?}");
        }
    }

    #[test]
    fn remote_commands_quote_arguments_and_keep_the_script_quote_free() {
        let auto = RemoteNerlnet::from_settings("", "");
        let c = auto.remote_command(&["probe", "--json"]);
        assert!(c.starts_with("sh -c 'if command -v nerlnet"));
        assert!(c.ends_with("' nerlnet-bridge probe --json"));
        let checkout = RemoteNerlnet::from_settings("~/my nerlnet", "");
        assert_eq!(checkout, RemoteNerlnet::Checkout("my nerlnet".into()));
        let c = checkout.remote_command(&[]);
        assert!(c.ends_with("nerlnet-bridge 'my nerlnet'"), "{c}");
        let cmd = RemoteNerlnet::from_settings("/x", "/opt/n/bin/nerlnet");
        assert!(cmd
            .remote_command(&["probe"])
            .ends_with("nerlnet-bridge /opt/n/bin/nerlnet probe"));
        for r in [auto, checkout, cmd] {
            let script = r.remote_command(&[]);
            let inner = script.split('\'').nth(1).unwrap();
            assert!(!inner.contains('\\'), "{inner}");
        }
        assert!(RemoteNerlnet::Checkout("a'b".into()).validate().is_err());
    }

    /// The generated remote command runs in a real POSIX shell like a login shell would
    /// (a checkout path with a space, arguments passed through).
    #[test]
    fn remote_command_runs_in_sh() {
        let dir = tempfile::tempdir().unwrap();
        let checkout = dir.path().join("my nerlnet");
        std::fs::create_dir_all(checkout.join("bin")).unwrap();
        let nerlnet = checkout.join("bin/nerlnet");
        std::fs::write(&nerlnet, "#!/bin/sh\necho \"args:$*\"\n").unwrap();
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&nerlnet, std::fs::Permissions::from_mode(0o755)).unwrap();
        let remote = RemoteNerlnet::Checkout(checkout.display().to_string()).remote_command(&[
            "probe",
            "--bind",
            "10.0.0.5:8088",
        ]);
        let out = Command::new("sh").arg("-c").arg(&remote).output().unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout).trim(),
            "args:bridge probe --bind 10.0.0.5:8088"
        );
    }

    #[test]
    fn device_arguments_keep_the_bring_up_options() {
        let cfg = DeviceLaunch {
            ssh_user: "pi".into(),
            ssh_port: 2222,
            ssh_jump: "gw".into(),
            ..Default::default()
        };
        let t = SshTarget::for_device("10.0.0.3", &cfg);
        let a = t.device_args("true", true);
        assert_eq!(a[0], "-tt");
        assert!(a.windows(2).any(|w| w == ["-o", "ConnectTimeout=8"]));
        assert!(a.windows(2).any(|w| w == ["-o", "ProxyJump=gw"]));
        assert_eq!(&a[a.len() - 3..], ["--", "pi@10.0.0.3", "true"]);
    }

    #[test]
    fn quoting() {
        assert_eq!(shell_quote("/opt/nerlnet/NErlNet"), "/opt/nerlnet/NErlNet");
        assert_eq!(shell_quote("/my path/it's"), "'/my path/it'\\''s'");
        assert_eq!(shell_quote(""), "''");
    }
}
