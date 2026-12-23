//! The Nerlnet daemon (`./NerlnetRun.sh daemon …`): commands for local and
//! SSH devices, and parsing of its log lines.

use crate::cluster::manager::{remote_run, ssh_args};
use crate::console::Level;
use crate::workspace::DeviceLaunch;
use std::path::Path;
use std::process::Command;

/// Exit code of `daemon status` when Nerlnet is stopped.
pub const STATUS_STOPPED: i32 = 3;

/// Daemon actions exposed in the Monitor.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Action {
    Start,
    Stop,
    Restart,
    Status,
    Logs(u32),
}

impl Action {
    pub fn args(self) -> Vec<String> {
        match self {
            Action::Start => vec!["daemon".into(), "start".into()],
            Action::Stop => vec!["daemon".into(), "stop".into()],
            Action::Restart => vec!["daemon".into(), "restart".into()],
            Action::Status => vec!["daemon".into(), "status".into()],
            Action::Logs(n) => vec!["daemon".into(), "logs".into(), "-n".into(), n.to_string()],
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Action::Start => "start",
            Action::Stop => "stop",
            Action::Restart => "restart",
            Action::Status => "status",
            Action::Logs(_) => "logs",
        }
    }
}

/// Command running the action on this machine.
pub fn local(repo: &Path, action: Action) -> Command {
    let mut c = Command::new("bash");
    c.arg(repo.join("NerlnetRun.sh"))
        .args(action.args())
        .current_dir(repo)
        .env("NO_COLOR", "1");
    c
}

/// Command running the action on a remote device over SSH (no TTY).
pub fn remote(ip: &str, cfg: &DeviceLaunch, action: Action) -> Command {
    let remote = format!(
        "NO_COLOR=1; export NO_COLOR; {}",
        remote_run(cfg, &action.args().join(" "))
    );
    let mut c = Command::new("ssh");
    c.args(ssh_args(ip, cfg, &remote, false));
    c
}

/// One parsed log line.
#[derive(Clone, Debug, PartialEq)]
pub struct LogEntry {
    pub timestamp: Option<String>,
    pub level: Level,
    pub text: String,
}

/// Parse a daemon log line: Erlang logger lines look like
/// `2026-12-23T10:00:00.123456+02:00 info: Nerlnet version 1.7.0`; crash
/// reports (`=ERROR REPORT====`) and script banners are recognised too.
pub fn parse_line(line: &str) -> LogEntry {
    let line = crate::proc::strip_ansi(line);
    let trimmed = line.trim_end();
    let (timestamp, rest) = match trimmed.split_once(' ') {
        Some((first, rest))
            if first.len() >= 19
                && first.as_bytes().get(4) == Some(&b'-')
                && first.contains('T') =>
        {
            (Some(first.to_string()), rest)
        }
        _ => (None, trimmed),
    };
    let lower = rest.to_ascii_lowercase();
    // "level: text" – only when a ':' follows the level word
    let leveled = rest.split_once(':').and_then(|(word, text)| {
        let level = match word.trim().to_ascii_lowercase().as_str() {
            "debug" => Level::Debug,
            "info" | "notice" => Level::Info,
            "warning" | "warn" => Level::Warn,
            "error" | "critical" | "alert" | "emergency" => Level::Error,
            _ => return None,
        };
        Some((level, text.trim_start()))
    });
    let (level, text) = match leveled {
        Some(x) => x,
        None if lower.starts_with("=error report") || lower.starts_with("=crash report") => {
            (Level::Error, rest)
        }
        None if lower.starts_with("=warning report") => (Level::Warn, rest),
        None => (Level::guess(rest), rest),
    };
    LogEntry {
        timestamp,
        level,
        text: text.to_string(),
    }
}

/// Events worth putting on the Monitor timeline, recognised in log text.
pub fn classify_event(text: &str) -> Option<&'static str> {
    let t = text.to_ascii_lowercase();
    if t.contains("initiator listener started") {
        Some("initiator ready")
    } else if t.contains("init payload received") {
        Some("configs received")
    } else if t.contains("timeout") && t.contains("nif") {
        Some("worker NIF timeout")
    } else if t.contains("phase") && (t.contains("training") || t.contains("prediction")) {
        Some("phase change")
    } else if t.contains("casting") {
        Some("casting")
    } else if t.contains("crash") || t.contains("error report") {
        Some("crash")
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_logger_lines() {
        let e = parse_line("2026-12-23T10:00:00.123456+02:00 info: Nerlnet version 1.7.0");
        assert_eq!(
            e.timestamp.as_deref(),
            Some("2026-12-23T10:00:00.123456+02:00")
        );
        assert_eq!(
            (e.level, e.text.as_str()),
            (Level::Info, "Nerlnet version 1.7.0")
        );
        let w = parse_line("2026-12-23T10:00:01+02:00 warning: worker w1 slow");
        assert_eq!(w.level, Level::Warn);
        assert_eq!(
            parse_line("=ERROR REPORT==== 23-Dec-2026::10:00:00 ===").level,
            Level::Error
        );
        let plain = parse_line("\u{1b}[1m[NERLNET-RUN]\u{1b}[0m starting");
        assert_eq!(
            (plain.timestamp, plain.text.as_str()),
            (None, "[NERLNET-RUN] starting")
        );
    }

    #[test]
    fn classifies_events_and_builds_commands() {
        assert_eq!(
            classify_event("Initiator listener started"),
            Some("initiator ready")
        );
        assert_eq!(
            classify_event("NIF call timeout on w2"),
            Some("worker NIF timeout")
        );
        assert_eq!(classify_event("hello"), None);
        // a bare level word or leading spaces never panic and keep the text
        for line in [
            "Error",
            "error",
            "  info: indented",
            "warning",
            "",
            " ",
            "info:",
            "é: x",
            "Error happened",
        ] {
            let e = parse_line(line);
            assert!(!e.text.contains('\u{0}'), "{line:?}");
        }
        assert_eq!(parse_line("Error").text, "Error");
        assert_eq!(parse_line("  info: indented").text, "indented");
        assert_eq!(parse_line("  info: indented").level, Level::Info);
        assert_eq!(parse_line("info:").text, "");
        assert_eq!(
            parse_line("2026-12-23T10:00:00.1+02:00 Error").text,
            "Error"
        );
        assert_eq!(
            Action::Logs(200).args(),
            vec!["daemon", "logs", "-n", "200"]
        );
        let c = remote(
            "10.0.0.2",
            &DeviceLaunch {
                ssh_user: "pi".into(),
                ..Default::default()
            },
            Action::Status,
        );
        let args: Vec<String> = c
            .get_args()
            .map(|a| a.to_string_lossy().to_string())
            .collect();
        assert!(args
            .last()
            .unwrap()
            .ends_with("\"$HOME/.local/bin/nerlnet\" run daemon status"));
        assert!(args.contains(&"pi@10.0.0.2".to_string()));
        let c = remote(
            "10.0.0.2",
            &DeviceLaunch {
                remote_path: "/srv/nerlnet".into(),
                ..Default::default()
            },
            Action::Status,
        );
        let last = c.get_args().last().unwrap().to_string_lossy().to_string();
        assert!(
            last.ends_with("cd /srv/nerlnet && ./NerlnetRun.sh daemon status"),
            "{last}"
        );
    }
}
