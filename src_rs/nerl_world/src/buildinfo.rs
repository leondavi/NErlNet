//! Facts about this installation recorded in every run manifest
//! (gathered once, on a background thread, at start-up).

use crate::proc::run_capture;
use std::path::Path;
use std::time::Duration;

/// NerlWorld's own version.
pub const NERLWORLD_VERSION: &str = env!("CARGO_PKG_VERSION");

/// Versions and provenance of the checkout.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct BuildInfo {
    pub nerlnet_version: String,
    pub git_commit: String,
    pub git_branch: String,
    pub git_dirty: bool,
    pub host: String,
    pub os: String,
}

impl BuildInfo {
    /// Collect everything (blocking: runs `git` and `hostname`).
    pub fn collect(repo: &Path) -> BuildInfo {
        let git = |args: &[&str]| {
            run_capture("git", args, Some(repo), Duration::from_secs(5))
                .filter(|(code, _, _)| *code == 0)
                .map(|(_, out, _)| out.trim().to_string())
                .unwrap_or_default()
        };
        let host = run_capture("hostname", &[], None, Duration::from_secs(2))
            .map(|(_, o, _)| o.trim().to_string())
            .unwrap_or_default();
        BuildInfo {
            nerlnet_version: nerlnet_version(repo).unwrap_or_else(|| "unknown".into()),
            git_commit: git(&["rev-parse", "HEAD"]),
            git_branch: git(&["rev-parse", "--abbrev-ref", "HEAD"]),
            git_dirty: !git(&["status", "--porcelain", "--untracked-files=no"]).is_empty(),
            host,
            os: format!("{} {}", std::env::consts::OS, std::env::consts::ARCH),
        }
    }

    /// Short commit for display.
    pub fn short_commit(&self) -> String {
        let c: String = self.git_commit.chars().take(8).collect();
        if self.git_dirty {
            format!("{c}+dirty")
        } else {
            c
        }
    }
}

/// `NERLNET_APP_VERSION` from the Erlang application header.
pub fn nerlnet_version(repo: &Path) -> Option<String> {
    let text = std::fs::read_to_string(repo.join("src_erl/NerlnetApp/src/nerlnetApp.hrl")).ok()?;
    let line = text.lines().find(|l| l.contains("NERLNET_APP_VERSION"))?;
    let start = line.find('"')? + 1;
    let end = line[start..].find('"')? + start;
    Some(line[start..end].to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_version_from_repo() {
        let repo = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let v = nerlnet_version(&repo).unwrap();
        assert!(v.chars().next().unwrap().is_ascii_digit(), "{v}");
    }
}
