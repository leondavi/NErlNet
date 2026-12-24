//! Per-user application settings (`~/.config/nerlworld/settings.json`).

use serde::{Deserialize, Serialize};
use std::path::PathBuf;

const MAX_RECENT: usize = 8;

fn default_true() -> bool {
    true
}

/// Settings that follow the user across workspaces.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct AppSettings {
    /// NErlNet checkout (auto-detected when unset).
    #[serde(default)]
    pub repo_path: Option<PathBuf>,
    /// Interpreter for the bridge (auto-detected when unset).
    #[serde(default)]
    pub python: Option<PathBuf>,
    #[serde(default = "default_true")]
    pub dark_mode: bool,
    #[serde(default)]
    pub recent_workspaces: Vec<PathBuf>,
    #[serde(default = "default_true")]
    pub show_splash: bool,
    /// Freeze decorative animations (glow pulses, particles, drifting grid).
    #[serde(default)]
    pub reduce_motion: bool,
    /// File whose first line is the cluster token (devices started with
    /// `NERLNET_TOKEN`); used when neither `NERLNET_TOKEN` nor
    /// `NERLNET_TOKEN_FILE` is set. Only the path is stored, never the secret.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub token_file: Option<PathBuf>,
    /// The first-run checklist of the Workspace step was hidden.
    #[serde(default)]
    pub hide_welcome: bool,
}

impl Default for AppSettings {
    fn default() -> Self {
        AppSettings {
            repo_path: None,
            python: None,
            dark_mode: true,
            recent_workspaces: Vec::new(),
            show_splash: true,
            reduce_motion: false,
            token_file: None,
            hide_welcome: false,
        }
    }
}

impl AppSettings {
    fn file() -> PathBuf {
        crate::paths::config_dir().join("settings.json")
    }

    /// Load settings; a missing or corrupt file yields defaults.
    pub fn load() -> AppSettings {
        std::fs::read_to_string(Self::file())
            .ok()
            .and_then(|t| serde_json::from_str(&t).ok())
            .unwrap_or_default()
    }

    pub fn save(&self) -> Result<(), String> {
        let text = serde_json::to_string_pretty(self).map_err(|e| e.to_string())?;
        crate::config::write_atomic(&Self::file(), &text)
    }

    /// Move `dir` to the front of the recent-workspaces list.
    pub fn remember_workspace(&mut self, dir: PathBuf) {
        self.recent_workspaces.retain(|d| d != &dir);
        self.recent_workspaces.insert(0, dir);
        self.recent_workspaces.truncate(MAX_RECENT);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recent_list_is_deduplicated_and_bounded() {
        let mut s = AppSettings::default();
        for i in 0..12 {
            s.remember_workspace(PathBuf::from(format!("/w{i}")));
        }
        s.remember_workspace(PathBuf::from("/w5"));
        assert_eq!(s.recent_workspaces.len(), MAX_RECENT);
        assert_eq!(s.recent_workspaces[0], PathBuf::from("/w5"));
        assert_eq!(
            s.recent_workspaces
                .iter()
                .filter(|p| p.ends_with("w5"))
                .count(),
            1
        );
    }

    #[test]
    fn tolerant_parsing() {
        let s: AppSettings = serde_json::from_str(r#"{"dark_mode": false, "future": 1}"#).unwrap();
        assert!(!s.dark_mode);
        assert!(s.show_splash);
    }
}
