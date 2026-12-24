//! User preferences, persisted through eframe storage.

use serde::{Deserialize, Serialize};
use std::path::PathBuf;

pub const STORAGE_KEY: &str = "nerldesigner.settings";

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(default)]
pub struct Settings {
    pub dark: bool,
    pub ui_scale: f32,
    /// Write `_doc_*` keys into worker entries (as NerlPlanner does by default).
    pub documentation: bool,
    /// Root of the NErlNet checkout used by the Run panel.
    pub nerlnet_root: String,
    pub recent: Vec<PathBuf>,
    pub show_minimap: bool,
    pub show_legend: bool,
    /// Disable pulses, flowing particles and other decorative motion.
    pub reduce_motion: bool,
    /// The first-cluster checklist of the Overview page was hidden.
    pub hide_welcome: bool,
}

impl Default for Settings {
    fn default() -> Self {
        Settings {
            dark: true,
            ui_scale: 1.0,
            documentation: true,
            nerlnet_root: detect_nerlnet_root().map(|p| p.display().to_string()).unwrap_or_default(),
            recent: Vec::new(),
            show_minimap: true,
            show_legend: true,
            reduce_motion: false,
            hide_welcome: false,
        }
    }
}

impl Settings {
    pub fn add_recent(&mut self, p: PathBuf) {
        self.recent.retain(|x| x != &p);
        self.recent.insert(0, p);
        self.recent.truncate(8);
    }
}

/// Find the NErlNet checkout: `$NERLNET_HOME`, `$NERLNET_PATH`, the
/// ancestors of the executable and of the working directory, then the
/// per-user install record (see `nerl_model::install`).
pub fn detect_nerlnet_root() -> Option<PathBuf> {
    nerl_model::install::find_nerlnet_home()
}
