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

/// Find a NErlNet checkout: walk up from the executable and the working
/// directory looking for `NerlnetRun.sh`, then try the install location.
pub fn detect_nerlnet_root() -> Option<PathBuf> {
    if let Some(home) = std::env::var_os("NERLNET_HOME").map(PathBuf::from) {
        if home.join("NerlnetRun.sh").is_file() {
            return Some(home);
        }
    }
    let mut starts: Vec<PathBuf> = Vec::new();
    if let Ok(exe) = std::env::current_exe() {
        starts.push(exe);
    }
    if let Ok(cwd) = std::env::current_dir() {
        starts.push(cwd);
    }
    for s in starts {
        for dir in s.ancestors() {
            if dir.join("NerlnetRun.sh").is_file() {
                return Some(dir.to_path_buf());
            }
        }
    }
    let install = PathBuf::from("/usr/local/lib/nerlnet-lib/NErlNet");
    install.join("NerlnetRun.sh").is_file().then_some(install)
}
