//! Canvas positions of devices and entities, saved next to the project as
//! `.nerldesigner.json` so layouts survive reopening.

use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::path::Path;

pub const FILE_NAME: &str = ".nerldesigner.json";

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct LayoutStore {
    /// `"e:<entity>"` / `"d:<device>"` → `[x, y]` in canvas coordinates.
    pub positions: BTreeMap<String, [f32; 2]>,
}

impl LayoutStore {
    pub fn load(dir: &Path) -> LayoutStore {
        std::fs::read_to_string(dir.join(FILE_NAME)).ok().and_then(|t| serde_json::from_str(&t).ok()).unwrap_or_default()
    }

    pub fn save(&self, dir: &Path) -> std::io::Result<()> {
        let text = serde_json::to_string_pretty(self).map_err(std::io::Error::other)?;
        std::fs::write(dir.join(FILE_NAME), text)
    }

    pub fn entity_key(name: &str) -> String {
        format!("e:{name}")
    }

    pub fn device_key(name: &str) -> String {
        format!("d:{name}")
    }

    pub fn get(&self, key: &str) -> Option<egui::Pos2> {
        self.positions.get(key).map(|p| egui::pos2(p[0], p[1]))
    }

    pub fn set(&mut self, key: String, p: egui::Pos2) {
        self.positions.insert(key, [p.x, p.y]);
    }

    pub fn rename(&mut self, old_key: &str, new_key: String) {
        if let Some(p) = self.positions.remove(old_key) {
            self.positions.insert(new_key, p);
        }
    }
}
