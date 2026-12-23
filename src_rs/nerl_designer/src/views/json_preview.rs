//! Read-only JSON code view: syntax highlighting, line numbers, copy button
//! (shared widget `nerl_theme::code::code_view`).

use egui::Ui;
use nerl_theme::code::{code_view, Lang};

/// Show `text` as highlighted JSON.
pub fn show(ui: &mut Ui, id: &str, text: &str, max_height: f32) {
    let mut t = text.to_string();
    code_view(ui, id, &mut t, Lang::Json, false, max_height);
}
