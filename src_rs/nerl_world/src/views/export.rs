//! Export step: what each run folder contains, one-click (re-)export of
//! figures and tidy tables, the comparison CSV, and a shareable bundle.

use super::widgets::{c, empty_state, note, path_label};
use crate::app::{NerlWorldApp, Page};
use egui::{RichText, Ui};
use nerl_theme::palette;
use nerl_theme::widgets::{card, page_header, primary_button};
use std::path::{Path, PathBuf};

/// Files of a run folder grouped by kind.
fn inventory(dir: &Path) -> Vec<(&'static str, Vec<PathBuf>)> {
    let mut groups: Vec<(&'static str, Vec<PathBuf>)> = vec![
        ("Configs", vec![]),
        ("Tables", vec![]),
        ("Figures", vec![]),
        ("Manifest & logs", vec![]),
        ("Monitoring", vec![]),
    ];
    let mut push = |i: usize, p: PathBuf| groups[i].1.push(p);
    let walk = |d: &Path| {
        std::fs::read_dir(d)
            .map(|rd| rd.flatten().map(|e| e.path()).collect::<Vec<_>>())
            .unwrap_or_default()
    };
    for p in walk(dir) {
        let name = p
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_default();
        if p.is_dir() {
            let idx = match name.as_str() {
                "configs" => Some(0),
                "figures" => Some(2),
                "monitor" => Some(4),
                _ => None,
            };
            if let Some(i) = idx {
                for f in walk(&p) {
                    push(i, f);
                }
            }
        } else if name.ends_with(".csv") {
            push(1, p);
        } else if name == "manifest.json" || name == "results.json" || name.ends_with(".log") {
            push(3, p);
        }
    }
    for g in &mut groups {
        g.1.sort();
    }
    groups
}

pub fn show(app: &mut NerlWorldApp, ui: &mut Ui) {
    let col = c(ui);
    page_header(
        ui,
        "Export",
        "Figures, tables and manifests of the selected run – ready to share",
    );
    super::results::ensure_selected(app);
    let Some(dir) = app.results.selected.clone() else {
        if empty_state(
            ui,
            nerl_theme::icons::FILE_CODE,
            "No run selected",
            "Pick a run in the Runs step first.",
            Some("Go to Runs"),
        ) {
            app.page = Page::Runs;
        }
        return;
    };
    egui::ScrollArea::vertical().auto_shrink([false, false]).show(ui, |ui| {
        card(ui, Some("Selected run"), |ui| {
            path_label(ui, &dir);
            ui.horizontal(|ui| {
                if primary_button(ui, &format!("{} Re-export figures & tables", nerl_theme::icons::FILE_CODE)).clicked() {
                    match (&app.results.record, &app.results.manifest) {
                        (Some(rec), Some(man)) => match crate::results::export::write_derived(&dir, rec, man) {
                            Ok(files) => {
                                app.toasts.ok(format!("{} written", nerl_theme::text::plural(files.len(), "file")));
                                app.last_export = Some(dir.join("figures"));
                            }
                            Err(e) => app.toasts.error(e),
                        },
                        _ => app.toasts.warn("The run is still loading – open it in Results first"),
                    }
                }
                if ui.button("Save window PNG").on_hover_text("Screenshot into figures/").clicked() {
                    super::results::screenshot(ui.ctx(), dir.join("figures"));
                    app.last_export = Some(dir.join("figures"));
                    app.toasts.info("Screenshot saved to figures/");
                }
                if ui.button("Open folder").clicked() {
                    super::widgets::open_in_os(&dir);
                }
            });
        });
        ui.add_space(8.0);
        card(ui, Some("Contents"), |ui| {
            for (kind, files) in inventory(&dir) {
                ui.horizontal(|ui| {
                    ui.label(RichText::new(kind).strong());
                    ui.label(RichText::new(nerl_theme::text::plural(files.len(), "file")).size(11.5).color(col.text_faint));
                });
                for f in files.iter().take(12) {
                    ui.horizontal(|ui| {
                        ui.add_space(12.0);
                        let name = crate::paths::relative_to(f, &dir).display().to_string();
                        if ui.link(RichText::new(name).monospace().size(11.5)).on_hover_text("Open").clicked() {
                            super::widgets::open_in_os(f);
                        }
                    });
                }
                if files.len() > 12 {
                    ui.label(RichText::new(format!("   … {} more", files.len() - 12)).size(11.0).color(col.text_faint));
                }
            }
        });
        ui.add_space(8.0);
        card(ui, Some("Comparison table"), |ui| {
            let n = app.compare.rows.len();
            if n < 2 {
                note(ui, palette::INFO, "Select at least two runs (Runs → + Compare, or a sweep in Compare) to export a comparison table.");
            } else if ui.button(format!("Export comparison of {n} runs (CSV)…")).clicked() {
                let default_dir = app.workspace.as_ref().map(|w| w.results_dir()).unwrap_or_default();
                if let Some(path) = rfd::FileDialog::new().set_directory(default_dir).set_file_name("comparison.csv").save_file() {
                    match std::fs::write(&path, crate::results::compare::comparison_csv(&app.compare.rows, app.compare.target_accuracy)) {
                        Ok(()) => {
                            app.toasts.ok(format!("Saved {}", path.display()));
                            app.last_export = Some(path);
                        }
                        Err(e) => app.toasts.error(e.to_string()),
                    }
                }
            }
        });
        if let Some(p) = &app.last_export {
            ui.add_space(6.0);
            ui.label(RichText::new(format!("Last export: {}", crate::paths::display(p))).size(11.5).color(col.text_weak));
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inventory_groups_files() {
        let tmp = tempfile::tempdir().unwrap();
        let d = tmp.path();
        std::fs::create_dir_all(d.join("configs")).unwrap();
        std::fs::create_dir_all(d.join("figures")).unwrap();
        std::fs::write(d.join("configs/dc_x.json"), "{}").unwrap();
        std::fs::write(d.join("figures/a.svg"), "").unwrap();
        std::fs::write(d.join("phase1_loss.csv"), "").unwrap();
        std::fs::write(d.join("manifest.json"), "{}").unwrap();
        let inv = inventory(d);
        let count = |k: &str| {
            inv.iter()
                .find(|(n, _)| *n == k)
                .map(|(_, f)| f.len())
                .unwrap()
        };
        assert_eq!(
            (
                count("Configs"),
                count("Tables"),
                count("Figures"),
                count("Manifest & logs")
            ),
            (1, 1, 1, 1)
        );
    }
}
