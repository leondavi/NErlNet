//! NerlDesigner — the native designer for Nerlnet.
//!
//! Design clusters (devices, servers, routers, sources, clients, workers),
//! worker models (OpenNN and libtorch), connection maps and experiment flows,
//! validate them together and export the JSON files consumed by Nerlnet.

mod app;
mod examples;
mod history;
mod layout_store;
mod palette_cmd;
mod process;
mod scanner;
mod settings;
mod snapshot;
mod state;
mod toasts;
mod views;
mod widgets;

use std::path::PathBuf;

fn main() -> eframe::Result<()> {
    // `nerldesigner [project-dir | file.json ...]`
    let args: Vec<PathBuf> = std::env::args_os().skip(1).map(PathBuf::from).collect();

    // NERLDESIGNER_SIZE=WxH overrides the initial window size (screenshots, small screens)
    let size = std::env::var("NERLDESIGNER_SIZE")
        .ok()
        .and_then(|s| s.split_once('x').and_then(|(w, h)| Some([w.trim().parse::<f32>().ok()?, h.trim().parse::<f32>().ok()?])))
        .unwrap_or([1480.0, 920.0]);
    let viewport = egui::ViewportBuilder::default()
        .with_title("NerlDesigner")
        .with_app_id("nerlnet.nerldesigner")
        .with_inner_size(size)
        .with_min_inner_size([980.0, 640.0])
        .with_icon(nerl_theme::assets::app_icon());

    // an explicit size (or a snapshot run) must not be overridden by the remembered window geometry
    let persist_window = std::env::var_os("NERLDESIGNER_SIZE").is_none() && std::env::var_os("NERLDESIGNER_SNAPSHOT").is_none();
    let options = eframe::NativeOptions { viewport, persist_window, ..Default::default() };
    eframe::run_native("NerlDesigner", options, Box::new(move |cc| Ok(Box::new(app::DesignerApp::new(cc, args)))))
}
