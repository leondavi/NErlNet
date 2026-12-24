//! NerlWorld – the Nerlnet runner: prepare, launch and run Nerlnet
//! experiments, and gather and explore their results.
//!
//! Usage: `nerlworld [WORKSPACE_DIR]`

mod app;
mod bridge;
mod buildinfo;
mod chart_style;
mod cluster;
mod config;
mod console;
mod doctor;
mod monitor;
mod nav;
mod network;
mod paths;
mod proc;
mod remote;
mod results;
mod run;
mod settings;
mod task;
mod views;
mod workspace;

use std::path::PathBuf;

fn print_help() {
    println!(
        "NerlWorld {} – prepare, launch and run Nerlnet experiments\n\n\
         Usage: nerlworld [--page PAGE] [--tab TAB] [--card SECTION] [--run | --sweep] [--quit-when-done] [--python PATH] [--controller ssh://[USER@]HOST[:PORT]] [--size WxH] [--theme dark|light] [--dialog about|shortcuts|palette|stop-on-host|remote-busy] [--screenshot FILE.png [--screenshot-after SECS]] [WORKSPACE_DIR]\n\n\
         WORKSPACE_DIR      folder with dc_*.json / conn_*.json / exp_*.json (opened at start-up)\n\
         --page PAGE        start on a step: workspace|setup|variants|doctor|cluster|machines|network|hosts|run|monitor|runs|results|compare|export\n\
         --tab TAB          Results tab: overview|training|prediction|communication|federated|reproducibility\n\
         --card SECTION     open the status card of prepare|execution|results (docs)\n\
         --run              start a run of the workspace right away\n\
         --sweep            run the workspace's saved sweep (Variants step); launches its managed devices first\n\
         --quit-when-done   close NerlWorld once the --run / --sweep has finished (automation)\n\
         --python PATH      bridge interpreter for this session (wins over the saved pick and detected venvs)\n\
         --controller URL   run the bridge and the main server's API on another host over SSH for this session\n\
                            (ssh://[user@]host[:port]; see docs/RemoteController.md)\n\
         --size WxH         initial window size (default 1440x900)\n\
         --theme dark|light theme for this session (not saved)\n\
         --dialog NAME      open a window at start-up (docs / screenshots): about|shortcuts|palette|stop-on-host|remote-busy\n\
         --screenshot FILE  render the start page, save a PNG and exit (docs / CI)\n\
         --screenshot-after SECS  take that screenshot after SECS seconds (e.g. during a --run)\n\n\
         Environment:\n  NERLNET_HOME       NErlNet checkout (auto-detected otherwise; NERLNET_PATH is accepted too)\n  \
         NERLNET_VENV_PATH  virtualenv used for the Python bridge\n  NERLNET_PYTHON     explicit interpreter\n  \
         NERLNET_USER_DIR   folder of install.conf (default ~/.nerlnet)",
        buildinfo::NERLWORLD_VERSION
    );
}

/// Parse "1280x800".
fn parse_size(s: &str) -> Option<[f32; 2]> {
    let (w, h) = s.split_once('x')?;
    Some([w.trim().parse().ok()?, h.trim().parse().ok()?])
}

fn main() -> eframe::Result<()> {
    let mut open: Option<PathBuf> = None;
    let mut launch = app::LaunchOptions::default();
    let mut size: Option<[f32; 2]> = None;
    let mut args = std::env::args().skip(1);
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--page" => {
                let name = args.next().unwrap_or_default();
                launch.network_tab = name.eq_ignore_ascii_case("network");
                launch.hosts_tab = ["hosts", "discover", "discovery"]
                    .iter()
                    .any(|n| name.eq_ignore_ascii_case(n));
                launch.page = app::Page::from_name(&name);
            }
            "--card" => {
                let name = args.next().unwrap_or_default().to_ascii_lowercase();
                launch.card = nav::Section::ALL
                    .into_iter()
                    .find(|s| s.title().to_ascii_lowercase() == name);
            }
            "--tab" => {
                let name = args.next().unwrap_or_default();
                launch.results_tab = views::results::Tab::from_name(&name);
            }
            "--screenshot" => launch.screenshot = args.next().map(PathBuf::from),
            "--screenshot-after" => {
                launch.screenshot_after = args
                    .next()
                    .and_then(|s| s.trim().parse::<f64>().ok())
                    .filter(|s| s.is_finite() && *s >= 0.0)
                    .map(std::time::Duration::from_secs_f64);
            }
            "--run" => launch.start_run = true,
            "--sweep" => launch.start_sweep = true,
            "--quit-when-done" => launch.quit_when_done = true,
            "--python" => launch.python = args.next().map(PathBuf::from),
            "--controller" => {
                let url = args.next().unwrap_or_default();
                let mut c = remote::ControllerSettings::default();
                if let Err(e) = c.apply_url(&url) {
                    eprintln!("nerlworld: {e}");
                    std::process::exit(2);
                }
                launch.controller = Some(url);
            }
            "--theme" => {
                launch.theme = match args
                    .next()
                    .unwrap_or_default()
                    .to_ascii_lowercase()
                    .as_str()
                {
                    "dark" => Some(nerl_theme::ThemeMode::Dark),
                    "light" => Some(nerl_theme::ThemeMode::Light),
                    _ => None,
                }
            }
            "--dialog" => {
                let d = args.next().unwrap_or_default().to_ascii_lowercase();
                launch.about = d == "about";
                launch.dialog = Some(d);
            }
            "--size" => size = args.next().and_then(|s| parse_size(&s)).or(size),
            "-h" | "--help" => {
                print_help();
                return Ok(());
            }
            "-V" | "--version" => {
                println!("nerlworld {}", buildinfo::NERLWORLD_VERSION);
                return Ok(());
            }
            other => open = Some(PathBuf::from(other)),
        }
    }
    let options = eframe::NativeOptions {
        viewport: egui::ViewportBuilder::default()
            .with_title("NerlWorld")
            .with_app_id("nerlworld")
            .with_inner_size(size.unwrap_or([1440.0, 900.0]))
            .with_min_inner_size([1024.0, 680.0])
            .with_icon(std::sync::Arc::new(nerl_theme::assets::app_icon())),
        // An explicit --size must win over the remembered window geometry.
        persist_window: size.is_none(),
        ..Default::default()
    };
    launch.size = size;
    eframe::run_native(
        "NerlWorld",
        options,
        Box::new(move |cc| Ok(Box::new(app::NerlWorldApp::new(cc, open, launch)))),
    )
}
