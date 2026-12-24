//! Application state, background-task plumbing and the top-level layout.
//!
//! Every page lives in `views/`; they receive `&mut NerlWorldApp`. Nothing
//! slow runs on the UI thread: CSV scans, doctor checks, reachability,
//! history scans and the experiment itself run on threads or child
//! processes and report back through channels polled in [`NerlWorldApp::tick`].

use crate::buildinfo::BuildInfo;
use crate::cluster::hosts::{DeviceReport, SessionAction, SessionView};
use crate::cluster::ClusterManager;
use crate::config::csv_info::{self, CsvInfo};
use crate::config::exec_checks::{self, effective_csv, ExecEnv};
use crate::config::{ConfigSet, Finding, Kind};
use crate::console::LogBuffer;
use crate::doctor::{self, Check, DoctorInput};
use crate::paths;
use crate::proc::Waker;
use crate::results::history::{self, RunEntry};
use crate::run::prepare::{prepare, PrepareInput};
use crate::run::sweep::Variant;
use crate::run::{Outcome, RunController, RunNotice, RunState};
use crate::settings::AppSettings;
use crate::task::{take_done, Task};
use crate::views;
use crate::views::toasts::Toasts;
use crate::workspace::{LaunchMode, Workspace};
use nerl_theme::ThemeMode;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};

pub use crate::nav::{Page, Section};

/// Command-line start-up options.
#[derive(Clone, Debug, Default)]
pub struct LaunchOptions {
    pub page: Option<Page>,
    /// Save a PNG of the first rendered frames to this path, then quit.
    pub screenshot: Option<PathBuf>,
    /// Start a run of the opened workspace immediately.
    pub start_run: bool,
    /// `--sweep`: run the workspace's saved sweep (launching managed devices first).
    pub start_sweep: bool,
    /// `--quit-when-done`: close the window once the `--run` / `--sweep` finished.
    pub quit_when_done: bool,
    /// `--screenshot-after`: capture after this long instead of after the first frames.
    pub screenshot_after: Option<Duration>,
    /// `--tab`: Results tab to show.
    pub results_tab: Option<views::results::Tab>,
    /// Requested window size (`--size`), re-applied after start-up because some
    /// window managers ignore the initial size.
    pub size: Option<[f32; 2]>,
    /// `--page network`: open the Network tab of Machines & network.
    pub network_tab: bool,
    /// `--page hosts`: open (and run) Discover & map of Machines & network.
    pub hosts_tab: bool,
    /// `--card <section>`: open that section's status card (docs / screenshots).
    pub card: Option<Section>,
    /// `--python <path>`: bridge interpreter for this session; wins over the
    /// saved pick and every detected virtualenv (not persisted).
    pub python: Option<PathBuf>,
    /// `--theme dark|light`: theme for this session only (not saved).
    pub theme: Option<ThemeMode>,
    /// `--controller ssh://[user@]host[:port]`: main server connection for this session (not saved).
    pub controller: Option<String>,
    /// `--dialog about`: open the About window at start-up (docs / screenshots).
    pub about: bool,
    /// `--dialog NAME`: the window opened at start-up (about, shortcuts, palette, stop-on-host, remote-busy).
    pub dialog: Option<String>,
}

/// What `--run` / `--sweep` start once the start-up facts (build info) are known.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum AutoStart {
    Run,
    Sweep,
}

/// A sweep being executed (one run per variant).
pub struct SweepRun {
    pub id: String,
    pub variants: Vec<Variant>,
    pub next: usize,
    pub done: Vec<(String, PathBuf, Outcome)>,
    /// Waiting for managed devices to come back after a restart.
    pub restarting_since: Option<Instant>,
    pub cancelled: bool,
}

impl SweepRun {
    pub fn remaining(&self) -> usize {
        self.variants.len().saturating_sub(self.next)
    }
}

/// A run of the main server host (Runs › Remote runs).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct RemoteRunEntry {
    pub run_id: String,
    /// running | finished | exited | staged
    pub state: String,
    pub alive: bool,
    pub ok: Option<bool>,
    pub cancelled: bool,
    pub started_at: String,
    /// The computer that started it.
    pub ui_host: String,
    pub has_results: bool,
    /// Its run folder in this workspace, if any.
    pub local: Option<PathBuf>,
}

/// Fetch a remote run's results (and, for a run without a local folder, its configs and a
/// manifest) into the workspace. Blocking.
fn fetch_remote_into(
    spec: &crate::remote::RemoteSpec,
    run_id: &str,
    local: Option<PathBuf>,
    results_root: &Path,
    entry: &RemoteRunEntry,
) -> Result<String, String> {
    let fresh = local.is_none();
    let dir = local.unwrap_or_else(|| results_root.join(run_id));
    let files = crate::remote::fetch::fetch_run(spec, run_id, &dir, fresh)?;
    let status = if entry.cancelled {
        "cancelled"
    } else if entry.ok == Some(false) {
        "failed"
    } else {
        "completed"
    };
    let manifest_path = dir.join("manifest.json");
    let mut m: crate::results::model::Manifest = std::fs::read_to_string(&manifest_path)
        .ok()
        .and_then(|t| serde_json::from_str(&t).ok())
        .unwrap_or_default();
    if fresh {
        let exp: serde_json::Value = std::fs::read_to_string(dir.join("configs/exp.json"))
            .ok()
            .and_then(|t| serde_json::from_str(&t).ok())
            .unwrap_or_default();
        m.experiment_name = exp["experimentName"].as_str().unwrap_or(run_id).to_string();
        m.created_at = entry.started_at.clone();
        m.nerlworld_version = crate::buildinfo::NERLWORLD_VERSION.into();
        m.notes.push(format!(
            "fetched from {} (started from {})",
            spec.target.label(),
            entry.ui_host
        ));
        for (kind, name) in [
            ("dc", "dc.json"),
            ("conn", "conn.json"),
            ("exp", "exp.json"),
        ] {
            m.configs.push(crate::results::model::ManifestFile {
                kind: kind.into(),
                source: format!("{}:{run_id}/{name}", spec.target.host),
                copy: format!("configs/{name}"),
                sha256: std::fs::read(dir.join("configs").join(name))
                    .map(|b| crate::run::prepare::sha256_hex(&b))
                    .unwrap_or_default(),
            });
        }
    }
    if m.status.is_empty() || !matches!(m.status.as_str(), "completed" | "failed" | "cancelled") {
        m.status = status.into();
    }
    if m.finished_at.is_empty() {
        m.finished_at = chrono::Local::now().to_rfc3339();
    }
    m.controller = serde_json::json!({"mode": "ssh", "host": spec.target.host, "user": spec.target.user,
        "port": spec.target.port, "run_id": run_id, "fetched": true});
    crate::results::export::write_manifest(&dir, &m)?;
    if let Some(mut rec) = crate::run::controller::RemoteRecord::load(&dir) {
        rec.state = "finished".into();
        if let Ok(text) = serde_json::to_string_pretty(&rec) {
            let _ = crate::config::write_atomic(
                &dir.join(crate::run::controller::REMOTE_RECORD),
                &text,
            );
        }
    }
    Ok(format!(
        "Fetched {} of {run_id} into {}",
        nerl_theme::text::plural(files.len(), "file"),
        crate::paths::display(&dir)
    ))
}

/// Result of loading a run folder in the background: (folder, record + manifest or error).
pub type LoadedRun = (
    PathBuf,
    Result<
        (
            crate::results::model::RunRecord,
            crate::results::model::Manifest,
        ),
        String,
    >,
);

/// UI state of the Results page.
#[derive(Default)]
pub struct ResultsState {
    pub selected: Option<PathBuf>,
    pub record: Option<crate::results::model::RunRecord>,
    pub manifest: Option<crate::results::model::Manifest>,
    pub load_error: Option<String>,
    pub tab: views::results::Tab,
    pub phase: usize,
    pub filter: String,
    pub collab: Option<String>,
    pub comm_group: String,
    pub fl_axis: Option<crate::results::fl::XAxis>,
    /// Background load of the selected run (results.json can be large).
    pub load_task: Option<Task<LoadedRun>>,
}

/// UI state of the Compare page.
pub struct CompareState {
    pub selected: Vec<PathBuf>,
    pub rows: Vec<crate::results::compare::CompareRow>,
    pub target_accuracy: f64,
    pub x_axis: crate::results::fl::XAxis,
    pub dirty: bool,
    /// The latest sweep was pre-selected once (so "Clear" really clears).
    pub auto_selected: bool,
}

impl Default for CompareState {
    fn default() -> Self {
        CompareState {
            selected: Vec::new(),
            rows: Vec::new(),
            target_accuracy: 0.8,
            x_axis: crate::results::fl::XAxis::Round,
            dirty: true,
            auto_selected: false,
        }
    }
}

/// The whole application.
pub struct NerlWorldApp {
    pub settings: AppSettings,
    pub repo: PathBuf,
    pub python: PathBuf,
    pub mode: ThemeMode,
    pub page: Page,
    pub workspace: Option<Workspace>,
    pub configs: ConfigSet,
    pub findings: Vec<Finding>,
    findings_dirty: bool,
    pub csv_info: Option<CsvInfo>,
    pub csv_error: Option<String>,
    csv_task: Option<Task<(PathBuf, Result<CsvInfo, String>)>>,
    csv_for: Option<PathBuf>,
    pub local_ips: Vec<String>,
    ips_task: Option<Task<Vec<String>>>,
    pub build: BuildInfo,
    build_task: Option<Task<BuildInfo>>,
    pub cluster: ClusterManager,
    pub monitor: crate::monitor::MonitorState,
    /// Daemon / reset commands started from the Monitor page.
    pub control_tasks: Vec<Task<(String, Result<String, String>)>>,
    monitor_stats_seen: u64,
    pub runs: RunController,
    pub sweep: Option<SweepRun>,
    pub history: Vec<RunEntry>,
    history_task: Option<Task<Vec<RunEntry>>>,
    pub results: ResultsState,
    pub compare: CompareState,
    pub doctor_checks: Vec<Check>,
    doctor_task: Option<Task<(Vec<Check>, Option<doctor::RemoteFacts>)>>,
    /// What the Doctor learned about the main server host (remote controller).
    pub remote_facts: Option<doctor::RemoteFacts>,
    /// `--controller`: the main server connection of this session (wins over the workspace's).
    pub controller_override: Option<String>,
    /// Runs › Remote runs: the runs of the main server host (`nerlnet bridge runs --json`).
    pub remote_runs: Option<Result<Vec<RemoteRunEntry>, String>>,
    remote_runs_task: Option<Task<Result<serde_json::Value, String>>>,
    /// Fetch results / Stop of a remote run: (run id, message or error).
    remote_action: Option<Task<(String, Result<String, String>)>>,
    pub doctor_ran_at: Option<Instant>,
    pub toasts: Toasts,
    pub app_log: LogBuffer,
    pub splash_until: Option<Instant>,
    pub show_about: bool,
    pub ui: views::UiState,
    pub waker: Waker,
    theme_applied: Option<ThemeMode>,
    /// The theme came from `--theme` and is not saved until the user toggles it.
    theme_from_cli: bool,
    /// `--screenshot`: (file, frames rendered, capture after this long).
    autoshot: Option<(PathBuf, u32, Option<Duration>)>,
    started_at: Instant,
    /// `--run` / `--sweep` waiting for the build info (it goes into the manifest).
    autostart: Option<AutoStart>,
    /// `--quit-when-done`: close once the automatic run / sweep has finished.
    quit_when_done: bool,
    /// The page asked for with `--page` together with `--run` / `--sweep` (kept while running).
    pinned_page: Option<Page>,
    pending_size: Option<[f32; 2]>,
    frame_count: u64,
    /// When each status LED last changed colour (for "since 14:32 · 3 min").
    pub led_since: std::collections::HashMap<String, (crate::nav::Led, Instant, String)>,
    /// Last thing exported from the Export step (drives its LED).
    pub last_export: Option<PathBuf>,
    /// Section whose status card is opened at start-up (`--card`).
    pub demo_card: Option<Section>,
    /// Discovered Nerlnet hosts of the LAN (Machines › Discover & map).
    pub discovery: crate::cluster::hosts::DiscoveryState,
    /// End session / Reset running in the background.
    pub session_task: Option<Task<(SessionAction, Vec<DeviceReport>)>>,
    /// Answers of the last End session / Reset, per device.
    pub session_reports: Vec<DeviceReport>,
    /// Session ids NerlWorld deployed (seen on the devices during its runs).
    pub our_sessions: std::collections::HashSet<String>,
    /// Run experiment started Nerlnet on the managed devices first: the run
    /// starts once they listen (see [`NerlWorldApp::run_now`]).
    pub launching_for_run: Option<Instant>,
    /// Command palette (⌘K) and keyboard shortcuts window.
    pub palette: views::palette::CommandPalette,
}

impl NerlWorldApp {
    pub fn new(
        cc: &eframe::CreationContext<'_>,
        open: Option<PathBuf>,
        launch: LaunchOptions,
    ) -> NerlWorldApp {
        nerl_theme::install(&cc.egui_ctx);
        let ctx = cc.egui_ctx.clone();
        let waker: Waker = Arc::new(move || ctx.request_repaint());
        let settings = AppSettings::load();
        nerl_model::discovery::set_token_file(settings.token_file.clone());
        let repo = settings
            .repo_path
            .clone()
            .filter(|p| paths::is_repo_root(p))
            .or_else(paths::find_repo_root)
            .unwrap_or_else(|| std::env::current_dir().unwrap_or_default());
        let python =
            paths::startup_python(launch.python.as_deref(), settings.python.as_deref(), &repo);
        let mode = launch.theme.unwrap_or(if settings.dark_mode {
            ThemeMode::Dark
        } else {
            ThemeMode::Light
        });
        let splash_until =
            (settings.show_splash && launch.screenshot.is_none() && launch.page.is_none())
                .then(|| Instant::now() + Duration::from_millis(1600));
        let repo_for_build = repo.clone();
        let mut app = NerlWorldApp {
            mode,
            page: Page::Home,
            workspace: None,
            configs: ConfigSet::default(),
            findings: Vec::new(),
            findings_dirty: true,
            csv_info: None,
            csv_error: None,
            csv_task: None,
            csv_for: None,
            local_ips: vec!["127.0.0.1".into()],
            ips_task: Some(Task::spawn(
                waker.clone(),
                crate::cluster::netinfo::local_ipv4s,
            )),
            build: BuildInfo::default(),
            build_task: Some(Task::spawn(waker.clone(), move || {
                BuildInfo::collect(&repo_for_build)
            })),
            cluster: ClusterManager::new(waker.clone()),
            monitor: crate::monitor::MonitorState::new(waker.clone()),
            control_tasks: Vec::new(),
            monitor_stats_seen: 0,
            runs: RunController::default(),
            sweep: None,
            history: Vec::new(),
            history_task: None,
            results: ResultsState::default(),
            compare: CompareState::default(),
            doctor_checks: Vec::new(),
            doctor_task: None,
            remote_facts: None,
            controller_override: launch.controller.clone(),
            remote_runs: None,
            remote_runs_task: None,
            remote_action: None,
            doctor_ran_at: None,
            toasts: Toasts::default(),
            app_log: LogBuffer::default(),
            splash_until,
            show_about: launch.about,
            ui: views::UiState::default(),
            waker,
            theme_applied: None,
            theme_from_cli: launch.theme.is_some(),
            autoshot: launch
                .screenshot
                .clone()
                .map(|p| (p, 0, launch.screenshot_after)),
            started_at: Instant::now(),
            autostart: if launch.start_sweep {
                Some(AutoStart::Sweep)
            } else if launch.start_run {
                Some(AutoStart::Run)
            } else {
                None
            },
            quit_when_done: launch.quit_when_done && (launch.start_run || launch.start_sweep),
            pinned_page: launch
                .page
                .filter(|_| launch.start_run || launch.start_sweep),
            pending_size: launch.size,
            frame_count: 0,
            led_since: std::collections::HashMap::new(),
            last_export: None,
            demo_card: launch.card,
            discovery: Default::default(),
            session_task: None,
            session_reports: Vec::new(),
            our_sessions: Default::default(),
            launching_for_run: None,
            palette: views::palette::CommandPalette::opened(
                launch.dialog.as_deref() == Some("palette"),
                launch.dialog.as_deref() == Some("shortcuts"),
            ),
            settings,
            repo,
            python,
        };
        app.app_log.info(
            "nerlworld",
            format!(
                "NerlWorld {} · repo {}",
                crate::buildinfo::NERLWORLD_VERSION,
                app.repo.display()
            ),
        );
        let target = open.or_else(|| {
            app.settings
                .recent_workspaces
                .first()
                .cloned()
                .filter(|d| d.is_dir())
        });
        if let Some(dir) = target {
            app.open_workspace(&dir);
        }
        app.run_doctor();
        if let Some(p) = launch.page {
            app.page = p;
        }
        if launch.network_tab {
            app.ui.machines_tab = views::machines::Tab::Network;
        }
        if launch.hosts_tab {
            app.ui.machines_tab = views::machines::Tab::Hosts;
            app.start_discovery();
        }
        if let Some(tab) = launch.results_tab {
            app.results.tab = tab;
        }
        if launch.dialog.as_deref() == Some("stop-on-host") {
            app.ui.confirm_stop_on_host = Some(String::new());
        }
        if launch.dialog.as_deref() == Some("remote-busy") {
            let host = app
                .remote_target()
                .map(|(_, t)| t.label())
                .unwrap_or_else(|| "192.168.1.20".into());
            app.ui.remote_busy = Some(views::remote_busy::RemoteBusy::sample(&host));
            app.ui.remote_busy_dialog = true;
        }
        app
    }

    // ------------------------------------------------------------------
    // Workspace & configs
    // ------------------------------------------------------------------

    /// Open (or create) a workspace folder and load its configs.
    pub fn open_workspace(&mut self, dir: &Path) {
        match Workspace::open(dir) {
            Ok(ws) => {
                self.settings.remember_workspace(ws.dir.clone());
                self.persist_settings();
                self.app_log.info(
                    "workspace",
                    format!("opened {}", crate::paths::display(&ws.dir)),
                );
                self.toasts
                    .info(format!("Workspace “{}” opened", ws.name()));
                self.monitor.rules = ws.file.alerts.clone();
                self.ui.remote_runs_auto_checked = false;
                self.workspace = Some(ws);
                if self.controller().is_remote() {
                    let pending: Vec<String> = self
                        .local_remote_records()
                        .into_iter()
                        .filter(|(_, r)| r.pending())
                        .map(|(_, r)| r.run_id)
                        .collect();
                    if !pending.is_empty() {
                        let what = if pending.len() == 1 {
                            "1 remote run of this workspace may still be".to_string()
                        } else {
                            format!(
                                "{} remote runs of this workspace may still be",
                                pending.len()
                            )
                        };
                        self.toasts.info(format!(
                            "{what} on the main server host – Runs › Remote runs"
                        ));
                    }
                }
                self.reload_configs();
                self.refresh_history();
                self.results = ResultsState::default();
                self.compare = CompareState::default();
                if self.page == Page::Home && self.configs.is_complete() {
                    self.page = Page::Setup;
                }
            }
            Err(e) => self.toasts.error(e),
        }
    }

    /// Reload dc/conn/exp from the paths stored in the workspace.
    pub fn reload_configs(&mut self) {
        let Some(ws) = &self.workspace else { return };
        let dc = ws.config_path(Kind::Dc);
        let conn = ws.config_path(Kind::Conn);
        let exp = ws.config_path(Kind::Exp);
        self.configs = ConfigSet::load(dc.as_deref(), conn.as_deref(), exp.as_deref());
        for (k, e) in &self.configs.load_errors {
            self.app_log.error("config", format!("{}: {e}", k.label()));
        }
        self.configs_changed();
    }

    /// Call after any edit of the configs or the CSV override.
    pub fn configs_changed(&mut self) {
        self.findings_dirty = true;
        if let Some(dc) = self.effective_dc() {
            self.cluster.sync_from_dc(&dc, &self.local_ips);
            self.monitor.sync_from_dc(&dc);
        }
        let csv = effective_csv(
            &self.configs,
            self.workspace
                .as_ref()
                .and_then(Workspace::csv_override)
                .as_deref(),
            self.workspace.as_ref().map(|w| w.dir.as_path()),
        );
        if csv != self.csv_for {
            self.csv_for = csv.clone();
            self.csv_info = None;
            self.csv_error = None;
            if let Some(path) = csv.filter(|p| p.is_file()) {
                self.csv_task = Some(Task::spawn(self.waker.clone(), move || {
                    let r = csv_info::scan(&path);
                    (path, r)
                }));
            }
        }
    }

    /// The DC with the device → host mapping applied (what runs use and what
    /// the Cluster / Machines steps probe). The user's file is never changed.
    pub fn effective_dc(&self) -> Option<nerl_model::DistributedConfig> {
        let mut dc = self.configs.dc.as_ref()?.value.clone();
        if let Some(ws) = &self.workspace {
            crate::cluster::hosts::apply_host_map(&mut dc, &ws.file.host_map);
        }
        Some(dc)
    }

    /// Change the address a device uses for runs (empty or the DC's address
    /// removes the mapping); saves the workspace and re-probes.
    pub fn set_device_host(&mut self, device: &str, ip: &str) {
        let dc_ip = self
            .configs
            .dc
            .as_ref()
            .and_then(|d| d.value.devices.iter().find(|x| x.name == device))
            .map(|d| d.ipv4.trim().to_string())
            .unwrap_or_default();
        let Some(ws) = &mut self.workspace else {
            return;
        };
        let ip = ip.trim();
        let changed = if ip.is_empty() || ip == dc_ip {
            ws.file.host_map.shift_remove(device).is_some()
        } else if ws.file.host_map.get(device).map(String::as_str) != Some(ip) {
            ws.file.host_map.insert(device.to_string(), ip.to_string());
            true
        } else {
            false
        };
        if changed {
            self.save_workspace();
            self.configs_changed();
            self.monitor.probe_now();
        }
    }

    // ------------------------------------------------------------------
    // Discovery & sessions
    // ------------------------------------------------------------------

    /// Look for Nerlnet hosts on the LAN (background).
    pub fn start_discovery(&mut self) {
        let waker = self.waker.clone();
        self.discovery.start(move || waker());
    }

    /// Session state of every monitored device, in DC order.
    pub fn session_views(&self) -> Vec<(String, String, SessionView)> {
        self.monitor
            .devices
            .iter()
            .map(|d| {
                (
                    d.name.clone(),
                    d.ip.clone(),
                    SessionView::of(d.init.as_ref(), &self.our_sessions),
                )
            })
            .collect()
    }

    /// End the session on every device. Each device is guarded by the session
    /// id it reports (`?id=`), so a session started meanwhile is left alone;
    /// `only_ours` skips devices that run a session NerlWorld did not start.
    pub fn end_sessions(&mut self, only_ours: bool) {
        if self.session_task.is_some() {
            return;
        }
        if self.runs.is_busy() {
            self.toasts
                .warn("A run is in progress – cancel it before ending the session");
            return;
        }
        let targets: Vec<crate::cluster::hosts::Target> = self
            .session_views()
            .into_iter()
            .filter(|(_, _, v)| {
                !(only_ours && matches!(v, SessionView::Active { ours: false, .. }))
            })
            .map(|(name, ip, v)| (name, ip, v.id().map(str::to_string)))
            .collect();
        self.spawn_session_action(SessionAction::End, targets);
    }

    /// `POST /reset` on every device (the deployment is torn down, no id guard).
    pub fn reset_sessions(&mut self) {
        if self.session_task.is_some() {
            return;
        }
        let targets = self
            .session_views()
            .into_iter()
            .map(|(name, ip, _)| (name, ip, None))
            .collect();
        self.spawn_session_action(SessionAction::Reset, targets);
    }

    fn spawn_session_action(
        &mut self,
        action: SessionAction,
        targets: Vec<crate::cluster::hosts::Target>,
    ) {
        if targets.is_empty() {
            self.toasts.info("No device to act on");
            return;
        }
        self.monitor.event(
            "session",
            "",
            format!(
                "{} requested on {}",
                action.label(),
                nerl_theme::text::plural(targets.len(), "device")
            ),
            crate::console::Level::Info,
        );
        self.session_task = Some(Task::spawn(self.waker.clone(), move || {
            (
                action,
                crate::cluster::hosts::act(action, targets, paths::NERLNET_INIT_PORT),
            )
        }));
    }

    /// New session: deploy the configs and pause before the first phase
    /// (a step-mode run; "Run next phase" continues on the Run step).
    pub fn new_session(&mut self) -> bool {
        let v = self.base_variant();
        self.start_run_with(&v, "", Some(true))
    }

    pub fn save_workspace(&mut self) {
        if let Some(ws) = &self.workspace {
            if let Err(e) = ws.save() {
                self.toasts.error(format!("cannot save workspace: {e}"));
            }
        }
    }

    pub fn persist_settings(&mut self) {
        nerl_model::discovery::set_token_file(self.settings.token_file.clone());
        if !self.theme_from_cli {
            self.settings.dark_mode = self.mode.is_dark();
        }
        if let Err(e) = self.settings.save() {
            self.app_log.warn("settings", e);
        }
    }

    fn recompute_findings(&mut self) {
        let mut f = self.configs.model_findings();
        let csv_path = self.csv_for.clone();
        let controller = self.controller();
        let label = self
            .remote_target()
            .map(|(_, t)| t.label())
            .unwrap_or_default();
        let facts_ips = self
            .remote_facts
            .as_ref()
            .filter(|r| r.label == label && !r.ips.is_empty())
            .map(|r| r.ips.clone());
        let env = ExecEnv {
            local_ips: &self.local_ips,
            csv_path: csv_path.as_deref(),
            csv: self.csv_info.as_ref(),
            repo: &self.repo,
            remote: controller.is_remote().then(|| exec_checks::RemoteEnv {
                label: &label,
                ips: facts_ips.as_deref(),
                dataset_on_host: controller.ssh.csv_location == crate::remote::CsvLocation::Remote,
            }),
        };
        if self.configs.is_loaded(Kind::Dc) || self.configs.is_loaded(Kind::Exp) {
            f.extend(exec_checks::check(&self.configs, &env));
        }
        if let Some(e) = &self.csv_error {
            f.push(Finding::new(
                nerl_model::Severity::Error,
                "CSV",
                e.clone(),
                "",
            ));
        }
        f.sort_by_key(|x| x.severity);
        self.findings = f;
        self.findings_dirty = false;
    }

    pub fn error_count(&self) -> usize {
        self.findings
            .iter()
            .filter(|f| f.severity == nerl_model::Severity::Error)
            .count()
    }

    // ------------------------------------------------------------------
    // Background jobs
    // ------------------------------------------------------------------

    pub fn refresh_history(&mut self) {
        let Some(ws) = &self.workspace else { return };
        let root = ws.results_dir();
        self.history_task = Some(Task::spawn(self.waker.clone(), move || {
            history::scan(&root)
        }));
    }

    pub fn run_doctor(&mut self) {
        if self.doctor_task.is_some() {
            return;
        }
        let controller = self.controller();
        let remote = controller.is_remote().then(|| {
            let api = self.effective_dc().and_then(|dc| {
                let dev = dc.api_device().and_then(|i| dc.devices.get(i))?;
                Some((dev.ipv4.trim().to_string(), dc.api_server.port.trim().to_string()))
            });
            doctor::RemoteDoctor {
                target: self
                    .remote_target()
                    .map(|(_, t)| t)
                    .ok_or_else(|| "no SSH host: set it in the main server connection, or place the main server on a device".to_string()),
                settings: controller.clone(),
                api,
                local_version: self.local_nerlnet_version(),
            }
        });
        let input = DoctorInput {
            repo: self.repo.clone(),
            python: self.python.clone(),
            local_ips: self.local_ips.clone(),
            remote,
        };
        self.doctor_task = Some(Task::spawn(self.waker.clone(), move || {
            doctor::run_with_remote(&input)
        }));
    }

    /// The main server connection in effect: `--controller` for this session, else the workspace's.
    pub fn controller(&self) -> crate::remote::ControllerSettings {
        let mut c = self
            .workspace
            .as_ref()
            .map(|w| w.file.controller.clone())
            .unwrap_or_default();
        if let Some(url) = &self.controller_override {
            let _ = c.apply_url(url); // validated when parsed
        }
        c
    }

    /// The SSH target of the main server connection (defaults from the main
    /// server's device); `None` in local mode or without any host.
    pub fn remote_target(
        &self,
    ) -> Option<(
        crate::remote::ControllerSettings,
        crate::remote::ssh::SshTarget,
    )> {
        let c = self.controller();
        if !c.is_remote() {
            return None;
        }
        let dc = self.effective_dc();
        let device = dc.as_ref().and_then(|dc| {
            let d = dc.main_server_device().and_then(|i| dc.devices.get(i))?;
            let launch = self
                .workspace
                .as_ref()
                .map(|w| w.device_ref(&d.name))
                .unwrap_or_default();
            Some((d.ipv4.clone(), launch))
        });
        let t = c.target(device.as_ref().map(|(ip, l)| (ip.as_str(), l)));
        (!t.host.is_empty()).then_some((c, t))
    }

    /// The validated SSH connection of the remote controller.
    pub fn remote_spec(&mut self) -> Result<crate::remote::RemoteSpec, String> {
        let Some((c, target)) = self.remote_target() else {
            return Err("Main server connection: set the SSH host (Doctor › Main server connection) or place the main server on a device".into());
        };
        match c.validate(&target) {
            Ok(warnings) => {
                for w in warnings {
                    self.app_log.warn("remote", w);
                }
            }
            Err(e) => return Err(format!("Main server connection: {e}")),
        }
        Ok(crate::remote::RemoteSpec {
            nerlnet: c.remote_nerlnet(),
            settings: c.ssh.clone(),
            target,
            repo: self.repo.clone(),
        })
    }

    /// Run folders of this workspace with a `remote.json` (detached remote runs), newest first.
    pub fn local_remote_records(&self) -> Vec<(PathBuf, crate::run::controller::RemoteRecord)> {
        let Some(ws) = &self.workspace else {
            return Vec::new();
        };
        let mut out: Vec<(PathBuf, crate::run::controller::RemoteRecord)> =
            std::fs::read_dir(ws.results_dir())
                .into_iter()
                .flatten()
                .filter_map(Result::ok)
                .filter_map(|e| {
                    let dir = e.path();
                    crate::run::controller::RemoteRecord::load(&dir).map(|r| (dir, r))
                })
                .collect();
        out.sort_by(|a, b| b.0.cmp(&a.0));
        out
    }

    /// Runs › Remote runs › Check the host: `nerlnet bridge runs --json`.
    pub fn check_remote_runs(&mut self) {
        if self.remote_runs_task.is_some() {
            return;
        }
        let spec = match self.remote_spec() {
            Ok(s) => s,
            Err(e) => {
                self.remote_runs = Some(Err(e));
                return;
            }
        };
        self.remote_runs_task = Some(Task::spawn(self.waker.clone(), move || {
            crate::remote::admin(&spec, &["runs", "--json"], Duration::from_secs(60))
        }));
    }

    pub fn remote_runs_checking(&self) -> bool {
        self.remote_runs_task.is_some()
    }

    fn remote_entries(&self, v: &serde_json::Value) -> Vec<RemoteRunEntry> {
        let local = self.local_remote_records();
        let mut out: Vec<RemoteRunEntry> = v["runs"]
            .as_array()
            .into_iter()
            .flatten()
            .map(|r| {
                let run_id = r["run_id"].as_str().unwrap_or("").to_string();
                RemoteRunEntry {
                    local: local
                        .iter()
                        .find(|(_, x)| x.run_id == run_id)
                        .map(|(d, _)| d.clone()),
                    run_id,
                    state: r["state"].as_str().unwrap_or("").to_string(),
                    alive: r["alive"].as_bool().unwrap_or(false),
                    ok: r["ok"].as_bool(),
                    cancelled: r["cancelled"].as_bool().unwrap_or(false),
                    started_at: r["started_at"].as_str().unwrap_or("").to_string(),
                    ui_host: r["ui_host"].as_str().unwrap_or("").to_string(),
                    has_results: r["has_results"].as_bool().unwrap_or(false),
                }
            })
            .collect();
        out.sort_by(|a, b| b.started_at.cmp(&a.started_at));
        out
    }

    /// Reattach to a detached run whose run folder is in this workspace.
    pub fn reattach_remote(&mut self, run_id: &str) -> bool {
        if self.runs.is_busy() {
            self.toasts.warn("A run is already in progress");
            return false;
        }
        let Some((dir, record)) = self
            .local_remote_records()
            .into_iter()
            .find(|(_, r)| r.run_id == run_id)
        else {
            self.toasts.error(format!(
                "No run folder of {run_id} in this workspace: use Fetch results"
            ));
            return false;
        };
        let prepared = match crate::run::prepare::PreparedRun::load(&dir) {
            Ok(p) => p,
            Err(e) => {
                self.toasts
                    .error(format!("Cannot read {}: {e}", crate::paths::display(&dir)));
                return false;
            }
        };
        let spec = match self.remote_spec() {
            Ok(s) => s,
            Err(e) => {
                self.toasts.error(e);
                return false;
            }
        };
        let mut bridge = crate::bridge::BridgeSpec::local(self.python.clone(), self.repo.clone());
        bridge.remote = Some(spec);
        let options = self
            .workspace
            .as_ref()
            .map(|w| w.file.run.clone())
            .unwrap_or_default();
        self.runs
            .reattach(prepared, &record, bridge, options, self.waker.clone());
        self.page = Page::Run;
        true
    }

    /// Copy the results of a run of the host into this workspace (a new run folder when the run
    /// was started elsewhere: its configs come too).
    pub fn fetch_remote(&mut self, run_id: &str) {
        if self.remote_action.is_some() {
            return;
        }
        let Some(ws) = &self.workspace else { return };
        let results_root = ws.results_dir();
        let spec = match self.remote_spec() {
            Ok(s) => s,
            Err(e) => {
                self.toasts.error(e);
                return;
            }
        };
        let local = self
            .local_remote_records()
            .into_iter()
            .find(|(_, r)| r.run_id == run_id)
            .map(|(d, _)| d);
        let entry = self
            .remote_runs
            .as_ref()
            .and_then(|r| r.as_ref().ok())
            .and_then(|v| v.iter().find(|e| e.run_id == run_id).cloned())
            .unwrap_or_default();
        let id = run_id.to_string();
        self.remote_action = Some(Task::spawn(self.waker.clone(), move || {
            let r = fetch_remote_into(&spec, &id, local, &results_root, &entry);
            (id, r)
        }));
    }

    /// Stop a run on the host (`nerlnet bridge kill`).
    pub fn stop_remote(&mut self, run_id: &str) {
        if self.remote_action.is_some() {
            return;
        }
        let spec = match self.remote_spec() {
            Ok(s) => s,
            Err(e) => {
                self.toasts.error(e);
                return;
            }
        };
        let id = run_id.to_string();
        self.remote_action = Some(Task::spawn(self.waker.clone(), move || {
            let r = crate::remote::admin(&spec, &["kill", &id, "--json"], Duration::from_secs(60))
                .map(|v| {
                    if v["killed"].as_bool().unwrap_or(false) {
                        format!("run {id} stopped on the host")
                    } else {
                        format!("run {id} was not running")
                    }
                });
            (id, r)
        }));
    }

    pub fn remote_action_running(&self) -> bool {
        self.remote_action.is_some()
    }

    /// This checkout's Nerlnet version (VERSION).
    pub fn local_nerlnet_version(&self) -> String {
        if !self.build.nerlnet_version.is_empty() {
            return self.build.nerlnet_version.clone();
        }
        std::fs::read_to_string(self.repo.join("VERSION"))
            .map(|v| v.trim().to_string())
            .unwrap_or_default()
    }

    pub fn doctor_running(&self) -> bool {
        self.doctor_task.is_some()
    }

    pub fn set_python(&mut self, p: PathBuf) {
        self.python = p.clone();
        self.settings.python = Some(p);
        self.persist_settings();
        self.run_doctor();
    }

    pub fn set_repo(&mut self, p: PathBuf) {
        if !paths::is_repo_root(&p) {
            self.toasts
                .error(format!("{} is not a NErlNet checkout", p.display()));
            return;
        }
        self.repo = p.clone();
        self.settings.repo_path = Some(p);
        self.persist_settings();
        let repo = self.repo.clone();
        self.build_task = Some(Task::spawn(self.waker.clone(), move || {
            BuildInfo::collect(&repo)
        }));
        self.run_doctor();
    }

    // ------------------------------------------------------------------
    // Runs
    // ------------------------------------------------------------------

    /// The variant described by the Variants page (no sweep).
    pub fn base_variant(&self) -> Variant {
        let ws = self.workspace.as_ref();
        Variant::new(
            ws.map(|w| w.file.precision.clone()).unwrap_or_default(),
            ws.map(|w| w.file.fl.clone()).unwrap_or_default(),
        )
    }

    /// Prepare and start one run of `variant`.
    pub fn start_run(&mut self, variant: &Variant, sweep_id: &str) -> bool {
        self.start_run_with(variant, sweep_id, None)
    }

    /// [`Self::start_run`] with an optional step-mode override.
    fn start_run_with(
        &mut self,
        variant: &Variant,
        sweep_id: &str,
        step_mode: Option<bool>,
    ) -> bool {
        if self.runs.is_busy() {
            self.toasts.warn("A run is already in progress");
            return false;
        }
        let Some(ws) = &self.workspace else {
            self.toasts.error("Open a workspace first");
            return false;
        };
        if self.configs.any_dirty() {
            self.toasts
                .info("Running with your unsaved edits (the originals are not modified)");
        }
        let results_root = ws.results_dir();
        let mut options = ws.file.run.clone();
        if let Some(step) = step_mode {
            options.step_mode = step;
        }
        // The device → host mapping goes into the run's copy of the DC only.
        let mut mapped = None;
        if let Some(dc) = self
            .configs
            .dc
            .as_ref()
            .filter(|_| !ws.file.host_map.is_empty())
        {
            let mut set = self.configs.clone();
            let mut value = dc.value.clone();
            for note in crate::cluster::hosts::apply_host_map(&mut value, &ws.file.host_map) {
                self.app_log.info("run", note);
            }
            if let Some(d) = set.dc.as_mut() {
                d.value = value;
            }
            mapped = Some(set);
        }
        let foreign: Vec<String> = self
            .session_views()
            .into_iter()
            .filter_map(|(name, _, v)| match v {
                SessionView::Active { info, ours: false } => {
                    Some(format!("{name} ({})", info.short()))
                }
                _ => None,
            })
            .collect();
        if !foreign.is_empty() {
            self.toasts.warn(format!(
                "Another session runs on {} – this run replaces it",
                foreign.join(", ")
            ));
        }
        // remote controller: validate the connection before preparing a run folder
        let remote = if self.controller().is_remote() {
            match self.remote_spec() {
                Ok(spec) => Some(spec),
                Err(e) => {
                    self.toasts.error(e);
                    return false;
                }
            }
        } else {
            None
        };
        let Some(ws) = &self.workspace else {
            return false;
        };
        let input = PrepareInput {
            set: mapped.as_ref().unwrap_or(&self.configs),
            results_root: &results_root,
            experiment_name: &options.experiment_name,
            // the resolved dataset: the run's config copies live elsewhere, so a
            // relative csvFilePath would no longer resolve from there
            csv: ws
                .csv_override()
                .or_else(|| self.csv_for.clone().filter(|p| p.is_file())),
            variant,
            sweep_id,
            python: &self.python,
            build: &self.build,
        };
        match prepare(&input) {
            Ok(prepared) => {
                let preflight = if options.preflight {
                    let mut v: Vec<(String, String)> = Vec::new();
                    for d in &prepared.dc.devices {
                        if !v.iter().any(|(_, ip)| *ip == d.ipv4) {
                            v.push((d.name.clone(), d.ipv4.clone()));
                        }
                    }
                    v
                } else {
                    Vec::new()
                };
                self.app_log.info(
                    "run",
                    format!("prepared {}", crate::paths::display(&prepared.dir)),
                );
                let mut spec =
                    crate::bridge::BridgeSpec::local(self.python.clone(), self.repo.clone());
                if let Some(remote) = remote {
                    spec.remote = Some(remote);
                }
                self.runs
                    .start(prepared, spec, options, preflight, self.waker.clone());
                self.page = Page::Run;
                true
            }
            Err(e) => {
                self.toasts.error(format!("Cannot prepare the run: {e}"));
                false
            }
        }
    }

    /// Is Nerlnet listening on this device (init port open, or a session running)?
    fn device_up(d: &crate::cluster::DeviceRuntime) -> bool {
        matches!(
            d.status,
            crate::cluster::DeviceStatus::Ready | crate::cluster::DeviceStatus::Busy
        )
    }

    /// Devices NerlWorld starts itself (launch mode other than Manual) that do not listen yet.
    pub fn managed_devices_down(&self) -> usize {
        let Some(ws) = &self.workspace else { return 0 };
        self.cluster
            .devices
            .iter()
            .filter(|d| ws.device_ref(&d.name).mode != LaunchMode::Manual && !Self::device_up(d))
            .count()
    }

    /// "Run experiment" from the window (button, sidebar, ⌘↩): when Nerlnet does not
    /// listen on every managed device yet, start it there first and begin the run once
    /// they are ready; otherwise run right away. With the remote controller the main
    /// server's host checks the devices, so the run starts directly.
    pub fn run_now(&mut self) -> bool {
        if self.launching_for_run.is_some() {
            self.toasts
                .info("Nerlnet is starting – the run begins as soon as it listens");
            return false;
        }
        let v = self.base_variant();
        if self.runs.is_busy()
            || self.workspace.is_none()
            || self.controller().is_remote()
            || self.managed_devices_down() == 0
        {
            return self.start_run(&v, "");
        }
        let n = self.launch_idle_managed_devices();
        if n == 0 {
            return self.start_run(&v, "");
        }
        self.launching_for_run = Some(Instant::now());
        self.page = Page::Run;
        self.toasts.info(format!(
            "Starting Nerlnet on {} – the run begins when it listens",
            nerl_theme::text::plural(n, "device")
        ));
        true
    }

    /// Start Nerlnet on the managed devices that do not listen yet (no run).
    pub fn start_nerlnet(&mut self) -> usize {
        let n = self.launch_idle_managed_devices();
        if n > 0 {
            self.toasts.info(format!(
                "Starting Nerlnet on {}",
                nerl_theme::text::plural(n, "device")
            ));
        }
        n
    }

    /// Stop waiting for Nerlnet before a run (the devices keep starting).
    pub fn cancel_launch_for_run(&mut self) {
        if self.launching_for_run.take().is_some() {
            self.toasts
                .info("Run not started – Nerlnet keeps starting on the devices");
        }
    }

    /// [`Self::run_now`] waiting for the devices: run once every managed device listens,
    /// stop with the cause when one failed to start, run anyway after two minutes (the
    /// run's device check then says which device does not answer).
    fn launch_for_run_step(&mut self) {
        let Some(since) = self.launching_for_run else {
            return;
        };
        let Some(ws) = self.workspace.as_ref() else {
            self.launching_for_run = None;
            return;
        };
        let managed: Vec<&crate::cluster::DeviceRuntime> = self
            .cluster
            .devices
            .iter()
            .filter(|d| ws.device_ref(&d.name).mode != LaunchMode::Manual)
            .collect();
        let failed: Vec<String> = managed
            .iter()
            .filter(|d| matches!(d.status, crate::cluster::DeviceStatus::Failed(_)))
            .map(|d| d.name.clone())
            .collect();
        if !failed.is_empty() {
            self.launching_for_run = None;
            self.toasts.error(format!(
                "Nerlnet did not start on {} – the Cluster step's log says why",
                failed.join(", ")
            ));
            self.page = Page::Cluster;
        } else if managed.iter().all(|d| Self::device_up(d))
            || since.elapsed() > Duration::from_secs(120)
        {
            self.launching_for_run = None;
            let preflight_failed = self
                .runs
                .run
                .as_ref()
                .is_some_and(|r| matches!(r.state, RunState::PreflightFailed(_)));
            if preflight_failed {
                // the run waiting on its device check goes on now
                self.runs.continue_anyway();
            } else if !self.runs.is_busy() {
                let v = self.base_variant();
                self.start_run(&v, "");
            }
        }
    }

    /// The run's device check failed: start Nerlnet on the managed devices and
    /// continue that run once they listen.
    pub fn start_nerlnet_and_continue(&mut self) {
        let n = self.launch_idle_managed_devices();
        if n == 0 {
            self.toasts.warn("These devices are started by you (launch mode Manual) – start Nerlnet there, then Run anyway");
            return;
        }
        self.launching_for_run = Some(Instant::now());
        self.toasts.info(format!(
            "Starting Nerlnet on {} – the run goes on when it listens",
            nerl_theme::text::plural(n, "device")
        ));
    }

    /// `--run` / `--sweep`: start once the build info (recorded in the manifest) is known.
    fn autostart_step(&mut self) {
        let Some(what) = self.autostart else { return };
        if self.build_task.is_some() {
            return;
        }
        self.autostart = None;
        match what {
            AutoStart::Run => {
                let v = self.base_variant();
                if !self.start_run(&v, "") {
                    self.quit_when_done = false;
                }
            }
            AutoStart::Sweep => {
                let base = self.base_variant();
                let variants = self
                    .workspace
                    .as_ref()
                    .map(|w| w.file.sweep.variants(&base))
                    .unwrap_or_default();
                if self.workspace.is_none() {
                    self.toasts.error("Open a workspace first");
                    self.quit_when_done = false;
                    return;
                }
                self.app_log.info(
                    "sweep",
                    format!(
                        "--sweep: {}",
                        nerl_theme::text::plural(variants.len(), "run")
                    ),
                );
                self.start_sweep_with(variants, true);
            }
        }
        if let Some(p) = self.pinned_page {
            self.page = p;
        }
    }

    /// Start a sweep over `variants`.
    pub fn start_sweep(&mut self, variants: Vec<Variant>) {
        self.start_sweep_with(variants, false);
    }

    /// Start a sweep; with `launch_first`, managed devices that are not
    /// running yet are started and the first run waits until they are ready
    /// (the same wait as between variants).
    fn start_sweep_with(&mut self, variants: Vec<Variant>, launch_first: bool) {
        if variants.is_empty() || self.runs.is_busy() {
            self.quit_when_done = false;
            return;
        }
        let id = format!("sweep-{}", chrono::Local::now().format("%Y%m%d-%H%M%S"));
        self.toasts
            .info(format!("Sweep started: {} runs", variants.len()));
        self.sweep = Some(SweepRun {
            id: id.clone(),
            variants,
            next: 0,
            done: Vec::new(),
            restarting_since: None,
            cancelled: false,
        });
        if launch_first && self.launch_idle_managed_devices() > 0 {
            if let Some(sw) = &mut self.sweep {
                sw.restarting_since = Some(Instant::now());
            }
            self.toasts.info("Starting Nerlnet for the sweep…");
            return;
        }
        self.advance_sweep();
    }

    /// Launch every managed device that is neither running under NerlWorld nor ready.
    fn launch_idle_managed_devices(&mut self) -> usize {
        let Some(ws) = &self.workspace else { return 0 };
        let todo: Vec<(String, crate::workspace::DeviceLaunch)> = self
            .cluster
            .devices
            .iter()
            .filter(|d| !d.is_managed_running() && !d.is_ready())
            .map(|d| (d.name.clone(), ws.device_ref(&d.name)))
            .filter(|(_, cfg)| cfg.mode != LaunchMode::Manual)
            .collect();
        for (name, cfg) in &todo {
            self.cluster
                .launch_when_port_free(name, cfg.clone(), &self.repo, true);
        }
        todo.len()
    }

    fn advance_sweep(&mut self) {
        let Some(sw) = &mut self.sweep else { return };
        if sw.cancelled || sw.next >= sw.variants.len() {
            let n = sw.done.len();
            let ok = sw.done.iter().filter(|d| d.2 == Outcome::Completed).count();
            let dirs: Vec<PathBuf> = sw.done.iter().map(|d| d.1.clone()).collect();
            self.sweep = None;
            self.toasts
                .info(format!("Sweep finished: {ok}/{n} runs completed"));
            self.compare.selected = dirs;
            self.compare.dirty = true;
            self.page = self.pinned_page.unwrap_or(Page::Compare);
            return;
        }
        let variant = sw.variants[sw.next].clone();
        let id = sw.id.clone();
        sw.next += 1;
        sw.restarting_since = None;
        if !self.start_run(&variant, &id) {
            if let Some(sw) = &mut self.sweep {
                sw.cancelled = true;
            }
            self.advance_sweep();
        } else if let Some(p) = self.pinned_page {
            self.page = p;
        }
    }

    pub fn cancel_sweep(&mut self) {
        if let Some(sw) = &mut self.sweep {
            sw.cancelled = true;
        }
        self.runs.cancel();
    }

    /// Restart every managed device (between sweep variants).
    fn restart_managed_devices(&mut self) -> usize {
        let Some(ws) = &self.workspace else { return 0 };
        let mut n = 0;
        let names: Vec<String> = self
            .cluster
            .devices
            .iter()
            .map(|d| d.name.clone())
            .collect();
        for name in names {
            let cfg = ws.device_ref(&name);
            if cfg.mode != LaunchMode::Manual {
                self.cluster.restart(&name, &cfg, &self.repo);
                n += 1;
            }
        }
        n
    }

    fn on_run_finished(&mut self, dir: PathBuf, outcome: Outcome) {
        match outcome {
            Outcome::Completed => self.toasts.ok("Run completed – results saved"),
            Outcome::Failed => self
                .toasts
                .error("Run failed – see the Run page for the cause and fix"),
            Outcome::Cancelled => self.toasts.warn("Run cancelled"),
        }
        self.refresh_history();
        self.results.selected = Some(dir.clone());
        self.results.record = None;
        self.compare.dirty = true;
        let restart = self
            .workspace
            .as_ref()
            .map(|w| w.file.run.restart_between_variants)
            .unwrap_or(true);
        // A completed run that ended its session leaves the devices ready for
        // the next one: the daemon restart is only a recovery step.
        let session_ended = self.runs.run.as_ref().is_some_and(|r| r.ends_session);
        let restart = restart && !(session_ended && outcome == Outcome::Completed);
        let Some(sw) = &mut self.sweep else { return };
        let label = self
            .runs
            .run
            .as_ref()
            .map(|r| r.prepared.variant.label.clone())
            .unwrap_or_default();
        sw.done.push((label, dir, outcome));
        if outcome == Outcome::Cancelled {
            sw.cancelled = true;
        }
        if sw.cancelled || sw.remaining() == 0 {
            self.advance_sweep();
            return;
        }
        if restart && self.restart_managed_devices() > 0 {
            if let Some(sw) = &mut self.sweep {
                sw.restarting_since = Some(Instant::now());
            }
            self.toasts.info("Restarting Nerlnet for the next variant…");
        } else {
            self.advance_sweep();
        }
    }

    // ------------------------------------------------------------------
    // Frame
    // ------------------------------------------------------------------

    /// Drain every channel; called once per frame before drawing.
    fn tick(&mut self) {
        if let Some(ips) = take_done(&mut self.ips_task) {
            self.local_ips = ips;
            self.configs_changed();
        }
        if let Some(b) = take_done(&mut self.build_task) {
            self.build = b;
        }
        if let Some((path, r)) = take_done(&mut self.csv_task) {
            if Some(&path) == self.csv_for.as_ref() {
                match r {
                    Ok(info) => {
                        self.csv_info = Some(info);
                        self.csv_error = None;
                    }
                    Err(e) => self.csv_error = Some(e),
                }
                self.findings_dirty = true;
            }
        }
        if let Some(h) = take_done(&mut self.history_task) {
            self.history = h;
        }
        if self.discovery.poll() {
            match &self.discovery.error {
                Some(e) => self.toasts.error(format!("Discovery failed: {e}")),
                None => self.app_log.info(
                    "discovery",
                    nerl_theme::text::plural(self.discovery.hosts.len(), "Nerlnet host"),
                ),
            }
        }
        if let Some((action, reports)) = take_done(&mut self.session_task) {
            let text = crate::cluster::hosts::summary(action, &reports);
            if reports.iter().all(|r| r.outcome.ok()) {
                self.toasts.ok(text.clone());
            } else {
                self.toasts.warn(text.clone());
            }
            self.monitor
                .event("session", "", text, crate::console::Level::Info);
            self.session_reports = reports;
            self.monitor.probe_now();
        }
        // Sessions deployed by our runs (after the configs were sent).
        if self.runs.run.as_ref().is_some_and(|r| {
            matches!(
                r.state,
                crate::run::RunState::Running
                    | crate::run::RunState::Paused
                    | crate::run::RunState::Finishing
            )
        }) {
            for d in &self.monitor.devices {
                if let Some(info) = d
                    .init
                    .as_ref()
                    .and_then(|s| s.session_info())
                    .filter(|i| i.active())
                {
                    self.our_sessions.insert(info.id);
                }
            }
        }
        if let Some(r) = take_done(&mut self.remote_runs_task) {
            self.remote_runs = Some(r.map(|v| self.remote_entries(&v)));
        }
        if let Some((id, r)) = take_done(&mut self.remote_action) {
            match r {
                Ok(msg) => {
                    self.toasts.ok(msg);
                    self.refresh_history();
                }
                Err(e) => self.toasts.error(format!("{id}: {e}")),
            }
            self.remote_runs_task = None;
            self.check_remote_runs();
        }
        if let Some((c, facts)) = take_done(&mut self.doctor_task) {
            self.doctor_checks = c;
            if facts.is_some() {
                self.remote_facts = facts;
            }
            self.findings_dirty = true;
            self.doctor_ran_at = Some(Instant::now());
        }
        if self.findings_dirty {
            self.recompute_findings();
        }
        let ready = self.cluster.tick(&self.repo);
        if !ready.is_empty() {
            self.monitor.device_started();
        }
        for name in ready {
            self.toasts.ok(format!("Nerlnet is ready on {name}"));
        }
        for notice in self.runs.tick() {
            let RunNotice::Finished { dir, outcome } = notice;
            self.on_run_finished(dir, outcome);
        }
        // Monitoring: probes, telemetry, alerts, control commands.
        if self.workspace.is_some() {
            if let Some((n, data)) = self.runs.run.as_ref().and_then(|r| r.live_stats.clone()) {
                if n != self.monitor_stats_seen {
                    self.monitor_stats_seen = n;
                    self.monitor.ingest_bridge_stats(&data);
                }
            }
            self.monitor.expected_down = self
                .cluster
                .devices
                .iter()
                .filter(|d| {
                    matches!(
                        d.status,
                        crate::cluster::DeviceStatus::Starting
                            | crate::cluster::DeviceStatus::Stopping
                    )
                })
                .map(|d| d.name.clone())
                .collect();
            for a in self.monitor.tick(self.runs.run.as_ref()) {
                self.toasts.warn(format!("Alert · {}", a.message));
                if self.monitor.rules.desktop_notifications {
                    crate::monitor::alerts::desktop_notify("NerlWorld alert", &a.message);
                }
            }
        }
        let mut finished = Vec::new();
        self.control_tasks.retain(|t| match t.poll() {
            Some(r) => {
                finished.push(r);
                false
            }
            None => true,
        });
        for (label, r) in finished {
            match r {
                Ok(out) => {
                    self.toasts.ok(format!("{label}: done"));
                    self.monitor.event(
                        "control",
                        "",
                        format!("{label}: {}", out.lines().last().unwrap_or("ok")),
                        crate::console::Level::Ok,
                    );
                }
                Err(e) => {
                    self.toasts.error(format!("{label}: {e}"));
                    self.monitor.event(
                        "control",
                        "",
                        format!("{label} failed: {e}"),
                        crate::console::Level::Error,
                    );
                }
            }
            self.monitor.probe_now();
        }
        self.launch_for_run_step();
        // Sweep: wait for restarted devices, then continue.
        let waiting = self.sweep.as_ref().and_then(|s| s.restarting_since);
        if let Some(since) = waiting {
            let managed: Vec<&crate::cluster::DeviceRuntime> = match self.workspace.as_ref() {
                Some(ws) => self
                    .cluster
                    .devices
                    .iter()
                    .filter(|d| ws.device_ref(&d.name).mode != LaunchMode::Manual)
                    .collect(),
                None => Vec::new(),
            };
            let managed_ready = managed.iter().all(|d| d.is_ready());
            let failed: Vec<String> = managed
                .iter()
                .filter(|d| matches!(d.status, crate::cluster::DeviceStatus::Failed(_)))
                .map(|d| d.name.clone())
                .collect();
            if !failed.is_empty() {
                // The next run cannot work: stop instead of waiting for the
                // timeout and then stalling on the device check.
                self.toasts.error(format!(
                    "Nerlnet did not start on {} – sweep stopped (see the Cluster step's log)",
                    failed.join(", ")
                ));
                if let Some(sw) = &mut self.sweep {
                    sw.cancelled = true;
                }
                self.advance_sweep();
            } else if managed_ready || since.elapsed() > Duration::from_secs(300) {
                self.advance_sweep();
            }
        }
    }

    /// `--quit-when-done`: close once the automatic run / sweep is over.
    fn quit_step(&mut self, ctx: &egui::Context) {
        if self.quit_when_done
            && self.autostart.is_none()
            && self.sweep.is_none()
            && self.runs.run.is_some()
            && !self.runs.is_busy()
        {
            self.quit_when_done = false;
            ctx.send_viewport_cmd(egui::ViewportCommand::Close);
        }
    }

    /// `--screenshot`: let background jobs settle, capture, then close the window.
    fn autoshot_step(&mut self, ctx: &egui::Context) {
        let started = self.started_at;
        let Some((path, frames, after)) = &mut self.autoshot else {
            return;
        };
        if let Some(after) = after {
            // Delayed capture: wait, then shoot within the next frames.
            ctx.request_repaint_after(Duration::from_millis(100));
            if started.elapsed() < *after {
                return;
            }
            *after = Duration::ZERO;
            if *frames < 50 {
                *frames = 50;
            }
        }
        *frames += 1;
        ctx.request_repaint_after(Duration::from_millis(50));
        if *frames == 60 {
            let path = path.clone();
            ctx.request_screenshot(move |img| {
                let [w, h] = img.resolution();
                let bytes: Vec<u8> = img.pixels().iter().flat_map(|p| p.to_array()).collect();
                if let Some(buf) = image::RgbaImage::from_raw(w as u32, h as u32, bytes) {
                    let _ = buf.save(&path);
                }
            });
        } else if *frames == 90 {
            ctx.send_viewport_cmd(egui::ViewportCommand::Close);
        }
    }

    /// Facts the status LEDs are derived from.
    pub fn nav_facts(&self) -> crate::nav::NavFacts {
        use crate::nav::RunFact;
        use crate::run::RunState;
        let sev =
            |s: nerl_model::Severity| self.findings.iter().filter(|f| f.severity == s).count();
        let run = match self.runs.run.as_ref().map(|r| &r.state) {
            None => RunFact::None,
            Some(
                RunState::Preflight
                | RunState::Starting
                | RunState::Connecting
                | RunState::Staging
                | RunState::Initializing
                | RunState::SendingJsons,
            ) => RunFact::Starting,
            Some(RunState::PreflightFailed(_)) => RunFact::Failed,
            Some(RunState::Running | RunState::Finishing | RunState::Fetching) => RunFact::Running,
            Some(RunState::Paused | RunState::Detached) => RunFact::Paused,
            Some(RunState::Disconnected) => RunFact::Starting,
            Some(RunState::Finished(Outcome::Completed)) => RunFact::Completed,
            Some(RunState::Finished(Outcome::Failed)) => RunFact::Failed,
            Some(RunState::Finished(Outcome::Cancelled)) => RunFact::Cancelled,
        };
        let has_phases = self
            .results
            .record
            .as_ref()
            .is_some_and(|r| !r.phases.is_empty());
        let completed = self
            .results
            .manifest
            .as_ref()
            .is_some_and(|m| m.status == "completed");
        use crate::cluster::DeviceStatus;
        crate::nav::NavFacts {
            workspace_open: self.workspace.is_some(),
            configs_complete: self.configs.is_complete(),
            config_errors: sev(nerl_model::Severity::Error),
            config_warnings: sev(nerl_model::Severity::Warning),
            variant: self.base_variant().label,
            doctor_ran: !self.doctor_checks.is_empty(),
            doctor_fail: self
                .doctor_checks
                .iter()
                .filter(|c| c.status == crate::doctor::CheckStatus::Fail)
                .count(),
            doctor_warn: self
                .doctor_checks
                .iter()
                .filter(|c| c.status == crate::doctor::CheckStatus::Warn)
                .count(),
            devices: self.cluster.devices.len(),
            devices_starting: self
                .cluster
                .devices
                .iter()
                .filter(|d| matches!(d.status, DeviceStatus::Starting | DeviceStatus::Stopping))
                .count()
                + self
                    .monitor
                    .devices
                    .iter()
                    .filter(|d| d.health == crate::monitor::Health::Starting)
                    .count(),
            devices_listening: self
                .cluster
                .devices
                .iter()
                .filter(|d| {
                    matches!(d.status, DeviceStatus::Ready | DeviceStatus::Busy)
                        || matches!(
                            self.monitor.health_of(&d.name),
                            crate::monitor::Health::Waiting | crate::monitor::Health::Running
                        )
                })
                .count(),
            devices_failed: self
                .cluster
                .devices
                .iter()
                .filter(|d| matches!(d.status, DeviceStatus::Failed(_)))
                .count(),
            machines_probed: self
                .monitor
                .devices
                .iter()
                .any(|d| d.health != crate::monitor::Health::Unknown),
            machines_up: self
                .monitor
                .devices
                .iter()
                .filter(|d| {
                    !matches!(
                        d.health,
                        crate::monitor::Health::Down | crate::monitor::Health::Unknown
                    )
                })
                .count(),
            run,
            active_alerts: self.monitor.active_alerts(),
            runs_total: self.history.len(),
            selected_has_results: has_phases && completed,
            selected_partial: has_phases && !completed,
            partial_reason: self
                .results
                .record
                .as_ref()
                .map(|r| r.partial_reasons())
                .filter(|v| !v.is_empty())
                .map(|v| v.join("; ")),
            compare_rows: self.compare.rows.len(),
            exported: self.last_export.is_some(),
        }
    }

    /// Record LED colour changes; returns ("14:32", elapsed) since the last change of `key`.
    pub fn led_since(&mut self, key: &str, led: crate::nav::Led) -> (String, Duration) {
        let now = Instant::now();
        let entry = self
            .led_since
            .entry(key.to_string())
            .or_insert_with(|| (led, now, chrono::Local::now().format("%H:%M").to_string()));
        if entry.0 != led {
            *entry = (led, now, chrono::Local::now().format("%H:%M").to_string());
        }
        (entry.2.clone(), now.duration_since(entry.1))
    }

    fn apply_theme(&mut self, ctx: &egui::Context) {
        if self.theme_applied != Some(self.mode) {
            nerl_theme::apply(ctx, self.mode);
            self.theme_applied = Some(self.mode);
        }
    }

    pub fn toggle_theme(&mut self) {
        self.mode = self.mode.toggled();
        self.theme_from_cli = false;
        self.persist_settings();
    }
}

impl NerlWorldApp {
    /// Ask for the next logic tick while something is in flight (elapsed
    /// timers, spinners, runs, monitoring); works with the window hidden too.
    fn schedule_wakeups(&self, ctx: &egui::Context) {
        if self.runs.is_busy()
            || self.sweep.is_some()
            || self.autostart.is_some()
            || self.cluster.any_starting()
            || self.doctor_running()
            || self.splash_until.is_some()
            || !self.toasts.is_empty()
            || !self.control_tasks.is_empty()
        {
            ctx.request_repaint_after(Duration::from_millis(250));
        } else if self.workspace.is_some() && self.monitor.auto_refresh {
            // Wake up for the next probe round (rate is capped inside the monitor).
            ctx.request_repaint_after(
                self.monitor
                    .next_probe_in()
                    .unwrap_or(Duration::from_secs(1))
                    .max(Duration::from_millis(500)),
            );
        }
    }
}

impl eframe::App for NerlWorldApp {
    /// Everything that is not drawing: background jobs, the run and sweep
    /// controllers, monitoring, unattended start / quit. eframe calls this
    /// before every frame *and* while the window is hidden or covered (when a
    /// repaint was requested), so runs and sweeps progress at full speed even
    /// when nothing is painted (an unattended `--run` behind other windows
    /// used to wait minutes between steps).
    fn logic(&mut self, ctx: &egui::Context, _frame: &mut eframe::Frame) {
        self.tick();
        self.autostart_step();
        self.quit_step(ctx);
        if self.autoshot.is_some() {
            // a pending `--screenshot` needs real frames, even behind other windows
            ctx.send_viewport_cmd(egui::ViewportCommand::RequestPaintWhileHidden);
        }
        self.schedule_wakeups(ctx);
    }

    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        let ctx = ui.ctx().clone();
        self.apply_theme(&ctx);
        nerl_theme::anim::set_reduce_motion(&ctx, self.settings.reduce_motion);
        views::shell::show(self, ui);
        self.frame_count += 1;
        if self.frame_count == 2 {
            if let Some([w, h]) = self.pending_size.take() {
                ctx.send_viewport_cmd(egui::ViewportCommand::InnerSize(egui::vec2(w, h)));
            }
        }
        self.autoshot_step(&ctx);
    }

    fn on_exit(&mut self) {
        self.runs.cancel();
        self.cluster.shutdown_all();
        self.save_workspace();
        self.persist_settings();
    }
}
