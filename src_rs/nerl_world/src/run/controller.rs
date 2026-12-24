//! The run controller: one run at a time, driven by bridge events.
//!
//! State machine (all transitions happen in [`RunController::tick`], called
//! every frame; nothing here blocks):
//!
//! ```text
//! Preflight ─▶ Starting ─▶ Initializing ─┬─▶ Running ───────────────▶ Finished
//!     │                                  └─▶ SendingJsons ─▶ Paused ⇄ Running (step mode)
//!     └─▶ PreflightFailed (user: continue / abort)
//! ```
//!
//! A remote run (bridge on the main server's host over SSH) connects first,
//! checks the devices from that host, uploads its inputs and fetches the
//! results before it finishes:
//!
//! ```text
//! Connecting ─▶ (PreflightFailed) ─▶ Staging ─▶ Initializing … Running ─▶ Fetching ─▶ Finished
//! ```
// BridgeError (the protocol's error payload, kept by value in the UI) is the error type here
#![allow(clippy::result_large_err)]

use super::entities::EntityBoard;
use super::prepare::PreparedRun;
use super::timeline::Timeline;
use crate::bridge::client::Requester;
use crate::bridge::protocol::PROTOCOL_VERSION;
use crate::bridge::{BridgeClient, BridgeError, BridgeEvent, BridgeMsg, BridgeSpec};
use crate::console::{Level, LogBuffer};
use crate::proc::Waker;
use crate::remote::stage::{self, Bundle, Progress, UploadReport};
use crate::results::fl::FlRound;
use crate::results::model::RunRecord;
use crate::task::Task;
use crate::workspace::RunOptions;
use serde_json::{json, Value};
use std::collections::{HashMap, VecDeque};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{channel, Receiver};
use std::sync::Arc;
use std::time::{Duration, Instant};

/// How long a cancel may take before the bridge is killed.
const CANCEL_GRACE: Duration = Duration::from_secs(8);
const SOURCE: &str = "run";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Outcome {
    Completed,
    Failed,
    Cancelled,
}

impl Outcome {
    pub fn label(self) -> &'static str {
        match self {
            Outcome::Completed => "completed",
            Outcome::Failed => "failed",
            Outcome::Cancelled => "cancelled",
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum RunState {
    /// Checking that every device answers on the init port.
    Preflight,
    /// Some devices did not answer (names with addresses).
    PreflightFailed(Vec<String>),
    /// Bridge process starting.
    Starting,
    /// ApiServer.initialization running.
    Initializing,
    SendingJsons,
    Running,
    /// Step mode: waiting for the user to run the next phase.
    Paused,
    /// Exporting results.
    Finishing,
    /// Remote run: SSH connection, bridge start-up and handshake.
    Connecting,
    /// Remote run: uploading the inputs to the main server's host.
    Staging,
    /// Remote run: copying the results back into the run folder.
    Fetching,
    /// Detached remote run: the connection dropped; reconnecting (the run goes on on the host).
    Disconnected,
    /// Detached remote run: NerlWorld let go of it; it runs on the host (Reattach / Stop on host).
    Detached,
    Finished(Outcome),
}

impl RunState {
    pub fn label(&self) -> &'static str {
        match self {
            RunState::Preflight => "Checking devices",
            RunState::PreflightFailed(_) => "Devices unreachable",
            RunState::Starting => "Starting bridge",
            RunState::Initializing => "Initializing ApiServer",
            RunState::SendingJsons => "Sending configs",
            RunState::Running => "Running",
            RunState::Paused => "Paused",
            RunState::Finishing => "Exporting",
            RunState::Connecting => "Connecting to the main server host",
            RunState::Staging => "Uploading inputs",
            RunState::Fetching => "Fetching results",
            RunState::Disconnected => "Connection lost – reconnecting",
            RunState::Detached => "Running on the host (detached)",
            RunState::Finished(Outcome::Completed) => "Completed",
            RunState::Finished(Outcome::Failed) => "Failed",
            RunState::Finished(Outcome::Cancelled) => "Cancelled",
        }
    }

    pub fn is_finished(&self) -> bool {
        matches!(self, RunState::Finished(_))
    }
}

/// Things the app should react to.
#[derive(Clone, Debug, PartialEq)]
pub enum RunNotice {
    Finished { dir: PathBuf, outcome: Outcome },
}

/// The run being executed (kept after it finishes so the Run view can show it).
pub struct ActiveRun {
    pub prepared: PreparedRun,
    pub state: RunState,
    pub timeline: Timeline,
    pub entities: EntityBoard,
    pub record: RunRecord,
    pub fl_live: Vec<FlRound>,
    pub errors: Vec<BridgeError>,
    pub console: LogBuffer,
    pub started: Instant,
    pub finished: Option<Instant>,
    /// (index, total, name, type) of the phase that started last.
    pub current_phase: Option<(usize, usize, String, String)>,
    pub has_next_phase: bool,
    pub step_mode: bool,
    /// Latest `statistics` answer of the bridge and a counter bumped on each new one.
    pub live_stats: Option<(u64, Value)>,
    /// The bridge supports sessions (bridge 1.1: `end_session`, run option
    /// `end_session_after_run`); `None` until its `ready` event.
    pub sessions_supported: Option<bool>,
    /// `run_all` was asked to end the session on every device after the last phase.
    pub ends_session: bool,
    /// The bridge runs on the main server's host (remote controller).
    pub remote: Option<RemoteRun>,
    bridge: Option<BridgeClient>,
    spec: BridgeSpec,
    options: RunOptions,
    pending: HashMap<u64, String>,
    cancel_at: Option<Instant>,
    preflight_rx: Option<Receiver<Vec<String>>>,
    /// The bridge starts once the previous run's bridge has exited (its
    /// ApiServer receiver holds the apiServer port), at the latest at this
    /// instant (then the old bridge is killed).
    spawn_at: Option<Instant>,
    waker: Waker,
}

/// What a background step of a remote run produced.
enum RemoteStep {
    /// hello answer and the devices that did not answer from the host.
    Connected(Result<(Value, Vec<String>), BridgeError>),
    /// work directory, bundle, upload report, run host started (detached runs).
    Staged(Result<(String, Bundle, UploadReport, bool), BridgeError>),
    Fetched(Result<Vec<PathBuf>, BridgeError>),
}

/// Reconnect backoff of a detached run: 2, 4, 8 … 60 s, for up to 30 minutes.
pub const RECONNECT_GIVE_UP: Duration = Duration::from_secs(30 * 60);

pub fn reconnect_delay(attempt: u32) -> Duration {
    Duration::from_secs((2u64 << attempt.min(5)).min(60))
}

/// The connection of a detached run (bridge 1.3 run host, `--attach`).
#[derive(Clone, Debug, Default)]
pub struct AttachState {
    /// The run host was started (from then on the bridge connection is an `--attach` relay).
    pub spawned: bool,
    /// The connection announced `attached` (it is not just an ssh that may still fail).
    pub attached: bool,
    /// Lines up to `replay_done` are replayed.
    pub replaying: bool,
    /// The host is alive (`attached.host_alive`).
    pub host_alive: bool,
    /// The highest sequence number received.
    pub last_seq: u64,
    /// The highest command id the host has received.
    pub host_last_cmd_id: u64,
    /// The highest response id seen (replayed or live).
    pub max_seen_id: u64,
    /// When the connection dropped, reconnect attempts so far, next attempt, given up.
    pub lost_since: Option<Instant>,
    pub attempt: u32,
    pub next_attempt: Option<Instant>,
    pub gave_up: bool,
    /// The user detached (or another NerlWorld took over): no reconnect.
    pub user_detach: bool,
    /// Replay mode of the next attach (`state` after a NerlWorld restart).
    pub next_replay: &'static str,
}

/// State of a remote run (see [`crate::remote`]).
pub struct RemoteRun {
    /// `user@host[:port]`.
    pub label: String,
    /// Name of the run's work directory on the host.
    pub run_id: String,
    /// Upload progress (Staging).
    pub progress: Arc<Progress>,
    /// The host's `hello` answer (versions, interpreter, addresses).
    pub host: Value,
    /// The run's work directory on the host.
    pub workdir: String,
    /// What the upload did.
    pub upload: Option<UploadReport>,
    csv_rel: String,
    preflight: Vec<(String, String)>,
    cancel: Arc<AtomicBool>,
    task: Option<Task<RemoteStep>>,
    /// The outcome to finalize with once the results are fetched.
    pending_outcome: Option<Outcome>,
    fetched: bool,
    /// The last stderr lines (ssh's own messages explain a failed connection).
    stderr_tail: VecDeque<String>,
    /// The run runs in a run host on the host (bridge capability `detach` and `detach: true`).
    pub detached_mode: bool,
    pub attach: AttachState,
    /// Commands sent and not answered yet (resent after a reconnect, with their ids).
    sent: std::collections::BTreeMap<u64, (String, Value)>,
    /// The run finished on the host (the outcome), possibly while disconnected.
    finished_seen: Option<Outcome>,
    /// When remote.json was last written.
    saved_at: Option<Instant>,
}

impl RemoteRun {
    pub fn is_busy(&self) -> bool {
        self.task.is_some()
    }

    fn new(label: String, run_id: String, preflight: Vec<(String, String)>) -> RemoteRun {
        RemoteRun {
            label,
            run_id,
            progress: Arc::new(Progress::default()),
            host: Value::Null,
            workdir: String::new(),
            upload: None,
            csv_rel: String::new(),
            preflight,
            cancel: Arc::new(AtomicBool::new(false)),
            task: None,
            pending_outcome: None,
            fetched: false,
            stderr_tail: VecDeque::new(),
            detached_mode: false,
            attach: AttachState {
                next_replay: "full",
                ..Default::default()
            },
            sent: Default::default(),
            finished_seen: None,
            saved_at: None,
        }
    }
}

/// `remote.json` in a run folder: how to find a detached run on its host again.
#[derive(Clone, Debug, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct RemoteRecord {
    pub run_id: String,
    pub label: String,
    #[serde(default)]
    pub host: String,
    #[serde(default)]
    pub user: String,
    #[serde(default)]
    pub port: u16,
    #[serde(default)]
    pub workdir: String,
    #[serde(default)]
    pub last_seq: u64,
    /// running | disconnected | detached | finished
    #[serde(default)]
    pub state: String,
    #[serde(default)]
    pub experiment_name: String,
    #[serde(default)]
    pub updated_at: String,
}

pub const REMOTE_RECORD: &str = "remote.json";

impl RemoteRecord {
    pub fn load(dir: &std::path::Path) -> Option<RemoteRecord> {
        serde_json::from_str(&std::fs::read_to_string(dir.join(REMOTE_RECORD)).ok()?).ok()
    }

    /// Not finished locally: the run may still run (or have results) on its host.
    pub fn pending(&self) -> bool {
        self.state != "finished"
    }
}

impl ActiveRun {
    pub fn elapsed(&self) -> Duration {
        self.finished
            .unwrap_or_else(Instant::now)
            .saturating_duration_since(self.started)
    }

    pub fn is_cancelling(&self) -> bool {
        self.cancel_at.is_some() && !self.state.is_finished()
    }
}

/// Owns the active run plus bridges that are shutting down.
#[derive(Default)]
pub struct RunController {
    pub run: Option<ActiveRun>,
    retiring: Vec<BridgeClient>,
}

impl RunController {
    /// True while a run is in progress (not finished).
    pub fn is_busy(&self) -> bool {
        self.run.as_ref().is_some_and(|r| !r.state.is_finished())
    }

    /// Start a run. `preflight` lists (label, ip) pairs whose init port must answer first;
    /// pass an empty list to skip the check.
    pub fn start(
        &mut self,
        prepared: PreparedRun,
        spec: BridgeSpec,
        options: RunOptions,
        preflight: Vec<(String, String)>,
        waker: Waker,
    ) {
        if let Some(old) = self.run.take() {
            if let Some(b) = old.bridge {
                self.retiring.push(b);
            }
        }
        let mut console = LogBuffer::default();
        console.info(
            SOURCE,
            format!("Run folder: {}", crate::paths::display(&prepared.dir)),
        );
        console.info(SOURCE, format!("Variant: {}", prepared.variant.label));
        let timeline = Timeline::build(&prepared.exp);
        let entities = EntityBoard::build(&prepared.dc, &prepared.exp);
        let record = RunRecord {
            experiment_name: prepared.experiment_name.clone(),
            ..Default::default()
        };
        let mut run = ActiveRun {
            prepared,
            state: RunState::Preflight,
            timeline,
            entities,
            record,
            fl_live: Vec::new(),
            errors: Vec::new(),
            console,
            started: Instant::now(),
            finished: None,
            current_phase: None,
            has_next_phase: true,
            step_mode: options.step_mode,
            live_stats: None,
            sessions_supported: None,
            ends_session: false,
            remote: None,
            bridge: None,
            spec,
            options,
            pending: HashMap::new(),
            cancel_at: None,
            preflight_rx: None,
            spawn_at: None,
            waker: waker.clone(),
        };
        if let Some(spec) = &run.spec.remote {
            // the devices are checked from the main server's host once the bridge runs there
            run.console.info(
                SOURCE,
                format!("Main server connection: SSH to {}", spec.target.label()),
            );
            run.remote = Some(RemoteRun::new(
                spec.target.label(),
                Some(crate::remote::run_id_for(&run.prepared.dir))
                    .filter(|id| crate::remote::ssh::valid_run_id(id))
                    .unwrap_or_else(|| {
                        format!("run-{}", chrono::Local::now().format("%Y%m%d-%H%M%S"))
                    }),
                preflight,
            ));
            request_spawn(&mut run);
        } else if preflight.is_empty() {
            request_spawn(&mut run);
        } else {
            let (tx, rx) = channel();
            run.console.info(
                SOURCE,
                format!(
                    "Checking {} on port {}…",
                    nerl_theme::text::plural(preflight.len(), "device"),
                    crate::paths::NERLNET_INIT_PORT
                ),
            );
            std::thread::spawn(move || {
                let unreachable: Vec<String> = preflight
                    .into_iter()
                    .filter(|(_, ip)| {
                        !crate::cluster::reach::tcp_open(
                            ip,
                            crate::paths::NERLNET_INIT_PORT,
                            Duration::from_millis(1500),
                        )
                    })
                    .map(|(name, ip)| format!("{name} ({ip})"))
                    .collect();
                let _ = tx.send(unreachable);
                waker();
            });
            run.preflight_rx = Some(rx);
        }
        self.run = Some(run);
    }

    /// After a failed pre-flight: start anyway.
    pub fn continue_anyway(&mut self) {
        if let Some(run) = &mut self.run {
            if matches!(run.state, RunState::PreflightFailed(_)) {
                if run.remote.is_some() {
                    start_staging(run);
                } else {
                    request_spawn(run);
                }
            }
        }
    }

    /// Step mode: run the next phase.
    pub fn next_phase(&mut self) {
        if let Some(run) = &mut self.run {
            if run.state == RunState::Paused && run.has_next_phase {
                send(run, "run_phase", json!({}));
                run.state = RunState::Running;
            }
        }
    }

    /// Collect communication statistics now (only between phases, in step mode).
    pub fn request_statistics(&mut self) -> Result<(), String> {
        match &mut self.run {
            Some(run) if run.state == RunState::Paused => {
                send(run, "statistics", json!({}));
                Ok(())
            }
            _ => Err("statistics can be collected between phases of a step-mode run".into()),
        }
    }

    /// Step mode: stop after the phases run so far and export.
    pub fn finish_now(&mut self) {
        if let Some(run) = &mut self.run {
            if run.state == RunState::Paused {
                send(run, "export", json!({}));
                run.state = RunState::Finishing;
            }
        }
    }

    /// Cancel the run (soft first; the bridge is killed after a grace period).
    pub fn cancel(&mut self) {
        let mut notices = Vec::new();
        if let Some(run) = &mut self.run {
            if let Some(r) = &run.remote {
                r.cancel.store(true, Ordering::SeqCst);
            }
            let detached = run.remote.as_ref().is_some_and(|r| r.detached_mode);
            if detached && matches!(run.state, RunState::Disconnected | RunState::Detached) {
                // nothing is attached: stop the run host directly
                stop_on_host(run);
                finalize(run, Outcome::Cancelled, &mut notices, &mut self.retiring);
                return;
            }
            match run.state {
                RunState::Finished(_) => {}
                RunState::Preflight
                | RunState::PreflightFailed(_)
                | RunState::Connecting
                | RunState::Staging
                | RunState::Fetching => {
                    finalize(run, Outcome::Cancelled, &mut notices, &mut self.retiring)
                }
                _ => {
                    run.console
                        .warn(SOURCE, "Cancelling… (waiting for the ApiServer to stop)");
                    send(run, "cancel", json!({}));
                    run.cancel_at = Some(Instant::now());
                }
            }
        }
    }

    /// Process everything that arrived since the last frame.
    pub fn tick(&mut self) -> Vec<RunNotice> {
        let mut notices = Vec::new();
        self.retiring.retain(BridgeClient::is_running);
        let Some(run) = &mut self.run else {
            return notices;
        };

        if let Some(rx) = &run.preflight_rx {
            if let Ok(unreachable) = rx.try_recv() {
                run.preflight_rx = None;
                if unreachable.is_empty() {
                    run.console
                        .ok(SOURCE, "All devices answer on the Nerlnet init port");
                    request_spawn(run);
                } else {
                    run.console.warn(
                        SOURCE,
                        format!("Not answering on port 8484: {}", unreachable.join(", ")),
                    );
                    run.state = RunState::PreflightFailed(unreachable);
                }
            }
        }

        // start the bridge once the previous run's bridge (and its ApiServer receiver on
        // the apiServer port) is gone: a sweep's next variant failed with "port already in use"
        if let Some(deadline) = run.spawn_at {
            match spawn_decision(self.retiring.len(), Instant::now(), deadline) {
                SpawnDecision::Wait => {}
                SpawnDecision::Spawn { kill_previous } => {
                    if kill_previous {
                        run.console.warn(
                            SOURCE,
                            "The previous run's bridge did not exit in time; stopping it",
                        );
                    }
                    for mut b in self.retiring.drain(..) {
                        b.kill();
                    }
                    run.spawn_at = None;
                    spawn_bridge(run);
                }
            }
        }

        let step = run
            .remote
            .as_mut()
            .and_then(|r| crate::task::take_done(&mut r.task));
        if let Some(step) = step {
            on_remote_step(run, step, &mut notices, &mut self.retiring);
        }

        let msgs = run
            .bridge
            .as_ref()
            .map(BridgeClient::poll)
            .unwrap_or_default();
        for msg in msgs {
            if run.state.is_finished() {
                // Late output (shutdown chatter) still goes to the console.
                if let BridgeMsg::Stderr(l) = &msg {
                    run.console.push(Level::guess(l), "python", l.clone());
                }
                continue;
            }
            handle(run, msg, &mut notices, &mut self.retiring);
        }

        if let Some(at) = run.cancel_at {
            // a remote run fetching its (partial) results is not killed
            if !run.state.is_finished()
                && run.state != RunState::Fetching
                && at.elapsed() > CANCEL_GRACE
            {
                run.console.warn(
                    SOURCE,
                    "The ApiServer did not stop in time; killing the bridge",
                );
                if run.remote.as_ref().is_some_and(|r| r.detached_mode) {
                    // killing the local ssh would leave the run host running
                    stop_on_host(run);
                }
                if let Some(b) = &mut run.bridge {
                    b.kill();
                }
                finalize(run, Outcome::Cancelled, &mut notices, &mut self.retiring);
            }
        }
        reconnect_step(run);
        save_remote_record(run, false);
        notices
    }

    /// Detached remote run: let go of it (it continues on the host).
    pub fn detach(&mut self) -> Result<(), String> {
        let Some(run) = &mut self.run else {
            return Err("no run".into());
        };
        let ok = run
            .remote
            .as_ref()
            .is_some_and(|r| r.detached_mode && r.attach.attached)
            && !run.state.is_finished();
        if !ok {
            return Err("only an attached remote run can be detached".into());
        }
        if let Some(r) = &mut run.remote {
            r.attach.user_detach = true;
        }
        run.console
            .info(SOURCE, "Detaching – the run continues on the host");
        if let Some(b) = &mut run.bridge {
            let _ = b.send("detach", json!({"end": false}));
        }
        Ok(())
    }

    /// Detached remote run: connect again now (after a detach, or when reconnecting gave up).
    pub fn reattach_now(&mut self) {
        let Some(run) = &mut self.run else { return };
        if !matches!(run.state, RunState::Detached | RunState::Disconnected) {
            return;
        }
        if let Some(r) = &mut run.remote {
            r.attach.user_detach = false;
            r.attach.gave_up = false;
            r.attach.attempt = 0;
            r.attach.lost_since = Some(Instant::now());
            r.attach.next_attempt = Some(Instant::now());
        }
        run.state = RunState::Disconnected;
    }

    /// Reattach to a detached run whose NerlWorld was closed: the run folder (configs,
    /// manifest, remote.json) and the run host on the main server's host.
    pub fn reattach(
        &mut self,
        prepared: PreparedRun,
        record: &RemoteRecord,
        spec: BridgeSpec,
        options: RunOptions,
        waker: Waker,
    ) {
        if let Some(old) = self.run.take() {
            if let Some(b) = old.bridge {
                self.retiring.push(b);
            }
        }
        let mut console = LogBuffer::default();
        console.info(
            SOURCE,
            format!(
                "Reattaching to run {} on {} ({})",
                record.run_id,
                record.label,
                crate::paths::display(&prepared.dir)
            ),
        );
        let timeline = Timeline::build(&prepared.exp);
        let entities = EntityBoard::build(&prepared.dc, &prepared.exp);
        let record_run = RunRecord {
            experiment_name: prepared.experiment_name.clone(),
            ..Default::default()
        };
        let mut remote = RemoteRun::new(record.label.clone(), record.run_id.clone(), Vec::new());
        remote.detached_mode = true;
        remote.attach.spawned = true;
        remote.workdir = record.workdir.clone();
        remote.attach.lost_since = Some(Instant::now());
        remote.attach.next_attempt = Some(Instant::now());
        remote.attach.next_replay = "state";
        self.run = Some(ActiveRun {
            prepared,
            state: RunState::Disconnected,
            timeline,
            entities,
            record: record_run,
            fl_live: Vec::new(),
            errors: Vec::new(),
            console,
            started: Instant::now(),
            finished: None,
            current_phase: None,
            has_next_phase: true,
            step_mode: false,
            live_stats: None,
            sessions_supported: Some(true),
            ends_session: false,
            remote: Some(remote),
            bridge: None,
            spec,
            options,
            pending: HashMap::new(),
            cancel_at: None,
            preflight_rx: None,
            spawn_at: None,
            waker,
        });
    }
}

/// Detached run, disconnected: try again when the backoff allows it.
fn reconnect_step(run: &mut ActiveRun) {
    if run.state != RunState::Disconnected || run.bridge.is_some() {
        return;
    }
    let Some(r) = &mut run.remote else { return };
    if r.attach.gave_up || r.attach.user_detach {
        return;
    }
    let now = Instant::now();
    if r.attach
        .lost_since
        .is_some_and(|t| now.duration_since(t) > RECONNECT_GIVE_UP)
    {
        r.attach.gave_up = true;
        run.console.error(
            SOURCE,
            "Could not reconnect for 30 minutes – the run may still go on on the host: Reattach, or Stop on host",
        );
        return;
    }
    if r.attach.next_attempt.is_some_and(|t| now < t) {
        return;
    }
    r.attach.attempt += 1;
    r.attach.next_attempt = Some(now + reconnect_delay(r.attach.attempt));
    let from = r.attach.last_seq + 1;
    let mode = r.attach.next_replay;
    spawn_attach(run, from, mode);
}

/// Open the event connection of a detached run: `nerlnet bridge --attach <id> --from-seq N`.
fn spawn_attach(run: &mut ActiveRun, from_seq: u64, replay: &str) {
    let Some(r) = &mut run.remote else { return };
    r.attach.attached = false;
    r.attach.replaying = false;
    let mut spec = run.spec.clone();
    spec.remote_args = vec![
        "--attach".into(),
        r.run_id.clone(),
        "--from-seq".into(),
        from_seq.to_string(),
        "--replay".into(),
        replay.to_string(),
    ];
    match BridgeClient::spawn(&spec, run.waker.clone()) {
        Ok(b) => {
            run.console.info(
                SOURCE,
                format!(
                    "Attaching to run {} on {} (from event {from_seq}, {replay} replay)",
                    r.run_id, r.label
                ),
            );
            run.bridge = Some(b);
        }
        Err(e) => run.console.error(SOURCE, format!("cannot attach: {e}")),
    }
}

/// `nerlnet bridge kill <run id>` on the host, in the background (a local ssh kill alone
/// would leave the run host running).
fn stop_on_host(run: &mut ActiveRun) {
    let (Some(r), Some(spec)) = (&run.remote, &run.spec.remote) else {
        return;
    };
    run.console
        .warn(SOURCE, format!("Stopping run {} on {}…", r.run_id, r.label));
    let spec = spec.clone();
    let run_id = r.run_id.clone();
    std::thread::spawn(move || {
        let _ = crate::remote::admin(&spec, &["kill", &run_id, "--json"], Duration::from_secs(60));
    });
}

/// Keep `remote.json` in the run folder current (every few seconds, or now with `force`).
fn save_remote_record(run: &mut ActiveRun, force: bool) {
    let (Some(r), Some(spec)) = (&mut run.remote, &run.spec.remote) else {
        return;
    };
    if !r.detached_mode || r.run_id.is_empty() {
        return;
    }
    if !force
        && r.saved_at
            .is_some_and(|t| t.elapsed() < Duration::from_secs(3))
    {
        return;
    }
    r.saved_at = Some(Instant::now());
    let state = match run.state {
        RunState::Finished(_) => "finished",
        RunState::Disconnected => "disconnected",
        RunState::Detached => "detached",
        _ => "running",
    };
    let rec = RemoteRecord {
        run_id: r.run_id.clone(),
        label: r.label.clone(),
        host: spec.target.host.clone(),
        user: spec.target.user.clone(),
        port: spec.target.port,
        workdir: r.workdir.clone(),
        last_seq: r.attach.last_seq,
        state: state.into(),
        experiment_name: run.prepared.experiment_name.clone(),
        updated_at: chrono::Local::now().to_rfc3339(),
    };
    if let Ok(text) = serde_json::to_string_pretty(&rec) {
        let _ = crate::config::write_atomic(&run.prepared.dir.join(REMOTE_RECORD), &text);
    }
}

/// How long a new run waits for the previous run's bridge to exit.
pub const PREVIOUS_BRIDGE_GRACE: Duration = Duration::from_secs(8);

/// What a run waiting for its bridge does now.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SpawnDecision {
    /// The previous bridge is still exiting (it holds the apiServer port).
    Wait,
    /// Start the bridge (stopping the previous ones first when they overstayed).
    Spawn { kill_previous: bool },
}

pub fn spawn_decision(previous_running: usize, now: Instant, deadline: Instant) -> SpawnDecision {
    if previous_running == 0 {
        SpawnDecision::Spawn {
            kill_previous: false,
        }
    } else if now >= deadline {
        SpawnDecision::Spawn {
            kill_previous: true,
        }
    } else {
        SpawnDecision::Wait
    }
}

/// Start the bridge on the next tick, after the previous bridge has exited.
fn request_spawn(run: &mut ActiveRun) {
    run.state = if run.remote.is_some() {
        RunState::Connecting
    } else {
        RunState::Starting
    };
    run.spawn_at = Some(Instant::now() + PREVIOUS_BRIDGE_GRACE);
}

fn spawn_bridge(run: &mut ActiveRun) {
    run.state = if run.remote.is_some() {
        RunState::Connecting
    } else {
        RunState::Starting
    };
    match BridgeClient::spawn(&run.spec, run.waker.clone()) {
        Ok(b) => {
            if run.remote.is_some() {
                run.console
                    .info(SOURCE, format!("Connecting: {}", run.spec.describe()));
            } else {
                run.console.info(
                    SOURCE,
                    format!(
                        "Bridge started with {} (pid {})",
                        run.spec.python.display(),
                        b.pid()
                    ),
                );
            }
            run.bridge = Some(b);
        }
        Err(e) => {
            run.errors.push(BridgeError {
                kind: "SpawnError".into(),
                message: e.clone(),
                hint: if run.remote.is_some() {
                    "Install an OpenSSH client on this computer (the Doctor's Remote controller checks show what is missing).".into()
                } else {
                    "Pick a valid Python interpreter (Doctor tab) – the Nerlnet venv is created by ./NerlnetJupyterLaunch.sh.".into()
                },
                ..Default::default()
            });
            run.console.error(SOURCE, e);
            let mut sink = Vec::new();
            let mut retiring = Vec::new();
            finalize(run, Outcome::Failed, &mut sink, &mut retiring);
        }
    }
}

fn send(run: &mut ActiveRun, cmd: &str, args: Value) {
    let Some(bridge) = &mut run.bridge else {
        return;
    };
    let keep = run
        .remote
        .as_ref()
        .is_some_and(|r| r.detached_mode)
        .then(|| args.clone());
    match bridge.send(cmd, args) {
        Ok(id) => {
            run.pending.insert(id, cmd.to_string());
            if let (Some(args), Some(r)) = (keep, &mut run.remote) {
                r.sent.insert(id, (cmd.to_string(), args));
            }
        }
        Err(e) => run
            .console
            .error(SOURCE, format!("cannot send '{cmd}': {e}")),
    }
}

/// A path as JSON text. `json!` on a `PathBuf` panics for non-UTF-8 paths;
/// such a path is sent lossily and the bridge reports it as not found.
fn path_text(p: &std::path::Path) -> String {
    p.to_string_lossy().into_owned()
}

fn init_args(run: &ActiveRun) -> Value {
    let p = &run.prepared;
    if let Some(r) = &run.remote {
        // paths inside the run's work directory on the host; results go to <workdir>/results
        return json!({
            "experiment_name": p.experiment_name,
            "base_dir": r.workdir,
            "dc": stage::CONFIG_NAMES[0],
            "conn": stage::CONFIG_NAMES[1],
            "exp": stage::CONFIG_NAMES[2],
            "csv_path": r.csv_rel,
            "send_jsons_timeout_s": run.options.send_jsons_timeout_s,
            "phase_timeout_s": run.options.phase_timeout_s,
            "precision": serde_json::to_value(&p.manifest.precision).unwrap_or(Value::Null),
            "variant": p.variant.label,
        });
    }
    json!({
        "experiment_name": p.experiment_name,
        "dc": path_text(&p.configs[0]),
        "conn": path_text(&p.configs[1]),
        "exp": path_text(&p.configs[2]),
        "csv_path": p.csv.as_deref().map(path_text).unwrap_or_default(),
        "results_dir": path_text(&p.dir),
        "send_jsons_timeout_s": run.options.send_jsons_timeout_s,
        "phase_timeout_s": run.options.phase_timeout_s,
        "precision": serde_json::to_value(&p.manifest.precision).unwrap_or(Value::Null),
        "variant": p.variant.label,
    })
}

/// Arguments of `run_all`; `end_session` asks the bridge to end the session
/// on every device after the last phase (bridge 1.1+ only).
fn run_all_args(end_session: bool) -> Value {
    if end_session {
        json!({"send_jsons": true, "end_session_after_run": true})
    } else {
        json!({"send_jsons": true})
    }
}

fn handle(
    run: &mut ActiveRun,
    msg: BridgeMsg,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    let attach_mode = run
        .remote
        .as_ref()
        .is_some_and(|r| r.detached_mode && r.attach.spawned);
    match msg {
        BridgeMsg::Event(ev, env) if attach_mode => {
            if let Some(r) = &mut run.remote {
                if let Some(s) = env.seq {
                    r.attach.last_seq = r.attach.last_seq.max(s);
                }
                if let BridgeEvent::Response { id, .. } = &*ev {
                    r.attach.max_seen_id = r.attach.max_seen_id.max(*id);
                    r.sent.remove(id);
                }
            }
            match *ev {
                // the run host's ready (replayed): the run is driven by attached / replay_done
                BridgeEvent::Ready { .. } => {}
                ev @ (BridgeEvent::Attached { .. }
                | BridgeEvent::ReplayDone { .. }
                | BridgeEvent::Detached { .. }
                | BridgeEvent::HostExited { .. }) => on_relay_event(run, ev, notices, retiring),
                ev => handle_event(run, ev, notices, retiring),
            }
        }
        BridgeMsg::Event(ev, _) => handle_event(run, *ev, notices, retiring),
        BridgeMsg::BadLine { line, error } => run.console.warn(
            "bridge",
            format!("unparsable protocol line ({error}): {line}"),
        ),
        BridgeMsg::Stderr(l) => {
            if let Some(r) = &mut run.remote {
                r.stderr_tail.push_back(l.clone());
                if r.stderr_tail.len() > 40 {
                    r.stderr_tail.pop_front();
                }
            }
            let src = if run.remote.is_some() {
                "remote"
            } else {
                "python"
            };
            run.console.push(Level::guess(&l), src, l)
        }
        BridgeMsg::Exited(_) if run.state == RunState::Fetching => {
            // the fetch task reports the lost connection and finalizes the run (or reconnects)
            if attach_mode {
                if let Some(b) = run.bridge.take() {
                    retiring.push(b);
                }
            }
        }
        BridgeMsg::Exited(code) if attach_mode => {
            if let Some(b) = run.bridge.take() {
                retiring.push(b);
            }
            on_attach_exited(run, code, notices, retiring);
        }
        BridgeMsg::Exited(code) => {
            let outcome = if run.cancel_at.is_some() {
                Outcome::Cancelled
            } else {
                Outcome::Failed
            };
            if let (Some(r), Some(spec)) = (&run.remote, &run.spec.remote) {
                if outcome == Outcome::Failed {
                    // ssh's own failure (login, host key, nerlnet missing) or the remote bridge's exit
                    let tail: Vec<String> = r.stderr_tail.iter().cloned().collect();
                    let mut e =
                        crate::remote::ssh_errors::error_for(code, &tail.join("\n"), &spec.target);
                    if e.kind == "SshFailed" && r.host.is_object() {
                        e.kind = "RemoteBridgeExited".into();
                        e.message =
                            format!("the connection to {} closed (exit code {code:?})", r.label);
                        e.hint = "The bridge on the main server host stopped or the network dropped; the console shows its last messages. An attached run is cancelled when the connection drops.".into();
                    }
                    run.errors.push(e);
                }
                finalize(run, outcome, notices, retiring);
                return;
            }
            if outcome == Outcome::Failed {
                let tail = run
                    .console
                    .last_at_least(Level::Error)
                    .map(|l| l.text.clone())
                    .unwrap_or_default();
                run.errors.push(BridgeError {
                    kind: "BridgeExited".into(),
                    message: format!("the Python bridge exited unexpectedly (exit code {code:?}) {tail}"),
                    hint: "Open the console below for the Python traceback; the Doctor tab checks the venv and packages.".into(),
                    ..Default::default()
                });
            }
            finalize(run, outcome, notices, retiring);
        }
    }
}

fn handle_event(
    run: &mut ActiveRun,
    ev: BridgeEvent,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    match ev {
        BridgeEvent::Ready {
            protocol,
            bridge_version,
            python,
            commands,
            capabilities,
            ..
        } => {
            if run.remote.is_some() {
                on_remote_ready(
                    run,
                    protocol,
                    &bridge_version,
                    &commands,
                    &capabilities,
                    notices,
                    retiring,
                );
                return;
            }
            let sessions = crate::bridge::protocol::supports_sessions(&bridge_version, &commands);
            run.sessions_supported = Some(sessions);
            if !sessions {
                run.console.info(
                    SOURCE,
                    "This bridge has no session commands (before 1.1.0): devices are restarted between runs when that option is on",
                );
            }
            if protocol != PROTOCOL_VERSION {
                run.console.warn(SOURCE, format!("bridge protocol {protocol} differs from NerlWorld's {PROTOCOL_VERSION}; update the checkout"));
            }
            run.console
                .ok(SOURCE, format!("Bridge {bridge_version} ready ({python})"));
            let args = init_args(run);
            send(run, "init", args);
            run.state = RunState::Initializing;
        }
        BridgeEvent::Response { id, ok, data, .. } => {
            let cmd = run.pending.remove(&id).unwrap_or_default();
            match (cmd.as_str(), ok) {
                ("init", true) => start_after_init(run),
                ("init", false) | ("send_jsons", false) => finalize(run, Outcome::Failed, notices, retiring),
                ("send_jsons", true) => {
                    run.state = RunState::Paused;
                    run.console.ok(SOURCE, "Configs delivered. Step mode: press “Run next phase”.");
                }
                ("run_phase", true) => {
                    run.has_next_phase = data.get("has_next").and_then(Value::as_bool).unwrap_or(false);
                    if run.has_next_phase {
                        run.state = RunState::Paused;
                    } else {
                        send(run, "export", json!({}));
                        run.state = RunState::Finishing;
                    }
                }
                ("run_phase", false) => run.state = RunState::Paused,
                ("statistics", true) => {
                    let n = run.live_stats.as_ref().map(|(n, _)| n + 1).unwrap_or(1);
                    run.live_stats = Some((n, data));
                    run.console.ok(SOURCE, "Statistics collected from the main server");
                }
                ("export", _) => {
                    let outcome = if run.cancel_at.is_some() {
                        Outcome::Cancelled
                    } else if run.errors.is_empty() {
                        Outcome::Completed
                    } else {
                        Outcome::Failed
                    };
                    finish(run, outcome, notices, retiring);
                }
                ("run_all", ok)
                    // `finished` normally arrives first; this is a fallback.
                    if !run.state.is_finished() && run.state != RunState::Fetching => {
                        finish(run, if ok { Outcome::Completed } else { Outcome::Failed }, notices, retiring);
                    }
                _ => {}
            }
        }
        BridgeEvent::Log {
            level,
            source,
            message,
        } => {
            let src = if source.is_empty() || source == "root" {
                "apiserver".to_string()
            } else {
                source
            };
            run.console.push(Level::parse(&level), &src, message);
        }
        BridgeEvent::Step { step, state, phase } => {
            if step == "end_session" {
                match state {
                    crate::bridge::StepState::Started => run.console.info(SOURCE, "Ending the session on every device…"),
                    crate::bridge::StepState::Done => run.console.ok(SOURCE, "Session ended: the devices wait for the next run"),
                    crate::bridge::StepState::Failed => run.console.warn(
                        SOURCE,
                        "The session could not be ended on every device – see the log above (End session on the Cluster step retries)",
                    ),
                }
            }
            run.timeline.on_step(&step, phase, state);
            run.entities.on_step(&step, phase, state);
        }
        BridgeEvent::Progress {
            step,
            fraction,
            phase,
        } => run.timeline.on_progress(&step, phase, fraction),
        BridgeEvent::Phase {
            state,
            index,
            total,
            name,
            phase_type,
            duration_s,
            results_partial,
            missing_results_chunks,
        } => {
            if state == "finished" && results_partial {
                run.console.warn(
                    SOURCE,
                    format!(
                        "Partial results for phase “{name}”: {} – statistics use the received batches only",
                        crate::results::model::missing_chunks_text(&missing_results_chunks)
                    ),
                );
            }
            match state.as_str() {
                "started" => run.console.info(
                    SOURCE,
                    format!(
                        "Phase {}/{total} “{name}” ({phase_type}) started",
                        index + 1
                    ),
                ),
                "finished" => run.console.ok(
                    SOURCE,
                    format!(
                        "Phase “{name}” finished in {:.1}s",
                        duration_s.unwrap_or(0.0)
                    ),
                ),
                _ => run.console.error(SOURCE, format!("Phase “{name}” failed")),
            }
            run.current_phase = Some((index, total, name, phase_type));
        }
        BridgeEvent::PhaseResults { results, .. } => {
            run.entities.on_phase_results(&results);
            for w in &results.warnings {
                run.console.warn("metrics", w.clone());
            }
            run.record.upsert_phase(*results);
        }
        BridgeEvent::FlRound { round, .. } => {
            if let Some(r) = FlRound::from_value(&round) {
                if !run
                    .fl_live
                    .iter()
                    .any(|x| x.collaboration == r.collaboration && x.round == r.round)
                {
                    run.fl_live.push(r);
                }
            }
        }
        BridgeEvent::Error(e) => {
            run.console
                .error("bridge", format!("{}: {}", e.kind, e.message));
            if !e.hint.is_empty() {
                run.console.warn("hint", e.hint.clone());
            }
            if !e.traceback.is_empty() {
                run.console
                    .push(Level::Debug, "traceback", e.traceback.clone());
            }
            run.errors.push(e);
        }
        BridgeEvent::Finished { ok, cancelled, .. } => {
            let outcome = if cancelled || run.cancel_at.is_some() {
                Outcome::Cancelled
            } else if ok {
                Outcome::Completed
            } else {
                Outcome::Failed
            };
            finish(run, outcome, notices, retiring);
        }
        BridgeEvent::Attached { .. }
        | BridgeEvent::ReplayDone { .. }
        | BridgeEvent::Detached { .. }
        | BridgeEvent::HostExited { .. }
        | BridgeEvent::Unknown => {}
    }
}

/// The ApiServer is initialized: send the configs (step mode) or run everything.
fn start_after_init(run: &mut ActiveRun) {
    if run.step_mode {
        send(run, "send_jsons", json!({}));
        run.state = RunState::SendingJsons;
    } else {
        let end = run.options.end_session_after_run && run.sessions_supported == Some(true);
        run.ends_session = end;
        send(run, "run_all", run_all_args(end));
        run.state = RunState::Running;
    }
}

/// The relay's own events of a detached run.
fn on_relay_event(
    run: &mut ActiveRun,
    ev: BridgeEvent,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    let Some(r) = &mut run.remote else { return };
    match ev {
        BridgeEvent::Attached {
            last_cmd_id,
            host_alive,
            host_state,
            last_seq,
            ..
        } => {
            let was_lost = r.attach.lost_since.is_some() && run.state == RunState::Disconnected;
            r.attach.attached = true;
            r.attach.replaying = true;
            r.attach.host_alive = host_alive;
            r.attach.host_last_cmd_id = r.attach.host_last_cmd_id.max(last_cmd_id);
            r.attach.lost_since = None;
            r.attach.attempt = 0;
            r.attach.next_attempt = None;
            r.attach.gave_up = false;
            r.stderr_tail.clear();
            let next = r
                .attach
                .host_last_cmd_id
                .max(r.attach.max_seen_id)
                .max(r.sent.keys().last().copied().unwrap_or(0))
                + 1;
            let label = r.label.clone();
            if let Some(b) = &run.bridge {
                b.set_next_id(next);
            }
            if !host_alive {
                run.console.warn(
                    SOURCE,
                    format!("The run host on {label} has ended ({host_state}); replaying its log (up to event {last_seq})"),
                );
            } else if was_lost {
                run.console.ok(SOURCE, format!("Reconnected to {label}"));
            } else {
                run.console
                    .ok(SOURCE, format!("Attached to the run on {label}"));
            }
        }
        BridgeEvent::ReplayDone {
            last_cmd_id,
            session,
            inflight,
            ..
        } => {
            r.attach.replaying = false;
            r.attach.next_replay = "full";
            r.attach.host_last_cmd_id = r.attach.host_last_cmd_id.max(last_cmd_id);
            let host_last = r.attach.host_last_cmd_id;
            let next = host_last
                .max(r.attach.max_seen_id)
                .max(r.sent.keys().last().copied().unwrap_or(0))
                + 1;
            if let Some(b) = &run.bridge {
                b.set_next_id(next);
            }
            if let Some(outcome) = r.finished_seen {
                if !r.fetched {
                    finish(run, outcome, notices, retiring);
                }
                return;
            }
            if !r.attach.host_alive {
                return; // host_exited follows
            }
            // commands the host is still executing: their answers drive the run as usual
            for (id, name) in inflight {
                run.pending.entry(id).or_insert(name);
            }
            if host_last == 0 && r.sent.is_empty() {
                // a new run host: start the experiment
                let args = init_args(run);
                send(run, "init", args);
                run.state = RunState::Initializing;
                return;
            }
            if r.sent.is_empty() && session == "initialized" {
                // NerlWorld went away between init and the run: start it now
                start_after_init(run);
                save_remote_record(run, true);
                return;
            }
            let resend: Vec<(u64, String, Value)> = r
                .sent
                .iter()
                .filter(|(id, _)| **id > host_last)
                .map(|(id, (c, a))| (*id, c.clone(), a.clone()))
                .collect();
            for (id, cmd, args) in resend {
                run.console.info(
                    SOURCE,
                    format!("Resending '{cmd}' (it did not reach the host)"),
                );
                if let Some(b) = &mut run.bridge {
                    let _ = b.send_with_id(id, &cmd, args);
                }
            }
            if matches!(
                run.state,
                RunState::Connecting | RunState::Disconnected | RunState::Detached
            ) {
                run.state = RunState::Running;
            }
            save_remote_record(run, true);
        }
        BridgeEvent::HostExited { code } => {
            r.attach.host_alive = false;
            if run.state.is_finished() || run.state == RunState::Fetching {
                return;
            }
            match r.finished_seen {
                Some(outcome) => {
                    if !r.fetched {
                        finish(run, outcome, notices, retiring);
                    }
                }
                None => {
                    let label = r.label.clone();
                    run.errors.push(BridgeError {
                        kind: "RunHostExited".into(),
                        message: format!(
                            "the run host on {label} ended (exit code {}) before the run finished",
                            code.map(|c| c.to_string()).unwrap_or_else(|| "none".into())
                        ),
                        hint: "It was stopped (nerlnet bridge kill), crashed, or the host restarted; the results it wrote are fetched. See host.log in the run's work directory on the host.".into(),
                        ..Default::default()
                    });
                    finish(run, Outcome::Failed, notices, retiring);
                }
            }
        }
        BridgeEvent::Detached { reason } => {
            if reason.contains("another") {
                r.attach.user_detach = true;
            }
            run.console.warn(SOURCE, format!("Detached: {reason}"));
        }
        _ => {}
    }
}

/// The event connection of a detached run ended.
fn on_attach_exited(
    run: &mut ActiveRun,
    code: Option<i32>,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    if run.state.is_finished() {
        return;
    }
    let Some(r) = &mut run.remote else { return };
    let tail: Vec<String> = r.stderr_tail.drain(..).collect();
    if run.cancel_at.is_some() {
        stop_on_host(run);
        finalize(run, Outcome::Cancelled, notices, retiring);
        return;
    }
    if r.attach.user_detach {
        let label = r.label.clone();
        run.state = RunState::Detached;
        run.console.ok(
            SOURCE,
            format!("Detached – the run continues on {label} (Reattach here, or later from Runs › Remote runs)"),
        );
        save_remote_record(run, true);
        return;
    }
    if !r.attach.attached && run.state == RunState::Disconnected {
        // a reconnect attempt that failed
        if let Some(spec) = &run.spec.remote {
            let e = crate::remote::ssh_errors::error_for(code, &tail.join("\n"), &spec.target);
            let wait = r
                .attach
                .next_attempt
                .map(|t| t.saturating_duration_since(Instant::now()).as_secs())
                .unwrap_or(0);
            run.console.warn(
                SOURCE,
                format!(
                    "Reconnect attempt {} failed: {} – next try in {wait} s",
                    r.attach.attempt, e.message
                ),
            );
        }
        return;
    }
    let label = r.label.clone();
    r.attach.attached = false;
    r.attach.lost_since = Some(Instant::now());
    r.attach.attempt = 0;
    r.attach.next_attempt = Some(Instant::now() + reconnect_delay(0));
    run.state = RunState::Disconnected;
    run.console.warn(
        SOURCE,
        format!("Connection to {label} lost – the experiment continues there; reconnecting…"),
    );
    save_remote_record(run, true);
}

/// The run is over on the bridge's side: a remote run fetches its results
/// first (state Fetching), any other run is finalized now.
fn finish(
    run: &mut ActiveRun,
    outcome: Outcome,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    if run.state.is_finished() || run.state == RunState::Fetching {
        return;
    }
    let requester = run.bridge.as_ref().map(BridgeClient::requester);
    let Some(r) = &mut run.remote else {
        finalize(run, outcome, notices, retiring);
        return;
    };
    if r.detached_mode && r.attach.spawned {
        r.finished_seen.get_or_insert(outcome);
    }
    let Some(req) = requester.filter(|q| q.is_alive() && !r.fetched && !r.workdir.is_empty())
    else {
        if r.detached_mode
            && r.attach.spawned
            && !r.fetched
            && run.cancel_at.is_none()
            && matches!(run.state, RunState::Disconnected | RunState::Detached)
        {
            return; // the results are fetched once the connection is back
        }
        finalize(run, outcome, notices, retiring);
        return;
    };
    r.pending_outcome = Some(outcome);
    let run_id = r.run_id.clone();
    let dir = run.prepared.dir.clone();
    r.task = Some(Task::spawn(run.waker.clone(), move || {
        RemoteStep::Fetched(crate::remote::fetch::fetch_results(&req, &run_id, &dir))
    }));
    run.state = RunState::Fetching;
    run.console
        .info(SOURCE, format!("Fetching the results from {}…", r.label));
}

/// The remote bridge is up: check that it can be driven, then hello + cleanup + preflight.
#[allow(clippy::too_many_arguments)]
fn on_remote_ready(
    run: &mut ActiveRun,
    protocol: u32,
    bridge_version: &str,
    commands: &[String],
    capabilities: &[String],
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    let label = run
        .remote
        .as_ref()
        .map(|r| r.label.clone())
        .unwrap_or_default();
    if let Some(problem) = crate::bridge::protocol::remote_support_problem(protocol, capabilities) {
        let host = run
            .spec
            .remote
            .as_ref()
            .map(|s| s.target.host.clone())
            .unwrap_or_default();
        run.errors.push(BridgeError {
            kind: "RemoteNerlnetTooOld".into(),
            message: format!("the Nerlnet on {label} has no remote-controller support ({problem}; bridge {bridge_version})"),
            hint: format!("Run `nerlnet upgrade` on {host} (Nerlnet 1.7.3 or newer is needed)."),
            ..Default::default()
        });
        finalize(run, Outcome::Failed, notices, retiring);
        return;
    }
    run.sessions_supported = Some(crate::bridge::protocol::supports_sessions(
        bridge_version,
        commands,
    ));
    let Some(req) = run.bridge.as_ref().map(BridgeClient::requester) else {
        return;
    };
    let Some(r) = &mut run.remote else { return };
    let settings = run
        .spec
        .remote
        .as_ref()
        .map(|s| s.settings.clone())
        .unwrap_or_default();
    // a run host that outlives the connection, when the host offers it and the settings want it
    r.detached_mode = settings.detach && capabilities.iter().any(|c| c == "detach");
    let preflight = if run.options.preflight {
        r.preflight.clone()
    } else {
        Vec::new()
    };
    let run_id = r.run_id.clone();
    run.console
        .ok(SOURCE, format!("Bridge {bridge_version} ready on {label}"));
    r.task = Some(Task::spawn(run.waker.clone(), move || {
        RemoteStep::Connected(connect(&req, &settings, &preflight, &run_id))
    }));
}

/// hello (with the cluster token), retention cleanup, device check from the host.
fn connect(
    req: &Requester,
    settings: &crate::remote::SshSettings,
    preflight: &[(String, String)],
    run_id: &str,
) -> Result<(Value, Vec<String>), BridgeError> {
    let t = Duration::from_secs(60);
    let mut hello = json!({
        "client": "nerlworld",
        "client_version": crate::buildinfo::NERLWORLD_VERSION,
        "protocol": PROTOCOL_VERSION,
    });
    if let Some(token) = nerl_model::discovery::control_token() {
        hello["token"] = Value::String(token);
    }
    let facts = req.request("hello", hello, t)?;
    let ret = &settings.retention;
    // a failed cleanup never stops a run
    let _ = req.request(
        "cleanup",
        json!({"keep_runs": ret.keep_runs, "keep_days": ret.keep_days, "cache_max_gib": ret.cache_max_gib, "protect": [run_id]}),
        Duration::from_secs(120),
    );
    let unreachable = if preflight.is_empty() {
        Vec::new()
    } else {
        let targets: Vec<Value> = preflight
            .iter()
            .map(|(n, ip)| json!({"name": n, "ip": ip, "port": crate::paths::NERLNET_INIT_PORT}))
            .collect();
        let a = req.request(
            "preflight",
            json!({"targets": targets, "timeout_ms": 1500}),
            t,
        )?;
        a["unreachable"]
            .as_array()
            .map(|v| {
                v.iter()
                    .filter_map(|x| x.as_str().map(String::from))
                    .collect()
            })
            .unwrap_or_default()
    };
    Ok((facts, unreachable))
}

/// Build the bundle, upload it and create the work directory (background).
fn start_staging(run: &mut ActiveRun) {
    let Some(req) = run.bridge.as_ref().map(BridgeClient::requester) else {
        return;
    };
    let Some(spec) = run.spec.remote.clone() else {
        return;
    };
    let Some(r) = &mut run.remote else { return };
    run.state = RunState::Staging;
    let configs = run.prepared.configs.clone();
    let dc_source = run
        .prepared
        .manifest
        .configs
        .first()
        .map(|f| PathBuf::from(&f.source))
        .and_then(|p| p.parent().map(PathBuf::from));
    let csv = run.prepared.csv.clone();
    let dir = run.prepared.dir.clone();
    let run_id = r.run_id.clone();
    let progress = r.progress.clone();
    let cancel = r.cancel.clone();
    let free = r.host["disk_free_bytes"].as_u64();
    let host = r.label.clone();
    let detached = r.detached_mode;
    let ui_host = run.prepared.manifest.host.clone();
    run.console
        .info(SOURCE, format!("Preparing the inputs for {host}…"));
    r.task = Some(Task::spawn(run.waker.clone(), move || {
        RemoteStep::Staged((|| {
            let stage_err = |message: String, hint: &str| BridgeError {
                kind: "StageError".into(),
                message,
                hint: hint.into(),
                ..Default::default()
            };
            let input = stage::StageInput {
                configs: &configs,
                dc_source_dir: dc_source.as_deref(),
                repo: &spec.repo,
                csv: csv.as_deref(),
                csv_location: spec.settings.csv_location,
            };
            let bundle = stage::plan(&input).map_err(|e| {
                stage_err(e, "Fix the model or dataset path in the configs (paths are resolved on this computer, then uploaded).")
            })?;
            stage::write_local_copy(&dir, &bundle).map_err(|e| stage_err(e, ""))?;
            if let Some(free) = free {
                let need = bundle.total_bytes();
                if need > free.saturating_sub(free / 20) {
                    return Err(stage_err(
                        format!("{host} has {free} bytes free, the inputs need {need}"),
                        "Free disk space on the main server host (or lower controller.ssh.retention so old runs are removed).",
                    ));
                }
            }
            let up = &spec.settings.upload;
            let report = stage::upload(
                &req,
                &bundle,
                up.chunk_kib as usize * 1024,
                up.window as usize,
                &progress,
                &cancel,
            )?;
            let workdir = stage::create_workdir(&req, &run_id, &bundle)?;
            if detached {
                // the run host: owns the run on the host from now on (one run per host)
                req.request(
                    "run_spawn",
                    json!({"run_id": run_id, "ui_host": if ui_host.is_empty() { "?".to_string() } else { ui_host },
                           "idle_exit_s": u64::from(spec.settings.idle_exit_min) * 60}),
                    Duration::from_secs(90),
                )?;
            }
            Ok((workdir, bundle, report, detached))
        })())
    }));
}

fn on_remote_step(
    run: &mut ActiveRun,
    step: RemoteStep,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    if run.state.is_finished() {
        return;
    }
    let fail = |run: &mut ActiveRun,
                e: BridgeError,
                notices: &mut Vec<RunNotice>,
                retiring: &mut Vec<BridgeClient>| {
        run.console
            .error(SOURCE, format!("{}: {}", e.kind, e.message));
        if !e.hint.is_empty() {
            run.console.warn("hint", e.hint.clone());
        }
        let cancelled = e.kind == "Cancelled";
        if !cancelled {
            run.errors.push(e);
        }
        finalize(
            run,
            if cancelled {
                Outcome::Cancelled
            } else {
                Outcome::Failed
            },
            notices,
            retiring,
        );
    };
    match step {
        RemoteStep::Connected(Err(e)) => fail(run, e, notices, retiring),
        RemoteStep::Connected(Ok((facts, unreachable))) => {
            let local = run.prepared.manifest.nerlnet_version.clone();
            let remote_v = facts["nerlnet_version"].as_str().unwrap_or("").to_string();
            run.console.ok(
                SOURCE,
                format!(
                    "Connected to {} – Nerlnet {} on {} ({} {}), Python {}",
                    run.remote.as_ref().map(|r| r.label.as_str()).unwrap_or(""),
                    remote_v,
                    facts["hostname"].as_str().unwrap_or("?"),
                    facts["os"].as_str().unwrap_or(""),
                    facts["arch"].as_str().unwrap_or(""),
                    facts["python_version"].as_str().unwrap_or("?"),
                ),
            );
            if let (Some(a), Some(b)) = (
                crate::bridge::protocol::parse_version(&local),
                crate::bridge::protocol::parse_version(&remote_v),
            ) {
                if (a.0, a.1) != (b.0, b.1) {
                    run.console.warn(SOURCE, format!("Nerlnet {remote_v} on the main server host differs from {local} on this computer: update one of them (nerlnet upgrade)"));
                }
            }
            if let Some(r) = &mut run.remote {
                r.host = facts;
            }
            if unreachable.is_empty() {
                if run.options.preflight {
                    run.console.ok(SOURCE, "All devices answer on the Nerlnet init port (checked from the main server host)");
                }
                start_staging(run);
            } else {
                run.console.warn(
                    SOURCE,
                    format!(
                        "Not answering on port 8484 from the main server host: {}",
                        unreachable.join(", ")
                    ),
                );
                run.state = RunState::PreflightFailed(unreachable);
            }
        }
        RemoteStep::Staged(Err(e)) => fail(run, e, notices, retiring),
        RemoteStep::Staged(Ok((workdir, bundle, report, spawned))) => {
            for n in &bundle.notes {
                run.console.info(SOURCE, n.clone());
            }
            run.console.ok(
                SOURCE,
                format!(
                    "Inputs on the host: {}, {} already cached, {} uploaded – work directory {workdir}",
                    nerl_theme::text::plural(report.files, "file"),
                    report.cached,
                    human_bytes(report.bytes_sent)
                ),
            );
            if let Some(r) = &mut run.remote {
                r.workdir = workdir;
                r.csv_rel = bundle.csv_rel.clone();
                r.upload = Some(report);
                r.attach.spawned = spawned;
            }
            if spawned {
                // the run host owns the run: close this session, attach to the host
                let label = run
                    .remote
                    .as_ref()
                    .map(|r| r.label.clone())
                    .unwrap_or_default();
                run.console.ok(
                    SOURCE,
                    format!(
                        "Run host started on {label} – the run goes on if the connection drops"
                    ),
                );
                if let Some(mut b) = run.bridge.take() {
                    b.shutdown(Duration::from_secs(2));
                    retiring.push(b);
                }
                run.state = RunState::Connecting;
                spawn_attach(run, 1, "full");
                save_remote_record(run, true);
                return;
            }
            let args = init_args(run);
            send(run, "init", args);
            run.state = RunState::Initializing;
        }
        RemoteStep::Fetched(result) => {
            let outcome = run
                .remote
                .as_ref()
                .and_then(|r| r.pending_outcome)
                .unwrap_or(Outcome::Failed);
            let connection_lost =
                matches!(&result, Err(e) if e.kind == "BridgeGone" || e.kind == "BridgeTimeout");
            let attach_mode = run
                .remote
                .as_ref()
                .is_some_and(|r| r.detached_mode && r.attach.spawned);
            if connection_lost && attach_mode && run.cancel_at.is_none() {
                // the run is over on the host: fetch again once reconnected
                if let Some(mut b) = run.bridge.take() {
                    b.kill();
                    retiring.push(b);
                }
                if let Some(r) = &mut run.remote {
                    r.attach.attached = false;
                    r.attach.lost_since = Some(Instant::now());
                    r.attach.attempt = 0;
                    r.attach.next_attempt = Some(Instant::now() + reconnect_delay(0));
                }
                run.state = RunState::Disconnected;
                run.console.warn(
                    SOURCE,
                    "Connection lost while fetching the results; reconnecting…",
                );
                return;
            }
            match result {
                Ok(files) => {
                    run.console.ok(
                        SOURCE,
                        format!(
                            "Fetched {}",
                            nerl_theme::text::plural(files.len(), "result file")
                        ),
                    );
                }
                Err(e) => {
                    run.console.warn(
                        SOURCE,
                        format!(
                            "Could not fetch the results ({}: {}) – they stay in {} on the host",
                            e.kind,
                            e.message,
                            run.remote
                                .as_ref()
                                .map(|r| r.workdir.as_str())
                                .unwrap_or("")
                        ),
                    );
                }
            }
            if let Some(r) = &mut run.remote {
                r.fetched = true;
            }
            finalize(run, outcome, notices, retiring);
        }
    }
}

fn human_bytes(b: u64) -> String {
    crate::config::precision::human_bytes(b as f64)
}

/// Close the run: final manifest, derived exports, bridge shutdown. Idempotent.
fn finalize(
    run: &mut ActiveRun,
    outcome: Outcome,
    notices: &mut Vec<RunNotice>,
    retiring: &mut Vec<BridgeClient>,
) {
    if run.state.is_finished() {
        return;
    }
    run.state = RunState::Finished(outcome);
    run.finished = Some(Instant::now());
    if outcome != Outcome::Completed {
        run.timeline.fail_running();
    }
    let dir = run.prepared.dir.clone();
    let mut remote_note = None;
    if let Some(r) = &run.remote {
        r.cancel.store(true, Ordering::SeqCst);
        // results that could not be fetched: the streamed record stands in for results.json
        if !dir.join("results.json").is_file() && !run.record.phases.is_empty() {
            let mut rec = run.record.clone();
            rec.cancelled = outcome == Outcome::Cancelled;
            rec.finished_at = Some(chrono::Local::now().to_rfc3339());
            if crate::results::export::write_results_json(&dir, &rec).is_ok() {
                remote_note = Some("results rebuilt from the live stream (the result files stay on the main server host)".to_string());
            }
        }
    }
    // Prefer the bridge's results.json (complete); fall back to what streamed in.
    if let Ok(rec) = crate::results::history::load_record(&dir) {
        let live = std::mem::take(&mut run.record);
        run.record = rec;
        if run.record.phases.is_empty() {
            run.record.phases = live.phases;
        }
    }
    if run.record.phases.iter().all(|p| p.fl_rounds.is_empty()) && !run.fl_live.is_empty() {
        // Keep live FL rounds even if the final collection did not include them.
        if let Some(p) = run.record.phases.first_mut() {
            p.fl_rounds = run.fl_live.iter().map(fl_round_to_value).collect();
        }
    }
    let mut manifest = run.prepared.manifest.clone();
    manifest.finished_at = chrono::Local::now().to_rfc3339();
    manifest.status = outcome.label().into();
    manifest.duration_s = run.elapsed().as_secs_f64();
    manifest.partial_results = run.record.partial_reasons();
    if let Some(note) = remote_note {
        manifest.partial_results.push(note);
    }
    if let (Some(r), Some(spec)) = (&run.remote, &run.spec.remote) {
        manifest.controller = json!({
            "mode": "ssh",
            "host": spec.target.host,
            "user": spec.target.user,
            "port": spec.target.port,
            "run_id": r.run_id,
            "remote_workdir": r.workdir,
            "remote_hostname": r.host["hostname"],
            "remote_nerlnet_version": r.host["nerlnet_version"],
            "remote_python": r.host["python"],
            "uploaded_bytes": r.upload.as_ref().map(|u| u.bytes_sent),
            "cached_files": r.upload.as_ref().map(|u| u.cached),
        });
    }
    manifest.errors = run
        .errors
        .iter()
        .map(|e| format!("{}: {}", e.kind, e.message))
        .collect();
    run.prepared.manifest = manifest.clone();
    let mut report = |r: Result<Vec<PathBuf>, String>| match r {
        Ok(files) => {
            for f in files {
                run.console.info("export", format!("wrote {}", f.display()));
            }
        }
        Err(e) => run.console.error("export", e),
    };
    report(
        crate::results::export::write_manifest(&dir, &manifest)
            .map(|_| vec![dir.join("manifest.json")]),
    );
    report(crate::results::export::write_derived(
        &dir,
        &run.record,
        &manifest,
    ));
    match outcome {
        Outcome::Completed => run.console.ok(
            SOURCE,
            format!("Run completed in {:.1}s", manifest.duration_s),
        ),
        Outcome::Failed => run
            .console
            .error(SOURCE, "Run failed – see the errors above"),
        Outcome::Cancelled if run.sessions_supported == Some(true) => run.console.warn(
            SOURCE,
            "Run cancelled – end the session (Cluster step) before the next run; restart Nerlnet if a device does not recover",
        ),
        Outcome::Cancelled => run.console.warn(
            SOURCE,
            "Run cancelled – restart Nerlnet on the devices before the next run",
        ),
    }
    let _ = std::fs::write(dir.join("nerlworld_console.log"), run.console.to_text());
    if let Some(mut b) = run.bridge.take() {
        b.shutdown(Duration::from_secs(2));
        retiring.push(b);
    }
    save_remote_record(run, true);
    notices.push(RunNotice::Finished { dir, outcome });
}

fn fl_round_to_value(r: &FlRound) -> Value {
    json!({
        "collaboration": r.collaboration, "round": r.round, "participants": r.participants, "stragglers": r.stragglers,
        "samples": r.samples, "bytes_up": r.bytes_up, "bytes_down": r.bytes_down, "duration_s": r.duration_s,
        "time_s": r.time_s, "global_loss": r.global_loss, "global_accuracy": r.global_accuracy,
        "update_norm": r.update_norm, "client_loss": r.client_loss,
    })
}

#[cfg(test)]
mod tests {

    /// A sweep's next variant waits for the previous bridge (and its ApiServer
    /// receiver on the apiServer port) to exit, and stops it if it overstays.
    #[test]
    fn next_run_waits_for_the_previous_bridge() {
        let now = Instant::now();
        let deadline = now + PREVIOUS_BRIDGE_GRACE;
        assert_eq!(
            spawn_decision(0, now, deadline),
            SpawnDecision::Spawn {
                kill_previous: false
            }
        );
        assert_eq!(spawn_decision(1, now, deadline), SpawnDecision::Wait);
        assert_eq!(
            spawn_decision(1, deadline, deadline),
            SpawnDecision::Spawn {
                kill_previous: true
            }
        );
    }

    use super::*;

    #[test]
    fn run_all_asks_to_end_the_session_only_when_supported() {
        assert_eq!(run_all_args(true)["end_session_after_run"], true);
        assert!(run_all_args(false).get("end_session_after_run").is_none());
    }

    #[test]
    fn non_utf8_paths_do_not_panic() {
        use std::os::unix::ffi::OsStrExt;
        let p = std::path::Path::new(std::ffi::OsStr::from_bytes(b"/tmp/caf\xe9/dc.json"));
        assert!(p.to_str().is_none());
        let v = json!({ "dc": path_text(p) });
        assert!(v["dc"].as_str().unwrap().starts_with("/tmp/caf"));
    }
    use crate::buildinfo::BuildInfo;
    use crate::config::tests::example_set;
    use crate::run::prepare::{prepare, PrepareInput};
    use crate::run::sweep::Variant;
    use std::path::Path;
    use std::sync::Arc;

    /// Drive a real bridge against the example configs. No cluster runs, so
    /// init fails (the apiServer IP "x.x.x.x" is not local) – the controller
    /// must end in Failed with an actionable error and a finalized manifest.
    #[test]
    fn failed_init_is_finalized_with_hint() {
        let repo = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        let Some(python) = crate::paths::which("python3") else {
            return;
        };
        let set = example_set();
        let tmp = tempfile::tempdir().unwrap();
        let prepared = prepare(&PrepareInput {
            set: &set,
            results_root: tmp.path(),
            experiment_name: "",
            csv: None,
            variant: &Variant::default(),
            sweep_id: "",
            python: &python,
            build: &BuildInfo::default(),
        })
        .unwrap();
        let dir = prepared.dir.clone();
        let mut c = RunController::default();
        c.start(
            prepared,
            BridgeSpec::local(python, repo),
            RunOptions::default(),
            Vec::new(),
            Arc::new(|| {}),
        );
        let deadline = Instant::now() + Duration::from_secs(30);
        let mut finished = None;
        while finished.is_none() && Instant::now() < deadline {
            for n in c.tick() {
                let RunNotice::Finished { outcome, .. } = n;
                finished = Some(outcome);
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        assert_eq!(finished, Some(Outcome::Failed));
        let run = c.run.as_ref().unwrap();
        assert!(!run.errors.is_empty());
        assert!(
            run.errors.iter().any(|e| !e.hint.is_empty()),
            "{:?}",
            run.errors
        );
        let m: crate::results::model::Manifest =
            serde_json::from_str(&std::fs::read_to_string(dir.join("manifest.json")).unwrap())
                .unwrap();
        assert_eq!(m.status, "failed");
        assert!(!m.errors.is_empty());
        assert!(dir.join("nerlworld_console.log").is_file());
    }
}
