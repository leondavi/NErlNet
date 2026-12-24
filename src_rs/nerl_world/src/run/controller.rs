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

use super::entities::EntityBoard;
use super::prepare::PreparedRun;
use super::timeline::Timeline;
use crate::bridge::protocol::PROTOCOL_VERSION;
use crate::bridge::{BridgeClient, BridgeError, BridgeEvent, BridgeMsg, BridgeSpec};
use crate::console::{Level, LogBuffer};
use crate::proc::Waker;
use crate::results::fl::FlRound;
use crate::results::model::RunRecord;
use crate::workspace::RunOptions;
use serde_json::{json, Value};
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::mpsc::{channel, Receiver};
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
            bridge: None,
            spec,
            options,
            pending: HashMap::new(),
            cancel_at: None,
            preflight_rx: None,
            spawn_at: None,
            waker: waker.clone(),
        };
        if preflight.is_empty() {
            request_spawn(&mut run);
        } else {
            let (tx, rx) = channel();
            run.console.info(
                SOURCE,
                format!(
                    "Checking {} device(s) on port {}…",
                    preflight.len(),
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
                request_spawn(run);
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
            match run.state {
                RunState::Finished(_) => {}
                RunState::Preflight | RunState::PreflightFailed(_) => {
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
            if !run.state.is_finished() && at.elapsed() > CANCEL_GRACE {
                run.console.warn(
                    SOURCE,
                    "The ApiServer did not stop in time; killing the bridge",
                );
                if let Some(b) = &mut run.bridge {
                    b.kill();
                }
                finalize(run, Outcome::Cancelled, &mut notices, &mut self.retiring);
            }
        }
        notices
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
    run.state = RunState::Starting;
    run.spawn_at = Some(Instant::now() + PREVIOUS_BRIDGE_GRACE);
}

fn spawn_bridge(run: &mut ActiveRun) {
    run.state = RunState::Starting;
    match BridgeClient::spawn(&run.spec, run.waker.clone()) {
        Ok(b) => {
            run.console.info(
                SOURCE,
                format!(
                    "Bridge started with {} (pid {})",
                    run.spec.python.display(),
                    b.pid()
                ),
            );
            run.bridge = Some(b);
        }
        Err(e) => {
            run.errors.push(BridgeError {
                kind: "SpawnError".into(),
                message: e.clone(),
                hint: "Pick a valid Python interpreter (Doctor tab) – the Nerlnet venv is created by ./NerlnetJupyterLaunch.sh.".into(),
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
    match bridge.send(cmd, args) {
        Ok(id) => {
            run.pending.insert(id, cmd.to_string());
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
    match msg {
        BridgeMsg::Event(ev) => handle_event(run, *ev, notices, retiring),
        BridgeMsg::BadLine { line, error } => run.console.warn(
            "bridge",
            format!("unparsable protocol line ({error}): {line}"),
        ),
        BridgeMsg::Stderr(l) => run.console.push(Level::guess(&l), "python", l),
        BridgeMsg::Exited(code) => {
            let outcome = if run.cancel_at.is_some() {
                Outcome::Cancelled
            } else {
                Outcome::Failed
            };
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
            ..
        } => {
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
                ("init", true) => {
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
                    finalize(run, outcome, notices, retiring);
                }
                ("run_all", ok)
                    // `finished` normally arrives first; this is a fallback.
                    if !run.state.is_finished() => {
                        finalize(run, if ok { Outcome::Completed } else { Outcome::Failed }, notices, retiring);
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
            finalize(run, outcome, notices, retiring);
        }
        BridgeEvent::Unknown => {}
    }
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
            BridgeSpec { python, repo },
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
