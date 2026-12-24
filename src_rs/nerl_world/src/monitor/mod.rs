//! Live monitoring of a Nerlnet cluster.
//!
//! * health probes (TCP to every entity port, `GET /status` on the initiator)
//!   run on a background thread with timeouts, a capped refresh rate and
//!   exponential backoff while devices are down;
//! * run telemetry (phase statistics, federated rounds, bridge statistics,
//!   console events) is folded into per-entity time series;
//! * alert rules turn observations into alerts;
//! * daemon logs are fetched locally or over SSH;
//! * a recording keeps every sample and event for export.

pub mod alerts;
pub mod daemon;
pub mod machines;
pub mod probe;
pub mod recorder;
pub mod stats;

use crate::console::{Level, LogBuffer};
use crate::proc::Waker;
use crate::results::model::PhaseResults;
use crate::run::controller::ActiveRun;
use crate::workspace::{DeviceLaunch, LaunchMode};
use alerts::{Alert, AlertRules, Observation};
use indexmap::IndexMap;
use nerl_model::DistributedConfig;
use probe::InitStatus;
use recorder::{RecordedEvent, Recording, Sample};
use serde_json::Value;
use std::collections::VecDeque;
use std::path::Path;
use std::sync::mpsc::{channel, Receiver, Sender};
use std::time::{Duration, Instant};

const SERIES_CAP: usize = 900;
const EVENTS_CAP: usize = 2000;
const PROBE_TIMEOUT: Duration = Duration::from_millis(700);
const MIN_INTERVAL: Duration = Duration::from_secs(1);
const MAX_BACKOFF: Duration = Duration::from_secs(30);

/// Health of a device or entity.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Health {
    Unknown,
    Down,
    /// Host answers; Nerlnet waits for configs (entities not started yet).
    Waiting,
    Starting,
    Running,
    /// Some entity ports answer, others do not.
    Degraded,
}

impl Health {
    pub fn label(self) -> &'static str {
        match self {
            Health::Unknown => "unknown",
            Health::Down => "down",
            Health::Waiting => "waiting for configs",
            Health::Starting => "starting",
            Health::Running => "running",
            Health::Degraded => "degraded",
        }
    }
}

/// Whether the initiator's `/status` endpoint exists on a device.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Endpoint {
    Unknown,
    Absent,
    Present,
}

/// One monitored device.
#[derive(Clone, Debug)]
pub struct DeviceHealth {
    pub name: String,
    pub ip: String,
    pub health: Health,
    pub init: Option<InitStatus>,
    pub status_endpoint: Endpoint,
    pub latency_ms: Option<f64>,
    pub down_since: Option<Instant>,
    pub last_error: String,
    /// Last time the initiator answered.
    pub last_seen: Option<Instant>,
}

/// One monitored entity.
#[derive(Clone, Debug)]
pub struct EntityHealth {
    pub name: String,
    pub role: &'static str,
    pub device: String,
    pub port: Option<u16>,
    pub health: Health,
    pub latency_ms: Option<f64>,
    pub down_since: Option<Instant>,
}

/// A point on the event timeline.
#[derive(Clone, Debug)]
pub struct MonitorEvent {
    /// Seconds since the monitor started (same clock as the series).
    pub t_s: f64,
    pub time: String,
    pub kind: String,
    pub entity: String,
    pub text: String,
    pub level: Level,
}

/// Bounded time series (seconds since monitor start, value).
#[derive(Clone, Debug, Default)]
pub struct Series {
    pub points: VecDeque<[f64; 2]>,
}

impl Series {
    fn push(&mut self, t: f64, v: f64) {
        if self.points.len() == SERIES_CAP {
            self.points.pop_front();
        }
        self.points.push_back([t, v]);
    }

    pub fn values(&self) -> Vec<f64> {
        self.points.iter().map(|p| p[1]).collect()
    }

    pub fn last(&self) -> Option<f64> {
        self.points.back().map(|p| p[1])
    }
}

/// (device, init-port latency, `/status` answer).
type DeviceProbe = (String, Option<f64>, Result<Option<InitStatus>, String>);

struct ProbeResult {
    devices: Vec<DeviceProbe>,
    entities: Vec<(String, Option<f64>)>,
}

struct ProbeTarget {
    device: String,
    ip: String,
    check_status: bool,
    entities: Vec<(String, u16)>,
}

/// All monitoring state.
pub struct MonitorState {
    pub auto_refresh: bool,
    pub interval: Duration,
    pub devices: Vec<DeviceHealth>,
    pub entities: Vec<EntityHealth>,
    pub series: IndexMap<(String, String), Series>,
    pub events: VecDeque<MonitorEvent>,
    pub alerts: Vec<Alert>,
    pub rules: AlertRules,
    pub recording: Option<Recording>,
    pub logs: IndexMap<String, LogBuffer>,
    pub log_follow: bool,
    pub selected: Option<String>,
    /// Devices NerlWorld is starting or stopping on purpose (no "down" alerts).
    pub expected_down: Vec<String>,
    started: Instant,
    last_probe: Option<Instant>,
    in_flight: bool,
    failures: u32,
    tx: Sender<ProbeResult>,
    rx: Receiver<ProbeResult>,
    log_tx: Sender<(String, Result<String, String>)>,
    log_rx: Receiver<(String, Result<String, String>)>,
    last_log_fetch: Option<Instant>,
    seen_phases: usize,
    seen_rounds: usize,
    seen_console: u64,
    waker: Waker,
}

impl MonitorState {
    pub fn new(waker: Waker) -> MonitorState {
        let (tx, rx) = channel();
        let (log_tx, log_rx) = channel();
        MonitorState {
            auto_refresh: true,
            interval: Duration::from_secs(3),
            devices: Vec::new(),
            entities: Vec::new(),
            series: IndexMap::new(),
            events: VecDeque::new(),
            alerts: Vec::new(),
            rules: AlertRules::default(),
            recording: None,
            logs: IndexMap::new(),
            log_follow: false,
            selected: None,
            expected_down: Vec::new(),
            started: Instant::now(),
            last_probe: None,
            in_flight: false,
            failures: 0,
            tx,
            rx,
            log_tx,
            log_rx,
            last_log_fetch: None,
            seen_phases: 0,
            seen_rounds: 0,
            seen_console: 0,
            waker,
        }
    }

    fn t(&self) -> f64 {
        self.started.elapsed().as_secs_f64()
    }

    /// Rebuild the device/entity lists from the DC (keeps state of known names).
    pub fn sync_from_dc(&mut self, dc: &DistributedConfig) {
        let old_dev = std::mem::take(&mut self.devices);
        let old_ent = std::mem::take(&mut self.entities);
        let keep = |name: &str| old_ent.iter().find(|o| o.name == name);
        for d in &dc.devices {
            let prev = old_dev.iter().find(|o| o.name == d.name && o.ip == d.ipv4);
            self.devices.push(prev.cloned().unwrap_or(DeviceHealth {
                name: d.name.clone(),
                ip: d.ipv4.clone(),
                health: Health::Unknown,
                init: None,
                status_endpoint: Endpoint::Unknown,
                latency_ms: None,
                down_since: None,
                last_error: String::new(),
                last_seen: None,
            }));
            for e in &d.entities {
                // The main server's API endpoint is part of the main server and is
                // hosted by NerlWorld itself (its own receiver): not probed, not listed.
                if e == nerl_model::defs::API_SERVER {
                    continue;
                }
                let role = match dc.entity_kind(e) {
                    Some(nerl_model::EntityKind::MainServer) => "mainServer",
                    Some(nerl_model::EntityKind::ApiServer) => "mainServer",
                    Some(nerl_model::EntityKind::Router) => "router",
                    Some(nerl_model::EntityKind::Source) => "source",
                    Some(nerl_model::EntityKind::Client) => "client",
                    None => "entity",
                };
                let prev = keep(e);
                self.entities.push(EntityHealth {
                    name: e.clone(),
                    role,
                    device: d.name.clone(),
                    port: dc.entity_port(e).and_then(|p| p.trim().parse().ok()),
                    health: prev.map(|p| p.health).unwrap_or(Health::Unknown),
                    latency_ms: prev.and_then(|p| p.latency_ms),
                    down_since: prev.and_then(|p| p.down_since),
                });
                if role == "client" {
                    for w in dc
                        .clients
                        .iter()
                        .filter(|c| &c.name == e)
                        .flat_map(|c| c.workers.iter())
                    {
                        let prev = keep(w);
                        self.entities.push(EntityHealth {
                            name: w.clone(),
                            role: "worker",
                            device: d.name.clone(),
                            port: None,
                            health: prev.map(|p| p.health).unwrap_or(Health::Unknown),
                            latency_ms: None,
                            down_since: None,
                        });
                    }
                }
            }
        }
    }

    /// Record an event (and mirror it into the recording).
    pub fn event(&mut self, kind: &str, entity: &str, text: impl Into<String>, level: Level) {
        let text = text.into();
        let time = chrono::Local::now().format("%H:%M:%S").to_string();
        let t_s = self.t();
        if let Some(r) = &mut self.recording {
            r.events.push(RecordedEvent {
                t_s,
                time: time.clone(),
                kind: kind.into(),
                entity: entity.into(),
                text: text.clone(),
            });
        }
        if self.events.len() == EVENTS_CAP {
            self.events.pop_front();
        }
        self.events.push_back(MonitorEvent {
            t_s,
            time,
            kind: kind.into(),
            entity: entity.into(),
            text,
            level,
        });
    }

    /// Add a metric sample.
    pub fn sample(&mut self, entity: &str, metric: &str, v: f64) {
        let t = self.t();
        self.series
            .entry((entity.to_string(), metric.to_string()))
            .or_default()
            .push(t, v);
        if let Some(r) = &mut self.recording {
            r.samples.push(Sample {
                t_s: t,
                entity: entity.into(),
                metric: metric.into(),
                value: v,
            });
        }
    }

    pub fn series_of(&self, entity: &str, metric: &str) -> Option<&Series> {
        self.series.get(&(entity.to_string(), metric.to_string()))
    }

    /// Phase / run milestones as chart markers (t_s, label).
    pub fn phase_markers(&self) -> Vec<(f64, String)> {
        self.events
            .iter()
            .filter(|e| e.kind == "phase" || e.kind == "run")
            .map(|e| (e.t_s, e.text.clone()))
            .collect()
    }

    /// Metrics recorded for an entity.
    pub fn metrics_of(&self, entity: &str) -> Vec<String> {
        self.series
            .keys()
            .filter(|(e, _)| e == entity)
            .map(|(_, m)| m.clone())
            .collect()
    }

    /// Start a probe round now (if none is in flight).
    pub fn probe_now(&mut self) {
        if self.in_flight || self.devices.is_empty() {
            return;
        }
        let targets: Vec<ProbeTarget> = self
            .devices
            .iter()
            .map(|d| ProbeTarget {
                device: d.name.clone(),
                ip: d.ip.clone(),
                check_status: d.status_endpoint != Endpoint::Absent,
                entities: self
                    .entities
                    .iter()
                    .filter(|e| e.device == d.name)
                    .filter_map(|e| e.port.map(|p| (e.name.clone(), p)))
                    .collect(),
            })
            .collect();
        self.in_flight = true;
        self.last_probe = Some(Instant::now());
        let (tx, waker) = (self.tx.clone(), self.waker.clone());
        std::thread::spawn(move || {
            let mut res = ProbeResult {
                devices: Vec::new(),
                entities: Vec::new(),
            };
            // Every device and every port is probed concurrently, so a round takes
            // about one timeout no matter how many machines are unreachable.
            std::thread::scope(|scope| {
                let handles: Vec<_> = targets
                    .iter()
                    .map(|t| {
                        scope.spawn(move || {
                            let ports: Vec<_> = t
                                .entities
                                .iter()
                                .map(|(e, port)| {
                                    let ip = t.ip.clone();
                                    let (e, port) = (e.clone(), *port);
                                    std::thread::spawn(move || {
                                        (e, probe::tcp_latency_ms(&ip, port, PROBE_TIMEOUT))
                                    })
                                })
                                .collect();
                            let lat = probe::tcp_latency_ms(
                                &t.ip,
                                crate::paths::NERLNET_INIT_PORT,
                                PROBE_TIMEOUT,
                            );
                            let status = if lat.is_some() && t.check_status {
                                probe::init_status(&t.ip, PROBE_TIMEOUT)
                            } else {
                                Ok(None)
                            };
                            let ents: Vec<(String, Option<f64>)> =
                                ports.into_iter().filter_map(|h| h.join().ok()).collect();
                            ((t.device.clone(), lat, status), ents)
                        })
                    })
                    .collect();
                for h in handles {
                    if let Ok((dev, ents)) = h.join() {
                        res.devices.push(dev);
                        res.entities.extend(ents);
                    }
                }
            });
            let _ = tx.send(res);
            waker();
        });
    }

    /// A device was (re)started: drop the backoff and probe right away, so
    /// the live views follow a node that came up instead of showing it down
    /// until the next backed-off probe.
    pub fn device_started(&mut self) {
        self.failures = 0;
        self.probe_now();
    }

    /// Probe interval including exponential backoff while everything is down.
    fn current_interval(&self) -> Duration {
        let backoff = self.interval.saturating_mul(1u32 << self.failures.min(4));
        backoff.clamp(
            MIN_INTERVAL.max(self.interval),
            MAX_BACKOFF.max(self.interval),
        )
    }

    /// Time until the next automatic probe (for the UI).
    pub fn next_probe_in(&self) -> Option<Duration> {
        let last = self.last_probe?;
        Some(self.current_interval().saturating_sub(last.elapsed()))
    }

    fn apply_probe(&mut self, r: ProbeResult) {
        let now = Instant::now();
        let mut all_down = true;
        for (name, lat, status) in r.devices {
            let Some(i) = self.devices.iter().position(|d| d.name == name) else {
                continue;
            };
            let entity_states: Vec<Option<f64>> = r
                .entities
                .iter()
                .filter(|(e, _)| {
                    self.entities
                        .iter()
                        .any(|x| &x.name == e && x.device == name)
                })
                .map(|(_, l)| *l)
                .collect();
            let open = entity_states.iter().filter(|l| l.is_some()).count();
            let mut d = self.devices[i].clone();
            let before = d.health;
            let session_before = d.init.as_ref().and_then(InitStatus::session_info);
            let mut new_error: Option<String> = None;
            match &status {
                Ok(Some(s)) => {
                    d.status_endpoint = Endpoint::Present;
                    d.init = Some(s.clone());
                    if let Some(e) = s.last_error_text() {
                        if e != d.last_error {
                            new_error = Some(e.clone());
                        }
                        d.last_error = e;
                    }
                }
                Ok(None) if lat.is_some() && d.status_endpoint == Endpoint::Unknown => {
                    d.status_endpoint = Endpoint::Absent
                }
                Err(e) => d.last_error = e.clone(),
                _ => {}
            }
            d.latency_ms = lat;
            if lat.is_some() {
                d.last_seen = Some(now);
            }
            if lat.is_none() {
                d.init = None;
            }
            d.health = match (lat, d.init.as_ref().map(|s| s.state.as_str())) {
                (None, _) if open > 0 => Health::Degraded,
                (None, _) => Health::Down,
                (Some(_), Some("resetting")) | (Some(_), Some("deploying")) => Health::Starting,
                (Some(_), Some("waiting_init")) => Health::Waiting,
                (Some(_), _) if open == 0 => Health::Waiting,
                (Some(_), _) if open < entity_states.len() => Health::Degraded,
                (Some(_), _) => Health::Running,
            };
            if d.health != Health::Down {
                all_down = false;
            }
            d.down_since = if d.health == Health::Down {
                d.down_since.or(Some(now))
            } else {
                None
            };
            let new_health = d.health;
            let session_after = d.init.as_ref().and_then(InitStatus::session_info);
            self.devices[i] = d;
            if let Some(e) = new_error {
                self.event("device error", &name, e, Level::Error);
            }
            if let Some(text) = session_change(session_before.as_ref(), session_after.as_ref()) {
                self.event("session", &name, text, Level::Info);
            }
            if before != new_health && before != Health::Unknown {
                let level = if new_health == Health::Down {
                    Level::Error
                } else {
                    Level::Info
                };
                self.event(
                    "health",
                    &name,
                    format!("{} → {}", before.label(), new_health.label()),
                    level,
                );
            }
            if let Some(l) = lat {
                self.sample(&name, "init_latency_ms", l);
            }
        }
        for (name, lat) in r.entities {
            let device_health = self
                .entities
                .iter()
                .find(|e| e.name == name)
                .and_then(|e| self.devices.iter().find(|d| d.name == e.device))
                .map(|d| d.health);
            let Some(e) = self.entities.iter_mut().find(|e| e.name == name) else {
                continue;
            };
            let before = e.health;
            e.latency_ms = lat;
            e.health = match (lat, device_health) {
                (Some(_), _) => Health::Running,
                (None, Some(Health::Waiting)) | (None, Some(Health::Starting)) => Health::Waiting,
                (None, Some(_)) => Health::Down,
                (None, None) => Health::Unknown,
            };
            e.down_since = if e.health == Health::Down {
                e.down_since.or(Some(now))
            } else {
                None
            };
            let (changed, health) = (before != e.health && before != Health::Unknown, e.health);
            if changed {
                self.event(
                    "health",
                    &name,
                    format!("{} → {}", before.label(), health.label()),
                    if health == Health::Down {
                        Level::Warn
                    } else {
                        Level::Info
                    },
                );
            }
            if let Some(l) = lat {
                self.sample(&name, "latency_ms", l);
            }
        }
        // Workers have no port: they follow the client that hosts them.
        let clients: Vec<(String, Health)> = self
            .entities
            .iter()
            .filter(|e| e.role == "client")
            .map(|e| (e.device.clone(), e.health))
            .collect();
        for w in self.entities.iter_mut().filter(|e| e.role == "worker") {
            if let Some((_, h)) = clients.iter().find(|(d, _)| *d == w.device) {
                w.health = *h;
            }
        }
        self.failures = if all_down { self.failures + 1 } else { 0 };
    }

    fn ingest_stats(&mut self, entity: &str, stats: &IndexMap<String, Value>) {
        for (k, v) in stats {
            if let Some(x) = v.as_f64() {
                self.sample(entity, k, x);
            }
        }
    }

    fn ingest_comm(&mut self, p: &PhaseResults) {
        for group in ["main_server", "routers", "clients", "workers", "sources"] {
            for (entity, stats) in p.comm_rows(group) {
                self.ingest_stats(&entity, &stats);
            }
        }
        for (client, v) in &p.perf_clients {
            if let Some(o) = v.as_object() {
                let m: IndexMap<String, Value> =
                    o.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
                self.ingest_stats(client, &m);
            }
        }
        for (s, f) in &p.frequencies {
            if let Some(f) = f {
                self.sample(s, "actual_frequency", *f);
            }
        }
    }

    /// Fold a phase's statistics into the time series and events.
    pub fn ingest_phase(&mut self, p: &PhaseResults) {
        self.event(
            "phase",
            "",
            format!(
                "phase “{}” ({}) finished in {:.1}s",
                p.name, p.phase_type, p.duration_s
            ),
            Level::Ok,
        );
        self.ingest_comm(p);
        for b in &p.batches {
            self.sample(&b.worker, "batches_received", b.received as f64);
            self.sample(&b.worker, "batches_dropped", b.dropped as f64);
        }
    }

    /// Fold bridge `statistics` output (`{comm, perf_clients, frequencies}`).
    pub fn ingest_bridge_stats(&mut self, data: &Value) {
        let field = |k: &str| data.get(k).cloned().unwrap_or(Value::Null);
        let p = PhaseResults {
            comm: serde_json::from_value(field("comm")).unwrap_or_default(),
            perf_clients: serde_json::from_value(field("perf_clients")).unwrap_or_default(),
            frequencies: serde_json::from_value(field("frequencies")).unwrap_or_default(),
            ..Default::default()
        };
        self.ingest_comm(&p);
        self.event(
            "stats",
            "",
            "statistics collected from the main server",
            Level::Info,
        );
    }

    /// Pull new telemetry from the active run (phase results, FL rounds, console events).
    pub fn ingest_run(&mut self, run: &ActiveRun) {
        if run.record.phases.len() < self.seen_phases
            || run.console.revision() < self.seen_console
            || run.fl_live.len() < self.seen_rounds
        {
            self.seen_phases = 0;
            self.seen_rounds = 0;
            self.seen_console = 0;
        }
        let phases: Vec<PhaseResults> = run
            .record
            .phases
            .iter()
            .skip(self.seen_phases)
            .cloned()
            .collect();
        for p in phases {
            self.ingest_phase(&p);
        }
        self.seen_phases = run.record.phases.len();
        let rounds: Vec<_> = run.fl_live.iter().skip(self.seen_rounds).cloned().collect();
        for r in rounds {
            if let Some(a) = r.global_accuracy {
                self.sample(&r.collaboration, "global_accuracy", a);
            }
            if let Some(l) = r.global_loss {
                self.sample(&r.collaboration, "global_loss", l);
            }
            self.sample(&r.collaboration, "stragglers", r.num_stragglers() as f64);
            self.sample(
                &r.collaboration,
                "participants",
                r.num_participants() as f64,
            );
            self.event(
                "fl_round",
                &r.collaboration,
                format!(
                    "round {} · {} participants · {} stragglers",
                    r.round,
                    r.num_participants(),
                    r.num_stragglers()
                ),
                Level::Info,
            );
        }
        self.seen_rounds = run.fl_live.len();
        let rev = run.console.revision();
        let new = rev.saturating_sub(self.seen_console) as usize;
        if new > 0 {
            let lines: Vec<_> = run
                .console
                .lines()
                .rev()
                .take(new.min(run.console.len()))
                .cloned()
                .collect();
            for l in lines.into_iter().rev() {
                if l.source == "run" && (l.text.starts_with("Phase") || l.text.starts_with("Run "))
                {
                    self.event("run", "", l.text.clone(), l.level);
                } else if l.level == Level::Error && l.source != "traceback" {
                    self.event("error", &l.source, l.text.clone(), Level::Error);
                } else if let Some(kind) = daemon::classify_event(&l.text) {
                    self.event(kind, &l.source, l.text.clone(), l.level);
                }
            }
            self.seen_console = rev;
        }
    }

    /// Evaluate alert rules; returns newly raised alerts.
    pub fn evaluate_alerts(&mut self, run: Option<&ActiveRun>) -> Vec<Alert> {
        let now = Instant::now();
        let mut obs = Observation::default();
        // "Down" means it was up before: a device not seen this session (not
        // started yet) or being started / restarted by NerlWorld raises
        // nothing. An entity whose whole device is down is covered by the
        // device's alert.
        let quiet =
            |d: &DeviceHealth| d.last_seen.is_none() || self.expected_down.contains(&d.name);
        for d in &self.devices {
            if let Some(s) = d.down_since.filter(|_| !quiet(d)) {
                obs.down
                    .push((d.name.clone(), now.duration_since(s).as_secs()));
            }
        }
        for e in self.entities.iter().filter(|e| e.port.is_some()) {
            let device = self.devices.iter().find(|d| d.name == e.device);
            if device.is_some_and(|d| d.health == Health::Down || quiet(d)) {
                continue;
            }
            if let Some(s) = e.down_since {
                obs.down
                    .push((e.name.clone(), now.duration_since(s).as_secs()));
            }
        }
        if let Some(run) = run {
            if let Some(p) = run.record.phases.last() {
                obs.batches = p
                    .batches
                    .iter()
                    .map(|b| (b.worker.clone(), b.received, b.dropped))
                    .collect();
            }
            if let Some(r) = run.fl_live.last() {
                obs.last_round_stragglers = Some((
                    format!("{} round {}", r.collaboration, r.round),
                    r.num_stragglers(),
                ));
            }
            obs.main_server_error = run
                .errors
                .iter()
                .find(|e| {
                    e.message.to_lowercase().contains("main server")
                        || e.kind.contains("MainServer")
                })
                .map(|e| e.message.clone());
        }
        obs.nif_timeout = self
            .events
            .iter()
            .rev()
            .find(|e| e.kind == "worker NIF timeout")
            .map(|e| e.text.clone());
        let fired = alerts::evaluate(&self.rules, &obs);
        for a in &mut self.alerts {
            a.active = fired.iter().any(|(r, e, _)| *r == a.rule && *e == a.entity);
        }
        let mut raised = Vec::new();
        for (rule, entity, message) in fired {
            if !self
                .alerts
                .iter()
                .any(|a| a.rule == rule && a.entity == entity && a.active)
            {
                let a = Alert {
                    rule,
                    entity,
                    message,
                    time: chrono::Local::now().format("%H:%M:%S").to_string(),
                    active: true,
                };
                raised.push(a.clone());
                self.alerts.push(a);
            }
        }
        for a in &raised {
            self.event("alert", &a.entity, a.message.clone(), Level::Warn);
        }
        raised
    }

    /// Fetch the last `lines` daemon log lines of a device (local or SSH) in the background.
    pub fn fetch_logs(
        &mut self,
        device: &str,
        ip: &str,
        is_local: bool,
        cfg: &DeviceLaunch,
        repo: &Path,
        lines: u32,
    ) {
        let cmd = if is_local || cfg.mode == LaunchMode::Local {
            daemon::local(repo, daemon::Action::Logs(lines))
        } else if cfg.mode == LaunchMode::Ssh {
            daemon::remote(ip, cfg, daemon::Action::Logs(lines))
        } else {
            let _ = self.log_tx.send((
                device.into(),
                Err(
                    "this device is remote: set it to SSH on the Cluster page to read its logs"
                        .into(),
                ),
            ));
            return;
        };
        self.last_log_fetch = Some(Instant::now());
        let (tx, waker, name) = (self.log_tx.clone(), self.waker.clone(), device.to_string());
        std::thread::spawn(move || {
            let _ = tx.send((name, run_command(&cmd, Duration::from_secs(20))));
            waker();
        });
    }

    /// Per-frame bookkeeping: probe schedule, results, logs, run telemetry. Returns new alerts.
    pub fn tick(&mut self, run: Option<&ActiveRun>) -> Vec<Alert> {
        while let Ok(r) = self.rx.try_recv() {
            self.in_flight = false;
            self.apply_probe(r);
        }
        while let Ok((dev, r)) = self.log_rx.try_recv() {
            let mut buf = LogBuffer::with_capacity(5000);
            match r {
                Ok(text) => {
                    for line in text.lines() {
                        let e = daemon::parse_line(line);
                        let src = e
                            .timestamp
                            .as_deref()
                            .map(|t| t.get(11..19).unwrap_or(t).to_string())
                            .unwrap_or_else(|| "log".into());
                        if let Some(kind) = daemon::classify_event(&e.text) {
                            if kind == "worker NIF timeout" || kind == "crash" {
                                self.event(kind, &dev, e.text.clone(), e.level);
                            }
                        }
                        buf.push(e.level, &src, e.text);
                    }
                }
                Err(e) => buf.error("nerlworld", e),
            }
            self.logs.insert(dev, buf);
        }
        // No backoff while a run is in progress: it is what the views show.
        let due = if run.is_some_and(|r| !r.state.is_finished()) {
            self.interval.max(MIN_INTERVAL)
        } else {
            self.current_interval()
        };
        if self.auto_refresh
            && !self.in_flight
            && self.last_probe.is_none_or(|t| t.elapsed() >= due)
        {
            self.probe_now();
        }
        if let Some(run) = run {
            self.ingest_run(run);
        }
        self.evaluate_alerts(run)
    }

    /// Whether logs should be re-fetched (follow mode, every 3 s).
    pub fn wants_log_refresh(&self) -> bool {
        self.log_follow
            && self
                .last_log_fetch
                .is_none_or(|t| t.elapsed() >= Duration::from_secs(3))
    }

    pub fn active_alerts(&self) -> usize {
        self.alerts.iter().filter(|a| a.active).count()
    }

    /// Latest per-link counters reported by `entity` (empty until the
    /// transport exposes `link.<peer>.*` statistics).
    pub fn links_of(&self, entity: &str) -> IndexMap<String, IndexMap<String, f64>> {
        stats::link_stats_of(
            self.series
                .iter()
                .filter(|((e, _), _)| e == entity)
                .filter_map(|((_, m), s)| s.last().map(|v| (m, v))),
        )
    }

    /// Latest value of every statistic reported by `entity`.
    pub fn last_values_of(&self, entity: &str) -> Vec<(String, f64)> {
        self.series
            .iter()
            .filter(|((e, _), _)| e == entity)
            .filter_map(|((_, m), s)| s.last().map(|v| (m.clone(), v)))
            .collect()
    }

    /// Health of a node by name (device or entity).
    pub fn health_of(&self, name: &str) -> Health {
        self.entities
            .iter()
            .find(|e| e.name == name)
            .map(|e| e.health)
            .or_else(|| {
                self.devices
                    .iter()
                    .find(|d| d.name == name)
                    .map(|d| d.health)
            })
            .unwrap_or(Health::Unknown)
    }
}

/// Run a prepared command to completion with a timeout; Ok(stdout) on exit 0.
pub fn run_command(cmd: &std::process::Command, timeout: Duration) -> Result<String, String> {
    let program = cmd.get_program().to_string_lossy().to_string();
    let args: Vec<String> = cmd
        .get_args()
        .map(|a| a.to_string_lossy().to_string())
        .collect();
    let argv: Vec<&str> = args.iter().map(String::as_str).collect();
    let cwd = cmd.get_current_dir().map(Path::to_path_buf);
    match crate::proc::run_capture(&program, &argv, cwd.as_deref(), timeout) {
        Some((0, out, _)) => Ok(out),
        Some((code, out, err)) => {
            let detail = [err.trim(), out.trim()]
                .iter()
                .filter(|s| !s.is_empty())
                .cloned()
                .collect::<Vec<_>>()
                .join("\n");
            Err(format!("exit {code}: {detail}"))
        }
        None => Err(format!("cannot run {program}")),
    }
}

/// The event text when a device's session changes (`None` when it did not
/// or when the device does not report sessions).
pub fn session_change(
    before: Option<&nerl_model::discovery::SessionInfo>,
    after: Option<&nerl_model::discovery::SessionInfo>,
) -> Option<String> {
    let after = after?;
    let before_key = before.map(|b| (b.id.as_str(), b.state.as_str()));
    if before.is_none() || before_key == Some((after.id.as_str(), after.state.as_str())) {
        return None;
    }
    Some(if after.active() {
        format!("session {} {}", after.short(), after.state)
    } else {
        "session ended".to_string()
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;

    fn state() -> MonitorState {
        let mut m = MonitorState::new(Arc::new(|| {}));
        let set = crate::config::tests::example_set();
        m.sync_from_dc(&set.dc.unwrap().value);
        m
    }

    fn ported(m: &MonitorState, lat: Option<f64>) -> Vec<(String, Option<f64>)> {
        m.entities
            .iter()
            .filter(|e| e.port.is_some())
            .map(|e| (e.name.clone(), lat))
            .collect()
    }

    #[test]
    fn builds_entities_from_dc() {
        let m = state();
        assert_eq!(m.devices.len(), 1);
        assert!(m
            .entities
            .iter()
            .any(|e| e.name == "w3" && e.role == "worker" && e.port.is_none()));
        assert!(m
            .entities
            .iter()
            .any(|e| e.name == "mainServer" && e.port == Some(8081)));
        // the API endpoint is part of the main server (hosted by NerlWorld)
        assert!(m.entities.iter().all(|e| e.name != "apiServer"));
    }

    #[test]
    fn probe_results_drive_health_events_and_backoff() {
        let mut m = state();
        let up = ported(&m, Some(0.5));
        m.apply_probe(ProbeResult {
            devices: vec![(
                "pc1".into(),
                Some(0.4),
                Ok(Some(InitStatus {
                    state: "running".into(),
                    version: "1.7.0".into(),
                    ..Default::default()
                })),
            )],
            entities: up,
        });
        assert_eq!(m.devices[0].health, Health::Running);
        assert_eq!(m.devices[0].status_endpoint, Endpoint::Present);
        assert_eq!(m.health_of("w1"), Health::Running);
        let down = ported(&m, None);
        m.apply_probe(ProbeResult {
            devices: vec![("pc1".into(), None, Ok(None))],
            entities: down,
        });
        assert_eq!(m.devices[0].health, Health::Down);
        assert!(m.devices[0].down_since.is_some());
        assert!(m
            .events
            .iter()
            .any(|e| e.kind == "health" && e.text.contains("running → down")));
        assert!(m.current_interval() > m.interval);
        assert!(m.series_of("pc1", "init_latency_ms").is_some());
        // NerlWorld started the device again: no backoff any more.
        m.device_started();
        assert_eq!(m.current_interval(), m.interval.max(MIN_INTERVAL));
    }

    #[test]
    fn deploying_state_and_last_error_from_status() {
        let mut m = state();
        let closed = ported(&m, None);
        let status = |state: &str, err: Option<&str>| InitStatus {
            state: state.into(),
            version: "1.7.0".into(),
            last_error: err.map(|e| serde_json::Value::String(e.into())),
            ..Default::default()
        };
        m.apply_probe(ProbeResult {
            devices: vec![("pc1".into(), Some(0.3), Ok(Some(status("deploying", None))))],
            entities: closed.clone(),
        });
        assert_eq!(m.devices[0].health, Health::Starting);
        m.apply_probe(ProbeResult {
            devices: vec![(
                "pc1".into(),
                Some(0.3),
                Ok(Some(status("waiting_init", Some("deploy failed")))),
            )],
            entities: closed,
        });
        assert_eq!(m.devices[0].health, Health::Waiting);
        assert_eq!(m.devices[0].last_error, "deploy failed");
        assert!(m
            .events
            .iter()
            .any(|e| e.kind == "device error" && e.text == "deploy failed"));
    }

    #[test]
    fn down_alerts_only_for_what_went_down() {
        let down_alerts = |m: &MonitorState| -> Vec<String> {
            m.alerts
                .iter()
                .filter(|a| a.active && a.rule == alerts::Rule::Down)
                .map(|a| a.entity.clone())
                .collect()
        };
        let probe = |m: &mut MonitorState, dev: Option<f64>, ent: Option<f64>| {
            let entities = ported(m, ent);
            m.apply_probe(ProbeResult {
                devices: vec![("pc1".into(), dev, Ok(None))],
                entities,
            });
            m.evaluate_alerts(None);
        };
        let mut m = state();
        m.rules.down_after_s = 0;
        // Not started yet: nothing has gone down.
        probe(&mut m, None, None);
        assert!(down_alerts(&m).is_empty(), "{:?}", down_alerts(&m));
        // Up, then the whole device stops: one alert for the device.
        probe(&mut m, Some(0.4), Some(0.4));
        probe(&mut m, None, None);
        assert_eq!(down_alerts(&m), vec!["pc1"]);
        // Restarted on purpose by NerlWorld: quiet.
        m.expected_down = vec!["pc1".into()];
        probe(&mut m, None, None);
        assert!(down_alerts(&m).is_empty());
        // Device up, one entity port closed: that entity alerts.
        m.expected_down.clear();
        probe(&mut m, Some(0.4), Some(0.4));
        let mut ent = ported(&m, Some(0.4));
        ent.iter_mut().find(|(n, _)| n == "r1").unwrap().1 = None;
        m.apply_probe(ProbeResult {
            devices: vec![("pc1".into(), Some(0.4), Ok(None))],
            entities: ent,
        });
        m.evaluate_alerts(None);
        assert_eq!(down_alerts(&m), vec!["r1"]);
    }

    #[test]
    fn waiting_when_init_answers_without_status_endpoint() {
        let mut m = state();
        let closed = ported(&m, None);
        m.apply_probe(ProbeResult {
            devices: vec![("pc1".into(), Some(1.0), Ok(None))],
            entities: closed,
        });
        assert_eq!(m.devices[0].health, Health::Waiting);
        assert_eq!(m.devices[0].status_endpoint, Endpoint::Absent);
        assert_eq!(m.health_of("r1"), Health::Waiting);
    }

    #[test]
    fn ingests_phase_and_bridge_stats_and_records() {
        let mut m = state();
        m.recording = Some(Recording::new());
        let p: PhaseResults = serde_json::from_value(serde_json::json!({
            "name": "train", "phase_type": "training", "duration_s": 2.0,
            "comm": {"routers": {"r1": {"messages_sent": 10}}, "main_server": {"bytes_sent": 5}},
            "frequencies": {"s1": 59.0}, "batches": [{"worker": "w1", "received": 9, "dropped": 1}]
        }))
        .unwrap();
        m.ingest_phase(&p);
        assert_eq!(
            m.series_of("r1", "messages_sent").unwrap().last(),
            Some(10.0)
        );
        assert_eq!(
            m.series_of("s1", "actual_frequency").unwrap().last(),
            Some(59.0)
        );
        m.ingest_bridge_stats(
            &serde_json::json!({"comm": {"clients": {"c1": {"messages_received": 3}}}}),
        );
        assert_eq!(
            m.series_of("c1", "messages_received").unwrap().last(),
            Some(3.0)
        );
        let rec = m.recording.as_ref().unwrap();
        assert!(rec.samples.len() >= 5);
        assert!(rec.events.iter().any(|e| e.kind == "phase"));
    }

    #[test]
    fn run_command_reports_exit_codes() {
        let mut ok = std::process::Command::new("sh");
        ok.args(["-c", "echo hi"]);
        assert_eq!(
            run_command(&ok, Duration::from_secs(5)).unwrap().trim(),
            "hi"
        );
        let mut bad = std::process::Command::new("sh");
        bad.args(["-c", "echo stopped; exit 3"]);
        assert!(run_command(&bad, Duration::from_secs(5))
            .unwrap_err()
            .starts_with("exit 3"));
    }
}
