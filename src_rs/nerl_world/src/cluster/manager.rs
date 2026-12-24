//! Cluster bring-up: per-device status, local / SSH launch of NerlnetRun.sh,
//! readiness detection and stop/restart.

use super::reach::{check_device, local_port_free, tcp_open, ReachReport};
use crate::console::{Level, LogBuffer};
use crate::paths::NERLNET_INIT_PORT;
use crate::proc::{ManagedProcess, ProcEvent, Waker};
use crate::workspace::{DeviceLaunch, LaunchMode};
use nerl_model::DistributedConfig;
use std::path::Path;
use std::process::Command;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{channel, Receiver, Sender};
use std::sync::Arc;
use std::time::{Duration, Instant};

/// How long to wait for the init port after a launch (first runs compile with rebar3).
const READY_TIMEOUT: Duration = Duration::from_secs(300);
/// How long a restart waits for the old node to release the init port.
const PORT_RELEASE_TIMEOUT: Duration = Duration::from_secs(90);
/// Log line printed by nerlnetApp_app once the initiator listens.
const READY_LOG_MARK: &str = "Initiator listener started";

#[derive(Clone, Debug, PartialEq)]
pub enum DeviceStatus {
    Unknown,
    Checking,
    /// No ping answer and init port closed.
    Offline,
    /// Host answers but Nerlnet is not running.
    Reachable,
    Starting,
    /// Init port open: Nerlnet waits for the configs.
    Ready,
    /// Entity ports open: configs received, an experiment is (or was) running.
    Busy,
    Stopping,
    Failed(String),
}

impl DeviceStatus {
    pub fn label(&self) -> String {
        match self {
            DeviceStatus::Unknown => "not checked".into(),
            DeviceStatus::Checking => "checking…".into(),
            DeviceStatus::Offline => "offline".into(),
            DeviceStatus::Reachable => "reachable · Nerlnet not running".into(),
            DeviceStatus::Starting => "starting Nerlnet…".into(),
            DeviceStatus::Ready => "ready".into(),
            DeviceStatus::Busy => "running an experiment".into(),
            DeviceStatus::Stopping => "stopping…".into(),
            DeviceStatus::Failed(e) => format!("failed: {e}"),
        }
    }
}

/// Runtime state of one DC device.
pub struct DeviceRuntime {
    pub name: String,
    pub ip: String,
    pub entities: Vec<String>,
    pub entity_ports: Vec<(String, u16)>,
    pub is_local: bool,
    pub status: DeviceStatus,
    pub reach: Option<ReachReport>,
    pub log: LogBuffer,
    pub started_at: Option<Instant>,
    process: Option<ManagedProcess>,
    proc_rx: Option<Receiver<ProcEvent>>,
    ready_cancel: Option<Arc<AtomicBool>>,
    restart_pending: Option<DeviceLaunch>,
}

impl DeviceRuntime {
    pub fn is_managed_running(&self) -> bool {
        self.process
            .as_ref()
            .is_some_and(ManagedProcess::is_running)
    }

    pub fn is_ready(&self) -> bool {
        matches!(self.status, DeviceStatus::Ready)
    }

    pub fn pid(&self) -> Option<u32> {
        self.process.as_ref().map(ManagedProcess::pid)
    }
}

enum Note {
    Reach(String, ReachReport),
    Ready(String, bool),
    /// The init port was released after a stop: start the device again.
    Relaunch(String, DeviceLaunch),
}

/// All devices of the loaded DC.
pub struct ClusterManager {
    pub devices: Vec<DeviceRuntime>,
    tx: Sender<Note>,
    rx: Receiver<Note>,
    waker: Waker,
}

impl ClusterManager {
    pub fn new(waker: Waker) -> ClusterManager {
        let (tx, rx) = channel();
        ClusterManager {
            devices: Vec::new(),
            tx,
            rx,
            waker,
        }
    }

    /// Rebuild the device list from a DC, keeping the runtime of devices that still exist.
    pub fn sync_from_dc(&mut self, dc: &DistributedConfig, local_ips: &[String]) {
        let mut old: Vec<DeviceRuntime> = std::mem::take(&mut self.devices);
        for d in &dc.devices {
            let entity_ports: Vec<(String, u16)> = d
                .entities
                .iter()
                // the main server's API endpoint: its port is NerlWorld's own receiver
                .filter(|e| e.as_str() != nerl_model::defs::API_SERVER)
                .filter_map(|e| {
                    dc.entity_port(e)
                        .and_then(|p| p.trim().parse().ok())
                        .map(|p| (e.clone(), p))
                })
                .collect();
            let is_local = local_ips.iter().any(|ip| ip == d.ipv4.trim());
            if let Some(pos) = old.iter().position(|o| o.name == d.name) {
                let mut rt = old.remove(pos);
                if rt.ip != d.ipv4 {
                    rt.reach = None;
                    if !rt.is_managed_running() {
                        rt.status = DeviceStatus::Unknown;
                    }
                }
                rt.ip = d.ipv4.clone();
                rt.entities = d.entities.clone();
                rt.entity_ports = entity_ports;
                rt.is_local = is_local;
                self.devices.push(rt);
            } else {
                self.devices.push(DeviceRuntime {
                    name: d.name.clone(),
                    ip: d.ipv4.clone(),
                    entities: d.entities.clone(),
                    entity_ports,
                    is_local,
                    status: DeviceStatus::Unknown,
                    reach: None,
                    log: LogBuffer::with_capacity(5000),
                    started_at: None,
                    process: None,
                    proc_rx: None,
                    ready_cancel: None,
                    restart_pending: None,
                });
            }
        }
        // Devices removed from the DC: their processes are dropped (and killed) here.
    }

    fn index(&self, name: &str) -> Option<usize> {
        self.devices.iter().position(|d| d.name == name)
    }

    /// Probe one device in the background.
    pub fn check(&mut self, name: &str) {
        let Some(i) = self.index(name) else { return };
        let d = &mut self.devices[i];
        if !matches!(d.status, DeviceStatus::Starting | DeviceStatus::Stopping) {
            d.status = DeviceStatus::Checking;
        }
        let (name, ip, ports, tx, waker) = (
            d.name.clone(),
            d.ip.clone(),
            d.entity_ports.clone(),
            self.tx.clone(),
            self.waker.clone(),
        );
        std::thread::spawn(move || {
            let r = check_device(&ip, &ports);
            let _ = tx.send(Note::Reach(name, r));
            waker();
        });
    }

    pub fn check_all(&mut self) {
        let names: Vec<String> = self.devices.iter().map(|d| d.name.clone()).collect();
        for n in names {
            self.check(&n);
        }
    }

    /// Start Nerlnet on a device according to its launch settings.
    pub fn launch(&mut self, name: &str, cfg: &DeviceLaunch, repo: &Path) {
        let Some(i) = self.index(name) else { return };
        let waker = self.waker.clone();
        let tx = self.tx.clone();
        let d = &mut self.devices[i];
        if d.is_managed_running() {
            d.log.warn(
                "nerlworld",
                "Nerlnet is already running under NerlWorld on this device",
            );
            return;
        }
        if cfg.mode == LaunchMode::Manual {
            d.log.info(
                "nerlworld",
                format!(
                    "Manual mode: run `./NerlnetRun.sh {}` on {} yourself, then press Check.",
                    cfg.run_args, d.name
                ),
            );
            return;
        }
        if tcp_open(&d.ip, NERLNET_INIT_PORT, Duration::from_millis(500)) {
            d.log.warn("nerlworld", format!("{}:{NERLNET_INIT_PORT} already answers – Nerlnet is running; not starting a second instance.", d.ip));
            d.status = DeviceStatus::Ready;
            return;
        }
        let args = launch_args(cfg, &d.ip);
        let cmd = match cfg.mode {
            LaunchMode::Local => local_command(repo, &args),
            LaunchMode::Ssh => ssh_command(&d.ip, cfg, &remote_run(cfg, &args), true),
            LaunchMode::Manual => unreachable!(),
        };
        d.log.info("nerlworld", format!("$ {}", describe(&cmd)));
        let (ptx, prx) = channel();
        match ManagedProcess::spawn(&d.name, cmd, ptx, waker.clone()) {
            Ok(p) => {
                d.log.ok("nerlworld", format!("started (pid {})", p.pid()));
                d.process = Some(p);
                d.proc_rx = Some(prx);
                d.status = DeviceStatus::Starting;
                d.started_at = Some(Instant::now());
                let cancel = Arc::new(AtomicBool::new(false));
                d.ready_cancel = Some(cancel.clone());
                let (name, ip) = (d.name.clone(), d.ip.clone());
                std::thread::spawn(move || {
                    let deadline = Instant::now() + READY_TIMEOUT;
                    while Instant::now() < deadline && !cancel.load(Ordering::Relaxed) {
                        if tcp_open(&ip, NERLNET_INIT_PORT, Duration::from_millis(500)) {
                            let _ = tx.send(Note::Ready(name, true));
                            waker();
                            return;
                        }
                        std::thread::sleep(Duration::from_millis(700));
                    }
                    if !cancel.load(Ordering::Relaxed) {
                        let _ = tx.send(Note::Ready(name, false));
                        waker();
                    }
                });
            }
            Err(e) => {
                d.status = DeviceStatus::Failed(e.to_string());
                d.log.error("nerlworld", format!("cannot start: {e}"));
            }
        }
    }

    /// Stop Nerlnet on a device (managed process and, for SSH, the remote app).
    pub fn stop(&mut self, name: &str, cfg: &DeviceLaunch, repo: &Path) {
        let Some(i) = self.index(name) else { return };
        let d = &mut self.devices[i];
        if let Some(c) = d.ready_cancel.take() {
            c.store(true, Ordering::Relaxed);
        }
        let had_process = d.process.is_some();
        if let Some(p) = &mut d.process {
            d.log
                .info("nerlworld", "stopping (SIGTERM, then SIGKILL after 10s)…");
            p.terminate(Duration::from_secs(10));
            d.status = DeviceStatus::Stopping;
        }
        // Also ask the release to stop: covers daemon modes and remote leftovers.
        let stop_cmd = match cfg.mode {
            LaunchMode::Local
                if !had_process
                    || cfg.run_args.contains("bg")
                    || cfg.run_args.contains("daemon") =>
            {
                Some(local_command(repo, "--run-mode stop"))
            }
            LaunchMode::Ssh => Some(ssh_command(
                &d.ip,
                cfg,
                &remote_run(cfg, "--run-mode stop"),
                false,
            )),
            _ => None,
        };
        if let Some(cmd) = stop_cmd {
            d.log.info("nerlworld", format!("$ {}", describe(&cmd)));
            let (ptx, _prx) = channel();
            // Fire and forget; the helper exits on its own.
            if let Ok(p) = ManagedProcess::spawn("stop", cmd, ptx, self.waker.clone()) {
                std::thread::spawn(move || {
                    let mut p = p;
                    let deadline = Instant::now() + Duration::from_secs(30);
                    while p.is_running() && Instant::now() < deadline {
                        std::thread::sleep(Duration::from_millis(200));
                    }
                    p.kill();
                });
            }
        }
        if !had_process && cfg.mode != LaunchMode::Ssh {
            d.status = DeviceStatus::Unknown;
        }
    }

    /// Stop then start again once the old process has exited.
    pub fn restart(&mut self, name: &str, cfg: &DeviceLaunch, repo: &Path) {
        let running = self
            .index(name)
            .is_some_and(|i| self.devices[i].is_managed_running());
        if running {
            self.stop(name, cfg, repo);
            if let Some(i) = self.index(name) {
                self.devices[i].restart_pending = Some(cfg.clone());
            }
        } else {
            self.launch(name, cfg, repo);
        }
    }

    /// Drain process output and background results. Returns names of devices that became ready.
    pub fn tick(&mut self, repo: &Path) -> Vec<String> {
        let mut became_ready = Vec::new();
        let mut relaunch = Vec::new();
        while let Ok(note) = self.rx.try_recv() {
            match note {
                Note::Reach(name, r) => {
                    if let Some(i) = self.index(&name) {
                        let d = &mut self.devices[i];
                        if !matches!(d.status, DeviceStatus::Starting | DeviceStatus::Stopping) {
                            d.status = if r.open_ports() > 0 {
                                DeviceStatus::Busy
                            } else if r.init_open {
                                DeviceStatus::Ready
                            } else if r.ping == Some(true) {
                                DeviceStatus::Reachable
                            } else {
                                DeviceStatus::Offline
                            };
                        }
                        d.reach = Some(r);
                    }
                }
                Note::Relaunch(name, cfg) => {
                    if self.index(&name).is_some_and(|i| {
                        self.devices[i].status == DeviceStatus::Starting
                            && !self.devices[i].is_managed_running()
                    }) {
                        relaunch.push((name, cfg));
                    }
                }
                Note::Ready(name, ok) => {
                    if let Some(i) = self.index(&name) {
                        let d = &mut self.devices[i];
                        if ok {
                            if d.status == DeviceStatus::Starting {
                                d.status = DeviceStatus::Ready;
                                d.log.ok(
                                    "nerlworld",
                                    format!("ready – listening on {}:{NERLNET_INIT_PORT}", d.ip),
                                );
                                became_ready.push(name);
                            }
                        } else if d.status == DeviceStatus::Starting {
                            d.status = DeviceStatus::Failed("init port did not open".into());
                            d.log.error("nerlworld", "Nerlnet did not open port 8484 in time – read the log above (build errors? subnets.nerlconfig?)");
                        }
                    }
                }
            }
        }
        let mut restarts = Vec::new();
        for d in &mut self.devices {
            let Some(rx) = &d.proc_rx else { continue };
            let mut exited = None;
            while let Ok(ev) = rx.try_recv() {
                match ev {
                    ProcEvent::Line(_, line) => {
                        if line.contains(READY_LOG_MARK) && d.status == DeviceStatus::Starting {
                            d.status = DeviceStatus::Ready;
                            became_ready.push(d.name.clone());
                        }
                        let lvl = Level::guess(&line);
                        d.log.push(lvl, "nerlnet", line);
                    }
                    ProcEvent::Exited(code) => exited = Some(code),
                }
            }
            if let Some(code) = exited {
                d.proc_rx = None;
                d.process = None;
                if let Some(c) = d.ready_cancel.take() {
                    c.store(true, Ordering::Relaxed);
                }
                let msg = format!("Nerlnet process exited (code {code:?})");
                if d.status == DeviceStatus::Stopping || code == Some(0) {
                    d.log.info("nerlworld", msg);
                    d.status = DeviceStatus::Unknown;
                } else {
                    d.log.error("nerlworld", msg.clone());
                    d.status = DeviceStatus::Failed(msg);
                }
                if let Some(cfg) = d.restart_pending.take() {
                    restarts.push((d.name.clone(), cfg));
                }
            }
        }
        for (name, cfg) in restarts {
            self.launch_when_port_free(&name, cfg, repo, false);
        }
        for (name, cfg) in relaunch {
            self.launch(&name, &cfg, repo);
        }
        became_ready
    }

    /// Launch, for a restart or right after a previous node stopped. A local
    /// node that just exited can still hold the init port for a while
    /// (shutdown, or its sockets lingering in TIME_WAIT); NerlnetRun.sh
    /// refuses to start then, so wait until the port is free (at most
    /// [`PORT_RELEASE_TIMEOUT`]) before launching. With `adopt_running`, a
    /// node that already answers is used as it is (a first launch); a
    /// restart passes `false`, the answering node being the one just stopped.
    pub fn launch_when_port_free(
        &mut self,
        name: &str,
        cfg: DeviceLaunch,
        repo: &Path,
        adopt_running: bool,
    ) {
        let Some(i) = self.index(name) else { return };
        let answers = || {
            tcp_open(
                &self.devices[i].ip,
                NERLNET_INIT_PORT,
                Duration::from_millis(300),
            )
        };
        if cfg.mode != LaunchMode::Local
            || local_port_free(NERLNET_INIT_PORT)
            || (adopt_running && answers())
        {
            // free, remote, or a running node to adopt (launch() does that)
            self.launch(name, &cfg, repo);
            return;
        }
        let d = &mut self.devices[i];
        d.status = DeviceStatus::Starting;
        d.log.info(
            "nerlworld",
            format!("waiting for port {NERLNET_INIT_PORT} to be released by the previous run…"),
        );
        let cancel = Arc::new(AtomicBool::new(false));
        d.ready_cancel = Some(cancel.clone());
        let (tx, waker, name) = (self.tx.clone(), self.waker.clone(), name.to_string());
        std::thread::spawn(move || {
            let deadline = Instant::now() + PORT_RELEASE_TIMEOUT;
            while Instant::now() < deadline && !cancel.load(Ordering::Relaxed) {
                if local_port_free(NERLNET_INIT_PORT) {
                    break;
                }
                std::thread::sleep(Duration::from_millis(500));
            }
            if !cancel.load(Ordering::Relaxed) {
                // On timeout too: the launch then reports why it cannot start.
                let _ = tx.send(Note::Relaunch(name, cfg));
                waker();
            }
        });
    }

    pub fn any_starting(&self) -> bool {
        self.devices
            .iter()
            .any(|d| matches!(d.status, DeviceStatus::Starting | DeviceStatus::Stopping))
    }

    /// Stop every managed process (on exit).
    pub fn shutdown_all(&mut self) {
        for d in &mut self.devices {
            if let Some(c) = d.ready_cancel.take() {
                c.store(true, Ordering::Relaxed);
            }
            if let Some(p) = &mut d.process {
                p.terminate(Duration::from_secs(3));
            }
        }
    }
}

/// NerlnetRun.sh arguments for starting a device: the configured arguments
/// plus `--device-ip` (the explicit override, or 127.0.0.1 for a local device
/// on the loopback address, so single-machine runs need no subnet setup).
pub fn launch_args(cfg: &DeviceLaunch, device_ip: &str) -> String {
    let mut args = cfg.run_args.trim().to_string();
    if args
        .split_whitespace()
        .any(|a| a == "--device-ip" || a.starts_with("--device-ip="))
    {
        return args;
    }
    let ip = if !cfg.device_ip.trim().is_empty() {
        cfg.device_ip.trim()
    } else if cfg.mode == LaunchMode::Local && device_ip.trim() == "127.0.0.1" {
        "127.0.0.1"
    } else {
        return args;
    };
    if !args.is_empty() {
        args.push(' ');
    }
    args.push_str("--device-ip ");
    args.push_str(&shell_quote(ip));
    args
}

/// Remote shell command running NerlnetRun.sh with `args` (already shell
/// words): in the configured checkout, or through the device's installed
/// `nerlnet` command when no path is set.
pub fn remote_run(cfg: &DeviceLaunch, args: &str) -> String {
    let path = cfg.remote_path.trim();
    if path.is_empty() {
        format!(
            "command -v nerlnet >/dev/null && exec nerlnet run {args} || exec \"$HOME/.local/bin/nerlnet\" run {args}"
        )
    } else {
        format!("cd {} && ./NerlnetRun.sh {args}", shell_quote(path))
    }
}

/// `./NerlnetRun.sh <args>` on this machine, in the checkout.
pub fn local_command(repo: &Path, args: &str) -> Command {
    let mut cmd = Command::new("bash");
    cmd.arg(repo.join("NerlnetRun.sh"))
        .args(args.split_whitespace())
        .current_dir(repo);
    cmd
}

/// The system `ssh` running `remote` on the device. `tty` forces a pseudo
/// terminal so that closing the connection also stops the remote process.
pub fn ssh_command(ip: &str, cfg: &DeviceLaunch, remote: &str, tty: bool) -> Command {
    let mut cmd = Command::new("ssh");
    cmd.args(ssh_args(ip, cfg, remote, tty));
    cmd
}

/// Arguments of [`ssh_command`] (separate for testing).
pub fn ssh_args(ip: &str, cfg: &DeviceLaunch, remote: &str, tty: bool) -> Vec<String> {
    let mut a: Vec<String> = Vec::new();
    if tty {
        a.push("-tt".into());
    }
    for opt in [
        "BatchMode=yes",
        "ConnectTimeout=8",
        "StrictHostKeyChecking=accept-new",
        "ServerAliveInterval=15",
    ] {
        a.push("-o".into());
        a.push(opt.into());
    }
    if cfg.ssh_port != 22 {
        a.push("-p".into());
        a.push(cfg.ssh_port.to_string());
    }
    if !cfg.ssh_key.trim().is_empty() {
        a.push("-i".into());
        a.push(cfg.ssh_key.trim().to_string());
    }
    let host = if cfg.ssh_host.trim().is_empty() {
        ip.trim()
    } else {
        cfg.ssh_host.trim()
    };
    a.push(if cfg.ssh_user.trim().is_empty() {
        host.to_string()
    } else {
        format!("{}@{}", cfg.ssh_user.trim(), host)
    });
    a.push(remote.to_string());
    a
}

/// Single-quote a value for a POSIX shell.
pub fn shell_quote(s: &str) -> String {
    if !s.is_empty()
        && s.chars()
            .all(|c| c.is_ascii_alphanumeric() || "/._-~".contains(c))
    {
        return s.to_string();
    }
    format!("'{}'", s.replace('\'', "'\\''"))
}

fn describe(cmd: &Command) -> String {
    let mut parts = vec![cmd.get_program().to_string_lossy().to_string()];
    parts.extend(cmd.get_args().map(|a| {
        let s = a.to_string_lossy().to_string();
        if s.contains(' ') {
            format!("\"{s}\"")
        } else {
            s
        }
    }));
    parts.join(" ")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ssh_arguments() {
        let cfg = DeviceLaunch {
            mode: LaunchMode::Ssh,
            ssh_user: "pi".into(),
            ssh_port: 2222,
            ssh_key: "~/.ssh/id_ed25519".into(),
            ..Default::default()
        };
        let a = ssh_args(
            "10.0.0.3",
            &cfg,
            "cd /x && ./NerlnetRun.sh --run-mode release",
            true,
        );
        assert_eq!(a[0], "-tt");
        assert!(a.windows(2).any(|w| w == ["-p", "2222"]));
        assert!(a.windows(2).any(|w| w == ["-i", "~/.ssh/id_ed25519"]));
        assert_eq!(a[a.len() - 2], "pi@10.0.0.3");
        assert_eq!(
            a.last().unwrap(),
            "cd /x && ./NerlnetRun.sh --run-mode release"
        );
        let plain = ssh_args(
            "10.0.0.3",
            &DeviceLaunch {
                ssh_host: "edge-1".into(),
                ..Default::default()
            },
            "true",
            false,
        );
        assert!(!plain.contains(&"-tt".to_string()) && !plain.contains(&"-p".to_string()));
        assert_eq!(plain[plain.len() - 2], "edge-1");
    }

    #[test]
    fn remote_commands() {
        let auto = DeviceLaunch::default();
        assert_eq!(
            remote_run(&auto, "--run-mode release"),
            "command -v nerlnet >/dev/null && exec nerlnet run --run-mode release || exec \"$HOME/.local/bin/nerlnet\" run --run-mode release"
        );
        let checkout = DeviceLaunch {
            remote_path: "/home/pi/my nerlnet".into(),
            ..Default::default()
        };
        assert_eq!(
            remote_run(&checkout, "--run-mode stop"),
            "cd '/home/pi/my nerlnet' && ./NerlnetRun.sh --run-mode stop"
        );
    }

    #[test]
    fn device_ip_argument() {
        let local = DeviceLaunch {
            mode: LaunchMode::Local,
            ..Default::default()
        };
        assert_eq!(
            launch_args(&local, "127.0.0.1"),
            "--run-mode release --device-ip 127.0.0.1"
        );
        assert_eq!(launch_args(&local, "192.168.1.4"), "--run-mode release");
        let ssh = DeviceLaunch {
            mode: LaunchMode::Ssh,
            ..Default::default()
        };
        assert_eq!(launch_args(&ssh, "127.0.0.1"), "--run-mode release");
        let explicit = DeviceLaunch {
            mode: LaunchMode::Ssh,
            device_ip: "10.0.0.9".into(),
            ..Default::default()
        };
        assert_eq!(
            launch_args(&explicit, "10.0.0.3"),
            "--run-mode release --device-ip 10.0.0.9"
        );
        let given = DeviceLaunch {
            mode: LaunchMode::Local,
            run_args: "--run-mode release --device-ip 10.1.1.1".into(),
            ..Default::default()
        };
        assert_eq!(
            launch_args(&given, "127.0.0.1"),
            "--run-mode release --device-ip 10.1.1.1"
        );
    }

    #[test]
    fn quoting() {
        assert_eq!(shell_quote("/opt/nerlnet/NErlNet"), "/opt/nerlnet/NErlNet");
        assert_eq!(shell_quote("/my path/it's"), "'/my path/it'\\''s'");
    }

    #[test]
    fn sync_marks_local_devices_and_skips_api_server_port() {
        let set = crate::config::tests::example_set();
        let mut dc = set.dc.unwrap().value;
        dc.devices[0].ipv4 = "127.0.0.1".into();
        let mut m = ClusterManager::new(Arc::new(|| {}));
        m.sync_from_dc(&dc, &["127.0.0.1".to_string()]);
        assert_eq!(m.devices.len(), 1);
        let d = &m.devices[0];
        assert!(d.is_local);
        assert!(d.entity_ports.iter().all(|(e, _)| e != "apiServer"));
        assert!(d
            .entity_ports
            .iter()
            .any(|(e, p)| e == "mainServer" && *p == 8081));
    }
}
