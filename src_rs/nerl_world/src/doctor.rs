//! Environment doctor: checks everything a Nerlnet run needs on this machine
//! and suggests the command that fixes each problem.

use crate::paths::{self, NERLNET_INIT_PORT};
use crate::proc::run_capture;
use std::path::{Path, PathBuf};
use std::time::Duration;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum CheckStatus {
    Ok,
    Info,
    Warn,
    Fail,
}

/// One doctor finding.
#[derive(Clone, Debug, PartialEq)]
pub struct Check {
    pub category: &'static str,
    pub title: String,
    pub status: CheckStatus,
    pub detail: String,
    /// Shell command that fixes the problem (empty when nothing to do).
    pub fix: String,
}

impl Check {
    fn new(
        category: &'static str,
        title: &str,
        status: CheckStatus,
        detail: impl Into<String>,
        fix: impl Into<String>,
    ) -> Check {
        Check {
            category,
            title: title.into(),
            status,
            detail: detail.into(),
            fix: fix.into(),
        }
    }
}

/// Inputs of a doctor run.
#[derive(Clone, Debug)]
pub struct DoctorInput {
    pub repo: PathBuf,
    pub python: PathBuf,
    pub local_ips: Vec<String>,
    /// The main server connection is SSH: check the host too (local Erlang,
    /// build and Python checks become informational).
    pub remote: Option<RemoteDoctor>,
}

/// What the "Remote controller" checks need.
#[derive(Clone, Debug)]
pub struct RemoteDoctor {
    /// The resolved target, or why the settings cannot be used.
    pub target: Result<crate::remote::ssh::SshTarget, String>,
    pub settings: crate::remote::ControllerSettings,
    /// The API endpoint of the DC (device IP, port): must be an address of the host and bindable there.
    pub api: Option<(String, String)>,
    /// Nerlnet version of this computer's checkout.
    pub local_version: String,
}

/// Facts the remote checks learned (the run checks use the host's addresses).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct RemoteFacts {
    pub label: String,
    pub hostname: String,
    pub ips: Vec<String>,
    pub nerlnet_version: String,
    pub rtt_ms: Option<u128>,
    /// The bridge started and answered.
    pub ok: bool,
}

fn version_of(program: &str, args: &[&str]) -> Option<String> {
    let (code, out, err) = run_capture(program, args, None, Duration::from_secs(15))?;
    (code == 0).then(|| {
        let text = if out.trim().is_empty() { err } else { out };
        text.lines().next().unwrap_or("").trim().to_string()
    })
}

/// Locations of the Erlang release binary under `<repo>/build/rebar`, in
/// order of preference.
pub fn release_candidates(repo: &Path) -> [PathBuf; 2] {
    let rebar = repo.join("build").join("rebar");
    [
        rebar.join("nerlnetApp/bin/nerlnetApp"),
        rebar.join("default/rel/nerlnetApp/bin/nerlnetApp"),
    ]
}

/// The first existing release binary.
pub fn release_binary(repo: &Path) -> Option<PathBuf> {
    release_candidates(repo).into_iter().find(|p| p.is_file())
}

// Fix hints. Nerlnet installs per user and never needs sudo; system packages
// (Erlang, compilers, ssh…) are the user's to install, and the installer prints
// the exact package-manager command for this machine.

/// Missing or too old Erlang/OTP: a system package.
const FIX_ERLANG: &str = if cfg!(target_os = "macos") {
    "./NerlnetInstall.sh --system-deps print   # prints the exact package command (Homebrew: brew install erlang)"
} else {
    "./NerlnetInstall.sh --system-deps print   # prints the exact package command; no root: ./NerlnetInstall.sh --erlang-from-source"
};
/// Missing rebar3: the per-user installer bootstraps it into `<prefix>/bin`.
const FIX_REBAR3: &str = "./NerlnetInstall.sh   # or: nerlnet install – installs rebar3 for your user (<prefix>/bin), no sudo";
/// No worker backend library: install (downloads the backend, then builds Nerlnet).
const FIX_BACKENDS: &str =
    "./NerlnetInstall.sh --infra torch   # or: --infra onnx | all – downloads the backend and builds Nerlnet";
/// No ssh client: a system package Nerlnet does not install, so this one
/// really is a root command the user runs themselves (macOS always has ssh).
const FIX_SSH: &str = "sudo apt-get install -y openssh-client   # Fedora: sudo dnf install -y openssh-clients (a system package; Nerlnet itself needs no sudo)";

/// The per-user install (`~/.nerlnet/install.conf`, no sudo needed).
fn install_check() -> Check {
    use nerl_model::install;
    let conf_path = install::install_conf_path();
    match install::read_install_conf() {
        Some(conf) => {
            let mut detail = vec![format!("prefix {}", paths::display(&install::prefix()))];
            if let Some(v) = conf.version() {
                detail.insert(0, format!("Nerlnet {v}"));
            }
            if let Some(m) = conf.mode() {
                detail.push(format!("{m} install"));
            }
            if let Some(i) = conf.infra() {
                detail.push(format!("backends {i}"));
            }
            Check::new(
                "Nerlnet",
                "Install",
                CheckStatus::Ok,
                detail.join(" · "),
                "",
            )
        }
        None => Check::new(
            "Nerlnet",
            "Install",
            CheckStatus::Info,
            format!(
                "no install record ({}) – running from this checkout",
                conf_path
                    .as_deref()
                    .map(paths::display)
                    .unwrap_or_else(|| "~/.nerlnet/install.conf".into())
            ),
            "./NerlnetInstall.sh     # per-user install, no sudo",
        ),
    }
}

/// Run every check (blocking: spawns erl, rebar3, python…). Call from a thread.
/// Every check plus, in remote mode, the remote controller checks and their facts.
pub fn run_with_remote(input: &DoctorInput) -> (Vec<Check>, Option<RemoteFacts>) {
    let mut checks = run_all(input);
    let Some(remote) = &input.remote else {
        return (checks, None);
    };
    // this computer runs no Nerlnet entity and no ApiServer in remote mode
    for c in checks.iter_mut() {
        if matches!(c.category, "Erlang" | "Build" | "Python") || c.title == "subnets.nerlconfig" {
            if c.status >= CheckStatus::Warn {
                c.detail = format!(
                    "{} (not needed on this computer: the main server runs on the SSH host)",
                    c.detail
                );
                c.fix.clear();
            }
            if c.status != CheckStatus::Ok {
                c.status = CheckStatus::Info;
            }
        }
    }
    let (remote_checks, facts) = remote_checks(remote);
    checks.splice(0..0, remote_checks);
    (checks, facts)
}

const REMOTE: &str = "Remote controller";

/// The "Remote controller" category: ssh client, settings, TCP, login,
/// `nerlnet bridge probe` on the host, and a bridge start (ready, hello, ping).
pub fn remote_checks(input: &RemoteDoctor) -> (Vec<Check>, Option<RemoteFacts>) {
    use CheckStatus::*;
    let mut out = Vec::new();
    let target = match &input.target {
        std::result::Result::Ok(t) => t.clone(),
        Err(e) => {
            out.push(Check::new(
                REMOTE,
                "Settings",
                Fail,
                e.clone(),
                "Set the main server connection (Doctor › Main server connection)",
            ));
            return (out, None);
        }
    };
    let program = target.program.to_string_lossy().to_string();
    match paths::which(&program)
        .or_else(|| target.program.is_file().then(|| target.program.clone()))
    {
        Some(p) => out.push(Check::new(REMOTE, "ssh client", Ok, paths::display(&p), "")),
        None => {
            out.push(Check::new(
                REMOTE,
                "ssh client",
                Fail,
                "ssh not found on this computer",
                FIX_SSH,
            ));
            return (out, None);
        }
    }
    match input.settings.validate(&target) {
        std::result::Result::Ok(w) if w.is_empty() => {
            out.push(Check::new(REMOTE, "Settings", Ok, target.label(), ""))
        }
        std::result::Result::Ok(w) => {
            out.push(Check::new(REMOTE, "Settings", Warn, w.join("; "), ""))
        }
        Err(e) => {
            out.push(Check::new(
                REMOTE,
                "Settings",
                Fail,
                e,
                "Fix the main server connection (Doctor › Main server connection)",
            ));
            return (out, None);
        }
    }
    let mut facts = RemoteFacts {
        label: target.label(),
        ..Default::default()
    };
    if target.jump.trim().is_empty() {
        let open =
            crate::cluster::reach::tcp_open(&target.host, target.port, Duration::from_secs(3));
        out.push(Check::new(
            REMOTE,
            "SSH port",
            if open { Ok } else { Fail },
            if open {
                format!("{}:{} answers", target.host, target.port)
            } else {
                format!("{}:{} does not answer", target.host, target.port)
            },
            if open {
                ""
            } else {
                "Check the host address and that its SSH server runs (or set a jump host)"
            },
        ));
        if !open {
            return (out, Some(facts));
        }
    }
    let timeout = Duration::from_secs(u64::from(target.connect_timeout_s) + 20);
    let ssh = |remote: &str| {
        let args = target.controller_args(remote);
        let refs: Vec<&str> = args.iter().map(String::as_str).collect();
        run_capture(&program, &refs, None, timeout)
    };
    match ssh("true") {
        Some((0, _, _)) => out.push(Check::new(
            REMOTE,
            "Login",
            Ok,
            format!("{} (key, no password)", target.destination()),
            "",
        )),
        Some((code, _, err)) => {
            let e = crate::remote::ssh_errors::error_for(Some(code), &err, &target);
            out.push(Check::new(REMOTE, "Login", Fail, e.message, e.hint));
            return (out, Some(facts));
        }
        None => {
            out.push(Check::new(
                REMOTE,
                "Login",
                Fail,
                format!("cannot run {program}"),
                FIX_SSH,
            ));
            return (out, Some(facts));
        }
    }
    let nerlnet = input.settings.remote_nerlnet();
    let mut probe_args = vec!["probe".to_string(), "--json".to_string()];
    if let Some((ip, port)) = &input.api {
        if !ip.is_empty() && port.parse::<u16>().is_ok() {
            probe_args.push("--bind".into());
            probe_args.push(format!("{ip}:{port}"));
        }
    }
    let refs: Vec<&str> = probe_args.iter().map(String::as_str).collect();
    let report: serde_json::Value = match ssh(&nerlnet.remote_command(&refs)) {
        Some((0, out_text, _)) => match out_text
            .lines()
            .rev()
            .find_map(|l| serde_json::from_str::<serde_json::Value>(l.trim()).ok())
        {
            Some(v) => v,
            None => {
                out.push(Check::new(
                    REMOTE,
                    "Remote Nerlnet",
                    Fail,
                    "`nerlnet bridge probe` printed no report",
                    "Run `nerlnet upgrade` on the host",
                ));
                return (out, Some(facts));
            }
        },
        Some((code, _, err)) => {
            let e = crate::remote::ssh_errors::error_for(Some(code), &err, &target);
            out.push(Check::new(
                REMOTE,
                "Remote Nerlnet",
                Fail,
                e.message,
                e.hint,
            ));
            return (out, Some(facts));
        }
        None => return (out, Some(facts)),
    };
    let s = |k: &str| report[k].as_str().unwrap_or("").to_string();
    facts.hostname = s("hostname");
    facts.nerlnet_version = s("nerlnet_version");
    facts.ips = report["ips"]
        .as_array()
        .map(|a| {
            a.iter()
                .filter_map(|x| x.as_str().map(String::from))
                .collect()
        })
        .unwrap_or_default();
    let protocol = report["protocol"].as_u64().unwrap_or(0) as u32;
    if protocol < crate::bridge::protocol::REMOTE_PROTOCOL_MIN {
        out.push(Check::new(
            REMOTE,
            "Remote Nerlnet",
            Fail,
            format!("bridge protocol {protocol} on {}", facts.hostname),
            "nerlnet upgrade     # on the host",
        ));
        return (out, Some(facts));
    }
    let (status, detail) = version_match(&input.local_version, &facts.nerlnet_version);
    out.push(Check::new(
        REMOTE,
        "Remote Nerlnet",
        status,
        format!(
            "{} on {} ({} {}) – {detail}",
            facts.nerlnet_version,
            facts.hostname,
            s("os"),
            s("arch")
        ),
        if status == Ok {
            ""
        } else {
            "nerlnet upgrade     # on the older side"
        },
    ));
    let env = &report["env"];
    let missing: Vec<String> = env["missing"]
        .as_array()
        .map(|a| {
            a.iter()
                .filter_map(|x| x.as_str().map(String::from))
                .collect()
        })
        .unwrap_or_default();
    out.push(if missing.is_empty() {
        Check::new(
            REMOTE,
            "Remote Python",
            Ok,
            format!("{} (Python {})", s("python"), s("python_version")),
            "",
        )
    } else {
        Check::new(
            REMOTE,
            "Remote Python",
            Fail,
            format!("{}: missing {}", s("python"), missing.join(", ")),
            "nerlnet jupyter --env-only     # on the host: creates the Nerlnet venv",
        )
    });
    let writable = report["workroot_writable"].as_bool().unwrap_or(false);
    let free = report["disk_free_bytes"].as_u64().unwrap_or(0);
    out.push(Check::new(
        REMOTE,
        "Remote work directory",
        if !writable {
            Fail
        } else if free < (1 << 30) {
            Warn
        } else {
            Ok
        },
        if writable {
            format!("{} ({:.1} GB free)", s("workroot"), free as f64 / 1e9)
        } else {
            format!("{} is not writable: {}", s("workroot"), s("workroot_error"))
        },
        if writable {
            ""
        } else {
            "Set NERLNET_RUNTIME_DIR on the host to a directory you own"
        },
    ));
    if let Some((ip, port)) = &input.api {
        let ip = ip.trim();
        if ip == "127.0.0.1" || facts.ips.iter().any(|x| x == ip) {
            out.push(Check::new(
                REMOTE,
                "Main server address",
                Ok,
                format!("{ip} is an address of {}", facts.hostname),
                "",
            ));
        } else {
            out.push(Check::new(
                REMOTE,
                "Main server address",
                Fail,
                format!(
                    "the API endpoint's device IP {ip} is not an address of {} ({})",
                    facts.hostname,
                    facts.ips.join(", ")
                ),
                "Set the main server device's IPv4 to the host's address (Setup › Devices)",
            ));
        }
        if let Some(b) = report["binds"].as_array().and_then(|a| a.first()) {
            let ok = b["ok"].as_bool().unwrap_or(false);
            out.push(Check::new(
                REMOTE,
                "API receiver port",
                if ok { Ok } else { Warn },
                if ok {
                    format!("{ip}:{port} can be bound on the host")
                } else {
                    format!("{ip}:{port} cannot be bound on the host: {}", b["error"].as_str().unwrap_or(""))
                },
                if ok { "" } else { "Stop the other ApiServer on the host (a notebook kernel?) or change the apiServer port" },
            ));
        }
    }
    if let Some(false) = report["linger"]["linger"].as_bool() {
        out.push(Check::new(
            REMOTE,
            "Session linger",
            Info,
            "processes end with the SSH login on this host (attached runs need nothing more)",
            "",
        ));
    }
    // the bridge itself: ready, hello, ping
    let spec = crate::bridge::BridgeSpec {
        python: PathBuf::new(),
        repo: PathBuf::new(),
        remote: Some(crate::remote::RemoteSpec {
            target: target.clone(),
            nerlnet: nerlnet.clone(),
            settings: input.settings.ssh.clone(),
            repo: PathBuf::new(),
        }),
        remote_args: Vec::new(),
    };
    match bridge_round_trip(&spec) {
        std::result::Result::Ok(rtt) => {
            facts.rtt_ms = Some(rtt.as_millis());
            facts.ok = true;
            out.push(Check::new(
                REMOTE,
                "Bridge",
                Ok,
                format!("starts and answers ({} ms round trip)", rtt.as_millis()),
                "",
            ));
        }
        Err(e) => out.push(Check::new(
            REMOTE,
            "Bridge",
            Fail,
            e,
            "Run `nerlnet bridge probe --json` on the host to see the error",
        )),
    }
    (out, Some(facts))
}

/// Equal versions Ok; a different patch Warn; a different minor or major Fail.
pub fn version_match(local: &str, remote: &str) -> (CheckStatus, String) {
    use crate::bridge::protocol::parse_version;
    match (parse_version(local), parse_version(remote)) {
        (Some(a), Some(b)) if a == b => (CheckStatus::Ok, "same as this computer".into()),
        (Some(a), Some(b)) if (a.0, a.1) == (b.0, b.1) => {
            (CheckStatus::Warn, format!("this computer has {local}"))
        }
        (Some(_), Some(_)) => (
            CheckStatus::Fail,
            format!("this computer has {local}: use the same minor version on both"),
        ),
        _ => (CheckStatus::Warn, format!("cannot compare with {local}")),
    }
}

/// Start the bridge over SSH, wait for `ready`, then time `hello` and `ping`.
fn bridge_round_trip(spec: &crate::bridge::BridgeSpec) -> std::result::Result<Duration, String> {
    use crate::bridge::{BridgeClient, BridgeEvent, BridgeMsg};
    let mut client = BridgeClient::spawn(spec, std::sync::Arc::new(|| {}))?;
    let deadline = std::time::Instant::now() + Duration::from_secs(45);
    let mut stderr = Vec::new();
    let result = loop {
        if std::time::Instant::now() > deadline {
            break Err("the bridge did not start within 45 s".to_string());
        }
        let mut ready = None;
        let mut exited = None;
        for m in client.poll() {
            match m {
                BridgeMsg::Event(ev, _) => {
                    if let BridgeEvent::Ready {
                        protocol,
                        capabilities,
                        ..
                    } = *ev
                    {
                        ready = Some((protocol, capabilities));
                    }
                }
                BridgeMsg::Stderr(l) => stderr.push(l),
                BridgeMsg::Exited(c) => exited = Some(c),
                BridgeMsg::BadLine { .. } => {}
            }
        }
        if let Some((protocol, caps)) = ready {
            if let Some(p) = crate::bridge::protocol::remote_support_problem(protocol, &caps) {
                break Err(p);
            }
            let req = client.requester();
            if let Err(e) = req.request("hello", serde_json::json!({"client": "nerlworld-doctor", "protocol": crate::bridge::protocol::PROTOCOL_VERSION}), Duration::from_secs(30)) {
                break Err(format!("hello failed: {}", e.message));
            }
            let t1 = std::time::Instant::now();
            break match req.request("ping", serde_json::Value::Null, Duration::from_secs(30)) {
                std::result::Result::Ok(_) => std::result::Result::Ok(t1.elapsed()),
                Err(e) => Err(format!("ping failed: {}", e.message)),
            };
        }
        if let Some(code) = exited {
            let tail = stderr
                .iter()
                .rev()
                .take(3)
                .rev()
                .cloned()
                .collect::<Vec<_>>()
                .join(" | ");
            break Err(format!("the bridge exited (code {code:?}) {tail}"));
        }
        std::thread::sleep(Duration::from_millis(30));
    };
    client.shutdown(Duration::from_secs(2));
    result
}

pub fn run_all(input: &DoctorInput) -> Vec<Check> {
    use CheckStatus::*;
    let repo = &input.repo;
    let mut out = Vec::new();

    // --- Checkout --------------------------------------------------------
    if paths::is_repo_root(repo) {
        out.push(Check::new(
            "Nerlnet",
            "NErlNet checkout",
            Ok,
            paths::display(repo),
            "",
        ));
    } else {
        out.push(Check::new(
            "Nerlnet",
            "NErlNet checkout",
            Fail,
            format!("{} is not a NErlNet checkout", paths::display(repo)),
            "Set the repository path in Settings",
        ));
    }
    out.push(install_check());

    // --- Erlang toolchain -------------------------------------------------
    // env ERL_CRASH_DUMP_SECONDS=0: a probe killed at the timeout (or whose pipe closed) must not
    // leave an erl_crash.dump in the current directory
    match run_capture(
        "env",
        &[
            "ERL_CRASH_DUMP_SECONDS=0",
            "erl",
            "-noshell",
            "-eval",
            "io:format(\"~s\", [erlang:system_info(otp_release)]), halt().",
        ],
        None,
        Duration::from_secs(20),
    ) {
        Some((0, otp, _)) => {
            let n: u32 = otp.trim().parse().unwrap_or(0);
            let st = if n >= 25 { Ok } else { Fail };
            out.push(Check::new(
                "Erlang",
                "Erlang/OTP",
                st,
                format!("OTP {} (Nerlnet needs 25+)", otp.trim()),
                if n >= 25 { "" } else { FIX_ERLANG },
            ));
        }
        _ => out.push(Check::new(
            "Erlang",
            "Erlang/OTP",
            Fail,
            "erl not found in PATH",
            FIX_ERLANG,
        )),
    }
    match version_of("rebar3", &["version"]) {
        Some(v) => out.push(Check::new("Erlang", "rebar3", Ok, v, "")),
        None => out.push(Check::new(
            "Erlang",
            "rebar3",
            Fail,
            "rebar3 not found in PATH",
            FIX_REBAR3,
        )),
    }

    // --- Native libraries -------------------------------------------------
    let build = repo.join("build").join("release");
    let lib = |name: &str| {
        ["so", "dylib"]
            .iter()
            .map(|ext| build.join(format!("{name}.{ext}")))
            .find(|p| p.is_file())
    };
    let torch = lib("libnerlnet_torch");
    let onnx = lib("libnerlnet_onnx");
    match (&torch, &onnx) {
        (None, None) => out.push(Check::new(
            "Build",
            "Worker backends",
            Fail,
            format!(
                "neither libnerlnet_torch nor libnerlnet_onnx in {}",
                paths::display(&build)
            ),
            FIX_BACKENDS,
        )),
        _ => {
            let mut names = Vec::new();
            if torch.is_some() {
                names.push("libtorch");
            }
            if onnx.is_some() {
                names.push("ONNX Runtime");
            }
            out.push(Check::new(
                "Build",
                "Worker backends",
                Ok,
                names.join(" + "),
                "",
            ));
        }
    }
    for (name, title) in [
        ("libsource_nif", "Source NIF"),
        ("libnerltensor_nif", "NerlTensor NIF"),
    ] {
        match lib(name) {
            Some(p) => out.push(Check::new("Build", title, Ok, paths::display(&p), "")),
            None => out.push(Check::new(
                "Build",
                title,
                Fail,
                format!("{name} not built"),
                "nerlnet build --infra torch     # or onnx | all",
            )),
        }
    }
    if let Some(release_bin) = release_binary(repo) {
        out.push(Check::new(
            "Build",
            "Erlang release",
            Ok,
            paths::display(&release_bin),
            "",
        ));
    } else {
        out.push(Check::new(
            "Build",
            "Erlang release",
            Info,
            "not built yet – the first NerlnetRun.sh builds it (takes a while)",
            "",
        ));
    }

    // --- Python -----------------------------------------------------------
    let py = &input.python;
    match crate::bridge::client::environment_report(py, repo) {
        std::result::Result::Ok(report) => {
            let version = report["python_version"].as_str().unwrap_or("?").to_string();
            let in_venv = report["in_venv"].as_bool().unwrap_or(false);
            out.push(Check::new(
                "Python",
                "Interpreter",
                if in_venv { Ok } else { Warn },
                format!(
                    "{} (Python {version}{})",
                    paths::display(py),
                    if in_venv {
                        ", virtualenv"
                    } else {
                        ", not a virtualenv"
                    }
                ),
                if in_venv {
                    String::new()
                } else {
                    "./NerlnetJupyterLaunch.sh --env-only   # creates the Nerlnet venv".into()
                },
            ));
            let missing: Vec<String> = report["missing"]
                .as_array()
                .map(|a| {
                    a.iter()
                        .filter_map(|x| x.as_str().map(String::from))
                        .collect()
                })
                .unwrap_or_default();
            if missing.is_empty() {
                out.push(Check::new(
                    "Python",
                    "ApiServer requirements",
                    Ok,
                    "all packages importable",
                    "",
                ));
            } else {
                out.push(Check::new(
                    "Python",
                    "ApiServer requirements",
                    Fail,
                    format!("missing: {}", missing.join(", ")),
                    format!(
                        "{} -m pip install -r {}/src_py/requirements.txt",
                        paths::display(py),
                        paths::display(repo)
                    ),
                ));
            }
            let torch_ok = report["optional_packages"]["torch"]
                .as_bool()
                .unwrap_or(false);
            out.push(Check::new(
                "Python",
                "PyTorch (optional)",
                if torch_ok { Ok } else { Info },
                if torch_ok {
                    "installed (needed only to generate TorchScript models)"
                } else {
                    "not installed (needed only to generate TorchScript models)"
                },
                "",
            ));
        }
        Err(e) => out.push(Check::new(
            "Python",
            "Interpreter",
            Fail,
            e,
            "Pick an interpreter in Settings, or run ./NerlnetJupyterLaunch.sh --env-only",
        )),
    }

    // --- Network -----------------------------------------------------------
    let subnets = repo.join("config/subnets.nerlconfig");
    match std::fs::read_to_string(&subnets) {
        std::result::Result::Ok(text) => {
            let prefixes: Vec<&str> = text
                .lines()
                .map(str::trim)
                .filter(|l| !l.is_empty() && !l.starts_with('#'))
                .collect();
            let matching: Vec<&String> = input
                .local_ips
                .iter()
                .filter(|ip| prefixes.iter().any(|p| ip.starts_with(p)))
                .collect();
            if matching.is_empty() {
                let suggestion = input
                    .local_ips
                    .iter()
                    .find(|ip| *ip != "127.0.0.1")
                    .map(|ip| {
                        let parts: Vec<&str> = ip.split('.').collect();
                        format!(
                            "{}.{}.",
                            parts.first().unwrap_or(&""),
                            parts.get(1).unwrap_or(&"")
                        )
                    });
                out.push(Check::new(
                    "Network",
                    "subnets.nerlconfig",
                    Fail,
                    format!("none of this host's IPs ({}) match {:?} – Nerlnet cannot tell which device it is", input.local_ips.join(", "), prefixes),
                    suggestion.map(|s| format!("echo '{s}' >> {}", paths::display(&subnets))).unwrap_or_default(),
                ));
            } else {
                out.push(Check::new(
                    "Network",
                    "subnets.nerlconfig",
                    Ok,
                    format!(
                        "this host is {}",
                        matching
                            .iter()
                            .map(|s| s.as_str())
                            .collect::<Vec<_>>()
                            .join(", ")
                    ),
                    "",
                ));
            }
        }
        Err(_) => out.push(Check::new(
            "Network",
            "subnets.nerlconfig",
            Fail,
            format!("{} missing", paths::display(&subnets)),
            "git checkout config/subnets.nerlconfig",
        )),
    }
    let init_busy =
        crate::cluster::reach::tcp_open("127.0.0.1", NERLNET_INIT_PORT, Duration::from_millis(300));
    out.push(Check::new(
        "Network",
        "Init port 8484",
        Info,
        if init_busy {
            "in use – a Nerlnet instance is already running on this machine"
        } else {
            "free"
        },
        "",
    ));
    out.push(match paths::which("ssh") {
        Some(p) => Check::new("Network", "ssh client", Ok, paths::display(&p), ""),
        None => Check::new(
            "Network",
            "ssh client",
            Info,
            "not found – remote launch over SSH is unavailable",
            FIX_SSH,
        ),
    });
    out.push(match paths::which("ping") {
        Some(_) => Check::new("Network", "ping", Ok, "available", ""),
        None => Check::new(
            "Network",
            "ping",
            Info,
            "not found – reachability uses TCP only",
            "",
        ),
    });

    // --- Companion tools ---------------------------------------------------
    let designer = paths::nerldesigner_binary(repo);
    out.push(if designer.is_file() {
        Check::new("Tools", "NerlDesigner", Ok, paths::display(&designer), "")
    } else {
        Check::new(
            "Tools",
            "NerlDesigner",
            Info,
            "not built – deep editing of configs",
            format!(
                "cd {}/src_rs && cargo build --release -p nerl_designer",
                paths::display(repo)
            ),
        )
    });
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn release_binary_accepts_both_layouts() {
        let tmp = tempfile::tempdir().unwrap();
        let repo = tmp.path();
        assert_eq!(release_binary(repo), None);
        let [first, second] = release_candidates(repo);
        let touch = |p: &Path| {
            std::fs::create_dir_all(p.parent().unwrap()).unwrap();
            std::fs::write(p, "").unwrap();
        };
        touch(&second);
        assert_eq!(release_binary(repo), Some(second.clone()));
        touch(&first);
        assert_eq!(release_binary(repo), Some(first));
    }

    /// Nerlnet installs per user: no fix hint may tell the user to use sudo.
    #[test]
    fn fix_hints_never_ask_for_sudo() {
        // the command part of a hint (its comment may say "no sudo")
        let runs_sudo = |hint: &str| hint.split('#').next().unwrap_or("").contains("sudo");
        for hint in [FIX_ERLANG, FIX_REBAR3, FIX_BACKENDS] {
            assert!(!runs_sudo(hint), "{hint}");
            assert!(hint.starts_with("./NerlnetInstall.sh"), "{hint}");
        }
        let repo = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        let checks = run_all(&DoctorInput {
            repo,
            python: PathBuf::from("/definitely/not/python3"),
            local_ips: vec!["127.0.0.1".into()],
            remote: None,
        });
        // only the ssh client (a system package outside Nerlnet) may need root
        for c in checks.iter().filter(|c| c.title != "ssh client") {
            assert!(!runs_sudo(&c.fix), "{c:?}");
        }
    }

    #[test]
    fn doctor_runs_against_the_repo() {
        let repo = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        let python = paths::which("python3").unwrap_or_else(|| PathBuf::from("python3"));
        let checks = run_all(&DoctorInput {
            repo,
            python,
            local_ips: vec!["127.0.0.1".into()],
            remote: None,
        });
        assert!(checks
            .iter()
            .any(|c| c.title == "NErlNet checkout" && c.status == CheckStatus::Ok));
        assert!(checks.iter().any(|c| c.category == "Python"));
        // Every failure must come with a fix or an explanation.
        for c in checks.iter().filter(|c| c.status == CheckStatus::Fail) {
            assert!(!c.detail.is_empty(), "{c:?}");
        }
    }
}
