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
            repo.display().to_string(),
            "",
        ));
    } else {
        out.push(Check::new(
            "Nerlnet",
            "NErlNet checkout",
            Fail,
            format!("{} is not a NErlNet checkout", repo.display()),
            "Set the repository path in Settings",
        ));
    }
    out.push(install_check());

    // --- Erlang toolchain -------------------------------------------------
    match run_capture(
        "erl",
        &[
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
                build.display()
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
            Some(p) => out.push(Check::new("Build", title, Ok, p.display().to_string(), "")),
            None => out.push(Check::new(
                "Build",
                title,
                Fail,
                format!("{name} not built"),
                "./NerlnetBuild.sh --infra torch     # or onnx | all",
            )),
        }
    }
    if let Some(release_bin) = release_binary(repo) {
        out.push(Check::new(
            "Build",
            "Erlang release",
            Ok,
            release_bin.display().to_string(),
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
                    py.display(),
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
                        py.display(),
                        repo.display()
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
                    suggestion.map(|s| format!("echo '{s}' >> {}", subnets.display())).unwrap_or_default(),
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
            format!("{} missing", subnets.display()),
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
        Some(p) => Check::new("Network", "ssh client", Ok, p.display().to_string(), ""),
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
        Check::new(
            "Tools",
            "NerlDesigner",
            Ok,
            designer.display().to_string(),
            "",
        )
    } else {
        Check::new(
            "Tools",
            "NerlDesigner",
            Info,
            "not built – deep editing of configs",
            format!(
                "cd {}/src_rs && cargo build --release -p nerl_designer",
                repo.display()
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
