//! End-to-end tests of the remote controller without an SSH server: a fake
//! `ssh` drops its options and the destination and runs the remote command in
//! `sh` like a login shell would, with a private HOME and runtime directory
//! (the "host"). `nerlnet` on that PATH is this checkout's `bin/nerlnet`, so
//! `nerlnet bridge` goes through scripts/nerlnet_bridge.sh as on a real host.

use crate::bridge::BridgeSpec;
use crate::buildinfo::BuildInfo;
use crate::config::tests::example_set;
use crate::remote::ssh::{RemoteNerlnet, SshTarget};
use crate::remote::{RemoteSpec, SshSettings};
use crate::run::prepare::{prepare, PrepareInput, PreparedRun};
use crate::run::sweep::Variant;
use crate::run::{Outcome, RunController, RunNotice, RunState};
use crate::workspace::RunOptions;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};

struct FakeHost {
    _tmp: tempfile::TempDir,
    root: PathBuf,
    runtime: PathBuf,
    repo: PathBuf,
    python: PathBuf,
}

fn write_exec(path: &Path, text: &str) {
    std::fs::write(path, text).unwrap();
    std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755)).unwrap();
}

impl FakeHost {
    fn new() -> Option<FakeHost> {
        let repo = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .ok()?;
        let python = crate::paths::which("python3")?;
        let tmp = tempfile::tempdir().ok()?;
        let root = tmp.path().canonicalize().ok()?;
        let runtime = root.join("host-runtime");
        std::fs::create_dir_all(root.join("home")).ok()?;
        std::fs::create_dir_all(root.join("bin")).ok()?;
        write_exec(
            &root.join("bin/nerlnet"),
            &format!("#!/bin/sh\nexec '{}/bin/nerlnet' \"$@\"\n", repo.display()),
        );
        Some(FakeHost {
            _tmp: tmp,
            root,
            runtime,
            repo,
            python,
        })
    }

    /// A fake ssh; `testing` loads the bridge's fake ApiServer (runs complete without devices),
    /// `fail` makes it fail like ssh with that stderr line and exit 255.
    fn ssh(&self, name: &str, testing: bool, fail: Option<&str>) -> PathBuf {
        let path = self.root.join(name);
        let failure = fail
            .map(|msg| format!("echo '{msg}' >&2\nexit 255\n"))
            .unwrap_or_default();
        let testing_env = if testing {
            "NERLWORLD_BRIDGE_TESTING=1; NERLWORLD_BRIDGE_API_FACTORY=fake_api:make; export NERLWORLD_BRIDGE_TESTING NERLWORLD_BRIDGE_API_FACTORY\n"
        } else {
            "unset NERLWORLD_BRIDGE_TESTING NERLWORLD_BRIDGE_API_FACTORY\n"
        };
        write_exec(
            &path,
            &format!(
                r#"#!/bin/sh
# fake ssh: skip the options, record and drop the destination, run the remote command
{failure}while [ $# -gt 0 ]; do
  case "$1" in
    -o|-p|-i|-J|-S|-F|-l) shift 2 ;;
    --) shift; break ;;
    -*) shift ;;
    *) break ;;
  esac
done
echo "$1" >> '{root}/destinations.log'
shift
HOME='{root}/home'; NERLNET_RUNTIME_DIR='{runtime}'; NERLNET_PYTHON='{python}'
PATH='{root}/bin':"$PATH"
export HOME NERLNET_RUNTIME_DIR NERLNET_PYTHON PATH
unset NERLNET_HOME NERLNET_PATH
{testing_env}cd "$HOME" || exit 1
exec sh -c "$*"
"#,
                root = self.root.display(),
                runtime = self.runtime.display(),
                python = self.python.display(),
            ),
        );
        path
    }

    fn spec(&self, ssh: PathBuf) -> BridgeSpec {
        BridgeSpec {
            python: self.python.clone(),
            repo: self.repo.clone(),
            remote: Some(RemoteSpec {
                target: SshTarget {
                    host: "gpu-box".into(),
                    user: "me".into(),
                    program: ssh,
                    ..Default::default()
                },
                nerlnet: RemoteNerlnet::Auto,
                settings: SshSettings::default(),
                repo: self.repo.clone(),
            }),
        }
    }

    /// A run folder of the torch example, with a model file and a CSV of this test.
    fn prepare(&self, results: &Path) -> PreparedRun {
        let inputs = self.root.join("inputs");
        std::fs::create_dir_all(&inputs).unwrap();
        let csv = inputs.join("synthetic.csv");
        if !csv.is_file() {
            std::fs::write(&csv, "1,2,3,4,5,0\n2,3,4,5,6,1\n".repeat(200)).unwrap();
            std::fs::write(inputs.join("net.pt"), vec![7u8; 300_000]).unwrap();
        }
        let set = example_set();
        let prepared = prepare(&PrepareInput {
            set: &set,
            results_root: results,
            experiment_name: "",
            csv: Some(csv),
            variant: &Variant::default(),
            sweep_id: "",
            python: &self.python,
            build: &BuildInfo::default(),
        })
        .unwrap();
        // point the model at this test's file (the example's .pt is generated by its notebook)
        let dc_path = &prepared.configs[0];
        let mut dc: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(dc_path).unwrap()).unwrap();
        for (_, m) in dc["model_sha"].as_object_mut().unwrap().iter_mut() {
            m["pt_path"] = serde_json::Value::String(inputs.join("net.pt").display().to_string());
        }
        std::fs::write(dc_path, dc.to_string()).unwrap();
        prepared
    }
}

fn options(preflight: bool) -> RunOptions {
    RunOptions {
        preflight,
        end_session_after_run: false,
        ..Default::default()
    }
}

/// Tick until the run finishes; `on_state` may act on intermediate states.
fn drive(c: &mut RunController, mut on_state: impl FnMut(&mut RunController)) -> Option<Outcome> {
    let deadline = Instant::now() + Duration::from_secs(90);
    while Instant::now() < deadline {
        if let Some(RunNotice::Finished { outcome, .. }) = c.tick().into_iter().next() {
            return Some(outcome);
        }
        on_state(c);
        std::thread::sleep(Duration::from_millis(20));
    }
    None
}

fn skip(why: &str) {
    assert!(
        std::env::var_os("CI").is_none(),
        "remote controller e2e tests need {why} in CI"
    );
    eprintln!("SKIPPED remote e2e: {why}");
}

/// (a) upload + attached run + results fetched, (b) a second run uploads nothing,
/// (c) the real ApiServer path fails init on the example's x.x.x.x with a hint,
/// after the device check from the host found the devices unreachable.
#[test]
fn remote_runs_through_a_fake_ssh() {
    let Some(host) = FakeHost::new() else {
        return skip("python3 and the checkout");
    };
    let results = host.root.join("results");
    std::fs::create_dir_all(&results).unwrap();
    let ssh = host.ssh("ssh-testing", true, None);

    // (a) a complete run
    let prepared = host.prepare(&results);
    let dir = prepared.dir.clone();
    let mut c = RunController::default();
    c.start(
        prepared,
        host.spec(ssh.clone()),
        options(false),
        vec![("d1".into(), "x.x.x.x".into())],
        Arc::new(|| {}),
    );
    let mut seen_staging = false;
    let outcome = drive(&mut c, |c| {
        seen_staging |= c.run.as_ref().is_some_and(|r| r.state == RunState::Staging);
    });
    let run = c.run.as_ref().unwrap();
    assert_eq!(
        outcome,
        Some(Outcome::Completed),
        "errors: {:?}\n{}",
        run.errors,
        run.console.to_text()
    );
    assert!(seen_staging);
    let r = run.remote.as_ref().unwrap();
    let upload = r.upload.clone().unwrap();
    assert_eq!(upload.files, 2, "{upload:?}"); // model + dataset
    assert!(upload.bytes_sent >= 300_000);
    assert!(
        r.workdir.starts_with(&host.runtime.display().to_string()),
        "{}",
        r.workdir
    );
    // fetched results, local copies of what was sent, manifest with the controller
    assert!(dir.join("results.json").is_file());
    assert!(std::fs::read_dir(&dir).unwrap().any(|e| e
        .unwrap()
        .file_name()
        .to_string_lossy()
        .starts_with("phase1_")));
    let record = crate::results::history::load_record(&dir).unwrap();
    assert_eq!(record.phases.len(), 2);
    assert!(record.files["dc"].starts_with(&r.workdir));
    assert!(dir.join("remote/bundle.json").is_file());
    let sent_dc: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(dir.join("remote/dc.json")).unwrap())
            .unwrap();
    let pt = sent_dc["model_sha"]
        .as_object()
        .unwrap()
        .values()
        .next()
        .unwrap()["pt_path"]
        .as_str()
        .unwrap()
        .to_string();
    assert!(
        pt.starts_with("inputs/models/") && pt.ends_with("/net.pt"),
        "{pt}"
    );
    let m: crate::results::model::Manifest =
        serde_json::from_str(&std::fs::read_to_string(dir.join("manifest.json")).unwrap()).unwrap();
    assert_eq!(m.status, "completed");
    assert_eq!(m.controller["mode"], "ssh");
    assert_eq!(m.controller["host"], "gpu-box");
    assert_eq!(m.controller["run_id"], r.run_id.as_str());
    assert!(m.partial_results.is_empty(), "{:?}", m.partial_results);
    // the host: cached inputs (private), the work directory with the rewritten configs
    let cache = host.runtime.join("nerlworld/cache/sha256");
    assert!(cache.is_dir());
    let workdir = PathBuf::from(&r.workdir);
    assert!(workdir.join("dc.json").is_file() && workdir.join(&pt).is_file());
    assert_eq!(
        std::fs::metadata(host.runtime.join("nerlworld"))
            .unwrap()
            .permissions()
            .mode()
            & 0o777,
        0o700
    );
    let log = std::fs::read_to_string(host.root.join("destinations.log")).unwrap();
    assert!(log.lines().all(|l| l == "me@gpu-box"), "{log}");

    // (b) the same inputs again: everything comes from the host's cache
    let prepared = host.prepare(&results);
    c.start(
        prepared,
        host.spec(ssh),
        options(false),
        Vec::new(),
        Arc::new(|| {}),
    );
    assert_eq!(drive(&mut c, |_| {}), Some(Outcome::Completed));
    let up = c
        .run
        .as_ref()
        .unwrap()
        .remote
        .as_ref()
        .unwrap()
        .upload
        .clone()
        .unwrap();
    assert_eq!((up.cached, up.bytes_sent), (2, 0), "{up:?}");

    // (c) the real ApiServer path: device check from the host, then init refuses x.x.x.x
    let plain = host.ssh("ssh-plain", false, None);
    let prepared = host.prepare(&results);
    let dir = prepared.dir.clone();
    c.start(
        prepared,
        host.spec(plain),
        options(true),
        vec![("d1".into(), "x.x.x.x".into())],
        Arc::new(|| {}),
    );
    let mut saw_preflight = false;
    let outcome = drive(&mut c, |c| {
        if let Some(RunState::PreflightFailed(list)) = c.run.as_ref().map(|r| r.state.clone()) {
            assert_eq!(list, vec!["d1 (x.x.x.x)".to_string()]);
            saw_preflight = true;
            c.continue_anyway();
        }
    });
    let run = c.run.as_ref().unwrap();
    assert!(saw_preflight);
    assert_eq!(outcome, Some(Outcome::Failed), "{}", run.console.to_text());
    assert!(
        run.errors
            .iter()
            .any(|e| e.message.contains("x.x.x.x") && !e.hint.is_empty()),
        "{:?}",
        run.errors
    );
    let m: crate::results::model::Manifest =
        serde_json::from_str(&std::fs::read_to_string(dir.join("manifest.json")).unwrap()).unwrap();
    assert_eq!(m.status, "failed");
}

/// ssh's own failures end the run with the matching fix.
#[test]
fn ssh_failures_are_explained() {
    let Some(host) = FakeHost::new() else {
        return skip("python3 and the checkout");
    };
    let results = host.root.join("results");
    std::fs::create_dir_all(&results).unwrap();
    let denied = host.ssh(
        "ssh-denied",
        false,
        Some("me@gpu-box: Permission denied (publickey)."),
    );
    let mut c = RunController::default();
    c.start(
        host.prepare(&results),
        host.spec(denied),
        options(false),
        Vec::new(),
        Arc::new(|| {}),
    );
    assert_eq!(drive(&mut c, |_| {}), Some(Outcome::Failed));
    let e = &c.run.as_ref().unwrap().errors[0];
    assert_eq!(e.kind, "SshAuthFailed");
    assert!(e.hint.contains("ssh-copy-id me@gpu-box"), "{}", e.hint);
}

/// The Doctor's remote checks through the fake ssh: login, probe, bridge round trip.
#[test]
fn doctor_checks_the_remote_host() {
    let Some(host) = FakeHost::new() else {
        return skip("python3 and the checkout");
    };
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    let free = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let api_port = free.local_addr().unwrap().port();
    drop(free);
    let target = SshTarget {
        host: "127.0.0.1".into(),
        port,
        user: "me".into(),
        program: host.ssh("ssh-doctor", false, None),
        ..Default::default()
    };
    let version = std::fs::read_to_string(host.repo.join("VERSION"))
        .unwrap()
        .trim()
        .to_string();
    let input = crate::doctor::RemoteDoctor {
        target: Ok(target),
        settings: crate::remote::ControllerSettings {
            mode: crate::remote::ControllerMode::Ssh,
            ..Default::default()
        },
        api: Some(("127.0.0.1".into(), api_port.to_string())),
        local_version: version.clone(),
    };
    let (checks, facts) = crate::doctor::remote_checks(&input);
    let text = format!("{checks:#?}");
    for title in [
        "ssh client",
        "Settings",
        "SSH port",
        "Login",
        "Remote Nerlnet",
        "Remote work directory",
        "Main server address",
        "API receiver port",
        "Bridge",
    ] {
        let c = checks
            .iter()
            .find(|c| c.title == title)
            .unwrap_or_else(|| panic!("{title} missing: {text}"));
        assert_eq!(c.status, crate::doctor::CheckStatus::Ok, "{title}: {text}");
    }
    let facts = facts.unwrap();
    assert!(facts.ok && facts.ips.contains(&"127.0.0.1".to_string()));
    assert_eq!(facts.nerlnet_version, version);
    drop(listener);
}

/// Real `ssh localhost` (opt-in: NERLWORLD_TEST_SSH_LOCALHOST=1 and a key login to
/// localhost that works with BatchMode): the Doctor's remote checks pass end to end.
#[test]
fn doctor_over_real_ssh_localhost() {
    if std::env::var_os("NERLWORLD_TEST_SSH_LOCALHOST").is_none() {
        return;
    }
    let target = SshTarget {
        host: "localhost".into(),
        ..Default::default()
    };
    let repo = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    let input = crate::doctor::RemoteDoctor {
        target: Ok(target),
        settings: crate::remote::ControllerSettings {
            mode: crate::remote::ControllerMode::Ssh,
            ssh: SshSettings {
                remote_path: repo.display().to_string(),
                ..Default::default()
            },
        },
        api: None,
        local_version: std::fs::read_to_string(repo.join("VERSION"))
            .unwrap()
            .trim()
            .to_string(),
    };
    let (checks, facts) = crate::doctor::remote_checks(&input);
    assert!(facts.is_some_and(|f| f.ok), "{checks:#?}");
}
