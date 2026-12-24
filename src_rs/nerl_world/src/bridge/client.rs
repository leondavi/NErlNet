//! Spawning and talking to the Python bridge process.

use super::protocol::{parse_event, BridgeEvent, CommandMsg};
use crate::proc::{ManagedProcess, ProcEvent, Stream, Waker};
use serde_json::Value;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::mpsc::{channel, Receiver, Sender};
use std::thread;
use std::time::Duration;

/// Everything the UI receives from a bridge.
#[derive(Clone, Debug, PartialEq)]
pub enum BridgeMsg {
    Event(Box<BridgeEvent>),
    /// A stdout line that is not valid protocol JSON (should not happen).
    BadLine {
        line: String,
        error: String,
    },
    /// A stderr line (tracebacks, Flask/werkzeug output, C extensions).
    Stderr(String),
    /// The bridge process exited.
    Exited(Option<i32>),
}

/// How to start a bridge.
#[derive(Clone, Debug)]
pub struct BridgeSpec {
    pub python: PathBuf,
    pub repo: PathBuf,
}

impl BridgeSpec {
    fn command(&self) -> Command {
        let mut cmd = Command::new(&self.python);
        cmd.arg("-u")
            .arg(crate::paths::bridge_script(&self.repo))
            .arg("--nerlnet-path")
            .arg(&self.repo)
            .current_dir(&self.repo)
            .env("NERLNET_PATH", &self.repo);
        // Make the venv's bin first on PATH, like `source .venv/bin/activate`.
        if let Some(bin) = self.python.parent() {
            let path = std::env::var_os("PATH").unwrap_or_default();
            let mut parts = vec![bin.to_path_buf()];
            parts.extend(std::env::split_paths(&path));
            if let Ok(joined) = std::env::join_paths(parts) {
                cmd.env("PATH", joined);
            }
        }
        // The ApiServer reads the cluster token from NERLNET_TOKEN only: hand it a
        // token that came from NERLNET_TOKEN_FILE or the settings (child env only).
        if let Some(t) = nerl_model::discovery::control_token() {
            cmd.env("NERLNET_TOKEN", t);
        }
        cmd
    }
}

/// A running bridge. Dropping it terminates the process group.
pub struct BridgeClient {
    process: ManagedProcess,
    next_id: u64,
    rx: Receiver<BridgeMsg>,
}

impl BridgeClient {
    /// Start the bridge and the reader threads.
    pub fn spawn(spec: &BridgeSpec, waker: Waker) -> Result<BridgeClient, String> {
        let script = crate::paths::bridge_script(&spec.repo);
        if !script.is_file() {
            return Err(format!("bridge script not found at {}", script.display()));
        }
        let (proc_tx, proc_rx) = channel::<ProcEvent>();
        let (process, stdout) =
            ManagedProcess::spawn_with_stdout("bridge", spec.command(), proc_tx, waker.clone())
                .map_err(|e| format!("cannot start {}: {e}", spec.python.display()))?;
        let (tx, rx) = channel::<BridgeMsg>();
        let stdout_done = spawn_stdout_reader(stdout, tx.clone(), waker.clone());
        spawn_proc_forwarder(proc_rx, stdout_done, tx);
        Ok(BridgeClient {
            process,
            next_id: 1,
            rx,
        })
    }

    /// Send a command; returns its id (responses carry the same id).
    pub fn send(&mut self, cmd: &str, args: Value) -> Result<u64, String> {
        let id = self.next_id;
        self.next_id += 1;
        let line = CommandMsg {
            id,
            cmd: cmd.to_string(),
            args,
        }
        .to_line();
        let stdin = self.process.stdin().ok_or("bridge stdin is closed")?;
        stdin
            .write_all(line.as_bytes())
            .and_then(|_| stdin.flush())
            .map_err(|e| format!("bridge is not accepting commands: {e}"))?;
        Ok(id)
    }

    /// Messages received since the last call.
    pub fn poll(&self) -> Vec<BridgeMsg> {
        crate::proc::drain(&self.rx)
    }

    pub fn is_running(&self) -> bool {
        self.process.is_running()
    }

    pub fn pid(&self) -> u32 {
        self.process.pid()
    }

    /// Polite shutdown: the `shutdown` command, then up to `grace` for the
    /// bridge to exit on its own before the process group gets SIGTERM (and
    /// SIGKILL after another `grace`). Returns immediately.
    pub fn shutdown(&mut self, grace: Duration) {
        let _ = self.send("shutdown", Value::Null);
        self.process.stop(grace, grace);
    }

    /// Kill immediately (used when a cancel did not unblock the bridge).
    pub fn kill(&mut self) {
        self.process.kill();
    }
}

/// Read protocol lines; the returned receiver disconnects at end of stream.
fn spawn_stdout_reader(
    stdout: std::process::ChildStdout,
    tx: Sender<BridgeMsg>,
    waker: Waker,
) -> Receiver<()> {
    let (done_tx, done_rx) = channel::<()>();
    thread::spawn(move || {
        let _done = done_tx; // dropped when this thread ends
        let reader = BufReader::new(stdout);
        for line in reader.lines() {
            let Ok(line) = line else { break };
            if line.trim().is_empty() {
                continue;
            }
            let msg = match parse_event(&line) {
                Ok(ev) => BridgeMsg::Event(Box::new(ev)),
                Err(error) => BridgeMsg::BadLine { line, error },
            };
            if tx.send(msg).is_err() {
                break;
            }
            waker();
        }
    });
    done_rx
}

/// Forward stderr lines and the exit; `Exited` waits for the protocol
/// stream to be fully read, so the last events (e.g. a final error) come first.
fn spawn_proc_forwarder(rx: Receiver<ProcEvent>, stdout_done: Receiver<()>, tx: Sender<BridgeMsg>) {
    thread::spawn(move || {
        for ev in rx {
            let msg = match ev {
                ProcEvent::Line(Stream::Stderr, l) | ProcEvent::Line(Stream::Stdout, l) => {
                    BridgeMsg::Stderr(l)
                }
                ProcEvent::Exited(code) => {
                    crate::proc::wait_drained(
                        std::slice::from_ref(&stdout_done),
                        Duration::from_secs(2),
                    );
                    BridgeMsg::Exited(code)
                }
            };
            if tx.send(msg).is_err() {
                break;
            }
        }
    });
}

/// Run the stand-alone environment report (`env_check.py`) with `python`.
/// Blocking; call from a background thread.
pub fn environment_report(python: &Path, repo: &Path) -> Result<Value, String> {
    let script = crate::paths::env_check_script(repo);
    let py = python.to_string_lossy().to_string();
    let script_s = script.to_string_lossy().to_string();
    let repo_s = repo.to_string_lossy().to_string();
    let (code, out, err) = crate::proc::run_capture(
        &py,
        &[&script_s, &repo_s],
        Some(repo),
        Duration::from_secs(20),
    )
    .ok_or_else(|| format!("cannot run {py}"))?;
    if code != 0 {
        return Err(format!("{py} exited with {code}: {}", err.trim()));
    }
    serde_json::from_str(out.trim())
        .map_err(|e| format!("unexpected output from env_check.py: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;
    use std::time::Instant;

    /// A token from the settings file reaches the bridge as NERLNET_TOKEN (the
    /// ApiServer reads only that variable); without a token nothing is added.
    #[test]
    fn bridge_gets_the_cluster_token_only_when_configured() {
        if std::env::var_os("NERLNET_TOKEN").is_some()
            || std::env::var_os("NERLNET_TOKEN_FILE").is_some()
        {
            return;
        }
        let spec = BridgeSpec {
            python: PathBuf::from("python3"),
            repo: PathBuf::from("."),
        };
        let token_env = |cmd: &Command| {
            cmd.get_envs()
                .find(|(k, _)| *k == "NERLNET_TOKEN")
                .and_then(|(_, v)| v)
                .map(|v| v.to_string_lossy().to_string())
        };
        nerl_model::discovery::set_token_file(None);
        assert_eq!(token_env(&spec.command()), None);
        let dir = std::env::temp_dir().join(format!("nw_bridge_tok_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("t"), "s3cret\n").unwrap();
        nerl_model::discovery::set_token_file(Some(dir.join("t")));
        assert_eq!(token_env(&spec.command()).as_deref(), Some("s3cret"));
        nerl_model::discovery::set_token_file(None);
        let _ = std::fs::remove_dir_all(&dir);
    }

    fn repo() -> Option<PathBuf> {
        let r = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .ok()?;
        crate::paths::bridge_script(&r).is_file().then_some(r)
    }

    /// End-to-end over real pipes with the real bridge.py (no cluster needed:
    /// only immediate commands and an init that fails validation are used).
    #[test]
    fn talks_to_the_real_bridge() {
        let (Some(repo), Some(python)) = (repo(), crate::paths::which("python3")) else {
            // never pass silently in CI: there python3 and the checkout must exist
            assert!(
                std::env::var_os("CI").is_none(),
                "talks_to_the_real_bridge needs python3 and the bridge script in CI"
            );
            eprintln!("SKIPPED talks_to_the_real_bridge: python3 or the bridge script is missing");
            return;
        };
        let mut client =
            BridgeClient::spawn(&BridgeSpec { python, repo }, Arc::new(|| {})).unwrap();
        let ping = client.send("ping", Value::Null).unwrap();
        let init = client
            .send(
                "init",
                serde_json::json!({"dc": "/definitely/missing.json"}),
            )
            .unwrap();
        let mut got_ready = false;
        let mut got_pong = false;
        let mut init_error = None;
        let deadline = Instant::now() + Duration::from_secs(20);
        while Instant::now() < deadline && !(got_ready && got_pong && init_error.is_some()) {
            for msg in client.poll() {
                match msg {
                    BridgeMsg::Event(ev) => match *ev {
                        BridgeEvent::Ready { protocol, .. } => {
                            assert_eq!(protocol, super::super::protocol::PROTOCOL_VERSION);
                            got_ready = true;
                        }
                        BridgeEvent::Response { id, ok: true, .. } if id == ping => got_pong = true,
                        BridgeEvent::Response {
                            id,
                            ok: false,
                            error,
                            ..
                        } if id == init => init_error = error,
                        _ => {}
                    },
                    BridgeMsg::BadLine { line, error } => {
                        panic!("bad protocol line {line:?}: {error}")
                    }
                    _ => {}
                }
            }
            thread::sleep(Duration::from_millis(20));
        }
        assert!(got_ready && got_pong);
        let err = init_error.expect("init must fail for a missing file");
        assert!(err.message.contains("not found"), "{err:?}");
        assert!(!err.hint.is_empty());
        client.shutdown(Duration::from_secs(2));
    }
}
