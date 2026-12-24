//! Spawning and talking to the Python bridge process.
//!
//! Commands are written by a writer thread (the UI thread never blocks on a
//! full pipe, e.g. an SSH connection during an upload). Responses go to the UI
//! channel, except those of requests made through a [`Requester`]: background
//! tasks (remote preflight, upload, results fetch) wait for their own answers.
// BridgeError (the protocol's error payload, kept by value in the UI) is the error type here
#![allow(clippy::result_large_err)]

use super::protocol::{parse_envelope, BridgeError, BridgeEvent, CommandMsg, Envelope};
use crate::proc::{ManagedProcess, ProcEvent, Stream, Waker};
use crate::remote::RemoteSpec;
use serde_json::Value;
use std::collections::HashMap;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::mpsc::{channel, Receiver, RecvTimeoutError, Sender};
use std::sync::{Arc, Mutex};
use std::thread;
use std::time::Duration;

/// Everything the UI receives from a bridge.
#[derive(Clone, Debug, PartialEq)]
pub enum BridgeMsg {
    /// An event with its envelope (sequence number and replay mark of a run host's lines).
    Event(Box<BridgeEvent>, Envelope),
    /// A stdout line that is not valid protocol JSON (should not happen).
    BadLine { line: String, error: String },
    /// A stderr line (tracebacks, Flask/werkzeug output, C extensions; ssh's own messages).
    Stderr(String),
    /// The bridge process exited.
    Exited(Option<i32>),
}

/// How to start a bridge: the local interpreter and checkout, or (`remote`)
/// `nerlnet bridge` on the main server's host over SSH.
#[derive(Clone, Debug)]
pub struct BridgeSpec {
    pub python: PathBuf,
    pub repo: PathBuf,
    pub remote: Option<RemoteSpec>,
    /// Arguments of the remote `nerlnet bridge` (e.g. `--attach RUN_ID --from-seq N`).
    pub remote_args: Vec<String>,
}

impl BridgeSpec {
    pub fn local(python: PathBuf, repo: PathBuf) -> BridgeSpec {
        BridgeSpec {
            python,
            repo,
            remote: None,
            remote_args: Vec::new(),
        }
    }

    /// The command line for the console.
    pub fn describe(&self) -> String {
        match &self.remote {
            Some(r) => r.describe(
                &self
                    .remote_args
                    .iter()
                    .map(String::as_str)
                    .collect::<Vec<_>>(),
            ),
            None => format!(
                "{} -u {}",
                self.python.display(),
                crate::paths::bridge_script(&self.repo).display()
            ),
        }
    }

    fn command(&self) -> Command {
        if let Some(remote) = &self.remote {
            // the token travels in `hello` over stdin, never in the environment of ssh
            return remote.command(
                &self
                    .remote_args
                    .iter()
                    .map(String::as_str)
                    .collect::<Vec<_>>(),
            );
        }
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

/// The answer to a [`Requester`] request.
pub type Reply = Result<Value, BridgeError>;

type Routes = Arc<Mutex<HashMap<u64, Sender<Reply>>>>;

/// A handle for blocking request/response exchanges from background threads
/// (cloneable, `Send`). Its responses never reach the UI channel.
#[derive(Clone)]
pub struct Requester {
    writer: Sender<Option<String>>,
    next_id: Arc<AtomicU64>,
    routes: Routes,
    alive: Arc<AtomicBool>,
}

fn gone(what: &str) -> BridgeError {
    BridgeError {
        kind: "BridgeGone".into(),
        message: format!("the bridge {what}"),
        hint: "The connection to the bridge was lost; see the console for its last messages."
            .into(),
        ..Default::default()
    }
}

impl Requester {
    /// Send a command whose answer comes back on the returned receiver.
    pub fn submit(&self, cmd: &str, args: Value) -> Result<(u64, Receiver<Reply>), BridgeError> {
        if !self.alive.load(Ordering::SeqCst) {
            return Err(gone("has exited"));
        }
        let id = self.next_id.fetch_add(1, Ordering::SeqCst);
        let (tx, rx) = channel();
        if let Ok(mut r) = self.routes.lock() {
            r.insert(id, tx);
        }
        let line = CommandMsg {
            id,
            cmd: cmd.to_string(),
            args,
        }
        .to_line();
        if self.writer.send(Some(line)).is_err() {
            if let Ok(mut r) = self.routes.lock() {
                r.remove(&id);
            }
            return Err(gone("is not accepting commands"));
        }
        Ok((id, rx))
    }

    /// Wait for a submitted command's answer.
    pub fn wait(rx: &Receiver<Reply>, timeout: Duration) -> Reply {
        match rx.recv_timeout(timeout) {
            Ok(reply) => reply,
            Err(RecvTimeoutError::Timeout) => Err(BridgeError {
                kind: "BridgeTimeout".into(),
                message: format!("the bridge did not answer within {}s", timeout.as_secs()),
                hint: "The connection may be stalled; cancel the run and check the main server connection.".into(),
                ..Default::default()
            }),
            Err(RecvTimeoutError::Disconnected) => Err(gone("exited before answering")),
        }
    }

    /// Submit and wait.
    pub fn request(&self, cmd: &str, args: Value, timeout: Duration) -> Reply {
        let (_, rx) = self.submit(cmd, args)?;
        Self::wait(&rx, timeout)
    }

    pub fn is_alive(&self) -> bool {
        self.alive.load(Ordering::SeqCst)
    }
}

/// A running bridge. Dropping it terminates the process group.
pub struct BridgeClient {
    process: ManagedProcess,
    requester: Requester,
    rx: Receiver<BridgeMsg>,
}

impl BridgeClient {
    /// Start the bridge and the reader / writer threads.
    pub fn spawn(spec: &BridgeSpec, waker: Waker) -> Result<BridgeClient, String> {
        if let Some(remote) = &spec.remote {
            if !crate::remote::ssh::program_exists(&remote.target.program) {
                return Err(format!(
                    "{} not found: the remote controller needs an ssh client",
                    remote.target.program.display()
                ));
            }
        } else {
            let script = crate::paths::bridge_script(&spec.repo);
            if !script.is_file() {
                return Err(format!("bridge script not found at {}", script.display()));
            }
        }
        let program = spec
            .remote
            .as_ref()
            .map(|r| r.target.program.clone())
            .unwrap_or_else(|| spec.python.clone());
        let (proc_tx, proc_rx) = channel::<ProcEvent>();
        let (mut process, stdout) =
            ManagedProcess::spawn_with_stdout("bridge", spec.command(), proc_tx, waker.clone())
                .map_err(|e| format!("cannot start {}: {e}", program.display()))?;
        let stdin = process.take_stdin().ok_or("bridge stdin is not piped")?;
        let alive = Arc::new(AtomicBool::new(true));
        let routes: Routes = Arc::new(Mutex::new(HashMap::new()));
        let writer = spawn_writer(stdin, alive.clone());
        let (tx, rx) = channel::<BridgeMsg>();
        let stdout_done = spawn_stdout_reader(
            stdout,
            tx.clone(),
            waker.clone(),
            routes.clone(),
            alive.clone(),
        );
        spawn_proc_forwarder(proc_rx, stdout_done, tx);
        Ok(BridgeClient {
            process,
            requester: Requester {
                writer,
                next_id: Arc::new(AtomicU64::new(1)),
                routes,
                alive,
            },
            rx,
        })
    }

    /// Send a command; returns its id (responses carry the same id and reach [`Self::poll`]).
    pub fn send(&mut self, cmd: &str, args: Value) -> Result<u64, String> {
        let id = self.requester.next_id.fetch_add(1, Ordering::SeqCst);
        let line = CommandMsg {
            id,
            cmd: cmd.to_string(),
            args,
        }
        .to_line();
        self.requester
            .writer
            .send(Some(line))
            .map_err(|_| "bridge is not accepting commands".to_string())?;
        Ok(id)
    }

    /// Send a command with a given id (a command resent after a reconnect keeps its id;
    /// the run host ignores ids it has seen).
    pub fn send_with_id(&mut self, id: u64, cmd: &str, args: Value) -> Result<(), String> {
        let line = CommandMsg {
            id,
            cmd: cmd.to_string(),
            args,
        }
        .to_line();
        self.requester
            .writer
            .send(Some(line))
            .map_err(|_| "bridge is not accepting commands".to_string())
    }

    /// The next command ids start at `id` (at least): ids continue after a reattach.
    pub fn set_next_id(&self, id: u64) {
        self.requester.next_id.fetch_max(id, Ordering::SeqCst);
    }

    /// A handle for background request/response exchanges.
    pub fn requester(&self) -> Requester {
        self.requester.clone()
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
        let _ = self.requester.writer.send(None); // close stdin after the command
        self.process.stop(grace, grace);
    }

    /// Kill immediately (used when a cancel did not unblock the bridge).
    pub fn kill(&mut self) {
        let _ = self.requester.writer.send(None);
        self.process.kill();
    }
}

/// Write command lines in order; `None` (or a write error) closes stdin.
fn spawn_writer(
    mut stdin: std::process::ChildStdin,
    alive: Arc<AtomicBool>,
) -> Sender<Option<String>> {
    let (tx, rx) = channel::<Option<String>>();
    thread::spawn(move || {
        for line in rx {
            let Some(line) = line else { break };
            if stdin
                .write_all(line.as_bytes())
                .and_then(|_| stdin.flush())
                .is_err()
            {
                alive.store(false, Ordering::SeqCst);
                break;
            }
        }
        // dropping stdin closes the pipe: the bridge sees end of input
    });
    tx
}

/// Read protocol lines; the returned receiver disconnects at end of stream.
/// Responses to [`Requester`] requests go to their waiter, the rest to `tx`.
fn spawn_stdout_reader(
    stdout: std::process::ChildStdout,
    tx: Sender<BridgeMsg>,
    waker: Waker,
    routes: Routes,
    alive: Arc<AtomicBool>,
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
            let msg = match parse_envelope(&line) {
                Ok((
                    env,
                    BridgeEvent::Response {
                        id,
                        ok,
                        data,
                        error,
                    },
                )) => {
                    let route = routes.lock().ok().and_then(|mut r| r.remove(&id));
                    match route {
                        Some(waiter) => {
                            let _ = waiter.send(if ok {
                                Ok(data)
                            } else {
                                Err(error.unwrap_or_default())
                            });
                            continue;
                        }
                        None => BridgeMsg::Event(
                            Box::new(BridgeEvent::Response {
                                id,
                                ok,
                                data,
                                error,
                            }),
                            env,
                        ),
                    }
                }
                Ok((env, ev)) => BridgeMsg::Event(Box::new(ev), env),
                Err(error) => BridgeMsg::BadLine { line, error },
            };
            if tx.send(msg).is_err() {
                break;
            }
            waker();
        }
        // end of stream: waiting requests fail at once instead of timing out
        alive.store(false, Ordering::SeqCst);
        if let Ok(mut r) = routes.lock() {
            r.clear();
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
        let spec = BridgeSpec::local(PathBuf::from("python3"), PathBuf::from("."));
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
            BridgeClient::spawn(&BridgeSpec::local(python, repo), Arc::new(|| {})).unwrap();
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
                    BridgeMsg::Event(ev, _) => match *ev {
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
