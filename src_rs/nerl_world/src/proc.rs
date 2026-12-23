//! Managed child processes.
//!
//! Every external program NerlWorld starts (the Python bridge, `NerlnetRun.sh`,
//! `ssh`) runs in its own process group so that the whole tree (for example
//! `NerlnetRun.sh` → `rebar3` → `beam.smp`) can be terminated at once. Output
//! is streamed line by line into a channel; dropping a [`ManagedProcess`]
//! kills the group, so nothing outlives the app.

use std::io::{BufRead, BufReader, Read};
use std::path::Path;
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{Receiver, Sender};
use std::sync::{Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

/// Which output stream a line came from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Stream {
    Stdout,
    Stderr,
}

/// A message produced by a managed process.
#[derive(Clone, Debug, PartialEq)]
pub enum ProcEvent {
    Line(Stream, String),
    /// The process exited (exit code, `None` if killed by a signal).
    Exited(Option<i32>),
}

/// Callback used to wake the UI when output arrives.
pub type Waker = Arc<dyn Fn() + Send + Sync>;

/// A child process in its own process group, killed on drop.
pub struct ManagedProcess {
    child: Arc<Mutex<Child>>,
    pid: u32,
    stdin: Option<ChildStdin>,
}

impl ManagedProcess {
    /// Spawn `cmd`, streaming stdout/stderr lines as [`ProcEvent`]s to `tx`.
    /// `_label` names the process in diagnostics.
    pub fn spawn(
        _label: &str,
        mut cmd: Command,
        tx: Sender<ProcEvent>,
        waker: Waker,
    ) -> std::io::Result<ManagedProcess> {
        configure(&mut cmd);
        let mut child = cmd.spawn()?;
        let pid = child.id();
        let stdin = child.stdin.take();
        if let Some(out) = child.stdout.take() {
            pump_lines(out, Stream::Stdout, tx.clone(), waker.clone());
        }
        if let Some(err) = child.stderr.take() {
            pump_lines(err, Stream::Stderr, tx.clone(), waker.clone());
        }
        let child = Arc::new(Mutex::new(child));
        watch_exit(child.clone(), tx, waker);
        Ok(ManagedProcess { child, pid, stdin })
    }

    /// Like [`ManagedProcess::spawn`] but hands the raw stdout pipe to the caller
    /// (used by the bridge, whose stdout carries the JSON protocol).
    pub fn spawn_with_stdout(
        _label: &str,
        mut cmd: Command,
        tx: Sender<ProcEvent>,
        waker: Waker,
    ) -> std::io::Result<(ManagedProcess, std::process::ChildStdout)> {
        configure(&mut cmd);
        let mut child = cmd.spawn()?;
        let pid = child.id();
        let stdin = child.stdin.take();
        let stdout = child
            .stdout
            .take()
            .ok_or_else(|| std::io::Error::other("stdout was not piped"))?;
        if let Some(err) = child.stderr.take() {
            pump_lines(err, Stream::Stderr, tx.clone(), waker.clone());
        }
        let child = Arc::new(Mutex::new(child));
        watch_exit(child.clone(), tx, waker);
        Ok((ManagedProcess { child, pid, stdin }, stdout))
    }

    pub fn pid(&self) -> u32 {
        self.pid
    }

    /// Writable stdin of the child, if it was piped.
    pub fn stdin(&mut self) -> Option<&mut ChildStdin> {
        self.stdin.as_mut()
    }

    /// True while the child has not exited.
    pub fn is_running(&self) -> bool {
        match self.child.lock() {
            Ok(mut c) => matches!(c.try_wait(), Ok(None)),
            Err(_) => false,
        }
    }

    /// Send SIGTERM to the process group; escalate to SIGKILL after `grace`.
    /// Returns immediately; escalation happens on a helper thread.
    pub fn terminate(&mut self, grace: Duration) {
        self.stdin = None; // closing stdin lets well-behaved children exit on their own
        signal_group(self.pid, libc::SIGTERM);
        let child = self.child.clone();
        let pid = self.pid;
        thread::spawn(move || {
            let deadline = Instant::now() + grace;
            while Instant::now() < deadline {
                if let Ok(mut c) = child.lock() {
                    if !matches!(c.try_wait(), Ok(None)) {
                        return;
                    }
                }
                thread::sleep(Duration::from_millis(100));
            }
            signal_group(pid, libc::SIGKILL);
        });
    }

    /// Immediately SIGKILL the whole process group.
    pub fn kill(&mut self) {
        self.stdin = None;
        signal_group(self.pid, libc::SIGKILL);
        if let Ok(mut c) = self.child.lock() {
            let _ = c.kill();
        }
    }
}

impl Drop for ManagedProcess {
    fn drop(&mut self) {
        if self.is_running() {
            signal_group(self.pid, libc::SIGTERM);
            thread::sleep(Duration::from_millis(150));
            if self.is_running() {
                self.kill();
            }
        }
    }
}

/// Common spawn settings: own process group, piped stdio, unbuffered Python.
fn configure(cmd: &mut Command) {
    use std::os::unix::process::CommandExt;
    cmd.stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    cmd.env("PYTHONUNBUFFERED", "1");
    cmd.process_group(0);
}

fn signal_group(pid: u32, signal: i32) {
    if pid == 0 {
        return;
    }
    // SAFETY: plain libc call; a negative pid addresses the process group created by `process_group(0)`.
    unsafe {
        libc::kill(-(pid as i32), signal);
    }
}

fn pump_lines<R: Read + Send + 'static>(
    reader: R,
    stream: Stream,
    tx: Sender<ProcEvent>,
    waker: Waker,
) {
    thread::spawn(move || {
        let mut reader = BufReader::new(reader);
        let mut buf = Vec::new();
        loop {
            buf.clear();
            match reader.read_until(b'\n', &mut buf) {
                Ok(0) | Err(_) => break,
                Ok(_) => {
                    let line = String::from_utf8_lossy(&buf)
                        .trim_end_matches(['\n', '\r'])
                        .to_string();
                    if tx.send(ProcEvent::Line(stream, strip_ansi(&line))).is_err() {
                        break;
                    }
                    waker();
                }
            }
        }
    });
}

fn watch_exit(child: Arc<Mutex<Child>>, tx: Sender<ProcEvent>, waker: Waker) {
    thread::spawn(move || loop {
        let status = match child.lock() {
            Ok(mut c) => c.try_wait(),
            Err(_) => return,
        };
        match status {
            Ok(Some(s)) => {
                let _ = tx.send(ProcEvent::Exited(s.code()));
                waker();
                return;
            }
            Ok(None) => thread::sleep(Duration::from_millis(200)),
            Err(_) => {
                let _ = tx.send(ProcEvent::Exited(None));
                waker();
                return;
            }
        }
    });
}

/// Remove ANSI color escape sequences (the Nerlnet scripts print colors).
pub fn strip_ansi(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '\u{1b}' {
            if chars.peek() == Some(&'[') {
                chars.next();
                for n in chars.by_ref() {
                    if n.is_ascii_alphabetic() {
                        break;
                    }
                }
            }
            continue;
        }
        out.push(c);
    }
    out
}

/// Run a short command synchronously with a timeout, returning (exit code, stdout, stderr).
/// Intended for background threads (doctor checks, `git rev-parse`, ...).
pub fn run_capture(
    program: &str,
    args: &[&str],
    cwd: Option<&Path>,
    timeout: Duration,
) -> Option<(i32, String, String)> {
    use std::os::unix::process::CommandExt;
    let mut cmd = Command::new(program);
    cmd.args(args)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .process_group(0);
    if let Some(dir) = cwd {
        cmd.current_dir(dir);
    }
    let mut child = cmd.spawn().ok()?;
    let pid = child.id();
    let mut out = child.stdout.take()?;
    let mut err = child.stderr.take()?;
    let out_thread = thread::spawn(move || {
        let mut s = String::new();
        let _ = out.read_to_string(&mut s);
        s
    });
    let err_thread = thread::spawn(move || {
        let mut s = String::new();
        let _ = err.read_to_string(&mut s);
        s
    });
    let deadline = Instant::now() + timeout;
    let code = loop {
        match child.try_wait() {
            Ok(Some(status)) => break status.code().unwrap_or(-1),
            Ok(None) if Instant::now() >= deadline => {
                signal_group(pid, libc::SIGKILL);
                let _ = child.wait();
                break -1;
            }
            Ok(None) => thread::sleep(Duration::from_millis(20)),
            Err(_) => return None,
        }
    };
    Some((
        code,
        out_thread.join().unwrap_or_default(),
        err_thread.join().unwrap_or_default(),
    ))
}

/// Drain everything currently queued in a receiver.
pub fn drain<T>(rx: &Receiver<T>) -> Vec<T> {
    let mut v = Vec::new();
    while let Ok(x) = rx.try_recv() {
        v.push(x);
    }
    v
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::mpsc::channel;

    #[test]
    fn strips_ansi_sequences() {
        assert_eq!(
            strip_ansi("\u{1b}[1;34m[Nerlnet]\u{1b}[0m ok"),
            "[Nerlnet] ok"
        );
    }

    #[test]
    fn streams_lines_and_exit_code() {
        let (tx, rx) = channel();
        let mut cmd = Command::new("sh");
        cmd.args(["-c", "echo hello; echo oops 1>&2; exit 3"]);
        let _p = ManagedProcess::spawn("t", cmd, tx, Arc::new(|| {})).unwrap();
        let mut lines = Vec::new();
        let mut code = None;
        let deadline = Instant::now() + Duration::from_secs(5);
        while code.is_none() && Instant::now() < deadline {
            if let Ok(ev) = rx.recv_timeout(Duration::from_millis(100)) {
                match ev {
                    ProcEvent::Line(s, l) => lines.push((s, l)),
                    ProcEvent::Exited(c) => code = Some(c),
                }
            }
        }
        // Lines may race with the exit notification; give them a moment.
        thread::sleep(Duration::from_millis(100));
        for ev in drain(&rx) {
            if let ProcEvent::Line(s, l) = ev {
                lines.push((s, l));
            }
        }
        assert_eq!(code, Some(Some(3)));
        assert!(lines.contains(&(Stream::Stdout, "hello".into())));
        assert!(lines.contains(&(Stream::Stderr, "oops".into())));
    }

    #[test]
    fn terminate_kills_process_group() {
        let (tx, rx) = channel();
        let mut cmd = Command::new("sh");
        cmd.args(["-c", "sleep 30 & sleep 30"]);
        let mut p = ManagedProcess::spawn("t", cmd, tx, Arc::new(|| {})).unwrap();
        assert!(p.is_running());
        p.terminate(Duration::from_millis(500));
        let deadline = Instant::now() + Duration::from_secs(5);
        let mut exited = false;
        while !exited && Instant::now() < deadline {
            if let Ok(ProcEvent::Exited(_)) = rx.recv_timeout(Duration::from_millis(100)) {
                exited = true;
            }
        }
        assert!(exited);
    }

    #[test]
    fn run_capture_times_out() {
        let r = run_capture("sh", &["-c", "sleep 5"], None, Duration::from_millis(200)).unwrap();
        assert_eq!(r.0, -1);
        let r = run_capture("sh", &["-c", "printf hi"], None, Duration::from_secs(5)).unwrap();
        assert_eq!((r.0, r.1.as_str()), (0, "hi"));
    }
}
