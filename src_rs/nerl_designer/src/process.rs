//! Background child processes (Nerlnet scripts, Jupyter) with captured output.

use std::io::{BufRead, BufReader, Read};
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::sync::{Arc, Mutex};

const MAX_LINES: usize = 5000;

pub struct Proc {
    pub title: String,
    child: Child,
    lines: Arc<Mutex<Vec<String>>>,
    exit: Option<String>,
}

fn pump<R: Read + Send + 'static>(r: R, lines: Arc<Mutex<Vec<String>>>) {
    std::thread::spawn(move || {
        for line in BufReader::new(r).lines().map_while(Result::ok) {
            if let Ok(mut l) = lines.lock() {
                l.push(line);
                if l.len() > MAX_LINES {
                    let excess = l.len() - MAX_LINES;
                    l.drain(..excess);
                }
            }
        }
    });
}

impl Proc {
    /// Run `program args…` in `cwd`, capturing stdout and stderr.
    pub fn spawn(title: &str, program: &str, args: &[String], cwd: &Path) -> std::io::Result<Proc> {
        let mut child =
            Command::new(program).args(args).current_dir(cwd).stdin(Stdio::null()).stdout(Stdio::piped()).stderr(Stdio::piped()).spawn()?;
        let lines = Arc::new(Mutex::new(vec![format!("$ {program} {}", args.join(" "))]));
        if let Some(o) = child.stdout.take() {
            pump(o, lines.clone());
        }
        if let Some(e) = child.stderr.take() {
            pump(e, lines.clone());
        }
        Ok(Proc { title: title.into(), child, lines, exit: None })
    }

    /// `None` while running, otherwise a description of the exit status.
    pub fn poll(&mut self) -> Option<&str> {
        if self.exit.is_none() {
            if let Ok(Some(st)) = self.child.try_wait() {
                let msg = match st.code() {
                    Some(0) => "finished successfully".to_string(),
                    Some(c) => format!("exited with code {c}"),
                    None => "terminated".to_string(),
                };
                if let Ok(mut l) = self.lines.lock() {
                    l.push(format!("── {} {msg} ──", self.title));
                }
                self.exit = Some(msg);
            }
        }
        self.exit.as_deref()
    }

    pub fn running(&mut self) -> bool {
        self.poll().is_none()
    }

    pub fn kill(&mut self) {
        let _ = self.child.kill();
    }

    pub fn lines(&self) -> Vec<String> {
        self.lines.lock().map(|l| l.clone()).unwrap_or_default()
    }

    /// The first `http://…` URL with a token printed by the process (Jupyter).
    pub fn find_url(&self) -> Option<String> {
        let lines = self.lines();
        lines.iter().rev().find_map(|l| {
            let i = l.find("http://")?;
            let url: String = l[i..].chars().take_while(|c| !c.is_whitespace()).collect();
            url.contains("token=").then_some(url)
        })
    }
}

impl Drop for Proc {
    fn drop(&mut self) {
        if self.exit.is_none() {
            let _ = self.child.kill();
        }
    }
}

/// Open a URL or file with the platform's default handler.
pub fn open_external(target: &str) {
    let program = if cfg!(target_os = "macos") { "open" } else { "xdg-open" };
    let _ = Command::new(program).arg(target).stdout(Stdio::null()).stderr(Stdio::null()).spawn();
}
