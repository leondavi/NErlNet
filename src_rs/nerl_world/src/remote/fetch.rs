//! Fetching a remote run's results into the local run folder, so Results,
//! Compare and Export read them exactly like those of a local run.

use super::base64;
use crate::bridge::client::Requester;
use crate::bridge::BridgeError;
use serde_json::json;
use sha2::{Digest, Sha256};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::time::Duration;

const REQUEST_TIMEOUT: Duration = Duration::from_secs(120);
const READ_CHUNK: u64 = 1 << 20;

/// Names NerlWorld itself writes into the run folder: never replaced by fetched files.
const LOCAL_ONLY: [&str; 2] = ["manifest.json", "nerlworld_console.log"];

/// A fetchable name: `^[A-Za-z0-9._-]{1,128}$`, not hidden.
pub fn allowed_name(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= 128
        && !name.starts_with('.')
        && name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "._-".contains(c))
        && !LOCAL_ONLY.contains(&name)
}

fn fetch_error(message: String) -> BridgeError {
    BridgeError {
        kind: "FetchError".into(),
        message,
        hint: "The results stay on the main server host (see the run's remote work directory); the run record below was rebuilt from the live stream.".into(),
        ..Default::default()
    }
}

/// Copy every result file of `run_id` into `dir` (each verified by sha256, written through
/// a `.part` file). Returns the written paths.
pub fn fetch_results(
    req: &Requester,
    run_id: &str,
    dir: &Path,
) -> Result<Vec<PathBuf>, BridgeError> {
    let listing = req.request("results_list", json!({"run_id": run_id}), REQUEST_TIMEOUT)?;
    let mut written = Vec::new();
    for entry in listing["files"].as_array().into_iter().flatten() {
        let name = entry["name"].as_str().unwrap_or("");
        let want_sha = entry["sha256"].as_str().unwrap_or("");
        if !allowed_name(name) {
            continue;
        }
        let target = dir.join(name);
        let part = dir.join(format!(".{name}.part"));
        let mut out = std::fs::File::create(&part)
            .map_err(|e| fetch_error(format!("cannot write {}: {e}", part.display())))?;
        let mut h = Sha256::new();
        let mut offset = 0u64;
        loop {
            let a = req.request(
                "file_read",
                json!({"run_id": run_id, "name": name, "offset": offset, "length": READ_CHUNK}),
                REQUEST_TIMEOUT,
            )?;
            let data = base64::decode(a["data"].as_str().unwrap_or(""))
                .map_err(|e| fetch_error(format!("{name}: {e}")))?;
            h.update(&data);
            out.write_all(&data)
                .map_err(|e| fetch_error(format!("cannot write {}: {e}", part.display())))?;
            offset += data.len() as u64;
            if a["eof"].as_bool().unwrap_or(true) || data.is_empty() {
                break;
            }
        }
        drop(out);
        let got: String = h.finalize().iter().map(|b| format!("{b:02x}")).collect();
        if !want_sha.is_empty() && got != want_sha {
            let _ = std::fs::remove_file(&part);
            return Err(fetch_error(format!(
                "{name} arrived corrupted (sha256 {} instead of {})",
                &got[..12],
                &want_sha[..want_sha.len().min(12)]
            )));
        }
        std::fs::rename(&part, &target)
            .map_err(|e| fetch_error(format!("cannot write {}: {e}", target.display())))?;
        written.push(target);
    }
    Ok(written)
}

/// Copy the run's configs (`dc.json`, `conn.json`, `exp.json` of its work directory) into `dir`.
pub fn fetch_configs(
    req: &Requester,
    run_id: &str,
    dir: &Path,
) -> Result<Vec<PathBuf>, BridgeError> {
    std::fs::create_dir_all(dir)
        .map_err(|e| fetch_error(format!("cannot create {}: {e}", dir.display())))?;
    let mut written = Vec::new();
    for name in ["dc.json", "conn.json", "exp.json"] {
        let mut data = Vec::new();
        let mut offset = 0u64;
        loop {
            let a = req.request(
                "file_read",
                json!({"run_id": run_id, "name": name, "offset": offset, "length": READ_CHUNK, "area": "configs"}),
                REQUEST_TIMEOUT,
            )?;
            let chunk = base64::decode(a["data"].as_str().unwrap_or(""))
                .map_err(|e| fetch_error(format!("{name}: {e}")))?;
            offset += chunk.len() as u64;
            data.extend_from_slice(&chunk);
            if a["eof"].as_bool().unwrap_or(true) || chunk.is_empty() {
                break;
            }
        }
        let target = dir.join(name);
        std::fs::write(&target, &data)
            .map_err(|e| fetch_error(format!("cannot write {}: {e}", target.display())))?;
        written.push(target);
    }
    Ok(written)
}

/// Fetch a run of the host into `dir` over a session of its own (Runs › Remote runs): the
/// results, and with `configs` the run's configs into `dir/configs/`. Blocking.
pub fn fetch_run(
    spec: &super::RemoteSpec,
    run_id: &str,
    dir: &Path,
    configs: bool,
) -> Result<Vec<PathBuf>, String> {
    let client = control_session(spec)?;
    let req = client.requester();
    let mut out = Vec::new();
    std::fs::create_dir_all(dir).map_err(|e| format!("cannot create {}: {e}", dir.display()))?;
    if configs {
        out.extend(fetch_configs(&req, run_id, &dir.join("configs")).map_err(|e| e.message)?);
    }
    let files = fetch_results(&req, run_id, dir).map_err(|e| format!("{} {}", e.message, e.hint));
    let mut client = client;
    client.shutdown(Duration::from_secs(2));
    out.extend(files?);
    Ok(out)
}

/// A plain bridge session on the host, once it is ready. Blocking.
pub fn control_session(spec: &super::RemoteSpec) -> Result<crate::bridge::BridgeClient, String> {
    use crate::bridge::{BridgeClient, BridgeEvent, BridgeMsg, BridgeSpec};
    let bridge = BridgeSpec {
        python: PathBuf::new(),
        repo: spec.repo.clone(),
        remote: Some(spec.clone()),
        remote_args: Vec::new(),
    };
    let client = BridgeClient::spawn(&bridge, std::sync::Arc::new(|| {}))?;
    let deadline = std::time::Instant::now() + Duration::from_secs(60);
    let mut stderr = Vec::new();
    while std::time::Instant::now() < deadline {
        for m in client.poll() {
            match m {
                BridgeMsg::Event(ev, _) if matches!(*ev, BridgeEvent::Ready { .. }) => {
                    return Ok(client)
                }
                BridgeMsg::Stderr(l) => stderr.push(l),
                BridgeMsg::Exited(code) => {
                    let e = super::ssh_errors::error_for(
                        code,
                        &stderr.join(
                            "
",
                        ),
                        &spec.target,
                    );
                    return Err(format!("{} – {}", e.message, e.hint));
                }
                _ => {}
            }
        }
        std::thread::sleep(Duration::from_millis(30));
    }
    Err(format!(
        "the bridge on {} did not start within 60 s",
        spec.target.label()
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_plain_names_are_fetched_and_local_files_are_kept() {
        for ok in ["results.json", "phase1_train_loss.csv", "a-b.c"] {
            assert!(allowed_name(ok), "{ok}");
        }
        for bad in [
            "",
            "../x",
            "a/b",
            ".hidden",
            "manifest.json",
            "nerlworld_console.log",
            "a b",
            &"x".repeat(129),
        ] {
            assert!(!allowed_name(bad), "{bad:?}");
        }
    }
}
