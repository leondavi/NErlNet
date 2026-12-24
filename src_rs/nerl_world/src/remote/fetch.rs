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
