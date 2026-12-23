//! Execution-level checks that `nerl_model` cannot know about: this host's
//! IP addresses, the dataset on disk, torch artifacts, wire types vs data.
//! Each finding carries a suggested fix.

use super::csv_info::CsvInfo;
use super::{ConfigSet, Finding};
use nerl_model::Severity::{self, Error, Info, Warning};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

/// What the checks need to know about the environment.
pub struct ExecEnv<'a> {
    /// IPv4 addresses of this machine.
    pub local_ips: &'a [String],
    /// The CSV that will be used (override or `csvFilePath`).
    pub csv_path: Option<&'a Path>,
    /// Result of scanning that CSV, when available.
    pub csv: Option<&'a CsvInfo>,
    /// Repository root (relative torch `pt_path`s are resolved against it).
    pub repo: &'a Path,
}

/// The CSV path the run will use: the override when set, else the experiment's `csvFilePath`.
pub fn effective_csv(set: &ConfigSet, override_path: Option<&Path>) -> Option<PathBuf> {
    if let Some(p) = override_path {
        return Some(p.to_path_buf());
    }
    let p = set.exp.as_ref()?.value.csv_file_path.trim().to_string();
    (!p.is_empty()).then(|| PathBuf::from(p))
}

fn parse_u64(s: &str) -> Option<u64> {
    s.trim().parse().ok()
}

/// Run all execution checks.
pub fn check(set: &ConfigSet, env: &ExecEnv) -> Vec<Finding> {
    let mut out = Vec::new();
    let mut add = |sev: Severity, doc: &'static str, msg: String, hint: &str| {
        out.push(Finding::new(sev, doc, msg, hint))
    };

    if let Some(dc) = set.dc.as_ref().map(|d| &d.value) {
        // The ApiServer receiver binds to the apiServer device IP: it must be this machine.
        match dc.device_of("apiServer").and_then(|i| dc.devices.get(i)) {
            None => add(
                Error,
                "DC",
                "no device hosts the 'apiServer' entity".into(),
                "Assign apiServer to the device that runs NerlWorld (Setup → Devices).",
            ),
            Some(dev) => {
                let ip = dev.ipv4.trim();
                if ip != "127.0.0.1"
                    && !env.local_ips.is_empty()
                    && !env.local_ips.iter().any(|l| l == ip)
                {
                    add(
                        Error,
                        "HOST",
                        format!("apiServer runs on device '{}' ({ip}) but this machine's IPs are {}", dev.name, env.local_ips.join(", ")),
                        "Set that device's IPv4 to this computer's address, or run NerlWorld on that device.",
                    );
                }
            }
        }
        if dc.device_of("mainServer").is_none() {
            add(
                Error,
                "DC",
                "no device hosts the 'mainServer' entity".into(),
                "Assign mainServer to a device (Setup → Devices).",
            );
        }
        // Two entities on one device must not share a port.
        for dev in &dc.devices {
            let mut ports: HashMap<String, String> = HashMap::new();
            for e in &dev.entities {
                if let Some(port) = dc.entity_port(e) {
                    if let Some(other) = ports.insert(port.clone(), e.clone()) {
                        add(
                            Error,
                            "DC",
                            format!(
                                "'{other}' and '{e}' both use port {port} on device '{}'",
                                dev.name
                            ),
                            "Give each entity on a device its own port.",
                        );
                    }
                }
            }
            if dev
                .entities
                .iter()
                .any(|e| dc.entity_port(e).as_deref() == Some("8484"))
            {
                add(
                    Error,
                    "DC",
                    format!(
                        "an entity on '{}' uses port 8484, reserved for the Nerlnet initiator",
                        dev.name
                    ),
                    "Pick another port.",
                );
            }
        }
        // Torch artifacts must exist locally (ApiServer uploads them).
        for w in &dc.workers {
            let pt = w.model.torch.pt_path.trim();
            if w.model.is_torch() && !pt.is_empty() {
                let p = Path::new(pt);
                let resolved = if p.is_absolute() {
                    p.to_path_buf()
                } else {
                    env.repo.join(p)
                };
                if !resolved.is_file() {
                    add(
                        Error,
                        "DC",
                        format!(
                            "worker '{}': torch model {} not found",
                            w.name,
                            resolved.display()
                        ),
                        "Generate the TorchScript file (see the example notebook) or fix the TorchScript file path.",
                    );
                }
            }
        }
    }

    if let (Some(dc), Some(exp)) = (
        set.dc.as_ref().map(|d| &d.value),
        set.exp.as_ref().map(|e| &e.value),
    ) {
        if dc.settings.batch_size.trim() != exp.batch_size.text.trim() {
            add(
                Error,
                "EXP",
                format!(
                    "Batch size differs: distributed config {} vs experiment {}",
                    dc.settings.batch_size, exp.batch_size.text
                ),
                "ApiServer refuses to start: use the same batch size (Setup → Dataset & batches).",
            );
        }
    }

    // Dataset checks.
    match env.csv_path {
        None => add(Error, "CSV", "no dataset CSV configured".into(), "Set csvFilePath (or a CSV override) in Setup → Dataset."),
        Some(p) if !p.is_file() => add(
            Error,
            "CSV",
            format!("dataset not found: {}", p.display()),
            "Download it (ApiServer.download_dataset) or point the CSV override to an existing file.",
        ),
        Some(_) => {}
    }
    if let (Some(info), Some(exp)) = (env.csv, set.exp.as_ref().map(|e| &e.value)) {
        let features = parse_u64(&exp.num_of_features).unwrap_or(0) as usize;
        let labels = parse_u64(&exp.num_of_labels).unwrap_or(0) as usize;
        if features + labels > 0 && info.columns != features + labels {
            add(
                Warning,
                "CSV",
                format!(
                    "CSV has {} columns but numOfFeatures + numOfLabels = {}",
                    info.columns,
                    features + labels
                ),
                "Check numOfFeatures / numOfLabels against the dataset.",
            );
        }
        let batch = parse_u64(&exp.batch_size.text).unwrap_or(0);
        for phase in &exp.phases {
            for piece in &phase.pieces {
                let start = parse_u64(&piece.starting_sample).unwrap_or(0);
                let need = start + parse_u64(&piece.num_of_batches).unwrap_or(0) * batch;
                if need > info.rows {
                    add(
                        Error,
                        "EXP",
                        format!(
                            "{} / {}: needs samples {start}..{need} but the CSV has {} rows",
                            phase.name, piece.source_name, info.rows
                        ),
                        "Lower the number of batches or the starting sample.",
                    );
                }
                if let Some(t) = &piece.nerltensor_type {
                    if !info.fits_integer_type(t) {
                        add(
                            Warning,
                            "EXP",
                            format!(
                                "{} / {}: dataset values ({:.3}..{:.3}{}) do not fit {t}",
                                phase.name,
                                piece.source_name,
                                info.min,
                                info.max,
                                if info.all_integer { "" } else { ", fractional" }
                            ),
                            "Use float/float16/bfloat16, or quantize the dataset first.",
                        );
                    }
                }
            }
        }
        if info.has_header {
            add(
                Info,
                "CSV",
                format!(
                    "{} rows × {} columns (with header)",
                    info.rows, info.columns
                ),
                "",
            );
        } else {
            add(
                Info,
                "CSV",
                format!("{} rows × {} columns", info.rows, info.columns),
                "",
            );
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::tests::example_set;

    fn find<'a>(f: &'a [Finding], needle: &str) -> Option<&'a Finding> {
        f.iter().find(|x| x.message.contains(needle))
    }

    #[test]
    fn flags_non_local_api_server_and_missing_csv() {
        let set = example_set();
        let ips = vec!["192.168.1.5".to_string()];
        let missing = Path::new("/definitely/not/here.csv");
        let repo = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let f = check(
            &set,
            &ExecEnv {
                local_ips: &ips,
                csv_path: Some(missing),
                csv: None,
                repo: &repo,
            },
        );
        assert!(find(&f, "apiServer runs on device").is_some(), "{f:?}");
        assert!(find(&f, "dataset not found").is_some());
    }

    #[test]
    fn checks_rows_and_integer_wire_types() {
        let mut set = example_set();
        set.exp.as_mut().unwrap().value.phases[0].pieces[0].nerltensor_type = Some("uint8".into());
        let info = CsvInfo {
            path: "x.csv".into(),
            rows: 1000,
            columns: 8,
            has_header: false,
            min: -1.0,
            max: 3.5,
            all_integer: false,
            size_bytes: 0,
        };
        let ips = vec!["x.x.x.x".to_string()];
        let repo = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let f = check(
            &set,
            &ExecEnv {
                local_ips: &ips,
                csv_path: None,
                csv: Some(&info),
                repo: &repo,
            },
        );
        assert!(find(&f, "needs samples 0..10000").is_some(), "{f:?}");
        assert!(find(&f, "do not fit uint8").is_some());
        assert!(find(&f, "apiServer runs on").is_none()); // x.x.x.x is "local" in this fake env
    }
}
