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
    /// The main server connection is SSH: the API endpoint must be on that host, not here.
    pub remote: Option<RemoteEnv<'a>>,
}

/// The SSH host of the main server (remote controller).
pub struct RemoteEnv<'a> {
    /// `user@host[:port]`.
    pub label: &'a str,
    /// The host's IPv4 addresses from the Doctor's probe; `None` until it ran.
    pub ips: Option<&'a [String]>,
    /// The dataset is read on the host (`csv_location: remote`): it need not exist here.
    pub dataset_on_host: bool,
}

/// The CSV path the run will use: the override when set, else the
/// experiment's `csvFilePath` resolved like the API server does (`~`, `$VARS`,
/// relative to the experiment file's folder, then the workspace, then the
/// working directory; see `nerl_model::data_path`).
pub fn effective_csv(
    set: &ConfigSet,
    override_path: Option<&Path>,
    workspace: Option<&Path>,
) -> Option<PathBuf> {
    if let Some(p) = override_path {
        return Some(p.to_path_buf());
    }
    let exp = set.exp.as_ref()?;
    nerl_model::data_path::resolve_csv(&exp.value.csv_file_path, exp.path.parent(), workspace)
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
        // NerlWorld hosts the main server's API endpoint (the Python ApiServer):
        // its receiver binds to the IP of the device that hosts it, so the main
        // server and its API endpoint must be on this machine.
        match dc.api_device().and_then(|i| dc.devices.get(i)) {
            None => add(
                Error,
                "DC",
                "the main server's API endpoint is not placed on a device".into(),
                "Place the main server on the device that runs NerlWorld (Setup → Devices); its API endpoint moves with it.",
            ),
            Some(dev) if env.remote.is_some() => {
                let r = env.remote.as_ref().expect("checked above");
                let ip = dev.ipv4.trim();
                match r.ips {
                    Some(ips) if ip != "127.0.0.1" && !ips.iter().any(|l| l == ip) => add(
                        Error,
                        "HOST",
                        format!(
                            "the main server runs on {} over SSH, but the API endpoint is on device '{}' ({ip}), not an address of that host ({})",
                            r.label,
                            dev.name,
                            ips.join(", ")
                        ),
                        "Set that device's IPv4 to the host's address, or point the main server connection at that device.",
                    ),
                    Some(_) => {}
                    None => add(
                        Info,
                        "HOST",
                        format!(
                            "the main server and its API endpoint run on {} over SSH; whether {ip} is its address is checked by the Doctor and at run time",
                            r.label
                        ),
                        "Run the Doctor to check the main server host.",
                    ),
                }
            }
            Some(dev) => {
                let ip = dev.ipv4.trim();
                if ip != "127.0.0.1"
                    && !env.local_ips.is_empty()
                    && !env.local_ips.iter().any(|l| l == ip)
                {
                    add(
                        Error,
                        "HOST",
                        format!(
                            "the main server and its API endpoint must be on this machine, but the API endpoint is on device '{}' ({ip}) and this machine's IPs are {}",
                            dev.name,
                            env.local_ips.join(", ")
                        ),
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
    let on_host = env.remote.as_ref().is_some_and(|r| r.dataset_on_host);
    match env.csv_path {
        Some(p) if on_host && !p.is_file() => add(
            Info,
            "CSV",
            format!("the dataset is read on the main server host: {}", p.display()),
            "",
        ),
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
                    nerl_theme::text::thousands(info.rows),
                    info.columns
                ),
                "",
            );
        } else {
            add(
                Info,
                "CSV",
                format!(
                    "{} rows × {} columns",
                    nerl_theme::text::thousands(info.rows),
                    info.columns
                ),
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

    /// A relative csvFilePath is found next to the experiment file whatever
    /// the working directory is.
    #[test]
    fn relative_csv_follows_the_experiment_folder() {
        let tmp = tempfile::tempdir().unwrap();
        let exp_dir = tmp.path().join("examples/local");
        std::fs::create_dir_all(exp_dir.join("data")).unwrap();
        std::fs::write(exp_dir.join("data/train.csv"), "1,2\n").unwrap();
        let mut set = example_set();
        let exp = set.exp.as_mut().unwrap();
        exp.path = exp_dir.join("exp_local.json");
        exp.value.csv_file_path = "data/train.csv".into();
        assert!(
            !Path::new("data/train.csv").exists(),
            "the test cwd must not have it"
        );
        assert_eq!(
            effective_csv(&set, None, None),
            Some(exp_dir.join("data/train.csv"))
        );
        // the workspace root is the second base
        std::fs::remove_file(exp_dir.join("data/train.csv")).unwrap();
        std::fs::create_dir_all(tmp.path().join("data")).unwrap();
        std::fs::write(tmp.path().join("data/train.csv"), "1,2\n").unwrap();
        assert_eq!(
            effective_csv(&set, None, Some(tmp.path())),
            Some(tmp.path().join("data/train.csv"))
        );
        // the override wins
        let o = Path::new("/x/o.csv");
        assert_eq!(
            effective_csv(&set, Some(o), Some(tmp.path())),
            Some(o.to_path_buf())
        );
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
                remote: None,
            },
        );
        assert!(find(&f, "must be on this machine").is_some(), "{f:?}");
        assert!(find(&f, "dataset not found").is_some());
    }

    /// With the main server on an SSH host, the API endpoint must be one of
    /// that host's addresses (known after the Doctor's probe), not this computer's.
    #[test]
    fn remote_controller_checks_the_host_addresses() {
        let mut set = example_set();
        let dc = &mut set.dc.as_mut().unwrap().value;
        let api = dc.api_device().unwrap();
        dc.devices[api].ipv4 = "10.0.0.5".into();
        let ips = vec!["192.168.1.5".to_string()];
        let repo = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let run = |remote_ips: Option<&[String]>| {
            check(
                &set,
                &ExecEnv {
                    local_ips: &ips,
                    csv_path: None,
                    csv: None,
                    repo: &repo,
                    remote: Some(RemoteEnv {
                        label: "pi@gpu-box",
                        ips: remote_ips,
                        dataset_on_host: false,
                    }),
                },
            )
        };
        let unknown = run(None);
        assert!(
            find(&unknown, "must be on this machine").is_none(),
            "{unknown:?}"
        );
        assert!(find(&unknown, "checked by the Doctor").is_some());
        let host = vec!["127.0.0.1".to_string(), "10.0.0.5".to_string()];
        let ok = run(Some(&host));
        assert!(find(&ok, "API endpoint").is_none(), "{ok:?}");
        let other = vec!["10.0.0.9".to_string()];
        let bad = run(Some(&other));
        assert!(
            find(&bad, "not an address of that host").is_some(),
            "{bad:?}"
        );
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
                remote: None,
            },
        );
        assert!(find(&f, "needs samples 0..10000").is_some(), "{f:?}");
        assert!(find(&f, "do not fit uint8").is_some());
        assert!(find(&f, "must be on this machine").is_none()); // x.x.x.x is "local" in this fake env
    }
}
