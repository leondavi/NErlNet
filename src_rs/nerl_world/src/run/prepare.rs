//! Preparing a run folder: apply the variant to copies of the configs, write
//! them under `<results>/<timestamp>_<experiment>[_<variant>]/configs/` and
//! start the reproducibility manifest.

use super::sweep::Variant;
use crate::buildinfo::{BuildInfo, NERLWORLD_VERSION};
use crate::config::federated::apply_json;
use crate::config::precision::{apply, estimate_wire};
use crate::config::{write_atomic, ConfigSet, Kind};
use crate::results::model::{Manifest, ManifestFile, ManifestPrecision};
use nerl_model::{DistributedConfig, Experiment};
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};

/// Everything the controller needs to start a run.
#[derive(Clone, Debug)]
pub struct PreparedRun {
    pub dir: PathBuf,
    /// DC, CONN, EXP copies actually sent to the cluster.
    pub configs: [PathBuf; 3],
    pub csv: Option<PathBuf>,
    pub experiment_name: String,
    pub variant: Variant,
    pub manifest: Manifest,
    /// The documents as used by the run (after the variant was applied).
    pub dc: DistributedConfig,
    pub exp: Experiment,
}

impl PreparedRun {
    /// A run folder written by [`prepare`], read back (reattaching to a detached remote run
    /// after NerlWorld was closed): its manifest and config copies.
    pub fn load(dir: &Path) -> Result<PreparedRun, String> {
        let text = std::fs::read_to_string(dir.join("manifest.json"))
            .map_err(|e| format!("cannot read {}: {e}", dir.join("manifest.json").display()))?;
        let manifest: Manifest =
            serde_json::from_str(&text).map_err(|e| format!("manifest.json is invalid: {e}"))?;
        let copy = |kind: &str| {
            manifest
                .configs
                .iter()
                .find(|f| f.kind == kind)
                .map(|f| dir.join(&f.copy))
                .ok_or_else(|| format!("the manifest lists no {kind} copy"))
        };
        let configs = [copy("dc")?, copy("conn")?, copy("exp")?];
        let set = ConfigSet::load(Some(&configs[0]), Some(&configs[1]), Some(&configs[2]));
        if let Some((k, e)) = set.load_errors.first() {
            return Err(format!("{}: {e}", k.label()));
        }
        let (Some(dc), Some(exp)) = (set.dc, set.exp) else {
            return Err("the run's configs could not be read".into());
        };
        Ok(PreparedRun {
            dir: dir.to_path_buf(),
            configs,
            csv: (!manifest.csv.is_empty()).then(|| PathBuf::from(&manifest.csv)),
            experiment_name: manifest.experiment_name.clone(),
            variant: Variant {
                label: manifest.variant.clone(),
                ..Default::default()
            },
            manifest,
            dc: dc.value,
            exp: exp.value,
        })
    }
}

/// Inputs of [`prepare`].
pub struct PrepareInput<'a> {
    pub set: &'a ConfigSet,
    pub results_root: &'a Path,
    pub experiment_name: &'a str,
    pub csv: Option<PathBuf>,
    pub variant: &'a Variant,
    pub sweep_id: &'a str,
    pub python: &'a Path,
    pub build: &'a BuildInfo,
}

pub fn sha256_hex(bytes: &[u8]) -> String {
    let mut h = Sha256::new();
    h.update(bytes);
    h.finalize().iter().map(|b| format!("{b:02x}")).collect()
}

fn unique_dir(root: &Path, base: &str) -> PathBuf {
    let mut dir = root.join(base);
    let mut n = 2;
    while dir.exists() {
        dir = root.join(format!("{base}-{n}"));
        n += 1;
    }
    dir
}

/// Apply the variant and write the run folder. Never modifies the user's files.
pub fn prepare(input: &PrepareInput) -> Result<PreparedRun, String> {
    let set = input.set;
    let (Some(dc_doc), Some(conn_doc), Some(exp_doc)) = (&set.dc, &set.conn, &set.exp) else {
        return Err("load a DC, a connection map and an experiment flow first (Setup tab)".into());
    };
    let mut dc = dc_doc.value.clone();
    let mut exp = exp_doc.value.clone();
    let applied = apply(&input.variant.precision, &mut exp, &mut dc);

    // Federated knobs are patched at the JSON level, then parsed back.
    let mut notes = applied.notes.clone();
    if !input.variant.fl.is_empty() {
        let mut dc_v = dc.to_value(dc_doc.documentation);
        let mut exp_v = exp.to_value();
        notes.extend(apply_json(&input.variant.fl, &mut dc_v, &mut exp_v));
        dc = DistributedConfig::from_value(&dc_v)
            .map_err(|e| format!("internal error re-reading the DC copy: {e}"))?
            .0;
        exp = Experiment::from_value(&exp_v)
            .map_err(|e| format!("internal error re-reading the experiment copy: {e}"))?;
    }
    let texts = [
        dc.to_json_string(dc_doc.documentation),
        conn_doc.value.to_json_string(),
        exp.to_json_string(),
    ];

    let name = if input.experiment_name.trim().is_empty() {
        exp.name.clone()
    } else {
        input.experiment_name.trim().to_string()
    };
    let stamp = chrono::Local::now().format("%Y%m%d-%H%M%S").to_string();
    let safe_name: String = name
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '-' {
                c
            } else {
                '_'
            }
        })
        .collect();
    let mut base = format!("{stamp}_{safe_name}");
    if input.variant.label != "baseline" {
        base.push('_');
        base.push_str(&input.variant.slug());
    }
    let dir = unique_dir(input.results_root, &base);
    let cfg_dir = dir.join("configs");
    std::fs::create_dir_all(&cfg_dir)
        .map_err(|e| format!("cannot create {}: {e}", cfg_dir.display()))?;

    let mut files = Vec::new();
    let mut paths = Vec::new();
    let mut all = Sha256::new();
    for (kind, text) in Kind::ALL.iter().zip(texts.iter()) {
        let src = set.path(*kind).map(Path::to_path_buf).unwrap_or_default();
        let fname = src
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_else(|| format!("{}run.json", kind.prefix()));
        let target = cfg_dir.join(&fname);
        write_atomic(&target, text)?;
        all.update(text.as_bytes());
        files.push(ManifestFile {
            kind: kind.short().to_lowercase(),
            source: src.display().to_string(),
            copy: format!("configs/{fname}"),
            sha256: sha256_hex(text.as_bytes()),
        });
        paths.push(target);
    }

    let estimate = estimate_wire(&exp, &dc);
    let dc_value = dc.to_value(false);
    let manifest = Manifest {
        nerlworld_version: NERLWORLD_VERSION.into(),
        nerlnet_version: input.build.nerlnet_version.clone(),
        git_commit: input.build.git_commit.clone(),
        git_dirty: input.build.git_dirty,
        host: input.build.host.clone(),
        os: input.build.os.clone(),
        python: input.python.display().to_string(),
        experiment_name: name.clone(),
        variant: input.variant.label.clone(),
        sweep_id: input.sweep_id.to_string(),
        created_at: chrono::Local::now().to_rfc3339(),
        finished_at: String::new(),
        status: "prepared".into(),
        duration_s: 0.0,
        configs: files,
        csv: input
            .csv
            .as_ref()
            .map(|p| p.display().to_string())
            .unwrap_or_default(),
        configs_hash: all.finalize().iter().map(|b| format!("{b:02x}")).collect(),
        precision: ManifestPrecision {
            label: applied.label(),
            wire_types: applied.wire_types.clone(),
            model_dtypes: applied.model_dtypes.clone(),
            notes: applied.notes.clone(),
            wire_bytes_estimate: estimate.bytes,
            samples: estimate.samples,
        },
        federated: if input.variant.fl.is_empty() {
            Value::Null
        } else {
            serde_json::to_value(&input.variant.fl).unwrap_or(Value::Null)
        },
        collaborations: dc_value
            .get("collaborations")
            .cloned()
            .unwrap_or(Value::Null),
        notes,
        errors: Vec::new(),
        partial_results: Vec::new(),
        controller: Value::Null,
    };
    crate::results::export::write_manifest(&dir, &manifest)?;
    Ok(PreparedRun {
        dir,
        configs: [paths[0].clone(), paths[1].clone(), paths[2].clone()],
        csv: input.csv.clone(),
        experiment_name: name,
        variant: input.variant.clone(),
        manifest,
        dc,
        exp,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::federated::FlPlan;
    use crate::config::precision::PrecisionPlan;
    use crate::config::tests::example_set;

    #[test]
    fn writes_copies_with_variant_and_manifest_without_touching_originals() {
        let set = example_set();
        let original = std::fs::read_to_string(set.path(Kind::Exp).unwrap()).unwrap();
        let tmp = tempfile::tempdir().unwrap();
        let variant = Variant::new(
            PrecisionPlan::uniform("float16", Some("float16")),
            FlPlan {
                partition_alpha: Some(0.5),
                ..Default::default()
            },
        );
        let build = BuildInfo {
            nerlnet_version: "9.9.9".into(),
            git_commit: "abc".into(),
            ..Default::default()
        };
        let run = prepare(&PrepareInput {
            set: &set,
            results_root: tmp.path(),
            experiment_name: "",
            csv: None,
            variant: &variant,
            sweep_id: "s1",
            python: Path::new("/usr/bin/python3"),
            build: &build,
        })
        .unwrap();
        assert!(run.dir.join("manifest.json").is_file());
        let exp_copy = std::fs::read_to_string(&run.configs[2]).unwrap();
        assert!(exp_copy.contains("\"float16\""));
        assert!(exp_copy.contains("\"partitioning\""));
        let dc_copy = std::fs::read_to_string(&run.configs[0]).unwrap();
        assert!(dc_copy.contains("\"model_dtype\""));
        assert_eq!(
            std::fs::read_to_string(set.path(Kind::Exp).unwrap()).unwrap(),
            original
        );

        let m = &run.manifest;
        assert_eq!(
            (
                m.nerlnet_version.as_str(),
                m.sweep_id.as_str(),
                m.status.as_str()
            ),
            ("9.9.9", "s1", "prepared")
        );
        assert_eq!(m.precision.label, "FP16");
        assert_eq!(m.configs.len(), 3);
        assert_eq!(m.configs[2].sha256, sha256_hex(exp_copy.as_bytes()));
        assert!(m.precision.wire_bytes_estimate > 0.0);
        assert_eq!(m.federated["partition_alpha"], 0.5);
        // The experiment name comes from the file when not overridden.
        assert_eq!(run.experiment_name, "synthetic_3_gaussians_torch_example");
        // A second prepare in the same second gets its own folder.
        let again = prepare(&PrepareInput {
            set: &set,
            results_root: tmp.path(),
            experiment_name: "",
            csv: None,
            variant: &variant,
            sweep_id: "s1",
            python: Path::new("/usr/bin/python3"),
            build: &build,
        })
        .unwrap();
        assert_ne!(again.dir, run.dir);
    }
}
