//! Round-trips every Nerlnet JSON document shipped in the repository
//! (`inputJsonsFiles/` and `examples/`) through the data model, plus the frozen
//! legacy (OpenNN style) configuration files kept as fixtures in
//! `src_erl/NerlnetApp/test/data/legacy_models/` (NerlPlanner generated, so they
//! also cover the legacy import and NerlPlanner's `model_sha` keys).

use nerl_model::project::{detect_kind, DocKind};
use nerl_model::worker::{sha_of_object, Worker};
use nerl_model::{ConnectionMap, DistributedConfig, Experiment};
use serde_json::Value;
use std::path::{Path, PathBuf};

fn repo_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..").canonicalize().unwrap()
}

const LEGACY_FIXTURES: &str = "src_erl/NerlnetApp/test/data/legacy_models";

fn json_files() -> Vec<PathBuf> {
    json_files_in(&["inputJsonsFiles", "examples"])
}

fn json_files_in(dirs: &[&str]) -> Vec<PathBuf> {
    fn walk(dir: &Path, out: &mut Vec<PathBuf>) {
        let Ok(rd) = std::fs::read_dir(dir) else { return };
        for e in rd.flatten() {
            let p = e.path();
            if p.is_dir() {
                walk(&p, out);
            } else if p.extension().is_some_and(|e| e == "json") {
                out.push(p);
            }
        }
    }
    let mut out = Vec::new();
    for d in dirs {
        walk(&repo_root().join(d), &mut out);
    }
    out.sort();
    out
}

struct Doc {
    path: PathBuf,
    kind: DocKind,
    original: Value,
}

fn docs() -> Vec<Doc> {
    docs_of(json_files())
}

/// Repository documents and the legacy fixtures.
fn docs_with_legacy_fixtures() -> Vec<Doc> {
    let mut d = docs();
    d.extend(docs_of(json_files_in(&[LEGACY_FIXTURES])));
    d
}

fn docs_of(files: Vec<PathBuf>) -> Vec<Doc> {
    files
        .into_iter()
        .filter_map(|path| {
            let text = std::fs::read_to_string(&path).ok()?;
            let original: Value = serde_json::from_str(&text).ok()?;
            let name = path.file_name()?.to_string_lossy().to_string();
            let kind = detect_kind(&name, &original)?;
            Some(Doc { path, kind, original })
        })
        .collect()
}

fn export(kind: DocKind, v: &Value, detach: bool) -> Value {
    let text = match kind {
        DocKind::Dc => {
            let (mut dc, _) = DistributedConfig::from_value(v).unwrap();
            if detach {
                for w in &mut dc.workers {
                    w.model.detach();
                }
            }
            dc.to_json_string(true)
        }
        DocKind::Conn => ConnectionMap::from_value(v).unwrap().to_json_string(),
        DocKind::Exp => Experiment::from_value(v).unwrap().to_json_string(),
        DocKind::Worker => {
            let mut w = Worker::from_value(v).unwrap();
            if detach {
                w.detach();
            }
            w.to_json_string(true)
        }
    };
    serde_json::from_str(&text).expect("exported JSON parses")
}

#[test]
fn repository_has_documents_of_every_kind() {
    let d = docs();
    for k in [DocKind::Dc, DocKind::Conn, DocKind::Exp, DocKind::Worker] {
        assert!(d.iter().any(|x| x.kind == k), "no {k:?} documents found");
    }
    assert!(d.len() >= 100, "expected the repository examples, found {}", d.len());
}

/// Load → export must preserve every key and value (order-insensitive).
#[test]
fn every_document_roundtrips_semantically() {
    let mut failures = Vec::new();
    for d in docs_with_legacy_fixtures() {
        let out = export(d.kind, &d.original, false);
        if out != d.original {
            failures.push(d.path.display().to_string());
        }
    }
    assert!(failures.is_empty(), "documents changed on round-trip:\n{}", failures.join("\n"));
}

/// Exporting twice is stable, and regenerated (non-pristine) workers keep
/// every non-documentation key of the original.
#[test]
fn regenerated_workers_keep_all_fields() {
    for d in docs_with_legacy_fixtures() {
        let once = export(d.kind, &d.original, true);
        let twice = export(d.kind, &once, true);
        assert_eq!(once, twice, "{} is not stable", d.path.display());
        let models: Vec<(&Value, &Value)> = match d.kind {
            DocKind::Worker => vec![(&d.original, &once)],
            DocKind::Dc => {
                let orig_by_name = |v: &Value, name: &str| -> Value {
                    let sha = v["workers"].as_array().unwrap().iter().find(|w| w["name"] == name).unwrap()["model_sha"].clone();
                    v["model_sha"][sha.as_str().unwrap()].clone()
                };
                for w in d.original["workers"].as_array().unwrap() {
                    let name = w["name"].as_str().unwrap();
                    let (a, b) = (orig_by_name(&d.original, name), orig_by_name(&once, name));
                    check_superset(&a, &b, &d.path);
                }
                vec![]
            }
            _ => vec![],
        };
        for (a, b) in models {
            check_superset(a, b, &d.path);
        }
    }
}

fn check_superset(orig: &Value, regen: &Value, path: &Path) {
    let (o, r) = (orig.as_object().unwrap(), regen.as_object().unwrap());
    for (k, v) in o {
        if k.starts_with("_doc_") {
            continue;
        }
        if k == "lossArgs:" {
            assert_eq!(r.get("lossArgs"), Some(v), "{}: legacy lossArgs: not mapped", path.display());
            continue;
        }
        let rv = r.get(k).unwrap_or_else(|| panic!("{}: key '{k}' lost on regeneration", path.display()));
        let same = rv == v || nerl_model::pyjson::scalar_to_string(rv) == nerl_model::pyjson::scalar_to_string(v);
        let infra_canon = k == "infraType" && v == "2" && rv == "torch";
        assert!(same || infra_canon, "{}: '{k}' changed {v} -> {rv}", path.display());
    }
}

/// `model_sha` keys computed by NerlPlanner (Python < 3.12 OrderedDict repr)
/// are reproduced exactly.
#[test]
fn model_sha_matches_nerlplanner() {
    let mut matched = 0;
    for d in docs_with_legacy_fixtures().into_iter().filter(|d| d.kind == DocKind::Dc) {
        for (sha, model) in d.original["model_sha"].as_object().unwrap() {
            if sha_of_object(model.as_object().unwrap()) == *sha {
                matched += 1;
                // and the model reports the same key when loaded
                let w = Worker::from_value_with_sha(model, Some(sha)).unwrap();
                assert_eq!(&w.sha(), sha);
            }
        }
    }
    assert!(matched >= 10, "only {matched} planner-generated model_sha keys reproduced");
}

/// A DC exported by NerlDesigner is byte-identical to NerlPlanner's output
/// for files generated by the planner.
#[test]
fn planner_generated_files_are_byte_identical() {
    let path = repo_root().join("inputJsonsFiles/debug/dc_debug_synt.json");
    let text = std::fs::read_to_string(&path).unwrap();
    let (dc, warnings) = DistributedConfig::from_json_str(&text).unwrap();
    assert!(warnings.is_empty());
    assert_eq!(dc.to_json_string(true).trim_end(), text.trim_end());
}

/// Validate every repository document (DCs alone; connection maps and
/// experiments against the DC with the same name suffix) and return the
/// errors as `file: message`.
fn repository_errors() -> Vec<String> {
    use nerl_model::validate::{validate_collaborations, validate_conn, validate_dc, validate_exp, Severity};
    let all = docs();
    let suffix = |p: &Path| p.file_name().unwrap().to_string_lossy().split_once('_').map(|x| x.1).unwrap_or("").to_string();
    let dcs: Vec<(String, PathBuf, DistributedConfig)> = all
        .iter()
        .filter(|d| d.kind == DocKind::Dc)
        .map(|d| (suffix(&d.path), d.path.clone(), DistributedConfig::from_value(&d.original).unwrap().0))
        .collect();
    let find_dc = |p: &Path| -> Option<&DistributedConfig> {
        let s = suffix(p);
        // same folder first, then any folder
        dcs.iter()
            .find(|(x, dp, _)| *x == s && dp.parent() == p.parent())
            .or_else(|| dcs.iter().find(|(x, _, _)| *x == s))
            .map(|(_, _, dc)| dc)
    };
    let mut out = Vec::new();
    let mut push = |p: &Path, issues: Vec<nerl_model::Issue>| {
        for i in issues.into_iter().filter(|i| i.severity == Severity::Error) {
            out.push(format!("{}: {}", p.strip_prefix(repo_root()).unwrap_or(p).display(), i.message));
        }
    };
    for (_, p, dc) in &dcs {
        let mut v = validate_dc(dc);
        v.extend(validate_collaborations(dc, None));
        push(p, v);
    }
    for d in &all {
        match d.kind {
            DocKind::Conn => {
                if let Some(dc) = find_dc(&d.path) {
                    push(&d.path, validate_conn(&ConnectionMap::from_value(&d.original).unwrap(), dc));
                }
            }
            DocKind::Exp => {
                let e = Experiment::from_value(&d.original).unwrap();
                push(&d.path, validate_exp(&e, find_dc(&d.path)));
            }
            _ => {}
        }
    }
    out
}

/// Every repository file loads without errors, except known, genuinely broken ones.
#[test]
fn repository_documents_validate() {
    let errors = repository_errors();
    for e in &errors {
        println!("{e}");
    }
    // exp_synt_8d_8w_2c_4s_4r.json: phase types "training1"/"training2" (the API
    // server asserts training|prediction) and a duplicated phase name.
    let known = ["exp_synt_8d_8w_2c_4s_4r.json"];
    let unexpected: Vec<&String> = errors.iter().filter(|e| !known.iter().any(|k| e.contains(k))).collect();
    assert!(
        unexpected.is_empty(),
        "unexpected validation errors:\n{}",
        unexpected.iter().map(|s| s.as_str()).collect::<Vec<_>>().join("\n")
    );
}
