//! User-facing text must use friendly terms, not internal JSON keys.
//!
//! Scans the string literals of NerlDesigner and NerlWorld (outside tests and
//! comments) that read as sentences (contain a space) for raw keys such as
//! `lr`, `pt_path` or `model_sha`. Tooltips may name the key on a line that
//! starts with "JSON key:" (the labels layer's convention).

use std::path::{Path, PathBuf};

/// Internal keys that must never appear in a sentence shown to the user.
const RAW_KEYS: &[&str] = &[
    "lr",
    "pt_path",
    "model_sha",
    "infraType",
    "nerltensorType",
    "distributedSystemType",
    "distributedSystemToken",
    "distributedSystemArgs",
    "onnx_path",
    "batchSize",
    "numOfBatches",
    "startingSample",
    "torch_model_spec",
    "train_params",
    "lossMethod",
    "layersSizes",
];

fn rust_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(dir).unwrap().flatten() {
        let p = e.path();
        if p.is_dir() {
            rust_files(&p, out);
        } else if p.extension().is_some_and(|x| x == "rs") {
            out.push(p);
        }
    }
}

/// String literals of one line (no raw strings; good enough for UI text).
fn literals(line: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur: Option<String> = None;
    let mut esc = false;
    for ch in line.chars() {
        match cur.as_mut() {
            Some(s) if esc => {
                s.push('\\');
                s.push(ch);
                esc = false;
            }
            Some(_) if ch == '\\' => esc = true,
            Some(_) if ch == '"' => out.push(cur.take().unwrap()),
            Some(s) => s.push(ch),
            None if ch == '"' => cur = Some(String::new()),
            None => {}
        }
    }
    out
}

/// `key` as a whole word (not part of an identifier or a dotted path).
fn has_word(text: &str, key: &str) -> bool {
    let is_ident = |c: char| c.is_ascii_alphanumeric() || c == '_' || c == '.';
    text.match_indices(key).any(|(i, _)| {
        let before = text[..i].chars().next_back();
        let after = text[i + key.len()..].chars().next();
        !before.is_some_and(is_ident) && !after.is_some_and(is_ident)
    })
}

/// Raw keys in a user-facing literal (none for bare keys, ids and "JSON key:" lines).
fn offending(lit: &str) -> Vec<&'static str> {
    if !lit.contains(' ') {
        return Vec::new(); // a key, an id or a format fragment
    }
    let shown: Vec<&str> = lit.split("\\n").filter(|l| !l.trim_start().starts_with("JSON key")).collect();
    let shown = shown.join(" ");
    RAW_KEYS.iter().copied().filter(|k| has_word(&shown, k)).collect()
}

#[test]
fn detector_works() {
    assert_eq!(offending("libtorch · adam · lr 0.001"), vec!["lr"]);
    assert_eq!(offending("Set startingSample so pieces line up"), vec!["startingSample"]);
    assert!(offending("lr").is_empty(), "bare keys are map keys, not text");
    assert!(offending("Learning rate of the optimizer\\nJSON key: lr").is_empty());
    assert_eq!(literals(r#"ui.label("a \"b\" lr c"); f("x")"#).len(), 2);
}

#[test]
fn ui_text_uses_friendly_terms() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut files = Vec::new();
    for krate in ["nerl_designer/src", "nerl_world/src"] {
        rust_files(&root.join(krate), &mut files);
    }
    let mut bad = Vec::new();
    for f in files {
        let text = std::fs::read_to_string(&f).unwrap();
        for (n, line) in text.lines().enumerate() {
            if line.contains("#[cfg(test)]") {
                break; // unit tests follow
            }
            if line.trim_start().starts_with("//") {
                continue;
            }
            for lit in literals(line) {
                let hits = offending(&lit);
                if !hits.is_empty() {
                    bad.push(format!("{}:{}: {hits:?} in \"{lit}\"", f.strip_prefix(&root).unwrap_or(&f).display(), n + 1));
                }
            }
        }
    }
    assert!(bad.is_empty(), "raw JSON keys in user-facing text (use nerl_model::labels):\n{}", bad.join("\n"));
}
