//! The example projects shipped with Nerlnet, and keeping them unchanged.
//!
//! A project opened from a bundled example folder is read-only: the first edit
//! or Save asks for a copy in the user's workspace (`~/.nerlnet/json` by
//! default, see [`nerl_model::user_dirs`]) and nothing is ever written into the
//! bundled folder ([`crate::state::State::save_to`] refuses it).

use nerl_model::Project;
use std::path::{Path, PathBuf};

/// The example folders listed on the Overview (title, folder relative to the
/// Nerlnet checkout). The first one is the beginner example of the docs and
/// the Quick Start.
pub const EXAMPLES: [(&str, &str); 9] = [
    ("Start here · single machine, 4 workers", "examples/local_single_machine"),
    ("Federated averaging (FedAvg) · single machine", "examples/local_single_machine/fedavg"),
    ("Image tiles with prediction fusion", "examples/tiles_fusion_synthetic"),
    ("Routing on a ring: ECMP vs shortest path", "examples/routing_ring"),
    ("libtorch · 1 source, 4 workers", "examples/torch/s1_w4_syntetic"),
    ("Synthetic 3-gaussians (debug, 1 device)", "inputJsonsFiles/debug"),
    ("MNIST vision (3 devices)", "inputJsonsFiles/vision"),
    ("Tiles MNIST (distributed)", "examples/tiles3_mnist_example"),
    ("Synthetic 8 devices", "examples/syntetic_norm/8DevicesTest"),
];

/// The listed examples that exist under `root` (title, folder).
pub fn listed(root: &Path) -> Vec<(String, PathBuf)> {
    EXAMPLES.iter().map(|(n, p)| (n.to_string(), root.join(p))).filter(|(_, p)| p.is_dir()).collect()
}

/// The folders whose content ships with Nerlnet: the whole `examples/` tree
/// and the listed examples kept elsewhere (`inputJsonsFiles/debug`, …).
fn bundled_roots(root: &Path) -> Vec<PathBuf> {
    let mut v = vec![root.join("examples")];
    v.extend(EXAMPLES.iter().filter(|(_, p)| !p.starts_with("examples/")).map(|(_, p)| root.join(p)));
    v
}

/// An absolute, symlink-free form of `p`, also for a folder that does not
/// exist yet (a save target): its nearest existing ancestor is resolved and
/// the remaining components are appended (`..` among them folded lexically).
fn real(p: &Path) -> PathBuf {
    let abs = if p.is_absolute() { p.to_path_buf() } else { std::env::current_dir().unwrap_or_default().join(p) };
    for a in abs.ancestors() {
        if let Ok(c) = std::fs::canonicalize(a) {
            let rest = abs.strip_prefix(a).unwrap_or(Path::new(""));
            return nerl_model::data_path::normalize(&c.join(rest));
        }
    }
    nerl_model::data_path::normalize(&abs)
}

/// The example `dir` belongs to: its Overview title, or its folder name for
/// another folder of the bundled examples. `None` for the user's own folders.
pub fn bundled_example(dir: &Path, root: Option<&Path>) -> Option<String> {
    let root = root.filter(|r| !r.as_os_str().is_empty())?;
    let d = real(dir);
    if !bundled_roots(root).iter().any(|b| d.starts_with(real(b))) {
        return None;
    }
    let listed = EXAMPLES.iter().find(|(_, p)| real(&root.join(p)) == d).map(|(n, _)| n.to_string());
    Some(listed.unwrap_or_else(|| folder_name(dir)))
}

fn folder_name(dir: &Path) -> String {
    dir.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_else(|| "example".into())
}

/// Folder name proposed for a copy of `example_dir` in `parent`:
/// `<example>_copy`, then `<example>_copy_2`, … (never an existing folder).
pub fn free_copy_name(example_dir: &Path, parent: &Path) -> String {
    let base = format!("{}_copy", folder_name(example_dir));
    if !parent.join(&base).exists() {
        return base;
    }
    (2..).map(|i| format!("{base}_{i}")).find(|n| !parent.join(n).exists()).expect("a free name")
}

/// A folder name the user typed: one path component, no hidden or parent names.
pub fn valid_folder_name(name: &str) -> Result<(), &'static str> {
    let n = name.trim();
    if n.is_empty() {
        Err("Give the copy a name")
    } else if n.starts_with('.') {
        Err("The name cannot start with a dot")
    } else if n.contains(['/', '\\', ':']) {
        Err("Use a plain name without / \\ or :")
    } else {
        Ok(())
    }
}

/// `true` when `dir` exists and holds files or folders (a copy there replaces files).
pub fn non_empty_dir(dir: &Path) -> bool {
    std::fs::read_dir(dir).map(|mut it| it.next().is_some()).unwrap_or(false)
}

/// Make a copy of an example project work from its new folder: a relative
/// `csvFilePath` that resolves inside the example folder becomes absolute, so
/// the copy keeps using the example's dataset without copying it.
pub fn rebase_for_copy(project: &mut Project, example_dir: &Path) {
    let Some(exp) = project.exp.as_mut() else { return };
    let raw = exp.csv_file_path.trim();
    if raw.is_empty() || Path::new(raw).is_absolute() || raw.starts_with('~') || raw.starts_with('$') {
        return;
    }
    if let Some(p) = nerl_model::data_path::resolve_csv(raw, Some(example_dir), None).filter(|p| p.exists()) {
        exp.csv_file_path = real(&p).display().to_string();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tmp(tag: &str) -> PathBuf {
        let d = std::env::temp_dir().join(format!("nerl_examples_{tag}_{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&d);
        std::fs::create_dir_all(&d).unwrap();
        d
    }

    /// The checkout's examples are bundled; the user's folders and the rest of
    /// `inputJsonsFiles` are not.
    #[test]
    fn bundled_examples_are_recognised() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let ex = root.join("examples/local_single_machine");
        assert_eq!(bundled_example(&ex, Some(&root)).as_deref(), Some("Start here · single machine, 4 workers"));
        assert_eq!(bundled_example(&root.join("examples/local_single_machine/fedavg"), Some(&root)).as_deref(), Some(EXAMPLES[1].0));
        // an unlisted folder of the examples tree: its folder name
        assert_eq!(bundled_example(&root.join("examples/torch"), Some(&root)).as_deref(), Some("torch"));
        assert_eq!(bundled_example(&root.join("inputJsonsFiles/debug"), Some(&root)).as_deref(), Some(EXAMPLES[5].0));
        assert_eq!(bundled_example(&root.join("inputJsonsFiles/Workers"), Some(&root)), None);
        let own = tmp("own");
        assert_eq!(bundled_example(&own, Some(&root)), None);
        assert_eq!(bundled_example(&ex, None), None);
        assert_eq!(bundled_example(&ex, Some(Path::new(""))), None);
        assert!(listed(&root).iter().any(|(n, _)| n == EXAMPLES[0].0));
    }

    /// A checkout reached through a symlink: folders that do not exist yet
    /// inside its examples (a copy's target) are still bundled, however the
    /// root and the target are spelled.
    #[cfg(unix)]
    #[test]
    fn new_folders_under_a_symlinked_checkout_are_bundled() {
        let base = tmp("symlinked");
        let checkout = base.join("data/NErlNet");
        std::fs::create_dir_all(checkout.join("examples/local_single_machine")).unwrap();
        std::fs::create_dir_all(base.join("home")).unwrap();
        let link = base.join("home/NErlNet");
        std::os::unix::fs::symlink(&checkout, &link).unwrap();
        for root in [&link, &checkout] {
            for target in [
                link.join("examples/local_single_machine_copy"),
                link.join("examples/new/deeper/copy"),
                checkout.join("examples/local_single_machine_copy"),
                link.join("examples/local_single_machine/../other_copy"),
                link.join("inputJsonsFiles/debug/sub"),
            ] {
                assert!(bundled_example(&target, Some(root)).is_some(), "{} under root {}", target.display(), root.display());
            }
            assert_eq!(bundled_example(&link.join("my_projects/copy"), Some(root)), None);
            assert_eq!(bundled_example(&link.join("examples/../my_copy"), Some(root)), None);
            assert_eq!(bundled_example(&base.join("home/elsewhere"), Some(root)), None);
        }
        // the save path refuses it as well
        let settings = crate::settings::Settings { nerlnet_root: link.display().to_string(), ..Default::default() };
        let mut st = crate::state::State::new(settings);
        let target = link.join("examples/local_single_machine_copy");
        assert!(st.save_to(&target).is_err());
        assert!(!target.exists() && !checkout.join("examples/local_single_machine_copy").exists());
    }

    #[test]
    fn copy_names_never_reuse_a_folder() {
        let parent = tmp("names");
        let ex = Path::new("/x/examples/local_single_machine");
        assert_eq!(free_copy_name(ex, &parent), "local_single_machine_copy");
        std::fs::create_dir_all(parent.join("local_single_machine_copy")).unwrap();
        assert_eq!(free_copy_name(ex, &parent), "local_single_machine_copy_2");
        std::fs::create_dir_all(parent.join("local_single_machine_copy_2")).unwrap();
        assert_eq!(free_copy_name(ex, &parent), "local_single_machine_copy_3");
        assert!(valid_folder_name("my copy").is_ok());
        assert!(valid_folder_name(" ").is_err());
        assert!(valid_folder_name("../up").is_err());
        assert!(valid_folder_name(".hidden").is_err());
        assert!(!non_empty_dir(&parent.join("local_single_machine_copy")));
        assert!(non_empty_dir(&parent));
    }

    /// An example opens read-only; saving into its folder is refused and
    /// leaves the files as they were; a copy elsewhere is saved and editable.
    #[test]
    fn examples_are_never_written() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let ex = root.join("examples/local_single_machine");
        let snapshot = |d: &Path| {
            let mut v: Vec<(PathBuf, Vec<u8>)> = std::fs::read_dir(d)
                .unwrap()
                .flatten()
                .filter(|e| e.path().is_file())
                .map(|e| (e.path(), std::fs::read(e.path()).unwrap()))
                .collect();
            v.sort();
            v
        };
        let before = snapshot(&ex);
        let settings = crate::settings::Settings { nerlnet_root: root.display().to_string(), ..Default::default() };
        let mut st = crate::state::State::new(settings);
        let (p, _) = Project::open_dir(&ex).unwrap();
        st.load_project(p, Some(ex.clone()));
        assert_eq!(st.read_only.as_deref(), Some(EXAMPLES[0].0));
        if let Some(e) = st.project.exp.as_mut() {
            e.name = "changed".into();
        }
        let err = st.save_to(&ex).unwrap_err();
        assert!(err.contains("bundled examples"), "{err}");
        assert_eq!(st.dir.as_deref(), Some(ex.as_path()));
        assert!(st.read_only.is_some() && st.dirty());
        assert_eq!(snapshot(&ex), before, "the example folder changed");
        let copy = tmp("copy").join("local_single_machine_copy");
        rebase_for_copy(&mut st.project, &ex);
        st.save_to(&copy).unwrap();
        assert_eq!(st.read_only, None);
        assert!(!st.dirty());
        assert_eq!(st.dir.as_deref(), Some(copy.as_path()));
        let (reopened, _) = Project::open_dir(&copy).unwrap();
        assert_eq!(reopened.exp.as_ref().unwrap().name, "changed");
        // the copy is the user's own project now
        st.load_project(reopened, Some(copy.clone()));
        assert_eq!(st.read_only, None);
    }

    #[test]
    fn copies_keep_the_example_dataset() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let ex = root.join("examples/local_single_machine");
        let (mut p, _) = Project::open_dir(&ex).unwrap();
        let before = p.exp.as_ref().unwrap().csv_file_path.clone();
        assert!(Path::new(&before).is_relative(), "{before}");
        rebase_for_copy(&mut p, &ex);
        let after = PathBuf::from(&p.exp.as_ref().unwrap().csv_file_path);
        if ex.join(&before).exists() {
            assert!(after.is_absolute() && after.exists(), "{}", after.display());
        } else {
            // the dataset is generated on demand: the path stays as written
            assert_eq!(after, PathBuf::from(before));
        }
    }
}
