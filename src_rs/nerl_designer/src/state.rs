//! Application state shared by every view.

use crate::layout_store::LayoutStore;
use crate::settings::Settings;
use crate::toasts::Toasts;
use nerl_model::routing::{self, Routing};
use nerl_model::{Issue, Project, Severity};
use std::path::{Path, PathBuf};

/// Top-level pages of the app.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum View {
    Home,
    Cluster,
    Config,
    Workers,
    Experiment,
    Validation,
    Run,
}

impl View {
    pub const ALL: [View; 7] = [View::Home, View::Cluster, View::Config, View::Workers, View::Experiment, View::Validation, View::Run];

    pub fn title(self) -> &'static str {
        match self {
            View::Home => "Overview",
            View::Cluster => "Cluster",
            View::Config => "Configuration",
            View::Workers => "Workers",
            View::Experiment => "Experiment",
            View::Validation => "Validation",
            View::Run => "Run",
        }
    }

    pub fn icon(self) -> &'static str {
        match self {
            View::Home => "\u{E2C2}",
            View::Cluster => "\u{EB58}",
            View::Config => "\u{E2F4}",
            View::Workers => "\u{E74E}",
            View::Experiment => "\u{E79E}",
            View::Validation => "\u{E182}",
            View::Run => "\u{E3D0}",
        }
    }

    pub fn hint(self) -> &'static str {
        match self {
            View::Home => "Project overview and quick actions",
            View::Cluster => "Visual cluster designer: devices, the main server, routers, sources, clients and links",
            View::Config => "Every field of the distributed config, as a form",
            View::Workers => "Design worker models for OpenNN and libtorch",
            View::Experiment => "Phases and source pieces of the experiment flow",
            View::Validation => "Problems found across all files",
            View::Run => "Build, run Nerlnet and launch Jupyter",
        }
    }
}

/// What is selected in the cluster designer / inspector.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub enum Selection {
    #[default]
    None,
    Settings,
    Device(usize),
    Entity(String),
    Worker(String),
    Link(String, String),
    /// A collaboration (index into `dc.collaborations`).
    Collab(usize),
}

/// The model edited by the worker designer.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ModelTarget {
    /// A worker of the DC (edits apply to the workers chosen in `scope`).
    Dc(String),
    /// A standalone `worker_*.json` file.
    File(usize),
}

pub struct State {
    pub project: Project,
    pub dir: Option<PathBuf>,
    pub view: View,
    pub selection: Selection,
    pub model_target: Option<ModelTarget>,
    pub layout: LayoutStore,
    pub settings: Settings,
    pub toasts: Toasts,
    /// Snapshot of the project as last saved (dirty tracking).
    pub saved: Project,
    issues: Vec<Issue>,
    issues_of: Option<Project>,
    routing: Option<std::sync::Arc<Routing>>,
    /// The routing inputs of `routing` (DC router entries and settings, conn).
    routing_of: Option<(serde_json::Value, serde_json::Value)>,
    /// Experiment phase/piece to scroll to after navigation.
    pub focus_phase: Option<(usize, Option<usize>)>,
    /// Ask the worker designer to switch tab (1 = architecture, 2 = training, …).
    pub request_worker_tab: Option<u8>,
    /// Ask the worker designer to open the template picker.
    pub open_templates: bool,
    /// Ask the experiment page to show a section (`dataset`, `split`,
    /// `phases`, `review`, `mapping`) or open Auto-plan (`autoplan`).
    pub experiment_request: Option<&'static str>,
    /// Ask the Configuration page to open and scroll to the advanced settings.
    pub reveal_advanced_settings: bool,
    /// Ask the collaboration inspector to scroll to its "Image tiles" editor.
    pub reveal_tiles: bool,
    /// With `reveal_advanced_settings`: the settings group to scroll to (`routing`).
    pub reveal_settings_group: Option<&'static str>,
    /// Destination of the canvas "Routes" overlay (`None`: overlay off).
    pub routes_to: Option<String>,
    /// Nerlnet hosts found on the LAN (shared by the toolbar window and the inspectors).
    pub discovery: crate::views::cluster::discover_panel::Discovery,
    /// A page asks the shell to run a command (Run in NerlWorld, Save, …).
    pub request_command: Option<crate::palette_cmd::Command>,
    /// The project is a bundled example (its title): read-only, edits are
    /// saved as a copy in the user's workspace (see [`crate::examples`]).
    pub read_only: Option<String>,
    /// Ask the shell to open the New cluster wizard (at this step, from 0).
    pub open_new_cluster: Option<usize>,
}

impl State {
    pub fn new(settings: Settings) -> State {
        let project = Project::new_default("nerlnet");
        State {
            saved: Project::default(),
            project,
            dir: None,
            view: View::Home,
            selection: Selection::None,
            model_target: None,
            layout: LayoutStore::default(),
            settings,
            toasts: Toasts::default(),
            issues: Vec::new(),
            issues_of: None,
            routing: None,
            routing_of: None,
            focus_phase: None,
            request_worker_tab: None,
            open_templates: false,
            experiment_request: None,
            reveal_advanced_settings: false,
            reveal_tiles: false,
            routes_to: None,
            request_command: None,
            reveal_settings_group: None,
            discovery: Default::default(),
            read_only: None,
            open_new_cluster: None,
        }
    }

    pub fn dirty(&self) -> bool {
        self.project != self.saved
    }

    /// Validation results, recomputed only when the project changed.
    pub fn issues(&mut self) -> &[Issue] {
        if self.issues_of.as_ref() != Some(&self.project) {
            self.issues = self.project.validate_in(self.dir.as_deref());
            self.issues_of = Some(self.project.clone());
        }
        &self.issues
    }

    /// Routing tables and messages of the cluster (`nerl_model::routing`),
    /// recomputed only when the router entries, the settings or the
    /// connection map changed. `None` without a DC.
    pub fn routing(&mut self) -> Option<std::sync::Arc<Routing>> {
        let dc = self.project.dc.as_ref()?;
        let conn = self.project.conn.as_ref().map(|c| c.to_value()).unwrap_or_else(|| serde_json::json!({"connectionsMap": {}}));
        let key = (routing::dc_routing_value(dc), conn);
        if self.routing_of.as_ref() != Some(&key) || self.routing.is_none() {
            let r = routing::compute(&routing::conn_edges(&key.1), &key.0, &key.1, None);
            self.routing = Some(std::sync::Arc::new(r));
            self.routing_of = Some(key);
        }
        self.routing.clone()
    }

    pub fn issue_counts(&mut self) -> (usize, usize) {
        let i = self.issues();
        (i.iter().filter(|x| x.severity == Severity::Error).count(), i.iter().filter(|x| x.severity == Severity::Warning).count())
    }

    pub fn project_name(&self) -> String {
        match &self.dir {
            Some(d) => d.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_else(|| d.display().to_string()),
            None => "Untitled project".into(),
        }
    }

    /// Replace the project (open/new) and reset dependent state.
    pub fn load_project(&mut self, project: Project, dir: Option<PathBuf>) {
        self.layout = dir.as_deref().map(LayoutStore::load).unwrap_or_default();
        self.saved = project.clone();
        self.project = project;
        self.read_only = dir.as_deref().and_then(|d| crate::examples::bundled_example(d, self.nerlnet_root().as_deref()));
        self.dir = dir;
        self.selection = Selection::None;
        self.model_target = None;
        self.routes_to = None;
        if let Some(d) = &self.dir {
            self.settings.add_recent(d.clone());
        }
    }

    /// The Nerlnet checkout: the folder set in Run, or the detected one.
    pub fn nerlnet_root(&self) -> Option<PathBuf> {
        let set = self.settings.nerlnet_root.trim();
        if set.is_empty() {
            crate::settings::detect_nerlnet_root()
        } else {
            Some(PathBuf::from(set))
        }
    }

    /// Save every document into `dir` (and the canvas layout). A bundled
    /// example folder is never written: save a copy elsewhere instead.
    pub fn save_to(&mut self, dir: &Path) -> Result<usize, String> {
        if let Some(name) = crate::examples::bundled_example(dir, self.nerlnet_root().as_deref()) {
            return Err(format!(
                "{} is part of the bundled examples ({name}) and stays unchanged: save a copy into your workspace",
                dir.display()
            ));
        }
        let written = self.project.save_to_dir(dir, self.settings.documentation).map_err(|e| e.to_string())?;
        let _ = self.layout.save(dir);
        self.dir = Some(dir.to_path_buf());
        self.read_only = None;
        self.saved = self.project.clone();
        self.settings.add_recent(dir.to_path_buf());
        Ok(written.len())
    }

    /// Rename an entity or worker across documents and the canvas layout.
    pub fn rename(&mut self, old: &str, new: &str) {
        if old == new || new.is_empty() {
            return;
        }
        self.project.rename(old, new);
        self.layout.rename(&LayoutStore::entity_key(old), LayoutStore::entity_key(new));
        match &mut self.selection {
            Selection::Entity(n) | Selection::Worker(n) if n == old => *n = new.to_string(),
            _ => {}
        }
        if let Some(ModelTarget::Dc(n)) = &mut self.model_target {
            if n == old {
                *n = new.to_string();
            }
        }
    }
}
