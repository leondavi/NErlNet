//! Self-screenshots for documentation and visual checks.
//!
//! `NERLDESIGNER_SNAPSHOT=<dir> nerldesigner <project>` walks through the
//! pages, saves one PNG per page into `<dir>` and exits. It uses the
//! renderer's own frame capture, so no screen-recording permission is needed.
//! `NERLDESIGNER_SNAPSHOT_ONLY=19,22` limits the walk to steps whose name
//! starts with one of the given prefixes.
//!
//! Every step starts from the project as it was opened (steps never see the
//! changes of an earlier step) with no dialog open. Two options help visual
//! audits:
//! * `NERLDESIGNER_SNAPSHOT_THEME=dark|light` uses that theme on every step;
//! * `NERLDESIGNER_SNAPSHOT_DIALOG=about|shortcuts|palette|library|empty`
//!   opens that dialog on every step (`empty`: start from an empty project).

use crate::state::{ModelTarget, Selection, State, View};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

/// One page to capture.
#[derive(Clone, Copy)]
pub struct Step {
    pub name: &'static str,
    pub view: View,
    pub dark: bool,
    pub prepare: fn(&mut State),
    pub wizard: bool,
}

pub struct Snapshots {
    dir: PathBuf,
    steps: Vec<Step>,
    idx: usize,
    frames: u32,
    done: Arc<AtomicBool>,
    requested: bool,
    /// When the current step started (captures wait for fade-in animations).
    started_at: std::time::Instant,
}

/// `NERLDESIGNER_SNAPSHOT_THEME`: `Some(true)` for dark, `Some(false)` for light.
pub fn theme_override() -> Option<bool> {
    match std::env::var("NERLDESIGNER_SNAPSHOT_THEME").ok()?.trim().to_ascii_lowercase().as_str() {
        "dark" => Some(true),
        "light" => Some(false),
        _ => None,
    }
}

/// A dialog opened on every step (`NERLDESIGNER_SNAPSHOT_DIALOG`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Dialog {
    About,
    Shortcuts,
    Palette,
    Library,
    /// Not a dialog: start every step from an empty project.
    Empty,
}

pub fn dialog() -> Option<Dialog> {
    parse_dialog(&std::env::var("NERLDESIGNER_SNAPSHOT_DIALOG").ok()?)
}

fn parse_dialog(s: &str) -> Option<Dialog> {
    match s.trim().to_ascii_lowercase().as_str() {
        "about" => Some(Dialog::About),
        "shortcuts" => Some(Dialog::Shortcuts),
        "palette" | "commands" => Some(Dialog::Palette),
        "library" => Some(Dialog::Library),
        "empty" => Some(Dialog::Empty),
        _ => None,
    }
}

fn first_worker(st: &mut State) {
    st.model_target = st.project.dc.as_ref().and_then(|d| d.workers.first().map(|w| ModelTarget::Dc(w.name.clone())));
}

fn torch_worker(st: &mut State) {
    let w = (nerl_model::presets::PRESETS.iter().find(|p| p.name.contains("CNN image")).expect("preset").build)();
    st.project.workers.push(nerl_model::WorkerDoc { file: "worker_torch_cnn.json".into(), worker: w });
    st.model_target = Some(ModelTarget::File(st.project.workers.len() - 1));
}

fn onnx_worker(st: &mut State) {
    st.project.workers.push(nerl_model::WorkerDoc { file: "worker_onnx.json".into(), worker: nerl_model::Worker::new_onnx_default() });
    st.model_target = Some(ModelTarget::File(st.project.workers.len() - 1));
}

fn legacy_worker(st: &mut State) {
    let w = (nerl_model::presets::PRESETS.iter().find(|p| p.name.contains("LeNet")).expect("preset").build)();
    st.project.workers.push(nerl_model::WorkerDoc { file: "worker_legacy_lenet.json".into(), worker: w });
    st.model_target = Some(ModelTarget::File(st.project.workers.len() - 1));
}

fn select_collab(st: &mut State) {
    if st.project.dc.as_ref().is_some_and(|d| !d.collaborations.is_empty()) {
        st.selection = Selection::Collab(0);
    } else if let Some(d) = st.project.dc.as_ref() {
        if let Some(c) = d.clients.first() {
            st.selection = Selection::Entity(c.name.clone());
        }
    }
}

fn nothing(_: &mut State) {}

/// Two entities of one device on the same port, the second one selected.
fn port_conflict(st: &mut State) {
    if let Some(dc) = st.project.dc.as_mut() {
        if let (Some(r), Some(c)) = (dc.routers.first().map(|r| r.name.clone()), dc.clients.first().map(|c| c.port.clone())) {
            dc.set_entity_port(&r, &c);
            st.selection = Selection::Entity(r);
        }
    }
}

fn select_device(st: &mut State) {
    if st.project.dc.as_ref().is_some_and(|d| !d.devices.is_empty()) {
        st.selection = Selection::Device(0);
    }
}

/// An ONNX worker with a training artifacts folder and an FP16 model.
fn onnx_artifacts_dir(st: &mut State) {
    let mut w = nerl_model::Worker::new_onnx_default();
    w.onnx_fp16_path = "models/model_fp16.onnx".into();
    w.train_params.insert("model_dtype".into(), "match_input".into());
    w.onnx_training_artifacts = Some(nerl_model::OnnxArtifacts::Directory("models/artifacts".into()));
    st.project.workers.push(nerl_model::WorkerDoc { file: "worker_onnx_training.json".into(), worker: w });
    st.model_target = Some(ModelTarget::File(st.project.workers.len() - 1));
}

/// The advanced cluster settings with a few values changed.
fn advanced_settings(st: &mut State) {
    use nerl_model::nerl_settings as ns;
    if let Some(dc) = st.project.dc.as_mut() {
        for (path, v) in [
            (&["transport", "wire"][..], "frame"),
            (&["transport", "queueLimits", "fl"][..], "32"),
            (&["flowControl", "enabled"][..], "true"),
        ] {
            if let Some(spec) = ns::spec_of(path) {
                ns::set(&mut dc.settings.extras, spec, v);
            }
        }
    }
    st.reveal_advanced_settings = true;
}

/// A router link with emulated latency and loss, selected.
fn link_properties(st: &mut State) {
    let Some(dc) = st.project.dc.as_ref() else { return };
    let (Some(r), Some(c)) = (dc.routers.first().map(|r| r.name.clone()), dc.clients.first().map(|c| c.name.clone())) else { return };
    let cm = st.project.conn.get_or_insert_with(|| nerl_model::ConnectionMap::star(dc));
    nerl_model::links::set_number(cm, "default", "latencyMs", "2");
    let key = nerl_model::links::link_key(&r, &c, true);
    nerl_model::links::set_number(cm, &key, "latencyMs", "20");
    nerl_model::links::set_number(cm, &key, "jitterMs", "5");
    nerl_model::links::set_number(cm, &key, "lossPct", "1.5");
    st.selection = Selection::Link(r, c);
}

/// Router options for the routing pages: frames, failover and QoS on the
/// second router, one static route, a link cost and an outage.
fn routing_demo(st: &mut State) {
    use nerl_model::{nerl_settings as ns, routing};
    let Some(dc) = st.project.dc.as_mut() else { return };
    if let Some(spec) = ns::spec_of(&["transport", "wire"]) {
        ns::set(&mut dc.settings.extras, spec, "frame");
    }
    let names: Vec<String> = dc.routers.iter().map(|r| r.name.clone()).collect();
    for r in dc.routers.iter_mut() {
        routing::set_router_failover(r, true);
    }
    if let Some(r) = dc.routers.get_mut(1) {
        routing::set_qos(r, "classWeights", "fl", "6");
        routing::set_qos(r, "dropPolicy", "data", "head");
        routing::set_qos(r, "maxQueueDelayMs", "data", "500");
    }
    let client = dc.clients.first().map(|c| c.name.clone());
    if let (Some(cm), Some(c), true) = (st.project.conn.as_mut(), client, names.len() >= 2) {
        // pin the first router's route to the client through its neighbour
        let neighbour = cm.routers.get(&names[0]).and_then(|l| l.iter().find(|e| names.contains(e)).cloned());
        if let Some(n) = neighbour {
            routing::set_static_route(cm, &names[0], &c, &n);
            routing::set_link_cost(cm, &nerl_model::links::link_key(&names[0], &n, true), "2");
            nerl_model::links::set_outages(cm, &nerl_model::links::link_key(&n, &names[0], false), Some(&[(20000.0, 35000.0)]));
        }
    }
    st.selection = names.get(1).or(names.first()).map(|r| Selection::Entity(r.clone())).unwrap_or_default();
}

/// The routes overlay towards the last client.
fn routes_overlay(st: &mut State) {
    routing_demo(st);
    st.routes_to = st.project.dc.as_ref().and_then(|d| d.clients.last().map(|c| c.name.clone()));
}

/// A router link with a routing cost and an outage window, selected.
fn link_routing(st: &mut State) {
    routing_demo(st);
    let Some(dc) = st.project.dc.as_ref() else { return };
    let names: Vec<String> = dc.routers.iter().map(|r| r.name.clone()).collect();
    if let Some(cm) = st.project.conn.as_ref() {
        if let Some(n) = cm.routers.get(&names[0]).and_then(|l| l.iter().find(|e| names.contains(e)).cloned()) {
            st.selection = Selection::Link(names[0].clone(), n);
        }
    }
}

/// Routing settings in the advanced cluster settings.
fn config_routing(st: &mut State) {
    use nerl_model::nerl_settings as ns;
    if let Some(dc) = st.project.dc.as_mut() {
        for (path, v) in [
            (&["routing", "ttl"][..], "8"),
            (&["routing", "failover", "revert"][..], "auto"),
            (&["routing", "failover", "failThreshold"][..], "2"),
        ] {
            if let Some(spec) = ns::spec_of(path) {
                ns::set(&mut dc.settings.extras, spec, v);
            }
        }
    }
    st.reveal_advanced_settings = true;
    st.reveal_settings_group = Some("routing");
}

/// Routing problems with their quick fixes on the validation page.
fn validation_routing(st: &mut State) {
    use nerl_model::{nerl_settings as ns, routing};
    if let Some(dc) = st.project.dc.as_mut() {
        if let Some(spec) = ns::spec_of(&["routing", "ttl"]) {
            ns::set(&mut dc.settings.extras, spec, "2");
        }
        if let Some(r) = dc.routers.first_mut() {
            routing::set_router_failover(r, true);
        }
        if let Some(r) = dc.routers.last_mut() {
            r.policy = "7".into();
        }
    }
}

/// Sample discovery results (no network access in the snapshot run): one
/// host at the first device's address, one busy host on another version, a
/// multi-homed host and a host before 1.7.2.
fn discovered(st: &mut State) {
    use nerl_model::discovery::{Host, SessionInfo};
    let host = |name: &str, ip: &str| Host {
        hostname: name.into(),
        ip: ip.into(),
        addrs: vec![ip.into()],
        ips: vec![ip.into()],
        device_ip: Some(ip.into()),
        http_port: 8484,
        version: crate::views::cluster::discover_panel::APP_VERSION.into(),
        release: "Serotonin".into(),
        state: "waiting_init".into(),
        backends: vec!["torch".into(), "onnx".into()],
        os: "linux".into(),
        arch: "x86_64".into(),
        via_udp: true,
        ..Default::default()
    };
    let mut busy = host("lab-node2", "192.168.1.21");
    busy.version = "1.7.1".into();
    busy.state = "running".into();
    busy.backends = vec!["torch".into()];
    busy.session =
        Some(SessionInfo { id: "api-4f1c9a0b2d3e4f50".into(), state: "deployed".into(), name: "mnist".into(), started_at: String::new() });
    let mut multi = host("jetson-orin-a", "10.0.4.17");
    multi.ips = vec!["10.0.4.17".into(), "192.168.1.30".into()];
    multi.arch = "aarch64".into();
    multi.backends = vec!["onnx".into()];
    let legacy = Host {
        ip: "192.168.1.40".into(),
        addrs: vec!["192.168.1.40".into()],
        version: "1.6.0".into(),
        state: "waiting_init".into(),
        via_http: true,
        legacy: true,
        ..Default::default()
    };
    let mut first = host("lab-node1", "192.168.1.20");
    first.os = "darwin".into();
    first.arch = "aarch64".into();
    if let Some(d) = st.project.dc.as_mut().and_then(|dc| dc.devices.first_mut()) {
        d.ipv4 = "192.168.1.20".into();
    }
    st.discovery.hosts = vec![first, busy, multi, legacy];
    st.discovery.finished = Some(std::time::Instant::now());
    st.discovery.window_open = true;
    st.selection = Selection::Device(0);
}

/// The worker inspector with the backends of its host.
fn worker_host_backends(st: &mut State) {
    discovered(st);
    st.discovery.window_open = false;
    st.selection = st.project.dc.as_ref().and_then(|d| d.workers.first().map(|w| Selection::Worker(w.name.clone()))).unwrap_or_default();
}

/// The main server node selected: its inspector holds the API endpoint.
fn select_main_server(st: &mut State) {
    st.selection = Selection::Entity(nerl_model::defs::MAIN_SERVER.into());
}

/// A file that put the API endpoint on another device; its pill selected.
fn api_split(st: &mut State) {
    use nerl_model::defs::API_SERVER;
    if let Some(dc) = st.project.dc.as_mut() {
        if dc.devices.len() < 2 {
            dc.devices.push(nerl_model::Device { name: "pc2".into(), ipv4: "192.168.1.12".into(), ..Default::default() });
        }
        let main = dc.main_server_device().unwrap_or(0);
        let other = if main == 0 { 1 } else { 0 };
        for d in &mut dc.devices {
            d.entities.retain(|e| e != API_SERVER);
        }
        dc.devices[other].entities.push(API_SERVER.into());
    }
    st.layout.positions.clear();
    st.selection = Selection::Entity(nerl_model::defs::API_SERVER.into());
}

/// Experiment page sections and the Auto-plan dialog.
fn exp_mapping(st: &mut State) {
    st.experiment_request = Some("mapping");
}

fn exp_review(st: &mut State) {
    st.experiment_request = Some("review");
}

fn exp_phases(st: &mut State) {
    st.experiment_request = Some("phases");
}

fn exp_autoplan(st: &mut State) {
    st.experiment_request = Some("autoplan");
}

/// The template picker over the worker designer.
fn templates(st: &mut State) {
    st.open_templates = true;
}

/// The Training tab of a libtorch worker.
fn training_tab(st: &mut State) {
    torch_worker(st);
    st.request_worker_tab = Some(2);
}

/// Replace the project with a generated federated cluster (FedAvg preset).
fn federated(st: &mut State) {
    let spec = (nerl_model::generate::COLLAB_PRESETS[0].build)();
    let p = nerl_model::generate::generate(&spec);
    st.project.dc = p.dc;
    st.project.conn = p.conn;
    st.project.exp = p.exp;
    st.layout.positions.clear();
    st.selection = Selection::Collab(0);
}

/// Replace the project with the image-tiles fusion preset and select its
/// collaboration: the inspector shows the "Image tiles" editor (grid,
/// overlap, member of every tile, live preview), for `docs/ImageTiles.md`.
fn image_tiles(st: &mut State) {
    let preset = nerl_model::generate::COLLAB_PRESETS
        .iter()
        .find(|p| (p.build)().sections.contains_key(nerl_model::tiles::KEY))
        .expect("an image-tiles preset");
    let p = nerl_model::generate::generate(&(preset.build)());
    st.project.dc = p.dc;
    st.project.conn = p.conn;
    st.project.exp = p.exp;
    st.layout.positions.clear();
    st.selection = Selection::Collab(0);
    st.reveal_tiles = true;
}

fn new_cluster_names(st: &mut State) {
    st.open_new_cluster = Some(0);
}

fn new_cluster_model(st: &mut State) {
    st.open_new_cluster = Some(1);
}

fn new_cluster_flow(st: &mut State) {
    st.open_new_cluster = Some(2);
}

fn new_cluster_review(st: &mut State) {
    st.open_new_cluster = Some(3);
}

/// Save on a bundled example (open one, e.g. `examples/local_single_machine`):
/// the "Save a copy" dialog.
fn example_copy(st: &mut State) {
    st.request_command = Some(crate::palette_cmd::Command::Save);
}

impl Snapshots {
    pub fn from_env() -> Option<Snapshots> {
        let dir = PathBuf::from(std::env::var_os("NERLDESIGNER_SNAPSHOT")?);
        let _ = std::fs::create_dir_all(&dir);
        let steps = vec![
            Step { name: "01_overview", view: View::Home, dark: true, prepare: nothing, wizard: false },
            Step { name: "02_cluster", view: View::Cluster, dark: true, prepare: select_collab, wizard: false },
            Step { name: "03_workers_first", view: View::Workers, dark: true, prepare: first_worker, wizard: false },
            Step { name: "04_workers_torch", view: View::Workers, dark: true, prepare: torch_worker, wizard: false },
            Step { name: "05_experiment", view: View::Experiment, dark: true, prepare: nothing, wizard: false },
            Step { name: "05b_experiment_mapping", view: View::Experiment, dark: true, prepare: exp_mapping, wizard: false },
            Step { name: "05c_experiment_review", view: View::Experiment, dark: true, prepare: exp_review, wizard: false },
            Step { name: "05d_experiment_light", view: View::Experiment, dark: false, prepare: exp_phases, wizard: false },
            Step { name: "05e_experiment_autoplan", view: View::Experiment, dark: true, prepare: exp_autoplan, wizard: false },
            Step { name: "06_validation", view: View::Validation, dark: true, prepare: nothing, wizard: false },
            Step { name: "07_config", view: View::Config, dark: true, prepare: nothing, wizard: false },
            Step { name: "08_run", view: View::Run, dark: true, prepare: nothing, wizard: false },
            Step { name: "09_wizard", view: View::Cluster, dark: true, prepare: nothing, wizard: true },
            Step { name: "10_cluster_federated", view: View::Cluster, dark: true, prepare: federated, wizard: false },
            Step { name: "11_cluster_federated_light", view: View::Cluster, dark: false, prepare: select_collab, wizard: false },
            Step { name: "12_workers_light", view: View::Workers, dark: false, prepare: torch_worker, wizard: false },
            Step { name: "13_workers_onnx", view: View::Workers, dark: true, prepare: onnx_worker, wizard: false },
            Step { name: "16_config_light", view: View::Config, dark: false, prepare: nothing, wizard: false },
            Step { name: "17_training", view: View::Workers, dark: true, prepare: training_tab, wizard: false },
            Step { name: "18_templates", view: View::Workers, dark: true, prepare: templates, wizard: false },
            Step { name: "15_overview_light", view: View::Home, dark: false, prepare: nothing, wizard: false },
            Step { name: "14_workers_legacy", view: View::Workers, dark: true, prepare: legacy_worker, wizard: false },
            Step { name: "19_port_conflict", view: View::Cluster, dark: true, prepare: port_conflict, wizard: false },
            Step { name: "20_device_this_host", view: View::Cluster, dark: true, prepare: select_device, wizard: false },
            Step { name: "21_onnx_artifacts", view: View::Workers, dark: true, prepare: onnx_artifacts_dir, wizard: false },
            Step { name: "22_config_advanced", view: View::Config, dark: true, prepare: advanced_settings, wizard: false },
            Step { name: "23_link_properties", view: View::Cluster, dark: true, prepare: link_properties, wizard: false },
            Step { name: "24_main_server", view: View::Cluster, dark: true, prepare: select_main_server, wizard: false },
            Step { name: "25_main_server_light", view: View::Cluster, dark: false, prepare: select_main_server, wizard: false },
            Step { name: "26_api_split", view: View::Cluster, dark: true, prepare: api_split, wizard: false },
            Step { name: "27_router_inspector", view: View::Cluster, dark: true, prepare: routing_demo, wizard: false },
            Step { name: "28_routes_overlay", view: View::Cluster, dark: true, prepare: routes_overlay, wizard: false },
            Step { name: "29_routes_overlay_light", view: View::Cluster, dark: false, prepare: routes_overlay, wizard: false },
            Step { name: "30_link_routing", view: View::Cluster, dark: true, prepare: link_routing, wizard: false },
            Step { name: "31_config_routing", view: View::Config, dark: true, prepare: config_routing, wizard: false },
            Step { name: "32_validation_routing", view: View::Validation, dark: true, prepare: validation_routing, wizard: false },
            Step { name: "33_discover_hosts", view: View::Cluster, dark: true, prepare: discovered, wizard: false },
            Step { name: "34_discover_hosts_light", view: View::Cluster, dark: false, prepare: discovered, wizard: false },
            Step { name: "35_worker_host_backends", view: View::Cluster, dark: true, prepare: worker_host_backends, wizard: false },
            Step { name: "36_image_tiles", view: View::Cluster, dark: true, prepare: image_tiles, wizard: false },
            Step { name: "37_image_tiles_light", view: View::Cluster, dark: false, prepare: image_tiles, wizard: false },
            Step { name: "38_new_cluster", view: View::Home, dark: true, prepare: new_cluster_names, wizard: false },
            Step { name: "39_new_cluster_model_light", view: View::Home, dark: false, prepare: new_cluster_model, wizard: false },
            Step { name: "40_new_cluster_flow", view: View::Home, dark: true, prepare: new_cluster_flow, wizard: false },
            Step { name: "41_new_cluster_review_light", view: View::Home, dark: false, prepare: new_cluster_review, wizard: false },
            Step { name: "42_example_copy", view: View::Cluster, dark: true, prepare: example_copy, wizard: false },
            Step { name: "43_example_read_only_light", view: View::Cluster, dark: false, prepare: nothing, wizard: false },
        ];
        // NERLDESIGNER_SNAPSHOT_ONLY=19,22 keeps the steps whose name starts with one of the prefixes
        let mut steps = steps;
        if let Ok(only) = std::env::var("NERLDESIGNER_SNAPSHOT_ONLY") {
            let prefixes: Vec<&str> = only.split(',').map(str::trim).filter(|p| !p.is_empty()).collect();
            steps.retain(|s| prefixes.iter().any(|p| s.name.starts_with(p)));
        }
        Some(Snapshots {
            dir,
            steps,
            idx: 0,
            frames: 0,
            done: Arc::new(AtomicBool::new(false)),
            requested: false,
            started_at: std::time::Instant::now(),
        })
    }

    /// The step to show now; `None` when finished.
    pub fn current(&self) -> Option<&Step> {
        self.steps.get(self.idx)
    }

    /// Advance; returns `true` when the step just started (prepare it).
    pub fn tick(&mut self, ctx: &egui::Context) -> bool {
        ctx.request_repaint();
        if self.done.swap(false, Ordering::SeqCst) {
            self.idx += 1;
            self.frames = 0;
            self.requested = false;
        }
        let started = self.frames == 0;
        if started {
            self.started_at = std::time::Instant::now();
            // enforce NERLDESIGNER_SIZE even if the OS restored another frame
            if let Some((w, h)) = std::env::var("NERLDESIGNER_SIZE").ok().and_then(|s| {
                let (w, h) = s.split_once('x')?;
                Some((w.trim().parse::<f32>().ok()?, h.trim().parse::<f32>().ok()?))
            }) {
                ctx.send_viewport_cmd(egui::ViewportCommand::InnerSize(egui::vec2(w, h)));
            }
        }
        if self.frames == 29 {
            // record the logical window size and scale next to the images
            let r = ctx.content_rect();
            let line = format!(
                "{}: {:.0}x{:.0} points @ {:.2} px/pt\n",
                self.steps.get(self.idx).map(|s| s.name).unwrap_or("?"),
                r.width(),
                r.height(),
                ctx.pixels_per_point()
            );
            use std::io::Write;
            if let Ok(mut f) = std::fs::OpenOptions::new().create(true).append(true).open(self.dir.join("sizes.txt")) {
                let _ = f.write_all(line.as_bytes());
            }
        }
        self.frames += 1;
        // at least 30 frames and 0.8 s: dialogs and cards have finished fading in
        if self.frames > 30 && self.started_at.elapsed() >= std::time::Duration::from_millis(800) && !self.requested {
            if let Some(step) = self.steps.get(self.idx) {
                let path = self.dir.join(format!("{}.png", step.name));
                let done = self.done.clone();
                ctx.request_screenshot(move |img| {
                    let [w, h] = img.resolution();
                    let bytes: Vec<u8> = img.pixels().iter().flat_map(|c| c.to_array()).collect();
                    if let Some(buf) = image::RgbaImage::from_raw(w as u32, h as u32, bytes) {
                        let _ = buf.save(&path);
                    }
                    done.store(true, Ordering::SeqCst);
                });
                self.requested = true;
            }
        }
        started
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dialog_names() {
        assert_eq!(parse_dialog(" About "), Some(Dialog::About));
        assert_eq!(parse_dialog("palette"), Some(Dialog::Palette));
        assert_eq!(parse_dialog("empty"), Some(Dialog::Empty));
        assert_eq!(parse_dialog("nope"), None);
    }

    /// The image-tiles step selects a fusion collaboration that has a tiles
    /// section, so the inspector opens the "Image tiles" editor.
    #[test]
    fn image_tiles_step_selects_a_tiled_collaboration() {
        let mut st = State::new(Default::default());
        image_tiles(&mut st);
        assert_eq!(st.selection, Selection::Collab(0));
        let c = &st.project.dc.as_ref().unwrap().collaborations[0];
        assert_eq!(c.paradigm, "fusion");
        assert!(c.sections.contains_key(nerl_model::tiles::KEY));
        assert!(st.reveal_tiles);
    }
}
