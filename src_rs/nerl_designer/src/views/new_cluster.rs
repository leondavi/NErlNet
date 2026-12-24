//! The plain "New cluster" wizard: four short steps for a first cluster
//! (name and devices; workers per device and their model; sources, clients,
//! routers and an optional dataset; review).
//!
//! It builds the DC, connection map and experiment flow from the same model
//! code as File › New project ([`DistributedConfig::new_default`],
//! [`Experiment::generate_from_dc`]) with simple names (`device_1`,
//! `router_1`, `source_1`, `client_1`, `worker_1`); the result passes
//! validation as created.

use crate::widgets::{form_grid, row_label, text_field};
use egui::{Key, RichText, Ui};
use nerl_model::conn::ConnectionMap;
use nerl_model::dc::{Client, DcWorker, Device, DistributedConfig, Router, Source};
use nerl_model::exp::Experiment;
use nerl_model::presets::PRESETS;
use nerl_model::validate::valid_ipv4;
use nerl_model::{defs, Project, Severity, Worker};
use nerl_theme::{icons, palette, widgets as tw, ThemeMode};
use std::net::Ipv4Addr;

pub const MAX_DEVICES: usize = 16;
pub const MAX_WORKERS_PER_DEVICE: usize = 16;
const STEPS: [&str; 4] = ["Name & devices", "Workers & model", "Data flow", "Review"];
const DEFAULT_MODEL: &str = "Small MLP classifier";

/// What the wizard asks for.
#[derive(Clone, Debug, PartialEq)]
pub struct PlainSpec {
    pub name: String,
    pub devices: usize,
    /// Address of `device_1`; the next devices count up the last number.
    pub first_ip: String,
    pub workers_per_device: usize,
    /// Index into [`model_choices`].
    pub model: usize,
    pub sources: usize,
    /// At least one per device (every device's workers need a client there).
    pub clients: usize,
    /// At most one per device.
    pub routers: usize,
    /// Optional dataset (`csvFilePath`).
    pub csv: String,
}

impl Default for PlainSpec {
    fn default() -> Self {
        PlainSpec {
            name: "my_cluster".into(),
            devices: 1,
            first_ip: "127.0.0.1".into(),
            workers_per_device: 2,
            model: 0,
            sources: 1,
            clients: 1,
            routers: 1,
            csv: String::new(),
        }
    }
}

impl PlainSpec {
    pub fn workers(&self) -> usize {
        self.devices.max(1) * self.workers_per_device.max(1)
    }

    /// Keep the counts consistent after one of them changed.
    pub fn clamp(&mut self) {
        self.devices = self.devices.clamp(1, MAX_DEVICES);
        self.workers_per_device = self.workers_per_device.clamp(1, MAX_WORKERS_PER_DEVICE);
        self.clients = self.clients.clamp(self.devices, self.workers());
        self.sources = self.sources.clamp(1, self.workers());
        self.routers = self.routers.clamp(1, self.devices);
        self.model = self.model.min(model_choices().len() - 1);
    }

    /// The first problem that stops the wizard at `step`, if any.
    pub fn problem(&self, step: usize) -> Option<&'static str> {
        match step {
            0 if !valid_project_name(&self.name) => Some("Use letters, digits, - or _ for the name (no spaces)"),
            0 if !valid_ipv4(self.first_ip.trim()) => Some("Enter the first device's address, like 127.0.0.1 or 192.168.1.10"),
            0 if !self.first_ip.trim().parse::<Ipv4Addr>().is_ok_and(|ip| ip.octets()[3] as usize + self.devices - 1 <= 254) => {
                Some("The addresses run past .254: start lower or use fewer devices")
            }
            _ => None,
        }
    }
}

/// Names that make good file names (`dc_<name>.json`).
pub fn valid_project_name(s: &str) -> bool {
    !s.is_empty() && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
}

/// One model the wizard offers.
pub struct ModelChoice {
    pub name: &'static str,
    pub description: &'static str,
    pub build: fn() -> Worker,
}

/// The model of a new project first, then the libtorch templates (without the
/// federated client / server pair, which belong to the FL wizard).
pub fn model_choices() -> Vec<ModelChoice> {
    let mut v = vec![ModelChoice {
        name: DEFAULT_MODEL,
        description: "5 features → 3 classes, the model of a new project",
        build: Worker::new_torch_default,
    }];
    v.extend(PRESETS.iter().filter(|p| p.torch && !p.name.contains("Federated")).map(|p| ModelChoice {
        name: p.name.strip_prefix("Torch · ").unwrap_or(p.name),
        description: p.description,
        build: p.build,
    }));
    v
}

/// (features, labels) a torch model expects: the per-sample size of
/// `input_tensor_shape` and the last dimension of `labels_shape`.
pub fn model_io(w: &Worker) -> Option<(usize, usize)> {
    let dims =
        |key: &str| -> Option<Vec<usize>> { w.train_params.get(key)?.as_array()?.iter().map(|d| d.as_u64().map(|x| x as usize)).collect() };
    let input = dims("input_tensor_shape")?;
    let labels = dims("labels_shape")?;
    let features: usize = input.iter().skip(1).product();
    Some((features.max(1), *labels.last()?))
}

fn device_ip(first: &str, i: usize) -> String {
    match first.trim().parse::<Ipv4Addr>() {
        Ok(ip) => {
            let o = ip.octets();
            Ipv4Addr::new(o[0], o[1], o[2], (o[3] as usize + i).min(254) as u8).to_string()
        }
        Err(_) => first.trim().to_string(),
    }
}

/// Build the project: devices with their entities, a connection map where
/// each entity links to its device's router (`router_1` for devices without
/// one; `router_1` also links the main server and the other routers), and a
/// training and a prediction phase covering every worker.
pub fn build(spec: &PlainSpec) -> Project {
    let mut spec = spec.clone();
    spec.clamp();
    let mut dc = DistributedConfig::new_default();
    let (source_t, client_t, router_t) = (dc.sources[0].clone(), dc.clients[0].clone(), dc.routers[0].clone());
    dc.devices.clear();
    dc.sources.clear();
    dc.clients.clear();
    dc.routers.clear();
    dc.workers.clear();
    let mut port: u32 = 8083; // after the main server (8081) and the API endpoint (8082)
    let mut next_port = || {
        port += 1;
        (port - 1).to_string()
    };
    for d in 0..spec.devices {
        dc.devices.push(Device { name: format!("device_{}", d + 1), ipv4: device_ip(&spec.first_ip, d), ..Default::default() });
    }
    dc.devices[0].entities.extend([defs::MAIN_SERVER.to_string(), defs::API_SERVER.to_string()]);
    let mut cm = ConnectionMap::default();
    let router_of = |d: usize| format!("router_{}", if d < spec.routers { d + 1 } else { 1 });
    for r in 0..spec.routers {
        let name = format!("router_{}", r + 1);
        dc.routers.push(Router { name: name.clone(), port: next_port(), ..router_t.clone() });
        dc.devices[r].entities.push(name.clone());
        cm.routers.insert(name, Vec::new());
    }
    cm.routers.get_mut("router_1").expect("router_1").push(defs::MAIN_SERVER.into());
    for r in 1..spec.routers {
        cm.routers.get_mut("router_1").expect("router_1").push(format!("router_{}", r + 1));
    }
    let model = (model_choices()[spec.model].build)();
    // clients round-robin over the devices; each device's workers spread over its clients
    let mut worker_no = 0;
    let clients_on = |d: usize| (0..spec.clients).filter(move |c| c % spec.devices == d);
    let mut clients: Vec<Client> =
        (0..spec.clients).map(|c| Client { name: format!("client_{}", c + 1), workers: Vec::new(), ..client_t.clone() }).collect();
    for d in 0..spec.devices {
        let here: Vec<usize> = clients_on(d).collect();
        for k in 0..spec.workers_per_device {
            worker_no += 1;
            let name = format!("worker_{worker_no}");
            clients[here[k * here.len() / spec.workers_per_device]].workers.push(name.clone());
            dc.workers.push(DcWorker { name, model: model.clone(), ..Default::default() });
        }
    }
    for (c, mut client) in clients.into_iter().enumerate() {
        client.port = next_port();
        let d = c % spec.devices;
        dc.devices[d].entities.push(client.name.clone());
        cm.routers.entry(router_of(d)).or_default().push(client.name.clone());
        dc.clients.push(client);
    }
    for s in 0..spec.sources {
        let name = format!("source_{}", s + 1);
        let d = s % spec.devices;
        dc.sources.push(Source { name: name.clone(), port: next_port(), ..source_t.clone() });
        dc.devices[d].entities.push(name.clone());
        cm.routers.entry(router_of(d)).or_default().push(name);
    }
    let mut exp = Experiment::generate_from_dc(&dc, "100");
    exp.name = spec.name.clone();
    exp.csv_file_path = spec.csv.trim().to_string();
    if let Some((f, l)) = model_io(&model) {
        exp.num_of_features = f.to_string();
        exp.num_of_labels = l.to_string();
    }
    Project {
        dc_file: format!("dc_{}.json", spec.name),
        conn_file: format!("conn_{}.json", spec.name),
        exp_file: format!("exp_{}.json", spec.name),
        dc: Some(dc),
        conn: Some(cm),
        exp: Some(exp),
        workers: Vec::new(),
    }
}

/// What the dialog asks the shell to do.
pub enum Outcome {
    Create(Box<Project>, String),
    Cancel,
}

pub struct NewClusterWizard {
    pub step: usize,
    /// The furthest step reached (the stepper jumps back and forth up to it).
    reached: usize,
    pub spec: PlainSpec,
    focus_name: bool,
}

impl NewClusterWizard {
    pub fn new(step: usize) -> NewClusterWizard {
        let step = step.min(STEPS.len() - 1);
        NewClusterWizard { step, reached: step, spec: PlainSpec::default(), focus_name: true }
    }

    fn go(&mut self, step: usize) {
        self.step = step.min(STEPS.len() - 1);
        self.reached = self.reached.max(self.step);
    }

    /// Draw the dialog; `Some` when it closes.
    pub fn show(&mut self, ctx: &egui::Context) -> Option<Outcome> {
        let mode = ThemeMode::of(ctx);
        let c = nerl_theme::colors(mode);
        let mut out = None;
        let modal = egui::Modal::new(egui::Id::unique("new-cluster-wizard")).show(ctx, |ui| {
            ui.set_width(560.0);
            ui.set_max_width(560.0);
            ui.spacing_mut().slider_width = 220.0;
            ui.horizontal(|ui| {
                ui.label(RichText::new(icons::MAGIC_WAND).size(20.0).color(c.accent_ink));
                ui.label(RichText::new("New cluster").size(19.0).strong().color(c.text));
            });
            ui.label(RichText::new("Four short steps. Everything can be changed later on the Cluster page.").color(c.text_weak));
            ui.add_space(12.0);
            self.stepper(ui, &c, mode);
            ui.add_space(10.0);
            ui.separator();
            ui.add_space(8.0);
            // one body height for every step: the buttons stay where they are
            ui.allocate_ui_with_layout(egui::vec2(560.0, 0.0), egui::Layout::top_down(egui::Align::Min), |ui| {
                ui.set_min_height(340.0);
                match self.step {
                    0 => self.step_name(ui, &c),
                    1 => self.step_workers(ui, &c),
                    2 => self.step_flow(ui, &c),
                    _ => self.step_review(ui, &c, mode),
                }
            });
            ui.add_space(6.0);
            let problem = self.spec.problem(self.step);
            if let Some(p) = problem {
                ui.label(RichText::new(format!("{}  {p}", icons::INFO)).color(palette::ink(mode, palette::WARNING)));
            }
            ui.separator();
            ui.add_space(4.0);
            let last = self.step + 1 == STEPS.len();
            let enter = ui.input(|i| i.key_pressed(Key::Enter) && !i.modifiers.any());
            ui.horizontal(|ui| {
                if ui.button("Cancel").on_hover_text("Close without creating anything (Esc)").clicked() {
                    out = Some(Outcome::Cancel);
                }
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    let label = if last { format!("{}  Create cluster", icons::CHECK) } else { format!("Next  {}", icons::CARET_RIGHT) };
                    let next = ui.add_enabled_ui(problem.is_none(), |ui| tw::primary_button(ui, &label)).inner;
                    let next = next.on_hover_text(if last { "Create the cluster and open it (Enter)" } else { "Next step (Enter)" });
                    if (next.clicked() || (enter && problem.is_none())) && out.is_none() {
                        if last {
                            let p = build(&self.spec);
                            out = Some(Outcome::Create(Box::new(p), summary(&self.spec)));
                        } else {
                            self.go(self.step + 1);
                        }
                    }
                    if self.step > 0 && ui.button(format!("{}  Back", icons::CARET_LEFT)).clicked() {
                        self.go(self.step - 1);
                    }
                    ui.label(RichText::new(format!("Step {} of {}", self.step + 1, STEPS.len())).small().color(c.text_faint));
                });
            });
        });
        if out.is_none() && modal.should_close() {
            out = Some(Outcome::Cancel);
        }
        out
    }

    fn stepper(&mut self, ui: &mut Ui, c: &nerl_theme::Colors, mode: ThemeMode) {
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 6.0;
            for (i, name) in STEPS.iter().enumerate() {
                let done = i < self.step;
                let cur = i == self.step;
                let (rect, _) = ui.allocate_exact_size(egui::vec2(22.0, 22.0), egui::Sense::hover());
                let p = ui.painter();
                if cur {
                    p.circle_filled(rect.center(), 11.0, c.accent);
                    p.text(
                        rect.center(),
                        egui::Align2::CENTER_CENTER,
                        (i + 1).to_string(),
                        egui::FontId::proportional(12.0),
                        palette::on_accent(c.accent),
                    );
                } else if done {
                    p.circle_filled(rect.center(), 11.0, palette::SUCCESS.gamma_multiply(0.18));
                    p.text(
                        rect.center(),
                        egui::Align2::CENTER_CENTER,
                        icons::CHECK,
                        egui::FontId::proportional(12.0),
                        palette::ink(mode, palette::SUCCESS),
                    );
                } else {
                    p.circle_stroke(rect.center(), 10.5, egui::Stroke::new(1.0, c.border));
                    p.text(rect.center(), egui::Align2::CENTER_CENTER, (i + 1).to_string(), egui::FontId::proportional(12.0), c.text_faint);
                }
                let color = if cur {
                    c.text
                } else if i <= self.reached {
                    c.text_weak
                } else {
                    c.text_faint
                };
                let text = RichText::new(*name).color(color);
                let r = ui.add_enabled(i <= self.reached && !cur, egui::Button::new(if cur { text.strong() } else { text }).frame(false));
                if r.clicked() {
                    self.go(i);
                }
                if i + 1 < STEPS.len() {
                    let (line, _) = ui.allocate_exact_size(egui::vec2(18.0, 22.0), egui::Sense::hover());
                    ui.painter().hline(line.x_range(), line.center().y, egui::Stroke::new(1.0, c.border));
                }
            }
        });
    }

    fn step_name(&mut self, ui: &mut Ui, c: &nerl_theme::Colors) {
        intro(ui, c, "Give the cluster a name and say on how many computers (devices) it runs. Device 1 also runs the main server, which drives the experiment.");
        form_grid(ui, "nc-name", |ui| {
            row_label(ui, "Cluster name", "Also names the files: dc_<name>.json, conn_<name>.json, exp_<name>.json");
            let ok = valid_project_name(&self.spec.name);
            let r = text_field(ui, &mut self.spec.name, 240.0, ok, "my_cluster");
            if std::mem::take(&mut self.focus_name) {
                r.request_focus();
            }
            ui.end_row();
            row_label(ui, "Devices", "Computers that run Nerlnet (1 = everything on this computer)");
            let mut n = self.spec.devices;
            ui.add(egui::Slider::new(&mut n, 1..=MAX_DEVICES));
            if n != self.spec.devices {
                self.spec.devices = n;
                self.spec.clamp();
            }
            ui.end_row();
            row_label(ui, "First device address", "The IPv4 address of device 1; the next devices count up the last number");
            let ok = valid_ipv4(self.spec.first_ip.trim());
            text_field(ui, &mut self.spec.first_ip, 160.0, ok, "127.0.0.1");
            ui.end_row();
        });
        ui.add_space(8.0);
        let shown = self.spec.devices.min(4);
        let mut list: Vec<String> = (0..shown).map(|d| format!("device_{}  {}", d + 1, device_ip(&self.spec.first_ip, d))).collect();
        if self.spec.devices > shown {
            list.push(format!("… device_{}  {}", self.spec.devices, device_ip(&self.spec.first_ip, self.spec.devices - 1)));
        }
        for l in list {
            ui.label(RichText::new(l).monospace().size(12.0).color(c.text_weak));
        }
        if self.spec.devices > 1 && self.spec.first_ip.trim().starts_with("127.") {
            ui.add_space(4.0);
            ui.label(
                RichText::new("Several devices usually have LAN addresses (192.168.1.10, …): set them here or later in Configuration.")
                    .small()
                    .color(c.text_faint),
            );
        }
    }

    fn step_workers(&mut self, ui: &mut Ui, c: &nerl_theme::Colors) {
        intro(ui, c, "Workers train the model. Choose how many run on each device and which model they all start from.");
        form_grid(ui, "nc-workers", |ui| {
            row_label(ui, "Workers per device", "Every device runs this many workers");
            let mut n = self.spec.workers_per_device;
            ui.add(egui::Slider::new(&mut n, 1..=MAX_WORKERS_PER_DEVICE));
            if n != self.spec.workers_per_device {
                self.spec.workers_per_device = n;
                self.spec.clamp();
            }
            ui.end_row();
        });
        ui.label(RichText::new(format!("{} in total", nerl_theme::text::plural(self.spec.workers(), "worker"))).small().color(c.text_weak));
        ui.add_space(8.0);
        tw::caption(ui, "Model");
        let width = ui.available_width() - 14.0;
        egui::ScrollArea::vertical().max_height(182.0).auto_shrink([false, true]).show(ui, |ui| {
            ui.spacing_mut().item_spacing.y = 4.0;
            for (i, m) in model_choices().iter().enumerate() {
                if model_row(ui, c, width, m, self.spec.model == i).clicked() {
                    self.spec.model = i;
                }
            }
        });
        ui.label(RichText::new("Refine the layers later on the Workers page.").small().color(c.text_faint));
    }

    fn step_flow(&mut self, ui: &mut Ui, c: &nerl_theme::Colors) {
        intro(
            ui,
            c,
            "Sources stream the dataset to the workers. Clients host the workers (at least one per device). Routers carry the messages between devices.",
        );
        let workers = self.spec.workers();
        form_grid(ui, "nc-flow", |ui| {
            row_label(ui, "Sources", "Each source streams its part of the dataset to some of the workers");
            ui.add(egui::Slider::new(&mut self.spec.sources, 1..=workers.max(1)));
            ui.end_row();
            row_label(ui, "Clients", "Each client hosts some of the workers of its device");
            ui.add(egui::Slider::new(&mut self.spec.clients, self.spec.devices..=workers.max(self.spec.devices)));
            ui.end_row();
            row_label(ui, "Routers", "Router 1 links the main server; one more router per device at most");
            ui.add_enabled(self.spec.devices > 1, egui::Slider::new(&mut self.spec.routers, 1..=self.spec.devices.max(1)));
            ui.end_row();
            row_label(ui, "Dataset (optional)", "A CSV file with the features followed by the labels; set it later on the Experiment page");
            ui.horizontal(|ui| {
                text_field(ui, &mut self.spec.csv, 220.0, true, "path/to/data.csv");
                if ui.button("Choose…").clicked() {
                    if let Some(f) = rfd::FileDialog::new().add_filter("CSV", &["csv"]).pick_file() {
                        self.spec.csv = f.display().to_string();
                    }
                }
            });
            ui.end_row();
        });
        self.spec.clamp();
        if self.spec.devices == 1 {
            ui.label(RichText::new("One device needs one router.").small().color(c.text_faint));
        }
        let model = (model_choices()[self.spec.model].build)();
        if let Some((f, l)) = model_io(&model) {
            ui.add_space(6.0);
            ui.label(
                RichText::new(format!(
                    "The model reads {} and predicts {}: the dataset needs these columns.",
                    nerl_theme::text::plural(f, "feature"),
                    nerl_theme::text::plural(l, "label")
                ))
                .small()
                .color(c.text_weak),
            );
        }
    }

    fn step_review(&mut self, ui: &mut Ui, c: &nerl_theme::Colors, mode: ThemeMode) {
        let p = build(&self.spec);
        let s = &self.spec;
        ui.horizontal_wrapped(|ui| {
            for (n, what, color) in [
                (s.devices, "device", palette::role::DEVICE),
                (s.workers(), "worker", palette::role::WORKER),
                (s.clients, "client", palette::role::CLIENT),
                (s.sources, "source", palette::role::SOURCE),
                (s.routers, "router", palette::role::ROUTER),
            ] {
                tw::badge(ui, &nerl_theme::text::plural(n, what), color);
            }
        });
        ui.add_space(8.0);
        let dc = p.dc.as_ref().expect("built");
        egui::ScrollArea::vertical().max_height(150.0).auto_shrink([false, true]).show(ui, |ui| {
            for d in &dc.devices {
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new(format!("{}  {}", d.name, d.ipv4)).strong().color(c.text));
                    ui.label(RichText::new(d.entities.join(", ")).small().color(c.text_weak));
                });
            }
        });
        ui.add_space(6.0);
        form_grid(ui, "nc-review", |ui| {
            row_label(ui, "Model", "");
            ui.label(RichText::new(model_choices()[s.model].name).color(c.text));
            ui.end_row();
            row_label(ui, "Dataset", "");
            ui.label(
                RichText::new(if s.csv.trim().is_empty() { "set later on the Experiment page" } else { s.csv.trim() }).color(c.text_weak),
            );
            ui.end_row();
            row_label(ui, "Files", "");
            ui.label(RichText::new(format!("{}, {}, {}", p.dc_file, p.conn_file, p.exp_file)).small().color(c.text_weak));
            ui.end_row();
        });
        ui.add_space(6.0);
        let errors: Vec<_> = p.validate().into_iter().filter(|i| i.severity == Severity::Error).collect();
        if errors.is_empty() {
            ui.label(
                RichText::new(format!("{}  Ready: the cluster passes validation.", icons::CHECK_CIRCLE))
                    .color(palette::ink(mode, palette::SUCCESS)),
            );
        } else {
            for e in errors.iter().take(4) {
                ui.label(RichText::new(format!("{}  {}", icons::WARNING_CIRCLE, e.message)).color(palette::ink(mode, palette::ERROR)));
            }
        }
        ui.label(
            RichText::new("Create opens it on the Cluster page as a new, unsaved project; you are asked first when the current one has unsaved changes.")
                .small()
                .color(c.text_faint),
        );
    }
}

/// One model of the list: a mark, the name and its description (wrapped to
/// the row), highlighted when selected; Space or Enter picks it when focused.
fn model_row(ui: &mut Ui, c: &nerl_theme::Colors, width: f32, m: &ModelChoice, selected: bool) -> egui::Response {
    let pad = egui::vec2(10.0, 6.0);
    let text_x = 28.0;
    let mut job = egui::text::LayoutJob::default();
    job.wrap.max_width = width - text_x - pad.x;
    let body = egui::TextStyle::Body.resolve(ui.style());
    job.append(m.name, 0.0, egui::TextFormat::simple(body.clone(), c.text));
    job.append("\n", 0.0, egui::TextFormat::simple(body, c.text));
    job.append(m.description, 0.0, egui::TextFormat::simple(egui::FontId::proportional(11.5), c.text_weak));
    let galley = ui.painter().layout_job(job);
    let height = galley.size().y + 2.0 * pad.y;
    let (rect, resp) = ui.allocate_exact_size(egui::vec2(width, height), egui::Sense::click());
    let resp = resp.on_hover_cursor(egui::CursorIcon::PointingHand);
    resp.widget_info(|| egui::WidgetInfo::selected(egui::Role::RadioButton, true, selected, m.name));
    let p = ui.painter();
    if selected {
        p.rect(rect, 8, c.accent_soft, egui::Stroke::new(1.0, c.accent_ink.gamma_multiply(0.6)), egui::StrokeKind::Inside);
    } else if resp.hovered() {
        p.rect_filled(rect, 8, c.raised);
    }
    tw::focus_ring(ui, &resp, 8.0);
    let (mark, color) = if selected { (icons::CHECK_CIRCLE, c.accent_ink) } else { (icons::CIRCLE, c.text_faint) };
    p.text(
        egui::pos2(rect.left() + pad.x + 7.0, rect.top() + pad.y + 9.0),
        egui::Align2::CENTER_CENTER,
        mark,
        egui::FontId::proportional(15.0),
        color,
    );
    p.galley(rect.left_top() + egui::vec2(text_x, pad.y), galley, c.text);
    resp
}

fn intro(ui: &mut Ui, c: &nerl_theme::Colors, text: &str) {
    ui.add(egui::Label::new(RichText::new(text).color(c.text_weak)).wrap());
    ui.add_space(10.0);
}

/// "2 devices, 6 workers" for the toast after Create.
pub fn summary(spec: &PlainSpec) -> String {
    format!(
        "Created {}: {}, {}",
        spec.name,
        nerl_theme::text::plural(spec.devices, "device"),
        nerl_theme::text::plural(spec.workers(), "worker")
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn errors(p: &Project) -> Vec<String> {
        p.validate().into_iter().filter(|i| i.severity == Severity::Error).map(|i| i.message).collect()
    }

    /// Every combination the wizard allows passes validation without errors,
    /// and the only warning left is the dataset that was not given.
    #[test]
    fn every_wizard_cluster_passes_validation() {
        let models = model_choices().len();
        for devices in [1, 2, 3, 5] {
            for wpd in [1, 2, 3] {
                for model in 0..models {
                    let mut s =
                        PlainSpec { devices, workers_per_device: wpd, model, first_ip: "192.168.1.10".into(), ..Default::default() };
                    for (sources, clients, routers) in [(1, 1, 1), (2, devices + 1, devices), (99, 99, 99)] {
                        s.sources = sources;
                        s.clients = clients;
                        s.routers = routers;
                        s.clamp();
                        let p = build(&s);
                        let e = errors(&p);
                        assert!(e.is_empty(), "{s:?}: {e:?}");
                        let warnings: Vec<String> =
                            p.validate().into_iter().filter(|i| i.severity == Severity::Warning).map(|i| i.message).collect();
                        assert!(warnings.iter().all(|w| w.contains("csvFilePath")), "{s:?}: {warnings:?}");
                        let dc = p.dc.as_ref().unwrap();
                        assert_eq!(dc.devices.len(), s.devices);
                        assert_eq!(dc.workers.len(), s.workers());
                        assert_eq!(dc.clients.len(), s.clients);
                        assert_eq!(dc.sources.len(), s.sources);
                        assert_eq!(dc.routers.len(), s.routers);
                        assert!(p.conn.as_ref().unwrap().unreachable_from_main(dc).is_empty(), "{s:?}");
                    }
                }
            }
        }
    }

    /// The default wizard cluster is the New project cluster with two workers:
    /// same servers, settings and model code.
    #[test]
    fn defaults_follow_new_project() {
        let p = build(&PlainSpec::default());
        let base = Project::new_default("my_cluster");
        let (dc, b) = (p.dc.as_ref().unwrap(), base.dc.as_ref().unwrap());
        assert_eq!(dc.settings, b.settings);
        assert_eq!(dc.main_server, b.main_server);
        assert_eq!(dc.api_server, b.api_server);
        assert_eq!(dc.workers[0].model, b.workers[0].model);
        let names = |v: Vec<&str>| v.into_iter().map(String::from).collect::<Vec<_>>();
        assert_eq!(dc.workers.iter().map(|w| w.name.as_str()).collect::<Vec<_>>(), ["worker_1", "worker_2"]);
        assert_eq!(dc.clients[0].workers, names(vec!["worker_1", "worker_2"]));
        assert_eq!(dc.sources[0].name, "source_1");
        assert_eq!(dc.routers[0].name, "router_1");
        assert_eq!(p.dc_file, "dc_my_cluster.json");
        let exp = p.exp.as_ref().unwrap();
        assert_eq!((exp.num_of_features.as_str(), exp.num_of_labels.as_str()), ("5", "3"));
        assert_eq!(exp.phases.len(), 2);
        assert_eq!(exp.name, "my_cluster");
    }

    #[test]
    fn devices_get_their_own_workers_clients_and_routers() {
        let s = PlainSpec {
            devices: 3,
            workers_per_device: 2,
            clients: 4,
            sources: 2,
            routers: 2,
            first_ip: "192.168.1.10".into(),
            ..Default::default()
        };
        let p = build(&s);
        let dc = p.dc.as_ref().unwrap();
        assert_eq!(dc.devices.iter().map(|d| d.ipv4.as_str()).collect::<Vec<_>>(), ["192.168.1.10", "192.168.1.11", "192.168.1.12"]);
        // client_1 and client_4 share device_1 and its two workers
        assert!(dc.devices[0].entities.contains(&"client_4".to_string()));
        assert_eq!(dc.clients[0].workers, ["worker_1"]);
        assert_eq!(dc.clients[3].workers, ["worker_2"]);
        assert_eq!(dc.clients[1].workers, ["worker_3", "worker_4"]);
        // device_3 has no router: its entities link to router_1
        let cm = p.conn.as_ref().unwrap();
        assert!(cm.routers["router_1"].contains(&"client_3".to_string()));
        assert!(cm.routers["router_2"].contains(&"client_2".to_string()));
        assert!(cm.routers["router_1"].contains(&"router_2".to_string()));
        // every port is different
        let mut ports: Vec<&str> = dc.routers.iter().map(|r| r.port.as_str()).collect();
        ports.extend(dc.clients.iter().map(|c| c.port.as_str()));
        ports.extend(dc.sources.iter().map(|c| c.port.as_str()));
        ports.extend([dc.main_server.port.as_str(), dc.api_server.port.as_str()]);
        let n = ports.len();
        ports.sort();
        ports.dedup();
        assert_eq!(ports.len(), n);
    }

    #[test]
    fn model_inputs_set_the_experiment_columns() {
        let cnn = model_choices().into_iter().position(|m| m.name.contains("CNN image")).expect("the CNN template");
        let p = build(&PlainSpec { model: cnn, ..Default::default() });
        let exp = p.exp.as_ref().unwrap();
        assert_eq!((exp.num_of_features.as_str(), exp.num_of_labels.as_str()), ("784", "10"));
    }

    #[test]
    fn steps_stop_on_bad_names_and_addresses() {
        let mut s = PlainSpec::default();
        assert_eq!(s.problem(0), None);
        s.name = "my cluster".into();
        assert!(s.problem(0).is_some());
        s.name = "ok".into();
        s.first_ip = "300.1.1.1".into();
        assert!(s.problem(0).is_some());
        s.first_ip = "192.168.1.250".into();
        s.devices = 10;
        assert!(s.problem(0).is_some(), "past .254");
        s.devices = 5;
        assert_eq!(s.problem(0), None);
    }

    /// The dialog in both themes: Next walks the steps with Enter, and the last
    /// step creates the cluster that `build` makes.
    #[test]
    fn keyboard_walks_the_wizard_to_create() {
        for dark in [true, false] {
            let ctx = egui::Context::default();
            nerl_theme::install(&ctx);
            nerl_theme::apply(&ctx, if dark { ThemeMode::Dark } else { ThemeMode::Light });
            let mut w = NewClusterWizard::new(0);
            let mut outcome = None;
            let screen = Some(egui::Rect::from_min_size(egui::Pos2::ZERO, egui::vec2(1280.0, 800.0)));
            for frame in 0..14 {
                let mut input = egui::RawInput { screen_rect: screen, ..Default::default() };
                // Enter on every other frame (a frame to settle in between)
                if frame > 1 && frame % 2 == 0 {
                    input.events.push(egui::Event::Key {
                        key: Key::Enter,
                        physical_key: None,
                        pressed: true,
                        repeat: false,
                        modifiers: Default::default(),
                    });
                }
                let mut o = ctx.run_ui(input, |ui| {
                    if outcome.is_none() {
                        outcome = w.show(ui.ctx());
                    }
                });
                o.textures_delta.clear();
            }
            match outcome {
                Some(Outcome::Create(p, msg)) => {
                    assert_eq!(*p, build(&PlainSpec::default()));
                    assert!(msg.contains("1 device") && msg.contains("2 workers"), "{msg}");
                }
                _ => panic!("the wizard did not create the cluster (step {})", w.step),
            }
        }
    }

    /// Every step of the dialog has the same size in both themes (the buttons
    /// never move, long model descriptions wrap instead of widening it).
    #[test]
    fn every_step_has_the_same_dialog_size() {
        for dark in [true, false] {
            let mut sizes = Vec::new();
            for step in 0..STEPS.len() {
                let ctx = egui::Context::default();
                nerl_theme::install(&ctx);
                nerl_theme::apply(&ctx, if dark { ThemeMode::Dark } else { ThemeMode::Light });
                let mut w = NewClusterWizard::new(step);
                for _ in 0..6 {
                    let input = egui::RawInput {
                        screen_rect: Some(egui::Rect::from_min_size(egui::Pos2::ZERO, egui::vec2(1440.0, 900.0))),
                        ..Default::default()
                    };
                    let mut o = ctx.run_ui(input, |ui| {
                        w.show(ui.ctx());
                    });
                    o.textures_delta.clear();
                }
                let r = ctx.memory(|m| m.area_rect(egui::Id::unique("new-cluster-wizard"))).expect("the dialog");
                sizes.push(r.size());
            }
            assert!(sizes.iter().all(|s| (s.x - sizes[0].x).abs() < 0.5 && (s.y - sizes[0].y).abs() < 0.5), "dark {dark}: {sizes:?}");
            assert!(sizes[0].x < 600.0, "{sizes:?}");
        }
    }
}
