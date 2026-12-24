//! "Discover Nerlnet hosts": finds the machines of the LAN that run Nerlnet
//! (`nerl_model::discovery`, protocol v1 of docs/Discovery.md: UDP broadcast
//! with a TCP `/status` sweep as fallback) in a background thread, lists them
//! and turns them into DC devices ("Add as device", "Assign to device").
//!
//! Shown as a window (Cluster toolbar) and as a compact section of the device
//! inspector; DC devices get online / busy / offline markers on the canvas and
//! the worker inspector shows the backends of the worker's host.

use crate::state::{Selection, State};
use egui::{Color32, RichText, Ui};
use nerl_model::discovery::{self, Host, Job, Options, Sweep};
use nerl_model::validate::valid_name;
use nerl_model::{defs, Device, DistributedConfig};
use nerl_theme::text::{fitted_label, plural};
use nerl_theme::{icons, palette, widgets as tw, ThemeMode};
use std::collections::HashMap;
use std::time::Instant;

/// Version of this checkout; hosts running another one get a warning.
pub const APP_VERSION: &str = env!("CARGO_PKG_VERSION");

/// Whether a DC device answered the last discovery.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Presence<'a> {
    /// No discovery has run yet.
    Unknown,
    Online(&'a Host),
    /// A session runs there.
    Busy(&'a Host),
    Offline,
}

impl Presence<'_> {
    pub fn color(&self) -> Option<Color32> {
        match self {
            Presence::Unknown => None,
            Presence::Online(_) => Some(palette::SUCCESS),
            Presence::Busy(_) => Some(palette::WARNING),
            Presence::Offline => Some(palette::role::DEVICE),
        }
    }

    /// Short description for tooltips.
    pub fn describe(&self) -> String {
        match self {
            Presence::Unknown => String::new(),
            Presence::Online(h) => format!("online: {} (Nerlnet {})", h.label(), h.version),
            Presence::Busy(h) => format!("busy: {} runs session {}", h.label(), h.session.as_ref().map(|s| s.short()).unwrap_or_default()),
            Presence::Offline => "offline: no Nerlnet host answered at this address".into(),
        }
    }
}

#[derive(Default)]
pub struct Discovery {
    job: Option<Job>,
    pub hosts: Vec<Host>,
    pub error: Option<String>,
    /// When the last discovery finished.
    pub finished: Option<Instant>,
    started: Option<Instant>,
    /// Also sweep the local /24 over TCP.
    sweep: bool,
    /// Extra addresses (unicast UDP) or CIDRs (TCP sweep), comma separated.
    others: String,
    /// Chosen address of a multi-homed host (by host key).
    ip_choice: HashMap<String, String>,
    /// The full table window is open.
    pub window_open: bool,
    /// The window was placed once in this session (below the toolbar).
    placed: bool,
}

fn key(h: &Host) -> String {
    format!("{}|{}", h.hostname, h.ip)
}

/// A device name from a host name: lower case, `[a-z0-9_]`, unique in the DC.
pub fn device_name_for(dc: &DistributedConfig, host: &Host) -> String {
    let base = host.hostname.split('.').next().unwrap_or("").to_lowercase();
    let mut name: String = base.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
    name = name.trim_start_matches(|c: char| !c.is_ascii_lowercase()).trim_end_matches('_').to_string();
    if name.is_empty() || !valid_name(&name) {
        name = format!("pc_{}", host.ip.rsplit('.').next().unwrap_or("1"));
    }
    let taken = |n: &str| dc.devices.iter().any(|d| d.name == n) || dc.all_names().iter().any(|x| x == n);
    if !taken(&name) {
        return name;
    }
    (2..).map(|i| format!("{name}_{i}")).find(|n| !taken(n)).expect("a free name")
}

impl Discovery {
    pub fn running(&self) -> bool {
        self.job.as_ref().is_some_and(Job::running)
    }

    /// Collect a finished background discovery.
    pub fn poll(&mut self) {
        if let Some(job) = self.job.as_mut() {
            if let Some(result) = job.poll() {
                match result {
                    Ok(hosts) => {
                        self.hosts = hosts;
                        self.error = None;
                    }
                    Err(e) => self.error = Some(e),
                }
                self.finished = Some(Instant::now());
                self.job = None;
            }
        }
    }

    pub fn start(&mut self, ctx: &egui::Context) {
        let mut opts = Options::default();
        let mut ranges = Vec::new();
        for item in self.others.split([',', ' ']).map(str::trim).filter(|s| !s.is_empty()) {
            if item.contains('/') {
                ranges.push(item.to_string());
            } else if let Ok(ip) = item.parse() {
                opts.targets.push(ip);
            }
        }
        opts.sweep = if !ranges.is_empty() {
            Sweep::Ranges(ranges)
        } else if self.sweep {
            Sweep::Always
        } else {
            Sweep::Auto
        };
        let ctx = ctx.clone();
        self.job = Some(Job::start_with(opts, move || ctx.request_repaint()));
        self.started = Some(Instant::now());
        self.error = None;
    }

    pub fn host_for_ip(&self, ip: &str) -> Option<&Host> {
        self.hosts.iter().find(|h| h.answers_ip(ip))
    }

    /// Presence of a DC device address.
    pub fn presence(&self, ip: &str) -> Presence<'_> {
        if self.finished.is_none() {
            return Presence::Unknown;
        }
        match self.host_for_ip(ip) {
            Some(h) if h.busy() => Presence::Busy(h),
            Some(h) => Presence::Online(h),
            None => Presence::Offline,
        }
    }

    fn chosen_ip(&self, h: &Host) -> String {
        let candidates = h.candidate_ips();
        self.ip_choice
            .get(&key(h))
            .filter(|ip| candidates.contains(ip))
            .cloned()
            .or_else(|| candidates.first().cloned())
            .unwrap_or_else(|| h.ip.clone())
    }

    /// Discover button, options and the status line.
    fn controls(&mut self, ui: &mut Ui, id: &str) {
        ui.horizontal_wrapped(|ui| {
            if self.running() {
                ui.add(egui::Spinner::new());
                let secs = self.started.map(|s| s.elapsed().as_secs_f32()).unwrap_or(0.0);
                ui.label(RichText::new(format!("Looking for Nerlnet hosts… {secs:.1} s")).small().weak());
                if ui.small_button("Cancel").clicked() {
                    if let Some(j) = self.job.as_mut() {
                        j.cancel();
                    }
                    self.job = None;
                }
                ui.ctx().request_repaint_after(std::time::Duration::from_millis(100));
            } else {
                let text = if self.finished.is_some() {
                    format!("{} Discover again", icons::ARROW_CLOCKWISE)
                } else {
                    format!("{} Discover", icons::BROADCAST)
                };
                if tw::primary_button(ui, &text)
                    .on_hover_text("Broadcast on the LAN (UDP 8484); sweeps the local network over TCP when nothing answers")
                    .clicked()
                {
                    self.start(ui.ctx());
                }
            }
            ui.checkbox(&mut self.sweep, "Also sweep the local network").on_hover_text(
                "Ask every address of this machine's /24 networks over TCP (slower; finds hosts whose firewall drops broadcasts)",
            );
        });
        ui.horizontal(|ui| {
            ui.label(RichText::new("Other subnets").small().weak());
            ui.add(
                egui::TextEdit::singleline(&mut self.others)
                    .id_salt((id, "others"))
                    .hint_text("10.0.4.0/24, 10.1.2.3")
                    .desired_width(220.0),
            )
            .on_hover_text("Addresses are asked directly (unicast UDP), ranges are swept over TCP. Broadcasts do not cross routers.");
        });
        if let Some(e) = &self.error {
            ui.label(RichText::new(format!("{} {e}", icons::WARNING)).small().color(palette::ERROR));
        } else if let Some(t) = self.finished {
            let n = self.hosts.len();
            let ago = t.elapsed().as_secs();
            let when = if ago < 60 { format!("{ago} s ago") } else { format!("{} min ago", ago / 60) };
            let text = if n == 0 {
                format!("No Nerlnet host answered ({when}). Is NerlnetRun.sh running there, and are UDP and TCP port 8484 open?")
            } else {
                format!("{} found {when}", plural(n, "host"))
            };
            ui.label(RichText::new(text).small().weak());
        }
    }
}

/// State and session of a host as a coloured badge.
fn state_badge(ui: &mut Ui, h: &Host) {
    let (text, col) = if h.busy() {
        let what = h.session.as_ref().map(|s| if s.name.is_empty() { s.short() } else { s.name.clone() }).unwrap_or_default();
        (format!("busy: {what}"), palette::WARNING)
    } else if h.state == "running" || h.state == "waiting_init" {
        ("ready".to_string(), palette::SUCCESS)
    } else if h.state.is_empty() {
        ("unknown".to_string(), palette::role::DEVICE)
    } else {
        (h.state.replace('_', " "), palette::INFO)
    };
    tw::badge(ui, &text, col).on_hover_text(format!(
        "Initiator: {}\nSession: {}",
        if h.state.is_empty() { "-" } else { &h.state },
        h.session.as_ref().map(|s| format!("{} {} ({})", s.id, s.name, s.state)).unwrap_or_else(|| "none".into())
    ));
}

fn version_cell(ui: &mut Ui, h: &Host) {
    let mode = ThemeMode::of_ui(ui);
    if h.version.is_empty() {
        ui.label(RichText::new("-").small().weak());
    } else if h.version != APP_VERSION {
        ui.label(RichText::new(format!("{} {}", icons::WARNING, h.version)).small().color(palette::ink(mode, palette::WARNING)))
            .on_hover_text(format!(
                "This host runs Nerlnet {} {}; this app is {APP_VERSION}. Mixed versions may refuse newer settings.",
                h.version, h.release
            ));
    } else {
        ui.label(RichText::new(&h.version).small()).on_hover_text(if h.release.is_empty() {
            String::new()
        } else {
            format!("Release {}", h.release)
        });
    }
}

fn backends_cell(ui: &mut Ui, h: &Host) {
    if h.legacy {
        ui.label(RichText::new("unknown").small().weak()).on_hover_text("A Nerlnet release before 1.7.2 does not report its backends");
        return;
    }
    ui.horizontal(|ui| {
        ui.spacing_mut().item_spacing.x = 4.0;
        if h.backends.is_empty() {
            ui.label(RichText::new("none").small().color(palette::WARNING)).on_hover_text("No worker backend is loaded on this host");
        }
        for b in &h.backends {
            let col = if b.eq_ignore_ascii_case(defs::INFRA_TORCH) { palette::AMBER } else { palette::VIOLET };
            tw::badge(ui, b, col);
        }
    });
}

/// The full table (window).
pub fn window(ctx: &egui::Context, st: &mut State) {
    let mut d = std::mem::take(&mut st.discovery);
    d.poll();
    let mut open = d.window_open;
    if !open {
        st.discovery = d;
        return;
    }
    let mut win = egui::Window::new(format!("{} Discover Nerlnet hosts", icons::BROADCAST));
    if !d.placed {
        // below the toolbar, clear of the title bar, whatever position was remembered
        win = win.current_pos(ctx.content_rect().left_top() + egui::vec2(230.0, 120.0));
        d.placed = true;
    }
    win.open(&mut open)
        .default_width(820.0)
        .min_width(520.0)
        .max_width((ctx.content_rect().width() - 80.0).max(520.0))
        .resizable(true)
        .collapsible(false)
        .show(ctx, |ui| {
            d.controls(ui, "window");
            ui.add_space(6.0);
            if d.hosts.is_empty() {
                return;
            }
            let mismatched = discovery::version_mismatch(&d.hosts, APP_VERSION).len();
            if mismatched > 0 {
                ui.label(
                    RichText::new(format!(
                        "{} {} run another Nerlnet version than this app ({APP_VERSION})",
                        icons::WARNING,
                        plural(mismatched, "host")
                    ))
                    .small()
                    .color(palette::WARNING),
                );
            }
            egui::ScrollArea::both().max_height(420.0).auto_shrink([false, true]).show(ui, |ui| hosts_table(ui, st, &mut d));
        });
    d.window_open = open;
    st.discovery = d;
}

fn hosts_table(ui: &mut Ui, st: &mut State, d: &mut Discovery) {
    let Some(dc) = st.project.dc.as_ref() else { return };
    let devices: Vec<(String, String)> = dc.devices.iter().map(|x| (x.name.clone(), x.ipv4.clone())).collect();
    let font = egui::TextStyle::Body.resolve(ui.style());
    let mut add: Option<(Host, String)> = None;
    let mut assign: Option<(usize, String)> = None;
    egui::Grid::new("discover-hosts").num_columns(6).striped(true).spacing([12.0, 6.0]).show(ui, |ui| {
        for h in ["Host", "Address", "Version", "State", "Backends", "Device"] {
            ui.label(RichText::new(h).small().strong());
        }
        ui.end_row();
        let hosts = d.hosts.clone();
        for h in &hosts {
            let weak = ui.visuals().weak_text_color();
            let strong = ui.visuals().strong_text_color();
            let system = [h.os.as_str(), h.arch.as_str()].iter().filter(|s| !s.is_empty()).copied().collect::<Vec<_>>().join(" / ");
            let found = match (h.via_udp, h.via_http) {
                (true, true) => "broadcast and sweep",
                (true, false) => "broadcast",
                _ => "network sweep",
            };
            let tip = format!(
                "{}{}\nFound by {found}",
                if system.is_empty() { "System unknown".to_string() } else { system },
                if h.otp.is_empty() { String::new() } else { format!(", OTP {}", h.otp) }
            );
            if h.legacy {
                fitted_label(ui, &format!("{} (before 1.7.2)", h.ip), font.clone(), weak, 170.0).on_hover_text(tip);
            } else {
                fitted_label(ui, &h.hostname, font.clone(), strong, 170.0).on_hover_text(tip);
            }
            // address, with a choice for multi-homed hosts
            let candidates = h.candidate_ips();
            let mut chosen = d.chosen_ip(h);
            if candidates.len() > 1 {
                egui::ComboBox::from_id_salt(("dh-ip", key(h))).selected_text(RichText::new(&chosen).monospace()).width(130.0).show_ui(
                    ui,
                    |ui| {
                        for ip in &candidates {
                            ui.selectable_value(&mut chosen, ip.clone(), ip);
                        }
                    },
                );
                d.ip_choice.insert(key(h), chosen.clone());
            } else {
                ui.label(RichText::new(&chosen).monospace());
            }
            version_cell(ui, h);
            state_badge(ui, h);
            backends_cell(ui, h);
            // the DC device at this address, or the actions
            let mapped = devices.iter().position(|(_, ip)| h.answers_ip(ip));
            match mapped {
                Some(i) => {
                    if ui.link(format!("{} {}", icons::CHECK_CIRCLE, devices[i].0)).on_hover_text("The DC device at this address").clicked()
                    {
                        st.selection = Selection::Device(i);
                    }
                }
                None => {
                    ui.horizontal(|ui| {
                        // both actions in one size
                        if ui
                            .button(format!("{} Add as device", icons::PLUS))
                            .on_hover_text("New DC device named after the host, at the chosen address")
                            .clicked()
                        {
                            add = Some((h.clone(), chosen.clone()));
                        }
                        ui.menu_button("Assign to…", |ui| {
                            for (i, (name, ip)) in devices.iter().enumerate() {
                                if ui.button(format!("{name} ({ip})")).on_hover_text(format!("Set {name}'s address to {chosen}")).clicked()
                                {
                                    assign = Some((i, chosen.clone()));
                                    ui.close();
                                }
                            }
                        });
                    });
                }
            }
            ui.end_row();
        }
    });
    apply(st, add, assign);
}

fn apply(st: &mut State, add: Option<(Host, String)>, assign: Option<(usize, String)>) {
    let Some(dc) = st.project.dc.as_mut() else { return };
    if let Some((h, ip)) = add {
        let name = device_name_for(dc, &h);
        dc.devices.push(Device { name: name.clone(), ipv4: ip.clone(), ..Default::default() });
        st.selection = Selection::Device(dc.devices.len() - 1);
        st.toasts.success(format!("Added device {name} ({ip})"));
    }
    if let Some((i, ip)) = assign {
        if let Some(dev) = dc.devices.get_mut(i) {
            dev.ipv4 = ip.clone();
            let name = dev.name.clone();
            st.toasts.success(format!("{name} now uses {ip}"));
        }
    }
}

/// Compact section of the device inspector: discover, then assign a host to this device.
pub fn device_section(ui: &mut Ui, st: &mut State, dev: usize) {
    let mut d = std::mem::take(&mut st.discovery);
    d.poll();
    let ip = st.project.dc.as_ref().and_then(|x| x.devices.get(dev)).map(|x| x.ipv4.clone()).unwrap_or_default();
    let (word, color, describe, host) = {
        let p = d.presence(&ip);
        let host = match p {
            Presence::Online(h) | Presence::Busy(h) => Some(h.clone()),
            _ => None,
        };
        (presence_word(&p), p.color(), p.describe(), host)
    };
    let header = match color {
        Some(_) => format!("{} Discover Nerlnet hosts  ·  {word}", icons::BROADCAST),
        None => format!("{} Discover Nerlnet hosts", icons::BROADCAST),
    };
    let mut assign = None;
    egui::CollapsingHeader::new(header).id_salt(("discover", dev)).default_open(d.finished.is_some()).show(ui, |ui| {
        d.controls(ui, "device");
        if let Some(col) = color {
            ui.horizontal_wrapped(|ui| {
                crate::widgets::dot(ui, col);
                ui.label(RichText::new(&describe).small());
            });
            if let Some(h) = &host {
                if h.version != APP_VERSION && !h.version.is_empty() {
                    ui.label(
                        RichText::new(format!("{} runs Nerlnet {}; this app is {APP_VERSION}", h.label(), h.version))
                            .small()
                            .color(palette::WARNING),
                    );
                }
                ui.horizontal_wrapped(|ui| {
                    ui.label(RichText::new("Backends").small().weak());
                    backends_cell(ui, h);
                });
            }
        }
        let others: Vec<Host> = d.hosts.iter().filter(|h| !h.answers_ip(&ip)).cloned().collect();
        if !others.is_empty() {
            ui.add_space(4.0);
            ui.label(RichText::new("Use another host for this device:").small().weak());
            let font = egui::FontId::proportional(13.0);
            for h in &others {
                ui.horizontal(|ui| {
                    let chosen = d.chosen_ip(h);
                    let col = ui.visuals().strong_text_color();
                    fitted_label(ui, &h.label(), font.clone(), col, 130.0);
                    ui.label(RichText::new(&chosen).monospace().small());
                    state_badge(ui, h);
                    if ui.small_button("Assign").on_hover_text(format!("Set this device's address to {chosen}")).clicked() {
                        assign = Some((dev, chosen));
                    }
                });
            }
        }
        if !d.hosts.is_empty() && ui.small_button(format!("{} Open the full table", icons::TABLE)).clicked() {
            d.window_open = true;
        }
    });
    st.discovery = d;
    apply(st, None, assign);
}

fn presence_word(p: &Presence) -> &'static str {
    match p {
        Presence::Unknown => "",
        Presence::Online(_) => "online",
        Presence::Busy(_) => "busy",
        Presence::Offline => "offline",
    }
}

/// Backends of the host running a worker's client (shown when assigning workers).
pub fn worker_backends(ui: &mut Ui, st: &mut State, worker: &str) {
    st.discovery.poll();
    let Some(dc) = st.project.dc.as_ref() else { return };
    let Some(ci) = dc.owner_client(worker) else { return };
    let client = dc.clients[ci].name.clone();
    let Some(dev) = dc.device_of(&client) else { return };
    let ip = dc.devices[dev].ipv4.clone();
    let device = dc.devices[dev].name.clone();
    let infra = dc.workers.iter().find(|w| w.name == worker).map(|w| w.model.infra_type.clone()).unwrap_or_default();
    let backend = defs::INFRA_TYPES.iter().find(|(_, c)| *c == infra).map(|(n, _)| *n).unwrap_or("");
    let Some(h) = st.discovery.host_for_ip(&ip) else {
        if st.discovery.finished.is_some() {
            ui.label(RichText::new(format!("{device} ({ip}) did not answer the last discovery")).small().weak());
        }
        return;
    };
    ui.horizontal_wrapped(|ui| {
        ui.label(RichText::new(format!("{} on {} ({device}):", icons::DESKTOP_TOWER, h.label())).small().weak());
        backends_cell(ui, h);
    });
    if !h.legacy && (backend == defs::INFRA_TORCH || backend == defs::INFRA_ONNX) && !h.has_backend(backend) {
        ui.label(
            RichText::new(format!("{} {} has no {backend} backend loaded: this worker cannot run there", icons::WARNING, h.label()))
                .small()
                .color(palette::WARNING),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn device_names_come_from_host_names() {
        let mut dc = DistributedConfig::new_default();
        let host = |name: &str, ip: &str| Host { hostname: name.into(), ip: ip.into(), ..Default::default() };
        assert_eq!(device_name_for(&dc, &host("Lab-Node1.local", "192.168.1.20")), "lab_node1");
        assert_eq!(device_name_for(&dc, &host("", "192.168.1.40")), "pc_40");
        assert_eq!(device_name_for(&dc, &host("9-rack", "10.0.0.7")), "rack");
        dc.devices.push(Device { name: "lab_node1".into(), ..Default::default() });
        assert_eq!(device_name_for(&dc, &host("lab-node1", "192.168.1.20")), "lab_node1_2");
        // every generated name passes the DC name rule
        for n in ["UPPER", "a.b.c", "x_", "--", "node-07"] {
            assert!(valid_name(&device_name_for(&dc, &host(n, "10.0.0.9"))), "{n}");
        }
    }

    #[test]
    fn presence_follows_the_last_discovery() {
        let mut d = Discovery::default();
        assert_eq!(d.presence("192.168.1.20"), Presence::Unknown);
        let mut busy = Host { hostname: "b".into(), ip: "192.168.1.21".into(), ..Default::default() };
        busy.session = Some(nerl_model::discovery::SessionInfo { id: "s-1".into(), state: "deployed".into(), ..Default::default() });
        d.hosts = vec![Host { hostname: "a".into(), ip: "192.168.1.20".into(), ..Default::default() }, busy];
        d.finished = Some(Instant::now());
        assert!(matches!(d.presence("192.168.1.20"), Presence::Online(_)));
        assert!(matches!(d.presence("192.168.1.21"), Presence::Busy(_)));
        assert_eq!(d.presence("192.168.1.99"), Presence::Offline);
    }
}
