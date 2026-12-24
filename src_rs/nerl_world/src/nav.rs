//! Information architecture: three workflow sections (Prepare → Execution →
//! Results), each made of four ordered steps (pages), plus the status LEDs
//! of sections and steps derived from real application state.

/// A workflow section.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Section {
    Prepare,
    Execution,
    Results,
}

impl Section {
    pub const ALL: [Section; 3] = [Section::Prepare, Section::Execution, Section::Results];

    pub fn title(self) -> &'static str {
        match self {
            Section::Prepare => "Prepare",
            Section::Execution => "Execution",
            Section::Results => "Results",
        }
    }

    pub fn icon(self) -> &'static str {
        match self {
            Section::Prepare => nerl_theme::icons::SLIDERS_HORIZONTAL,
            Section::Execution => nerl_theme::icons::ROCKET_LAUNCH,
            Section::Results => nerl_theme::icons::CHART_LINE,
        }
    }

    /// The section's steps, in order.
    pub fn pages(self) -> [Page; 4] {
        match self {
            Section::Prepare => [Page::Home, Page::Setup, Page::Plan, Page::Doctor],
            Section::Execution => [Page::Cluster, Page::Machines, Page::Run, Page::Monitor],
            Section::Results => [Page::Runs, Page::Results, Page::Compare, Page::Export],
        }
    }

    /// 1-based position, used for ⌘1/⌘2/⌘3.
    pub fn number(self) -> usize {
        Section::ALL.iter().position(|s| *s == self).unwrap_or(0) + 1
    }
}

/// A page (= one step of a section).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Page {
    Home,
    Setup,
    Plan,
    Doctor,
    Cluster,
    Machines,
    Run,
    Monitor,
    Runs,
    Results,
    Compare,
    Export,
}

impl Page {
    /// Every page in workflow order.
    pub const ALL: [Page; 12] = [
        Page::Home,
        Page::Setup,
        Page::Plan,
        Page::Doctor,
        Page::Cluster,
        Page::Machines,
        Page::Run,
        Page::Monitor,
        Page::Runs,
        Page::Results,
        Page::Compare,
        Page::Export,
    ];

    /// Parse a page name given on the command line (old names still work).
    pub fn from_name(name: &str) -> Option<Page> {
        let n = name.trim().to_ascii_lowercase();
        let alias = match n.as_str() {
            "home" | "workspace" => Some(Page::Home),
            "plan" | "variants" => Some(Page::Plan),
            "ready" | "doctor" | "checklist" => Some(Page::Doctor),
            "machines" | "network" | "connectivity" | "hosts" | "discover" | "discovery" => {
                Some(Page::Machines)
            }
            "runs" | "history" => Some(Page::Runs),
            "export" | "exports" => Some(Page::Export),
            _ => None,
        };
        alias.or_else(|| {
            Page::ALL.into_iter().find(|p| {
                p.title().to_ascii_lowercase() == n || format!("{p:?}").to_ascii_lowercase() == n
            })
        })
    }

    pub fn section(self) -> Section {
        match self {
            Page::Home | Page::Setup | Page::Plan | Page::Doctor => Section::Prepare,
            Page::Cluster | Page::Machines | Page::Run | Page::Monitor => Section::Execution,
            Page::Runs | Page::Results | Page::Compare | Page::Export => Section::Results,
        }
    }

    /// 1-based step number inside its section.
    pub fn step(self) -> usize {
        self.section()
            .pages()
            .iter()
            .position(|p| *p == self)
            .unwrap_or(0)
            + 1
    }

    pub fn title(self) -> &'static str {
        match self {
            Page::Home => "Workspace",
            Page::Setup => "Setup",
            Page::Plan => "Variants",
            Page::Doctor => "Doctor",
            Page::Cluster => "Cluster",
            Page::Machines => "Machines & network",
            Page::Run => "Run",
            Page::Monitor => "Monitor",
            Page::Runs => "Runs",
            Page::Results => "Results",
            Page::Compare => "Compare",
            Page::Export => "Export",
        }
    }

    /// One-line description shown under the step bar.
    pub fn purpose(self) -> &'static str {
        match self {
            Page::Home => "Open or create the experiment workspace",
            Page::Setup => "Files, machines, sources, models and data slices",
            Page::Plan => "Optional: precision, federated settings and sweeps",
            Page::Doctor => "Environment checks and the ready-to-run checklist",
            Page::Cluster => "Start Nerlnet on every device",
            Page::Machines => "Machine reachability and the connection map",
            Page::Run => "Run the experiment with live progress",
            Page::Monitor => "Live health, events, alerts and logs",
            Page::Runs => "Every run of this workspace",
            Page::Results => "Training, prediction, communication and federated results",
            Page::Compare => "Side-by-side comparison of runs",
            Page::Export => "Figures, tables and manifests to share",
        }
    }

    pub fn icon(self) -> &'static str {
        match self {
            Page::Home => nerl_theme::icons::HOUSE,
            Page::Setup => nerl_theme::icons::SLIDERS_HORIZONTAL,
            Page::Plan => nerl_theme::icons::ARROWS_SPLIT,
            Page::Doctor => nerl_theme::icons::STETHOSCOPE,
            Page::Cluster => nerl_theme::icons::ROCKET_LAUNCH,
            Page::Machines => nerl_theme::icons::SHARE_NETWORK,
            Page::Run => nerl_theme::icons::PLAY,
            Page::Monitor => nerl_theme::icons::HEARTBEAT,
            Page::Runs => nerl_theme::icons::LIST_CHECKS,
            Page::Results => nerl_theme::icons::CHART_LINE,
            Page::Compare => nerl_theme::icons::ARROWS_LEFT_RIGHT,
            Page::Export => nerl_theme::icons::FILE_CODE,
        }
    }

    /// Previous step in workflow order (crosses sections).
    pub fn prev(self) -> Option<Page> {
        let i = Page::ALL.iter().position(|p| *p == self)?;
        i.checked_sub(1).map(|j| Page::ALL[j])
    }

    /// Next step in workflow order (crosses sections).
    pub fn next(self) -> Option<Page> {
        let i = Page::ALL.iter().position(|p| *p == self)?;
        Page::ALL.get(i + 1).copied()
    }
}

// ---------------------------------------------------------------------------
// Status LEDs
// ---------------------------------------------------------------------------

/// Colour/animation of a status LED.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Led {
    /// Grey: nothing yet / idle / stopped.
    Off,
    Green,
    /// Gently pulsing green: running.
    GreenPulse,
    /// Pulsing blue: starting / deploying.
    Blue,
    /// Solid teal: finished.
    Teal,
    Amber,
    Red,
}

impl Led {
    /// Steps with these LEDs count as completed (check mark).
    pub fn is_done(self) -> bool {
        matches!(self, Led::Green | Led::Teal)
    }

    pub fn pulses(self) -> bool {
        matches!(self, Led::Blue | Led::GreenPulse)
    }
}

/// A LED plus the tooltip explaining it and what to do next.
#[derive(Clone, Debug, PartialEq)]
pub struct LedState {
    pub led: Led,
    pub tip: String,
}

fn led(led: Led, tip: impl Into<String>) -> LedState {
    LedState {
        led,
        tip: tip.into(),
    }
}

/// Lifecycle of the current run, as the LEDs see it.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum RunFact {
    #[default]
    None,
    Starting,
    Running,
    Paused,
    Completed,
    Failed,
    Cancelled,
}

/// Everything the LEDs depend on (gathered by the app each frame).
#[derive(Clone, Debug, Default, PartialEq)]
pub struct NavFacts {
    pub workspace_open: bool,
    pub configs_complete: bool,
    pub config_errors: usize,
    pub config_warnings: usize,
    /// Variant label ("baseline" when nothing is overridden).
    pub variant: String,
    pub doctor_ran: bool,
    pub doctor_fail: usize,
    pub doctor_warn: usize,
    pub devices: usize,
    pub devices_starting: usize,
    pub devices_listening: usize,
    pub devices_failed: usize,
    pub machines_probed: bool,
    pub machines_up: usize,
    pub run: RunFact,
    pub active_alerts: usize,
    pub runs_total: usize,
    pub selected_has_results: bool,
    pub selected_partial: bool,
    /// Why the selected run's results are partial (lost results chunks).
    pub partial_reason: Option<String>,
    pub compare_rows: usize,
    pub exported: bool,
}

fn plural(n: usize, what: &str) -> String {
    if n == 1 {
        format!("1 {what}")
    } else {
        format!("{n} {what}s")
    }
}

/// LED of one step.
pub fn step_led(page: Page, f: &NavFacts) -> LedState {
    match page {
        Page::Home => {
            if f.workspace_open {
                led(Led::Green, "Workspace open")
            } else {
                led(Led::Off, "Open or create a workspace to start")
            }
        }
        Page::Setup => {
            if !f.configs_complete {
                led(
                    Led::Off,
                    "Choose the DC, connection map and experiment files",
                )
            } else if f.config_errors > 0 {
                led(
                    Led::Red,
                    format!(
                        "{} in Setup. Click to fix",
                        plural(f.config_errors, "validation error")
                    ),
                )
            } else if f.config_warnings > 0 {
                led(
                    Led::Amber,
                    format!("Valid, with {}", plural(f.config_warnings, "warning")),
                )
            } else {
                led(Led::Green, "Configs are valid")
            }
        }
        Page::Plan => {
            if !f.configs_complete {
                led(Led::Off, "Load the configs first (optional step)")
            } else if f.variant.is_empty() || f.variant == "baseline" {
                led(
                    Led::Green,
                    "Baseline: the experiment runs as configured (optional step)",
                )
            } else {
                led(Led::Green, format!("Variant: {}", f.variant))
            }
        }
        Page::Doctor => {
            if !f.doctor_ran {
                led(Led::Off, "Environment checks are running…")
            } else if f.doctor_fail > 0 {
                led(
                    Led::Red,
                    format!(
                        "{}. See the fix commands",
                        plural(f.doctor_fail, "environment problem")
                    ),
                )
            } else if f.doctor_warn > 0 {
                led(
                    Led::Amber,
                    format!("Environment OK with {}", plural(f.doctor_warn, "warning")),
                )
            } else {
                led(Led::Green, "Environment checks pass")
            }
        }
        Page::Cluster => {
            if f.devices == 0 {
                led(Led::Off, "No devices – load a DC file")
            } else if f.devices_starting > 0 {
                led(
                    Led::Blue,
                    format!(
                        "Starting Nerlnet on {}…",
                        plural(f.devices_starting, "device")
                    ),
                )
            } else if f.devices_failed > 0 {
                led(
                    Led::Red,
                    format!(
                        "Nerlnet failed on {}. Open the log",
                        plural(f.devices_failed, "device")
                    ),
                )
            } else if f.devices_listening == f.devices {
                led(Led::Green, "Nerlnet is running on every device")
            } else if f.devices_listening > 0 {
                led(
                    Led::Amber,
                    format!(
                        "Nerlnet runs on {}/{} devices. Launch the rest",
                        f.devices_listening, f.devices
                    ),
                )
            } else {
                led(Led::Off, "Nerlnet is stopped. Launch it or press Check")
            }
        }
        Page::Machines => {
            if f.devices == 0 || !f.machines_probed {
                led(Led::Off, "Machines not probed yet")
            } else if f.machines_up == f.devices {
                led(
                    Led::Green,
                    format!("All {} reachable", plural(f.devices, "machine")),
                )
            } else if f.machines_up > 0 {
                led(
                    Led::Amber,
                    format!("{}/{} machines reachable", f.machines_up, f.devices),
                )
            } else {
                led(
                    Led::Red,
                    "No machine is reachable. Check the addresses and that Nerlnet runs",
                )
            }
        }
        Page::Run => match f.run {
            RunFact::None => led(Led::Off, "No run yet. Press Run experiment"),
            RunFact::Starting => led(Led::Blue, "Starting the run…"),
            RunFact::Running => led(Led::GreenPulse, "Running"),
            RunFact::Paused => led(Led::GreenPulse, "Paused between phases (step mode)"),
            RunFact::Completed => led(Led::Teal, "Finished. Open the results"),
            RunFact::Failed => led(Led::Red, "The run failed. See the error and suggested fix"),
            RunFact::Cancelled => led(Led::Off, "Stopped by the user"),
        },
        Page::Monitor => {
            if f.active_alerts > 0 {
                led(
                    Led::Amber,
                    format!(
                        "{}. Open the Alerts tab",
                        plural(f.active_alerts, "active alert")
                    ),
                )
            } else if f.machines_probed && (f.machines_up > 0 || f.run == RunFact::Running) {
                led(Led::Green, "No alerts")
            } else if f.machines_probed {
                led(Led::Off, "Nothing to monitor yet: start the cluster")
            } else {
                led(Led::Off, "Monitoring starts once a DC is loaded")
            }
        }
        Page::Runs => {
            if f.runs_total > 0 {
                led(
                    Led::Green,
                    format!("{} in this workspace", plural(f.runs_total, "run")),
                )
            } else {
                led(Led::Off, "No runs yet")
            }
        }
        Page::Results => {
            if let (true, Some(why)) = (f.selected_has_results, &f.partial_reason) {
                led(Led::Amber, format!("Partial results – {why}"))
            } else if f.selected_has_results {
                led(Led::Green, "Results are ready")
            } else if f.selected_partial {
                led(Led::Amber, "Partial results (the run did not complete)")
            } else {
                led(Led::Off, "Select a finished run")
            }
        }
        Page::Compare => {
            if f.compare_rows >= 2 {
                led(Led::Green, format!("Comparing {} runs", f.compare_rows))
            } else {
                led(Led::Off, "Select at least two runs to compare")
            }
        }
        Page::Export => {
            if f.exported {
                led(Led::Green, "Exported")
            } else {
                led(Led::Off, "Nothing exported in this session yet")
            }
        }
    }
}

/// LED of a whole section.
pub fn section_led(section: Section, f: &NavFacts) -> LedState {
    match section {
        Section::Prepare => {
            if !f.workspace_open || !f.configs_complete {
                led(Led::Off, "Nothing loaded yet")
            } else if f.config_errors > 0 || f.doctor_fail > 0 {
                let mut parts = Vec::new();
                if f.config_errors > 0 {
                    parts.push(plural(f.config_errors, "validation error"));
                }
                if f.doctor_fail > 0 {
                    parts.push(plural(f.doctor_fail, "environment problem"));
                }
                led(Led::Red, format!("Not ready: {}", parts.join(", ")))
            } else if f.config_warnings > 0 || f.doctor_warn > 0 {
                led(Led::Amber, "Ready, with warnings")
            } else {
                led(Led::Green, "Valid and ready to run")
            }
        }
        Section::Execution => match f.run {
            RunFact::Running | RunFact::Paused => led(Led::GreenPulse, "Experiment running"),
            RunFact::Starting => led(Led::Blue, "Starting…"),
            RunFact::Failed => led(Led::Red, "The last run failed"),
            RunFact::Completed => led(Led::Teal, "The last run finished"),
            RunFact::None | RunFact::Cancelled => {
                if f.devices_starting > 0 {
                    led(Led::Blue, "Deploying Nerlnet…")
                } else if f.devices_failed > 0 {
                    led(Led::Red, "Nerlnet failed on a device")
                } else if f.run == RunFact::Cancelled {
                    led(Led::Off, "Stopped")
                } else {
                    led(Led::Off, "Idle")
                }
            }
        },
        Section::Results => {
            if let (true, Some(why)) = (f.selected_has_results, &f.partial_reason) {
                led(Led::Amber, format!("Partial results – {why}"))
            } else if f.selected_has_results {
                led(Led::Green, "Results ready")
            } else if f.selected_partial {
                led(Led::Amber, "Partial results only")
            } else if f.runs_total > 0 {
                led(
                    Led::Off,
                    format!(
                        "{} – open one to see its results",
                        plural(f.runs_total, "run")
                    ),
                )
            } else {
                led(Led::Off, "No results yet")
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sections_steps_and_order() {
        for s in Section::ALL {
            for (i, p) in s.pages().iter().enumerate() {
                assert_eq!(p.section(), s);
                assert_eq!(p.step(), i + 1);
            }
        }
        assert_eq!(Page::Doctor.next(), Some(Page::Cluster));
        assert_eq!(Page::Home.prev(), None);
        assert_eq!(Page::Export.next(), None);
        assert_eq!(Section::Results.number(), 3);
    }

    #[test]
    fn deep_links_keep_old_names() {
        assert_eq!(Page::from_name("variants"), Some(Page::Plan));
        assert_eq!(Page::from_name("plan"), Some(Page::Plan));
        assert_eq!(Page::from_name("network"), Some(Page::Machines));
        assert_eq!(Page::from_name("results"), Some(Page::Results));
        assert_eq!(Page::from_name("Monitor"), Some(Page::Monitor));
        assert_eq!(Page::from_name("history"), Some(Page::Runs));
        assert_eq!(Page::from_name("nope"), None);
    }

    fn ready() -> NavFacts {
        NavFacts {
            workspace_open: true,
            configs_complete: true,
            doctor_ran: true,
            devices: 2,
            ..Default::default()
        }
    }

    #[test]
    fn prepare_leds() {
        assert_eq!(
            section_led(Section::Prepare, &NavFacts::default()).led,
            Led::Off
        );
        assert_eq!(section_led(Section::Prepare, &ready()).led, Led::Green);
        let warn = NavFacts {
            config_warnings: 2,
            ..ready()
        };
        assert_eq!(section_led(Section::Prepare, &warn).led, Led::Amber);
        let bad = NavFacts {
            config_errors: 2,
            ..ready()
        };
        let s = step_led(Page::Setup, &bad);
        assert_eq!(s.led, Led::Red);
        assert!(s.tip.contains("2 validation errors"));
        assert_eq!(section_led(Section::Prepare, &bad).led, Led::Red);
        let doc = NavFacts {
            doctor_fail: 1,
            ..ready()
        };
        assert_eq!(step_led(Page::Doctor, &doc).led, Led::Red);
        assert!(step_led(Page::Doctor, &doc)
            .tip
            .starts_with("1 environment problem"));
    }

    #[test]
    fn execution_leds_follow_the_lifecycle() {
        let f = ready();
        assert_eq!(section_led(Section::Execution, &f).led, Led::Off);
        assert_eq!(
            section_led(
                Section::Execution,
                &NavFacts {
                    devices_starting: 1,
                    ..ready()
                }
            )
            .led,
            Led::Blue
        );
        for (run, want) in [
            (RunFact::Starting, Led::Blue),
            (RunFact::Running, Led::GreenPulse),
            (RunFact::Paused, Led::GreenPulse),
            (RunFact::Completed, Led::Teal),
            (RunFact::Failed, Led::Red),
            (RunFact::Cancelled, Led::Off),
        ] {
            assert_eq!(
                section_led(Section::Execution, &NavFacts { run, ..ready() }).led,
                want,
                "{run:?}"
            );
            assert_eq!(
                step_led(Page::Run, &NavFacts { run, ..ready() }).led,
                want,
                "{run:?}"
            );
        }
        assert_eq!(
            step_led(
                Page::Cluster,
                &NavFacts {
                    devices_listening: 1,
                    ..ready()
                }
            )
            .led,
            Led::Amber
        );
        assert_eq!(
            step_led(
                Page::Cluster,
                &NavFacts {
                    devices_listening: 2,
                    ..ready()
                }
            )
            .led,
            Led::Green
        );
        assert_eq!(
            step_led(
                Page::Machines,
                &NavFacts {
                    machines_probed: true,
                    machines_up: 0,
                    ..ready()
                }
            )
            .led,
            Led::Red
        );
        assert_eq!(
            step_led(
                Page::Machines,
                &NavFacts {
                    machines_probed: true,
                    machines_up: 2,
                    ..ready()
                }
            )
            .led,
            Led::Green
        );
        assert_eq!(
            step_led(
                Page::Monitor,
                &NavFacts {
                    active_alerts: 3,
                    ..ready()
                }
            )
            .led,
            Led::Amber
        );
    }

    #[test]
    fn monitor_is_not_done_while_no_machine_answers() {
        let down = NavFacts {
            machines_probed: true,
            machines_up: 0,
            ..ready()
        };
        let m = step_led(Page::Monitor, &down);
        assert_eq!(m.led, Led::Off);
        assert!(!m.led.is_done());
        let up = NavFacts {
            machines_probed: true,
            machines_up: 1,
            ..ready()
        };
        assert_eq!(step_led(Page::Monitor, &up).led, Led::Green);
    }

    #[test]
    fn results_card_counts_the_runs_when_none_is_selected() {
        let f = NavFacts {
            runs_total: 3,
            ..ready()
        };
        let s = section_led(Section::Results, &f);
        assert!(s.tip.contains("3 runs"), "{}", s.tip);
        assert!(!s.tip.contains("No results"), "{}", s.tip);
    }

    #[test]
    fn lost_results_chunks_turn_results_amber_with_the_reason() {
        let f = NavFacts {
            selected_has_results: true,
            partial_reason: Some("Phase “train”: results chunks 1, 3 never arrived".into()),
            ..ready()
        };
        for state in [
            section_led(Section::Results, &f),
            step_led(Page::Results, &f),
        ] {
            assert_eq!(state.led, Led::Amber);
            assert!(
                state.tip.contains("Partial results") && state.tip.contains("1, 3"),
                "{}",
                state.tip
            );
        }
    }

    #[test]
    fn results_leds() {
        assert_eq!(section_led(Section::Results, &ready()).led, Led::Off);
        assert_eq!(
            section_led(
                Section::Results,
                &NavFacts {
                    selected_partial: true,
                    ..ready()
                }
            )
            .led,
            Led::Amber
        );
        assert_eq!(
            section_led(
                Section::Results,
                &NavFacts {
                    selected_has_results: true,
                    ..ready()
                }
            )
            .led,
            Led::Green
        );
        assert_eq!(
            step_led(
                Page::Compare,
                &NavFacts {
                    compare_rows: 1,
                    ..ready()
                }
            )
            .led,
            Led::Off
        );
        assert_eq!(
            step_led(
                Page::Compare,
                &NavFacts {
                    compare_rows: 2,
                    ..ready()
                }
            )
            .led,
            Led::Green
        );
        assert!(Led::Teal.is_done() && !Led::Amber.is_done() && Led::Blue.pulses());
    }
}
