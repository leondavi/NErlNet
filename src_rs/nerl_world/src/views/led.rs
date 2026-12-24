//! Status LEDs and their rich hover cards.
//!
//! A LED is a small glowing dot (pulsing for "starting"/"running" unless
//! reduce-motion is on). Hovering it opens a compact glass card with the state
//! in words, how long it has been like that, and a breakdown whose items jump
//! to the relevant page. Clicking (or Enter/Space when focused) pins the card.

use super::widgets::c;
use crate::app::NerlWorldApp;
use crate::monitor::Health;
use crate::nav::{section_led, step_led, Led, LedState, Page, Section};
use egui::{Color32, Frame, Margin, Response, RichText, Sense, Ui, Vec2};
use nerl_theme::palette;
use std::time::Duration;

/// Teal used for "finished".
const TEAL: Color32 = Color32::from_rgb(0x2D, 0xD4, 0xBF);

pub fn led_color(led: Led, dark: bool) -> Color32 {
    match led {
        Led::Off => {
            if dark {
                Color32::from_rgb(0x5C, 0x60, 0x6C)
            } else {
                Color32::from_rgb(0xA0, 0xA4, 0xAE)
            }
        }
        Led::Green | Led::GreenPulse => palette::SUCCESS,
        Led::Blue => palette::INFO,
        Led::Teal => TEAL,
        Led::Amber => palette::AMBER,
        Led::Red => palette::ERROR,
    }
}

pub fn led_word(led: Led) -> &'static str {
    match led {
        Led::Off => "Idle",
        Led::Green => "OK",
        Led::GreenPulse => "Running",
        Led::Blue => "Starting",
        Led::Teal => "Finished",
        Led::Amber => "Attention",
        Led::Red => "Problem",
    }
}

/// Outer radius of a LED's glow at the peak of its pulse, in LED radii.
pub const GLOW: f32 = 2.6;

/// How far a LED of `radius` paints from its centre (glow at its peak):
/// the room every layout must leave around it so the glow is never clipped.
pub fn led_extent(radius: f32) -> f32 {
    radius * GLOW
}

/// Side of the square a LED needs for its whole glow.
pub fn led_slot_size(radius: f32) -> f32 {
    (2.0 * led_extent(radius)).ceil()
}

/// Allocate room for a LED with its whole glow (rows, tables, chips) and
/// paint it in the middle.
pub fn led_slot(ui: &mut Ui, radius: f32, led: Led) -> Response {
    let (rect, resp) = ui.allocate_exact_size(Vec2::splat(led_slot_size(radius)), Sense::hover());
    paint_led(ui, rect.center(), radius, led);
    resp
}

/// Paint a LED at `center` (no interaction). It paints up to
/// [`led_extent`]`(radius)` from the centre.
pub fn paint_led(ui: &Ui, center: egui::Pos2, radius: f32, led: Led) {
    let dark = ui.visuals().dark_mode;
    let col = led_color(led, dark);
    let p = ui.painter();
    let pulse = if led.pulses() {
        nerl_theme::anim::pulse(ui.ctx(), 1.6)
    } else {
        0.5
    };
    if led != Led::Off {
        p.circle_filled(
            center,
            radius * (GLOW - 0.6 + 0.6 * pulse),
            col.gamma_multiply(0.10 + 0.10 * pulse),
        );
        p.circle_filled(center, radius * 1.45, col.gamma_multiply(0.25));
    }
    p.circle_filled(center, radius, col);
    p.circle_filled(
        center - Vec2::splat(radius * 0.3),
        radius * 0.35,
        Color32::from_white_alpha(if led == Led::Off { 30 } else { 90 }),
    );
    if led.pulses() {
        nerl_theme::anim::keep_alive(ui.ctx());
    }
}

/// An interactive LED (hover → card, click/Enter → pinned card).
pub fn led_button(ui: &mut Ui, id: egui::Id, state: &LedState, radius: f32) -> Response {
    // the whole glow inside the allocation (it was clipped at a scroll area's edge)
    let size = Vec2::splat(led_slot_size(radius).max(radius * 2.0 + 8.0));
    let (rect, _) = ui.allocate_exact_size(size, Sense::hover());
    let resp = ui.interact(rect, id, Sense::click());
    paint_led(ui, rect.center(), radius, state.led);
    if resp.has_focus() {
        ui.painter().circle_stroke(
            rect.center(),
            radius + 3.0,
            egui::Stroke::new(1.0, c(ui).accent_hover),
        );
    }
    resp.on_hover_cursor(egui::CursorIcon::PointingHand)
}

/// What a card item asks the app to do.
#[derive(Clone, Debug, PartialEq)]
pub enum CardAction {
    Go(Page),
    Logs(String),
}

/// Card target.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Target {
    Section(Section),
    Step(Page),
}

impl Target {
    pub fn key(self) -> String {
        match self {
            Target::Section(s) => format!("section:{s:?}"),
            Target::Step(p) => format!("step:{p:?}"),
        }
    }

    pub fn state(self, app: &NerlWorldApp) -> LedState {
        let f = app.nav_facts();
        match self {
            Target::Section(s) => section_led(s, &f),
            Target::Step(p) => step_led(p, &f),
        }
    }
}

/// Show the hover card for `resp` and the pinned popup on click. Applies the chosen action.
pub fn attach_card(app: &mut NerlWorldApp, resp: &Response, target: Target) {
    let state = target.state(app);
    let (since, dur) = app.led_since(&target.key(), state.led);
    let mut action: Option<CardAction> = None;
    let app_ref: &NerlWorldApp = app;
    let r = resp.clone().on_hover_ui(|ui| {
        if let Some(a) = card(ui, app_ref, target, &state, &since, dur) {
            action = Some(a);
        }
    });
    egui::Popup::from_toggle_button_response(&r)
        .close_behavior(egui::PopupCloseBehavior::CloseOnClickOutside)
        .show(|ui| {
            if let Some(a) = card(ui, app_ref, target, &state, &since, dur) {
                action = Some(a);
            }
        });
    match action {
        Some(CardAction::Go(p)) => app.page = p,
        Some(CardAction::Logs(dev)) => {
            app.ui.monitor.log_device = Some(dev);
            app.ui.monitor.tab = super::monitor::Tab::Logs;
            app.page = Page::Monitor;
        }
        None => {}
    }
}

fn fmt_since(d: Duration) -> String {
    let s = d.as_secs();
    if s < 60 {
        format!("{s} s")
    } else if s < 3600 {
        format!("{} min", s / 60)
    } else {
        format!("{} h {} min", s / 3600, (s % 3600) / 60)
    }
}

fn link(ui: &mut Ui, text: &str) -> bool {
    let r = ui
        .add(
            egui::Label::new(RichText::new(text).size(12.0))
                .sense(Sense::click())
                .truncate(),
        )
        .on_hover_cursor(egui::CursorIcon::PointingHand);
    nerl_theme::widgets::focus_ring(ui, &r, 4.0);
    r.clicked()
}

fn row_led(ui: &mut Ui, led: Led) {
    led_slot(ui, 3.5, led);
}

/// The card body. Returns an action when an item was clicked.
fn card(
    ui: &mut Ui,
    app: &NerlWorldApp,
    target: Target,
    state: &LedState,
    since: &str,
    dur: Duration,
) -> Option<CardAction> {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let mut action = None;
    Frame::new().inner_margin(Margin::same(4)).show(ui, |ui| {
        ui.set_max_width(360.0);
        ui.horizontal(|ui| {
            row_led(ui, state.led);
            let title = match target {
                Target::Section(s) => s.title(),
                Target::Step(p) => p.title(),
            };
            ui.label(RichText::new(title).strong().color(col.text));
            ui.label(
                RichText::new(led_word(state.led))
                    .strong()
                    .color(led_color(state.led, dark)),
            );
        });
        ui.label(
            RichText::new(format!("since {since} · {}", fmt_since(dur)))
                .size(11.0)
                .color(col.text_faint),
        );
        ui.label(RichText::new(&state.tip).size(12.0).color(col.text_weak));
        ui.separator();
        let section = match target {
            Target::Section(s) => Some(s),
            Target::Step(_) => None,
        };
        if let Some(s) = section {
            // Section cards list their steps first.
            let f = app.nav_facts();
            for p in s.pages() {
                let st = step_led(p, &f);
                ui.horizontal(|ui| {
                    row_led(ui, st.led);
                    if link(ui, &format!("{}. {}: {}", p.step(), p.title(), st.tip)) {
                        action = Some(CardAction::Go(p));
                    }
                });
            }
            ui.separator();
        }
        let page = match target {
            Target::Step(p) => Some(p),
            Target::Section(_) => None,
        };
        let (cfg, env, var) = match (section, page) {
            (Some(Section::Prepare), _) => (true, true, true),
            (_, Some(Page::Setup)) => (true, false, false),
            (_, Some(Page::Doctor)) => (false, true, false),
            (_, Some(Page::Plan)) => (false, false, true),
            _ => (false, false, false),
        };
        if cfg || env || var {
            if let Some(a) = prepare_details(ui, app, cfg, env, var) {
                action = Some(a);
            }
        }
        if section == Some(Section::Execution)
            || matches!(
                page,
                Some(Page::Cluster | Page::Machines | Page::Run | Page::Monitor)
            )
        {
            if let Some(a) = execution_details(ui, app) {
                action = Some(a);
            }
        }
        if section == Some(Section::Results)
            || matches!(
                page,
                Some(Page::Runs | Page::Results | Page::Compare | Page::Export)
            )
        {
            if let Some(a) = results_details(ui, app) {
                action = Some(a);
            }
        }
        if page == Some(Page::Home) {
            match &app.workspace {
                Some(ws) => {
                    ui.label(
                        RichText::new(crate::paths::display(&ws.dir))
                            .monospace()
                            .size(11.5),
                    );
                }
                None => {
                    if link(ui, "Open a workspace →") {
                        action = Some(CardAction::Go(Page::Home));
                    }
                }
            }
        }
    });
    action
}

fn prepare_details(
    ui: &mut Ui,
    app: &NerlWorldApp,
    configs: bool,
    env: bool,
    variant: bool,
) -> Option<CardAction> {
    let col = c(ui);
    let mut action = None;
    if configs {
        let mut by_doc: Vec<(&str, usize, usize)> = Vec::new();
        for f in &app.findings {
            let idx = match by_doc.iter().position(|(d, _, _)| *d == f.doc) {
                Some(i) => i,
                None => {
                    by_doc.push((f.doc, 0, 0));
                    by_doc.len() - 1
                }
            };
            match f.severity {
                nerl_model::Severity::Error => by_doc[idx].1 += 1,
                nerl_model::Severity::Warning => by_doc[idx].2 += 1,
                nerl_model::Severity::Info => {}
            }
        }
        let summary: Vec<String> = by_doc
            .iter()
            .filter(|(_, e, w)| e + w > 0)
            .map(|(d, e, w)| {
                format!(
                    "{d}: {}, {}",
                    nerl_theme::text::plural(*e, "error"),
                    nerl_theme::text::plural(*w, "warning")
                )
            })
            .collect();
        ui.label(RichText::new("Configuration").strong().size(12.0));
        if summary.is_empty() {
            ui.label(
                RichText::new("No errors or warnings")
                    .size(12.0)
                    .color(super::widgets::ink(ui, palette::SUCCESS)),
            );
        } else {
            ui.label(
                RichText::new(summary.join(" · "))
                    .size(11.5)
                    .color(col.text_weak),
            );
        }
        for f in app
            .findings
            .iter()
            .filter(|f| f.severity != nerl_model::Severity::Info)
            .take(5)
        {
            ui.horizontal(|ui| {
                row_led(
                    ui,
                    if f.severity == nerl_model::Severity::Error {
                        Led::Red
                    } else {
                        Led::Amber
                    },
                );
                if link(ui, &format!("{} · {}", f.doc, f.message)) {
                    action = Some(CardAction::Go(Page::Setup));
                }
            });
        }
    }
    if env {
        ui.label(RichText::new("Environment").strong().size(12.0));
        for chk in app
            .doctor_checks
            .iter()
            .filter(|c| c.status >= crate::doctor::CheckStatus::Warn)
            .chain(
                app.doctor_checks
                    .iter()
                    .filter(|c| c.status == crate::doctor::CheckStatus::Ok),
            )
            .take(6)
        {
            ui.horizontal(|ui| {
                let (sym, color) = match chk.status {
                    crate::doctor::CheckStatus::Ok => ("✓", palette::SUCCESS),
                    crate::doctor::CheckStatus::Info => ("·", col.text_faint),
                    crate::doctor::CheckStatus::Warn => ("!", palette::AMBER),
                    crate::doctor::CheckStatus::Fail => ("✗", palette::ERROR),
                };
                ui.label(RichText::new(sym).color(color).strong());
                if link(ui, &format!("{}: {}", chk.title, chk.detail)) {
                    action = Some(CardAction::Go(Page::Doctor));
                }
            });
        }
        if app.doctor_checks.is_empty() {
            ui.label(
                RichText::new("checks running…")
                    .size(11.5)
                    .color(col.text_faint),
            );
        }
    }
    if variant {
        ui.label(RichText::new("Variant").strong().size(12.0));
        if link(ui, &app.base_variant().label) {
            action = Some(CardAction::Go(Page::Plan));
        }
    }
    action
}

fn execution_details(ui: &mut Ui, app: &NerlWorldApp) -> Option<CardAction> {
    let col = c(ui);
    let mut action = None;
    ui.label(RichText::new("Machines").strong().size(12.0));
    for d in &app.monitor.devices {
        let led = match d.health {
            Health::Running | Health::Waiting => Led::Green,
            Health::Starting => Led::Blue,
            Health::Degraded => Led::Amber,
            Health::Down => Led::Red,
            Health::Unknown => Led::Off,
        };
        ui.horizontal(|ui| {
            row_led(ui, led);
            let state = d
                .init
                .as_ref()
                .map(|s| s.state.clone())
                .unwrap_or_else(|| d.health.label().to_string());
            // the latency only when there is one (no "—" placeholder in a sentence)
            let text = match d.latency_ms {
                Some(l) => format!("{} · {} · {state} · {l:.1} ms", d.name, d.ip),
                None => format!("{} · {} · {state}", d.name, d.ip),
            };
            if link(ui, &text) {
                action = Some(CardAction::Logs(d.name.clone()));
            }
        });
    }
    let ported: Vec<_> = app
        .monitor
        .entities
        .iter()
        .filter(|e| e.port.is_some())
        .collect();
    let up = ported
        .iter()
        .filter(|e| e.health == Health::Running)
        .count();
    ui.label(
        RichText::new(format!("Entities up {up}/{}", ported.len()))
            .size(11.5)
            .color(col.text_weak),
    );
    if let Some(run) = &app.runs.run {
        ui.label(RichText::new("Run").strong().size(12.0));
        let phase = run
            .current_phase
            .as_ref()
            .map(|(i, n, name, _)| format!("phase {}/{n} “{name}”", i + 1))
            .unwrap_or_else(|| "—".into());
        let frac = run.timeline.fraction();
        let elapsed = run.elapsed().as_secs_f64();
        let eta = if frac > 0.05 && !run.state.is_finished() {
            format!(
                " · ETA ~{}",
                fmt_since(Duration::from_secs_f64(
                    elapsed * (1.0 - frac as f64) / frac as f64
                ))
            )
        } else {
            String::new()
        };
        if link(
            ui,
            &format!(
                "{} · {phase} · {:.0}% · {}{eta}",
                run.state.label(),
                frac * 100.0,
                fmt_since(run.elapsed())
            ),
        ) {
            action = Some(CardAction::Go(Page::Run));
        }
        if let Some(e) = run.errors.last() {
            let text: String = e.message.chars().take(140).collect();
            ui.horizontal_wrapped(|ui| {
                ui.label(
                    RichText::new(format!(
                        "Last error: {text}{}",
                        if e.message.len() > 140 { "…" } else { "" }
                    ))
                    .size(11.5)
                    .color(palette::ERROR),
                );
                if link(ui, "show more") {
                    action = Some(CardAction::Go(Page::Run));
                }
            });
        }
    }
    let alerts = app.monitor.active_alerts();
    if alerts > 0
        && link(
            ui,
            &format!("{} →", nerl_theme::text::plural(alerts, "active alert")),
        )
    {
        action = Some(CardAction::Go(Page::Monitor));
    }
    action
}

fn results_details(ui: &mut Ui, app: &NerlWorldApp) -> Option<CardAction> {
    let col = c(ui);
    let mut action = None;
    ui.label(RichText::new("Selected run").strong().size(12.0));
    match (&app.results.manifest, &app.results.record) {
        (Some(m), rec) => {
            if link(
                ui,
                &format!(
                    "{} · {} · {}",
                    m.experiment_name,
                    m.variant,
                    m.created_at
                        .get(..16)
                        .unwrap_or(&m.created_at)
                        .replace('T', " ")
                ),
            ) {
                action = Some(CardAction::Go(Page::Results));
            }
            let phases = rec.as_ref().map(|r| r.phases.as_slice()).unwrap_or(&[]);
            let kinds = [
                (
                    "training",
                    phases.iter().any(|p| p.is_training() && !p.loss.is_empty()),
                ),
                (
                    "prediction",
                    phases.iter().any(|p| !p.performance.is_empty()),
                ),
                ("communication", phases.iter().any(|p| !p.comm.is_empty())),
                ("federated", phases.iter().any(|p| !p.fl_rounds.is_empty())),
            ];
            ui.horizontal_wrapped(|ui| {
                for (k, ok) in kinds {
                    ui.label(
                        RichText::new(format!("{k} {}", if ok { "✓" } else { "–" }))
                            .size(11.5)
                            .color(if ok { palette::SUCCESS } else { col.text_faint }),
                    );
                }
            });
            if m.status != "completed" && !phases.is_empty() {
                ui.label(
                    RichText::new(format!(
                        "Partial: the run {} after {}",
                        m.status,
                        nerl_theme::text::plural(phases.len(), "phase")
                    ))
                    .size(11.5)
                    .color(super::widgets::ink(ui, palette::AMBER)),
                );
            }
        }
        _ => {
            if link(
                ui,
                if app.history.is_empty() {
                    "No runs yet"
                } else {
                    "Pick a run →"
                },
            ) {
                action = Some(CardAction::Go(Page::Runs));
            }
        }
    }
    match &app.last_export {
        Some(p) => {
            ui.label(
                RichText::new(format!("Exported to {}", crate::paths::display(p)))
                    .size(11.5)
                    .color(col.text_weak),
            );
        }
        None => {
            if link(ui, "Not exported yet — Export →") {
                action = Some(CardAction::Go(Page::Export));
            }
        }
    }
    action
}

#[cfg(test)]
mod tests {
    use super::*;
    use egui::{pos2, vec2, Rect};

    /// Run one frame at `time` seconds (a pulse with period 1.6 s peaks at 0.8 s)
    /// and return the visual bounds of everything painted by `f`.
    fn painted_bounds(time: f64, f: impl FnMut(&mut Ui)) -> Rect {
        let ctx = egui::Context::default();
        let input = |t: f64| egui::RawInput {
            screen_rect: Some(Rect::from_min_size(egui::Pos2::ZERO, vec2(400.0, 300.0))),
            time: Some(t),
            ..Default::default()
        };
        // headless runs: the font atlas deltas are never uploaded, so clear
        // them (egui asserts on dropped deltas in debug builds)
        ctx.run_ui(input(0.0), |_| {}).textures_delta.clear();
        let mut f = f;
        let mut out = ctx.run_ui(input(time), |ui| f(ui));
        out.textures_delta.clear();
        out.shapes.iter().fold(Rect::NOTHING, |r, s| {
            r.union(s.shape.visual_bounding_rect())
        })
    }

    /// The glow of every pulsing LED at its peak stays within `led_extent`.
    #[test]
    fn led_glow_at_its_peak_fits_led_extent() {
        let c = pos2(200.0, 150.0);
        for led in [
            Led::Blue,
            Led::GreenPulse,
            Led::Green,
            Led::Teal,
            Led::Amber,
            Led::Red,
            Led::Off,
        ] {
            for radius in [3.5f32, 4.0, 5.0] {
                for t in [0.0, 0.4, 0.8, 1.2] {
                    let b = painted_bounds(t, |ui| paint_led(ui, c, radius, led));
                    let reach = (b.max - c).max_elem().max((c - b.min).max_elem());
                    assert!(
                        reach <= led_extent(radius) + 0.6,
                        "{led:?} r {radius} t {t}: paints {reach} from its centre, extent {}",
                        led_extent(radius)
                    );
                }
            }
        }
    }

    /// A LED slot (rows, tables, chips) and a LED button hold the whole glow,
    /// so a scroll area's or row's clip at the slot's edge never cuts it.
    #[test]
    fn led_slots_and_buttons_hold_the_whole_glow() {
        for radius in [3.5f32, 4.0, 5.0] {
            assert!(
                led_slot_size(radius) / 2.0 >= led_extent(radius),
                "slot for r {radius}"
            );
            let mut slot = Rect::NOTHING;
            let mut glow = Rect::NOTHING;
            let b = painted_bounds(0.8, |ui| {
                // a table cell at the very left of a clipped area
                ui.set_clip_rect(ui.max_rect());
                let r = led_slot(ui, radius, Led::Blue);
                slot = r.rect;
                glow =
                    Rect::from_center_size(r.rect.center(), Vec2::splat(2.0 * led_extent(radius)));
            });
            assert!(
                slot.contains_rect(glow.shrink(0.01)),
                "r {radius}: slot {slot:?} glow {glow:?}"
            );
            assert!(
                slot.expand(0.6).contains_rect(b),
                "r {radius}: paints {b:?} outside its slot {slot:?}"
            );
        }
    }

    /// The pulse ring of a status dot fits its allocation.
    #[test]
    fn status_dot_pulse_fits_its_allocation() {
        for t in [0.0, 0.8, 1.6] {
            let mut alloc = Rect::NOTHING;
            let b = painted_bounds(t, |ui| {
                alloc = super::super::widgets::status_dot(ui, palette::INFO, true).rect;
            });
            assert!(
                alloc.expand(0.6).contains_rect(b),
                "t {t}: paints {b:?} outside {alloc:?}"
            );
        }
    }

    /// The step bar and the sidebar leave each LED room for its glow.
    #[test]
    fn stepper_and_sidebar_leave_room_for_the_glow() {
        use super::super::shell::{
            rect_top_for_step_led, STEP_CIRCLE_R, STEP_LED_INSET, STEP_LED_OFFSET,
        };
        // LED centre below the bar's top, minus the glow, stays inside the bar
        let led_y = rect_top_for_step_led() - STEP_CIRCLE_R + STEP_LED_OFFSET.y;
        assert!(
            led_y - led_extent(3.5) >= 0.0,
            "step LED glow reaches {} above the bar",
            led_extent(3.5) - led_y
        );
        assert!(
            STEP_LED_INSET >= led_extent(3.5) + 1.0,
            "sidebar LED glow crosses the row's right edge"
        );
    }
}
