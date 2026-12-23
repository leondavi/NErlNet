//! Network emulation of one router link (`linksProperties` of the connection
//! map): latency, jitter, bandwidth, loss, queue length, lossy traffic
//! classes and outage windows, per direction or for both, plus the default
//! entry; and the routing cost of the link (`routing.linkCosts`). Rules and
//! storage live in `nerl_model::links` and `nerl_model::routing`.

use crate::state::State;
use crate::widgets::{field_label, form_grid};
use egui::{RichText, Ui};
use nerl_model::links::{self, LinkProps};
use nerl_model::routing;
use nerl_model::{labels, ConnectionMap};
use nerl_theme::{icons, palette, widgets as tw};
use serde_json::Value;

/// Which entry of a link is edited.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Default)]
enum Direction {
    #[default]
    Both,
    Forward,
    Backward,
}

#[derive(Default)]
pub struct LinkEditor {
    /// (a, b, direction) of the last link shown.
    dir: Option<(String, String, Direction)>,
}

const NUMERIC: &[&str] = &["latencyMs", "jitterMs", "bandwidthKbps", "lossPct", "queuePkts"];

/// The stored key for `a`–`b` in `dir` (an existing spelling is reused).
fn key_for(cm: &ConnectionMap, a: &str, b: &str, dir: Direction) -> String {
    let wanted = |x: &str, y: &str, both: bool| match dir {
        Direction::Both => both,
        Direction::Forward => !both && x == a && y == b,
        Direction::Backward => !both && x == b && y == a,
    };
    links::keys_for(cm, a, b).into_iter().find(|k| links::split_key(k).is_some_and(|(x, y, both)| wanted(&x, &y, both))).unwrap_or_else(
        || match dir {
            Direction::Both => links::link_key(a, b, true),
            Direction::Forward => links::link_key(a, b, false),
            Direction::Backward => links::link_key(b, a, false),
        },
    )
}

/// The stored `linkCosts` key for `a`–`b` in `dir` (an existing spelling is reused).
fn cost_key_for(cm: &ConnectionMap, a: &str, b: &str, dir: Direction) -> String {
    let wanted = |x: &str, y: &str, both: bool| match dir {
        Direction::Both => both,
        Direction::Forward => !both && x == a && y == b,
        Direction::Backward => !both && x == b && y == a,
    };
    routing::link_cost_keys_for(cm, a, b)
        .into_iter()
        .find(|k| links::split_key(k).is_some_and(|(x, y, both)| wanted(&x, &y, both)))
        .unwrap_or_else(|| match dir {
            Direction::Both => links::link_key(a, b, true),
            Direction::Forward => links::link_key(a, b, false),
            Direction::Backward => links::link_key(b, a, false),
        })
}

/// Outage windows of one entry: rows of start / end (ms) with add and remove.
fn outages_editor(ui: &mut Ui, cm: &mut ConnectionMap, key: &str, own: Option<Vec<links::Outage>>, inherited: &[links::Outage]) {
    let mut windows = own.clone().unwrap_or_default();
    let mut changed = false;
    ui.vertical(|ui| {
        if own.is_none() && !inherited.is_empty() {
            ui.label(RichText::new(format!("Inherits {}", nerl_theme::text::plural(inherited.len(), "outage"))).small().weak());
        }
        let mut remove = None;
        for (i, (start, end)) in windows.iter_mut().enumerate() {
            ui.horizontal(|ui| {
                ui.spacing_mut().item_spacing.x = 4.0;
                ui.label(RichText::new("from").small().weak());
                changed |= ui.add(egui::DragValue::new(start).range(0.0..=f64::MAX).speed(100.0)).on_hover_text("Start (ms)").changed();
                ui.label(RichText::new("to").small().weak());
                changed |= ui.add(egui::DragValue::new(end).range(0.0..=f64::MAX).speed(100.0)).on_hover_text("End (ms)").changed();
                if ui.small_button(icons::TRASH).on_hover_text("Remove this outage").clicked() {
                    remove = Some(i);
                }
            });
        }
        if let Some(i) = remove {
            windows.remove(i);
            changed = true;
        }
        ui.horizontal(|ui| {
            if ui
                .small_button(format!("{} Add outage", icons::PLUS))
                .on_hover_text("The link fails every request during the window (detected by router failover)")
                .clicked()
            {
                let after = windows.iter().map(|w| w.1).fold(0.0, f64::max);
                let start = if after > 0.0 { after + 5000.0 } else { 20000.0 };
                windows.push((start, start + 15000.0));
                changed = true;
            }
            if own.is_some() && ui.small_button(icons::ARROW_COUNTER_CLOCKWISE).on_hover_text("Inherit the default").clicked() {
                links::set_outages(cm, key, None);
            }
        });
        if !windows.is_empty() {
            ui.label(RichText::new("Times count from the moment the sending entity's transport starts.").small().weak());
        }
    });
    if changed {
        // keep a stable order; overlaps are reported by validation
        windows.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        links::set_outages(cm, key, Some(&windows));
    }
}

fn text_of(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        other => other.to_string(),
    }
}

/// Property rows of one entry; `inherited` gives the grey placeholders.
fn props_grid(ui: &mut Ui, id: &str, cm: &mut ConnectionMap, key: &str, inherited: &LinkProps) {
    let stored = links::entry(cm, key).cloned().unwrap_or_default();
    form_grid(ui, (id, key), |ui| {
        for prop in NUMERIC {
            let label_key = format!("link.{prop}");
            field_label(ui, &label_key);
            let mut buf = stored.get(*prop).map(text_of).unwrap_or_default();
            let max = links::LINK_NUMERIC_PROPS.iter().find(|(k, _)| k == prop).and_then(|x| x.1);
            let valid = buf.trim().is_empty()
                || links::to_number(&Value::String(buf.clone())).is_some_and(|n| n >= 0.0 && max.is_none_or(|m| n <= m));
            let hint = format!("inherits {}", links::trim(inherited.number(prop).unwrap_or(0.0)));
            ui.horizontal(|ui| {
                if crate::widgets::text_field(ui, &mut buf, 100.0, valid, &hint).changed() {
                    // refused only when the section is not an object (reported by validation)
                    links::set_number(cm, key, prop, &buf);
                }
                if stored.contains_key(*prop)
                    && ui.small_button(icons::ARROW_COUNTER_CLOCKWISE).on_hover_text("Inherit the default").clicked()
                {
                    links::remove_prop(cm, key, prop);
                }
            });
            ui.end_row();
        }
        field_label(ui, "link.lossClasses");
        let own: Option<Vec<String>> = stored.get("lossClasses").and_then(Value::as_array).map(|a| a.iter().map(text_of).collect());
        ui.vertical(|ui| {
            let mut overriding = own.is_some();
            if ui.checkbox(&mut overriding, "Choose for this entry").changed() {
                let list = if overriding { Some(inherited.loss_classes.clone()) } else { None };
                links::set_loss_classes(cm, key, list.as_deref());
            }
            let mut classes = own.clone().unwrap_or_else(|| inherited.loss_classes.clone());
            ui.add_enabled_ui(overriding, |ui| {
                ui.horizontal_wrapped(|ui| {
                    for c in links::LINK_TRAFFIC_CLASSES {
                        let mut on = classes.iter().any(|x| x.eq_ignore_ascii_case(c));
                        let label = labels::value("link.lossClasses", c);
                        if ui.toggle_value(&mut on, label).on_hover_text(format!("JSON value: {c}")).changed() {
                            if on {
                                classes.push(c.to_string());
                            } else {
                                classes.retain(|x| !x.eq_ignore_ascii_case(c));
                            }
                            // keep the transport order
                            classes.sort_by_key(|x| links::LINK_TRAFFIC_CLASSES.iter().position(|k| k.eq_ignore_ascii_case(x)));
                            links::set_loss_classes(cm, key, Some(&classes));
                        }
                    }
                });
            });
        });
        ui.end_row();
        field_label(ui, "link.outages");
        let own = stored.get("outages").map(|v| links::parse_outages(v).unwrap_or_default());
        outages_editor(ui, cm, key, own, &inherited.outages);
        ui.end_row();
    });
}

impl LinkEditor {
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State, a: &str, b: &str) {
        tw::caption(ui, "Routing and network emulation");
        ui.label(
            RichText::new("The routing cost of this link, and the latency, bandwidth, loss and outages the runtime adds on it (empty fields inherit the defaults).")
                .small()
                .weak(),
        );
        let placed: Vec<String> =
            st.project.dc.as_ref().map(|d| d.devices.iter().flat_map(|x| x.entities.iter().cloned()).collect()).unwrap_or_default();
        let routing = st.routing();
        let cm = st.project.conn.get_or_insert_with(Default::default);
        let parsed = links::parse(cm, &placed);
        // pick the direction: the one stored for this link, else both
        let dir = match &self.dir {
            Some((x, y, d)) if x == a && y == b => *d,
            _ => {
                let d = links::keys_for(cm, a, b)
                    .first()
                    .and_then(|k| links::split_key(k))
                    .map(|(x, _, both)| match (both, x == a) {
                        (true, _) => Direction::Both,
                        (false, true) => Direction::Forward,
                        (false, false) => Direction::Backward,
                    })
                    .unwrap_or_default();
                self.dir = Some((a.to_string(), b.to_string(), d));
                d
            }
        };
        let mut new_dir = dir;
        ui.horizontal_wrapped(|ui| {
            for (d, text) in [
                (Direction::Both, "Both directions".to_string()),
                (Direction::Forward, format!("{a} {} {b}", icons::ARROW_RIGHT)),
                (Direction::Backward, format!("{b} {} {a}", icons::ARROW_RIGHT)),
            ] {
                let has = links::entry(cm, &key_for(cm, a, b, d)).is_some();
                let text = if has { format!("{text} •") } else { text };
                if ui.selectable_label(dir == d, text).clicked() {
                    new_dir = d;
                }
            }
        });
        if new_dir != dir {
            self.dir = Some((a.to_string(), b.to_string(), new_dir));
        }
        let key = key_for(cm, a, b, new_dir);
        // ---- routing cost of the link
        let cost_key = cost_key_for(cm, a, b, new_dir);
        // the cost the edited direction gets without its own entry (forward for both)
        let (fx, fy) = if new_dir == Direction::Backward { (b, a) } else { (a, b) };
        let inherited_cost = match &routing {
            Some(r) if r.ok => r.cost(fx, fy).to_string(),
            _ => routing::link_cost_text(cm, "default").unwrap_or_else(|| "1".into()),
        };
        form_grid(ui, ("link-cost", a, b), |ui| {
            field_label(ui, "link.cost");
            let stored = routing::link_cost_text(cm, &cost_key);
            let mut buf = stored.clone().unwrap_or_default();
            let valid = buf.trim().is_empty() || buf.trim().parse::<i64>().is_ok_and(|c| (1..=routing::MAX_LINK_COST).contains(&c));
            // wraps in a narrow inspector instead of cutting the button off
            ui.horizontal_wrapped(|ui| {
                if crate::widgets::text_field(ui, &mut buf, 90.0, valid, &format!("inherits {inherited_cost}")).changed() {
                    routing::set_link_cost(cm, &cost_key, &buf);
                }
                // the emulated latency of the edited direction (forward for both)
                let (x, y) = if new_dir == Direction::Backward { (b, a) } else { (a, b) };
                let latency = parsed.lookup(x, y).latency_ms;
                let derived = routing::cost_from_latency(latency);
                if ui
                    .add_enabled(latency > 0.0, egui::Button::new(format!("{} from latency", icons::TIMER)).small())
                    .on_hover_text(format!("Cost {derived}: one per started 10 ms of emulated latency ({} ms)", links::trim(latency)))
                    .on_disabled_hover_text("Set a latency first")
                    .clicked()
                {
                    routing::set_link_cost(cm, &cost_key, &derived.to_string());
                }
                if stored.is_some() && ui.small_button(icons::ARROW_COUNTER_CLOCKWISE).on_hover_text("Back to the default cost").clicked() {
                    routing::set_link_cost(cm, &cost_key, "");
                }
            });
            ui.end_row();
        });
        if let Some(r) = &routing {
            let shown: Vec<String> = [(a, b), (b, a)]
                .iter()
                .filter(|(x, y)| r.out.get(*x).is_some_and(|o| o.iter().any(|n| n == y)))
                .map(|(x, y)| format!("{x} {} {y}: cost {}", icons::ARROW_RIGHT, r.cost(x, y)))
                .collect();
            if !shown.is_empty() {
                ui.label(RichText::new(shown.join("   ")).small().weak())
                    .on_hover_text("Costs as stored before this frame's edits; higher costs steer shortest paths away from the link");
            }
        }
        ui.add_space(4.0);
        props_grid(ui, "link-props", cm, &key, &parsed.default);
        if links::entry(cm, &key).is_some() && ui.small_button(format!("{} Clear this entry", icons::ERASER)).clicked() {
            links::remove_entry(cm, &key);
        }
        // effective values after this frame's edits
        let parsed = links::parse(cm, &placed);
        for (x, y) in [(a, b), (b, a)] {
            let l = parsed.lookup(x, y).label();
            ui.label(
                RichText::new(format!("{x} {} {y}: {}", icons::ARROW_RIGHT, if l.is_empty() { "no emulation".to_string() } else { l }))
                    .small()
                    .weak(),
            );
        }
        let mine = links::keys_for(cm, a, b);
        for (_, m) in parsed.errors.iter().filter(|(k, _)| mine.contains(k) || k == links::LINKS_DEFAULT_KEY) {
            ui.label(RichText::new(format!("{} {m}", icons::WARNING)).small().color(palette::ERROR));
        }
        ui.add_space(4.0);
        egui::CollapsingHeader::new("Defaults for every link").id_salt("link-defaults").show(ui, |ui| {
            props_grid(ui, "link-default", cm, links::LINKS_DEFAULT_KEY, &LinkProps::default());
        });
    }
}
