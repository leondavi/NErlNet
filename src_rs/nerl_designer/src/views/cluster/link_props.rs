//! Network emulation of one router link (`linksProperties` of the connection
//! map): latency, jitter, bandwidth, loss, queue length and lossy traffic
//! classes, per direction or for both, plus the default entry. Rules and
//! storage live in `nerl_model::links`.

use crate::state::State;
use crate::widgets::{field_label, form_grid};
use egui::{RichText, Ui};
use nerl_model::links::{self, LinkProps};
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
    });
}

impl LinkEditor {
    pub fn ui(&mut self, ui: &mut Ui, st: &mut State, a: &str, b: &str) {
        tw::caption(ui, "Network emulation");
        ui.label(
            RichText::new("Latency, bandwidth and loss the runtime adds on this link (empty fields inherit the defaults).").small().weak(),
        );
        let placed: Vec<String> =
            st.project.dc.as_ref().map(|d| d.devices.iter().flat_map(|x| x.entities.iter().cloned()).collect()).unwrap_or_default();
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
