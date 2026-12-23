//! OpenNN 26 layer-stack editor (layersSizes / layerTypesList /
//! layers_functions) with per-type parameter forms and live shape inference.

use super::diagram::{self, Block};
use crate::widgets::enum_combo;
use egui::{RichText, Ui};
use nerl_model::layers::{self, Conv, Entry, Pool};
use nerl_model::{defs, Layer, Worker};
use nerl_theme::{icons, palette, widgets as tw};

#[derive(Default)]
pub struct OpennnEditor {
    selected: Option<usize>,
    search: String,
}

fn num(ui: &mut Ui, label: &str, v: &mut u64, help: &str) -> bool {
    ui.label(RichText::new(label).small().weak()).on_hover_text(help);
    ui.add(egui::DragValue::new(v).range(0..=1_000_000).speed(0.25)).on_hover_text(help).changed()
}

/// Edit an optional numeric parameter `c` of an entry.
fn opt_param(ui: &mut Ui, e: &mut Entry, c: char, label: &str, help: &str, default: u64) -> bool {
    let mut on = e.param(c).is_some();
    let mut v = e.one(c).unwrap_or(default);
    let mut changed = ui.checkbox(&mut on, RichText::new(label).small()).on_hover_text(help).changed();
    if on {
        changed |= ui.add(egui::DragValue::new(&mut v).range(0..=1_000_000).speed(0.25)).on_hover_text(help).changed();
    }
    if changed {
        e.set(c, on.then(|| vec![v]));
    }
    changed
}

fn flag(ui: &mut Ui, e: &mut Entry, c: char, label: &str, help: &str) -> bool {
    let mut on = e.flag(c);
    let ch = ui.checkbox(&mut on, RichText::new(label).small()).on_hover_text(help).changed();
    if ch {
        e.set(c, on.then(Vec::new));
    }
    ch
}

fn dims_field(ui: &mut Ui, e: &mut Entry, label: &str, help: &str) -> bool {
    let mut t = e.dims.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x");
    ui.label(RichText::new(label).small().weak()).on_hover_text(help);
    if ui.add(egui::TextEdit::singleline(&mut t).desired_width(90.0)).on_hover_text(help).changed() {
        let v: Vec<u64> = t.split('x').filter_map(|x| x.trim().parse().ok()).collect();
        e.set_dims(v);
        return true;
    }
    false
}

/// Structured editor for one layer size, depending on the layer type.
fn size_editor(ui: &mut Ui, idx: usize, l: &mut Layer, n_layers: usize) {
    let ty = l.layer_type.clone();
    if ty == "2" {
        let mut c = Conv::parse(&l.size).unwrap_or_default();
        let mut ch = false;
        ui.horizontal_wrapped(|ui| {
            ch |= num(ui, "H", &mut c.input[0], "input height");
            ch |= num(ui, "W", &mut c.input[1], "input width");
            ch |= num(ui, "C", &mut c.input[2], "input channels");
            ui.separator();
            ch |= num(ui, "kh", &mut c.kernel[0], "kernel height");
            ch |= num(ui, "kw", &mut c.kernel[1], "kernel width");
            ch |= num(ui, "filters", &mut c.filters, "output channels");
            ui.separator();
            ch |= num(ui, "s", &mut c.stride, "stride");
            ch |= num(ui, "p", &mut c.padding, "zero padding");
            let mut same = c.conv_type == 1;
            if ui
                .checkbox(&mut same, RichText::new("same").small())
                .on_hover_text("t1 Same keeps H×W (÷ stride); t0 Valid shrinks")
                .changed()
            {
                c.conv_type = same as u64;
                ch = true;
            }
            ch |= ui.checkbox(&mut c.batchnorm, RichText::new("batch-norm").small()).changed();
        });
        if ch {
            if c.cin.is_some() {
                c.cin = Some(c.input[2]);
            }
            l.size = c.format();
        }
        return;
    }
    if ty == "4" {
        let mut p = Pool::parse(&l.size).unwrap_or_default();
        let j = |v: &[u64]| v.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x");
        let (mut inp, mut k, mut s, mut pd) = (j(&p.input), j(&p.kernel), j(&p.stride), j(&p.padding));
        let mut ch = false;
        ui.horizontal_wrapped(|ui| {
            for (label, v, help) in
                [("input", &mut inp, "HxWxC"), ("pool", &mut k, "ph x pw"), ("stride", &mut s, "sh[xsw]"), ("pad", &mut pd, "ph[xpw]")]
            {
                ui.label(RichText::new(label).small().weak());
                ch |= ui.add(egui::TextEdit::singleline(v).desired_width(64.0)).on_hover_text(help).changed();
            }
        });
        if ch {
            let parse = |t: &str| t.split('x').filter_map(|x| x.trim().parse().ok()).collect::<Vec<u64>>();
            p.input = parse(&inp);
            p.kernel = parse(&k);
            p.stride = parse(&s);
            p.padding = parse(&pd);
            if !p.kernel.is_empty() && !p.stride.is_empty() {
                l.size = p.format();
            }
        }
        return;
    }
    let Some(mut e) = Entry::parse(&l.size) else {
        ui.add(egui::TextEdit::singleline(&mut l.size).desired_width(160.0).font(egui::TextStyle::Monospace));
        return;
    };
    let mut ch = false;
    ui.horizontal_wrapped(|ui| {
        match ty.as_str() {
            "3" | "5" | "6" | "7" => {
                let mut n = e.dims.first().copied().unwrap_or(16);
                if num(ui, "units", &mut n, "neurons / outputs") {
                    let mut d = e.dims.clone();
                    if d.is_empty() {
                        d.push(n);
                    } else {
                        d[0] = n;
                    }
                    e.set_dims(d);
                    ch = true;
                }
                if ty == "3" {
                    ch |= flag(ui, &mut e, 'b', "batch-norm", "b: batch normalisation");
                    ch |= opt_param(ui, &mut e, 'd', "dropout %", "d<percent>", 10);
                }
                if ty == "6" || ty == "7" {
                    ch |= flag(ui, &mut e, 'q', "return sequences", "q: output TxN instead of N");
                }
            }
            "12" => {
                let mut d = if e.dims.len() == 3 { e.dims.clone() } else { vec![1000, 32, 64] };
                let mut c2 = false;
                c2 |= num(ui, "vocab", &mut d[0], "vocabulary size V");
                c2 |= num(ui, "seq", &mut d[1], "sequence length S");
                c2 |= num(ui, "dim", &mut d[2], "embedding dim D");
                if c2 {
                    e.set_dims(d);
                    ch = true;
                }
                ch |= opt_param(ui, &mut e, 'd', "dropout %", "d<percent>", 10);
            }
            "13" | "17" | "18" => {
                let mut h = e.one('h').unwrap_or(4);
                if num(ui, if ty == "18" { "q heads" } else { "heads" }, &mut h, "h<heads>") {
                    e.set('h', Some(vec![h]));
                    ch = true;
                }
                if ty == "17" {
                    let mut f = e.one('f').unwrap_or(256);
                    if num(ui, "ff", &mut f, "feed-forward size f<ff>") {
                        e.set('f', Some(vec![f]));
                        ch = true;
                    }
                }
                if ty == "18" {
                    let mut g = e.one('g').unwrap_or(2);
                    if num(ui, "kv heads", &mut g, "g<kv heads>") {
                        e.set('g', Some(vec![g]));
                        ch = true;
                    }
                } else {
                    ch |= opt_param(ui, &mut e, 'd', "dropout %", "d<percent>", 10);
                }
            }
            "14" | "16" | "20" => {
                let required = ty != "14";
                let mut on = e.one('r').is_some() || required;
                if !required {
                    ch |= ui.checkbox(&mut on, RichText::new("residual from").small()).changed();
                } else {
                    ui.label(RichText::new("source layer").small().weak());
                }
                if on {
                    let mut k = e.one('r').unwrap_or(0) as usize;
                    egui::ComboBox::from_id_salt(("r", idx)).selected_text(format!("#{} (r{k})", k + 1)).show_ui(ui, |ui| {
                        for j in 0..idx.min(n_layers) {
                            if ui.selectable_label(k == j, format!("#{} (r{j})", j + 1)).clicked() {
                                k = j;
                                ch = true;
                            }
                        }
                    });
                    if ch || e.one('r').is_none() {
                        e.set('r', Some(vec![k as u64]));
                        ch = true;
                    }
                } else if e.one('r').is_some() {
                    e.set('r', None);
                    ch = true;
                }
            }
            "19" => {
                let mut u = e.one('u').unwrap_or(2);
                if num(ui, "factor", &mut u, "u<factor>") {
                    e.set('u', Some(vec![u]));
                    ch = true;
                }
            }
            "10" => {
                ch |= dims_field(ui, &mut e, "shape", "feature shape");
                ch |= opt_param(ui, &mut e, 'l', "min", "l<lower bound>", 0);
                ch |= opt_param(ui, &mut e, 'u', "max", "u<upper bound>", 1);
            }
            _ => {
                ch |= dims_field(ui, &mut e, "shape", "feature shape: N, TxF or HxWxC");
            }
        }
        if idx == 0 && matches!(ty.as_str(), "3" | "5" | "6" | "7" | "13" | "17" | "18") {
            let mut t = e.param('i').map(|v| v.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x")).unwrap_or_default();
            ui.label(RichText::new("input i").small().color(palette::WARNING))
                .on_hover_text("explicit input shape, required for a first Dense/LSTM/attention layer");
            if ui.add(egui::TextEdit::singleline(&mut t).desired_width(70.0).hint_text("e.g. 20x5")).changed() {
                let v: Vec<u64> = t.split('x').filter_map(|x| x.trim().parse().ok()).collect();
                e.set('i', (!v.is_empty()).then_some(v));
                ch = true;
            }
        }
    });
    if ch {
        l.size = e.format();
    }
}

impl OpennnEditor {
    pub fn ui(&mut self, ui: &mut Ui, w: &mut Worker) {
        let mut ls = w.layers();
        let sizes: Vec<String> = ls.iter().map(|l| l.size.clone()).collect();
        let types: Vec<String> = ls.iter().map(|l| l.layer_type.clone()).collect();
        let shapes = layers::infer(&sizes, &types);
        let blocks: Vec<Block> = ls
            .iter()
            .enumerate()
            .map(|(i, l)| Block {
                title: defs::name_of(defs::LAYER_TYPES, &l.layer_type).unwrap_or("?").to_string(),
                shape: shapes.get(i).map(|x| x.output_str()).unwrap_or_default(),
                color: diagram::opennn_color(&l.layer_type),
                warn: shapes.get(i).is_some_and(|x| x.issues.iter().any(|(e, _)| *e)),
                note: shapes.get(i).filter(|x| x.implicit_flatten).map(|_| "flatten".to_string()),
            })
            .collect();
        tw::card(ui, None, |ui| {
            let input = shapes.first().and_then(|s| s.input.clone()).map(|v| layers::shape_str(&v)).unwrap_or_else(|| "?".into());
            if let Some(i) = diagram::show(ui, &input, &blocks, self.selected) {
                self.selected = Some(i);
            }
            let params: u64 = shapes.iter().map(|x| x.params).sum();
            ui.label(
                RichText::new(format!(
                    "{} layers · ≈{} trainable parameters · input {} → output {}",
                    ls.len(),
                    fmt_count(params),
                    input,
                    shapes.last().map(|x| x.output_str()).unwrap_or_else(|| "—".into())
                ))
                .small()
                .weak(),
            );
        });
        ui.add_space(8.0);
        let mut action: Option<(&str, usize)> = None;
        let n = ls.len();
        #[allow(clippy::needless_range_loop)] // rows mutate `ls[i]` and read `shapes[i]`
        for i in 0..n {
            let sel = self.selected == Some(i);
            let c = nerl_theme::colors(nerl_theme::ThemeMode::of_ui(ui));
            let issues = shapes.get(i).map(|x| x.issues.clone()).unwrap_or_default();
            let has_err = issues.iter().any(|(e, _)| *e);
            let col = diagram::opennn_color(&ls[i].layer_type);
            egui::Frame::new()
                .fill(if sel { c.accent_soft } else { c.glass })
                .stroke(egui::Stroke::new(
                    1.0,
                    if has_err {
                        palette::ERROR
                    } else if sel {
                        c.accent_ink
                    } else {
                        c.border
                    },
                ))
                .corner_radius(14)
                .inner_margin(egui::Margin::symmetric(12, 8))
                .show(ui, |ui| {
                    let l = &mut ls[i];
                    ui.horizontal(|ui| {
                        ui.label(RichText::new(format!("{:>2}", i + 1)).monospace().strong().color(col));
                        let before = l.layer_type.clone();
                        enum_combo(ui, ("lt", i), defs::LAYER_TYPES, &mut l.layer_type).on_hover_text(defs::layer_type_help(&l.layer_type));
                        if l.layer_type != before {
                            l.function = defs::default_layer_function(&l.layer_type).to_string();
                            if layers::validate_size(&l.size, &l.layer_type).is_err() {
                                let inc = if i > 0 { shapes.get(i - 1).and_then(|s| s.output.clone()) } else { None };
                                l.size = layers::default_size(&l.layer_type, inc.as_deref());
                            }
                        }
                        if let Some(map) = defs::layer_functions(&l.layer_type) {
                            let r = enum_combo(ui, ("lf", i), map, &mut l.function);
                            if let Some(m) = defs::is_legacy_function(&l.layer_type, &l.function) {
                                r.on_hover_text(m);
                                tw::badge(ui, "legacy", palette::WARNING).on_hover_text(m);
                            }
                        }
                        if let Some(x) = shapes.get(i) {
                            if x.implicit_flatten {
                                tw::badge(ui, "auto-flatten", palette::INFO)
                                    .on_hover_text("A Flatten is inserted before this dense layer (HxWxC input)");
                            }
                            ui.label(RichText::new(format!("{} {}", icons::ARROW_RIGHT, x.output_str())).monospace().small());
                            if x.params > 0 {
                                ui.label(RichText::new(format!("{} params", fmt_count(x.params))).small().weak());
                            }
                        }
                        ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                            if ui.small_button(icons::TRASH).on_hover_text("Remove").clicked() {
                                action = Some(("del", i));
                            }
                            if ui.small_button(icons::COPY).on_hover_text("Duplicate").clicked() {
                                action = Some(("dup", i));
                            }
                            if ui.small_button(icons::ARROW_DOWN).clicked() {
                                action = Some(("down", i));
                            }
                            if ui.small_button(icons::ARROW_UP).clicked() {
                                action = Some(("up", i));
                            }
                        });
                    });
                    size_editor(ui, i, l, n);
                    ui.label(RichText::new(&l.size).monospace().small().color(c.text_faint));
                    for (e, m) in &issues {
                        ui.label(RichText::new(m).small().color(if *e { palette::ERROR } else { palette::WARNING }));
                    }
                });
            ui.add_space(4.0);
        }
        match action {
            Some(("del", i)) => {
                ls.remove(i);
            }
            Some(("dup", i)) => {
                let l = ls[i].clone();
                ls.insert(i + 1, l);
            }
            Some(("up", i)) if i > 0 => ls.swap(i, i - 1),
            Some(("down", i)) if i + 1 < ls.len() => ls.swap(i, i + 1),
            _ => {}
        }
        ui.add_space(6.0);
        tw::caption(ui, "Add layer");
        ui.add(
            egui::TextEdit::singleline(&mut self.search)
                .hint_text(format!("{} filter layer types…", icons::MAGNIFYING_GLASS))
                .desired_width(260.0),
        );
        let q = self.search.to_lowercase();
        ui.horizontal_wrapped(|ui| {
            for (name, code) in defs::LAYER_TYPES.iter().skip(1) {
                if !q.is_empty() && !name.to_lowercase().contains(&q) {
                    continue;
                }
                let col = diagram::opennn_color(code);
                let b = egui::Button::new(RichText::new(format!("{} {name}", icons::PLUS)).color(col))
                    .fill(palette::alpha(col, 22))
                    .stroke(egui::Stroke::new(1.0, palette::alpha(col, 110)))
                    .corner_radius(14);
                if ui.add(b).on_hover_text(defs::layer_type_help(code)).clicked() {
                    // insert before a trailing output layer
                    let at = if !matches!(*code, "5" | "8") && ls.last().is_some_and(|l| l.layer_type == "5" || l.layer_type == "8") {
                        ls.len() - 1
                    } else {
                        ls.len()
                    };
                    let inc = if at > 0 { shapes.get(at - 1).and_then(|s| s.output.clone()) } else { None };
                    ls.insert(
                        at,
                        Layer {
                            size: layers::default_size(code, inc.as_deref()),
                            layer_type: code.to_string(),
                            function: defs::default_layer_function(code).into(),
                        },
                    );
                }
            }
        });
        w.set_layers(&ls);
        ui.add_space(6.0);
        egui::CollapsingHeader::new("Raw lists (as written to JSON)").show(ui, |ui| {
            egui::Grid::new("raw").num_columns(2).show(ui, |ui| {
                for (k, v) in [
                    ("layersSizes", &mut w.layers_sizes),
                    ("layerTypesList", &mut w.layer_types),
                    ("layers_functions", &mut w.layers_functions),
                ] {
                    ui.monospace(k);
                    ui.add(egui::TextEdit::singleline(v).font(egui::TextStyle::Monospace).desired_width(f32::INFINITY));
                    ui.end_row();
                }
            });
            ui.label(RichText::new(defs::docs::LAYER_SIZES).small().weak());
        });
    }
}

pub fn fmt_count(n: u64) -> String {
    if n >= 1_000_000 {
        format!("{:.2}M", n as f64 / 1e6)
    } else if n >= 10_000 {
        format!("{:.1}k", n as f64 / 1e3)
    } else {
        n.to_string()
    }
}
