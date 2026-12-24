//! Federated-learning dashboard: global metrics per round, per-client loss
//! fan chart, participation heatmap, round durations and bytes per round.
//!
//! Nerlnet's round records carry participants, samples, bytes, durations and
//! update norms; global accuracy / loss and per-client losses appear only
//! when a backend reports them. Without them the dashboard charts what is
//! there (update norm, samples) and takes the global model's accuracy from
//! the server worker's prediction results.

use super::hud::{self, AMBER, CYAN, VIOLET};
use super::widgets::{c, fmt_opt};
use crate::chart_style::series_color;
use crate::config::precision::human_bytes;
use crate::results::fl::{
    by_collaboration, clients, collab_stats, percentile, series, FlRound, XAxis,
};
use crate::results::gossip::{self, GossipMix, MixKind};
use crate::results::model::RunRecord;
use egui::{CornerRadius, RichText, Sense, Ui, Vec2};
use egui_plot::{Bar, BarChart, FilledArea, Legend, Line, Plot, PlotPoints};
use nerl_theme::palette;
use nerl_theme::widgets::card;

/// Full dashboard for `rounds` (all collaborations; one selected at a time).
pub fn dashboard(
    ui: &mut Ui,
    rounds: &[FlRound],
    record: &RunRecord,
    collab: &mut Option<String>,
    axis: &mut XAxis,
) {
    let col = c(ui);
    let groups = by_collaboration(rounds);
    if groups.is_empty() {
        ui.label(RichText::new("No federated rounds were recorded.").color(col.text_faint));
        return;
    }
    let selected = collab
        .clone()
        .filter(|c| groups.contains_key(c))
        .unwrap_or_else(|| groups.keys().next().cloned().unwrap_or_default());
    ui.horizontal(|ui| {
        ui.label(RichText::new("Collaboration").strong());
        for name in groups.keys() {
            if ui.selectable_label(*name == selected, name).clicked() {
                *collab = Some(name.clone());
            }
        }
        ui.separator();
        ui.label("x axis");
        for a in XAxis::ALL {
            ui.selectable_value(axis, a, a.label());
        }
    });
    let rs = &groups[&selected];
    let st = collab_stats(rs);
    let has_global = rs
        .iter()
        .any(|r| r.global_accuracy.is_some() || r.global_loss.is_some());
    let server = rs
        .iter()
        .find(|r| !r.server.is_empty())
        .map(|r| r.server.clone())
        .unwrap_or_default();
    let server_acc = record.worker_prediction_accuracy(&server);
    let norms: Vec<f64> = rs.iter().filter_map(|r| r.update_norm).collect();
    ui.add_space(6.0);
    ui.horizontal_wrapped(|ui| {
        hud::hud_tile(ui, "Rounds", &st.rounds.to_string(), "", VIOLET, &[]);
        match (st.final_accuracy, server_acc) {
            (None, Some(acc)) => hud::hud_tile(
                ui,
                "Global model accuracy",
                &fmt_opt(Some(acc), 3),
                &format!("{server} · prediction"),
                palette::SUCCESS,
                &[],
            ),
            (final_acc, _) => hud::hud_tile(
                ui,
                "Final accuracy",
                &fmt_opt(final_acc, 3),
                "",
                palette::SUCCESS,
                &rs.iter()
                    .filter_map(|r| r.global_accuracy)
                    .collect::<Vec<_>>(),
            ),
        }
        if st.final_loss.is_none() && !norms.is_empty() {
            hud::hud_tile(
                ui,
                "Update norm",
                &fmt_opt(norms.last().copied(), 3),
                "last round",
                AMBER,
                &norms,
            );
        } else {
            hud::hud_tile(
                ui,
                "Final loss",
                &fmt_opt(st.final_loss, 4),
                "",
                AMBER,
                &rs.iter().filter_map(|r| r.global_loss).collect::<Vec<_>>(),
            );
        }
        hud::hud_tile(
            ui,
            "Round time (median / slowest)",
            &format!(
                "{} / {}",
                fmt_opt(st.duration_p50, 2),
                fmt_opt(st.duration_p95, 2)
            ),
            "s",
            CYAN,
            &rs.iter().filter_map(|r| r.duration_s).collect::<Vec<_>>(),
        );
        let (v, u) = human_bytes(st.bytes_up_total + st.bytes_down_total)
            .split_once(' ')
            .map(|(a, b)| (a.to_string(), b.to_string()))
            .unwrap_or_default();
        hud::hud_tile(
            ui,
            "Bytes up + down",
            &v,
            &format!(
                "{u} · {:.0}% up",
                100.0 * st.bytes_up_total / (st.bytes_up_total + st.bytes_down_total).max(1.0)
            ),
            CYAN,
            &rs.iter()
                .map(|r| r.bytes_up.unwrap_or(0.0) + r.bytes_down.unwrap_or(0.0))
                .collect::<Vec<_>>(),
        );
        hud::hud_tile(
            ui,
            "Straggler events",
            &st.straggler_events.to_string(),
            "",
            AMBER,
            &rs.iter()
                .map(|r| r.num_stragglers() as f64)
                .collect::<Vec<_>>(),
        );
    });
    ui.add_space(8.0);
    let dark = ui.visuals().dark_mode;
    let x = *axis;
    if !has_global {
        let acc = server_acc
            .map(|a| format!(" (“{server}”: {a:.3}, see the Prediction tab)"))
            .unwrap_or_default();
        super::widgets::note(
            ui,
            palette::INFO,
            &format!("These rounds carry no global accuracy or loss – the global model's accuracy is the server worker's prediction result{acc}. Charted below: what each round reports."),
        );
        ui.add_space(6.0);
        ui.columns(2, |cols| {
            card(&mut cols[0], None, |ui| {
                super::charts::series_chart(
                    ui,
                    &format!("fl_norm_{selected}"),
                    "Mean update norm per round",
                    x.label(),
                    "‖Δw‖",
                    &[super::charts::Series {
                        name: "mean update norm".into(),
                        points: series(rs, x, |r| r.update_norm),
                    }],
                    &[],
                    220.0,
                    None,
                    true,
                );
            });
            card(
                &mut cols[1],
                Some("Samples and participants per round"),
                |ui| {
                    samples_chart(ui, rs, dark);
                },
            );
        });
    } else {
        ui.columns(2, |cols| {
            card(&mut cols[0], None, |ui| {
                let pts = series(rs, x, |r| r.global_accuracy);
                super::charts::series_chart(
                    ui,
                    &format!("fl_acc_{selected}"),
                    "Global accuracy",
                    x.label(),
                    "accuracy",
                    &[super::charts::Series {
                        name: "global accuracy".into(),
                        points: pts,
                    }],
                    &[],
                    220.0,
                    None,
                    true,
                );
            });
            card(&mut cols[1], None, |ui| {
                let pts = series(rs, x, |r| r.global_loss);
                super::charts::series_chart(
                    ui,
                    &format!("fl_loss_{selected}"),
                    "Global loss",
                    x.label(),
                    "loss",
                    &[super::charts::Series {
                        name: "global loss".into(),
                        points: pts,
                    }],
                    &[],
                    220.0,
                    None,
                    true,
                );
            });
        });
    }
    ui.add_space(8.0);
    if rs.iter().any(|r| !r.client_loss.is_empty()) {
        ui.columns(2, |cols| {
            card(
                &mut cols[0],
                Some("Client loss spread (p10–p90 band, median line)"),
                |ui| fan_chart(ui, rs, x),
            );
            card(&mut cols[1], Some("Participation (client × round)"), |ui| {
                participation(ui, rs)
            });
        });
    } else {
        card(ui, Some("Participation (client × round)"), |ui| {
            participation(ui, rs)
        });
    }
    ui.add_space(8.0);
    ui.columns(2, |cols| {
        card(&mut cols[0], Some("Bytes per round"), |ui| {
            let up: Vec<Bar> = rs
                .iter()
                .map(|r| Bar::new(r.round as f64 - 0.2, r.bytes_up.unwrap_or(0.0)).width(0.38))
                .collect();
            let down: Vec<Bar> = rs
                .iter()
                .map(|r| Bar::new(r.round as f64 + 0.2, r.bytes_down.unwrap_or(0.0)).width(0.38))
                .collect();
            Plot::new("fl_bytes")
                .height(190.0)
                .legend(Legend::default())
                .x_axis_label("Round")
                .y_axis_label("bytes")
                .allow_scroll(false)
                .show(ui, |p| {
                    p.bar_chart(BarChart::new("uplink", up).color(series_color(0, dark)));
                    p.bar_chart(BarChart::new("downlink", down).color(series_color(1, dark)));
                });
        });
        card(&mut cols[1], Some("Cumulative bytes"), |ui| {
            let mut acc = 0.0;
            let pts: Vec<[f64; 2]> = rs
                .iter()
                .map(|r| {
                    acc += r.bytes_up.unwrap_or(0.0) + r.bytes_down.unwrap_or(0.0);
                    [r.round as f64, acc]
                })
                .collect();
            Plot::new("fl_cum")
                .height(190.0)
                .x_axis_label("Round")
                .y_axis_label("bytes")
                .allow_scroll(false)
                .show(ui, |p| {
                    p.line(
                        Line::new("cumulative bytes", PlotPoints::from(pts))
                            .color(series_color(2, dark))
                            .width(2.0),
                    );
                });
        });
    });
    ui.add_space(8.0);
    card(ui, Some("Round duration"), |ui| {
        let bars: Vec<Bar> = rs
            .iter()
            .map(|r| Bar::new(r.round as f64, r.duration_s.unwrap_or(0.0)).width(0.7))
            .collect();
        Plot::new("fl_dur")
            .height(160.0)
            .x_axis_label("Round")
            .y_axis_label("seconds")
            .allow_scroll(false)
            .show(ui, |p| {
                p.bar_chart(BarChart::new("duration", bars).color(series_color(0, dark)));
            });
    });
}

/// Samples aggregated per round (bars) and the number of participants (line, right scale in the hover).
/// Gossip collaborations: neighbours mixed, consensus distance per mix and per
/// final consensus round, and how many peers ended on the leader's model.
pub fn gossip_dashboard(ui: &mut Ui, mixes: &[GossipMix], collab: &mut Option<String>) {
    let groups = gossip::by_collaboration(mixes);
    if groups.is_empty() {
        return;
    }
    let selected = collab
        .clone()
        .filter(|c| groups.contains_key(c))
        .unwrap_or_else(|| groups.keys().next().cloned().unwrap_or_default());
    ui.horizontal(|ui| {
        ui.label(RichText::new("Gossip collaboration").strong());
        for name in groups.keys() {
            if ui.selectable_label(*name == selected, name).clicked() {
                *collab = Some(name.clone());
            }
        }
    });
    let ms = &groups[&selected];
    let st = gossip::gossip_stats(ms);
    let async_series = gossip::mean_distance_series(ms, MixKind::Mix);
    let consensus_series = gossip::mean_distance_series(ms, MixKind::Consensus);
    ui.add_space(6.0);
    ui.horizontal_wrapped(|ui| {
        hud::hud_tile(ui, "Peers", &st.peers.to_string(), "", VIOLET, &[]);
        hud::hud_tile(ui, "Mixes", &st.mixes.to_string(), "all peers", CYAN, &[]);
        hud::hud_tile(
            ui,
            "Neighbours mixed",
            &fmt_opt(st.mean_mixed, 2),
            "mean per mix",
            CYAN,
            &[],
        );
        hud::hud_tile(
            ui,
            "Consensus distance",
            &fmt_opt(st.last_distance, 4),
            "last, mean over peers",
            AMBER,
            &async_series
                .iter()
                .chain(consensus_series.iter())
                .map(|p| p[1])
                .collect::<Vec<_>>(),
        );
        if st.finals > 0 {
            hud::hud_tile(
                ui,
                "Final consensus",
                &format!("{} / {}", st.agreed, st.finals),
                &if st.late > 0 {
                    format!(
                        "peers on the leader's model · {} late ({} batches discarded)",
                        st.late, st.late_batches
                    )
                } else {
                    format!(
                        "peers on the leader's model · {} rounds",
                        st.consensus_rounds.unwrap_or(0)
                    )
                },
                if st.late > 0 { AMBER } else { palette::SUCCESS },
                &[],
            );
        }
    });
    ui.add_space(8.0);
    let chart = |ui: &mut Ui, id: &str, title: &str, x_label: &str, points: Vec<[f64; 2]>| {
        super::charts::series_chart(
            ui,
            &format!("{id}_{selected}"),
            title,
            x_label,
            "‖x − mean of neighbours‖",
            &[super::charts::Series {
                name: "mean consensus distance".into(),
                points,
            }],
            &[],
            220.0,
            None,
            true,
        );
    };
    match (async_series.is_empty(), consensus_series.is_empty()) {
        (false, false) => ui.columns(2, |cols| {
            card(&mut cols[0], None, |ui| {
                chart(
                    ui,
                    "gossip_mix",
                    "Consensus distance while training",
                    "mix",
                    async_series.clone(),
                )
            });
            card(&mut cols[1], None, |ui| {
                chart(
                    ui,
                    "gossip_cons",
                    "Final consensus rounds",
                    "round",
                    consensus_series.clone(),
                )
            });
        }),
        (false, true) => card(ui, None, |ui| {
            chart(
                ui,
                "gossip_mix",
                "Consensus distance while training",
                "mix",
                async_series.clone(),
            )
        }),
        (true, false) => card(ui, None, |ui| {
            chart(
                ui,
                "gossip_cons",
                "Final consensus rounds",
                "round",
                consensus_series.clone(),
            )
        }),
        (true, true) => {}
    }
}

fn samples_chart(ui: &mut Ui, rs: &[FlRound], dark: bool) {
    let bars: Vec<Bar> = rs
        .iter()
        .map(|r| {
            Bar::new(r.round as f64, r.samples.unwrap_or(0.0))
                .width(0.7)
                .name(format!(
                    "round {} · {}",
                    r.round,
                    nerl_theme::text::plural(r.num_participants(), "participant")
                ))
        })
        .collect();
    Plot::new("fl_samples")
        .height(220.0)
        .x_axis_label("Round")
        .y_axis_label("samples")
        .allow_scroll(false)
        .show(ui, |p| {
            p.bar_chart(BarChart::new("samples", bars).color(series_color(0, dark)));
        });
    let counts: Vec<String> = rs
        .iter()
        .map(|r| r.num_participants().to_string())
        .collect();
    ui.label(
        RichText::new(format!("participants per round: {}", counts.join(" · ")))
            .size(11.5)
            .color(c(ui).text_weak),
    );
}

fn fan_chart(ui: &mut Ui, rs: &[FlRound], x: XAxis) {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let with_clients: Vec<&FlRound> = rs.iter().filter(|r| !r.client_loss.is_empty()).collect();
    if with_clients.is_empty() {
        ui.label(RichText::new("No per-client losses reported.").color(col.text_faint));
        return;
    }
    let xs_all = series(rs, x, |r| Some(r.round as f64));
    let x_of = |round: u64| {
        xs_all
            .iter()
            .zip(rs.iter())
            .find(|(_, r)| r.round == round)
            .map(|(p, _)| p[0])
            .unwrap_or(round as f64)
    };
    let mut xs = Vec::new();
    let mut lo = Vec::new();
    let mut hi = Vec::new();
    let mut med = Vec::new();
    for r in &with_clients {
        let v: Vec<f64> = r.client_loss.values().copied().collect();
        let xv = x_of(r.round);
        xs.push(xv);
        lo.push(percentile(&v, 10.0).unwrap_or(0.0));
        hi.push(percentile(&v, 90.0).unwrap_or(0.0));
        med.push([xv, percentile(&v, 50.0).unwrap_or(0.0)]);
    }
    let color = series_color(0, dark);
    Plot::new("fl_fan")
        .height(200.0)
        .legend(Legend::default())
        .x_axis_label(x.label())
        .y_axis_label("client loss")
        .allow_scroll(false)
        .show(ui, |p| {
            p.add(FilledArea::new("p10–p90", &xs, &lo, &hi).fill_color(color.gamma_multiply(0.25)));
            p.line(
                Line::new("median", PlotPoints::from(med))
                    .color(color)
                    .width(2.0),
            );
        });
}

fn participation(ui: &mut Ui, rs: &[FlRound]) {
    let col = c(ui);
    let dark = ui.visuals().dark_mode;
    let names = clients(rs);
    if names.is_empty() {
        ui.label(RichText::new("No participant lists reported.").color(col.text_faint));
        return;
    }
    let label_w = 70.0;
    let cell = ((ui.available_width() - label_w) / rs.len().max(1) as f32).clamp(4.0, 22.0);
    let h = names.len() as f32 * 16.0 + 18.0;
    let (rect, resp) = ui.allocate_exact_size(Vec2::new(ui.available_width(), h), Sense::hover());
    let p = ui.painter_at(rect);
    let mut hovered = None;
    for (ci, name) in names.iter().enumerate() {
        let y = rect.top() + ci as f32 * 16.0;
        p.text(
            egui::pos2(rect.left(), y + 7.0),
            egui::Align2::LEFT_CENTER,
            name,
            egui::FontId::proportional(10.5),
            col.text_weak,
        );
        for (ri, r) in rs.iter().enumerate() {
            let cr = egui::Rect::from_min_size(
                egui::pos2(rect.left() + label_w + ri as f32 * cell, y + 1.0),
                Vec2::new(cell - 1.5, 13.0),
            );
            let (fill, state) = if r.stragglers.contains(name) {
                (AMBER, "straggler")
            } else if r.participants.contains(name) {
                (
                    crate::chart_style::sequential_color(1.0, dark),
                    "participated",
                )
            } else {
                (col.raised, "absent")
            };
            p.rect_filled(cr, CornerRadius::same(2), fill);
            if resp.hover_pos().is_some_and(|hp| cr.contains(hp)) {
                hovered = Some(format!("{name} · round {} · {state}", r.round));
            }
        }
    }
    p.text(
        egui::pos2(rect.left() + label_w, rect.bottom() - 6.0),
        egui::Align2::LEFT_CENTER,
        "■ participated   ■ straggler   □ absent",
        egui::FontId::proportional(10.0),
        col.text_faint,
    );
    if let Some(t) = hovered {
        resp.on_hover_text(t);
    }
    let _ = (CYAN, VIOLET);
}
