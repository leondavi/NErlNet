//! Files NerlWorld writes next to the bridge's `results.json`:
//! the manifest, SVG figures (loss curves, confusion matrices, FL accuracy)
//! and the tidy federated-learning CSV.

use super::fl::{by_collaboration, series, FlRound, XAxis};
use super::model::{Manifest, PhaseResults, RunRecord};
use crate::chart_style::{hex, sequential_rgb, series_rgb};
use crate::config::write_atomic;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};

/// Write (or replace) `manifest.json`.
pub fn write_manifest(dir: &Path, m: &Manifest) -> Result<(), String> {
    let text = serde_json::to_string_pretty(m).map_err(|e| e.to_string())?;
    write_atomic(&dir.join("manifest.json"), &text)
}

/// `results.json` from a run record (a remote run whose results could not be
/// fetched: the record streamed during the run stands in for the bridge's file).
pub fn write_results_json(
    dir: &Path,
    record: &crate::results::model::RunRecord,
) -> Result<(), String> {
    let text = serde_json::to_string_pretty(record).map_err(|e| e.to_string())?;
    write_atomic(&dir.join("results.json"), &text)
}

fn safe(name: &str) -> String {
    name.chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '-' || c == '_' {
                c
            } else {
                '_'
            }
        })
        .collect()
}

/// All derived exports for a finished run. Returns the files written.
pub fn write_derived(
    dir: &Path,
    record: &RunRecord,
    manifest: &Manifest,
) -> Result<Vec<PathBuf>, String> {
    let mut out = Vec::new();
    let figures = dir.join("figures");
    for p in &record.phases {
        let stem = format!("phase{}_{}", p.index + 1, safe(&p.name));
        if p.is_training() && !p.loss.is_empty() {
            let path = figures.join(format!("{stem}_loss.svg"));
            write_atomic(&path, &loss_svg(p))?;
            out.push(path);
        }
        if p.is_prediction() && !p.confusion.is_empty() {
            let path = figures.join(format!("{stem}_confusion.svg"));
            write_atomic(&path, &confusion_svg(p))?;
            out.push(path);
        }
    }
    let rounds: Vec<FlRound> = FlRound::parse_all(
        &record
            .phases
            .iter()
            .flat_map(|p| p.fl_rounds.clone())
            .collect::<Vec<_>>(),
    );
    if !rounds.is_empty() {
        let label = if manifest.variant.is_empty() {
            record.experiment_name.clone()
        } else {
            manifest.variant.clone()
        };
        let path = dir.join("fl_rounds_tidy.csv");
        write_atomic(&path, &fl_tidy_csv(&label, &rounds))?;
        out.push(path);
        for (collab, rs) in by_collaboration(&rounds) {
            let pts = series(&rs, XAxis::Round, |r| r.global_accuracy);
            if pts.is_empty() {
                continue;
            }
            let path = figures.join(format!("fl_{}_accuracy.svg", safe(&collab)));
            write_atomic(
                &path,
                &line_chart_svg(
                    &format!("{collab}: global accuracy"),
                    "Round",
                    "Accuracy",
                    &[(collab.clone(), pts)],
                ),
            )?;
            out.push(path);
        }
    }
    Ok(out)
}

/// Tidy CSV: `run,collaboration,round,client,metric,value`.
pub fn fl_tidy_csv(run: &str, rounds: &[FlRound]) -> String {
    let mut s = String::from("run,collaboration,round,client,metric,value\n");
    for r in rounds {
        for (client, metric, value) in r.tidy() {
            let _ = writeln!(
                s,
                "{},{},{},{},{},{}",
                csv_field(run),
                csv_field(&r.collaboration),
                r.round,
                csv_field(&client),
                csv_field(&metric),
                value
            );
        }
    }
    s
}

/// Quote a CSV field when needed.
pub fn csv_field(s: &str) -> String {
    if s.contains([',', '"', '\n']) {
        format!("\"{}\"", s.replace('"', "\"\""))
    } else {
        s.to_string()
    }
}

fn esc(s: &str) -> String {
    s.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
}

fn nice_ticks(lo: f64, hi: f64, n: usize) -> Vec<f64> {
    if hi.partial_cmp(&lo) != Some(std::cmp::Ordering::Greater) {
        return vec![lo];
    }
    let raw = (hi - lo) / n as f64;
    let mag = 10f64.powf(raw.log10().floor());
    let step = [1.0, 2.0, 2.5, 5.0, 10.0]
        .iter()
        .map(|m| m * mag)
        .find(|s| *s >= raw)
        .unwrap_or(raw);
    let mut t = (lo / step).ceil() * step;
    let mut v = Vec::new();
    while t <= hi + step * 1e-9 {
        v.push(t);
        t += step;
    }
    v
}

fn fmt_tick(v: f64) -> String {
    if v.abs() >= 1e6 {
        format!("{:.1}M", v / 1e6)
    } else if v.abs() >= 1e3 {
        format!("{:.1}k", v / 1e3)
    } else if v.fract() == 0.0 {
        format!("{v:.0}")
    } else {
        format!("{v:.3}").trim_end_matches('0').to_string()
    }
}

/// A light-mode line chart (2px lines, recessive grid, legend for >= 2 series).
pub fn line_chart_svg(
    title: &str,
    x_label: &str,
    y_label: &str,
    data: &[(String, Vec<[f64; 2]>)],
) -> String {
    let (w, h) = (880.0, 480.0);
    let (ml, mr, mt, mb) = (70.0, if data.len() > 1 { 150.0 } else { 30.0 }, 50.0, 56.0);
    let pts: Vec<[f64; 2]> = data.iter().flat_map(|(_, p)| p.iter().copied()).collect();
    let (mut x0, mut x1, mut y0, mut y1) = (f64::MAX, f64::MIN, f64::MAX, f64::MIN);
    for p in &pts {
        x0 = x0.min(p[0]);
        x1 = x1.max(p[0]);
        y0 = y0.min(p[1]);
        y1 = y1.max(p[1]);
    }
    if pts.is_empty() {
        (x0, x1, y0, y1) = (0.0, 1.0, 0.0, 1.0);
    }
    if (x1 - x0).abs() < 1e-12 {
        x1 = x0 + 1.0;
    }
    if (y1 - y0).abs() < 1e-12 {
        y1 = y0 + 1.0;
    }
    y0 = y0.min(0.0);
    let pw = w - ml - mr;
    let ph = h - mt - mb;
    let sx = |x: f64| ml + (x - x0) / (x1 - x0) * pw;
    let sy = |y: f64| mt + ph - (y - y0) / (y1 - y0) * ph;
    let mut s = String::new();
    let _ = write!(
        s,
        r##"<svg xmlns="http://www.w3.org/2000/svg" width="{w}" height="{h}" viewBox="0 0 {w} {h}" font-family="Helvetica, Arial, sans-serif"><rect width="100%" height="100%" fill="#ffffff"/><text x="{ml}" y="30" font-size="17" font-weight="600" fill="#151518">{}</text>"##,
        esc(title)
    );
    for t in nice_ticks(y0, y1, 6) {
        let y = sy(t);
        let _ = write!(
            s,
            r##"<line x1="{ml}" x2="{}" y1="{y:.1}" y2="{y:.1}" stroke="#ececf0"/><text x="{}" y="{:.1}" font-size="11" fill="#555760" text-anchor="end">{}</text>"##,
            ml + pw,
            ml - 8.0,
            y + 4.0,
            fmt_tick(t)
        );
    }
    for t in nice_ticks(x0, x1, 8) {
        let x = sx(t);
        let _ = write!(
            s,
            r##"<text x="{x:.1}" y="{}" font-size="11" fill="#555760" text-anchor="middle">{}</text>"##,
            mt + ph + 18.0,
            fmt_tick(t)
        );
    }
    let _ = write!(
        s,
        r##"<line x1="{ml}" x2="{}" y1="{}" y2="{}" stroke="#95979f"/><text x="{}" y="{}" font-size="12" fill="#555760" text-anchor="middle">{}</text><text transform="translate(18 {}) rotate(-90)" font-size="12" fill="#555760" text-anchor="middle">{}</text>"##,
        ml + pw,
        mt + ph,
        mt + ph,
        ml + pw / 2.0,
        h - 14.0,
        esc(x_label),
        mt + ph / 2.0,
        esc(y_label)
    );
    for (i, (name, p)) in data.iter().enumerate() {
        let color = hex(series_rgb(i, false));
        let path: Vec<String> = p
            .iter()
            .map(|q| format!("{:.1},{:.1}", sx(q[0]), sy(q[1])))
            .collect();
        if !path.is_empty() {
            let _ = write!(
                s,
                r##"<polyline fill="none" stroke="{color}" stroke-width="2" stroke-linejoin="round" points="{}"/>"##,
                path.join(" ")
            );
        }
        if data.len() > 1 {
            let ly = mt + 10.0 + i as f64 * 20.0;
            let lx = ml + pw + 16.0;
            let _ = write!(
                s,
                r##"<line x1="{lx}" x2="{}" y1="{ly}" y2="{ly}" stroke="{color}" stroke-width="3" stroke-linecap="round"/><text x="{}" y="{}" font-size="12" fill="#151518">{}</text>"##,
                lx + 18.0,
                lx + 24.0,
                ly + 4.0,
                esc(name)
            );
        }
    }
    s.push_str("</svg>");
    s
}

/// Loss per batch of every worker of a training phase.
pub fn loss_svg(p: &PhaseResults) -> String {
    let data: Vec<(String, Vec<[f64; 2]>)> = p
        .loss
        .iter()
        .map(|(w, v)| {
            (
                w.clone(),
                v.iter()
                    .enumerate()
                    .filter_map(|(i, y)| y.map(|y| [i as f64, y]))
                    .collect(),
            )
        })
        .collect();
    line_chart_svg(
        &format!("Training loss – {}", p.name),
        "Batch",
        "Loss",
        &data,
    )
}

/// Small-multiple 2×2 confusion matrices (worker rows × class columns).
pub fn confusion_svg(p: &PhaseResults) -> String {
    let mut workers: Vec<&str> = p.confusion.iter().map(|c| c.worker.as_str()).collect();
    workers.dedup();
    workers.sort();
    workers.dedup();
    let mut classes: Vec<&str> = p.confusion.iter().map(|c| c.class.as_str()).collect();
    classes.sort();
    classes.dedup();
    let cell = 46.0;
    let block = cell * 2.0 + 40.0;
    let (ml, mt) = (90.0, 70.0);
    let w = ml + classes.len() as f64 * block + 20.0;
    let h = mt + workers.len() as f64 * block + 20.0;
    let mut s = String::new();
    let _ = write!(
        s,
        r##"<svg xmlns="http://www.w3.org/2000/svg" width="{w}" height="{h}" viewBox="0 0 {w} {h}" font-family="Helvetica, Arial, sans-serif"><rect width="100%" height="100%" fill="#ffffff"/><text x="20" y="30" font-size="17" font-weight="600" fill="#151518">Confusion matrices – {}</text><text x="20" y="50" font-size="11" fill="#555760">rows: true label (0/1) · columns: predicted label (0/1)</text>"##,
        esc(&p.name)
    );
    for (ci, c) in classes.iter().enumerate() {
        let _ = write!(
            s,
            r##"<text x="{:.1}" y="{}" font-size="12" font-weight="600" fill="#151518" text-anchor="middle">{}</text>"##,
            ml + ci as f64 * block + cell,
            mt - 6.0,
            esc(c)
        );
    }
    for (wi, wname) in workers.iter().enumerate() {
        let _ = write!(
            s,
            r##"<text x="{}" y="{:.1}" font-size="12" font-weight="600" fill="#151518" text-anchor="end">{}</text>"##,
            ml - 10.0,
            mt + wi as f64 * block + cell + 4.0,
            esc(wname)
        );
        for (ci, cname) in classes.iter().enumerate() {
            let Some(entry) = p
                .confusion
                .iter()
                .find(|e| e.worker == *wname && e.class == *cname)
            else {
                continue;
            };
            let total: f64 = entry.matrix.iter().flatten().sum::<f64>().max(1.0);
            for (r, row) in entry.matrix.iter().enumerate() {
                for (k, v) in row.iter().enumerate() {
                    let t = v / total;
                    let x = ml + ci as f64 * block + k as f64 * cell;
                    let y = mt + wi as f64 * block + r as f64 * cell;
                    let fill = hex(sequential_rgb(t, false));
                    let ink = if t > 0.55 { "#ffffff" } else { "#151518" };
                    let _ = write!(
                        s,
                        r##"<rect x="{x:.1}" y="{y:.1}" width="{:.1}" height="{:.1}" rx="3" fill="{fill}"/><text x="{:.1}" y="{:.1}" font-size="12" fill="{ink}" text-anchor="middle">{v:.0}</text>"##,
                        cell - 2.0,
                        cell - 2.0,
                        x + cell / 2.0 - 1.0,
                        y + cell / 2.0 + 4.0
                    );
                }
            }
        }
    }
    s.push_str("</svg>");
    s
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::results::model::ConfusionEntry;
    use indexmap::IndexMap;
    use serde_json::json;

    #[test]
    fn svgs_are_well_formed() {
        let mut loss = IndexMap::new();
        loss.insert(
            "w1".to_string(),
            vec![Some(1.0), Some(0.5), None, Some(0.2)],
        );
        loss.insert("w<2>".to_string(), vec![Some(0.9)]);
        let p = PhaseResults {
            name: "train".into(),
            phase_type: "training".into(),
            loss,
            ..Default::default()
        };
        let svg = loss_svg(&p);
        assert!(svg.starts_with("<svg") && svg.ends_with("</svg>"));
        assert!(svg.contains("w&lt;2&gt;"));
        assert_eq!(svg.matches("<polyline").count(), 2);
        let c = PhaseResults {
            name: "predict".into(),
            phase_type: "prediction".into(),
            confusion: vec![ConfusionEntry {
                worker: "w1".into(),
                class: "A".into(),
                matrix: vec![vec![5.0, 1.0], vec![0.0, 4.0]],
            }],
            ..Default::default()
        };
        let svg = confusion_svg(&c);
        assert_eq!(svg.matches("<rect").count(), 5);
    }

    #[test]
    fn derived_exports_and_tidy_csv() {
        let tmp = tempfile::tempdir().unwrap();
        let mut loss = IndexMap::new();
        loss.insert("w1".to_string(), vec![Some(1.0), Some(0.5)]);
        let rec = RunRecord {
            experiment_name: "e".into(),
            phases: vec![PhaseResults {
                index: 0,
                name: "train 1".into(),
                phase_type: "training".into(),
                loss,
                fl_rounds: vec![
                    json!({"collaboration": "fl,1", "round": 1, "global_accuracy": 0.5, "participants": ["c1"]}),
                ],
                ..Default::default()
            }],
            ..Default::default()
        };
        let files = write_derived(
            tmp.path(),
            &rec,
            &Manifest {
                variant: "FP16".into(),
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(files.len(), 3, "{files:?}");
        let csv = std::fs::read_to_string(tmp.path().join("fl_rounds_tidy.csv")).unwrap();
        assert!(csv.starts_with("run,collaboration,round,client,metric,value\n"));
        assert!(csv.contains("FP16,\"fl,1\",1,,global_accuracy,0.5"));
        assert!(csv.contains("FP16,\"fl,1\",1,c1,participated,1"));
        assert!(tmp.path().join("figures/phase1_train_1_loss.svg").is_file());
    }

    #[test]
    fn ticks() {
        assert_eq!(
            nice_ticks(0.0, 1.0, 5),
            vec![0.0, 0.2, 0.4, 0.6000000000000001, 0.8, 1.0]
        );
        assert_eq!(fmt_tick(2500.0), "2.5k");
        assert_eq!(fmt_tick(0.25), "0.25");
    }
}
