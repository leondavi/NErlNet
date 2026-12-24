//! Planning helpers for the experiment flow (`exp_*.json`).
//!
//! Pure functions used by the NerlDesigner experiment page (and testable
//! without a UI):
//!
//! * [`scan_csv`] – a quick look at a dataset: data rows, columns, header row
//!   detection (same rule as `csv_has_header_row` of the API server), preview;
//! * [`piece_range`] / [`analyze`] – the CSV rows every source piece streams
//!   (`numOfBatches × batchSize` rows from `startingSample`, header excluded),
//!   overlaps between training and prediction (data leakage), overlaps inside
//!   a phase, ranges past the end of the file and unused rows;
//! * [`delivery`] / [`piece_stats`] / [`worker_loads`] – what the sending
//!   policy of a source means for its target workers, estimated durations
//!   (source frequency) and bytes on the wire (transmission precision);
//! * [`mapping_findings`] – source → worker assignment checks;
//! * [`auto_plan`] – non-overlapping phases sized to whole batches;
//! * small editing operations on the `workers` list of source pieces.
//!
//! Nothing here changes how documents are stored: every edit goes through the
//! existing [`SourcePiece`] / [`Phase`] fields, so JSON keys round-trip.

use crate::collab::Collaboration;
use crate::dc::DistributedConfig;
use crate::defs;
use crate::exp::{Experiment, Phase, SourcePiece};
use crate::validate::Severity;
use std::collections::{HashMap, HashSet};
use std::io::{BufRead, BufReader, Read};
use std::path::Path;

// ---------------------------------------------------------------- CSV scan

/// Result of a quick CSV scan.
#[derive(Clone, Debug, PartialEq, Default)]
pub struct CsvScan {
    /// Data rows (non-empty lines, header row excluded).
    pub data_rows: u64,
    /// Fields of the first row.
    pub columns: usize,
    /// The first row has a non-numeric cell (as the API server decides).
    pub has_header: bool,
    /// Column names of the header row.
    pub header: Vec<String>,
    /// The first data rows, split into cells.
    pub preview: Vec<Vec<String>>,
    /// Non-numeric cells among the inspected data rows.
    pub non_numeric_cells: usize,
    /// Data rows inspected for the numeric check.
    pub inspected_rows: usize,
    /// Data rows whose cell count differs from `columns` (among inspected rows).
    pub ragged_rows: usize,
}

impl CsvScan {
    /// Every inspected cell is numeric (or empty).
    pub fn all_numeric(&self) -> bool {
        self.non_numeric_cells == 0
    }
}

/// True for numbers, numeric strings and empty cells (missing values are data).
pub fn is_numeric_cell(cell: &str) -> bool {
    let t = cell.trim().trim_matches('"').trim();
    if t.is_empty() {
        return true;
    }
    let l = t.to_ascii_lowercase();
    if matches!(l.as_str(), "nan" | "inf" | "-inf" | "+inf" | "infinity" | "-infinity") {
        return true;
    }
    t.parse::<f64>().is_ok()
}

fn split_cells(line: &str) -> Vec<String> {
    line.split(',').map(|c| c.trim().trim_matches('"').trim().to_string()).collect()
}

/// Scan a CSV file: counts rows, detects the header row and keeps a preview.
pub fn scan_csv(path: &Path, preview_rows: usize) -> std::io::Result<CsvScan> {
    scan_csv_reader(std::fs::File::open(path)?, preview_rows)
}

/// [`scan_csv`] over any reader.
pub fn scan_csv_reader(reader: impl Read, preview_rows: usize) -> std::io::Result<CsvScan> {
    const INSPECT: usize = 500;
    let mut r = BufReader::with_capacity(1 << 16, reader);
    let mut scan = CsvScan::default();
    let mut line = String::new();
    let mut first = true;
    loop {
        line.clear();
        if r.read_line(&mut line)? == 0 {
            break;
        }
        let l = line.trim_end_matches(['\n', '\r']);
        if l.trim().is_empty() {
            continue;
        }
        if first {
            first = false;
            let cells = split_cells(l);
            scan.columns = cells.len();
            if cells.iter().any(|c| !is_numeric_cell(c)) {
                scan.has_header = true;
                scan.header = cells;
                continue;
            }
            scan.data_rows += 1;
            scan.inspected_rows += 1;
            if scan.preview.len() < preview_rows {
                scan.preview.push(cells);
            }
            continue;
        }
        scan.data_rows += 1;
        if scan.inspected_rows < INSPECT {
            scan.inspected_rows += 1;
            let cells = split_cells(l);
            scan.non_numeric_cells += cells.iter().filter(|c| !is_numeric_cell(c)).count();
            if cells.len() != scan.columns {
                scan.ragged_rows += 1;
            }
            if scan.preview.len() < preview_rows {
                scan.preview.push(cells);
            }
        }
    }
    Ok(scan)
}

// ---------------------------------------------------------------- row ranges

/// A half-open range of CSV data rows `[start, end)`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
pub struct RowRange {
    pub start: u64,
    pub end: u64,
}

impl RowRange {
    pub fn new(start: u64, end: u64) -> RowRange {
        RowRange { start, end: end.max(start) }
    }

    pub fn len(&self) -> u64 {
        self.end - self.start
    }

    pub fn is_empty(&self) -> bool {
        self.end <= self.start
    }

    /// The shared rows of two ranges, if any.
    pub fn overlap(&self, o: &RowRange) -> Option<RowRange> {
        let s = self.start.max(o.start);
        let e = self.end.min(o.end);
        (e > s).then_some(RowRange { start: s, end: e })
    }

    /// Inclusive last row (for display, `start` when empty).
    pub fn last(&self) -> u64 {
        if self.is_empty() {
            self.start
        } else {
            self.end - 1
        }
    }
}

fn parse_u64(s: &str) -> Option<u64> {
    s.trim().parse::<u64>().ok()
}

/// The experiment batch size, when valid.
pub fn batch_size(e: &Experiment) -> Option<u64> {
    parse_u64(&e.batch_size.text).filter(|b| *b > 0)
}

/// Rows streamed by a source piece: `numOfBatches × batchSize` rows starting at
/// `startingSample` (data rows, the header row is not counted).
pub fn piece_range(sp: &SourcePiece, batch_size: u64) -> Option<RowRange> {
    let start = parse_u64(&sp.starting_sample)?;
    let batches = parse_u64(&sp.num_of_batches)?;
    Some(RowRange::new(start, start.saturating_add(batches.saturating_mul(batch_size))))
}

/// A source piece placed on the dataset.
#[derive(Clone, Debug, PartialEq)]
pub struct Segment {
    pub phase: usize,
    pub piece: usize,
    pub training: bool,
    pub source: String,
    pub range: RowRange,
}

/// What kind of dataset-map problem a [`Finding`] describes.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum FindingKind {
    /// Training and prediction share rows (prediction results are optimistic).
    Leakage,
    /// Two pieces of the same phase stream the same rows.
    PhaseOverlap,
    /// A piece reads past the last data row (the API server rejects it).
    OutOfRange,
}

/// A dataset-map finding.
#[derive(Clone, Debug, PartialEq)]
pub struct Finding {
    pub kind: FindingKind,
    /// The piece the finding is about.
    pub phase: usize,
    pub piece: usize,
    /// The other piece involved (overlaps).
    pub other: Option<(usize, usize)>,
    /// The rows concerned.
    pub range: RowRange,
}

impl Finding {
    pub fn severity(&self) -> Severity {
        match self.kind {
            FindingKind::OutOfRange => Severity::Error,
            FindingKind::Leakage => Severity::Warning,
            FindingKind::PhaseOverlap => Severity::Info,
        }
    }
}

/// Every source piece placed on the dataset, with findings.
#[derive(Clone, Debug, PartialEq, Default)]
pub struct DatasetPlan {
    pub segments: Vec<Segment>,
    pub findings: Vec<Finding>,
    /// Rows of `[0, total)` no piece reads (empty when the total is unknown).
    pub unused: Vec<RowRange>,
    /// Distinct rows read by at least one piece (within the file when known).
    pub used_rows: u64,
    pub total_rows: Option<u64>,
    /// Largest row end of any piece.
    pub extent: u64,
}

/// Merge ranges into a sorted list of disjoint ranges.
pub fn union(mut ranges: Vec<RowRange>) -> Vec<RowRange> {
    ranges.retain(|r| !r.is_empty());
    ranges.sort();
    let mut out: Vec<RowRange> = Vec::new();
    for r in ranges {
        match out.last_mut() {
            Some(l) if r.start <= l.end => l.end = l.end.max(r.end),
            _ => out.push(r),
        }
    }
    out
}

/// Place every piece on the dataset and look for leakage, overlaps, ranges
/// past the end of the file and unused rows.
pub fn analyze(e: &Experiment, total_rows: Option<u64>) -> DatasetPlan {
    let mut plan = DatasetPlan { total_rows, ..Default::default() };
    let Some(bs) = batch_size(e) else { return plan };
    for (pi, p) in e.phases.iter().enumerate() {
        for (si, sp) in p.pieces.iter().enumerate() {
            if let Some(range) = piece_range(sp, bs) {
                plan.extent = plan.extent.max(range.end);
                plan.segments.push(Segment {
                    phase: pi,
                    piece: si,
                    training: p.phase_type == "training",
                    source: sp.source_name.clone(),
                    range,
                });
            }
        }
    }
    let segs = &plan.segments;
    for (i, a) in segs.iter().enumerate() {
        if let Some(t) = total_rows {
            if a.range.end > t {
                plan.findings.push(Finding {
                    kind: FindingKind::OutOfRange,
                    phase: a.phase,
                    piece: a.piece,
                    other: None,
                    range: RowRange::new(a.range.start.max(t), a.range.end),
                });
            }
        }
        for b in segs.iter().skip(i + 1) {
            let Some(ov) = a.range.overlap(&b.range) else { continue };
            if a.phase == b.phase {
                plan.findings.push(Finding {
                    kind: FindingKind::PhaseOverlap,
                    phase: a.phase,
                    piece: a.piece,
                    other: Some((b.phase, b.piece)),
                    range: ov,
                });
            } else if a.training != b.training {
                // report it on the prediction piece
                let (pred, train) = if a.training { (b, a) } else { (a, b) };
                plan.findings.push(Finding {
                    kind: FindingKind::Leakage,
                    phase: pred.phase,
                    piece: pred.piece,
                    other: Some((train.phase, train.piece)),
                    range: ov,
                });
            }
        }
    }
    let mut used = union(plan.segments.iter().map(|s| s.range).collect());
    if let Some(t) = total_rows {
        used = used.into_iter().filter_map(|r| r.overlap(&RowRange::new(0, t))).collect();
        let mut cursor = 0;
        for r in &used {
            if r.start > cursor {
                plan.unused.push(RowRange::new(cursor, r.start));
            }
            cursor = r.end;
        }
        if cursor < t {
            plan.unused.push(RowRange::new(cursor, t));
        }
    }
    plan.used_rows = used.iter().map(RowRange::len).sum();
    plan
}

// ---------------------------------------------------------------- delivery

/// How a source spreads its batches over its target workers (`policy` of the DC).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Policy {
    /// `casting` (0): every target worker receives every batch.
    Broadcast,
    /// `roundRobin` (1): batch *k* goes to target *k mod n*.
    RoundRobin,
    /// `random` (2): every batch goes to one random target.
    Random,
}

impl Policy {
    pub fn from_code(code: &str) -> Policy {
        match code.trim() {
            "1" | "roundRobin" => Policy::RoundRobin,
            "2" | "random" => Policy::Random,
            _ => Policy::Broadcast,
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Policy::Broadcast => "Broadcast",
            Policy::RoundRobin => "Round robin",
            Policy::Random => "Random",
        }
    }

    pub fn explain(self) -> &'static str {
        match self {
            Policy::Broadcast => "Broadcast: every target worker receives every batch",
            Policy::RoundRobin => "Round robin: the batches are dealt to the targets in turn",
            Policy::Random => "Random: each batch goes to one randomly chosen target",
        }
    }
}

/// What a source piece sends, for a given policy.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Delivery {
    pub policy: Policy,
    /// `numOfBatches` of the piece.
    pub batches: u64,
    /// Passes over the piece (source `epochs` in training, always 1 in prediction).
    pub epochs: u64,
    pub targets: usize,
    /// Batch messages put on the wire.
    pub sends: u64,
    /// Batches each target receives (average for round robin / random).
    pub per_worker: f64,
}

pub fn delivery(policy: Policy, batches: u64, targets: usize, epochs: u64) -> Delivery {
    let n = targets as u64;
    let (sends, per_worker) = match policy {
        Policy::Broadcast => (batches * epochs * n, (batches * epochs) as f64),
        _ => (batches * epochs, if n == 0 { 0.0 } else { (batches * epochs) as f64 / n as f64 }),
    };
    Delivery { policy, batches, epochs, targets, sends: if n == 0 { 0 } else { sends }, per_worker }
}

/// Seconds to send `sends` batches at `frequency` batches per second.
pub fn duration_secs(sends: u64, frequency: f64) -> Option<f64> {
    (frequency > 0.0).then_some(sends as f64 / frequency)
}

/// Bytes of one batch: `batch × values × bytes(type)`.
pub fn bytes_per_batch(batch_size: u64, values_per_sample: u64, nerltensor_type: &str) -> Option<u64> {
    defs::nerltensor_bytes(nerltensor_type).map(|b| batch_size * values_per_sample * b as u64)
}

/// Sending parameters of a source of the DC (with Nerlnet defaults).
#[derive(Clone, Debug, PartialEq)]
pub struct SourceInfo {
    pub policy: Policy,
    pub frequency: f64,
    pub epochs: u64,
    /// `type` code: 0 csv, 1 camDummy, 2 sensor.
    pub source_type: String,
    pub known: bool,
}

pub fn source_info(dc: Option<&DistributedConfig>, name: &str) -> SourceInfo {
    let global = dc.and_then(|d| d.settings.frequency.trim().parse::<f64>().ok()).unwrap_or(0.0);
    match dc.and_then(|d| d.sources.iter().find(|s| s.name == name)) {
        Some(s) => SourceInfo {
            policy: Policy::from_code(&s.policy),
            frequency: s.frequency.trim().parse::<f64>().ok().filter(|f| *f > 0.0).unwrap_or(global),
            epochs: parse_u64(&s.epochs).unwrap_or(1),
            source_type: s.source_type.clone(),
            known: true,
        },
        None => SourceInfo { policy: Policy::Broadcast, frequency: global, epochs: 1, source_type: "0".into(), known: false },
    }
}

/// Statistics of one source piece.
#[derive(Clone, Debug, PartialEq)]
pub struct PieceStats {
    pub phase: usize,
    pub piece: usize,
    pub source: String,
    pub training: bool,
    pub range: Option<RowRange>,
    pub delivery: Delivery,
    pub frequency: f64,
    /// Estimated seconds to stream the piece.
    pub duration: Option<f64>,
    /// Bytes on the wire (all sends).
    pub bytes: Option<u64>,
}

/// Values per streamed sample: features + labels in training, features only
/// in prediction (labels stay with the API server).
pub fn values_per_sample(e: &Experiment, training: bool) -> u64 {
    let f = parse_u64(&e.num_of_features).unwrap_or(0);
    let l = parse_u64(&e.num_of_labels).unwrap_or(0);
    if training {
        f + l
    } else {
        f
    }
}

/// Image values each tile member of a tiled fusion collaboration receives
/// (C x TH x TW): the source sends members their tile, not the whole image.
pub fn tile_values(dc: Option<&DistributedConfig>) -> HashMap<String, u64> {
    let mut out = HashMap::new();
    for c in dc.map(|d| d.collaborations.as_slice()).unwrap_or_default() {
        if let Some(Ok(spec)) = c.tiles_spec().filter(|_| c.paradigm == "fusion") {
            for m in spec.assignment.keys() {
                out.insert(m.clone(), spec.tile_size());
            }
        }
    }
    out
}

/// Bytes of all the sends of a piece: tile members receive their tile (plus
/// the labels in training), other targets the whole row.
fn piece_bytes(
    e: &Experiment,
    training: bool,
    targets: &[String],
    tiles: &HashMap<String, u64>,
    bs: u64,
    ty: &str,
    sends: u64,
) -> Option<u64> {
    let full = values_per_sample(e, training);
    let labels = if training { parse_u64(&e.num_of_labels).unwrap_or(0) } else { 0 };
    let per_target: Vec<u64> = targets.iter().map(|w| tiles.get(w).map(|t| t + labels).unwrap_or(full)).collect();
    if per_target.is_empty() || per_target.iter().all(|&v| v == full) {
        return bytes_per_batch(bs, full, ty).map(|b| b * sends);
    }
    let avg = per_target.iter().sum::<u64>() as f64 / per_target.len() as f64;
    defs::nerltensor_bytes(ty).map(|b| (bs as f64 * avg * b as f64 * sends as f64).round() as u64)
}

pub fn piece_stats(e: &Experiment, dc: Option<&DistributedConfig>) -> Vec<PieceStats> {
    let bs = batch_size(e).unwrap_or(0);
    let tiles = tile_values(dc);
    let mut out = Vec::new();
    for (pi, p) in e.phases.iter().enumerate() {
        let training = p.phase_type == "training";
        for (si, sp) in p.pieces.iter().enumerate() {
            let info = source_info(dc, &sp.source_name);
            let batches = parse_u64(&sp.num_of_batches).unwrap_or(0);
            let epochs = if training { info.epochs } else { 1 };
            let d = delivery(info.policy, batches, sp.worker_list().len(), epochs);
            let ty = sp.nerltensor_type.as_deref().unwrap_or("float");
            out.push(PieceStats {
                phase: pi,
                piece: si,
                source: sp.source_name.clone(),
                training,
                range: (bs > 0).then(|| piece_range(sp, bs)).flatten(),
                delivery: d,
                frequency: info.frequency,
                duration: duration_secs(d.sends, info.frequency),
                bytes: piece_bytes(e, training, &sp.worker_list(), &tiles, bs, ty, d.sends),
            });
        }
    }
    out
}

/// Estimated duration of a phase: sources stream in parallel, pieces of the
/// same source one after the other.
pub fn phase_duration(stats: &[PieceStats], phase: usize) -> Option<f64> {
    let mut per_source: HashMap<&str, f64> = HashMap::new();
    for s in stats.iter().filter(|s| s.phase == phase) {
        *per_source.entry(s.source.as_str()).or_default() += s.duration?;
    }
    Some(per_source.values().cloned().fold(0.0, f64::max))
}

/// Batches a worker receives, per phase.
#[derive(Clone, Debug, PartialEq)]
pub struct WorkerLoad {
    pub worker: String,
    pub client: Option<String>,
    /// Batches received in each phase (index = phase).
    pub per_phase: Vec<f64>,
}

/// Load of every DC worker (and of unknown workers named in the flow).
pub fn worker_loads(e: &Experiment, dc: Option<&DistributedConfig>) -> Vec<WorkerLoad> {
    let mut names: Vec<String> = dc.map(|d| d.workers.iter().map(|w| w.name.clone()).collect()).unwrap_or_default();
    for p in &e.phases {
        for sp in &p.pieces {
            for w in sp.worker_list() {
                if !names.contains(&w) {
                    names.push(w);
                }
            }
        }
    }
    let stats = piece_stats(e, dc);
    names
        .into_iter()
        .map(|w| {
            let mut per_phase = vec![0.0; e.phases.len()];
            for s in &stats {
                if e.phases[s.phase].pieces[s.piece].worker_list().contains(&w) {
                    per_phase[s.phase] += s.delivery.per_worker;
                }
            }
            let client = dc.and_then(|d| d.owner_client(&w).map(|c| d.clients[c].name.clone()));
            WorkerLoad { worker: w, client, per_phase }
        })
        .collect()
}

// ---------------------------------------------------------------- mapping checks

/// A source → worker mapping finding (shown on the mapping canvas).
#[derive(Clone, Debug, PartialEq)]
pub struct MappingFinding {
    pub severity: Severity,
    pub phase: usize,
    pub piece: Option<usize>,
    pub worker: Option<String>,
    pub message: String,
}

fn collab_trainers(c: &Collaboration) -> HashSet<String> {
    c.trainers().into_iter().collect()
}

/// A collaboration member that does not train (FL server, aggregator,
/// fuser): it receives models, not data.
pub fn is_coordinator(dc: &DistributedConfig, worker: &str) -> bool {
    dc.collaborations.iter().any(|c| c.members().iter().any(|m| m == worker) && !c.trainers().iter().any(|t| t == worker))
}

/// Check the source → worker assignment of every phase.
pub fn mapping_findings(e: &Experiment, dc: Option<&DistributedConfig>) -> Vec<MappingFinding> {
    let mut out = Vec::new();
    let mut trained: HashSet<String> = HashSet::new();
    for (pi, p) in e.phases.iter().enumerate() {
        let training = p.phase_type == "training";
        let mut add = |severity, piece, worker: Option<&str>, message: String| {
            out.push(MappingFinding { severity, phase: pi, piece, worker: worker.map(str::to_string), message })
        };
        let mut sources_of: HashMap<String, Vec<String>> = HashMap::new();
        for (si, sp) in p.pieces.iter().enumerate() {
            let ws = sp.worker_list();
            if ws.is_empty() {
                add(Severity::Error, Some(si), None, format!("{} has no target workers", sp.source_name));
            }
            for w in &ws {
                sources_of.entry(w.clone()).or_default().push(sp.source_name.clone());
                if let Some(d) = dc {
                    match d.workers.iter().find(|x| &x.name == w) {
                        None => add(Severity::Error, Some(si), Some(w), format!("{w} is not a worker of the cluster")),
                        Some(dw) if training && dw.model.is_onnx() && !dw.model.onnx_trainable() => add(
                            Severity::Warning,
                            Some(si),
                            Some(w),
                            format!("{w} is an inference-only ONNX worker: it skips this training phase"),
                        ),
                        _ => {}
                    }
                }
                if !training && !trained.contains(w) && e.phases[..pi].iter().any(|q| q.phase_type == "training") {
                    add(Severity::Info, Some(si), Some(w), format!("{w} predicts without being trained earlier in this flow"));
                }
            }
            let info = source_info(dc, &sp.source_name);
            if info.source_type == defs::SOURCE_TYPE_SENSOR {
                add(
                    Severity::Info,
                    Some(si),
                    None,
                    format!("{} is a sensor source: it streams live readings, not CSV rows", sp.source_name),
                );
            }
            if training && info.policy == Policy::Broadcast {
                for c in dc.map(|d| d.collaborations.as_slice()).unwrap_or_default() {
                    let tr = collab_trainers(c);
                    let fed: Vec<&String> = ws.iter().filter(|w| tr.contains(*w)).collect();
                    if fed.len() >= 2 {
                        add(
                            Severity::Warning,
                            Some(si),
                            None,
                            format!(
                                "{} broadcasts identical data to {} members of {} ({}) — use round robin or one source per client",
                                sp.source_name,
                                fed.len(),
                                c.name,
                                fed.iter().map(|s| s.as_str()).collect::<Vec<_>>().join(", ")
                            ),
                        );
                    }
                }
            }
        }
        let mut many: Vec<(&String, &Vec<String>)> = sources_of.iter().filter(|(_, v)| v.len() > 1).collect();
        many.sort();
        for (w, srcs) in many {
            add(Severity::Info, None, Some(w), format!("{w} receives data from {} pieces ({})", srcs.len(), srcs.join(", ")));
        }
        if training && !p.pieces.is_empty() {
            for w in dc.map(|d| d.workers.as_slice()).unwrap_or_default() {
                if !sources_of.contains_key(&w.name) && !dc.is_some_and(|d| is_coordinator(d, &w.name)) {
                    add(Severity::Warning, None, Some(&w.name), format!("{} gets no training data in {}", w.name, p.name));
                }
            }
        }
        if training {
            trained.extend(sources_of.into_keys());
        }
    }
    out
}

// ---------------------------------------------------------------- editing

/// Rebuild a `workers` string from a set of names, ordered like `order`
/// (names not in `order` keep their relative order at the end).
pub fn ordered_workers(selected: &[String], order: &[String]) -> String {
    let mut known: Vec<&String> = order.iter().filter(|w| selected.contains(w)).collect();
    let mut seen: HashSet<&String> = known.iter().copied().collect();
    for w in selected {
        if seen.insert(w) {
            known.push(w);
        }
    }
    known.iter().map(|s| s.as_str()).collect::<Vec<_>>().join(",")
}

/// Connect or disconnect one worker of a piece (no-op when unchanged).
pub fn set_target(sp: &mut SourcePiece, worker: &str, on: bool, order: &[String]) -> bool {
    let mut list = sp.worker_list();
    let has = list.iter().any(|w| w == worker);
    if has == on {
        return false;
    }
    if on {
        list.push(worker.to_string());
    } else {
        list.retain(|w| w != worker);
    }
    sp.workers = ordered_workers(&list, order);
    true
}

/// Set several workers of a piece at once.
pub fn set_targets(sp: &mut SourcePiece, workers: &[String], on: bool, order: &[String]) -> bool {
    let mut changed = false;
    for w in workers {
        changed |= set_target(sp, w, on, order);
    }
    changed
}

/// Every piece of the phase targets every worker.
pub fn connect_all(p: &mut Phase, all: &[String]) {
    for sp in &mut p.pieces {
        let v = ordered_workers(all, all);
        if sp.workers != v {
            sp.workers = v;
        }
    }
}

/// Pair pieces with clients round-robin: client *k* goes to piece *k mod n*.
pub fn one_source_per_client(p: &mut Phase, clients: &[(String, Vec<String>)], order: &[String]) {
    let n = p.pieces.len();
    if n == 0 {
        return;
    }
    let mut lists: Vec<Vec<String>> = vec![Vec::new(); n];
    for (k, (_, ws)) in clients.iter().enumerate() {
        lists[k % n].extend(ws.iter().cloned());
    }
    for (sp, l) in p.pieces.iter_mut().zip(lists) {
        sp.workers = ordered_workers(&l, order);
    }
}

/// Copy the targets of `from` into `to`: pieces are matched by source name,
/// then by position.
pub fn mirror_targets(from: &Phase, to: &mut Phase) {
    for (i, sp) in to.pieces.iter_mut().enumerate() {
        let src = from.pieces.iter().find(|f| f.source_name == sp.source_name).or_else(|| from.pieces.get(i));
        if let Some(f) = src {
            sp.workers = f.workers.clone();
        }
    }
}

/// Remove every target of the phase.
pub fn clear_targets(p: &mut Phase) {
    for sp in &mut p.pieces {
        sp.workers.clear();
    }
}

/// A phase name not used yet (`base`, `base_2`, …).
pub fn unique_phase_name(e: &Experiment, base: &str) -> String {
    if !e.phases.iter().any(|p| p.name == base) {
        return base.to_string();
    }
    (2..).map(|i| format!("{base}_{i}")).find(|n| !e.phases.iter().any(|p| &p.name == n)).expect("free name")
}

/// First row after every piece of the flow (where a new piece can start).
pub fn next_free_row(e: &Experiment) -> u64 {
    let bs = batch_size(e).unwrap_or(1);
    e.phases.iter().flat_map(|p| &p.pieces).filter_map(|sp| piece_range(sp, bs)).map(|r| r.end).max().unwrap_or(0)
}

// ---------------------------------------------------------------- auto-plan

/// One source of an auto-planned phase and its target workers.
#[derive(Clone, Debug, PartialEq, Default)]
pub struct PlanSource {
    pub source: String,
    pub workers: Vec<String>,
}

/// Input of [`auto_plan`].
#[derive(Clone, Debug, PartialEq)]
pub struct AutoPlanSpec {
    /// Data rows of the CSV (header row excluded).
    pub total_rows: u64,
    /// Rows to leave out at the start of the file.
    pub skip_rows: u64,
    pub batch_size: u64,
    /// Share of the batches used for training (0–100).
    pub train_percent: u32,
    pub training: Vec<PlanSource>,
    pub prediction: Vec<PlanSource>,
    pub nerltensor_type: String,
    pub training_name: String,
    pub prediction_name: String,
}

/// Batches of each phase: (training, prediction).
pub fn auto_plan_batches(spec: &AutoPlanSpec) -> (u64, u64) {
    if spec.batch_size == 0 {
        return (0, 0);
    }
    let avail = spec.total_rows.saturating_sub(spec.skip_rows) / spec.batch_size;
    let pct = spec.train_percent.min(100) as u64;
    let (has_t, has_p) = (!spec.training.is_empty(), !spec.prediction.is_empty());
    match (has_t, has_p) {
        (false, false) => (0, 0),
        (true, false) => (avail * pct / 100, 0),
        (false, true) => (0, avail * (100 - pct) / 100),
        (true, true) => {
            let mut t = avail * pct / 100;
            if t == 0 && pct > 0 && avail > 1 {
                t = 1;
            }
            if t == avail && pct < 100 && avail > 1 {
                t = avail - 1;
            }
            (t, avail - t)
        }
    }
}

fn plan_pieces(sources: &[PlanSource], batches: u64, start: &mut u64, bs: u64, ty: &str) -> Vec<SourcePiece> {
    let n = sources.len() as u64;
    if n == 0 {
        return Vec::new();
    }
    let (base, rem) = (batches / n, batches % n);
    let mut out = Vec::new();
    for (i, s) in sources.iter().enumerate() {
        let b = base + u64::from((i as u64) < rem);
        if b == 0 {
            continue;
        }
        out.push(SourcePiece {
            source_name: s.source.clone(),
            starting_sample: start.to_string(),
            num_of_batches: b.to_string(),
            workers: s.workers.join(","),
            nerltensor_type: Some(ty.to_string()),
            ..Default::default()
        });
        *start += b * bs;
    }
    out
}

/// Training then prediction phases over consecutive, non-overlapping row
/// ranges made of whole batches, all within `[skip_rows, total_rows)`.
pub fn auto_plan(spec: &AutoPlanSpec) -> Vec<Phase> {
    let (tb, pb) = auto_plan_batches(spec);
    let mut start = spec.skip_rows;
    let mut out = Vec::new();
    if !spec.training.is_empty() {
        out.push(Phase {
            name: spec.training_name.clone(),
            phase_type: "training".into(),
            pieces: plan_pieces(&spec.training, tb, &mut start, spec.batch_size, &spec.nerltensor_type),
            ..Default::default()
        });
    }
    if !spec.prediction.is_empty() {
        out.push(Phase {
            name: spec.prediction_name.clone(),
            phase_type: "prediction".into(),
            pieces: plan_pieces(&spec.prediction, pb, &mut start, spec.batch_size, &spec.nerltensor_type),
            ..Default::default()
        });
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exp::Scalar;

    fn piece(src: &str, start: u64, batches: u64, workers: &str) -> SourcePiece {
        SourcePiece {
            source_name: src.into(),
            starting_sample: start.to_string(),
            num_of_batches: batches.to_string(),
            workers: workers.into(),
            nerltensor_type: Some("float".into()),
            ..Default::default()
        }
    }

    fn exp(phases: Vec<(&str, Vec<SourcePiece>)>) -> Experiment {
        let mut e = Experiment::new_default();
        e.batch_size = Scalar::number("50");
        e.phases = phases
            .into_iter()
            .enumerate()
            .map(|(i, (t, pieces))| Phase { name: format!("p{i}"), phase_type: t.into(), pieces, ..Default::default() })
            .collect();
        e
    }

    /// A source sends tile members their tile: the planned bytes shrink by the tile / image ratio.
    #[test]
    fn tile_members_receive_tiles() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../examples/tiles_fusion_synthetic");
        let (p, _) = crate::Project::open_dir(&root).unwrap();
        let (dc, e) = (p.dc.unwrap(), p.exp.unwrap());
        let tiles = tile_values(Some(&dc));
        assert_eq!(tiles.len(), 4);
        assert!(tiles.values().all(|&v| v == 64), "{tiles:?}");
        let with = piece_stats(&e, Some(&dc));
        let mut plain = dc.clone();
        for c in plain.collaborations.iter_mut() {
            c.sections.shift_remove("tiles");
        }
        let without = piece_stats(&e, Some(&plain));
        let sum = |v: &[PieceStats]| v.iter().filter_map(|s| s.bytes).sum::<u64>();
        assert!(sum(&with) < sum(&without), "{} vs {}", sum(&with), sum(&without));
    }

    #[test]
    fn row_range_of_a_piece() {
        let r = piece_range(&piece("s1", 100, 20, "w1"), 50).unwrap();
        assert_eq!(r, RowRange { start: 100, end: 1100 });
        assert_eq!(r.len(), 1000);
        assert_eq!(r.last(), 1099);
        assert!(piece_range(&SourcePiece { starting_sample: "x".into(), ..piece("s1", 0, 1, "") }, 50).is_none());
        assert_eq!(RowRange::new(0, 10).overlap(&RowRange::new(10, 20)), None);
        assert_eq!(RowRange::new(0, 11).overlap(&RowRange::new(10, 20)), Some(RowRange::new(10, 11)));
    }

    #[test]
    fn leakage_and_phase_overlap() {
        let e = exp(vec![
            ("training", vec![piece("s1", 0, 200, "w1"), piece("s2", 9_000, 40, "w2")]),
            ("prediction", vec![piece("s1", 9_500, 20, "w1")]),
        ]);
        let plan = analyze(&e, Some(20_000));
        let leak: Vec<_> = plan.findings.iter().filter(|f| f.kind == FindingKind::Leakage).collect();
        assert_eq!(leak.len(), 2, "{:?}", plan.findings);
        assert!(leak.iter().all(|f| f.phase == 1 && f.piece == 0));
        assert!(leak.iter().any(|f| f.range == RowRange::new(9_500, 10_000) && f.other == Some((0, 0))));
        let ov: Vec<_> = plan.findings.iter().filter(|f| f.kind == FindingKind::PhaseOverlap).collect();
        assert_eq!(ov.len(), 1);
        assert_eq!(ov[0].range, RowRange::new(9_000, 10_000));
        assert_eq!(ov[0].other, Some((0, 1)));
        assert!(plan.findings.iter().all(|f| f.kind != FindingKind::OutOfRange));
    }

    #[test]
    fn out_of_range_and_unused() {
        let e = exp(vec![("training", vec![piece("s1", 0, 100, "w1")]), ("prediction", vec![piece("s1", 8_000, 60, "w1")])]);
        let plan = analyze(&e, Some(10_000));
        let oor: Vec<_> = plan.findings.iter().filter(|f| f.kind == FindingKind::OutOfRange).collect();
        assert_eq!(oor.len(), 1);
        assert_eq!((oor[0].phase, oor[0].piece), (1, 0));
        assert_eq!(oor[0].range, RowRange::new(10_000, 11_000));
        assert_eq!(plan.unused, vec![RowRange::new(5_000, 8_000)]);
        assert_eq!(plan.used_rows, 5_000 + 2_000);
        assert_eq!(plan.extent, 11_000);
        // unknown size: no out-of-range, no unused
        let plan = analyze(&e, None);
        assert!(plan.unused.is_empty() && plan.findings.is_empty());
    }

    #[test]
    fn delivery_by_policy() {
        let b = delivery(Policy::Broadcast, 200, 4, 1);
        assert_eq!((b.sends, b.per_worker), (800, 200.0));
        let r = delivery(Policy::RoundRobin, 200, 4, 2);
        assert_eq!((r.sends, r.per_worker), (400, 100.0));
        assert_eq!(delivery(Policy::Random, 10, 0, 1).sends, 0);
        assert_eq!(duration_secs(600, 60.0), Some(10.0));
        assert_eq!(bytes_per_batch(50, 8, "float16"), Some(800));
        assert_eq!(Policy::from_code("1"), Policy::RoundRobin);
    }

    #[test]
    fn stats_and_loads() {
        let mut dc = DistributedConfig::new_default();
        dc.sources[0].frequency = "50".into();
        dc.sources[0].epochs = "2".into();
        let e = exp(vec![
            ("training", vec![piece("source_1", 0, 100, "worker_1")]),
            ("prediction", vec![piece("source_1", 5_000, 10, "worker_1")]),
        ]);
        let st = piece_stats(&e, Some(&dc));
        assert_eq!(st[0].delivery.sends, 200); // 2 epochs in training
        assert_eq!(st[0].duration, Some(4.0));
        assert_eq!(st[1].delivery.sends, 10); // a single epoch in prediction
                                              // training sends features + labels (5 + 3), prediction features only
        assert_eq!(st[0].bytes, Some(200 * 50 * 8 * 4));
        assert_eq!(st[1].bytes, Some(10 * 50 * 5 * 4));
        assert_eq!(phase_duration(&st, 0), Some(4.0));
        let loads = worker_loads(&e, Some(&dc));
        assert_eq!(loads[0].worker, "worker_1");
        assert_eq!(loads[0].client.as_deref(), Some("client_1"));
        assert_eq!(loads[0].per_phase, vec![200.0, 10.0]);
    }

    #[test]
    fn mapping_checks() {
        let mut dc = DistributedConfig::new_default();
        dc.workers.push(crate::dc::DcWorker { name: "w2".into(), model: crate::Worker::new_torch_default(), ..Default::default() });
        dc.clients[0].workers.push("w2".into());
        let mut c = Collaboration::new("fl", "federated");
        c.roles.clients = Some(vec!["worker_1".into(), "w2".into()]);
        dc.collaborations.push(c);
        let e = exp(vec![
            ("training", vec![piece("source_1", 0, 10, "worker_1,w2"), piece("source_1", 500, 10, "worker_1")]),
            ("training", vec![piece("source_1", 0, 10, "")]),
        ]);
        let f = mapping_findings(&e, Some(&dc));
        assert!(f.iter().any(|x| x.phase == 0 && x.severity == Severity::Warning && x.message.contains("identical data")), "{f:?}");
        assert!(f.iter().any(|x| x.phase == 0 && x.severity == Severity::Info && x.worker.as_deref() == Some("worker_1")));
        assert!(f.iter().any(|x| x.phase == 1 && x.piece == Some(0) && x.severity == Severity::Error));
        assert!(f.iter().any(|x| x.phase == 1 && x.message.contains("gets no training data")));
        // an FL server receives models, not data: no warning
        let mut c2 = Collaboration::new("fl2", "federated");
        c2.roles.server = Some(vec!["w2".into()]);
        c2.roles.clients = Some(vec!["worker_1".into()]);
        dc.collaborations = vec![c2];
        assert!(is_coordinator(&dc, "w2") && !is_coordinator(&dc, "worker_1"));
        let e = exp(vec![("training", vec![piece("source_1", 0, 10, "worker_1")])]);
        assert!(!mapping_findings(&e, Some(&dc)).iter().any(|x| x.message.contains("gets no training data")), "server not warned");
    }

    #[test]
    fn editing_operations_keep_order() {
        let order: Vec<String> = ["w1", "w2", "w3", "w4"].iter().map(|s| s.to_string()).collect();
        let mut sp = piece("s1", 0, 1, "w3");
        assert!(set_target(&mut sp, "w1", true, &order));
        assert_eq!(sp.workers, "w1,w3");
        assert!(!set_target(&mut sp, "w1", true, &order));
        assert!(set_target(&mut sp, "w3", false, &order));
        assert_eq!(sp.workers, "w1");
        let mut p = Phase { pieces: vec![piece("s1", 0, 1, ""), piece("s2", 0, 1, "")], ..Default::default() };
        let clients = vec![
            ("c1".to_string(), vec!["w1".to_string(), "w2".to_string()]),
            ("c2".to_string(), vec!["w3".to_string()]),
            ("c3".to_string(), vec!["w4".to_string()]),
        ];
        one_source_per_client(&mut p, &clients, &order);
        assert_eq!(p.pieces[0].workers, "w1,w2,w4");
        assert_eq!(p.pieces[1].workers, "w3");
        let mut q = Phase { pieces: vec![piece("s2", 0, 1, ""), piece("s9", 0, 1, "")], ..Default::default() };
        mirror_targets(&p, &mut q);
        assert_eq!(q.pieces[0].workers, "w3");
        assert_eq!(q.pieces[1].workers, "w3"); // by position
        connect_all(&mut q, &order);
        assert_eq!(q.pieces[1].workers, "w1,w2,w3,w4");
        clear_targets(&mut q);
        assert!(q.pieces.iter().all(|s| s.workers.is_empty()));
    }

    fn spec(total: u64, skip: u64, pct: u32, train: &[&str], pred: &[&str]) -> AutoPlanSpec {
        let ps = |v: &[&str]| v.iter().map(|s| PlanSource { source: s.to_string(), workers: vec!["w1".into()] }).collect();
        AutoPlanSpec {
            total_rows: total,
            skip_rows: skip,
            batch_size: 50,
            train_percent: pct,
            training: ps(train),
            prediction: ps(pred),
            nerltensor_type: "float".into(),
            training_name: "training_phase".into(),
            prediction_name: "prediction_phase".into(),
        }
    }

    #[test]
    fn auto_plan_whole_batches_without_overlap() {
        let s = spec(10_037, 0, 80, &["s1", "s2", "s3"], &["s1"]);
        let phases = auto_plan(&s);
        assert_eq!(phases.len(), 2);
        assert_eq!(auto_plan_batches(&s), (160, 40));
        let mut e = exp(vec![]);
        e.phases = phases;
        let b: Vec<u64> = e.phases[0].pieces.iter().map(|p| p.num_of_batches.parse().unwrap()).collect();
        assert_eq!(b, vec![54, 53, 53]);
        let plan = analyze(&e, Some(10_037));
        assert!(plan.findings.is_empty(), "{:?}", plan.findings);
        assert!(plan.segments.iter().all(|sg| sg.range.len() % 50 == 0));
        assert_eq!(plan.extent, 10_000);
        // contiguous: each piece starts where the previous ended
        let ends: Vec<RowRange> = plan.segments.iter().map(|s| s.range).collect();
        for w in ends.windows(2) {
            assert_eq!(w[0].end, w[1].start);
        }
        // more sources than batches: empty pieces are dropped
        let tiny = auto_plan(&spec(120, 0, 50, &["a", "b", "c"], &["a"]));
        assert_eq!(tiny[0].pieces.len(), 1);
        assert_eq!(tiny[1].pieces[0].starting_sample, "50");
        // skip rows
        let sk = auto_plan(&spec(1_000, 100, 50, &["s1"], &[]));
        assert_eq!(sk.len(), 1);
        assert_eq!(sk[0].pieces[0].starting_sample, "100");
        assert_eq!(sk[0].pieces[0].num_of_batches, "9");
    }

    #[test]
    fn auto_plan_respects_the_header_row() {
        // 1 header row + 1000 data rows: ranges must stay within the data rows
        let mut csv = String::from("f1,f2,label\n");
        for i in 0..1000 {
            csv.push_str(&format!("{i},0.5,1\n"));
        }
        csv.push('\n');
        let scan = scan_csv_reader(csv.as_bytes(), 5).unwrap();
        assert!(scan.has_header);
        assert_eq!(scan.header, vec!["f1", "f2", "label"]);
        assert_eq!(scan.data_rows, 1000);
        assert_eq!(scan.columns, 3);
        assert_eq!(scan.preview.len(), 5);
        assert!(scan.all_numeric());
        let s = spec(scan.data_rows, 0, 100, &["s1"], &[]);
        let phases = auto_plan(&s);
        assert_eq!(phases[0].pieces[0].num_of_batches, "20");
        let mut e = exp(vec![]);
        e.phases = phases;
        assert!(analyze(&e, Some(scan.data_rows)).findings.is_empty());
        // no header: the first row is data
        let scan = scan_csv_reader("1,2,3\n4,5,x\n".as_bytes(), 5).unwrap();
        assert!(!scan.has_header);
        assert_eq!(scan.data_rows, 2);
        assert_eq!(scan.non_numeric_cells, 1);
    }

    #[test]
    fn edited_experiment_round_trips() {
        let text = r#"{"experimentName":"x","experimentType":"classification","batchSize":"50","csvFilePath":"/d.csv",
            "numOfFeatures":"5","numOfLabels":"3","headersNames":"a,b,c",
            "Phases":[{"phaseName":"t","phaseType":"training","custom":1,
              "sourcePieces":[{"sourceName":"s1","startingSample":"0","numOfBatches":"10","workers":"w1","nerltensorType":"float","note":"keep"}]},
              {"phaseName":"p","phaseType":"prediction","sourcePieces":[{"sourceName":"s1","startingSample":"500","numOfBatches":"2","workers":"w1"}]}],
            "partitioning":{"method":"iid","seed":7,"keep_order":false}}"#;
        let mut e = Experiment::from_json_str(text).unwrap();
        let order = vec!["w1".to_string(), "w2".to_string()];
        set_target(&mut e.phases[0].pieces[0], "w2", true, &order);
        e.phases[0].pieces[0].num_of_batches = "8".into();
        let v = e.to_value();
        assert_eq!(v["batchSize"], "50", "string batchSize stays a string");
        let sp = &v["Phases"][0]["sourcePieces"][0];
        assert_eq!(sp["workers"], "w1,w2");
        assert_eq!(sp["numOfBatches"], "8");
        assert_eq!(sp["note"], "keep");
        assert_eq!(v["Phases"][0]["custom"], 1);
        assert!(v["Phases"][1]["sourcePieces"][0].get("nerltensorType").is_none(), "absent key stays absent");
        assert_eq!(v["partitioning"]["seed"], 7);
        assert_eq!(v["partitioning"]["keep_order"], false);
        let back = Experiment::from_value(&v).unwrap();
        assert_eq!(back, e);
        // numeric batchSize stays numeric
        let n = Experiment::from_json_str(r#"{"experimentName":"x","batchSize":64,"Phases":[]}"#).unwrap();
        assert_eq!(n.to_value()["batchSize"], 64);
    }
}
