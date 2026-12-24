################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Turns ApiServer ``Stats`` objects into plain, JSON-serialisable dictionaries
(one "phase results" record per experiment phase) and writes them to disk.

Every metric is collected independently: a failure in one (for example the
confusion matrix of a regression experiment) is recorded as a warning and does
not prevent the others from being reported.
"""

import csv
import json
import os

from protocol import to_jsonable

PHASE_TRAINING = "training"
PHASE_PREDICTION = "prediction"


def partial_results_of(stats, phase=None) -> tuple:
    """(results_partial, missing_results_chunks) of a phase.

    The ApiServer flags a phase whose results chunk never arrived
    (``phase.results_partial`` / ``phase.missing_results_chunks``) and copies
    the flags to its Stats object in ``run_all_experiment_phases``. The phase
    is the source of truth; the Stats copy is read when no phase is given.
    """
    for obj in (phase, stats):
        if obj is not None and getattr(obj, "results_partial", None) is not None:
            missing = getattr(obj, "missing_results_chunks", None) or []
            return bool(obj.results_partial), sorted(int(c) for c in missing)
    return False, []


class PhaseResultsCollector():
    """Collect every statistic the notebooks show for one finished phase."""

    def __init__(self, stats, phase_index: int, phase_name: str, phase_type: str, duration_s: float, phase=None):
        self.stats = stats
        partial, missing = partial_results_of(stats, phase)
        self.record = {
            "index": phase_index,
            "name": phase_name,
            "phase_type": phase_type,
            "duration_s": duration_s,
            "loss": {},
            "min_loss": {},
            "confusion": [],
            "performance": [],
            "comm": {},
            "perf_clients": {},
            "frequencies": {},
            "batches": [],
            "fl_rounds": [],
            "gossip_mixes": [],
            "warnings": [],
            "results_partial": partial,
            "missing_results_chunks": missing,
        }
        if partial:
            self.record["warnings"].append(
                f"partial results: results chunks {missing} never arrived; statistics use the received batches only")

    def collect(self) -> dict:
        self._try("communication statistics", self._collect_comm)
        self._try("source frequencies", self._collect_frequencies)
        self._try("client performance statistics", self._collect_perf_clients)
        self._try("received/dropped batches", self._collect_batches)
        if self.record["phase_type"] == PHASE_TRAINING:
            self._try("training loss", self._collect_loss)
        elif self.record["phase_type"] == PHASE_PREDICTION:
            self._try("confusion matrices / model performance", self._collect_prediction)
        if hasattr(self.stats, "get_fl_rounds_df"):  # federated collaborations (newer ApiServer)
            self._try("federated rounds", self._collect_fl_rounds)
        if hasattr(self.stats, "get_gossip_mixes_df"):  # gossip collaborations (newer ApiServer)
            self._try("gossip mixes", self._collect_gossip_mixes)
        return to_jsonable(self.record)

    def _try(self, what: str, func):
        try:
            func()
        except Exception as err:  # keep collecting the other metrics
            self.record["warnings"].append(f"{what} unavailable: {type(err).__name__}: {err}")

    # ---- training -------------------------------------------------------
    def _collect_loss(self):
        loss_df = self.stats.get_loss_ts()
        loss = {}
        for worker in loss_df.columns:
            loss[str(worker)] = [None if v is None or v != v else float(v) for v in loss_df[worker].tolist()]
        self.record["loss"] = loss
        self.record["min_loss"] = {w: min((v for v in vals if v is not None), default=None) for w, vals in loss.items()}

    # ---- prediction -----------------------------------------------------
    def _collect_prediction(self):
        _, confusion_matrix_worker_dict = self.stats.get_confusion_matrices()
        self.record["confusion"] = [
            {"worker": str(worker), "class": str(class_name), "matrix": to_jsonable(matrix)}
            for (worker, class_name), matrix in confusion_matrix_worker_dict.items()
        ]
        perf_df = self.stats.get_model_performence_stats(confusion_matrix_worker_dict)
        self.record["performance"] = to_jsonable(perf_df.to_dict(orient="records"))

    # ---- federated learning ---------------------------------------------
    def _collect_fl_rounds(self):
        rounds = rounds_of_phase(records_of(self.stats.get_fl_rounds_df()), self.record["name"])
        if hasattr(self.stats, "get_fl_participation"):
            attach_participation(rounds, records_of(self.stats.get_fl_participation()))
        self.record["fl_rounds"] = rounds

    def _collect_gossip_mixes(self):
        self.record["gossip_mixes"] = records_of(self.stats.get_gossip_mixes_df())

    # ---- communication --------------------------------------------------
    def _collect_comm(self):
        comm = {}
        getters = (
            ("main_server", self.stats.get_communication_stats_main_server),
            ("routers", self.stats.get_communication_stats_routers),
            ("clients", self.stats.get_communication_stats_clients),
            ("workers", self.stats.get_communication_stats_workers),
            ("sources", self.stats.get_communication_stats_sources),
        )
        for key, getter in getters:
            try:
                comm[key] = to_jsonable(getter())
            except Exception as err:
                self.record["warnings"].append(f"{key} communication statistics unavailable: {err}")
        merge_routing_stats(comm, raw_entities_stats_of(self.stats))
        self.record["comm"] = comm

    def _collect_frequencies(self):
        self.record["frequencies"] = to_jsonable(self.stats.get_actual_frequencies_of_sources())

    def _collect_perf_clients(self):
        self.record["perf_clients"] = to_jsonable(self.stats.get_performance_stats_clients())

    def _collect_batches(self):
        """Same counting as Stats.plot_batches_status, without plotting."""
        received = self.stats.get_recieved_batches()
        missed = self.stats.get_missed_batches()
        per_worker = {}
        for key, batches in received.items():
            worker = key.split("->")[-1]
            per_worker.setdefault(worker, [0, 0])[0] += len(batches)
        for key, batches in missed.items():
            worker = key.split("->")[-1]
            per_worker.setdefault(worker, [0, 0])[1] += len(batches)
        self.record["batches"] = [
            {"worker": worker, "received": counts[0], "dropped": counts[1]}
            for worker, counts in sorted(per_worker.items())
        ]


def rows_of(table) -> list:
    """A list of row dicts from a DataFrame, a list of dicts or None (values as they are)."""
    if table is None:
        return []
    if hasattr(table, "to_dict"):
        return table.to_dict(orient="records")
    return list(table)


def records_of(table) -> list:
    """A list of JSON-serialisable row dicts from a DataFrame, a list of dicts or None."""
    return to_jsonable(rows_of(table))


def attach_participation(rounds: list, participation: list):
    """
    Add `participants` / `stragglers` worker lists to round records from the
    per-worker participation table (collaboration, round, worker, participated, straggler).
    """
    index = {(str(r.get("collaboration")), r.get("round")): r for r in rounds}
    for p in participation:
        r = index.get((str(p.get("collaboration")), p.get("round")))
        if r is None or not p.get("worker"):
            continue
        if p.get("participated"):
            r.setdefault("participants", []).append(p["worker"])
        if p.get("straggler"):
            r.setdefault("stragglers", []).append(p["worker"])


def rounds_of_phase(rounds: list, phase_name: str) -> list:
    """
    The FL round table is experiment-wide (each record names its "phase"):
    keep the rounds of `phase_name`, so a later phase does not repeat the
    rounds of the training phase. Records without a phase are kept.
    """
    if not phase_name:
        return rounds
    return [r for r in rounds if _no_phase(r.get("phase")) or str(r.get("phase")) == phase_name]


def _no_phase(phase) -> bool:
    """A missing phase: None, "" or NaN (a DataFrame cell without a value)."""
    return not phase or phase != phase


def round_key(record: dict) -> tuple:
    """Identity of a round record: (collaboration, round, server of a hierarchical aggregator)."""
    server = record.get("server") if record.get("role") == "aggregator" else None
    return (str(record.get("collaboration")), record.get("round"), server)


def unsent_rounds(rounds: list, sent_keys: set) -> list:
    """
    The round records whose round_key() is not in sent_keys (in their order), adding their
    keys to sent_keys: each round is emitted once, whatever position it takes in the sorted
    table (rounds of several collaborations interleave, a late round lands before later ones).
    """
    fresh = []
    for record in rounds:
        key = round_key(record)
        if key not in sent_keys:
            sent_keys.add(key)
            fresh.append(record)
    return fresh


def live_fl_rounds(phase, flow=None, jsonable: bool = True) -> list:
    """
    Federated round records accumulated so far, if the ApiServer exposes them:
    ExperimentPhase.get_fl_rounds() / .fl_rounds first, then the experiment-wide
    ExperimentFlow.get_fl_rounds_df(). Returns [] without federated support.
    jsonable=False returns the rows unconverted: the live watcher converts only the
    rounds it has not emitted yet (converting the whole table on every poll grows with the run).
    """
    for owner, names in ((phase, ("get_fl_rounds", "fl_rounds", "get_fl_rounds_df")), (flow, ("get_fl_rounds_df",))):
        if owner is None:
            continue
        for name in names:
            source = getattr(owner, name, None)
            if source is None:
                continue
            try:
                rounds = (records_of if jsonable else rows_of)(source() if callable(source) else source)
            except Exception:
                rounds = []
            if rounds:
                return rounds
    return []


# ---------------------------------------------------------------------------
# Writing results to disk
# ---------------------------------------------------------------------------
def write_results(results_dir: str, run_record: dict) -> list:
    """
    Write results.json plus friendly per-phase CSV files into results_dir.
    Returns the list of written file paths.
    """
    try:
        import nerl_paths  # below the runtime root: private (0700), validated directories
        nerl_paths.ensure_dir(results_dir)
    except ImportError:
        os.makedirs(results_dir, exist_ok=True)
    written = []
    results_json = os.path.join(results_dir, "results.json")
    with open(results_json, "w", encoding="utf-8") as handle:
        json.dump(to_jsonable(run_record), handle, indent=2)
    written.append(results_json)

    for phase in run_record.get("phases", []):
        prefix = os.path.join(results_dir, f"phase{phase.get('index', 0) + 1}_{_safe(phase.get('name', 'phase'))}")
        written += _write_loss_csv(prefix, phase)
        written += _write_records_csv(f"{prefix}_performance.csv", phase.get("performance", []))
        written += _write_records_csv(f"{prefix}_batches.csv", phase.get("batches", []))
        written += _write_comm_csv(f"{prefix}_communication.csv", phase.get("comm", {}))
        freqs = [{"source": s, "actual_frequency": f} for s, f in phase.get("frequencies", {}).items()]
        written += _write_records_csv(f"{prefix}_frequencies.csv", freqs)
        written += _write_records_csv(f"{prefix}_fl_rounds.csv", phase.get("fl_rounds", []))
        written += _write_records_csv(f"{prefix}_gossip_mixes.csv", phase.get("gossip_mixes", []))
    return written


def _safe(name: str) -> str:
    return "".join(ch if ch.isalnum() or ch in "-_" else "_" for ch in str(name))


def _write_loss_csv(prefix: str, phase: dict) -> list:
    loss = phase.get("loss") or {}
    if not loss:
        return []
    path = f"{prefix}_loss.csv"
    workers = list(loss.keys())
    length = max(len(v) for v in loss.values())
    with open(path, "w", newline="", encoding="utf-8") as handle:
        writer = csv.writer(handle)
        writer.writerow(["batch"] + workers)
        for i in range(length):
            row = [i]
            for w in workers:
                vals = loss[w]
                row.append("" if i >= len(vals) or vals[i] is None else vals[i])
            writer.writerow(row)
    return [path]


def _write_records_csv(path: str, records: list) -> list:
    if not records:
        return []
    columns = []
    for rec in records:
        for key in rec.keys():
            if key not in columns:
                columns.append(key)
    with open(path, "w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=columns)
        writer.writeheader()
        for rec in records:
            writer.writerow(rec)
    return [path]


# Keys of the router policies statistics (docs/Routing.md): the per-entity
# communication records keep only the fixed counters, so these come from the
# raw statistics the main server reported.
ROUTING_STAT_PREFIXES = ("router.", "route.", "link.")


def raw_entities_stats_of(stats) -> dict:
    """Decoded per-entity statistics of the last update ({} when unavailable)."""
    db = getattr(stats, "nerl_comm_db", None)
    getter = getattr(db, "get_raw_entities_stats", None)
    try:
        raw = getter() if getter is not None else getattr(db, "raw_entities_stats", {})
    except Exception:
        return {}
    return raw if isinstance(raw, dict) else {}


def merge_routing_stats(comm: dict, raw: dict) -> dict:
    """Add router.*, route.* and link.* keys of each entity to its record in comm
    ({group: {entity: {stat: value}}}, main_server flat), so NerlWorld can show
    router policies, routes and link health. Existing keys are kept."""
    for entity, stats in (raw or {}).items():
        if not isinstance(stats, dict):
            continue
        extra = {k: v for k, v in stats.items()
                 if isinstance(k, str) and k.startswith(ROUTING_STAT_PREFIXES) and not isinstance(v, dict)}
        if not extra:
            continue
        if entity == "mainServer" and isinstance(comm.get("main_server"), dict):
            target = comm["main_server"]
        else:
            target = next((group[entity] for name, group in comm.items()
                           if name != "main_server" and isinstance(group, dict)
                           and isinstance(group.get(entity), dict)), None)
        if target is None:
            continue
        for k, v in extra.items():
            target.setdefault(k, to_jsonable(v))
    return comm


def _write_comm_csv(path: str, comm: dict) -> list:
    """Flatten {group: {entity: {stat: value}}} (main_server is flat) into rows."""
    rows = []
    for group, entities in comm.items():
        if not isinstance(entities, dict):
            continue
        if group == "main_server":
            rows.append({"group": group, "entity": "mainServer", **entities})
            continue
        for entity, stats in entities.items():
            if isinstance(stats, dict):
                rows.append({"group": group, "entity": entity, **{k: v for k, v in stats.items() if not isinstance(v, dict)}})
    return _write_records_csv(path, rows)
