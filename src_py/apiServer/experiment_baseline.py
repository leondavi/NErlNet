################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Baselines of the full-flow tests (experiment_flow_test.py, run by
tests/NerlnetFullFlowTest.sh and tests/NerlnetFullFlowTorchTest.sh).

Baseline directory (e.g. tests/inputTorchJsonsFiles/baseline/):

  min_loss_dict_<name>.json   {worker: min loss}          median over the recorded runs
  model_perf_<name>.csv       Worker,Class,...,F1 rows    median of every column per (Worker, Class)
  baseline_meta.json          versioned metadata + tolerances (optional; defaults when absent)

baseline_meta.json (schema 1)::

  {"schema": 1,
   "tolerances": {"f1_abs": 0.01, "f1_rel": 0.02, "loss_rel": 0.5, "loss_abs": 0.01},
   "min_loss_max": {worker: max min-loss over the runs},
   "min_loss_median": {worker: median min-loss over the runs},
   "runs": N, "seed": ..., "git_sha": ..., "libtorch": {"version": ..., "variant": ...},
   "os": ..., "arch": ..., "otp": ..., "python": ..., "recorded_at": ...}

Comparison (one-sided: only regressions fail):

* F1: rows are matched on (Worker, Class) and both sides must hold the same rows;
  a row fails when F1 < base - max(f1_abs, f1_rel * base).
* loss: both sides must hold the same workers; a worker fails when
  min_loss > base_max * (1 + loss_rel) + loss_abs, where base_max is
  min_loss_max[worker] of the metadata (the baseline file value when absent).

Recording (NERLNET_TEST_RECORD_BASELINE=<output dir>): every test run stores its
results under <output dir>/runs/<run id>/ and the baseline files plus
baseline_meta.json are re-aggregated from all the runs found there, so running the
test N times records a baseline over N runs.  Command line (same aggregation):

  python3 experiment_baseline.py aggregate <output dir> [--loss-file NAME] [--perf-file NAME]
"""

import argparse
import datetime
import json
import math
import os
import platform
import re
import secrets
import subprocess
import sys

import pandas as pd

BASELINE_META_FILE_NAME = "baseline_meta.json"
BASELINE_META_SCHEMA = 1
DEFAULT_TOLERANCES = {"f1_abs": 0.01, "f1_rel": 0.02, "loss_rel": 0.5, "loss_abs": 0.01}
DEFAULT_LOSS_FILE_NAME = "min_loss_dict.json"
DEFAULT_PERF_FILE_NAME = "model_perf.csv"
RUNS_SUBDIR = "runs"
RUN_LOSS_FILE_NAME = "min_loss_dict.json"
RUN_PERF_FILE_NAME = "model_perf.csv"
KEY_COLUMNS = ("Worker", "Class")
F1_COLUMN = "F1"


class BaselineError(ValueError):
    """Invalid baseline files or runs that cannot be aggregated."""


# ----------------------------------------------------------------------------
# Metadata / tolerances
# ----------------------------------------------------------------------------
def load_baseline_meta(baseline_dir: str) -> dict:
    """
    baseline_meta.json of baseline_dir with its tolerances completed from the
    defaults; the defaults alone when the file does not exist.  Raises
    BaselineError for an unsupported schema or invalid tolerances.
    """
    path = os.path.join(baseline_dir, BASELINE_META_FILE_NAME)
    meta = {}
    if os.path.isfile(path):
        with open(path, encoding="utf-8") as handle:
            meta = json.load(handle)
        if not isinstance(meta, dict):
            raise BaselineError(f"{path}: expected a JSON object")
        schema = meta.get("schema")
        if not isinstance(schema, int) or isinstance(schema, bool) or not 1 <= schema <= BASELINE_META_SCHEMA:
            raise BaselineError(f"{path}: unsupported schema {schema!r} (this version reads 1..{BASELINE_META_SCHEMA})")
    meta = dict(meta)
    meta.setdefault("schema", BASELINE_META_SCHEMA)
    meta["tolerances"] = merge_tolerances(meta.get("tolerances"))
    return meta


def merge_tolerances(tolerances: dict = None) -> dict:
    merged = dict(DEFAULT_TOLERANCES)
    for key, value in (tolerances or {}).items():
        if key not in DEFAULT_TOLERANCES:
            raise BaselineError(f"unknown tolerance '{key}' (known: {sorted(DEFAULT_TOLERANCES)})")
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value < 0:
            raise BaselineError(f"tolerance '{key}' must be a non-negative number, got {value!r}")
        merged[key] = float(value)
    return merged


# ----------------------------------------------------------------------------
# Comparison
# ----------------------------------------------------------------------------
def _is_missing(value) -> bool:
    try:
        return value is None or math.isnan(float(value))
    except (TypeError, ValueError):
        return True


def _keyed_f1(df: pd.DataFrame, what: str) -> pd.DataFrame:
    missing = [column for column in KEY_COLUMNS + (F1_COLUMN,) if column not in df.columns]
    if missing:
        raise BaselineError(f"{what} has no column(s) {missing}")
    keyed = df[list(KEY_COLUMNS) + [F1_COLUMN]].copy()
    for column in KEY_COLUMNS:
        keyed[column] = keyed[column].astype(str).str.strip()
    duplicated = keyed[keyed.duplicated(list(KEY_COLUMNS), keep=False)]
    if not duplicated.empty:
        rows = sorted(set(map(tuple, duplicated[list(KEY_COLUMNS)].values.tolist())))
        raise BaselineError(f"{what} has duplicated (Worker, Class) rows: {rows}")
    return keyed


def compare_f1(run_df: pd.DataFrame, base_df: pd.DataFrame, tolerances: dict = None) -> list:
    """Failure messages ([] = pass) of the F1 comparison (see the module docstring)."""
    tol = merge_tolerances(tolerances)
    run, base = _keyed_f1(run_df, "run results"), _keyed_f1(base_df, "baseline")
    run_keys = set(map(tuple, run[list(KEY_COLUMNS)].values.tolist()))
    base_keys = set(map(tuple, base[list(KEY_COLUMNS)].values.tolist()))
    failures = []
    for key in sorted(base_keys - run_keys):
        failures.append(f"F1 row {key} is in the baseline but missing from the run")
    for key in sorted(run_keys - base_keys):
        failures.append(f"F1 row {key} is in the run but not in the baseline")
    merged = run.merge(base, on=list(KEY_COLUMNS), suffixes=("_run", "_base"))
    for _, row in merged.iterrows():
        key = (row[KEY_COLUMNS[0]], row[KEY_COLUMNS[1]])
        base_f1, run_f1 = row[F1_COLUMN + "_base"], row[F1_COLUMN + "_run"]
        if _is_missing(base_f1):
            continue  # the baseline has no F1 for this row (class never seen)
        base_f1 = float(base_f1)
        threshold = base_f1 - max(tol["f1_abs"], tol["f1_rel"] * base_f1)
        if _is_missing(run_f1):
            failures.append(f"F1 row {key}: no F1 in the run (baseline {base_f1:.6f})")
        elif float(run_f1) < threshold:
            failures.append(f"F1 row {key}: {float(run_f1):.6f} < {threshold:.6f} (baseline {base_f1:.6f}, "
                            f"allowed drop max({tol['f1_abs']}, {tol['f1_rel']}*baseline))")
    return failures


def compare_min_loss(run_losses: dict, base_losses: dict, base_max: dict = None, tolerances: dict = None) -> list:
    """Failure messages ([] = pass) of the per-worker min-loss comparison (see the module docstring)."""
    tol = merge_tolerances(tolerances)
    base_max = base_max or {}
    failures = []
    run_workers, base_workers = set(run_losses), set(base_losses)
    for worker in sorted(base_workers - run_workers):
        failures.append(f"loss: worker {worker} is in the baseline but missing from the run")
    for worker in sorted(run_workers - base_workers):
        failures.append(f"loss: worker {worker} is in the run but not in the baseline")
    for worker in sorted(run_workers & base_workers):
        reference = base_max.get(worker, base_losses[worker])
        if _is_missing(reference):
            failures.append(f"loss: worker {worker} has no baseline value")
            continue
        limit = float(reference) * (1 + tol["loss_rel"]) + tol["loss_abs"]
        value = run_losses[worker]
        if _is_missing(value):
            failures.append(f"loss: worker {worker} has no min loss in the run")
        elif float(value) > limit:
            failures.append(f"loss: worker {worker} min loss {float(value):.6f} > {limit:.6f} "
                            f"(baseline max {float(reference):.6f} * (1 + {tol['loss_rel']}) + {tol['loss_abs']})")
    return failures


def compare_with_baseline(run_losses: dict, run_perf_df: pd.DataFrame, baseline_loss_path: str, baseline_perf_path: str) -> list:
    """Loads the baseline files (and baseline_meta.json next to them) and returns all failure messages."""
    with open(baseline_loss_path, encoding="utf-8") as handle:
        base_losses = json.load(handle)
    base_perf = pd.read_csv(baseline_perf_path)
    meta = load_baseline_meta(os.path.dirname(os.path.abspath(baseline_perf_path)))
    tolerances = meta["tolerances"]
    return (compare_min_loss(run_losses, base_losses, meta.get("min_loss_max"), tolerances) +
            compare_f1(run_perf_df, base_perf, tolerances))


# ----------------------------------------------------------------------------
# Aggregation of recorded runs
# ----------------------------------------------------------------------------
def _median(values: list) -> float:
    ordered = sorted(float(v) for v in values)
    middle = len(ordered) // 2
    return ordered[middle] if len(ordered) % 2 else (ordered[middle - 1] + ordered[middle]) / 2


def aggregate_runs(run_losses_list: list, run_perf_list: list):
    """
    (median_losses {worker: median}, max_losses {worker: max}, perf DataFrame with the
    median of every numeric column per (Worker, Class)) over the runs.  Every run
    must hold the same workers and the same (Worker, Class) rows.
    """
    if not run_losses_list or len(run_losses_list) != len(run_perf_list):
        raise BaselineError(f"cannot aggregate {len(run_losses_list)} loss results and {len(run_perf_list)} F1 results")
    workers = set(run_losses_list[0])
    for index, losses in enumerate(run_losses_list[1:], start=2):
        if set(losses) != workers:
            raise BaselineError(f"run {index} has workers {sorted(losses)}, run 1 has {sorted(workers)}")
    ordered_workers = list(run_losses_list[0])
    median_losses = {w: _median([losses[w] for losses in run_losses_list]) for w in ordered_workers}
    max_losses = {w: max(float(losses[w]) for losses in run_losses_list) for w in ordered_workers}

    frames = []
    first_keys = None
    for index, df in enumerate(run_perf_list, start=1):
        keyed = df.copy()
        _keyed_f1(keyed, f"run {index}")  # columns + duplicates check
        for column in KEY_COLUMNS:
            keyed[column] = keyed[column].astype(str).str.strip()
        keys = list(map(tuple, keyed[list(KEY_COLUMNS)].values.tolist()))
        if first_keys is None:
            first_keys = keys
        elif set(keys) != set(first_keys):
            raise BaselineError(f"run {index} has (Worker, Class) rows {sorted(keys)}, run 1 has {sorted(first_keys)}")
        frames.append(keyed)
    columns = list(frames[0].columns)
    value_columns = [c for c in columns if c not in KEY_COLUMNS]
    combined = pd.concat(frames, ignore_index=True)
    for column in value_columns:
        combined[column] = pd.to_numeric(combined[column], errors="coerce")
    aggregated = combined.groupby(list(KEY_COLUMNS), sort=False)[value_columns].median().reset_index()
    order = {key: position for position, key in enumerate(first_keys)}
    aggregated["_order"] = [order[(w, c)] for w, c in zip(aggregated[KEY_COLUMNS[0]], aggregated[KEY_COLUMNS[1]])]
    aggregated = aggregated.sort_values("_order").drop(columns="_order").reset_index(drop=True)
    return median_losses, max_losses, aggregated[columns]


def _write_json(path: str, data):
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    tmp_path = f"{path}.{secrets.token_hex(4)}.tmp"
    with open(tmp_path, "w", encoding="utf-8") as handle:
        json.dump(data, handle, indent=4)
        handle.write("\n")
    os.replace(tmp_path, path)


def _write_csv(path: str, df: pd.DataFrame):
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    tmp_path = f"{path}.{secrets.token_hex(4)}.tmp"
    df.to_csv(tmp_path, index=False)
    os.replace(tmp_path, path)


def record_run(output_dir: str, run_losses: dict, run_perf_df: pd.DataFrame, run_id: str = None) -> str:
    """Store the results of one run under <output_dir>/runs/<run id>/; returns that directory."""
    run_id = run_id or f"{datetime.datetime.now(datetime.timezone.utc).strftime('%Y%m%dT%H%M%SZ')}-{os.getpid()}-{secrets.token_hex(2)}"
    run_dir = os.path.join(output_dir, RUNS_SUBDIR, run_id)
    if os.path.exists(run_dir):
        raise BaselineError(f"run directory already exists: {run_dir}")
    _write_json(os.path.join(run_dir, RUN_LOSS_FILE_NAME), {w: float(v) for w, v in run_losses.items()})
    _write_csv(os.path.join(run_dir, RUN_PERF_FILE_NAME), run_perf_df)
    return run_dir


def load_recorded_runs(output_dir: str):
    """([losses dict per run], [perf DataFrame per run], [run ids]) of <output_dir>/runs, sorted by run id."""
    runs_dir = os.path.join(output_dir, RUNS_SUBDIR)
    losses, perfs, ids = [], [], []
    if not os.path.isdir(runs_dir):
        return losses, perfs, ids
    for run_id in sorted(os.listdir(runs_dir)):
        loss_path = os.path.join(runs_dir, run_id, RUN_LOSS_FILE_NAME)
        perf_path = os.path.join(runs_dir, run_id, RUN_PERF_FILE_NAME)
        if not (os.path.isfile(loss_path) and os.path.isfile(perf_path)):
            continue
        with open(loss_path, encoding="utf-8") as handle:
            losses.append(json.load(handle))
        perfs.append(pd.read_csv(perf_path))
        ids.append(run_id)
    return losses, perfs, ids


def write_baseline(output_dir: str, loss_file_name: str = DEFAULT_LOSS_FILE_NAME, perf_file_name: str = DEFAULT_PERF_FILE_NAME,
                   metadata: dict = None, tolerances: dict = None) -> dict:
    """
    Aggregate every run of <output_dir>/runs and write <loss_file_name>, <perf_file_name>
    and baseline_meta.json into output_dir.  Returns the metadata written.
    """
    run_losses, run_perfs, run_ids = load_recorded_runs(output_dir)
    if not run_ids:
        raise BaselineError(f"no recorded runs in {os.path.join(output_dir, RUNS_SUBDIR)}")
    median_losses, max_losses, perf = aggregate_runs(run_losses, run_perfs)
    _write_json(os.path.join(output_dir, loss_file_name), median_losses)
    _write_csv(os.path.join(output_dir, perf_file_name), perf)
    meta = {"schema": BASELINE_META_SCHEMA}
    meta.update(metadata or {})
    meta.update({
        "tolerances": merge_tolerances(tolerances if tolerances is not None else meta.get("tolerances")),
        "runs": len(run_ids),
        "run_ids": run_ids,
        "aggregation": "median F1 (every column) per (Worker, Class); median and max min-loss per worker",
        "min_loss_median": median_losses,
        "min_loss_max": max_losses,
        "loss_file": loss_file_name,
        "perf_file": perf_file_name,
        "recorded_at": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
    })
    _write_json(os.path.join(output_dir, BASELINE_META_FILE_NAME), meta)
    return meta


# ----------------------------------------------------------------------------
# Environment metadata
# ----------------------------------------------------------------------------
def _run(cmd: list, cwd: str = None, timeout: float = 20) -> str:
    try:
        result = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=timeout, check=False)
    except (OSError, subprocess.SubprocessError):
        return ""
    return result.stdout.strip() if result.returncode == 0 else ""


def _torch_env_value(torch_env_path: str, name: str) -> str:
    try:
        with open(torch_env_path, encoding="utf-8") as handle:
            for line in handle:
                match = re.match(r'^\s*export\s+' + re.escape(name) + r'="?([^"\n]*)"?\s*$', line)
                if match:
                    return match.group(1)
    except OSError:
        pass
    return ""


def libtorch_info(repo_dir: str) -> dict:
    """{"version", "variant"} of the libtorch used: $TORCH_VERSION/$TORCH_VARIANT, else <repo>/build/torch_env.sh."""
    torch_env = os.path.join(repo_dir or "", "build", "torch_env.sh")
    version = os.environ.get("TORCH_VERSION") or _torch_env_value(torch_env, "TORCH_VERSION")
    variant = os.environ.get("TORCH_VARIANT") or _torch_env_value(torch_env, "TORCH_VARIANT")
    return {"version": version or None, "variant": variant or None}


def find_seeds(obj) -> list:
    """Every value of a "seed" key in a (dc) JSON object, sorted and de-duplicated."""
    seeds = set()
    if isinstance(obj, dict):
        for key, value in obj.items():
            if key == "seed" and isinstance(value, (str, int, float)):
                seeds.add(str(value))
            else:
                seeds.update(find_seeds(value))
    elif isinstance(obj, list):
        for item in obj:
            seeds.update(find_seeds(item))
    elif isinstance(obj, str) and '"seed"' in obj:  # train_params stored as a JSON string
        try:
            seeds.update(find_seeds(json.loads(obj)))
        except ValueError:
            seeds.update(re.findall(r'"seed"\s*:\s*"?([^",}\s]+)', obj))
    return sorted(seeds)


def collect_environment_metadata(repo_dir: str = None, dc_path: str = None) -> dict:
    """git sha, libtorch version/variant, OS/arch, OTP release, python and the seed(s) of the dc file."""
    seeds = []
    if dc_path and os.path.isfile(dc_path):
        try:
            with open(dc_path, encoding="utf-8") as handle:
                seeds = find_seeds(json.load(handle))
        except (OSError, ValueError):
            seeds = []
    git_sha = _run(["git", "rev-parse", "HEAD"], cwd=repo_dir) if repo_dir else ""
    dirty = bool(_run(["git", "status", "--porcelain", "--untracked-files=no"], cwd=repo_dir)) if git_sha else None
    # env ERL_CRASH_DUMP_SECONDS=0: no erl_crash.dump in the current directory if the probe fails at boot
    otp = _run(["env", "ERL_CRASH_DUMP_SECONDS=0", "erl", "-noshell", "-eval",
                'io:format("~s", [erlang:system_info(otp_release)]), halt().'])
    return {
        "git_sha": git_sha or None,
        "git_dirty": dirty,
        "libtorch": libtorch_info(repo_dir),
        "os": platform.system(),
        "os_release": platform.release(),
        "arch": platform.machine(),
        "otp": otp or None,
        "python": platform.python_version(),
        "seed": seeds[0] if len(seeds) == 1 else (seeds or None),
        "dc_file": os.path.basename(dc_path) if dc_path else None,
        "note": "recorded on one machine; other platforms (e.g. CI Linux CPU libtorch) may need re-recording - "
                "the tolerances are meant to absorb small differences",
    }


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="Aggregate recorded full-flow test runs into baseline files")
    sub = parser.add_subparsers(dest="command", required=True)
    aggregate = sub.add_parser("aggregate", help="write the baseline files + baseline_meta.json from <dir>/runs")
    aggregate.add_argument("output_dir")
    aggregate.add_argument("--loss-file", default=DEFAULT_LOSS_FILE_NAME)
    aggregate.add_argument("--perf-file", default=DEFAULT_PERF_FILE_NAME)
    aggregate.add_argument("--repo", default=None, help="checkout for the git sha / libtorch metadata")
    aggregate.add_argument("--dc", default=None, help="dc file (its seed is recorded)")
    args = parser.parse_args(argv)
    meta = write_baseline(args.output_dir, args.loss_file, args.perf_file,
                          collect_environment_metadata(args.repo, args.dc) if args.repo or args.dc else None)
    print(f"baseline over {meta['runs']} run(s) written to {args.output_dir}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
