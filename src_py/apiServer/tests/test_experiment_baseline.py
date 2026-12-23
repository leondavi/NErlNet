################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""Full-flow baseline comparison and aggregation (experiment_baseline.py) on synthetic results."""

import json

import pandas as pd
import pytest

import experiment_baseline as eb

ROWS = [("w1", "Norm(0:1)"), ("w1", "Norm(4:1)"), ("w2", "Norm(0:1)"), ("w2", "Norm(4:1)")]


def perf(f1_values, rows=ROWS, extra=None):
    df = pd.DataFrame({"Worker": [w for w, _ in rows], "Class": [c for _, c in rows],
                       "TP": [10] * len(rows), "F1": f1_values})
    if extra is not None:
        df["Accuracy"] = extra
    return df


# ---------------------------------------------------------------------------
# F1
# ---------------------------------------------------------------------------
def test_f1_equal_passes():
    assert eb.compare_f1(perf([0.99, 0.98, 0.97, 0.96]), perf([0.99, 0.98, 0.97, 0.96])) == []


def test_f1_is_one_sided():
    base = perf([0.90, 0.90, 0.90, 0.90])
    assert eb.compare_f1(perf([1.0, 1.0, 1.0, 1.0]), base) == []          # better never fails


def test_f1_threshold_uses_max_of_abs_and_rel():
    # base 0.9: allowed drop max(0.01, 0.018) = 0.018 -> threshold 0.882
    base = perf([0.9, 0.9, 0.9, 0.9])
    assert eb.compare_f1(perf([0.8825, 0.9, 0.9, 0.9]), base) == []
    failures = eb.compare_f1(perf([0.8815, 0.9, 0.9, 0.9]), base)
    assert len(failures) == 1 and "('w1', 'Norm(0:1)')" in failures[0]
    # base 0.3: rel 0.006 < abs 0.01 -> threshold 0.29
    low = perf([0.3, 0.3, 0.3, 0.3])
    assert eb.compare_f1(perf([0.2905, 0.3, 0.3, 0.3]), low) == []
    assert len(eb.compare_f1(perf([0.2895, 0.3, 0.3, 0.3]), low)) == 1


def test_f1_rows_are_matched_by_worker_and_class_not_order():
    base = perf([0.99, 0.50, 0.97, 0.96])
    shuffled = perf([0.96, 0.97, 0.50, 0.99], rows=list(reversed(ROWS)))
    assert eb.compare_f1(shuffled, base) == []


def test_f1_requires_the_same_rows():
    base = perf([0.99, 0.98, 0.97, 0.96])
    missing = perf([0.99, 0.98, 0.97], rows=ROWS[:3])
    failures = eb.compare_f1(missing, base)
    assert len(failures) == 1 and "missing from the run" in failures[0]
    extra_rows = ROWS + [("w3", "Norm(0:1)")]
    failures = eb.compare_f1(perf([0.99, 0.98, 0.97, 0.96, 0.9], rows=extra_rows), base)
    assert len(failures) == 1 and "not in the baseline" in failures[0]


def test_f1_nan_in_run_fails_nan_in_baseline_is_skipped():
    base = perf([0.99, float("nan"), 0.97, 0.96])
    assert eb.compare_f1(perf([0.99, 0.1, 0.97, 0.96]), base) == []
    failures = eb.compare_f1(perf([float("nan"), 0.98, 0.97, 0.96]), perf([0.99, 0.98, 0.97, 0.96]))
    assert len(failures) == 1 and "no F1" in failures[0]


def test_f1_class_keys_compare_as_text():
    run = pd.DataFrame({"Worker": ["w1"], "Class": [0], "F1": [0.9]})
    base = pd.DataFrame({"Worker": ["w1"], "Class": ["0"], "F1": [0.9]})
    assert eb.compare_f1(run, base) == []


def test_f1_duplicated_rows_are_an_error():
    dup = perf([0.9, 0.9], rows=[ROWS[0], ROWS[0]])
    with pytest.raises(eb.BaselineError, match="duplicated"):
        eb.compare_f1(dup, dup)


# ---------------------------------------------------------------------------
# Loss
# ---------------------------------------------------------------------------
def test_loss_limit_uses_base_max_rel_and_abs():
    base = {"w1": 0.004, "w2": 0.003}
    base_max = {"w1": 0.006}
    tol = {"loss_rel": 0.5, "loss_abs": 0.01}
    # w1 limit 0.006*1.5+0.01 = 0.019, w2 (no max -> file value) 0.003*1.5+0.01 = 0.0145
    assert eb.compare_min_loss({"w1": 0.0189, "w2": 0.0144}, base, base_max, tol) == []
    failures = eb.compare_min_loss({"w1": 0.0191, "w2": 0.0146}, base, base_max, tol)
    assert len(failures) == 2 and "w1" in failures[0] and "w2" in failures[1]


def test_loss_is_one_sided_and_needs_the_same_workers():
    base = {"w1": 0.004, "w2": 0.003}
    assert eb.compare_min_loss({"w1": 0.0, "w2": 0.0}, base) == []
    failures = eb.compare_min_loss({"w1": 0.0}, base)
    assert len(failures) == 1 and "w2" in failures[0] and "missing" in failures[0]
    failures = eb.compare_min_loss({"w1": 0.0, "w2": 0.0, "w9": 0.0}, base)
    assert len(failures) == 1 and "w9" in failures[0]
    assert len(eb.compare_min_loss({"w1": float("nan"), "w2": 0.0}, base)) == 1


# ---------------------------------------------------------------------------
# Metadata / tolerances
# ---------------------------------------------------------------------------
def test_meta_defaults_when_absent(tmp_path):
    meta = eb.load_baseline_meta(str(tmp_path))
    assert meta["schema"] == eb.BASELINE_META_SCHEMA and meta["tolerances"] == eb.DEFAULT_TOLERANCES


def test_meta_tolerances_override_defaults(tmp_path):
    (tmp_path / eb.BASELINE_META_FILE_NAME).write_text(json.dumps({"schema": 1, "tolerances": {"f1_rel": 0.05}}))
    tol = eb.load_baseline_meta(str(tmp_path))["tolerances"]
    assert tol["f1_rel"] == 0.05 and tol["f1_abs"] == eb.DEFAULT_TOLERANCES["f1_abs"]


@pytest.mark.parametrize("meta", [{"schema": 99}, {"tolerances": {}}, {"schema": "1"},
                                  {"schema": 1, "tolerances": {"f1_rel": -1}}, {"schema": 1, "tolerances": {"bogus": 1}}])
def test_meta_invalid_is_refused(tmp_path, meta):
    (tmp_path / eb.BASELINE_META_FILE_NAME).write_text(json.dumps(meta))
    with pytest.raises(eb.BaselineError):
        eb.load_baseline_meta(str(tmp_path))


def test_compare_with_baseline_reads_meta_next_to_the_files(tmp_path):
    (tmp_path / "loss.json").write_text(json.dumps({"w1": 0.004, "w2": 0.003}))
    perf([0.9, 0.9, 0.9, 0.9]).to_csv(tmp_path / "perf.csv", index=False)
    run_perf = perf([0.85, 0.9, 0.9, 0.9])
    assert len(eb.compare_with_baseline({"w1": 0.004, "w2": 0.003}, run_perf, str(tmp_path / "loss.json"), str(tmp_path / "perf.csv"))) == 1
    (tmp_path / eb.BASELINE_META_FILE_NAME).write_text(json.dumps({"schema": 1, "tolerances": {"f1_rel": 0.1}, "min_loss_max": {"w1": 0.1}}))
    assert eb.compare_with_baseline({"w1": 0.15, "w2": 0.003}, run_perf, str(tmp_path / "loss.json"), str(tmp_path / "perf.csv")) == []


# ---------------------------------------------------------------------------
# Aggregation / recording
# ---------------------------------------------------------------------------
def test_aggregate_median_and_max():
    losses = [{"w1": 0.1, "w2": 0.5}, {"w1": 0.3, "w2": 0.2}, {"w1": 0.2, "w2": 0.4}]
    perfs = [perf([0.9, 0.8, 0.7, 0.6], extra=[1, 1, 1, 1]),
             perf([0.6, 0.7, 0.8, 0.9], rows=list(reversed(ROWS)), extra=[2, 2, 2, 2]),
             perf([0.95, 0.85, 0.75, 0.65], extra=[3, 3, 3, 3])]
    median, maximum, agg = eb.aggregate_runs(losses, perfs)
    assert median == {"w1": 0.2, "w2": 0.4} and maximum == {"w1": 0.3, "w2": 0.5}
    assert list(agg.columns) == ["Worker", "Class", "TP", "F1", "Accuracy"]
    assert list(map(tuple, agg[["Worker", "Class"]].values.tolist())) == ROWS  # order of the first run
    assert agg["F1"].tolist() == pytest.approx([0.9, 0.8, 0.7, 0.6])  # per (Worker, Class), not per position
    assert agg["Accuracy"].tolist() == [2, 2, 2, 2]


def test_aggregate_even_number_of_runs_takes_the_middle_mean():
    median, maximum, agg = eb.aggregate_runs([{"w1": 0.1}, {"w1": 0.3}], [perf([0.8] * 4), perf([0.9] * 4)])
    assert median["w1"] == pytest.approx(0.2) and maximum["w1"] == 0.3
    assert agg["F1"].tolist() == pytest.approx([0.85] * 4)


def test_aggregate_requires_the_same_workers_and_rows():
    with pytest.raises(eb.BaselineError, match="workers"):
        eb.aggregate_runs([{"w1": 0.1}, {"w2": 0.1}], [perf([0.9] * 4), perf([0.9] * 4)])
    with pytest.raises(eb.BaselineError, match="rows"):
        eb.aggregate_runs([{"w1": 0.1}, {"w1": 0.1}], [perf([0.9] * 4), perf([0.9] * 3, rows=ROWS[:3])])
    with pytest.raises(eb.BaselineError):
        eb.aggregate_runs([], [])


def test_record_runs_then_write_baseline_and_compare(tmp_path):
    out = tmp_path / "baseline"
    for index, (w1, f1) in enumerate([(0.01, 0.95), (0.03, 0.97), (0.02, 0.96)]):
        eb.record_run(str(out), {"w1": w1, "w2": 0.02}, perf([f1] * 4), run_id=f"run{index}")
    meta = eb.write_baseline(str(out), "min_loss_dict_x.json", "model_perf_x.csv",
                             {"git_sha": "abc", "libtorch": {"version": "2.5.1", "variant": "cpu"}, "seed": "42"})
    assert meta["runs"] == 3 and meta["run_ids"] == ["run0", "run1", "run2"]
    assert meta["min_loss_max"] == {"w1": 0.03, "w2": 0.02} and meta["min_loss_median"] == {"w1": 0.02, "w2": 0.02}
    assert meta["git_sha"] == "abc" and meta["tolerances"] == eb.DEFAULT_TOLERANCES
    on_disk = json.loads((out / eb.BASELINE_META_FILE_NAME).read_text())
    assert on_disk["schema"] == eb.BASELINE_META_SCHEMA and on_disk["seed"] == "42"
    assert json.loads((out / "min_loss_dict_x.json").read_text()) == {"w1": 0.02, "w2": 0.02}
    assert pd.read_csv(out / "model_perf_x.csv")["F1"].tolist() == pytest.approx([0.96] * 4)
    # the recorded baseline is directly usable by the comparison
    assert eb.compare_with_baseline({"w1": 0.03, "w2": 0.02}, perf([0.96] * 4),
                                    str(out / "min_loss_dict_x.json"), str(out / "model_perf_x.csv")) == []


def test_write_baseline_without_runs_fails(tmp_path):
    with pytest.raises(eb.BaselineError, match="no recorded runs"):
        eb.write_baseline(str(tmp_path))


def test_record_run_never_overwrites(tmp_path):
    eb.record_run(str(tmp_path), {"w1": 0.1}, perf([0.9] * 4), run_id="same")
    with pytest.raises(eb.BaselineError):
        eb.record_run(str(tmp_path), {"w1": 0.1}, perf([0.9] * 4), run_id="same")


def test_cli_aggregate(tmp_path, capsys):
    eb.record_run(str(tmp_path), {"w1": 0.1}, perf([0.9] * 4), run_id="a")
    assert eb.main(["aggregate", str(tmp_path), "--loss-file", "l.json", "--perf-file", "p.csv"]) == 0
    assert (tmp_path / "l.json").is_file() and (tmp_path / "p.csv").is_file()
    assert "1 run(s)" in capsys.readouterr().out


def test_find_seeds_in_dc_train_params():
    dc = {"workers": [{"name": "w1", "train_params": {"seed": "42", "lr": 0.1}},
                      {"name": "w2", "train_params": '{"seed": 42, "lr": 0.1}'}]}
    assert eb.find_seeds(dc) == ["42"]


def test_environment_metadata_shape(tmp_path):
    (tmp_path / "build").mkdir()
    (tmp_path / "build" / "torch_env.sh").write_text('export TORCH_VERSION="2.5.1"\nexport TORCH_VARIANT="cpu"\n')
    meta = eb.collect_environment_metadata(str(tmp_path), None)
    assert set(meta) >= {"git_sha", "libtorch", "os", "arch", "otp", "seed", "python"}
    if "TORCH_VERSION" not in __import__("os").environ:
        assert meta["libtorch"] == {"version": "2.5.1", "variant": "cpu"}
    assert meta["git_sha"] is None  # not a git checkout


# ---------------------------------------------------------------------------
# experiment_flow_test.py helpers (the script only runs under __main__)
# ---------------------------------------------------------------------------
def test_flow_test_explicit_jsons(tmp_path, monkeypatch):
    import experiment_flow_test as flow_test
    for name in ("NERLNET_TEST_DC", "NERLNET_TEST_CONN", "NERLNET_TEST_EXP"):
        monkeypatch.delenv(name, raising=False)
    assert flow_test.explicit_jsons() is None
    files = []
    for name in ("dc", "conn", "exp"):
        path = tmp_path / f"{name}.json"
        path.write_text("{}")
        files.append(str(path))
    monkeypatch.setenv("NERLNET_TEST_DC", files[0])
    with pytest.raises(SystemExit, match="together"):
        flow_test.explicit_jsons()
    monkeypatch.setenv("NERLNET_TEST_CONN", files[1])
    monkeypatch.setenv("NERLNET_TEST_EXP", files[2])
    assert flow_test.explicit_jsons() == tuple(files)
    monkeypatch.setenv("NERLNET_TEST_EXP", str(tmp_path / "missing.json"))
    with pytest.raises(SystemExit, match="not found"):
        flow_test.explicit_jsons()


def test_flow_test_managed_mode_never_starts_nerlnet(monkeypatch):
    import experiment_flow_test as flow_test
    monkeypatch.setenv("NERLNET_TEST_MANAGED", "1")
    monkeypatch.setattr(flow_test, "start_nerlnet", lambda *a: pytest.fail("started NerlnetRun.sh in managed mode"))
    monkeypatch.setattr(flow_test, "stop_nerlnet", lambda *a: pytest.fail("stopped NerlnetRun.sh in managed mode"))
    monkeypatch.setattr(flow_test.time, "sleep", lambda s: pytest.fail("slept in managed mode"))

    class Boom(Exception):
        pass

    def fake_run_experiment(api, jsons):
        raise Boom()

    monkeypatch.setattr(flow_test, "ApiServer", lambda: object())
    monkeypatch.setattr(flow_test, "run_experiment", fake_run_experiment)
    with pytest.raises(Boom):
        flow_test.main()
