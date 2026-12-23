################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Stats correctness without a cluster: received / missed batches (epochs,
policies, workers without batches), confusion matrices of a single class
(always 2x2), loss time series (NaN padding, rolling smoothing) and the
per-link transport statistics (link.<peer>.<stat>).
"""

import json

import numpy as np
import pytest

pd = pytest.importorskip("pandas")

BATCH_SIZE = 10
NUM_OF_FEATURES = 3
NUM_OF_ROWS = 200


def import_or_skip(module_name):
    try:
        return __import__(module_name)
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")


class FakeNetworkComponents():
    """The parts of NetworkComponents used by ExperimentPhase / Stats"""
    def __init__(self, policies, epochs, workers=("w1", "w2")):
        self.routers, self.clients, self.workers = [], [], []
        self.sources = list(policies)
        self.sources_policy_dict = dict(policies)
        self.sourceEpochs = dict(epochs)
        self.map_worker_to_client = {}
        self.workers_names = list(workers)

    def get_client_name_by_worker_name(self, worker_name):
        return "c1"

    def get_workers_list(self):
        return self.workers_names

    def get_freq(self):
        return 5

    def get_batch_size(self):
        return BATCH_SIZE

    def get_num_of_sources(self):
        return len(self.sources)

    def get_source_epochs_dict(self):
        return self.sourceEpochs


@pytest.fixture
def single_class_csv(tmp_path):
    """3 features + one binary label that is 1 for every row (all one class)"""
    rng = np.random.default_rng(1)
    rows = np.hstack([rng.normal(size=(NUM_OF_ROWS, NUM_OF_FEATURES)).round(4), np.ones((NUM_OF_ROWS, 1), dtype=int)])
    path = tmp_path / "single_class.csv"
    pd.DataFrame(rows, columns=["a", "b", "c", "label"]).to_csv(path, header=True, index=False)
    return str(path)


@pytest.fixture
def results_dir(tmp_path, monkeypatch):
    stats_module = import_or_skip("stats")
    monkeypatch.setattr(stats_module, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    return stats_module


def build_flow(tmp_path, csv_path, phases, policies, epochs):
    experiment_flow = import_or_skip("experiment_flow")
    exp_flow = {"experimentName": "exp_stats", "experimentType": "classification", "batchSize": str(BATCH_SIZE),
                "csvFilePath": csv_path, "numOfFeatures": NUM_OF_FEATURES, "numOfLabels": 1,
                "headersNames": "label", "Phases": phases}
    path = tmp_path / "exp_stats.json"
    path.write_text(json.dumps(exp_flow))
    flow = experiment_flow.ExperimentFlow("exp_stats", BATCH_SIZE, FakeNetworkComponents(policies, epochs), temp_data_path=str(tmp_path / "temp"))
    flow.parse_experiment_flow_json(str(path))
    return flow


def piece(source, start, num_of_batches, workers):
    return {"sourceName": source, "startingSample": start, "numOfBatches": num_of_batches, "workers": workers, "nerltensorType": "float"}


def add_batches(phase, worker, source, batch_ids, value):
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker(worker)
    for batch_id in batch_ids:
        worker_db.create_batch(str(batch_id), source, np.full(BATCH_SIZE, value, dtype=float), 1.0, 0, float(batch_id))
    return worker_db


# ---------------------------------------------------------------------------
# prediction: confusion matrices
# ---------------------------------------------------------------------------
def test_single_class_confusion_matrix_is_2x2_and_workers_without_batches_are_skipped(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "predict", "phaseType": "prediction",
               "sourcePieces": [piece("s1", 0, 4, "w1,w2"), piece("s2", 100, 2, "w1")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0", "s2": "0"}, {"s1": 1, "s2": 1})
    phase = flow.get_exp_phase_list()[0]
    add_batches(phase, "w1", "s1", range(4), 0.9)  # every prediction is the (only) class
    add_batches(phase, "w1", "s2", range(2), 0.9)
    phase.get_nerl_model_db().get_client("c1").get_worker("w2")  # w2 received nothing

    stats = results_dir.Stats(phase)
    source_dict, worker_dict = stats.get_confusion_matrices()
    assert set(worker_dict) == {("w1", "label")}
    assert worker_dict[("w1", "label")].shape == (2, 2)
    assert worker_dict[("w1", "label")].tolist() == [[0, 0], [0, 60]]
    # the per-source matrices are not changed by the per-worker accumulation
    assert source_dict[("s1", "w1", "label")].tolist() == [[0, 0], [0, 40]]
    assert source_dict[("s2", "w1", "label")].tolist() == [[0, 0], [0, 20]]

    performance = stats.get_model_performence_stats(worker_dict)
    row = performance.iloc[0]
    assert (row["TP"], row["TN"], row["FP"], row["FN"]) == (60, 0, 0, 0)
    assert row["Accuracy"] == 1.0

    received = stats.get_recieved_batches()
    assert received == {"phase:predict,s1->w1": [0, 1, 2, 3], "phase:predict,s2->w1": [0, 1]}
    assert stats.get_missed_batches() == {"phase:predict,s1->w2": [0, 1, 2, 3]}


def test_all_predictions_wrong_single_class(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "predict", "phaseType": "prediction", "sourcePieces": [piece("s1", 0, 2, "w1")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0"}, {"s1": 1})
    phase = flow.get_exp_phase_list()[0]
    add_batches(phase, "w1", "s1", range(2), 0.1)
    _, worker_dict = results_dir.Stats(phase).get_confusion_matrices()
    assert worker_dict[("w1", "label")].tolist() == [[0, 0], [20, 0]]


# ---------------------------------------------------------------------------
# training: received / missed batches with epochs and policies
# ---------------------------------------------------------------------------
def test_missed_batches_policies_and_epochs(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "train", "phaseType": "training",
               "sourcePieces": [piece("s_random", 0, 2, "w1,w2"), piece("s_rr", 20, 2, "w1,w2"), piece("s_cast", 40, 2, "w1,w2")]}]
    policies = {"s_random": "2", "s_rr": 1, "s_cast": "0"}  # policies as strings or numbers
    epochs = {"s_random": "1", "s_rr": "2", "s_cast": 2}
    flow = build_flow(tmp_path, single_class_csv, phases, policies, epochs)
    phase = flow.get_exp_phase_list()[0]
    # round robin over 2 epochs: w1 gets 0,2 w2 gets 1,3 ; w2 missed batch 3
    add_batches(phase, "w1", "s_rr", [0, 2], 0.5)
    add_batches(phase, "w2", "s_rr", [1], 0.5)
    # casting over 2 epochs: every worker gets 0..3 ; w1 missed batch 1
    add_batches(phase, "w1", "s_cast", [0, 2, 3], 0.5)
    add_batches(phase, "w2", "s_cast", [0, 1, 2, 3], 0.5)
    stats = results_dir.Stats(phase)
    missed = stats.get_missed_batches()
    # the random source comes first and must not stop the check of the other sources
    assert missed == {"phase:train,s_rr->w2": [3], "phase:train,s_cast->w1": [1]}
    received = stats.get_recieved_batches()
    assert received["phase:train,s_cast->w2"] == [0, 1, 2, 3]  # batch ids of both epochs
    assert received["phase:train,s_rr->w1"] == [0, 2]
    assert "phase:train,s_random->w1" not in received


# ---------------------------------------------------------------------------
# training: loss time series
# ---------------------------------------------------------------------------
def test_loss_ts_nan_padding_and_rolling_smoothing(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "train", "phaseType": "training", "sourcePieces": [piece("s1", 0, 4, "w1,w2,w3")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0"}, {"s1": 1})
    phase = flow.get_exp_phase_list()[0]
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker("w1")
    for batch_id, loss in enumerate([4.0, 2.0, 6.0, 0.0]):
        worker_db.create_batch(str(batch_id), "s1", np.array([loss]), 1.0, 0, float(batch_id))
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker("w2")
    for batch_id, loss in enumerate([1.0, 3.0]):
        worker_db.create_batch(str(batch_id), "s1", np.array([loss]), 1.0, 0, float(batch_id))
    phase.get_nerl_model_db().get_client("c1").get_worker("w3")  # no batches at all

    stats = results_dir.Stats(phase)
    df = stats.get_loss_ts()
    assert list(df.columns) == ["w1", "w2", "w3"]
    assert all(dtype == float for dtype in df.dtypes)
    assert df["w1"].tolist() == [4.0, 2.0, 6.0, 0.0]
    assert df["w2"].tolist()[:2] == [1.0, 3.0] and df["w2"].isna().tolist() == [False, False, True, True]
    assert df["w3"].isna().all()
    assert stats.get_min_loss() == {"w1": 0.0, "w2": 1.0, "w3": pytest.approx(np.nan, nan_ok=True)}

    smoothed = stats.get_loss_ts(smoothing=True, smoothing_window=2)
    assert smoothed["w1"].tolist() == [4.0, 3.0, 4.0, 3.0]  # rolling mean, not the recursive average
    assert smoothed["w2"].tolist()[:2] == [1.0, 2.0] and smoothed["w2"].isna().tolist() == [False, False, True, True]
    assert stats.loss_ts_pd["w1"].tolist() == [4.0, 2.0, 6.0, 0.0]  # raw values are kept
    with pytest.raises(ValueError):
        stats.get_loss_ts(smoothing=True, smoothing_window=0)


# ---------------------------------------------------------------------------
# per-link statistics (link.<peer>.<stat>)
# ---------------------------------------------------------------------------
def test_parse_link_stats():
    stats_module = import_or_skip("stats")
    entities_stats = {
        "r1": {"messages_sent": 10, "link.c1.msgs_sent": 7, "link.c1.bytes_sent": 7000, "link.c1.dropped_loss": 1,
               "link.mainServer.msgs_sent": "3", "link.mainServer.send_us_total": 12.5, "link.c1.custom_stat": 2},
        "c1": {"link.r1.msgs_sent": 4, "link.r1.retries": 1},
        "s1": {"bytes_sent": 1},
        "link.bad": {"link.nostat": 1, "link.r1.failed": "x"},
    }
    df = stats_module.parse_link_stats(entities_stats)
    assert list(df.columns) == stats_module.LINK_STATS_COLUMNS + ["custom_stat"]
    assert [(row.entity, row.peer) for row in df.itertuples()] == [("c1", "r1"), ("r1", "c1"), ("r1", "mainServer")]
    rows = df.set_index(["entity", "peer"])
    assert rows.loc[("r1", "c1"), "msgs_sent"] == 7 and rows.loc[("r1", "c1"), "bytes_sent"] == 7000
    assert rows.loc[("r1", "c1"), "dropped_loss"] == 1 and rows.loc[("r1", "c1"), "custom_stat"] == 2
    assert rows.loc[("r1", "mainServer"), "msgs_sent"] == 3 and rows.loc[("r1", "mainServer"), "send_us_total"] == 12.5
    assert rows.loc[("c1", "r1"), "retries"] == 1 and rows.loc[("c1", "r1"), "queue_max"] == 0  # missing stats are 0

    empty = stats_module.parse_link_stats({})
    assert empty.empty and list(empty.columns) == stats_module.LINK_STATS_COLUMNS


def test_stats_get_link_stats(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "train", "phaseType": "training", "sourcePieces": [piece("s1", 0, 1, "w1")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0"}, {"s1": 1})
    phase = flow.get_exp_phase_list()[0]
    stats = results_dir.Stats(phase)
    assert stats.get_link_stats().empty  # nothing kept by the communication DB
    df = stats.get_link_stats({"r1": {"link.c1.msgs_sent": 2}})
    assert df[["entity", "peer", "msgs_sent"]].values.tolist() == [["r1", "c1", 2]]
    phase.get_nerl_comm_db().raw_entities_stats = {"r2": {"link.r1.failed": 5}}
    assert stats.get_link_stats()["failed"].tolist() == [5]


# ---------------------------------------------------------------------------
# router statistics (router.<stat>, ttl_expired) and routes (route.<dest>.<hop>)
# ---------------------------------------------------------------------------
def test_link_stats_include_routing_columns():
    stats_module = import_or_skip("stats")
    df = stats_module.parse_link_stats({"r1": {"link.r2.down": 1, "link.r2.down_events": 2, "link.r2.detoured": 7,
                                               "link.c1.dropped_head": 3, "link.c1.dropped_stale": "4"}})
    for column in ["down", "down_events", "dropped_head", "dropped_stale", "detoured"]:
        assert column in stats_module.LINK_STATS_COLUMNS and column in df.columns
    rows = df.set_index(["entity", "peer"])
    assert rows.loc[("r1", "r2"), "down"] == 1 and rows.loc[("r1", "r2"), "detoured"] == 7
    assert rows.loc[("r1", "c1"), "dropped_stale"] == 4 and rows.loc[("r1", "c1"), "down"] == 0


def test_parse_router_stats():
    stats_module = import_or_skip("stats")
    entities_stats = {
        "r2": {"router.policy": 1, "router.forwarded": "120", "router.no_route": 0, "ttl_expired": 2,
               "router.custom": 5, "link.r1.msgs_sent": 9},
        "r1": {"router.policy": 0, "router.forwarded": 30, "router.detours": "x"},
        "c1": {"ttl_expired": 1, "messages_sent": 4},   # not a forwarding entity: no row
        "s1": "not a dict",
    }
    df = stats_module.parse_router_stats(entities_stats)
    assert list(df.columns) == stats_module.ROUTER_STATS_COLUMNS + ["custom"]
    assert df["entity"].tolist() == ["r1", "r2"]
    rows = df.set_index("entity")
    assert rows.loc["r2", "policy"] == 1 and rows.loc["r2", "forwarded"] == 120 and rows.loc["r2", "ttl_expired"] == 2
    assert rows.loc["r2", "custom"] == 5 and rows.loc["r1", "custom"] == 0
    assert rows.loc["r1", "detours"] == 0  # non numeric value ignored, missing stats are 0
    assert rows.loc["r1", "failover_coverage_pct"] == 0
    empty = stats_module.parse_router_stats({"r1": {"messages_sent": 1}})
    assert empty.empty and list(empty.columns) == stats_module.ROUTER_STATS_COLUMNS


def test_parse_route_stats():
    stats_module = import_or_skip("stats")
    entities_stats = {
        "r2": {"route.c2.r1": 40, "route.r4.r3": "12", "route.mainServer.r1": 3, "router.policy": 1},
        "r1": {"route.c2.r4": 40, "route.bad": 1, "route.c1.r2": "many"},
    }
    df = stats_module.parse_route_stats(entities_stats)
    assert list(df.columns) == stats_module.ROUTE_STATS_COLUMNS
    assert df.values.tolist() == [["r1", "c2", "r4", 40], ["r2", "c2", "r1", 40], ["r2", "mainServer", "r1", 3],
                                  ["r2", "r4", "r3", 12]]
    assert stats_module.parse_route_stats({}).empty


def test_stats_get_router_and_route_stats(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "train", "phaseType": "training", "sourcePieces": [piece("s1", 0, 1, "w1")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0"}, {"s1": 1})
    phase = flow.get_exp_phase_list()[0]
    stats = results_dir.Stats(phase)
    assert stats.get_router_stats().empty and stats.get_route_stats().empty
    phase.get_nerl_comm_db().raw_entities_stats = {"r2": {"router.forwarded": 5, "route.c2.r1": 5}}
    assert stats.get_router_stats()["forwarded"].tolist() == [5]
    assert stats.get_route_stats()[["dest", "hop", "messages"]].values.tolist() == [["c2", "r1", 5]]
    assert stats.get_route_stats({"r3": {"route.c1.c1": 1}})["entity"].tolist() == ["r3"]


def test_stats_aec_labels_of_csv_with_header_row(tmp_path):
    """The labels of a piece are its data rows: the header row is not counted as row 0."""
    nerl_csv_dataset_db = import_or_skip("nerl_csv_dataset_db")
    stats_aec = import_or_skip("stats_aec")
    csv_path = tmp_path / "data.csv"
    rows = ["f1,f2,label"] + [f"{i}.0,{i}.5,{i % 2}" for i in range(8)]
    csv_path.write_text("\n".join(rows) + "\n")
    dataset = nerl_csv_dataset_db.CsvDataSet(str(csv_path), str(tmp_path), 2, 2, 1, ["label"], "autoencoder")
    assert dataset.get_has_header_row()
    piece = dataset.generate_source_piece_ds("s1", 2, "training", 2, 2, "float")  # data rows 2..5
    expected = [float(i % 2) for i in range(2, 6)]
    aec = stats_aec.StatsAEC.__new__(stats_aec.StatsAEC)
    aec.csv_path = str(csv_path)
    aec.source_pieces = [piece]
    labels = aec.get_labels()["s1"]
    assert labels["Label"].astype(float).tolist() == expected
    assert list(labels.index) == [0, 1, 2, 3]  # positional (plot_errors uses .iloc)
