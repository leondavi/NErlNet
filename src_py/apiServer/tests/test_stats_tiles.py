################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
StatsTiles (legacy distributedSystemType 7 "tiles"): the predictions of the workers of a
distributed token are combined per sample (hard majority vote per class or soft voting) and
compared with the labels. Reference values are computed by hand / numpy from the synthetic
predictions below.
"""

import json

import numpy as np
import pytest

pd = pytest.importorskip("pandas")

BATCH_SIZE = 4
NUM_OF_FEATURES = 2
CLASSES = ["c0", "c1", "c2"]
NUM_OF_ROWS = 400


def import_or_skip(module_name):
    try:
        return __import__(module_name)
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")


class FakeNetworkComponents():
    def __init__(self, sources, workers):
        self.routers, self.clients, self.workers = [], [], []
        self.sources = list(sources)
        self.sources_policy_dict = {s: "0" for s in sources}
        self.sourceEpochs = {s: 1 for s in sources}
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


LABELS = np.array([0, 1, 2, 0, 1, 2, 2, 1])   # classes of the 8 samples of every stream (2 batches)


@pytest.fixture
def csv_path(tmp_path):
    """features + one-hot labels; the labels repeat LABELS every 8 rows so every stream piece sees LABELS"""
    classes = np.resize(LABELS, NUM_OF_ROWS)
    rows = np.hstack([np.zeros((NUM_OF_ROWS, NUM_OF_FEATURES)), np.eye(3, dtype=int)[classes]])
    path = tmp_path / "tiles.csv"
    pd.DataFrame(rows, columns=["f0", "f1"] + CLASSES).to_csv(path, header=True, index=False)
    return str(path)


@pytest.fixture
def stats_module(tmp_path, monkeypatch):
    module = import_or_skip("statsTiles")
    monkeypatch.setattr(module, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    stats = import_or_skip("stats")
    monkeypatch.setattr(stats, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    return module


def build_phase(tmp_path, csv_path, pieces, workers):
    experiment_flow = import_or_skip("experiment_flow")
    sources = [p["sourceName"] for p in pieces]
    exp_flow = {"experimentName": "exp_tiles", "experimentType": "classification", "batchSize": str(BATCH_SIZE),
                "csvFilePath": csv_path, "numOfFeatures": NUM_OF_FEATURES, "numOfLabels": 3,
                "headersNames": ",".join(CLASSES),
                "Phases": [{"phaseName": "predict", "phaseType": "prediction", "sourcePieces": pieces}]}
    path = tmp_path / "exp_tiles.json"
    path.write_text(json.dumps(exp_flow))
    flow = experiment_flow.ExperimentFlow("exp_tiles", BATCH_SIZE, FakeNetworkComponents(sources, workers),
                                          temp_data_path=str(tmp_path / "temp"))
    flow.parse_experiment_flow_json(str(path))
    return flow.get_exp_phase_list()[0]


def piece(source, start, workers, num_of_batches=2):
    return {"sourceName": source, "startingSample": str(start), "numOfBatches": str(num_of_batches),
            "workers": workers, "nerltensorType": "float"}


def one_hot_probs(classes, confidence=0.8):
    probs = np.full((len(classes), 3), (1 - confidence) / 2)
    probs[np.arange(len(classes)), classes] = confidence
    return probs


def add_predictions(phase, worker, source, token, predicted_classes, batches=(0, 1), confidence=0.8):
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker(worker)
    probs = one_hot_probs(np.asarray(predicted_classes), confidence)
    for batch_id in batches:
        rows = probs[batch_id * BATCH_SIZE:(batch_id + 1) * BATCH_SIZE]
        worker_db.create_batch(str(batch_id), source, rows.flatten(), 1.0, token, float(batch_id))


def reference_majority(per_worker_classes, labels):
    """per class one vs rest: predicted when a strict majority of the workers predicted it"""
    votes = np.stack([np.eye(3, dtype=int)[c] for c in per_worker_classes]).sum(axis=0)
    predicted = votes * 2 > len(per_worker_classes)
    matrices = {}
    for k, name in enumerate(CLASSES):
        actual = labels == k
        pred = predicted[:, k]
        matrices[name] = [[int((~actual & ~pred).sum()), int((~actual & pred).sum())],
                          [int((actual & ~pred).sum()), int((actual & pred).sum())]]
    return matrices


# three tile workers of token t: w1 and w2 right, w3 wrong on samples 1, 4 and 6
W1 = LABELS.copy()
W2 = np.array([0, 1, 2, 0, 0, 2, 2, 1])
W3 = np.array([1, 0, 2, 0, 0, 2, 1, 1])


def test_legacy_source_names_majority_vote(tmp_path, csv_path, stats_module):
    # legacy naming s<tile>_<stream>: tile k of stream 0 comes from source s<k>_0
    pieces = [piece("s1_0", 0, "w1"), piece("s2_0", 8, "w2"), piece("s3_0", 16, "w3")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2", "w3"])
    for worker, source, classes in (("w1", "s1_0", W1), ("w2", "s2_0", W2), ("w3", "s3_0", W3)):
        add_predictions(phase, worker, source, "t", classes)
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices()
    expected = reference_majority([W1, W2, W3], LABELS)
    assert {k[1]: v.tolist() for k, v in matrices.items()} == expected


def test_two_streams_are_not_counted_twice(tmp_path, csv_path, stats_module):
    # two image streams (0 and 1), each cut in 2 tiles: every sample must be counted once
    pieces = [piece("s1_0", 0, "w1"), piece("s2_0", 8, "w2"), piece("s1_1", 16, "w1"), piece("s2_1", 24, "w2")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2"])
    for worker, source in (("w1", "s1_0"), ("w2", "s2_0"), ("w1", "s1_1"), ("w2", "s2_1")):
        add_predictions(phase, worker, source, "t", LABELS)
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices()
    total = sum(int(m.sum()) for (token, name), m in matrices.items() if name == "c0")
    assert total == 16                                   # 2 streams x 8 samples
    assert matrices[("t", "c0")].tolist() == [[2 * 6, 0], [0, 2 * 2]]   # class c0: 2 of the 8 samples per stream


def test_descriptive_source_names_are_one_stream(tmp_path, csv_path, stats_module):
    # sources named source_1.. (no s<tile>_<stream> convention): the token's tiles form one stream
    pieces = [piece("source_1", 0, "w1"), piece("source_2", 8, "w2"), piece("source_3", 16, "w3")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2", "w3"])
    for worker, source, classes in (("w1", "source_1", W1), ("w2", "source_2", W2), ("w3", "source_3", W3)):
        add_predictions(phase, worker, source, "t", classes)
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices()
    assert {k[1]: v.tolist() for k, v in matrices.items()} == reference_majority([W1, W2, W3], LABELS)
    # explicit grouping of the sources gives the same answer
    _, grouped = stats_module.StatsTiles(phase).get_confusion_matrices_tiles(
        source_groups={"source_1": "img", "source_2": "img", "source_3": "img"})
    assert {k[1]: v.tolist() for k, v in grouped.items()} == reference_majority([W1, W2, W3], LABELS)


def test_source_names_without_underscore(tmp_path, csv_path, stats_module):
    pieces = [piece("s1", 0, "w1"), piece("s2", 8, "w2")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2"])
    add_predictions(phase, "w1", "s1", "t", W1)
    add_predictions(phase, "w2", "s2", "t", W1)
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices()
    assert matrices[("t", "c2")].tolist() == [[5, 0], [0, 3]]


def test_missing_first_batch_keeps_later_batches(tmp_path, csv_path, stats_module):
    # w2 missed batch 0: batch 1 must still be voted by both workers, batch 0 by w1 alone
    pieces = [piece("s1_0", 0, "w1"), piece("s2_0", 8, "w2")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2"])
    add_predictions(phase, "w1", "s1_0", "t", LABELS)
    wrong = (LABELS + 1) % 3
    add_predictions(phase, "w2", "s2_0", "t", wrong, batches=(1,))
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices()
    # batch 0 (samples 0-3): w1 alone, all right; batch 1 (samples 4-7): 1 vote of 2 per class, no majority
    expected = reference_majority([LABELS[:4]], LABELS[:4])
    batch1 = reference_majority([LABELS[4:], wrong[4:]], LABELS[4:])
    for name in CLASSES:
        assert matrices[("t", name)].tolist() == (np.array(expected[name]) + np.array(batch1[name])).tolist()


def test_soft_voting(tmp_path, csv_path, stats_module):
    pieces = [piece("s1_0", 0, "w1"), piece("s2_0", 8, "w2"), piece("s3_0", 16, "w3")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2", "w3"])
    # w3 is very confident and wrong on sample 1, w1/w2 mildly right: soft voting follows w3 there
    add_predictions(phase, "w1", "s1_0", "t", W1, confidence=0.4)
    add_predictions(phase, "w2", "s2_0", "t", W1, confidence=0.4)
    w3 = W1.copy(); w3[1] = 0
    add_predictions(phase, "w3", "s3_0", "t", w3, confidence=0.99)
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices_tiles_new()
    probs = one_hot_probs(W1, 0.4) * 2 + one_hot_probs(w3, 0.99)
    predicted = probs.argmax(axis=1)
    assert predicted[1] == 0
    for k, name in enumerate(CLASSES):
        actual, pred = LABELS == k, predicted == k
        assert matrices[("t", name)].tolist() == [[int((~actual & ~pred).sum()), int((~actual & pred).sum())],
                                                  [int((actual & ~pred).sum()), int((actual & pred).sum())]]


def test_plot_with_a_single_token(tmp_path, csv_path, stats_module, monkeypatch):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    monkeypatch.setattr(plt, "show", lambda *a, **k: None)
    pieces = [piece("s1_0", 0, "w1"), piece("s2_0", 8, "w2")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2"])
    add_predictions(phase, "w1", "s1_0", "t", LABELS)
    add_predictions(phase, "w2", "s2_0", "t", LABELS)
    _, matrices = stats_module.StatsTiles(phase).get_confusion_matrices_tiles(plot=True)   # one row of axes
    assert len(matrices) == 3
    perf = stats_module.StatsTiles(phase).get_model_performence_stats_tiles(matrices)
    assert perf["Accuracy"].tolist() == [1.0, 1.0, 1.0]


def test_fuser_predictions_are_in_the_stats(tmp_path, csv_path, results_dir_stats):
    # fusion: the source sends to the members; the fuser reports the fused prediction of every
    # batch under the same source name although it is not a target of the source piece
    pieces = [piece("source_1", 0, "m1,m2")]
    phase = build_phase(tmp_path, csv_path, pieces, ["m1", "m2", "f"])
    add_predictions(phase, "m1", "source_1", "tok", W2)
    add_predictions(phase, "m2", "source_1", "tok", W3)
    add_predictions(phase, "f", "source_1", "tok", LABELS)
    stats = results_dir_stats.Stats(phase)
    _, matrices = stats.get_confusion_matrices()
    assert {w for (w, _c) in matrices} == {"m1", "m2", "f"}
    accuracy = results_dir_stats.accuracy_per_worker(matrices)
    assert accuracy["f"] == 1.0
    assert accuracy["m1"] == pytest.approx(np.mean(W2 == LABELS))
    assert stats.get_recieved_batches()["phase:predict,source_1->f"] == [0, 1]
    assert stats.get_missed_batches() == {}


@pytest.fixture
def results_dir_stats(tmp_path, monkeypatch):
    stats = import_or_skip("stats")
    monkeypatch.setattr(stats, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    return stats


def test_tiles_performance_class_absent_from_labels(tmp_path, csv_path, stats_module):
    # same conventions as Stats.get_model_performence_stats (scikit-learn balanced_accuracy_score)
    tiles_stats = object.__new__(stats_module.StatsTiles)
    tiles_stats.experiment_flow_type = "classification"
    perf = tiles_stats.get_model_performence_stats_tiles({("t", "c9"): np.array([[8, 0], [0, 0]])})
    row = perf.iloc[0]
    assert row["Balanced Accuracy"] == 1.0 and row["Informedness"] == 1.0 and row["Accuracy"] == 1.0


def test_soft_voting_uses_the_fixed_implementation(tmp_path, csv_path, stats_module):
    # a stale second definition of get_confusion_matrices_tiles_new used to shadow the fixed one:
    # it took no source_groups / threshold and mis-grouped descriptive source names
    pieces = [piece("source_1", 0, "w1"), piece("source_2", 8, "w2"), piece("source_3", 16, "w3")]
    phase = build_phase(tmp_path, csv_path, pieces, ["w1", "w2", "w3"])
    for worker, source, classes in (("w1", "source_1", W1), ("w2", "source_2", W2), ("w3", "source_3", W3)):
        add_predictions(phase, worker, source, "t", classes)
    tiles = stats_module.StatsTiles(phase)
    _, plain = tiles.get_confusion_matrices_tiles_new()
    _, grouped = tiles.get_confusion_matrices_tiles_new(
        source_groups={"source_1": "img", "source_2": "img", "source_3": "img"}, threshold=0.5)
    probs = sum(one_hot_probs(c) for c in (W1, W2, W3))
    predicted = probs.argmax(axis=1)
    for matrices in (plain, grouped):
        for k, name in enumerate(CLASSES):
            actual, pred = LABELS == k, predicted == k
            assert matrices[("t", name)].tolist() == [[int((~actual & ~pred).sum()), int((~actual & pred).sum())],
                                                      [int((actual & ~pred).sum()), int((actual & pred).sum())]]
