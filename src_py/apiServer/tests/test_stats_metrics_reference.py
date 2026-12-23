################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Prediction metrics of Stats checked against scikit-learn on synthetic data with
known answers: per-class (one-vs-rest) confusion matrices of a multi-class model,
sample-level accuracy per worker, balanced accuracy of a class that is absent from
the labels, NaN predictions, labels without a class, predictions written into
integer label columns, the decision threshold of single-output models, and the
experiment summary that aggregates them.
"""

import json

import numpy as np
import pytest

pd = pytest.importorskip("pandas")
sk_metrics = pytest.importorskip("sklearn.metrics")

BATCH_SIZE = 10
NUM_OF_FEATURES = 2


def import_or_skip(module_name):
    try:
        return __import__(module_name)
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")


class FakeNetworkComponents():
    def __init__(self, sources, workers=("w1", "w2")):
        self.routers, self.clients, self.workers = [], [], []
        self.sources = list(sources)
        self.sources_policy_dict = {source: "0" for source in sources}
        self.sourceEpochs = {source: 1 for source in sources}
        self.map_worker_to_client = {worker: "c1" for worker in workers}
        self.workers_names = list(workers)

    def get_client_name_by_worker_name(self, worker_name):
        return "c1"

    def get_map_worker_to_client(self):
        return self.map_worker_to_client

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
def stats_module(tmp_path, monkeypatch):
    stats_module = import_or_skip("stats")
    monkeypatch.setattr(stats_module, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    return stats_module


def write_csv(tmp_path, labels, name="data.csv", label_names=None):
    """features are random, labels is a (rows, num_of_labels) array"""
    labels = np.asarray(labels)
    if labels.ndim == 1:
        labels = labels.reshape(-1, 1)
    rng = np.random.default_rng(7)
    features = rng.normal(size=(labels.shape[0], NUM_OF_FEATURES)).round(4)
    label_names = label_names or [f"c{i}" for i in range(labels.shape[1])]
    df = pd.DataFrame(features, columns=[f"f{i}" for i in range(NUM_OF_FEATURES)])
    for i, label_name in enumerate(label_names):
        df[label_name] = labels[:, i]
    path = tmp_path / name
    df.to_csv(path, header=True, index=False)
    return str(path), label_names


def build_phase(tmp_path, csv_path, label_names, pieces, nerltensor_type="float", workers=("w1", "w2")):
    experiment_flow = import_or_skip("experiment_flow")
    exp_flow = {"experimentName": "exp_metrics", "experimentType": "classification", "batchSize": str(BATCH_SIZE),
                "csvFilePath": csv_path, "numOfFeatures": NUM_OF_FEATURES, "numOfLabels": len(label_names),
                "headersNames": ",".join(label_names),
                "Phases": [{"phaseName": "predict", "phaseType": "prediction",
                            "sourcePieces": [{"sourceName": source, "startingSample": start, "numOfBatches": num_of_batches,
                                              "workers": targets, "nerltensorType": nerltensor_type}
                                             for source, start, num_of_batches, targets in pieces]}]}
    path = tmp_path / "exp_metrics.json"
    path.write_text(json.dumps(exp_flow))
    flow = experiment_flow.ExperimentFlow("exp_metrics", BATCH_SIZE, FakeNetworkComponents([p[0] for p in pieces], workers),
                                          temp_data_path=str(tmp_path / "temp"))
    flow.parse_experiment_flow_json(str(path))
    return flow.get_exp_phase_list()[0]


def store_predictions(phase, worker, source, predictions, batch_ids=None):
    """predictions: (rows, num_of_labels) array of one source piece, stored batch by batch (out of order)"""
    predictions = np.asarray(predictions, dtype=float)
    if predictions.ndim == 1:
        predictions = predictions.reshape(-1, 1)
    num_of_batches = predictions.shape[0] // BATCH_SIZE
    batch_ids = list(range(num_of_batches)) if batch_ids is None else list(batch_ids)
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker(worker)
    for batch_id in reversed(batch_ids):  # arrival order must not matter
        rows = predictions[batch_id * BATCH_SIZE:(batch_id + 1) * BATCH_SIZE]
        worker_db.create_batch(str(batch_id), source, rows.reshape(BATCH_SIZE, -1, 1), 1.0, 0, float(100 - batch_id))


def one_hot(indices, num_of_classes):
    out = np.zeros((len(indices), num_of_classes), dtype=int)
    out[np.arange(len(indices)), indices] = 1
    return out


def scores_of(indices, num_of_classes, rng):
    """softmax-like scores whose argmax is indices"""
    scores = rng.uniform(0.0, 0.3, size=(len(indices), num_of_classes))
    scores[np.arange(len(indices)), indices] = 0.9
    return scores


# ---------------------------------------------------------------------------
# multi-class: per-class matrices and metrics against scikit-learn
# ---------------------------------------------------------------------------
def test_multiclass_matrices_and_metrics_match_sklearn(tmp_path, stats_module):
    rng = np.random.default_rng(3)
    num_of_classes = 3
    y_true = rng.integers(0, num_of_classes, size=40)
    y_pred = y_true.copy()
    y_pred[rng.choice(40, size=12, replace=False)] = rng.integers(0, num_of_classes, size=12)
    csv_path, names = write_csv(tmp_path, one_hot(y_true, num_of_classes))
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 4, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", scores_of(y_pred, num_of_classes, rng))

    stats = stats_module.Stats(phase)
    _, worker_dict = stats.get_confusion_matrices()
    reference = sk_metrics.multilabel_confusion_matrix(y_true, y_pred, labels=list(range(num_of_classes)))
    for class_index, class_name in enumerate(names):
        assert worker_dict[("w1", class_name)].tolist() == reference[class_index].tolist()

    performance = stats.get_model_performence_stats(worker_dict).set_index("Class")
    precision = sk_metrics.precision_score(y_true, y_pred, average=None, zero_division=0)
    recall = sk_metrics.recall_score(y_true, y_pred, average=None, zero_division=0)
    f1 = sk_metrics.f1_score(y_true, y_pred, average=None, zero_division=0)
    for class_index, class_name in enumerate(names):
        row = performance.loc[class_name]
        binary_true, binary_pred = (y_true == class_index), (y_pred == class_index)
        assert row["Precision"] == pytest.approx(precision[class_index])
        assert row["Recall"] == pytest.approx(recall[class_index])
        assert row["F1"] == pytest.approx(f1[class_index])
        assert row["Accuracy"] == pytest.approx(sk_metrics.accuracy_score(binary_true, binary_pred))  # one-vs-rest
        assert row["Balanced Accuracy"] == pytest.approx(sk_metrics.balanced_accuracy_score(binary_true, binary_pred))

    # sample-level accuracy: share of correctly classified samples (not the one-vs-rest mean)
    accuracy = stats.get_accuracy_per_worker(worker_dict)
    assert accuracy["w1"] == pytest.approx(sk_metrics.accuracy_score(y_true, y_pred))
    assert accuracy["w1"] < performance["Accuracy"].mean()


def test_class_index_labels_with_one_output_per_class(tmp_path, stats_module):
    """one label column holding the class index (cross_entropy / nll targets) and K model outputs"""
    rng = np.random.default_rng(29)
    y_true = rng.integers(0, 4, size=20)
    y_pred = y_true.copy()
    y_pred[:5] = (y_pred[:5] + 1) % 4
    csv_path, names = write_csv(tmp_path, y_true, label_names=["digit"])
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", scores_of(y_pred, 4, rng))
    stats = stats_module.Stats(phase)
    _, worker_dict = stats.get_confusion_matrices()
    reference = sk_metrics.multilabel_confusion_matrix(y_true, y_pred, labels=[0, 1, 2, 3])
    assert sorted(class_name for _, class_name in worker_dict) == ["0", "1", "2", "3"]
    for class_index in range(4):
        assert worker_dict[("w1", str(class_index))].tolist() == reference[class_index].tolist()
    assert stats.get_accuracy_per_worker(worker_dict)["w1"] == pytest.approx(sk_metrics.accuracy_score(y_true, y_pred))


def test_binary_accuracy_per_worker_counts_true_negatives(tmp_path, stats_module):
    y_true = np.array([1] * 12 + [0] * 8)
    y_prob = np.array([0.9] * 9 + [0.1] * 3 + [0.2] * 6 + [0.8] * 2)  # TP 9, FN 3, TN 6, FP 2
    csv_path, names = write_csv(tmp_path, y_true, label_names=["label"])
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", y_prob)
    stats = stats_module.Stats(phase)
    _, worker_dict = stats.get_confusion_matrices()
    assert worker_dict[("w1", "label")].tolist() == [[6, 2], [3, 9]]
    accuracy = stats.get_accuracy_per_worker(worker_dict)
    assert accuracy["w1"] == pytest.approx(15 / 20)  # (TP + TN) / N, not the recall 9 / 12


def test_class_absent_from_labels_and_never_predicted(tmp_path, stats_module):
    """class c2 never occurs: balanced accuracy follows scikit-learn (only the classes present count)"""
    rng = np.random.default_rng(5)
    y_true = np.array([0, 1] * 10)
    y_pred = y_true.copy()
    y_pred[:4] = 1 - y_pred[:4]
    csv_path, names = write_csv(tmp_path, one_hot(y_true, 3))
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", scores_of(y_pred, 3, rng))
    stats = stats_module.Stats(phase)
    _, worker_dict = stats.get_confusion_matrices()
    assert worker_dict[("w1", "c2")].tolist() == [[20, 0], [0, 0]]
    row = stats.get_model_performence_stats(worker_dict).set_index("Class").loc["c2"]
    assert (row["Precision"], row["Recall"], row["F1"]) == (0, 0, 0)  # zero_division=0
    with pytest.warns(UserWarning):  # scikit-learn warns that only one class is present
        reference = sk_metrics.balanced_accuracy_score(y_true == 2, y_pred == 2)
    assert reference == 1.0
    assert row["Balanced Accuracy"] == pytest.approx(reference)
    assert row["Informedness"] == pytest.approx(2 * reference - 1)
    assert stats.get_accuracy_per_worker(worker_dict)["w1"] == pytest.approx(16 / 20)


def test_nan_predictions_count_as_wrong_and_do_not_break_the_matrices(tmp_path, stats_module):
    rng = np.random.default_rng(11)
    y_true = np.array([0, 1, 2, 1] * 5)
    scores = scores_of(y_true, 3, rng)
    scores[0:10] = np.nan  # a diverged model: the whole first batch is NaN
    csv_path, names = write_csv(tmp_path, one_hot(y_true, 3))
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", scores)
    stats = stats_module.Stats(phase)
    _, worker_dict = stats.get_confusion_matrices()
    total_tp = sum(worker_dict[("w1", name)][1][1] for name in names)
    total_fn = sum(worker_dict[("w1", name)][1][0] for name in names)
    total_fp = sum(worker_dict[("w1", name)][0][1] for name in names)
    assert (total_tp, total_fn, total_fp) == (10, 10, 0)  # NaN rows predict no class
    assert stats.get_accuracy_per_worker(worker_dict)["w1"] == pytest.approx(0.5)


def test_label_rows_without_a_class_are_not_counted_as_class_zero(tmp_path, stats_module):
    rng = np.random.default_rng(13)
    y_true = np.array([0, 1, 2, 1] * 5)
    labels = one_hot(y_true, 3)
    labels[[3, 7]] = 0  # two rows without any class
    scores = scores_of(y_true, 3, rng)
    csv_path, names = write_csv(tmp_path, labels)
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", scores)
    _, worker_dict = stats_module.Stats(phase).get_confusion_matrices()
    # rows 3 and 7 (true class 1 in y_true) are predicted as class 1: false positives, not class 0 positives
    assert worker_dict[("w1", "c0")].tolist() == [[15, 0], [0, 5]]
    assert worker_dict[("w1", "c1")].tolist() == [[10, 2], [0, 8]]


def test_double_predictions_into_integer_label_columns(tmp_path, stats_module):
    """nerltensorType double: predictions are written next to integer labels without truncation or warnings"""
    y_true = np.array([1, 0] * 10)
    y_prob = np.where(y_true == 1, 0.7, 0.3)
    csv_path, names = write_csv(tmp_path, y_true, label_names=["label"])
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], nerltensor_type="double", workers=("w1",))
    store_predictions(phase, "w1", "s1", y_prob)
    import warnings
    with warnings.catch_warnings():
        warnings.simplefilter("error", FutureWarning)
        _, worker_dict = stats_module.Stats(phase).get_confusion_matrices()
    assert worker_dict[("w1", "label")].tolist() == [[10, 0], [0, 10]]


def test_threshold_of_single_output_models(tmp_path, stats_module):
    """a model trained with bce_logits outputs logits: its decision threshold is 0, not 0.5"""
    y_true = np.array([1, 0] * 10)
    logits = np.where(y_true == 1, 0.3, -0.3)  # sigmoid(0.3) = 0.57 -> class 1
    csv_path, names = write_csv(tmp_path, y_true, label_names=["label"])
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1")], workers=("w1",))
    store_predictions(phase, "w1", "s1", logits)
    stats = stats_module.Stats(phase)
    _, default_dict = stats.get_confusion_matrices()
    assert default_dict[("w1", "label")].tolist() == [[10, 0], [10, 0]]  # 0.5 on logits: every sample is class 0
    _, logits_dict = stats.get_confusion_matrices(threshold=0.0)
    assert logits_dict[("w1", "label")].tolist() == [[10, 0], [0, 10]]


# ---------------------------------------------------------------------------
# experiment summary
# ---------------------------------------------------------------------------
def test_summary_accuracy_is_the_share_of_correct_samples(tmp_path, stats_module):
    exp_summary = import_or_skip("exp_summary")
    rng = np.random.default_rng(17)
    y_true = np.array([0, 1, 2, 2] * 5)
    pred_w1 = y_true.copy()                 # 100 % right
    pred_w2 = (y_true + 1) % 3              # always wrong
    pred_w2[:10] = y_true[:10]              # 50 % right
    csv_path, names = write_csv(tmp_path, one_hot(y_true, 3))
    phase = build_phase(tmp_path, csv_path, names, [("s1", 0, 2, "w1,w2")])
    store_predictions(phase, "w1", "s1", scores_of(pred_w1, 3, rng))
    store_predictions(phase, "w2", "s1", scores_of(pred_w2, 3, rng))
    stats = stats_module.Stats(phase)
    summary = exp_summary.ExperimentSummary([stats])
    aggregates = summary.get_model_performance_aggregates(stats)
    assert aggregates["min_accuracy"] == pytest.approx(0.5)
    assert aggregates["avg_accuracy"] == pytest.approx(0.75)
    f1_w2 = sk_metrics.f1_score(y_true, pred_w2, average=None, zero_division=0)
    f1_all = np.concatenate([np.ones(3), f1_w2])  # macro over (worker, class)
    assert aggregates["min_f1"] == pytest.approx(f1_all.min())
    assert aggregates["avg_f1"] == pytest.approx(f1_all.mean())


def test_summary_metrics_are_nan_when_they_cannot_be_computed(tmp_path, stats_module):
    exp_summary = import_or_skip("exp_summary")

    class BrokenStats():
        workers_list = ["w1"]

        def get_confusion_matrices(self):
            raise RuntimeError("labels file is missing")

    aggregates = exp_summary.ExperimentSummary([BrokenStats()]).get_model_performance_aggregates(BrokenStats())
    assert all(np.isnan(value) for value in aggregates.values())  # unknown, not an accuracy of 0


def test_summary_headers_match_the_row_keys():
    exp_summary = import_or_skip("exp_summary")
    summary = exp_summary.ExperimentSummary.__new__(exp_summary.ExperimentSummary)
    assert "Samples/Second" in summary.summary_headers()
    assert "Batches/Second" not in summary.summary_headers()


# ---------------------------------------------------------------------------
# regression experiments
# ---------------------------------------------------------------------------
def build_regression_phase(tmp_path, labels, phase_type, workers=("w1",)):
    experiment_flow = import_or_skip("experiment_flow")
    csv_path, names = write_csv(tmp_path, labels, label_names=["y0", "y1"])
    exp_flow = {"experimentName": "exp_reg", "experimentType": "regression", "batchSize": str(BATCH_SIZE),
                "csvFilePath": csv_path, "numOfFeatures": NUM_OF_FEATURES, "numOfLabels": 2, "headersNames": "y0,y1",
                "Phases": [{"phaseName": phase_type, "phaseType": phase_type,
                            "sourcePieces": [{"sourceName": "s1", "startingSample": 0, "numOfBatches": 2,
                                              "workers": ",".join(workers), "nerltensorType": "float"}]}]}
    path = tmp_path / "exp_reg.json"
    path.write_text(json.dumps(exp_flow))
    flow = experiment_flow.ExperimentFlow("exp_reg", BATCH_SIZE, FakeNetworkComponents(["s1"], workers), temp_data_path=str(tmp_path / "temp"))
    flow.parse_experiment_flow_json(str(path))
    return flow.get_exp_phase_list()[0]


def test_regression_training_loss_is_available(tmp_path, stats_module):
    rng = np.random.default_rng(19)
    phase = build_regression_phase(tmp_path, rng.normal(size=(20, 2)).round(3), "training")
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker("w1")
    for batch_id, loss in enumerate([0.9, 0.4]):
        worker_db.create_batch(str(batch_id), "s1", np.array([[[loss]]]), 1, 0, float(batch_id))
    stats = stats_module.Stats(phase)
    assert stats.get_loss_ts()["w1"].tolist() == [0.9, 0.4]
    assert stats.get_min_loss() == {"w1": 0.4}


def test_regression_prediction_metrics_match_sklearn(tmp_path, stats_module):
    rng = np.random.default_rng(23)
    y_true = rng.normal(size=(20, 2)).round(3)
    y_pred = y_true + rng.normal(scale=0.3, size=(20, 2))
    phase = build_regression_phase(tmp_path, y_true, "prediction", workers=("w1", "w2"))
    store_predictions(phase, "w1", "s1", y_pred)
    w2_pred = y_pred.copy()
    w2_pred[3, 1] = np.nan  # one diverged sample
    store_predictions(phase, "w2", "s1", w2_pred, batch_ids=[0])  # w2 received batch 0 only
    stats = stats_module.Stats(phase)
    df = stats.get_predict_regression_stats().set_index("Worker")
    w1 = df.loc["w1"]
    assert w1["Samples"] == 20 and w1["NaN Predictions"] == 0
    assert w1["MSE"] == pytest.approx(sk_metrics.mean_squared_error(y_true, y_pred))
    assert w1["RMSE"] == pytest.approx(np.sqrt(np.mean((y_true - y_pred) ** 2)))
    assert w1["MAE"] == pytest.approx(np.mean(np.abs(y_true - y_pred)))
    assert w1["R2"] == pytest.approx(sk_metrics.r2_score(y_true, y_pred))
    w2 = df.loc["w2"]
    keep = [i for i in range(10) if i != 3]
    assert (w2["Samples"], w2["NaN Predictions"]) == (9, 1)
    assert w2["MSE"] == pytest.approx(sk_metrics.mean_squared_error(y_true[keep], y_pred[keep]))
