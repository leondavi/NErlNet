################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Integration tests of the source pieces builder: experiment flow json ->
partitioned source pieces -> piece csv files, label histograms and the Stats
getters.  Skipped when pandas (or, for the experiment flow tests, the rest of
the apiServer python requirements) is not installed.
"""

import json
import os

import numpy as np
import pytest

pd = pytest.importorskip("pandas")

from nerl_csv_dataset_db import CsvDataSet, make_source_piece_file_tag  # noqa: E402
from partitioning import PartitioningConfig  # noqa: E402

BATCH_SIZE = 10
NUM_OF_FEATURES = 5
NUM_OF_LABELS = 3
NUM_OF_ROWS = 600


@pytest.fixture
def csv_path(tmp_path):
    """600 rows: 5 random features + one-hot of 3 classes (class = row % 3)"""
    rng = np.random.default_rng(0)
    features = rng.normal(size=(NUM_OF_ROWS, NUM_OF_FEATURES)).round(4)
    labels = np.eye(NUM_OF_LABELS)[np.arange(NUM_OF_ROWS) % NUM_OF_LABELS].astype(int)
    path = tmp_path / "dataset.csv"
    pd.DataFrame(np.hstack([features, labels])).to_csv(path, header=False, index=False)
    return str(path)


def make_dataset(csv_path, tmp_path):
    output_dir = tmp_path / "out"
    output_dir.mkdir(exist_ok=True)
    return CsvDataSet(csv_path, str(output_dir), BATCH_SIZE, NUM_OF_FEATURES, NUM_OF_LABELS, ["a", "b", "c"], "classification")


def read_piece(path):
    return pd.read_csv(path, header=None).values


# ---------------------------------------------------------------------------
# CsvDataSet level
# ---------------------------------------------------------------------------
def test_contiguous_piece_file_matches_legacy_slicing(csv_path, tmp_path):
    dataset = make_dataset(csv_path, tmp_path)
    piece = dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 35, 7, "float")
    path = dataset.generate_source_piece_ds_csv_file(piece, "training", "train")
    assert path.endswith("s1_data_train.csv")  # legacy name when the piece has no file tag
    assert np.allclose(read_piece(path), dataset.df[35:35 + 7 * BATCH_SIZE].values)
    assert piece.get_num_of_batches() == 7
    assert dataset.compute_label_histogram(piece) == {"a": 23, "b": 23, "c": 24}  # rows 35..104, class = row % 3


@pytest.mark.parametrize("method", ["iid", "dirichlet", "shards"])
def test_partitioned_pieces_are_disjoint_whole_batches(csv_path, tmp_path, method):
    dataset = make_dataset(csv_path, tmp_path)
    pieces = [dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 0, 20, "float"),
              dataset.generate_source_piece_ds("s2", BATCH_SIZE, "training", 100, 20, "float"),
              dataset.generate_source_piece_ds("s3", BATCH_SIZE, "training", 400, 10, "float")]
    for index, piece in enumerate(pieces):
        piece.set_phase_name("train")
        piece.set_file_tag(make_source_piece_file_tag("exp", 1, "train", piece.get_source_name()))
    config = PartitioningConfig.from_dict({"method": method, "alpha": 0.3, "shards_per_source": 1, "seed": 3})
    summary = dataset.partition_source_pieces(pieces, config)
    pool = set(range(0, 300)) | set(range(400, 500))
    assert summary["pool_size"] == len(pool)
    seen = set()
    for piece in pieces:
        indices = piece.get_sample_indices()
        assert len(indices) == piece.get_num_of_batches() * BATCH_SIZE
        assert piece.get_num_of_batches() >= 1
        assert set(indices.tolist()) <= pool
        assert not (seen & set(indices.tolist()))
        seen |= set(indices.tolist())
        path = dataset.generate_source_piece_ds_csv_file(piece, "training", "train")
        assert os.path.basename(path) == f"exp__p1-train__{piece.get_source_name()}_data.csv"
        assert np.allclose(read_piece(path), dataset.df.iloc[indices].values)
        histogram = dataset.compute_label_histogram(piece)
        assert sum(histogram.values()) == len(indices)
    assert len(seen) + summary["dropped_rows"] == len(pool)


def test_prediction_labels_file_follows_piece_rows(csv_path, tmp_path):
    dataset = make_dataset(csv_path, tmp_path)
    pieces = [dataset.generate_source_piece_ds(name, BATCH_SIZE, "prediction", 0, 10, "float") for name in ("s1", "s2")]
    for piece in pieces:
        piece.set_phase_name("predict")
        piece.set_file_tag(make_source_piece_file_tag("exp", 2, "predict", piece.get_source_name()))
    dataset.partition_source_pieces(pieces, PartitioningConfig.from_dict({"method": "iid", "seed": 1}))
    for piece in pieces:
        data_path = dataset.generate_source_piece_ds_csv_file(piece, "prediction", "predict")
        labels_path = dataset.genrate_source_piece_ds_csv_file_labels(piece, "prediction")
        assert labels_path.endswith(f"exp__p2-predict__{piece.get_source_name()}_labels.csv")
        assert read_piece(data_path).shape == (piece.get_num_of_samples(), NUM_OF_FEATURES)
        labels = pd.read_csv(labels_path).values
        assert np.array_equal(labels, dataset.df.iloc[piece.get_sample_indices(), NUM_OF_FEATURES:].values)


# ---------------------------------------------------------------------------
# Experiment flow level (needs the whole apiServer python requirements)
# ---------------------------------------------------------------------------
class FakeNetworkComponents():
    """The parts of NetworkComponents used by ExperimentPhase / Stats"""
    def __init__(self):
        self.routers, self.clients, self.sources, self.workers = [], [], ["s1", "s2"], []
        self.map_worker_to_client = {}

    def get_client_name_by_worker_name(self, worker_name):
        return None

    def get_workers_list(self):
        return []

    def get_freq(self):
        return 5

    def get_batch_size(self):
        return BATCH_SIZE

    def get_num_of_sources(self):
        return 2

    def get_source_epochs_dict(self):
        return {}


def import_experiment_flow():
    try:
        import experiment_flow
        return experiment_flow
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")


def write_exp_flow(tmp_path, csv_path, partitioning = None, phases = None):
    exp_flow = {"experimentName": "exp_test", "experimentType": "classification", "batchSize": BATCH_SIZE,
                "csvFilePath": csv_path, "numOfFeatures": str(NUM_OF_FEATURES), "numOfLabels": str(NUM_OF_LABELS),
                "headersNames": "a,b,c",
                "Phases": phases or [
                    {"phaseName": "training_phase", "phaseType": "training", "sourcePieces": [
                        {"sourceName": "s1", "startingSample": "0", "numOfBatches": "20", "workers": "w1", "nerltensorType": "float"},
                        {"sourceName": "s2", "startingSample": "100", "numOfBatches": "20", "workers": "w2", "nerltensorType": "float"}]},
                    {"phaseName": "prediction_phase", "phaseType": "prediction", "sourcePieces": [
                        {"sourceName": "s1", "startingSample": "400", "numOfBatches": "5", "workers": "w1", "nerltensorType": "float"},
                        {"sourceName": "s2", "startingSample": "450", "numOfBatches": "5", "workers": "w2", "nerltensorType": "float"}]}]}
    if partitioning is not None:
        exp_flow["partitioning"] = partitioning
    path = tmp_path / "exp_test.json"
    path.write_text(json.dumps(exp_flow))
    return str(path)


def parse_flow(tmp_path, csv_path, **kwargs):
    experiment_flow = import_experiment_flow()
    flow = experiment_flow.ExperimentFlow("exp_test", BATCH_SIZE, FakeNetworkComponents(), temp_data_path=str(tmp_path / "temp"))
    flow.parse_experiment_flow_json(write_exp_flow(tmp_path, csv_path, **kwargs))
    return flow


def test_flow_without_partitioning_keeps_legacy_pieces(csv_path, tmp_path):
    flow = parse_flow(tmp_path, csv_path)
    df = flow.get_csv_dataset().df
    expected = {("training_phase", "s1"): (0, 20), ("training_phase", "s2"): (100, 20),
                ("prediction_phase", "s1"): (400, 5), ("prediction_phase", "s2"): (450, 5)}
    paths = set()
    for phase in flow.get_exp_phase_list():
        assert phase.get_partition_summary() is None
        for piece in phase.get_sources_pieces():
            start, num_of_batches = expected[(phase.get_name(), piece.get_source_name())]
            assert not piece.has_custom_sample_indices()
            assert piece.get_num_of_batches() == num_of_batches
            rows = df[start:start + num_of_batches * BATCH_SIZE]
            columns = NUM_OF_FEATURES + NUM_OF_LABELS if phase.get_phase_type() == "training" else NUM_OF_FEATURES
            path = piece.get_pointer_to_sourcePiece_CsvDataSet()
            assert np.allclose(read_piece(path), rows.iloc[:, :columns].values)
            paths.add(path)
    assert len(paths) == 4  # unique file per phase and source


def test_flow_with_dirichlet_partitioning_and_stats(csv_path, tmp_path):
    flow = parse_flow(tmp_path, csv_path, partitioning={"method": "dirichlet", "alpha": 0.1, "seed": 7})
    training_phase = flow.get_experiment_phase_by_name("training_phase")
    prediction_phase = flow.get_experiment_phase_by_name("prediction_phase")
    assert training_phase.get_partition_summary()["method_used"] == "dirichlet"
    assert prediction_phase.get_partition_summary() is None  # top-level applies to training phases by default
    training_indices = [set(piece.get_sample_indices().tolist()) for piece in training_phase.get_sources_pieces()]
    assert not (training_indices[0] & training_indices[1])
    assert (training_indices[0] | training_indices[1]) <= set(range(0, 300))

    histograms_df = training_phase.get_partition_histograms_df()
    assert list(histograms_df.index) == ["s1", "s2"]
    for piece in training_phase.get_sources_pieces():
        assert histograms_df.loc[piece.get_source_name()].sum() == piece.get_num_of_samples()
    all_histograms_df = flow.get_partition_histograms_df()
    assert set(all_histograms_df.index.get_level_values("phase")) == {"training_phase", "prediction_phase"}

    try:
        from stats import Stats
    except ImportError as error:
        pytest.skip(f"Stats requirements are missing: {error}")
    training_phase.get_nerl_fl_db().add_round({"collaboration": "fedA", "round": 1, "participants": ["w1"], "stragglers": ["w2"], "bytes_up": 5, "bytes_down": 7})
    stats = Stats(training_phase)
    rounds_df = stats.get_fl_rounds_df()
    assert len(rounds_df) == 1 and rounds_df["participation_rate"].iloc[0] == 0.5
    assert rounds_df["phase"].iloc[0] == "training_phase"
    assert stats.get_fl_communication_cost()["cumulative_bytes_total"].tolist() == [12]
    assert len(stats.get_fl_participation("fedA")) == 2
    assert stats.get_partition_histograms_df().equals(histograms_df)
    assert len(flow.get_fl_rounds_df()) == 1


def test_flow_phase_level_partitioning_and_repeated_sources(csv_path, tmp_path):
    phases = [{"phaseName": "train_1", "phaseType": "training", "partitioning": {"method": "shards", "shards_per_source": 1, "seed": 2},
               "sourcePieces": [
                   {"sourceName": "s1", "startingSample": "0", "numOfBatches": "15", "workers": "w1", "nerltensorType": "float"},
                   {"sourceName": "s2", "startingSample": "0", "numOfBatches": "15", "workers": "w2", "nerltensorType": "float"}]},
              {"phaseName": "train_2", "phaseType": "training",
               "sourcePieces": [
                   {"sourceName": "s1", "startingSample": "0", "numOfBatches": "15", "workers": "w1", "nerltensorType": "float"}]}]
    flow = parse_flow(tmp_path, csv_path, phases=phases)
    train_1, train_2 = flow.get_exp_phase_list()
    assert train_1.get_partition_summary()["method_used"] == "shards"
    assert train_2.get_partition_summary() is None
    paths = [piece.get_pointer_to_sourcePiece_CsvDataSet() for phase in (train_1, train_2) for piece in phase.get_sources_pieces()]
    assert len(set(paths)) == 3
