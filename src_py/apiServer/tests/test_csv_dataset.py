################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
CsvDataSet: header row detection, sample count and source piece bounds
(csv files with and without a header row), and numeric experiment flow fields
given as numbers or numeric strings.
"""

import json
import logging

import numpy as np
import pytest

pd = pytest.importorskip("pandas")

from nerl_csv_dataset_db import CsvDataSet, csv_has_header_row  # noqa: E402
from partitioning import PartitioningConfig  # noqa: E402

BATCH_SIZE = 10
NUM_OF_FEATURES = 4
NUM_OF_LABELS = 2
NUM_OF_ROWS = 100
LABEL_NAMES = ["neg", "pos"]


def make_rows():
    """4 features + one-hot of 2 classes (class = row % 2)"""
    features = np.arange(NUM_OF_ROWS * NUM_OF_FEATURES, dtype=float).reshape(NUM_OF_ROWS, NUM_OF_FEATURES) / 7.0
    labels = np.eye(NUM_OF_LABELS)[np.arange(NUM_OF_ROWS) % NUM_OF_LABELS].astype(int)
    return np.hstack([features.round(4), labels])


@pytest.fixture
def csv_without_header(tmp_path):
    path = tmp_path / "no_header.csv"
    pd.DataFrame(make_rows()).to_csv(path, header=False, index=False)
    return str(path)


@pytest.fixture
def csv_with_header(tmp_path):
    path = tmp_path / "with_header.csv"
    columns = [f"f{i}" for i in range(NUM_OF_FEATURES)] + LABEL_NAMES
    pd.DataFrame(make_rows(), columns=columns).to_csv(path, header=True, index=False)
    return str(path)


def make_dataset(csv_path, tmp_path, headers_row=LABEL_NAMES):
    output_dir = tmp_path / "out"
    output_dir.mkdir(exist_ok=True)
    return CsvDataSet(csv_path, str(output_dir), BATCH_SIZE, NUM_OF_FEATURES, NUM_OF_LABELS, list(headers_row), "classification")


# ---------------------------------------------------------------------------
# header detection and sample count
# ---------------------------------------------------------------------------
def test_header_detection(csv_with_header, csv_without_header, tmp_path):
    assert csv_has_header_row(csv_with_header)
    assert not csv_has_header_row(csv_without_header)
    empty_cells = tmp_path / "missing_values.csv"
    empty_cells.write_text("1,,3\n4,5,6\n")  # a missing value is data, not a header
    assert not csv_has_header_row(str(empty_cells))
    scientific = tmp_path / "scientific.csv"
    scientific.write_text("1e-3,-2.5,nan\n")
    assert not csv_has_header_row(str(scientific))


@pytest.mark.parametrize("with_header", [False, True])
def test_count_is_the_number_of_data_rows(csv_with_header, csv_without_header, tmp_path, with_header):
    dataset = make_dataset(csv_with_header if with_header else csv_without_header, tmp_path)
    assert dataset.get_has_header_row() == with_header
    assert dataset.get_total_num_of_samples() == NUM_OF_ROWS  # no +1 for a header
    assert dataset.get_num_of_rows() == NUM_OF_ROWS
    assert dataset.get_total_num_of_batches() == NUM_OF_ROWS // BATCH_SIZE
    assert list(dataset.df.columns) == list(range(NUM_OF_FEATURES + NUM_OF_LABELS))
    assert np.allclose(dataset.df.values, make_rows())  # numeric values, header excluded
    if with_header:
        assert dataset.get_csv_header() == [f"f{i}" for i in range(NUM_OF_FEATURES)] + LABEL_NAMES
    else:
        assert dataset.get_csv_header() is None


@pytest.mark.parametrize("with_header", [False, True])
def test_source_piece_bounds_have_no_off_by_one(csv_with_header, csv_without_header, tmp_path, with_header):
    dataset = make_dataset(csv_with_header if with_header else csv_without_header, tmp_path)
    # the whole csv fits exactly
    piece = dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 0, NUM_OF_ROWS // BATCH_SIZE, "float")
    assert piece.get_num_of_samples() == NUM_OF_ROWS
    last = dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", NUM_OF_ROWS - BATCH_SIZE, 1, "float")
    assert last.get_sample_indices().tolist() == list(range(NUM_OF_ROWS - BATCH_SIZE, NUM_OF_ROWS))
    # one sample more than the csv has
    with pytest.raises(ValueError, match="exceeds"):
        dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 1, NUM_OF_ROWS // BATCH_SIZE, "float")
    with pytest.raises(ValueError, match="numOfBatches"):
        dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 0, -1, "float")
    with pytest.raises(ValueError, match="startingSample"):
        dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", -1, 1, "float")
    with pytest.raises(ValueError, match="phase"):
        dataset.generate_source_piece_ds("s1", BATCH_SIZE, "testing", 0, 1, "float")
    with pytest.raises(ValueError, match="nerltensorType"):
        dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 0, 1, "complex128")


def test_piece_files_of_a_csv_with_header(csv_with_header, tmp_path):
    dataset = make_dataset(csv_with_header, tmp_path)
    piece = dataset.generate_source_piece_ds("s1", BATCH_SIZE, "prediction", 20, 3, "float")
    piece.set_phase_name("predict")
    data_path = dataset.generate_source_piece_ds_csv_file(piece, "prediction", "predict")
    data = pd.read_csv(data_path, header=None).values
    assert np.allclose(data, make_rows()[20:50, :NUM_OF_FEATURES])  # first row is data, not the header
    labels = pd.read_csv(dataset.genrate_source_piece_ds_csv_file_labels(piece, "prediction"))
    assert list(labels.columns) == LABEL_NAMES
    assert np.array_equal(labels.values, make_rows()[20:50, NUM_OF_FEATURES:])
    assert dataset.compute_label_histogram(piece) == {"neg": 15, "pos": 15}


def test_header_labels_are_checked_against_headers_names(csv_with_header, tmp_path, caplog):
    with caplog.at_level(logging.WARNING):
        make_dataset(csv_with_header, tmp_path, headers_row=LABEL_NAMES)
    assert "differ from experiment flow headersNames" not in caplog.text
    caplog.clear()
    with caplog.at_level(logging.WARNING):
        make_dataset(csv_with_header, tmp_path, headers_row=["cat", "dog"])
    assert "differ from experiment flow headersNames" in caplog.text


def test_columns_mismatch_and_bad_paths(csv_without_header, tmp_path):
    output_dir = str(tmp_path)
    with pytest.raises(ValueError, match="mismatched"):
        CsvDataSet(csv_without_header, output_dir, BATCH_SIZE, NUM_OF_FEATURES + 1, NUM_OF_LABELS, LABEL_NAMES)
    with pytest.raises(FileNotFoundError):
        CsvDataSet(str(tmp_path / "missing.csv"), output_dir, BATCH_SIZE, NUM_OF_FEATURES, NUM_OF_LABELS, LABEL_NAMES)
    with pytest.raises(ValueError):
        CsvDataSet(str(tmp_path / "data.txt"), output_dir, BATCH_SIZE, NUM_OF_FEATURES, NUM_OF_LABELS, LABEL_NAMES)


def test_partitioning_of_a_csv_with_header(csv_with_header, tmp_path):
    dataset = make_dataset(csv_with_header, tmp_path)
    pieces = [dataset.generate_source_piece_ds("s1", BATCH_SIZE, "training", 0, 5, "float"),
              dataset.generate_source_piece_ds("s2", BATCH_SIZE, "training", 50, 5, "float")]
    summary = dataset.partition_source_pieces(pieces, PartitioningConfig.from_dict({"method": "iid", "seed": 1}))
    assert summary["pool_size"] == NUM_OF_ROWS
    seen = set()
    for piece in pieces:
        indices = set(piece.get_sample_indices().tolist())
        assert not (indices & seen) and indices <= set(range(NUM_OF_ROWS))
        seen |= indices


# ---------------------------------------------------------------------------
# experiment flow numeric fields (S4)
# ---------------------------------------------------------------------------
class FakeNetworkComponents():
    def __init__(self):
        self.routers, self.clients, self.sources, self.workers = [], [], ["s1"], []
        self.map_worker_to_client = {}

    def get_client_name_by_worker_name(self, worker_name):
        return None


def import_experiment_flow():
    try:
        import experiment_flow
        return experiment_flow
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")


def write_exp_flow(tmp_path, csv_path, batch_size, num_of_batches="2"):
    exp_flow = {"experimentName": "exp_s4", "experimentType": "classification", "batchSize": batch_size,
                "csvFilePath": csv_path, "numOfFeatures": NUM_OF_FEATURES, "numOfLabels": str(NUM_OF_LABELS),
                "headersNames": "neg, pos",
                "Phases": [{"phaseName": "train", "phaseType": "training", "sourcePieces": [
                    {"sourceName": "s1", "startingSample": 0, "numOfBatches": num_of_batches, "workers": "w1", "nerltensorType": "float"}]}]}
    path = tmp_path / "exp_s4.json"
    path.write_text(json.dumps(exp_flow))
    return str(path)


@pytest.mark.parametrize("exp_batch_size, dc_batch_size", [(10, 10), ("10", 10), (" 10 ", "10"), (10.0, "10")])
def test_batch_size_as_number_or_string(csv_with_header, tmp_path, exp_batch_size, dc_batch_size):
    experiment_flow = import_experiment_flow()
    flow = experiment_flow.ExperimentFlow("exp_s4", dc_batch_size, FakeNetworkComponents(), temp_data_path=str(tmp_path / "temp"))
    flow.parse_experiment_flow_json(write_exp_flow(tmp_path, csv_with_header, exp_batch_size))
    assert flow.batch_size == 10 and isinstance(flow.batch_size, int)
    piece = flow.get_exp_phase_list()[0].get_sources_pieces()[0]
    assert piece.get_batch_size() == 10 and piece.get_num_of_batches() == 2
    assert flow.get_csv_dataset().get_headers_row() == LABEL_NAMES  # headersNames entries are stripped


def test_batch_size_errors_name_the_field(csv_with_header, tmp_path):
    experiment_flow = import_experiment_flow()
    flow = experiment_flow.ExperimentFlow("exp_s4", 10, FakeNetworkComponents(), temp_data_path=str(tmp_path / "temp"))
    with pytest.raises(ValueError, match="batch size"):  # NerlWorld hints on "batch size"
        flow.parse_experiment_flow_json(write_exp_flow(tmp_path, csv_with_header, "50"))
    with pytest.raises(ValueError, match="batchSize must be an integer"):
        flow.parse_experiment_flow_json(write_exp_flow(tmp_path, csv_with_header, "ten"))
    with pytest.raises(ValueError, match="numOfBatches must be an integer"):
        flow.parse_experiment_flow_json(write_exp_flow(tmp_path, csv_with_header, 10, num_of_batches="2.5"))
    with pytest.raises(ValueError, match="batchSize"):
        experiment_flow.ExperimentFlow("exp_s4", "abc", FakeNetworkComponents(), temp_data_path=str(tmp_path / "temp"))


def test_parse_int_field():
    experiment_flow = import_experiment_flow()
    parse = experiment_flow.parse_int_field
    assert parse(50, "f") == 50 and parse("50", "f") == 50 and parse(" 50\n", "f") == 50 and parse(50.0, "f") == 50
    for bad in ("", "5o", 5.5, None, True, [5]):
        with pytest.raises(ValueError, match="f must be an integer"):
            parse(bad, "f")
    with pytest.raises(ValueError, match=">= 1"):
        parse("0", "f", 1)
