################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Results path of the apiServer (main server -> apiServer):
  - the NerlTensor decode fast path (struct header) gives the same arrays and the same
    errors as the numpy reference it replaced, over valid and malformed binaries
  - process_experiment_phase_data stores each result compactly (an array owning its
    data, shared name strings, BatchDB without a per-instance dict) with the same values,
    the same override order and the same handling of malformed records
  - binary_confusion_matrix equals sklearn.metrics.confusion_matrix(labels=[0, 1])
"""

import random
import struct

import numpy as np
import pytest

import nerltensor_codec
from decoderHttpMainServer import decode_nres_chunk, encode_nres_chunk


# ---------------------------------------------------------------------------
# NerlTensor decode: fast path == numpy reference
# ---------------------------------------------------------------------------
def reference_read_dims(buf, type_name):
    """read_dims() before the struct fast path (numpy header read), kept as the reference."""
    name = nerltensor_codec.normalize_type_name(type_name)
    data = memoryview(buf).cast('B')
    hdr = nerltensor_codec.header_size(name)
    if len(data) < hdr:
        raise nerltensor_codec.NerltensorCodecError("nerltensor binary shorter than its header")
    if name in nerltensor_codec.COMPACT_TYPES:
        dims = [int(d) for d in np.frombuffer(data, dtype=nerltensor_codec.COMPACT_DIMS_DTYPE, count=3)]
    else:
        with np.errstate(invalid='ignore'):
            raw_dims = np.frombuffer(data, dtype=nerltensor_codec._WIRE_DTYPES[name], count=3).astype(np.float64)
        dims = []
        for i, d in enumerate(raw_dims):
            if not (d >= 1.0) or d != np.floor(d) or d > nerltensor_codec.MAX_DIM:
                raise nerltensor_codec.NerltensorCodecError(f"nerltensor dimension {i} is not a positive integer")
            dims.append(int(d))
    for i, d in enumerate(dims):
        if d == 0:
            raise nerltensor_codec.NerltensorCodecError(f"nerltensor dimension {i} is zero")
    num_elements = dims[0] * dims[1] * dims[2]
    if hdr + num_elements * nerltensor_codec._WIRE_DTYPES[name].itemsize != len(data):
        raise nerltensor_codec.NerltensorCodecError(f"nerltensor binary size {len(data)} does not match dims "
                                                    f"{dims[0]}x{dims[1]}x{dims[2]} of type {name}")
    return tuple(dims)


def outcome(func, *args):
    try:
        return ("ok", func(*args))
    except Exception as error:
        return ("error", type(error).__name__, str(error))


LEGACY_FORMATS = {'float': 'f', 'double': 'd', 'int32': 'i', 'int16': 'h'}
SPECIAL_DIMS = [0.0, -1.0, 1.0, 1.5, 2.0, 3.0, float('nan'), float('inf'), -float('inf'),
                4294967295.0, 4294967296.0, 1e300]


def fuzz_binaries(seed=7, count=4000):
    rng = random.Random(seed)
    type_names = list(nerltensor_codec.NERLTENSOR_TYPES) + ['FLOAT', ' float32 ', 'bf16', 'half', 'bogus']
    for index in range(count):
        type_name = rng.choice(type_names)
        try:
            name = nerltensor_codec.normalize_type_name(type_name)
        except nerltensor_codec.NerltensorCodecError:
            name = None
        kind = rng.random()
        if kind < 0.4 and name is not None:   # valid tensors, some truncated
            dims = (rng.randint(1, 4), rng.randint(1, 3), rng.randint(1, 2))
            values = np.random.default_rng(index).normal(size=dims) * 50
            buf = nerltensor_codec.encode(values, name, dims=dims)
            if rng.random() < 0.3:
                buf = buf[:rng.randint(0, len(buf))]
        elif kind < 0.7 and name in LEGACY_FORMATS:   # legacy headers with special dims
            fmt = LEGACY_FORMATS[name]
            dims = [rng.choice(SPECIAL_DIMS) for _ in range(3)]
            if fmt in 'ih':
                dims = [int(d) if d == d and abs(d) < 30000 else 1 for d in dims]
            elif fmt == 'f':
                dims = [float(np.float32(d)) if abs(d) < 1e38 or d != d or abs(d) == float('inf') else float('inf') for d in dims]
            buf = struct.pack('<3' + fmt, *dims) + bytes(rng.randrange(256) for _ in range(rng.choice([0, 4, 8, 12, 24])))
        elif kind < 0.7:   # compact headers with zero / small dims
            buf = struct.pack('<3I', *(rng.randint(0, 3) for _ in range(3))) + bytes(rng.randrange(256) for _ in range(rng.randint(0, 40)))
        else:   # random bytes
            buf = bytes(rng.randrange(256) for _ in range(rng.randint(0, 64)))
        yield buf, type_name


def test_read_dims_fast_path_matches_the_numpy_reference():
    num_valid = 0
    for buf, type_name in fuzz_binaries():
        expected = outcome(reference_read_dims, buf, type_name)
        assert outcome(nerltensor_codec.read_dims, buf, type_name) == expected, (buf, type_name)
        num_valid += expected[0] == "ok"
    assert num_valid > 500   # the fuzzing covers valid tensors too


def test_decode_fast_path_values_dtype_and_shape():
    for buf, type_name in fuzz_binaries(seed=11, count=2000):
        result = outcome(nerltensor_codec.decode, buf, type_name)
        dims = outcome(reference_read_dims, buf, type_name)
        assert result[0] == dims[0]
        if result[0] != "ok":
            assert result == dims
            continue
        array = result[1]
        name = nerltensor_codec.normalize_type_name(type_name)
        header = nerltensor_codec.header_size(name)
        raw = np.frombuffer(buf[header:], dtype=nerltensor_codec._WIRE_DTYPES[name])
        expected = nerltensor_codec.bfloat16_bits_to_float32(raw) if name == 'bfloat16' else raw
        assert array.shape == dims[1]
        assert array.dtype == expected.dtype.newbyteorder('=')
        np.testing.assert_array_equal(array.reshape(-1), expected)


def test_type_names_are_normalized_as_before():
    assert nerltensor_codec.normalize_type_name(' Float32 ') == 'float'
    assert nerltensor_codec.normalize_type_name(' Float32 ') == 'float'   # cached
    assert nerltensor_codec.normalize_type_name('bf16') == 'bfloat16'
    assert nerltensor_codec.normalize_type_name(b'float'.decode()) == 'float'
    with pytest.raises(nerltensor_codec.NerltensorCodecError, match="unsupported nerltensor type 'nope'"):
        nerltensor_codec.normalize_type_name('nope')
    with pytest.raises(nerltensor_codec.NerltensorCodecError):
        nerltensor_codec.normalize_type_name('nope')   # errors are never cached
    with pytest.raises(nerltensor_codec.NerltensorCodecError):
        nerltensor_codec.normalize_type_name(None)


# ---------------------------------------------------------------------------
# process_experiment_phase_data: compact storage, same results
# ---------------------------------------------------------------------------
class FakeNetworkComponents():
    def __init__(self):
        self.routers, self.clients, self.sources, self.workers = [], [], ["s1", "s2"], []
        self.map_worker_to_client = {"w1": "c1", "w2": "c1", "w3": "c2"}

    def get_client_name_by_worker_name(self, worker_name):
        return self.map_worker_to_client[worker_name]

    def get_workers_list(self):
        return list(self.map_worker_to_client)


def make_phase(phase_type="training"):
    try:
        import experiment_phase
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")
    phase = experiment_phase.ExperimentPhase("exp", "classification", "phase_1", phase_type, FakeNetworkComponents(), "2")
    phase.set_expected_results_tag(9)
    return phase


def key(worker, source, batch_id, ts, type_name="float", token="tok"):
    return f"{worker}#{source}#{batch_id}#{ts}#1.25e+02#{token}#{type_name}"


def test_stored_results_are_compact_and_equal_to_the_decoded_tensors():
    phase = make_phase("prediction")
    rng = np.random.default_rng(3)
    records = []
    for batch_id in range(6):
        for worker in ("w1", "w2", "w3"):   # one batch id cast to three workers
            for source, type_name in (("s1", "float"), ("s2", "bfloat16")):
                values = rng.normal(size=(4, 3)).astype(np.float32)
                records.append((key(worker, source, batch_id, 1000 + batch_id, type_name), nerltensor_codec.encode(values, type_name)))
    phase.store_results_chunk(decode_nres_chunk(encode_nres_chunk("prediction", True, 1, 0, records, 9)))
    assert phase.process_experiment_phase_data() == len(records)

    model_db = phase.get_nerl_model_db()
    batch_ids, sources, tokens = set(), set(), set()
    for record_key, tensor in records:
        worker, source, batch_id, ts, _duration, _token, type_name = record_key.split('#')
        client = "c2" if worker == "w3" else "c1"
        batch_db = model_db.get_client(client).get_worker(worker).get_batch(source, batch_id)
        expected = nerltensor_codec.decode(tensor, type_name)
        stored = batch_db.get_tensor_data()
        assert stored.dtype == expected.dtype and stored.shape == expected.shape
        np.testing.assert_array_equal(stored, expected)
        assert stored.base is None and stored.flags.owndata   # the record's bytes are not kept alive
        assert (batch_db.get_batch_id(), batch_db.get_source_name(), batch_db.batch_timestamp, batch_db.duration) == (batch_id, source, ts, 125)
        assert not hasattr(batch_db, '__dict__')
        batch_ids.add(id(batch_db.get_batch_id()))
        sources.add(id(batch_db.get_source_name()))
        tokens.add(id(batch_db.get_distributed_token()))
    # one string object per distinct batch id / source / token
    assert len(batch_ids) == 6 and len(sources) == 2 and len(tokens) == 1


def test_a_later_result_of_the_same_batch_still_replaces_the_earlier_one(caplog):
    phase = make_phase()
    first = nerltensor_codec.encode(np.array([1.0], dtype=np.float32), "float")
    second = nerltensor_codec.encode(np.array([2.0], dtype=np.float32), "float")
    chunk_0 = [(key("w1", "s1", 0, 10), first)]
    chunk_1 = [(key("w1", "s1", 0, 11), second)]   # same batch, re-sent later (other timestamp)
    phase.store_results_chunk(decode_nres_chunk(encode_nres_chunk("training", False, 1, 0, chunk_0, 9)))
    phase.store_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 1, 1, chunk_1, 9)))
    phase.add_raw_data({key("w2", "s1", 0, 12): list(first)})   # json results come before the NRES records
    assert phase.process_experiment_phase_data() == 3
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker("w1")
    assert worker_db.get_total_batches() == 1
    assert worker_db.get_batch("s1", "0").get_tensor_data().tolist() == [[[2.0]]]
    assert worker_db.get_batch_timestamp("s1", "0") == "11"
    assert "Override batches" in caplog.text


def test_malformed_records_are_skipped_and_the_others_kept():
    phase = make_phase()
    good = nerltensor_codec.encode(np.array([0.5], dtype=np.float32), "float")
    records = [(key("w1", "s1", 0, 1), good),
               (key("w9", "s1", 1, 2), good),                  # unknown worker
               (key("w1", "s1", 2, 3), good[:-1]),             # truncated tensor
               ("w1#s1#3", good),                              # key without its fields
               (key("w2", "s1", 4, 5, type_name="nope"), good),  # unknown type
               (key("w2", "s1", 5, 6), good)]
    phase.store_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 1, 0, records, 9)))
    assert phase.process_experiment_phase_data() == 2
    assert phase.results_bad_records == 4
    model_db = phase.get_nerl_model_db()
    assert model_db.get_client("c1").get_worker("w1").get_batch("s1", "0") is not None
    assert model_db.get_client("c1").get_worker("w2").get_batch("s1", "5") is not None


# ---------------------------------------------------------------------------
# confusion matrices
# ---------------------------------------------------------------------------
def test_binary_confusion_matrix_equals_sklearn():
    stats = pytest.importorskip("stats")
    metrics = pytest.importorskip("sklearn.metrics")
    rng = np.random.default_rng(5)
    cases = [(np.ones(30, dtype=int), np.ones(30, dtype=int)),      # one class only
             (np.zeros(7, dtype=int), np.ones(7, dtype=int)),
             (np.array([1]), np.array([0]))]
    for size in (1, 2, 17, 500):
        cases.append((rng.integers(0, 2, size), rng.integers(0, 2, size)))
        cases.append(((rng.random(size) > 0.9).astype(int), (rng.random(size) > 0.5).astype(bool).astype(int)))
    cases.append((np.array([0, 1, 2, 1, -1]), np.array([1, 1, 0, 3, 0])))   # labels outside 0/1 are left out
    for actual, predicted in cases:
        expected = metrics.confusion_matrix(actual, predicted, labels=[0, 1])
        matrix = stats.binary_confusion_matrix(actual, predicted)
        assert matrix.shape == (2, 2) and matrix.dtype == expected.dtype
        assert matrix.tolist() == expected.tolist()
    with pytest.raises(ValueError):
        stats.binary_confusion_matrix([0, 1], [1])


# ---------------------------------------------------------------------------
# worker model DB: sources and timestamps without the per-batch timestamp dict
# ---------------------------------------------------------------------------
def test_worker_sources_and_timestamps():
    nerl_model_db = pytest.importorskip("nerl_model_db")
    worker_db = nerl_model_db.WorkerModelDB("w1")
    assert worker_db.get_source_names() == [] and not worker_db.has_source("s1")
    worker_db.create_batch("0", "s2", np.zeros(1), 1, "tok", "100")
    worker_db.create_batch("1", "s1", np.zeros(1), 1, "tok", "100")   # same timestamp, other batch
    worker_db.create_batch("0", "s2", np.ones(1), 1, "tok", "300")    # override
    assert worker_db.get_source_names() == ["s2", "s1"]
    assert worker_db.has_source("s1") and not worker_db.has_source("s3")
    assert worker_db.get_total_batches() == 2
    assert worker_db.get_batch_timestamp("s2", "0") == "300"
    assert worker_db.get_batch_timestamp("s1", "1") == "100"
    assert worker_db.get_batch_timestamp("s1", "7") is None


def test_result_workers_of_a_source_include_reporters_that_are_not_targets():
    stats = pytest.importorskip("stats")
    nerl_model_db = pytest.importorskip("nerl_model_db")

    class Piece():
        def get_target_workers(self):
            return "w1, w2"

        def get_source_name(self):
            return "s1"

    class DuckWorkerDB():   # a worker DB without has_source (e.g. older objects)
        def __init__(self, name, sources):
            self.name = name
            self.batches_dict = {(source, "0"): None for source in sources}

        def get_worker_name(self):
            return self.name

    fuser = nerl_model_db.WorkerModelDB("f1")
    fuser.create_batch("0", "s1", np.zeros(1), 1, "tok", "1")
    other = nerl_model_db.WorkerModelDB("w9")
    other.create_batch("0", "s2", np.zeros(1), 1, "tok", "1")
    workers = [nerl_model_db.WorkerModelDB("w1"), fuser, other, DuckWorkerDB("d1", ["s1"]), DuckWorkerDB("d2", ["s3"])]
    assert stats.result_workers_names_of(Piece(), workers) == ["w1", "w2", "f1", "d1"]
