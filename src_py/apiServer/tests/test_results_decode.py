################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Phase results decoding: NRES v1 chunks (golden chunk shared with the Erlang
encoder, test/nerlResultsCodec_tests.erl), legacy json buffers and
ExperimentPhase.process_experiment_phase_data with 0..N buffers / chunks.
"""

import os
import threading
import numpy as np
import pytest

import nerltensor_codec
from decoderHttpMainServer import (decode_nres_chunk, encode_nres_chunk, is_nres_chunk, NresDecodeError,
                                   decode_phase_result_records, decode_phase_result_data_json_from_main_server)

GOLDEN_FILE = os.path.join(os.path.dirname(__file__), "fixtures", "nres_v1_golden.bin")

# The records of the golden chunk (see nerlResultsCodec_tests:golden_records/0)
GOLDEN_KEY_1 = "w1#s1#0#1700000000123#1.25000000000000000000e+02#tok#float"
GOLDEN_KEY_2 = "w2#s1#1#1700000000456#2.50000000000000000000e+02#tok#int32"
GOLDEN_TENSOR_1 = nerltensor_codec.encode(np.array([0.5, -1.5], dtype=np.float32).reshape(1, 2, 1), "float")
GOLDEN_TENSOR_2 = nerltensor_codec.encode(np.array([7, -3], dtype=np.int32).reshape(2, 1, 1), "int32")


def read_golden() -> bytes:
    with open(GOLDEN_FILE, "rb") as golden_file:
        return golden_file.read()


# ---------------------------------------------------------------------------
# NRES v1 codec
# ---------------------------------------------------------------------------
def test_golden_chunk_decodes():
    chunk = decode_nres_chunk(read_golden())
    assert chunk.phase == "prediction"
    assert chunk.last is True
    assert (chunk.phase_seq, chunk.chunk_seq) == (7, 3)
    assert chunk.records == [(GOLDEN_KEY_1, GOLDEN_TENSOR_1), (GOLDEN_KEY_2, GOLDEN_TENSOR_2)]


def test_golden_chunk_is_reproduced_by_the_python_encoder():
    encoded = encode_nres_chunk("prediction", True, 7, 3, [(GOLDEN_KEY_1, GOLDEN_TENSOR_1), (GOLDEN_KEY_2, GOLDEN_TENSOR_2)])
    assert encoded == read_golden()


def test_golden_records_decode_to_tensors():
    decoded = decode_phase_result_records(decode_nres_chunk(read_golden()).records)
    (w1, s1, duration1, batch1, ts1, token1, tensor1), (w2, _, duration2, batch2, _, _, tensor2) = decoded
    assert (w1, s1, duration1, batch1, ts1, token1) == ("w1", "s1", 125, "0", "1700000000123", "tok")
    assert (w2, duration2, batch2) == ("w2", 250, "1")
    np.testing.assert_array_equal(tensor1.reshape(-1), [0.5, -1.5])
    np.testing.assert_array_equal(tensor2.reshape(-1), [7, -3])


def test_round_trip_and_empty_last_chunk():
    records = [(f"w{i}#s1#{i}#1#1.0#t#uint8", bytes(range(i))) for i in range(20)]
    chunk = decode_nres_chunk(encode_nres_chunk("training", False, 2**32 - 1, 0, records))
    assert chunk.records == records and chunk.phase_seq == 2**32 - 1 and not chunk.last
    empty_last = decode_nres_chunk(encode_nres_chunk("training", True, 1, 5, []))
    assert empty_last.records == [] and empty_last.last
    assert is_nres_chunk(read_golden()) and not is_nres_chunk(b"{}")


@pytest.mark.parametrize("mutate", [
    lambda data: data[:-1],                          # truncated tensor
    lambda data: data + b"\0",                       # trailing bytes
    lambda data: b"XRES" + data[4:],                 # magic
    lambda data: data[:4] + b"\x02" + data[5:],      # version
    lambda data: data[:5] + b"\x09" + data[6:],      # phase
    lambda data: data[:10],                          # header
])
def test_malformed_chunks_raise(mutate):
    with pytest.raises(NresDecodeError):
        decode_nres_chunk(mutate(read_golden()))


def test_legacy_json_buffer_decodes_byte_lists():
    decoded = decode_phase_result_data_json_from_main_server({GOLDEN_KEY_1: list(GOLDEN_TENSOR_1)})
    np.testing.assert_array_equal(decoded[0][6].reshape(-1), [0.5, -1.5])


# ---------------------------------------------------------------------------
# ExperimentPhase (needs the apiServer runtime requirements)
# ---------------------------------------------------------------------------
class FakeNetworkComponents():
    """The parts of NetworkComponents used by ExperimentPhase"""
    def __init__(self):
        self.routers, self.clients, self.sources, self.workers = [], [], ["s1"], []
        self.map_worker_to_client = {"w1": "c1", "w2": "c1"}

    def get_client_name_by_worker_name(self, worker_name):
        return self.map_worker_to_client[worker_name]

    def get_workers_list(self):
        return []


def make_phase(phase_type="prediction"):
    try:
        import experiment_phase
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")
    return experiment_phase.ExperimentPhase("exp", "classification", "phase_1", phase_type, FakeNetworkComponents(), "2")


def batches_of(phase, worker_name):
    return phase.get_nerl_model_db().get_client("c1").get_worker(worker_name).get_total_batches()


def test_process_without_results_warns(caplog):
    phase = make_phase()
    assert phase.process_experiment_phase_data() == 0
    assert "no results" in caplog.text


def test_process_two_json_buffers():
    phase = make_phase()
    phase.add_raw_data({GOLDEN_KEY_1: list(GOLDEN_TENSOR_1)})
    phase.get_raw_data_buffer().append({GOLDEN_KEY_2: list(GOLDEN_TENSOR_2)}) # older receivers append directly
    assert phase.process_experiment_phase_data() == 2
    assert batches_of(phase, "w1") == 1 and batches_of(phase, "w2") == 1
    assert phase.get_raw_data_buffer() == []


def test_process_nres_chunks_and_json_together():
    phase = make_phase()
    key_3 = "w1#s1#9#1700000000999#1.0e+00#tok#float"
    # the golden chunk is the LAST chunk (phase_seq 7, chunk_seq 3): chunks 0..2 of phase_seq 7 precede it
    assert phase.add_results_chunk(decode_nres_chunk(encode_nres_chunk("prediction", False, 7, 0, [(key_3, GOLDEN_TENSOR_1)])))
    assert not phase.results_complete()
    for chunk_seq in (1, 2):
        assert phase.add_results_chunk(decode_nres_chunk(encode_nres_chunk("prediction", False, 7, chunk_seq, [])))
    assert not phase.results_complete()
    assert phase.add_results_chunk(decode_nres_chunk(read_golden()))
    assert phase.results_complete()
    assert not phase.add_results_chunk(decode_nres_chunk(read_golden()))   # duplicate chunk_seq
    assert phase.get_num_of_results_chunks() == 4
    assert phase.process_experiment_phase_data() == 3
    assert batches_of(phase, "w1") == 2
    assert not phase.results_complete() and phase.get_num_of_results_chunks() == 0 # cleaned for the next run


def test_results_chunks_from_many_threads():
    phase = make_phase()
    def post(seq):
        key = f"w1#s1#{seq}#1#1.0#tok#float"
        phase.add_results_chunk(decode_nres_chunk(encode_nres_chunk("prediction", False, 1, seq, [(key, GOLDEN_TENSOR_1)])))
    threads = [threading.Thread(target=post, args=(seq % 25,)) for seq in range(100)] # 4 copies of each chunk
    for thread in threads:
        thread.start()
    for thread in threads:
        thread.join()
    assert phase.get_num_of_results_chunks() == 25
    assert phase.process_experiment_phase_data() == 25


def test_fl_rounds_snapshot():
    phase = make_phase("training")
    assert phase.get_fl_rounds() == []
    phase.get_nerl_fl_db().add_round({"collaboration": "fedB", "round": 2, "participants": ["w1"], "bytes_up": 10})
    phase.get_nerl_fl_db().add_round({"collaboration": "fedA", "round": 1, "participants": ["w1", "w2"]})
    rounds = phase.get_fl_rounds()
    assert [(row["collaboration"], row["round"]) for row in rounds] == [("fedA", 1), ("fedB", 2)]
    assert all(isinstance(row, dict) for row in rounds)
    assert rounds[0]["phase"] == "phase_1"
    assert [row["round"] for row in phase.get_fl_rounds("fedB")] == [2]
    rounds[0]["round"] = 99 # a snapshot: callers cannot change the stored records
    assert phase.get_fl_rounds()[0]["round"] == 1
