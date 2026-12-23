################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
/phaseResults completeness and malformed chunk handling.

The main server delivers NRES chunks in order over its direct connection, but a
chunk whose direct delivery failed is re-sent through the router, which only
queues it (nerl_tools:http_router_request/5 returns once queued).  The next
chunk - possibly the LAST one - can then reach the apiServer first.  The
RESULTS event must complete only when every chunk up to LAST was stored.
"""

import importlib
import threading
import pytest

pytest.importorskip("flask")
pytest.importorskip("flask_restful")

import receiver
import globalVars as globe
from events_sync import EventSync
from decoderHttpMainServer import encode_nres_chunk, NRES_HEADER, NRES_KEY_LEN, NRES_TENSOR_LEN, NRES_MAGIC, NRES_VERSION
import nerltensor_codec
import numpy as np

TENSOR = nerltensor_codec.encode(np.array([1.0, 2.0], dtype=np.float32).reshape(1, 2, 1), "float")
KEY = "w1#s1#{}#1#1.0#t#float"


def make_phase():
    """An ExperimentPhase with only its results state (no network components)."""
    experiment_phase = importlib.import_module("experiment_phase")
    phase = experiment_phase.ExperimentPhase.__new__(experiment_phase.ExperimentPhase)
    phase.name, phase.phase_type = "p1", "training"
    phase.raw_data_buffer = []
    phase.results_lock = threading.Lock()
    phase.results_chunks = {}
    phase.results_last_received = False
    return phase


class Flow():
    def __init__(self):
        self.events_sync_inst = EventSync()
        self.phase = make_phase()

    def get_events_sync(self):
        return self.events_sync_inst

    def get_current_experiment_phase(self):
        return self.phase


@pytest.fixture
def flow_client(monkeypatch):
    flow = Flow()
    monkeypatch.setattr(globe, "experiment_focused_on", flow)
    monkeypatch.setitem(receiver.receiver.config, "API_SERVER_EVENT_SYNC", EventSync())
    return flow, receiver.receiver.test_client()


def post_chunk(client, chunk_seq, last=False, phase_seq=1):
    body = encode_nres_chunk("training", last, phase_seq, chunk_seq, [(KEY.format(chunk_seq), TENSOR)])
    return client.post("/phaseResults", data=body, content_type="application/x-nerl-results")


def test_last_chunk_before_a_rerouted_chunk_waits_for_it(flow_client):
    flow, client = flow_client
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.RESULTS)
    assert post_chunk(client, 0).status_code == 200
    assert post_chunk(client, 2, last=True).status_code == 200     # chunk 1 is still in the router
    assert not flow.phase.results_complete()
    assert flow.phase.get_missing_results_chunks() == [1]
    assert sync.get_event_status(EventSync.RESULTS) == EventSync.WAIT
    assert post_chunk(client, 1).status_code == 200                # the late chunk completes the results
    assert flow.phase.results_complete()
    assert sync.get_event_status(EventSync.RESULTS) == EventSync.DONE
    assert flow.phase.get_num_of_results_chunks() == 3


def test_in_order_chunks_complete_with_last(flow_client):
    flow, client = flow_client
    sync = flow.get_events_sync()
    sync.set_event_wait(EventSync.RESULTS)
    for chunk_seq in range(3):
        assert post_chunk(client, chunk_seq).status_code == 200
    assert sync.get_event_status(EventSync.RESULTS) == EventSync.WAIT
    assert post_chunk(client, 3, last=True).status_code == 200
    assert sync.get_event_status(EventSync.RESULTS) == EventSync.DONE


def test_clean_resets_the_last_chunk(flow_client):
    flow, client = flow_client
    assert post_chunk(client, 0, last=True).status_code == 200
    assert flow.phase.results_complete()
    flow.phase.clean_raw_data_buffer()
    assert not flow.phase.results_complete()
    assert flow.phase.get_missing_results_chunks() == []


def test_non_utf8_key_is_a_bad_chunk_400(flow_client):
    """A malformed chunk must be rejected (400, not retried) instead of failing with 500."""
    _, client = flow_client
    key = b"\xff\xfe-bad-key"
    body = (NRES_HEADER.pack(NRES_MAGIC, NRES_VERSION, 0, 1, 0, 1, 0, 1, 0)
            + NRES_KEY_LEN.pack(len(key)) + key + NRES_TENSOR_LEN.pack(len(TENSOR)) + TENSOR)
    response = client.post("/phaseResults", data=body, content_type="application/x-nerl-results")
    assert response.status_code == 400


# ---------------------------------------------------------------------------
# Late chunks: a copy of a chunk of an already processed phase (re-sent through
# the router after its direct delivery was wrongly considered failed) must not
# become results of the next phase, and results arriving while a phase is
# processed must not be wiped by the cleanup.
# ---------------------------------------------------------------------------
class TwoPhaseFlow():
    def __init__(self):
        self.events_sync_inst = EventSync()
        self.phases = [make_phase(), make_phase()]
        self.index = 0

    def get_events_sync(self):
        return self.events_sync_inst

    def get_exp_phase_list(self):
        return self.phases

    def get_current_experiment_phase(self):
        return self.phases[self.index]


def chunk(phase_seq, chunk_seq, last, batch_id):
    return encode_nres_chunk("training", last, phase_seq, chunk_seq, [(KEY.format(batch_id), TENSOR)])


def processed(phase, monkeypatch):
    """process_experiment_phase_data without the model DB: returns the records decoded"""
    experiment_phase = importlib.import_module("experiment_phase")
    seen = []
    monkeypatch.setattr(experiment_phase, "decode_phase_result_records", lambda records: seen.extend(records) or [])
    monkeypatch.setattr(experiment_phase, "decode_phase_result_data_json_from_main_server", lambda buffer: [])
    phase.process_experiment_phase_data()
    return seen


def test_late_chunk_of_processed_phase_is_not_next_phase_result(monkeypatch):
    flow = TwoPhaseFlow()
    assert receiver.handle_phase_results(chunk(1, 0, True, 0), flow) == (200, "OK")
    assert len(processed(flow.phases[0], monkeypatch)) == 1
    flow.index = 1                                                            # next phase (phase_seq 2)
    assert receiver.handle_phase_results(chunk(1, 0, True, 0), flow) == (200, "STALE")
    assert flow.phases[1].get_num_of_results_chunks() == 0
    assert not flow.phases[1].results_complete()                              # a stale LAST completes nothing
    assert receiver.handle_phase_results(chunk(2, 0, True, 7), flow) == (200, "OK")
    assert [key for key, _ in processed(flow.phases[1], monkeypatch)] == [KEY.format(7)]


def test_results_arriving_during_processing_are_kept(monkeypatch):
    experiment_phase = importlib.import_module("experiment_phase")
    phase = make_phase()
    phase.add_results_chunk(receiver.decode_nres_chunk(chunk(1, 0, True, 0)))
    def decode_and_receive(records):
        phase.add_raw_data({"late": "json results"})                       # arrives while decoding
        return []
    monkeypatch.setattr(experiment_phase, "decode_phase_result_records", decode_and_receive)
    monkeypatch.setattr(experiment_phase, "decode_phase_result_data_json_from_main_server", lambda buffer: [])
    phase.process_experiment_phase_data()
    assert phase.get_raw_data_buffer() == [{"late": "json results"}]
    assert phase.get_num_of_results_chunks() == 0
