################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Results that arrive late or malformed:
* after next_experiment_phase() moved past the last phase, /phaseResults answers
  STALE and the legacy results / statistics routes answer 400 NO_PHASE (not an
  error 500 that the main server retries through the router);
* a chunk of a phase run whose results were already processed is STALE, even
  when no chunk of that run arrived before the processing (partial results);
* one malformed record of an accepted chunk does not lose the other results
  of the phase.
"""

import importlib
import threading

import numpy as np
import pytest

pytest.importorskip("flask")
pytest.importorskip("flask_restful")

import receiver
import globalVars as globe
import nerltensor_codec
from events_sync import EventSync
from decoderHttpMainServer import encode_nres_chunk, decode_nres_chunk

TENSOR = nerltensor_codec.encode(np.array([1.0, 2.0], dtype=np.float32).reshape(1, 2, 1), "float")
KEY = "w1#s1#{}#1#1.0#t#float"
TAG = 0x1234


class FakeNetworkComponents():
    routers, clients, sources, workers = [], [], ["s1"], []

    def get_client_name_by_worker_name(self, worker_name):
        return {"w1": "c1"}[worker_name]

    def get_workers_list(self):
        return []


def make_phase(name="p1"):
    experiment_phase = importlib.import_module("experiment_phase")
    return experiment_phase.ExperimentPhase("exp", "classification", name, "training", FakeNetworkComponents(), "2")


def make_flow(phases, index):
    experiment_flow = importlib.import_module("experiment_flow")
    flow = experiment_flow.ExperimentFlow.__new__(experiment_flow.ExperimentFlow)
    flow.exp_phase_list = phases
    flow.current_exp_phase_index = index
    flow.events_sync_inst = EventSync()
    return flow


def chunk(chunk_seq, last=True, tag=TAG, records=None):
    records = [(KEY.format(chunk_seq), TENSOR)] if records is None else records
    return encode_nres_chunk("training", last, 1, chunk_seq, records, tag=tag)


def batches_of(phase):
    return phase.get_nerl_model_db().get_client("c1").get_worker("w1").get_total_batches()


# ---------------------------------------------------------------------------
# After the last phase
# ---------------------------------------------------------------------------
def test_phase_results_after_the_last_phase_is_stale():
    phase = make_phase()
    flow = make_flow([phase], 1)  # next_experiment_phase() after the last phase
    assert receiver.handle_phase_results(chunk(0), flow) == (200, "STALE")
    assert receiver.handle_phase_results(chunk(0), make_flow([], 0)) == (200, "STALE")


@pytest.fixture
def client(monkeypatch):
    monkeypatch.setitem(receiver.receiver.config, "API_SERVER_EVENT_SYNC", EventSync())
    return receiver.receiver.test_client()


def test_legacy_results_and_statistics_after_the_last_phase_are_no_phase(client, monkeypatch):
    monkeypatch.setattr(globe, "experiment_focused_on", make_flow([make_phase()], 1))
    for route in ("/trainRes", "/predRes"):
        response = client.post(route, json={KEY.format(0): list(TENSOR)})
        assert (response.status_code, response.get_json()) == (400, "NO_PHASE")
    response = client.post("/statistics", data="c1&messages_sent:1:int#|")
    assert (response.status_code, response.get_json()) == (400, "NO_PHASE")


def test_phase_results_route_after_the_last_phase_is_not_500(client, monkeypatch):
    monkeypatch.setattr(globe, "experiment_focused_on", make_flow([make_phase()], 1))
    response = client.post("/phaseResults", data=chunk(0), content_type="application/x-nerl-results")
    assert (response.status_code, response.get_json()) == (200, "STALE")


# ---------------------------------------------------------------------------
# Chunks of a processed run
# ---------------------------------------------------------------------------
def test_chunk_of_a_processed_run_without_earlier_chunks_is_stale():
    """RESULTS timed out with no chunk at all (partial results): a late chunk of that run is not buffered."""
    phase = make_phase()
    phase.set_expected_results_tag(TAG)
    flow = make_flow([phase], 0)
    assert phase.process_experiment_phase_data() == 0
    assert receiver.handle_phase_results(chunk(0), flow) == (200, "STALE")
    assert phase.get_num_of_results_chunks() == 0


def test_store_and_processing_do_not_interleave(monkeypatch):
    """The stale check and the store are one step under results_lock: a chunk is either processed or STALE."""
    phase = make_phase()
    phase.set_expected_results_tag(TAG)
    flow = make_flow([phase], 0)
    workers, processed = [], []
    original_is_stale = type(phase).is_stale_results_chunk

    def is_stale_then_process(self, nres_chunk):
        stale = original_is_stale(self, nres_chunk)
        if not workers:  # the phase is processed (another thread) right after the stale check
            workers.append(threading.Thread(target=lambda: processed.append(self.process_experiment_phase_data())))
            workers[0].start()
            workers[0].join(0.5)
        return stale
    monkeypatch.setattr(type(phase), "is_stale_results_chunk", is_stale_then_process)
    status = receiver.handle_phase_results(chunk(0), flow)
    workers[0].join(5)
    assert not workers[0].is_alive()
    # never left buffered in a processed phase: decoded by the processing, or answered STALE
    assert phase.get_num_of_results_chunks() == 0
    assert (status, processed) in (((200, "OK"), [1]), ((200, "STALE"), [0]))


# ---------------------------------------------------------------------------
# Malformed records
# ---------------------------------------------------------------------------
def test_one_malformed_record_keeps_the_other_results(caplog):
    phase = make_phase()
    good = [(KEY.format(0), TENSOR), (KEY.format(2), TENSOR)]
    bad_key = ("not-a-key", TENSOR)
    bad_size = (KEY.format(1), TENSOR[:-4])            # tensor shorter than its dims
    unknown_worker = ("w9#s1#3#1#1.0#t#float", TENSOR)  # not in the distributed configuration
    records = [good[0], bad_key, bad_size, unknown_worker, good[1]]
    assert phase.add_results_chunk(decode_nres_chunk(chunk(0, records=records)))
    assert phase.process_experiment_phase_data() == 2
    assert batches_of(phase) == 2
    assert phase.results_bad_records == 3
    assert "malformed" in caplog.text
