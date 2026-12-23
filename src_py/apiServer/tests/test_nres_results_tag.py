################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
NRES results tag: the apiServer sends x-nerl-results-tag (random u32 != 0) with each
phase request, the main server writes it into the last u32 of every NRES chunk header
and the receiver keeps only the chunks of the current run.  Tag 0 (older main servers)
falls back to the phase_seq checks, whose closed seqs are cleared on redeploy.
"""

import threading

import numpy as np
import pytest

import receiver
import nerltensor_codec
import experiment_phase as ep
import experiment_flow
from events_sync import EventSync
from decoderHttpMainServer import encode_nres_chunk, decode_nres_chunk, NRES_HEADER, NresChunk
from transmitter import Transmitter, NERL_RESULTS_TAG_HEADER, NERL_RESULTS_HEADER

TENSOR = nerltensor_codec.encode(np.array([1.0, 2.0], dtype=np.float32).reshape(1, 2, 1), "float")
KEY = "w1#s1#{}#1#1.0#t#float"


def make_phase(name, phase_type):
    phase = ep.ExperimentPhase.__new__(ep.ExperimentPhase)
    phase.name, phase.phase_type = name, phase_type
    phase.raw_data_buffer, phase.results_lock, phase.results_chunks = [], threading.Lock(), {}
    phase.results_last_received, phase.results_last_chunk_id, phase.results_closed_phase_seq = False, None, None
    phase.results_expected_tag, phase.results_closed_tags = 0, set()
    return phase


class Flow:
    def __init__(self):
        self.ev = EventSync()
        self.exp_phase_list = [make_phase("train1", "training"), make_phase("pred1", "prediction")]
        self.cur = 0

    def get_events_sync(self):
        return self.ev

    def get_current_experiment_phase(self):
        return self.exp_phase_list[self.cur]

    def get_exp_phase_list(self):
        return self.exp_phase_list

    reset_results_sequences = experiment_flow.ExperimentFlow.reset_results_sequences


def chunk(phase, last, phase_seq, chunk_seq, tag=0):
    return encode_nres_chunk(phase, last, phase_seq, chunk_seq, [(KEY.format(chunk_seq), TENSOR)], tag=tag)


def close_phase(phase):
    """What process_experiment_phase_data does to the bookkeeping (without decoding into a model DB)."""
    with phase.results_lock:
        untagged = [s for t, s, _ in phase.results_chunks if not t]
        if untagged:
            phase.results_closed_phase_seq = max(untagged + ([phase.results_closed_phase_seq] if phase.results_closed_phase_seq is not None else []))
        phase.results_closed_tags |= {t for t, _, _ in phase.results_chunks if t}
        phase.results_chunks = {}
        phase.results_last_received, phase.results_last_chunk_id = False, None


# ---------------------------------------------------------------------------
# Codec
# ---------------------------------------------------------------------------
def test_tag_is_the_last_header_u32():
    body = chunk("training", True, 5, 2, tag=0xDEADBEEF)
    assert body[20:24] == bytes.fromhex("DEADBEEF")
    decoded = decode_nres_chunk(body)
    assert (decoded.phase_seq, decoded.chunk_seq, decoded.tag, decoded.last) == (5, 2, 0xDEADBEEF, True)


def test_chunk_of_an_older_main_server_has_tag_zero():
    header = NRES_HEADER.pack(b"NRES", 1, 0, 1, 0, 1, 0, 0, 0)
    assert decode_nres_chunk(header).tag == 0
    assert NresChunk("training", True, 1, 0, []).tag == 0  # positional construction without tag still works


# ---------------------------------------------------------------------------
# Transmitter header
# ---------------------------------------------------------------------------
class FakeResponse:
    def __init__(self, headers):
        self.headers = headers
        self.status_code = 200
        self.text = ""

    def raise_for_status(self):
        pass


class FakeSession:
    def __init__(self, response_headers):
        self.response_headers = response_headers
        self.sent_headers = []

    def post(self, url, data=None, files=None, params=None, headers=None, timeout=None):
        self.sent_headers.append(headers)
        return FakeResponse(self.response_headers)

    def close(self):
        pass


def test_clients_set_phase_sends_the_tag_header():
    session = FakeSession({NERL_RESULTS_HEADER: "nres1", NERL_RESULTS_TAG_HEADER: "123456"})
    transmitter = Transmitter(None, "http://127.0.0.1:8081", session=session)
    assert transmitter.clients_set_phase("training", 123456) == "nres1"
    assert session.sent_headers[0] == {NERL_RESULTS_HEADER: "nres1", NERL_RESULTS_TAG_HEADER: "123456"}
    assert transmitter.last_results_tag == 123456


def test_older_main_server_does_not_echo_the_tag():
    session = FakeSession({})
    transmitter = Transmitter(None, "http://127.0.0.1:8081", session=session)
    assert transmitter.clients_set_phase("training", 99) == "json"
    assert transmitter.last_results_tag == 0


def test_no_tag_header_without_a_tag_or_with_json_results():
    session = FakeSession({})
    Transmitter(None, "http://127.0.0.1:8081", session=session).clients_set_phase("training")
    Transmitter(None, "http://127.0.0.1:8081", session=session, results_format="json").clients_set_phase("training", 5)
    assert session.sent_headers == [{NERL_RESULTS_HEADER: "nres1"}, None]


@pytest.mark.parametrize("bad_tag", [0, -1, 2 ** 32, "7", True, 1.5])
def test_invalid_tag_is_refused(bad_tag):
    transmitter = Transmitter(None, "http://127.0.0.1:8081", session=FakeSession({}))
    with pytest.raises(ValueError):
        transmitter.clients_set_phase("training", bad_tag)


# ---------------------------------------------------------------------------
# Receiver
# ---------------------------------------------------------------------------
def test_restarted_main_server_results_are_accepted_with_a_tag():
    """Item 3 repro: the phase_seq restarts at 1 after a redeploy / restart; the new tag keeps the results."""
    flow = Flow()
    train, pred = flow.exp_phase_list
    train.set_expected_results_tag(111)
    assert receiver.handle_phase_results(chunk("training", True, 1, 0, tag=111), flow) == (200, "OK")
    close_phase(train)
    flow.cur = 1
    pred.set_expected_results_tag(222)
    flow.ev.set_event_wait(EventSync.RESULTS)  # armed by run_current_experiment_phase
    assert receiver.handle_phase_results(chunk("prediction", True, 1, 0, tag=222), flow) == (200, "OK")
    assert pred.get_num_of_results_chunks() == 1 and pred.results_complete()
    assert flow.ev.get_event_status(EventSync.RESULTS) == EventSync.DONE


def test_late_chunk_of_an_old_phase_with_another_tag_is_stale():
    flow = Flow()
    flow.cur = 1
    flow.exp_phase_list[1].set_expected_results_tag(222)
    assert receiver.handle_phase_results(chunk("training", False, 7, 3, tag=111), flow) == (200, "STALE")
    assert flow.exp_phase_list[1].get_num_of_results_chunks() == 0


def test_chunk_of_a_processed_run_is_stale_even_with_the_same_tag():
    flow = Flow()
    train = flow.exp_phase_list[0]
    train.set_expected_results_tag(111)
    assert receiver.handle_phase_results(chunk("training", True, 1, 0, tag=111), flow) == (200, "OK")
    close_phase(train)
    assert receiver.handle_phase_results(chunk("training", True, 1, 0, tag=111), flow) == (200, "STALE")


def test_dedup_key_includes_the_tag():
    flow = Flow()
    train = flow.exp_phase_list[0]
    train.set_expected_results_tag(111)
    assert receiver.handle_phase_results(chunk("training", False, 1, 0, tag=111), flow) == (200, "OK")
    assert receiver.handle_phase_results(chunk("training", False, 1, 0, tag=111), flow) == (200, "DUPLICATE")
    assert list(train.results_chunks) == [(111, 1, 0)]
    # the same (phase_seq, chunk_seq) of another run is another chunk
    assert train.add_results_chunk(decode_nres_chunk(chunk("training", False, 1, 0, tag=333)))


def test_tag_zero_falls_back_to_phase_seq():
    flow = Flow()
    train, pred = flow.exp_phase_list
    train.set_expected_results_tag(111)  # the apiServer sent a tag, the older main server ignored it
    assert receiver.handle_phase_results(chunk("training", True, 1, 0), flow) == (200, "OK")
    close_phase(train)
    flow.cur = 1
    pred.set_expected_results_tag(222)
    assert receiver.handle_phase_results(chunk("prediction", True, 2, 0), flow) == (200, "OK")
    # a late copy of the processed phase_seq is stale
    assert receiver.handle_phase_results(chunk("training", False, 1, 1), flow) == (200, "STALE")


def test_closed_seqs_are_cleared_on_redeploy():
    flow = Flow()
    train, pred = flow.exp_phase_list
    assert receiver.handle_phase_results(chunk("training", True, 1, 0), flow) == (200, "OK")
    close_phase(train)
    flow.cur = 1
    # devices redeployed without tags: the main server numbers its phases from 1 again
    assert receiver.handle_phase_results(chunk("prediction", True, 1, 0), flow) == (200, "STALE")
    flow.reset_results_sequences()  # what send_jsons_to_devices() does for every phase
    assert train.results_closed_phase_seq is None and pred.results_closed_phase_seq is None
    assert receiver.handle_phase_results(chunk("prediction", True, 1, 0), flow) == (200, "OK")
    assert pred.results_complete()


def test_process_experiment_phase_data_closes_tags_and_untagged_seqs():
    phase = make_phase("train1", "training")
    phase.network_components = None
    phase.add_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 4, 0, [], tag=55)))
    phase.add_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 2, 0, [])))
    assert phase.process_experiment_phase_data() == 0
    assert phase.results_closed_tags == {55} and phase.results_closed_phase_seq == 2
    assert phase.is_stale_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 9, 0, [], tag=55)))
    assert not phase.is_stale_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 1, 0, [], tag=56)))
    assert phase.is_stale_results_chunk(decode_nres_chunk(encode_nres_chunk("training", True, 2, 0, [])))
