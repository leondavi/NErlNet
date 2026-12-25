################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Memory the apiServer gives back: results of a phase run that was never processed (timeout, abort),
the last experiment after reset(), the receiver's references after terminate(), and the figures of
the statistics helpers on a non-interactive backend.
"""

import threading

import matplotlib
import matplotlib.pyplot as plt
import numpy as np

import receiver
import globalVars as globe
import nerltensor_codec
import experiment_phase as ep
from apiServer import ApiServer
from events_sync import EventSync
from decoderHttpMainServer import encode_nres_chunk
from nerl_plot import show_figure

TENSOR = nerltensor_codec.encode(np.array([1.0, 2.0], dtype=np.float32).reshape(1, 2, 1), "float")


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
        self.exp_phase_list = [make_phase("train1", "training")]

    def get_events_sync(self):
        return self.ev

    def get_current_experiment_phase(self):
        return self.exp_phase_list[0]


def chunk(last, chunk_seq, tag):
    return encode_nres_chunk("training", last, 1, chunk_seq, [(f"w1#s1#{chunk_seq}#1#1.0#t#float", TENSOR)], tag=tag)


def test_a_new_run_drops_the_results_of_an_unprocessed_run():
    flow = Flow()
    train = flow.exp_phase_list[0]
    train.set_expected_results_tag(111)
    assert receiver.handle_phase_results(chunk(False, 0, 111), flow) == (200, "OK")
    train.add_raw_data({"legacy": "results"})
    # the run timed out: the phase is run again with a new tag
    train.set_expected_results_tag(222)
    assert train.get_num_of_results_chunks() == 0 and train.get_raw_data_buffer() == []
    assert not train.results_last_received
    # a late chunk of the abandoned run is refused instead of joining the retry's results
    assert receiver.handle_phase_results(chunk(True, 1, 111), flow) == (200, "STALE")
    assert receiver.handle_phase_results(chunk(True, 0, 222), flow) == (200, "OK")
    assert list(train.results_chunks) == [(222, 1, 0)]


def test_reset_releases_the_last_experiment_and_the_receiver_references():
    api = ApiServer()
    flow = Flow()
    api.experiments_dict["exp"] = flow
    api.current_exp = flow
    globe.experiment_focused_on = flow
    globe.components = object()
    receiver.receiver.config['TRANSMITTER'] = object()
    receiver.receiver.config['API_SERVER_EVENT_SYNC'] = object()
    receiver.orphan_fl_rounds_db.records[("c", 1)] = object()
    receiver.orphan_gossip_mixes_db.records[("c", 1)] = object()
    api.reset()
    assert api.experiments_dict == {} and api.current_exp is None
    assert globe.experiment_focused_on is None and globe.components is None
    assert 'TRANSMITTER' not in receiver.receiver.config and 'API_SERVER_EVENT_SYNC' not in receiver.receiver.config
    assert len(receiver.orphan_fl_rounds_db) == 0 and len(receiver.orphan_gossip_mixes_db) == 0


def test_terminate_keeps_the_experiments_for_the_statistics():
    api = ApiServer()
    api.reset()
    flow = Flow()
    api.experiments_dict["exp"] = flow
    receiver.receiver.config['TRANSMITTER'] = object()
    assert api.terminate()
    assert api.experiments_dict == {"exp": flow}
    assert 'TRANSMITTER' not in receiver.receiver.config
    api.reset()


def test_figures_are_released_on_a_non_interactive_backend():
    backend = matplotlib.get_backend()
    plt.switch_backend("Agg")
    try:
        before = len(plt.get_fignums())
        for _ in range(3):
            plt.figure()
            plt.plot([1, 2])
            show_figure()
        assert len(plt.get_fignums()) == before
    finally:
        plt.switch_backend(backend)
