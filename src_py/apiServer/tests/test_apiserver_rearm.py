################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
ApiServer protocol edge cases (fakes of test_apiserver_flow.py):
* events are re-armed for every request: a second send_jsons_to_devices() /
  initialization() without reset() waits for the new ack instead of returning at once;
* a results chunk that never arrives (NRES) does not fail the phase: the partial
  results are processed and the phase / stats are flagged results_partial.
"""

import time

import pytest

from events_sync import EventSync
from .test_apiserver_flow import (api, focus, mark_jsons_sent, write_jsons, ack_later, FakePhase,  # noqa: F401 (fixture)
                                  ACK_DELAY_S)
from experiment_phase import RESULTS_FORMAT_NRES1


def test_reset_event_rearms_a_done_event():
    sync = EventSync()
    sync.set_event_wait(EventSync.SEND_JSONS)
    sync.set_event_done(EventSync.SEND_JSONS)
    assert sync.set_event_wait(EventSync.SEND_JSONS) is False   # DONE is not re-armed by set_event_wait
    sync.reset_event(EventSync.SEND_JSONS)
    assert sync.get_event_status(EventSync.SEND_JSONS) == EventSync.INIT
    assert sync.set_event_wait(EventSync.SEND_JSONS) is True


def test_second_send_jsons_waits_for_its_own_ack(api, monkeypatch, tmp_path):
    focus(api, monkeypatch, ["p1"])
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    api.send_jsons_to_devices()
    assert api.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS) == EventSync.DONE

    # second call (e.g. a new initialization() without reset()): no ack -> must time out
    api.transmitter.ack = False
    api.set_timeouts({"send_jsons": 0.3})
    from nerl_errors import NerlnetTimeoutError
    with pytest.raises(NerlnetTimeoutError):
        api.send_jsons_to_devices()

    # and with an ack it completes again
    api.transmitter.ack = True
    started = time.monotonic()
    api.send_jsons_to_devices()
    assert time.monotonic() - started >= ACK_DELAY_S * 0.5
    assert api.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS) == EventSync.DONE


def test_send_data_to_sources_twice_in_a_phase_waits_again(api, monkeypatch):
    flow = focus(api, monkeypatch, ["p1"])
    mark_jsons_sent(api)
    phase = flow.get_current_experiment_phase()
    api.send_data_to_sources(None, phase, flow.events_sync_inst)
    api.send_data_to_sources(None, phase, flow.events_sync_inst)
    assert [c for c in api.transmitter.calls if c[0] == "update_csv"] == [("update_csv", "p1")] * 2


class NresPhase(FakePhase):
    """A phase with NRES results whose chunk 1 of 0..2 never arrives."""

    def __init__(self, name):
        super().__init__(name)
        self.results_format = None

    def set_results_format(self, results_format):
        self.results_format = results_format

    def results_complete(self):
        return False

    def get_missing_results_chunks(self):
        return [1]


def test_lost_results_chunk_gives_partial_results(api, monkeypatch, caplog):
    flow = focus(api, monkeypatch, ["p1"])
    flow.exp_phase_list = [NresPhase("p1")]
    mark_jsons_sent(api)

    def clients_set_phase(phase_type):
        api.transmitter.calls.append(("set_phase", "p1"))
        ack_later(flow.events_sync_inst, EventSync.UPDATE_PHASE)
        return RESULTS_FORMAT_NRES1

    api.transmitter.clients_set_phase = clients_set_phase
    api.set_timeouts({"results": 0.3})

    class StatsObj:
        pass
    flow.generate_stats = lambda phase: StatsObj()

    stats = api.run_all_experiment_phases()
    phase = flow.exp_phase_list[0]
    assert phase.processed                      # the partial results were processed
    assert phase.results_partial is True
    assert phase.missing_results_chunks == [1]
    assert stats[0].results_partial is True and stats[0].missing_results_chunks == [1]
    assert ("statistics", "p1") in api.transmitter.calls
    assert "PARTIAL RESULTS" in caplog.text


def test_complete_phase_is_not_partial(api, monkeypatch):
    flow = focus(api, monkeypatch, ["p1"])
    mark_jsons_sent(api)

    class StatsObj:
        pass
    flow.generate_stats = lambda phase: StatsObj()
    stats = api.run_all_experiment_phases()
    assert stats[0].results_partial is False and stats[0].missing_results_chunks == []
