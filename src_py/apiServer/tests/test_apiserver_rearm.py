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

import threading
import time

import pytest

from events_sync import EventSync
from .test_apiserver_flow import (api, focus, mark_jsons_sent, write_jsons, ack_later, FakePhase,  # noqa: F401 (fixture)
                                  ACK_DELAY_S, FakeFlow, ApiServer, api_module)
import globalVars as globe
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

    def clients_set_phase(phase_type, tag=None):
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


# ---------------------------------------------------------------------------
# A main_server_error of an earlier request does not fail the next request
# ---------------------------------------------------------------------------
def test_main_server_error_does_not_poison_next_send_jsons(api, monkeypatch, tmp_path):
    from receiver import handle_ack
    from nerl_errors import NerlnetMainServerError
    flow = focus(api, monkeypatch, ["p1"])
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    api.send_jsons_to_devices()
    # a phase fails: the receiver signals the error to both syncs
    handle_ack("main_server_error|worker w1 crashed", api.apiserver_event_sync, flow.events_sync_inst)
    flow.events_sync_inst.reset()  # next_experiment_phase() resets only the experiment sync
    # the user fixes the problem and sends the jsons again: waits for the new ack
    api.send_jsons_to_devices()
    assert api.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS) == EventSync.DONE
    assert not api.apiserver_event_sync.get_error_status()

    # a new error during the new request still fails it, with the new reason
    api.transmitter.ack = False
    original_send = api.transmitter.send_jsons_to_devices

    def send_and_fail(files):
        original_send(files)
        threading.Timer(ACK_DELAY_S, handle_ack,
                        args=("main_server_error|router r1 down", api.apiserver_event_sync, None)).start()
    api.transmitter.send_jsons_to_devices = send_and_fail
    with pytest.raises(NerlnetMainServerError) as info:
        api.send_jsons_to_devices()
    assert "router r1 down" in str(info.value) and "worker w1" not in str(info.value)


def test_initialization_replaces_an_errored_api_sync(api, monkeypatch, tmp_path):
    from receiver import handle_ack
    dc_path, conn_path = write_jsons(tmp_path)

    class FakeComponents():
        mainServerIp = "127.0.0.1"
        mainServerPort = "8080"

        def __init__(self, dc_data, dc_dir=None):
            pass

        def printComponents(self):
            pass

    def fake_new_experiment(self, name, json_path, batch_size, components, csv_path=""):
        self.experiments_dict[name] = FakeFlow([FakePhase("p1")])

    monkeypatch.setattr(FakeFlow, "print", lambda self: None, raising=False)
    monkeypatch.setattr(api_module, "NetworkComponents", FakeComponents)
    monkeypatch.setattr(ApiServer, "_ApiServer__new_experiment", fake_new_experiment)
    monkeypatch.setattr(ApiServer, "_start_receiver", lambda self: None)
    monkeypatch.setattr(globe, "components", None)

    handle_ack("main_server_error|worker w1 crashed", api.apiserver_event_sync, None)
    api.initialization("exp", dc_path, conn_path, "exp.json")
    assert not api.apiserver_event_sync.get_error_status()
    api.transmitter.close()
