################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Session watch of a running phase (ApiServer._watch_session_during_phase): when the session ends
on a device while a phase runs (end_session, device /reset, a newer deployment) or a device node
stops, nobody sends start_casting_done - the phase must fail with a clear error instead of waiting
forever (START_CASTING has no timeout). Reproduced on a real node: end_session / POST /reset during
casting left run_current_experiment_phase() waiting until its timeout.
"""

import threading
import time

import pytest

import globalVars as globe
import nerl_discovery
from events_sync import EventSync
from nerl_errors import NerlnetMainServerError

from .test_apiserver_flow import ApiServer, api, focus, mark_jsons_sent  # noqa: F401 (fixture)

SESSION = "api-0123456789abcdef"


def deployed(session_id=SESSION):
    return {"state": "running", "version": "1.7.4", "session": {"state": "deployed", "id": session_id}}


def ended(reason, session_id=SESSION):
    return {"state": "waiting_init", "version": "1.7.4",
            "session": {"state": "no_session", "last": {"id": session_id, "end_reason": reason}}}


class Components():
    def __init__(self, devices):
        self.devicesIp = devices
        self.mainServerIp = devices[0]


@pytest.fixture
def fast_watch(api, monkeypatch):
    api.PHASE_WATCH_INTERVAL_S = 0.02
    monkeypatch.setattr(globe, "components", Components(["127.0.0.1", "192.168.1.7"]), raising=False)
    return api


# ---------------------------------------------------------------------------
# phase_session_problem
# ---------------------------------------------------------------------------
def test_problem_of_a_status():
    problem = ApiServer.phase_session_problem
    assert problem("127.0.0.1", deployed(), SESSION) is None
    assert problem("127.0.0.1", None, SESSION) is None                                  # unreachable: not known
    assert problem("127.0.0.1", {"state": "running", "version": "1.6.0"}, SESSION) is None  # no sessions
    assert problem("127.0.0.1", ended("reset"), SESSION) == "the session ended on device 127.0.0.1 (reset)"
    assert problem("127.0.0.1", ended("session_end"), SESSION) == "the session ended on device 127.0.0.1 (session_end)"
    assert "runs no session" in problem("127.0.0.1", ended("reset", "api-older"), SESSION)
    assert problem("127.0.0.1", deployed("api-newer"), SESSION) == \
        f"device 127.0.0.1 runs another session (api-newer): session {SESSION} was replaced"
    deploying_ours = {"state": "deploying", "version": "1.7.4", "session": {"state": "deploying", "id": SESSION}}
    assert problem("127.0.0.1", deploying_ours, SESSION) is None


# ---------------------------------------------------------------------------
# the watch thread
# ---------------------------------------------------------------------------
def wait_for_error(sync, timeout=5.0):
    sync.set_event_wait(EventSync.START_CASTING)
    with pytest.raises(NerlnetMainServerError) as error:
        sync.sync_on_event(EventSync.START_CASTING, timeout=timeout)
    return str(error.value)


def test_session_ended_on_a_device_fails_the_wait(fast_watch, monkeypatch):
    calls = []

    def fake_status(ip, port, timeout):
        calls.append(ip)
        if ip == "192.168.1.7" and len(calls) > 4:
            return ended("reset")
        return deployed()
    monkeypatch.setattr(nerl_discovery, "fetch_status", fake_status)
    sync = EventSync()
    stop = fast_watch._watch_session_during_phase(SESSION, sync)
    started = time.monotonic()
    message = wait_for_error(sync)
    stop.set()
    assert "the session ended on device 192.168.1.7 (reset)" in message
    assert time.monotonic() - started < 3


def test_running_session_and_silent_devices_are_left_alone(fast_watch, monkeypatch):
    # 127.0.0.1 runs the session, 192.168.1.7 never answers (no route to its port): no error
    monkeypatch.setattr(nerl_discovery, "fetch_status", lambda ip, port, timeout: deployed() if ip == "127.0.0.1" else None)
    fast_watch.PHASE_WATCH_UNREACHABLE_S = 0.05
    sync = EventSync()
    stop = fast_watch._watch_session_during_phase(SESSION, sync)
    time.sleep(0.4)
    stop.set()
    assert sync.get_error_status() is False


def test_devices_without_sessions_are_left_alone(fast_watch, monkeypatch):
    monkeypatch.setattr(nerl_discovery, "fetch_status", lambda ip, port, timeout: {"state": "running", "version": "1.5.0"})
    sync = EventSync()
    stop = fast_watch._watch_session_during_phase(SESSION, sync)
    time.sleep(0.3)
    stop.set()
    assert sync.get_error_status() is False


def test_a_device_that_stops_answering(fast_watch, monkeypatch):
    answers = {"n": 0}

    def fake_status(ip, port, timeout):
        if ip != "127.0.0.1":
            return None
        answers["n"] += 1
        return deployed() if answers["n"] <= 2 else None  # its node stopped
    monkeypatch.setattr(nerl_discovery, "fetch_status", fake_status)
    fast_watch.PHASE_WATCH_UNREACHABLE_S = 0.2
    sync = EventSync()
    stop = fast_watch._watch_session_during_phase(SESSION, sync)
    message = wait_for_error(sync)
    stop.set()
    assert "device 127.0.0.1 stopped answering" in message


def test_no_watch_without_a_session(fast_watch, monkeypatch):
    calls = []
    monkeypatch.setattr(nerl_discovery, "fetch_status", lambda ip, port, timeout: calls.append(ip))
    stop = fast_watch._watch_session_during_phase(None, EventSync())
    time.sleep(0.1)
    stop.set()
    assert calls == []


def test_stopped_watch_signals_nothing(fast_watch, monkeypatch):
    gate = threading.Event()

    def fake_status(ip, port, timeout):
        gate.wait(1)
        return ended("session_end")
    monkeypatch.setattr(nerl_discovery, "fetch_status", fake_status)
    sync = EventSync()
    stop = fast_watch._watch_session_during_phase(SESSION, sync)
    time.sleep(0.05)
    stop.set()          # the phase completed while a status request was in flight
    gate.set()
    time.sleep(0.2)
    assert sync.get_error_status() is False


# ---------------------------------------------------------------------------
# run_current_experiment_phase
# ---------------------------------------------------------------------------
def test_phase_fails_when_the_session_ends_during_casting(fast_watch, monkeypatch):
    flow = focus(fast_watch, monkeypatch, ["p1"])
    mark_jsons_sent(fast_watch)
    fast_watch.session_id = SESSION
    casting = threading.Event()

    def start_casting_without_ack(phase):  # the cluster was torn down: start_casting_done never comes
        fast_watch.transmitter.calls.append(("casting", phase.get_name()))
        casting.set()
    fast_watch.transmitter.start_casting = start_casting_without_ack
    monkeypatch.setattr(nerl_discovery, "fetch_status",
                        lambda ip, port, timeout: ended("session_end") if casting.is_set() else deployed())
    with pytest.raises(NerlnetMainServerError) as error:
        fast_watch.run_current_experiment_phase()  # START_CASTING has no timeout: this hung before
    assert "START_CASTING" in str(error.value) and "session_end" in str(error.value)
    assert not flow.exp_phase_list[0].processed


def test_healthy_phase_with_a_session(fast_watch, monkeypatch):
    flow = focus(fast_watch, monkeypatch, ["p1"])
    mark_jsons_sent(fast_watch)
    fast_watch.session_id = SESSION
    monkeypatch.setattr(nerl_discovery, "fetch_status", lambda ip, port, timeout: deployed())
    fast_watch.run_current_experiment_phase()
    assert flow.exp_phase_list[0].processed
    assert flow.events_sync_inst.get_error_status() is False
    time.sleep(0.2)  # the watch ends with the phase
    assert "nerl-phase-session-watch" not in [t.name for t in threading.enumerate() if t.is_alive()]


def test_a_node_that_dies_right_after_the_phase_starts(fast_watch, monkeypatch):
    # the first status is polled at once: a node killed before the first interval is still caught
    answers = {"n": 0}

    def fake_status(ip, port, timeout):
        if ip != "127.0.0.1":
            return None
        answers["n"] += 1
        return deployed() if answers["n"] == 1 else None
    monkeypatch.setattr(nerl_discovery, "fetch_status", fake_status)
    fast_watch.PHASE_WATCH_INTERVAL_S = 0.3
    fast_watch.PHASE_WATCH_UNREACHABLE_S = 0.2
    sync = EventSync()
    stop = fast_watch._watch_session_during_phase(SESSION, sync)
    message = wait_for_error(sync)
    stop.set()
    assert "device 127.0.0.1 stopped answering" in message
