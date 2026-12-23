################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of events_sync.py: Condition based waits, timeouts (argument, set_timeouts,
environment), main server errors, aborts and NerlWorld style direct tracking_dict writes.
"""

import os
import threading
import time
import pytest

from events_sync import EventSync, EVENT_TIMEOUT_ENV_PREFIX
from nerl_errors import (NerlnetError, NerlnetSyncError, NerlnetTimeoutError, NerlnetMainServerError,
                         NerlnetAbortedError)

TIMING_TOLERANCE_S = 0.3


def run_later(delay_s, func, *args):
    timer = threading.Timer(delay_s, func, args=args)
    timer.daemon = True
    timer.start()
    return timer


def armed(event=EventSync.UPDATE_CSV):
    sync = EventSync()
    assert sync.set_event_wait(event)
    return sync


def test_constants_and_ack_names():
    assert EventSync.TERMINATE == 7
    assert EventSync.RESULTS == 8
    sync = EventSync()
    assert sync.get_event_done("update_csv_done") == EventSync.UPDATE_CSV
    assert sync.get_event_done("terminate_done") == EventSync.TERMINATE
    assert sync.get_event_done("main_server_error|source s1 crashed") == EventSync.MAIN_SERVER_ERROR
    assert sync.get_event_status(EventSync.TERMINATE) == EventSync.INIT
    assert sync.get_event_status(EventSync.MAIN_SERVER_ERROR) == EventSync.WAIT


def test_unknown_event_raises_assertion_compatible_error():
    sync = EventSync()
    with pytest.raises(NerlnetSyncError):
        sync.get_event_done("no_such_event")
    with pytest.raises(AssertionError):
        sync.sync_on_event(99)


def test_set_event_done_from_thread_wakes_waiter():
    sync = armed()
    run_later(0.1, sync.set_event_done, EventSync.UPDATE_CSV)
    started = time.monotonic()
    sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)
    elapsed = time.monotonic() - started
    assert elapsed < 0.1 + TIMING_TOLERANCE_S
    assert sync.get_event_status(EventSync.UPDATE_CSV) == EventSync.DONE


def test_all_waiters_are_notified():
    sync = armed()
    done = []

    def waiter():
        sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)
        done.append(True)

    threads = [threading.Thread(target=waiter) for _ in range(4)]
    for thread in threads:
        thread.start()
    run_later(0.05, sync.set_event_done, EventSync.UPDATE_CSV)
    for thread in threads:
        thread.join(2)
    assert len(done) == 4


def test_timeout_argument_is_respected():
    sync = armed(EventSync.UPDATE_PHASE)
    started = time.monotonic()
    with pytest.raises(NerlnetTimeoutError) as info:
        sync.sync_on_event(EventSync.UPDATE_PHASE, timeout=0.6)
    elapsed = time.monotonic() - started
    assert abs(elapsed - 0.6) <= TIMING_TOLERANCE_S
    assert info.value.event == EventSync.UPDATE_PHASE
    assert info.value.timeout == 0.6
    # backwards compatible types
    assert isinstance(info.value, AssertionError)
    assert isinstance(info.value, TimeoutError)
    assert isinstance(info.value, NerlnetError)


def test_set_timeouts_by_name_and_reset_keeps_them():
    sync = EventSync()
    sync.set_timeouts({"update_phase": 0.4, EventSync.START_CASTING: 7})
    assert sync.get_timeout(EventSync.UPDATE_PHASE) == 0.4
    assert sync.get_timeout(EventSync.START_CASTING) == 7
    sync.reset()
    assert sync.get_timeout(EventSync.UPDATE_PHASE) == 0.4
    sync.set_event_wait(EventSync.UPDATE_PHASE)
    started = time.monotonic()
    with pytest.raises(NerlnetTimeoutError):
        sync.sync_on_event(EventSync.UPDATE_PHASE)
    assert abs(time.monotonic() - started - 0.4) <= TIMING_TOLERANCE_S


def test_set_timeouts_rejects_unknown_names():
    with pytest.raises(ValueError):
        EventSync().set_timeouts({"no_such_event": 1})


def test_default_timeouts():
    sync = EventSync()
    assert sync.get_timeout(EventSync.SEND_JSONS) == 180
    assert sync.get_timeout(EventSync.UPDATE_CSV) == 900
    assert sync.get_timeout(EventSync.START_CASTING) is None
    assert sync.get_timeout(EventSync.TERMINATE) == 10


def test_environment_override(monkeypatch):
    monkeypatch.setenv(f"{EVENT_TIMEOUT_ENV_PREFIX}UPDATE_CSV", "0.3")
    monkeypatch.setenv(f"{EVENT_TIMEOUT_ENV_PREFIX}SEND_JSONS", "none")
    monkeypatch.setenv(f"{EVENT_TIMEOUT_ENV_PREFIX}UPDATE_PHASE", "not-a-number")
    sync = EventSync()
    assert sync.get_timeout(EventSync.UPDATE_CSV) == 0.3
    assert sync.get_timeout(EventSync.SEND_JSONS) is None
    assert sync.get_timeout(EventSync.UPDATE_PHASE) == EventSync.DEFAULT_TIMEOUTS[EventSync.UPDATE_PHASE]
    # set_timeouts wins over the environment
    sync.set_timeouts({"update_csv": 5})
    assert sync.get_timeout(EventSync.UPDATE_CSV) == 5


def test_signal_error_interrupts_wait_with_reason():
    sync = armed()
    run_later(0.1, sync.signal_error, "source s1 failed to parse csv")
    started = time.monotonic()
    with pytest.raises(NerlnetMainServerError) as info:
        sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)
    assert time.monotonic() - started < 0.1 + TIMING_TOLERANCE_S
    assert info.value.reason == "source s1 failed to parse csv"
    assert sync.get_error_reason() == "source s1 failed to parse csv"
    assert isinstance(info.value, AssertionError)


def test_main_server_error_ack_interrupts_wait():
    """The receiver marks main_server_error as a regular event."""
    sync = armed()
    run_later(0.05, sync.set_event_done, sync.get_event_done("main_server_error"))
    with pytest.raises(NerlnetMainServerError):
        sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)


def test_direct_tracking_dict_write_interrupts_wait():
    """NerlWorld aborts a run with tracking_dict[MAIN_SERVER_ERROR] = DONE (no notify)."""
    sync = armed()

    def nerlworld_abort():
        sync.tracking_dict[sync.MAIN_SERVER_ERROR] = sync.DONE

    run_later(0.1, nerlworld_abort)
    started = time.monotonic()
    with pytest.raises(AssertionError):
        sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)
    assert time.monotonic() - started < 0.1 + EventSync.WAIT_SLICE_S + TIMING_TOLERANCE_S


def test_abort_and_reset():
    sync = armed()
    run_later(0.1, sync.abort, "cancelled by the user")
    with pytest.raises(NerlnetAbortedError) as info:
        sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)
    assert info.value.reason == "cancelled by the user"
    assert sync.is_aborted()
    # aborted until reset
    with pytest.raises(NerlnetAbortedError):
        sync.sync_on_event(EventSync.UPDATE_CSV, timeout=5)
    sync.reset()
    assert not sync.is_aborted()
    assert sync.get_event_status(EventSync.UPDATE_CSV) == EventSync.INIT
    assert sync.get_error_reason() is None


def test_set_event_done_is_idempotent_and_ignores_stale_acks():
    sync = EventSync()
    # nobody waits: a stale / retransmitted ack must not pre-complete the next wait
    assert sync.set_event_done(EventSync.UPDATE_CSV) is False
    assert sync.get_event_status(EventSync.UPDATE_CSV) == EventSync.INIT
    assert sync.set_event_wait(EventSync.UPDATE_CSV)
    assert sync.set_event_done(EventSync.UPDATE_CSV) is True
    assert sync.set_event_done(EventSync.UPDATE_CSV) is False  # duplicate ack
    assert sync.get_event_status(EventSync.UPDATE_CSV) == EventSync.DONE
    sync.sync_on_event(EventSync.UPDATE_CSV, timeout=0.1)  # returns immediately


def test_wait_returns_immediately_when_not_waiting():
    sync = EventSync()
    started = time.monotonic()
    sync.sync_on_event(EventSync.UPDATE_PHASE, timeout=5)  # INIT -> nothing to wait for
    assert time.monotonic() - started < 0.1


def test_no_busy_polling():
    source_path = os.path.join(os.path.dirname(__file__), "..", "events_sync.py")
    with open(source_path) as source:
        source_text = source.read()
    assert "sleep(" not in source_text
    assert "Condition" in source_text
