################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Synchronization of the apiServer with the events (acks) of the main server.

The apiServer marks an event as WAIT, sends a request to the main server and
blocks in sync_on_event() until the receiver thread marks the event as DONE.

Waiting is done on a threading.Condition (no busy polling).  The wait wakes up
every WAIT_SLICE_S seconds to re-check the error / abort state, so writers that
mutate tracking_dict directly (NerlWorld sets tracking_dict[MAIN_SERVER_ERROR]
to DONE to interrupt a run) are noticed within WAIT_SLICE_S.

Each event has a timeout (DEFAULT_TIMEOUTS, seconds, None = wait forever) that
can be changed with the environment variable NERLNET_EVENT_TIMEOUT_<EVENT_NAME>
(e.g. NERLNET_EVENT_TIMEOUT_UPDATE_CSV=1800, "none" = no timeout) or with
set_timeouts() / ApiServer.set_timeouts().  Precedence: set_timeouts() >
environment > DEFAULT_TIMEOUTS.

Failures raise the errors of nerl_errors.py, all of them AssertionError
subclasses (backwards compatible with the previous assert based sync):
NerlnetTimeoutError, NerlnetMainServerError and NerlnetAbortedError.
"""

import os
import threading
import time
from logger import *
from nerl_errors import NerlnetSyncError, NerlnetTimeoutError, NerlnetMainServerError, NerlnetAbortedError

EVENT_TIMEOUT_ENV_PREFIX = "NERLNET_EVENT_TIMEOUT_"
NO_TIMEOUT_STRINGS = ("", "none", "inf", "infinite", "off", "0")
MAIN_SERVER_ERROR_REASON_SEPARATOR = '|' # main_server_error|<reason>


class EventSync():
    # api server events
    SEND_JSONS = 0
    RESTART = 4
    TERMINATE = 7
    # experiment flow events
    UPDATE_CSV = 1
    UPDATE_PHASE = 2
    START_CASTING = 3
    RESULTS = 8
    # communication stats
    COMMUNICATION_STATS = 6
    # error events
    MAIN_SERVER_ERROR = 5

    DONE = 1
    WAIT = 2
    INIT = 3

    # sync_on_event(event) without a timeout argument uses the timeout of the event
    DEFAULT = object()
    # waits wake up at least this often to re-check error / abort state (seconds)
    WAIT_SLICE_S = 0.25

    EVENT_NAMES = {
        SEND_JSONS: "SEND_JSONS",
        UPDATE_CSV: "UPDATE_CSV",
        UPDATE_PHASE: "UPDATE_PHASE",
        START_CASTING: "START_CASTING",
        RESTART: "RESTART",
        MAIN_SERVER_ERROR: "MAIN_SERVER_ERROR",
        COMMUNICATION_STATS: "COMMUNICATION_STATS",
        TERMINATE: "TERMINATE",
        RESULTS: "RESULTS",
    }

    # seconds, None = no timeout (casting time depends on the dataset and the cluster)
    DEFAULT_TIMEOUTS = {
        SEND_JSONS: 180,
        UPDATE_CSV: 900,
        UPDATE_PHASE: 120,
        START_CASTING: None,
        COMMUNICATION_STATS: 120,
        TERMINATE: 10,
        RESULTS: 300,
        RESTART: 120,
    }

    def __init__(self):
        self._cond = threading.Condition(threading.RLock())
        self._timeouts_override = {}
        self._error_reason = None
        self._abort_reason = None
        self.done_actions_dict = self.generate_done_actions_dict()
        self.tracking_dict = self.generate_tracking_dict()

    # ------------------------------------------------------------------
    # Event names / validation
    # ------------------------------------------------------------------
    def get_event_done(self, event_done_str: str):
        """Map an ack string of the main server (e.g. update_csv_done) to its event."""
        event_key = event_done_str.split(MAIN_SERVER_ERROR_REASON_SEPARATOR, 1)[0].strip()
        if event_key not in self.done_actions_dict:
            raise NerlnetSyncError(f"unknown event '{event_done_str}'")
        return self.done_actions_dict[event_key]

    def get_event_name(self, event) -> str:
        return self.EVENT_NAMES.get(event, str(event))

    def _check_event(self, event):
        if event not in self.done_actions_dict.values() or event not in self.tracking_dict:
            raise NerlnetSyncError(f"unknown event {event}", event)

    # ------------------------------------------------------------------
    # Timeouts
    # ------------------------------------------------------------------
    def set_timeouts(self, timeouts: dict):
        """
        Override event timeouts: {event or event name: seconds or None}.
        Event names are case insensitive (e.g. "update_csv" or EventSync.UPDATE_CSV).
        """
        for key, value in timeouts.items():
            event = self._event_from_key(key)
            self._timeouts_override[event] = None if value is None else float(value)

    def _event_from_key(self, key):
        if isinstance(key, str):
            for event, name in self.EVENT_NAMES.items():
                if name == key.strip().upper():
                    return event
            raise ValueError(f"unknown event name '{key}' (known: {', '.join(self.EVENT_NAMES.values())})")
        if key not in self.EVENT_NAMES:
            raise ValueError(f"unknown event {key}")
        return key

    def get_timeout(self, event):
        """Timeout in seconds of an event (None = no timeout)."""
        if event in self._timeouts_override:
            return self._timeouts_override[event]
        env_value = os.environ.get(f"{EVENT_TIMEOUT_ENV_PREFIX}{self.get_event_name(event)}")
        if env_value is not None:
            if env_value.strip().lower() in NO_TIMEOUT_STRINGS:
                return None
            try:
                return float(env_value)
            except ValueError:
                LOG_WARNING(f"ignoring {EVENT_TIMEOUT_ENV_PREFIX}{self.get_event_name(event)}={env_value} (expected seconds or 'none')")
        return self.DEFAULT_TIMEOUTS.get(event, None)

    # ------------------------------------------------------------------
    # Wait / done
    # ------------------------------------------------------------------
    def set_event_wait(self, event):
        self._check_event(event)
        with self._cond:
            if self.tracking_dict[event] == self.INIT:
                self.tracking_dict[event] = self.WAIT
                return True
            return False

    def reset_event(self, event):
        """
        Back to INIT (whatever the state), so a following set_event_wait() arms it again.
        Use before re-sending a request whose event already completed (DONE) or timed out
        (WAIT), e.g. a second send_jsons_to_devices() without reset().
        """
        self._check_event(event)
        with self._cond:
            self.tracking_dict[event] = self.INIT

    def sync_on_event(self, event, timeout = DEFAULT):
        """
        Block until event is no longer WAIT.
        Raises NerlnetTimeoutError, NerlnetMainServerError or NerlnetAbortedError.
        """
        self._check_event(event)
        if timeout is self.DEFAULT:
            timeout = self.get_timeout(event)
        deadline = None if timeout is None else time.monotonic() + timeout
        with self._cond:
            while True:
                if self.tracking_dict[event] != self.WAIT:
                    return
                self._raise_if_failed(event)
                wait_slice = self.WAIT_SLICE_S
                if deadline is not None:
                    remaining = deadline - time.monotonic()
                    if remaining <= 0:
                        event_name = self.get_event_name(event)
                        LOG_ERROR(f"Timeout waiting for event {event_name} ({timeout} s)")
                        raise NerlnetTimeoutError(f"timeout waiting for event {event_name} after {timeout} s "
                                                  f"(set {EVENT_TIMEOUT_ENV_PREFIX}{event_name} or ApiServer.set_timeouts() to change it)",
                                                  event, timeout)
                    wait_slice = min(wait_slice, remaining)
                self._cond.wait(wait_slice)

    def _raise_if_failed(self, event):
        if self._abort_reason is not None:
            raise NerlnetAbortedError(f"waiting for event {self.get_event_name(event)} aborted: {self._abort_reason}",
                                      event, self._abort_reason)
        if self.get_error_status():
            reason = self._error_reason or "main server error"
            raise NerlnetMainServerError(f"main server error while waiting for event {self.get_event_name(event)}: {reason}",
                                         event, reason)

    def get_event_status(self, event):
        self._check_event(event)
        return self.tracking_dict[event]

    def get_error_status(self):
        error_events = [self.MAIN_SERVER_ERROR]
        for event in error_events:
            if self.tracking_dict.get(event) == self.DONE:
                LOG_ERROR(f"Main Server Error")
                return True
        return False

    def get_error_reason(self):
        return self._error_reason

    def set_event_done(self, event):
        """
        Mark a WAIT event as DONE and wake up the waiters. Returns True if the state changed.
        Idempotent: duplicate acks (already DONE) and stale acks of an event nobody waits
        for (INIT, e.g. a retransmitted ack that arrives after reset()) are ignored.
        """
        self._check_event(event)
        with self._cond:
            if self.tracking_dict[event] != self.WAIT:
                return False
            self.tracking_dict[event] = self.DONE
            if event == self.MAIN_SERVER_ERROR and self._error_reason is None:
                self._error_reason = "main server error"
            self._cond.notify_all()
            return True

    def signal_error(self, reason: str = ""):
        """The main server reported an error: every wait raises NerlnetMainServerError."""
        with self._cond:
            self._error_reason = reason or "main server error"
            self.tracking_dict[self.MAIN_SERVER_ERROR] = self.DONE
            self._cond.notify_all()
        LOG_ERROR(f"Main Server Error: {self._error_reason}")

    def clear_error(self):
        """Forget a main server error of an earlier request (MAIN_SERVER_ERROR back to WAIT)."""
        with self._cond:
            self._error_reason = None
            self.tracking_dict[self.MAIN_SERVER_ERROR] = self.WAIT

    def abort(self, reason: str = ""):
        """Abort the current and future waits (until reset()) with NerlnetAbortedError."""
        with self._cond:
            self._abort_reason = reason or "aborted"
            self._cond.notify_all()

    def is_aborted(self):
        return self._abort_reason is not None

    def reset(self):
        """Back to the initial state; timeout overrides are kept."""
        with self._cond:
            self._error_reason = None
            self._abort_reason = None
            self.done_actions_dict = self.generate_done_actions_dict()
            self.tracking_dict = self.generate_tracking_dict()
            self._cond.notify_all()

    def generate_done_actions_dict(self):
        done_actions_dict = {
            # recieve actions from main server
            "received_jsons_done" : self.SEND_JSONS, # means devices setup is done
            "update_csv_done" : self.UPDATE_CSV,
            "update_phase_done" : self.UPDATE_PHASE,
            "start_casting_done" : self.START_CASTING,
            "restart_done" : self.RESTART,  # Todo Guy please implement it
            "communication_stats_done" : self.COMMUNICATION_STATS,
            "terminate_done" : self.TERMINATE,
            "results_done" : self.RESULTS,
            "main_server_error" : self.MAIN_SERVER_ERROR,

        }
        return done_actions_dict

    def generate_tracking_dict(self):
        tracking_dict = {
            self.SEND_JSONS: self.INIT,
            self.UPDATE_CSV: self.INIT,
            self.UPDATE_PHASE: self.INIT,
            self.START_CASTING: self.INIT,
            self.RESTART: self.INIT,
            self.COMMUNICATION_STATS: self.INIT,
            self.TERMINATE: self.INIT,
            self.RESULTS: self.INIT,
            self.MAIN_SERVER_ERROR: self.WAIT # ERROR EVENTS ALWAYS START IN WAIT STATE

        }
        return tracking_dict
