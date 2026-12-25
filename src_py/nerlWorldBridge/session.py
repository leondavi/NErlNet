################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
ExperimentSession drives the maintained ApiServer exactly like the example
notebooks do (initialization -> send_jsons_to_devices -> run_current_experiment_phase
-> generate_stats -> next_experiment_phase ...) and reports every step as a
protocol event. The protocol itself is never re-implemented here: transmitter
calls are only *wrapped* to learn which step is currently running.
"""

import errno
import json
import logging
import os
import socket
import sys
import tempfile
import threading
import time
from datetime import datetime

from protocol import to_jsonable
from results import PhaseResultsCollector, live_fl_rounds, rounds_of_phase, unsent_rounds, write_results


def default_results_dir(experiment_name: str) -> str:
    """
    <runtime root>/results/nerlworld/<experiment> (private, see apiServer/nerl_paths.py);
    a per-user directory under the temp dir when nerl_paths cannot be imported.
    """
    safe_name = "".join(ch if ch.isalnum() or ch in "._-" else "-" for ch in str(experiment_name)).strip(".-") or "experiment"
    try:
        import nerl_paths
        base = nerl_paths.results_dir()
    except ImportError:
        uid = os.geteuid() if hasattr(os, "geteuid") else "user"
        base = os.path.join(tempfile.gettempdir(), f"nerlnet-{uid}", "results")
    return os.path.join(base, "nerlworld", safe_name)

DEFAULT_SEND_JSONS_TIMEOUT_S = 60
FL_POLL_INTERVAL_S = 1.0  # live FL round polling cadence while a phase runs



# How long a run waits for a previous run's ApiServer receiver to release the apiServer port.
RECEIVER_PORT_WAIT_S = 6.0

class SessionError(Exception):
    """A user-facing error with an optional suggested fix."""

    def __init__(self, message: str, hint: str = ""):
        super().__init__(message)
        self.hint = hint


class StepTracker():
    """
    Converts "step X has begun" notifications into started/done event pairs.
    Entering a new step implicitly finishes the previous one because the
    ApiServer only moves on after the previous acknowledgement arrived.
    """

    def __init__(self, emitter):
        self.emitter = emitter
        self.current = None
        self.phase = None

    def begin_phase(self, phase_index):
        self.phase = phase_index
        self.current = None

    def enter(self, step: str):
        if self.current == step:
            return
        if self.current is not None:
            self.emitter.emit("step", step=self.current, state="done", phase=self.phase)
        self.current = step
        self.emitter.emit("step", step=step, state="started", phase=self.phase)

    def finish(self, state: str = "done"):
        if self.current is not None:
            self.emitter.emit("step", step=self.current, state=state, phase=self.phase)
        self.current = None


def phase_name_of(phase) -> str:
    """Name of an ExperimentPhase ("" when unknown: then no round is filtered out)."""
    try:
        return str(phase.get_name()) if phase is not None else ""
    except Exception:
        return ""


class FlRoundWatcher():
    """
    Streams federated-learning round records while a phase runs, so NerlWorld's
    FL dashboard updates live. Inert when the ApiServer has no FL support.
    """

    def __init__(self, emitter, phase, phase_index: int, flow=None):
        self.emitter = emitter
        self.phase = phase
        self.flow = flow
        self.phase_index = phase_index
        self.phase_name = phase_name_of(phase)
        self.sent_keys = set()  # round_key() of the rounds already emitted
        self.poll_lock = threading.Lock()  # stop() flushes while the watcher thread may be polling
        self.stop_event = threading.Event()
        self.thread = threading.Thread(target=self._loop, name="nerlworld-fl-watcher", daemon=True)

    def start(self):
        self.thread.start()

    def stop(self):
        self.stop_event.set()
        self.poll()  # flush the last rounds

    def poll(self):
        with self.poll_lock:
            rounds = rounds_of_phase(live_fl_rounds(self.phase, self.flow, jsonable=False), self.phase_name)
            # by key, not by position: the rounds come sorted by (collaboration, round), so a round
            # of one collaboration lands before rounds of another that were already emitted
            for record in unsent_rounds(rounds, self.sent_keys):
                self.emitter.emit("fl_round", phase=self.phase_index, round=to_jsonable(record))

    def _loop(self):
        while not self.stop_event.wait(FL_POLL_INTERVAL_S):
            self.poll()


class ExperimentSession():
    """One experiment run. A bridge process hosts at most one session (ApiServer is a singleton)."""

    def __init__(self, emitter, nerlnet_path: str, api_factory=None):
        self.emitter = emitter
        self.nerlnet_path = nerlnet_path
        self.api_factory = api_factory or self._default_api_factory
        self.preflight_enabled = api_factory is None
        self.api = None
        self.flow = None
        self.args = {}
        self.experiment_name = ""
        self.results_dir = ""
        self.phase_records = []
        self.errors = []
        self.started_at = None
        self.tracker = StepTracker(emitter)
        self.cancel_event = threading.Event()
        self.abort_reason = None
        self.context = {"python": sys.executable}

    # ------------------------------------------------------------------
    # Commands
    # ------------------------------------------------------------------
    def init(self, args: dict) -> dict:
        """Create the ApiServer, parse the JSON files and start the receiver."""
        if self.api is not None:
            raise SessionError("session already initialised", "Restart the bridge to run another experiment.")
        args = self._with_base_dir(args)
        dc, conn, exp = (self._require_file(args, key) for key in ("dc", "conn", "exp"))
        csv_path = args.get("csv_path") or ""
        if csv_path and not os.path.isfile(csv_path):
            raise SessionError(f"CSV override not found: {csv_path}", "Pick an existing CSV file in the Setup tab.")
        with open(exp, encoding="utf-8") as handle:
            exp_json = json.load(handle)
        with open(dc, encoding="utf-8") as handle:
            dc_json = json.load(handle)
        self.args = dict(args)
        self.experiment_name = args.get("experiment_name") or exp_json.get("experimentName", "experiment")
        self.results_dir = args.get("results_dir") or default_results_dir(self.experiment_name)
        self.started_at = datetime.now().isoformat(timespec="seconds")

        receiver_ip, receiver_port = self._api_server_address(dc_json)
        self.context["main_server"] = self._main_server_description(dc_json)
        if self.preflight_enabled:
            self._check_receiver_bindable(receiver_ip, receiver_port)

        self.emitter.emit("step", step="init", state="started", phase=None)
        self.api = self.api_factory(dc)
        # ApiServer.send_jsons_to_devices asks the JsonDirParser for the files selected by index;
        # NerlWorld picks files by path, so answer with the paths directly.
        self.api.getUserJsons = lambda: (dc, conn, exp)
        try:
            self.api.initialization(self.experiment_name, dc, conn, exp, csv_path)
        except SystemExit:
            # ApiServer calls sys.exit() when its Flask receiver cannot start.
            raise SessionError(f"the ApiServer receiver could not listen on http://{receiver_ip}:{receiver_port}",
                               "The apiServer device IP in the DC file must belong to this machine and its port must be free.")
        self.flow = self.api.get_experiment_flow(self.experiment_name)
        self._instrument()
        self.emitter.emit("step", step="init", state="done", phase=None)
        return self.describe()

    def send_jsons(self, args: dict = None) -> dict:
        """Distribute the DC + connection map (and torch artifacts) through the main server."""
        self._require_init()
        args = args or {}
        timeout = float(args.get("timeout_s", self.args.get("send_jsons_timeout_s", DEFAULT_SEND_JSONS_TIMEOUT_S)))
        self.emitter.emit("step", step="send_jsons", state="started", phase=None)
        try:
            self._with_timeout(timeout, "sending the JSON files to the devices", self.api.send_jsons_to_devices)
        except BaseException:
            self.emitter.emit("step", step="send_jsons", state="failed", phase=None)
            raise
        self.emitter.emit("step", step="send_jsons", state="done", phase=None)
        return {"sent": True}

    def run_phase(self, args: dict = None) -> dict:
        """Run the current phase, collect its statistics and advance to the next one."""
        self._require_init()
        self._raise_if_cancelled()
        if not self.api.experiment_phase_is_valid():
            raise SessionError("there are no more phases to run", "Start a new run to repeat the experiment.")
        index = self.flow.current_exp_phase_index
        total = len(self.flow.exp_phase_list)
        phase = self.flow.get_current_experiment_phase()
        name, phase_type = phase.get_name(), phase.get_phase_type()
        timeout = float(self.args.get("phase_timeout_s", 0) or 0)

        self.tracker.begin_phase(index)
        self.emitter.emit("phase", state="started", index=index, total=total, name=name, phase_type=phase_type)
        started = time.monotonic()
        watcher = FlRoundWatcher(self.emitter, phase, index, self.flow)
        watcher.start()
        try:
            self._with_timeout(timeout, f"phase '{name}'", self.api.run_current_experiment_phase)
            self.tracker.finish()
        except BaseException:
            watcher.stop()
            self.tracker.finish("failed")
            self.emitter.emit("phase", state="failed", index=index, total=total, name=name, phase_type=phase_type,
                              duration_s=time.monotonic() - started)
            raise
        duration = time.monotonic() - started
        watcher.stop()

        self.emitter.emit("step", step="results", state="started", phase=index)
        stats = self.flow.generate_stats(phase)
        record = PhaseResultsCollector(stats, index, name, phase_type, duration, phase=phase).collect()
        if not record.get("fl_rounds"):
            # Older Stats without FL support: fall back to the flow-wide table
            # (its rounds of this phase only).
            record["fl_rounds"] = rounds_of_phase(live_fl_rounds(None, self.flow), name)
        self.phase_records.append(record)
        self.emitter.emit("step", step="results", state="done", phase=index)
        self.emitter.emit("phase_results", index=index, results=record)
        self.emitter.emit("phase", state="finished", index=index, total=total, name=name, phase_type=phase_type,
                          duration_s=duration, results_partial=record["results_partial"],
                          missing_results_chunks=record["missing_results_chunks"])

        self.api.next_experiment_phase()
        return {"index": index, "has_next": bool(self.api.experiment_phase_is_valid())}

    def run_all(self, args: dict = None) -> dict:
        """
        send_jsons (unless already done) + every remaining phase + export. With the run option
        end_session_after_run (in these args or the init args) the session is ended on every device
        once the phases completed: the devices keep NerlnetRun.sh running and wait for the next run.
        """
        self._require_init()
        args = args or {}
        ok = True
        try:
            if args.get("send_jsons", True):
                self.send_jsons(args)
            while self.api.experiment_phase_is_valid():
                self._raise_if_cancelled()
                self.run_phase()
            if args.get("end_session_after_run", self.args.get("end_session_after_run", False)):
                self._end_session_after_run()
        except BaseException as err:
            ok = False
            self.errors.append(f"{type(err).__name__}: {err}")
            raise
        finally:
            exported = self._safe_export()
            self.emitter.emit("finished", ok=ok and not self.cancel_event.is_set(),
                              cancelled=self.cancel_event.is_set(), results_dir=self.results_dir,
                              files=exported)
        return {"phases": len(self.phase_records), "results_dir": self.results_dir}

    def export(self, args: dict = None) -> dict:
        """Write results.json and per-phase CSV files into the results directory."""
        args = args or {}
        if args.get("results_dir"):
            self.results_dir = args["results_dir"]
        if not self.results_dir:
            raise SessionError("no results directory configured", "Run 'init' first or pass results_dir.")
        self.emitter.emit("step", step="export", state="started", phase=None)
        files = write_results(self.results_dir, self.run_record())
        self.emitter.emit("step", step="export", state="done", phase=None)
        return {"results_dir": self.results_dir, "files": files}

    def statistics(self, args: dict = None) -> dict:
        """
        Collect communication statistics from the main server now (between phases,
        e.g. in step mode). Returns {comm, perf_clients, frequencies}.
        """
        self._require_init()
        if not self.api.experiment_phase_is_valid():
            raise SessionError("statistics can only be collected while a phase is pending",
                               "Use step mode and collect statistics between phases.")
        phase = self.flow.get_current_experiment_phase()
        # through the tracker: the wrapped transmitter.statistics enters the same step (no second "started")
        self.tracker.begin_phase(None)
        self.tracker.enter("statistics")
        try:
            self.api.communication_stats()
            record = PhaseResultsCollector(self.flow.generate_stats(phase), self.flow.current_exp_phase_index,
                                           phase.get_name(), "statistics", 0.0).collect()
        except BaseException:
            self.tracker.finish("failed")
            raise
        self.tracker.finish()
        return {"comm": record["comm"], "perf_clients": record["perf_clients"], "frequencies": record["frequencies"]}

    def end_session(self, args: dict = None) -> dict:
        """
        End the experiment session on the devices (POST /session/end on port 8484): entities, models and
        transport are torn down, NerlnetRun.sh keeps running. args: devices (IPs; default: the devices of
        the initialised DC file or of args.dc), session_id ("current" = the session this bridge started,
        null = any; default "current" after init, else null), port (8484).
        Returns {"devices": {ip: {"result", "http_status", "session", "current_id", "error"}},
                 "ended": n, "no_session": n, "failed": [ip, ...]}.
        """
        args = args or {}
        port = int(args.get("port", 8484))
        session_id = args.get("session_id", "current" if self.api is not None else None)
        self.emitter.emit("step", step="end_session", state="started", phase=None)
        try:
            if self.api is not None and hasattr(self.api, "end_session") and not args.get("dc"):
                report = self.api.end_session(devices=args.get("devices"), session_id=session_id, port=port)
            else:
                nerl_discovery = self._nerl_discovery()
                expected = None if session_id == "current" else session_id
                report = {ip: nerl_discovery.end_session(ip, port, expected) for ip in self._devices_from(args)}
        except BaseException:
            self.emitter.emit("step", step="end_session", state="failed", phase=None)
            raise
        summary = self._session_summary(report)
        self.emitter.emit("step", step="end_session", state="done" if not summary["failed"] else "failed", phase=None)
        return summary

    def device_sessions(self, args: dict = None) -> dict:
        """{"devices": {ip: {"reachable", "state", "session"}}} (GET /status of every device; args as end_session)."""
        args = args or {}
        port = int(args.get("port", 8484))
        timeout = float(args.get("timeout_s", 5.0))
        nerl_discovery = self._nerl_discovery()
        devices = self._devices_from(args)
        from concurrent.futures import ThreadPoolExecutor
        with ThreadPoolExecutor(max_workers=max(1, min(32, len(devices)))) as pool:
            results = list(pool.map(lambda ip: nerl_discovery.device_status(ip, port, timeout), devices))
        return {"devices": {r["ip"]: {k: r[k] for k in ("reachable", "state", "session")} for r in results}}

    def discover(self, args: dict = None) -> dict:
        """
        The Nerlnet devices of the LAN (apiServer/nerl_discovery.discover). args: timeout_s (1.5), port (8484),
        broadcast (true), sweep (null = fallback, "auto", CIDR string/list, false), targets ([ip]), max_hosts (1024).
        Returns {"hosts": [...]}.
        """
        args = args or {}
        hosts = self._nerl_discovery().discover(timeout=float(args.get("timeout_s", 1.5)), port=int(args.get("port", 8484)),
                                                broadcast=bool(args.get("broadcast", True)),
                                                sweep=args.get("sweep"), targets=args.get("targets") or None,
                                                max_hosts=int(args.get("max_hosts", 1024)))
        return {"hosts": hosts}

    def cancel(self, args: dict = None) -> dict:
        """Ask the running command to stop as soon as possible."""
        self.cancel_event.set()
        self._abort_waits("cancelled by the user")
        return {"cancelled": True}

    def close(self):
        """
        The process is exiting (after cancel() and the worker stopped): stop the apiServer's receiver,
        close its transmitter and abort its waits, so the receiver port is released now and not only
        when the interpreter exits (a worker still blocked in a device request keeps it bound until then).
        """
        api = self.api
        terminate = getattr(api, "terminate", None)
        if callable(terminate):
            try:
                terminate()
            except Exception as error: # exiting anyway: never let the cleanup fail the exit
                logging.getLogger(__name__).warning(f"apiServer cleanup failed: {error}")

    # ------------------------------------------------------------------
    # Helpers
    # ------------------------------------------------------------------
    def describe(self) -> dict:
        phases = []
        for phase in self.flow.exp_phase_list if self.flow else []:
            pieces = [{"source": sp.get_source_name(), "workers": sp.get_target_workers(),
                       "batches": sp.get_num_of_batches()} for sp in phase.get_sources_pieces()]
            phases.append({"name": phase.get_name(), "phase_type": phase.get_phase_type(), "source_pieces": pieces})
        return {"experiment_name": self.experiment_name, "results_dir": self.results_dir,
                "main_server": self.context.get("main_server", ""), "phases": phases}

    def run_record(self) -> dict:
        return {
            "experiment_name": self.experiment_name,
            "started_at": self.started_at,
            "finished_at": datetime.now().isoformat(timespec="seconds"),
            "nerlnet_path": self.nerlnet_path,
            "python": sys.executable,
            "files": {key: self.args.get(key, "") for key in ("dc", "conn", "exp", "csv_path")},
            # Precision/variant metadata chosen in NerlWorld (wire nerltensorType, torch model_dtype).
            "precision": self.args.get("precision", {}),
            "variant": self.args.get("variant", ""),
            "cancelled": self.cancel_event.is_set(),
            "errors": list(self.errors),
            "phases": list(self.phase_records),
        }

    def _safe_export(self) -> list:
        try:
            return self.export().get("files", [])
        except Exception as err:
            self.emitter.emit("log", level="error", source="bridge", message=f"exporting results failed: {err}")
            return []

    def _end_session_after_run(self):
        """run option end_session_after_run: a failure is reported, the run itself stays successful."""
        try:
            summary = self.end_session({})
        except Exception as err:
            self.emitter.emit("log", level="error", source="bridge", message=f"ending the session after the run failed: {err}")
            return
        if summary["failed"]:
            self.emitter.emit("log", level="warning", source="bridge",
                              message=f"the session could not be ended on {', '.join(summary['failed'])}")

    @staticmethod
    def _session_summary(report: dict) -> dict:
        results = [outcome.get("result") for outcome in report.values()]
        return {"devices": report,
                "ended": results.count("ended"),
                "no_session": results.count("no_session"),
                "failed": [ip for ip, outcome in report.items() if outcome.get("result") not in ("ended", "no_session")]}

    def _nerl_discovery(self):
        try:
            import nerl_discovery
        except ImportError:
            sys.path.append(os.path.join(self.nerlnet_path, "src_py", "apiServer"))
            import nerl_discovery
        return nerl_discovery

    def _devices_from(self, args: dict) -> list:
        """args.devices, else the devices of args.dc, else those of the initialised DC file."""
        devices = args.get("devices")
        if isinstance(devices, str):
            devices = [devices]
        if not devices:
            dc_path = args.get("dc") or self.args.get("dc")
            if dc_path:
                with open(dc_path, encoding="utf-8") as handle:
                    dc_json = json.load(handle)
                devices = [d.get("ipv4") for d in dc_json.get("devices", []) if d.get("ipv4")]
        if not devices:
            raise SessionError("no devices to address", "Pass 'devices' (IPs) or 'dc' (a DC file), or send 'init' first.")
        return list(dict.fromkeys(str(d) for d in devices))

    def _require_init(self):
        if self.api is None:
            raise SessionError("the session is not initialised", "Send the 'init' command first.")

    def _raise_if_cancelled(self):
        if self.cancel_event.is_set():
            raise SessionError("run cancelled by the user",
                               "Restart Nerlnet on the devices before running again (Cluster tab -> Restart).")

    @staticmethod
    def _with_base_dir(args: dict) -> dict:
        """
        init option base_dir (protocol 2, remote controller): relative dc/conn/exp/csv_path/results_dir
        are relative to it (the run's work directory on this host) and results_dir defaults to
        <base_dir>/results. Without base_dir the paths are used as given (relative to the checkout).
        """
        base_dir = args.get("base_dir") or ""
        if not base_dir:
            return args
        base_dir = os.path.abspath(os.path.expanduser(str(base_dir)))
        if not os.path.isdir(base_dir):
            raise SessionError(f"work directory not found: {base_dir}",
                               "Upload the inputs again (start the run again from NerlWorld).")
        resolved = dict(args)
        resolved["base_dir"] = base_dir
        for key in ("dc", "conn", "exp", "csv_path", "results_dir"):
            value = resolved.get(key)
            if value and not os.path.isabs(str(value)):
                resolved[key] = os.path.join(base_dir, str(value))
        if not resolved.get("results_dir"):
            resolved["results_dir"] = os.path.join(base_dir, "results")
        return resolved

    @staticmethod
    def _require_file(args: dict, key: str) -> str:
        path = args.get(key)
        if not path:
            raise SessionError(f"missing '{key}' file path", "Choose the dc/conn/exp files in the Setup tab.")
        if not os.path.isfile(path):
            raise SessionError(f"{key} file not found: {path}", "Choose an existing file in the Setup tab.")
        return os.path.abspath(path)

    def _instrument(self):
        """Wrap transmitter / phase methods so that each protocol step is reported."""
        transmitter = getattr(self.api, "transmitter", None)
        if transmitter is not None:
            for method, step in (("update_csv", "send_data"), ("clients_set_phase", "set_phase"),
                                 ("start_casting", "casting"), ("statistics", "statistics")):
                self._wrap(transmitter, method, step)
        for phase in self.flow.exp_phase_list if self.flow else []:
            self._wrap(phase, "process_experiment_phase_data", "processing")

    def _wrap(self, obj, method_name: str, step: str):
        original = getattr(obj, method_name, None)
        if original is None:
            return
        tracker = self.tracker

        def wrapped(*args, **kwargs):
            tracker.enter(step)
            return original(*args, **kwargs)
        setattr(obj, method_name, wrapped)

    def _with_timeout(self, seconds: float, what: str, func):
        """Run func; if it is still blocked after `seconds`, break the ApiServer wait loops."""
        if not seconds or seconds <= 0:
            return self._translate_abort(func)
        timer = threading.Timer(seconds, self._abort_waits, args=(f"{what} timed out after {int(seconds)}s",))
        timer.daemon = True
        timer.start()
        try:
            return self._translate_abort(func)
        finally:
            timer.cancel()

    def _translate_abort(self, func):
        try:
            return func()
        except AssertionError:
            if self.abort_reason:
                raise SessionError(self.abort_reason, "")
            raise

    def _abort_waits(self, reason: str):
        """
        EventSync.sync_on_event() asserts that MAIN_SERVER_ERROR is not DONE on every poll;
        flipping it makes every blocked wait raise, which is the only way to interrupt it.
        """
        self.abort_reason = reason
        syncs = []
        if self.api is not None:
            syncs.append(getattr(self.api, "apiserver_event_sync", None))
        if self.flow is not None:
            syncs.append(self.flow.get_events_sync())
        for sync in syncs:
            if sync is None:
                continue
            if hasattr(sync, "abort"):          # newer EventSync: raises NerlnetSyncError in waiters
                sync.abort(reason)
            elif hasattr(sync, "tracking_dict"):  # older EventSync: waiters assert on the error flag
                sync.tracking_dict[sync.MAIN_SERVER_ERROR] = sync.DONE

    @staticmethod
    def _entity_ip(dc_json: dict, entity: str) -> str:
        for device in dc_json.get("devices", []):
            if entity in [e.strip() for e in str(device.get("entities", "")).split(",")]:
                return device.get("ipv4", "")
        return ""

    def _api_server_address(self, dc_json: dict):
        port = str(dc_json.get("apiServer", {}).get("port", ""))
        return self._entity_ip(dc_json, "apiServer"), port

    def _main_server_description(self, dc_json: dict) -> str:
        port = dc_json.get("mainServer", {}).get("port", "")
        return f"the main server (http://{self._entity_ip(dc_json, 'mainServer')}:{port}, init port 8484)"

    @staticmethod
    def _check_receiver_bindable(ip: str, port: str):
        """
        ApiServer silently skips starting its receiver when the port is busy, which makes
        the run hang forever waiting for acks. Detect that (and non-local IPs) up front.
        """
        if not ip or not str(port).isdigit():
            raise SessionError("the DC file does not define the apiServer device/port",
                               "Add 'apiServer' to the entities of the device that runs NerlWorld.")
        # a previous run's receiver may still be releasing the port (a sweep starts the next
        # variant right after the last one): retry for a few seconds before giving up
        deadline = time.monotonic() + RECEIVER_PORT_WAIT_S
        while True:
            try:
                ExperimentSession._try_bind(ip, port)
                return
            except OSError as err:
                if getattr(err, "errno", None) == errno.EADDRINUSE and time.monotonic() < deadline:
                    time.sleep(0.25)
                    continue
                ExperimentSession._raise_bind_error(err, ip, port)

    @staticmethod
    def _try_bind(ip: str, port: str):
        sock = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        try:
            if os.name != 'nt':
                # as the receiver binds (receiver._bind_listen_socket): TIME_WAIT sockets of a previous run are not "in use"
                sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
            sock.bind((ip, int(port)))
        finally:
            sock.close()

    @staticmethod
    def _raise_bind_error(err: OSError, ip: str, port: str):
        if isinstance(err, socket.gaierror):
            raise SessionError(f"apiServer IP '{ip}' is not a valid address",
                               "Set the ipv4 of the device that hosts 'apiServer' to this computer's IP (Setup tab -> Devices).")
        if err.errno == errno.EADDRINUSE:
            raise SessionError(f"apiServer port {port} on {ip} is already in use",
                               "Close the other ApiServer (e.g. a Jupyter kernel) or change the apiServer port in the DC file.")
        if err.errno == errno.EADDRNOTAVAIL:
            raise SessionError(f"apiServer IP {ip} is not an address of this machine",
                               "Set the ipv4 of the device that hosts 'apiServer' to this computer's IP (Setup tab -> Devices).")
        raise err

    # ------------------------------------------------------------------
    # Default ApiServer construction (real Nerlnet environment)
    # ------------------------------------------------------------------
    def _default_api_factory(self, dc_path: str):
        """
        Import ApiServer from this checkout. Its JsonDirParser lists the JSON
        directories of ~/.nerlnet/settings.json (see apiServer/nerl_user_config.py);
        the folder of the selected DC file is put first so NerlWorld also works
        for workspaces outside those directories (files are picked by path anyway).
        """
        import jsonDirParser
        import networkComponents
        import nerl_user_config
        # Relative model paths are resolved against the dc folder, then NERLNET_PATH (this checkout).
        networkComponents.NERLNET_PATH = self.nerlnet_path
        from apiServer import ApiServer
        api = ApiServer()
        workspace_dir = os.path.dirname(os.path.abspath(dc_path))
        api.json_dir_parser = jsonDirParser.JsonDirParser(json_dirs=[workspace_dir] + nerl_user_config.get_json_dirs())
        return api
