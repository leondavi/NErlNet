################################################
# Nerlnet - 2024 GPL-3.0 license
# Authors: Noa Shapira, Ohad Adi, David Leon
#          Guy Perets, Haran Cohen, Dor Yerchi
################################################

import time
import threading
import traceback
import sys
import os
import json
import tempfile
import secrets
import nerl_paths
import posixpath
from contextlib import ExitStack
from singleton import Singleton
from huggingface_hub import HfApi, utils , snapshot_download
from experiment_flow import *
from pathlib import Path
from jsonDirParser import JsonDirParser
from transmitter import Transmitter
from networkComponents import NetworkComponents
from nerlPlanner.JsonDistributedConfigDefs import *
import globalVars as globe
import receiver
from definitions import *
from logger import *
from NerlComDB import *
from events_sync import *
from nerl_errors import *
from apiServerHelp import API_SERVER_HELP_STR
import links_properties
import router_policies
import tiles as tiles_config
import collaboration_params
import nerl_discovery

# DC field carrying the session id / name to every device: the main server forwards the DC file
# as it was received, so all the devices of a cluster share the session (docs/Discovery.md, "Sessions")
DC_SESSION_FIELD = "nerlnetSession"
SESSION_ID_HEADER = "x-nerl-session-id"
SESSION_NAME_HEADER = "x-nerl-session-name"

def new_session_id() -> str:
    """A fresh session id ([A-Za-z0-9._:-], accepted by the device initiators)."""
    return "api-" + secrets.token_hex(8)

def new_results_tag() -> int:
    """A random non-zero u32 identifying one run of a phase (header x-nerl-results-tag, NRES header)."""
    tag = 0
    while tag == 0:
        tag = secrets.randbits(32)
    return tag

# The receiver thread of this process (receiver.start_receiver); reset() / terminate() stop it.
_receiver_thread = None

def _reset_event(events_sync_inst, event):
    """Back to INIT (EventSync.reset_event; older / fake syncs without it are left as they are)."""
    reset_event = getattr(events_sync_inst, 'reset_event', None)
    if callable(reset_event):
        reset_event(event)

def _tag_partial_results(phase_stats, experiment_phase):
    """Copy results_partial / missing_results_chunks of the phase to its Stats object."""
    for attr, default in (('results_partial', False), ('missing_results_chunks', [])):
        try:
            setattr(phase_stats, attr, getattr(experiment_phase, attr, default))
        except AttributeError: # stats objects that do not take attributes
            pass

def _arm_event(events_sync_inst, event):
    """WAIT for a new request even when the event already completed (DONE) or timed out (WAIT)."""
    _reset_event(events_sync_inst, event)
    events_sync_inst.set_event_wait(event)

class ApiServer(metaclass=Singleton):
    def __init__(self):
        self.json_dir_parser = JsonDirParser()
        self.experiments_dict = {}
        self.current_exp = None
        self.apiserver_event_sync = EventSync() # pay attention! there are two kinds of syncs one for experiment phase events and one for api-server events
        self.next_expertiment_phase_exist = True      # flag to check if there are more phases to run
        self.event_timeouts = {}                      # {event or event name: seconds or None}, see set_timeouts()
        self._dc_path = None                          # dc / conn files given to initialization()
        self._conn_path = None
        self.session_id = None                        # session of the last send_jsons_to_devices() (devices' /status)
        self.session_name = None
        # end the session on every device after run_all_experiment_phases() completed (NerlWorld turns it on);
        # kept by reset()
        self.auto_end_session = getattr(self, 'auto_end_session', False)

        # Create a new folder for the results (below the private runtime root, see nerl_paths.py):
        nerl_paths.ensure_dir(EXPERIMENT_RESULTS_PATH)

    def get_experiment_flow(self, exp_name : str) -> ExperimentFlow:
        return self.experiments_dict[exp_name] if exp_name in self.experiments_dict else None

    def set_json_dir(self, custom_path : str):
        """Use only this directory (or the directories of a .nerlconfig file) for this session."""
        self.json_dir_parser = JsonDirParser(custom_path)

    # JSON directories: saved in ~/.nerlnet/settings.json and shared with NerlDesigner / NerlWorld
    def get_json_dirs(self) -> list:
        """The directories listed by showJsons(), highest priority first."""
        return self.json_dir_parser.get_json_dirs()

    def add_json_dir(self, path : str, position : int = None, create : bool = False) -> list:
        """Add a JSON directory (saved for every Nerlnet tool); position 0 = highest priority."""
        import nerl_user_config
        dirs = nerl_user_config.add_json_dir(path, position=position, create=create)
        self.refresh_jsons()
        return dirs

    def remove_json_dir(self, path : str) -> list:
        """Remove a JSON directory from the saved list (its files are not touched)."""
        import nerl_user_config
        dirs = nerl_user_config.remove_json_dir(path)
        self.refresh_jsons()
        return dirs

    def refresh_jsons(self):
        """Rescan the JSON directories (after adding files); showJsons() numbers may change."""
        self.json_dir_parser.refresh()
        return self.json_dir_parser

    def reset(self):
        """Stop the receiver, drop the transmitter and forget every experiment."""
        self._shutdown("ApiServer reset")
        # ApiServer is a singleton and the receiver and globalVars are modules: without this the last
        # experiment (its dataset and every phase's results) stays referenced after the reset
        if globe.experiment_focused_on in self.experiments_dict.values():
            globe.experiment_focused_on = None
        globe.components = None
        self.experiments_dict.clear()
        self.current_exp = None
        return self.__init__()

    def set_timeouts(self, timeouts : dict):
        """
        Override the timeouts (seconds, None = no timeout) of main server events, e.g.
            api_server.set_timeouts({"update_csv": 1800, "start_casting": None})
        Event names: send_jsons, update_csv, update_phase, start_casting, communication_stats,
        terminate, results, restart (see EventSync.DEFAULT_TIMEOUTS for the defaults).
        Applies to the current and future experiments.
        """
        EventSync().set_timeouts(timeouts) # validate before storing
        self.event_timeouts.update(timeouts)
        for events_sync_inst in self._all_event_syncs():
            events_sync_inst.set_timeouts(timeouts)

    def _all_event_syncs(self):
        event_syncs = [self.apiserver_event_sync]
        for experiment_flow in self.experiments_dict.values():
            event_syncs.append(experiment_flow.get_events_sync())
        return event_syncs

    def _stop_receiver(self):
        global _receiver_thread
        stop_receiver = getattr(receiver, 'stop_receiver', None)
        if not callable(stop_receiver):
            return False
        try:
            stop_receiver()
        except Exception as error:
            LOG_WARNING(f"Failed to stop the receiver: {error}")
            return False
        if _receiver_thread is not None:
            _receiver_thread.join(2)
            if not _receiver_thread.is_alive():
                _receiver_thread = None
        return True

    def _shutdown(self, reason : str):
        """Abort pending waits, stop the receiver and close the transmitter."""
        for events_sync_inst in self._all_event_syncs():
            events_sync_inst.abort(reason)
        self._stop_receiver()
        transmitter = getattr(self, 'transmitter', None)
        if transmitter is not None:
            if hasattr(transmitter, 'close'):
                transmitter.close()
            del self.transmitter
        self._release_receiver_references()

    @staticmethod
    def _release_receiver_references():
        """
        The receiver module keeps the transmitter (which holds the whole experiment flow) and the event
        sync of the last initialization(), and the federated / gossip records that arrived while no
        experiment was focused (written, never read): release them once the receiver is stopped.
        """
        config = getattr(getattr(receiver, 'receiver', None), 'config', None)
        if config is not None:
            for key in ('TRANSMITTER', 'GLOBE_COMPONNETNS', 'API_SERVER_EVENT_SYNC'):
                config.pop(key, None)
        for name in ('orphan_fl_rounds_db', 'orphan_gossip_mixes_db'):
            orphan_db = getattr(receiver, name, None)
            if orphan_db is not None and hasattr(orphan_db, 'clear'):
                orphan_db.clear()

    def help(self):
        print(API_SERVER_HELP_STR)        
    
    def __new_experiment(self, experiment_name : str, json_path: str, batch_size: int, network_componenets: NetworkComponents, csv_path = ""):
        previous_flow = self.experiments_dict.pop(experiment_name, None)
        if previous_flow is not None: # e.g. a notebook cell run again: the new experiment replaces the old one
            LOG_WARNING(f"Experiment {experiment_name} already exists - it is replaced (its results are released)")
            if globe.experiment_focused_on is previous_flow:
                globe.experiment_focused_on = None
            if self.current_exp is previous_flow:
                self.current_exp = None
        self.experiments_dict[experiment_name] = ExperimentFlow(experiment_name, batch_size, network_componenets)
        self.experiments_dict[experiment_name].parse_experiment_flow_json(json_path, csv_path)
        if self.event_timeouts:
            self.experiments_dict[experiment_name].get_events_sync().set_timeouts(self.event_timeouts)

    def experiment_focused_on(self, experiment_name):
        assert experiment_name in self.experiments_dict, "cannot focus on experiment that has never been created!"
        globe.experiment_focused_on = self.get_experiment_flow(experiment_name) # Get experiment instance from expirments dict
        self.current_exp = globe.experiment_focused_on # TODO the objective is to get rid of this global definitions

    @staticmethod
    def validate_jsons(dc_json, conn_json, log : bool = True) -> dict:
        """
        Checks a dc / conn pair before deploy with the validators the main server runs:
        linksProperties (links_properties.py), router policies - DC router entries,
        conn "routing", nerlnetSettings.routing (router_policies.py, see docs/Routing.md) -
        the image tiles of fusion collaborations (tiles.py, see docs/ImageTiles.md) and the
        strategy / participation parameters of collaborations (collaboration_params.py).
        dc_json / conn_json: decoded dicts, json strings or paths.
        Returns {"errors": [...], "warnings": [...], "infos": [...]} (logged when log is True).
        """
        link_errors = links_properties.validate(conn_json, dc_json)
        routing_errors, warnings, infos = router_policies.validate(dc_json, conn_json)
        tiles_errors, tiles_warnings = tiles_config.validate(dc_json)
        param_errors, param_warnings = collaboration_params.validate(dc_json)
        report = {"errors": link_errors + routing_errors + tiles_errors + param_errors,
                  "warnings": warnings + tiles_warnings + param_warnings, "infos": infos}
        if log:
            for message in report["errors"]:
                LOG_ERROR(f"Cluster configuration: {message}")
            for message in report["warnings"]:
                LOG_WARNING(f"Cluster configuration: {message}")
            for message in report["infos"]:
                LOG_INFO(f"Cluster configuration: {message}")
        return report

    def initialization(self, experiment_name : str, dc_json: str, conn_map_json, experiment_flow_json, csv_path = ""):
        dcData = self.json_dir_parser.json_from_path(dc_json)
        connData = self.json_dir_parser.json_from_path(conn_map_json)
        # same messages as the main server reports at deploy, before anything is sent
        report = self.validate_jsons(dcData, connData)
        if report["errors"]:
            raise NerlnetConfigError(f"invalid cluster configuration ({dc_json}, {conn_map_json}):\n  " +
                                     "\n  ".join(report["errors"]), **report)
        batch_size = int(dcData["nerlnetSettings"]["batchSize"])
        self._dc_path = dc_json
        self._conn_path = conn_map_json
        self.experiment_name = experiment_name        # default session name of send_jsons_to_devices()
        if self.apiserver_event_sync.is_aborted() or self.apiserver_event_sync.get_error_status(): # after terminate() / a main server error
            self.apiserver_event_sync = EventSync()
            self.apiserver_event_sync.set_timeouts(self.event_timeouts)

        # relative model paths of the dc file are resolved against its folder first
        globe.components = NetworkComponents(dcData, dc_dir=os.path.dirname(os.path.abspath(dc_json))) # move network component into experiment class
        # comDB = NerlComDB(globe.components)
        self.__new_experiment(experiment_name, experiment_flow_json, batch_size, globe.components, csv_path) # create new experiment
        self.experiment_focused_on(experiment_name)
        self.next_expertiment_phase_exist = True      # a new experiment starts at its first phase (also after an earlier run)

        globe.components.printComponents()
        LOG_INFO("Connections:")
        for key, val in connData['connectionsMap'].items():
            LOG_INFO(f"\t\t {key} : {val}")
        globe.experiment_focused_on.print()

        mainServerIP = globe.components.mainServerIp
        mainServerPort = globe.components.mainServerPort
        self.mainServerAddress = 'http://' + mainServerIP + ':' + mainServerPort

        # Initalize an instance for the transmitter (a new one per initialization: the main server or experiment may differ):
        old_transmitter = getattr(self, 'transmitter', None)
        if old_transmitter is not None and hasattr(old_transmitter, 'close'):
            old_transmitter.close()
        self.transmitter = Transmitter(self.current_exp, self.mainServerAddress)
        
        LOG_INFO("Initializing ApiServer receiver thread")
        self._start_receiver()


        LOG_INFO("*** Remember to execute NerlnetRun.sh on each device before running the experiment! ***")

    def _start_receiver(self):
        """Start the receiver (a Flask HTTP server that receives results from the Main Server) or refresh the running one."""
        global _receiver_thread
        receiver_address = f"http://{globe.components.receiverIp}:{globe.components.receiverPort}"
        if _receiver_thread is not None and _receiver_thread.is_alive():
            # The receiver of this process is still running (e.g. after reset()): point it at the new transmitter / sync
            LOG_INFO(f"Reusing the running receiver at {receiver_address}")
            receiver.receiver.config['GLOBE_COMPONNETNS'] = globe.components
            receiver.receiver.config['TRANSMITTER'] = self.transmitter
            receiver.receiver.config['API_SERVER_EVENT_SYNC'] = self.apiserver_event_sync
            self.receiverThread = _receiver_thread
            return

        if not is_port_free(int(globe.components.receiverPort), globe.components.receiverIp):
            LOG_ERROR(f"===================Failed to initialize the receiver: the port is already in use:==========================\n\
                ({receiver_address})\n\
                Stop the other process (an old notebook kernel?) or change the 'port' of 'apiServer' in the distributed configuration JSON file.\n")
            sys.exit(f"the apiServer receiver port is already in use ({receiver_address})")

        try:
            self.receiverThread = receiver.start_receiver(globe.components, self.transmitter, self.apiserver_event_sync)
        except (OSError, RuntimeError) as error:
            LOG_ERROR(f"===================Failed to initialize the receiver using the provided address:==========================\n\
            ({receiver_address}): {error}\n\
            Please change the 'host' and 'port' values for the 'apiServer' key in the distributed configuration JSON file.\n")
            # SystemExit as before (callers such as NerlWorld rely on it); the OSError is chained
            raise SystemExit(f"the apiServer receiver could not listen on {receiver_address}: {error}") from error
        _receiver_thread = self.receiverThread
        
                
    def send_jsons_to_devices(self, session_name : str = None): #User Api
        """
        Send the dc / conn files (and model artifacts) to the main server, which deploys every device.
        Starts a new session on the devices: a fresh session_id and session_name (default: the experiment
        name given to initialization()) travel in the headers x-nerl-session-id / x-nerl-session-name and in the "nerlnetSession"
        field of the dc file (forwarded by the main server to the other devices). A session that is still
        deployed is replaced (the devices redeploy).
        """
        # The files given to initialization() are the ones that were parsed; setJsons() selection is the fallback
        archAddress, connMapAddress = self._dc_path, self._conn_path
        if not archAddress or not connMapAddress:
            archAddress , connMapAddress, _ = self.getUserJsons()
        if not archAddress or not connMapAddress:
            raise ValueError("No distributed configuration / connection map files: call initialization() (or setJsons()) first")
        torch_assets = self._get_torch_assets()

        session_id = new_session_id()
        current_exp = getattr(self, 'current_exp', None)
        if session_name is None:
            session_name = getattr(self, 'experiment_name', None)
        if session_name is None and current_exp is not None and hasattr(current_exp, 'get_exp_name'):
            session_name = current_exp.get_exp_name()
        session_name = str(session_name) if session_name else None

        with ExitStack() as stack:
            dc_stream = self._prepare_dc_stream(stack, archAddress, torch_assets)
            dc_stream = self._with_session_field(stack, dc_stream, session_id, session_name)
            conn_stream = stack.enter_context(open(connMapAddress, 'rb'))
            files = [
                (DC_FILE_ARCH_REMOTE_NAME, (os.path.basename(archAddress), dc_stream, 'application/json')),
                (JSON_FILE_COMM_REMOTE_NAME, (os.path.basename(connMapAddress), conn_stream, 'application/json'))
            ]
            torch_payloads = self._build_torch_file_payloads(stack, torch_assets)
            if torch_payloads:
                LOG_INFO(f"Attaching {len(torch_payloads)} Torch model artifact(s): {list(torch_assets.keys())}")
                files.extend(torch_payloads)

            # a main server error of an earlier request must not fail this one
            clear_error = getattr(self.apiserver_event_sync, 'clear_error', None)
            if callable(clear_error):
                clear_error()
            _arm_event(self.apiserver_event_sync, EventSync.SEND_JSONS) # a second call must wait again
            # the devices restart their entities: an older main server (results tag 0) numbers its
            # results phases from 1 again, so the closed phase_seqs of the phases are forgotten
            self._reset_results_sequences()
            self.session_id, self.session_name = session_id, session_name
            with self._session_headers(session_id, session_name):
                self.transmitter.send_jsons_to_devices(files)
            # the main server reports the other devices; a failure of its own device is seen in its /status
            stop_watch = self._watch_main_server_device(session_id)
            try:
                self.apiserver_event_sync.sync_on_event(EventSync.SEND_JSONS)
            finally:
                stop_watch.set()
            LOG_INFO(f"Sending distributed configurations to devices is completed (session {session_id})")

    # GET /status of the main server device while send_jsons_to_devices() waits (seconds)
    MAIN_DEVICE_WATCH_INTERVAL_S = 1.0
    MAIN_DEVICE_WATCH_PORT = nerl_discovery.DEFAULT_PORT

    def _watch_main_server_device(self, session_id: str) -> threading.Event:
        """
        Poll GET /status of the main server's device until it runs session_id: when its own
        deployment of the session fails there is no main server to report it, so the wait for
        received_jsons_done fails at once with the device's lastError instead of timing out.
        Returns the event that stops the watch.
        """
        stop = threading.Event()
        components = getattr(globe, 'components', None)
        ip = getattr(components, 'mainServerIp', None) if components is not None else None
        if not ip:
            return stop
        event_sync = self.apiserver_event_sync
        port, interval = self.MAIN_DEVICE_WATCH_PORT, self.MAIN_DEVICE_WATCH_INTERVAL_S

        def watch():
            while not stop.wait(interval):
                status = nerl_discovery.fetch_status(ip, port, timeout=min(3.0, max(interval, 0.5)))
                session = (status or {}).get("session") or {}
                if session.get("state") == "deployed" and session.get("id") == session_id:
                    return
                last = session.get("last") or {}
                if session.get("state") == "no_session" and last.get("id") == session_id \
                        and last.get("end_reason") == "deploy_failed":
                    reason = status.get("lastError") or "no reason reported"
                    event_sync.signal_error(f"device of the main server ({ip}): deployment failed: {reason}")
                    return

        threading.Thread(target=watch, name="nerl-main-device-watch", daemon=True).start()
        return stop

    # GET /status of the devices of the session while a phase runs (seconds): a session that ends
    # (end_session, device /reset, a newer send_jsons_to_devices) or a node that stops leaves nobody
    # to send start_casting_done - the phase fails at once instead of waiting forever
    PHASE_WATCH_INTERVAL_S = 2.0
    PHASE_WATCH_UNREACHABLE_S = 60.0   # a device that answered before and stops answering this long

    @staticmethod
    def phase_session_problem(ip: str, status, session_id: str):
        """
        Why session_id no longer runs on the device ip, from its GET /status (None = it is not known
        to have ended: running, unreachable, or a device without sessions).
        """
        session = (status or {}).get("session")
        if not isinstance(session, dict) or "state" not in session:
            return None
        state, current = session.get("state"), session.get("id")
        if state == "no_session":
            last = session.get("last") or {}
            if last.get("id") == session_id:
                return f"the session ended on device {ip} ({last.get('end_reason') or 'no reason reported'})"
            return f"device {ip} runs no session (session {session_id} was ended)"
        if current and current != session_id:
            return f"device {ip} runs another session ({current}): session {session_id} was replaced"
        return None

    def _watch_session_during_phase(self, session_id: str, events_sync_inst) -> threading.Event:
        """
        Poll GET /status of every device of the dc file while a phase runs; signal_error on
        events_sync_inst (the waits of the phase raise NerlnetMainServerError) when the session
        ended or was replaced on one of them, or when a device that answered stops answering for
        PHASE_WATCH_UNREACHABLE_S. Devices that never answer (no route to their port) and devices
        without sessions (older releases) are ignored. Returns the event that stops the watch.
        """
        stop = threading.Event()
        components = getattr(globe, 'components', None)
        devices = list(dict.fromkeys(str(d) for d in (getattr(components, 'devicesIp', None) or []) if d))
        if not session_id or not devices:
            return stop
        port, interval = self.MAIN_DEVICE_WATCH_PORT, self.PHASE_WATCH_INTERVAL_S
        unreachable_s = self.PHASE_WATCH_UNREACHABLE_S
        timeout = min(3.0, max(interval, 0.5))

        def watch():
            from concurrent.futures import ThreadPoolExecutor
            last_seen = {}  # ip -> monotonic time of its last answer
            with ThreadPoolExecutor(max_workers=min(16, len(devices))) as pool:
                wait_s = 0 # first poll at once: a device that answers it and then dies is caught
                while not stop.wait(wait_s):
                    wait_s = interval
                    statuses = list(pool.map(lambda ip: (ip, nerl_discovery.fetch_status(ip, port, timeout=timeout)), devices))
                    if stop.is_set():
                        return
                    now = time.monotonic()
                    for ip, status in statuses:
                        problem = self.phase_session_problem(ip, status, session_id)
                        if status is not None:
                            last_seen[ip] = now
                        elif ip in last_seen and now - last_seen[ip] >= unreachable_s:
                            problem = f"device {ip} stopped answering (no GET /status for {unreachable_s:.0f} s)"
                        if problem:
                            LOG_ERROR(f"Phase aborted: {problem}")
                            events_sync_inst.signal_error(problem)
                            return

        threading.Thread(target=watch, name="nerl-phase-session-watch", daemon=True).start()
        return stop

    @staticmethod
    def _with_session_field(stack: ExitStack, dc_stream, session_id: str, session_name):
        """The dc stream with "nerlnetSession": {"id", "name"}; the stream as is when it is not a JSON object."""
        try:
            dc_dict = json.loads(dc_stream.read().decode('utf-8'))
        except (ValueError, UnicodeDecodeError, AttributeError):
            dc_dict = None
        if not isinstance(dc_dict, dict):
            if hasattr(dc_stream, 'seek'):
                dc_stream.seek(0)
            return dc_stream
        dc_dict[DC_SESSION_FIELD] = {"id": session_id, "name": session_name}
        temp_file = tempfile.NamedTemporaryFile(mode='w+b', suffix='_session_dc.json', delete=False)
        stack.callback(lambda path=temp_file.name: os.remove(path))
        temp_file.write(json.dumps(dc_dict, indent=4).encode('utf-8'))
        temp_file.flush()
        temp_file.seek(0)
        stack.enter_context(temp_file)
        return temp_file.file

    def _session_headers(self, session_id: str, session_name):
        """Context manager: the session headers on the transmitter's HTTP session during /sendJsons."""
        import contextlib
        headers = {SESSION_ID_HEADER: session_id}
        if session_name:
            # HTTP header values are latin-1: other characters travel in the dc file only
            safe_name = "".join(ch for ch in session_name if 32 <= ord(ch) < 127)[:96].strip()
            if safe_name:
                headers[SESSION_NAME_HEADER] = safe_name
        http_session = getattr(getattr(self, 'transmitter', None), 'session', None)
        session_headers = getattr(http_session, 'headers', None)

        @contextlib.contextmanager
        def applied():
            if session_headers is None:
                yield
                return
            previous = {key: session_headers.get(key) for key in headers}
            session_headers.update(headers)
            try:
                yield
            finally:
                for key, value in previous.items():
                    if value is None:
                        session_headers.pop(key, None)
                    else:
                        session_headers[key] = value
        return applied()

    # ------------------------------------------------------------------
    # Devices: discovery and sessions (docs/Discovery.md)
    # ------------------------------------------------------------------
    def discover(self, timeout : float = 1.5, port : int = nerl_discovery.DEFAULT_PORT, broadcast : bool = True,
                 sweep = None, max_hosts : int = 1024, concurrency : int = 64, targets = None) -> list:
        """The Nerlnet devices of the LAN (NerlnetRun.sh running): UDP broadcast, TCP sweep fallback."""
        return nerl_discovery.discover(timeout=timeout, port=port, broadcast=broadcast, sweep=sweep,
                                       max_hosts=max_hosts, concurrency=concurrency, targets=targets)

    def _session_devices(self, devices) -> list:
        if devices is None:
            components = getattr(globe, 'components', None)
            devices = list(getattr(components, 'devicesIp', None) or [])
        elif isinstance(devices, str):
            devices = [devices]
        devices = [str(d) for d in devices]
        if not devices:
            raise ValueError("no devices: call initialization() first or pass devices=[ip, ...]")
        return list(dict.fromkeys(devices))

    def device_sessions(self, devices = None, port : int = nerl_discovery.DEFAULT_PORT, timeout : float = 5.0) -> dict:
        """{ip: {"reachable", "state", "session", "status"}} of the devices (default: those of the dc file)."""
        from concurrent.futures import ThreadPoolExecutor
        devices = self._session_devices(devices)
        with ThreadPoolExecutor(max_workers=min(32, len(devices))) as pool:
            results = list(pool.map(lambda ip: nerl_discovery.device_status(ip, port, timeout), devices))
        return {result["ip"]: result for result in results}

    def end_session(self, devices = None, session_id = "current", port : int = nerl_discovery.DEFAULT_PORT,
                    timeout : float = 130.0) -> dict:
        """
        End the experiment session on the devices (default: every device of the dc file): their entities,
        listeners, models and transport are torn down, NerlnetRun.sh keeps running and waits for the next
        send_jsons_to_devices() - no daemon restart between experiments.
        session_id: "current" (default) = the session this ApiServer started (a device running another,
        newer session answers "mismatch" and keeps it); None = end whatever session runs; or an id.
        Returns {ip: {"result": ended | no_session | mismatch | unsupported | unreachable | error, ...}}.
        """
        from concurrent.futures import ThreadPoolExecutor
        devices = self._session_devices(devices)
        expected = getattr(self, 'session_id', None) if session_id == "current" else session_id
        with ThreadPoolExecutor(max_workers=min(32, len(devices))) as pool:
            outcomes = list(pool.map(lambda ip: nerl_discovery.end_session(ip, port, expected, timeout), devices))
        report = {}
        for outcome in outcomes:
            ip, result = outcome["ip"], outcome["result"]
            report[ip] = outcome
            if result == nerl_discovery.SESSION_ENDED:
                LOG_INFO(f"Session ended on {ip}")
            elif result == nerl_discovery.SESSION_NONE:
                LOG_INFO(f"No session to end on {ip}")
            elif result == nerl_discovery.SESSION_MISMATCH:
                LOG_WARNING(f"{ip} runs another session ({outcome['current_id']}): left running "
                            f"(end_session(session_id=None) ends it anyway)")
            else:
                LOG_WARNING(f"Ending the session on {ip} failed ({result}): {outcome['error']}")
        if all(o["result"] in (nerl_discovery.SESSION_ENDED, nerl_discovery.SESSION_NONE) for o in outcomes):
            if expected is None or expected == getattr(self, 'session_id', None):
                self.session_id = None
            # the devices are waiting for new JSONs: the next run needs send_jsons_to_devices() again
            _reset_event(self.apiserver_event_sync, EventSync.SEND_JSONS)
        return report

    def set_auto_end_session(self, enabled : bool = True):
        """End the session on every device after run_all_experiment_phases() completed (default off)."""
        self.auto_end_session = bool(enabled)

    def _reset_results_sequences(self):
        """Forget the NRES phase_seqs closed by every phase of every experiment (tag 0 fallback, see receiver.py)."""
        for experiment_flow in self.experiments_dict.values():
            reset_sequences = getattr(experiment_flow, 'reset_results_sequences', None)
            if callable(reset_sequences):
                reset_sequences()

    def _get_torch_assets(self):
        components = getattr(globe, 'components', None)
        if not components or not hasattr(components, 'get_torch_model_assets'):
            return {}
        return components.get_torch_model_assets()

    def _prepare_dc_stream(self, stack: ExitStack, dc_path: str, torch_assets: dict):
        if not torch_assets:
            return stack.enter_context(open(dc_path, 'rb'))

        with open(dc_path, 'r', encoding='utf-8') as dc_file_obj:
            dc_dict = json.load(dc_file_obj)

        mutated = False
        model_sha_section = dc_dict.get(KEY_MODEL_SHA, {})
        for asset_key, asset in torch_assets.items():
            model_sha = asset.get('sha', asset_key)    # ONNX training artifacts are keyed <sha>:training:<n>
            path_field = asset.get('path_field', 'pt_path')
            if model_sha not in model_sha_section or path_field is None: # None: staged only (ONNX external data)
                continue
            model_entry = model_sha_section[model_sha]
            if '.' in path_field:
                # nested field, e.g. onnx_training_artifacts.training_model (object form)
                parent_field, child_field = path_field.split('.', 1)
                parent = model_entry.get(parent_field)
                if isinstance(parent, dict) and parent.get(child_field) != asset['remote_path']:
                    parent[child_field] = asset['remote_path']
                    mutated = True
                continue
            remote_value = self._remote_asset_field_value(model_entry, path_field, asset)
            if model_entry.get(path_field) != remote_value:
                model_entry[path_field] = remote_value
                mutated = True

        if not mutated:
            return stack.enter_context(open(dc_path, 'rb'))

        temp_file = tempfile.NamedTemporaryFile(mode='w+b', suffix='_torch_dc.json', delete=False)
        stack.callback(lambda path=temp_file.name: os.remove(path))
        temp_file.write(json.dumps(dc_dict, indent=4).encode('utf-8'))
        temp_file.flush()
        temp_file.seek(0)
        stack.enter_context(temp_file)
        # the raw file object: requests checks for read() statically, the wrapper only delegates it
        return temp_file.file

    @staticmethod
    def _remote_asset_field_value(model_entry: dict, path_field: str, asset: dict) -> str:
        """Value of a model_sha path field on the devices: the staged file, or its directory when the
        field names a directory of ONNX training artifacts (all its files are staged side by side)."""
        if 'remote_field_value' in asset: # set by NetworkComponents (directory form, resolved like the files)
            return asset['remote_field_value']
        if path_field == 'onnx_training_artifacts' and isinstance(model_entry.get(path_field), str):
            local_value = model_entry.get(path_field, '').strip()
            if local_value and os.path.isdir(os.path.abspath(local_value)):
                return posixpath.dirname(asset['remote_path'])
        return asset['remote_path']

    def _build_torch_file_payloads(self, stack: ExitStack, torch_assets: dict):
        payloads = []
        shipped = set()
        for _, asset in torch_assets.items():
            if asset['remote_path'] in shipped: # one file named by two fields (same content, checked by NetworkComponents)
                continue
            shipped.add(asset['remote_path'])
            artifact_handle = stack.enter_context(open(asset['local_path'], 'rb'))
            payloads.append(
                (asset['remote_path'], (os.path.basename(asset['local_path']), artifact_handle, 'application/octet-stream'))
            )
        return payloads


    def showJsons(self):
        self.json_dir_parser.print_lists()
    
    def printArchParams(self, arch = ""):
        if not arch:
            print("\n Enter arch file number:", end = ' ')
            arch = input()
        selectedArch = self.json_dir_parser.dc_list[int(arch)].get_full_path()
        NetworkComponents(self.json_dir_parser.json_from_path(selectedArch)).printComponents()

    def setJsons(self, dc_num : int, conn_num : int, exp_num : int):
        self.json_dir_parser.set_dc_connmap_experiment(dc_num, conn_num, exp_num)
    
    def getUserJsons(self):
        return self.json_dir_parser.get_user_selection_files()
        
    def getTransmitter(self):
        return self.transmitter

    def tic(self):
        return time.time()
    
    def toc(self, start):
        return time.time() - start

    def terminate(self):
        """Abort pending waits, stop the receiver (when supported) and close the transmitter. Returns True."""
        self._shutdown("ApiServer terminated")
        return True
    
    def send_data_to_sources(self, csv_dataset: CsvDataSet, experiment_phase: ExperimentPhase, events_sync_inst: EventSync):
        LOG_INFO("Sending data to sources")
        sources_pieces_list = experiment_phase.get_sources_pieces()
        source_files_to_send = []  # list of csv's paths to send to sources
        for source_piece_inst in sources_pieces_list:
            source_generated_csv_path = source_piece_inst.get_pointer_to_sourcePiece_CsvDataSet()
            source_files_to_send.append(source_generated_csv_path)
        LOG_INFO("Done sending data to source")

        _arm_event(events_sync_inst, EventSync.UPDATE_CSV)
        self.transmitter.update_csv(source_files_to_send, sources_pieces_list)
        events_sync_inst.sync_on_event(EventSync.UPDATE_CSV)
        LOG_INFO("Data is ready in sources")

    def run_current_experiment_phase(self):
        if not self.next_expertiment_phase_exist:         # don't allow calling the same phase twice 
            LOG_WARNING("experiment override is not supported!")
        else:
            current_exp_phase = self.current_exp.get_current_experiment_phase()
            LOG_INFO(f"Experiment phase: {current_exp_phase.get_name()} of type {current_exp_phase.get_phase_type()} starts running...")
            csv_dataset_inst = self.current_exp.get_csv_dataset()
            events_sync_inst = self.current_exp.get_events_sync()
            
            send_jsons_event = self.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS)
            assert send_jsons_event == EventSync.DONE, "Jsons not sent to devices yet"

            # the session ending on a device (end_session, device reset, a newer deployment) or its node
            # stopping fails the waits of the phase instead of leaving them waiting forever
            stop_watch = self._watch_session_during_phase(getattr(self, 'session_id', None), events_sync_inst)
            try:
                self.send_data_to_sources(csv_dataset_inst, current_exp_phase, events_sync_inst)

                _arm_event(events_sync_inst, EventSync.UPDATE_PHASE)
                # a fresh results tag per phase run: the main server writes it into every NRES chunk of this
                # phase, so chunks of another run (an earlier phase, a restarted main server) are recognised
                results_tag = new_results_tag()
                if hasattr(current_exp_phase, 'set_expected_results_tag'):
                    current_exp_phase.set_expected_results_tag(results_tag)
                results_format = self.transmitter.clients_set_phase(current_exp_phase.get_phase_type(), results_tag)
                results_format = results_format if results_format in (RESULTS_FORMAT_NRES1, RESULTS_FORMAT_JSON) else RESULTS_FORMAT_JSON
                if not hasattr(current_exp_phase, 'results_complete'): # phase objects without NRES support
                    results_format = RESULTS_FORMAT_JSON
                if hasattr(current_exp_phase, 'set_results_format'):
                    current_exp_phase.set_results_format(results_format)
                if results_format == RESULTS_FORMAT_NRES1:
                    _arm_event(events_sync_inst, EventSync.RESULTS) # completed by the LAST results chunk
                events_sync_inst.sync_on_event(EventSync.UPDATE_PHASE)

                _arm_event(events_sync_inst, EventSync.START_CASTING)
                self.transmitter.start_casting(current_exp_phase) # Source start sending data to workers
                events_sync_inst.sync_on_event(EventSync.START_CASTING)
                if results_format == RESULTS_FORMAT_NRES1 and not current_exp_phase.results_complete():
                    # the main server sends the LAST chunk before start_casting_done; it can only be late
                    # when it was re-sent through the router
                    LOG_INFO("Waiting for the last results chunk of the phase")
                    try:
                        events_sync_inst.sync_on_event(EventSync.RESULTS)
                    except NerlnetTimeoutError as error:
                        self._mark_results_partial(current_exp_phase, error)

                LOG_INFO(f"Processing experiment phase data")
                current_exp_phase.process_experiment_phase_data()
                LOG_INFO(f"Processing experiment phase data completed")

                LOG_INFO(f"Start generating communication statistics for {current_exp_phase.get_name()} of type {current_exp_phase.get_phase_type()}")
                self.communication_stats()

                LOG_INFO(f"Phase of {current_exp_phase.get_name()} {current_exp_phase.get_phase_type()} completed")
            finally:
                stop_watch.set()
            
            self.next_expertiment_phase_exist = False  


    def _mark_results_partial(self, experiment_phase, error):
        """A results chunk never arrived: keep the phase going with what was received (flagged as partial)."""
        missing = experiment_phase.get_missing_results_chunks() if hasattr(experiment_phase, 'get_missing_results_chunks') else []
        LOG_WARNING("=" * 80)
        LOG_WARNING(f"PARTIAL RESULTS - phase {experiment_phase.get_name()}: results chunks {missing} never arrived ({error}).")
        LOG_WARNING("The statistics of this phase are computed from the received batches only (missing batches are counted as missed).")
        LOG_WARNING("=" * 80)
        experiment_phase.results_partial = True          # read by Stats / NerlWorld ("partial")
        experiment_phase.missing_results_chunks = missing

    def next_experiment_phase(self):
        """
        Returns - None if noe more experiments
                  next phase type (training or prediction)
        """
        current_exp_flow = globe.experiment_focused_on
        events_sync_inst = current_exp_flow.get_events_sync()
        events_sync_inst.reset() # preparing for next phase 
        current_exp_flow.current_exp_phase_index += 1
        if not self.experiment_phase_is_valid():
            LOG_WARNING("No more phases to run")
            self.next_expertiment_phase_exist = False
            return None
        else:
            self.next_expertiment_phase_exist = True
            next_phase_type = self.current_exp.get_current_experiment_phase().get_phase_type()
            return next_phase_type

    def communication_stats(self):
        assert self.experiment_phase_is_valid(), "No valid experiment phase"
        events_sync_inst = self.current_exp.get_events_sync()
        _reset_event(events_sync_inst, EventSync.COMMUNICATION_STATS) # the transmitter arms it; allows a second call in a phase
        self.transmitter.statistics(events_sync_inst)

    def save_models(self, workers = None, directory : str = None, timeout : float = 180.0) -> dict:
        """
        Saves the model of every worker (or of the given worker names) on its device:
        <dir>/<worker>.pt (libtorch) or <dir>/<worker>.onnx (ONNX Runtime).
        directory: None -> <runtime>/checkpoints/<experiment name>; a relative path
        ("exp1", "exp1/round3") -> under <runtime>/checkpoints of each device; an absolute
        path is accepted only below the runtime / state directory of the device or a
        directory listed in NERLNET_CHECKPOINT_DIRS there. Saved between batches.
        Returns the report {"request", "op", "dir", "results": {worker: {"ok", "path" | "error"}},
        "missing": [...]}; raises NerlnetTimeoutError when no report arrives in time.
        """
        return self._models_checkpoint("save", workers, directory, timeout)

    def load_models(self, workers = None, directory : str = None, timeout : float = 180.0) -> dict:
        """
        Loads saved weights into the workers (libtorch workers; ONNX Runtime workers answer
        load_not_supported_by_backend - start them from the saved .onnx with model_path).
        Same directory rules and report as save_models. To start workers of a new
        experiment from a checkpoint, set the train param "init_checkpoint" instead
        (e.g. "exp1/worker_1.pt").
        """
        return self._models_checkpoint("load", workers, directory, timeout)

    def _models_checkpoint(self, op : str, workers, directory, timeout : float) -> dict:
        if getattr(self, "transmitter", None) is None:
            raise NerlnetError("initialize an experiment (initialization / send_jsons_to_devices) before saving or loading models")
        if isinstance(workers, str):
            workers = [workers]
        if directory is None:
            experiment = getattr(self, "experiment_name", None) or "default"
            directory = "".join(c if (c.isalnum() or c in "._-") else "_" for c in str(experiment)).lstrip(".") or "default"
        request_id = secrets.randbelow(2**31 - 1) + 1
        self.transmitter.models_checkpoint(op, request_id, workers, directory)
        report = receiver.checkpoint_reports.wait(request_id, timeout)
        if report is None:
            raise NerlnetTimeoutError(f"no {op} models report from the main server within {timeout} s")
        failed = {worker: result.get("error") for worker, result in report["results"].items() if not result.get("ok")}
        if failed or report["missing"]:
            LOG_WARNING(f"{op} models: failed {failed}, no answer from {report['missing']}")
        else:
            LOG_INFO(f"{op} models: {len(report['results'])} workers, directory {report['dir']}")
        return report

    def experiment_phase_is_valid(self):
        current_exp_flow = globe.experiment_focused_on
        return current_exp_flow.current_exp_phase_index < len(current_exp_flow.exp_phase_list)
    
    def run_all_experiment_phases(self, stop_on_error : bool = True):
        """
        Runs all experiment phases sequentially from the experiment JSON file.
        
        This function iterates through all phases defined in the experiment flow JSON,
        executing each phase in order (training phases followed by prediction phases).
        It collects statistics for each completed phase and returns them as a list.
        
        The function will:
        1. Print information about the current phase being executed (name and type)
        2. Execute each phase using run_current_experiment_phase()
        3. Generate and collect Stats objects for each completed phase
        4. Move to the next phase using next_experiment_phase()
        5. Continue until all phases are completed
        
        Args:
            stop_on_error (bool): True (default) - a failing phase stops the run and raises
                                  NerlnetPhaseError (its partial_stats hold the stats of the phases
                                  that completed). False - the error and its traceback are logged
                                  and the next phase runs (previous behaviour).

        Returns:
            list: A list of Stats objects, one for each successfully completed phase.
                  Each Stats object contains performance metrics, communication statistics,
                  and other phase-specific data.
        
        Raises:
            AssertionError: If no valid experiment is currently focused or if required
                           setup (initialization, send_jsons_to_devices) is not completed.
            NerlnetPhaseError: If a phase fails and stop_on_error is True (the original
                           error is chained as __cause__).
        
        Example:
            # After initialization and sending JSONs to devices
            api_server.send_jsons_to_devices()
            all_stats = api_server.run_all_experiment_phases()
            
            # Process results
            for i, stats in enumerate(all_stats):
                print(f"Phase {i+1}: {stats.get_name()} ({stats.get_phase()})")
                if stats.get_phase() == "training":
                    loss_data = stats.get_loss_ts()
                elif stats.get_phase() == "prediction":
                    confusion_matrices = stats.get_confusion_matrices()
        
        Note:
            - Requires that initialization() and send_jsons_to_devices() have been called first
            - All NerlNet devices must be running and accessible
            - The experiment JSON must contain valid phase definitions
        """
        # Ensure we have a valid experiment focused
        if self.current_exp is None:
            raise AssertionError("No experiment is currently focused. Call initialization() and experiment_focused_on() first.")
        
        # Ensure JSONs have been sent to devices
        send_jsons_event = self.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS)
        if send_jsons_event != EventSync.DONE:
            raise AssertionError("JSONs must be sent to devices first. Call send_jsons_to_devices() before running phases.")
        
        all_phases_stats = []
        
        # Get the initial phase information
        current_exp_flow = self.current_exp
        total_phases = len(current_exp_flow.exp_phase_list)
        
        if total_phases == 0:
            LOG_WARNING("No experiment phases found in the experiment flow")
            return all_phases_stats
        
        LOG_INFO(f"Starting to run all {total_phases} experiment phases for experiment: {current_exp_flow.get_exp_name()}")
        
        # Run phases sequentially
        phase_count = 1
        while True:
            if not self.next_expertiment_phase_exist:
                LOG_WARNING("No valid experiment phase available to run")
                break
                
            current_phase = current_exp_flow.get_current_experiment_phase()
            phase_name = current_phase.get_name()
            phase_type = current_phase.get_phase_type()
            
            LOG_INFO(f"Running phase {phase_count}/{total_phases}: '{phase_name}' (Type: {phase_type})")
            
            try:
                # Run the current phase
                self.run_current_experiment_phase()
                
                # Generate stats for the completed phase
                phase_stats = current_exp_flow.generate_stats(current_phase)
                _tag_partial_results(phase_stats, current_phase) # stats.results_partial: a results chunk was lost
                all_phases_stats.append(phase_stats)
                
                LOG_INFO(f"Completed phase {phase_count}/{total_phases}: '{phase_name}' ({phase_type})")
                
            except Exception as e:
                LOG_ERROR(f"Error running phase {phase_count}/{total_phases} '{phase_name}': {str(e)}")
                if stop_on_error:
                    raise NerlnetPhaseError(f"phase {phase_count}/{total_phases} '{phase_name}' ({phase_type}) failed: {e}",
                                            phase_name, all_phases_stats) from e
                # Continue with next phase instead of stopping completely
                LOG_ERROR(traceback.format_exc())
                
            # Move to next phase
            next_phase_type = self.next_experiment_phase()
            if next_phase_type is None:
                LOG_INFO("All experiment phases completed successfully")
                break
                
            phase_count += 1
            
        LOG_INFO(f"Finished running all experiment phases. Total phases executed: {len(all_phases_stats)}")
        if getattr(self, 'auto_end_session', False):
            # results are processed (stats above): the devices can get ready for the next experiment
            try:
                self.end_session()
            except Exception as error:
                LOG_WARNING(f"Ending the session after the run failed: {error}")
        return all_phases_stats
    
    @staticmethod
    def _read_hf_repo_ids() -> dict:
        """The HuggingFace dataset list: <user dir>/hf_repo_ids.json when it exists, else the packaged default."""
        with open(hf_repo_ids_path()) as file:
            return json.load(file)

    def list_datasets(self):
        repo_ids = self._read_hf_repo_ids()
        api = HfApi()
        datasets = {}
        try:
            for repo in repo_ids["datasets"]:
                files = api.list_repo_files(repo_id=repo["id"], repo_type="dataset")
                repo_csv_files = [file for file in files if file.endswith('.csv')]
                datasets[repo["id"]] = repo_csv_files
            for i , (repo_name , files) in enumerate(datasets.items()):
                print(f'{i}. {repo_name}: {files}')
        except utils._errors.RepositoryNotFoundError:
            LOG_INFO(f"Failed to find the repository '{repo}'. Check your '{hf_repo_ids_path()}' file or network access.")
            
    def download_dataset(self, repo_idx : int, download_dir_path : str = None):
        """Download HuggingFace dataset repositories (by idx) to download_dir_path/<name>
        (default: <data dir>/NerlnetData-master/nerlnet, see nerl_paths.data_dir())."""
        download_dir_path = nerl_paths.resolve_data_path(download_dir_path) if download_dir_path else nerl_paths.default_dataset_dir()
        repo_ids = self._read_hf_repo_ids()
        try:
            if isinstance(repo_idx, int):
                repo_idx = [repo_idx]
            for repo in repo_ids["datasets"]:
                if repo["idx"] in repo_idx:
                    repo_id = repo["id"]
                    full_path_to_repo = os.path.join(download_dir_path, repo["name"])
                    os.makedirs(full_path_to_repo, exist_ok=True)
                    snapshot_download(repo_id=repo_id, local_dir=f'{full_path_to_repo}', repo_type="dataset")
                    LOG_INFO(f"Files downloaded to {full_path_to_repo}")
        except utils._errors.RepositoryNotFoundError:
            LOG_INFO(f"Failed to find the repository '{repo}'. Check your '{hf_repo_ids_path()}' file or network access.")
        
    
    def add_repo_to_datasets_list(self, repo_id , name : str = "" , description : str = ""):
        """Add a HuggingFace dataset repository to the user's list (<user dir>/hf_repo_ids.json)."""
        try:
            api = HfApi()
            api.list_repo_files(repo_id=repo_id , repo_type="dataset")
        except utils._errors.RepositoryNotFoundError:
            print("Failed to find the repository. Check your 'repo_id' and network access.")
            return
        repo_ids = self._read_hf_repo_ids()
        if repo_id not in [repo["id"] for repo in repo_ids["datasets"]]:
            repo_ids["datasets"].append({"id": repo_id , "idx": len(repo_ids["datasets"]) , "name": name , "description": description})
        else:
            print(f"Repository {repo_id} already exists in {hf_repo_ids_path()}")
            return
        user_path = hf_repo_ids_user_path() # never the packaged file of the checkout
        with nerl_paths.atomic_write(user_path, 'w') as file:
            json.dump(repo_ids, file, indent=4)
        print(f"Repository {repo_id} added to {user_path}")
