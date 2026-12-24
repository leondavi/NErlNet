################################################
# Nerlnet - 2023 GPL-3.0 license
# Authors: Haran Cohen, David Leon, Dor Yerchi #
################################################
"""
Receiver of the apiServer: the HTTP server the main server posts to.

Routes:
  /ackPy         acks of events (body: event string, e.g. update_csv_done, or
                 main_server_error|<reason>). Protocol v2 main servers send the
                 headers x-nerl-proto: 2 and x-nerl-ack-seq: <u32> (an ack seen
                 again with the same seq is a retransmission and is ignored).
                 Older main servers (no x-nerl-proto) retransmit each ack up to
                 5 times within 500 ms; the duplicates are harmless (event
                 completion is idempotent). They are deliberately NOT sent an
                 /apiserver_ack_validation: a validation that arrives while
                 such a main server waits for it crashes it ({badmatch, ok}
                 in mainGenserver:ack/1 of releases before protocol v2).
                 Answers 200 (known or duplicate event) or 400 (unknown event).
  /phaseResults  NRES v1 results chunks (see decoderHttpMainServer.py); the
                 LAST chunk completes the RESULTS event of the experiment.
                 A chunk carrying a results tag other than the one sent for the
                 current phase run (x-nerl-results-tag) is answered STALE; tag 0
                 (older main servers) falls back to the phase_seq checks.
  /trainRes /predRes  legacy json results (one message per phase).
  /statistics    statistics of all entities (COMMUNICATION_STATS event).
  /flRound       federated learning round records (nerlFLDB.py).
  /gossipMix     gossip mix records of gossip peers (nerlGossipDB.py).
  /modelsCheckpoint  report of a saveModels / loadModels request (json, see
                 CheckpointReports); always answered 200 when it is a report.
  /terminate     TERMINATE event, then the receiver stops.

The server is a werkzeug threaded server running in a daemon thread:
start_receiver() raises the real OSError when the address cannot be bound
and stop_receiver() shuts it down (the port is released, open connections are closed).
HTTP/1.1 keep-alive (KeepAliveRequestHandler): werkzeug answers every request with
"Connection: close", so each message of the main server (one at a time) used a new TCP
connection - a connect and a thread per message, and a TIME_WAIT socket each: a main server
on the same host runs out of ports after ~16k messages within the TIME_WAIT period (macOS).
The handler reads the whole body of a request with a Content-Length first, so the connection
can serve the next request; other requests (chunked, Expect, HTTP/1.0) keep werkzeug's close.
An idle connection is closed after KEEP_ALIVE_IDLE_TIMEOUT_S, longer than httpc's
keep_alive_timeout (120 s), so the client closes an idle connection first.
A request handler never raises: errors are logged and answered with 4xx/5xx.

Allowed hosts (opt-in): NERLNET_RECEIVER_ALLOWED_HOSTS limits the hosts the receiver accepts
requests from; any other host is answered 403 (an ack such as main_server_error or /terminate
from a stranger would otherwise abort or stop a run). Unset or empty = every host (as before).
A comma separated list of: "devices" (the device IPs of the dc file of the current
initialization - the main server, its router fallback and the clients always post from a
device), IP addresses and networks (10.0.4.0/24). Loopback is always allowed when the list is set.
"""
import io
import ipaddress
import json
import logging
import os
import socket
import threading
from collections import OrderedDict
from flask import Flask, request
from flask_restful import Api, Resource
from werkzeug.serving import ThreadedWSGIServer, WSGIRequestHandler
from globalVars import *
import globalVars as globe
from workerResult import *
from decoderHttpMainServer import *
from logger import *
from nerl_errors import NerlnetError
from nerlFLDB import NerlFLDB, handle_fl_round_post, FL_RECORD_STATUS_STORED
from nerlGossipDB import NerlGossipDB, handle_gossip_mix_post, GOSSIP_RECORD_STATUS_STORED

# debug flask with receiver.logger.info("message") instead of print("message
#import logging # To debug flask
#logging.basicConfig(level=logging.INFO) # to debug flask


WORKER_NON_RESULT = -1
ACK_DEBUG = False

NERL_PROTO_HEADER = "x-nerl-proto"
NERL_ACK_SEQ_HEADER = "x-nerl-ack-seq"
ACK_SEQ_HISTORY = 4096            # ack-seqs remembered for de-duplication
STOP_JOIN_TIMEOUT_S = 5
LISTEN_BACKLOG = 128
KEEP_ALIVE_IDLE_TIMEOUT_S = 300          # > httpc keep_alive_timeout (120 s)
KEEP_ALIVE_MAX_BODY_BYTES = 1024 ** 3    # larger bodies: werkzeug's own handling (connection closed)
RECEIVER_ALLOWED_HOSTS_ENV = "NERLNET_RECEIVER_ALLOWED_HOSTS"
ALLOWED_HOSTS_DEVICES = "devices"
REJECTED_HOSTS_LOGGED = 64               # a rejected host is logged once (up to this many hosts)

receiver = Flask(__name__)
api = Api(receiver)

#Disable logging messages (Must be disabled in Jupyter):
logging.getLogger('werkzeug').disabled = True

# running server (start_receiver / stop_receiver)
_server_lock = threading.Lock()
_server = None
_server_thread = None


# ---------------------------------------------------------------------------
# HTTP server: werkzeug threaded server with keep-alive connections
# ---------------------------------------------------------------------------
class KeepAliveRequestHandler(WSGIRequestHandler):
    """
    werkzeug's request handler without its "Connection: close" for requests whose body is
    delimited by Content-Length: the body is read completely before the application runs
    (werkzeug closes because it cannot tell where a request that the application did not
    read ends), so the connection is positioned at the next request.
    """
    protocol_version = "HTTP/1.1"
    timeout = KEEP_ALIVE_IDLE_TIMEOUT_S # socket timeout: idle keep-alive connections end
    _keep_alive = False

    def setup(self):
        super().setup()
        # werkzeug writes the headers and the body of a response in two sends: on a connection that
        # stays open, Nagle holds the body until the client's delayed ACK (40 ms per request on Linux)
        try:
            self.connection.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
        except (OSError, AttributeError): # not a TCP socket
            pass
        track = getattr(self.server, 'track_connection', None)
        if callable(track):
            track(self.connection, True)

    def finish(self):
        try:
            super().finish()
        finally:
            track = getattr(self.server, 'track_connection', None)
            if callable(track):
                track(self.connection, False)

    def keep_alive_body_length(self):
        """Content-Length of a request that may stay on its connection, None for werkzeug's handling."""
        if self.close_connection or self.request_version != "HTTP/1.1":
            return None
        if self.headers.get("Transfer-Encoding") is not None or self.headers.get("Expect") is not None:
            return None
        values = self.headers.get_all("Content-Length") or []
        if not values:
            return 0
        if len(set(values)) != 1:
            return None
        try:
            length = int(values[0])
        except ValueError:
            return None
        return length if 0 <= length <= KEEP_ALIVE_MAX_BODY_BYTES else None

    def run_wsgi(self):
        length = self.keep_alive_body_length()
        if length is None:
            return super().run_wsgi()
        body = self.rfile.read(length) if length else b""
        if len(body) != length: # the client closed the connection within the body
            self.close_connection = True
            return None
        socket_reader = self.rfile
        self.rfile = io.BytesIO(body) # werkzeug's drain after the response reads this, not the next request
        self._keep_alive = True
        try:
            return super().run_wsgi()
        finally:
            self.rfile = socket_reader
            self._keep_alive = False

    def send_header(self, keyword, value):
        if self._keep_alive and keyword.lower() == "connection" and str(value).strip().lower() == "close":
            return
        super().send_header(keyword, value)


class ReceiverWSGIServer(ThreadedWSGIServer):
    """ThreadedWSGIServer that knows its open connections: close_connections() ends the keep-alive ones."""
    def __init__(self, *args, **kwargs):
        self._connections = set()
        self._connections_lock = threading.Lock()
        super().__init__(*args, **kwargs)

    def track_connection(self, connection, is_open: bool):
        with self._connections_lock:
            if is_open:
                self._connections.add(connection)
            else:
                self._connections.discard(connection)

    def open_connections(self) -> int:
        with self._connections_lock:
            return len(self._connections)

    def close_connections(self):
        with self._connections_lock:
            connections = list(self._connections)
        for connection in connections:
            try:
                connection.shutdown(socket.SHUT_RDWR) # its handler thread sees the end of the stream and exits
            except OSError:
                pass


# ---------------------------------------------------------------------------
# Allowed hosts (NERLNET_RECEIVER_ALLOWED_HOSTS, see the module doc)
# ---------------------------------------------------------------------------
class AllowedHosts():
    """Parsed NERLNET_RECEIVER_ALLOWED_HOSTS: allows(peer, device_ips) -> bool."""
    def __init__(self, spec: str):
        self.spec = spec
        self.devices = False
        self.networks = []
        for entry in (item.strip() for item in spec.split(',')):
            if not entry:
                continue
            if entry.lower() == ALLOWED_HOSTS_DEVICES:
                self.devices = True
                continue
            try:
                self.networks.append(ipaddress.ip_network(entry, strict=False))
            except ValueError:
                raise ValueError(f"{RECEIVER_ALLOWED_HOSTS_ENV}: '{entry}' is not '{ALLOWED_HOSTS_DEVICES}', "
                                 f"an IP address or a network (e.g. 10.0.4.0/24)") from None
        if not self.devices and not self.networks:
            raise ValueError(f"{RECEIVER_ALLOWED_HOSTS_ENV}='{spec}' names no host")

    @staticmethod
    def _address(value):
        try:
            address = ipaddress.ip_address(str(value).strip())
        except ValueError:
            return None
        mapped = getattr(address, 'ipv4_mapped', None)
        return mapped if mapped is not None else address

    def allows(self, peer, device_ips = ()) -> bool:
        address = self._address(peer)
        if address is None:
            return False
        if address.is_loopback:
            return True
        if any(address.version == network.version and address in network for network in self.networks):
            return True
        return self.devices and any(self._address(device) == address for device in device_ips)


_allowed_hosts_cache = {}       # spec -> AllowedHosts | ValueError
_rejected_hosts_logged = set()

def _allowed_hosts(spec: str):
    parsed = _allowed_hosts_cache.get(spec)
    if parsed is None:
        try:
            parsed = AllowedHosts(spec)
        except ValueError as error:
            LOG_ERROR(f"{error} - every request is refused until it is fixed")
            parsed = error
        _allowed_hosts_cache[spec] = parsed
    return parsed

def check_peer(peer, environ = os.environ, components = None):
    """None when the peer may post to the receiver, else (403 text, reason)."""
    spec = (environ.get(RECEIVER_ALLOWED_HOSTS_ENV) or "").strip()
    if not spec:
        return None
    allowed_hosts = _allowed_hosts(spec)
    if isinstance(allowed_hosts, ValueError):
        return "FORBIDDEN", f"invalid {RECEIVER_ALLOWED_HOSTS_ENV}"
    device_ips = getattr(components, 'devicesIp', None) or ()
    if allowed_hosts.allows(peer, device_ips):
        return None
    return "FORBIDDEN", f"{peer} is not in {RECEIVER_ALLOWED_HOSTS_ENV}"

@receiver.before_request
def _refuse_hosts_not_allowed():
    refused = check_peer(request.remote_addr, os.environ, globe.components)
    if refused is None:
        return None
    text, reason = refused
    if request.remote_addr not in _rejected_hosts_logged and len(_rejected_hosts_logged) < REJECTED_HOSTS_LOGGED:
        _rejected_hosts_logged.add(request.remote_addr)
        LOG_WARNING(f"Receiver refused {request.method} {request.path}: {reason}")
    return text, 403


# ---------------------------------------------------------------------------
# Server lifecycle
# ---------------------------------------------------------------------------
def _configure(globe_components, transmitter, apiserver_event_sync):
    receiver.config['GLOBE_COMPONNETNS'] = globe_components
    receiver.config['TRANSMITTER'] = transmitter
    receiver.config['API_SERVER_EVENT_SYNC'] = apiserver_event_sync

def start_receiver(globe_components, transmitter, apiserver_event_sync, host: str = None, port = None) -> threading.Thread:
    """
    Bind the receiver (host/port default to the apiServer address of globe_components) and
    serve it from a daemon thread. Raises the OSError of the bind (e.g. address in use) and
    RuntimeError when a receiver is already running in this process.
    """
    global _server, _server_thread
    host = host if host is not None else globe_components.receiverIp
    port = int(port if port is not None else globe_components.receiverPort)
    with _server_lock:
        if _server_thread is not None and _server_thread.is_alive():
            raise RuntimeError(f"the receiver is already running on {_server.host}:{_server.port}")
        _configure(globe_components, transmitter, apiserver_event_sync)
        listen_socket = _bind_listen_socket(host, port) # raises OSError (address in use / not available)
        try:
            # werkzeug exits the process when it fails to bind: give it a bound socket instead
            server = ReceiverWSGIServer(host, port, receiver, KeepAliveRequestHandler, fd=listen_socket.fileno())
        finally:
            listen_socket.close() # werkzeug works on a duplicate of the descriptor
        server_thread = threading.Thread(target=server.serve_forever, name="nerlnet-receiver", daemon=True)
        server_thread.start()
        _server, _server_thread = server, server_thread
    LOG_INFO(f"Receiver listening on http://{host}:{port}")
    return server_thread

def _bind_listen_socket(host: str, port: int) -> socket.socket:
    family = socket.AF_INET6 if ':' in host else socket.AF_INET
    listen_socket = socket.socket(family, socket.SOCK_STREAM)
    try:
        if os.name != 'nt':
            listen_socket.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1) # as werkzeug does
        listen_socket.bind((host, port))
        listen_socket.listen(LISTEN_BACKLOG)
    except BaseException:
        listen_socket.close()
        raise
    return listen_socket

def stop_receiver(timeout: float = STOP_JOIN_TIMEOUT_S) -> bool:
    """Stop the running receiver and release its port. Returns False when none was running."""
    global _server, _server_thread
    with _server_lock:
        server, server_thread = _server, _server_thread
        _server, _server_thread = None, None
    if server is None:
        return False
    server.shutdown()
    server.server_close()
    server.close_connections()
    if server_thread is not None and server_thread is not threading.current_thread():
        server_thread.join(timeout)
    LOG_INFO("Receiver stopped")
    return True

def is_receiver_running() -> bool:
    return _server_thread is not None and _server_thread.is_alive()

def get_receiver_address():
    """(host, port) of the running receiver or None."""
    server = _server
    return (server.host, server.port) if server is not None else None

def initReceiver(globe_components, transmitter, event, apiserver_event_sync):
    """Previous entry point (blocking): runs the receiver until it is stopped; event is set if it cannot start."""
    try:
        server_thread = start_receiver(globe_components, transmitter, apiserver_event_sync)
    except (OSError, RuntimeError) as error:
        LOG_ERROR(f"Receiver failed to start: {error}")
        event.set()
        return
    server_thread.join()


# ---------------------------------------------------------------------------
# Acks (testable without Flask)
# ---------------------------------------------------------------------------
class AckSeqHistory():
    """Bounded set of the ack-seqs already handled (thread safe)."""
    def __init__(self, capacity: int = ACK_SEQ_HISTORY):
        self.capacity = capacity
        self.seqs = OrderedDict()
        self.lock = threading.Lock()

    def check_and_add(self, seq) -> bool:
        """True if seq is new (and remembers it), False for a duplicate."""
        with self.lock:
            if seq in self.seqs:
                return False
            self.seqs[seq] = True
            if len(self.seqs) > self.capacity:
                self.seqs.popitem(last=False)
            return True

    def clear(self):
        with self.lock:
            self.seqs.clear()

ack_seq_history = AckSeqHistory()

ACK_STATUS_DONE = "OK"
ACK_STATUS_DUPLICATE = "DUPLICATE"
ACK_STATUS_UNKNOWN = "UNKNOWN_EVENT"

def _current_experiment_events_sync():
    experiment_flow = globe.experiment_focused_on
    if experiment_flow is None:
        return None
    return experiment_flow.get_events_sync()

def handle_ack(event_str: str, api_server_events_sync, experiment_events_sync, ack_seq = None, seq_history: AckSeqHistory = None):
    """
    Applies an ack of the main server to the apiServer and experiment event syncs.
    Returns (http_status, status_text): 200 for a known event or a duplicate, 400 for an unknown event.
    """
    event_str = (event_str or "").strip()
    syncs = [sync for sync in (api_server_events_sync, experiment_events_sync) if sync is not None]
    if not syncs:
        LOG_WARNING(f"/ackPy '{event_str}' arrived before initialization - ignored")
        return 200, ACK_STATUS_DONE
    event_key, _, reason = event_str.partition('|')
    try:
        event = syncs[0].get_event_done(event_key)
    except (NerlnetError, AssertionError, KeyError):
        LOG_ERROR(f"/ackPy unknown event '{event_str}'")
        return 400, ACK_STATUS_UNKNOWN
    if ack_seq is not None and seq_history is not None and not seq_history.check_and_add(ack_seq):
        LOG_INFO(f"/ackPy duplicate of '{event_key}' (seq {ack_seq}) ignored")
        return 200, ACK_STATUS_DUPLICATE
    if event == syncs[0].MAIN_SERVER_ERROR:
        for sync in syncs:
            sync.signal_error(reason or "main server error")
        return 200, ACK_STATUS_DONE
    for sync in syncs:
        sync.set_event_done(event) # idempotent: only a WAIT event changes
    return 200, ACK_STATUS_DONE

# ---------------------------------------------------------------------------
# Routes
# ---------------------------------------------------------------------------
class terminate(Resource):
    def post(self):
        try:
            api_server_event_sync_inst = receiver.config.get('API_SERVER_EVENT_SYNC')
            if api_server_event_sync_inst is not None:
                api_server_event_sync_inst.set_event_done(api_server_event_sync_inst.TERMINATE)
            # stop from another thread: this request must complete first
            threading.Timer(0.1, stop_receiver).start()
            return "OK", 200
        except Exception as error:
            LOG_ERROR(f"/terminate failed: {error}")
            return "ERROR", 500

class ack(Resource):
    def post(self):
        try:
            event_str = request.get_data().decode('utf-8', errors='replace')
            proto = request.headers.get(NERL_PROTO_HEADER)
            ack_seq = request.headers.get(NERL_ACK_SEQ_HEADER) if proto else None
            status, text = handle_ack(event_str, receiver.config.get('API_SERVER_EVENT_SYNC'),
                                      _current_experiment_events_sync(), ack_seq, ack_seq_history)
            return text, status
        except Exception as error:
            LOG_ERROR(f"/ackPy failed: {error}")
            return "ERROR", 500

def _current_phase_or_none(experiment_flow):
    """
    The current phase of the experiment, or None when next_experiment_phase() moved past the
    last phase (get_current_experiment_phase() would raise: a 500 that the main server retries).
    """
    phases = experiment_flow.get_exp_phase_list() if hasattr(experiment_flow, 'get_exp_phase_list') else None
    index = getattr(experiment_flow, 'current_exp_phase_index', None)
    if phases is not None and isinstance(index, int) and not 0 <= index < len(phases):
        return None
    return experiment_flow.get_current_experiment_phase()

def _add_legacy_results():
    results_dict = request.get_json(force=True, silent=True)
    if not isinstance(results_dict, dict):
        LOG_ERROR(f"{request.path}: results body is not a json object")
        return "BAD_RESULTS", 400
    experiment_flow = globe.experiment_focused_on
    if experiment_flow is None:
        LOG_ERROR(f"{request.path}: results arrived while no experiment is focused - dropped")
        return "NO_EXPERIMENT", 400
    current_experiment_phase = _current_phase_or_none(experiment_flow)
    if current_experiment_phase is None:
        LOG_WARNING(f"{request.path}: results arrived after the last phase of the experiment - dropped")
        return "NO_PHASE", 400
    if hasattr(current_experiment_phase, 'add_raw_data'):
        current_experiment_phase.add_raw_data(results_dict)
    else:
        current_experiment_phase.get_raw_data_buffer().append(results_dict)
    return "OK", 200

class trainRes(Resource):
    def post(self):
        try:
            return _add_legacy_results()
        except Exception as error:
            LOG_ERROR(f"/trainRes failed: {error}")
            return "ERROR", 500

#http_request(RouterHost,RouterPort,"predictRes",ListOfResults++"#"++BatchID++"#"++CSVName++"#"++BatchSize)
class predictRes(Resource):
    def post(self):
        try:
            return _add_legacy_results()
        except Exception as error:
            LOG_ERROR(f"/predRes failed: {error}")
            return "ERROR", 500

def handle_phase_results(body: bytes, experiment_flow):
    """
    Logic of /phaseResults (testable without Flask): stores an NRES chunk in the current phase.
    The LAST chunk sets the RESULTS event. Returns (http_status, status_text).
    """
    try:
        chunk = decode_nres_chunk(body)
    except NresDecodeError as error:
        LOG_ERROR(f"/phaseResults: {error}")
        return 400, "BAD_CHUNK"
    if experiment_flow is None:
        LOG_ERROR("/phaseResults: results arrived while no experiment is focused - dropped")
        return 400, "NO_EXPERIMENT"
    phases = experiment_flow.get_exp_phase_list() if hasattr(experiment_flow, 'get_exp_phase_list') else None
    current_experiment_phase = _current_phase_or_none(experiment_flow)
    if current_experiment_phase is None:
        # next_experiment_phase() moved past the last phase: a late chunk of a processed phase
        LOG_WARNING(f"/phaseResults: chunk {chunk.chunk_seq} of phase seq {chunk.phase_seq} arrived after the last phase "
                    f"of the experiment - dropped")
        return 200, "STALE"
    # results tag (x-nerl-results-tag, fresh per phase run): only chunks of the current run are
    # results of the current phase - a late chunk of an earlier run, or of a main server that was
    # restarted (its phase_seq starts again at 1), carries another tag. Tag 0 = an older main server
    # without tags: the phase_seq checks below are the fallback.
    chunk_tag = getattr(chunk, 'tag', 0) or 0
    if chunk_tag:
        expected_tag = getattr(current_experiment_phase, 'results_expected_tag', 0) or 0
        if chunk_tag != expected_tag:
            LOG_WARNING(f"/phaseResults: chunk {chunk.chunk_seq} of phase seq {chunk.phase_seq} has results tag {chunk_tag}, "
                        f"the current phase expects {expected_tag} - dropped")
            return 200, "STALE"
    # a late copy (e.g. re-sent through the router) of a chunk of a phase that was already
    # processed must not become results of the current phase (phase_seq grows per phase).
    # The current phase is checked by store_results_chunk together with the store (under its
    # results_lock), so a chunk racing with process_experiment_phase_data is processed or stale.
    other_phases = [phase for phase in (phases or []) if phase is not current_experiment_phase]
    store_results_chunk = getattr(current_experiment_phase, 'store_results_chunk', None)
    if not callable(store_results_chunk): # phase objects without the atomic store
        other_phases.append(current_experiment_phase)
    if any(getattr(phase, 'is_stale_results_chunk', lambda _chunk: False)(chunk) for phase in other_phases):
        status = "STALE"
    elif callable(store_results_chunk):
        status = store_results_chunk(chunk)
    else:
        status = "OK" if current_experiment_phase.add_results_chunk(chunk) else "DUPLICATE"
    if status == "STALE":
        LOG_WARNING(f"/phaseResults: chunk {chunk.chunk_seq} of phase seq {chunk.phase_seq} arrived after the results "
                    f"of that phase were processed - dropped")
        return 200, "STALE"
    if status == "DUPLICATE":
        LOG_INFO(f"/phaseResults: duplicate chunk {chunk.chunk_seq} of phase seq {chunk.phase_seq} ignored")
        return 200, "DUPLICATE"
    # RESULTS completes with the LAST chunk once no earlier chunk is missing: a chunk re-sent
    # through the router may arrive after LAST, and that late chunk then completes the results
    results_complete = getattr(current_experiment_phase, 'results_complete', None)
    complete = results_complete() if callable(results_complete) else chunk.last
    if complete:
        events_sync_inst = experiment_flow.get_events_sync()
        events_sync_inst.set_event_done(events_sync_inst.RESULTS)
    elif chunk.last:
        LOG_WARNING(f"/phaseResults: LAST chunk {chunk.chunk_seq} of phase seq {chunk.phase_seq} arrived before "
                    f"chunks {current_experiment_phase.get_missing_results_chunks()} - waiting for them")
    return 200, "OK"

class phaseResults(Resource):
    def post(self):
        try:
            status, text = handle_phase_results(request.get_data(), globe.experiment_focused_on)
            return text, status
        except Exception as error:
            LOG_ERROR(f"/phaseResults failed: {error}")
            return "ERROR", 500

class statistics(Resource):
    def post(self):
        try:
            current_experiment_flow = globe.experiment_focused_on
            if current_experiment_flow is not None and _current_phase_or_none(current_experiment_flow) is None:
                LOG_WARNING("/statistics: statistics arrived after the last phase of the experiment - dropped")
                return "NO_PHASE", 400
            resData = request.get_data().decode('utf-8')
            entity_com_dicts, entity_perf_dicts = decode_main_server_ets_str(resData) # dict of dicts
            event_sync_inst = current_experiment_flow.get_events_sync()
            current_experiment_phase = current_experiment_flow.get_current_experiment_phase()
            current_experiment_phase.get_nerl_comm_db().update_entities_stats(entity_com_dicts)
            current_experiment_phase.get_nerl_perf_db().update_entities_stats(entity_perf_dicts)
            event_sync_inst.set_event_done(event_sync_inst.COMMUNICATION_STATS)
        except Exception as error:
            LOG_ERROR(f"/statistics failed: {error}")
            return "ERROR", 400
        # no /apiserver_ack_validation (see /ackPy above): main servers before protocol v2 crash
        # when it races with an ack, protocol v2 main servers ignore it
        return "OK", 200


# Federated learning rounds that arrived while no experiment was focused (kept so they are not lost)
orphan_fl_rounds_db = NerlFLDB()

class flRound(Resource):
    """
    Per round record of a federated learning server (json body, see nerlFLDB.py).
    Always answers 200 immediately - the FL server must never be slowed down
    or disturbed by the apiServer; invalid records are logged and ignored.
    """
    def post(self):
        try:
            raw_body = request.get_data()
            status, records, error_message = handle_fl_round_post(raw_body, globe.experiment_focused_on, orphan_fl_rounds_db)
        except Exception as error:
            status, error_message = None, str(error)
        if status != FL_RECORD_STATUS_STORED:
            LOG_WARNING(f"/flRound record ignored: {error_message}")
            return "IGNORED", 200
        return "OK", 200


# Gossip mix records that arrived while no experiment was focused (kept so they are not lost)
orphan_gossip_mixes_db = NerlGossipDB()

class gossipMix(Resource):
    """
    Per mix record of a gossip peer (json body, see nerlGossipDB.py). Always answers
    200 immediately (like /flRound); invalid records are logged and ignored.
    """
    def post(self):
        try:
            raw_body = request.get_data()
            status, records, error_message = handle_gossip_mix_post(raw_body, globe.experiment_focused_on, orphan_gossip_mixes_db)
        except Exception as error:
            status, error_message = None, str(error)
        if status != GOSSIP_RECORD_STATUS_STORED:
            LOG_WARNING(f"/gossipMix record ignored: {error_message}")
            return "IGNORED", 200
        return "OK", 200


class CheckpointReports():
    """
    Reports of saveModels / loadModels requests, by request id:
    {"request": id, "op": "save" | "load", "dir": str | None,
     "results": {worker: {"ok": True, "path": str} | {"ok": False, "error": str}},
     "missing": [workers that did not answer in time]}.
    ApiServer.save_models / load_models wait for the report of their request.
    """
    MAX_KEPT = 64

    def __init__(self):
        self._cond = threading.Condition()
        self._reports = OrderedDict()

    def put(self, report : dict):
        with self._cond:
            self._reports[report["request"]] = report
            while len(self._reports) > self.MAX_KEPT:
                self._reports.popitem(last=False)
            self._cond.notify_all()

    def wait(self, request_id : int, timeout : float):
        """The report of request_id (removed from the registry), or None after timeout seconds."""
        with self._cond:
            if not self._cond.wait_for(lambda: request_id in self._reports, timeout=timeout):
                return None
            return self._reports.pop(request_id)


def parse_checkpoint_report(raw_body : bytes) -> dict:
    """Validated report of the main server; raises ValueError for anything else."""
    report = json.loads(raw_body.decode("utf-8"))
    if not isinstance(report, dict) or not isinstance(report.get("request"), int) or report.get("op") not in ("save", "load"):
        raise ValueError("not a checkpoint report")
    results = report.get("results", {})
    missing = report.get("missing", [])
    if not isinstance(results, dict) or not all(isinstance(v, dict) for v in results.values()) or not isinstance(missing, list):
        raise ValueError("malformed checkpoint report")
    return {"request": report["request"], "op": report["op"], "dir": report.get("dir"),
            "results": results, "missing": [str(worker) for worker in missing]}


checkpoint_reports = CheckpointReports()

class modelsCheckpoint(Resource):
    def post(self):
        try:
            checkpoint_reports.put(parse_checkpoint_report(request.get_data()))
        except Exception as error:
            LOG_WARNING(f"/modelsCheckpoint report ignored: {error}")
            return "IGNORED", 400
        return "OK", 200


#Listener Server list of resources:
api.add_resource(ack, "/ackPy")
api.add_resource(trainRes, "/trainRes")
api.add_resource(predictRes, "/predRes")
api.add_resource(phaseResults, "/phaseResults")
api.add_resource(statistics, "/statistics")
api.add_resource(flRound, "/flRound")
api.add_resource(gossipMix, "/gossipMix")
api.add_resource(modelsCheckpoint, "/modelsCheckpoint")
api.add_resource(terminate, "/terminate")
