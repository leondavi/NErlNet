################################################
# Nerlnet - 2023 GPL-3.0 license
# Authors: Haran Cohen, David Leon, Dor Yerchi #
################################################
"""
HTTP client of the apiServer: every request to the main server goes through here.

All requests share one requests.Session (persistent connections) with a retry
adapter that retries only failed connection attempts (the request never reached
the peer, so retrying is always safe).  Every request has an explicit
(connect, read) timeout.  Failures raise the errors of nerl_errors.py:
NerlnetTransportError (connection refused / timeout, a ConnectionError) and
NerlnetHttpError (non 2xx answer).

Wire formats (defaults: updateCSV v2, results nres1):
  csv_wire        "v2" query string fields + zlib(csv) body, forwarded unchanged by the
                  main server; "v1" zlib('index#total#..#type#csv'). A main server that
                  rejects v2 (older versions) is answered with v1 from then on.
  results_format  "nres1" asks the main server for NRES v1 results chunks (header
                  x-nerl-results: nres1 on /clientsPhaseUpdate); clients_set_phase()
                  returns the format the main server chose ("json" for older ones).
  results tag     clients_set_phase(phase, tag) also sends x-nerl-results-tag: <u32 != 0>,
                  a fresh random number per phase run; the main server writes it into the
                  last u32 of every NRES chunk header of that phase and echoes the header
                  (older main servers ignore it and send 0 - see receiver.handle_phase_results).
"""
import os
import json
import zlib
import requests
from requests.adapters import HTTPAdapter
from urllib3.util.retry import Retry
import globalVars as globe
from definitions import *
from logger import *
from nerl_errors import NerlnetTransportError, NerlnetHttpError
from experiment_flow import *

CONNECT_TIMEOUT_S = 5
DEFAULT_READ_TIMEOUT_S = 30
SEND_JSONS_MIN_READ_TIMEOUT_S = 30
SEND_JSONS_READ_TIMEOUT_S_PER_MB = 2
UPDATE_CSV_MIN_READ_TIMEOUT_S = 60
UPDATE_CSV_READ_TIMEOUT_S_PER_MB = 1
CONNECT_RETRIES = 3
RETRY_BACKOFF_FACTOR = 0.5
HTTP_ERROR_BODY_MAX_CHARS = 512
BYTES_PER_MB = 1024 * 1024

CSV_WIRE_V1 = "v1" # zlib('index#total#source#workers#phase#batches#type#csv')
CSV_WIRE_V2 = "v2" # /updateCSV?v=2&index=..&total=..&source=..&workers=..&phase=..&batches=..&type=.. body zlib(csv)
CSV_WIRE_FORMATS = (CSV_WIRE_V1, CSV_WIRE_V2)
# answers of a main server without updateCSV v2 (pre v2 handler crash, missing route / method): fall back to v1
UPDATE_CSV_V2_UNSUPPORTED_STATUSES = (404, 405, 500, 501)
DEFAULT_CSV_WIRE = CSV_WIRE_V2

NERL_RESULTS_HEADER = "x-nerl-results"
NERL_RESULTS_TAG_HEADER = "x-nerl-results-tag"
RESULTS_TAG_MAX = 0xFFFFFFFF
RESULTS_FORMATS = (RESULTS_FORMAT_NRES1, RESULTS_FORMAT_JSON) # experiment_phase.py
DEFAULT_RESULTS_FORMAT = RESULTS_FORMAT_NRES1


def create_http_session() -> requests.Session:
    """A requests.Session that retries failed connection attempts only (never a sent request)."""
    session = requests.Session()
    retry = Retry(total=CONNECT_RETRIES, connect=CONNECT_RETRIES, read=0, status=0, other=0,
                  backoff_factor=RETRY_BACKOFF_FACTOR, raise_on_status=False)
    adapter = HTTPAdapter(max_retries=retry)
    session.mount('http://', adapter)
    session.mount('https://', adapter)
    token = os.environ.get(NERL_TOKEN_ENV, "").strip()
    if token:
        session.headers[NERL_TOKEN_HEADER] = token # control requests of devices with NERLNET_TOKEN set
    return session


def read_timeout_for_size(num_bytes: int, min_timeout_s: float, s_per_mb: float) -> float:
    return max(min_timeout_s, s_per_mb * (num_bytes / BYTES_PER_MB))


def multipart_files_size(files) -> int:
    """Total size in bytes of a requests `files` list [(field, (name, fileobj, type)), ...]."""
    total = 0
    for _, file_tuple in files:
        file_obj = file_tuple[1] if isinstance(file_tuple, (tuple, list)) else file_tuple
        if isinstance(file_obj, (bytes, bytearray, str)):
            total += len(file_obj)
            continue
        try:
            total += os.fstat(file_obj.fileno()).st_size
        except (AttributeError, OSError, ValueError):
            try:
                position = file_obj.tell()
                file_obj.seek(0, os.SEEK_END)
                total += file_obj.tell() - position
                file_obj.seek(position)
            except (AttributeError, OSError, ValueError):
                pass
    return total


def _parse_results_tag(value) -> int:
    """The echoed x-nerl-results-tag (0 when missing or malformed)."""
    try:
        tag = int(str(value).strip())
    except (TypeError, ValueError):
        return 0
    return tag if 0 < tag <= RESULTS_TAG_MAX else 0


class Transmitter:

    def __init__(self, experiment_flow : ExperimentFlow, mainServerAddress, csv_wire : str = DEFAULT_CSV_WIRE, session : requests.Session = None,
                 results_format : str = DEFAULT_RESULTS_FORMAT):
        # Addresses used throughout the module:
        self.experiment_flow = experiment_flow
        self.mainServerAddress = mainServerAddress
        self.sourceInitAddr = self.mainServerAddress + '/sourceInit'
        self.clientsPhaseUpdateAddress = self.mainServerAddress + '/clientsPhaseUpdate'
        self.updateCSVAddress = self.mainServerAddress + '/updateCSV'
        self.startCastingAddress = self.mainServerAddress + '/startCasting'
        self.statisticsAddress = self.mainServerAddress + '/statistics'
        self.restart_address = self.mainServerAddress + '/restart'
        self.save_models_address = self.mainServerAddress + '/saveModels'
        self.load_models_address = self.mainServerAddress + '/loadModels'
        self.ack_validation_address = self.mainServerAddress + '/apiserver_ack_validation'
        main_server_http_with_init_port = f'{self.mainServerAddress.split(":")[0]}:{self.mainServerAddress.split(":")[1]}:{JSON_INIT_HANDLER_ERL_PORT}'
        self.send_jsons_address = main_server_http_with_init_port + '/sendJsons'
        if csv_wire not in CSV_WIRE_FORMATS:
            raise ValueError(f"csv_wire must be one of {CSV_WIRE_FORMATS}, got '{csv_wire}'")
        self.csv_wire = csv_wire
        if results_format not in RESULTS_FORMATS:
            raise ValueError(f"results_format must be one of {RESULTS_FORMATS}, got '{results_format}'")
        self.results_format = results_format
        self.session = session if session is not None else create_http_session()
        self.last_results_tag = 0 # x-nerl-results-tag echoed by the main server for the last phase request

    def close(self):
        """Close the pooled HTTP connections."""
        try:
            self.session.close()
        except Exception as error:
            LOG_WARNING(f"Failed to close the transmitter HTTP session: {error}")

    def _post(self, url : str, *, data = None, files = None, params = None, headers = None, timeout = (CONNECT_TIMEOUT_S, DEFAULT_READ_TIMEOUT_S), what : str = ""):
        """POST and return the response; raise NerlnetTransportError / NerlnetHttpError on failure."""
        what = what or url
        try:
            response = self.session.post(url, data = data, files = files, params = params, headers = headers, timeout = timeout)
        except requests.exceptions.Timeout as error:
            LOG_ERROR(f"Timeout Error: {what} ({url}) did not answer within {timeout} s")
            raise NerlnetTransportError(f"timeout: {what} ({url}) did not answer within {timeout} s", url, error) from error
        except requests.exceptions.ConnectionError as error:
            LOG_ERROR(f"Connection Error: failed to connect to {url}")
            raise NerlnetTransportError(f"connection error: failed to connect to {url} ({what}): {error}", url, error) from error
        except requests.exceptions.RequestException as error:
            LOG_ERROR(f"Request Error: {what} ({url}) failed: {error}")
            raise NerlnetTransportError(f"request to {url} ({what}) failed: {error}", url, error) from error
        try:
            response.raise_for_status()
        except requests.exceptions.HTTPError as error:
            body = (response.text or "")[:HTTP_ERROR_BODY_MAX_CHARS]
            LOG_ERROR(f"HTTP Error: {what} ({url}) answered {response.status_code}")
            raise NerlnetHttpError(f"{what} ({url}) answered HTTP {response.status_code}: {body}", url, response.status_code, body, error) from error
        return response

    def send_ack_validation(self):
        self._post(self.ack_validation_address, data = "ok", what = "ack validation")

    def clients_set_phase(self, phase: str, tag: int = None) -> str:
        """
        Request a phase; returns the results format of the phase chosen by the main server (nres1 / json).
        tag (u32, 1..2^32-1): results tag of this phase run, sent as x-nerl-results-tag with NRES results.
        last_results_tag is the tag the main server echoed (0 when it did not: older main servers).
        """
        LOG_INFO(f'Phase {phase} requested from Main Server')
        headers = None
        if self.results_format == RESULTS_FORMAT_NRES1:
            headers = {NERL_RESULTS_HEADER: self.results_format}
            if tag is not None:
                if isinstance(tag, bool) or not isinstance(tag, int) or not 0 < tag <= RESULTS_TAG_MAX:
                    raise ValueError(f"results tag must be an integer in 1..{RESULTS_TAG_MAX}, got {tag!r}")
                headers[NERL_RESULTS_TAG_HEADER] = str(tag)
        response = self._post(self.clientsPhaseUpdateAddress, data = phase, headers = headers, what = f"phase update ({phase})")
        self.last_results_tag = _parse_results_tag(response.headers.get(NERL_RESULTS_TAG_HEADER))
        results_format = (response.headers.get(NERL_RESULTS_HEADER) or RESULTS_FORMAT_JSON).strip().lower()
        if results_format not in RESULTS_FORMATS:
            LOG_WARNING(f"Main server answered an unknown results format '{results_format}' - assuming json")
            results_format = RESULTS_FORMAT_JSON
        return results_format


    def send_jsons_to_devices(self, files):
        read_timeout = read_timeout_for_size(multipart_files_size(files), SEND_JSONS_MIN_READ_TIMEOUT_S, SEND_JSONS_READ_TIMEOUT_S_PER_MB)
        self._post(self.send_jsons_address, files = files, timeout = (CONNECT_TIMEOUT_S, read_timeout), what = "sending json files to the main server")


    def update_csv(self, csv_files: list, source_pieces: list):
        total_sources = len(csv_files)
        if total_sources != len(source_pieces):
            raise ValueError(f"update_csv: {total_sources} csv files for {len(source_pieces)} source pieces")
        for index in range(total_sources):
            csv_file = csv_files[index]
            source_piece = source_pieces[index]
            source_name = source_piece.get_source_name()
            target_workers = source_piece.get_target_workers()
            num_of_batches = source_piece.get_num_of_batches()
            nerltensor_type = source_piece.get_nerltensor_type()
            phase_type = source_piece.get_phase()
            with open(csv_file, 'r') as file:
                csv_bytes = file.read().encode()
            read_timeout = read_timeout_for_size(len(csv_bytes), UPDATE_CSV_MIN_READ_TIMEOUT_S, UPDATE_CSV_READ_TIMEOUT_S_PER_MB)
            fields = (index + 1, total_sources, source_name, target_workers, phase_type, num_of_batches, nerltensor_type)
            what = f"update csv {csv_file} of source {source_name}"
            if self.csv_wire == CSV_WIRE_V2:
                try:
                    self._post_csv_v2(csv_bytes, fields, read_timeout, what)
                except NerlnetHttpError as error:
                    # main servers before protocol v2 crash on the v2 body (HTTP 500); 404 / 405 / 501: no such
                    # route / method. A v2 main server answers 400 for bad fields: that error is raised as is.
                    if error.status not in UPDATE_CSV_V2_UNSUPPORTED_STATUSES:
                        raise
                    LOG_WARNING(f"The main server rejected updateCSV v2 (HTTP {error.status}) - using v1 from now on")
                    self.csv_wire = CSV_WIRE_V1
                    self._post_csv_v1(csv_bytes, fields, read_timeout, what)
            else:
                self._post_csv_v1(csv_bytes, fields, read_timeout, what)
            csv_bytes = None
            LOG_INFO(f'{((index+1)/total_sources)*100:.2f}% Sent')
        LOG_INFO(f'Data Transmission To Sources Is Completed!')

    def _post_csv_v2(self, csv_bytes : bytes, fields : tuple, read_timeout : float, what : str):
        index, total_sources, source_name, target_workers, phase_type, num_of_batches, nerltensor_type = fields
        workers_str = ",".join(target_workers) if isinstance(target_workers, (list, tuple)) else str(target_workers)
        params = {'v': '2', 'index': index, 'total': total_sources, 'source': source_name, 'workers': workers_str,
                  'phase': phase_type, 'batches': num_of_batches, 'type': nerltensor_type}
        self._post(self.updateCSVAddress, data = zlib.compress(csv_bytes), params = params,
                   timeout = (CONNECT_TIMEOUT_S, read_timeout), what = what)

    def _post_csv_v1(self, csv_bytes : bytes, fields : tuple, read_timeout : float, what : str):
        index, total_sources, source_name, target_workers, phase_type, num_of_batches, nerltensor_type = fields
        if isinstance(target_workers, (list, tuple)):
            target_workers = ",".join(target_workers)
        header = f'{index}#{total_sources}#{source_name}#{target_workers}#{phase_type}#{num_of_batches}#{nerltensor_type}#'.encode()
        self._post(self.updateCSVAddress, data = zlib.compress(header + csv_bytes),
                   timeout = (CONNECT_TIMEOUT_S, read_timeout), what = what)

    def start_casting(self, experiment_phase : ExperimentPhase):
        dataStr = f"{experiment_phase.get_sources_str_list()}"
        self._post(self.startCastingAddress, data = dataStr, what = "start casting to sources") #startCasting to sources

    def restart(self):
        self._post(self.restart_address, data = 'restart', what = "restart")

    def models_checkpoint(self, op : str, request_id : int, workers = None, directory : str = None):
        """saveModels / loadModels request (json); the report arrives at the receiver (/modelsCheckpoint)."""
        if op not in ("save", "load"):
            raise ValueError(f"op must be save or load, got '{op}'")
        body = {"request": int(request_id)}
        if workers is not None:
            body["workers"] = list(workers)
        if directory is not None:
            body["dir"] = str(directory)
        url = self.save_models_address if op == "save" else self.load_models_address
        self._post(url, data = json.dumps(body), headers = {"content-type": "application/json"}, what = f"{op} models request")

    def statistics(self, event_sync_inst : EventSync):
        LOG_INFO("Statistics requested from Main Server")
        event_sync_inst.set_event_wait(event_sync_inst.COMMUNICATION_STATS)
        self._post(self.statisticsAddress, data = 'getStatistics', what = "statistics request")
        event_sync_inst.sync_on_event(event_sync_inst.COMMUNICATION_STATS)
        LOG_INFO("Statistics received from Main Server")
