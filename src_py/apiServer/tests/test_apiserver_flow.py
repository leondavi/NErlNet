################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Protocol flow tests of ApiServer (apiServer.py) without a cluster: the main server is
a fake transmitter that acks events from a timer thread, as the receiver thread does.
Covers stop_on_error, phase errors with partial stats, main server errors, timeouts,
the dc/conn paths of initialization(), reset() and terminate().
"""

import importlib
import threading
import pytest

import globalVars as globe
from events_sync import EventSync
from singleton import Singleton
from nerl_errors import (NerlnetError, NerlnetPhaseError, NerlnetMainServerError, NerlnetTimeoutError,
                         NerlnetAbortedError, NerlnetHttpError)

# pytest imports the tests as package apiServer.tests, so `import apiServer` may be the package
api_module = importlib.import_module("apiServer")
if not hasattr(api_module, "ApiServer"):
    api_module = importlib.import_module("apiServer.apiServer")
ApiServer = api_module.ApiServer

ACK_DELAY_S = 0.05


def ack_later(sync, event):
    timer = threading.Timer(ACK_DELAY_S, sync.set_event_done, args=(event,))
    timer.daemon = True
    timer.start()


# ---------------------------------------------------------------------------
# Fakes
# ---------------------------------------------------------------------------
class FakeJsonDirParser():
    def __init__(self, *args, **kwargs):
        self.selection = (None, None, None)

    def get_user_selection_files(self):
        return self.selection

    def json_from_path(self, path):
        return {"nerlnetSettings": {"batchSize": "50"}, "connectionsMap": {"r1": ["mainServer"]}}


class FakeSourcePiece():
    def get_pointer_to_sourcePiece_CsvDataSet(self):
        return "/tmp/piece.csv"


class FakePhase():
    def __init__(self, name, phase_type="training"):
        self.name = name
        self.phase_type = phase_type
        self.processed = False

    def get_name(self):
        return self.name

    def get_phase_type(self):
        return self.phase_type

    def get_sources_pieces(self):
        return [FakeSourcePiece()]

    def get_sources_str_list(self):
        return "s1"

    def process_experiment_phase_data(self):
        self.processed = True


class FakeFlow():
    def __init__(self, phases):
        self.exp_phase_list = phases
        self.current_exp_phase_index = 0
        self.events_sync_inst = EventSync()

    def get_current_experiment_phase(self):
        return self.exp_phase_list[self.current_exp_phase_index]

    def get_csv_dataset(self):
        return None

    def get_events_sync(self):
        return self.events_sync_inst

    def get_exp_name(self):
        return "exp"

    def generate_stats(self, phase):
        return f"stats:{phase.get_name()}"


class FakeMainServerTransmitter():
    """Acks every request like a healthy main server; failures are injected per method / phase."""

    def __init__(self, api, flow):
        self.api = api
        self.flow = flow
        self.calls = []
        self.closed = False
        self.ack = True
        self.fail_set_phase_of = set()
        self.error_on_update_csv = None
        self.tags = []

    def send_jsons_to_devices(self, files):
        self.calls.append(("send_jsons", [field for field, _ in files]))
        if self.ack:
            ack_later(self.api.apiserver_event_sync, EventSync.SEND_JSONS)

    def update_csv(self, csv_files, source_pieces):
        self.calls.append(("update_csv", self.flow.get_current_experiment_phase().get_name()))
        if self.error_on_update_csv:
            threading.Timer(ACK_DELAY_S, self.flow.events_sync_inst.signal_error, args=(self.error_on_update_csv,)).start()
        else:
            ack_later(self.flow.events_sync_inst, EventSync.UPDATE_CSV)

    def clients_set_phase(self, phase_type, tag=None):
        name = self.flow.get_current_experiment_phase().get_name()
        self.calls.append(("set_phase", name))
        self.tags.append(tag)
        if name in self.fail_set_phase_of:
            raise NerlnetHttpError("phase update answered HTTP 500", "http://ms/clientsPhaseUpdate", 500, "boom")
        ack_later(self.flow.events_sync_inst, EventSync.UPDATE_PHASE)

    def start_casting(self, phase):
        self.calls.append(("casting", phase.get_name()))
        ack_later(self.flow.events_sync_inst, EventSync.START_CASTING)

    def statistics(self, sync):
        self.calls.append(("statistics", self.flow.get_current_experiment_phase().get_name()))
        sync.set_event_wait(sync.COMMUNICATION_STATS)
        ack_later(sync, sync.COMMUNICATION_STATS)
        sync.sync_on_event(sync.COMMUNICATION_STATS)

    def close(self):
        self.closed = True


@pytest.fixture
def api(monkeypatch, tmp_path):
    monkeypatch.setattr(api_module, "JsonDirParser", FakeJsonDirParser)
    monkeypatch.setattr(api_module, "EXPERIMENT_RESULTS_PATH", str(tmp_path / "results"))
    monkeypatch.setattr(globe, "experiment_focused_on", None)
    Singleton._instances.pop(ApiServer, None)
    server = ApiServer()
    yield server
    Singleton._instances.pop(ApiServer, None)


def focus(api, monkeypatch, phase_names):
    flow = FakeFlow([FakePhase(name) for name in phase_names])
    api.experiments_dict["exp"] = flow
    api.current_exp = flow
    monkeypatch.setattr(globe, "experiment_focused_on", flow)
    api.transmitter = FakeMainServerTransmitter(api, flow)
    return flow


def mark_jsons_sent(api):
    api.apiserver_event_sync.set_event_wait(EventSync.SEND_JSONS)
    api.apiserver_event_sync.set_event_done(EventSync.SEND_JSONS)


# ---------------------------------------------------------------------------
# send_jsons_to_devices
# ---------------------------------------------------------------------------
def write_jsons(tmp_path):
    dc_path = tmp_path / "dc_exp.json"
    conn_path = tmp_path / "conn_exp.json"
    dc_path.write_text("{}")
    conn_path.write_text("{}")
    return str(dc_path), str(conn_path)


def test_send_jsons_uses_initialization_paths(api, monkeypatch, tmp_path):
    focus(api, monkeypatch, ["p1"])
    api._dc_path, api._conn_path = write_jsons(tmp_path)

    def must_not_be_called():
        raise AssertionError("setJsons selection must not be used when initialization() paths exist")

    api.getUserJsons = must_not_be_called
    api.send_jsons_to_devices()
    assert api.transmitter.calls[0][0] == "send_jsons"
    assert api.apiserver_event_sync.get_event_status(EventSync.SEND_JSONS) == EventSync.DONE


def test_send_jsons_falls_back_to_setjsons_selection(api, monkeypatch, tmp_path):
    focus(api, monkeypatch, ["p1"])
    dc_path, conn_path = write_jsons(tmp_path)
    api.json_dir_parser.selection = (dc_path, conn_path, None)
    api.send_jsons_to_devices()
    assert api.transmitter.calls[0][0] == "send_jsons"


def test_send_jsons_without_files_raises(api, monkeypatch):
    focus(api, monkeypatch, ["p1"])
    with pytest.raises(ValueError):
        api.send_jsons_to_devices()


def test_send_jsons_times_out_without_ack(api, monkeypatch, tmp_path):
    focus(api, monkeypatch, ["p1"])
    api.transmitter.ack = False
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    api.set_timeouts({"send_jsons": 0.3})
    with pytest.raises(NerlnetTimeoutError):
        api.send_jsons_to_devices()


# ---------------------------------------------------------------------------
# Phases
# ---------------------------------------------------------------------------
def test_run_current_phase_protocol_order(api, monkeypatch):
    flow = focus(api, monkeypatch, ["p1"])
    mark_jsons_sent(api)
    api.run_current_experiment_phase()
    assert api.transmitter.calls == [("update_csv", "p1"), ("set_phase", "p1"), ("casting", "p1"), ("statistics", "p1")]
    assert flow.exp_phase_list[0].processed


def test_each_phase_run_sends_a_fresh_results_tag(api, monkeypatch):
    flow = focus(api, monkeypatch, ["p1", "p2"])
    expected = {}
    for phase in flow.exp_phase_list:
        phase.set_expected_results_tag = lambda tag, name=phase.name: expected.__setitem__(name, tag)
    mark_jsons_sent(api)
    api.run_all_experiment_phases()
    tags = api.transmitter.tags
    assert len(tags) == 2 and all(isinstance(t, int) and 0 < t <= 0xFFFFFFFF for t in tags)
    assert tags[0] != tags[1]                       # fresh per run (random u32, collision 2^-32)
    assert expected == {"p1": tags[0], "p2": tags[1]}  # the phase expects the tag it asked for


def test_new_results_tag_is_never_zero(monkeypatch):
    values = iter([0, 0, 7])
    monkeypatch.setattr(api_module.secrets, "randbits", lambda bits: next(values))
    assert api_module.new_results_tag() == 7


def test_send_jsons_clears_closed_results_seqs_of_every_phase(api, monkeypatch, tmp_path):
    flow = focus(api, monkeypatch, ["p1", "p2"])
    for phase in flow.exp_phase_list:
        phase.results_closed_phase_seq = 3
    flow.reset_results_sequences = lambda: [setattr(p, "results_closed_phase_seq", None) for p in flow.exp_phase_list]
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    api.send_jsons_to_devices()
    assert [p.results_closed_phase_seq for p in flow.exp_phase_list] == [None, None]


def test_main_server_error_interrupts_phase(api, monkeypatch):
    focus(api, monkeypatch, ["p1"])
    mark_jsons_sent(api)
    api.transmitter.error_on_update_csv = "source s1: bad csv"
    with pytest.raises(NerlnetMainServerError) as info:
        api.run_current_experiment_phase()
    assert info.value.reason == "source s1: bad csv"


def test_run_all_returns_stats_of_every_phase(api, monkeypatch):
    focus(api, monkeypatch, ["p1", "p2", "p3"])
    mark_jsons_sent(api)
    assert api.run_all_experiment_phases() == ["stats:p1", "stats:p2", "stats:p3"]


def test_run_all_stops_on_error_with_partial_stats(api, monkeypatch):
    focus(api, monkeypatch, ["p1", "p2", "p3"])
    mark_jsons_sent(api)
    api.transmitter.fail_set_phase_of = {"p2"}
    with pytest.raises(NerlnetPhaseError) as info:
        api.run_all_experiment_phases()
    assert info.value.phase_name == "p2"
    assert info.value.partial_stats == ["stats:p1"]
    assert isinstance(info.value.__cause__, NerlnetHttpError)
    assert isinstance(info.value, NerlnetError)
    # p3 never started
    assert ("update_csv", "p3") not in api.transmitter.calls


def test_run_all_continue_on_error_keeps_old_behaviour(api, monkeypatch, caplog):
    focus(api, monkeypatch, ["p1", "p2", "p3"])
    mark_jsons_sent(api)
    api.transmitter.fail_set_phase_of = {"p2"}
    assert api.run_all_experiment_phases(stop_on_error=False) == ["stats:p1", "stats:p3"]
    assert "Traceback" in caplog.text


def test_run_all_requires_jsons_sent(api, monkeypatch):
    focus(api, monkeypatch, ["p1"])
    with pytest.raises(AssertionError):
        api.run_all_experiment_phases()


# ---------------------------------------------------------------------------
# Timeouts / terminate / reset
# ---------------------------------------------------------------------------
def test_set_timeouts_applies_to_current_and_new_flows(api, monkeypatch):
    flow = focus(api, monkeypatch, ["p1"])
    api.set_timeouts({"update_csv": 12, EventSync.START_CASTING: 34})
    assert api.apiserver_event_sync.get_timeout(EventSync.UPDATE_CSV) == 12
    assert flow.get_events_sync().get_timeout(EventSync.START_CASTING) == 34
    with pytest.raises(ValueError):
        api.set_timeouts({"bogus": 1})
    assert "bogus" not in api.event_timeouts


def test_terminate_aborts_waits_and_closes_transmitter(api, monkeypatch, tmp_path):
    focus(api, monkeypatch, ["p1"])
    api.transmitter.ack = False
    api._dc_path, api._conn_path = write_jsons(tmp_path)
    transmitter = api.transmitter
    errors = []

    def blocked_send_jsons():
        try:
            api.send_jsons_to_devices()
        except Exception as error:
            errors.append(error)

    worker = threading.Thread(target=blocked_send_jsons)
    worker.start()
    threading.Event().wait(0.2)
    assert api.terminate() is True
    worker.join(2)
    assert not worker.is_alive()
    assert len(errors) == 1 and isinstance(errors[0], NerlnetAbortedError)
    assert transmitter.closed
    assert not hasattr(api, "transmitter")


def test_reset_stops_receiver_and_drops_transmitter(api, monkeypatch):
    focus(api, monkeypatch, ["p1"])
    stop_calls = []
    monkeypatch.setattr(api_module.receiver, "stop_receiver", lambda: stop_calls.append(True), raising=False)
    transmitter = api.transmitter
    api.set_timeouts({"update_csv": 5})
    api.reset()
    assert stop_calls == [True]
    assert transmitter.closed
    assert not hasattr(api, "transmitter")
    assert api.experiments_dict == {}
    assert api.event_timeouts == {}
    assert api._dc_path is None


def test_initialization_stores_paths_and_renews_transmitter(api, monkeypatch, tmp_path):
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

    flow_print = []
    monkeypatch.setattr(FakeFlow, "print", lambda self: flow_print.append(True), raising=False)
    monkeypatch.setattr(api_module, "NetworkComponents", FakeComponents)
    monkeypatch.setattr(ApiServer, "_ApiServer__new_experiment", fake_new_experiment)
    monkeypatch.setattr(ApiServer, "_start_receiver", lambda self: None)
    monkeypatch.setattr(globe, "components", None)

    api.terminate()  # an aborted api sync must be replaced by initialization()
    api.initialization("exp", dc_path, conn_path, "exp.json")
    first_transmitter = api.transmitter
    assert (api._dc_path, api._conn_path) == (dc_path, conn_path)
    assert first_transmitter.mainServerAddress == "http://127.0.0.1:8080"
    assert not api.apiserver_event_sync.is_aborted()

    api.initialization("exp2", dc_path, conn_path, "exp.json")
    assert api.transmitter is not first_transmitter  # not stale after a new initialization
    first_transmitter.close()
    api.transmitter.close()


class FakeReceiverComponents():
    receiverIp = "127.0.0.1"
    receiverPort = "8095"


class AliveThread():
    def is_alive(self):
        return True


def test_running_receiver_is_refreshed_not_left_stale(api, monkeypatch):
    focus(api, monkeypatch, ["p1"])
    monkeypatch.setattr(globe, "components", FakeReceiverComponents())
    monkeypatch.setattr(api_module, "_receiver_thread", AliveThread())
    flask_config = api_module.receiver.receiver.config
    for key in ("TRANSMITTER", "API_SERVER_EVENT_SYNC", "GLOBE_COMPONNETNS"):
        monkeypatch.setitem(flask_config, key, None)
    api._start_receiver()
    assert flask_config["TRANSMITTER"] is api.transmitter
    assert flask_config["API_SERVER_EVENT_SYNC"] is api.apiserver_event_sync


def test_receiver_port_used_by_another_process_is_reported(api, monkeypatch):
    focus(api, monkeypatch, ["p1"])
    monkeypatch.setattr(globe, "components", FakeReceiverComponents())
    monkeypatch.setattr(api_module, "_receiver_thread", None)
    monkeypatch.setattr(api_module, "is_port_free", lambda port, host="localhost": False)
    with pytest.raises(SystemExit):  # used to be silent and hang waiting for acks
        api._start_receiver()


def _non_loopback_ipv4():
    """An IPv4 address of this machine other than 127.0.0.1 (no packet is sent), None without one."""
    import socket
    probe = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    try:
        probe.connect(("192.0.2.1", 9))  # TEST-NET-1: only selects the outgoing interface
        address = probe.getsockname()[0]
    except OSError:
        return None
    finally:
        probe.close()
    return None if address.startswith("127.") or address == "0.0.0.0" else address


def test_receiver_port_probe_uses_the_receiver_address(api, monkeypatch):
    """A listener on localhost:<port> does not block a receiver configured on a LAN address (and vice versa)."""
    import socket
    lan_ip = _non_loopback_ipv4()
    if lan_ip is None:
        pytest.skip("no non-loopback IPv4 address on this machine")
    focus(api, monkeypatch, ["p1"])
    other = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    other.bind(("127.0.0.1", 0))
    other.listen(1)
    port = other.getsockname()[1]

    class LanComponents():
        receiverIp = lan_ip
        receiverPort = str(port)

    started = []
    monkeypatch.setattr(globe, "components", LanComponents())
    monkeypatch.setattr(api_module, "_receiver_thread", None)
    monkeypatch.setattr(api_module.receiver, "start_receiver", lambda *args, **kwargs: started.append(args) or AliveThread())
    try:
        api._start_receiver()  # used to sys.exit: the probe connected to localhost
        assert len(started) == 1
        assert api_module.is_port_free(port, lan_ip)
        assert not api_module.is_port_free(port, "127.0.0.1")
    finally:
        other.close()


def test_validate_jsons_reports_links_and_routing_messages():
    conn = {"connectionsMap": {"r1": ["mainServer", "c1", "r2"], "r2": ["c2"]},
            "linksProperties": {"r1->c2": {"latencyMs": 5}},
            "routing": {"staticRoutes": {"r1": {"c2": "c1"}}}}
    dc = {"routers": [{"name": "r1", "policy": "7"}, {"name": "r2"}]}
    report = ApiServer.validate_jsons(dc, conn, log=False)
    assert report["errors"] == ["linksProperties['r1->c2']: r1 and c2 are not adjacent in connectionsMap",
                                "static route r1 \u2192 c2 via c1: the next hop must be a router or the destination"]
    conn.pop("linksProperties")
    conn.pop("routing")
    report = ApiServer.validate_jsons(dc, conn, log=False)
    assert report == {"errors": [], "warnings": ["router r1: unknown policy 7, using 0 (shortest path)"], "infos": []}


def test_initialization_rejects_an_invalid_routing_config(api, monkeypatch, tmp_path):
    import json
    from nerl_errors import NerlnetConfigError
    monkeypatch.setattr(api.json_dir_parser, "json_from_path", lambda path: json.loads(open(path).read()), raising=False)
    dc_path, conn_path = tmp_path / "dc_bad.json", tmp_path / "conn_bad.json"
    dc_path.write_text('{"routers": [{"name": "r1"}], "nerlnetSettings": {"routing": {"ttl": 300}}}')
    conn_path.write_text('{"connectionsMap": {"r1": ["c1"]}}')
    with pytest.raises(NerlnetConfigError) as raised:
        api.initialization("exp", str(dc_path), str(conn_path), "exp.json")
    assert raised.value.errors == ["nerlnetSettings.routing.ttl must be an integer between 2 and 255"]
    assert isinstance(raised.value, ValueError)
