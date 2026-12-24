################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests for the NerlWorld bridge. They run without a Nerlnet cluster and
without any third-party package: ApiServer is replaced by a small fake that
calls the same transmitter hooks in the same order as the real one.

    python3 -m unittest discover -s src_py/nerlWorldBridge/tests -v
"""

import io
import json
import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

from bridge import BridgeServer  # noqa: E402
from protocol import Emitter, ProtocolError, parse_command, to_jsonable, hint_for_exception  # noqa: E402
from session import StepTracker  # noqa: E402


# ---------------------------------------------------------------------------
# Fakes mimicking the parts of ApiServer that the bridge touches
# ---------------------------------------------------------------------------
class FakeEventSync():
    MAIN_SERVER_ERROR = 5
    DONE = 1
    WAIT = 2

    def __init__(self):
        self.tracking_dict = {self.MAIN_SERVER_ERROR: self.WAIT}


class FakeColumn(list):
    def tolist(self):
        return list(self)


class FakeFrame():
    """Just enough of a pandas DataFrame for results.py."""

    def __init__(self, data):
        self.data = data
        self.columns = list(data.keys()) if isinstance(data, dict) else []

    def __getitem__(self, key):
        return FakeColumn(self.data[key])

    def to_dict(self, orient="records"):
        return self.data


class FakeSourcePiece():
    def get_source_name(self):
        return "s1"

    def get_target_workers(self):
        return "w1,w2"

    def get_num_of_batches(self):
        return 3


class FakePhase():
    def __init__(self, name, phase_type):
        self.name, self.phase_type = name, phase_type
        self.processed = False

    def get_name(self):
        return self.name

    def get_phase_type(self):
        return self.phase_type

    def get_sources_pieces(self):
        return [FakeSourcePiece()]

    def process_experiment_phase_data(self):
        self.processed = True

    def get_fl_rounds(self):
        # Federated round records as a newer ApiServer would expose them.
        if self.phase_type != "training":
            return []
        return [{"collaboration": "fl1", "round": r, "participants": "c1,c2", "bytes_up": 100 * r} for r in (1, 2)]


class FakeStats():
    def __init__(self, phase):
        self.phase = phase

    def get_loss_ts(self):
        return FakeFrame({"w1": [1.0, 0.5, float("nan")], "w2": [0.9, 0.4, 0.2]})

    def get_confusion_matrices(self):
        return {}, {("w1", "A"): [[5, 1], [0, 4]]}

    def get_model_performence_stats(self, matrices):
        return FakeFrame([{"Worker": "w1", "Class": "A", "Accuracy": 0.9, "F1": 0.89}])

    def get_communication_stats_main_server(self):
        return {"messages_sent": 10}

    def get_communication_stats_routers(self):
        return {"r1": {"messages_sent": 4}}

    def get_communication_stats_clients(self):
        return {"c1": {"messages_sent": 2}}

    def get_communication_stats_workers(self):
        return {"w1": {"batches_received_train": 3}}

    def get_communication_stats_sources(self):
        raise RuntimeError("no stats from sources")  # exercise the warning path

    def get_actual_frequencies_of_sources(self):
        return {"s1": 59.5}

    def get_performance_stats_clients(self):
        return {"c1": {"cpu": 0.5}}

    def get_recieved_batches(self):
        return {"phase:p,s1->w1": [0, 1, 2], "phase:p,s1->w2": [0, 1]}

    def get_missed_batches(self):
        return {"phase:p,s1->w2": [2]}

    def get_fl_rounds_df(self):
        return self.phase.get_fl_rounds()


class FakeFlow():
    def __init__(self):
        self.exp_phase_list = [FakePhase("train", "training"), FakePhase("predict", "prediction")]
        self.current_exp_phase_index = 0
        self.sync = FakeEventSync()

    def get_current_experiment_phase(self):
        return self.exp_phase_list[self.current_exp_phase_index]

    def get_events_sync(self):
        return self.sync

    def generate_stats(self, phase):
        return FakeStats(phase)

    def get_fl_rounds_df(self):
        # The experiment-wide table: every record names its phase.
        return [{"collaboration": "fl1", "round": r, "phase": "train"} for r in (1, 2)]


class FakeTransmitter():
    def __init__(self):
        self.calls = []

    def update_csv(self, *args):
        self.calls.append("update_csv")

    def clients_set_phase(self, *args):
        self.calls.append("clients_set_phase")

    def start_casting(self, *args):
        self.calls.append("start_casting")

    def statistics(self, *args):
        self.calls.append("statistics")


class FakeApiServer():
    def __init__(self):
        self.flow = FakeFlow()
        self.transmitter = FakeTransmitter()
        self.apiserver_event_sync = FakeEventSync()
        self.jsons_sent = False
        self.init_args = None

    def initialization(self, name, dc, conn, exp, csv_path=""):
        self.init_args = (name, dc, conn, exp, csv_path)

    def get_experiment_flow(self, name):
        return self.flow

    def send_jsons_to_devices(self):
        assert self.getUserJsons()[0].endswith("dc_test.json")
        self.jsons_sent = True

    def experiment_phase_is_valid(self):
        return self.flow.current_exp_phase_index < len(self.flow.exp_phase_list)

    def run_current_experiment_phase(self):
        # Same order as ApiServer.run_current_experiment_phase
        self.transmitter.update_csv()
        self.transmitter.clients_set_phase()
        self.transmitter.start_casting()
        self.flow.get_current_experiment_phase().process_experiment_phase_data()
        self.transmitter.statistics()

    def next_experiment_phase(self):
        self.flow.current_exp_phase_index += 1

    def communication_stats(self):
        self.transmitter.statistics()


# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------
class ProtocolParsingTest(unittest.TestCase):
    def test_parses_valid_command(self):
        cmd = parse_command('{"id": 7, "cmd": "init", "args": {"dc": "a.json"}}\n')
        self.assertEqual((cmd.id, cmd.name, cmd.args), (7, "init", {"dc": "a.json"}))

    def test_missing_args_defaults_to_empty_dict(self):
        self.assertEqual(parse_command('{"id": 1, "cmd": "ping"}').args, {})
        self.assertEqual(parse_command('{"id": 1, "cmd": "ping", "args": null}').args, {})

    def test_rejects_bad_input(self):
        for line in ("", "not json", "[1,2]", '{"id": 1}', '{"cmd": "explode"}', '{"cmd": "init", "args": [1]}'):
            with self.subTest(line=line):
                with self.assertRaises(ProtocolError):
                    parse_command(line)

    def test_to_jsonable_handles_nan_tuples_and_numpy_like(self):
        class NumpyLike():
            def tolist(self):
                return [1, float("inf")]
        out = to_jsonable({("w1", "A"): float("nan"), "arr": NumpyLike(), "t": (1, 2)})
        self.assertEqual(out, {"w1/A": None, "arr": [1, None], "t": [1, 2]})
        json.dumps(out, allow_nan=False)  # must be strict JSON

    def test_hints(self):
        self.assertIn("NerlnetRun.sh", hint_for_exception(ConnectionError("Connection refused"), {}))
        self.assertIn("pip", hint_for_exception(ModuleNotFoundError("No module named 'flask'", name="flask"), {}))
        self.assertIn("batchSize", hint_for_exception(AssertionError("Make sure the batch size field ..."), {}))


class PartialResultsTest(unittest.TestCase):
    def test_phase_wins_and_stats_copy_is_read(self):
        from results import partial_results_of

        class Obj():
            pass

        phase, stats = Obj(), Obj()
        self.assertEqual(partial_results_of(stats, phase), (False, []))
        stats.results_partial, stats.missing_results_chunks = True, [2]
        self.assertEqual(partial_results_of(stats), (True, [2]))
        phase.results_partial, phase.missing_results_chunks = False, []
        self.assertEqual(partial_results_of(stats, phase), (False, []))


class StepTrackerTest(unittest.TestCase):
    def test_entering_a_step_closes_the_previous_one(self):
        out = io.StringIO()
        tracker = StepTracker(Emitter(out))
        tracker.begin_phase(0)
        tracker.enter("send_data")
        tracker.enter("send_data")  # duplicate notifications are ignored
        tracker.enter("casting")
        tracker.finish()
        events = [json.loads(line) for line in out.getvalue().splitlines()]
        self.assertEqual([(e["step"], e["state"]) for e in events],
                         [("send_data", "started"), ("send_data", "done"), ("casting", "started"), ("casting", "done")])


class BridgeServerTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.files = {}
        for key in ("dc", "conn", "exp"):
            path = os.path.join(self.tmp.name, f"{key}_test.json")
            with open(path, "w") as handle:
                json.dump({"experimentName": "unit"} if key == "exp" else {}, handle)
            self.files[key] = path
        self.out = io.StringIO()
        self.api = FakeApiServer()
        self.server = BridgeServer(Emitter(self.out), self.tmp.name, api_factory=lambda dc: self.api, synchronous=True)

    def tearDown(self):
        self.tmp.cleanup()

    def send(self, cmd_id, name, args=None):
        return self.server.handle_line(json.dumps({"id": cmd_id, "cmd": name, "args": args or {}}))

    def events(self):
        return [json.loads(line) for line in self.out.getvalue().splitlines()]

    def response(self, cmd_id):
        return [e for e in self.events() if e["event"] == "response" and e["id"] == cmd_id][-1]

    def test_ping_and_env(self):
        self.send(1, "ping")
        self.assertTrue(self.response(1)["data"]["pong"])
        self.send(2, "env")
        data = self.response(2)["data"]
        self.assertIn("packages", data)
        self.assertIn("python_version", data)

    def test_full_run_emits_steps_results_and_writes_files(self):
        results_dir = os.path.join(self.tmp.name, "results")
        self.send(1, "init", dict(self.files, results_dir=results_dir, precision={"label": "fp16"}))
        init = self.response(1)
        self.assertTrue(init["ok"], init)
        self.assertEqual(init["data"]["experiment_name"], "unit")
        self.assertEqual(len(init["data"]["phases"]), 2)

        self.send(2, "run_all")
        self.assertTrue(self.response(2)["ok"], self.response(2))
        self.assertTrue(self.api.jsons_sent)

        events = self.events()
        steps = [(e["step"], e["state"]) for e in events if e["event"] == "step" and e.get("phase") == 0]
        self.assertEqual([s for s, state in steps if state == "started"],
                         ["send_data", "set_phase", "casting", "processing", "statistics", "results"])
        results = [e["results"] for e in events if e["event"] == "phase_results"]
        self.assertEqual([r["phase_type"] for r in results], ["training", "prediction"])
        train, predict = results
        self.assertEqual(train["loss"]["w1"], [1.0, 0.5, None])
        self.assertEqual(train["min_loss"]["w2"], 0.2)
        self.assertEqual(train["batches"], [{"worker": "w1", "received": 3, "dropped": 0},
                                            {"worker": "w2", "received": 2, "dropped": 1}])
        self.assertTrue(any("sources" in w for w in train["warnings"]))
        self.assertEqual(predict["confusion"][0]["matrix"], [[5, 1], [0, 4]])
        self.assertEqual(predict["performance"][0]["F1"], 0.89)
        self.assertEqual([r["round"] for r in train["fl_rounds"]], [1, 2])
        self.assertEqual(predict["fl_rounds"], [])  # not the training rounds again
        live = [e for e in events if e["event"] == "fl_round"]
        self.assertEqual([(e["phase"], e["round"]["round"]) for e in live], [(0, 1), (0, 2)])

        finished = [e for e in events if e["event"] == "finished"][-1]
        self.assertTrue(finished["ok"])
        with open(os.path.join(results_dir, "results.json")) as handle:
            saved = json.load(handle)
        self.assertEqual(len(saved["phases"]), 2)
        self.assertEqual(saved["precision"], {"label": "fp16"})
        self.assertTrue(os.path.isfile(os.path.join(results_dir, "phase1_train_loss.csv")))
        self.assertTrue(os.path.isfile(os.path.join(results_dir, "phase2_predict_performance.csv")))
        self.assertTrue(os.path.isfile(os.path.join(results_dir, "phase1_train_fl_rounds.csv")))

    def test_partial_results_are_forwarded_per_phase(self):
        # The ApiServer flags a phase whose results chunk never arrived.
        train = self.api.flow.exp_phase_list[0]
        train.results_partial, train.missing_results_chunks = True, [3, 1]
        self.send(1, "init", dict(self.files, results_dir=os.path.join(self.tmp.name, "results")))
        self.assertTrue(self.response(1)["ok"])
        self.send(2, "run_all")
        self.assertTrue(self.response(2)["ok"], self.response(2))
        events = self.events()
        results = {e["index"]: e["results"] for e in events if e["event"] == "phase_results"}
        self.assertTrue(results[0]["results_partial"])
        self.assertEqual(results[0]["missing_results_chunks"], [1, 3])
        self.assertTrue(any("partial results" in w for w in results[0]["warnings"]))
        self.assertFalse(results[1]["results_partial"])
        self.assertEqual(results[1]["missing_results_chunks"], [])
        finished = {e["index"]: e for e in events if e["event"] == "phase" and e["state"] == "finished"}
        self.assertEqual((finished[0]["results_partial"], finished[0]["missing_results_chunks"]), (True, [1, 3]))
        self.assertEqual((finished[1]["results_partial"], finished[1]["missing_results_chunks"]), (False, []))

    def test_step_mode(self):
        self.send(1, "init", self.files)
        self.send(2, "send_jsons")
        self.send(3, "run_phase")
        self.assertEqual(self.response(3)["data"], {"index": 0, "has_next": True})
        self.send(4, "run_phase")
        self.assertEqual(self.response(4)["data"], {"index": 1, "has_next": False})
        self.send(5, "run_phase")
        self.assertFalse(self.response(5)["ok"])

    def test_statistics_between_phases(self):
        self.send(1, "init", self.files)
        self.send(2, "statistics")
        data = self.response(2)["data"]
        self.assertEqual(data["comm"]["routers"]["r1"]["messages_sent"], 4)
        self.assertEqual(data["frequencies"], {"s1": 59.5})
        self.api.flow.current_exp_phase_index = 2
        self.send(3, "statistics")
        self.assertIn("pending", self.response(3)["error"]["message"])

    def test_statistics_command_closes_every_step_it_starts(self):
        self.send(1, "init", self.files)
        self.send(2, "run_phase")
        self.send(3, "statistics")
        self.assertTrue(self.response(3)["ok"])
        open_steps = {}
        for event in self.events():
            if event["event"] == "step":
                key = (event["step"], event["phase"])
                open_steps[key] = open_steps.get(key, 0) + (1 if event["state"] == "started" else -1)
        self.assertEqual({key: count for key, count in open_steps.items() if count}, {})
        statistics_steps = [(e["state"], e["phase"]) for e in self.events() if e["event"] == "step" and e["step"] == "statistics"]
        self.assertEqual(statistics_steps[-2:], [("started", None), ("done", None)])

    def test_error_context_attributes_are_forwarded(self):
        from protocol import describe_exception

        class FakeTimeout(AssertionError):
            reason = "UPDATE_CSV"
            timeout = 30
        payload = describe_exception(FakeTimeout("timed out waiting"), {})
        self.assertEqual((payload["reason"], payload["timeout"]), ("UPDATE_CSV", "30"))

    def test_flow_level_fl_rounds_fallback(self):
        from results import live_fl_rounds

        class Flow():
            def get_fl_rounds_df(self):
                return FakeFrame([{"collaboration": "fl1", "round": 7}])
        self.assertEqual(live_fl_rounds(FakePhase("p", "prediction"), Flow()), [{"collaboration": "fl1", "round": 7}])
        self.assertEqual(live_fl_rounds(FakePhase("p", "training"), Flow())[0]["round"], 1)  # phase wins
        self.assertEqual(live_fl_rounds(None, None), [])

    def test_rounds_are_kept_only_in_their_phase(self):
        from results import PhaseResultsCollector, rounds_of_phase
        table = [{"collaboration": "fl1", "round": 0, "phase": "train"},
                 {"collaboration": "fl1", "round": 1, "phase": "train"},
                 {"collaboration": "fl1", "round": 2}]
        self.assertEqual([r["round"] for r in rounds_of_phase(table, "train")], [0, 1, 2])
        self.assertEqual([r["round"] for r in rounds_of_phase(table, "predict")], [2])

        class Stats(FakeStats):
            def get_fl_rounds_df(self):
                return table[:2]  # experiment-wide table, as the ApiServer returns it
        predict = PhaseResultsCollector(Stats(FakePhase("predict", "prediction")), 1, "predict", "prediction", 1.0).collect()
        self.assertEqual(predict["fl_rounds"], [])
        train = PhaseResultsCollector(Stats(FakePhase("train", "training")), 0, "train", "training", 1.0).collect()
        self.assertEqual([r["round"] for r in train["fl_rounds"]], [0, 1])

    def test_gossip_mixes_are_collected_and_written(self):
        from results import PhaseResultsCollector, write_results
        mixes = [{"collaboration": "g", "peer": "p1", "kind": "mix", "mix": 1, "consensus_distance": 0.5},
                 {"collaboration": "g", "peer": "p1", "kind": "final", "agreed": True, "consensus_distance": None}]

        class Stats(FakeStats):
            def get_gossip_mixes_df(self):
                return FakeFrame(mixes)
        train = PhaseResultsCollector(Stats(FakePhase("train", "training")), 0, "train", "training", 1.0).collect()
        self.assertEqual(train["gossip_mixes"], mixes)
        plain = PhaseResultsCollector(FakeStats(FakePhase("train", "training")), 0, "train", "training", 1.0).collect()
        self.assertEqual(plain["gossip_mixes"], [])   # older ApiServer: no gossip records
        with tempfile.TemporaryDirectory() as results_dir:
            written = write_results(results_dir, {"phases": [train]})
            self.assertIn(os.path.join(results_dir, "phase1_train_gossip_mixes.csv"), written)

    def test_participation_is_attached_to_rounds(self):
        from results import attach_participation
        rounds = [{"collaboration": "fl1", "round": 1}, {"collaboration": "fl1", "round": 2}]
        attach_participation(rounds, [
            {"collaboration": "fl1", "round": 1, "worker": "w1", "participated": True, "straggler": False},
            {"collaboration": "fl1", "round": 1, "worker": "w2", "participated": False, "straggler": True},
            {"collaboration": "fl1", "round": 3, "worker": "w1", "participated": True, "straggler": False},
        ])
        self.assertEqual(rounds[0], {"collaboration": "fl1", "round": 1, "participants": ["w1"], "stragglers": ["w2"]})
        self.assertEqual(rounds[1], {"collaboration": "fl1", "round": 2})

    def test_commands_before_init_fail_with_hint(self):
        self.send(1, "run_phase")
        resp = self.response(1)
        self.assertFalse(resp["ok"])
        self.assertIn("init", resp["error"]["hint"])
        self.assertTrue(any(e["event"] == "error" for e in self.events()))

    def test_missing_file_is_reported(self):
        self.send(1, "init", dict(self.files, dc=os.path.join(self.tmp.name, "nope.json")))
        self.assertIn("not found", self.response(1)["error"]["message"])

    def test_cancel_breaks_waits(self):
        self.send(1, "init", self.files)
        self.send(2, "cancel")
        self.assertEqual(self.api.apiserver_event_sync.tracking_dict[FakeEventSync.MAIN_SERVER_ERROR], FakeEventSync.DONE)
        self.send(3, "run_phase")
        self.assertIn("cancelled", self.response(3)["error"]["message"])

    def test_protocol_error_does_not_stop_the_bridge(self):
        self.assertTrue(self.server.handle_line("garbage"))
        self.assertEqual(self.events()[-1]["kind"], "ProtocolError")
        self.assertFalse(self.send(9, "shutdown"))


class FlRoundWatcherTest(unittest.TestCase):
    def test_final_poll_of_stop_does_not_repeat_rounds_of_the_watcher_thread(self):
        """stop() flushes while the watcher thread may be inside poll(): every round is emitted once."""
        import threading
        import session
        both_emitting = threading.Barrier(2, timeout=1.0)   # the watcher thread waits inside poll() for stop()
        watcher_emitting = threading.Event()

        class Emitter():
            def __init__(self):
                self.events = []

            def emit(self, event, **fields):
                if event == "fl_round":
                    if threading.current_thread().name == "nerlworld-fl-watcher":
                        watcher_emitting.set()
                    try:
                        both_emitting.wait()
                    except threading.BrokenBarrierError:
                        pass
                self.events.append((event, fields))

        emitter = Emitter()
        original = (session.live_fl_rounds, session.FL_POLL_INTERVAL_S)
        session.live_fl_rounds = lambda phase, flow, **options: [{"collaboration": "fl1", "round": 1}]
        session.FL_POLL_INTERVAL_S = 0.01
        try:
            watcher = session.FlRoundWatcher(emitter, phase=None, phase_index=0)
            watcher.start()
            self.assertTrue(watcher_emitting.wait(2))
            watcher.stop()
            watcher.thread.join(3)
        finally:
            session.live_fl_rounds, session.FL_POLL_INTERVAL_S = original
        self.assertEqual([fields["round"]["round"] for event, fields in emitter.events if event == "fl_round"], [1])


class ReceiverPreflightTest(unittest.TestCase):
    def test_port_in_time_wait_of_a_previous_receiver_is_bindable(self):
        """The real receiver binds with SO_REUSEADDR: TIME_WAIT sockets of a previous run do not block it."""
        import socket
        from session import ExperimentSession
        server = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        server.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        server.bind(("127.0.0.1", 0))
        port = server.getsockname()[1]
        server.listen(1)
        client = socket.create_connection(("127.0.0.1", port))
        conn, _ = server.accept()
        conn.close()            # the server side closes first: TIME_WAIT on (127.0.0.1, port)
        client.recv(1)
        client.close()
        server.close()          # the previous receiver stopped
        ExperimentSession._check_receiver_bindable("127.0.0.1", str(port))

    def test_port_with_a_listener_is_reported(self):
        import socket
        from session import ExperimentSession, SessionError
        import session as session_module
        listener = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        listener.bind(("127.0.0.1", 0))
        listener.listen(1)
        saved = session_module.RECEIVER_PORT_WAIT_S
        session_module.RECEIVER_PORT_WAIT_S = 0.5
        try:
            with self.assertRaises(SessionError):
                ExperimentSession._check_receiver_bindable("127.0.0.1", str(listener.getsockname()[1]))
        finally:
            session_module.RECEIVER_PORT_WAIT_S = saved
            listener.close()

    def test_port_released_shortly_after_is_waited_for(self):
        # a sweep's next variant starts while the previous receiver is still closing
        import socket
        import threading
        from session import ExperimentSession
        listener = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        listener.bind(("127.0.0.1", 0))
        listener.listen(1)
        port = listener.getsockname()[1]
        threading.Timer(0.8, listener.close).start()
        ExperimentSession._check_receiver_bindable("127.0.0.1", str(port))   # no error: waited for the release


if __name__ == "__main__":
    unittest.main()
