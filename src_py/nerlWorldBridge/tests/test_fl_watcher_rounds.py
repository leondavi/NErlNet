################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Live federated round streaming of the bridge (FlRoundWatcher): every round is
emitted exactly once, also with several collaborations in one phase (their rounds
interleave in the sorted round table) and with rounds that arrive out of order.

    python3 -m unittest discover -s src_py/nerlWorldBridge/tests -v
"""

import os
import sys
import unittest

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

import session  # noqa: E402
from results import live_fl_rounds, round_key, rounds_of_phase, unsent_rounds  # noqa: E402


class Emitter():
    def __init__(self):
        self.rounds = []

    def emit(self, event, **fields):
        if event == "fl_round":
            self.rounds.append(fields["round"])


class FakePhase():
    """ExperimentPhase.get_fl_rounds(): the rounds received so far, sorted by (collaboration, round)."""
    def __init__(self, name="train"):
        self.name = name
        self.table = []

    def get_name(self):
        return self.name

    def get_fl_rounds(self):
        return sorted((dict(row) for row in self.table), key=lambda row: (row["collaboration"], row["round"]))


def emitted(emitter):
    return [(r["collaboration"], r["round"]) for r in emitter.rounds]


class FlRoundWatcherRoundsTest(unittest.TestCase):
    def test_two_collaborations_every_round_once(self):
        phase, emitter = FakePhase(), Emitter()
        watcher = session.FlRoundWatcher(emitter, phase, phase_index=0)
        phase.table += [{"collaboration": "fedA", "round": 1}, {"collaboration": "fedB", "round": 1}]
        watcher.poll()
        phase.table += [{"collaboration": "fedA", "round": 2}, {"collaboration": "fedB", "round": 2}]
        watcher.poll()
        watcher.poll()
        # by position (before) fedA round 2 was never emitted and fedB round 1 was emitted twice
        self.assertEqual(sorted(emitted(emitter)), [("fedA", 1), ("fedA", 2), ("fedB", 1), ("fedB", 2)])
        self.assertEqual(len(emitter.rounds), 4)

    def test_a_late_round_is_emitted_when_it_arrives(self):
        phase, emitter = FakePhase(), Emitter()
        watcher = session.FlRoundWatcher(emitter, phase, phase_index=0)
        phase.table += [{"collaboration": "fedA", "round": 1}, {"collaboration": "fedA", "round": 3}]
        watcher.poll()
        phase.table.append({"collaboration": "fedA", "round": 2})   # re-sent through the router, arrives late
        watcher.poll()
        self.assertEqual(emitted(emitter), [("fedA", 1), ("fedA", 3), ("fedA", 2)])

    def test_emitted_rounds_are_json_values(self):
        try:
            import numpy as np
        except ImportError:
            self.skipTest("numpy is not installed")
        phase, emitter = FakePhase(), Emitter()
        phase.table.append({"collaboration": "fedA", "round": np.int64(4), "global_loss": np.float64("nan"),
                            "client_loss": {"w1": np.float32(0.5)}, "phase": "train"})
        watcher = session.FlRoundWatcher(emitter, phase, phase_index=2)
        watcher.poll()
        watcher.poll()
        self.assertEqual(emitter.rounds, [{"collaboration": "fedA", "round": 4, "global_loss": None,
                                           "client_loss": {"w1": 0.5}, "phase": "train"}])
        self.assertIs(type(emitter.rounds[0]["round"]), int)

    def test_rounds_of_other_phases_are_not_emitted(self):
        phase, emitter = FakePhase("train2"), Emitter()
        phase.table += [{"collaboration": "fedA", "round": 1, "phase": "train1"},
                        {"collaboration": "fedA", "round": 2, "phase": "train2"},
                        {"collaboration": "fedA", "round": 3, "phase": float("nan")},   # DataFrame cell without a phase
                        {"collaboration": "fedA", "round": 4, "phase": None}]
        session.FlRoundWatcher(emitter, phase, phase_index=1).poll()
        self.assertEqual(emitted(emitter), [("fedA", 2), ("fedA", 3), ("fedA", 4)])


class RoundHelpersTest(unittest.TestCase):
    def test_round_key_keeps_aggregator_rounds_apart(self):
        root = {"collaboration": "fedA", "round": 1, "server": "ws"}
        aggregator = {"collaboration": "fedA", "round": 1, "server": "agg1", "role": "aggregator"}
        self.assertNotEqual(round_key(root), round_key(aggregator))
        sent = set()
        self.assertEqual(unsent_rounds([root, aggregator, dict(root)], sent), [root, aggregator])
        self.assertEqual(unsent_rounds([root, aggregator], sent), [])

    def test_live_fl_rounds_raw_and_jsonable(self):
        phase = FakePhase()
        phase.table.append({"collaboration": "fedA", "round": 1, "global_loss": float("inf")})
        self.assertEqual(live_fl_rounds(phase), [{"collaboration": "fedA", "round": 1, "global_loss": None}])
        raw = live_fl_rounds(phase, jsonable=False)
        self.assertEqual(raw[0]["global_loss"], float("inf"))
        self.assertEqual(rounds_of_phase(raw, "train"), raw)


if __name__ == "__main__":
    unittest.main()
