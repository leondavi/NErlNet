################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Loss time series: batches that share a timestamp are all kept and string
timestamps (as decoded from the result keys) are ordered numerically.
"""

import numpy as np
import pytest

from .test_stats_correctness import build_flow, piece, single_class_csv, results_dir  # noqa: F401 (fixtures)


def test_loss_ts_keeps_batches_with_the_same_timestamp(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "train", "phaseType": "training",
               "sourcePieces": [piece("s1", 0, 2, "w1"), piece("s2", 100, 2, "w1")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0", "s2": "0"}, {"s1": 1, "s2": 1})
    phase = flow.get_exp_phase_list()[0]
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker("w1")
    # two sources started together: their batches carry the same timestamps (strings, as in the result keys)
    worker_db.create_batch("0", "s1", np.array([4.0]), 1.0, 0, "1700000000100")
    worker_db.create_batch("0", "s2", np.array([3.0]), 1.0, 0, "1700000000100")
    worker_db.create_batch("1", "s1", np.array([2.0]), 1.0, 0, "1700000000200")
    worker_db.create_batch("1", "s2", np.array([1.0]), 1.0, 0, "1700000000200")
    df = results_dir.Stats(phase).get_loss_ts()
    assert df["w1"].tolist() == [4.0, 3.0, 2.0, 1.0]


def test_loss_ts_orders_string_timestamps_numerically(tmp_path, single_class_csv, results_dir):
    phases = [{"phaseName": "train", "phaseType": "training", "sourcePieces": [piece("s1", 0, 3, "w1")]}]
    flow = build_flow(tmp_path, single_class_csv, phases, {"s1": "0"}, {"s1": 1})
    phase = flow.get_exp_phase_list()[0]
    worker_db = phase.get_nerl_model_db().get_client("c1").get_worker("w1")
    for batch_id, (ts, loss) in enumerate([("999", 3.0), ("1000", 2.0), ("10000", 1.0)]):
        worker_db.create_batch(str(batch_id), "s1", np.array([loss]), 1.0, 0, ts)
    df = results_dir.Stats(phase).get_loss_ts()
    assert df["w1"].tolist() == [3.0, 2.0, 1.0]   # string order would give 2.0, 1.0, 3.0
