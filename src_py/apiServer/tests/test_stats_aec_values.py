################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
StatsAEC values from decoded results tensors: every result is an (X, Y, Z) array
(nerltensor_codec.decode) holding [loss, upper boundary, lower boundary,
per-sample errors...]; batches that share a timestamp are all kept.
"""

import numpy as np
import pytest

pytest.importorskip("pandas")


def import_or_skip(module_name):
    try:
        return __import__(module_name)
    except ImportError as error:
        pytest.skip(f"apiServer runtime requirements are missing: {error}")


def aec_tensor(loss, upper, lower, errors):
    values = [loss, upper, lower] + list(errors)
    return np.asarray(values, dtype=np.float32).reshape(len(values), 1, 1)  # decoded shape (X, 1, 1)


class FakeStats():
    def __init__(self, nerl_model_db):
        self.nerl_model_db = nerl_model_db


def make_aec(batches):
    """batches: [(worker, source, batch_id, timestamp, tensor)]"""
    stats_aec = import_or_skip("stats_aec")
    nerl_model_db = import_or_skip("nerl_model_db")
    model_db = nerl_model_db.NerlModelDB("training")
    for worker, source, batch_id, timestamp, tensor in batches:
        model_db.get_client("c1").get_worker(worker).create_batch(str(batch_id), source, tensor, 1, 0, timestamp)
    aec = stats_aec.StatsAEC.__new__(stats_aec.StatsAEC)
    aec.stats = FakeStats(model_db)
    aec.loss_values_pairs = {}
    return aec


def test_aec_loss_and_boundaries_of_decoded_tensors():
    aec = make_aec([("w1", "s1", 0, "10", aec_tensor(0.5, 2.0, 1.0, [0.1, 0.2])),
                    ("w1", "s1", 1, "20", aec_tensor(0.25, 3.0, 1.5, [0.3, 0.4])),
                    ("w1", "s2", 0, "20", aec_tensor(0.75, 4.0, 2.0, [0.5, 0.6]))])  # same timestamp as s1 batch 1
    loss = aec.get_aec_loss()
    assert sorted(loss["w1"].tolist()) == [0.25, 0.5, 0.75]  # no batch lost to a shared timestamp
    upper, lower = aec.get_aec_boundaries()
    assert sorted(upper["w1"].tolist()) == [2.0, 3.0, 4.0]
    assert sorted(lower["w1"].tolist()) == [1.0, 1.5, 2.0]
    per_source = aec.get_loss_batchid_per_worker_by_source()
    assert aec.batch_size == 2
    errors = {(source, batch_id): [float(np.asarray(tensor[i]).item()) for i in range(aec.batch_size)]
              for source, pairs in per_source["w1"].items() for batch_id, tensor in pairs}
    assert errors[("s2", 0)] == pytest.approx([0.5, 0.6])
