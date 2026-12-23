################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of nerl_model_db.py: batches are keyed by (source, batch_id) and the
override check / timestamp map follow the same key.
"""

import logging
import numpy as np

from nerl_model_db import WorkerModelDB, NerlModelDB


def add(worker_db, batch_id, source, ts, value=0.0):
    worker_db.create_batch(batch_id, source, np.full((1, 1, 1), value), 100, "tok", ts)


def test_same_batch_id_in_two_sources_is_not_an_override(caplog):
    worker_db = WorkerModelDB("w1")
    with caplog.at_level(logging.WARNING):
        add(worker_db, "0", "s1", "1000")
        add(worker_db, "0", "s2", "1001")
    assert "Override" not in caplog.text
    assert worker_db.get_total_batches() == 2
    assert worker_db.get_total_batches_per_source("s1") == 1
    assert worker_db.get_batch("s2", "0").get_source_name() == "s2"


def test_override_of_the_same_batch_replaces_it_and_warns_once(caplog):
    worker_db = WorkerModelDB("w1")
    with caplog.at_level(logging.WARNING):
        add(worker_db, "3", "s1", "1000", value=1.0)
        add(worker_db, "3", "s1", "2000", value=2.0)
        add(worker_db, "3", "s1", "3000", value=3.0)
    assert caplog.text.count("Override") == 1
    # used to fail: the timestamp map kept the old timestamps of overridden batches
    assert worker_db.get_total_batches() == 1
    assert worker_db.get_batch_timestamp("s1", "3") == "3000"
    assert worker_db.get_batches_ts_tensor_data_dict() == {"3000": worker_db.get_batch("s1", "3").get_tensor_data()}


def test_batches_sharing_a_timestamp_are_all_counted():
    worker_db = WorkerModelDB("w1")
    add(worker_db, "0", "s1", "1000")
    add(worker_db, "1", "s1", "1000")
    assert worker_db.get_total_batches() == 2
    assert set(worker_db.get_batches_batchid_tensor_data_dict().keys()) == {("s1", 0), ("s1", 1)}


def test_model_db_hierarchy():
    model_db = NerlModelDB("training")
    add(model_db.get_client("c1").get_worker("w1"), "0", "s1", "1")
    add(model_db.get_client("c1").get_worker("w2"), "0", "s1", "2")
    assert model_db.get_client_names() == ["c1"]
    assert sorted(w.get_worker_name() for w in model_db.get_workers_model_db_list()) == ["w1", "w2"]
