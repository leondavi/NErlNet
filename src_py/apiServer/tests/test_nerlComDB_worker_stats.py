################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
WorkerComDB must parse worker statistics of old runtimes (without the
federated learning counters) and of new runtimes (with them).
"""

import pytest

try:
    from NerlComDB import WorkerComDB, WORKER_OPTIONAL_STATS
except ImportError as error:  # NerlComDB needs the nerlPlanner python requirements
    pytest.skip(f"NerlComDB is not importable: {error}", allow_module_level=True)

LEGACY_WORKER_STATS = {"bytes_received": 10, "bytes_sent": 20, "bad_messages": 0, "batches_received_train": 5,
                       "batches_received_predict": 0, "batches_dropped_train": 1, "batches_dropped_predict": 0,
                       "batches_sent_train": 0, "empty_batches": 0, "batches_sent_predict": 0,
                       "average_time_training": 3, "average_time_prediction": 0, "acc_time_training": 15,
                       "acc_time_prediction": 0, "nan_loss_count": 0}
FL_WORKER_STATS = {"fl_bytes_sent": 100, "fl_bytes_received": 200, "fl_messages_sent": 3, "fl_messages_received": 4, "batches_buffered": 2}


def test_legacy_worker_stats_default_new_keys_to_zero():
    worker_db = WorkerComDB()
    worker_db.update_stats(LEGACY_WORKER_STATS)
    stats_dict = worker_db.get_as_dict()
    for stat_name in WORKER_OPTIONAL_STATS:
        assert stats_dict[stat_name] == 0
    assert stats_dict["bytes_sent"] == 20


def test_new_worker_stats_are_kept_and_merged():
    worker_db_1, worker_db_2 = WorkerComDB(), WorkerComDB()
    worker_db_1.update_stats(dict(LEGACY_WORKER_STATS, **FL_WORKER_STATS))
    worker_db_2.update_stats(LEGACY_WORKER_STATS)
    assert worker_db_1.get_as_dict()["fl_bytes_received"] == 200
    merged = worker_db_1 + worker_db_2
    assert merged.get_as_dict()["fl_messages_received"] == 4
    assert merged.get_as_dict()["bytes_sent"] == 40
