################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of nerlFLDB.py: record parsing, the in-memory store, the /flRound
handler logic and the DataFrames exposed through Stats.
"""

import json
import pytest

from nerlFLDB import (NerlFLDB, FLRoundRecord, parse_fl_round_payload, handle_fl_round_post,
                      FL_RECORD_STATUS_STORED, FL_RECORD_STATUS_IGNORED, FL_ROUNDS_DF_COLUMNS)

FULL_RECORD = {"collaboration": "fedA", "round": 3, "t_start_us": 1000, "t_end_us": 251000,
               "participants": ["w1", "w2"], "stragglers": ["w3"], "samples": 1200,
               "bytes_up": 100, "bytes_down": 300, "update_norms": {"w1": 0.1, "w2": 0.3},
               "strategy": "fedavg", "version": 4, "skipped": False, "server": "ws", "phase": "training_phase_1"}


def make_db():
    """fedA rounds 1..3 (round 2 posted twice) and fedB round 1 with a minimal record"""
    fl_db = NerlFLDB("training_phase_1")
    fl_db.add_round(dict(FULL_RECORD, round=2, bytes_up=1, bytes_down=1))
    fl_db.add_round(dict(FULL_RECORD, round=1))
    fl_db.add_round(dict(FULL_RECORD, round=2))  # retransmission replaces the first round 2
    fl_db.add_round(FULL_RECORD)
    fl_db.add_round({"collaboration": "fedB", "round": 1})
    return fl_db


# ---------------------------------------------------------------------------
# Parsing
# ---------------------------------------------------------------------------
def test_parse_full_record():
    records = parse_fl_round_payload(json.dumps(FULL_RECORD).encode())
    assert len(records) == 1
    row = records[0].to_row()
    assert list(row.keys()) == FL_ROUNDS_DF_COLUMNS
    assert row["duration_ms"] == 250.0
    assert row["num_participants"] == 2 and row["num_stragglers"] == 1
    assert row["participation_rate"] == pytest.approx(2 / 3)
    assert row["bytes_total"] == 400
    assert row["mean_update_norm"] == pytest.approx(0.2)
    assert row["max_update_norm"] == pytest.approx(0.3)
    assert row["phase"] == "training_phase_1"


def test_parse_minimal_record_is_tolerant():
    row = parse_fl_round_payload('{"collaboration": "c", "round": "5"}')[0].to_row()
    assert row["round"] == 5
    for column in ["duration_ms", "participation_rate", "bytes_total", "mean_update_norm", "max_update_norm", "phase", "version"]:
        assert row[column] is None
    assert row["num_participants"] == 0 and row["skipped"] is False


def test_parse_tolerates_odd_types():
    record = FLRoundRecord.from_dict({"collaboration": "c", "round": 1, "participants": "w1, w2", "stragglers": None,
                                      "update_norms": [0.5, "bad", None], "skipped": "true", "bytes_up": "12"})
    assert record.participants == ["w1", "w2"]
    assert record.stragglers == []
    assert list(record.update_norms.values()) == [0.5]
    assert record.skipped is True
    assert record.bytes_up == 12


@pytest.mark.parametrize("payload", [b"", b"not json", b'{"round": 1}', b'{"collaboration": "c"}', b"[1, 2]", b"7"])
def test_parse_rejects_invalid_payloads(payload):
    with pytest.raises(ValueError):
        parse_fl_round_payload(payload)


def test_parse_accepts_batch_list():
    records = parse_fl_round_payload(json.dumps([FULL_RECORD, dict(FULL_RECORD, round=4)]))
    assert [record.round for record in records] == [3, 4]


# ---------------------------------------------------------------------------
# Store
# ---------------------------------------------------------------------------
def test_store_keeps_one_record_per_round_sorted():
    fl_db = make_db()
    assert len(fl_db) == 4
    assert fl_db.get_collaborations() == ["fedA", "fedB"]
    rows = fl_db.get_rounds_rows()
    assert [(row["collaboration"], row["round"]) for row in rows] == [("fedA", 1), ("fedA", 2), ("fedA", 3), ("fedB", 1)]
    assert rows[1]["bytes_up"] == 100  # the retransmitted round 2 replaced the old one
    assert rows[3]["phase"] == "training_phase_1"  # default phase of the DB


def test_communication_rows_are_cumulative_per_collaboration():
    rows = make_db().get_communication_rows()
    fed_a = [row for row in rows if row["collaboration"] == "fedA"]
    assert [row["cumulative_bytes_up"] for row in fed_a] == [100, 200, 300]
    assert [row["cumulative_bytes_total"] for row in fed_a] == [400, 800, 1200]
    fed_b = [row for row in rows if row["collaboration"] == "fedB"]
    assert fed_b[0]["bytes_total"] is None and fed_b[0]["cumulative_bytes_total"] == 0


def test_participation_rows():
    rows = make_db().get_participation_rows("fedA")
    assert len(rows) == 9  # 3 rounds x (2 participants + 1 straggler)
    round_3 = {row["worker"]: row for row in rows if row["round"] == 3}
    assert round_3["w1"]["participated"] is True and round_3["w1"]["update_norm"] == pytest.approx(0.1)
    assert round_3["w3"]["participated"] is False and round_3["w3"]["straggler"] is True


def test_merge_keeps_rounds_of_different_phases():
    db_1, db_2 = NerlFLDB("p1"), NerlFLDB("p2")
    db_1.add_round({"collaboration": "c", "round": 1})
    db_2.add_round({"collaboration": "c", "round": 1})
    merged = NerlFLDB.merge([db_1, db_2])
    assert len(merged) == 2
    assert sorted(row["phase"] for row in merged.get_rounds_rows()) == ["p1", "p2"]


# ---------------------------------------------------------------------------
# /flRound handler logic
# ---------------------------------------------------------------------------
class FakePhase():
    def __init__(self, name):
        self.name = name
        self.fl_db = NerlFLDB(name)

    def get_name(self):
        return self.name

    def get_nerl_fl_db(self):
        return self.fl_db


class FakeExperimentFlow():
    def __init__(self, phase_names, current_index = 0):
        self.phases = [FakePhase(name) for name in phase_names]
        self.current_index = current_index

    def get_current_experiment_phase(self):
        return self.phases[self.current_index]

    def get_experiment_phase_by_name(self, phase_name):
        return next((phase for phase in self.phases if phase.get_name() == phase_name), None)


def test_handler_attaches_record_to_named_phase():
    experiment = FakeExperimentFlow(["training_phase_1", "training_phase_2"], current_index=1)
    status, records, error = handle_fl_round_post(json.dumps(FULL_RECORD).encode(), experiment, NerlFLDB())
    assert status == FL_RECORD_STATUS_STORED and error is None and len(records) == 1
    assert len(experiment.phases[0].get_nerl_fl_db()) == 1
    assert len(experiment.phases[1].get_nerl_fl_db()) == 0


def test_handler_without_phase_uses_current_phase():
    experiment = FakeExperimentFlow(["a", "b"], current_index=1)
    payload = json.dumps({"collaboration": "fedA", "round": 1}).encode()
    handle_fl_round_post(payload, experiment, NerlFLDB())
    stored = experiment.phases[1].get_nerl_fl_db().get_records()
    assert len(stored) == 1 and stored[0].phase == "b"


def test_handler_unknown_phase_falls_back_to_current_phase():
    experiment = FakeExperimentFlow(["a"])
    handle_fl_round_post(json.dumps(dict(FULL_RECORD, phase="zzz")), experiment, NerlFLDB())
    assert len(experiment.phases[0].get_nerl_fl_db()) == 1


def test_handler_without_experiment_uses_fallback_db():
    fallback = NerlFLDB()
    status, _, _ = handle_fl_round_post(json.dumps(FULL_RECORD), None, fallback)
    assert status == FL_RECORD_STATUS_STORED and len(fallback) == 1


def test_handler_ignores_invalid_payload():
    fallback = NerlFLDB()
    status, records, error = handle_fl_round_post(b"{oops", None, fallback)
    assert status == FL_RECORD_STATUS_IGNORED and records == [] and error
    assert len(fallback) == 0


# ---------------------------------------------------------------------------
# DataFrames (pandas)
# ---------------------------------------------------------------------------
def test_rounds_df():
    pd = pytest.importorskip("pandas")
    df = make_db().get_rounds_df()
    assert list(df.columns) == FL_ROUNDS_DF_COLUMNS
    assert len(df) == 4
    assert df.loc[(df["collaboration"] == "fedA") & (df["round"] == 3), "duration_ms"].iloc[0] == 250.0
    assert pd.isna(df.loc[df["collaboration"] == "fedB", "participation_rate"].iloc[0])
    assert len(make_db().get_rounds_df("fedB")) == 1


def test_communication_and_participation_df():
    pytest.importorskip("pandas")
    fl_db = make_db()
    comm_df = fl_db.get_communication_cost_df("fedA")
    assert comm_df["cumulative_bytes_down"].tolist() == [300, 600, 900]
    participation_df = fl_db.get_participation_df()
    assert participation_df["participated"].sum() == 6
    assert (~participation_df["participated"]).sum() == 3
    assert NerlFLDB().get_rounds_df().empty


def test_receiver_route_returns_200():
    """The real Flask route (skipped when flask is not installed)"""
    pytest.importorskip("flask")
    pytest.importorskip("flask_restful")
    try:
        import receiver
        import globalVars as globe
    except ImportError as error:
        pytest.skip(f"receiver runtime is not importable: {error}")
    experiment = FakeExperimentFlow(["training_phase_1"])
    previous_experiment = globe.experiment_focused_on
    globe.experiment_focused_on = experiment
    try:
        client = receiver.receiver.test_client()
        response = client.post("/flRound", data=json.dumps(FULL_RECORD), content_type="application/json")
        assert response.status_code == 200
        response = client.post("/flRound", data="garbage")
        assert response.status_code == 200
    finally:
        globe.experiment_focused_on = previous_experiment
    assert len(experiment.phases[0].get_nerl_fl_db()) == 1


def test_loss_metrics_kept():
    """global_loss / mean_loss / client_loss / closed_by of the Erlang round record reach the rounds DataFrame rows"""
    record = dict(FULL_RECORD, mean_loss=0.41, global_loss=0.73, client_loss={"w1": 0.4, "w2": 0.42},
                  closed_by="deadline", pseudo_gradient_norm=0.05)
    row = parse_fl_round_payload(json.dumps(record))[0].to_row()
    assert row["mean_loss"] == pytest.approx(0.41)
    assert row["global_loss"] == pytest.approx(0.73)
    assert row["client_loss"] == {"w1": 0.4, "w2": 0.42}
    assert row["closed_by"] == "deadline"
    assert row["pseudo_gradient_norm"] == pytest.approx(0.05)
    # Erlang sends null when no client reported a loss
    row = parse_fl_round_payload(json.dumps(dict(FULL_RECORD, mean_loss=None, global_loss=None)))[0].to_row()
    assert row["global_loss"] is None and row["client_loss"] == {}


def test_global_accuracy_kept():
    """global_accuracy (classification rounds) reaches the rows and the raw record; absent -> None"""
    record = parse_fl_round_payload(json.dumps(dict(FULL_RECORD, global_loss=0.5, global_accuracy=0.875)))[0]
    assert record.to_row()["global_accuracy"] == pytest.approx(0.875)
    assert record.to_dict()["global_accuracy"] == pytest.approx(0.875)
    assert "global_accuracy" in FL_ROUNDS_DF_COLUMNS
    # regression rounds carry no accuracy (the key is absent), a non numeric value is dropped
    assert parse_fl_round_payload(json.dumps(FULL_RECORD))[0].to_row()["global_accuracy"] is None
    assert parse_fl_round_payload(json.dumps(dict(FULL_RECORD, global_accuracy="x")))[0].to_row()["global_accuracy"] is None


def test_buffered_aggregation_fields_kept():
    """round.mode buffered: every buffer aggregation is a round record with its staleness fields"""
    buffered = dict(FULL_RECORD, mode="buffered", buffer_size=2, buffered_updates=3, staleness_mean=0.5,
                    staleness_max=1, dropped_stale=1, closed_by="buffer_full")
    record = parse_fl_round_payload(json.dumps(buffered))[0]
    row = record.to_row()
    assert (row["mode"], row["buffer_size"], row["buffered_updates"], row["staleness_max"], row["dropped_stale"]) == \
        ("buffered", 2, 3, 1, 1)
    assert row["staleness_mean"] == pytest.approx(0.5)
    assert record.to_dict()["dropped_stale"] == 1
    assert {"mode", "buffer_size", "buffered_updates", "staleness_mean", "staleness_max", "dropped_stale"} <= set(FL_ROUNDS_DF_COLUMNS)
    # synchronous rounds carry none of them
    sync_row = parse_fl_round_payload(json.dumps(FULL_RECORD))[0].to_row()
    assert sync_row["mode"] is None and sync_row["staleness_mean"] is None


def test_hierarchical_aggregator_records_do_not_replace_the_root_rounds():
    """A hierarchical aggregator numbers its own rounds under the collaboration's name and
    reports after the root (it adopts the root's model): its record of round r must not
    replace the root server's record of round r"""
    db = NerlFLDB("training_phase_1")
    root = dict(FULL_RECORD, round=0, server="wg", role="server", participants=["aggA", "aggB"], samples=40)
    agg_a = dict(FULL_RECORD, round=0, server="aggA", role="aggregator", participants=["a1"], samples=10)
    agg_b = dict(FULL_RECORD, round=0, server="aggB", role="aggregator", participants=["b1"], samples=30)
    for record in (root, agg_a, agg_b):
        db.add_round(record)
    rows = db.get_rounds_rows()
    assert len(rows) == 1
    assert rows[0]["server"] == "wg" and rows[0]["samples"] == 40
    assert [r.server for r in db.get_records(aggregators=True)] == ["aggA", "aggB", "wg"]
    # a retransmitted aggregator record still replaces its own older copy
    db.add_round(dict(agg_a, samples=11))
    assert len(db.get_records(aggregators=True)) == 3
    merged = NerlFLDB.merge([db])
    assert len(merged.get_records(aggregators=True)) == 3 and len(merged.get_rounds_rows()) == 1
    # records without a role (older servers) are root records
    db.add_round(dict(FULL_RECORD, round=1, server="wg"))
    assert [row["round"] for row in db.get_rounds_rows()] == [0, 1]
