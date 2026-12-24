################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of nerlGossipDB.py: gossip mix record parsing, the in-memory store,
the /gossipMix handler logic, the DataFrames exposed through Stats and the
real ExperimentPhase / ExperimentFlow wiring.
"""

import json
import pytest

from nerlGossipDB import (NerlGossipDB, GossipMixRecord, parse_gossip_mix_payload, handle_gossip_mix_post,
                          GOSSIP_RECORD_STATUS_STORED, GOSSIP_RECORD_STATUS_IGNORED, GOSSIP_MIXES_DF_COLUMNS,
                          GOSSIP_CONSENSUS_DF_COLUMNS)

MIX = {"collaboration": "gossipRing", "peer": "p1", "kind": "mix", "step": 20, "mix": 1, "t_us": 10,
       "neighbours": ["p2", "p4"], "mixed": ["p2"], "silent": ["p4"], "num_mixed": 1,
       "consensus_distance": 0.5, "final_consensus": "average"}


def make_db():
    db = NerlGossipDB("training_phase_1")
    db.add_mix(MIX)
    db.add_mix(dict(MIX, peer="p2", mixed=["p1", "p3"], silent=[], consensus_distance=1.5))
    db.add_mix(dict(MIX, mix=2, step=40, consensus_distance=0.25))
    db.add_mix(dict(MIX, mix=2, step=40, consensus_distance=0.2))   # retransmission replaces the record
    db.add_mix({"collaboration": "gossipRing", "peer": "p1", "kind": "consensus", "round": 1, "rounds": 2,
                "mixed": ["p2", "p4"], "consensus_distance": 0.1})
    db.add_mix({"collaboration": "gossipRing", "peer": "p1", "kind": "final", "rounds": 2, "agreed": True,
                "leader": "p1", "timeouts": 0, "consensus_distance": 0.01, "late": True, "late_batches": 3})
    return db


def test_parse_record():
    [record] = parse_gossip_mix_payload(json.dumps(MIX))
    assert (record.collaboration, record.peer, record.kind, record.mix, record.step) == ("gossipRing", "p1", "mix", 1, 20)
    assert record.mixed == ["p2"] and record.silent == ["p4"] and record.consensus_distance == 0.5
    row = record.to_row()
    assert list(row.keys()) == GOSSIP_MIXES_DF_COLUMNS
    assert row["num_neighbours"] == 2 and row["num_mixed"] == 1
    assert GossipMixRecord.from_dict(record.to_dict()).to_row() == row


def test_parse_tolerates_nulls_and_rejects_bad_records():
    [record] = parse_gossip_mix_payload(json.dumps(dict(MIX, consensus_distance=None, mixed=[], step="x")))
    assert record.consensus_distance is None and record.step is None and record.mixed == []
    assert parse_gossip_mix_payload([MIX, MIX])[1].peer == "p1"
    for bad in ('', 'garbage', json.dumps({"peer": "p1"}), json.dumps(dict(MIX, kind="unknown")), json.dumps(3)):
        with pytest.raises(ValueError):
            parse_gossip_mix_payload(bad)


def test_store_and_dataframes():
    db = make_db()
    assert len(db) == 5
    df = db.get_mixes_df()
    assert list(df.columns) == GOSSIP_MIXES_DF_COLUMNS
    assert df["kind"].tolist() == ["mix", "mix", "consensus", "final", "mix"]   # by peer, kind, index
    final = db.get_mixes_df(kind="final")
    assert final["agreed"].tolist() == [True] and final["late"].tolist() == [True] and final["late_batches"].tolist() == [3]
    consensus = db.get_consensus_df("gossipRing")
    assert list(consensus.columns) == GOSSIP_CONSENSUS_DF_COLUMNS
    first = consensus.iloc[0]
    assert (first["kind"], first["index"], first["peers"]) == ("mix", 1, 2)
    assert first["mean_consensus_distance"] == pytest.approx(1.0) and first["max_consensus_distance"] == pytest.approx(1.5)
    assert consensus["kind"].tolist() == ["mix", "mix", "consensus"]
    assert NerlGossipDB().get_mixes_df().empty
    merged = NerlGossipDB.merge([db, make_db()])
    assert len(merged) == 5   # same phase: same keys


class FakePhase():
    def __init__(self, name):
        self.name = name
        self.db = NerlGossipDB(name)

    def get_name(self):
        return self.name

    def get_nerl_gossip_db(self):
        return self.db


class FakeExperimentFlow():
    def __init__(self, phase_names, current_index = 0):
        self.phases = [FakePhase(name) for name in phase_names]
        self.current_index = current_index

    def get_current_experiment_phase(self):
        return self.phases[self.current_index]

    def get_experiment_phase_by_name(self, phase_name):
        return next((phase for phase in self.phases if phase.get_name() == phase_name), None)


def test_handler_routes_records():
    experiment = FakeExperimentFlow(["training_phase_1", "training_phase_2"], current_index=1)
    status, records, error = handle_gossip_mix_post(json.dumps(dict(MIX, phase="training_phase_1")).encode(), experiment)
    assert status == GOSSIP_RECORD_STATUS_STORED and error is None and len(records) == 1
    assert len(experiment.phases[0].get_nerl_gossip_db()) == 1
    status, _, _ = handle_gossip_mix_post(json.dumps(MIX), experiment)
    assert len(experiment.phases[1].get_nerl_gossip_db()) == 1
    orphan = NerlGossipDB()
    handle_gossip_mix_post(json.dumps(MIX), None, orphan)
    assert len(orphan) == 1
    status, records, error = handle_gossip_mix_post(b"garbage", experiment, orphan)
    assert status == GOSSIP_RECORD_STATUS_IGNORED and records == [] and error


def test_experiment_phase_and_flow_expose_the_mixes():
    pytest.importorskip("pandas")
    try:
        from experiment_phase import ExperimentPhase
    except ImportError as error:
        pytest.skip(f"experiment_phase is not importable: {error}")
    phase = ExperimentPhase.__new__(ExperimentPhase)   # only the gossip store is needed here
    phase.name = "training_phase_1"
    phase.nerl_gossip_db = NerlGossipDB(phase.name)
    phase.get_nerl_gossip_db().add_mix(MIX)
    assert phase.get_gossip_mixes()[0]["peer"] == "p1"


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
        assert client.post("/gossipMix", data=json.dumps(MIX), content_type="application/json").status_code == 200
        assert client.post("/gossipMix", data="garbage").status_code == 200
    finally:
        globe.experiment_focused_on = previous_experiment
    assert len(experiment.phases[0].get_nerl_gossip_db()) == 1
