################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Gossip mix records posted by gossip peers to the apiServer route /gossipMix
(nerlFedPeer, src_erl/NerlnetApp/src/Bridge/Federated). One record per mix:

    {"collaboration": "gossipRing", "peer": "p1", "kind": "mix", "step": 40, "mix": 2,
     "t_us": 0, "neighbours": ["p2", "p4"], "mixed": ["p2"], "silent": ["p4"], "num_mixed": 1,
     "consensus_distance": 0.12, "final_consensus": "none"}

kind
    mix         asynchronous mix during training (step, mix = index of the mix)
    consensus   synchronous round of the final consensus (round, rounds)
    final       end of the final consensus of a peer (rounds, agreed, leader, timeouts, late,
                late_batches): agreed - the peer ended on the leader's model; late - its data
                ended after its neighbours finished the consensus without it, so it only adopted
                that model and the training of late_batches batches after it arrived is discarded

consensus_distance is ||x_i - mean_j x_j||, the L2 distance between the peer's model
before the mix and the average of the neighbour models it mixed (None: no neighbour
model arrived).
"""

import json
import math
import threading
from collections import OrderedDict

GOSSIP_KINDS = ('mix', 'consensus', 'final')

# Columns of the gossip DataFrame (Stats.get_gossip_mixes_df)
GOSSIP_MIXES_DF_COLUMNS = ['collaboration', 'peer', 'phase', 'kind', 'step', 'mix', 'round', 'rounds', 't_us',
                           'num_neighbours', 'num_mixed', 'mixed', 'silent', 'consensus_distance',
                           'agreed', 'leader', 'timeouts', 'late', 'late_batches', 'final_consensus']
GOSSIP_CONSENSUS_DF_COLUMNS = ['collaboration', 'phase', 'kind', 'index', 'peers', 'mean_consensus_distance',
                               'max_consensus_distance', 'mean_num_mixed']

GOSSIP_RECORD_STATUS_STORED = 'stored'
GOSSIP_RECORD_STATUS_IGNORED = 'ignored'


def _to_int(value):
    if value is None or isinstance(value, bool):
        return None
    if isinstance(value, int):
        return value
    try:
        return int(float(value))
    except (TypeError, ValueError, OverflowError):
        return None


def _to_float(value):
    if value is None or isinstance(value, bool):
        return None
    try:
        value = float(value)
    except (TypeError, ValueError):
        return None
    return value if math.isfinite(value) else None


def _to_str(value):
    if value is None:
        return None
    if isinstance(value, bytes):
        value = value.decode('utf-8', errors='replace')
    value = str(value)
    return value if value != '' else None


def _to_bool(value):
    if value is None:
        return None
    if isinstance(value, str):
        return value.strip().lower() in ('true', '1', 'yes')
    return bool(value)


def _to_names(value) -> list:
    if value is None:
        return []
    if isinstance(value, (str, bytes)):
        return [name.strip() for name in (_to_str(value) or '').split(',') if name.strip()]
    if isinstance(value, (list, tuple)):
        return [str(_to_str(name)) for name in value if _to_str(name) is not None]
    return []


class GossipMixRecord():
    """One mix of a gossip peer (all fields but collaboration / peer / kind may be None)."""
    def __init__(self, collaboration: str, peer: str, kind: str = 'mix', step = None, mix = None, round_index = None,
                 rounds = None, t_us = None, neighbours = None, mixed = None, silent = None, consensus_distance = None,
                 agreed = None, leader = None, timeouts = None, final_consensus = None, phase = None,
                 late = None, late_batches = None):
        self.collaboration = collaboration
        self.peer = peer
        self.kind = kind
        self.step = step
        self.mix = mix
        self.round = round_index
        self.rounds = rounds
        self.t_us = t_us
        self.neighbours = neighbours if neighbours is not None else []
        self.mixed = mixed if mixed is not None else []
        self.silent = silent if silent is not None else []
        self.consensus_distance = consensus_distance
        self.agreed = agreed
        self.leader = leader
        self.timeouts = timeouts
        self.final_consensus = final_consensus
        self.phase = phase
        self.late = late
        self.late_batches = late_batches

    @staticmethod
    def from_dict(record_dict: dict):
        """Builds a record from a decoded json object; raises ValueError without collaboration / peer or with an unknown kind."""
        if not isinstance(record_dict, dict):
            raise ValueError("gossip mix record must be a json object")
        collaboration = _to_str(record_dict.get('collaboration'))
        peer = _to_str(record_dict.get('peer'))
        if collaboration is None or peer is None:
            raise ValueError("gossip mix record must contain 'collaboration' and 'peer'")
        kind = (_to_str(record_dict.get('kind')) or 'mix').lower()
        if kind not in GOSSIP_KINDS:
            raise ValueError(f"gossip mix record kind must be one of {list(GOSSIP_KINDS)}, got {kind!r}")
        return GossipMixRecord(collaboration, peer, kind,
                               step = _to_int(record_dict.get('step')),
                               mix = _to_int(record_dict.get('mix')),
                               round_index = _to_int(record_dict.get('round')),
                               rounds = _to_int(record_dict.get('rounds')),
                               t_us = _to_int(record_dict.get('t_us')),
                               neighbours = _to_names(record_dict.get('neighbours')),
                               mixed = _to_names(record_dict.get('mixed')),
                               silent = _to_names(record_dict.get('silent')),
                               consensus_distance = _to_float(record_dict.get('consensus_distance')),
                               agreed = _to_bool(record_dict.get('agreed')),
                               leader = _to_str(record_dict.get('leader')),
                               timeouts = _to_int(record_dict.get('timeouts')),
                               final_consensus = _to_str(record_dict.get('final_consensus')),
                               phase = _to_str(record_dict.get('phase')),
                               late = _to_bool(record_dict.get('late')),
                               late_batches = _to_int(record_dict.get('late_batches')))

    def get_key(self):
        index = self.mix if self.kind == 'mix' else self.round
        return (self.collaboration, self.peer, self.kind, index if index is not None else self.t_us)

    def to_row(self) -> OrderedDict:
        return OrderedDict([('collaboration', self.collaboration), ('peer', self.peer), ('phase', self.phase),
                            ('kind', self.kind), ('step', self.step), ('mix', self.mix), ('round', self.round),
                            ('rounds', self.rounds), ('t_us', self.t_us), ('num_neighbours', len(self.neighbours)),
                            ('num_mixed', len(self.mixed)), ('mixed', list(self.mixed)), ('silent', list(self.silent)),
                            ('consensus_distance', self.consensus_distance), ('agreed', self.agreed),
                            ('leader', self.leader), ('timeouts', self.timeouts), ('late', self.late),
                            ('late_batches', self.late_batches), ('final_consensus', self.final_consensus)])

    def to_dict(self) -> dict:
        return {'collaboration': self.collaboration, 'peer': self.peer, 'kind': self.kind, 'step': self.step,
                'mix': self.mix, 'round': self.round, 'rounds': self.rounds, 't_us': self.t_us,
                'neighbours': list(self.neighbours), 'mixed': list(self.mixed), 'silent': list(self.silent),
                'num_mixed': len(self.mixed), 'consensus_distance': self.consensus_distance, 'agreed': self.agreed,
                'leader': self.leader, 'timeouts': self.timeouts, 'late': self.late, 'late_batches': self.late_batches,
                'final_consensus': self.final_consensus,
                'phase': self.phase}


def parse_gossip_mix_payload(payload) -> list:
    """
    Decodes the body of a /gossipMix request into a list of GossipMixRecord
    (a json object or a list of objects). Raises ValueError for invalid json / records.
    """
    if isinstance(payload, (bytes, bytearray)):
        payload = payload.decode('utf-8', errors='replace')
    if isinstance(payload, str):
        if not payload.strip():
            raise ValueError("empty gossip mix payload")
        try:
            payload = json.loads(payload)
        except json.JSONDecodeError as error:
            raise ValueError(f"gossip mix payload is not valid json: {error}")
    if isinstance(payload, dict):
        return [GossipMixRecord.from_dict(payload)]
    if isinstance(payload, list):
        return [GossipMixRecord.from_dict(record_dict) for record_dict in payload]
    raise ValueError("gossip mix payload must be a json object or a list of objects")


class NerlGossipDB():
    """Thread safe in-memory store of gossip mix records (one per collaboration, peer, kind and mix / round)."""
    def __init__(self, phase_name: str = None):
        self.phase_name = phase_name
        self.records = OrderedDict()
        self.lock = threading.Lock()

    def __len__(self):
        return len(self.records)

    def add_mix(self, record, default_phase: str = None) -> GossipMixRecord:
        if not isinstance(record, GossipMixRecord):
            record = GossipMixRecord.from_dict(record)
        if record.phase is None:
            record.phase = default_phase if default_phase is not None else self.phase_name
        with self.lock:
            self.records[record.get_key()] = record
        return record

    def clear(self):
        with self.lock:
            self.records.clear()

    def get_records(self, collaboration: str = None, kind: str = None) -> list:
        """Records sorted by (collaboration, peer, kind, index)."""
        with self.lock:
            records = list(self.records.values())
        if collaboration is not None:
            records = [r for r in records if r.collaboration == collaboration]
        if kind is not None:
            records = [r for r in records if r.kind == kind]
        order = {k: i for i, k in enumerate(GOSSIP_KINDS)}
        return sorted(records, key=lambda r: (r.collaboration, r.peer, order[r.kind],
                                              (r.mix if r.kind == 'mix' else r.round) or 0, r.t_us or 0))

    @staticmethod
    def merge(gossip_dbs: list):
        merged = NerlGossipDB()
        for gossip_db in gossip_dbs:
            for record in gossip_db.get_records():
                merged.records[(record.phase,) + record.get_key()] = record
        return merged

    def get_mixes_rows(self, collaboration: str = None, kind: str = None) -> list:
        return [record.to_row() for record in self.get_records(collaboration, kind)]

    def get_consensus_rows(self, collaboration: str = None) -> list:
        """
        Consensus distance over time per collaboration: asynchronous mixes grouped by the
        mix index, final consensus rounds by the round (mean / max over the peers that reported).
        """
        groups = OrderedDict()
        for record in self.get_records(collaboration):
            if record.kind == 'final':
                continue
            index = record.mix if record.kind == 'mix' else record.round
            groups.setdefault((record.collaboration, record.phase, record.kind, index), []).append(record)
        rows = []
        for (collab, phase, kind, index), records in sorted(groups.items(), key=lambda item: (
                item[0][0], str(item[0][1]), GOSSIP_KINDS.index(item[0][2]), item[0][3] or 0)):
            distances = [r.consensus_distance for r in records if r.consensus_distance is not None]
            rows.append(OrderedDict([('collaboration', collab), ('phase', phase), ('kind', kind), ('index', index),
                                     ('peers', len(records)),
                                     ('mean_consensus_distance', sum(distances) / len(distances) if distances else None),
                                     ('max_consensus_distance', max(distances) if distances else None),
                                     ('mean_num_mixed', sum(len(r.mixed) for r in records) / len(records))]))
        return rows

    @staticmethod
    def _rows_to_df(rows: list, columns: list):
        import pandas as pd # lazy import - keeps this module usable without pandas
        return pd.DataFrame(rows, columns=columns)

    def get_mixes_df(self, collaboration: str = None, kind: str = None):
        return self._rows_to_df(self.get_mixes_rows(collaboration, kind), GOSSIP_MIXES_DF_COLUMNS)

    def get_consensus_df(self, collaboration: str = None):
        return self._rows_to_df(self.get_consensus_rows(collaboration), GOSSIP_CONSENSUS_DF_COLUMNS)


def handle_gossip_mix_post(payload, experiment_flow = None, fallback_db: NerlGossipDB = None):
    """
    Logic of the receiver /gossipMix route (kept out of Flask to be unit-testable):
    records go to the phase they name, else the running phase of the focused
    experiment, else fallback_db. Returns (status, records, error_message).
    """
    try:
        records = parse_gossip_mix_payload(payload)
    except ValueError as error:
        return GOSSIP_RECORD_STATUS_IGNORED, [], str(error)
    for record in records:
        target_phase = None
        if experiment_flow is not None:
            if record.phase is not None and hasattr(experiment_flow, 'get_experiment_phase_by_name'):
                target_phase = experiment_flow.get_experiment_phase_by_name(record.phase)
            if target_phase is None:
                try:
                    target_phase = experiment_flow.get_current_experiment_phase()
                except (AssertionError, IndexError, AttributeError):
                    target_phase = None
        if target_phase is not None and hasattr(target_phase, 'get_nerl_gossip_db'):
            target_phase.get_nerl_gossip_db().add_mix(record, default_phase=target_phase.get_name())
        elif fallback_db is not None:
            fallback_db.add_mix(record)
    return GOSSIP_RECORD_STATUS_STORED, records, None
