################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
In-memory store of federated learning (FL) round records.

The Erlang FL server (workerFederatedServer) posts one json record per
aggregation round to the apiServer receiver route /flRound:

    {"collaboration": "fedA", "round": 3, "t_start_us": 123, "t_end_us": 456,
     "participants": ["w1","w2"], "stragglers": ["w3"], "samples": 1200,
     "bytes_up": 123456, "bytes_down": 234567, "update_norms": {"w1": 0.12, "w2": 0.3},
     "strategy": "fedavg", "version": 4, "skipped": false, "server": "ws",
     "role": "server", "phase": "training_phase_1"}

Only "collaboration" and "round" are mandatory, every other field may be
missing.  "role" is "aggregator" for the records of a hierarchical aggregator:
it numbers its own rounds, so its records are kept apart (keyed by server) and
the rows, DataFrames and charts describe the collaboration's rounds - those of
the root server - unless aggregators are asked for.  Records are stored in a NerlFLDB attached to the experiment phase
(ExperimentPhase.get_nerl_fl_db()) and are exposed as pandas DataFrames by
Stats (get_fl_rounds_df, get_fl_communication_cost, get_fl_participation).

This module does not depend on Flask or the rest of the apiServer runtime;
pandas is imported lazily by the DataFrame getters only.
"""

import json
import math
import threading
from collections import OrderedDict

# ----------------------------------------------------------------------------
# /flRound record fields
# ----------------------------------------------------------------------------
FL_ROUND_COLLABORATION_FIELD = 'collaboration'
FL_ROUND_ROUND_FIELD = 'round'
FL_ROUND_T_START_US_FIELD = 't_start_us'
FL_ROUND_T_END_US_FIELD = 't_end_us'
FL_ROUND_PARTICIPANTS_FIELD = 'participants'
FL_ROUND_STRAGGLERS_FIELD = 'stragglers'
FL_ROUND_SAMPLES_FIELD = 'samples'
FL_ROUND_BYTES_UP_FIELD = 'bytes_up'
FL_ROUND_BYTES_DOWN_FIELD = 'bytes_down'
FL_ROUND_UPDATE_NORMS_FIELD = 'update_norms'
FL_ROUND_STRATEGY_FIELD = 'strategy'
FL_ROUND_VERSION_FIELD = 'version'
FL_ROUND_SKIPPED_FIELD = 'skipped'
FL_ROUND_SERVER_FIELD = 'server'
FL_ROUND_PHASE_FIELD = 'phase'
FL_ROUND_ROLE_FIELD = 'role'                    # server (default) | aggregator (hierarchical)
FL_ROLE_AGGREGATOR = 'aggregator'
FL_ROUND_MEAN_LOSS_FIELD = 'mean_loss'          # mean of the clients' last local training loss
FL_ROUND_GLOBAL_LOSS_FIELD = 'global_loss'      # loss of the round's starting global model on fresh client batches
FL_ROUND_GLOBAL_ACCURACY_FIELD = 'global_accuracy'  # accuracy of the same forward pass (classification only)
FL_ROUND_CLIENT_LOSS_FIELD = 'client_loss'      # {worker: last local training loss}
FL_ROUND_CLOSED_BY_FIELD = 'closed_by'          # complete | deadline | phase_end
FL_ROUND_PSEUDO_GRADIENT_NORM_FIELD = 'pseudo_gradient_norm'  # server optimizers (fedavgm, fedadam, ...)
# round.mode buffered (FedBuff): one record per buffer aggregation
FL_ROUND_MODE_FIELD = 'mode'                    # buffered (absent: synchronous round)
FL_ROUND_BUFFER_SIZE_FIELD = 'buffer_size'      # round.buffer_size K
FL_ROUND_BUFFERED_UPDATES_FIELD = 'buffered_updates'  # updates aggregated (a fast client's updates each count)
FL_ROUND_STALENESS_MEAN_FIELD = 'staleness_mean'      # versions between an update's base model and the aggregation
FL_ROUND_STALENESS_MAX_FIELD = 'staleness_max'
FL_ROUND_DROPPED_STALE_FIELD = 'dropped_stale'  # updates dropped as older than round.max_staleness

# Columns of the rounds DataFrame (Stats.get_fl_rounds_df)
FL_ROUNDS_DF_COLUMNS = ['collaboration', 'round', 'version', 'strategy', 'server', 't_start_us', 't_end_us', 'duration_ms',
                        'num_participants', 'num_stragglers', 'participation_rate', 'samples', 'bytes_up', 'bytes_down',
                        'bytes_total', 'mean_update_norm', 'max_update_norm', 'skipped', 'phase',
                        'mean_loss', 'global_loss', 'client_loss', 'closed_by', 'pseudo_gradient_norm',
                        'global_accuracy', 'mode', 'buffer_size', 'buffered_updates', 'staleness_mean',
                        'staleness_max', 'dropped_stale']
FL_COMMUNICATION_DF_COLUMNS = ['collaboration', 'round', 'phase', 'bytes_up', 'bytes_down', 'bytes_total',
                               'cumulative_bytes_up', 'cumulative_bytes_down', 'cumulative_bytes_total']
FL_PARTICIPATION_DF_COLUMNS = ['collaboration', 'round', 'phase', 'worker', 'participated', 'straggler', 'update_norm']

FL_RECORD_STATUS_STORED = 'stored'
FL_RECORD_STATUS_IGNORED = 'ignored'


# ----------------------------------------------------------------------------
# Tolerant value converters
# ----------------------------------------------------------------------------
def _to_int(value):
    """int or None (accepts numbers and numeric strings)"""
    if value is None or isinstance(value, bool):
        return None
    if isinstance(value, int):
        return value # exact (int(float(v)) would round counters above 2^53)
    try:
        return int(float(value))
    except (TypeError, ValueError, OverflowError): # OverflowError: 1e400 / Infinity in the json
        return None


def _to_float(value):
    """finite float or None"""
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


def _to_bool(value) -> bool:
    if isinstance(value, str):
        return value.strip().lower() in ('true', '1', 'yes')
    return bool(value) if value is not None else False


def _to_names_list(value) -> list:
    """Workers list from a json list or a comma separated string"""
    if value is None:
        return []
    if isinstance(value, (str, bytes)):
        value = _to_str(value) or ''
        return [name.strip() for name in value.split(',') if name.strip()]
    if isinstance(value, (list, tuple, set)):
        return [str(_to_str(name)) for name in value if _to_str(name) is not None]
    return []


def _to_norms_dict(value) -> OrderedDict:
    """{worker: norm} from a json object, or a list of norms (keys become indices)"""
    norms = OrderedDict()
    if isinstance(value, dict):
        items = value.items()
    elif isinstance(value, (list, tuple)):
        items = enumerate(value)
    else:
        return norms
    for worker_name, norm in items:
        norm = _to_float(norm)
        if norm is not None:
            norms[str(worker_name)] = norm
    return norms


class FLRoundRecord():
    """A single aggregation round reported by an FL server (all fields but collaboration/round may be None)."""
    def __init__(self, collaboration: str, round_index: int, t_start_us = None, t_end_us = None, participants = None,
                 stragglers = None, samples = None, bytes_up = None, bytes_down = None, update_norms = None,
                 strategy = None, version = None, skipped = False, server = None, phase = None,
                 mean_loss = None, global_loss = None, client_loss = None, closed_by = None, pseudo_gradient_norm = None,
                 role = None, global_accuracy = None, mode = None, buffer_size = None, buffered_updates = None,
                 staleness_mean = None, staleness_max = None, dropped_stale = None):
        self.collaboration = collaboration
        self.round = round_index
        self.t_start_us = t_start_us
        self.t_end_us = t_end_us
        self.participants = participants if participants is not None else []
        self.stragglers = stragglers if stragglers is not None else []
        self.samples = samples
        self.bytes_up = bytes_up
        self.bytes_down = bytes_down
        self.update_norms = update_norms if update_norms is not None else OrderedDict()
        self.strategy = strategy
        self.version = version
        self.skipped = skipped
        self.server = server
        self.phase = phase
        self.mean_loss = mean_loss
        self.global_loss = global_loss
        self.client_loss = client_loss if client_loss is not None else OrderedDict()
        self.closed_by = closed_by
        self.pseudo_gradient_norm = pseudo_gradient_norm
        self.role = role
        self.global_accuracy = global_accuracy
        self.mode = mode
        self.buffer_size = buffer_size
        self.buffered_updates = buffered_updates
        self.staleness_mean = staleness_mean
        self.staleness_max = staleness_max
        self.dropped_stale = dropped_stale

    @staticmethod
    def from_dict(record_dict: dict):
        """Builds a record from a decoded json object; raises ValueError without collaboration/round."""
        if not isinstance(record_dict, dict):
            raise ValueError("FL round record must be a json object")
        collaboration = _to_str(record_dict.get(FL_ROUND_COLLABORATION_FIELD))
        round_index = _to_int(record_dict.get(FL_ROUND_ROUND_FIELD))
        if collaboration is None or round_index is None:
            raise ValueError("FL round record must contain 'collaboration' and 'round'")
        return FLRoundRecord(collaboration, round_index,
                             t_start_us = _to_int(record_dict.get(FL_ROUND_T_START_US_FIELD)),
                             t_end_us = _to_int(record_dict.get(FL_ROUND_T_END_US_FIELD)),
                             participants = _to_names_list(record_dict.get(FL_ROUND_PARTICIPANTS_FIELD)),
                             stragglers = _to_names_list(record_dict.get(FL_ROUND_STRAGGLERS_FIELD)),
                             samples = _to_int(record_dict.get(FL_ROUND_SAMPLES_FIELD)),
                             bytes_up = _to_int(record_dict.get(FL_ROUND_BYTES_UP_FIELD)),
                             bytes_down = _to_int(record_dict.get(FL_ROUND_BYTES_DOWN_FIELD)),
                             update_norms = _to_norms_dict(record_dict.get(FL_ROUND_UPDATE_NORMS_FIELD)),
                             strategy = _to_str(record_dict.get(FL_ROUND_STRATEGY_FIELD)),
                             version = _to_int(record_dict.get(FL_ROUND_VERSION_FIELD)),
                             skipped = _to_bool(record_dict.get(FL_ROUND_SKIPPED_FIELD, False)),
                             server = _to_str(record_dict.get(FL_ROUND_SERVER_FIELD)),
                             phase = _to_str(record_dict.get(FL_ROUND_PHASE_FIELD)),
                             mean_loss = _to_float(record_dict.get(FL_ROUND_MEAN_LOSS_FIELD)),
                             global_loss = _to_float(record_dict.get(FL_ROUND_GLOBAL_LOSS_FIELD)),
                             client_loss = _to_norms_dict(record_dict.get(FL_ROUND_CLIENT_LOSS_FIELD)),
                             closed_by = _to_str(record_dict.get(FL_ROUND_CLOSED_BY_FIELD)),
                             pseudo_gradient_norm = _to_float(record_dict.get(FL_ROUND_PSEUDO_GRADIENT_NORM_FIELD)),
                             role = _to_str(record_dict.get(FL_ROUND_ROLE_FIELD)),
                             global_accuracy = _to_float(record_dict.get(FL_ROUND_GLOBAL_ACCURACY_FIELD)),
                             mode = _to_str(record_dict.get(FL_ROUND_MODE_FIELD)),
                             buffer_size = _to_int(record_dict.get(FL_ROUND_BUFFER_SIZE_FIELD)),
                             buffered_updates = _to_int(record_dict.get(FL_ROUND_BUFFERED_UPDATES_FIELD)),
                             staleness_mean = _to_float(record_dict.get(FL_ROUND_STALENESS_MEAN_FIELD)),
                             staleness_max = _to_int(record_dict.get(FL_ROUND_STALENESS_MAX_FIELD)),
                             dropped_stale = _to_int(record_dict.get(FL_ROUND_DROPPED_STALE_FIELD)))

    def is_aggregator(self) -> bool:
        """True for a record of a hierarchical aggregator (its own round numbers)"""
        return self.role == FL_ROLE_AGGREGATOR

    def get_key(self):
        if self.is_aggregator():
            return (self.collaboration, self.round, self.server)
        return (self.collaboration, self.round)

    def to_row(self) -> OrderedDict:
        """Flat row with the derived metrics (columns of FL_ROUNDS_DF_COLUMNS)."""
        duration_ms = None
        if self.t_start_us is not None and self.t_end_us is not None:
            duration_ms = (self.t_end_us - self.t_start_us) / 1000.0
        num_participants = len(self.participants)
        num_stragglers = len(self.stragglers)
        total_expected = num_participants + num_stragglers
        participation_rate = (num_participants / total_expected) if total_expected > 0 else None
        bytes_total = None
        if self.bytes_up is not None or self.bytes_down is not None:
            bytes_total = (self.bytes_up or 0) + (self.bytes_down or 0)
        norms = list(self.update_norms.values())
        mean_update_norm = (sum(norms) / len(norms)) if norms else None
        max_update_norm = max(norms) if norms else None
        return OrderedDict([('collaboration', self.collaboration), ('round', self.round), ('version', self.version),
                            ('strategy', self.strategy), ('server', self.server), ('t_start_us', self.t_start_us),
                            ('t_end_us', self.t_end_us), ('duration_ms', duration_ms),
                            ('num_participants', num_participants), ('num_stragglers', num_stragglers),
                            ('participation_rate', participation_rate), ('samples', self.samples),
                            ('bytes_up', self.bytes_up), ('bytes_down', self.bytes_down), ('bytes_total', bytes_total),
                            ('mean_update_norm', mean_update_norm), ('max_update_norm', max_update_norm),
                            ('skipped', self.skipped), ('phase', self.phase),
                            ('mean_loss', self.mean_loss), ('global_loss', self.global_loss),
                            ('client_loss', dict(self.client_loss)), ('closed_by', self.closed_by),
                            ('pseudo_gradient_norm', self.pseudo_gradient_norm),
                            ('global_accuracy', self.global_accuracy), ('mode', self.mode),
                            ('buffer_size', self.buffer_size), ('buffered_updates', self.buffered_updates),
                            ('staleness_mean', self.staleness_mean), ('staleness_max', self.staleness_max),
                            ('dropped_stale', self.dropped_stale)])

    def to_dict(self) -> dict:
        """Json friendly representation of the raw record"""
        return {FL_ROUND_COLLABORATION_FIELD: self.collaboration, FL_ROUND_ROUND_FIELD: self.round,
                FL_ROUND_T_START_US_FIELD: self.t_start_us, FL_ROUND_T_END_US_FIELD: self.t_end_us,
                FL_ROUND_PARTICIPANTS_FIELD: list(self.participants), FL_ROUND_STRAGGLERS_FIELD: list(self.stragglers),
                FL_ROUND_SAMPLES_FIELD: self.samples, FL_ROUND_BYTES_UP_FIELD: self.bytes_up,
                FL_ROUND_BYTES_DOWN_FIELD: self.bytes_down, FL_ROUND_UPDATE_NORMS_FIELD: dict(self.update_norms),
                FL_ROUND_STRATEGY_FIELD: self.strategy, FL_ROUND_VERSION_FIELD: self.version,
                FL_ROUND_SKIPPED_FIELD: self.skipped, FL_ROUND_SERVER_FIELD: self.server, FL_ROUND_PHASE_FIELD: self.phase,
                FL_ROUND_MEAN_LOSS_FIELD: self.mean_loss, FL_ROUND_GLOBAL_LOSS_FIELD: self.global_loss,
                FL_ROUND_CLIENT_LOSS_FIELD: dict(self.client_loss), FL_ROUND_CLOSED_BY_FIELD: self.closed_by,
                FL_ROUND_PSEUDO_GRADIENT_NORM_FIELD: self.pseudo_gradient_norm, FL_ROUND_ROLE_FIELD: self.role,
                FL_ROUND_GLOBAL_ACCURACY_FIELD: self.global_accuracy, FL_ROUND_MODE_FIELD: self.mode,
                FL_ROUND_BUFFER_SIZE_FIELD: self.buffer_size, FL_ROUND_BUFFERED_UPDATES_FIELD: self.buffered_updates,
                FL_ROUND_STALENESS_MEAN_FIELD: self.staleness_mean, FL_ROUND_STALENESS_MAX_FIELD: self.staleness_max,
                FL_ROUND_DROPPED_STALE_FIELD: self.dropped_stale}


def parse_fl_round_payload(payload) -> list:
    """
    Decodes the body of a /flRound request into a list of FLRoundRecord.
    payload: bytes / str (json) or an already decoded dict / list of dicts.
    A json list is accepted as a batch of records.
    Raises ValueError for invalid json or a record without collaboration/round.
    """
    if isinstance(payload, (bytes, bytearray)):
        payload = payload.decode('utf-8', errors='replace')
    if isinstance(payload, str):
        if not payload.strip():
            raise ValueError("empty FL round payload")
        try:
            payload = json.loads(payload)
        except json.JSONDecodeError as error:
            raise ValueError(f"FL round payload is not valid json: {error}")
    if isinstance(payload, dict):
        return [FLRoundRecord.from_dict(payload)]
    if isinstance(payload, list):
        return [FLRoundRecord.from_dict(record_dict) for record_dict in payload]
    raise ValueError("FL round payload must be a json object or a list of objects")


class NerlFLDB():
    """
    Thread safe in-memory store of FL round records (the receiver runs Flask
    threaded).  One record is kept per (collaboration, round): a record posted
    again for the same round (e.g. a retransmission) replaces the older one.
    Records of hierarchical aggregators are kept per (collaboration, round, server)
    and only returned when asked for (aggregators=True).
    """
    def __init__(self, phase_name: str = None):
        self.phase_name = phase_name
        self.records = OrderedDict() # (collaboration, round[, aggregator]) -> FLRoundRecord
        self.lock = threading.Lock()

    def __len__(self):
        return len(self.records)

    def get_phase_name(self):
        return self.phase_name

    def add_round(self, record, default_phase: str = None) -> FLRoundRecord:
        """Adds an FLRoundRecord (or a raw dict).  The record's phase defaults to default_phase / this DB's phase."""
        if not isinstance(record, FLRoundRecord):
            record = FLRoundRecord.from_dict(record)
        if record.phase is None:
            record.phase = default_phase if default_phase is not None else self.phase_name
        with self.lock:
            self.records[record.get_key()] = record
        return record

    def clear(self):
        with self.lock:
            self.records.clear()

    def get_records(self, collaboration: str = None, aggregators: bool = False) -> list:
        """
        Records sorted by (collaboration, round), optionally of a single collaboration.
        The rounds of hierarchical aggregators are left out unless aggregators is True.
        """
        with self.lock:
            records = list(self.records.values())
        if collaboration is not None:
            records = [record for record in records if record.collaboration == collaboration]
        if not aggregators:
            records = [record for record in records if not record.is_aggregator()]
        return sorted(records, key=lambda record: (record.collaboration, record.round, record.server or ''))

    def get_collaborations(self) -> list:
        return sorted({record.collaboration for record in self.get_records()})

    @staticmethod
    def merge(fl_dbs: list):
        """Merges several DBs (e.g. of all phases) into a new DB keyed by (phase, collaboration, round)."""
        merged = NerlFLDB()
        for fl_db in fl_dbs:
            for record in fl_db.get_records(aggregators=True):
                merged.records[(record.phase,) + record.get_key()] = record
        return merged

    # --- rows (pure python) ---
    def get_rounds_rows(self, collaboration: str = None) -> list:
        return [record.to_row() for record in self.get_records(collaboration)]

    def get_communication_rows(self, collaboration: str = None) -> list:
        """Per round bytes with cumulative sums per collaboration (missing bytes count as 0 in the sums)"""
        rows = []
        cumulative = {} # collaboration -> [up, down]
        for record in self.get_records(collaboration):
            row = record.to_row()
            cum_up, cum_down = cumulative.get(record.collaboration, [0, 0])
            cum_up += row['bytes_up'] or 0
            cum_down += row['bytes_down'] or 0
            cumulative[record.collaboration] = [cum_up, cum_down]
            rows.append(OrderedDict([('collaboration', row['collaboration']), ('round', row['round']), ('phase', row['phase']),
                                     ('bytes_up', row['bytes_up']), ('bytes_down', row['bytes_down']), ('bytes_total', row['bytes_total']),
                                     ('cumulative_bytes_up', cum_up), ('cumulative_bytes_down', cum_down),
                                     ('cumulative_bytes_total', cum_up + cum_down)]))
        return rows

    def get_participation_rows(self, collaboration: str = None) -> list:
        """One row per (round, worker): participated (True) or straggler (False)"""
        rows = []
        for record in self.get_records(collaboration):
            for worker_name, participated in [(name, True) for name in record.participants] + [(name, False) for name in record.stragglers]:
                rows.append(OrderedDict([('collaboration', record.collaboration), ('round', record.round), ('phase', record.phase),
                                         ('worker', worker_name), ('participated', participated), ('straggler', not participated),
                                         ('update_norm', record.update_norms.get(worker_name))]))
        return rows

    # --- pandas DataFrames ---
    @staticmethod
    def _rows_to_df(rows: list, columns: list):
        import pandas as pd # lazy import - keeps this module usable without pandas
        return pd.DataFrame(rows, columns=columns)

    def get_rounds_df(self, collaboration: str = None):
        return self._rows_to_df(self.get_rounds_rows(collaboration), FL_ROUNDS_DF_COLUMNS)

    def get_communication_cost_df(self, collaboration: str = None):
        return self._rows_to_df(self.get_communication_rows(collaboration), FL_COMMUNICATION_DF_COLUMNS)

    def get_participation_df(self, collaboration: str = None):
        return self._rows_to_df(self.get_participation_rows(collaboration), FL_PARTICIPATION_DF_COLUMNS)


def handle_fl_round_post(payload, experiment_flow = None, fallback_fl_db: NerlFLDB = None):
    """
    Logic of the receiver /flRound route (kept out of Flask to be unit-testable).

    Each record is attached to the experiment phase named by its "phase" field
    when the focused experiment knows such a phase, otherwise to the currently
    running phase.  Without a focused experiment the records go to
    fallback_fl_db so they are not lost.
    Returns (status, records, error_message) where status is
    FL_RECORD_STATUS_STORED or FL_RECORD_STATUS_IGNORED (invalid payload).
    """
    try:
        records = parse_fl_round_payload(payload)
    except ValueError as error:
        return FL_RECORD_STATUS_IGNORED, [], str(error)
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
        if target_phase is not None:
            target_phase.get_nerl_fl_db().add_round(record, default_phase=target_phase.get_name())
        elif fallback_fl_db is not None:
            fallback_fl_db.add_round(record)
    return FL_RECORD_STATUS_STORED, records, None
