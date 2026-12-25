from NerlComDB import *
from nerl_model_db import *
from NerlPerfDB import *
from definitions import *
from nerl_csv_dataset_db import *
from decoderHttpMainServer import *
from nerlFLDB import NerlFLDB
from nerlGossipDB import NerlGossipDB
from logger import *
import threading
import pandas as pd

RESULTS_FORMAT_JSON = "json"    # legacy: one json message per phase (/trainRes, /predRes)
RESULTS_FORMAT_NRES1 = "nres1"  # NRES v1 chunks (/phaseResults), see decoderHttpMainServer.py

# ExperimentPhase.store_results_chunk results
RESULTS_CHUNK_STORED = "OK"
RESULTS_CHUNK_DUPLICATE = "DUPLICATE"
RESULTS_CHUNK_STALE = "STALE"

class ExperimentPhase():
    def __init__(self, experiment_flow_name : str, experiment_flow_type: str, name : str, phase_type: str, network_components: NetworkComponents, num_of_features: str):
        self.experiment_flow_name = experiment_flow_name
        self.experiment_flow_type = experiment_flow_type
        self.name = name 
        self.phase_type = phase_type # training/prediction
        assert self.phase_type in [PHASE_TRAINING_STR, PHASE_PREDICTION_STR]
        self.nerl_comm_db = NerlComDB(network_components)  
        self.nerl_perf_db = NerlPerfDB(network_components)
        self.nerl_model_db = NerlModelDB(self.phase_type)
        self.source_pieces_dict = {}  # Dict of SourcePieceDS 
        self.num_of_features = num_of_features
        self.raw_data_buffer = []      # legacy json results messages (0..N per phase)
        self.results_lock = threading.Lock() # the receiver adds results from Flask threads
        self.results_chunks = {}       # (tag, phase_seq, chunk_seq) -> [(key, nerltensor bytes)] of NRES chunks
        self.results_last_received = False
        self.results_last_chunk_id = None  # (tag, phase_seq, chunk_seq) of the LAST chunk
        self.results_format = None     # negotiated by clients_set_phase (json / nres1), None = not negotiated
        self.results_closed_phase_seq = None # highest NRES phase_seq (tag 0 chunks) processed by this phase (later copies are stale)
        self.results_expected_tag = 0  # results tag of the current run of this phase (x-nerl-results-tag), 0 = none
        self.results_closed_tags = set() # results tags whose chunks were processed (later copies are stale)
        self.results_bad_records = 0   # malformed results records skipped by process_experiment_phase_data
        self.network_components = network_components
        self.nerl_fl_db = NerlFLDB(self.name) # federated learning rounds reported by FL servers (/flRound)
        self.nerl_gossip_db = NerlGossipDB(self.name) # gossip mixes reported by gossip peers (/gossipMix)
        self.partitioning_config = None # PartitioningConfig of this phase (None = contiguous)
        self.partition_summary = None # dict returned by CsvDataSet.partition_source_pieces

    def get_raw_data_buffer(self):
        return self.raw_data_buffer

    def add_raw_data(self, results_dict: dict):
        """A legacy json results message (thread safe)."""
        with self.results_lock:
            self.raw_data_buffer.append(results_dict)

    def clean_raw_data_buffer(self):
        with self.results_lock:
            self.raw_data_buffer = []
            self.results_chunks = {}
            self.results_last_received = False
            self.results_last_chunk_id = None

    # --- NRES v1 results (POST /phaseResults) ---
    def set_results_format(self, results_format: str):
        self.results_format = results_format

    def get_results_format(self):
        return self.results_format

    def set_expected_results_tag(self, tag: int):
        """
        Results tag of the run of this phase that starts now (NRES chunks carrying another non-zero tag are stale).
        Whatever is still buffered belongs to an earlier run that was never processed (a timeout, an abort, an
        interrupted phase): it is dropped and the earlier run's tag is closed, so its late chunks are refused and a
        retry neither keeps those results in memory nor mixes them into its own statistics.
        """
        with self.results_lock:
            previous_tag = getattr(self, 'results_expected_tag', 0) or 0
            if previous_tag:
                if not hasattr(self, 'results_closed_tags'):
                    self.results_closed_tags = set()
                self.results_closed_tags.add(previous_tag)
            self.raw_data_buffer = []
            self.results_chunks = {}
            self.results_last_received = False
            self.results_last_chunk_id = None
            self.results_expected_tag = int(tag or 0)

    def get_expected_results_tag(self) -> int:
        return getattr(self, 'results_expected_tag', 0) or 0

    def reset_results_sequences(self):
        """
        Forget the closed NRES phase_seq (tag 0 chunks of older main servers): after the devices
        are redeployed (send_jsons_to_devices) their main server numbers its phases from 1 again.
        """
        with self.results_lock:
            self.results_closed_phase_seq = None

    def add_results_chunk(self, chunk) -> bool:
        """
        Stores an NresChunk (decoderHttpMainServer.decode_nres_chunk). Thread safe.
        A chunk already received (same tag / phase_seq / chunk_seq, e.g. a retransmission) is dropped.
        Returns True when the chunk was new.
        """
        return self._store_results_chunk(chunk, check_stale = False) == RESULTS_CHUNK_STORED

    def store_results_chunk(self, chunk) -> str:
        """
        add_results_chunk() for the receiver: the stale check (is_stale_results_chunk) and the store
        are one step under results_lock, so a chunk racing with process_experiment_phase_data is
        either processed or stale - never left in a processed phase.
        Returns RESULTS_CHUNK_STORED, RESULTS_CHUNK_DUPLICATE or RESULTS_CHUNK_STALE.
        """
        return self._store_results_chunk(chunk, check_stale = True)

    def _store_results_chunk(self, chunk, check_stale: bool) -> str:
        chunk_id = (getattr(chunk, 'tag', 0) or 0, chunk.phase_seq, chunk.chunk_seq)
        with self.results_lock:
            if check_stale and self.is_stale_results_chunk(chunk):
                return RESULTS_CHUNK_STALE
            if chunk_id in self.results_chunks:
                return RESULTS_CHUNK_DUPLICATE
            self.results_chunks[chunk_id] = chunk.records
            if chunk.last:
                self.results_last_received = True
                self.results_last_chunk_id = chunk_id
        if chunk.phase != self.phase_type:
            LOG_WARNING(f"Phase {self.name} ({self.phase_type}) received a results chunk of a {chunk.phase} phase")
        return RESULTS_CHUNK_STORED

    def results_complete(self) -> bool:
        """
        True once the LAST NRES chunk of the phase and every chunk before it arrived.
        Chunks are numbered 0..N per (tag, phase_seq), so LAST (tag, phase_seq, N) completes the
        results only when (tag, phase_seq, 0..N-1) are stored too: a chunk whose direct
        delivery failed is re-sent through the router (queued asynchronously by the
        main server) and can arrive after the LAST chunk.
        """
        with self.results_lock:
            if not self.results_last_received:
                return False
            last_chunk_id = getattr(self, 'results_last_chunk_id', None)
            if last_chunk_id is None:
                return True
            tag, phase_seq, last_chunk_seq = last_chunk_id
            return all((tag, phase_seq, chunk_seq) in self.results_chunks for chunk_seq in range(last_chunk_seq))

    def get_missing_results_chunks(self) -> list:
        """chunk_seqs (of the LAST chunk's phase_seq) not received yet; [] before the LAST chunk."""
        with self.results_lock:
            last_chunk_id = getattr(self, 'results_last_chunk_id', None)
            if not self.results_last_received or last_chunk_id is None:
                return []
            tag, phase_seq, last_chunk_seq = last_chunk_id
            return [chunk_seq for chunk_seq in range(last_chunk_seq) if (tag, phase_seq, chunk_seq) not in self.results_chunks]

    def get_num_of_results_chunks(self) -> int:
        with self.results_lock:
            return len(self.results_chunks)

    def is_stale_results_chunk(self, chunk) -> bool:
        """
        True for a chunk whose results this phase already processed: a tagged chunk of a
        processed run (its tag), or a tag 0 chunk (older main server) of a processed phase_seq.
        Does not take results_lock (store_results_chunk calls it with the lock held).
        """
        tag = getattr(chunk, 'tag', 0) or 0
        if tag:
            return tag in getattr(self, 'results_closed_tags', ())
        closed = getattr(self, 'results_closed_phase_seq', None)
        return closed is not None and chunk.phase_seq <= closed

    def process_experiment_phase_data(self):
        """
        Decodes the results received for this phase into the model DB: any number (0..N) of
        legacy json messages and NRES chunks. A phase without results only logs a warning.
        The buffers are taken (and emptied) atomically, so results that arrive while the
        phase is processed are not lost by the cleanup; NRES chunks of the processed
        run (tag, or phase_seq for tag 0) that arrive later are stale copies (see is_stale_results_chunk).
        """
        with self.results_lock:
            json_buffers = list(self.raw_data_buffer)
            nres_records = [record for chunk_id in sorted(self.results_chunks) for record in self.results_chunks[chunk_id]]
            untagged_seqs = [phase_seq for tag, phase_seq, _ in self.results_chunks if not tag]
            if untagged_seqs:
                closed = getattr(self, 'results_closed_phase_seq', None)
                self.results_closed_phase_seq = max(untagged_seqs + ([closed] if closed is not None else []))
            tagged = {tag for tag, _, _ in self.results_chunks if tag}
            expected_tag = getattr(self, 'results_expected_tag', 0) or 0
            if expected_tag: # this run is processed, also when none of its chunks arrived (partial results)
                tagged.add(expected_tag)
            if tagged:
                if not hasattr(self, 'results_closed_tags'):
                    self.results_closed_tags = set()
                self.results_closed_tags |= tagged
            self.raw_data_buffer = []
            self.results_chunks = {}
            self.results_last_received = False
            self.results_last_chunk_id = None
        if not json_buffers and not nres_records:
            LOG_WARNING(f"Phase {self.name}: no results were received from the main server")
        # record by record: one malformed record (bad key, tensor size, unknown worker) is logged
        # and skipped, the other results of the phase are kept
        records = []
        for json_buffer in json_buffers:
            if isinstance(json_buffer, dict):
                records.extend(json_buffer.items())
            else:
                self._skip_bad_record("json results message", TypeError(f"expected a json object, got {type(json_buffer).__name__}"))
        records.extend(nres_records)
        del json_buffers, nres_records
        # The model DB keeps one entry per result for the life of the experiment, so each entry is
        # stored compactly: the tensor is copied into an array that owns its data (the decoded array
        # is a view that keeps the record's bytes and two memoryviews alive) and the names / ids that
        # repeat over the records (worker, source, token, a batch id cast to several workers) share
        # one string. Records are consumed in arrival order and released as they are stored, so the
        # copies do not add to the peak memory of the phase.
        shared = {}
        records.reverse()
        num_of_stored = 0
        while records:
            record = records.pop()
            try:
                for decoded_data in decode_phase_result_records([record]):
                    worker_name, source_name, duration, batch_id, batch_ts, distributed_token, np_tensor = decoded_data
                    worker_name, source_name = shared.setdefault(worker_name, worker_name), shared.setdefault(source_name, source_name)
                    batch_id, distributed_token = shared.setdefault(batch_id, batch_id), shared.setdefault(distributed_token, distributed_token)
                    client_name = self.network_components.get_client_name_by_worker_name(worker_name)
                    self.nerl_model_db.get_client(client_name).get_worker(worker_name).create_batch(batch_id, source_name, np_tensor.copy(), duration, distributed_token, batch_ts)
                    num_of_stored += 1
            except Exception as error:
                self._skip_bad_record(record[0] if isinstance(record, tuple) and record else record, error)
        return num_of_stored

    def _skip_bad_record(self, key, error):
        self.results_bad_records = getattr(self, 'results_bad_records', 0) + 1
        LOG_ERROR(f"Phase {self.name}: malformed results record {key!r} skipped ({type(error).__name__}: {error})")

    def get_phase_type(self):
        return self.phase_type

    def get_name(self):
        return self.name
    
    def get_experiment_name(self):
        return self.experiment_flow_name
    
    def get_experiment_flow_name(self):
        return self.experiment_flow_name
    
    def get_experiment_flow_type(self):
        return self.experiment_flow_type

    def get_network_components(self):
        return self.network_components

    def get_sources_str_list(self):
        return ",".join(self.source_pieces_dict.keys())
    
    def get_nerl_comm_db(self):
        return self.nerl_comm_db
    
    def get_nerl_perf_db(self):
        return self.nerl_perf_db

    def get_nerl_model_db(self):
        return self.nerl_model_db

    def get_num_of_features(self):
        return self.num_of_features
    
    def add_source_piece(self, source_piece : SourcePieceDS):
        if source_piece.source_name not in self.source_pieces_dict:
            self.source_pieces_dict[source_piece.source_name] = source_piece
        else: 
            LOG_ERROR(f"Source piece with name {source_piece.source_name} already exists in phase {self.name}")
    
    def get_sources_pieces(self):
        return list(self.source_pieces_dict.values())

    def remove_source_piece(self, source_name: str): 
        self.source_pieces_dict.pop(source_name)   
        
    def get_source_piece(self, source_name: str):
        return self.source_pieces_dict[source_name]

    def get_nerl_fl_db(self) -> NerlFLDB:
        return self.nerl_fl_db

    def get_nerl_gossip_db(self) -> NerlGossipDB:
        return self.nerl_gossip_db

    def get_gossip_mixes(self, collaboration: str = None) -> list:
        """Snapshot of the gossip mix records of this phase (/gossipMix), one dict per mix (thread safe)."""
        return [dict(row) for row in self.nerl_gossip_db.get_mixes_rows(collaboration)]

    def get_fl_rounds(self, collaboration: str = None) -> list:
        """
        Snapshot of the federated round records received so far for this phase (/flRound),
        one dict per round with the columns of get_fl_rounds_df(), sorted by (collaboration, round).
        Thread safe: can be polled while the phase runs (the receiver adds records concurrently).
        """
        return [dict(row) for row in self.nerl_fl_db.get_rounds_rows(collaboration)]

    # --- data partitioning (see partitioning.py) ---
    def set_partitioning(self, partitioning_config, partition_summary: dict = None):
        self.partitioning_config = partitioning_config
        self.partition_summary = partition_summary

    def get_partitioning_config(self):
        return self.partitioning_config

    def get_partition_summary(self):
        return self.partition_summary

    def get_partition_histograms(self) -> dict:
        """{source_name: {class: count}} of this phase (sources with continuous labels are skipped)"""
        histograms = {}
        for source_name, source_piece in self.source_pieces_dict.items():
            histogram = source_piece.get_label_histogram()
            if histogram is not None:
                histograms[source_name] = histogram
        return histograms

    def get_partition_histograms_df(self):
        """DataFrame of label counts: index source, one column per class"""
        histograms = self.get_partition_histograms()
        if not histograms:
            return pd.DataFrame()
        df = pd.DataFrame.from_dict(histograms, orient='index').fillna(0).astype(int)
        try:
            df = df[sorted(df.columns)]
        except TypeError: # mixed class key types - keep insertion order
            pass
        df.index.name = 'source'
        return df
