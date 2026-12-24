
import os
import nerl_paths
from experiment_flow_defs import *
from logger import *
from definitions import *
from NerlComDB import *
from nerl_model_db import *
from nerl_csv_dataset_db import *
from events_sync import *
from networkComponents import *
from stats import * 
from statsTiles import *
from stats_aec import *
from experiment_phase import *
from partitioning import *
from nerlFLDB import NerlFLDB
from nerlGossipDB import NerlGossipDB

# Todo check imports and remove unused ones

PARAM_CSV_DB_PATH = "csv_db_path"
PARAM_BATCH_SIZE = "batch_size"


def parse_int_field(value, field_name: str, minimum: int = None) -> int:
    """
    Normalizes a numeric json field that may be given as a number or as a
    numeric string (50, "50", " 50 ", 50.0) to an int.
    Raises ValueError naming the field when the value is not an integer or is below minimum.
    """
    if isinstance(value, bool) or value is None:
        raise ValueError(f"{field_name} must be an integer, got {value!r}")
    if isinstance(value, float):
        if not value.is_integer():
            raise ValueError(f"{field_name} must be an integer, got {value!r}")
        number = int(value)
    else:
        try:
            number = int(str(value).strip())
        except ValueError:
            raise ValueError(f"{field_name} must be an integer, got {value!r}") from None
    if minimum is not None and number < minimum:
        raise ValueError(f"{field_name} must be >= {minimum}, got {number}")
    return number

class ExperimentFlow():

    DATA_SOURCE_TYPE_CSV = 0
    DATA_SOURCE_TYPE_CAMERA = 1
    def __init__(self ,experiment_name, batch_size_dc: int, network_componenets: NetworkComponents, temp_data_path = NERLNET_TEMP_DATA_DIR, data_source_type = DATA_SOURCE_TYPE_CSV):
        self.exp_name = experiment_name
        self.exp_type = None
        self.batch_size_dc = parse_int_field(batch_size_dc, "DC nerlnetSettings batchSize", 1) if batch_size_dc is not None else None
        self.batch_size = None  # batch size from parsed exp_flow_json
        self.network_componenets = network_componenets
        self.temp_data_path = os.path.join(temp_data_path, sanitize_file_tag(self.exp_name))
        # below the runtime root the directories are private (0700) and validated - see nerl_paths.py
        nerl_paths.ensure_dir(self.temp_data_path)
        self.csv_dataset = None
        self.exp_phase_list = []
        self.current_exp_phase_index = 0
        self.exp_flow_json = None
        self.events_sync_inst = EventSync()

    def get_current_experiment_phase(self) -> ExperimentPhase:
        assert self.current_exp_phase_index < len(self.exp_phase_list) , "current experiment phase index is out of range"
        return self.exp_phase_list[self.current_exp_phase_index]

    def get_exp_name(self):
        return self.exp_name

    def get_exp_phase_list(self):
        return self.exp_phase_list
    
    def get_events_sync(self):
        return self.events_sync_inst

    def reset_results_sequences(self):
        """Forget the closed NRES phase_seqs of every phase (the devices were redeployed, see ExperimentPhase)."""
        for exp_phase in self.exp_phase_list:
            reset_sequences = getattr(exp_phase, 'reset_results_sequences', None)
            if callable(reset_sequences):
                reset_sequences()
            elif hasattr(exp_phase, 'results_closed_phase_seq'):
                exp_phase.results_closed_phase_seq = None
    
    def get_csv_dataset(self):
        return self.csv_dataset

    def generate_stats(self, experiment_phase = None) -> Stats:
        if experiment_phase is None:
            experiment_phase = self.get_current_experiment_phase() 
        return Stats(experiment_phase)
    
    def generate_stats_tiles(self, experiment_phase = None) -> StatsTiles:
        if experiment_phase is None:
            experiment_phase = self.get_current_experiment_phase() 
        return StatsTiles(experiment_phase)
    
    def generate_stats_aec(self, stats: Stats) -> Stats:
        assert stats is not None , "stats is None"
        # TODO add assertion of AEC experiment type
        return StatsAEC(stats)

    def merge_stats(self, stats_list: list) -> Stats:
        pass

    def parse_experiment_flow_json(self, json_path : str, override_csv_path = ""):
        '''
        json path is the path to the json file that was created by the nerlPlanner
        override_csv_path is the path to the csv file that will be used instead of the one in the json file
        if it is empty the csv file path from the json file will be used
        '''
        # read experimentFlow json file
        with open(json_path) as json_file:
            self.exp_flow_json = json.load(json_file)
        # parse json and create experiment phases
        self.exp_name = self.exp_flow_json[EXPFLOW_EXPERIMENT_NAME_FIELD]
        assert self.exp_flow_json[EXPFLOW_EXPERIMENT_TYPE_FIELD] , "experiment type is missing"
        self.exp_type = self.exp_flow_json[EXPFLOW_EXPERIMENT_TYPE_FIELD]
        # numeric fields may be numbers or numeric strings (the DC json stores strings)
        self.batch_size = parse_int_field(self.exp_flow_json[EXPFLOW_BATCH_SIZE_FIELD], f"experiment flow {EXPFLOW_BATCH_SIZE_FIELD}", 1)
        if self.batch_size_dc is not None and self.batch_size != self.batch_size_dc:
            raise ValueError(f"Make sure the batch size field in the DC json ({self.batch_size_dc}) and the Exp_flow json ({self.batch_size}) are the same")
        csv_file_path = self.exp_flow_json[EXPFLOW_CSV_FILE_PATH_FIELD] if override_csv_path == "" else override_csv_path
        # '~', $VARS ($NERLNET_DATA_DIR) and the legacy /tmp/nerlnet/data/ prefix (-> the data directory);
        # a relative path is taken from the folder of the experiment file
        csv_file_path = nerl_paths.resolve_data_path(csv_file_path, base_dir=os.path.dirname(os.path.abspath(json_path)))
        headers_row = [name.strip() for name in str(self.exp_flow_json[EXPFLOW_HEADERS_NAMES_FIELD]).split(",")]
        num_of_features = parse_int_field(self.exp_flow_json[EXPFLOW_NUM_OF_FEATURES_FIELD], f"experiment flow {EXPFLOW_NUM_OF_FEATURES_FIELD}", 1)
        num_of_labels = parse_int_field(self.exp_flow_json[EXPFLOW_NUM_OF_LABELS_FIELD], f"experiment flow {EXPFLOW_NUM_OF_LABELS_FIELD}", 0)
        self.set_csv_dataset(csv_file_path, num_of_features, num_of_labels, headers_row)
        phases_list = self.exp_flow_json[EXPFLOW_PHASES_FIELD]
        # optional data partitioning across sources (see partitioning.py) - absent = contiguous (legacy)
        top_level_partitioning = self.exp_flow_json.get(EXPFLOW_PARTITIONING_FIELD, None)
        phases_names_dict= {}
        used_file_tags = set()
        phase_index = 1
        for phase in phases_list:
            phase_name = phase[EXPFLOW_PHASES_PHASE_NAME_FIELD]
            assert phase_name not in phases_names_dict , "check for duplicate phase names" 
            phases_names_dict.update({phase_name: phase_index})
            phase_type = phase[EXPFLOW_PHASES_PHASE_TYPE_FIELD]
            phase_partitioning = resolve_phase_partitioning(top_level_partitioning, phase.get(EXPFLOW_PARTITIONING_FIELD, None), phase_type)
            sourcePieces = phase[EXPFLOW_PHASES_PHASE_SOURCE_PIECES_FIELD]
            source_pieces_inst_list = []
            for source_piece in sourcePieces:
                # build source piece instant 
                source_name = source_piece[EXPFLOW_PHASE_SOURCE_PIECES_SOURCE_NAME_FIELD]
                starting_sample = parse_int_field(source_piece[EXPFLOW_PHASE_SOURCE_PIECES_STARTING_SAMPLE_FIELD], f"phase {phase_name} source {source_name} {EXPFLOW_PHASE_SOURCE_PIECES_STARTING_SAMPLE_FIELD}", 0)
                num_of_batches = parse_int_field(source_piece[EXPFLOW_PHASE_SOURCE_PIECES_NUM_OF_BATCHES_FIELD], f"phase {phase_name} source {source_name} {EXPFLOW_PHASE_SOURCE_PIECES_NUM_OF_BATCHES_FIELD}", 0)
                workers = source_piece[EXPFLOW_PHASE_SOURCE_PIECES_WORKERS_FIELD]
                nerltensor_type = source_piece[EXPFLOW_PHASE_SOURCE_PIECES_NERLTENSOR_TYPE_FIELD]
                source_piece_inst = self.csv_dataset.generate_source_piece_ds(source_name, self.batch_size, phase_type, starting_sample, num_of_batches, nerltensor_type)
                source_piece_inst.update_target_workers(workers)
                source_piece_inst.set_phase_name(phase_name)
                # unique piece file names per experiment + phase + source
                file_tag = make_source_piece_file_tag(self.exp_name, phase_index, phase_name, source_name)
                duplicate_index = 1
                while file_tag in used_file_tags: # same source twice in a phase
                    file_tag = f"{make_source_piece_file_tag(self.exp_name, phase_index, phase_name, source_name)}-{duplicate_index}"
                    duplicate_index += 1
                used_file_tags.add(file_tag)
                source_piece_inst.set_file_tag(file_tag)
                source_pieces_inst_list.append(source_piece_inst)

            partition_summary = None
            if not phase_partitioning.is_contiguous():
                # a source appearing twice in a phase is rejected by the phase (first wins) - do not give it data
                partitioned_pieces = []
                partitioned_sources = set()
                for piece in source_pieces_inst_list:
                    if piece.get_source_name() not in partitioned_sources:
                        partitioned_sources.add(piece.get_source_name())
                        partitioned_pieces.append(piece)
                partition_summary = self.csv_dataset.partition_source_pieces(partitioned_pieces, phase_partitioning)
                LOG_INFO(f"phase {phase_name} partitioned with {partition_summary['method_used']} (seed {phase_partitioning.seed}): {partition_summary['samples_per_source']}")

            for source_piece_inst in source_pieces_inst_list:
                try: # label histogram of the piece (None for continuous labels) - never fails the parsing
                    source_piece_inst.set_label_histogram(self.csv_dataset.compute_label_histogram(source_piece_inst, phase_partitioning.label_columns))
                except Exception as error:
                    LOG_WARNING(f"Could not compute label histogram of source {source_piece_inst.get_source_name()} in phase {phase_name}: {error}")
                source_piece_csv_file = self.csv_dataset.generate_source_piece_ds_csv_file(source_piece_inst, phase_type, phase_name)
                source_piece_inst.set_pointer_to_sourcePiece_CsvDataSet(source_piece_csv_file)
            LOG_INFO(f"phase {phase_name} source pieces parsed and generated.")
                
            self.add_phase(phase_name, phase_type, source_pieces_inst_list, num_of_features, phase_partitioning, partition_summary)
            phase_index += 1


    def set_csv_dataset(self, csv_file_path : str,  num_of_features : int, num_of_labels : int, headers_row : list):
        self.csv_dataset = CsvDataSet(csv_file_path, self.temp_data_path ,self.batch_size, num_of_features, num_of_labels, headers_row, self.exp_type)  # Todo get num of features and labels from csv file

    def add_phase(self, name : str, phase_type : str, source_pieces_inst_list : list, num_of_features : str, partitioning_config : PartitioningConfig = None, partition_summary : dict = None):
        exp_phase_inst = ExperimentPhase(self.exp_name, self.exp_type, name, phase_type, self.network_componenets, num_of_features)
        for source_piece_inst in source_pieces_inst_list:
            exp_phase_inst.add_source_piece(source_piece_inst)
        exp_phase_inst.set_partitioning(partitioning_config, partition_summary)
        self.exp_phase_list.append(exp_phase_inst)

    def get_experiment_phase_by_name(self, phase_name : str):
        """Returns the ExperimentPhase named phase_name or None"""
        for exp_phase in self.exp_phase_list:
            if exp_phase.get_name() == phase_name:
                return exp_phase
        return None

    def get_partition_histograms_df(self):
        """
        Label histograms of all phases: DataFrame indexed by (phase, source) with
        one column per class (counts).  Phases with continuous labels are skipped.
        """
        phase_dfs = []
        for exp_phase in self.exp_phase_list:
            phase_df = exp_phase.get_partition_histograms_df()
            if not phase_df.empty:
                phase_df.insert(0, 'phase', exp_phase.get_name())
                phase_dfs.append(phase_df.reset_index())
        if not phase_dfs:
            return pd.DataFrame()
        return pd.concat(phase_dfs, ignore_index=True).fillna(0).set_index(['phase', 'source'])

    def get_fl_rounds_df(self):
        """Federated learning round records of all phases (one row per phase, collaboration, round)"""
        return NerlFLDB.merge([exp_phase.get_nerl_fl_db() for exp_phase in self.exp_phase_list]).get_rounds_df()

    def get_gossip_mixes_df(self):
        """Gossip mix records of all phases (one row per phase, collaboration, peer, mix / consensus round)"""
        return NerlGossipDB.merge([exp_phase.get_nerl_gossip_db() for exp_phase in self.exp_phase_list]).get_mixes_df()

        
    def print(self):
        
        LOG_INFO(f"Experiment name: {self.exp_name}")
        LOG_INFO(f"Batch size: {self.batch_size}")
        #LOG_INFO(f"Temp data path: {self.temp_data_path}")
        #LOG_INFO(f"CSV dataset: {self.csv_dataset.get_csv_file_path()}")
        LOG_INFO(f"Number of features: {self.csv_dataset.get_num_of_features()}")
        LOG_INFO(f"Number of labels: {self.csv_dataset.get_num_of_labels()}")
        LOG_INFO("")
        LOG_INFO("Phases:")
        for phase in self.exp_phase_list:
            LOG_INFO(f"   Phase name: {phase.get_name()}")
            LOG_INFO(f"   Phase type: {phase.get_phase_type()}")
            LOG_INFO(f"   Sources: {phase.get_sources_str_list()}")
            LOG_INFO("")
            LOG_INFO("    Source pieces:")
            for source_piece in phase.get_sources_pieces():
                LOG_INFO(f"         Source name: {source_piece.get_source_name()}")
                LOG_INFO(f"         Batch size: {source_piece.get_batch_size()}")
                LOG_INFO(f"         Phase: {source_piece.get_phase()}")
                LOG_INFO(f"         Starting offset: {source_piece.get_starting_offset()}")
                LOG_INFO(f"         Number of batches: {source_piece.get_num_of_batches()}")
                if source_piece.has_custom_sample_indices():
                    LOG_INFO(f"         Partitioning: {source_piece.get_partitioning_method()} ({source_piece.get_num_of_samples()} samples)")
                if source_piece.get_label_histogram():
                    LOG_INFO(f"         Label histogram: {source_piece.get_label_histogram()}")
                LOG_INFO(f"         Workers target: {source_piece.get_target_workers()}")
                LOG_INFO("      ----------------------")
                LOG_INFO("")