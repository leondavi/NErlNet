from definitions import PHASE_TRAINING_STR, PHASE_PREDICTION_STR, NERLTENSOR_TYPE_LIST
from logger import LOG_INFO, LOG_WARNING
from partitioning import *
import numpy as np
import pandas as pd
from math import ceil
import re
import os
import nerl_paths

SOURCE_PIECE_FILE_TAG_SEP = '__'


def sanitize_file_tag(name) -> str:
    """Keeps a name usable inside a file name (no path separators / spaces)."""
    return re.sub(r'[^A-Za-z0-9._-]+', '-', str(name)).strip('-') or 'none'


def make_source_piece_file_tag(experiment_name: str, phase_index: int, phase_name: str, source_name: str) -> str:
    """
    Unique base name of the csv files of a source piece:
        <experiment>__p<phase index>-<phase name>__<source>
    The phase index (1-based order in the experiment flow) keeps names unique
    even when phase names repeat, and the source name separates pieces of the
    same phase.  Data file: <tag>_data.csv, labels file: <tag>_labels.csv
    """
    return SOURCE_PIECE_FILE_TAG_SEP.join([sanitize_file_tag(experiment_name),
                                           f'p{int(phase_index)}-{sanitize_file_tag(phase_name)}',
                                           sanitize_file_tag(source_name)])

class SourcePieceDS():
    def __init__(self, csv_dataset_parent, source_name : str, batch_size, phase : str, starting_offset = 0, num_of_batches = 0, nerltensor_type: str = 'float', num_of_features = 0, num_of_labels = 0):
        self.source_name = source_name
        self.batch_size = batch_size
        self.num_of_features = num_of_features
        self.num_of_labels = num_of_labels
        self.phase = phase
        self.starting_offset = starting_offset  # given as index of csv rows
        self.num_of_batches = num_of_batches
        self.target_workers = None # [worker_name1, worker_name2, ...]
        self.pointer_to_sourcePiece_CsvDataSet = None # pointer to the csv file that contains the source piece data
        self.pointer_to_sourcePiece_CsvDataSet_labels = None # pointer to the csv file that contains the source piece labels
        self.filter_features_and_labels = [] 
        self.csv_dataset_parent = csv_dataset_parent
        self.nerltensor_type = nerltensor_type
        # --- partitioning (see partitioning.py) ---
        self.requested_num_of_batches = num_of_batches # numOfBatches as given in the experiment flow
        self.sample_indices = None # np.ndarray of csv row indices; None = contiguous legacy slicing
        self.partitioning_method = PARTITION_METHOD_CONTIGUOUS
        self.label_histogram = None # {class: count} of the rows of this piece (None if labels are continuous)
        self.phase_name = None # name of the phase this piece belongs to
        self.file_tag = None # unique base name of the piece's csv files (make_source_piece_file_tag)

    def get_source_name(self):
        return self.source_name
    
    def get_batch_size(self):
        return self.batch_size
    
    def get_num_of_features(self):
        return self.num_of_features
    
    def get_num_of_labels(self):
        return self.num_of_labels

    def get_phase(self):
        return self.phase

    def get_starting_offset(self):
        return self.starting_offset 

    def get_num_of_batches(self):
        return self.num_of_batches

    def get_target_workers(self):
        return self.target_workers
    
    def get_nerltensor_type(self):
        return self.nerltensor_type
    
    def get_filter_features_and_labels(self):
        return self.filter_features_and_labels
    
    def get_pointer_to_sourcePiece_CsvDataSet(self):
        assert self.pointer_to_sourcePiece_CsvDataSet is not None, "pointer_to_sourcePiece_CsvDataSet is None"
        return self.pointer_to_sourcePiece_CsvDataSet
    
    def get_pointer_to_sourcePiece_CsvDataSet_labels(self):
        assert self.pointer_to_sourcePiece_CsvDataSet_labels is not None, "pointer_to_sourcePiece_CsvDataSet_labels is None"
        return self.pointer_to_sourcePiece_CsvDataSet_labels

    def get_csv_dataset_parent(self):
        return self.csv_dataset_parent

    def update_target_workers(self, target_workers):
        self.target_workers = target_workers
    
    def set_filter_features_and_labels(self, filter_features_and_labels: list):
        self.filter_features_and_labels = filter_features_and_labels

    def set_pointer_to_sourcePiece_CsvDataSet(self, pointer_to_sourcePiece_CsvDataSet):
        self.pointer_to_sourcePiece_CsvDataSet = pointer_to_sourcePiece_CsvDataSet
    
    def set_pointer_to_sourcePiece_CsvDataSet_labels(self, pointer_to_sourcePiece_CsvDataSet_labels):
        self.pointer_to_sourcePiece_CsvDataSet_labels = pointer_to_sourcePiece_CsvDataSet_labels

    # --- partitioning API ---
    def set_num_of_batches(self, num_of_batches: int):
        self.num_of_batches = int(num_of_batches)

    def get_requested_num_of_batches(self):
        return self.requested_num_of_batches

    def has_custom_sample_indices(self) -> bool:
        return self.sample_indices is not None

    def set_sample_indices(self, sample_indices, partitioning_method: str):
        self.sample_indices = np.asarray(sample_indices, dtype=np.int64)
        self.partitioning_method = partitioning_method

    def get_sample_indices(self) -> np.ndarray:
        """csv row indices of this piece, in the order they are written to the piece file"""
        if self.sample_indices is not None:
            return self.sample_indices
        total_rows = self.csv_dataset_parent.get_num_of_rows() if self.csv_dataset_parent is not None else 0
        return contiguous_indices(self.starting_offset, self.num_of_batches * self.batch_size, total_rows)

    def get_num_of_samples(self) -> int:
        return int(len(self.get_sample_indices()))

    def get_partitioning_method(self):
        return self.partitioning_method

    def set_label_histogram(self, label_histogram):
        self.label_histogram = label_histogram

    def get_label_histogram(self):
        """{class: count} of this piece's rows, None when labels are continuous"""
        return self.label_histogram

    def set_phase_name(self, phase_name: str):
        self.phase_name = phase_name

    def get_phase_name(self):
        return self.phase_name

    def set_file_tag(self, file_tag: str):
        self.file_tag = file_tag

    def get_file_tag(self):
        return self.file_tag


def _is_numeric_cell(cell) -> bool:
    """True for numbers, numeric strings and empty cells (missing values are data, not headers)."""
    if cell is None:
        return True
    text = str(cell).strip()
    if text == '':
        return True
    try:
        float(text)
        return True
    except ValueError:
        return False


def csv_has_header_row(csv_path: str) -> bool:
    """
    A csv file has a header row when its first row contains a non-numeric cell.
    Nerlnet datasets are numeric (features and labels), so a header is the only
    place a non-numeric cell can appear.
    """
    first_row = pd.read_csv(csv_path, header=None, nrows=1, dtype=str, keep_default_na=False)
    if first_row.empty:
        return False
    return not all(_is_numeric_cell(cell) for cell in first_row.iloc[0].tolist())


class CsvDataSet():
    def __init__(self, csv_path, output_dir: str, batch_size, num_of_features, num_of_labels, headers_row: list, experiment_type: str = None):
        self.csv_path = csv_path
        if not str(self.csv_path).endswith('.csv'):
            raise ValueError(f"csv_path should end with '.csv': {self.csv_path}")
        if not os.path.exists(self.csv_path):
            raise FileNotFoundError(f"csv_path does not exist: {self.csv_path}")
        self.output_dir = output_dir
        self.batch_size = batch_size
        self.num_of_features = int(num_of_features)
        self.num_of_labels = int(num_of_labels)
        self.headers_row = headers_row # label names (headersNames of the experiment flow)
        # header row detection: the first row is a header when it has a non-numeric cell
        self.has_header_row = csv_has_header_row(self.csv_path)
        self.csv_header = None # column names of the csv header row (None without a header row)
        self.df = pd.read_csv(self.csv_path, header = 0 if self.has_header_row else None)
        if self.has_header_row:
            self.csv_header = [str(name).strip() for name in self.df.columns]
            self.df.columns = range(self.df.shape[1]) # the rest of the code addresses columns by index
            self.check_csv_header_labels()
        if self.df.shape[1] != (self.num_of_features + self.num_of_labels):
            raise ValueError(f"Experiment Flow JSON #Features + #Labels ({self.num_of_features} + {self.num_of_labels}) mismatched with CSV #Cols ({self.df.shape[1]}) of {self.csv_path}")
        self.experiment_type = experiment_type
        self.class_labels_cache = {} # label_columns key -> (class labels of all rows or None, class names)

    def check_csv_header_labels(self):
        """Warns when the label columns of the csv header row differ from headersNames of the experiment flow."""
        if not self.csv_header or not self.headers_row or self.num_of_labels <= 0:
            return
        csv_label_names = self.csv_header[-self.num_of_labels:]
        expected = [str(name).strip() for name in self.headers_row]
        if csv_label_names != expected:
            LOG_WARNING(f"CSV header labels {csv_label_names} of {self.csv_path} differ from experiment flow headersNames {expected} - headersNames are used")

    def get_has_header_row(self) -> bool:
        return self.has_header_row

    def get_csv_header(self):
        return self.csv_header

    def get_csv_path(self):
        return self.csv_path

    def get_batch_size(self):
        return self.batch_size
    
    def get_num_of_features(self):
        return self.num_of_features

    def get_num_of_labels(self):
        return self.num_of_labels
    
    def set_num_of_labels(self, num_of_labels):
        self.num_of_labels = num_of_labels

    def get_total_num_of_batches(self): 
        # ! Not always using the whole csv! (should be calculated by the source pieces offsets)
        return ceil(self.df.shape[0] / self.batch_size)

    def get_total_num_of_samples(self):
        # number of data rows of the csv (a header row, if present, is not counted)
        # ! Not always using the whole csv! (should be calculated by the source pieces offsets)
        return self.df.shape[0]
    
    def get_headers_row(self):
        return self.headers_row

    def get_num_of_rows(self):
        return self.df.shape[0]

    def get_label_columns_indices(self, label_columns = LABEL_COLUMNS_AUTO) -> list:
        """
        Csv column indices of the labels.
        "auto" -> the label columns known to the experiment (after the features).
        Otherwise a list of absolute column indices and/or label header names.
        """
        auto_columns = list(range(self.num_of_features, self.num_of_features + self.num_of_labels))
        if label_columns == LABEL_COLUMNS_AUTO:
            return auto_columns
        columns = []
        for col in label_columns:
            if isinstance(col, str):
                assert col in self.headers_row, f"label column {col} is not in headersNames {self.headers_row}"
                columns.append(auto_columns[self.headers_row.index(col)])
            else:
                col = int(col)
                assert 0 <= col < self.df.shape[1], f"label column index {col} is out of range"
                columns.append(col)
        return columns

    def get_class_labels(self, label_columns = LABEL_COLUMNS_AUTO):
        """
        Returns (class_labels, class_names) for ALL rows of the csv.
        class_labels is an int array (one class per row) or None when the labels are continuous.
        class_names maps class id -> label header name for one-hot labels (else None).
        """
        cache_key = str(label_columns)
        if cache_key not in self.class_labels_cache:
            columns = self.get_label_columns_indices(label_columns)
            class_labels, reason = extract_class_labels(self.df.iloc[:, columns].values, self.experiment_type)
            class_names = None
            if class_labels is not None and len(columns) > 1 and label_columns == LABEL_COLUMNS_AUTO and len(self.headers_row) == len(columns):
                class_names = list(self.headers_row) # one-hot -> class id is the header index
            if class_labels is None:
                LOG_INFO(f"Labels of {self.csv_path} are not discrete classes ({reason})")
            self.class_labels_cache[cache_key] = (class_labels, class_names)
        return self.class_labels_cache[cache_key]

    def compute_label_histogram(self, source_piece_ds_inst, label_columns = LABEL_COLUMNS_AUTO):
        """{class: count} of the rows of a source piece (None when labels are continuous)"""
        class_labels, class_names = self.get_class_labels(label_columns)
        if class_labels is None:
            return None
        return label_histogram(class_labels[source_piece_ds_inst.get_sample_indices()], class_names)

    def partition_source_pieces(self, source_pieces: list, config: PartitioningConfig) -> dict:
        """
        Distributes the rows of a phase between its source pieces by config.method.
        The pool of rows is the union of the rows the source pieces would have
        read with the contiguous split.  Every piece then receives its index
        array, truncated to a whole number of batches (sources stream whole
        batches) and its numOfBatches is updated accordingly.
        Returns a summary dict of the partition (stored on the phase).
        """
        total_rows = self.get_num_of_rows()
        ranges = [(piece.get_starting_offset(), piece.get_requested_num_of_batches() * piece.get_batch_size()) for piece in source_pieces]
        pool = phase_rows_pool(ranges, total_rows)
        class_labels = None
        if config.is_label_based():
            all_class_labels, _ = self.get_class_labels(config.label_columns)
            class_labels = None if all_class_labels is None else all_class_labels[pool]
        parts, method_used = partition_indices(pool, len(source_pieces), config, class_labels,
                                               min_samples_per_source = self.batch_size, logger = LOG_WARNING)
        dropped_rows = 0
        for piece, part in zip(source_pieces, parts):
            batch_size = piece.get_batch_size()
            num_of_batches = len(part) // batch_size
            if num_of_batches == 0:
                LOG_WARNING(f"Partitioning ({method_used}): source {piece.get_source_name()} received {len(part)} rows - less than one batch of {batch_size}")
            dropped_rows += len(part) - num_of_batches * batch_size
            piece.set_sample_indices(part[:num_of_batches * batch_size], method_used)
            piece.set_num_of_batches(num_of_batches)
        if dropped_rows:
            LOG_INFO(f"Partitioning ({method_used}): {dropped_rows} rows were dropped to keep whole batches per source")
        return {'method': config.method, 'method_used': method_used, 'config': config.to_dict(),
                'pool_size': int(len(pool)), 'dropped_rows': int(dropped_rows),
                'samples_per_source': {piece.get_source_name(): piece.get_num_of_samples() for piece in source_pieces}}

    def get_source_piece_df(self, source_piece_ds_inst: SourcePieceDS):
        """The csv rows of a source piece (legacy slicing when no custom indices are set)."""
        if source_piece_ds_inst.has_custom_sample_indices():
            return self.df.iloc[source_piece_ds_inst.get_sample_indices()]
        skip_rows = source_piece_ds_inst.get_starting_offset()
        number_of_samples = source_piece_ds_inst.get_num_of_batches() * source_piece_ds_inst.get_batch_size()
        return self.df[skip_rows:(skip_rows + number_of_samples)] # slicing creates a copy of the data

    def get_source_piece_file_path(self, source_piece_ds_inst: SourcePieceDS, phase_name : str, suffix : str = 'data'):
        file_tag = source_piece_ds_inst.get_file_tag()
        if file_tag is None: # piece was not built by the experiment flow - legacy naming
            if suffix == 'labels':
                return f'{self.output_dir}/{source_piece_ds_inst.get_source_name()}_data_labels.csv'
            return f'{self.output_dir}/{source_piece_ds_inst.get_source_name()}_data_{phase_name}.csv'
        return f'{self.output_dir}/{file_tag}_{suffix}.csv'
    
    def generate_source_piece_ds(self, source_name : str, batch_size: int, phase : str, starting_offset: int, num_of_batches: int, nerltensor_type: str):
        batch_size = int(batch_size)
        starting_offset = int(starting_offset)
        num_of_batches = int(num_of_batches)
        if batch_size <= 0:
            raise ValueError(f"source {source_name}: batch size must be positive (got {batch_size})")
        if num_of_batches < 0:
            raise ValueError(f"source {source_name}: numOfBatches must be >= 0 (got {num_of_batches})")
        if starting_offset < 0:
            raise ValueError(f"source {source_name}: startingSample must be >= 0 (got {starting_offset})")
        if phase not in (PHASE_TRAINING_STR, PHASE_PREDICTION_STR):
            raise ValueError(f"source {source_name}: phase should be either '{PHASE_TRAINING_STR}' or '{PHASE_PREDICTION_STR}' (got {phase})")
        total_samples = self.get_total_num_of_samples()
        last_sample = starting_offset + num_of_batches * batch_size # exclusive
        if last_sample > total_samples:
            raise ValueError(f"source {source_name}: startingSample ({starting_offset}) + numOfBatches ({num_of_batches}) * batchSize ({batch_size}) = {last_sample} "
                             f"exceeds the {total_samples} samples of {self.csv_path}")
        if nerltensor_type not in NERLTENSOR_TYPE_LIST:
            raise ValueError(f"source {source_name}: nerltensorType {nerltensor_type} is not one of {NERLTENSOR_TYPE_LIST}")
        return SourcePieceDS(self, source_name, batch_size, phase, starting_offset, num_of_batches, nerltensor_type, self.num_of_features, self.num_of_labels)
        
    def generate_source_piece_ds_csv_file(self, source_piece_ds_inst: SourcePieceDS, phase_type : str, phase_name : str):
        df = self.get_source_piece_df(source_piece_ds_inst)
        df_features = df.iloc[:, :int(self.get_num_of_features())]  # from 0 column to num_of_features column (bun not including num_of_features column)  
        source_piece_file_path = self.get_source_piece_file_path(source_piece_ds_inst, phase_name, 'data')
        if phase_type == PHASE_TRAINING_STR:  
            df_train = df.iloc[:, :int(self.get_num_of_features()) + int(self.get_num_of_labels())]  # from 0 column to num_of_features + num_of_labels column (bun not including num_of_features + num_of_labels column)
            with nerl_paths.atomic_write(source_piece_file_path, 'w', newline='') as csv_file: # O_EXCL|O_NOFOLLOW temp + rename
                df_train.to_csv(csv_file, index = False, header = False)
        elif phase_type == PHASE_PREDICTION_STR:
            with nerl_paths.atomic_write(source_piece_file_path, 'w', newline='') as csv_file:
                df_features.to_csv(csv_file, index = False, header = False)
        return source_piece_file_path
    
    def genrate_source_piece_ds_csv_file_labels(self, source_piece_ds_inst: SourcePieceDS, phase: str):
        if phase == PHASE_PREDICTION_STR:  # only for prediction phase
            df = self.get_source_piece_df(source_piece_ds_inst) # same rows and order as the piece data file
            df_labels = df.iloc[:, int(self.get_num_of_features()):int(self.get_num_of_features()) + int(self.get_num_of_labels())] # from num_of_features column to the end of the dataframe
            df_labels.columns = self.headers_row
            source_piece_file_path_labels = self.get_source_piece_file_path(source_piece_ds_inst, source_piece_ds_inst.get_phase_name(), 'labels')
            with nerl_paths.atomic_write(source_piece_file_path_labels, 'w', newline='') as csv_file:
                df_labels.to_csv(csv_file, index = False)
            return source_piece_file_path_labels
        return None

