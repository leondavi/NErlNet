################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Data partitioning of a dataset across the sources of an experiment phase.

Federated and collaborative learning experiments need control over how the
rows of the dataset are spread between the sources (and therefore between the
workers that consume them).  This module is pure (numpy only - no pandas, no
apiServer runtime) so it can be unit-tested and reused by other tools.

Supported methods (the "method" field of the experiment flow "partitioning"
object):

    contiguous - every source reads its own [startingSample, startingSample +
                 numOfBatches * batchSize) range of rows (legacy behaviour).
    iid        - the rows of the phase are shuffled with the seed and split
                 evenly between the sources of the phase.
    dirichlet  - label-skew non-IID.  For each class, proportions over the
                 sources are drawn from Dir(alpha) and the (shuffled) indices
                 of that class are split accordingly (Hsu et al. 2019).  Small
                 alpha -> strongly skewed, large alpha -> close to IID.
    shards     - pathological non-IID of McMahan et al. 2017: the rows are
                 sorted by label, cut into num_sources * shards_per_source
                 shards and every source receives shards_per_source random
                 shards.

All partition functions work on index arrays: they get the row indices the
phase may use and return one index array per source.
"""

import numbers
import numpy as np

# ----------------------------------------------------------------------------
# Experiment flow json fields of the "partitioning" object
# ----------------------------------------------------------------------------
EXPFLOW_PARTITIONING_FIELD = 'partitioning'
PARTITIONING_METHOD_FIELD = 'method'
PARTITIONING_ALPHA_FIELD = 'alpha'
PARTITIONING_SHARDS_PER_SOURCE_FIELD = 'shards_per_source'
PARTITIONING_LABEL_COLUMNS_FIELD = 'label_columns'
PARTITIONING_SEED_FIELD = 'seed'
PARTITIONING_APPLY_TO_FIELD = 'apply_to'
PARTITIONING_KEEP_ORDER_FIELD = 'keep_order'

PARTITION_METHOD_CONTIGUOUS = 'contiguous'
PARTITION_METHOD_IID = 'iid'
PARTITION_METHOD_DIRICHLET = 'dirichlet'
PARTITION_METHOD_SHARDS = 'shards'
PARTITION_METHODS = [PARTITION_METHOD_CONTIGUOUS, PARTITION_METHOD_IID, PARTITION_METHOD_DIRICHLET, PARTITION_METHOD_SHARDS]
LABEL_BASED_PARTITION_METHODS = [PARTITION_METHOD_DIRICHLET, PARTITION_METHOD_SHARDS]

LABEL_COLUMNS_AUTO = 'auto'

# apply_to values: which phase types inherit a top-level partitioning object
PARTITIONING_APPLY_TO_TRAINING = 'training'
PARTITIONING_APPLY_TO_ALL = 'all'
PARTITIONING_APPLY_TO_OPTIONS = [PARTITIONING_APPLY_TO_TRAINING, PARTITIONING_APPLY_TO_ALL]

DEFAULT_DIRICHLET_ALPHA = 0.5
DEFAULT_SHARDS_PER_SOURCE = 2

# Experiment types for which labels are never treated as classes
CONTINUOUS_EXPERIMENT_TYPES = ['regression', 'autoencoder', 'aec', 'ae']


class PartitioningConfig():
    """
    Parsed and validated "partitioning" object of an experiment flow json.

    Json schema (every field is optional):
        {
          "method": "contiguous" | "iid" | "dirichlet" | "shards",   (default contiguous)
          "alpha": 0.5,                    (dirichlet concentration, > 0)
          "shards_per_source": 2,          (shards method, integer >= 1)
          "label_columns": "auto" | [int column index | str label header, ...],
          "seed": 7,                       (integer; drawn randomly and recorded when absent)
          "apply_to": "training" | "all",  (top-level only: which phase types inherit it)
          "keep_order": false              (true: each source keeps rows in csv order)
        }
    """
    def __init__(self, method: str = PARTITION_METHOD_CONTIGUOUS, alpha: float = DEFAULT_DIRICHLET_ALPHA,
                 shards_per_source: int = DEFAULT_SHARDS_PER_SOURCE, label_columns = LABEL_COLUMNS_AUTO,
                 seed = None, apply_to: str = PARTITIONING_APPLY_TO_TRAINING, keep_order: bool = False):
        self.method = str(method).strip().lower()
        assert self.method in PARTITION_METHODS, f"partitioning method {method} is not one of {PARTITION_METHODS}"
        self.alpha = float(alpha)
        assert self.alpha > 0, "partitioning alpha must be positive"
        self.shards_per_source = int(shards_per_source)
        assert self.shards_per_source >= 1, "partitioning shards_per_source must be >= 1"
        self.label_columns = self._parse_label_columns(label_columns)
        if seed is None and self.method != PARTITION_METHOD_CONTIGUOUS:
            # record a concrete seed so the run can be reproduced later
            seed = int(np.random.SeedSequence().entropy % (2 ** 31))
        self.seed = None if seed is None else int(seed)
        self.apply_to = str(apply_to).strip().lower()
        assert self.apply_to in PARTITIONING_APPLY_TO_OPTIONS, f"partitioning apply_to must be one of {PARTITIONING_APPLY_TO_OPTIONS}"
        self.keep_order = bool(keep_order)

    @staticmethod
    def _parse_label_columns(label_columns):
        if label_columns is None:
            return LABEL_COLUMNS_AUTO
        if isinstance(label_columns, str):
            if label_columns.strip().lower() == LABEL_COLUMNS_AUTO:
                return LABEL_COLUMNS_AUTO
            # comma separated string of names / indices
            label_columns = [col.strip() for col in label_columns.split(',') if col.strip()]
        if isinstance(label_columns, (numbers.Integral,)):
            label_columns = [label_columns]
        parsed = []
        for col in label_columns:
            if isinstance(col, str) and col.lstrip('-').isdigit():
                col = int(col)
            parsed.append(col)
        assert len(parsed) > 0, "partitioning label_columns is empty"
        return parsed

    @staticmethod
    def from_dict(partitioning_dict):
        """Builds a config from a json dict (None or {} -> contiguous)."""
        if partitioning_dict is None:
            return PartitioningConfig()
        if isinstance(partitioning_dict, str):  # shortcut: "partitioning": "iid"
            partitioning_dict = {PARTITIONING_METHOD_FIELD: partitioning_dict}
        assert isinstance(partitioning_dict, dict), "partitioning field must be a json object"
        return PartitioningConfig(
            method = partitioning_dict.get(PARTITIONING_METHOD_FIELD, PARTITION_METHOD_CONTIGUOUS),
            alpha = partitioning_dict.get(PARTITIONING_ALPHA_FIELD, DEFAULT_DIRICHLET_ALPHA),
            shards_per_source = partitioning_dict.get(PARTITIONING_SHARDS_PER_SOURCE_FIELD, DEFAULT_SHARDS_PER_SOURCE),
            label_columns = partitioning_dict.get(PARTITIONING_LABEL_COLUMNS_FIELD, LABEL_COLUMNS_AUTO),
            seed = partitioning_dict.get(PARTITIONING_SEED_FIELD, None),
            apply_to = partitioning_dict.get(PARTITIONING_APPLY_TO_FIELD, PARTITIONING_APPLY_TO_TRAINING),
            keep_order = partitioning_dict.get(PARTITIONING_KEEP_ORDER_FIELD, False))

    def is_contiguous(self) -> bool:
        return self.method == PARTITION_METHOD_CONTIGUOUS

    def is_label_based(self) -> bool:
        return self.method in LABEL_BASED_PARTITION_METHODS

    def to_dict(self) -> dict:
        return {PARTITIONING_METHOD_FIELD: self.method,
                PARTITIONING_ALPHA_FIELD: self.alpha,
                PARTITIONING_SHARDS_PER_SOURCE_FIELD: self.shards_per_source,
                PARTITIONING_LABEL_COLUMNS_FIELD: self.label_columns,
                PARTITIONING_SEED_FIELD: self.seed,
                PARTITIONING_APPLY_TO_FIELD: self.apply_to,
                PARTITIONING_KEEP_ORDER_FIELD: self.keep_order}

    def __repr__(self):
        return f"PartitioningConfig({self.to_dict()})"


def resolve_phase_partitioning(top_level_raw, phase_raw, phase_type: str) -> PartitioningConfig:
    """
    Resolves the partitioning of a single phase.

    - phase_raw (the phase's own "partitioning" object) wins: its fields
      override the fields of the top-level object (missing fields are
      inherited from the top-level object).
    - Without a phase object, the top-level object applies to training phases,
      and to prediction phases only when its "apply_to" is "all".
    - Without both -> contiguous (legacy behaviour).
    """
    if isinstance(top_level_raw, str):
        top_level_raw = {PARTITIONING_METHOD_FIELD: top_level_raw}
    if isinstance(phase_raw, str):
        phase_raw = {PARTITIONING_METHOD_FIELD: phase_raw}
    if phase_raw is not None:
        merged = dict(top_level_raw) if top_level_raw else {}
        merged.update(phase_raw)
        return PartitioningConfig.from_dict(merged)
    if top_level_raw:
        top_level_config = PartitioningConfig.from_dict(top_level_raw)
        if top_level_config.apply_to == PARTITIONING_APPLY_TO_ALL or phase_type == 'training':
            return top_level_config
    return PartitioningConfig()


# ----------------------------------------------------------------------------
# Labels helpers
# ----------------------------------------------------------------------------
def extract_class_labels(label_matrix, experiment_type: str = None):
    """
    Converts the raw label columns of a dataset to one integer class per row.

    label_matrix: array-like of shape (num_rows,) or (num_rows, num_label_columns)
    Returns (class_labels, reason):
        class_labels - np.ndarray of int64 class ids, or None when the labels
                       are continuous (regression / autoencoder targets)
        reason       - short human readable explanation (for logs)
    Rules:
        * multi-column one-hot / multi-hot (all values 0/1) -> argmax
        * multi-column soft labels of a classification experiment -> argmax
        * single integer valued column -> the value is the class
        * anything else -> continuous (None)
    """
    if experiment_type is not None and str(experiment_type).strip().lower() in CONTINUOUS_EXPERIMENT_TYPES:
        return None, f"experiment type {experiment_type} has continuous targets"
    labels = np.asarray(label_matrix)
    if labels.ndim == 1:
        labels = labels.reshape(-1, 1)
    if labels.ndim != 2 or labels.shape[1] == 0:
        return None, "no label columns"
    if labels.shape[0] == 0:
        return np.zeros(0, dtype=np.int64), "empty"
    try:
        labels = labels.astype(np.float64)
    except (TypeError, ValueError):
        # non numeric labels (strings) -> categorical classes
        _, inverse = np.unique(labels[:, 0].astype(str), return_inverse=True)
        return inverse.astype(np.int64), "categorical string labels"
    if np.isnan(labels).any():
        return None, "labels contain NaN values"
    is_classification = experiment_type is not None and str(experiment_type).strip().lower() == 'classification'
    if labels.shape[1] > 1:
        binary = np.isin(labels, (0.0, 1.0)).all()
        if binary or is_classification:
            return np.argmax(labels, axis=1).astype(np.int64), "argmax of multi-column labels"
        return None, "multi-column continuous labels"
    column = labels[:, 0]
    if np.all(np.equal(np.mod(column, 1), 0)):
        return column.astype(np.int64), "integer label column"
    return None, "continuous label column"


def label_histogram(class_labels, class_names = None) -> dict:
    """
    Returns an ordered {class: count} dict of the given class labels.
    class_names (optional) maps class id -> display name (list or dict).
    """
    histogram = {}
    if class_labels is None:
        return histogram
    classes, counts = np.unique(np.asarray(class_labels), return_counts=True)
    for class_id, count in zip(classes.tolist(), counts.tolist()):
        key = class_id
        if class_names is not None:
            try:
                key = class_names[class_id]
            except (IndexError, KeyError, TypeError):
                key = class_id
        histogram[key] = int(count)
    return histogram


# ----------------------------------------------------------------------------
# Pool of rows of a phase
# ----------------------------------------------------------------------------
def contiguous_indices(starting_offset: int, num_of_samples: int, total_rows: int) -> np.ndarray:
    """
    Row indices of the legacy contiguous split of a single source piece.
    Equivalent to df[starting_offset : starting_offset + num_of_samples]
    (python slicing semantics - clipped to the number of rows).
    """
    return np.arange(total_rows, dtype=np.int64)[int(starting_offset):int(starting_offset) + int(num_of_samples)]


def phase_rows_pool(ranges, total_rows: int) -> np.ndarray:
    """
    The rows the phase would have used with the contiguous split: the sorted
    union (without duplicates) of each (starting_offset, num_of_samples) range.
    """
    pool_parts = [contiguous_indices(start, num, total_rows) for start, num in ranges]
    if not pool_parts:
        return np.zeros(0, dtype=np.int64)
    return np.unique(np.concatenate(pool_parts)).astype(np.int64)


# ----------------------------------------------------------------------------
# Partition functions - each returns a list (len num_sources) of index arrays
# ----------------------------------------------------------------------------
def _as_index_array(indices) -> np.ndarray:
    return np.asarray(indices, dtype=np.int64).reshape(-1)


def partition_iid(indices, num_sources: int, rng: np.random.Generator) -> list:
    """Shuffles the indices and splits them into num_sources near equal parts."""
    assert num_sources >= 1, "num_sources must be >= 1"
    indices = _as_index_array(indices)
    shuffled = indices[rng.permutation(len(indices))]
    return [part.copy() for part in np.array_split(shuffled, num_sources)]


def _ensure_min_samples(parts: list, min_samples: int, rng: np.random.Generator) -> list:
    """
    Moves random samples from the largest parts to parts that hold fewer than
    min_samples samples (when the total allows it).  Deterministic for a given rng.
    """
    num_sources = len(parts)
    total = sum(len(part) for part in parts)
    target = min(int(min_samples), total // num_sources) if num_sources else 0
    if target <= 0:
        return parts
    parts = [np.asarray(part, dtype=np.int64) for part in parts]
    while True:
        sizes = np.array([len(part) for part in parts])
        deficient = np.flatnonzero(sizes < target)
        if len(deficient) == 0:
            return parts
        receiver = int(deficient[0])
        donor = int(np.argmax(sizes))
        spare = sizes[donor] - target
        need = target - sizes[receiver]
        move = int(min(need, spare))
        if move <= 0:  # cannot happen since target <= total // num_sources
            return parts
        donor_positions = rng.choice(sizes[donor], size=move, replace=False)
        mask = np.zeros(sizes[donor], dtype=bool)
        mask[donor_positions] = True
        parts[receiver] = np.concatenate([parts[receiver], parts[donor][mask]])
        parts[donor] = parts[donor][~mask]


def partition_dirichlet(indices, class_labels, num_sources: int, alpha: float, rng: np.random.Generator, min_samples_per_source: int = 1) -> list:
    """
    Label-skew non-IID partition (Hsu et al. 2019, "Measuring the effects of
    non-identical data distribution for federated visual classification").
    For every class c: p_c ~ Dir(alpha * 1_num_sources) and the shuffled
    indices of c are split between the sources by p_c.
    Every source receives at least min_samples_per_source samples when the
    total number of samples allows it.
    class_labels must align with indices (class_labels[i] is the class of indices[i]).
    """
    assert num_sources >= 1, "num_sources must be >= 1"
    assert alpha > 0, "alpha must be positive"
    indices = _as_index_array(indices)
    class_labels = np.asarray(class_labels).reshape(-1)
    assert len(indices) == len(class_labels), "indices and class_labels must have the same length"
    parts_lists = [[] for _ in range(num_sources)]
    for class_id in np.unique(class_labels):
        class_indices = indices[class_labels == class_id]
        class_indices = class_indices[rng.permutation(len(class_indices))]
        proportions = rng.dirichlet(np.full(num_sources, float(alpha)))
        cut_points = (np.cumsum(proportions) * len(class_indices)).astype(np.int64)[:-1]
        for source_index, split in enumerate(np.split(class_indices, cut_points)):
            parts_lists[source_index].append(split)
    parts = [np.concatenate(part_list) if part_list else np.zeros(0, dtype=np.int64) for part_list in parts_lists]
    parts = _ensure_min_samples(parts, min_samples_per_source, rng)
    # shuffle inside each source so classes are interleaved in the source stream
    return [part[rng.permutation(len(part))] for part in parts]


def partition_shards(indices, class_labels, num_sources: int, shards_per_source: int, rng: np.random.Generator) -> list:
    """
    Pathological non-IID partition (McMahan et al. 2017, FedAvg paper): sort by
    label, cut into num_sources * shards_per_source shards and give every source
    shards_per_source random shards.
    """
    assert num_sources >= 1, "num_sources must be >= 1"
    assert shards_per_source >= 1, "shards_per_source must be >= 1"
    indices = _as_index_array(indices)
    class_labels = np.asarray(class_labels).reshape(-1)
    assert len(indices) == len(class_labels), "indices and class_labels must have the same length"
    # random order inside each class, then a stable sort by label
    shuffle = rng.permutation(len(indices))
    order = shuffle[np.argsort(class_labels[shuffle], kind='stable')]
    sorted_indices = indices[order]
    num_shards = num_sources * shards_per_source
    shards = np.array_split(sorted_indices, num_shards)
    shards_permutation = rng.permutation(num_shards)
    parts = []
    for source_index in range(num_sources):
        source_shards = shards_permutation[source_index * shards_per_source:(source_index + 1) * shards_per_source]
        part = np.concatenate([shards[shard_index] for shard_index in source_shards])
        parts.append(part[rng.permutation(len(part))])
    return parts


def partition_indices(indices, num_sources: int, config: PartitioningConfig, class_labels = None,
                      min_samples_per_source: int = 1, logger = None):
    """
    Dispatches to the partition function of config.method.

    indices      - the rows the phase may use (see phase_rows_pool)
    class_labels - integer class per entry of indices (None for continuous
                   labels: dirichlet/shards then fall back to iid with a warning)
    Returns (parts, method_used) where parts is a list of num_sources index arrays.
    For "contiguous" the pool is split in order (no shuffling) - the experiment
    flow keeps the true legacy split by not calling the partitioner at all.
    """
    indices = _as_index_array(indices)
    method = config.method
    rng = np.random.default_rng(config.seed)
    if method in LABEL_BASED_PARTITION_METHODS and class_labels is None:
        if logger is not None:
            logger(f"partitioning method {method} needs discrete class labels - labels are continuous, falling back to iid")
        method = PARTITION_METHOD_IID
    if method == PARTITION_METHOD_CONTIGUOUS:
        parts = [part.copy() for part in np.array_split(indices, num_sources)]
    elif method == PARTITION_METHOD_IID:
        parts = partition_iid(indices, num_sources, rng)
    elif method == PARTITION_METHOD_DIRICHLET:
        parts = partition_dirichlet(indices, class_labels, num_sources, config.alpha, rng, min_samples_per_source)
    elif method == PARTITION_METHOD_SHARDS:
        num_classes = len(np.unique(np.asarray(class_labels)))
        if logger is not None and num_classes < config.shards_per_source:
            logger(f"shards partitioning: only {num_classes} classes for {config.shards_per_source} shards per source")
        parts = partition_shards(indices, class_labels, num_sources, config.shards_per_source, rng)
    else:
        raise ValueError(f"unknown partitioning method {method}")
    if config.keep_order:
        parts = [np.sort(part) for part in parts]
    return parts, method
