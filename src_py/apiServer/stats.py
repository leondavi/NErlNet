from collections import OrderedDict
import comm
from sklearn import metrics
from IPython.display import display
import matplotlib.pyplot as plt
from nerl_plot import show_figure
from datetime import datetime
from pathlib import Path
import os
import nerl_paths
from experiment_phase import *
from nerlFLDB import NerlFLDB
from nerlGossipDB import NerlGossipDB
import globalVars as globe
from logger import *
from definitions import *
import pandas as pd
import numpy as np
import seaborn as sns
sns.set_theme()
MIN_LOSS_BASELINE_FILENAME = "min_loss_dict.json"
MODEL_PERFORMANCE_FILENAME = "model_perf.csv"

MATRIX_DISP_SCALING = 5
DEFAULT_LOSS_SMOOTHING_WINDOW = 5 # batches averaged by get_loss_ts(smoothing=True)

# Per-link statistics reported by the sending entity (transport): link.<peer>.<stat>
LINK_STATS_PREFIX = "link."
# down / down_events: link health (1 while the link is considered down, transitions to down);
# dropped_head / dropped_stale: router QoS drops (dropPolicy "head", maxQueueDelayMs);
# detoured: items handed to a loop-free alternate by router failover (docs/Routing.md)
LINK_STATS_NAMES = ["msgs_sent", "bytes_sent", "dropped_loss", "dropped_queue", "failed", "retries",
                    "queue_max", "send_us_total", "emu_delay_us_total",
                    "down", "down_events", "dropped_head", "dropped_stale", "detoured"]
LINK_STATS_COLUMNS = ["entity", "peer"] + LINK_STATS_NAMES

# Router statistics (router policies, docs/Routing.md): router.<stat> in the forwarding entity;
# ttl_expired is reported without the prefix (frames dropped because their TTL ran out)
ROUTER_STATS_PREFIX = "router."
ROUTER_STATS_NAMES = ["policy", "forwarded", "no_route", "ttl_expired", "detours", "detour_dropped",
                      "failover_coverage_pct"]
ROUTER_STATS_UNPREFIXED = ["ttl_expired"]
ROUTER_STATS_COLUMNS = ["entity"] + ROUTER_STATS_NAMES
# Per-destination route statistics: route.<dest>.<hop> = messages forwarded to dest through hop
ROUTE_STATS_PREFIX = "route."
ROUTE_STATS_COLUMNS = ["entity", "dest", "hop", "messages"]


def recieved_batches_key(phase_name, source_name, worker_name):
    """Key of get_recieved_batches / get_missed_batches dictionaries"""
    return f"phase:{phase_name},{source_name}->{worker_name}"


def result_workers_names_of(source_piece_inst, workers_model_db_list) -> list:
    """
    Workers whose results of a source piece are evaluated: its target workers and every worker
    that reported a result of the source in this phase without being a target - the fuser of a
    fusion collaboration reports the fused prediction of the members' batches under their source.
    """
    targets = target_workers_names_of(source_piece_inst)
    source_name = source_piece_inst.get_source_name()
    reporters = [worker_db.get_worker_name() for worker_db in workers_model_db_list
                 if worker_db.get_worker_name() not in targets and _reported_source(worker_db, source_name)]
    return targets + reporters


def _reported_source(worker_db, source_name) -> bool:
    """True when the worker has a result of the source (O(1) with WorkerModelDB.has_source)."""
    has_source = getattr(worker_db, "has_source", None)
    if callable(has_source):
        return has_source(source_name)
    return any(key[0] == source_name for key in getattr(worker_db, "batches_dict", {}))


def target_workers_names_of(source_piece_inst) -> list:
    """Target workers of a source piece ("w1,w2" string or list) as a list of names"""
    target_workers = source_piece_inst.get_target_workers()
    if target_workers is None:
        return []
    if isinstance(target_workers, str):
        return [name.strip() for name in target_workers.split(',') if name.strip()]
    return [str(name).strip() for name in target_workers]


def _numeric_or_text(value):
    """(0, number) for numeric values / numeric strings, (1, text) otherwise - a total sort key"""
    try:
        return (0, float(value))
    except (TypeError, ValueError):
        return (1, str(value))


def _batch_order_key(batch_db):
    """Batches by timestamp (numerically: timestamps arrive as strings), then source and batch id"""
    return (_numeric_or_text(batch_db.batch_timestamp), str(batch_db.get_source_name()), _numeric_or_text(batch_db.get_batch_id()))


def predicted_classes_mask(predict_values) -> np.ndarray:
    """
    (samples, classes) boolean mask of the predicted classes: the arg max of each row,
    every tied class on a tie; a row whose predictions are all NaN predicts no class.
    """
    values = np.asarray(predict_values, dtype=float)
    if values.ndim != 2 or values.shape[1] == 0:
        return np.zeros(values.shape if values.ndim == 2 else (len(values), 0), dtype=bool)
    finite = np.where(np.isnan(values), -np.inf, values)
    row_max = finite.max(axis=1, keepdims=True)
    return (finite == row_max) & ~np.isnan(values)


def actual_class_indices(label_values) -> np.ndarray:
    """
    Class index of each sample of one-hot (single label) label rows: the arg max of the row,
    -1 when the row has no class (all its values are equal, e.g. all zeros, or all NaN).
    """
    values = np.asarray(label_values, dtype=float)
    if values.ndim != 2 or values.shape[1] == 0:
        return np.full(len(values), -1, dtype=int)
    finite = np.where(np.isnan(values), -np.inf, values)
    indices = finite.argmax(axis=1)
    has_class = finite.max(axis=1) > np.where(np.isnan(values), np.inf, values).min(axis=1)
    if values.shape[1] == 1:
        has_class = ~np.isnan(values[:, 0])
    return np.where(has_class, indices, -1)


def binary_confusion_matrix(actual, predicted) -> np.ndarray:
    """
    [[TN, FP], [FN, TP]] (int64) of 0/1 actual / predicted labels: the same matrix as
    sklearn.metrics.confusion_matrix(actual, predicted, labels=[0, 1]) (samples with a label
    other than 0 / 1 are left out), counted with one bincount instead of sklearn's validation
    and label encoding (get_confusion_matrices builds one matrix per source, worker and class).
    """
    actual = np.asarray(actual).astype(np.int64, copy=False).ravel()
    predicted = np.asarray(predicted).astype(np.int64, copy=False).ravel()
    if actual.shape != predicted.shape:
        raise ValueError(f"{actual.size} actual labels and {predicted.size} predicted labels")
    valid = ((actual == 0) | (actual == 1)) & ((predicted == 0) | (predicted == 1))
    if not valid.all():
        actual, predicted = actual[valid], predicted[valid]
    return np.bincount(actual * 2 + predicted, minlength=4).astype(np.int64, copy=False).reshape(2, 2)


def binary_rates(tn: int, fp: int, fn: int, tp: int) -> tuple:
    """
    (precision, recall, true negative rate, balanced accuracy) of a 2x2 matrix with
    scikit-learn's conventions: a rate with a zero denominator is 0 (zero_division=0) and
    the balanced accuracy averages the recall of the classes present in the labels only
    (balanced_accuracy_score): a class absent from the labels and never predicted scores 1.
    """
    ppv = tp / (tp + fp) if (tp + fp) > 0 else 0
    tpr = tp / (tp + fn) if (tp + fn) > 0 else 0
    tnr = tn / (tn + fp) if (tn + fp) > 0 else 0
    present_rates = [rate for rate, count in ((tpr, tp + fn), (tnr, tn + fp)) if count > 0]
    bacc = sum(present_rates) / len(present_rates) if present_rates else 0
    return ppv, tpr, tnr, bacc


def accuracy_per_worker(confusion_matrix_worker_dict: dict) -> OrderedDict:
    """
    {worker: share of correctly classified samples} from the per-class matrices
    {(worker, class): [[TN, FP], [FN, TP]]} of get_confusion_matrices().
    One class (binary): (TP + TN) / N.  Several classes (single label): every sample with a
    class is a positive of exactly one class, so the accuracy is sum(TP) / sum(TP + FN)
    (a sample whose tied predictions include its class counts as correct).
    The mean of the per-class "Accuracy" column is a one-vs-rest score: it overstates a
    multi-class accuracy.  Workers without samples are NaN.
    """
    per_worker = OrderedDict()
    for (worker_name, _class_name), matrix in confusion_matrix_worker_dict.items():
        per_worker.setdefault(worker_name, []).append(np.asarray(matrix))
    accuracy = OrderedDict()
    for worker_name, matrices in per_worker.items():
        if any(matrix.shape != (2, 2) for matrix in matrices):
            accuracy[worker_name] = np.nan
            continue
        if len(matrices) == 1:
            tn, fp, fn, tp = (int(value) for value in matrices[0].ravel())
            correct, total = tp + tn, tn + fp + fn + tp
        else:
            correct = sum(int(matrix[1][1]) for matrix in matrices)
            total = sum(int(matrix[1][1]) + int(matrix[1][0]) for matrix in matrices)
        accuracy[worker_name] = correct / total if total > 0 else np.nan
    return accuracy


def _link_stat_value(value):
    """Link statistics are counters; numeric strings are accepted"""
    if isinstance(value, (int, float, np.integer, np.floating)) and not isinstance(value, bool):
        return value
    text = str(value).strip()
    try:
        return int(text)
    except ValueError:
        return float(text)


def parse_link_stats(entities_stats: dict) -> pd.DataFrame:
    """
    Per-link statistics from the statistics dictionaries of the entities
    ({entity_name: {stat_key: value}}).  The transport reports them in the
    sending entity as link.<peer>.<stat> (stat in LINK_STATS_NAMES).
    Returns a DataFrame with one row per (entity, peer) and the columns
    LINK_STATS_COLUMNS (unknown stats are added as extra columns, missing ones are 0).
    """
    rows = OrderedDict()
    extra_stats = []
    for entity_name, stats_dict in (entities_stats or {}).items():
        if not isinstance(stats_dict, dict):
            continue
        for key, value in stats_dict.items():
            if not isinstance(key, str) or not key.startswith(LINK_STATS_PREFIX):
                continue
            peer, sep, stat_name = key[len(LINK_STATS_PREFIX):].rpartition('.')
            if not sep or not peer or not stat_name:
                LOG_WARNING(f"Ignoring malformed link statistic {key} of {entity_name}")
                continue
            try:
                stat_value = _link_stat_value(value)
            except ValueError:
                LOG_WARNING(f"Ignoring non numeric link statistic {key}={value!r} of {entity_name}")
                continue
            row = rows.setdefault((str(entity_name), peer), OrderedDict(entity=str(entity_name), peer=peer))
            row[stat_name] = stat_value
            if stat_name not in LINK_STATS_NAMES and stat_name not in extra_stats:
                extra_stats.append(stat_name)
    columns = LINK_STATS_COLUMNS + extra_stats
    df = pd.DataFrame(list(rows.values()), columns=columns)
    stat_columns = columns[2:]
    df[stat_columns] = df[stat_columns].fillna(0)
    return df.sort_values(["entity", "peer"]).reset_index(drop=True)


def parse_router_stats(entities_stats: dict) -> pd.DataFrame:
    """
    Router statistics from the statistics dictionaries of the entities
    ({entity_name: {stat_key: value}}): router.<stat> keys (stat in
    ROUTER_STATS_NAMES, plus the unprefixed ttl_expired counter).  One row per
    entity that reports at least one router.* key, columns ROUTER_STATS_COLUMNS
    (unknown router.* stats are added as extra columns, missing ones are 0).
    """
    rows = OrderedDict()
    extra_stats = []
    for entity_name, stats_dict in (entities_stats or {}).items():
        if not isinstance(stats_dict, dict):
            continue
        row = OrderedDict(entity=str(entity_name))
        has_router_stats = False
        for key, value in stats_dict.items():
            if not isinstance(key, str):
                continue
            if key.startswith(ROUTER_STATS_PREFIX):
                stat_name = key[len(ROUTER_STATS_PREFIX):]
                has_router_stats = True
            elif key in ROUTER_STATS_UNPREFIXED:
                stat_name = key
            else:
                continue
            if not stat_name:
                LOG_WARNING(f"Ignoring malformed router statistic {key} of {entity_name}")
                continue
            try:
                row[stat_name] = _link_stat_value(value)
            except ValueError:
                LOG_WARNING(f"Ignoring non numeric router statistic {key}={value!r} of {entity_name}")
                continue
            if stat_name not in ROUTER_STATS_NAMES and stat_name not in extra_stats:
                extra_stats.append(stat_name)
        if has_router_stats:
            rows[str(entity_name)] = row
    columns = ROUTER_STATS_COLUMNS + extra_stats
    df = pd.DataFrame(list(rows.values()), columns=columns)
    df[columns[1:]] = df[columns[1:]].fillna(0)
    return df.sort_values(["entity"]).reset_index(drop=True)


def parse_route_stats(entities_stats: dict) -> pd.DataFrame:
    """
    Per-destination route statistics: route.<dest>.<hop> keys (messages the
    entity forwarded towards dest through the next hop hop; kept when
    nerlnetSettings.routing.routeStats is true or the router policy is not 0).
    One row per (entity, dest, hop), columns ROUTE_STATS_COLUMNS, sorted.
    With ECMP every destination of a router has one row (one fixed next hop).
    """
    rows = []
    for entity_name, stats_dict in (entities_stats or {}).items():
        if not isinstance(stats_dict, dict):
            continue
        for key, value in stats_dict.items():
            if not isinstance(key, str) or not key.startswith(ROUTE_STATS_PREFIX):
                continue
            dest, sep, hop = key[len(ROUTE_STATS_PREFIX):].rpartition('.')
            if not sep or not dest or not hop:
                LOG_WARNING(f"Ignoring malformed route statistic {key} of {entity_name}")
                continue
            try:
                rows.append([str(entity_name), dest, hop, _link_stat_value(value)])
            except ValueError:
                LOG_WARNING(f"Ignoring non numeric route statistic {key}={value!r} of {entity_name}")
    df = pd.DataFrame(rows, columns=ROUTE_STATS_COLUMNS)
    return df.sort_values(["entity", "dest", "hop"]).reset_index(drop=True)


class Stats():

    def __init__(self, experiment_phase: ExperimentPhase):
        self.experiment_phase = experiment_phase
        self.nerl_model_db = self.experiment_phase.get_nerl_model_db()
        self.nerl_comm_db = self.experiment_phase.get_nerl_comm_db()
        self.nerl_perf_db = self.experiment_phase.get_nerl_perf_db()
        self.phase = self.experiment_phase.get_phase_type()
        self.name = self.experiment_phase.get_experiment_name()
        self.net_comps = self.experiment_phase.get_network_components()
        self.workers_list = self.net_comps.get_workers_list()
        self.freq = self.net_comps.get_freq()
        self.batch_size = self.net_comps.get_batch_size()
        self.num_of_sources = self.net_comps.get_num_of_sources()
        self.sources_epochs_dict = self.net_comps.get_source_epochs_dict()
        self.loss_ts_pd = None
        self.missed_batches_warning_msg = False
        self.experiment_flow_type = self.experiment_phase.get_experiment_flow_type()
        if (self.phase == PHASE_PREDICTION_STR):
            for source_piece_inst in self.experiment_phase.get_sources_pieces():
                csv_dataset_inst = source_piece_inst.get_csv_dataset_parent()   # get the csv dataset instance (csv_dataset_db.py)
                source_piece_csv_labels_file = csv_dataset_inst.genrate_source_piece_ds_csv_file_labels(source_piece_inst, self.phase)  #return the path of the csv file that contains the source piece labels data
                source_piece_inst.set_pointer_to_sourcePiece_CsvDataSet_labels(source_piece_csv_labels_file)
            self.headers_list = csv_dataset_inst.get_headers_row()

        # below the runtime root the directories are private (0700) and validated - see nerl_paths.py
        nerl_paths.ensure_dir(os.path.join(EXPERIMENT_RESULTS_PATH, self.experiment_phase.get_experiment_flow_name()))
        nerl_paths.ensure_dir(os.path.join(EXPERIMENT_RESULTS_PATH, self.experiment_phase.get_phase_type(), self.experiment_phase.get_experiment_flow_name()))
        self.exp_path = f'{self.experiment_phase.get_experiment_flow_name()}_{self.name}_{self.phase}_{datetime.now().strftime("%Y_%m_%d_%H_%M_%S")}'

    def get_phase(self):
        return self.phase
    
    def get_name(self):
        return self.name
    
       # TODO 
    def get_loss_foh_missing(self , plot : bool = False , saveToFile : bool = False): # foh = first order hold - do avg between the existing points
        assert self.phase == PHASE_TRAINING_STR, "This function is only available for training phase"
        pass

    #TODO Implement this function
    def get_loss_by_source(self , plot : bool = False , saveToFile : bool = False): 
        """
        Returns a dictionary of {source : DataFrame[BatchID,'w1','w2'...'wn']} for each source in the experiment.
        """
        pass

    def get_loss_ts(self , plot : bool = False , saveToFile : bool = False, smoothing : bool = False, log_plot : bool = False, smoothing_window : int = DEFAULT_LOSS_SMOOTHING_WINDOW): 
        """
        Returns a DataFrame of the loss values of each worker (one column per worker, one row per batch).
        Workers with fewer batches are padded with NaN (a worker without batches is an all NaN column).
        use plot=True to plot the loss function.
        smoothing=True returns (and plots) the rolling mean over smoothing_window batches;
        the raw values stay available in self.loss_ts_pd.
        """
        assert self.phase == PHASE_TRAINING_STR, "This function is only available for training phase"
        loss_dict = {}
        workers_model_db_list = self.nerl_model_db.get_workers_model_db_list()
        workers_names = [worker_model_db.get_worker_name() for worker_model_db in workers_model_db_list]
        num_of_workers = len(workers_model_db_list)
        for worker_db in workers_model_db_list:
            worker_name = worker_db.get_worker_name()
            # every batch in timestamp order; a dict keyed by timestamp (get_batches_ts_tensor_data_dict)
            # would keep only one of the batches that share a timestamp (e.g. two sources feeding one worker)
            batches = sorted(worker_db.get_batches_dict().values(), key=_batch_order_key)
            loss_dict[worker_name] = [batch_db.get_tensor_data() for batch_db in batches]
            
        # Convert NumPy arrays to floats
        for worker_name in loss_dict:
            flattened = []
            for item in loss_dict[worker_name]:
                if isinstance(item, np.ndarray):
                    # Flatten the array and extract all scalar values
                    flattened.extend(item.flatten().tolist())
                elif isinstance(item, (list, tuple)):
                    # If it's a nested structure, recursively flatten
                    for subitem in item:
                        if isinstance(subitem, np.ndarray):
                            flattened.extend(subitem.flatten().tolist())
                        else:
                            flattened.append(float(subitem))
                else:
                    flattened.append(float(item))
            loss_dict[worker_name] = flattened

        max_batches = max((len(values) for values in loss_dict.values()), default=0)
        for worker_name in loss_dict: # pad with NaN (not None) to keep float columns
            loss_dict[worker_name] = loss_dict[worker_name] + [np.nan] * (max_batches - len(loss_dict[worker_name]))

        df = pd.DataFrame(loss_dict, dtype=float)
        self.loss_ts_pd = df

        if smoothing:
            df = self.smooth_loss_df(df, smoothing_window)
        
        if plot:
            sns.set(style="whitegrid")
            plt.figure(figsize=(12, 8))
            plt.gca().set_facecolor('lightblue')  # Set the background color to light blue
            
            # Customize the grid lines to be black
            plt.grid(color='black', linestyle='-', linewidth=0.5)
            
            sns.lineplot(data=df)
            plt.xlabel('Batch Num.')
            plt.ylabel('Loss Value')
            if log_plot:
                plt.yscale('log')
                plt.xscale('log')
            plt.title(f'Training Loss Function of ({self.experiment_phase.get_name()})')

            # Move legend outside of the plot
            plt.legend(title="Worker", loc='center left', bbox_to_anchor=(1, 0.5), ncol=1)
            
            if saveToFile:
                plt.savefig('training_loss_function.png', bbox_inches='tight')

            if log_plot:
                plt.yscale('log')
            
            show_figure()
        return df

    @staticmethod
    def smooth_loss_df(df : pd.DataFrame, smoothing_window : int = DEFAULT_LOSS_SMOOTHING_WINDOW) -> pd.DataFrame:
        """
        Rolling mean of each column over smoothing_window rows (non recursive).
        NaN padding of shorter columns is kept as NaN.
        """
        smoothing_window = int(smoothing_window)
        if smoothing_window < 1:
            raise ValueError(f"smoothing_window must be >= 1, got {smoothing_window}")
        smoothed = df.rolling(window=smoothing_window, min_periods=1).mean()
        return smoothed.where(df.notna())

    def get_min_loss(self , plot : bool = False , saveToFile : bool = False): # Todo change it
        """
        Returns a dictionary of {worker : min loss} for each worker in the experiment.
        use plot=True to plot the min loss of each worker.
        """
        min_loss_dict = OrderedDict()
        if self.loss_ts_pd is None:
            loss_ts_pd = self.get_loss_ts()
        else:
            loss_ts_pd = self.loss_ts_pd
        for worker_name in loss_ts_pd.columns:
            min_loss = loss_ts_pd[worker_name].min(numeric_only=True)
            min_loss_dict[worker_name] = min_loss

        if saveToFile:
            LOG_INFO(f"Saving min loss dict to file: {EXPERIMENT_RESULTS_PATH}/{self.exp_path}/min_loss_dict.json")
            export_dict_json(f'{EXPERIMENT_RESULTS_PATH}/{self.exp_path}/{MIN_LOSS_BASELINE_FILENAME}', min_loss_dict)
            
        if plot:
            sns.barplot(data=min_loss_dict , palette='viridis')
            plt.ylabel('Min Loss Value')
            plt.title('Training Min Loss')
        return min_loss_dict

    def expend_labels_df(self, df):
        assert self.phase == PHASE_PREDICTION_STR, "This function is only available for predict phase"
        temp_list = list(range(df.shape[1])) 
        temp_list = [x + df.shape[1] for x in temp_list]
        num_of_labels = df.shape[1]
        df = df.reindex(columns = [*df.columns.tolist(), *temp_list], fill_value = 0)
        assert df.shape[1] == 2 * num_of_labels, "Error in expend_labels_df function"
        return df
    
    def get_confusion_matrices(self , normalize : bool = False ,plot : bool = False , saveToFile : bool = False, threshold : float = 0.5):
        """
        Per-class (one-vs-rest) confusion matrices [[TN, FP], [FN, TP]] of the prediction phase.
        Returns ({(source, worker, class): matrix}, {(worker, class): matrix summed over the sources}).
        One label column and one model output (binary): a label is positive above 0.5, a prediction above
        threshold (0.5 for sigmoid / probability outputs, 0.0 for models that output logits, e.g. trained
        with bce_logits).
        One label column and K > 1 model outputs: the label is the class index 0..K-1 (classes are named
        "0".."K-1"); several label columns (one-hot, single label, one output per column): the class of a
        sample is the arg max of its labels (no class when all its label values are equal, e.g. all zeros).
        The predicted class is the arg max of the outputs (every tied class on a tie, no class when they
        are all NaN).
        """
        assert self.experiment_flow_type == "classification", "This function is only available for classification experiments" 
        assert self.phase == PHASE_PREDICTION_STR, "This function is only available for predict phase"   
        confusion_matrix_source_dict = {}
        confusion_matrix_worker_dict = {}

        def add_matrix(source_name, worker_name, class_name, class_actual_list, class_predict_list):
            # always 2x2, also when all samples belong to one class
            confusion_matrix = binary_confusion_matrix(class_actual_list, class_predict_list)
            confusion_matrix_source_dict[(source_name, worker_name, class_name)] = confusion_matrix
            if (worker_name, class_name) not in confusion_matrix_worker_dict:
                confusion_matrix_worker_dict[(worker_name, class_name)] = confusion_matrix.copy() # accumulated in place below
            else:
                confusion_matrix_worker_dict[(worker_name, class_name)] += confusion_matrix

        for source_name, worker_name, actual_values, predict_values in self.get_aligned_predictions():
            num_of_labels, num_of_outputs = actual_values.shape[1], predict_values.shape[1]
            if num_of_labels == 1 and num_of_outputs == 1:   # One class
                class_name = self.headers_list[0]
                # binary labels: 1 above 0.5; predictions: 1 above threshold (NaN is 0)
                actual_labels = (actual_values[:, 0] > 0.5).astype(int)
                predict_labels = (predict_values[:, 0] > threshold).astype(int)
                add_matrix(source_name, worker_name, class_name, actual_labels, predict_labels)
                continue
            if num_of_labels == 1:   # class index labels, one output per class
                class_names = [str(class_index) for class_index in range(num_of_outputs)]
                labels = actual_values[:, 0]
                valid = np.isfinite(labels) & (labels == np.round(labels)) & (labels >= 0) & (labels < num_of_outputs)
                actual_classes = np.where(valid, np.nan_to_num(labels), -1).astype(int)
            elif num_of_labels == num_of_outputs:   # Multi-Class, one-hot labels
                class_names = list(self.headers_list) if len(self.headers_list) == num_of_labels else [str(i) for i in range(num_of_labels)]
                actual_classes = actual_class_indices(actual_values)         # class index of each sample, -1 without a class
            else:
                raise ValueError(f"worker {worker_name} predicts {num_of_outputs} values per sample of source {source_name}, "
                                 f"the labels have {num_of_labels} columns")
            predicted_classes = predicted_classes_mask(predict_values)   # (samples, classes) True for the arg max (all of them on a tie)
            if (predicted_classes.sum(axis=1) > 1).any():
                LOG_INFO(f"Worker {worker_name} has at least one sample with multiple predicted labels")
            # building confusion matrix for each class
            for class_index, class_name in enumerate(class_names):
                class_predict_list = predicted_classes[:, class_index].astype(int)   # 1 if the sample is predicted as the class, 0 otherwise
                class_actual_list = (actual_classes == class_index).astype(int)      # 1 if the sample belongs to the class, 0 otherwise
                add_matrix(source_name, worker_name, class_name, class_actual_list, class_predict_list)

        if plot:
            workers = sorted(list({tup[0] for tup in confusion_matrix_worker_dict.keys()}))
            classes = sorted(list({tup[1] for tup in confusion_matrix_worker_dict.keys()}))
            fig, ax = plt.subplots(nrows=len(workers), ncols=len(classes),figsize=(4*len(classes), 4*len(workers)), dpi=140)
            
            # Handle different combinations of workers and classes
            if len(workers) == 1 and len(classes) == 1:
                # Single worker, single class
                worker = workers[0]
                pred_class = classes[0]
                conf_mat = confusion_matrix_worker_dict[(worker, pred_class)]
                heatmap = sns.heatmap(data=conf_mat, ax=ax, annot=True, fmt="d", cmap='Blues', annot_kws={"size": 8}, cbar_kws={'pad': 0.1})
                cbar = heatmap.collections[0].colorbar
                cbar.ax.tick_params(labelsize=8)
                ax.set_title(f"{worker} , Class '{pred_class}'", fontsize=12)
                ax.tick_params(axis='both', which='major', labelsize=8)
                ax.set_xlabel("Predicted Label", fontsize=8)
                ax.set_ylabel("True Label", fontsize=8)
                ax.set_aspect('equal')
            elif len(workers) == 1 and len(classes) > 1:
                # Single worker, multiple classes
                worker = workers[0]
                for j, pred_class in enumerate(classes):
                    conf_mat = confusion_matrix_worker_dict[(worker, pred_class)]
                    heatmap = sns.heatmap(data=conf_mat, ax=ax[j], annot=True, fmt="d", cmap='Blues', annot_kws={"size": 8}, cbar_kws={'pad': 0.1})
                    cbar = heatmap.collections[0].colorbar
                    cbar.ax.tick_params(labelsize=8)
                    ax[j].set_title(f"{worker} , Class '{pred_class}'", fontsize=12)
                    ax[j].tick_params(axis='both', which='major', labelsize=8)
                    ax[j].set_xlabel("Predicted Label", fontsize=8)
                    ax[j].set_ylabel("True Label", fontsize=8)
                    ax[j].set_aspect('equal')
            elif len(workers) > 1 and len(classes) == 1:
                # Multiple workers, single class
                pred_class = classes[0]
                for i, worker in enumerate(workers):
                    conf_mat = confusion_matrix_worker_dict[(worker, pred_class)]
                    heatmap = sns.heatmap(data=conf_mat, ax=ax[i], annot=True, fmt="d", cmap='Blues', annot_kws={"size": 8}, cbar_kws={'pad': 0.1})
                    cbar = heatmap.collections[0].colorbar
                    cbar.ax.tick_params(labelsize=8)
                    ax[i].set_title(f"{worker} , Class '{pred_class}'", fontsize=12)
                    ax[i].tick_params(axis='both', which='major', labelsize=8)
                    ax[i].set_xlabel("Predicted Label", fontsize=8)
                    ax[i].set_ylabel("True Label", fontsize=8)
                    ax[i].set_aspect('equal')
            else:
                # Multiple workers, multiple classes
                for i, worker in enumerate(workers):
                    for j, pred_class in enumerate(classes):
                        conf_mat = confusion_matrix_worker_dict[(worker, pred_class)]
                        heatmap = sns.heatmap(data=conf_mat, ax=ax[i, j], annot=True, fmt="d", cmap='Blues', annot_kws={"size": 8}, cbar_kws={'pad': 0.1})
                        cbar = heatmap.collections[0].colorbar
                        cbar.ax.tick_params(labelsize=8)
                        ax[i, j].set_title(f"{worker} , Class '{pred_class}'", fontsize=12)
                        ax[i, j].tick_params(axis='both', which='major', labelsize=8)
                        ax[i, j].set_xlabel("Predicted Label", fontsize=8)
                        ax[i, j].set_ylabel("True Label", fontsize=8)
                        ax[i, j].set_aspect('equal')
            
            fig.subplots_adjust(wspace=0.4, hspace=0.4)
            show_figure()
            
        return confusion_matrix_source_dict, confusion_matrix_worker_dict
        
    def get_source_epochs(self, source_name : str) -> int:
        """Epochs of a source in this phase (prediction phases stream each batch once)"""
        if self.phase == PHASE_PREDICTION_STR:
            return 1
        epochs = (self.sources_epochs_dict or {}).get(source_name, None)
        if epochs is None:
            components = getattr(globe, 'components', None)
            epochs = getattr(components, 'sourceEpochs', {}).get(source_name, 1) if components is not None else 1
        return int(str(epochs).strip())

    def get_source_policy(self, source_name : str) -> str:
        """Policy of a source as a string: '0' casting, '1' round robin, '2' random"""
        policies = getattr(self.net_comps, 'sources_policy_dict', None)
        if not policies or source_name not in policies:
            components = getattr(globe, 'components', None)
            policies = getattr(components, 'sources_policy_dict', {}) if components is not None else {}
        return str(policies.get(source_name, '0')).strip()

    def get_recieved_batches(self):
        """
        Returns a dictionary of recieved batches in the experiment phase.
        recived_batches_dict = {"phase:<phase>,<source>-><worker>": [batch_id,...]}
        Batch ids of all epochs are checked (epochs * numOfBatches ids per source).
        Workers that received no batch of a source have no key.
        """
        phase_name = self.experiment_phase.get_name()
        recived_batches_dict = {}
        sources_pieces_list = self.experiment_phase.get_sources_pieces()
        workers_model_db_list = self.nerl_model_db.get_workers_model_db_list()
        for source_piece_inst in sources_pieces_list:
            source_name = source_piece_inst.get_source_name()
            source_epoch = self.get_source_epochs(source_name)
            target_workers_names = result_workers_names_of(source_piece_inst, workers_model_db_list) # targets and fusers
            for worker_db in workers_model_db_list:
                worker_name = worker_db.get_worker_name()
                if worker_name not in target_workers_names: # Check if the worker is in the target workers list of this source
                    continue
                for batch_id in range(source_epoch * source_piece_inst.get_num_of_batches()):
                    if worker_db.get_batch(source_name, str(batch_id)): # if batch is recieved
                        recived_batches_dict.setdefault(recieved_batches_key(phase_name, source_name, worker_name), []).append(batch_id)
        return recived_batches_dict
    
    def get_missed_batches(self):
        """
        Returns a dictionary of missed batches in the experiment phase.
        {"phase:<phase>,<source>-><worker>": [batch_id,...]}
        Sources with the random policy are skipped (the target worker of a batch is unknown).
        """
        phase_name = self.experiment_phase.get_name()
        missed_batches_dict = {}
        sources_pieces_list = self.experiment_phase.get_sources_pieces()
        workers_model_db_list = self.nerl_model_db.get_workers_model_db_list()
        for source_piece_inst in sources_pieces_list:
            source_name = source_piece_inst.get_source_name()
            source_policy = self.get_source_policy(source_name) # 0 -> casting , 1 -> round robin, 2 -> random
            source_epoch = self.get_source_epochs(source_name)
            target_workers_names = target_workers_names_of(source_piece_inst)
            num_of_batch_ids = source_epoch * source_piece_inst.get_num_of_batches()
            if source_policy == '0':  # casting policy - every target worker should receive every batch
                worker_batches_dict = {worker_name: range(num_of_batch_ids) for worker_name in target_workers_names}
            elif source_policy == '1':  # round robin policy
                worker_batches_dict = {worker_name: [] for worker_name in target_workers_names}   # batches id that each worker should receive
                for batch_index in range(num_of_batch_ids):
                    worker_batches_dict[target_workers_names[batch_index % len(target_workers_names)]].append(batch_index)
            else:  # random policy
                LOG_INFO(f"Source {source_name} policy is random, it's not posiblle check for missed batches")
                continue
            for worker_db in workers_model_db_list:
                worker_name = worker_db.get_worker_name()
                for batch_id in worker_batches_dict.get(worker_name, []):
                    if not worker_db.get_batch(source_name, str(batch_id)): # if batch is missing
                        missed_batches_dict.setdefault(recieved_batches_key(phase_name, source_name, worker_name), []).append(batch_id)
        return missed_batches_dict
    
    def plot_batches_status(self, plot=False):
        workers_model_db_list = self.nerl_model_db.get_workers_model_db_list()
        workers_names = [worker_model_db.get_worker_name() for worker_model_db in workers_model_db_list]
        received_batches = self.get_recieved_batches()
        missed_batches = self.get_missed_batches()

        # Initialize dictionaries to store batch counts for each worker
        batches_received = {worker: 0 for worker in workers_names}
        batches_dropped = {worker: 0 for worker in workers_names}
            
        # Fill the dictionaries with the counts of received and missed batches
        for key, batches in received_batches.items():
            worker = key.split('->')[-1]
            batches_received[worker] = batches_received.get(worker, 0) + len(batches)
            batches_dropped.setdefault(worker, 0)
            
        for key, batches in missed_batches.items():
            worker = key.split('->')[-1]
            batches_dropped[worker] = batches_dropped.get(worker, 0) + len(batches)
            batches_received.setdefault(worker, 0)
            
        # Create a DataFrame for plotting
        workers_comm_dict = {
            'Worker': list(batches_received.keys()),
            'batches_received': list(batches_received.values()),
            'batches_dropped': [batches_dropped[worker] for worker in batches_received]
        }
        df = pd.DataFrame(workers_comm_dict)
            
        # Sort the DataFrame by the worker names
        df = df.sort_values(by='Worker')
        
        # Plotting
        if plot:
            plt.figure(figsize=(10, 6))
            data = pd.melt(df, id_vars=['Worker'], value_vars=['batches_received', 'batches_dropped'])
            batches_stats = sns.barplot(x='Worker', y='value', hue='variable', data=data, order=sorted(workers_names))
            plt.ylabel('Number Of Batches')
            plt.xlabel('Worker')
            plt.title(f"Received & Dropped Batches in Phase: ({self.experiment_phase.get_name()})")

            batches_stats.legend(loc='upper right', bbox_to_anchor=(1.5, 0.2), shadow=True, ncol=1)
            show_figure()       
    
    def get_communication_stats_workers(self):
        # return dictionary of {worker : {communication_stats}}
        communication_stats_workers_dict = OrderedDict()
        workers_dict = self.nerl_comm_db.get_workers()
        for worker_name in workers_dict:
            communication_stats_workers_dict[worker_name] = workers_dict[worker_name].get_as_dict()
        return communication_stats_workers_dict
    

    def get_communication_stats_sources(self):
        # return dictionary of {source : {communication_stats}}
        communication_stats_sources_dict = OrderedDict()
        sources_dict = self.nerl_comm_db.get_sources()
        for source_name in sources_dict:
            communication_stats_sources_dict[source_name] = sources_dict[source_name].get_as_dict()
        return communication_stats_sources_dict
    
    def get_communication_stats_clients(self):
        # return dictionary of {client : {communication_stats}}
        communication_stats_clients_dict = OrderedDict()
        clients_dict = self.nerl_comm_db.get_clients()
        for client_name in clients_dict:
            communication_stats_clients_dict[client_name] = clients_dict[client_name].get_as_dict()
        return communication_stats_clients_dict

    def get_communication_stats_routers(self):
        # return dictionary of {router : {communication_stats}}
        communication_stats_routers_dict = OrderedDict()
        routers_dict = self.nerl_comm_db.get_routers()
        for router_name in routers_dict:
            communication_stats_routers_dict[router_name] = routers_dict[router_name].get_as_dict()
        return communication_stats_routers_dict

    def get_link_stats(self, entities_stats : dict = None) -> pd.DataFrame:
        """
        Per-link transport statistics: one row per (entity, peer) with the columns
        entity, peer, msgs_sent, bytes_sent, dropped_loss, dropped_queue, failed, retries,
        queue_max, send_us_total, emu_delay_us_total, down, down_events, dropped_head, dropped_stale, detoured.
        entities_stats is {entity_name: stats dict} as decoded from the main server statistics;
        when omitted the raw statistics kept by the communication DB are used (if it keeps them).
        """
        return parse_link_stats(self._raw_entities_stats(entities_stats))

    def get_router_stats(self, entities_stats : dict = None) -> pd.DataFrame:
        """
        Router statistics (router policies, docs/Routing.md): one row per forwarding entity with the
        columns entity, policy, forwarded, no_route, ttl_expired, detours, detour_dropped,
        failover_coverage_pct (missing statistics are 0, e.g. from a release that does not report them).
        entities_stats as in get_link_stats().
        """
        return parse_router_stats(self._raw_entities_stats(entities_stats))

    def get_route_stats(self, entities_stats : dict = None) -> pd.DataFrame:
        """
        Per-destination route statistics route.<dest>.<hop>: one row per (entity, dest, hop) with the
        number of messages forwarded towards dest through hop (empty unless routeStats is on or a router
        runs a policy other than 0). entities_stats as in get_link_stats().
        """
        return parse_route_stats(self._raw_entities_stats(entities_stats))

    def _raw_entities_stats(self, entities_stats : dict = None) -> dict:
        """The given statistics, else the raw statistics kept by the communication DB (if it keeps them)."""
        if entities_stats is not None:
            return entities_stats
        raw_stats_getter = getattr(self.nerl_comm_db, 'get_raw_entities_stats', None)
        return raw_stats_getter() if raw_stats_getter is not None else getattr(self.nerl_comm_db, 'raw_entities_stats', {})

    def get_communication_stats_main_server(self):
        # return dictionary of {main_server : {communication_stats}}
        main_server_communication_stats = self.nerl_comm_db.get_main_server().get_as_dict()
        return main_server_communication_stats
    
    def get_performance_stats_clients(self):
        # return dictionary of {client : {performance_stats}}
        performance_stats_clients_dict = OrderedDict()
        clients_dict = self.nerl_perf_db.get_clients()
        for client_name in clients_dict:
            performance_stats_clients_dict[client_name] = clients_dict[client_name].get_as_dict()
        return performance_stats_clients_dict

    def get_actual_frequencies_of_sources(self):
        # return dictionary of {source : {actual_freq}}
        actual_frequencies_of_sources_dict = OrderedDict()
        sources_dict = self.nerl_comm_db.get_sources()
        for source_name, source_db_dict in sources_dict.items():
            actual_frequencies_of_sources_dict[source_name] = source_db_dict.get_as_dict()["actual_frequency"]
        return actual_frequencies_of_sources_dict

    def get_model_performence_stats(self , confusion_matrix_worker_dict , show : bool = False , saveToFile : bool = False, printStats = False) -> dict:
        """
        Returns a dictionary of {(worker, class): {Performence_Stat : VALUE}}} for each worker and class in the experiment.
        Performence Statistics Available are: TN, FP, FN, TP, Accuracy, Balanced Accuracy, Precision, Recall, True Negative Rate, Informedness, F1
        The statistics of a class are one-vs-rest: with several classes "Accuracy" is not the share of
        correctly classified samples (see get_accuracy_per_worker).
        """
        assert self.experiment_flow_type == "classification", "This function is only available for classification experiments"
        workers_performence = OrderedDict()
        for (worker_name, class_name) in confusion_matrix_worker_dict.keys():
            workers_performence[(worker_name, class_name)] = OrderedDict()
            matrix = confusion_matrix_worker_dict[(worker_name, class_name)]
            if len(matrix.shape) == 1 or matrix.shape == (1, 1):  # if the matrix is 1D or 1x1 skip to prevent errors in the calculations
                continue
            tn, fp, fn, tp = matrix.ravel()
            if printStats:
                LOG_INFO(f"worker {worker_name} class: {class_name} tn: {tn}, fp: {fp}, fn: {fn}, tp: {tp}")
            tn = int(tn)
            fp = int(fp)
            fn = int(fn)
            tp = int(tp)
            total = tp + tn + fp + fn
            acc = (tp + tn) / total if total > 0 else 0 # one-vs-rest accuracy of the class
            ppv, tpr, tnr, bacc = binary_rates(tn, fp, fn, tp) # Precision, Recall, TNR, Balanced Accuracy
            inf = 2 * bacc - 1 # Informedness (TPR + TNR - 1 when both classes are present)
            f1 = 2 * (ppv * tpr) / (ppv + tpr) if (ppv + tpr) > 0 else 0 # F1-Score

            workers_performence[(worker_name, class_name)]['TN'] = tn
            workers_performence[(worker_name, class_name)]['FP'] = fp
            workers_performence[(worker_name, class_name)]['FN'] = fn
            workers_performence[(worker_name, class_name)]['TP'] = tp
            workers_performence[(worker_name, class_name)]['Accuracy'] = acc
            workers_performence[(worker_name, class_name)]['Balanced Accuracy'] = bacc
            workers_performence[(worker_name, class_name)]['Precision'] = ppv
            workers_performence[(worker_name, class_name)]['Recall'] = tpr
            workers_performence[(worker_name, class_name)]['True Negative Rate'] = tnr
            workers_performence[(worker_name, class_name)]['Informedness'] = inf
            workers_performence[(worker_name, class_name)]['F1'] = f1
            
        df = pd.DataFrame.from_dict(workers_performence, orient='index')
        stats = list(df.columns)
        df.reset_index(inplace=True)
        df.columns = ['Worker', 'Class'] + stats
        if show:
            centered_df = df.style.set_properties(**{'text-align': 'center'}).set_table_styles([ # Center all 
                                {'selector': 'th', 'props': [('text-align', 'center')]},
                                {'selector': 'th.col_heading', 'props': [('text-align', 'center')]},
                                {'selector': 'th.row_heading', 'props': [('text-align', 'center')]}
                            ])
            display(centered_df)
        
        if saveToFile:
            LOG_INFO(f"Saving model performence stats to csv file: {EXPERIMENT_RESULTS_PATH}/{self.exp_path}/{MODEL_PERFORMANCE_FILENAME}")
            export_df_csv(f'{EXPERIMENT_RESULTS_PATH}/{self.exp_path}/{MODEL_PERFORMANCE_FILENAME}', df)
            
        return df

    def get_accuracy_per_worker(self, confusion_matrix_worker_dict : dict = None) -> OrderedDict:
        """
        {worker: share of correctly classified samples} of the prediction phase (see accuracy_per_worker).
        confusion_matrix_worker_dict: the second value of get_confusion_matrices() (computed when omitted).
        """
        if confusion_matrix_worker_dict is None:
            _, confusion_matrix_worker_dict = self.get_confusion_matrices()
        return accuracy_per_worker(confusion_matrix_worker_dict)

    def get_aligned_predictions(self):
        """
        Labels and predictions of the prediction phase, sample by sample:
        [(source, worker, labels (samples, num_of_labels), predictions (samples, values per sample))]
        for every (source piece, target worker) with received batches. Batch b of a source holds the
        rows b * batch_size .. (b + 1) * batch_size - 1 of the piece (sources stream whole batches),
        whatever order the batches arrived in.
        """
        assert self.phase == PHASE_PREDICTION_STR, "This function is only available for predict phase"
        aligned = []
        recived_batches_dict = self.get_recieved_batches()
        workers_model_db_list = self.nerl_model_db.get_workers_model_db_list()
        for source_piece_inst in self.experiment_phase.get_sources_pieces():
            source_name = source_piece_inst.get_source_name()
            labels = pd.read_csv(source_piece_inst.get_pointer_to_sourcePiece_CsvDataSet_labels()).to_numpy(dtype=float)
            batch_size = int(source_piece_inst.get_batch_size())
            target_workers_names = result_workers_names_of(source_piece_inst, workers_model_db_list) # targets and fusers
            for worker_db in workers_model_db_list:
                worker_name = worker_db.get_worker_name()
                if worker_name not in target_workers_names:
                    continue
                batch_ids = recived_batches_dict.get(recieved_batches_key(self.experiment_phase.get_name(), source_name, worker_name), [])
                if not batch_ids:
                    continue
                worker_labels, worker_predictions = [], []
                for batch_id in batch_ids:
                    tensor_data = np.asarray(worker_db.get_batch(source_name, str(batch_id)).get_tensor_data(), dtype=float)
                    if tensor_data.size == 0 or tensor_data.size % batch_size != 0:
                        raise ValueError(f"prediction of batch {batch_id} of {source_name} by {worker_name} has {tensor_data.size} values, "
                                         f"not a whole number of values per sample for batch size {batch_size}")
                    worker_labels.append(labels[batch_id * batch_size:(batch_id + 1) * batch_size])
                    worker_predictions.append(tensor_data.reshape(batch_size, -1))
                if len({predictions.shape[1] for predictions in worker_predictions}) > 1:
                    raise ValueError(f"predictions of {source_name} by {worker_name} have different numbers of values per sample")
                aligned.append((source_name, worker_name, np.vstack(worker_labels), np.vstack(worker_predictions)))
        return aligned

    def get_predict_regression_stats(self , plot : bool = False , saveToFile : bool = False) -> pd.DataFrame:
        """
        Regression metrics of the prediction phase, one row per worker (all its sources):
        Worker, Samples, NaN Predictions, MSE, RMSE, MAE, R2 (scikit-learn; several label columns are
        averaged uniformly). Samples whose prediction holds a NaN are counted in NaN Predictions and left out.
        """
        per_worker = OrderedDict()
        for _source_name, worker_name, labels, predictions in self.get_aligned_predictions():
            worker_labels, worker_predictions = per_worker.setdefault(worker_name, ([], []))
            worker_labels.append(labels)
            worker_predictions.append(predictions)
        rows = []
        for worker_name, (worker_labels, worker_predictions) in per_worker.items():
            labels, predictions = np.vstack(worker_labels), np.vstack(worker_predictions)
            if labels.shape != predictions.shape:
                raise ValueError(f"worker {worker_name} predicts {predictions.shape[1]} values per sample, the labels have {labels.shape[1]} columns")
            valid = ~np.isnan(predictions).any(axis=1)
            labels, predictions = labels[valid], predictions[valid]
            row = OrderedDict([('Worker', worker_name), ('Samples', int(valid.sum())), ('NaN Predictions', int((~valid).sum()))])
            if len(labels) > 0:
                mse = metrics.mean_squared_error(labels, predictions)
                row['MSE'] = mse
                row['RMSE'] = float(np.sqrt(mse))
                row['MAE'] = metrics.mean_absolute_error(labels, predictions)
                row['R2'] = metrics.r2_score(labels, predictions) if len(labels) > 1 else np.nan
            else:
                row.update(MSE=np.nan, RMSE=np.nan, MAE=np.nan, R2=np.nan)
            rows.append(row)
        df = pd.DataFrame(rows, columns=['Worker', 'Samples', 'NaN Predictions', 'MSE', 'RMSE', 'MAE', 'R2'])
        if plot and not df.empty:
            df.plot(x='Worker', y=['MSE', 'MAE'], kind='bar', figsize=(10, 6))
            plt.title(f'Prediction Errors ({self.experiment_phase.get_name()})')
            show_figure()
        if saveToFile:
            export_df_csv(f'{EXPERIMENT_RESULTS_PATH}/{self.exp_path}/regression_stats.csv', df)
        return df
    
    def get_total_bytes(self):
        # Return the total bytes sent and received in the experiment
        comm_stats_main_server = self.get_communication_stats_main_server()
        comm_stats_router = self.get_communication_stats_routers()
        comm_stats_clients = self.get_communication_stats_clients()
        comm_stats_sources = self.get_communication_stats_sources()
        bytes = 0
        for client in comm_stats_clients:
            bytes += comm_stats_clients[client]['bytes_sent']
            bytes += comm_stats_clients[client]['bytes_received']
        for source in comm_stats_sources:
            bytes += comm_stats_sources[source]['bytes_sent']
            bytes += comm_stats_sources[source]['bytes_received']
        for router in comm_stats_router:
            bytes += comm_stats_router[router]['bytes_sent']
            bytes += comm_stats_router[router]['bytes_received']
        bytes += comm_stats_main_server['bytes_sent']
        bytes += comm_stats_main_server['bytes_received']
        return bytes

    # ------------------------------------------------------------------
    # Federated learning rounds (records posted by FL servers to /flRound)
    # ------------------------------------------------------------------
    def get_fl_db(self):
        """NerlFLDB of this phase (empty DB for phases created by older code)"""
        fl_db = getattr(self.experiment_phase, 'get_nerl_fl_db', None)
        return fl_db() if fl_db is not None else NerlFLDB(self.experiment_phase.get_name())

    def get_fl_rounds_df(self, collaboration : str = None) -> pd.DataFrame:
        """
        One row per (collaboration, round) with columns: collaboration, round, version, strategy, server,
        t_start_us, t_end_us, duration_ms, num_participants, num_stragglers, participation_rate, samples,
        bytes_up, bytes_down, bytes_total, mean_update_norm, max_update_norm, skipped, phase, mean_loss,
        global_loss, global_accuracy (classification), client_loss, closed_by, pseudo_gradient_norm
        """
        return self.get_fl_db().get_rounds_df(collaboration)

    def get_fl_communication_cost(self, collaboration : str = None, plot : bool = False) -> pd.DataFrame:
        """Per round bytes_up / bytes_down / bytes_total and their cumulative sums (per collaboration)"""
        df = self.get_fl_db().get_communication_cost_df(collaboration)
        if plot and not df.empty:
            plt.figure(figsize=(10, 6))
            for collaboration_name, collaboration_df in df.groupby('collaboration'):
                plt.plot(collaboration_df['round'], collaboration_df['cumulative_bytes_total'], marker='o', label=collaboration_name)
            plt.xlabel('Round')
            plt.ylabel('Cumulative Bytes')
            plt.title(f'Federated Communication Cost ({self.experiment_phase.get_name()})')
            plt.legend(title="Collaboration")
            show_figure()
        return df

    def get_fl_participation(self, collaboration : str = None) -> pd.DataFrame:
        """Per round per worker: participated True, or False when the worker was a straggler"""
        return self.get_fl_db().get_participation_df(collaboration)

    # ------------------------------------------------------------------
    # Gossip mixes (records posted by gossip peers to /gossipMix)
    # ------------------------------------------------------------------
    def get_gossip_db(self):
        """NerlGossipDB of this phase (empty DB for phases created by older code)"""
        gossip_db = getattr(self.experiment_phase, 'get_nerl_gossip_db', None)
        return gossip_db() if gossip_db is not None else NerlGossipDB(self.experiment_phase.get_name())

    def get_gossip_mixes_df(self, collaboration : str = None, kind : str = None) -> pd.DataFrame:
        """
        One row per gossip mix of a peer: kind (mix | consensus | final), step, mix, round, rounds,
        num_neighbours, num_mixed, mixed, silent, consensus_distance (||x_i - mean of the mixed
        neighbour models||), agreed / leader / timeouts (final consensus), phase
        """
        return self.get_gossip_db().get_mixes_df(collaboration, kind)

    def get_gossip_consensus(self, collaboration : str = None, plot : bool = False) -> pd.DataFrame:
        """Mean / max consensus distance over the peers per mix (training) and per final consensus round"""
        df = self.get_gossip_db().get_consensus_df(collaboration)
        if plot and not df.empty:
            plt.figure(figsize=(10, 6))
            for (collaboration_name, kind), group_df in df.groupby(['collaboration', 'kind']):
                plt.plot(group_df['index'], group_df['mean_consensus_distance'], marker='o', label=f"{collaboration_name} ({kind})")
            plt.xlabel('Mix / consensus round')
            plt.ylabel('Mean consensus distance')
            plt.yscale('log')
            plt.title(f'Gossip Consensus Distance ({self.experiment_phase.get_name()})')
            plt.legend()
            show_figure()
        return df

    # ------------------------------------------------------------------
    # Data partitioning (label histograms of the source pieces)
    # ------------------------------------------------------------------
    def get_partition_histograms_df(self, plot : bool = False) -> pd.DataFrame:
        """Source x class label counts of this phase (empty DataFrame for continuous labels)"""
        df = self.experiment_phase.get_partition_histograms_df()
        if plot and not df.empty:
            df.plot(kind='bar', stacked=True, figsize=(10, 6))
            plt.xlabel('Source')
            plt.ylabel('Number Of Samples')
            plt.title(f'Label Distribution Per Source ({self.experiment_phase.get_name()})')
            plt.legend(title="Class", loc='center left', bbox_to_anchor=(1, 0.5))
            show_figure()
        return df

