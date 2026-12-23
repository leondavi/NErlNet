from IPython.display import display
import matplotlib.pyplot as plt
from datetime import datetime
from pathlib import Path
from experiment_phase import *
import globalVars as globe
from definitions import *
import pandas as pd
import numpy as np
import seaborn as sns
from stats import *
import re

# legacy tile source names: s<tile>_<stream> (s1_0, s2_0, s3_0 are the 3 tiles of stream 0)
LEGACY_TILE_SOURCE = re.compile(r"^s\d+_(.+)$")

sns.set_theme()

class StatsTiles(Stats):

    def __init__(self, experiment_phase: ExperimentPhase):
        super().__init__(experiment_phase)

    def get_confusion_matrices(self , normalize : bool = False ,plot : bool = False , saveToFile : bool = False):
        confusion_matrix_source_dict, confusion_matrix_distributed_dict = self.get_confusion_matrices_tiles(normalize ,plot ,saveToFile )
        return confusion_matrix_source_dict, confusion_matrix_distributed_dict

    """
        Combining the predictions of the tiles of a sample (legacy distributedSystemType 7 "tiles").

        The workers of one distributedSystemToken each predict one tile of the same images. The
        tiles of an image arrive from different sources with the same batch id (the sources of a
        stream send aligned pieces), so a sample is identified by (token, stream, batch id, row).
        The stream of a source is
          - source_groups[source] when given,
          - the part after the first "_" when every source follows the legacy naming
            s<tile>_<stream> (e.g. s1_0, s2_0, s3_0 are the 3 tiles of stream 0),
          - otherwise one stream: all the sources of the token are tiles of the same images.
        Every received batch takes part (missing batches are voted by the workers that received them).
        Returns ({}, {(token, class): 2x2 one-vs-rest matrix [[TN, FP], [FN, TP]]}).
        The newer runtime alternative is a fusion collaboration with a "tiles" section
        (docs/ImageTiles.md): the source cuts the tiles and the fuser reports the fused prediction.
    """
    def get_confusion_matrices_tiles(self , normalize : bool = False ,plot : bool = False , saveToFile : bool = False,
                                     source_groups : dict = None, threshold : float = 0.5):
        """
        Hard voting: every worker votes the arg max class of its prediction of the sample; per class
        (one vs rest) the sample is predicted as the class when a strict majority of the workers that
        predicted the sample voted for it (so a sample may be predicted as no class).
        Single label column (binary): a worker votes positive when its prediction is above threshold.
        """
        return self._tiles_confusion_matrices("hard", plot, source_groups, threshold)

    def get_confusion_matrices_tiles_new(self , normalize : bool = False ,plot : bool = False , saveToFile : bool = False,
                                         source_groups : dict = None, threshold : float = 0.5):
        """
        Soft voting: the predictions of the workers of a sample are summed and the predicted class is
        the arg max of the sum (single label column: positive when the mean is above threshold).
        """
        return self._tiles_confusion_matrices("soft", plot, source_groups, threshold)

    @staticmethod
    def tile_streams(source_names, source_groups : dict = None) -> dict:
        """{source: stream key} (see get_confusion_matrices_tiles)"""
        source_names = list(source_names)
        if source_groups:
            return {source: str(source_groups.get(source, source)) for source in source_names}
        if source_names and all(LEGACY_TILE_SOURCE.match(source) for source in source_names):
            return {source: LEGACY_TILE_SOURCE.match(source).group(1) for source in source_names}
        return {source: "" for source in source_names}

    def _tiles_samples(self, source_groups : dict = None) -> dict:
        """{(token, stream, batch_id): {"labels": (n, L) array, "predictions": {worker: (n, L) array}}}"""
        assert self.experiment_flow_type == "classification", "This function is only available for classification experiments"
        assert self.phase == PHASE_PREDICTION_STR, "This function is only available for predict phase"
        sources_pieces_list = self.experiment_phase.get_sources_pieces()
        workers_model_db = {worker_db.get_worker_name(): worker_db for worker_db in self.nerl_model_db.get_workers_model_db_list()}
        streams = self.tile_streams([piece.get_source_name() for piece in sources_pieces_list], source_groups)
        samples = {}
        for source_piece_inst in sources_pieces_list:
            source_name = source_piece_inst.get_source_name()
            labels = pd.read_csv(source_piece_inst.get_pointer_to_sourcePiece_CsvDataSet_labels()).to_numpy(dtype=float)
            num_of_labels = labels.shape[1]
            batch_size = int(source_piece_inst.get_batch_size())
            for worker_name in target_workers_names_of(source_piece_inst):
                worker_db = workers_model_db.get(worker_name)
                if worker_db is None:
                    continue
                for (batch_source, batch_id), batch_db in sorted(worker_db.batches_dict.items(), key=lambda item: int(item[0][1])):
                    if batch_source != source_name:
                        continue
                    batch_index = int(batch_id)
                    predictions = np.asarray(batch_db.get_tensor_data(), dtype=float).reshape(-1, num_of_labels)
                    start = batch_index * batch_size
                    batch_labels = labels[start:start + len(predictions)]
                    if len(batch_labels) < len(predictions):
                        LOG_WARNING(f"tiles: batch {batch_id} of source {source_name} (worker {worker_name}) is beyond the labels of the piece - skipped")
                        continue
                    key = (batch_db.get_distributed_token(), streams[source_name], batch_index)
                    entry = samples.setdefault(key, {"labels": batch_labels, "predictions": {}})
                    if len(entry["labels"]) != len(batch_labels) or not np.array_equal(entry["labels"], batch_labels):
                        LOG_WARNING(f"tiles: the labels of batch {batch_id} differ between the sources of stream "
                                    f"'{streams[source_name]}' of token {key[0]} (source {source_name}) - check the starting samples")
                    entry["predictions"][(worker_name, source_name)] = predictions
        return samples

    def _tiles_confusion_matrices(self, method : str, plot : bool, source_groups : dict, threshold : float):
        samples = self._tiles_samples(source_groups)
        confusion_matrix_source_dict = {}
        confusion_matrix_distributed_dict = {}
        num_of_classes = len(self.headers_list)
        per_token = {}   # token -> ([actual class rows], [predicted mask rows])
        for (token, _stream, _batch_id), entry in sorted(samples.items(), key=lambda item: (str(item[0][0]), item[0][1], item[0][2])):
            labels = entry["labels"]
            predictions = list(entry["predictions"].values())
            if num_of_classes == 1:
                actual = (labels[:, 0] > 0.5).astype(int) - 1          # 0 = the class, -1 = not the class
                if method == "soft":
                    predicted = (np.mean([p[:, 0] for p in predictions], axis=0) > threshold)[:, None]
                else:
                    votes = np.sum([p[:, 0] > threshold for p in predictions], axis=0)
                    predicted = (votes * 2 > len(predictions))[:, None]
            else:
                actual = np.where(labels.max(axis=1) > labels.min(axis=1), labels.argmax(axis=1), -1)
                if method == "soft":
                    summed = np.sum(predictions, axis=0)
                    predicted = np.eye(num_of_classes, dtype=bool)[summed.argmax(axis=1)]
                else:
                    votes = np.sum([np.eye(num_of_classes, dtype=int)[p.argmax(axis=1)] for p in predictions], axis=0)
                    predicted = votes * 2 > len(predictions)
            actual_rows, predicted_rows = per_token.setdefault(token, ([], []))
            actual_rows.append(actual)
            predicted_rows.append(predicted)
        for token, (actual_rows, predicted_rows) in per_token.items():
            actual = np.concatenate(actual_rows)
            predicted = np.concatenate(predicted_rows)
            for class_index, class_name in enumerate(self.headers_list):
                confusion_matrix_distributed_dict[(token, class_name)] = metrics.confusion_matrix(
                    (actual == class_index).astype(int), predicted[:, class_index].astype(int), labels=[0, 1])  # always 2x2 (one class vs rest)
        if plot and confusion_matrix_distributed_dict:
            self.print_plot(confusion_matrix_distributed_dict)
        return confusion_matrix_source_dict, confusion_matrix_distributed_dict

    def print_plot(self, confusion_matrix):
        distributed_token_worker = sorted(list({tup[0] for tup in confusion_matrix.keys()}))
        classes = sorted(list({tup[1] for tup in confusion_matrix.keys()}))
        fig, ax = plt.subplots(nrows=len(distributed_token_worker), ncols=len(classes),figsize=(4*len(classes),4*len(distributed_token_worker)),dpi=140, squeeze=False)
        for i , token in enumerate(distributed_token_worker): 
            for j , pred_class in enumerate(classes):
                conf_mat = confusion_matrix[(token , pred_class)]
                heatmap = sns.heatmap(data=conf_mat ,ax=ax[i,j], annot=True , fmt="d", cmap='Blues',annot_kws={"size": 8}, cbar_kws={'pad': 0.1})
                cbar = heatmap.collections[0].colorbar
                cbar.ax.tick_params(labelsize = 8)
                ax[i, j].set_title(f"{token} , Class '{pred_class}'" , fontsize=12)
                ax[i, j].tick_params(axis='both', which='major', labelsize=8) 
                ax[i, j].set_xlabel("Predicted Label" , fontsize=8)
                ax[i, j].set_ylabel("True Label" , fontsize=8)
                ax[i, j].set_aspect('equal')
        fig.subplots_adjust(wspace=0.4 , hspace=0.4)
        plt.show()

    def add_lists_of_lists(self,list1, list2):
        if len(list1) != len(list2):
            raise ValueError("Both lists of lists must have the same number of sublists")
        result = [
            [item1 + item2 for item1, item2 in zip(sublist1, sublist2)]
         for sublist1, sublist2 in zip(list1, list2)
        ]
        return result

    def argmax_axis_1(self,list_of_lists):
    # Get the index of the maximum value in each sublist
        result = [sublist.index(max(sublist)) for sublist in list_of_lists]
        return result

    """
        This function is used to calculate the confusion matrix for each cluster and each class in the distributed tokens
        attention! get_confusion_matrices_tiles_new take the sum of the probabilities and from that do majority vote and
        then decide 0 or 1 for each class

    """
    def get_confusion_matrices_tiles_new(self , normalize : bool = False ,plot : bool = False , saveToFile : bool = False): 
        assert self.experiment_flow_type == "classification", "This function is only available for classification experiments" 
        assert self.phase == PHASE_PREDICTION_STR, "This function is only available for predict phase"   
        sources_pieces_list = self.experiment_phase.get_sources_pieces()
        workers_model_db_list = self.nerl_model_db.get_workers_model_db_list()
        confusion_matrix_source_dict = {}
        confusion_matrix_distributed_dict = {}
        distributed_tokens_dict = {}
        worker_name_labels_dict={}
        for source_piece_inst in sources_pieces_list:
            sourcePiece_csv_labels_path = source_piece_inst.get_pointer_to_sourcePiece_CsvDataSet_labels()
            df_actual_labels = pd.read_csv(sourcePiece_csv_labels_path)
            num_of_labels = df_actual_labels.shape[1]
            header_list = range(num_of_labels) 
            df_actual_labels.columns = header_list
            df_actual_labels = self.expend_labels_df(df_actual_labels)
            source_name = source_piece_inst.get_source_name()
            source_name_new = source_name.split("_")[1]
            target_workers = source_piece_inst.get_target_workers()
            worker_missed_batches = {}
            batch_size = source_piece_inst.get_batch_size()
            for worker_db in workers_model_db_list:
                worker_name = worker_db.get_worker_name()
                if worker_name not in target_workers:
                    continue
                df_worker_labels = df_actual_labels.copy()
                total_batches_per_source = worker_db.get_total_batches_per_source(source_name)
                for batch_id in range(total_batches_per_source):
                    batch_db = worker_db.get_batch(source_name, str(batch_id))
                    if not batch_db: # if batch is missing
                        starting_offset = source_piece_inst.get_starting_offset()
                        df_worker_labels.iloc[batch_id * batch_size: (batch_id + 1) * batch_size, num_of_labels:] = None # set the actual label to None for the predict labels in the df 
                        worker_missed_batches[(worker_name, source_name, str(batch_id))] = (starting_offset + batch_id * batch_size, batch_size)  # save the missing batch
                
                for batch_id in range(total_batches_per_source):
                    batch_db = worker_db.get_batch(source_name, str(batch_id))
                    if batch_db:
                        distributed_token_db = batch_db.get_distributed_token()
                        cycle = int(batch_db.get_batch_id())
                        tensor_data = batch_db.get_tensor_data()
                        tensor_data = tensor_data.reshape(batch_size, num_of_labels)
                        start_index = cycle * batch_size
                        end_index = (cycle + 1) * batch_size
                        df_worker_labels.iloc[start_index:end_index, num_of_labels:] = None # Fix an issue of pandas of incompatible dtype
                        df_worker_labels.iloc[start_index:end_index, num_of_labels:] = tensor_data
                        try:
                            distributed_dict = distributed_tokens_dict[distributed_token_db]
                            try:
                                batch_id_arr_worker = distributed_dict[worker_name]
                                batch_id_arr_worker.append((source_name_new,batch_id))
                                distributed_tokens_dict[distributed_token_db][worker_name] = batch_id_arr_worker
                            except: 
                                distributed_tokens_dict[distributed_token_db].update({worker_name : [(source_name_new,batch_id)]})
                        except:
                            distributed_tokens_dict[distributed_token_db] =  {worker_name : [(source_name_new,batch_id)]}
                    else:
                        cycle = int(batch_id)
                        start_index = cycle * batch_size
                        end_index = (cycle + 1) * batch_size
                        df_worker_labels.iloc[start_index:end_index, num_of_labels:] = 0 
                # Take 2 list from the df, one for the actual labels and one for the predict labels to build the confusion matrix
                max_column_predict_index = df_worker_labels.iloc[:, num_of_labels:]
                max_column_predict_index = max_column_predict_index
                max_column_labels_index = df_worker_labels.iloc[:, :num_of_labels].idxmax(axis=1)
                max_column_labels_index = max_column_labels_index.tolist()
                try:
                    worker_name_labels_dict[source_name_new].update({worker_name : {"labels": [max_column_labels_index,max_column_predict_index]}})
                except:
                    worker_name_labels_dict[source_name_new]= {worker_name : {"labels": [max_column_labels_index,max_column_predict_index]}}
                
            
            
        for distributed_token_key in list(distributed_tokens_dict.keys()):
            workers = list(distributed_tokens_dict[distributed_token_key].keys())
            distributed_token_dict = {}
            batch_dict_worker_labels = {}
            batch_id_source_dict = {}
            for worker in list(workers):
                batch_source_list_for_worker = distributed_tokens_dict[distributed_token_key][worker]
                for value in batch_source_list_for_worker:
                    source_name = value[0]
                    batch_id = value[1]
                    labels = worker_name_labels_dict[source_name][worker]["labels"]
                    try:
                        batch_dict_worker_labels[source_name].update({batch_id: labels[0]})
                    except:
                        batch_dict_worker_labels[source_name] = {batch_id: labels[0]}
                    try: 
                        distributed_token_dict[source_name][worker] = labels
                    except:
                        distributed_token_dict[source_name] = {worker : labels}
                    try:
                        batch_id_source_dict[source_name][batch_id].append(worker)
                    except:
                        try:
                            batch_id_source_dict[source_name].update({batch_id : [worker]})
                        except:
                            batch_id_source_dict[source_name] = {batch_id : [worker]}
                   
                
            class_actual_predict_dict = {}
            for source_name in list(batch_id_source_dict.keys()):
                batch_id_dict = batch_id_source_dict[source_name]
                for batch_id_val in list(batch_id_dict.keys()):
                    class_predict_list = []
                    workers_list = batch_id_dict[batch_id_val]
                    labels_list = distributed_token_dict[source_name]
                    cycle = int(batch_id_val)
                    start_index = cycle * batch_size
                    end_index = (cycle + 1) * batch_size
                    for worker in workers_list:
                        label_list_worker = labels_list[worker][1][start_index:end_index]
                        class_predict_temp = label_list_worker.values.tolist()
                        if(class_predict_list == []):
                            class_predict_list = class_predict_temp
                        else:
                            class_predict_list = self.add_lists_of_lists(class_predict_list, class_predict_temp)
                    try:
                        class_actual_predict_dict[source_name].update({batch_id_val: class_predict_list})
                    except:
                         class_actual_predict_dict[source_name] = {batch_id_val: class_predict_list}

          
            for class_index, class_name in enumerate(self.headers_list):
                class_actual_predict_full = []
                class_actual_list_full = []
                for source_name in list(batch_id_source_dict.keys()):
                    batch_id_dict = batch_id_source_dict[source_name]
                    for batch_id_val in list(batch_id_dict.keys()):
                        cycle = int(batch_id_val)
                        start_index = cycle * batch_size
                        end_index = (cycle + 1) * batch_size
                        class_predict_list_prev = class_actual_predict_dict[source_name][batch_id_val]
                        class_predict_list = []
                        class_actual_list  = [1 if label_num == class_index else 0 for label_num in batch_dict_worker_labels[source_name][batch_id_val][start_index:end_index]]
                        max_column_predict_index = self.argmax_axis_1(class_predict_list_prev)
                        max_column_predict_index = [int(predict_index) for predict_index in max_column_predict_index] 
                        class_predict_list = [1 if label_num == class_index else 0 for label_num in max_column_predict_index]
                        class_actual_predict_full.extend(class_predict_list) 
                        class_actual_list_full.extend(class_actual_list) 

                confusion_matrix = metrics.confusion_matrix(class_actual_list_full, class_actual_predict_full, labels=[0, 1]) # always 2x2 (one class vs rest)
                try:
                    confusion_matrix_distributed_dict[(distributed_token_key, class_name)] += confusion_matrix   
                except:
                    confusion_matrix_distributed_dict[(distributed_token_key, class_name)] = confusion_matrix

        if plot:
            self.print_plot(confusion_matrix_distributed_dict)
        return confusion_matrix_source_dict, confusion_matrix_distributed_dict

    def get_model_performence_stats_tiles(self , confusion_matrix_worker_dict , show : bool = False , saveToFile : bool = False, printStats = False) -> dict:
        """
        Returns a dictionary of {(worker, class): {Performence_Stat : VALUE}}} for each worker and class in the experiment.
        Performence Statistics Available are: TN, FP, FN, TP, Accuracy, Balanced Accuracy, Precision, Recall, True Negative Rate, Informedness, F1
        """
        assert self.experiment_flow_type == "classification", "This function is only available for classification experiments"
        distributed_token_performence = OrderedDict()
        for (token_name, class_name) in confusion_matrix_worker_dict.keys():
            distributed_token_performence[(token_name, class_name)] = OrderedDict()
            tn, fp, fn, tp = confusion_matrix_worker_dict[(token_name, class_name)].ravel()
            if printStats:
                LOG_INFO(f"distributed token {token_name} class: {class_name} tn: {tn}, fp: {fp}, fn: {fn}, tp: {tp}")
            tn = int(tn)
            fp = int(fp)
            fn = int(fn)
            tp = int(tp)
            acc = (tp + tn) / (tp + tn + fp + fn)
            ppv, tpr, tnr, bacc = binary_rates(tn, fp, fn, tp) # Precision, Recall, TNR, Balanced Accuracy (same conventions as Stats)
            inf = 2 * bacc - 1
            f1 = 2 * (ppv * tpr) / (ppv + tpr) if (ppv + tpr) > 0 else 0 # F1-Score

            distributed_token_performence[(token_name, class_name)]['TN'] = tn
            distributed_token_performence[(token_name, class_name)]['FP'] = fp
            distributed_token_performence[(token_name, class_name)]['FN'] = fn
            distributed_token_performence[(token_name, class_name)]['TP'] = tp
            distributed_token_performence[(token_name, class_name)]['Accuracy'] = acc
            distributed_token_performence[(token_name, class_name)]['Balanced Accuracy'] = bacc
            distributed_token_performence[(token_name, class_name)]['Precision'] = ppv
            distributed_token_performence[(token_name, class_name)]['Recall'] = tpr
            distributed_token_performence[(token_name, class_name)]['True Negative Rate'] = tnr
            distributed_token_performence[(token_name, class_name)]['Informedness'] = inf
            distributed_token_performence[(token_name, class_name)]['F1'] = f1
            
        df = pd.DataFrame.from_dict(distributed_token_performence, orient='index')
        stats = list(df.columns)
        df.reset_index(inplace=True)
        df.columns = ['Cluster', 'Class'] + stats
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


                  