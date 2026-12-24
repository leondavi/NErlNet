################################################
# Nerlnet - 2024 GPL-3.0 license
# Authors: Ohad Adi, Noa Shapira, David Leon
################################################

from logger import *

class BatchDB():
    # one BatchDB per result of a phase (a long training phase keeps millions): no per-instance __dict__
    __slots__ = ('batch_id', 'source_name', 'tensor_data', 'duration', 'batch_timestamp', 'distributed_token')

    def __init__(self, batch_id, source_name, tensor_data, duration, distributed_token, batch_timestamp):
        self.batch_id = batch_id
        self.source_name = source_name
        self.tensor_data = tensor_data
        self.duration = duration
        self.batch_timestamp = batch_timestamp
        self.distributed_token = distributed_token

    def get_source_name(self):
        return self.source_name

    def get_batch_id(self):
        return self.batch_id
    
    def get_tensor_data(self):
        return self.tensor_data

    def get_distributed_token(self):
        return self.distributed_token


class WorkerModelDB():
    def __init__(self, worker_name):
        self.batches_dict = {} # (source_name, batch_id) -> BatchDB (its batch_timestamp: get_batch_timestamp)
        self.source_names = {} # sources this worker reported results of (insertion ordered set)
        self.warn_override = False
        self.worker_name = worker_name

    def create_batch(self, batch_id, source_name, tensor_data, duration, distributed_token, batch_timestamp):
        batch_key = (source_name, batch_id)
        if batch_key in self.batches_dict:
            if not self.warn_override:
                LOG_WARNING(f"Override batches from batch id: {batch_id} in worker {self.worker_name} in source {source_name}.")
                self.warn_override = True
        # keyed by batch (not by timestamp): two batches may share a timestamp and an override replaces the old one
        self.batches_dict[batch_key] = BatchDB(batch_id, source_name, tensor_data, duration, distributed_token, batch_timestamp)
        self.source_names[source_name] = True

    def get_batch(self, source_name, batch_id):
        if (source_name, batch_id) in self.batches_dict.keys():
            return self.batches_dict[(source_name, batch_id)]
        return None
    
    def get_total_batches(self):
        return len(self.batches_dict)

    def get_source_names(self) -> list:
        """Sources of the batches of this worker (in the order of their first result)."""
        return list(self.source_names)

    def has_source(self, source_name) -> bool:
        return source_name in self.source_names
    
    def get_total_batches_per_source(self, source_name):
        return len([batch_db for batch_db in self.batches_dict.values() if batch_db.source_name == source_name])
    
    def get_worker_name(self):
        return self.worker_name

    def get_batch_timestamp(self, source_name, batch_id):
        batch_db = self.batches_dict.get((source_name, batch_id))
        return batch_db.batch_timestamp if batch_db is not None else None

    def get_batches_ts_tensor_data_dict(self):
        batches_ts_tensor_data_dict = {}
        for batch_db in self.batches_dict.values():
            batches_ts_tensor_data_dict[batch_db.batch_timestamp] = batch_db.tensor_data
        return batches_ts_tensor_data_dict
    
    def get_batches_batchid_tensor_data_dict(self):
        batches_batchid_tensor_data_dict = {}
        for batch_db in self.batches_dict.values():
            batches_batchid_tensor_data_dict[(batch_db.get_source_name(), int(batch_db.batch_id))] = batch_db.tensor_data
        return batches_batchid_tensor_data_dict
    
    def get_batches_dict(self):
        return self.batches_dict
class ClientModelDB():
    def __init__(self):
        self.workers_model_db_dict = {}

    def create_worker(self, worker_name):
        self.workers_model_db_dict[worker_name] = WorkerModelDB(worker_name)

    def get_worker(self, worker_name):
        if worker_name not in self.workers_model_db_dict:
            self.create_worker(worker_name)
        return self.workers_model_db_dict[worker_name]
    
    def get_worker_model_db_dict(self):
        return self.workers_model_db_dict

class NerlModelDB():
    def __init__(self, phase: str):
        self.clients_model_db_dict = {} # dictionary of client_name -> ClientModelDB
        self.phase = phase
    
    def create_client(self, client_name):
        self.clients_model_db_dict[client_name] = ClientModelDB()

    def get_client(self, client_name):
        if client_name not in self.clients_model_db_dict:
            self.create_client(client_name)
        return self.clients_model_db_dict[client_name]
    
    def get_client_names(self):
        return list(self.clients_model_db_dict.keys())
    
    def get_workers_model_db_list(self):
        workers_model_db_list = []
        for client_name in self.clients_model_db_dict.keys():
            workers_model_db_list.extend(list(self.clients_model_db_dict[client_name].get_worker_model_db_dict().values()))
        return workers_model_db_list
    
    # this happanes when all data receive 
    # Todo tabel batch id on workers the values will be average duration
    # Todo tabel source name ,batch id, worker name the value will be tesnor data