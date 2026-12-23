################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Distributed configuration (dc_*.json) model of NerlPlanner (classic).

NerlPlanner (classic) is deprecated since 1.7.0: it edits legacy OpenNN-format
files only. import_dc_json refuses (IMPORT_DC_JSON_ISSUE_UNSUPPORTED, code -7)
every file it cannot export back without losing data - 1.7.0 native workers
(torch / onnx), collaborations, keys it does not know, workers that no client
hosts - and names every reason; such files are edited with NerlDesigner.
"""
from JsonElements import *
from collections import OrderedDict
from JsonElementWorker import *
from JsonDistributedConfigDefs import *

import json

KEY_COLLABORATIONS = "collaborations"

# the keys NerlPlanner (classic) reads and writes back; any other key would be dropped on export
DC_KNOWN_TOP_LEVEL_KEYS = (KEY_NERLNET_SETTINGS, MainServer.NAME, ApiServer.NAME, KEY_DEVICES, KEY_ROUTERS,
                           KEY_SOURCES, KEY_CLIENTS, KEY_WORKERS, KEY_MODEL_SHA)
DC_KNOWN_KEYS = OrderedDict([
    (KEY_NERLNET_SETTINGS, (KEY_FREQUENCY, KEY_BATCH_SIZE)),
    (MainServer.NAME, (PORT_FIELD, ARGS_FIELD)),
    (ApiServer.NAME, (PORT_FIELD, ARGS_FIELD)),
    (KEY_DEVICES, (NAME_FIELD, IPV4_FIELD, ENTITIES_FIELD)),
    (KEY_ROUTERS, (NAME_FIELD, PORT_FIELD, POLICY_FIELD)),
    (KEY_SOURCES, (NAME_FIELD, PORT_FIELD, FREQUENCY_FIELD, POLICY_FIELD, EPOCHS_FIELD, TYPE_FIELD)),
    (KEY_CLIENTS, (NAME_FIELD, PORT_FIELD, WORKERS_FIELD)),
    (KEY_WORKERS, (NAME_FIELD, WORKER_MODEL_SHA_FIELD)),
])


def _comma_names(value) -> list:
    return [x.strip() for x in str(value).split(",") if x.strip()] if value is not None else []


def unsupported_reasons(loaded_dict) -> list:
    """
    Every reason why NerlPlanner (classic) cannot edit loaded_dict (a parsed dc_*.json) without losing data.
    An empty list means the file is a legacy OpenNN-format distributed config the planner round-trips.
    """
    if not isinstance(loaded_dict, dict):
        return ["the file is not a JSON object"]
    reasons = []
    if KEY_COLLABORATIONS in loaded_dict:
        reasons.append(f"it has '{KEY_COLLABORATIONS}' (1.7.0 federated / collaboration groups)")
    unknown_top = [k for k in loaded_dict if k not in DC_KNOWN_TOP_LEVEL_KEYS and k != KEY_COLLABORATIONS]
    if unknown_top:
        reasons.append(f"unknown top-level keys: {', '.join(map(str, unknown_top))}")
    for section in (KEY_NERLNET_SETTINGS, MainServer.NAME, ApiServer.NAME):
        value = loaded_dict.get(section)
        if value is None:
            reasons.append(f"'{section}' is missing")
        elif not isinstance(value, dict):
            reasons.append(f"'{section}' is not an object")
        else:
            unknown = [k for k in value if k not in DC_KNOWN_KEYS[section]]
            if unknown:
                reasons.append(f"unknown keys in {section}: {', '.join(map(str, unknown))}")
    for section in (KEY_DEVICES, KEY_ROUTERS, KEY_SOURCES, KEY_CLIENTS, KEY_WORKERS):
        entries = loaded_dict.get(section, [])
        if not isinstance(entries, list):
            reasons.append(f"'{section}' is not a list")
            continue
        names = []
        for index, entry in enumerate(entries):
            if not isinstance(entry, dict):
                reasons.append(f"{section}[{index}] is not an object")
                continue
            label = entry.get(NAME_FIELD, index)
            names.append(label)
            unknown = [k for k in entry if k not in DC_KNOWN_KEYS[section]]
            if unknown:
                reasons.append(f"unknown keys in {section} '{label}': {', '.join(map(str, unknown))}")
        duplicates = sorted({str(n) for n in names if names.count(n) > 1})
        if duplicates:
            reasons.append(f"duplicated {section} names: {', '.join(duplicates)}")
    devices = [d for d in loaded_dict.get(KEY_DEVICES, []) if isinstance(d, dict)] if isinstance(loaded_dict.get(KEY_DEVICES), list) else []
    ips = [d.get(IPV4_FIELD) for d in devices]
    duplicated_ips = sorted({str(ip) for ip in ips if ips.count(ip) > 1})
    if duplicated_ips:
        reasons.append(f"devices share an ipv4 address: {', '.join(duplicated_ips)}")
    entity_names = [e.get(NAME_FIELD) for section in (KEY_ROUTERS, KEY_SOURCES, KEY_CLIENTS)
                    if isinstance(loaded_dict.get(section), list)
                    for e in loaded_dict[section] if isinstance(e, dict)]
    clashing = sorted({str(n) for n in entity_names if entity_names.count(n) > 1})
    if clashing:
        reasons.append(f"entity names used by more than one router / source / client: {', '.join(clashing)}")
    known_entities = set(entity_names) | {MainServer.NAME, ApiServer.NAME}
    for device in devices:
        undefined = [n for n in _comma_names(device.get(ENTITIES_FIELD)) if n not in known_entities]
        if undefined:
            reasons.append(f"device '{device.get(NAME_FIELD)}' hosts entities that are not defined: {', '.join(undefined)}")

    models = loaded_dict.get(KEY_MODEL_SHA, {})
    if not isinstance(models, dict):
        reasons.append(f"'{KEY_MODEL_SHA}' is not an object")
        models = {}
    workers = [w for w in loaded_dict.get(KEY_WORKERS, []) if isinstance(w, dict)] if isinstance(loaded_dict.get(KEY_WORKERS), list) else []
    used_shas = []
    for worker in workers:
        sha = worker.get(WORKER_MODEL_SHA_FIELD)
        used_shas.append(sha)
        if sha not in models:
            reasons.append(f"worker '{worker.get(NAME_FIELD)}' refers to a missing model_sha entry")
    native_workers = []
    for sha, model in models.items():
        owners = [str(w.get(NAME_FIELD)) for w in workers if w.get(WORKER_MODEL_SHA_FIELD) == sha] or [str(sha)[:12]]
        if not isinstance(model, dict):
            reasons.append(f"model_sha entry {str(sha)[:12]} is not an object")
            continue
        if not is_legacy_worker_dict(model):
            native_workers += owners
            continue
        unknown = unknown_legacy_worker_keys(model)
        if unknown:
            reasons.append(f"unknown keys in the model of worker(s) {', '.join(owners)}: {', '.join(map(str, unknown))}")
    if native_workers:
        reasons.append(f"workers that are not legacy OpenNN-format models (1.7.0 torch / onnx workers): {', '.join(native_workers)}")
    unused = [str(sha)[:12] for sha in models if sha not in used_shas]
    if unused:
        reasons.append(f"model_sha entries that no worker uses: {', '.join(unused)}")
    hosted = set()
    for client in loaded_dict.get(KEY_CLIENTS, []) if isinstance(loaded_dict.get(KEY_CLIENTS), list) else []:
        if isinstance(client, dict):
            hosted.update(_comma_names(client.get(WORKERS_FIELD)))
    orphans = [str(w.get(NAME_FIELD)) for w in workers if w.get(NAME_FIELD) not in hosted]
    if orphans:
        reasons.append(f"workers not attached to a client: {', '.join(orphans)}")
    return reasons


def unsupported_message(reasons : list) -> str:
    lines = "\n".join(f"- {r}" for r in reasons)
    return (f"NerlPlanner (classic) edits legacy OpenNN-format files only and cannot edit this file without losing data:\n"
            f"{lines}\nPlease {USE_NERLDESIGNER_HINT}.")


def _numeric(value):
    try:
        return float(value)
    except (TypeError, ValueError):
        return None


def dc_key_paths(dc_dict : dict) -> dict:
    """
    Flat {key path: value} view of a distributed config, independent of the order of lists and of the
    model sha strings: entities are keyed by name, the model of a worker is keyed by the worker's name,
    "_doc_*" keys are ignored.
    """
    paths = {}
    for key, value in dc_dict.items():
        if key in (KEY_NERLNET_SETTINGS, MainServer.NAME, ApiServer.NAME) and isinstance(value, dict):
            for k, v in value.items():
                paths[f"{key}.{k}"] = v
        elif key in (KEY_DEVICES, KEY_ROUTERS, KEY_SOURCES, KEY_CLIENTS, KEY_WORKERS) and isinstance(value, list):
            for index, entry in enumerate(value):
                if not isinstance(entry, dict):
                    paths[f"{key}[{index}]"] = entry
                    continue
                name = entry.get(NAME_FIELD, index)
                for k, v in entry.items():
                    if key == KEY_WORKERS and k == WORKER_MODEL_SHA_FIELD:
                        model = dc_dict.get(KEY_MODEL_SHA, {}).get(v) if isinstance(dc_dict.get(KEY_MODEL_SHA), dict) else None
                        if isinstance(model, dict):
                            for mk, mv in model.items():
                                if not is_doc_key(mk):
                                    paths[f"{key}[{name}].model.{mk}"] = mv
                        else:
                            paths[f"{key}[{name}].{k}"] = v
                    elif k != NAME_FIELD:
                        paths[f"{key}[{name}].{k}"] = v
                    else:
                        paths[f"{key}[{name}]"] = name
        elif key == KEY_MODEL_SHA:
            continue  # reached through the workers
        else:
            paths[key] = value
    return paths


def lost_key_paths(original : dict, exported : dict) -> list:
    """Key paths of original that exported does not keep with the same value (numbers compared numerically)."""
    before = dc_key_paths(original)
    after = dc_key_paths(exported)
    lost = []
    for path, value in before.items():
        if path not in after:
            lost.append(path)
            continue
        new_value = after[path]
        a, b = _numeric(value), _numeric(new_value)
        if a is not None and b is not None:
            if a != b:
                lost.append(path)
        elif str(value) != str(new_value):
            lost.append(path)
    return lost


#   from collections import OrderedDict
#values=json.loads(jsontext,object_pairs_hook=OrderedDict)

class JsonDistributedConfig():
    def __init__(self):
        self.main_dict = OrderedDict()
        self.ports_set = set()
        self.special_entities_list = [MainServer.NAME, ApiServer.NAME]
        self.reserved_names_set = set(self.special_entities_list)
        self.init_dictionary()
        self.default_frequency = None
    
    def init_dictionary(self):
        self.main_dict[KEY_NERLNET_SETTINGS] = None
        self.main_dict[MainServer.NAME] = None
        self.main_dict[ApiServer.NAME] = None
        self.main_dict[KEY_DEVICES] = OrderedDict()
        self.main_dict[KEY_ROUTERS] = OrderedDict()
        self.main_dict[KEY_SOURCES] = OrderedDict()
        self.main_dict[KEY_CLIENTS] = OrderedDict()
        self.main_dict[KEY_WORKERS] = OrderedDict()
        self.main_dict[KEY_MODEL_SHA] = OrderedDict()

    def clear(self):
        self.init_dictionary()

    def ports_find_conflicts(self):
        pass #TODO

    def ports_conflicts_fix(self):
        pass #TODO

    def main_server_device_validation(self):
        '''
        Main Server must appear in one of devices!
        '''
        for _ , dev in self.main_dict[KEY_DEVICES].items():
            if MainServer.NAME in dev.get_entities_names():
                return True
        return False

    def export_ready(self):
        main_server_exist = self.main_dict[MainServer.NAME] is not None
        api_server_exist = self.main_dict[ApiServer.NAME] is not None
        settings_exist = self.main_dict[KEY_NERLNET_SETTINGS] is not None
        return main_server_exist and api_server_exist and settings_exist

    def get_entities(self):
        special_entities = [x for x in list(self.reserved_names_set) if (x in self.main_dict) and self.main_dict [x]]
        return self.get_clients_names() + self.get_routers_names() + self.get_sources_names() + special_entities

    def add_nerlnet_settings(self, frequency : Frequency, batchsize : BatchSize):
        self.default_frequency = frequency
        settings_dict_content = [(KEY_FREQUENCY,frequency), (KEY_BATCH_SIZE, batchsize)]
        self.main_dict[KEY_NERLNET_SETTINGS] = OrderedDict(settings_dict_content)

    def clear_nerlnet_settings(self):
        self.default_frequency = None
        if self.main_dict[KEY_NERLNET_SETTINGS]:
            del(self.main_dict[KEY_NERLNET_SETTINGS][KEY_FREQUENCY]) 
            del(self.main_dict[KEY_NERLNET_SETTINGS][KEY_BATCH_SIZE])
    
    def clear_nerlnet_special_entities_settings(self):
         del (self.main_dict[MainServer.NAME])
         del (self.main_dict[ApiServer.NAME])

    def get_frequency(self):
        return self.default_frequency if self.default_frequency else None # returns Frequency or None
    
    def get_batch_size(self):
        batch_size_field_name = GetFields.get_batch_size_field_name()
        return self.main_dict[KEY_NERLNET_SETTINGS][GetFields.get_batch_size_field_name()] if batch_size_field_name in self.main_dict[KEY_NERLNET_SETTINGS] else None
        
    def get_main_server(self):
        return self.main_dict[MainServer.NAME]
    
    def get_api_server(self):
        return self.main_dict[ApiServer.NAME]

    def add_main_server(self, main_server : MainServer):
        self.main_dict[MainServer.NAME] = main_server

    def add_api_server(self, api_server : ApiServer):
        self.main_dict[ApiServer.NAME] = api_server

    def get_devices_names(self):
        return list(self.main_dict[KEY_DEVICES].keys())
    
    def get_device_by_name(self, name : str) -> Device:
        return self.main_dict[KEY_DEVICES][name] if name in self.main_dict[KEY_DEVICES] else None

    def get_device_by_entity(self, entity_name : str) -> Device:
        for device in self.main_dict[KEY_DEVICES]:
            device_inst = self.get_device_by_name(device)
            if entity_name in device_inst.get_entities_names():
                return device_inst
        return None

    def get_devices_ips(self):
        return list( dev.get_ip().get_address() for _ , dev in self.main_dict[KEY_DEVICES].items())
    
    def get_devices_entities(self):
        entities_list = []
        for _ , dev in self.main_dict[KEY_DEVICES].items():
            entities_list += dev.get_entities_names()
        return entities_list


    DEVICE_ADD_ISSUE_WITH_IP = -1
    DEVICE_ADD_ISSUE_WITH_NAME = -2
    DEVICE_ADD_SUCCESS = 0
    def add_device(self, device : Device) -> int:
        if device.get_name() in self.get_devices_names():
            return self.DEVICE_ADD_ISSUE_WITH_NAME
        if device.get_ip().get_address() in self.get_devices_ips():
            return self.DEVICE_ADD_ISSUE_WITH_IP
        
        self.main_dict[KEY_DEVICES][device.get_name()] = device
        return self.DEVICE_ADD_SUCCESS
    
    def remove_device(self, device_name : str):
        # device_inst = self.main_dict[KEY_DEVICES][device_name]
        # device_inst.entities_dict = None
        if device_name in self.main_dict[KEY_DEVICES]:
            del(self.main_dict[KEY_DEVICES][device_name]) 

    
    ENTITIY_TO_DEVICE_ADD_ISSUE_WITH_PORT = -1
    ENTITIY_TO_DEVICE_ADD_ISSUE_WITH_OTHER_DEVICE = -2
    ENTITIY_TO_DEVICE_ADD_ISSUE_WITH_NAME = -3
    ENTITIY_TO_DEVICE_ADD_SUCCESS = 0
    def add_entity_to_device(self, device_name : str , entity_name : str) -> int:
        '''
        Input device and entity names that exist in json DC database
        '''
        if (device_name in self.main_dict[KEY_DEVICES]) and (entity_name in self.get_entities()):
            for dev_name in self.get_devices_names(): # check if the entities is used
                dev_inst = self.main_dict[KEY_DEVICES][dev_name]
                if entity_name in dev_inst.get_entities_names():
                    return self.ENTITIY_TO_DEVICE_ADD_ISSUE_WITH_OTHER_DEVICE
            device_inst = self.get_device_by_name(device_name)
            entity_inst = self.get_entity(entity_name)
            if device_inst.duplicated_ports_validator(entity_inst.get_port()):  # check if the port is used by other device 
                return self.ENTITIY_TO_DEVICE_ADD_ISSUE_WITH_PORT
            device_inst.add_entity(entity_inst)
        else:
            return self.ENTITIY_TO_DEVICE_ADD_ISSUE_WITH_NAME
        return self.ENTITIY_TO_DEVICE_ADD_SUCCESS

    def remove_entity_from_device(self, entity_name : str):
        for dev_name in self.get_devices_names():
            dev_inst = self.main_dict[KEY_DEVICES][dev_name]
            if entity_name in dev_inst.get_entities_names():
                if dev_inst.remove_entity(entity_name):
                    return True
        return False


    def add_client(self, client : Client): 
        '''
        return false if name is being used
        '''     
        client_name = client.get_name()
        if client_name in self.get_entities(): # no dups entities!
            return False
        if client_name in self.reserved_names_set:
            raise "reserved name is being used with a client!"
        else:
            self.main_dict[KEY_CLIENTS][client_name] = client
        return True
    
    def remove_client(self, client_name : str):
        if client_name in self.main_dict[KEY_CLIENTS]:
            del(self.main_dict[KEY_CLIENTS][client_name]) 
        self.remove_entity_from_device(client_name)

    def get_clients_names(self):
        return list(self.main_dict[KEY_CLIENTS].keys())
    
    def get_client_by_worker(self, worker_name : str):
        for client_inst , client in self.main_dict[KEY_CLIENTS].items():
            if worker_name in client.get_workers_names():
                return client
        return None
    
    def get_owned_workers_by_clients_dict(self) -> list:
        owned_workers_dict = {}
        for client_name , client in self.main_dict[KEY_CLIENTS].items():
            for worker in client.get_workers_names():
                owned_workers_dict[worker] = client_name
        return owned_workers_dict

    def get_entity(self, entity_name : str):
        '''
        Less safe function since it searches all dictionaries
        '''
        for entity_type in [KEY_ROUTERS, KEY_CLIENTS, KEY_SOURCES]:
            if entity_name in self.main_dict[entity_type]:
                return self.main_dict[entity_type][entity_name]
        if entity_name in self.special_entities_list:
            return self.main_dict[entity_name]
        return None

    def get_entity_with_type(self, entity_name : str, entity_type):
        if entity_type in [KEY_ROUTERS, KEY_CLIENTS, KEY_SOURCES]:
            return self.main_dict[entity_type][entity_name] if entity_name in self.main_dict[entity_type] else None
        raise f"bad entity type {entity_type} is not one of KEY_ROUTERS, KEY_CLIENTS, KEY_SOURCE"

    def get_client(self, client_name : str) -> Client: 
        return self.get_entity_with_type(client_name, KEY_CLIENTS)
    
    def get_clients_workers(self):
        workers_list = []
        for _ , client in self.main_dict[KEY_CLIENTS].items():
            workers_list += client.get_workers_names()
        return workers_list

    def add_router(self, router : Router): 
        '''
        return false if name is being used
        '''      
        router_name = router.get_name()
        if router_name in self.get_entities():
            return False
        if router_name in self.reserved_names_set:
            raise "reserved name is being used with a client!"
        else:
            self.main_dict[KEY_ROUTERS][router_name] = router
        return True
    
    def remove_router(self, router_name : str):
        self.remove_entity_from_device(router_name)
        if router_name in self.get_routers_names():
            del self.main_dict[KEY_ROUTERS][router_name]

    def get_router(self, router_name : str) -> Router:
        return self.get_entity_with_type(router_name, KEY_ROUTERS)

    def get_routers_names(self):
        return list(self.main_dict[KEY_ROUTERS].keys())
    
    def add_source(self, source : Source): 
        '''
        return false if name is being used
        '''
        source_name = source.get_name()
        if source_name in self.get_entities():
            return False
        if source_name in self.reserved_names_set:
            raise "reserved name is being used with this client!"
        else:
            self.main_dict[KEY_SOURCES][source_name] = source
        return True
    
    def remove_source(self, source_name : str):
        self.remove_entity_from_device(source_name)
        if source_name in self.get_sources_names():
            del self.main_dict[KEY_SOURCES][source_name]
 
    def get_source(self, source_name : str) -> Source:
        return self.get_entity_with_type(source_name, KEY_SOURCES)
    
    def get_sources_names(self):
        return list(self.main_dict[KEY_SOURCES].keys())

    def add_worker(self, worker : Worker):
        worker_name = worker.get_name()
        workers_names_list = list(self.main_dict[KEY_WORKERS].keys())
        if worker_name in self.get_entities():
            return False
        if worker_name in workers_names_list:
            return False
        if worker_name in self.reserved_names_set:
            raise "reserved name is being used with this worker!"
        else: 
            self.main_dict[KEY_WORKERS][worker_name] = worker # Save the woker instance into dictionary
            worker_sha = worker.get_sha() # generate sha of worker
            if worker_sha not in self.main_dict[KEY_MODEL_SHA]:
                self.main_dict[KEY_MODEL_SHA][worker_sha] = [worker_name]
            else:
                self.main_dict[KEY_MODEL_SHA][worker_sha].append(worker_name)
        return True
    
    def remove_worker(self, worker_name : str):
        if worker_name in self.get_workers_names_list():
            worker_sha = self.main_dict[KEY_WORKERS][worker_name].get_sha()
            del self.main_dict[KEY_WORKERS][worker_name]
            self.main_dict[KEY_MODEL_SHA][worker_sha].remove(worker_name)
            if len(self.main_dict[KEY_MODEL_SHA][worker_sha]) == 0:
                del self.main_dict[KEY_MODEL_SHA][worker_sha]
    
    def get_worker(self, worker_name : str) -> Worker:
        return self.main_dict[KEY_WORKERS][worker_name]
    
    def get_workers_dict(self):
        return self.main_dict[KEY_WORKERS]

    def get_workers_names_list(self):
        return list(self.main_dict[KEY_WORKERS].keys())

    def reserved_name(self, name):
        return name in self.reserved_names_set
    

    EXPORT_DC_JSON_SUCCESS = 0
    EXPORT_DC_JSON_ISSUE_NO_SPECIAL_ENTITIES_OR_SETTINGS = -1
    EXPORT_DC_JSON_ISSUE_MAIN_SERVER_HAS_NO_DEVICE = -2
    def export_dc_json(self, file_path : str):
        if not self.export_ready():
            return self.EXPORT_DC_JSON_ISSUE_NO_SPECIAL_ENTITIES_OR_SETTINGS
        if not self.main_server_device_validation():
            return self.EXPORT_DC_JSON_ISSUE_MAIN_SERVER_HAS_NO_DEVICE

        json_obj = json.dumps(self.build_dc_dict(), indent=4)

        # Writing to sample.json
        with open(file_path, "w") as outfile:
            outfile.write(json_obj)

        return self.EXPORT_DC_JSON_SUCCESS

    def build_dc_dict(self) -> OrderedDict:
        '''
        The distributed config as written by export_dc_json (requires export_ready()).
        '''
        final_dc_dict = OrderedDict()
        frequency_tuple = self.main_dict[KEY_NERLNET_SETTINGS][KEY_FREQUENCY].get_as_tuple()
        batch_size_tuple = self.main_dict[KEY_NERLNET_SETTINGS][KEY_BATCH_SIZE].get_as_tuple()
        final_dc_dict[KEY_NERLNET_SETTINGS] = OrderedDict([frequency_tuple, batch_size_tuple])
        final_dc_dict[MainServer.NAME] = self.main_dict[MainServer.NAME].get_as_dict()
        final_dc_dict[ApiServer.NAME] = self.main_dict[ApiServer.NAME].get_as_dict()

        final_dc_dict[KEY_DEVICES] = []
        for _ , device in self.main_dict[KEY_DEVICES].items():
            final_dc_dict[KEY_DEVICES].append(device.get_as_dict())

        final_dc_dict[KEY_ROUTERS] = []
        for _ , router in self.main_dict[KEY_ROUTERS].items():
            final_dc_dict[KEY_ROUTERS].append(router.get_as_dict())

        final_dc_dict[KEY_SOURCES] = []
        for _ , source in self.main_dict[KEY_SOURCES].items():
            final_dc_dict[KEY_SOURCES].append(source.get_as_dict())

        final_dc_dict[KEY_CLIENTS] = []
        for _ , client in self.main_dict[KEY_CLIENTS].items():
            final_dc_dict[KEY_CLIENTS].append(client.get_as_dict())

        final_dc_dict[KEY_WORKERS] = []
        final_dc_dict[KEY_MODEL_SHA] = {}

        workers_of_clients_list = self.get_owned_workers_by_clients_dict().keys()
        for worker_name in workers_of_clients_list:
            worker = self.main_dict[KEY_WORKERS][worker_name]
            worker_sha = worker.get_sha()
            worker_model_ptr = OrderedDict([(NAME_FIELD, worker_name),(WORKER_MODEL_SHA_FIELD, worker_sha)])
            final_dc_dict[KEY_WORKERS].append(worker_model_ptr)
            if worker_sha not in final_dc_dict[KEY_MODEL_SHA]:
                final_dc_dict[KEY_MODEL_SHA][worker_sha] = worker.get_as_dict()  

        return final_dc_dict

    IMPORT_DC_JSON_SUCCESS  = (0, '')
    IMPORT_DC_JSON_ISSUE_LOADING_FILE = (-1, 'loading file!')
    IMPORT_DC_JSON_ISSUE_MAINSERVER = (-2, 'importing main server!')
    IMPORT_DC_JSON_ISSUE_APISERVER = (-3, 'importing api server!')
    IMPORT_DC_JSON_ISSUE_MISSING_MODEL = (-4, 'missing mode')
    IMPORT_DC_JSON_ISSUE_CLIENT_WORKER_IS_MISSING = (-5, 'a client cannot import its worker')
    IMPORT_DC_JSON_ISSUE_DEVICE_MISSING_AN_ENTITY = (-6, 'a device cannot import its entity')
    IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE = -7  # message names every reason (unsupported_message)
    IMPORT_DC_JSON_ISSUE_INVALID_VALUES_CODE = -8
    def import_dc_json(self, json_file_path : str) :
        '''
        Returns (code, message): IMPORT_DC_JSON_SUCCESS, or an issue. Never raises: a file NerlPlanner (classic)
        cannot round-trip is refused with code IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE (-7).
        On an issue the instance may hold a partial import: callers import into a fresh instance.
        '''
        try:
            with open(json_file_path, 'r') as dc_loaded:
                loaded_dc_dict = json.load(dc_loaded, object_pairs_hook=OrderedDict)
        except (OSError, UnicodeDecodeError, ValueError) as err:
            return (self.IMPORT_DC_JSON_ISSUE_LOADING_FILE[0], f"{self.IMPORT_DC_JSON_ISSUE_LOADING_FILE[1]} {err}")
        return self.import_dc_dict(loaded_dc_dict)

    def import_dc_dict(self, loaded_dc_dict) :
        if not loaded_dc_dict or not isinstance(loaded_dc_dict, dict):
            return self.IMPORT_DC_JSON_ISSUE_LOADING_FILE
        if MainServer.NAME not in loaded_dc_dict:
            return self.IMPORT_DC_JSON_ISSUE_MAINSERVER
        if ApiServer.NAME not in loaded_dc_dict:
            return self.IMPORT_DC_JSON_ISSUE_APISERVER
        reasons = unsupported_reasons(loaded_dc_dict)
        if reasons:
            return (self.IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE, unsupported_message(reasons))
        try:
            result = self._import_loaded_dc_dict(loaded_dc_dict)
            if result != self.IMPORT_DC_JSON_SUCCESS:
                return result
            # safety net: refuse anything export would not write back as it was read
            lost = lost_key_paths(loaded_dc_dict, self.build_dc_dict())
        except Exception as err:  # malformed values (e.g. a port that is not a number)
            return (self.IMPORT_DC_JSON_ISSUE_INVALID_VALUES_CODE, f"invalid values ({type(err).__name__}: {err})")
        if lost:
            return (self.IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE,
                    unsupported_message([f"values NerlPlanner (classic) cannot write back: {', '.join(lost)}"]))
        return self.IMPORT_DC_JSON_SUCCESS

    def _import_loaded_dc_dict(self, loaded_dc_dict) :

        # main server
        port = loaded_dc_dict[MainServer.NAME][GetFields.get_port_field_name()]
        args = loaded_dc_dict[MainServer.NAME][GetFields.get_args_field_name()]
        self.add_main_server(MainServer(port, args))

        # api server
        port = loaded_dc_dict[ApiServer.NAME][GetFields.get_port_field_name()]
        args = loaded_dc_dict[ApiServer.NAME][GetFields.get_args_field_name()]
        self.add_api_server(ApiServer(port, args))

        # settings
        frequency = Frequency(loaded_dc_dict[KEY_NERLNET_SETTINGS][KEY_FREQUENCY])
        batch_size = BatchSize(loaded_dc_dict[KEY_NERLNET_SETTINGS][KEY_BATCH_SIZE])
        self.add_nerlnet_settings(frequency, batch_size)

        # workers
        list_of_workers_mapping_names_to_sha = loaded_dc_dict[KEY_WORKERS]
        dict_of_models_by_sha = loaded_dc_dict[KEY_MODEL_SHA]

        for worker_dict in list_of_workers_mapping_names_to_sha:
            worker_name = worker_dict[NAME_FIELD]
            worker_model_sha = worker_dict[WORKER_MODEL_SHA_FIELD]
            if worker_model_sha not in dict_of_models_by_sha:
                return self.IMPORT_DC_JSON_ISSUE_MISSING_MODEL
            else:
                model_dict = dict_of_models_by_sha[worker_model_sha]
                new_loaded_worker = Worker.load_from_dict(model_dict)
                if new_loaded_worker is None:  # unsupported_reasons refuses these first
                    return (self.IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE, unsupported_message([f"worker '{worker_name}' is not a legacy OpenNN-format model"]))
                new_loaded_worker.set_name(worker_name)
                if not self.add_worker(new_loaded_worker):
                    return (self.IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE, unsupported_message([f"worker name '{worker_name}' is used twice"]))

        # clients
        list_of_clients_dicts = loaded_dc_dict[KEY_CLIENTS]
        for client_dict in list_of_clients_dicts:
            client_name = client_dict[NAME_FIELD]
            client_port = client_dict[GetFields.get_port_field_name()]
            client_workers_str = client_dict[GetFields.get_workers_field_name()]
            new_loaded_client = Client(client_name, client_port)
            # add workers to new loaded client:
            for worker_name in _comma_names(client_workers_str):
                if worker_name not in self.main_dict[KEY_WORKERS]:
                    return self.IMPORT_DC_JSON_ISSUE_CLIENT_WORKER_IS_MISSING
                else:
                    client_new_worker_sha = self.main_dict[KEY_WORKERS][worker_name].get_sha()
                    new_loaded_client.add_worker(worker_name,client_new_worker_sha)
            self.add_client(new_loaded_client) # add client to main_dict
        
        # routers
        list_of_routers_dicts = loaded_dc_dict[KEY_ROUTERS]
        for router_dict in list_of_routers_dicts:
            router_name = router_dict[NAME_FIELD]
            router_port = router_dict[GetFields.get_port_field_name()]
            router_policy = router_dict[GetFields.get_policy_field_name()]
            self.add_router(Router(router_name, router_port, router_policy))

        # sources
        list_of_sources_dicts = loaded_dc_dict[KEY_SOURCES]
        for source_dict in list_of_sources_dicts:
            source_name = source_dict[NAME_FIELD]
            source_port = source_dict[GetFields.get_port_field_name()]
            source_frequency = source_dict[GetFields.get_frequency_field_name()]
            source_epochs = source_dict[GetFields.get_epochs_field_name()]
            source_policy = source_dict[GetFields.get_policy_field_name()]
            source_type = source_dict[GetFields.get_source_type_field_name()]
            self.add_source(Source(source_name, source_port, source_frequency, source_policy, source_epochs, source_type))

        #devices
        list_of_devices_dicts = loaded_dc_dict[KEY_DEVICES]
        for device_dict in list_of_devices_dicts:
            device_name = device_dict[NAME_FIELD]
            device_ipv4 = device_dict[GetFields.get_ipv4_field_name()]
            entities = device_dict[GetFields.get_entities_field_name()]
            new_device_loaded = Device(device_ipv4, device_name)
            for entity_name in _comma_names(entities):
                entity_inst = self.get_entity(entity_name)
                if entity_inst is None:
                    return self.IMPORT_DC_JSON_ISSUE_DEVICE_MISSING_AN_ENTITY
                new_device_loaded.add_entity(entity_inst)
            self.add_device(new_device_loaded)

        return self.IMPORT_DC_JSON_SUCCESS
        
    def clear_nerlplanner(self):
        self.clear()
        self.default_frequency = None
        