################################################
# Nerlnet - 2023 GPL-3.0 license
# Authors: Haran Cohen, David Leon, Dor Yerchi #
################################################

import sys
import os
import hashlib
import posixpath
from definitions import *
import nerl_paths

# Devices stage shipped ONNX Runtime artifacts under the logical path onnx/models/<sha>/<file name>
# of their runtime root (mirrors TORCH_REMOTE_MODEL_ROOT; the Erlang side maps it to its ONNX models dir)
ONNX_REMOTE_MODEL_ROOT = nerl_paths.ONNX_MODELS_SUBDIR
# keys of the object form of "onnx_training_artifacts" (ORT on-device training artifacts)
ONNX_TRAINING_ARTIFACT_KEYS = ('training_model', 'eval_model', 'optimizer_model', 'checkpoint')

# nerlPlanner modules of the checkout this file belongs to (never through a system-wide link)
_SRC_PY_DIR = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
for _path in (os.path.join(_SRC_PY_DIR, 'nerlPlanner'), _SRC_PY_DIR): # both paths for vscode intellisense
    if _path not in sys.path:
        sys.path.insert(0, _path)

from logger import *
from nerlPlanner.JsonDistributedConfigDefs import *
from nerlPlanner.JsonElements import GetFields

def check_staged_assets(assets: dict):
    """
    Raises ValueError when a model file cannot be staged on the devices: its sha directory or
    file name breaks the /sendJsons upload rules of the devices (nerl_paths.staged_file_name_error),
    or two different files would be staged at the same device path (e.g. fp32/mnist.onnx and
    fp16/mnist.onnx of one model: the last one would overwrite the first).
    """
    staged = {}
    for asset in assets.values():
        field = asset['path_field'] or 'external data'
        remote_path = asset['remote_path']
        sha_dir, file_name = posixpath.split(remote_path)
        error = nerl_paths.upload_name_error(posixpath.basename(sha_dir))
        what = f"the model sha '{asset['sha']}'"
        if error is None:
            error = nerl_paths.staged_file_name_error(file_name)
            what = f"the file name '{file_name}'"
        if error is not None:
            raise ValueError(f"Model {asset['sha']} ({field}): {asset['local_path']} cannot be shipped "
                             f"to the devices: {what} is refused ({error}). Rename it.")
        other = staged.setdefault(remote_path, asset)
        if other is not asset and other['checksum'] != asset['checksum']:
            raise ValueError(f"Model {asset['sha']}: {other['local_path']} ({other['path_field'] or 'external data'}) and {asset['local_path']} "
                             f"({field}) would both be staged as {remote_path} on the devices. "
                             f"Give the files different names (e.g. mnist_fp16.onnx).")

#import globalVars as globe
API_SERVER_STR = GetFields.get_api_server_field_name()
MAIN_SERVER_STR = GetFields.get_main_server_field_name()

# types
TYPE_CLIENT = "client"
TYPE_WORKER = "worker"
TYPE_SOURCE = "source"
TYPE_ROUTER = "router"
TYPE_WORKER = "worker"
TYPE_MAIN_SERVER = "mainServer"

class NetworkComponents():

    def __init__(self, dc_json: dict, dc_dir: str = None):
        # Loading the data in JSON format:
        self.jsonData = dc_json
        # folder of the dc file: relative model paths (pt_path, onnx_path, ...) are resolved against it first
        self.dc_dir = os.path.abspath(dc_dir) if dc_dir else None

        # Initializing lists for all the relevant components names:
        self.devicesIp = []
        self.clients = []
        self.workers = []
        self.sources = []
        self.sourcesPolicies = []
        self.sourceEpochs = {}
        self.routers = []
        self.sources_policy_dict = {}
        

        # Initializing maps
        self.map_worker_to_client = {}
        self.map_entity_to_device = {}
        self.map_device_to_ip = {}
        self.map_name_to_type = {}
        self.worker_to_model_sha = {}
        self.model_sha_map = self.jsonData.get(KEY_MODEL_SHA, {})
        self.torch_model_assets = {}
        self.onnx_model_assets = {}

        # Getting the desired batch size:
        self.batchSize = int(self.jsonData[KEY_NERLNET_SETTINGS][KEY_BATCH_SIZE])
        self.frequency = int(self.jsonData[KEY_NERLNET_SETTINGS][KEY_FREQUENCY])

        # Getting the names of all the devices:
        devicesJsons = self.jsonData[GetFields.get_devices_field_name()]

        for device in devicesJsons:
            self.devicesIp.append(device[GetFields.get_ipv4_field_name()])
            for entity_name in device[GetFields.get_entities_field_name()].split(','):
                self.map_entity_to_device[entity_name] = device[GetFields.get_name_field_name()]
                self.map_device_to_ip[device[GetFields.get_name_field_name()]] = device[GetFields.get_ipv4_field_name()]

        # Getting the address of the main server:
        self.mainServerIp, self.mainServerPort = self.get_main_server_ip_port()
        self.apiServerIp, self.apiServerPort = self.get_api_server_ip_port()

        # Getting the address for the receiver:
        self.receiverIp = self.apiServerIp
        self.receiverPort =  self.apiServerPort

        # Getting the names of all the clients and workers:
        clientsJsons = self.jsonData[GetFields.get_clients_field_name()]

        for client_dict in clientsJsons:
            self.clients.append(client_dict[GetFields.get_name_field_name()])
            subWorkers = client_dict[GetFields.get_workers_field_name()].split(',') # list
            for worker_name in subWorkers:
                self.map_worker_to_client[worker_name] = client_dict[GetFields.get_name_field_name()] # map worker name to client name
            # Add every sub-worker of this client, to the general workers list:
            self.workers.extend(subWorkers)
            self.map_name_to_type[client_dict[GetFields.get_name_field_name()]] = TYPE_CLIENT

        workers_section = self.jsonData.get(GetFields.get_workers_field_name(), [])
        for worker_def in workers_section:
            worker_name = worker_def.get(GetFields.get_name_field_name())
            worker_sha = worker_def.get(WORKER_MODEL_SHA_FIELD)
            if worker_name and worker_sha:
                self.worker_to_model_sha[worker_name] = worker_sha

        # Getting the names of all the sources:
        sourcesJsons = self.jsonData[GetFields.get_sources_field_name()]
        for source in sourcesJsons:
            self.sources.append(source[GetFields.get_name_field_name()])
            self.sourcesPolicies.append(source[GetFields.get_policy_field_name()])
            self.sourceEpochs[source[GetFields.get_name_field_name()]] = source[GetFields.get_epochs_field_name()]
            self.map_name_to_type[source[GetFields.get_name_field_name()]] = TYPE_SOURCE
            self.sources_policy_dict[source[GetFields.get_name_field_name()]] = source[GetFields.get_policy_field_name()]

        # Getting the names of all the routers:
        routersJsons = self.jsonData[GetFields.get_routers_field_name()]
        for router in routersJsons:
            self.routers.append(router[GetFields.get_name_field_name()])
            self.map_name_to_type[router[GetFields.get_name_field_name()]] = TYPE_ROUTER

        self.torch_model_assets = self._extract_torch_assets()
        self.onnx_model_assets = self._extract_onnx_assets()


    def get_map_worker_to_client(self):
        return self.map_worker_to_client
    
    def get_source_epochs_dict(self):
        return self.sourceEpochs
    
    def get_client_name_by_worker_name(self, worker_name):
        return self.map_worker_to_client[worker_name]

    def get_main_server_ip_port(self):
        main_server_port = self.jsonData[MAIN_SERVER_STR][GetFields.get_port_field_name()]
        main_server_ip = self.map_device_to_ip[self.map_entity_to_device[MAIN_SERVER_STR]]
        return main_server_ip, main_server_port
    
    def get_api_server_ip_port(self):
        api_server_port = self.jsonData[API_SERVER_STR][GetFields.get_port_field_name()]
        api_server_ip = self.map_device_to_ip[self.map_entity_to_device[API_SERVER_STR]]
        return api_server_ip, api_server_port
    
    def get_freq(self):
        return self.frequency
    
    def get_batch_size(self):
        return self.batchSize
    
    def get_num_of_sources(self):
        return len(self.sources)
    
    def get_workers_list(self):
        return self.workers

    def printComponents(self):
        LOG_INFO(f"\nNetwork components:\n \
                Receiver's Address: http://{self.receiverIp}:{self.receiverPort}\n \
                Frequency: {self.frequency} [batches/sec]\n \
                Batchsize: {self.batchSize} [samples]\n \
                devicesIp: {self.devicesIp}\n \
                mainServerIp: {self.mainServerIp}\n \
                mainServerPort: {self.mainServerPort}\n \
                apiServerIp: {self.apiServerIp}\n \
                apiServerPort: {self.apiServerPort}\n \
                Clients: {self.clients}\n \
                Workers: {self.workers}\n \
                Sources: {self.sources}\n \
                Routers: {self.routers}")

    def has_torch_models(self) -> bool:
        return bool(self.torch_model_assets)

    def get_torch_model_assets(self):
        """All model artifacts shipped to the devices with the json files.

        Torch assets (pt_path) and ONNX Runtime assets (onnx_path, onnx_training_artifacts)
        share this dictionary so the existing transfer path ships both. Every asset holds
        'path_field' - the model_sha field that refers to the file ('pt_path', 'onnx_path'
        or 'onnx_training_artifacts'), or None for a file staged next to its model without a field
        of its own (ONNX external data); devices locate staged files by <root>/<sha>/<file name>.
        """
        assets = dict(self.torch_model_assets)
        assets.update(self.onnx_model_assets)
        return assets

    def get_onnx_model_assets(self):
        return dict(self.onnx_model_assets)

    def _extract_onnx_assets(self):
        """ONNX Runtime models (infraType 'onnx' or '3'): the .onnx file (onnx_path) and the optional
        training artifacts (onnx_training_artifacts: a file, or a directory whose files are shipped)."""
        assets = {}
        if not self.model_sha_map:
            return assets

        for model_sha, model_payload in self.model_sha_map.items():
            infra_type = str(model_payload.get('infraType', '')).lower()
            if infra_type not in ('onnx', '3'):
                continue

            onnx_path = model_payload.get('onnx_path')
            if not onnx_path:
                raise ValueError(f"ONNX model {model_sha} needs 'onnx_path' in distributed config")
            resolved_path = self._resolve_asset_path(onnx_path)
            actual_checksum = self._calculate_sha256(resolved_path)
            expected_checksum = model_payload.get('onnx_checksum')
            if expected_checksum and str(expected_checksum).lower() not in ('placeholder', 'none'):
                if actual_checksum.lower() != str(expected_checksum).lower():
                    raise ValueError(f"Checksum mismatch for ONNX model {model_sha}")
            assets[model_sha] = self._onnx_asset(model_sha, resolved_path, 'onnx_path', actual_checksum)

            fp16_path = model_payload.get('onnx_fp16_path')
            if fp16_path:
                resolved_fp16 = self._resolve_asset_path(fp16_path)
                assets[f"{model_sha}:fp16"] = self._onnx_asset(model_sha, resolved_fp16, 'onnx_fp16_path',
                                                               self._calculate_sha256(resolved_fp16))

            artifacts = model_payload.get('onnx_training_artifacts')
            if isinstance(artifacts, dict):
                # {"training_model", "eval_model", "optimizer_model", "checkpoint"} -> one asset per file;
                # path_field "onnx_training_artifacts.<key>" lets the DC rewrite target the nested entry
                for artifact_key in ONNX_TRAINING_ARTIFACT_KEYS:
                    artifact_path = artifacts.get(artifact_key)
                    if not artifact_path:
                        continue
                    resolved_artifact = self._resolve_asset_path(artifact_path)
                    assets[f"{model_sha}:training:{artifact_key}"] = self._onnx_asset(
                        model_sha, resolved_artifact, f'onnx_training_artifacts.{artifact_key}',
                        self._calculate_sha256(resolved_artifact))
            elif artifacts:
                artifacts_path = self._resolve_asset_dir(artifacts)
                if artifacts_path is not None:
                    # hidden files (.DS_Store, editor swap files) are not artifacts: devices refuse
                    # hidden upload names (nerl_tools:safe_upload_path/1)
                    files = sorted(os.path.join(artifacts_path, f) for f in os.listdir(artifacts_path)
                                   if os.path.isfile(os.path.join(artifacts_path, f)) and not f.startswith('.'))
                else:
                    files = [self._resolve_asset_path(artifacts)]
                for index, file_path in enumerate(files):
                    key = f"{model_sha}:training:{index}"
                    assets[key] = self._onnx_asset(model_sha, file_path, 'onnx_training_artifacts',
                                                   self._calculate_sha256(file_path))
                    if artifacts_path is not None:
                        # the dc field names the directory: on the devices it becomes onnx/models/<sha>
                        assets[key]['remote_field_value'] = posixpath.dirname(assets[key]['remote_path'])
        for key, asset in list(assets.items()):
            for location in self._onnx_external_data(asset):
                local_data = os.path.join(os.path.dirname(asset['local_path']), location)
                assets[f"{key}:external:{location}"] = self._onnx_asset(asset['sha'], local_data, None,
                                                                         self._calculate_sha256(local_data))
        check_staged_assets(assets)
        return assets

    @staticmethod
    def _onnx_external_data(asset) -> list:
        """
        External data files of an .onnx asset (initializer data stored outside the model, e.g.
        model.onnx.data): the devices load them relative to the model, so they are staged next
        to it (path_field None: not a dc field). Raises ValueError for files that cannot be.
        """
        local_path = asset['local_path']
        if not local_path.lower().endswith('.onnx'):
            return []
        try:
            from onnxTools.onnx_model_reader import external_data_locations, OnnxFormatError
        except ImportError:
            return []
        try:
            locations = external_data_locations(local_path)
        except (OnnxFormatError, OSError, ValueError) as error:
            LOG_WARNING(f"Model {asset['sha']}: cannot look for external data files of {local_path} ({error}) - the model is shipped alone")
            return []
        for location in locations:
            if os.path.isabs(location) or os.path.basename(location) != location or location in ('.', '..'):
                raise ValueError(f"Model {asset['sha']}: {local_path} keeps weights in the external data file '{location}': "
                                 f"the devices stage it next to the model, so it must be a file in the model's folder")
            if not os.path.isfile(os.path.join(os.path.dirname(local_path), location)):
                raise ValueError(f"Model {asset['sha']}: the external data file '{location}' of {local_path} was not found next to it")
        return locations

    def _onnx_asset(self, model_sha, local_path, path_field, checksum):
        return {
            'sha': model_sha,
            'local_path': local_path,
            'remote_path': nerl_paths.logical_onnx_model_path(model_sha, os.path.basename(local_path)),
            'format': 'onnx',
            'description': '',
            'checksum': checksum,
            'path_field': path_field,
        }

    def _extract_torch_assets(self):
        assets = {}
        if not self.model_sha_map:
            return assets

        for model_sha, model_payload in self.model_sha_map.items():
            infra_type = str(model_payload.get('infraType', '')).lower()
            if infra_type not in ('torch', '2'):
                continue

            pt_path = model_payload.get('pt_path')
            if not pt_path:
                if model_payload.get('torch_model_spec'):
                    continue  # model is built on the device from its layer spec - no file to ship
                raise ValueError(f"Torch model {model_sha} needs 'pt_path' (TorchScript file) or 'torch_model_spec' in distributed config")

            resolved_path = self._resolve_asset_path(pt_path)
            if not os.path.isfile(resolved_path):
                raise FileNotFoundError(f"Torch model file not found for {model_sha}: {resolved_path}")

            remote_path = build_torch_remote_model_path(model_sha, os.path.basename(resolved_path))
            actual_checksum = self._calculate_sha256(resolved_path)
            expected_checksum = model_payload.get('pt_checksum')
            if expected_checksum and expected_checksum.lower() not in ('placeholder', 'none'):
                if actual_checksum.lower() != expected_checksum.lower():
                    raise ValueError(f"Checksum mismatch for Torch model {model_sha}")

            assets[model_sha] = {
                'sha': model_sha,
                'local_path': resolved_path,
                'remote_path': remote_path,
                'format': model_payload.get('pt_format', 'torchscript'),
                'description': model_payload.get('pt_description', ''),
                'checksum': actual_checksum,
                'path_field': 'pt_path',
            }

        check_staged_assets(assets)
        return assets

    def _asset_candidates(self, asset_path: str) -> list:
        """
        Where a model path of the dc file may point: '~' and $VARS are expanded; an absolute
        path is taken as is, a relative one is tried against the dc file's folder, the
        Nerlnet checkout (NERLNET_PATH) and the current directory, in that order.
        """
        normalized = os.path.expandvars(os.path.expanduser(str(asset_path).strip()))
        if os.path.isabs(normalized):
            return [os.path.normpath(normalized)]
        bases = [getattr(self, 'dc_dir', None), NERLNET_PATH, os.getcwd()]
        candidates = []
        for base in bases:
            if base:
                candidate = os.path.normpath(os.path.join(base, normalized))
                if candidate not in candidates:
                    candidates.append(candidate)
        return candidates

    def _resolve_asset_path(self, asset_path: str) -> str:
        for candidate in self._asset_candidates(asset_path):
            if os.path.isfile(candidate):
                return candidate
        raise FileNotFoundError(f"Unable to resolve model artifact path: {asset_path} "
                                f"(tried {', '.join(self._asset_candidates(asset_path))})")

    def _resolve_asset_dir(self, asset_path: str):
        """The directory a model path names (same search as _resolve_asset_path), None when it is not a directory."""
        for candidate in self._asset_candidates(asset_path):
            if os.path.isdir(candidate):
                return candidate
        return None

    def _calculate_sha256(self, file_path: str) -> str:
        sha256_hash = hashlib.sha256()
        with open(file_path, 'rb') as file_obj:
            for chunk in iter(lambda: file_obj.read(1024 * 1024), b''):
                sha256_hash.update(chunk)
        return sha256_hash.hexdigest()

         
    def toString(self, char): #Prints the contents of any of the components' lists (e.g. "routers")
        if char == 'd':
            return ','.join(self.devicesIp)
        elif char == 'c':
            return ','.join(self.clients)
        elif char == 'w':
            return ','.join(self.workers)
        elif char == 's':
            return ','.join(self.sources)
        elif char == 'r':
            return ','.join(self.routers)
        else:
            raise ValueError('Not a valid char!\n \
Please enter a valid char as input:\n \
d - devices Ip\n \
c - clients\n \
w - workers\n \
s - sources\n \
r - routers')




