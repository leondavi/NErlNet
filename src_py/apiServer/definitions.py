import os
import json
from pathlib import Path
from collections import OrderedDict
from logger import *
from pathlib import Path
import pickle
import pandas as pd
from nerltensor_codec import NERLTENSOR_TYPES

import nerl_user_config
import nerl_paths

# The Nerlnet checkout: $NERLNET_HOME / $NERLNET_PATH (when they are checkouts), else the
# checkout of this file, else ~/.nerlnet/install.conf - see nerl_user_config.nerlnet_repo_dir()
NERLNET_PATH = nerl_user_config.nerlnet_repo_dir()
NERLNET_SRC_PY_PATH = os.path.join(NERLNET_PATH, 'src_py')
APISERVER_DIR = os.path.dirname(os.path.abspath(__file__))
# JSON directories (dc / conn / exp files): ~/.nerlnet/settings.json "json_dirs", defaults
# <repo>/inputJsonsFiles + ~/.nerlnet/json - see nerl_user_config.py. The legacy nerlconfig of
# the checkout (one directory per line) is still read and appended.
NERLCONFIG_JSONS_DIR = os.path.join(os.path.dirname(os.path.dirname(APISERVER_DIR)), 'config', 'jsonsDir.nerlconfig')
NERLNET_USER_SETTINGS_FILE = '~/.nerlnet/settings.json' # moved by $NERLNET_USER_DIR
NERLNET_USER_JSONS_DIR = '~/.nerlnet/json'               # created on first use
# datasets: $NERLNET_DATA_DIR, else ${XDG_CACHE_HOME:-~/.cache}/nerlnet/data (see nerl_paths.py)
DEFAULT_NERLNET_TMP_DATA_DIR = nerl_paths.default_dataset_dir()
# HuggingFace dataset repositories: the packaged list, or the user's copy once one was added
HF_DATA_REPO_IDS_FILE_NAME = 'hf_repo_ids.json'
HF_DATA_REPO_PATHS_JSON_DEFAULT = os.path.join(APISERVER_DIR, HF_DATA_REPO_IDS_FILE_NAME)
HF_DATA_REPO_PATHS_JSON = HF_DATA_REPO_PATHS_JSON_DEFAULT # packaged default (read only)

def hf_repo_ids_user_path() -> str:
    """<user dir>/hf_repo_ids.json - where add_repo_to_datasets_list() writes."""
    return os.path.join(nerl_user_config.user_dir(), HF_DATA_REPO_IDS_FILE_NAME)

def hf_repo_ids_path() -> str:
    """The HuggingFace repository list to read: the user's copy when it exists, else the packaged default."""
    user_path = hf_repo_ids_user_path()
    return user_path if os.path.isfile(user_path) else HF_DATA_REPO_PATHS_JSON_DEFAULT

NERLCONFIG_SUFFIX = ".nerlconfig"
INPUT_DATA_DIR_CONF = "inputDataDir"
JSONS_DIR = "jsonsDir"
# Shared secret of the cluster (devices started with NERLNET_TOKEN refuse control requests without it)
NERL_TOKEN_ENV = "NERLNET_TOKEN"
NERL_TOKEN_HEADER = "x-nerl-token"

# Multipart field names of /sendJsons and model paths written into the dc.json sent to the
# devices: LOGICAL paths relative to the runtime root of each device (see nerl_paths.py);
# the Erlang receivers map them to their own root (they also accept the legacy /tmp/nerlnet/ prefix)
DC_FILE_ARCH_REMOTE_NAME = nerl_paths.LOGICAL_DC_JSON      # "jsons/dc.json"
JSON_FILE_COMM_REMOTE_NAME = nerl_paths.LOGICAL_CONN_JSON  # "jsons/conn.json"
TORCH_REMOTE_MODEL_ROOT = nerl_paths.TORCH_MODELS_SUBDIR   # "torch/models/pt"

JSON_INIT_HANDLER_ERL_PORT = 8484 #TODO fix main server bypassing

# runtime root of this machine (private, mode 0700): $NERLNET_RUNTIME_DIR, else
# ~/.cache/nerlnet/run (Linux) / ~/Library/Caches/nerlnet/run (macOS) - see nerl_paths.py
NERLNET_TEMP_DIR = nerl_paths.runtime_dir()
NERLNET_TEMP_DATA_DIR = os.path.join(NERLNET_TEMP_DIR, nerl_paths.TEMP_DATA_SUBDIR)
EXPERIMENT_RESULTS_PATH = os.path.join(NERLNET_TEMP_DIR, nerl_paths.RESULTS_SUBDIR)

PHASE_TRAINING = 1
PHASE_PREDICTION = 2
PHASE_STATS = 3 # TODO maybe redundant

SOURCE_POLICY_CASTING = "0" # TODO check import from NerlPlanner
SOURCE_POLICY_ROUND_ROBIN = "1" # TODO check import from NerlPlanner

PHASE_TRAINING_STR = "training"
PHASE_PREDICTION_STR = "prediction"

# legacy: float, double, int32, int16 / compact (quantized): float16, bfloat16, uint8, int8 - see nerltensor_codec.py
NERLTENSOR_TYPE_LIST = list(NERLTENSOR_TYPES)

def read_nerlconfig(nerlconfig_file_path : str):
    if not nerlconfig_file_path.endswith(NERLCONFIG_SUFFIX):
        raise ValueError(f"wrong filename suffix (expected {NERLCONFIG_SUFFIX}): {nerlconfig_file_path}")
    if not os.path.isfile(nerlconfig_file_path):
        raise FileNotFoundError(f"nerlconfig does not exist: {nerlconfig_file_path}")
    with open(nerlconfig_file_path) as file:
        if (JSONS_DIR in nerlconfig_file_path):
            lines = file.readlines()
            if lines:
                first_line = lines[0].rstrip()
                if os.path.exists(first_line):
                    return first_line
                else:
                    LOG_ERROR(f"bad nerlconfig directory is given: {first_line} at {nerlconfig_file_path}")
                    raise FileNotFoundError(f"bad nerlconfig directory is given: {first_line} at {nerlconfig_file_path}")
    return None

def is_port_free(port: int, host: str = 'localhost') -> bool:
    """
    False when host:port is already in use. Probed with a bind on the receiver address, the way
    the receiver binds (receiver._bind_listen_socket: SO_REUSEADDR), so a listener on another
    address of this machine (e.g. localhost while the receiver uses a LAN address) does not count.
    Other bind errors (address not available, ...) are left to the receiver, which reports them.
    """
    import errno
    import socket
    family = socket.AF_INET6 if ':' in host else socket.AF_INET
    with socket.socket(family, socket.SOCK_STREAM) as s:
        if os.name != 'nt':
            s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        try:
            s.bind((host, port))
        except OSError as error:
            return error.errno != errno.EADDRINUSE
        return True
    

def search_file(filename : str , rootdir : str) -> str:
    for root, _, files in os.walk(rootdir):
        if filename in files:
            return os.path.join(root, filename)
    return None

def export_dict_pickle(filepath : str , dict : OrderedDict):
    # private temporary file + rename (O_EXCL|O_NOFOLLOW); runtime directories are validated
    with nerl_paths.atomic_write(filepath, 'wb') as handle:
        pickle.dump(dict, handle, protocol=pickle.HIGHEST_PROTOCOL)
        
def export_df_csv(filepath : str , df):
    with nerl_paths.atomic_write(filepath, 'w', newline='') as handle:
        df.to_csv(handle, index=False)
    
def import_csv_df(filepath : str):
    if not os.path.isfile(filepath):
        LOG_ERROR(f"File does not exist: {filepath}")
        raise FileNotFoundError(f"File does not exist: {filepath}")
    return pd.read_csv(filepath)

def import_dict_pickle(filepath : str):
    if not os.path.isfile(filepath):
        LOG_ERROR(f"File does not exist: {filepath}")
        raise FileNotFoundError(f"File does not exist: {filepath}")
    with open(filepath, 'rb') as handle:
        return pickle.load(handle)

def export_dict_json(filepath : str , dict : OrderedDict):
    json_obj = json.dumps(dict, indent=4)
    with nerl_paths.atomic_write(filepath, "w") as outfile:
        outfile.write(json_obj)

def is_file_exists(filepath : str) -> bool:
    return os.path.isfile(filepath)
        
def import_dict_json(filepath : str):
    if not os.path.isfile(filepath):
        LOG_ERROR(f"File does not exist: {filepath}")
        raise FileNotFoundError(f"File does not exist: {filepath}")
    with open(filepath, "r") as infile:
        return json.load(infile , object_pairs_hook=OrderedDict)

def average_list(list : list) -> float:
    return sum(list) / len(list)

def pretty_dict(d):
    pretty_dict_str = ''
    # Print the dict nicely
    for k, v in d.items():
        if isinstance(v, list):
            v = ', '.join(map(str, v))
        elif isinstance(v, dict):
            v = pretty_dict(v)
        pretty_dict_str += f'{k}: {str(v)}\n'
    return pretty_dict_str

def build_torch_remote_model_path(model_sha : str, artifact_name : str) -> str:
    """Logical path of a Torch artifact on the devices: 'torch/models/pt/<sha>/<file name>'."""
    return nerl_paths.logical_torch_model_path(model_sha, artifact_name)