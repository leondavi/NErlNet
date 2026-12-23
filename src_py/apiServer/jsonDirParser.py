################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Lists the Nerlnet JSON files (dc_*.json, conn_*.json, exp_*.json) of every
configured JSON directory for the ApiServer (showJsons / setJsons / getUserJsons).

The directories come from nerl_user_config (~/.nerlnet/settings.json, defaults
<repo>/inputJsonsFiles and ~/.nerlnet/json, plus config/jsonsDir.nerlconfig).
Each kind is numbered over all directories: first the files of the first
directory, then of the second... (sorted by file name inside a directory).
"""

import os
import json

from definitions import *
import nerl_user_config as user_config

ARCH_IDX = 0
CONN_MAP_IDX = 1
EXPERIMENT_IDX = 2

PREFIX_DC = user_config.KIND_PREFIXES[user_config.KIND_DC]
PREFIX_CONNECTION_MAP = user_config.KIND_PREFIXES[user_config.KIND_CONN]
PREFIX_EXPERIMENT_FLOW = user_config.KIND_PREFIXES[user_config.KIND_EXP]
PREFIX_WORKER = user_config.KIND_PREFIXES[user_config.KIND_WORKER]

class NerlFile():
    def __init__(self, filename : str, filepath: str, source_dir: str = None):
        self.filename = filename
        self.filepath = filepath                 # folder that holds the file
        self.source_dir = source_dir or filepath # JSON directory it was found in

    def get_filename(self) -> str:
        return self.filename

    def get_filepath(self) -> str:
        return self.filepath

    def get_source_dir(self) -> str:
        return self.source_dir

    def get_full_path(self) -> str:
        return os.path.join(self.filepath, self.filename)

    def get_relative_path(self) -> str:
        """Path inside its JSON directory, e.g. DistributedConfig/dc_x.json"""
        return os.path.relpath(self.get_full_path(), self.source_dir)

    def __format__(self, spec):
        return self.get_full_path()

    def __repr__(self):
        return f"NerlFile({self.get_full_path()!r})"

    def get_json(self):
        with open(self.get_full_path()) as json_file:
            self.json = json.load(json_file)
        return self.json

    def __lt__(self, other):
        return self.filename < other.filename

    @classmethod
    def from_entry(cls, entry: user_config.JsonFileEntry):
        return cls(entry.name, os.path.dirname(entry.path), entry.source_dir)

class JsonDirParser():
    """
    JsonDirParser()                    - all configured JSON directories (see nerl_user_config)
    JsonDirParser(json_dirs=[a, b])    - exactly these directories
    JsonDirParser('/x/foo.nerlconfig') - the directories named by a nerlconfig file (legacy)
    JsonDirParser('/some/dir')         - a single directory
    """

    def __init__(self, jsonDirPath: str = None, json_dirs: list = None):
        self.custom_source = jsonDirPath
        self.custom_dirs = list(json_dirs) if json_dirs is not None else None
        self.user_selection_tuple = None
        self.refresh()

    def _resolve_dirs(self) -> list:
        if self.custom_dirs is not None:
            return [user_config.normalize_dir(d) for d in self.custom_dirs]
        if self.custom_source:
            if os.path.isdir(self.custom_source):
                return [user_config.normalize_dir(self.custom_source)]
            if not self.custom_source.endswith(NERLCONFIG_SUFFIX):
                raise ValueError(f"expected a directory or a {NERLCONFIG_SUFFIX} file: {self.custom_source}")
            if not os.path.isfile(self.custom_source):
                raise FileNotFoundError(f"nerlconfig does not exist: {self.custom_source}")
            return user_config.read_legacy_nerlconfig(self.custom_source)
        return user_config.get_json_dirs()

    def refresh(self):
        """Re-read the directory list and rescan the files (keeps the selection indices)."""
        self.json_dirs = self._resolve_dirs()
        self.jsonDirPathStr = self.json_dirs[0] if self.json_dirs else None
        self.dc_list = []
        self.conn_map_list = []
        self.experiments_list = []
        self.worker_list = []
        self.extract_lists(self.json_dirs)

    def get_json_dir_path(self):
        """The highest-priority JSON directory (kept for older code - see get_json_dirs)."""
        return self.jsonDirPathStr

    def get_json_dirs(self) -> list:
        return list(self.json_dirs)

    def extract_lists(self, jsonDirPath):
        dirs = [jsonDirPath] if isinstance(jsonDirPath, str) else list(jsonDirPath)
        files = user_config.list_json_files(dirs)
        self.dc_list += [NerlFile.from_entry(e) for e in files[user_config.KIND_DC]]
        self.conn_map_list += [NerlFile.from_entry(e) for e in files[user_config.KIND_CONN]]
        self.experiments_list += [NerlFile.from_entry(e) for e in files[user_config.KIND_EXP]]
        self.worker_list += [NerlFile.from_entry(e) for e in files[user_config.KIND_WORKER]]

    @staticmethod
    def _display_dir(path: str) -> str:
        home = os.path.expanduser("~")
        return "~" + path[len(home):] if home and (path == home or path.startswith(home + os.sep)) else path

    def _print_list(self, title: str, nerl_files: list):
        print(f"\n{title}\n{'-' * len(title)}")
        if not nerl_files:
            print("  (none)")
            return
        current_dir = None
        for idx, elem in enumerate(nerl_files):
            if elem.source_dir != current_dir:
                current_dir = elem.source_dir
                print(f"  [{self._display_dir(current_dir)}]")
            subdir = os.path.dirname(elem.get_relative_path())
            where = f"  ({subdir}/)" if subdir else ""
            print(f'{idx}.\t{elem.filename}{where}')

    def print_lists(self):
        print("\nJSON directories (earlier = higher priority):")
        for idx, directory in enumerate(self.json_dirs):
            state = "" if os.path.isdir(directory) else "  - missing"
            print(f"  {idx + 1}. {self._display_dir(directory)}{state}")
        self._print_list("Distributed Configuration Files", self.dc_list)
        self._print_list("Connection Map Files", self.conn_map_list)
        self._print_list("Experiments Flow Files", self.experiments_list)

    def set_dc_connmap_experiment(self, dc_num : int, connection_map_num : int, experiment_num : int):
        self.user_selection_tuple = (dc_num, connection_map_num, experiment_num)

    def get_user_selection_files(self):
        if self.user_selection_tuple:
            try:
                selectedDC = self.dc_list[self.user_selection_tuple[ARCH_IDX]].get_full_path()
                selectedConn = self.conn_map_list[self.user_selection_tuple[CONN_MAP_IDX]].get_full_path()
                selectedExp  = self.experiments_list[self.user_selection_tuple[EXPERIMENT_IDX]].get_full_path()
                return selectedDC, selectedConn, selectedExp
            except (IndexError, TypeError):
                LOG_ERROR(f"bad select vector {self.user_selection_tuple}: there are {len(self.dc_list)} dc, "
                          f"{len(self.conn_map_list)} conn and {len(self.experiments_list)} exp files (see showJsons())")
                return None, None, None

        return None, None, None

    def get_user_selection_jsons(self):
        if self.user_selection_tuple:
            try:
                selectedArch = self.dc_list[self.user_selection_tuple[ARCH_IDX]].get_json()
                selectedConn = self.conn_map_list[self.user_selection_tuple[CONN_MAP_IDX]].get_json()
                selectedExp  = self.experiments_list[self.user_selection_tuple[EXPERIMENT_IDX]].get_json()

                return selectedArch, selectedConn, selectedExp

            except (IndexError, TypeError, OSError, ValueError):
                return None, None, None
        return None, None, None

    def find_file(self, filename: str):
        """Full path of the highest-priority dc/conn/exp/worker file with this name (None when missing)."""
        for nerl_files in (self.dc_list, self.conn_map_list, self.experiments_list, self.worker_list):
            for elem in nerl_files:
                if elem.filename == filename:
                    return elem.get_full_path()
        return None

    def json_from_path(self, json_path : str) -> dict:
        with open(json_path) as json_file:
            return json.load(json_file)
