################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Nerlnet user settings and the JSON directories (experiment files, dc files and
connection maps) shared by the ApiServer, NerlDesigner and NerlWorld.

Contract (implemented the same way by every Nerlnet tool):

* Settings file: ``~/.nerlnet/settings.json`` - the directory can be moved with
  the environment variable ``NERLNET_USER_DIR``.  It is a JSON object; keys this
  module does not know are kept as they are when it writes the file.
* ``"json_dirs"``: ordered list of absolute directory paths.  Earlier entries
  have higher priority when two directories hold a file with the same name.
* When the key (or the whole file) is missing, or the list is empty, the defaults are used:
  ``[<repo>/inputJsonsFiles, ~/.nerlnet/json]`` where ``<repo>`` is the Nerlnet
  checkout found by nerlnet_repo_dir() (see "Checkout resolution" below).
* ``~/.nerlnet/json`` (``<NERLNET_USER_DIR>/json``) is created on first use.
* Legacy: ``<repo>/config/jsonsDir.nerlconfig`` is still read.  Every directory
  it names (one per line, ``#`` starts a comment) that is not already in the
  list is appended to it.
* Scanning: every directory is walked recursively for ``dc_*.json``,
  ``conn_*.json``, ``exp_*.json`` and ``worker_*.json``.  Hidden directories,
  ``results/`` and ``target/`` are skipped; a file reached twice (same real
  path) is listed once.

Checkout resolution (nerlnet_repo_dir(), same order as the other Nerlnet tools;
there is no system-wide fallback):

1. ``$NERLNET_HOME``  - only when it looks like a Nerlnet checkout
2. ``$NERLNET_PATH``  - same value as NERLNET_HOME (older name), same check
3. the checkout this module lives in (``<repo>/src_py/apiServer/..``)
4. ``NERLNET_HOME`` of the install registry ``~/.nerlnet/install.conf``
   (``<NERLNET_USER_DIR>/install.conf``), written by NerlnetInstall.sh
5. otherwise NerlnetRepoNotFoundError explains how to fix it

install.conf is ``KEY=value`` per line, ``#`` starts a comment line; it is
parsed (read_install_conf()), never executed.

Example::

    import nerl_user_config as cfg
    cfg.get_json_dirs()                    # ['/.../NErlNet/inputJsonsFiles', '/home/me/.nerlnet/json']
    cfg.add_json_dir('~/experiments')      # saved to ~/.nerlnet/settings.json
    for f in cfg.list_json_files()['exp']:
        print(f.name, f.source_dir)

The module only uses the standard library so any Nerlnet Python tool can import it.
"""

import json
import os
import re
import tempfile
from dataclasses import dataclass

try:
    from logger import LOG_WARNING
except ImportError:  # imported from outside src_py/apiServer
    import logging
    LOG_WARNING = logging.warning

# ----------------------------------------------------------------------------
# Constants of the contract
# ----------------------------------------------------------------------------
NERLNET_USER_DIR_ENV = "NERLNET_USER_DIR"
DEFAULT_USER_DIR_NAME = ".nerlnet"
SETTINGS_FILE_NAME = "settings.json"
JSON_DIRS_KEY = "json_dirs"
USER_JSON_SUBDIR = "json"

INSTALL_CONF_FILE_NAME = "install.conf"
NERLNET_HOME_ENV = "NERLNET_HOME"
NERLNET_PATH_ENV = "NERLNET_PATH"
REPO_JSONS_SUBDIR = "inputJsonsFiles"
LEGACY_JSONS_NERLCONFIG = os.path.join("config", "jsonsDir.nerlconfig")

KIND_DC = "dc"
KIND_CONN = "conn"
KIND_EXP = "exp"
KIND_WORKER = "worker"
# kind -> file name prefix, in the order the kinds are listed
KIND_PREFIXES = {KIND_DC: "dc_", KIND_CONN: "conn_", KIND_EXP: "exp_", KIND_WORKER: "worker_"}
KIND_TITLES = {KIND_DC: "Distributed Configuration Files",
               KIND_CONN: "Connection Map Files",
               KIND_EXP: "Experiments Flow Files",
               KIND_WORKER: "Worker Files"}
JSON_SUFFIX = ".json"
SKIPPED_DIR_NAMES = frozenset({"results", "target", "__pycache__", "node_modules"})


# ----------------------------------------------------------------------------
# Locations
# ----------------------------------------------------------------------------
def normalize_dir(path: str, base_dir: str = None) -> str:
    """Absolute, user-expanded, normalized form of a directory path (relative paths are taken from base_dir or the cwd)."""
    path = os.path.expandvars(os.path.expanduser(str(path).strip()))
    if not os.path.isabs(path) and base_dir:
        path = os.path.join(base_dir, path)
    return os.path.normpath(os.path.abspath(path))


def _same_dir_key(path: str) -> str:
    """Key used to detect the same directory reached through different paths (symlinks, trailing slashes)."""
    return os.path.normcase(os.path.realpath(path))


def user_dir() -> str:
    """Nerlnet's per-user directory: $NERLNET_USER_DIR or ~/.nerlnet (not created here)."""
    custom = os.environ.get(NERLNET_USER_DIR_ENV, "").strip()
    if custom:
        return normalize_dir(custom)
    return normalize_dir(os.path.join("~", DEFAULT_USER_DIR_NAME))


def settings_path() -> str:
    return os.path.join(user_dir(), SETTINGS_FILE_NAME)


def user_json_dir() -> str:
    """The per-user JSON directory (~/.nerlnet/json)."""
    return os.path.join(user_dir(), USER_JSON_SUBDIR)


def ensure_user_json_dir() -> str:
    """Create ~/.nerlnet/json when it does not exist (mkdir -p) and return it."""
    path = user_json_dir()
    try:
        os.makedirs(path, exist_ok=True)
    except OSError as error:
        LOG_WARNING(f"Cannot create the Nerlnet user JSON directory {path}: {error}")
    return path


class NerlnetRepoNotFoundError(RuntimeError):
    """No Nerlnet checkout could be found (see nerlnet_repo_dir())."""


_INSTALL_CONF_KEY_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")


def install_conf_path() -> str:
    """The install registry written by NerlnetInstall.sh: <user dir>/install.conf."""
    return os.path.join(user_dir(), INSTALL_CONF_FILE_NAME)


def read_install_conf(path: str = None) -> dict:
    """
    {KEY: value} of install.conf (path defaults to install_conf_path()).
    One KEY=value per line; lines starting with '#' and blank lines are ignored,
    lines that are not KEY=value are skipped, the last occurrence of a key wins.
    The file is only parsed - never sourced or executed.  {} when it is missing
    or unreadable.
    """
    path = path or install_conf_path()
    values = {}
    try:
        with open(path, encoding="utf-8") as handle:
            lines = handle.read().splitlines()
    except (OSError, UnicodeDecodeError):
        return values
    for line in lines:
        stripped = line.strip()
        if not stripped or stripped.startswith("#") or "=" not in stripped:
            continue
        key, value = stripped.split("=", 1)
        key = key.strip()
        if _INSTALL_CONF_KEY_RE.match(key):
            values[key] = value.strip()
    return values


def looks_like_checkout(path: str) -> bool:
    """True for a directory holding a Nerlnet checkout (src_py/apiServer and NerlnetRun.sh or inputJsonsFiles)."""
    if not path or not os.path.isdir(os.path.join(path, "src_py", "apiServer")):
        return False
    return os.path.isfile(os.path.join(path, "NerlnetRun.sh")) or os.path.isdir(os.path.join(path, REPO_JSONS_SUBDIR))


_looks_like_checkout = looks_like_checkout  # previous name
_warned_env_values = set()


def module_repo_dir() -> str:
    """The checkout that holds this file (<repo>/src_py/apiServer/nerl_user_config.py), checked or not."""
    return os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))


def nerlnet_repo_dir() -> str:
    """
    The Nerlnet checkout, resolved in this order (contract shared with the
    shell scripts, Erlang and Rust tools):

    1. $NERLNET_HOME, when it looks like a checkout
    2. $NERLNET_PATH, when it looks like a checkout
    3. the checkout this module lives in
    4. NERLNET_HOME of <user dir>/install.conf, when it looks like a checkout

    Raises NerlnetRepoNotFoundError when none of them is a checkout.  An
    environment variable that is set but does not point at a checkout is
    skipped with a warning.
    """
    for env_name in (NERLNET_HOME_ENV, NERLNET_PATH_ENV):
        candidate = os.environ.get(env_name, "").strip()
        if not candidate:
            continue
        candidate = normalize_dir(candidate)
        if looks_like_checkout(candidate):
            return candidate
        if (env_name, candidate) not in _warned_env_values:  # once per value, the function is called often
            _warned_env_values.add((env_name, candidate))
            LOG_WARNING(f"${env_name}={candidate} is not a Nerlnet checkout - ignored")
    module_repo = module_repo_dir()
    if looks_like_checkout(module_repo):
        return module_repo
    conf_path = install_conf_path()
    registered = read_install_conf(conf_path).get(NERLNET_HOME_ENV, "")
    if registered:
        registered = normalize_dir(registered)
        if looks_like_checkout(registered):
            return registered
        raise NerlnetRepoNotFoundError(
            f"The Nerlnet checkout registered in {conf_path} ({registered}) does not exist any more or is not a "
            f"Nerlnet checkout. Re-run NerlnetInstall.sh from the checkout, or set NERLNET_HOME to it.")
    raise NerlnetRepoNotFoundError(
        f"Cannot find the Nerlnet checkout: set NERLNET_HOME to it (e.g. export NERLNET_HOME=$HOME/NErlNet) "
        f"or run NerlnetInstall.sh from the checkout (it writes {conf_path}).")


def repo_json_dir() -> str:
    return os.path.join(nerlnet_repo_dir(), REPO_JSONS_SUBDIR)


def legacy_nerlconfig_path() -> str:
    return os.path.join(nerlnet_repo_dir(), LEGACY_JSONS_NERLCONFIG)


def default_json_dirs() -> list:
    """[<repo>/inputJsonsFiles, ~/.nerlnet/json]"""
    return [repo_json_dir(), user_json_dir()]


# ----------------------------------------------------------------------------
# Settings file
# ----------------------------------------------------------------------------
def load_settings() -> dict:
    """The settings object ({} when the file is missing or unreadable)."""
    path = settings_path()
    if not os.path.isfile(path):
        return {}
    try:
        with open(path, encoding="utf-8") as handle:
            settings = json.load(handle)
    except (OSError, ValueError) as error:
        LOG_WARNING(f"Ignoring unreadable Nerlnet settings {path}: {error}")
        return {}
    if not isinstance(settings, dict):
        LOG_WARNING(f"Ignoring Nerlnet settings {path}: expected a JSON object")
        return {}
    return settings


def _write_settings(settings: dict) -> str:
    """Write the whole settings object atomically (temporary file + rename)."""
    path = settings_path()
    os.makedirs(os.path.dirname(path), exist_ok=True)
    fd, tmp_path = tempfile.mkstemp(prefix=".settings.", suffix=".tmp", dir=os.path.dirname(path))
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            json.dump(settings, handle, indent=2)
            handle.write("\n")
        os.replace(tmp_path, path)
    except BaseException:
        if os.path.exists(tmp_path):
            os.remove(tmp_path)
        raise
    return path


def save_settings(updates: dict) -> str:
    """
    Merge updates into the settings file and write it.  Keys that are not in
    updates (including keys of other tools) are kept.  Returns the path.
    """
    settings = load_settings()
    settings.update(updates)
    return _write_settings(settings)


# ----------------------------------------------------------------------------
# JSON directories
# ----------------------------------------------------------------------------
def read_legacy_nerlconfig(path: str = None) -> list:
    """
    Directories named by config/jsonsDir.nerlconfig: one per line, '#' starts a
    comment, blank lines are ignored.  Relative entries are taken from the
    checkout.  Returns [] when the file does not exist.
    """
    path = path or legacy_nerlconfig_path()
    if not os.path.isfile(path):
        return []
    dirs = []
    with open(path, encoding="utf-8") as handle:
        for line in handle:
            entry = line.split("#", 1)[0].strip()
            if entry:
                dirs.append(normalize_dir(entry, nerlnet_repo_dir()))
    return dirs


def _dedupe(dirs: list) -> list:
    unique, seen = [], set()
    for directory in dirs:
        key = _same_dir_key(directory)
        if key not in seen:
            seen.add(key)
            unique.append(directory)
    return unique


def configured_json_dirs() -> list:
    """The json_dirs of the settings file (the defaults when it has none) - without legacy entries."""
    settings = load_settings()
    dirs = settings.get(JSON_DIRS_KEY)
    if dirs is not None and not isinstance(dirs, list):
        LOG_WARNING(f"'{JSON_DIRS_KEY}' in {settings_path()} is not a list - using the default directories")
    dirs = [normalize_dir(d) for d in dirs if isinstance(d, str) and d.strip()] if isinstance(dirs, list) else []
    # a missing or empty list means the defaults (same rule in NerlDesigner / NerlWorld)
    return _dedupe(dirs or default_json_dirs())


def get_json_dirs(include_legacy: bool = True) -> list:
    """
    The ordered JSON directories: the settings (or defaults) followed by the
    directories of config/jsonsDir.nerlconfig that are not already listed.
    Creates ~/.nerlnet/json on first use.
    """
    ensure_user_json_dir()
    dirs = configured_json_dirs()
    if include_legacy:
        dirs = _dedupe(dirs + read_legacy_nerlconfig())
    return dirs


def set_json_dirs(dirs: list) -> list:
    """Replace the configured directories (saved to the settings file)."""
    normalized = _dedupe([normalize_dir(d) for d in dirs])
    save_settings({JSON_DIRS_KEY: normalized})
    return normalized


def add_json_dir(path: str, position: int = None, create: bool = False) -> list:
    """
    Add a directory (appended, or inserted at position - 0 = highest priority).
    A directory already in the list is moved when position is given and left
    alone otherwise.  create=True makes the directory when missing.  Returns the
    configured directories.
    """
    directory = normalize_dir(path)
    if create:
        os.makedirs(directory, exist_ok=True)
    elif not os.path.isdir(directory):
        raise FileNotFoundError(f"JSON directory does not exist: {directory}")
    dirs = configured_json_dirs()
    keys = [_same_dir_key(d) for d in dirs]
    key = _same_dir_key(directory)
    if key in keys:
        if position is None:
            return dirs
        dirs.pop(keys.index(key))
    if position is None:
        dirs.append(directory)
    else:
        dirs.insert(max(0, min(int(position), len(dirs))), directory)
    return set_json_dirs(dirs)


def remove_json_dir(path: str) -> list:
    """Remove a directory from the configured list (the directory itself is not touched)."""
    key = _same_dir_key(normalize_dir(path))
    dirs = configured_json_dirs()
    remaining = [d for d in dirs if _same_dir_key(d) != key]
    if len(remaining) == len(dirs):
        if key in {_same_dir_key(d) for d in read_legacy_nerlconfig()}:
            LOG_WARNING(f"{path} comes from {legacy_nerlconfig_path()} - remove it from that file")
        else:
            LOG_WARNING(f"{path} is not one of the JSON directories")
        return dirs
    return set_json_dirs(remaining)


def move_json_dir(path: str, position: int) -> list:
    """Change the priority of a configured directory (0 = highest)."""
    key = _same_dir_key(normalize_dir(path))
    if key not in {_same_dir_key(d) for d in configured_json_dirs()}:
        raise ValueError(f"{path} is not one of the configured JSON directories")
    return add_json_dir(path, position=position)


def reset_json_dirs() -> list:
    """Forget the configured list (back to the defaults); other settings are kept."""
    settings = load_settings()
    if JSON_DIRS_KEY in settings:
        settings.pop(JSON_DIRS_KEY)
        _write_settings(settings)
    return configured_json_dirs()


# ----------------------------------------------------------------------------
# Scanning
# ----------------------------------------------------------------------------
@dataclass(frozen=True)
class JsonFileEntry:
    """A Nerlnet JSON file found in one of the JSON directories."""
    name: str        # file name, e.g. dc_local_1d_2s_2c_4w.json
    path: str        # absolute path of the file
    kind: str        # dc | conn | exp | worker
    source_dir: str  # the JSON directory it was found in

    @property
    def relative_path(self) -> str:
        return os.path.relpath(self.path, self.source_dir)


def kind_of_file(filename: str):
    """dc / conn / exp / worker for a Nerlnet JSON file name, None otherwise."""
    if not filename.endswith(JSON_SUFFIX):
        return None
    for kind, prefix in KIND_PREFIXES.items():
        if filename.startswith(prefix):
            return kind
    return None


def _skip_dir(name: str) -> bool:
    return name.startswith(".") or name in SKIPPED_DIR_NAMES


def scan_json_dir(directory: str) -> list:
    """JsonFileEntry list of one directory, sorted by file name (then by path)."""
    entries = []
    if not os.path.isdir(directory):
        return entries
    for dirpath, dirnames, filenames in os.walk(directory):
        dirnames[:] = sorted(d for d in dirnames if not _skip_dir(d))
        for filename in filenames:
            kind = kind_of_file(filename)
            if kind:
                entries.append(JsonFileEntry(filename, os.path.join(dirpath, filename), kind, directory))
    entries.sort(key=lambda entry: (entry.name, entry.path))
    return entries


def list_json_files(dirs: list = None) -> dict:
    """
    {kind: [JsonFileEntry, ...]} for dc, conn, exp and worker files of all the
    directories (get_json_dirs() by default).  Each list holds the files of the
    first directory, then of the second and so on, each directory sorted by file
    name - so the numbering of a directory never depends on the ones after it.
    Missing directories are skipped with a warning.
    """
    dirs = get_json_dirs() if dirs is None else _dedupe([normalize_dir(d) for d in dirs])
    files = {kind: [] for kind in KIND_PREFIXES}
    seen = set()
    for directory in dirs:
        if not os.path.isdir(directory):
            LOG_WARNING(f"JSON directory {directory} does not exist - skipped")
            continue
        for entry in scan_json_dir(directory):
            key = _same_dir_key(entry.path)
            if key in seen:
                continue
            seen.add(key)
            files[entry.kind].append(entry)
    return files


def find_json_file(name: str, kind: str = None, dirs: list = None):
    """The highest-priority file with this name (None when no directory has it)."""
    kind = kind or kind_of_file(name)
    if kind is None:
        return None
    for entry in list_json_files(dirs)[kind]:
        if entry.name == name:
            return entry
    return None
