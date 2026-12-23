################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Runtime and cache locations of the Nerlnet Python tools (apiServer, NerlWorld bridge).

Contract (the same resolver is implemented by the shell scripts - nerl_runtime_dir in
scripts/lib/paths.sh - by the Erlang runtime - nerl_paths - and by the Rust tools):

Runtime root (transient files: results/, temp_data/, jsons/, torch/models/pt/<sha>/,
onnx/models/<sha>/, run/, logs/):

1. ``$NERLNET_RUNTIME_DIR`` when set
2. Linux ``${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet/run``,
   macOS ``$HOME/Library/Caches/nerlnet/run``
3. when HOME is unusable (unset, not a directory we own and can write):
   ``${TMPDIR:-/tmp}/nerlnet-<uid>``

Safety rules (checked by ensure_runtime_dir / ensure_private_dir before anything is
written below the root):

* the root is created with mode 0700;
* the root and every directory below it must be a real directory (not a symlink),
  owned by us, with no group/other write bit (mode & 0o022 == 0);
* the parent of the root must be ours, or owned by root with the sticky bit (/tmp);
* files are created with O_CREAT|O_EXCL|O_NOFOLLOW (atomic_write: private temporary
  file + rename), so a planted file or symlink is never followed or truncated.

Wire paths are LOGICAL, relative to the runtime root of the receiving device:
"jsons/dc.json", "jsons/conn.json", "torch/models/pt/<sha>/<file>" and
"onnx/models/<sha>/<file>".  The legacy prefix "/tmp/nerlnet/" is only a namespace
token (logical_to_path maps it to the local root); it is never used as a real path.

Datasets: ``$NERLNET_DATA_DIR``, else ``<cache>/data`` where <cache> is
``$NERLNET_CACHE_DIR`` or ``${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet`` (the installer's
cache directory).  csvFilePath values of experiment files may use ``~`` and
``$VARS`` (``$NERLNET_DATA_DIR`` always expands to the data directory); the legacy
"/tmp/nerlnet/data/..." prefix is mapped to the data directory.

Only the standard library is used, so any Nerlnet Python tool can import this module.
"""

import contextlib
import os
import posixpath
import secrets
import stat
import sys

try:
    from logger import LOG_WARNING
except ImportError:  # imported from outside src_py/apiServer
    import logging
    LOG_WARNING = logging.warning

RUNTIME_DIR_ENV = "NERLNET_RUNTIME_DIR"
CACHE_DIR_ENV = "NERLNET_CACHE_DIR"
DATA_DIR_ENV = "NERLNET_DATA_DIR"

# legacy namespace token (Nerlnet <= 1.6 used it as a real, shared path)
LEGACY_RUNTIME_PREFIX = "/tmp/nerlnet"
LEGACY_DATA_PREFIX = LEGACY_RUNTIME_PREFIX + "/data"

# subdirectories of the runtime root
JSONS_SUBDIR = "jsons"
TORCH_MODELS_SUBDIR = "torch/models/pt"
ONNX_MODELS_SUBDIR = "onnx/models"
RUN_SUBDIR = "run"
LOGS_SUBDIR = "logs"
RESULTS_SUBDIR = "results"
TEMP_DATA_SUBDIR = "temp_data"

# logical wire names (multipart field names of /sendJsons, model paths written into dc.json)
LOGICAL_DC_JSON = JSONS_SUBDIR + "/dc.json"
LOGICAL_CONN_JSON = JSONS_SUBDIR + "/conn.json"

# names accepted by /sendJsons on the devices for <staging dir>/<sha>/<file>
# (nerl_tools:upload_destination/1, UPLOAD_* of nerl_tools.hrl)
UPLOAD_NAME_CHARS = frozenset("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._-")
UPLOAD_NAME_MAX_LEN = 128
UPLOAD_EXTENSIONS = (".json", ".pt", ".pth", ".onnx", ".ckpt", ".data")
UPLOAD_BARE_NAMES = ("checkpoint",)

DATASET_REPO_SUBDIR = os.path.join("NerlnetData-master", "nerlnet")

PRIVATE_DIR_MODE = 0o700
PRIVATE_FILE_MODE = 0o600
FORBIDDEN_MODE_BITS = 0o022   # group / other write

_O_NOFOLLOW = getattr(os, "O_NOFOLLOW", 0)
_O_CLOEXEC = getattr(os, "O_CLOEXEC", 0)


class UnsafeRuntimePathError(PermissionError):
    """A runtime directory or file failed the ownership / mode / symlink checks."""


# ----------------------------------------------------------------------------
# Resolution (pure: nothing is created)
# ----------------------------------------------------------------------------
def my_uid() -> int:
    return os.geteuid() if hasattr(os, "geteuid") else -1


def _norm(path: str) -> str:
    return os.path.normpath(os.path.abspath(os.path.expanduser(path)))


def home_usable() -> bool:
    """True when $HOME is set and is a directory we own and can write (same rule as scripts/lib/paths.sh)."""
    home = os.environ.get("HOME", "")
    if not home or not os.path.isdir(home) or not os.access(home, os.W_OK):
        return False
    try:
        return os.stat(home).st_uid == my_uid() or my_uid() < 0
    except OSError:
        return False


def _is_macos() -> bool:
    return sys.platform == "darwin"


def _tmp_fallback_root() -> str:
    tmp = os.environ.get("TMPDIR", "").strip() or "/tmp"
    return _norm(os.path.join(tmp, f"nerlnet-{my_uid()}"))


def runtime_dir() -> str:
    """The runtime root (see the module docstring). Pure - use ensure_runtime_dir() before writing."""
    custom = os.environ.get(RUNTIME_DIR_ENV, "").strip()
    if custom:
        return _norm(custom)
    if home_usable():
        home = os.environ["HOME"]
        if _is_macos():
            return _norm(os.path.join(home, "Library", "Caches", "nerlnet", "run"))
        cache_base = os.environ.get("XDG_CACHE_HOME", "").strip() or os.path.join(home, ".cache")
        return _norm(os.path.join(cache_base, "nerlnet", "run"))
    return _tmp_fallback_root()


def cache_dir() -> str:
    """$NERLNET_CACHE_DIR, else ${XDG_CACHE_HOME:-~/.cache}/nerlnet (runtime root/cache when HOME is unusable)."""
    custom = os.environ.get(CACHE_DIR_ENV, "").strip()
    if custom:
        return _norm(custom)
    if home_usable():
        cache_base = os.environ.get("XDG_CACHE_HOME", "").strip() or os.path.join(os.environ["HOME"], ".cache")
        return _norm(os.path.join(cache_base, "nerlnet"))
    return os.path.join(runtime_dir(), "cache")


def data_dir() -> str:
    """Datasets: $NERLNET_DATA_DIR, else <cache>/data."""
    custom = os.environ.get(DATA_DIR_ENV, "").strip()
    if custom:
        return _norm(custom)
    return os.path.join(cache_dir(), "data")


def default_dataset_dir() -> str:
    """Default download_dataset() directory: <data dir>/NerlnetData-master/nerlnet."""
    return os.path.join(data_dir(), DATASET_REPO_SUBDIR)


def runtime_path(*parts) -> str:
    """<runtime root>/<parts...> (pure)."""
    return os.path.join(runtime_dir(), *parts)


def results_dir() -> str:
    return runtime_path(RESULTS_SUBDIR)


def temp_data_dir() -> str:
    return runtime_path(TEMP_DATA_SUBDIR)


def logs_dir() -> str:
    return runtime_path(LOGS_SUBDIR)


def is_within(path: str, root: str) -> bool:
    path, root = _norm(path), _norm(root)
    try:
        return os.path.commonpath([path, root]) == root
    except ValueError:  # different drives
        return False


def is_within_runtime_dir(path: str) -> bool:
    return is_within(path, runtime_dir())


# ----------------------------------------------------------------------------
# Logical wire paths
# ----------------------------------------------------------------------------
def _safe_component(value: str, what: str) -> str:
    value = str(value)
    if not value or value in (".", "..") or "/" in value or "\\" in value or "\0" in value:
        raise ValueError(f"invalid {what} for a runtime path: {value!r}")
    return value


def _sha_component(model_sha: str) -> str:
    """The sha directory: its ASCII letters and digits only (devices accept [A-Za-z0-9._-] names)."""
    return _safe_component("".join(ch for ch in str(model_sha) if ch.isascii() and ch.isalnum()), "model sha")


def logical_torch_model_path(model_sha: str, artifact_name: str) -> str:
    """'torch/models/pt/<sha>/<file>' (the sha keeps its ASCII alphanumeric characters only)."""
    return posixpath.join(TORCH_MODELS_SUBDIR, _sha_component(model_sha), _safe_component(os.path.basename(artifact_name), "file name"))


def logical_onnx_model_path(model_sha: str, artifact_name: str) -> str:
    """'onnx/models/<sha>/<file>'."""
    return posixpath.join(ONNX_MODELS_SUBDIR, _sha_component(model_sha), _safe_component(os.path.basename(artifact_name), "file name"))


def upload_name_error(name: str):
    """Why the devices refuse a staged directory / file name (nerl_tools:upload_name/1), None when accepted."""
    name = str(name)
    if not name:
        return "empty name"
    if name.startswith("."):
        return "hidden or relative name"
    if len(name) > UPLOAD_NAME_MAX_LEN:
        return f"name longer than {UPLOAD_NAME_MAX_LEN} characters"
    if not all(ch in UPLOAD_NAME_CHARS for ch in name):
        return "characters outside [A-Za-z0-9._-]"
    return None


def staged_file_name_error(file_name: str):
    """upload_name_error() plus the file type rule (nerl_tools:upload_file_type/1), None when accepted."""
    error = upload_name_error(file_name)
    if error is not None:
        return error
    if file_name in UPLOAD_BARE_NAMES or os.path.splitext(file_name)[1].lower() in UPLOAD_EXTENSIONS:
        return None
    return f"extension not accepted (expected one of {', '.join(UPLOAD_EXTENSIONS)} or the name {', '.join(UPLOAD_BARE_NAMES)})"


def logical_to_path(logical: str, root: str = None) -> str:
    """
    Local path of a logical runtime path: a relative path ("jsons/dc.json") or the
    legacy "/tmp/nerlnet/..." form, both mapped below root (the runtime root by
    default).  Raises ValueError for absolute non-legacy paths, '..' components,
    empty paths and NUL bytes.
    """
    logical = str(logical)
    if not logical or "\0" in logical:
        raise ValueError(f"invalid logical runtime path: {logical!r}")
    if logical == LEGACY_RUNTIME_PREFIX or logical.startswith(LEGACY_RUNTIME_PREFIX + "/"):
        logical = logical[len(LEGACY_RUNTIME_PREFIX):].lstrip("/")
    elif logical.startswith("/"):
        raise ValueError(f"absolute path is not a logical runtime path: {logical!r}")
    parts = [part for part in logical.split("/") if part not in ("", ".")]
    if not parts or any(part == ".." for part in parts):
        raise ValueError(f"invalid logical runtime path: {logical!r}")
    return os.path.join(root or runtime_dir(), *parts)


# ----------------------------------------------------------------------------
# Safe creation
# ----------------------------------------------------------------------------
def check_private_dir(path: str):
    """Raise UnsafeRuntimePathError unless path is a real directory owned by us without group/other write."""
    info = os.lstat(path)
    if stat.S_ISLNK(info.st_mode):
        raise UnsafeRuntimePathError(f"unsafe runtime directory {path}: it is a symbolic link")
    if not stat.S_ISDIR(info.st_mode):
        raise UnsafeRuntimePathError(f"unsafe runtime directory {path}: not a directory")
    if my_uid() >= 0 and info.st_uid != my_uid():
        raise UnsafeRuntimePathError(f"unsafe runtime directory {path}: owned by uid {info.st_uid}, not by you (uid {my_uid()}). "
                                     f"Set {RUNTIME_DIR_ENV} to a directory you own.")
    if info.st_mode & FORBIDDEN_MODE_BITS:
        raise UnsafeRuntimePathError(f"unsafe runtime directory {path}: mode {stat.S_IMODE(info.st_mode):o} is group/other "
                                     f"writable. Fix with: chmod 700 '{path}' (or set {RUNTIME_DIR_ENV})")


def _check_root_parent(root: str):
    parent = os.path.dirname(root)
    info = os.stat(parent)  # follows a symlinked parent such as macOS /tmp -> /private/tmp
    if my_uid() < 0 or info.st_uid == my_uid():
        return
    if info.st_uid == 0 and info.st_mode & stat.S_ISVTX:
        return
    raise UnsafeRuntimePathError(f"unsafe parent of the runtime directory {parent} (owner uid {info.st_uid}, mode "
                                 f"{stat.S_IMODE(info.st_mode):o}). Set {RUNTIME_DIR_ENV} to a directory you own.")


def _mkdir_private(path: str) -> bool:
    """mkdir path with mode 0700; False when it already exists."""
    try:
        os.mkdir(path, PRIVATE_DIR_MODE)
    except FileExistsError:
        return False
    os.chmod(path, PRIVATE_DIR_MODE)  # mkdir applies the umask
    return True


def ensure_runtime_dir() -> str:
    """Create (mode 0700) and validate the runtime root; returns it."""
    root = runtime_dir()
    parent = os.path.dirname(root)
    if not os.path.isdir(parent):
        os.makedirs(parent, exist_ok=True)
    _mkdir_private(root)
    _check_root_parent(root)
    check_private_dir(root)
    return root


def ensure_private_dir(path: str) -> str:
    """
    Create path (and missing directories between it and the runtime root, each mode
    0700) and validate the root and every component below it.  path must be the
    runtime root or below it.  Returns the normalized path.
    """
    root = ensure_runtime_dir()
    path = _norm(path)
    if not is_within(path, root):
        raise ValueError(f"{path} is not below the runtime directory {root}")
    current = root
    for part in os.path.relpath(path, root).split(os.sep):
        if part in ("", "."):
            continue
        current = os.path.join(current, part)
        _mkdir_private(current)
        check_private_dir(current)
    return path


def ensure_runtime_subdir(*parts) -> str:
    """ensure_private_dir(<runtime root>/<parts...>)."""
    return ensure_private_dir(runtime_path(*parts))


def ensure_dir(path: str) -> str:
    """
    A directory to write into: below the runtime root it is created and validated
    with ensure_private_dir(); anywhere else (a directory chosen by the user) it is
    created with os.makedirs.
    """
    path = _norm(path)
    if is_within_runtime_dir(path):
        return ensure_private_dir(path)
    os.makedirs(path, exist_ok=True)
    return path


def open_private_new(path: str, mode: str = "w", encoding: str = None, newline: str = None):
    """Open a NEW file (O_CREAT|O_EXCL|O_NOFOLLOW, mode 0600) for writing; fails if anything exists at path."""
    if "r" in mode or "a" in mode or "+" in mode:
        raise ValueError(f"open_private_new only writes new files (mode {mode!r})")
    flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL | _O_NOFOLLOW | _O_CLOEXEC
    fd = os.open(path, flags, PRIVATE_FILE_MODE)
    try:
        if "b" in mode:
            return os.fdopen(fd, mode)
        return os.fdopen(fd, mode, encoding=encoding or "utf-8", newline=newline)
    except BaseException:
        os.close(fd)
        raise


@contextlib.contextmanager
def atomic_write(path: str, mode: str = "w", encoding: str = None, newline: str = None):
    """
    Write path atomically: a private temporary file in the same directory
    (open_private_new) is renamed over path when the block completes.  The
    directory is created with ensure_dir().  A symlink at path is replaced, never
    followed.
    """
    path = _norm(path)
    directory = ensure_dir(os.path.dirname(path))
    tmp_path = os.path.join(directory, f".{os.path.basename(path)}.{secrets.token_hex(6)}.tmp")
    handle = open_private_new(tmp_path, mode, encoding=encoding, newline=newline)
    try:
        with handle:
            yield handle
        os.replace(tmp_path, path)
    except BaseException:
        with contextlib.suppress(OSError):
            os.unlink(tmp_path)
        raise


# ----------------------------------------------------------------------------
# Dataset paths (csvFilePath of experiment files)
# ----------------------------------------------------------------------------
def _owned_regular_file(path: str) -> bool:
    try:
        info = os.lstat(path)
    except OSError:
        return False
    return stat.S_ISREG(info.st_mode) and (my_uid() < 0 or info.st_uid == my_uid())


def resolve_data_path(path: str, base_dir: str = None) -> str:
    """
    Local path of a dataset file named by an experiment file (csvFilePath):
    '~' and $VARS are expanded ($NERLNET_DATA_DIR defaults to data_dir()), a relative
    path is taken from base_dir (the cwd when None), and the legacy
    '/tmp/nerlnet/data/<rest>' maps to '<data dir>/<rest>'.  A legacy file that only
    exists at the old shared location is used when it is a regular file owned by us
    (with a warning).
    """
    raw = str(path).strip()
    if not raw:
        return raw
    if DATA_DIR_ENV not in os.environ:
        for token in ("${" + DATA_DIR_ENV + "}", "$" + DATA_DIR_ENV):
            raw = raw.replace(token, data_dir())
    expanded = os.path.expandvars(os.path.expanduser(raw))
    if not os.path.isabs(expanded):
        expanded = os.path.join(base_dir or os.getcwd(), expanded)
    expanded = os.path.normpath(expanded)
    if expanded == LEGACY_DATA_PREFIX or expanded.startswith(LEGACY_DATA_PREFIX + "/"):
        rest = expanded[len(LEGACY_DATA_PREFIX):].lstrip("/")
        mapped = os.path.join(data_dir(), *[p for p in rest.split("/") if p])
        if not os.path.exists(mapped) and _owned_regular_file(expanded):
            LOG_WARNING(f"Using the dataset at the old shared location {expanded}; download it again "
                        f"(api_server.download_dataset) to move it to {data_dir()}")
            return expanded
        return mapped
    return expanded
