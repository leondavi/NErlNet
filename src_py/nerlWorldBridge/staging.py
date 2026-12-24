################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
The remote-controller work root of a bridge that runs on the main server's host
(NerlWorld on another computer drives it over SSH, see docs/RemoteController.md).

Layout below the private runtime directory (apiServer/nerl_paths.py, every
directory mode 0700):

    <runtime>/nerlworld/
        cache/sha256/<aa>/<sha256>     uploaded inputs, content addressed (mode 0600)
        cache/tmp/<sha256>.part        an upload in progress (resumable)
        runs/<run_id>/                 the work directory of one run
            dc.json conn.json exp.json     configs rewritten by NerlWorld (paths into inputs/)
            inputs/data/<file>.csv         dataset
            inputs/models/<sha12>/<file>   model files (+ ONNX external data, training artifacts)
            results/                       results.json and the per-phase CSV files
            bridge.pid                     pid of the bridge that created it (cleanup skips live ones)

Only the standard library is used. Every name that comes from the client is
validated: sha256 values are 64 hex digits, run ids a short token, work-dir paths
relative without '..', fetched names a plain file name.
"""

import base64
import hashlib
import os
import re
import shutil
import stat
import time

SHA256_RE = re.compile(r"^[0-9a-f]{64}$")
RUN_ID_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,95}$")
RESULT_NAME_RE = re.compile(r"^[A-Za-z0-9._-]{1,128}$")

CONFIG_NAMES = ("dc.json", "conn.json", "exp.json")
MAX_CHUNK_BYTES = 4 * 1024 * 1024        # one stage_put (decoded)
MAX_READ_BYTES = 1024 * 1024             # one file_read
MAX_WORKDIR_FILES = 4096
MAX_RESULT_FILES = 2000
MAX_PATH_LEN = 1024
PRIVATE_DIR_MODE = 0o700
PRIVATE_FILE_MODE = 0o600

_O_NOFOLLOW = getattr(os, "O_NOFOLLOW", 0)
_O_CLOEXEC = getattr(os, "O_CLOEXEC", 0)


class StagingError(Exception):
    """A refused or failed transfer command, with a suggested fix."""

    def __init__(self, message: str, hint: str = "", **extra):
        super().__init__(message)
        self.hint = hint
        self.extra = extra


class ChecksumMismatch(StagingError):
    """The uploaded bytes do not have the announced sha256 (the partial upload is deleted)."""


class OffsetMismatch(StagingError):
    """A chunk does not continue the partial upload; extra["size_now"] says where to resume."""


class UnsafePath(StagingError):
    """A path or name from the client escapes the work directory or is not allowed."""


def default_workroot() -> str:
    """<runtime root>/nerlworld (nerl_paths), else a per-user directory below the temp dir."""
    try:
        import nerl_paths
        return nerl_paths.runtime_path("nerlworld")
    except ImportError:
        uid = os.geteuid() if hasattr(os, "geteuid") else "user"
        return os.path.join(os.environ.get("TMPDIR", "/tmp"), f"nerlnet-{uid}", "nerlworld")


def check_sha256(value) -> str:
    if not isinstance(value, str) or not SHA256_RE.match(value):
        raise StagingError(f"invalid sha256 {value!r}", "This is a NerlWorld bug - please report it.")
    return value


def check_run_id(value) -> str:
    if not isinstance(value, str) or not RUN_ID_RE.match(value):
        raise UnsafePath(f"invalid run id {value!r}", "Run ids are letters, digits, '.', '_' and '-' (at most 96).")
    return value


def check_relative_path(value) -> str:
    """A path inside a work directory: relative, '/'-separated, no '..', '.', empty part or control character."""
    if not isinstance(value, str) or not value or len(value) > MAX_PATH_LEN:
        raise UnsafePath(f"invalid work directory path {value!r}")
    if value.startswith("/") or "\\" in value or any(ord(ch) < 32 or ord(ch) == 127 for ch in value):
        raise UnsafePath(f"work directory path {value!r} must be relative, '/'-separated, without control characters")
    parts = value.split("/")
    if any(part in ("", ".", "..") for part in parts):
        raise UnsafePath(f"work directory path {value!r} must not contain '..', '.' or empty parts")
    return value


def check_result_name(value) -> str:
    if not isinstance(value, str) or not RESULT_NAME_RE.match(value) or value in (".", ".."):
        raise UnsafePath(f"invalid result file name {value!r}", "Only plain file names (letters, digits, '.', '_', '-') can be fetched.")
    return value


def sha256_of_file(path: str) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for block in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(block)
    return digest.hexdigest()


def _mkdir_private(path: str):
    """Create path (and parents) mode 0700; refuse a symbolic link anywhere it already exists."""
    missing = []
    current = os.path.abspath(path)
    while not os.path.lexists(current):
        missing.append(current)
        parent = os.path.dirname(current)
        if parent == current:
            break
        current = parent
    for directory in reversed(missing):
        try:
            os.mkdir(directory, PRIVATE_DIR_MODE)
        except FileExistsError:
            pass
        os.chmod(directory, PRIVATE_DIR_MODE)
    info = os.lstat(path)
    if stat.S_ISLNK(info.st_mode) or not stat.S_ISDIR(info.st_mode):
        raise UnsafePath(f"{path} is not a directory (symbolic links are refused)")


def _pid_alive(pid: int) -> bool:
    if pid <= 0:
        return False
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


class Workroot():
    """The remote-controller cache and work directories of one user on this host."""

    def __init__(self, root: str = None):
        self.root = os.path.abspath(root or default_workroot())
        self.cache = os.path.join(self.root, "cache", "sha256")
        self.tmp = os.path.join(self.root, "cache", "tmp")
        self.runs = os.path.join(self.root, "runs")

    # ------------------------------------------------------------------
    def ensure(self) -> str:
        """Create the private directories (below the runtime root through nerl_paths when possible)."""
        try:
            import nerl_paths
            if nerl_paths.is_within_runtime_dir(self.root):
                for path in (self.cache, self.tmp, self.runs):
                    nerl_paths.ensure_private_dir(path)
                return self.root
        except ImportError:
            pass
        for path in (self.cache, self.tmp, self.runs):
            _mkdir_private(path)
        return self.root

    def disk_free_bytes(self) -> int:
        probe = self.root
        while not os.path.isdir(probe):
            parent = os.path.dirname(probe)
            if parent == probe:
                break
            probe = parent
        try:
            return int(shutil.disk_usage(probe).free)
        except OSError:
            return 0

    def cache_path(self, sha: str) -> str:
        return os.path.join(self.cache, sha[:2], sha)

    def part_path(self, sha: str) -> str:
        return os.path.join(self.tmp, f"{sha}.part")

    def run_dir(self, run_id: str) -> str:
        return os.path.join(self.runs, check_run_id(run_id))

    # ------------------------------------------------------------------
    # Upload
    # ------------------------------------------------------------------
    def stage_query(self, files) -> dict:
        """For each {sha256, size}: whether it is in the cache, else how many bytes a partial upload holds."""
        if not isinstance(files, list):
            raise StagingError("'files' must be a list")
        self.ensure()
        answer = []
        for entry in files:
            sha = check_sha256((entry or {}).get("sha256"))
            size = (entry or {}).get("size")
            cached = self.cache_path(sha)
            if os.path.isfile(cached) and not os.path.islink(cached) and (size is None or os.path.getsize(cached) == int(size)):
                answer.append({"sha256": sha, "present_bytes": os.path.getsize(cached), "complete": True})
                continue
            part = self.part_path(sha)
            present = os.path.getsize(part) if os.path.isfile(part) and not os.path.islink(part) else 0
            if size is not None and present > int(size):
                os.unlink(part)
                present = 0
            answer.append({"sha256": sha, "present_bytes": present, "complete": False})
        return {"files": answer}

    def stage_put(self, sha, offset, data, last=False, size=None) -> dict:
        """
        Append one base64 chunk at `offset` to the partial upload of `sha`. A chunk at an offset
        below the current size rewrites from there (a retried chunk); one beyond it is refused
        with OffsetMismatch (size_now says where to resume). With `last` the file is verified
        against sha (ChecksumMismatch deletes the partial upload) and moved into the cache.
        """
        sha = check_sha256(sha)
        self.ensure()
        cached = self.cache_path(sha)
        if os.path.isfile(cached) and not os.path.islink(cached):
            return {"sha256": sha, "size_now": os.path.getsize(cached), "complete": True}
        if not isinstance(offset, int) or isinstance(offset, bool) or offset < 0:
            raise StagingError(f"invalid offset {offset!r}")
        try:
            chunk = base64.b64decode(data or "", validate=True)
        except (ValueError, TypeError) as err:
            raise StagingError(f"chunk of {sha[:12]} is not valid base64: {err}")
        if len(chunk) > MAX_CHUNK_BYTES:
            raise StagingError(f"chunk of {len(chunk)} bytes is larger than {MAX_CHUNK_BYTES}")
        part = self.part_path(sha)
        flags = os.O_WRONLY | os.O_CREAT | _O_NOFOLLOW | _O_CLOEXEC
        fd = os.open(part, flags, PRIVATE_FILE_MODE)
        try:
            current = os.fstat(fd).st_size
            if offset > current:
                raise OffsetMismatch(f"chunk of {sha[:12]} at offset {offset} does not continue the upload ({current} bytes)",
                                     "NerlWorld resumes from size_now.", size_now=current)
            os.ftruncate(fd, offset)
            os.lseek(fd, offset, os.SEEK_SET)
            view = memoryview(chunk)
            while view:
                written = os.write(fd, view)
                view = view[written:]
            size_now = offset + len(chunk)
        finally:
            os.close(fd)
        if not last:
            return {"sha256": sha, "size_now": size_now, "complete": False}
        if size is not None and int(size) != size_now:
            os.unlink(part)
            raise ChecksumMismatch(f"upload of {sha[:12]} has {size_now} bytes, expected {size}",
                                   "The file changed while it was uploaded: start the run again.")
        actual = sha256_of_file(part)
        if actual != sha:
            os.unlink(part)
            raise ChecksumMismatch(f"upload of {sha[:12]} has sha256 {actual[:12]}: the data was corrupted or the file changed",
                                   "Start the run again (the upload restarts from the beginning).")
        _mkdir_private(os.path.dirname(cached))
        os.chmod(part, PRIVATE_FILE_MODE)
        os.replace(part, cached)
        return {"sha256": sha, "size_now": size_now, "complete": True}

    # ------------------------------------------------------------------
    # Work directories
    # ------------------------------------------------------------------
    def workdir_create(self, run_id, files) -> dict:
        """
        Create runs/<run_id> with `files`: [{path, sha256} (from the cache, hard-linked or copied)
        | {path, text} (UTF-8 text)]. Paths are relative to the work directory.
        """
        run_dir = self.run_dir(run_id)
        if not isinstance(files, list) or len(files) > MAX_WORKDIR_FILES:
            raise StagingError(f"'files' must be a list of at most {MAX_WORKDIR_FILES} entries")
        planned = []
        seen = set()
        for entry in files:
            if not isinstance(entry, dict):
                raise StagingError("every work directory entry must be an object")
            rel = check_relative_path(entry.get("path"))
            if rel in seen:
                raise UnsafePath(f"work directory path {rel!r} is listed twice")
            seen.add(rel)
            if "text" in entry:
                if not isinstance(entry["text"], str):
                    raise StagingError(f"'text' of {rel} must be a string")
                planned.append((rel, None, entry["text"]))
            else:
                sha = check_sha256(entry.get("sha256"))
                if not os.path.isfile(self.cache_path(sha)):
                    raise StagingError(f"{rel}: {sha[:12]} was not uploaded", "Upload the inputs (stage_put) before workdir_create.")
                planned.append((rel, sha, None))
        self.ensure()
        if os.path.lexists(run_dir):
            if os.path.islink(run_dir) or not os.path.isdir(run_dir):
                raise UnsafePath(f"{run_dir} exists and is not a directory")
            shutil.rmtree(run_dir)
        _mkdir_private(run_dir)
        for rel, sha, text in planned:
            target = os.path.join(run_dir, *rel.split("/"))
            _mkdir_private(os.path.dirname(target))
            if os.path.lexists(target):
                raise UnsafePath(f"{rel} already exists in the work directory")
            if text is not None:
                fd = os.open(target, os.O_WRONLY | os.O_CREAT | os.O_EXCL | _O_NOFOLLOW | _O_CLOEXEC, PRIVATE_FILE_MODE)
                with os.fdopen(fd, "w", encoding="utf-8") as handle:
                    handle.write(text)
            else:
                try:
                    os.link(self.cache_path(sha), target)
                except OSError:
                    shutil.copyfile(self.cache_path(sha), target, follow_symlinks=False)
                    os.chmod(target, PRIVATE_FILE_MODE)
        _mkdir_private(os.path.join(run_dir, "results"))
        with open(os.path.join(run_dir, "bridge.pid"), "w", encoding="utf-8") as handle:
            handle.write(str(os.getpid()))
        return {"workdir": run_dir, "files": len(planned)}

    # ------------------------------------------------------------------
    # Results
    # ------------------------------------------------------------------
    def results_dir(self, run_id) -> str:
        return os.path.join(self.run_dir(run_id), "results")

    def results_list(self, run_id) -> dict:
        """The regular files directly in runs/<run_id>/results with plain names: [{name, size, sha256}]."""
        directory = self.results_dir(run_id)
        if not os.path.isdir(directory) or os.path.islink(directory):
            raise StagingError(f"no results for run {run_id}", "The run did not export results on the main server host.")
        files = []
        for name in sorted(os.listdir(directory)):
            path = os.path.join(directory, name)
            if not RESULT_NAME_RE.match(name) or name.startswith("."):
                continue
            info = os.lstat(path)
            if not stat.S_ISREG(info.st_mode):
                continue
            files.append({"name": name, "size": info.st_size, "sha256": sha256_of_file(path)})
            if len(files) >= MAX_RESULT_FILES:
                break
        return {"run_id": run_id, "files": files}

    def file_read(self, run_id, name, offset=0, length=MAX_READ_BYTES, area="results") -> dict:
        """
        At most 1 MiB of results/<name> from offset, base64: {data, offset, size, eof}. area "configs"
        reads the run's dc.json / conn.json / exp.json instead (a run fetched without its local folder).
        """
        name = check_result_name(name)
        if area not in ("results", "configs"):
            raise UnsafePath(f"unknown file area {area!r}")
        if area == "configs" and name not in CONFIG_NAMES:
            raise UnsafePath(f"{name} is not a run config", f"Configs are {', '.join(CONFIG_NAMES)}.")
        if not isinstance(offset, int) or isinstance(offset, bool) or offset < 0:
            raise StagingError(f"invalid offset {offset!r}")
        if not isinstance(length, int) or isinstance(length, bool) or length <= 0 or length > MAX_READ_BYTES:
            raise StagingError(f"length must be 1..{MAX_READ_BYTES} bytes (got {length!r})")
        folder = self.results_dir(run_id) if area == "results" else self.run_dir(run_id)
        path = os.path.join(folder, name)
        try:
            fd = os.open(path, os.O_RDONLY | _O_NOFOLLOW | _O_CLOEXEC)
        except OSError as err:
            raise StagingError(f"cannot read {name} of run {run_id}: {err.strerror or err}")
        try:
            info = os.fstat(fd)
            if not stat.S_ISREG(info.st_mode):
                raise UnsafePath(f"{name} is not a regular file")
            os.lseek(fd, offset, os.SEEK_SET)
            data = os.read(fd, length)
        finally:
            os.close(fd)
        return {"name": name, "offset": offset, "size": info.st_size,
                "data": base64.b64encode(data).decode("ascii"), "eof": offset + len(data) >= info.st_size}

    # ------------------------------------------------------------------
    # Retention
    # ------------------------------------------------------------------
    def cleanup(self, keep_runs=10, keep_days=14, cache_max_gib=10, protect=(), now=None) -> dict:
        """
        Remove run directories beyond the newest `keep_runs` or older than `keep_days` (never a
        protected one or one whose bridge is alive), partial uploads older than `keep_days`, and
        cached inputs no run uses, oldest first, until the cache is below `cache_max_gib`.
        """
        now = time.time() if now is None else now
        keep_runs, keep_days = max(0, int(keep_runs)), max(0.0, float(keep_days))
        limit = max(0.0, float(cache_max_gib)) * (1024 ** 3)
        protect = set(protect or ())
        removed_runs = []
        if os.path.isdir(self.runs):
            entries = []
            for name in os.listdir(self.runs):
                path = os.path.join(self.runs, name)
                if RUN_ID_RE.match(name) and os.path.isdir(path) and not os.path.islink(path):
                    entries.append((os.lstat(path).st_mtime, name, path))
            entries.sort(reverse=True)
            for index, (mtime, name, path) in enumerate(entries):
                if name in protect or self._bridge_alive(path):
                    continue
                if index >= keep_runs or now - mtime > keep_days * 86400:
                    shutil.rmtree(path, ignore_errors=True)
                    removed_runs.append(name)
        removed_parts = 0
        if os.path.isdir(self.tmp):
            for name in os.listdir(self.tmp):
                path = os.path.join(self.tmp, name)
                if name.endswith(".part") and os.path.isfile(path) and now - os.lstat(path).st_mtime > keep_days * 86400:
                    os.unlink(path)
                    removed_parts += 1
        removed_bytes = 0
        cached = []
        if os.path.isdir(self.cache):
            for prefix in os.listdir(self.cache):
                folder = os.path.join(self.cache, prefix)
                if not os.path.isdir(folder) or os.path.islink(folder):
                    continue
                for name in os.listdir(folder):
                    path = os.path.join(folder, name)
                    info = os.lstat(path)
                    if stat.S_ISREG(info.st_mode):
                        cached.append((info.st_mtime, info.st_size, info.st_nlink, path))
        total = sum(size for _, size, _, _ in cached)
        for _, size, links, path in sorted(cached):
            if total <= limit:
                break
            if links > 1:
                continue  # hard-linked into a run directory that is kept
            os.unlink(path)
            total -= size
            removed_bytes += size
        return {"removed_runs": removed_runs, "removed_parts": removed_parts,
                "removed_cache_bytes": removed_bytes, "cache_bytes": total}

    @staticmethod
    def _bridge_alive(run_dir: str) -> bool:
        """The bridge that created the run, or its run host (state.json), is still running."""
        for name in ("bridge.pid", "host.pid"):
            try:
                with open(os.path.join(run_dir, name), encoding="utf-8") as handle:
                    pid = int(handle.read().strip() or 0)
            except (OSError, ValueError):
                continue
            if _pid_alive(pid):  # this bridge's own runs count as alive too
                return True
        return False
