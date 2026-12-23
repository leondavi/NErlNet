################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
pytest configuration shared by every Python test under src_py.

The tests must never write to the user's real Nerlnet directories: before any
test module is imported, the per-user directory (~/.nerlnet), the runtime root
(~/.cache/nerlnet/run or ~/Library/Caches/nerlnet/run), the cache and the data
directory are pointed at a private temporary directory that is removed when the
session ends.  Tests that need other values override them with monkeypatch.
"""

import os
import shutil
import tempfile

_SESSION_DIR = tempfile.mkdtemp(prefix="nerlnet-pytest-")
_ISOLATED_ENV = {
    "NERLNET_USER_DIR": os.path.join(_SESSION_DIR, "user"),
    "NERLNET_RUNTIME_DIR": os.path.join(_SESSION_DIR, "run"),
    "NERLNET_CACHE_DIR": os.path.join(_SESSION_DIR, "cache"),
    "NERLNET_DATA_DIR": os.path.join(_SESSION_DIR, "data"),
}
os.environ.update(_ISOLATED_ENV)


def pytest_sessionfinish(session, exitstatus):
    shutil.rmtree(_SESSION_DIR, ignore_errors=True)
