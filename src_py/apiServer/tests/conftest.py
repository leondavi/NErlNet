################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
pytest configuration of the apiServer unit tests.

The apiServer modules import each other by bare module name (they are run with
src_py/apiServer on the path), so the same paths are added here.  The tests run
without a Nerlnet cluster and without network access:

    cd src_py && python3 -m pytest apiServer/tests -q
"""

import os
import sys

APISERVER_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
SRC_PY_DIR = os.path.abspath(os.path.join(APISERVER_DIR, ".."))
NERLPLANNER_DIR = os.path.join(SRC_PY_DIR, "nerlPlanner")

for path in (NERLPLANNER_DIR, SRC_PY_DIR, APISERVER_DIR):
    if path not in sys.path:
        sys.path.insert(0, path)
