################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Single source of truth for the nerlPlanner definitions.

The definition modules (Definitions, JsonElementWorkerDefinitions, the headers
exporters, ...) live in src_py/autogen - the build generates the C++/Erlang
headers from them.  The nerlPlanner modules of the same names are shims that
re-export the autogen modules, so nerlPlanner, the apiServer and NerlWorld all
see the same values:

    # nerlPlanner/Definitions.py
    reexport_autogen_module('Definitions', globals())

Autogen modules are loaded by path (importlib) at import time and cached in
sys.modules as AUTOGEN_MODULE_PREFIX + <name>.  While an autogen module is
executed, its bare imports of sibling modules (e.g. 'from Definitions import
VERSION' or 'from logger import *') resolve to the autogen copies, whatever is
first on sys.path (src_py/apiServer and src_py/nerlPlanner have modules with
the same names).
"""

import importlib.abc
import importlib.util
import os
import sys
import threading

AUTOGEN_DIR = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "autogen"))
AUTOGEN_MODULE_PREFIX = "_nerl_autogen_"

_lock = threading.RLock()
_exec_depth = 0
_stashed_modules = {}  # bare name -> module that was in sys.modules before the outermost autogen exec
_canonical_specs = {}  # AUTOGEN_MODULE_PREFIX + name -> spec of the autogen file


def autogen_module_path(name: str) -> str:
    return os.path.join(AUTOGEN_DIR, f"{name}.py")


def is_autogen_module(name: str) -> bool:
    return "." not in name and os.path.isfile(autogen_module_path(name))


class _AutogenSiblingsFinder(importlib.abc.MetaPathFinder, importlib.abc.Loader):
    """Resolves bare imports of autogen modules to their canonical (cached) autogen copies."""

    def find_spec(self, fullname, path=None, target=None):
        if path is None and is_autogen_module(fullname):
            return importlib.util.spec_from_loader(fullname, self)
        return None

    def create_module(self, spec):
        return load_autogen_module(spec.name)

    def exec_module(self, module):
        # already executed by load_autogen_module; the import system replaced
        # __spec__ with the bare-name spec - restore the canonical one
        canonical_spec = _canonical_specs.get(module.__name__)
        if canonical_spec is not None:
            module.__spec__ = canonical_spec


_finder = _AutogenSiblingsFinder()


def _enter_autogen_exec():
    """Bare sibling names must not resolve to apiServer / nerlPlanner modules while autogen code runs."""
    global _exec_depth
    if _exec_depth == 0:
        for file_name in os.listdir(AUTOGEN_DIR):
            name, ext = os.path.splitext(file_name)
            if ext == ".py" and name in sys.modules:
                _stashed_modules[name] = sys.modules.pop(name)
        sys.meta_path.insert(0, _finder)
    _exec_depth += 1


def _exit_autogen_exec():
    global _exec_depth
    _exec_depth -= 1
    if _exec_depth == 0:
        if _finder in sys.meta_path:
            sys.meta_path.remove(_finder)
        for file_name in os.listdir(AUTOGEN_DIR):
            name, ext = os.path.splitext(file_name)
            if ext == ".py" and name in sys.modules and sys.modules[name] is sys.modules.get(AUTOGEN_MODULE_PREFIX + name):
                del sys.modules[name]  # bare alias added during the exec
        sys.modules.update(_stashed_modules)
        _stashed_modules.clear()


def load_autogen_module(name: str):
    """The module src_py/autogen/<name>.py (loaded once per process)."""
    key = AUTOGEN_MODULE_PREFIX + name
    with _lock:
        if key in sys.modules:
            return sys.modules[key]
        path = autogen_module_path(name)
        if not os.path.isfile(path):
            raise ImportError(f"autogen module {name} not found: {path}", name=name, path=path)
        spec = importlib.util.spec_from_file_location(key, path)
        _canonical_specs[key] = spec
        module = importlib.util.module_from_spec(spec)
        sys.modules[key] = module
        _enter_autogen_exec()
        try:
            spec.loader.exec_module(module)
        except BaseException:
            sys.modules.pop(key, None)
            raise
        finally:
            _exit_autogen_exec()
        return module


def public_names(module) -> list:
    """Names re-exported by a shim: everything but dunder attributes."""
    return [name for name in vars(module) if not (name.startswith("__") and name.endswith("__"))]


def reexport_autogen_module(name: str, namespace: dict):
    """Copies the names of src_py/autogen/<name>.py into a shim's globals; returns the autogen module."""
    module = load_autogen_module(name)
    namespace.update({attr: getattr(module, attr) for attr in public_names(module)})
    if hasattr(module, "__all__"):
        namespace["__all__"] = list(module.__all__)
    namespace["AUTOGEN_MODULE"] = module
    return module
