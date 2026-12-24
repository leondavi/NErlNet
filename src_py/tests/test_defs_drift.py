################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Definitions drift: src_py/autogen is the single source of truth of the
definition modules; the nerlPlanner modules of the same names are shims that
re-export them.  These tests fail when a nerlPlanner copy diverges again.

    cd src_py && python3 -m pytest tests -q
"""

import ast
import importlib
import os
import subprocess
import sys
import textwrap

import pytest

SRC_PY_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
AUTOGEN_DIR = os.path.join(SRC_PY_DIR, "autogen")
NERLPLANNER_DIR = os.path.join(SRC_PY_DIR, "nerlPlanner")

for path in (NERLPLANNER_DIR, SRC_PY_DIR):
    if path not in sys.path:
        sys.path.insert(0, path)

SHIMMED_MODULES = ["Definitions", "JsonElementWorkerDefinitions", "ErlHeadersExporter", "CppHeadersExporter",
                   "CppHeadersExporterDefs", "ErlHeadersExporterDefs", "JsonDistributedConfigDefs", "JsonElementsDefinitions"]

autogen_shim = importlib.import_module("nerlPlanner._autogen")


def autogen_top_level_names(name: str) -> set:
    """Names defined at the top level of src_py/autogen/<name>.py (assignments, functions, classes)"""
    with open(os.path.join(AUTOGEN_DIR, f"{name}.py")) as source:
        tree = ast.parse(source.read())
    names = set()
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
            names.add(node.name)
        elif isinstance(node, (ast.Assign, ast.AnnAssign)):
            targets = node.targets if isinstance(node, ast.Assign) else [node.target]
            names.update(target.id for target in targets if isinstance(target, ast.Name))
    return names


@pytest.mark.parametrize("name", SHIMMED_MODULES)
def test_shim_reexports_the_autogen_module(name):
    shim = importlib.import_module(f"nerlPlanner.{name}")
    autogen_module = autogen_shim.load_autogen_module(name)
    assert shim.AUTOGEN_MODULE is autogen_module
    assert os.path.samefile(autogen_module.__file__, os.path.join(AUTOGEN_DIR, f"{name}.py"))
    autogen_names = set(autogen_shim.public_names(autogen_module))
    shim_names = set(autogen_shim.public_names(shim)) - {"AUTOGEN_MODULE", "reexport_autogen_module"}
    assert shim_names == autogen_names
    for attr in autogen_names:
        assert getattr(shim, attr) is getattr(autogen_module, attr), f"nerlPlanner.{name}.{attr} drifted from autogen"
    assert autogen_top_level_names(name) <= shim_names


@pytest.mark.parametrize("name", SHIMMED_MODULES)
def test_top_level_and_package_imports_agree(name):
    """nerlPlanner modules are imported both as nerlPlanner.<name> (apiServer) and <name> (nerlPlanner itself)"""
    package_module = importlib.import_module(f"nerlPlanner.{name}")
    top_level_module = importlib.import_module(name)
    assert top_level_module.AUTOGEN_MODULE is package_module.AUTOGEN_MODULE


@pytest.mark.parametrize("name", SHIMMED_MODULES)
def test_shim_files_hold_no_definitions(name):
    """A shim only re-exports: any assignment, function or class would be a second copy of a definition"""
    with open(os.path.join(NERLPLANNER_DIR, f"{name}.py")) as source:
        tree = ast.parse(source.read())
    for node in tree.body:
        assert not isinstance(node, (ast.Assign, ast.AnnAssign, ast.AugAssign, ast.FunctionDef, ast.ClassDef)), \
            f"nerlPlanner/{name}.py line {node.lineno} defines something - edit src_py/autogen/{name}.py instead"


def test_definitions_values_used_by_the_apiserver():
    from nerlPlanner.JsonDistributedConfigDefs import KEY_BATCH_SIZE, KEY_FREQUENCY  # apiServer.py / networkComponents.py
    autogen_defs = autogen_shim.load_autogen_module("JsonDistributedConfigDefs")
    assert (KEY_BATCH_SIZE, KEY_FREQUENCY) == (autogen_defs.KEY_BATCH_SIZE, autogen_defs.KEY_FREQUENCY)
    from nerlPlanner.Definitions import VERSION
    assert VERSION == autogen_shim.load_autogen_module("Definitions").VERSION


def test_bare_sibling_imports_do_not_leak():
    """
    apiServer has its own logger module: loading autogen must neither replace it in
    sys.modules nor give it to autogen code.  Runs in a fresh interpreter.
    """
    script = textwrap.dedent(f"""
        import sys
        sys.path[:0] = [{os.path.join(SRC_PY_DIR, 'apiServer')!r}, {NERLPLANNER_DIR!r}, {SRC_PY_DIR!r}]
        import logger as api_logger
        assert api_logger.__file__.endswith('apiServer/logger.py'), api_logger.__file__
        import nerlPlanner.ErlHeadersExporter as exporter
        assert sys.modules['logger'] is api_logger
        autogen_logger = sys.modules['_nerl_autogen_logger']
        assert autogen_logger.__file__.endswith('autogen/logger.py'), autogen_logger.__file__
        assert sys.modules['_nerl_autogen_Definitions'].__spec__.name == '_nerl_autogen_Definitions'
        assert 'Definitions' not in sys.modules  # no bare alias left behind
        import Definitions  # the nerlPlanner shim, not a second copy of autogen
        assert Definitions.AUTOGEN_MODULE is sys.modules['_nerl_autogen_Definitions']
        assert exporter.NERLPLANNER_VERSION == Definitions.VERSION
        print('ok')
    """)
    result = subprocess.run([sys.executable, "-c", script], capture_output=True, text=True, cwd=SRC_PY_DIR, timeout=60)
    assert result.returncode == 0 and result.stdout.strip() == "ok", result.stderr


def test_exporter_shim_runs_as_a_script(tmp_path):
    """Build-step style invocation (nerlnet build) through the nerlPlanner shim produces the autogen output"""
    outputs = []
    for directory in (NERLPLANNER_DIR, AUTOGEN_DIR):
        output = tmp_path / f"{os.path.basename(directory)}.hrl"
        result = subprocess.run([sys.executable, os.path.join(directory, "ErlHeadersExporter.py"), "--gen_dc_fields_hrl", "-o", str(output)],
                                capture_output=True, text=True, cwd=str(tmp_path), timeout=60)
        assert result.returncode == 0, result.stderr
        outputs.append(output.read_text())
    assert outputs[0] == outputs[1] and "DC_KEY_BATCH_SIZE" in outputs[0]
