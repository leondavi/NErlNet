################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
NerlPlanner (classic) is deprecated since 1.7.0 and edits legacy OpenNN-format
files only.  These tests pin what is left of it:

- its library modules (the autogen shims, JsonElements.GetFields, the DC model)
  load without any GUI package - the apiServer and NerlWorld import them;
- importing any tracked dc_*.json never raises, and every file the planner
  cannot write back as it was read (1.7.0 native workers, collaborations, ...)
  is refused with code -7 and a message that names the reasons;
- every file it accepts survives import -> export without losing a key path.

    python3 -m pytest src_py/tests/test_nerlplanner_library.py -q
"""

import copy
import json
import os
import subprocess
import sys
import textwrap
from collections import OrderedDict

import pytest

SRC_PY_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
REPO_DIR = os.path.abspath(os.path.join(SRC_PY_DIR, ".."))
NERLPLANNER_DIR = os.path.join(SRC_PY_DIR, "nerlPlanner")
APISERVER_DIR = os.path.join(SRC_PY_DIR, "apiServer")

for path in (NERLPLANNER_DIR, SRC_PY_DIR):
    if path not in sys.path:
        sys.path.insert(0, path)

from JsonDistributedConfig import JsonDistributedConfig  # noqa: E402  (bare import, as the planner runs)
import JsonElementWorker  # noqa: E402

GUI_MODULES = ("PySimpleGUI", "FreeSimpleGUI", "tkinter", "_tkinter", "graphviz", "pydot")
SHIMMED_MODULES = ("Definitions", "JsonElementWorkerDefinitions", "ErlHeadersExporter", "CppHeadersExporter",
                   "CppHeadersExporterDefs", "ErlHeadersExporterDefs", "JsonDistributedConfigDefs",
                   "JsonElementsDefinitions")
UNSUPPORTED = JsonDistributedConfig.IMPORT_DC_JSON_ISSUE_UNSUPPORTED_CODE
LEGACY_INFRA_TYPES = ("", "0", "opennn", "onn")
DOC_PREFIX = "_doc_"


# ---------------------------------------------------------------------------
# (a) the library loads without GUI packages
# ---------------------------------------------------------------------------
BLOCK_GUI_PRELUDE = textwrap.dedent(f"""
    import importlib, importlib.abc, sys
    BLOCKED = {GUI_MODULES!r}

    class BlockGui(importlib.abc.MetaPathFinder):
        def find_spec(self, fullname, path=None, target=None):
            if fullname.split(".")[0] in BLOCKED:
                raise ImportError(f"GUI module {{fullname}} is blocked", name=fullname)
            return None

    sys.meta_path.insert(0, BlockGui())
    for blocked in BLOCKED:
        sys.modules.pop(blocked, None)
    sys.path[:0] = [{NERLPLANNER_DIR!r}, {SRC_PY_DIR!r}]

    def assert_no_gui_loaded():
        loaded = sorted(m for m in sys.modules if m.split(".")[0] in BLOCKED)
        assert not loaded, loaded
""")


def run_without_gui(body: str):
    script = BLOCK_GUI_PRELUDE + textwrap.dedent(body)
    return subprocess.run([sys.executable, "-c", script], capture_output=True, text=True, cwd=REPO_DIR, timeout=120)


def test_library_modules_load_without_gui_packages():
    result = run_without_gui(f"""
        for name in {SHIMMED_MODULES!r}:
            importlib.import_module("nerlPlanner." + name)
        from nerlPlanner.JsonElements import GetFields
        assert GetFields.get_port_field_name() == "port"
        import JsonDistributedConfig, JsonElementWorker   # the DC model (graphviz / pydot load on use only)
        assert_no_gui_loaded()
        print("OK")
    """)
    assert result.returncode == 0, result.stdout + result.stderr
    assert "OK" in result.stdout.splitlines()


def test_apiserver_network_components_load_without_gui_packages():
    result = run_without_gui(f"""
        sys.path.insert(0, {APISERVER_DIR!r})
        try:
            import networkComponents
        except ImportError as err:
            missing = (getattr(err, "name", "") or "").split(".")[0]
            if missing in BLOCKED:
                raise
            print("SKIP", missing or err)
            sys.exit(0)
        assert_no_gui_loaded()
        print("OK")
    """)
    assert result.returncode == 0, result.stdout + result.stderr
    if result.stdout.startswith("SKIP"):
        pytest.skip(f"apiServer dependencies are missing: {result.stdout.strip()}")
    assert "OK" in result.stdout.splitlines()


# ---------------------------------------------------------------------------
# tracked distributed config files
# ---------------------------------------------------------------------------
def tracked_dc_files():
    try:
        out = subprocess.run(["git", "ls-files", "*.json"], capture_output=True, text=True, cwd=REPO_DIR,
                             check=True).stdout.split()
    except (OSError, subprocess.CalledProcessError):
        out = []
        for root, _dirs, files in os.walk(REPO_DIR):
            if "/.git" in root or "/target" in root:
                continue
            out += [os.path.relpath(os.path.join(root, f), REPO_DIR) for f in files if f.endswith(".json")]
    return sorted(f for f in out if os.path.basename(f).startswith("dc_"))


DC_FILES = tracked_dc_files()


def load_json(rel_path):
    with open(os.path.join(REPO_DIR, rel_path)) as fd:
        return json.load(fd, object_pairs_hook=OrderedDict)


def is_native(doc) -> bool:
    """1.7.0 native file: collaborations or any worker that is not a legacy (OpenNN-format) model."""
    if "collaborations" in doc:
        return True
    return any(str(model.get("infraType", "")).strip().lower() not in LEGACY_INFRA_TYPES
               for model in doc.get("model_sha", {}).values())


def import_file(rel_path):
    dc = JsonDistributedConfig()
    return dc, dc.import_dc_json(os.path.join(REPO_DIR, rel_path))


def test_tracked_files_are_found():
    assert len(DC_FILES) > 40
    assert any("legacy_models" in f for f in DC_FILES)
    assert any(is_native(load_json(f)) for f in DC_FILES)


# ---------------------------------------------------------------------------
# (b) import never raises; native files are refused with -7
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("rel_path", DC_FILES)
def test_import_never_raises_and_refuses_native_files(rel_path):
    _dc, (code, message) = import_file(rel_path)
    assert isinstance(code, int) and isinstance(message, str)
    if is_native(load_json(rel_path)):
        assert code == UNSUPPORTED, (code, message)
    if code == UNSUPPORTED:
        assert "NerlDesigner" in message
        assert message.count("\n- ") >= 1, message  # names at least one reason


# ---------------------------------------------------------------------------
# (c) accepted files round-trip through export without losing a key path
# ---------------------------------------------------------------------------
def flatten(doc) -> dict:
    """{path: value}; named list entries keyed by name, a worker's model keyed by the worker's name."""
    models = doc.get("model_sha", {})
    paths = {}

    def walk(prefix, value):
        if isinstance(value, dict):
            for k, v in value.items():
                if isinstance(k, str) and k.startswith(DOC_PREFIX):
                    continue
                walk(f"{prefix}.{k}" if prefix else str(k), v)
        elif isinstance(value, list):
            for index, item in enumerate(value):
                key = item.get("name", index) if isinstance(item, dict) else index
                walk(f"{prefix}[{key}]", item)
        else:
            paths[prefix] = value

    for key, value in doc.items():
        if key == "model_sha":
            continue
        if key == "workers" and isinstance(value, list):
            for worker in value:
                worker = dict(worker)
                worker["model"] = models.get(worker.pop("model_sha", None))
                walk(f"workers[{worker.get('name')}]", worker)
            continue
        walk(key, value)
    return paths


def same_value(a, b) -> bool:
    try:
        return float(a) == float(b)
    except (TypeError, ValueError):
        return str(a) == str(b)


def lost_paths(before: dict, after: dict) -> list:
    flat_before, flat_after = flatten(before), flatten(after)
    return [p for p, v in flat_before.items() if p not in flat_after or not same_value(v, flat_after[p])]


ACCEPTED_FILES = [f for f in DC_FILES if import_file(f)[1][0] == 0]


def test_some_legacy_files_are_accepted():
    assert len(ACCEPTED_FILES) >= 10, ACCEPTED_FILES


@pytest.mark.parametrize("rel_path", ACCEPTED_FILES)
def test_accepted_files_round_trip_without_losing_key_paths(rel_path, tmp_path):
    dc, _ = import_file(rel_path)
    out = tmp_path / os.path.basename(rel_path)
    assert dc.export_dc_json(str(out)) == JsonDistributedConfig.EXPORT_DC_JSON_SUCCESS
    exported = json.loads(out.read_text(), object_pairs_hook=OrderedDict)
    assert lost_paths(load_json(rel_path), exported) == []
    # and the export is itself a file the planner accepts
    assert JsonDistributedConfig().import_dc_json(str(out)) == JsonDistributedConfig.IMPORT_DC_JSON_SUCCESS


# ---------------------------------------------------------------------------
# (d) 1.7.0 keys injected into an accepted legacy file are refused, each reason named
# ---------------------------------------------------------------------------
def _legacy_base():
    assert ACCEPTED_FILES
    return load_json(ACCEPTED_FILES[0])


def _inject_transport(doc):
    doc["nerlnetSettings"]["transport"] = "tcp"


def _inject_batch_timeout(doc):
    doc["nerlnetSettings"]["workerBatchTimeoutMs"] = "5000"


def _inject_collaborations(doc):
    doc["collaborations"] = [{"name": "g1", "type": "fedavg", "workers": "w1"}]


def _inject_source_args(doc):
    doc["sources"][0]["args"] = "dataset=mnist"


def _inject_device_key(doc):
    doc["devices"][0]["hostname"] = "edge-1"


def _inject_train_params(doc):
    next(iter(doc["model_sha"].values()))["train_params"] = {"lr": "0.01"}


def _inject_torch_worker(doc):
    model = next(iter(doc["model_sha"].values()))
    model["infraType"] = "torch"


def _inject_orphan_worker(doc):
    sha = doc["workers"][0]["model_sha"]
    doc["workers"].append(OrderedDict([("name", "orphanWorker"), ("model_sha", sha)]))


def _inject_top_level_key(doc):
    doc["linksProperties"] = {"default": {"latencyMs": "1"}}


INJECTIONS = [
    (_inject_transport, "transport"),
    (_inject_batch_timeout, "workerBatchTimeoutMs"),
    (_inject_collaborations, "collaborations"),
    (_inject_source_args, "args"),
    (_inject_device_key, "hostname"),
    (_inject_train_params, "train_params"),
    (_inject_torch_worker, "not legacy OpenNN-format"),
    (_inject_orphan_worker, "orphanWorker"),
    (_inject_top_level_key, "linksProperties"),
]


@pytest.mark.parametrize("inject, named", INJECTIONS, ids=[i[1] for i in INJECTIONS])
def test_injected_native_keys_are_refused(inject, named, tmp_path):
    doc = _legacy_base()
    inject(doc)
    path = tmp_path / "dc_injected.json"
    path.write_text(json.dumps(doc))
    code, message = JsonDistributedConfig().import_dc_json(str(path))
    assert code == UNSUPPORTED, (code, message)
    assert named in message
    assert "open it with NerlDesigner" in message


def test_all_injections_named_in_one_message():
    doc = _legacy_base()
    for inject, _named in INJECTIONS:
        if inject is not _inject_torch_worker:  # a torch worker hides its model keys behind "not legacy"
            inject(doc)
    code, message = JsonDistributedConfig().import_dc_dict(copy.deepcopy(doc))
    assert code == UNSUPPORTED
    for _inject, named in INJECTIONS:
        if named != "not legacy OpenNN-format":
            assert named in message, (named, message)


def test_broken_files_are_reported_not_raised(tmp_path):
    bad_json = tmp_path / "dc_bad.json"
    bad_json.write_text("{ not json")
    assert JsonDistributedConfig().import_dc_json(str(bad_json))[0] == -1
    assert JsonDistributedConfig().import_dc_json(str(tmp_path / "missing.json"))[0] == -1
    doc = _legacy_base()
    doc["mainServer"]["port"] = "not-a-port"
    code, _message = JsonDistributedConfig().import_dc_dict(doc)
    assert code < 0


# ---------------------------------------------------------------------------
# worker files (the GUI "load worker" paths)
# ---------------------------------------------------------------------------
def test_legacy_worker_file_loading(tmp_path):
    legacy_model = dict(next(iter(_legacy_base()["model_sha"].values())))
    legacy_model.pop("lossArgs", None)  # older legacy files have no lossArgs
    legacy_path = tmp_path / "worker_legacy.json"
    legacy_path.write_text(json.dumps(legacy_model))
    worker_dict, issue = JsonElementWorker.load_legacy_worker_file(str(legacy_path))
    assert issue == "" and worker_dict is not None
    assert JsonElementWorker.Worker.load_from_dict(worker_dict) is not None

    native = dict(legacy_model, infraType="torch", train_params={"lr": "0.1"})
    native_path = tmp_path / "worker_native.json"
    native_path.write_text(json.dumps(native))
    worker_dict, issue = JsonElementWorker.load_legacy_worker_file(str(native_path))
    assert worker_dict is None and "NerlDesigner" in issue

    extra_path = tmp_path / "worker_extra.json"
    extra_path.write_text(json.dumps(dict(legacy_model, newKey="1")))
    worker_dict, issue = JsonElementWorker.load_legacy_worker_file(str(extra_path))
    assert worker_dict is None and "newKey" in issue

    worker_dict, issue = JsonElementWorker.load_legacy_worker_file(str(tmp_path / "missing.json"))
    assert worker_dict is None and issue
