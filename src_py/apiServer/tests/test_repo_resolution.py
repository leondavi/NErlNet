################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Checkout resolution without any system-wide link (nerl_user_config.nerlnet_repo_dir),
the install registry install.conf, the HuggingFace repository list of the user and the
logical wire paths of /sendJsons.
"""

import importlib
import json
import os
import subprocess
import sys

import pytest

import nerl_user_config as cfg
import definitions

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", ".."))

api_module = importlib.import_module("apiServer")
if not hasattr(api_module, "ApiServer"):
    api_module = importlib.import_module("apiServer.apiServer")


def make_checkout(path):
    (path / "src_py" / "apiServer").mkdir(parents=True)
    (path / "NerlnetRun.sh").write_text("#!/bin/sh\n")
    return path


@pytest.fixture
def env(tmp_path, monkeypatch):
    """No NERLNET_HOME / NERLNET_PATH, a private user dir and a module that is not in a checkout."""
    monkeypatch.delenv("NERLNET_HOME", raising=False)
    monkeypatch.delenv("NERLNET_PATH", raising=False)
    monkeypatch.setenv("NERLNET_USER_DIR", str(tmp_path / "user"))
    monkeypatch.setattr(cfg, "module_repo_dir", lambda: str(tmp_path / "not_a_checkout"))
    return tmp_path


def write_install_conf(tmp_path, text):
    (tmp_path / "user").mkdir(exist_ok=True)
    (tmp_path / "user" / "install.conf").write_text(text)


# ---------------------------------------------------------------------------
# install.conf
# ---------------------------------------------------------------------------
def test_read_install_conf_parses_without_executing(env):
    marker = env / "executed"
    write_install_conf(env, f"# Nerlnet install registry\n\nNERLNET_INSTALL_SCHEMA=1\n"
                            f"NERLNET_HOME=/abs/checkout\n  NERLNET_PREFIX = /p  \n"
                            f"not a key value line\n1BAD=x\nNERLNET_X=$(touch {marker})\nNERLNET_HOME=/abs/last\n")
    conf = cfg.read_install_conf()
    assert conf == {"NERLNET_INSTALL_SCHEMA": "1", "NERLNET_HOME": "/abs/last", "NERLNET_PREFIX": "/p",
                    "NERLNET_X": f"$(touch {marker})"}
    assert not marker.exists()


def test_read_install_conf_missing_is_empty(env):
    assert cfg.read_install_conf() == {}
    assert cfg.install_conf_path() == str(env / "user" / "install.conf")


# ---------------------------------------------------------------------------
# Precedence: NERLNET_HOME -> NERLNET_PATH -> module -> install.conf -> error
# ---------------------------------------------------------------------------
def test_nerlnet_home_wins(env, monkeypatch):
    home = make_checkout(env / "home_checkout")
    path = make_checkout(env / "path_checkout")
    monkeypatch.setattr(cfg, "module_repo_dir", lambda: str(make_checkout(env / "module_checkout")))
    write_install_conf(env, f"NERLNET_HOME={make_checkout(env / 'conf_checkout')}\n")
    monkeypatch.setenv("NERLNET_HOME", str(home))
    monkeypatch.setenv("NERLNET_PATH", str(path))
    assert cfg.nerlnet_repo_dir() == str(home)


def test_nerlnet_path_when_home_is_unset_or_not_a_checkout(env, monkeypatch):
    path = make_checkout(env / "path_checkout")
    monkeypatch.setenv("NERLNET_PATH", str(path))
    assert cfg.nerlnet_repo_dir() == str(path)
    monkeypatch.setenv("NERLNET_HOME", str(env / "empty_dir"))
    assert cfg.nerlnet_repo_dir() == str(path)


def test_module_checkout_before_install_conf(env, monkeypatch):
    module = make_checkout(env / "module_checkout")
    monkeypatch.setattr(cfg, "module_repo_dir", lambda: str(module))
    monkeypatch.setenv("NERLNET_PATH", str(env / "missing"))  # set but not a checkout: skipped
    write_install_conf(env, f"NERLNET_HOME={make_checkout(env / 'conf_checkout')}\n")
    assert cfg.nerlnet_repo_dir() == str(module)


def test_install_conf_is_the_last_resort(env):
    registered = make_checkout(env / "conf_checkout")
    write_install_conf(env, f"NERLNET_INSTALL_SCHEMA=1\nNERLNET_HOME={registered}\n")
    assert cfg.nerlnet_repo_dir() == str(registered)


def test_stale_install_conf_gives_a_clear_error(env):
    write_install_conf(env, f"NERLNET_HOME={env / 'moved_away'}\n")
    with pytest.raises(cfg.NerlnetRepoNotFoundError, match="Re-run NerlnetInstall.sh"):
        cfg.nerlnet_repo_dir()


def test_nothing_found_gives_a_clear_error(env):
    with pytest.raises(cfg.NerlnetRepoNotFoundError, match="NERLNET_HOME"):
        cfg.nerlnet_repo_dir()


def test_this_checkout_is_found_from_the_module():
    assert cfg.looks_like_checkout(cfg.module_repo_dir())
    assert os.path.samefile(cfg.module_repo_dir(), REPO)


def test_isolated_import_outside_the_repo_resolves_the_checkout(tmp_path):
    """python -I from another directory, no NERLNET_* env: definitions finds the checkout next to it."""
    env = {k: v for k, v in os.environ.items() if not k.startswith("NERLNET_")}
    env["HOME"] = str(tmp_path)  # no install.conf there
    code = ("import sys; sys.path.insert(0, %r); import definitions; print(definitions.NERLNET_PATH); "
            "print(definitions.NERLNET_TEMP_DIR)" % os.path.join(REPO, "src_py", "apiServer"))
    result = subprocess.run([sys.executable, "-I", "-c", code], cwd=str(tmp_path), env=env,
                            capture_output=True, text=True, timeout=120)
    assert result.returncode == 0, result.stderr
    repo_line, runtime_line = result.stdout.strip().splitlines()[-2:]
    assert os.path.samefile(repo_line, REPO)
    assert runtime_line.startswith(str(tmp_path))  # runtime root under the (fake) HOME, nothing in /tmp/nerlnet
    assert not (tmp_path / ".nerlnet").exists()     # importing creates nothing


def test_no_system_wide_link_in_the_python_sources():
    legacy = "/usr/local/lib/" + "nerlnet-lib"
    offenders = []
    for base in ("apiServer", "nerlWorldBridge", "nerlSensors", "onnxTools"):
        for dirpath, _, filenames in os.walk(os.path.join(REPO, "src_py", base)):
            for name in filenames:
                if name.endswith(".py"):
                    path = os.path.join(dirpath, name)
                    with open(path, encoding="utf-8", errors="replace") as handle:
                        if legacy in handle.read():
                            offenders.append(path)
    assert offenders == []


# ---------------------------------------------------------------------------
# HuggingFace repository list
# ---------------------------------------------------------------------------
def test_hf_repo_ids_default_and_user_copy(env, monkeypatch):
    assert definitions.hf_repo_ids_path() == definitions.HF_DATA_REPO_PATHS_JSON_DEFAULT
    assert os.path.isfile(definitions.HF_DATA_REPO_PATHS_JSON_DEFAULT)
    user_copy = env / "user" / "hf_repo_ids.json"
    user_copy.parent.mkdir(parents=True, exist_ok=True)
    user_copy.write_text('{"datasets": []}')
    assert definitions.hf_repo_ids_path() == str(user_copy)


def test_add_repo_writes_the_user_copy_only(env, monkeypatch):
    packaged = definitions.HF_DATA_REPO_PATHS_JSON_DEFAULT
    with open(packaged, "rb") as handle:
        packaged_bytes = handle.read()

    class FakeHfApi:
        def list_repo_files(self, repo_id, repo_type):
            return ["a.csv"]

    monkeypatch.setattr(api_module, "HfApi", FakeHfApi)
    api = api_module.ApiServer.__new__(api_module.ApiServer)
    api.add_repo_to_datasets_list("someone/new-dataset", "new", "desc")
    with open(env / "user" / "hf_repo_ids.json") as handle:
        user_list = json.load(handle)
    assert user_list["datasets"][-1]["id"] == "someone/new-dataset"
    with open(packaged, "rb") as handle:
        assert handle.read() == packaged_bytes  # the checkout is never written


def test_download_dataset_default_is_the_data_dir(env, monkeypatch):
    calls = []
    monkeypatch.setenv("NERLNET_DATA_DIR", str(env / "data"))
    monkeypatch.setattr(api_module, "snapshot_download", lambda **kwargs: calls.append(kwargs))
    api = api_module.ApiServer.__new__(api_module.ApiServer)
    with open(definitions.HF_DATA_REPO_PATHS_JSON_DEFAULT) as handle:
        first = json.load(handle)["datasets"][0]
    api.download_dataset(first["idx"])
    assert calls[0]["local_dir"] == str(env / "data" / "NerlnetData-master" / "nerlnet" / first["name"])


# ---------------------------------------------------------------------------
# Logical wire paths of /sendJsons
# ---------------------------------------------------------------------------
def test_wire_constants_are_logical():
    assert definitions.DC_FILE_ARCH_REMOTE_NAME == "jsons/dc.json"
    assert definitions.JSON_FILE_COMM_REMOTE_NAME == "jsons/conn.json"
    assert definitions.TORCH_REMOTE_MODEL_ROOT == "torch/models/pt"
    assert definitions.build_torch_remote_model_path("sha-1", "/local/dir/model.pt") == "torch/models/pt/sha1/model.pt"


def test_send_jsons_uses_logical_field_names_and_dc_paths(tmp_path, monkeypatch):
    import globalVars as globe
    from networkComponents import NetworkComponents
    from events_sync import EventSync

    dc_dir = tmp_path / "dcdir"
    (dc_dir / "models").mkdir(parents=True)
    (dc_dir / "models" / "net.pt").write_bytes(b"torchscript")
    (dc_dir / "models" / "net.onnx").write_bytes(b"onnx")
    dc = {"model_sha": {"t1": {"infraType": "torch", "pt_path": "models/net.pt"},       # relative to the dc folder
                        "o1": {"infraType": "onnx", "onnx_path": "models/net.onnx"}}}
    dc_path = dc_dir / "dc_x.json"
    dc_path.write_text(json.dumps(dc))
    conn_path = tmp_path / "conn_x.json"
    conn_path.write_text("{}")
    monkeypatch.chdir(tmp_path)  # not the dc folder: the dc folder must be used

    components = NetworkComponents.__new__(NetworkComponents)
    components.model_sha_map = dc["model_sha"]
    components.dc_dir = str(dc_dir)
    components.torch_model_assets = components._extract_torch_assets()
    components.onnx_model_assets = components._extract_onnx_assets()
    monkeypatch.setattr(globe, "components", components, raising=False)

    sent = {}

    class Transmitter:
        def send_jsons_to_devices(self, files):
            for field, (name, stream, _) in files:
                sent[field] = (name, stream.read())
            api.apiserver_event_sync.set_event_done(EventSync.SEND_JSONS)

    api = api_module.ApiServer.__new__(api_module.ApiServer)
    api.experiments_dict = {}
    api.apiserver_event_sync = EventSync()
    api.transmitter = Transmitter()
    api._dc_path, api._conn_path = str(dc_path), str(conn_path)
    api.send_jsons_to_devices()

    assert sorted(sent) == ["jsons/conn.json", "jsons/dc.json", "onnx/models/o1/net.onnx", "torch/models/pt/t1/net.pt"]
    assert not any(field.startswith("/") for field in sent)
    sent_dc = json.loads(sent["jsons/dc.json"][1])
    assert sent_dc["model_sha"]["t1"]["pt_path"] == "torch/models/pt/t1/net.pt"   # same logical path as the field
    assert sent_dc["model_sha"]["o1"]["onnx_path"] == "onnx/models/o1/net.onnx"
    assert sent["torch/models/pt/t1/net.pt"] == ("net.pt", b"torchscript")


def test_model_path_search_order(tmp_path, monkeypatch):
    from networkComponents import NetworkComponents
    import networkComponents
    repo = tmp_path / "repo"
    dc_dir = tmp_path / "dc"
    for base in (repo, dc_dir, tmp_path / "cwd"):
        (base / "m").mkdir(parents=True)
        (base / "m" / "a.pt").write_text(str(base))
    monkeypatch.setattr(networkComponents, "NERLNET_PATH", str(repo))
    monkeypatch.chdir(tmp_path / "cwd")
    components = NetworkComponents.__new__(NetworkComponents)
    components.dc_dir = str(dc_dir)
    assert components._resolve_asset_path("m/a.pt") == str(dc_dir / "m" / "a.pt")
    os.remove(dc_dir / "m" / "a.pt")
    assert components._resolve_asset_path("m/a.pt") == str(repo / "m" / "a.pt")
    os.remove(repo / "m" / "a.pt")
    assert components._resolve_asset_path("m/a.pt") == str(tmp_path / "cwd" / "m" / "a.pt")
    with pytest.raises(FileNotFoundError):
        components._resolve_asset_path("m/missing.pt")
