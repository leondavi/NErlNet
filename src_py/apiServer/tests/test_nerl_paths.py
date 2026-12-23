################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""Runtime root resolution and safety checks (nerl_paths.py)."""

import errno
import os
import stat

import pytest

import nerl_paths
from nerl_paths import UnsafeRuntimePathError


@pytest.fixture
def home(tmp_path, monkeypatch):
    home_dir = tmp_path / "home"
    home_dir.mkdir()
    monkeypatch.setenv("HOME", str(home_dir))
    for name in ("NERLNET_RUNTIME_DIR", "NERLNET_CACHE_DIR", "NERLNET_DATA_DIR", "XDG_CACHE_HOME"):
        monkeypatch.delenv(name, raising=False)
    return home_dir


@pytest.fixture
def root(tmp_path, monkeypatch):
    runtime = tmp_path / "rt"
    monkeypatch.setenv("NERLNET_RUNTIME_DIR", str(runtime))
    return runtime


# ---------------------------------------------------------------------------
# Resolution
# ---------------------------------------------------------------------------
def test_env_overrides_everything(home, tmp_path, monkeypatch):
    monkeypatch.setenv("NERLNET_RUNTIME_DIR", str(tmp_path / "custom" / "run"))
    assert nerl_paths.runtime_dir() == str(tmp_path / "custom" / "run")


def test_default_under_the_user_cache(home, monkeypatch):
    monkeypatch.setattr(nerl_paths, "_is_macos", lambda: False)
    assert nerl_paths.runtime_dir() == str(home / ".cache" / "nerlnet" / "run")
    monkeypatch.setenv("XDG_CACHE_HOME", str(home / "xdg"))
    assert nerl_paths.runtime_dir() == str(home / "xdg" / "nerlnet" / "run")
    monkeypatch.setattr(nerl_paths, "_is_macos", lambda: True)
    assert nerl_paths.runtime_dir() == str(home / "Library" / "Caches" / "nerlnet" / "run")


def test_unusable_home_falls_back_to_tmpdir(tmp_path, monkeypatch):
    monkeypatch.delenv("NERLNET_RUNTIME_DIR", raising=False)
    monkeypatch.setenv("HOME", str(tmp_path / "missing"))
    monkeypatch.setenv("TMPDIR", str(tmp_path))
    assert nerl_paths.runtime_dir() == str(tmp_path / f"nerlnet-{os.geteuid()}")
    monkeypatch.delenv("HOME")
    assert nerl_paths.runtime_dir() == str(tmp_path / f"nerlnet-{os.geteuid()}")


def test_resolution_creates_nothing(home, monkeypatch):
    monkeypatch.setattr(nerl_paths, "_is_macos", lambda: False)
    nerl_paths.runtime_dir()
    nerl_paths.data_dir()
    assert list(home.iterdir()) == []


def test_data_and_cache_dirs(home, tmp_path, monkeypatch):
    assert nerl_paths.cache_dir() == str(home / ".cache" / "nerlnet")
    assert nerl_paths.data_dir() == str(home / ".cache" / "nerlnet" / "data")
    assert nerl_paths.default_dataset_dir() == str(home / ".cache" / "nerlnet" / "data" / "NerlnetData-master" / "nerlnet")
    monkeypatch.setenv("NERLNET_CACHE_DIR", str(tmp_path / "c"))
    assert nerl_paths.data_dir() == str(tmp_path / "c" / "data")
    monkeypatch.setenv("NERLNET_DATA_DIR", str(tmp_path / "d"))
    assert nerl_paths.data_dir() == str(tmp_path / "d")


# ---------------------------------------------------------------------------
# Safe creation
# ---------------------------------------------------------------------------
def test_root_is_created_private(root):
    assert nerl_paths.ensure_runtime_dir() == str(root)
    assert stat.S_IMODE(os.lstat(root).st_mode) == 0o700


def test_subdirs_are_created_private(root):
    path = nerl_paths.ensure_runtime_subdir("torch", "models", "pt", "abc")
    assert path == str(root / "torch" / "models" / "pt" / "abc")
    for part in (root / "torch", root / "torch" / "models", root / "torch" / "models" / "pt", root / "torch" / "models" / "pt" / "abc"):
        assert stat.S_IMODE(os.lstat(part).st_mode) == 0o700


def test_world_writable_root_is_rejected(root):
    root.mkdir()
    os.chmod(root, 0o777)
    with pytest.raises(UnsafeRuntimePathError, match="group/other"):
        nerl_paths.ensure_runtime_dir()
    assert stat.S_IMODE(os.lstat(root).st_mode) == 0o777  # an existing root is never "fixed" silently


def test_group_writable_intermediate_is_rejected(root):
    nerl_paths.ensure_runtime_dir()
    (root / "results").mkdir()
    os.chmod(root / "results", 0o770)
    with pytest.raises(UnsafeRuntimePathError, match="group/other"):
        nerl_paths.ensure_private_dir(str(root / "results" / "exp1"))
    assert not (root / "results" / "exp1").exists()


def test_symlinked_root_is_rejected(root, tmp_path):
    target = tmp_path / "elsewhere"
    target.mkdir(mode=0o700)
    root.symlink_to(target)
    with pytest.raises(UnsafeRuntimePathError, match="symbolic link"):
        nerl_paths.ensure_runtime_dir()


def test_symlinked_intermediate_is_rejected(root, tmp_path):
    nerl_paths.ensure_runtime_dir()
    target = tmp_path / "attacker"
    target.mkdir(mode=0o700)
    (root / "temp_data").symlink_to(target)
    with pytest.raises(UnsafeRuntimePathError, match="symbolic link"):
        nerl_paths.ensure_private_dir(str(root / "temp_data" / "exp"))
    assert list(target.iterdir()) == []


def test_file_in_place_of_a_directory_is_rejected(root):
    nerl_paths.ensure_runtime_dir()
    (root / "logs").write_text("x")
    with pytest.raises(UnsafeRuntimePathError, match="not a directory"):
        nerl_paths.ensure_runtime_subdir("logs")


def test_foreign_owner_is_rejected(root, monkeypatch):
    nerl_paths.ensure_runtime_dir()
    monkeypatch.setattr(nerl_paths, "my_uid", lambda: os.geteuid() + 1)
    with pytest.raises(UnsafeRuntimePathError, match="owned by uid"):
        nerl_paths.check_private_dir(str(root))


def test_unsafe_parent_is_rejected(root, monkeypatch):
    real_stat = os.stat

    class ForeignStat:
        def __init__(self, info):
            self.st_uid = os.geteuid() + 1
            self.st_mode = info.st_mode | 0o777

    monkeypatch.setattr(nerl_paths.os, "stat", lambda path, *a, **k: ForeignStat(real_stat(path)) if str(path) == str(root.parent) else real_stat(path, *a, **k))
    with pytest.raises(UnsafeRuntimePathError, match="parent"):
        nerl_paths.ensure_runtime_dir()


def test_root_owned_sticky_parent_is_accepted(root, monkeypatch):
    real_stat = os.stat

    class StickyRootStat:
        st_uid = 0
        st_mode = stat.S_IFDIR | 0o1777

    monkeypatch.setattr(nerl_paths.os, "stat", lambda path, *a, **k: StickyRootStat() if str(path) == str(root.parent) else real_stat(path, *a, **k))
    assert nerl_paths.ensure_runtime_dir() == str(root)


def test_ensure_dir_outside_the_runtime_root_is_plain_makedirs(root, tmp_path):
    other = tmp_path / "user_results" / "x"
    assert nerl_paths.ensure_dir(str(other)) == str(other)
    assert other.is_dir()
    assert not root.exists()


def test_paths_outside_the_root_are_refused(root, tmp_path):
    with pytest.raises(ValueError):
        nerl_paths.ensure_private_dir(str(tmp_path / "outside"))


# ---------------------------------------------------------------------------
# Files
# ---------------------------------------------------------------------------
def test_open_private_new_refuses_symlinks_and_existing_files(root, tmp_path):
    nerl_paths.ensure_runtime_dir()
    victim = tmp_path / "victim.txt"
    victim.write_text("keep")
    (root / "link.txt").symlink_to(victim)
    with pytest.raises(OSError) as info:
        nerl_paths.open_private_new(str(root / "link.txt"))
    assert info.value.errno in (errno.EEXIST, errno.ELOOP)
    assert victim.read_text() == "keep"
    (root / "plain.txt").write_text("old")
    with pytest.raises(FileExistsError):
        nerl_paths.open_private_new(str(root / "plain.txt"))


def test_open_private_new_uses_o_nofollow(root, monkeypatch):
    nerl_paths.ensure_runtime_dir()
    seen = {}
    real_open = os.open

    def spy(path, flags, mode=0o777):
        seen["flags"], seen["mode"] = flags, mode
        return real_open(path, flags, mode)

    monkeypatch.setattr(nerl_paths.os, "open", spy)
    nerl_paths.open_private_new(str(root / "f.txt")).close()
    assert seen["flags"] & os.O_EXCL and seen["flags"] & os.O_CREAT and seen["flags"] & os.O_NOFOLLOW
    assert seen["mode"] == 0o600
    assert stat.S_IMODE(os.lstat(root / "f.txt").st_mode) == 0o600


def test_atomic_write_replaces_a_planted_symlink_without_following_it(root, tmp_path):
    nerl_paths.ensure_runtime_subdir("results")
    victim = tmp_path / "victim.txt"
    victim.write_text("keep")
    target = root / "results" / "out.json"
    target.symlink_to(victim)
    with nerl_paths.atomic_write(str(target)) as handle:
        handle.write("{}")
    assert victim.read_text() == "keep"
    assert not target.is_symlink() and target.read_text() == "{}"
    assert [p.name for p in (root / "results").iterdir()] == ["out.json"]  # no temporary file left


def test_atomic_write_validates_runtime_dirs(root):
    nerl_paths.ensure_runtime_dir()
    (root / "results").mkdir()
    os.chmod(root / "results", 0o777)
    with pytest.raises(UnsafeRuntimePathError):
        with nerl_paths.atomic_write(str(root / "results" / "a.csv")) as handle:
            handle.write("x")


def test_atomic_write_failure_leaves_no_file(root):
    nerl_paths.ensure_runtime_subdir("results")
    with pytest.raises(RuntimeError):
        with nerl_paths.atomic_write(str(root / "results" / "a.csv")) as handle:
            handle.write("partial")
            raise RuntimeError("boom")
    assert list((root / "results").iterdir()) == []


# ---------------------------------------------------------------------------
# Logical paths
# ---------------------------------------------------------------------------
def test_logical_wire_names():
    assert nerl_paths.LOGICAL_DC_JSON == "jsons/dc.json"
    assert nerl_paths.LOGICAL_CONN_JSON == "jsons/conn.json"
    assert nerl_paths.logical_torch_model_path("ab-c1", "/x/y/model.pt") == "torch/models/pt/abc1/model.pt"
    assert nerl_paths.logical_onnx_model_path("s1", "m.onnx") == "onnx/models/s1/m.onnx"
    with pytest.raises(ValueError):
        nerl_paths.logical_torch_model_path("---", "m.pt")


def test_logical_to_path(root):
    assert nerl_paths.logical_to_path("jsons/dc.json") == str(root / "jsons" / "dc.json")
    assert nerl_paths.logical_to_path("/tmp/nerlnet/jsons/dc.json") == str(root / "jsons" / "dc.json")
    assert nerl_paths.logical_to_path("torch/models/pt/a/m.pt", root="/r") == os.path.join("/r", "torch", "models", "pt", "a", "m.pt")
    for bad in ("/etc/passwd", "jsons/../../x", "..", "", "/tmp/nerlnet", "a\0b", "/tmp/nerlnetx/a"):
        with pytest.raises(ValueError):
            nerl_paths.logical_to_path(bad)


# ---------------------------------------------------------------------------
# Dataset paths
# ---------------------------------------------------------------------------
def test_resolve_data_path_expands_and_maps_the_legacy_prefix(tmp_path, monkeypatch):
    data = tmp_path / "data"
    monkeypatch.setenv("NERLNET_DATA_DIR", str(data))
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    monkeypatch.setenv("MY_SETS", str(tmp_path / "sets"))
    legacy = "/tmp/nerlnet/data/zz-nerlnet-pytest-absent/nerlnet/synthetic_full.csv"
    assert nerl_paths.resolve_data_path(legacy) == str(data / "zz-nerlnet-pytest-absent" / "nerlnet" / "synthetic_full.csv")
    assert nerl_paths.resolve_data_path("~/a.csv") == str(tmp_path / "home" / "a.csv")
    assert nerl_paths.resolve_data_path("$MY_SETS/b.csv") == str(tmp_path / "sets" / "b.csv")
    assert nerl_paths.resolve_data_path("${NERLNET_DATA_DIR}/c.csv") == str(data / "c.csv")
    assert nerl_paths.resolve_data_path("rel/d.csv", base_dir=str(tmp_path)) == str(tmp_path / "rel" / "d.csv")


def test_legacy_dataset_left_at_the_old_location_is_used_when_ours(tmp_path, monkeypatch):
    legacy_root = tmp_path / "legacy"
    (legacy_root / "set").mkdir(parents=True)
    (legacy_root / "set" / "a.csv").write_text("1,2\n")
    monkeypatch.setattr(nerl_paths, "LEGACY_DATA_PREFIX", str(legacy_root))
    monkeypatch.setenv("NERLNET_DATA_DIR", str(tmp_path / "data"))
    assert nerl_paths.resolve_data_path(str(legacy_root / "set" / "a.csv")) == str(legacy_root / "set" / "a.csv")
    (tmp_path / "data" / "set").mkdir(parents=True)
    (tmp_path / "data" / "set" / "a.csv").write_text("1,2\n")  # the new location wins once it exists
    assert nerl_paths.resolve_data_path(str(legacy_root / "set" / "a.csv")) == str(tmp_path / "data" / "set" / "a.csv")
    (legacy_root / "set" / "b.csv").symlink_to(legacy_root / "set" / "a.csv")  # never a symlink at the old location
    assert nerl_paths.resolve_data_path(str(legacy_root / "set" / "b.csv")) == str(tmp_path / "data" / "set" / "b.csv")


def test_data_dir_token_expands_without_the_env(tmp_path, monkeypatch):
    monkeypatch.delenv("NERLNET_DATA_DIR", raising=False)
    monkeypatch.setenv("NERLNET_CACHE_DIR", str(tmp_path / "cache"))
    assert nerl_paths.resolve_data_path("$NERLNET_DATA_DIR/e.csv") == str(tmp_path / "cache" / "data" / "e.csv")


def test_experiment_flow_resolves_csv_file_path(tmp_path, monkeypatch):
    """parse_experiment_flow_json maps csvFilePath before the dataset is opened."""
    import experiment_flow
    seen = {}
    monkeypatch.setenv("NERLNET_DATA_DIR", str(tmp_path / "data"))
    flow = experiment_flow.ExperimentFlow.__new__(experiment_flow.ExperimentFlow)
    flow.batch_size_dc = None
    flow.exp_phase_list = []
    flow.set_csv_dataset = lambda path, *args: seen.setdefault("csv", path)
    exp = tmp_path / "exp.json"
    exp.write_text('{"experimentName": "e", "experimentType": "classification", "batchSize": 10, '
                   '"csvFilePath": "/tmp/nerlnet/data/x/y.csv", "numOfFeatures": "1", "numOfLabels": "1", '
                   '"headersNames": "a", "Phases": []}')
    flow.parse_experiment_flow_json(str(exp))
    assert seen["csv"] == str(tmp_path / "data" / "x" / "y.csv")
