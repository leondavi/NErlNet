################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Tests of nerl_user_config: the ~/.nerlnet/settings.json contract shared with
NerlDesigner and NerlWorld (json_dirs, defaults, legacy nerlconfig, scanning).

    cd src_py && python3 -m pytest apiServer/tests/test_nerl_user_config.py -q
"""

import json
import os

import pytest

import nerl_user_config as cfg


def touch(path, content="{}"):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as handle:
        handle.write(content)
    return path


@pytest.fixture
def fake_env(tmp_path, monkeypatch):
    """A private NERLNET_USER_DIR and a fake checkout with inputJsonsFiles/ and config/."""
    user = tmp_path / "user"
    repo = tmp_path / "repo"
    (repo / "inputJsonsFiles").mkdir(parents=True)
    (repo / "src_py").mkdir()
    (repo / "config").mkdir()
    monkeypatch.setenv(cfg.NERLNET_USER_DIR_ENV, str(user))
    monkeypatch.setattr(cfg, "nerlnet_repo_dir", lambda: str(repo))
    return {"user": str(user), "repo": str(repo), "tmp": tmp_path}


def test_user_dir_follows_env(tmp_path, monkeypatch):
    monkeypatch.setenv(cfg.NERLNET_USER_DIR_ENV, str(tmp_path / "custom"))
    assert cfg.user_dir() == str(tmp_path / "custom")
    assert cfg.settings_path() == str(tmp_path / "custom" / "settings.json")
    assert cfg.user_json_dir() == str(tmp_path / "custom" / "json")


def test_user_dir_default_is_home(monkeypatch):
    monkeypatch.delenv(cfg.NERLNET_USER_DIR_ENV, raising=False)
    assert cfg.user_dir() == os.path.join(os.path.expanduser("~"), ".nerlnet")


def test_repo_dir_is_this_checkout():
    repo = cfg.nerlnet_repo_dir()
    assert os.path.isdir(os.path.join(repo, "inputJsonsFiles"))
    assert os.path.isfile(os.path.join(repo, "src_py", "apiServer", "nerl_user_config.py"))


def test_defaults_without_settings_and_user_json_dir_is_created(fake_env):
    assert not os.path.exists(os.path.join(fake_env["user"], "json"))
    dirs = cfg.get_json_dirs()
    assert dirs == [os.path.join(fake_env["repo"], "inputJsonsFiles"), os.path.join(fake_env["user"], "json")]
    assert os.path.isdir(os.path.join(fake_env["user"], "json"))
    assert not os.path.exists(cfg.settings_path())  # reading never writes the settings file


def test_add_remove_move_persist_and_keep_unknown_keys(fake_env):
    os.makedirs(cfg.user_dir())
    with open(cfg.settings_path(), "w") as handle:
        json.dump({"theme": "dark", "designer": {"recent": ["a"]}}, handle)
    extra = fake_env["tmp"] / "extra"
    extra.mkdir()

    dirs = cfg.add_json_dir(str(extra))
    assert dirs[-1] == str(extra)
    saved = json.load(open(cfg.settings_path()))
    assert saved["theme"] == "dark" and saved["designer"] == {"recent": ["a"]}
    assert saved["json_dirs"] == dirs

    assert cfg.add_json_dir(str(extra) + os.sep) == dirs  # same directory: no duplicate
    assert cfg.move_json_dir(str(extra), 0)[0] == str(extra)
    assert cfg.add_json_dir(str(extra), position=99)[-1] == str(extra)

    dirs = cfg.remove_json_dir(str(extra))
    assert str(extra) not in dirs
    assert json.load(open(cfg.settings_path()))["theme"] == "dark"


def test_removing_a_default_is_remembered(fake_env):
    repo_jsons = os.path.join(fake_env["repo"], "inputJsonsFiles")
    dirs = cfg.remove_json_dir(repo_jsons)
    assert dirs == [os.path.join(fake_env["user"], "json")]
    assert cfg.get_json_dirs() == dirs
    assert cfg.reset_json_dirs()[0] == repo_jsons


def test_add_missing_dir(fake_env):
    missing = str(fake_env["tmp"] / "nope")
    with pytest.raises(FileNotFoundError):
        cfg.add_json_dir(missing)
    assert cfg.add_json_dir(missing, create=True)[-1] == missing
    assert os.path.isdir(missing)


def test_relative_and_home_paths_are_normalized(fake_env, monkeypatch):
    monkeypatch.chdir(fake_env["tmp"])
    (fake_env["tmp"] / "rel").mkdir()
    assert cfg.add_json_dir("rel")[-1] == str(fake_env["tmp"] / "rel")
    assert cfg.normalize_dir("~/x") == os.path.join(os.path.expanduser("~"), "x")


def test_legacy_nerlconfig_lines_are_appended(fake_env):
    legacy_a = fake_env["tmp"] / "legacyA"
    legacy_a.mkdir()
    repo_jsons = os.path.join(fake_env["repo"], "inputJsonsFiles")
    touch(os.path.join(fake_env["repo"], "config", "jsonsDir.nerlconfig"),
          f"# comment line\n{legacy_a}   # trailing comment\n\n{repo_jsons}\nexamples/local\n")
    dirs = cfg.get_json_dirs()
    assert dirs[:2] == cfg.default_json_dirs()
    assert dirs[2] == str(legacy_a)
    assert dirs[3] == os.path.join(fake_env["repo"], "examples", "local")  # relative to the checkout
    assert dirs.count(repo_jsons) == 1  # already in the list
    assert cfg.get_json_dirs(include_legacy=False) == cfg.default_json_dirs()
    # legacy entries cannot be removed through the settings file
    assert str(legacy_a) not in cfg.remove_json_dir(str(legacy_a))
    assert str(legacy_a) in cfg.get_json_dirs()


def test_invalid_settings_fall_back_to_defaults(fake_env):
    os.makedirs(cfg.user_dir())
    with open(cfg.settings_path(), "w") as handle:
        handle.write("{not json")
    assert cfg.get_json_dirs() == cfg.default_json_dirs()
    with open(cfg.settings_path(), "w") as handle:
        json.dump({"json_dirs": "not a list"}, handle)
    assert cfg.get_json_dirs() == cfg.default_json_dirs()


def test_scan_kinds_skips_and_dedupes(fake_env):
    a = fake_env["tmp"] / "a"
    b = fake_env["tmp"] / "b"
    touch(str(a / "dc_one.json"))
    touch(str(a / "sub" / "conn_one.json"))
    touch(str(a / "exp_one.json"))
    touch(str(a / "worker_w.json"))
    touch(str(a / "notes.json"))
    touch(str(a / "dc_wrong.txt"))
    touch(str(a / ".hidden" / "dc_hidden.json"))
    touch(str(a / "results" / "exp_result.json"))
    touch(str(a / "target" / "dc_target.json"))
    touch(str(b / "dc_one.json"))            # same name in a lower-priority directory
    touch(str(b / "dc_alpha.json"))
    os.symlink(str(a), str(b / "link_to_a"))  # same files reached twice
    files = cfg.list_json_files([str(a), str(b)])
    assert [f.name for f in files["dc"]] == ["dc_one.json", "dc_alpha.json", "dc_one.json"]
    assert [f.source_dir for f in files["dc"]] == [str(a), str(b), str(b)]
    assert [f.relative_path for f in files["conn"]] == [os.path.join("sub", "conn_one.json")]
    assert [f.name for f in files["exp"]] == ["exp_one.json"]
    assert [f.name for f in files["worker"]] == ["worker_w.json"]
    assert cfg.find_json_file("dc_one.json", dirs=[str(a), str(b)]).source_dir == str(a)
    assert cfg.find_json_file("dc_one.json", dirs=[str(b), str(a)]).source_dir == str(b)
    assert cfg.find_json_file("dc_missing.json", dirs=[str(a)]) is None


def test_missing_directory_is_skipped(fake_env):
    files = cfg.list_json_files([str(fake_env["tmp"] / "missing")])
    assert all(entries == [] for entries in files.values())


def test_empty_list_means_defaults(fake_env):
    os.makedirs(cfg.user_dir())
    with open(cfg.settings_path(), "w") as handle:
        json.dump({"json_dirs": []}, handle)
    assert cfg.get_json_dirs() == cfg.default_json_dirs()
