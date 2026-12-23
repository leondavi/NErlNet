################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Tests of JsonDirParser and the ApiServer JSON directory helpers over several
JSON directories (showJsons numbering, setJsons / getUserJsons on the merged lists).

    cd src_py && python3 -m pytest apiServer/tests/test_json_dirs.py -q
"""

import os

import pytest

import nerl_user_config as cfg
from jsonDirParser import JsonDirParser


def touch(path, content="{}"):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as handle:
        handle.write(content)
    return path


@pytest.fixture
def two_dirs(tmp_path, monkeypatch):
    repo = tmp_path / "repo"
    repo_jsons = repo / "inputJsonsFiles"
    (repo / "src_py").mkdir(parents=True)
    (repo / "config").mkdir()
    touch(str(repo_jsons / "DistributedConfig" / "dc_b.json"))
    touch(str(repo_jsons / "DistributedConfig" / "dc_a.json"))
    touch(str(repo_jsons / "conn_a.json"))
    touch(str(repo_jsons / "exp_a.json"))
    user = tmp_path / "user"
    touch(str(user / "json" / "dc_mine.json"))
    touch(str(user / "json" / "conn_mine.json"))
    touch(str(user / "json" / "exp_mine.json"), '{"experimentName": "mine"}')
    monkeypatch.setenv(cfg.NERLNET_USER_DIR_ENV, str(user))
    monkeypatch.setattr(cfg, "nerlnet_repo_dir", lambda: str(repo))
    return {"repo_jsons": str(repo_jsons), "user_jsons": str(user / "json"), "tmp": tmp_path}


def test_merged_lists_keep_directory_order(two_dirs):
    parser = JsonDirParser()
    assert parser.get_json_dirs() == [two_dirs["repo_jsons"], two_dirs["user_jsons"]]
    assert parser.get_json_dir_path() == two_dirs["repo_jsons"]
    assert [f.filename for f in parser.dc_list] == ["dc_a.json", "dc_b.json", "dc_mine.json"]
    assert [f.get_source_dir() for f in parser.dc_list] == [two_dirs["repo_jsons"]] * 2 + [two_dirs["user_jsons"]]
    assert parser.dc_list[0].get_relative_path() == os.path.join("DistributedConfig", "dc_a.json")

    parser.set_dc_connmap_experiment(2, 1, 1)
    dc, conn, exp = parser.get_user_selection_files()
    assert dc == os.path.join(two_dirs["user_jsons"], "dc_mine.json")
    assert conn.endswith("conn_mine.json") and exp.endswith("exp_mine.json")
    assert parser.get_user_selection_jsons()[2] == {"experimentName": "mine"}


def test_bad_selection_returns_nones(two_dirs):
    parser = JsonDirParser()
    parser.set_dc_connmap_experiment(9, 0, 0)
    assert parser.get_user_selection_files() == (None, None, None)


def test_print_lists_shows_directories(two_dirs, capsys):
    JsonDirParser().print_lists()
    out = capsys.readouterr().out
    assert "Distributed Configuration Files" in out and "Experiments Flow Files" in out
    assert f"[{two_dirs['repo_jsons']}]" in out
    assert "0.\tdc_a.json  (DistributedConfig/)" in out
    assert "2.\tdc_mine.json" in out


def test_explicit_dirs_directory_and_nerlconfig(two_dirs):
    only_user = JsonDirParser(json_dirs=[two_dirs["user_jsons"]])
    assert [f.filename for f in only_user.dc_list] == ["dc_mine.json"]
    single = JsonDirParser(two_dirs["user_jsons"])
    assert [f.filename for f in single.experiments_list] == ["exp_mine.json"]
    nerlconfig = touch(str(two_dirs["tmp"] / "x" / "jsonsDir.nerlconfig"), f"# test\n{two_dirs['user_jsons']}\n")
    legacy = JsonDirParser(nerlconfig)
    assert legacy.get_json_dirs() == [two_dirs["user_jsons"]]
    with pytest.raises(FileNotFoundError):
        JsonDirParser(str(two_dirs["tmp"] / "missing.nerlconfig"))


def test_refresh_and_find_file(two_dirs):
    parser = JsonDirParser()
    touch(os.path.join(two_dirs["user_jsons"], "dc_new.json"))
    assert parser.find_file("dc_new.json") is None
    parser.refresh()
    assert parser.find_file("dc_new.json") == os.path.join(two_dirs["user_jsons"], "dc_new.json")


def test_apiserver_json_dir_helpers(two_dirs):
    import apiServer as api_module

    class Holder:  # the helper methods only need json_dir_parser
        get_json_dirs = api_module.ApiServer.get_json_dirs
        add_json_dir = api_module.ApiServer.add_json_dir
        remove_json_dir = api_module.ApiServer.remove_json_dir
        refresh_jsons = api_module.ApiServer.refresh_jsons

    holder = Holder()
    holder.json_dir_parser = JsonDirParser()
    extra = two_dirs["tmp"] / "extra"
    touch(str(extra / "exp_extra.json"))
    holder.add_json_dir(str(extra), position=0)
    assert holder.get_json_dirs()[0] == str(extra)
    assert holder.json_dir_parser.experiments_list[0].filename == "exp_extra.json"
    holder.remove_json_dir(str(extra))
    assert str(extra) not in holder.get_json_dirs()
    assert "exp_extra.json" not in [f.filename for f in holder.json_dir_parser.experiments_list]
