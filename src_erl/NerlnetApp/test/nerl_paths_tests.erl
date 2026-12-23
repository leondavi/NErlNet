%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Tests of nerl_paths: the Nerlnet home (env, ancestor checkout,
%%% install.conf), the private runtime root (creation, owner/mode rules,
%%% links), logical wire paths (legacy /tmp/nerlnet/ prefix, "..") and the
%%% purge of the model staging dirs (jsonHandler), which never follows links.
%%% Every test works in its own scratch directories; environment variables
%%% are restored afterwards.
%%% @end
%%%-------------------------------------------------------------------
-module(nerl_paths_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").

-define(HOME_VARS, ["NERLNET_HOME", "NERLNET_PATH", "NERLNET_BUILD_DIR", "NERL_BUILD_TYPE", "NERLNET_USER_DIR"]).

%%% ------------------------------------------------------------------
%%% Home
%%% ------------------------------------------------------------------

home_test_() ->
  {foreach, fun() -> save_env(?HOME_VARS) end, fun restore_env/1,
   [{"NERLNET_HOME first", fun home_env/0},
    {"NERLNET_PATH when NERLNET_HOME is blank", fun home_path_env/0},
    {"ancestor checkout of a beam", fun home_ancestor/0},
    {"install.conf", fun home_install_conf/0},
    {"install.conf errors", fun home_install_conf_errors/0},
    {"no env: ancestor, else install.conf", fun home_fallback_order/0},
    {"build dir and config files", fun home_build_dir/0}]}.

home_env() ->
  os:putenv("NERLNET_HOME", "/opt/nerlnet-home"),
  os:putenv("NERLNET_PATH", "/opt/nerlnet-path"),
  ?assertEqual({ok, "/opt/nerlnet-home"}, nerl_paths:home()).

home_path_env() ->
  os:putenv("NERLNET_HOME", "  "),
  os:putenv("NERLNET_PATH", "/opt/nerlnet-path"),
  ?assertEqual({ok, "/opt/nerlnet-path"}, nerl_paths:home()).

home_ancestor() ->
  Base = nerl_test_runtime:scratch_dir("nerlnet-eunit-home"),
  try
    Checkout = filename:join(Base, "checkout"),
    Ebin = filename:join([Checkout, "build", "rebar", "default", "lib", "nerlnetApp", "ebin"]),
    ok = filelib:ensure_path(Ebin),
    ok = file:write_file(filename:join(Checkout, "NerlnetRun.sh"), <<"#!/bin/sh\n">>),
    ?assertEqual({ok, Checkout}, nerl_paths:find_checkout(Ebin)),
    ?assertEqual({ok, Checkout}, nerl_paths:find_checkout(Checkout)),
    ?assertEqual(error, nerl_paths:find_checkout(Base)), % nothing above holds NerlnetRun.sh
    %% a directory named NerlnetRun.sh is not a checkout marker
    Fake = filename:join([Base, "fake", "NerlnetRun.sh"]),
    ok = filelib:ensure_path(Fake),
    ?assertEqual(error, nerl_paths:find_checkout(filename:join(Base, "fake")))
  after
    file:del_dir_r(Base)
  end.

home_install_conf() ->
  User = nerl_test_runtime:scratch_dir("nerlnet-eunit-user"),
  Checkout = nerl_test_runtime:scratch_dir("nerlnet-eunit-checkout"),
  try
    os:putenv("NERLNET_USER_DIR", User),
    Conf = filename:join(User, "install.conf"),
    ok = file:write_file(Conf, ["# Nerlnet install registry\n",
                                "NERLNET_INSTALL_SCHEMA=1\n",
                                "NERLNET_HOME=/nonexistent/old\n",
                                "  NERLNET_HOME = \"", Checkout, "\"  \n",
                                "NERLNET_PREFIX=$(false)\n"]), % parsed, never executed
    ?assertEqual({ok, Checkout}, nerl_paths:install_conf_home()),
    ok = file:write_file(Conf, ["NERLNET_HOME='", Checkout, "'\n"]),
    ?assertEqual({ok, Checkout}, nerl_paths:install_conf_home()),
    ok = file:write_file(Conf, ["NERLNET_HOME=", Checkout]), % no final newline
    ?assertEqual({ok, Checkout}, nerl_paths:install_conf_home())
  after
    file:del_dir_r(User),
    file:del_dir_r(Checkout)
  end.

home_install_conf_errors() ->
  User = nerl_test_runtime:scratch_dir("nerlnet-eunit-user"),
  try
    os:putenv("NERLNET_USER_DIR", User),
    {error, NoFile} = nerl_paths:install_conf_home(),
    ?assertNotEqual(nomatch, string:find(NoFile, "NERLNET_HOME")),
    ?assertNotEqual(nomatch, string:find(NoFile, "NerlnetInstall.sh")),
    Conf = filename:join(User, "install.conf"),
    ok = file:write_file(Conf, <<"NERLNET_PREFIX=/x\n# NERLNET_HOME=/commented\n">>),
    {error, NoKey} = nerl_paths:install_conf_home(),
    ?assertNotEqual(nomatch, string:find(NoKey, "has no NERLNET_HOME")),
    ok = file:write_file(Conf, <<"NERLNET_HOME=/nonexistent/moved/checkout\n">>),
    {error, Moved} = nerl_paths:install_conf_home(),
    ?assertNotEqual(nomatch, string:find(Moved, "/nonexistent/moved/checkout")),
    ?assertNotEqual(nomatch, string:find(Moved, "does not exist"))
  after
    file:del_dir_r(User)
  end.

%% with no variable set: the checkout holding the beam of nerl_paths (a build
%% inside the repo), else install.conf, else the error message
home_fallback_order() ->
  User = nerl_test_runtime:scratch_dir("nerlnet-eunit-user"),
  Checkout = nerl_test_runtime:scratch_dir("nerlnet-eunit-checkout"),
  try
    os:unsetenv("NERLNET_HOME"),
    os:unsetenv("NERLNET_PATH"),
    os:putenv("NERLNET_USER_DIR", User),
    Ancestor = nerl_paths:find_checkout(filename:dirname(code:which(nerl_paths))),
    case Ancestor of
      {ok, Repo} ->
        ?assertEqual({ok, Repo}, nerl_paths:home());
      error ->
        ?assertMatch({error, _}, nerl_paths:home()),
        ok = file:write_file(filename:join(User, "install.conf"), ["NERLNET_HOME=", Checkout, "\n"]),
        ?assertEqual({ok, Checkout}, nerl_paths:home())
    end
  after
    file:del_dir_r(User),
    file:del_dir_r(Checkout)
  end.

home_build_dir() ->
  os:putenv("NERLNET_HOME", "/opt/nerlnet"),
  os:unsetenv("NERLNET_BUILD_DIR"),
  os:unsetenv("NERL_BUILD_TYPE"),
  ?assertEqual({ok, "/opt/nerlnet/build/release"}, nerl_paths:build_dir()),
  ?assertEqual({ok, "/opt/nerlnet/config/subnets.nerlconfig"}, nerl_paths:config_file("subnets.nerlconfig")),
  os:putenv("NERL_BUILD_TYPE", "build/debug"),
  ?assertEqual({ok, "/opt/nerlnet/build/debug"}, nerl_paths:build_dir()),
  os:putenv("NERLNET_BUILD_DIR", "/scratch/build_full"),
  ?assertEqual({ok, "/scratch/build_full"}, nerl_paths:build_dir()).

%%% ------------------------------------------------------------------
%%% Runtime root
%%% ------------------------------------------------------------------

runtime_test_() ->
  {foreach, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1,
   [fun(E) -> {"root created private", fun() -> root_created(E) end} end,
    fun(E) -> {"root 0777 rejected", fun() -> root_world_writable(E) end} end,
    fun(E) -> {"root that is a link or a file rejected", fun() -> root_link(E) end} end,
    fun(E) -> {"parent rules", fun() -> root_parent(E) end} end,
    fun(E) -> {"intermediate g+w rejected", fun() -> intermediate_group_writable(E) end} end,
    fun(E) -> {"intermediate symlink rejected", fun() -> intermediate_symlink(E) end} end,
    fun(E) -> {"outside the root rejected", fun() -> outside_root(E) end} end,
    fun(E) -> {"logical paths", fun() -> logical_paths(E) end} end,
    fun(E) -> {"declared paths", fun() -> declared_paths(E) end} end,
    fun(E) -> {"private file writes", fun() -> private_file(E) end} end,
    fun(E) -> {"cache follows the variable", fun() -> cache(E) end} end,
    fun(E) -> {"default root from HOME", fun() -> default_root(E) end} end,
    fun(E) -> {"purge never follows links", fun() -> purge_links(E) end} end,
    fun(E) -> {"staging dir replaced by a link", fun() -> purge_swapped_staging_dir(E) end} end]}.

root_created(Env) ->
  Root = nerl_test_runtime:root(Env),
  ?assertNot(filelib:is_dir(Root)),
  ?assertEqual(Root, nerl_paths:runtime_dir()),
  ?assertEqual(8#700, mode(Root)),
  ?assertEqual(Root ++ "/jsons", nerl_paths:json_dir()),
  ?assertEqual(Root ++ "/torch/models/pt", nerl_paths:torch_dir()),
  ?assertEqual(Root ++ "/onnx/models", nerl_paths:onnx_dir()),
  ?assertEqual(Root ++ "/run", nerl_paths:run_dir()),
  ?assertEqual(Root ++ "/logs", nerl_paths:logs_dir()),
  ?assertEqual(Root ++ "/results", nerl_paths:results_dir()),
  ?assertEqual(Root ++ "/logs/start/nerlnet_start.log", nerl_paths:start_log()),
  ok = nerl_paths:ensure_private_dir(nerl_paths:torch_dir()),
  [?assertEqual(8#700, mode(D)) || D <- [Root ++ "/torch", Root ++ "/torch/models", Root ++ "/torch/models/pt"]],
  ok = nerl_paths:ensure_private_dir(list_to_binary(Root)),
  {ok, #file_info{uid = Uid}} = file:read_file_info(Root),
  ?assertEqual(Uid, nerl_paths:my_uid()).

root_world_writable(Env) ->
  Root = nerl_test_runtime:root(Env),
  ok = file:make_dir(Root),
  ok = file:change_mode(Root, 8#777),
  ?assertError({nerlnet_runtime_dir_unusable, Root, {group_or_other_writable, Root}}, nerl_paths:runtime_dir()),
  ok = file:change_mode(Root, 8#750),
  ?assertEqual(Root, nerl_paths:runtime_dir()),
  %% loosened after it was cached: every private dir check sees it
  ok = file:change_mode(Root, 8#770),
  ?assertEqual({error, {group_or_other_writable, Root}}, nerl_paths:ensure_private_dir(Root ++ "/jsons")),
  ?assertNot(filelib:is_dir(Root ++ "/jsons")).

root_link(Env) ->
  Root = nerl_test_runtime:root(Env),
  Elsewhere = nerl_test_runtime:scratch_dir("nerlnet-eunit-elsewhere"),
  try
    ok = file:make_symlink(Elsewhere, Root),
    ?assertError({nerlnet_runtime_dir_unusable, Root, {symlink, Root}}, nerl_paths:runtime_dir()),
    ok = file:delete(Root),
    ok = file:write_file(Root, <<>>),
    ?assertError({nerlnet_runtime_dir_unusable, Root, {not_a_directory, Root}}, nerl_paths:runtime_dir())
  after
    file:del_dir_r(Elsewhere)
  end.

%% the parent of the root: ours (or root's) and not writable by others,
%% unless it has the sticky bit (like /tmp)
root_parent(Env) ->
  Base = nerl_test_runtime:base(Env),
  Root = nerl_test_runtime:root(Env),
  ok = file:change_mode(Base, 8#777),
  ?assertError({nerlnet_runtime_dir_unusable, Root, {parent_group_or_other_writable, Base}}, nerl_paths:runtime_dir()),
  "" = os:cmd("chmod 1777 '" ++ Base ++ "'"), % file:change_mode/2 drops the sticky bit
  ?assertEqual(8#1777, mode(Base)),
  ?assertEqual(Root, nerl_paths:runtime_dir()),
  ok = file:change_mode(Base, 8#700).

intermediate_group_writable(Env) ->
  Root = nerl_test_runtime:root(Env),
  ok = nerl_paths:ensure_private_dir(Root ++ "/torch"),
  ok = file:change_mode(Root ++ "/torch", 8#770),
  ?assertEqual({error, {group_or_other_writable, Root ++ "/torch"}}, nerl_paths:ensure_private_dir(nerl_paths:torch_dir())),
  ?assertNot(filelib:is_dir(Root ++ "/torch/models")),
  ok = file:change_mode(Root ++ "/torch", 8#702), % other write only
  ?assertEqual({error, {group_or_other_writable, Root ++ "/torch"}}, nerl_paths:ensure_private_dir(nerl_paths:torch_dir())),
  ok = file:change_mode(Root ++ "/torch", 8#755), % readable by others is fine
  ?assertEqual(ok, nerl_paths:ensure_private_dir(nerl_paths:torch_dir())).

intermediate_symlink(Env) ->
  Root = nerl_test_runtime:root(Env),
  Elsewhere = nerl_test_runtime:scratch_dir("nerlnet-eunit-elsewhere"),
  try
    Root = nerl_paths:runtime_dir(),
    ok = file:make_symlink(Elsewhere, Root ++ "/onnx"),
    ?assertEqual({error, {symlink, Root ++ "/onnx"}}, nerl_paths:ensure_private_dir(nerl_paths:onnx_dir())),
    ?assertEqual({ok, []}, file:list_dir(Elsewhere)), % nothing created through the link
    ?assertMatch({error, {symlink, _}}, nerl_paths:write_private_file(Root ++ "/onnx/models/x.onnx", <<"x">>)),
    ?assertEqual({ok, []}, file:list_dir(Elsewhere)),
    %% the upload path check refuses it as well
    ?assertMatch({error, {upload_path_rejected, _, {symlink, _}}}, nerl_tools:safe_upload_path("onnx/models/sha/m.onnx")),
    %% a file where a directory is expected
    ok = file:write_file(Root ++ "/logs", <<>>),
    ?assertEqual({error, {not_a_directory, Root ++ "/logs"}}, nerl_paths:ensure_private_dir(Root ++ "/logs/start"))
  after
    file:del_dir_r(Elsewhere)
  end.

outside_root(Env) ->
  Root = nerl_test_runtime:root(Env),
  Base = nerl_test_runtime:base(Env),
  ?assertMatch({error, {not_under_runtime_dir, _, Root}}, nerl_paths:ensure_private_dir(Base ++ "/other")),
  ?assertMatch({error, {not_under_runtime_dir, _, Root}}, nerl_paths:ensure_private_dir(Root ++ "/../escape")),
  ?assertMatch({error, {not_under_runtime_dir, _, Root}}, nerl_paths:ensure_private_dir(Root ++ "-sibling")),
  ?assertMatch({error, _}, nerl_paths:write_private_file(Base ++ "/x.json", <<"x">>)),
  ?assertNot(filelib:is_file(Base ++ "/x.json")),
  ?assertNot(filelib:is_dir(Base ++ "/escape")).

logical_paths(Env) ->
  Root = nerl_test_runtime:root(Env),
  ?assertEqual("/tmp/nerlnet/", nerl_paths:legacy_prefix()),
  %% legacy prefix: a namespace token mapped to our root
  ?assertEqual({ok, Root ++ "/jsons/dc.json"}, nerl_paths:logical_to_path("/tmp/nerlnet/jsons/dc.json")),
  ?assertEqual({ok, Root ++ "/jsons/conn.json"}, nerl_paths:logical_to_path(<<"/tmp/nerlnet/jsons/conn.json">>)),
  ?assertEqual({ok, "jsons/dc.json"}, nerl_paths:logical_name("/tmp/nerlnet/jsons/dc.json")),
  %% relative logical paths
  ?assertEqual({ok, Root ++ "/onnx/models/abc/m.onnx"}, nerl_paths:logical_to_path("onnx/models/abc/m.onnx")),
  ?assertEqual({ok, Root ++ "/torch/models/pt/s/m.pt"}, nerl_paths:logical_to_path("torch//models/./pt/s/m.pt")),
  ?assertEqual({ok, "jsons/dc.json"}, nerl_paths:logical_name(<<"jsons/dc.json">>)),
  %% refused
  ?assertMatch({error, {parent_reference, _}}, nerl_paths:logical_to_path("jsons/../../etc/passwd")),
  ?assertMatch({error, {parent_reference, _}}, nerl_paths:logical_to_path("/tmp/nerlnet/../x")),
  ?assertMatch({error, {parent_reference, _}}, nerl_paths:logical_to_path("..")),
  ?assertEqual({error, {absolute_path_outside_runtime, "/etc/passwd"}}, nerl_paths:logical_to_path("/etc/passwd")),
  ?assertEqual({error, {absolute_path_outside_runtime, "/tmp/nerlnetx/a"}}, nerl_paths:logical_name("/tmp/nerlnetx/a")),
  ?assertEqual({error, {absolute_path_outside_runtime, Root ++ "/jsons/dc.json"}},
               nerl_paths:logical_name(Root ++ "/jsons/dc.json")), % local paths are not wire paths
  ?assertEqual({error, empty_path}, nerl_paths:logical_to_path("")),
  ?assertEqual({error, empty_path}, nerl_paths:logical_to_path("/tmp/nerlnet/")),
  ?assertEqual({error, empty_path}, nerl_paths:logical_to_path("./")).

declared_paths(Env) ->
  Root = nerl_test_runtime:root(Env),
  ?assertEqual(Root ++ "/torch/models/pt/s/m.pt", nerl_paths:resolve_declared("/tmp/nerlnet/torch/models/pt/s/m.pt")),
  ?assertEqual(Root ++ "/torch/models/pt/s/m.pt", nerl_paths:resolve_declared(<<" torch/models/pt/s/m.pt ">>)),
  ?assertEqual("/data/models/m.pt", nerl_paths:resolve_declared("/data/models/m.pt")), % a file of this device
  ?assertEqual(undefined, nerl_paths:resolve_declared("")),
  ?assertEqual(undefined, nerl_paths:resolve_declared("../m.pt")),
  ?assertEqual(undefined, nerl_paths:resolve_declared("/tmp/nerlnet/../m.pt")).

private_file(Env) ->
  Root = nerl_test_runtime:root(Env),
  File = Root ++ "/run/source1_tmpData.csv",
  ok = nerl_paths:write_private_file(File, [<<"1,2">>, "\n"]),
  ?assertEqual({ok, <<"1,2\n">>}, file:read_file(File)),
  ok = nerl_paths:write_private_file(File, <<"3,4\n">>),
  ?assertEqual({ok, <<"3,4\n">>}, file:read_file(File)),
  ?assertEqual({ok, ["source1_tmpData.csv"]}, file:list_dir(Root ++ "/run")), % no temp file left
  ?assertEqual(8#700, mode(Root ++ "/run")),
  %% a link planted at the destination is replaced, its target is not written
  Victim = nerl_test_runtime:base(Env) ++ "/victim",
  ok = file:write_file(Victim, <<"keep">>),
  ok = file:make_symlink(Victim, Root ++ "/run/link.csv"),
  ok = nerl_paths:write_private_file(Root ++ "/run/link.csv", <<"new">>),
  ?assertEqual({ok, <<"keep">>}, file:read_file(Victim)),
  ?assertMatch({ok, #file_info{type = regular}}, file:read_link_info(Root ++ "/run/link.csv")).

cache(Env) ->
  Root = nerl_test_runtime:root(Env),
  ?assertEqual(Root, nerl_paths:runtime_dir()),
  Other = nerl_test_runtime:base(Env) ++ "/other",
  os:putenv("NERLNET_RUNTIME_DIR", Other ++ "/"), % trailing slash: same path
  ?assertEqual(Other, nerl_paths:runtime_dir()),
  os:putenv("NERLNET_RUNTIME_DIR", Root),
  ?assertEqual(Root, nerl_paths:runtime_dir()),
  ok = nerl_paths:reset(),
  ?assertEqual(Root, nerl_paths:runtime_dir()),
  %% a root removed after it was cached is created again on use
  ok = file:del_dir_r(Root),
  ok = nerl_paths:ensure_private_dir(nerl_paths:json_dir()),
  ?assertEqual(8#700, mode(Root)).

default_root(Env) ->
  Base = nerl_test_runtime:base(Env),
  Saved = save_env(["NERLNET_RUNTIME_DIR", "HOME", "XDG_CACHE_HOME", "TMPDIR"]),
  try
    os:unsetenv("NERLNET_RUNTIME_DIR"),
    os:unsetenv("XDG_CACHE_HOME"),
    Home = Base ++ "/home",
    ok = file:make_dir(Home),
    os:putenv("HOME", Home),
    Expected = case os:type() of
                 {unix, darwin} -> Home ++ "/Library/Caches/nerlnet/run";
                 _ -> Home ++ "/.cache/nerlnet/run"
               end,
    ?assertEqual(Expected, nerl_paths:runtime_dir()),
    ?assertEqual(8#700, mode(Expected)),
    ?assertEqual(8#700, mode(filename:dirname(Expected))), % created parents are private too
    case os:type() of
      {unix, darwin} -> ok;
      _ ->
        os:putenv("XDG_CACHE_HOME", Base ++ "/xdg"),
        ok = nerl_paths:reset(), % the cache follows NERLNET_RUNTIME_DIR only
        ?assertEqual(Base ++ "/xdg/nerlnet/run", nerl_paths:runtime_dir())
    end,
    %% HOME unusable: ${TMPDIR}/nerlnet-<uid>
    os:unsetenv("XDG_CACHE_HOME"),
    os:putenv("HOME", Base ++ "/missing"),
    os:putenv("TMPDIR", Base),
    ok = nerl_paths:reset(),
    ?assertEqual(Base ++ "/nerlnet-" ++ integer_to_list(nerl_paths:my_uid()), nerl_paths:runtime_dir())
  after
    restore_env(Saved)
  end.

%% jsonHandler purge of the staging dirs: links are deleted, never followed
purge_links(Env) ->
  Root = nerl_test_runtime:root(Env),
  Outside = nerl_test_runtime:scratch_dir("nerlnet-eunit-outside"),
  try
    ok = file:write_file(Outside ++ "/precious.pt", <<"keep">>),
    Torch = nerl_paths:torch_dir(),
    ok = nerl_paths:ensure_private_dir(Torch ++ "/sha1"),
    ok = file:write_file(Torch ++ "/sha1/model.pt", <<"old">>),
    ok = file:make_symlink(Outside, Torch ++ "/sha2"),                      % a staged dir that is a link
    ok = file:make_symlink(Outside ++ "/precious.pt", Torch ++ "/link.pt"), % a staged file that is a link
    ok = nerl_paths:ensure_private_dir(nerl_paths:onnx_dir() ++ "/sha3/sub"),
    ok = file:write_file(nerl_paths:onnx_dir() ++ "/sha3/sub/m.onnx", <<"old">>),
    ok = jsonHandler:cleanup_model_staging(),
    ?assertEqual({ok, []}, file:list_dir(Torch)),
    ?assertEqual({ok, []}, file:list_dir(nerl_paths:onnx_dir())),
    ?assertEqual({ok, <<"keep">>}, file:read_file(Outside ++ "/precious.pt")),
    %% purge_directory_contents/1 on a link: nothing done
    ok = file:make_symlink(Outside, Root ++ "/swapped"),
    ok = jsonHandler:purge_directory_contents(Root ++ "/swapped"),
    ?assertEqual({ok, <<"keep">>}, file:read_file(Outside ++ "/precious.pt"))
  after
    file:del_dir_r(Outside)
  end.

%% a staging dir swapped for a link to another directory is not purged
purge_swapped_staging_dir(Env) ->
  Root = nerl_test_runtime:root(Env),
  Outside = nerl_test_runtime:scratch_dir("nerlnet-eunit-outside"),
  try
    ok = file:write_file(Outside ++ "/precious.onnx", <<"keep">>),
    ok = nerl_paths:ensure_private_dir(Root ++ "/onnx"),
    ok = file:make_symlink(Outside, nerl_paths:onnx_dir()),
    ok = jsonHandler:cleanup_model_staging(),
    ?assertEqual({ok, <<"keep">>}, file:read_file(Outside ++ "/precious.onnx")),
    ?assertMatch({ok, #file_info{type = symlink}}, file:read_link_info(nerl_paths:onnx_dir())),
    %% the torch staging dir is still purged and created
    ?assert(filelib:is_dir(nerl_paths:torch_dir()))
  after
    file:del_dir_r(Outside)
  end.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
mode(Path) ->
  {ok, #file_info{mode = Mode}} = file:read_link_info(Path),
  Mode band 8#7777.

save_env(Names) ->
  [{Name, os:getenv(Name)} || Name <- Names].

restore_env(Saved) ->
  lists:foreach(fun({Name, false}) -> os:unsetenv(Name);
                   ({Name, Value}) -> os:putenv(Name, Value)
                end, Saved),
  nerl_paths:reset().
