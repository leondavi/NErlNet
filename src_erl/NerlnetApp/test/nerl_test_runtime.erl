%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Test helper: a fresh private runtime root for the tests that write
%%% runtime files (uploads, start log, staged models), so the runtime root of
%%% the user running the tests is never touched.
%%%
%%%   {setup, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1, Tests}
%%%
%%% setup/0 creates <$TMPDIR>/nerlnet-eunit-<pid>-<n>/ (mode 0700), points
%%% NERLNET_RUNTIME_DIR at its run/ sub directory (created by nerl_paths) and
%%% returns a handle; cleanup/1 restores the variable and deletes the tree.
%%% @end
%%%-------------------------------------------------------------------
-module(nerl_test_runtime).
-author("David Leon").

-export([setup/0, cleanup/1, base/1, root/1, scratch_dir/1]).

-define(ENV, "NERLNET_RUNTIME_DIR").

-spec setup() -> map().
setup() ->
  Base = scratch_dir("nerlnet-eunit"),
  Root = filename:join(Base, "run"),
  Previous = os:getenv(?ENV),
  true = os:putenv(?ENV, Root),
  ok = nerl_paths:reset(),
  #{base => Base, root => Root, previous => Previous}.

-spec cleanup(map()) -> ok.
cleanup(#{base := Base, previous := Previous}) ->
  case Previous of
    false -> os:unsetenv(?ENV);
    Value -> os:putenv(?ENV, Value)
  end,
  ok = nerl_paths:reset(),
  _ = file:del_dir_r(Base),
  ok.

base(#{base := Base}) -> Base.
root(#{root := Root}) -> Root.

%% @doc A new directory (mode 0700) in the temp dir of this user.
-spec scratch_dir(string()) -> string().
scratch_dir(Prefix) ->
  Tmp = case os:getenv("TMPDIR") of
          "/" ++ _ = T -> T;
          _ -> "/tmp"
        end,
  Dir = filename:join(Tmp, Prefix ++ "-" ++ os:getpid() ++ "-" ++ integer_to_list(erlang:unique_integer([positive]))),
  ok = file:make_dir(Dir),
  ok = file:change_mode(Dir, 8#700),
  Dir.
