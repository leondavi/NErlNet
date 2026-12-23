%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Paths of a Nerlnet device: the checkout (home/0, build_dir/0,
%%% config_file/1, see nerl_paths.hrl) and the private runtime root.
%%%
%%% Runtime root (deployment JSONs, staged models, logs, results):
%%%   $NERLNET_RUNTIME_DIR if set, else
%%%   macOS  ~/Library/Caches/nerlnet/run
%%%   Linux  ${XDG_CACHE_HOME:-~/.cache}/nerlnet/run
%%%   and when HOME is unusable ${TMPDIR:-/tmp}/nerlnet-<uid>.
%%% The root is created with mode 0700 and must be a directory (not a link)
%%% owned by this user that neither group nor others can write; its parent
%%% must belong to this user or to root and be writable only by its owner
%%% (or have the sticky bit, like /tmp). ensure_private_dir/1 applies the
%%% same rule to every directory below the root. Layout:
%%%   jsons/                  dc.json, conn.json
%%%   torch/models/pt/<sha>/  staged TorchScript models
%%%   onnx/models/<sha>/      staged ONNX models / training artifacts
%%%   run/  logs/  results/
%%%
%%% Paths on the wire are logical: relative to the runtime root
%%% ("jsons/dc.json", "onnx/models/<sha>/model.onnx"). The prefix
%%% "/tmp/nerlnet/" sent by earlier senders is accepted as a namespace token
%%% and mapped to the root of this device (logical_name/1); it is never used
%%% as a real path.
%%%
%%% The resolved root is cached in persistent_term together with the value
%%% of NERLNET_RUNTIME_DIR it was resolved from (a changed variable resolves
%%% again; reset/0 drops the cache).
%%% @end
%%%-------------------------------------------------------------------
-module(nerl_paths).
-author("David Leon").

-include_lib("kernel/include/file.hrl").

-export([home/0, build_dir/0, config_file/1, state_dir/0, user_dir/0]).
-export([runtime_dir/0, json_dir/0, torch_dir/0, onnx_dir/0, run_dir/0, logs_dir/0, results_dir/0, start_log/0]).
-export([my_uid/0, ensure_private_dir/1, write_private_file/2]).
-export([logical_name/1, logical_to_path/1, resolve_declared/1, legacy_prefix/0]).
-export([reset/0, find_checkout/1, install_conf_home/0]). % tests

-define(RUNTIME_KEY, {?MODULE, runtime_dir}).
-define(UID_KEY, {?MODULE, uid}).
-define(RUNTIME_DIR_ENV, "NERLNET_RUNTIME_DIR").
%% Earlier releases named every runtime file with this prefix; it is accepted
%% on the wire and mapped to the runtime root (see logical_name/1).
-define(LEGACY_PREFIX, "/tmp/nerlnet/").
-define(PRIVATE_DIR_MODE, 8#700).
-define(GROUP_OTHER_WRITE, 8#022).
-define(STICKY_BIT, 8#1000).

%% home/0, build_dir/0, config_file/1, state_dir/0, user_dir/0
-include("nerl_paths.hrl").

%%% ------------------------------------------------------------------
%%% Runtime root
%%% ------------------------------------------------------------------

%% @doc The runtime root, created and checked on first use. Raises
%% error({nerlnet_runtime_dir_unusable, Root, Reason}) when it is unsafe.
-spec runtime_dir() -> string().
runtime_dir() ->
  Env = os:getenv(?RUNTIME_DIR_ENV),
  case persistent_term:get(?RUNTIME_KEY, undefined) of
    {Env, Root} -> Root;
    _ ->
      Root = resolve_runtime_root(Env),
      case ensure_root(Root) of
        ok ->
          persistent_term:put(?RUNTIME_KEY, {Env, Root}),
          Root;
        {error, Reason} ->
          erlang:error({nerlnet_runtime_dir_unusable, Root, Reason})
      end
  end.

json_dir() -> filename:join(runtime_dir(), "jsons").
torch_dir() -> filename:join([runtime_dir(), "torch", "models", "pt"]).
onnx_dir() -> filename:join([runtime_dir(), "onnx", "models"]).
run_dir() -> filename:join(runtime_dir(), "run").
logs_dir() -> filename:join(runtime_dir(), "logs").
results_dir() -> filename:join(runtime_dir(), "results").
start_log() -> filename:join([logs_dir(), "start", "nerlnet_start.log"]).

%% @doc Drops the cached runtime root and uid (tests).
-spec reset() -> ok.
reset() ->
  _ = persistent_term:erase(?RUNTIME_KEY),
  _ = persistent_term:erase(?UID_KEY),
  ok.

resolve_runtime_root(Env) ->
  case Env of
    Dir when is_list(Dir), Dir =/= "" -> clean(filename:absname(Dir));
    _ ->
      case usable_home() of
        {ok, Home} ->
          case os:type() of
            {unix, darwin} -> filename:join([Home, "Library", "Caches", "nerlnet", "run"]);
            _ ->
              Cache = case os:getenv("XDG_CACHE_HOME") of
                        "/" ++ _ = Xdg -> Xdg;
                        _ -> filename:join(Home, ".cache")
                      end,
              filename:join([Cache, "nerlnet", "run"])
          end;
        error ->
          Tmp = case os:getenv("TMPDIR") of
                  "/" ++ _ = T -> T;
                  _ -> "/tmp"
                end,
          filename:join(Tmp, "nerlnet-" ++ integer_to_list(my_uid()))
      end
  end.

usable_home() ->
  case os:getenv("HOME") of
    "/" ++ _ = Home ->
      case file:read_file_info(Home) of
        {ok, #file_info{type = directory, access = read_write}} -> {ok, Home};
        _ -> error
      end;
    _ -> error
  end.

%% creates the root (and missing parents, mode 0700) and checks it
ensure_root(Root) ->
  case file:read_link_info(Root) of
    {ok, Info} -> check_root(Root, Info);
    {error, enoent} ->
      case make_parents(filename:dirname(Root)) of
        ok ->
          case make_private_dir(Root) of
            ok ->
              case file:read_link_info(Root) of
                {ok, Info} -> check_root(Root, Info);
                {error, Reason} -> {error, {Reason, Root}}
              end;
            Error -> Error
          end;
        Error -> Error
      end;
    {error, Reason} -> {error, {Reason, Root}}
  end.

check_root(Root, Info) ->
  case check_private(Root, Info) of
    ok -> check_parent(filename:dirname(Root));
    Error -> Error
  end.

%% the parent may be followed through links (e.g. /tmp -> /private/tmp)
check_parent(Parent) ->
  case file:read_file_info(Parent) of
    {ok, #file_info{type = directory, uid = Uid, mode = Mode}} ->
      Owner = Uid =:= my_uid() orelse Uid =:= 0,
      Sticky = Mode band ?STICKY_BIT =/= 0,
      if
        not Owner -> {error, {parent_not_owned, Parent}};
        Mode band ?GROUP_OTHER_WRITE =/= 0, not Sticky -> {error, {parent_group_or_other_writable, Parent}};
        true -> ok
      end;
    {ok, _} -> {error, {not_a_directory, Parent}};
    {error, Reason} -> {error, {Reason, Parent}}
  end.

check_private(Path, #file_info{type = directory, uid = Uid, mode = Mode}) ->
  Me = my_uid(),
  if
    Uid =/= Me -> {error, {not_owned, Path}};
    Mode band ?GROUP_OTHER_WRITE =/= 0 -> {error, {group_or_other_writable, Path}};
    true -> ok
  end;
check_private(Path, #file_info{type = symlink}) -> {error, {symlink, Path}};
check_private(Path, #file_info{}) -> {error, {not_a_directory, Path}}.

make_parents(Dir) ->
  case file:read_file_info(Dir) of
    {ok, #file_info{type = directory}} -> ok;
    {ok, _} -> {error, {not_a_directory, Dir}};
    {error, enoent} ->
      case filename:dirname(Dir) of
        Dir -> {error, {enoent, Dir}};
        Parent ->
          case make_parents(Parent) of
            ok -> make_private_dir(Dir);
            Error -> Error
          end
      end;
    {error, Reason} -> {error, {Reason, Dir}}
  end.

make_private_dir(Dir) ->
  case file:make_dir(Dir) of
    ok ->
      case file:change_mode(Dir, ?PRIVATE_DIR_MODE) of
        ok -> ok;
        {error, Reason} -> {error, {Reason, Dir}}
      end;
    {error, eexist} -> ok; % checked by the caller
    {error, Reason} -> {error, {Reason, Dir}}
  end.

%% @doc Creates Dir (inside the runtime root) and the directories between,
%% mode 0700, and checks the root and every directory below it: a directory
%% owned by this user, not a link, not writable by group or others.
-spec ensure_private_dir(string() | binary()) -> ok | {error, term()}.
ensure_private_dir(Dir) when is_binary(Dir) -> ensure_private_dir(binary_to_list(Dir));
ensure_private_dir(Dir0) ->
  Root = runtime_dir(),
  Dir = clean(filename:absname(Dir0)),
  case below(Root, Dir) of
    {ok, Components} ->
      case ensure_root(Root) of
        ok -> ensure_components(Root, Components);
        Error -> Error
      end;
    error -> {error, {not_under_runtime_dir, Dir, Root}}
  end.

ensure_components(_Current, []) -> ok;
ensure_components(Current, [Name | Rest]) ->
  Path = filename:join(Current, Name),
  Info = case file:read_link_info(Path) of
           {error, enoent} ->
             case make_private_dir(Path) of
               ok -> file:read_link_info(Path);
               Error -> Error
             end;
           Other -> Other
         end,
  case Info of
    {ok, FileInfo} ->
      case check_private(Path, FileInfo) of
        ok -> ensure_components(Path, Rest);
        Error2 -> Error2
      end;
    {error, {_, _} = Reason} -> {error, Reason};
    {error, Reason} -> {error, {Reason, Path}}
  end.

%% components of Path below Root ([] for Root itself), error when outside
below(Root, Root) -> {ok, []};
below(Root, Path) ->
  case lists:prefix(Root ++ "/", Path) of
    true ->
      Components = filename:split(lists:nthtail(length(Root) + 1, Path)),
      case lists:any(fun(C) -> C =:= ".." orelse C =:= "." end, Components) of
        true -> error;
        false -> {ok, Components}
      end;
    false -> error
  end.

%% @doc Writes Data to Path (inside the runtime root): the directory is made
%% private (ensure_private_dir/1), the data goes to a temp file created
%% exclusively next to Path and renamed over it.
-spec write_private_file(string(), iodata()) -> ok | {error, term()}.
write_private_file(Path, Data) ->
  case ensure_private_dir(filename:dirname(Path)) of
    ok ->
      Tmp = Path ++ ".tmp-" ++ integer_to_list(erlang:unique_integer([positive])),
      case file:open(Tmp, [write, exclusive, binary, raw]) of
        {ok, File} ->
          Written = file:write(File, Data),
          Closed = file:close(File),
          case {Written, Closed} of
            {ok, ok} ->
              case file:rename(Tmp, Path) of
                ok -> ok;
                {error, Reason} -> _ = file:delete(Tmp), {error, {Reason, Path}}
              end;
            {ok, Error} -> _ = file:delete(Tmp), Error;
            {Error, _} -> _ = file:delete(Tmp), Error
          end;
        {error, Reason} -> {error, {Reason, Tmp}}
      end;
    Error -> Error
  end.

%%% ------------------------------------------------------------------
%%% Logical paths
%%% ------------------------------------------------------------------

-spec legacy_prefix() -> string().
legacy_prefix() -> ?LEGACY_PREFIX.

%% @doc A wire path relative to the runtime root: a relative path is taken as
%% is, the legacy prefix "/tmp/nerlnet/" is stripped; any other absolute path
%% and the empty path are refused. No file system access, no ".." check (see
%% logical_to_path/1).
-spec logical_name(string() | binary()) -> {ok, string()} | {error, term()}.
logical_name(Path) when is_binary(Path) -> logical_name(binary_to_list(Path));
logical_name(?LEGACY_PREFIX ++ Rest) -> logical_name_rest(Rest);
logical_name("/" ++ _ = Path) -> {error, {absolute_path_outside_runtime, Path}};
logical_name(Path) -> logical_name_rest(Path).

logical_name_rest("") -> {error, empty_path};
logical_name_rest(Path) -> {ok, Path}.

%% @doc Local path of a logical path (or a legacy "/tmp/nerlnet/..." path):
%% <runtime root>/<logical>. ".." components, other absolute paths and the
%% empty path are refused.
-spec logical_to_path(string() | binary()) -> {ok, string()} | {error, term()}.
logical_to_path(Path) ->
  case logical_name(Path) of
    {ok, Logical} ->
      Components = [C || C <- string:split(Logical, "/", all), C =/= "", C =/= "."],
      case {Components, lists:member("..", Components)} of
        {[], _} -> {error, empty_path};
        {_, true} -> {error, {parent_reference, to_list(Path)}};
        {_, false} -> {ok, filename:join([runtime_dir() | Components])}
      end;
    Error -> Error
  end.

%% @doc A path declared in a DC (model files): logical and legacy paths are
%% mapped into the runtime root, other absolute paths are files of this
%% device and kept. undefined when the path is refused or empty.
-spec resolve_declared(string() | binary()) -> string() | undefined.
resolve_declared(Path0) ->
  Path = string:trim(to_list(Path0)),
  case Path of
    "" -> undefined;
    ?LEGACY_PREFIX ++ _ -> ok_or_undefined(logical_to_path(Path));
    "/" ++ _ -> clean(Path);
    _ -> ok_or_undefined(logical_to_path(Path))
  end.

ok_or_undefined({ok, Path}) -> Path;
ok_or_undefined({error, _}) -> undefined.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

%% @doc Nearest directory from Dir upwards holding NerlnetRun.sh (home/0 step 3).
-spec find_checkout(string()) -> {ok, string()} | error.
find_checkout(Dir) -> nerl_paths_find_marker(filename:absname(Dir)).

%% @doc NERLNET_HOME of the install registry (home/0 step 4).
-spec install_conf_home() -> {ok, string()} | {error, string()}.
install_conf_home() -> nerl_paths_install_conf_home().

%% @doc uid of this OS process: `id -u` once (OTP has no getuid), else the
%% owner of $HOME.
-spec my_uid() -> non_neg_integer().
my_uid() ->
  case persistent_term:get(?UID_KEY, undefined) of
    undefined ->
      Uid = detect_uid(),
      persistent_term:put(?UID_KEY, Uid),
      Uid;
    Uid -> Uid
  end.

detect_uid() ->
  Out = string:trim(os:cmd("id -u 2>/dev/null")),
  try list_to_integer(Out)
  catch error:badarg ->
    case file:read_file_info(nerl_paths_user_home()) of
      {ok, #file_info{uid = Uid}} -> Uid;
      _ -> erlang:error({nerlnet_uid_unknown, Out})
    end
  end.

%% absolute path without trailing slash, "." components or duplicate "/"
clean(Path) ->
  filename:join(filename:split(Path)).

to_list(B) when is_binary(B) -> binary_to_list(B);
to_list(L) when is_list(L) -> L.
