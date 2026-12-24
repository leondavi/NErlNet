%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Model checkpoints: where a worker saves its model / reads saved
%%% weights, and the requests of the saveModels / loadModels actions.
%%%
%%% Directories (resolved on each device):
%%% - none or "" -> <runtime>/checkpoints/default
%%% - a relative path ("exp1", "exp1/round3") -> <runtime>/checkpoints/<path>
%%%   (letters, digits, '.', '_', '-' per component; no '..', no empty or
%%%   hidden components)
%%% - an absolute path -> only below the runtime root, the state directory or
%%%   one of the directories listed in NERLNET_CHECKPOINT_DIRS (':' separated,
%%%   set by the owner of the device); '..' components are refused.
%%% A remote request can therefore never make a device write or read a file
%%% outside the directories its owner allowed.
%%%
%%% Files: <dir>/<worker>.pt (libtorch: TorchScript or torch::save archive),
%%% <dir>/<worker>.onnx (ONNX Runtime: inference model with the trained
%%% weights). Loading is supported by the libtorch backend.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlCheckpoint).
-author("David Leon").

-export([root/0, resolve_dir/1, file_name/2, worker_file/3, parse_request/1, allowed_roots/0]).
-export([init_checkpoint_file/1]).

-define(ALLOWED_DIRS_ENV, "NERLNET_CHECKPOINT_DIRS").
-define(DEFAULT_SUBDIR, "default").
-define(MAX_PATH_BYTES, 1024).
-define(MAX_WORKERS, 10000).

%% @doc <runtime>/checkpoints
-spec root() -> string().
root() -> filename:join(nerl_paths:runtime_dir(), "checkpoints").

%% @doc Absolute directory of a checkpoint request on this device.
-spec resolve_dir(undefined | string() | binary()) -> {ok, string()} | {error, term()}.
resolve_dir(undefined) -> {ok, filename:join(root(), ?DEFAULT_SUBDIR)};
resolve_dir(Dir) when is_binary(Dir) -> resolve_dir(unicode:characters_to_list(Dir));
resolve_dir("") -> resolve_dir(undefined);
resolve_dir(Dir) when is_list(Dir) ->
  case io_lib:printable_unicode_list(Dir) andalso length(Dir) =< ?MAX_PATH_BYTES
       andalso not lists:member(0, Dir) of
    false -> {error, bad_checkpoint_dir};
    true ->
      Parts = filename:split(Dir),
      case filename:pathtype(Dir) of
        relative -> relative_dir(Parts);
        absolute -> absolute_dir(Parts);
        _ -> {error, bad_checkpoint_dir}
      end
  end;
resolve_dir(_) -> {error, bad_checkpoint_dir}.

relative_dir(Parts) ->
  case lists:all(fun safe_component/1, Parts) of
    true -> {ok, filename:join([root() | Parts])};
    false -> {error, bad_checkpoint_dir}
  end.

absolute_dir([_Root | Rest] = Parts) ->
  case lists:any(fun(P) -> P =:= ".." orelse P =:= "." end, Rest) of
    true -> {error, bad_checkpoint_dir};
    false ->
      Dir = filename:join(Parts),
      case lists:any(fun(Allowed) -> below(Allowed, Dir) end, allowed_roots()) of
        true -> {ok, Dir};
        false -> {error, checkpoint_dir_not_allowed}
      end
  end.

safe_component(P) ->
  P =/= "" andalso hd(P) =/= $. andalso
    lists:all(fun(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
                        (C >= $0 andalso C =< $9) orelse C =:= $_ orelse C =:= $- orelse C =:= $. end, P).

%% @doc Directories under which absolute checkpoint directories are accepted.
-spec allowed_roots() -> [string()].
allowed_roots() ->
  Extra = case os:getenv(?ALLOWED_DIRS_ENV) of
            false -> [];
            Value -> [D || D <- string:lexemes(Value, ":"), filename:pathtype(D) =:= absolute]
          end,
  State = try [nerl_paths:state_dir()] catch _:_ -> [] end,
  [filename:absname(D) || D <- [nerl_paths:runtime_dir() | State] ++ Extra].

below(Root, Dir) ->
  R = filename:split(Root),
  lists:prefix(R, filename:split(Dir)).

%% @doc File name of a worker's checkpoint for its backend module.
-spec file_name(atom() | string(), module()) -> string().
file_name(Worker, Module) when is_atom(Worker) -> file_name(atom_to_list(Worker), Module);
file_name(Worker, nerlOnnxNIF) -> Worker ++ ".onnx";
file_name(Worker, _Torch) -> Worker ++ ".pt".

-spec worker_file(string(), atom() | string(), module()) -> string().
worker_file(Dir, Worker, Module) -> filename:join(Dir, file_name(Worker, Module)).

%% @doc The file named by the init_checkpoint train param: a file path
%% (relative to <runtime>/checkpoints, or absolute below an allowed root).
-spec init_checkpoint_file(string() | binary()) -> {ok, string()} | {error, term()}.
init_checkpoint_file(Path) when is_binary(Path) -> init_checkpoint_file(unicode:characters_to_list(Path));
init_checkpoint_file(Path) when is_list(Path), Path =/= "" ->
  case resolve_dir(Path) of
    {ok, File} ->
      case filelib:is_regular(File) of
        true -> {ok, File};
        false -> {error, {no_such_checkpoint, File}}
      end;
    Error -> Error
  end;
init_checkpoint_file(_) -> {error, bad_checkpoint_dir}.

%% @doc A saveModels / loadModels body (JSON from the apiServer):
%% {"request": Id, "workers": ["w1", ...] (absent / "all" = every worker),
%%  "dir": "..." (absent = default)}. Worker names must be existing atoms
%% (workers of the experiment); the directory is checked on each device.
-spec parse_request(binary()) -> {ok, #{request := non_neg_integer(), workers := all | [atom()], dir := undefined | binary()}}
                                 | {error, term()}.
parse_request(Body) when is_binary(Body) ->
  try jsx:decode(Body, [return_maps]) of
    Map when is_map(Map) ->
      Req = maps:get(<<"request">>, Map, 0),
      Workers = maps:get(<<"workers">>, Map, <<"all">>),
      Dir = maps:get(<<"dir">>, Map, null),
      case {is_integer(Req) andalso Req >= 0 andalso Req < 1 bsl 32, workers(Workers), dir(Dir)} of
        {true, {ok, W}, {ok, D}} -> {ok, #{request => Req, workers => W, dir => D}};
        {false, _, _} -> {error, bad_request_id};
        {_, {error, R}, _} -> {error, R};
        {_, _, {error, R}} -> {error, R}
      end;
    _ -> {error, not_an_object}
  catch _:_ -> {error, bad_json}
  end;
parse_request(_) -> {error, bad_json}.

workers(<<"all">>) -> {ok, all};
workers(null) -> {ok, all};
workers(List) when is_list(List), length(List) =< ?MAX_WORKERS ->
  Atoms = [existing_atom(W) || W <- List],
  case lists:member(undefined, Atoms) of
    true -> {error, unknown_worker};
    false -> {ok, lists:usort(Atoms)}
  end;
workers(_) -> {error, bad_workers}.

existing_atom(W) when is_binary(W), byte_size(W) > 0, byte_size(W) =< 255 ->
  try binary_to_existing_atom(W) catch error:badarg -> undefined end;
existing_atom(_) -> undefined.

dir(null) -> {ok, undefined};
dir(D) when is_binary(D), byte_size(D) =< ?MAX_PATH_BYTES -> {ok, D};
dir(_) -> {error, bad_checkpoint_dir}.
