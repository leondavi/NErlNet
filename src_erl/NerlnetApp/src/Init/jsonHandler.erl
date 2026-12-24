%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 01. Jan 2021 4:58 AM
%%%-------------------------------------------------------------------
-module(jsonHandler).
-include("../nerl_tools.hrl").
-include_lib("kernel/include/file.hrl").

%% API
-export([init/2]).
-export([install_upload/1, cleanup_upload_stage/0]). % nerlnetInitiator
-export([cleanup_model_staging/0, purge_directory_contents/1]). % tests
% This handler waits for an http request from python. the syntax should be as follow:
%From python:
% response = requests.post('http://localhost:8484/updateJsonPath', data='../../../jsonPath')
%From erlang(maybe for debug):
%%httpc:request(post,{"http://localhost:8484/updateJsonPath", [],"application/x-www-form-urlencoded","../../../jsonPath"}, [], []).

%%%%%% Getting files in multipart format.
%% The parts are written to a private staging directory of this upload
%% (<runtime>/upload/<id>/<destination>), never over the files of the running
%% session. Replies 200 once the upload is complete and holds the dc/conn
%% JSONs: the initiator then installs it ({jsonUpload, StageDir, Meta},
%% install_upload/1) and deploys. A rejected upload (400, 413) is deleted and
%% changes nothing on this device.
init(Req0, [ApplicationPid]) -> init(Req0, [ApplicationPid, #{}]);
init(Req0, [ApplicationPid, Meta]) ->
  {Code, Reply, Req1} =
    case cowboy_req:parse_header(<<"content-type">>, Req0) of
      {<<"multipart">>, <<"form-data">>, _} -> receive_upload(Req0, ApplicationPid, Meta);
      Other ->
        %% files expected; the body is not read (cowboy discards or closes)
        ?LOG_ERROR("/sendJsons expects multipart/form-data, got content-type ~P", [Other, 8]),
        {400, <<"multipart/form-data expected">>, Req0}
    end,
  Req2 = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, Reply, Req1),
  {ok, Req2, ApplicationPid}.

receive_upload(Req0, ApplicationPid, Meta) ->
  StageDir = filename:join([nerl_paths:runtime_dir(), ?UPLOAD_STAGE_DIR,
                            os:getpid() ++ "-" ++ integer_to_list(erlang:unique_integer([positive]))]),
  case nerl_paths:ensure_private_dir(StageDir) of
    ok ->
      watch_stage(StageDir),
      Result = case nerl_tools:multipart(Req0, [], #{stage => StageDir}) of
                 {error, {too_large, _Max} = Reason, Req} -> % a part above its size limit (nerl_tools:multipart/3)
                   {413, reject_text(Reason), Req};
                 {error, {upload_write_failed, _Path, {error, {too_large, _Max}}} = Reason, Req} ->
                   {413, reject_text(Reason), Req};
                 {error, {Cap, _Max} = Reason, Req} when Cap =:= too_many_parts; Cap =:= upload_too_large ->
                   {413, reject_text(Reason), Req};
                 {error, Reason, Req} ->
                   %% a destination outside the deployment files / staging dirs (nerl_tools:safe_upload_path/1)
                   {400, reject_text(Reason), Req};
                 {Req, _Data} ->
                   Json = [filename:join(StageDir, ?LOGICAL_DC_FILE), filename:join(StageDir, ?LOGICAL_COMM_FILE)],
                   case lists:all(fun filelib:is_regular/1, Json) of
                     true ->
                       %% renamed: the watcher of the stage leaves a complete upload to the initiator
                       ReadyDir = StageDir ++ ?UPLOAD_READY_SUFFIX,
                       case file:rename(StageDir, ReadyDir) of
                         ok ->
                           ApplicationPid ! {jsonUpload, ReadyDir, Meta},
                           {200, <<"nerlnet starting">>, Req};
                         {error, Why} ->
                           ?LOG_ERROR("Upload not handed over: ~p", [Why]),
                           {500, <<"upload rejected: the runtime directory is not usable">>, Req}
                       end;
                     false ->
                       ?LOG_ERROR("Multipart payload without the dc/conn json files", []),
                       {400, <<"missing dc/conn json files">>, Req}
                   end
               end,
      case element(1, Result) of
        200 -> ok;
        _ -> _ = file:del_dir_r(StageDir) % nothing of a rejected upload stays
      end,
      Result;
    {error, Why} ->
      ?LOG_ERROR("Upload staging directory not usable: ~P", [Why, 8]),
      {500, <<"upload rejected: the runtime directory is not usable">>, Req0}
  end.

%% the stage of an upload whose handler ends without handing it over (the
%% sender closed the connection, the handler crashed) is deleted
watch_stage(StageDir) ->
  Handler = self(),
  spawn(fun() ->
            Ref = erlang:monitor(process, Handler),
            receive {'DOWN', Ref, process, Handler, _} -> _ = file:del_dir_r(StageDir) end
        end),
  ok.

%% @doc Moves a complete upload (receive_upload/3) into place: the dc/conn
%% JSONs and the model staging dirs of the previous session are removed, then
%% every staged file is renamed to its destination (directories private to
%% this user, no links below the runtime root). Runs in the initiator, one
%% upload at a time; the staging directory is removed in every case.
-spec install_upload(string()) -> ok | {error, term()}.
install_upload(StageDir) ->
  Root = nerl_paths:runtime_dir(),
  JsonDir = nerl_paths:json_dir(),
  nerl_tools:deleteOldJson(filename:join(JsonDir, ?LOCAL_DC_FILE_NAME)),
  nerl_tools:deleteOldJson(filename:join(JsonDir, ?LOCAL_COMM_FILE_NAME)),
  cleanup_model_staging(),
  Files = filelib:fold_files(StageDir, ".*", true, fun(F, Acc) -> [F | Acc] end, []),
  Result = lists:foldl(
             fun(_File, {error, _} = Error) -> Error;
                (File, ok) ->
                  Dest = filename:join(Root, lists:nthtail(length(StageDir) + 1, File)),
                  case nerl_paths:ensure_private_dir(filename:dirname(Dest)) of
                    ok ->
                      case nerl_tools:symlink_free(filename:dirname(Dest)) of
                        ok ->
                          case file:rename(File, Dest) of
                            ok -> ok;
                            {error, Why} -> {error, {install_failed, filename:basename(Dest), Why}}
                          end;
                        {error, _} -> {error, {install_failed, filename:basename(Dest), symlink}}
                      end;
                    {error, _} -> {error, {install_failed, filename:basename(Dest), not_private}}
                  end
             end, ok, lists:sort(Files)),
  _ = file:del_dir_r(StageDir),
  Torch = length(Files) - 2,
  Torch > 0 andalso ?LOG_INFO("Installed ~p model file(s) of the upload", [Torch]),
  Result.

%% @doc Removes uploads left behind by a node that stopped while receiving one.
-spec cleanup_upload_stage() -> ok.
cleanup_upload_stage() ->
  Dir = filename:join(nerl_paths:runtime_dir(), ?UPLOAD_STAGE_DIR),
  case filelib:is_dir(Dir) of
    true -> purge_directory_contents(Dir);
    false -> ok
  end.

%% @doc Removes the model artifacts of the previous experiment (libtorch and
%% ONNX Runtime staging dirs). A staging dir that is not private to this user
%% (a link, another owner, group/other writable; nerl_paths:ensure_private_dir/1)
%% is left alone, and the uploads into it are refused as well.
-spec cleanup_model_staging() -> ok.
cleanup_model_staging() ->
  lists:foreach(fun(BaseDir) ->
                  case nerl_paths:ensure_private_dir(BaseDir) of
                    ok -> purge_directory_contents(BaseDir);
                    {error, Reason} ->
                      ?LOG_ERROR("Model staging dir ~s not purged: ~p", [BaseDir, Reason])
                  end
                end, [nerl_paths:torch_dir(), nerl_paths:onnx_dir()]).

%% @doc Deletes the contents of Dir (not Dir itself). Links are deleted, never
%% followed. A sub directory is entered only while it is still the directory
%% that was inspected (same inode, not replaced by a link meanwhile); one
%% that changed is skipped with a warning.
-spec purge_directory_contents(string()) -> ok.
purge_directory_contents(Dir) ->
  case file:read_link_info(Dir) of
    {ok, #file_info{type = directory} = Info} -> purge_dir(Dir, Info);
    {ok, _} -> ?LOG_WARNING("Model staging path ~p is not a directory: not purged", [Dir]);
    {error, enoent} -> ok;
    {error, Reason} -> ?LOG_WARNING("Failed to inspect model artifact dir ~p: ~p", [Dir, Reason])
  end.

purge_dir(Dir, Expected) ->
  case file:list_dir(Dir) of
    {ok, Entries} ->
      case same_directory(Dir, Expected) of
        true ->
          lists:foreach(fun(Name) ->
            Path = filename:join(Dir, Name),
            %% read_link_info: a symlink is deleted itself, never followed
            case file:read_link_info(Path) of
              {ok, #file_info{type = directory} = Info} ->
                purge_dir(Path, Info),
                delete_dir_safely(Path);
              _ ->
                delete_file_safely(Path)
            end
          end, Entries);
        false ->
          ?LOG_WARNING("Model artifact dir ~p changed while purging (replaced by a link?): skipped", [Dir])
      end;
    {error, enoent} -> ok;
    {error, Reason} -> ?LOG_WARNING("Failed to list model artifact dir ~p: ~p", [Dir, Reason])
  end.

same_directory(Dir, #file_info{inode = Inode, major_device = Dev}) ->
  case file:read_link_info(Dir) of
    {ok, #file_info{type = directory, inode = Inode, major_device = Dev}} -> true;
    _ -> false
  end.

delete_file_safely(File) ->
  case file:delete(File) of
    ok -> ok;
    {error, enoent} -> ok;
    {error, Reason} -> ?LOG_WARNING("Failed to delete stale torch artifact ~p: ~p", [File, Reason])
  end.

delete_dir_safely(Dir) ->
  case file:del_dir(Dir) of
    ok -> ok;
    {error, enoent} -> ok;
    {error, Reason} -> ?LOG_WARNING("Failed to delete Torch artifact directory ~p: ~p", [Dir, Reason])
  end.

%% The reply to the sender names the part and the reason, never a path of
%% this device (the runtime root holds the user's home directory); the
%% details are in the log (nerl_tools:multipart/2).
reject_text(Reason) -> iolist_to_binary(["upload rejected: ", reject_reason(Reason)]).

reject_reason({too_many_parts, Max}) ->
  io_lib:format("more than ~b parts (form fields and files) in one request (NERLNET_UPLOAD_MAX_PARTS)", [Max]);
reject_reason({upload_too_large, Max}) ->
  io_lib:format("the request is larger than ~b bytes in all (NERLNET_UPLOAD_MAX_TOTAL_MB)", [Max]);
reject_reason({too_large, Max}) ->
  io_lib:format("a form field is larger than its limit (limit ~b bytes)", [Max]);
reject_reason({upload_write_failed, Path, {error, {too_large, Max}}}) ->
  io_lib:format("~ts is larger than its limit (limit ~b bytes)", [filename:basename(Path), Max]);
reject_reason({upload_write_failed, Path, Why}) ->
  io_lib:format("~ts could not be written (~ts)", [filename:basename(Path), why_text(Why)]);
reject_reason({upload_path_rejected, FieldName, Why}) ->
  io_lib:format("destination ~0P is refused (~ts)", [FieldName, 6, why_text(Why)]);
reject_reason(_Other) -> "malformed multipart request".

why_text({error, Why}) -> why_text(Why);
why_text({symlink, _Path}) -> "a symbolic link in the runtime directory";
why_text({not_under, _Root}) -> "outside the runtime directory";
why_text({nerlnet_runtime_dir_unusable, _Root, _Why}) -> "the runtime directory is not usable";
why_text({not_private, _Path}) -> "a staging directory that is not private to this user";
why_text(Why) when is_atom(Why) -> atom_to_list(Why);
why_text({Tag, N}) when is_atom(Tag), is_integer(N) -> io_lib:format("~s ~b", [Tag, N]);
why_text(T) when is_tuple(T), tuple_size(T) > 0, is_atom(element(1, T)) -> atom_to_list(element(1, T)); % details may hold paths
why_text(_) -> "error".


