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
-export([cleanup_model_staging/0, purge_directory_contents/1]). % tests
% This handler waits for an http request from python. the syntax should be as follow:
%From python:
% response = requests.post('http://localhost:8484/updateJsonPath', data='../../../jsonPath')
%From erlang(maybe for debug):
%%httpc:request(post,{"http://localhost:8484/updateJsonPath", [],"application/x-www-form-urlencoded","../../../jsonPath"}, [], []).

%%%%%% Getting files in multipart format.
%% Replies 200 once the dc/conn JSONs were stored and the initiator was
%% notified, 400 when the request is not multipart or misses them (the sender
%% gets an HTTP error instead of waiting for a deployment that never starts).
init(Req0, [ApplicationPid]) ->
  {Code, Reply, Req1} =
    case cowboy_req:parse_header(<<"content-type">>, Req0) of
      {<<"multipart">>, <<"form-data">>, _} ->
        JsonDir = nerl_paths:json_dir(),
        nerl_tools:deleteOldJson(filename:join(JsonDir, ?LOCAL_DC_FILE_NAME)),
        nerl_tools:deleteOldJson(filename:join(JsonDir, ?LOCAL_COMM_FILE_NAME)),
        cleanup_model_staging(),
        %% get files from Req
        case nerl_tools:multipart(Req0, []) of % multipart also save data to file      %% Data = [FileName1, FileName2]
          {error, {too_large, Max} = Reason, Req} -> % a part above its size limit (nerl_tools:multipart/2)
            {413, iolist_to_binary(io_lib:format("upload rejected: ~p (limit ~b bytes)", [Reason, Max])), Req};
          {error, {upload_write_failed, _Path, {error, {too_large, Max}}} = Reason, Req} ->
            {413, iolist_to_binary(io_lib:format("upload rejected: ~p (limit ~b bytes)", [Reason, Max])), Req};
          {error, Reason, Req} ->
            %% a destination outside the deployment files / staging dirs (nerl_tools:safe_upload_path/1)
            {400, iolist_to_binary(io_lib:format("upload rejected: ~p", [Reason])), Req};
          {Req, [ArchPath, ConnPath | TorchPaths]} ->
            log_torch_payloads(TorchPaths),
            ApplicationPid ! {jsonAddress,{ArchPath,ConnPath}},
            {200, <<"nerlnet starting">>, Req};
          {Req, Data} ->
            ?LOG_ERROR("Multipart payload missing expected json files, received entries: ~p", [Data]),
            {400, <<"missing dc/conn json files">>, Req}
        end;
      Other ->
        %% files expected; the body is not read (cowboy discards or closes)
        ?LOG_ERROR("/sendJsons expects multipart/form-data, got content-type ~p", [Other]),
        {400, <<"multipart/form-data expected">>, Req0}
    end,
  Req2 = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, Reply, Req1),
  {ok, Req2, ApplicationPid}.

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

log_torch_payloads([]) -> ok;
log_torch_payloads(TorchPaths) ->
  ?LOG_INFO("Received ~p Torch artifact(s) via multipart", [length(TorchPaths)]).
