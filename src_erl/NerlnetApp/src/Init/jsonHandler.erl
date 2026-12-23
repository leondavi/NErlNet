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
        nerl_tools:deleteOldJson(?JSON_ADDR++?LOCAL_DC_FILE_NAME),
        nerl_tools:deleteOldJson(?JSON_ADDR++?LOCAL_COMM_FILE_NAME),
        cleanup_torch_payloads(),
        %% get files from Req
        case nerl_tools:multipart(Req0, []) of % multipart also save data to file      %% Data = [FileName1, FileName2]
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

%% model artifacts of the previous experiment (libtorch and ONNX Runtime).
%% A staging dir reached through a symlink is left alone (the uploads into it
%% are refused as well): /tmp is world writable.
cleanup_torch_payloads() ->
  lists:foreach(fun(BaseDir) ->
                  case nerl_tools:symlink_free(BaseDir) of
                    ok ->
                      ensure_directory(BaseDir),
                      purge_directory_contents(BaseDir);
                    {error, Reason} ->
                      ?LOG_ERROR("Model staging dir ~s not purged: ~p", [BaseDir, Reason])
                  end
                end, [?TORCH_MODELS_BASE_DIR, ?ONNX_MODELS_BASE_DIR]).

ensure_directory(Dir) ->
  ok = filelib:ensure_dir(filename:join(Dir, "dummy")),
  ok.

purge_directory_contents(Dir) ->
  case file:list_dir(Dir) of
    {ok, Entries} ->
      lists:foreach(fun(Name) ->
        Path = filename:join(Dir, Name),
        %% read_link_info: a symlink is deleted itself, never followed
        case file:read_link_info(Path) of
          {ok, #file_info{type = directory}} ->
            purge_directory_contents(Path),
            delete_dir_safely(Path);
          _ ->
            delete_file_safely(Path)
        end
      end, Entries);
    {error, enoent} -> ok;
    {error, Reason} -> ?LOG_WARNING("Failed to list Torch artifact dir ~p: ~p", [Dir, Reason])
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
