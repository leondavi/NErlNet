-module(nerl_tools).

-include("nerl_tools.hrl").
-include_lib("kernel/include/file.hrl").

-export([setup_logger/1, string_format/2, configure_logging/0, log_level/0]).
-export([http_request/4, sendHTTP/4, get_client_worker_pairs/3, getShortPath/3]).
-export([string_to_list_int/1, deleteOldJson/1]).
-export([multipart/2, multipart/3, upload_caps/0, read_all_data/2, read_full_body/1, safe_upload_path/1, upload_destination/1, symlink_free/1]).
-export([bounded_inflate/2]).
-export([device_ip/0, resolve_device_ip/4, getNerlSubnets/0, subnets_file/0]).
-export([calculate_size/1]).
-export([safe_binary_to_term/1, preload_protocol_modules/0]).
-export([http_router_request/5]).

%% Entities log their progress at info (the primary level is notice): kept
%% unless NERLNET_LOG_LEVEL sets one level for every module.
setup_logger(Module) ->
  logger:set_handler_config(default, formatter, log_formatter()),
  case log_level() of
    undefined -> logger:set_module_level(Module, info);
    _Level -> ok
  end.

%% @doc NERLNET_LOG_LEVEL (emergency .. debug, all, none) or undefined.
-spec log_level() -> logger:level() | all | none | undefined.
log_level() ->
  Levels = [emergency, alert, critical, error, warning, notice, info, debug, all, none],
  case os:getenv("NERLNET_LOG_LEVEL") of
    V when is_list(V), V =/= "" ->
      Name = string:lowercase(string:trim(V)),
      case [L || L <- Levels, atom_to_list(L) =:= Name] of
        [Level] -> Level;
        [] -> undefined
      end;
    _ -> undefined
  end.

%% @doc Logging of the node (application start):
%%   NERLNET_LOG_LEVEL  primary level (default: notice, the entities at info)
%%   NERLNET_LOG_FILE   the log goes to this file instead of standard output,
%%                      rotated at NERLNET_LOG_MAX_MB (default 10) MB, keeping
%%                      NERLNET_LOG_FILES (default 5) older files (.0 newest)
%% (NerlnetRun.sh daemon sets NERLNET_LOG_FILE to the daemon log).
-spec configure_logging() -> ok.
configure_logging() ->
  case os:getenv("NERLNET_LOG_LEVEL") of
    V when is_list(V), V =/= "" ->
      case log_level() of
        undefined -> io:format("NERLNET_LOG_LEVEL=~s is not a log level (emergency .. debug): ignored~n", [V]);
        Level -> logger:set_primary_config(level, Level)
      end;
    _ -> ok
  end,
  case os:getenv("NERLNET_LOG_FILE") of
    File when is_list(File), File =/= "" -> log_to_file(File);
    _ -> ok
  end.

log_to_file(File) ->
  HandlerConfig = #{type => file, file => File,
                    max_no_bytes => env_pos_int("NERLNET_LOG_MAX_MB", 10) * 1024 * 1024,
                    max_no_files => env_pos_int("NERLNET_LOG_FILES", 5)},
  Config = #{config => HandlerConfig, level => all, formatter => log_formatter()},
  case logger:get_handler_config(default) of
    {ok, #{module := logger_std_h, config := #{type := file, file := File}}} -> ok; % already (application restart)
    _ ->
      _ = logger:remove_handler(default),
      case logger:add_handler(default, logger_std_h, Config) of
        ok -> ok;
        {error, Reason} ->
          _ = logger:add_handler(default, logger_std_h, #{config => #{type => standard_io}}),
          io:format("Nerlnet log file ~ts cannot be used (~p): logging to standard output~n", [File, Reason])
      end
  end,
  ok.

%% One log message is at most ?LOG_MAX_MESSAGE_CHARS characters: the formatter
%% stops formatting there (io_lib chars_limit), so a ~p of a remote payload
%% (a csv piece, a model) neither costs the logging process the formatting of
%% megabytes nor writes a line larger than a rotated log file.
log_formatter() ->
  {logger_formatter, #{max_size => ?LOG_MAX_MESSAGE_CHARS}}.

env_pos_int(Var, Default) ->
  case os:getenv(Var) of
    false -> Default;
    V -> case string:to_integer(string:trim(V)) of
           {N, ""} when N > 0 -> N;
           _ -> Default
         end
  end.


%% @doc Sends Body to DestinationsList through the router at RouterHost:RouterPort.
%% Delegates to nerlTransport:send_via/5 (K8): the message is queued on the link
%% sender of this entity towards the router and the call returns once it is
%% queued. The return value keeps the shape of the former synchronous request
%% (the router used to answer 200 as soon as it had queued the message):
%% {ok, {{"HTTP/1.1", 200, "OK"}, [], <<>>}} | {error, Reason}.
http_router_request(RouterHost, RouterPort, DestinationsList, ActionStr, Body) ->
  case nerlTransport:send_via(RouterHost, RouterPort, DestinationsList, ActionStr, Body) of
    ok -> {ok, {{"HTTP/1.1", 200, "OK"}, [], <<>>}};
    {error, Reason} = Err ->
      ?LOG_WARNING("message ~s to ~p not sent: ~p", [ActionStr, DestinationsList, Reason]),
      Err
  end.


http_request(Host, Port, Path, {json, Body}) -> 
  JsonContentType = ?HTTP_CONTENT_TYPE_JSON,
  Json = jsx:encode(Body),
  http_request(Host, Port,Path, JsonContentType, Json);
http_request(Host, Port, Path, Body) -> 
  DefaultContentType = ?HTTP_CONTENT_TYPE_FORM_URLENCODED,
  http_request(Host, Port,Path, DefaultContentType, Body).

%% send message between entities
%% Returns {ok, Result} | {error, Reason} (httpc:request/4). Failures are logged here
%% so callers that ignore the result still leave a trace.
http_request(Host, Port, Path, ContentType, Body) when is_atom(Body) -> http_request(Host, Port,Path, ContentType, atom_to_list(Body));
http_request(Host, Port, Path, ContentType, Body) when is_binary(Host) -> http_request(binary_to_list(Host), Port,Path, ContentType, Body);
http_request(Host, Port, Path, ContentType, Body) ->
  URL = "http://" ++ Host ++ ":" ++ integer_to_list(Port) ++ "/" ++ Path, % Path is the action
  case httpc:request(post,{URL, [], ContentType, Body}, [{timeout, ?HTTP_REQUEST_TIMEOUT_MS}], []) of
    {ok, {{_Version, Code, _Reason}, _Headers, _RespBody}} = Res when Code >= 400 ->
      ?LOG_WARNING("HTTP ~s answered ~p", [URL, Code]),
      Res;
    {ok, _} = Res -> Res;
    {error, Reason} = Err ->
      ?LOG_ERROR("HTTP request to ~s failed: ~p", [URL, Reason]),
      Err
  end.

%% WorkersNames are remote input (forwarded by the apiServer): only workers of
%% the experiment (existing atoms in WorkersMap) are paired, others are skipped
get_client_worker_pairs([],_WorkersMap,Ret)-> Ret;
get_client_worker_pairs([WorkerName|WorkersNames],WorkersMap,Ret)->
  Known = try maps:find(list_to_existing_atom(WorkerName), WorkersMap)
          catch error:badarg -> error
          end,
  case Known of
    {ok, ClientName} -> get_client_worker_pairs(WorkersNames,WorkersMap, Ret++[{ClientName,WorkerName}]);
    error ->
      ?LOG_WARNING("unknown worker ~p skipped (not a worker of this experiment)", [WorkerName]),
      get_client_worker_pairs(WorkersNames,WorkersMap, Ret)
  end.

getShortPath(From,To,NerlnetGraph) when is_list(To) -> getShortPath(From,list_to_atom(To),NerlnetGraph);
getShortPath(From,To,NerlnetGraph) when is_list(From) -> getShortPath(list_to_atom(From),To,NerlnetGraph);
getShortPath(From,To,NerlnetGraph) when is_atom(To) and is_atom(From) ->  % TODO use only atoms list conversions should be removed in the future!
  ShortPath = digraph:get_short_path(NerlnetGraph,From,To),
  case ShortPath of
    false -> false;
    ShortPath ->
      NextHop = lists:nth(2,ShortPath),
      {_Name,{Host,Port,_DeviceName}} = digraph:vertex(NerlnetGraph,NextHop),
      {Host,Port}
  end.
  

sendHTTP(From, To, Action, Body) ->
  case nerl_tools:getShortPath(From,To,get(nerlnetGraph)) of
    false -> ?LOG_WARNING("No path to entity ~p!",[To]);
    {RouterHost,RouterPort} -> nerl_tools:http_request(RouterHost, RouterPort, Action, Body)
  end.
	

%%return list of integer from string of lists of strings - "[2,2,2]" -> [2,2,2]
string_to_list_int(Binary) ->
  String = binary_to_list(Binary),
  NoParenthesis = lists:sublist(String,2,length(String)-2),
  Splitted = re:split(NoParenthesis,",",[{return,list}]),
  [list_to_integer(X)||X<-Splitted].

%% This gets a Cowboy HTTP Request object and reads the multipart (type of form) data from it
%% automatically streams to file data is file
% returns {FullReq, Data} / {FullReq, [fileReady]}, or {error, Reason, Req} when a file
% part names a destination that safe_upload_path/1 rejects or cannot be written
% (the parts after it are not read; the caller answers 400)
multipart(Req0, Data) ->
  multipart(Req0, Data, #{}).

%% @doc multipart/2 with options: stage => Dir (a directory inside the runtime
%% root) writes every file to Dir/<its path below the runtime root> instead of
%% its destination (the caller installs the files once the upload is
%% complete). Always capped (upload_caps/0): at most max_parts parts and
%% max_total_bytes bytes in all ({error, {too_many_parts, Max} |
%% {upload_too_large, Max}, Req}).
multipart(Req0, Data, Opts) ->
  Caps = maps:merge(upload_caps(), maps:with([max_parts, max_total_bytes], Opts)),
  multipart_loop(Req0, Data, Opts, Caps#{parts => 0, bytes => 0}).

%% @doc The caps of one upload: NERLNET_UPLOAD_MAX_PARTS (form fields and
%% files, default ?UPLOAD_MAX_PARTS_DEFAULT) and NERLNET_UPLOAD_MAX_TOTAL_MB
%% (default ?UPLOAD_MAX_TOTAL_MB_DEFAULT).
-spec upload_caps() -> #{max_parts := pos_integer(), max_total_bytes := pos_integer()}.
upload_caps() ->
  #{max_parts => env_pos_int(?UPLOAD_MAX_PARTS_ENV, ?UPLOAD_MAX_PARTS_DEFAULT),
    max_total_bytes => env_pos_int(?UPLOAD_MAX_TOTAL_MB_ENV, ?UPLOAD_MAX_TOTAL_MB_DEFAULT) * 1024 * 1024}.

multipart_loop(Req0, Data, Opts, Caps = #{parts := Parts, max_parts := MaxParts, bytes := Bytes, max_total_bytes := MaxTotal}) ->
  case cowboy_req:read_part(Req0) of
      {ok, _Headers, Req1} when Parts >= MaxParts ->
          ?LOG_ERROR("Upload rejected: more than ~p parts", [MaxParts]),
          {error, {too_many_parts, MaxParts}, Req1};
      {ok, Headers, Req1} ->
          case cow_multipart:form_data(Headers) of
              %% The multipart message contains normal/basic data
              {data, FieldName} ->
                case read_all_parts(Req1, [], 0) of
                  {Req, [Value]} when Bytes + byte_size(Value) > MaxTotal ->
                    ?LOG_ERROR("Upload rejected: larger than ~p bytes in all", [MaxTotal]),
                    {error, {upload_too_large, MaxTotal}, Req};
                  {Req, [Value] = BodyData} ->
                    multipart_loop(Req, Data ++ BodyData, Opts, Caps#{parts := Parts + 1, bytes := Bytes + byte_size(Value)});
                  {error, Reason, Req} ->
                    ?LOG_ERROR("Upload rejected: form field ~p is larger than ~p bytes", [FieldName, ?UPLOAD_MAX_FIELD_BYTES]),
                    {error, Reason, Req}
                end;
              %% The message contains a file, write it to "FieldName"
              {file, FieldName, _Filename, _CType} ->
                %% the field name is the destination path requested by the sender:
                %% only the deployment files and the model staging dirs are accepted
                case safe_upload_path(FieldName) of
                  {ok, Path} ->
                    Target = staged_path(Path, Opts),
                    FileLimit = upload_limit(Path),
                    Limit = min(FileLimit, MaxTotal - Bytes),
                    case stream_to_file(Req1, Target, Limit) of
                      {ok, Req2} ->
                        Written = max(0, filelib:file_size(Target)),
                        multipart_loop(Req2, Data ++ [Target], Opts, Caps#{parts := Parts + 1, bytes := Bytes + Written});
                      {error, {upload_write_failed, _, {error, {too_large, Limit}}}, Req2} when Limit < FileLimit ->
                        ?LOG_ERROR("Upload rejected: larger than ~p bytes in all", [MaxTotal]),
                        {error, {upload_too_large, MaxTotal}, Req2};
                      {error, Reason, Req2} -> {error, Reason, Req2}
                    end;
                  {error, Reason} ->
                    ?LOG_ERROR("Upload rejected: ~p", [Reason]),
                    {error, Reason, Req1}
                end
          end;
      {done, Req} -> {Req, Data}
  end.

%% the destination of an upload, or its place in the staging directory
staged_path(Path, #{stage := StageDir}) ->
  Root = runtime_dir_of(),
  filename:join(StageDir, lists:nthtail(length(Root) + 1, Path));
staged_path(Path, _Opts) -> Path.

runtime_dir_of() -> nerl_paths:runtime_dir().

%% Writes a file part to Path through a temp file in the same directory
%% (created exclusively, so a planted file or link is never opened) renamed
%% over Path once complete. The directories are created private to this user
%% (nerl_paths:ensure_private_dir/1) and checked for symlinks again.
stream_to_file(Req0, Path, Limit) ->
  Tmp = Path ++ ".part-" ++ integer_to_list(erlang:unique_integer([positive])),
  Open = case nerl_paths:ensure_private_dir(filename:dirname(Path)) of
           ok ->
             case symlink_free(filename:dirname(Path)) of
               ok -> file:open(Tmp, [write, exclusive, binary, raw]);
               Error -> Error
             end;
           Error -> Error
         end,
  case Open of
    {ok, File} ->
      {Result, Req} = stream_file(Req0, File, {ok, 0, Limit}),
      _ = file:close(File),
      case Result =:= ok andalso file:rename(Tmp, Path) of
        ok -> {ok, Req};
        Failed ->
          _ = file:delete(Tmp),
          Reason = case Failed of false -> Result; _ -> Failed end,
          ?LOG_ERROR("Writing upload ~s failed: ~p", [Path, Reason]),
          {error, {upload_write_failed, Path, Reason}, Req}
      end;
    {error, Reason} ->
      ?LOG_ERROR("Upload ~s not written: ~p", [Path, Reason]),
      {error, {upload_write_failed, Path, Reason}, Req0}
  end.

%% writes the part body to File; the whole part is read after a write error,
%% the reading stops when the part is larger than its limit (the connection is
%% closed after the reply)
stream_file(Req0, File, Acc0) ->
    case cowboy_req:read_part_body(Req0) of
        {ok, LastBodyChunk, Req} -> {result(write_chunk(File, LastBodyChunk, Acc0)), Req};
        {more, BodyChunk, Req} ->
            case write_chunk(File, BodyChunk, Acc0) of
                {error, {too_large, _}} = TooLarge -> {TooLarge, Req};
                Acc -> stream_file(Req, File, Acc)
            end
    end.

write_chunk(_File, Chunk, {ok, Size, Max}) when Size + byte_size(Chunk) > Max -> {error, {too_large, Max}};
write_chunk(File, Chunk, {ok, Size, Max}) ->
    case file:write(File, Chunk) of
        ok -> {ok, Size + byte_size(Chunk), Max};
        Error -> Error
    end;
write_chunk(_File, _Chunk, Error) -> Error.

result({ok, _Size, _Max}) -> ok;
result(Error) -> Error.

%% the dc/conn JSONs are parsed in memory; model files may be large
upload_limit(Path) ->
  case lists:member(filename:basename(Path), [?LOCAL_DC_FILE_NAME, ?LOCAL_COMM_FILE_NAME]) andalso
       filename:dirname(Path) =:= nerl_paths:json_dir() of
    true -> ?UPLOAD_MAX_JSON_BYTES;
    false ->
      MB = case os:getenv(?UPLOAD_MAX_FILE_MB_ENV) of
             false -> ?UPLOAD_MAX_FILE_MB_DEFAULT;
             V -> case string:to_integer(V) of {N, ""} when N > 0 -> N; _ -> ?UPLOAD_MAX_FILE_MB_DEFAULT end
           end,
      MB * 1024 * 1024
  end.

%% gets the data of a non-file multipart part (all chunks) -> {Req, [Binary]},
%% {error, {too_large, Max}, Req} above ?UPLOAD_MAX_FIELD_BYTES
read_all_parts(Req0, Got, Size0) ->
  case cowboy_req:read_part_body(Req0, #{length => ?UPLOAD_MAX_FIELD_BYTES}) of
      {_, Data, Req} when Size0 + byte_size(Data) > ?UPLOAD_MAX_FIELD_BYTES ->
          {error, {too_large, ?UPLOAD_MAX_FIELD_BYTES}, Req};
      {more, Data, Req} -> read_all_parts(Req, [Got, Data], Size0 + byte_size(Data));
      {ok, Data, Req} -> {Req, [iolist_to_binary([Got, Data])]}
  end.

read_all_data(Req0, Got) ->
  % This function is useful when you’re dealing with large amounts of data that can’t be read all at once.
  % By reading the data in chunks and using recursion, it can handle any amount of data without running out of memory.
  % However, keep in mind that this function assumes that the data is either a binary or a list, and it may not work correctly
  % if the data is of a different type. It’s always a good idea to validate the data before processing it.
  % Cowboy website - https://ninenines.eu/docs/en/cowboy/2.10/guide/req_body/
  case cowboy_req:read_body(Req0) of
      {more, Data, Req} -> 
        if 
          Got == <<>>     ->  read_all_data(Req, <<Data/binary>>);
          is_binary(Data) ->  read_all_data(Req, <<Got/binary, Data/binary>>);
          true            ->  read_all_data(Req, Got++Data) end;
      {ok, Data, Req}   -> 
        if is_binary(Data) -> {Req, <<Got/binary, Data/binary>>};
        true ->               {Req, Got++Data} end
  end.

%% @doc Reads a whole request body, looping over {more, ...} chunks
%% (cowboy's default read_body stops at 8 MB / 15 s). Returns {Req, Body}.
read_full_body(Req0) ->
  read_full_body(Req0, []).

read_full_body(Req0, Acc) ->
  case cowboy_req:read_body(Req0, #{length => ?HTTP_BODY_CHUNK_BYTES, period => ?HTTP_BODY_PERIOD_MS}) of
    {more, Data, Req} -> read_full_body(Req, [Acc, Data]);
    {ok, Data, Req} when Acc =:= [] -> {Req, Data}; % single read: no copy
    {ok, Data, Req} -> {Req, iolist_to_binary([Acc, Data])}
  end.

%% @doc Local destination of an uploaded file (/sendJsons field name), or the
%% reason it is refused. The field name is a logical path, relative to the
%% runtime root (the prefix "/tmp/nerlnet/" of earlier senders is accepted and
%% mapped to it, nerl_paths:logical_name/1). Accepted: the dc/conn JSONs
%% (jsons/dc.json, jsons/conn.json) and <staging dir>/<sha>/<file> under
%% ?UPLOAD_STAGING_DIRS (the apiServer and nerlnetDeploy stage model assets
%% there, e.g. onnx/models/<sha>/model_fp16.onnx). Names are [A-Za-z0-9._-],
%% at most ?UPLOAD_MAX_NAME_LEN long and not hidden; a file has an extension of
%% ?UPLOAD_EXTENSIONS or a name of ?UPLOAD_BARE_NAMES. No existing component of
%% the local path below the runtime root may be a symlink.
-spec safe_upload_path(binary() | string()) -> {ok, string()} | {error, {upload_path_rejected, string(), term()}}.
safe_upload_path(FieldName) when is_binary(FieldName) -> safe_upload_path(binary_to_list(FieldName));
safe_upload_path(FieldName) when is_list(FieldName) ->
  Check = case upload_destination(FieldName) of
            ok ->
              case local_upload_path(FieldName) of
                {ok, Path} ->
                  case symlink_free(Path) of
                    ok -> {ok, Path};
                    Error -> Error
                  end;
                Error -> Error
              end;
            Error -> Error
          end,
  case Check of
    {ok, LocalPath} -> {ok, LocalPath};
    {error, Why} -> {error, {upload_path_rejected, FieldName, Why}}
  end.

%% an unusable runtime root refuses the upload instead of crashing the handler
local_upload_path(FieldName) ->
  try nerl_paths:logical_to_path(FieldName)
  catch error:{nerlnet_runtime_dir_unusable, _Root, _Why} = Unusable -> {error, Unusable}
  end.

%% @doc The name checks of safe_upload_path/1 (no file system access).
-spec upload_destination(binary() | string()) -> ok | {error, term()}.
upload_destination(FieldName) when is_binary(FieldName) -> upload_destination(binary_to_list(FieldName));
upload_destination(FieldName) ->
  case nerl_paths:logical_name(FieldName) of
    {ok, Logical} -> logical_upload_destination(Logical);
    {error, _} -> {error, not_an_upload_destination} % another absolute path, empty
  end.

logical_upload_destination(Logical) ->
  case lists:member(Logical, [?LOGICAL_DC_FILE, ?LOGICAL_COMM_FILE]) of
    true -> ok;
    false ->
      case [Rest || Dir <- ?UPLOAD_STAGING_DIRS, lists:prefix(Dir, Logical),
                    Rest <- [lists:nthtail(length(Dir), Logical)]] of
        [Rest] ->
          case string:split(Rest, "/", all) of
            [ShaDir, File] ->
              case {upload_name(ShaDir), upload_name(File)} of
                {ok, ok} -> upload_file_type(File);
                {ok, Error} -> Error;
                {Error, _} -> Error
              end;
            _ -> {error, {not_an_upload_destination, expected_staging_dir_sha_file}}
          end;
        [] -> {error, not_an_upload_destination}
      end
  end.

upload_name("") -> {error, empty_name};
upload_name("." ++ _) -> {error, hidden_or_relative_name};
upload_name(Name) when length(Name) > ?UPLOAD_MAX_NAME_LEN -> {error, {name_too_long, ?UPLOAD_MAX_NAME_LEN}};
upload_name(Name) ->
  case lists:all(fun allowed_path_char/1, Name) of
    true -> ok;
    false -> {error, {bad_characters, "[A-Za-z0-9._-]"}}
  end.

upload_file_type(File) ->
  case lists:member(File, ?UPLOAD_BARE_NAMES) orelse
       lists:member(string:lowercase(filename:extension(File)), ?UPLOAD_EXTENSIONS) of
    true -> ok;
    false -> {error, {extension_not_allowed, ?UPLOAD_EXTENSIONS}}
  end.

%% @doc ok when no existing component of Path (a path inside the runtime root,
%% nerl_paths:runtime_dir/0) is a symlink, the root itself included; components
%% that do not exist yet end the check.
-spec symlink_free(string()) -> ok | {error, {symlink | not_under, string()}}.
symlink_free(Path) ->
  Root = nerl_paths:runtime_dir(),
  case Path =:= Root orelse lists:prefix(Root ++ "/", Path) of
    true ->
      Below = string:split(string:trim(lists:nthtail(length(Root), Path), both, "/"), "/", all),
      symlink_free(Root, [C || C <- Below, C =/= ""]);
    false -> {error, {not_under, Root}}
  end.

symlink_free(Current, Rest) ->
  case file:read_link_info(Current) of
    {ok, #file_info{type = symlink}} -> {error, {symlink, Current}};
    {ok, _} when Rest =:= [] -> ok;
    {ok, _} -> symlink_free(Current ++ "/" ++ hd(Rest), tl(Rest));
    {error, _} -> ok % not created yet
  end.

allowed_path_char(C) when C >= $a, C =< $z -> true;
allowed_path_char(C) when C >= $A, C =< $Z -> true;
allowed_path_char(C) when C >= $0, C =< $9 -> true;
allowed_path_char(C) -> lists:member(C, "._-").

%% @doc zlib:uncompress/1 of remote input with a bound on the output (zip
%% bomb): inflates chunk by chunk (safeInflate) and stops as soon as more than
%% MaxBytes were produced. Never raises: a corrupt or truncated stream is
%% {error, {bad_zlib, Reason}}.
-spec bounded_inflate(binary(), pos_integer()) -> {ok, binary()} | {error, too_large | {bad_zlib, term()}}.
bounded_inflate(Compressed, MaxBytes) ->
  Z = zlib:open(),
  try
    ok = zlib:inflateInit(Z),
    case inflate_loop(Z, zlib:safeInflate(Z, Compressed), [], 0, MaxBytes) of
      {ok, Decoded} -> ok = zlib:inflateEnd(Z), {ok, Decoded}; % data_error on a truncated stream
      Error -> Error
    end
  catch error:Reason -> {error, {bad_zlib, Reason}}
  after
    zlib:close(Z)
  end.

inflate_loop(Z, {Status, Out}, Acc, Size0, MaxBytes) ->
  Size = Size0 + iolist_size(Out),
  if
    Size > MaxBytes -> {error, too_large};
    Status =:= finished -> {ok, iolist_to_binary([Acc, Out])};
    true -> inflate_loop(Z, zlib:safeInflate(Z, []), [Acc, Out], Size, MaxBytes)
  end.

deleteOldJson(FilePath) ->
  try   file:delete(FilePath)
  catch {error, E} -> ?LOG_ERROR("couldn't delete file ~p, beacuse ~p~n",[FilePath, E])
  end.

%%% ------------------------------------------------------------------
%%% Device IP
%%% ------------------------------------------------------------------

%% @doc IP of this device: $NERLNET_DEVICE_IP, else the nerlnetApp env
%% device_ip, else the first local IPv4 address inside a subnet of the subnets
%% file (subnets_file/0). Logs the result and its source.
-spec device_ip() -> {ok, string(), env | app_env | subnets} | {error, term()}.
device_ip() ->
  IfAddrs = case inet:getifaddrs() of
              {ok, List} -> List;
              {error, IfError} -> ?LOG_WARNING("Listing the network interfaces failed: ~p", [IfError]), []
            end,
  case resolve_device_ip(os:getenv(?DEVICE_IP_ENV), application:get_env(nerlnetApp, device_ip),
                         IfAddrs, fun getNerlSubnets/0) of
    {ok, IP, Source} = Found ->
      ?LOG_NOTICE("This device IP: ~s (source: ~p)", [IP, Source]),
      Found;
    {error, Reason} = Error ->
      SubnetsFile = case subnets_file() of
                      {ok, File} -> File;
                      {error, Why} -> Why
                    end,
      ?LOG_ERROR("Device IP not resolved: ~p. Local IPv4 addresses: ~s. Subnets file: ~ts. "
                 "Set NERLNET_DEVICE_IP (NerlnetRun.sh --device-ip IP) or add the subnet of this device to the subnets file.",
                 [Reason, string:join(local_ipv4_strings(IfAddrs), ", "), SubnetsFile]),
      Error
  end.

%% @doc Device IP from the override values and the interfaces (pure).
%% EnvVal: os:getenv/1 result; AppEnvVal: application:get_env/2 result (or the
%% value); IfAddrs: inet:getifaddrs/0 list; Subnets: subnet prefixes or a fun
%% returning them (called only when no override is set). An override must be
%% a strict IPv4 address of this device or 127.0.0.1. Subnet matching tries
%% every IPv4 address of every interface, non-loopback addresses first.
-spec resolve_device_ip(false | string(), undefined | {ok, term()} | term(), list(), [string()] | fun(() -> [string()])) ->
        {ok, string(), env | app_env | subnets} | {error, term()}.
resolve_device_ip(EnvVal, AppEnvVal, IfAddrs, Subnets) ->
  Local = local_ipv4(IfAddrs),
  case override_value(EnvVal) of
    {ok, Env} -> validate_override(Env, env, Local);
    none ->
      case override_value(AppEnvVal) of
        {ok, App} -> validate_override(App, app_env, Local);
        none ->
          SubnetList = case is_function(Subnets, 0) of true -> Subnets(); false -> Subnets end,
          {Loopback, Others} = lists:partition(fun({127, _, _, _}) -> true; (_) -> false end, Local),
          case [IP || Addr <- Others ++ Loopback, IP <- [inet:ntoa(Addr)],
                      lists:any(fun(Subnet) -> lists:prefix(Subnet, IP) end, SubnetList)] of
            [IP | _] -> {ok, IP, subnets};
            [] -> {error, no_device_ip_in_subnet}
          end
      end
  end.

override_value({ok, Value}) -> override_value(Value);
override_value(Value) when is_binary(Value) -> override_value(binary_to_list(Value));
override_value(Value) when is_list(Value) ->
  case io_lib:printable_list(Value) andalso string:trim(Value) of
    false -> {ok, Value}; % refused by validate_override/3
    "" -> none;
    Trimmed -> {ok, Trimmed}
  end;
override_value(_) -> none. % false, undefined

validate_override(Value, Source, Local) when is_list(Value) ->
  case inet:parse_ipv4strict_address(Value) of
    {ok, {127, 0, 0, 1}} -> {ok, Value, Source};
    {ok, Addr} ->
      case lists:member(Addr, Local) of
        true -> {ok, inet:ntoa(Addr), Source};
        false -> {error, {invalid_device_ip, Value, not_local}}
      end;
    {error, _} -> {error, {invalid_device_ip, Value, bad_format}}
  end.

%% every IPv4 address of every interface, in interface order
local_ipv4(IfAddrs) ->
  [Addr || {_IfName, Opts} <- IfAddrs, is_list(Opts), {addr, Addr} <- Opts, tuple_size(Addr) =:= 4].

local_ipv4_strings(IfAddrs) ->
  case [inet:ntoa(A) || A <- local_ipv4(IfAddrs)] of
    [] -> ["none"];
    List -> List
  end.

%% @doc Subnets file: $NERLNET_SUBNETS_FILE, else <home>/config/subnets.nerlconfig.
-spec subnets_file() -> {ok, string()} | {error, string()}.
subnets_file() ->
  case os:getenv(?SUBNETS_FILE_ENV) of
    File when is_list(File), File =/= "" -> {ok, File};
    _ -> nerl_paths:config_file(?SUBNETS_CONFIG_FILE_NAME)
  end.

%% @doc Subnet prefixes of the subnets file (one per line, # comments); [] with
%% a warning when the file is missing.
-spec getNerlSubnets() -> [string()].
getNerlSubnets() ->
  case subnets_file() of
    {ok, File} ->
      case file:read_file(File) of
        {ok, Data} ->
          Lines = string:split(binary_to_list(Data), "\n", all),
          CleanLines = [string:trim(Line) || Line <- Lines],
          lists:sort([Subnet || Subnet <- CleanLines, Subnet =/= [], hd(Subnet) /= $#]);
        {error, Reason} ->
          ?LOG_WARNING("Subnets file ~ts not read (~p): no subnet to detect the device IP", [File, Reason]),
          []
      end;
    {error, Why} ->
      ?LOG_WARNING("No subnets file: ~ts", [Why]),
      []
  end.

string_format(Pattern, Values) ->
    lists:flatten(io_lib:format(Pattern, Values)).

%% calculate the number of bytes of term

calculate_size(Term) -> erlang:external_size(Term). % no encoding (term_to_binary) per message

%% @doc binary_to_term of network input without creating atoms.
%% Returns {ok, Term} | {error, Reason}.
safe_binary_to_term(Bin) when is_binary(Bin) ->
  try {ok, binary_to_term(Bin, [safe])}
  catch error:badarg -> {error, unsafe_or_malformed_term}
  end;
safe_binary_to_term(_Other) -> {error, not_a_binary}.

%% @doc Load the modules whose atoms appear in inter-entity messages, so that
%% binary_to_term(..., [safe]) accepts them on every device (interactive code loading).
preload_protocol_modules() ->
  [code:ensure_loaded(M) || M <- ?PROTOCOL_MODULES],
  ok.

%% TODO: add another timing map for NIF of each worker action

%% TODO: create create_body func for standard message passing

