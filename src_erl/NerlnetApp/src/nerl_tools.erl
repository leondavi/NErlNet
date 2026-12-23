-module(nerl_tools).

-include("nerl_tools.hrl").
-include_lib("kernel/include/file.hrl").

-export([setup_logger/1, string_format/2]).
-export([http_request/4, sendHTTP/4, get_client_worker_pairs/3, getShortPath/3]).
-export([string_to_list_int/1, deleteOldJson/1]).
-export([multipart/2, read_all_data/2, read_full_body/1, safe_upload_path/1, upload_destination/1, symlink_free/1]).
-export([bounded_inflate/2]).
-export([getdeviceIP/0, getNerlSubnets/0]).
-export([calculate_size/1]).
-export([safe_binary_to_term/1, preload_protocol_modules/0]).
-export([make_routing_table/4]).
-export([http_router_request/5]).

setup_logger(Module) ->
  logger:set_handler_config(default, formatter, {logger_formatter, #{}}),
  logger:set_module_level(Module, all).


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

get_client_worker_pairs([],_WorkersMap,Ret)-> Ret;
get_client_worker_pairs([WorkerName|WorkersNames],WorkersMap,Ret)->
  ClientName = maps:get(list_to_atom(WorkerName),WorkersMap),
  get_client_worker_pairs(WorkersNames,WorkersMap, Ret++[{ClientName,WorkerName}]).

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
  case cowboy_req:read_part(Req0) of
      {ok, Headers, Req1} ->
          case cow_multipart:form_data(Headers) of
              %% The multipart message contains normal/basic data
              {data, _FieldName} ->
                {Req, BodyData} = read_all_parts(Req1, []),
                multipart(Req, Data ++ BodyData);
              %% The message contains a file, write it to "FieldName"
              {file, FieldName, _Filename, _CType} ->
                %% the field name is the destination path requested by the sender:
                %% only the deployment files and the model staging dirs are accepted
                case safe_upload_path(FieldName) of
                  {ok, Path} ->
                    case stream_to_file(Req1, Path) of
                      {ok, Req2} -> multipart(Req2, Data ++ [Path]);
                      {error, Reason, Req2} -> {error, Reason, Req2}
                    end;
                  {error, Reason} ->
                    ?LOG_ERROR("Upload rejected: ~p", [Reason]),
                    {error, Reason, Req1}
                end
          end;
      {done, Req} -> {Req, Data}
  end.

%% Writes a file part to Path through a temp file in the same directory
%% (created exclusively, so a planted file or link is never opened) renamed
%% over Path once complete. The directories are checked for symlinks again
%% after they are created.
stream_to_file(Req0, Path) ->
  Tmp = Path ++ ".part-" ++ integer_to_list(erlang:unique_integer([positive])),
  Open = case filelib:ensure_dir(Path) of
           ok ->
             case symlink_free(filename:dirname(Path)) of
               ok -> file:open(Tmp, [write, exclusive, binary, raw]);
               Error -> Error
             end;
           Error -> Error
         end,
  case Open of
    {ok, File} ->
      {Result, Req} = stream_file(Req0, File, ok),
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

%% writes the part body to File; the whole part is read even after a write error
stream_file(Req0, File, Result0) ->
    case cowboy_req:read_part_body(Req0) of
        {ok, LastBodyChunk, Req} -> {write_chunk(File, LastBodyChunk, Result0), Req};
        {more, BodyChunk, Req} -> stream_file(Req, File, write_chunk(File, BodyChunk, Result0))
    end.

write_chunk(File, Chunk, ok) -> file:write(File, Chunk);
write_chunk(_File, _Chunk, Error) -> Error.

%% gets the data of a non-file multipart part (all chunks) -> {Req, [Binary]}
read_all_parts(Req0, Got) ->
  case cowboy_req:read_part_body(Req0) of
      {more, Data, Req} -> read_all_parts(Req, [Got, Data]);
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

%% @doc Destination of an uploaded file (/sendJsons field name), or the reason
%% it is refused. Accepted: the dc/conn JSONs under ?JSON_ADDR, and
%% <staging dir>/<sha>/<file> under ?UPLOAD_STAGING_DIRS (the apiServer and
%% nerlnetDeploy stage model assets there, e.g. <onnx dir>/<sha>/model_fp16.onnx).
%% Names are [A-Za-z0-9._-], at most ?UPLOAD_MAX_NAME_LEN long and not hidden; a
%% file has an extension of ?UPLOAD_EXTENSIONS or a name of ?UPLOAD_BARE_NAMES.
%% No existing component of the path (below /tmp, which may itself be a link)
%% may be a symlink: /tmp is world writable.
-spec safe_upload_path(binary() | string()) -> {ok, string()} | {error, {upload_path_rejected, string(), term()}}.
safe_upload_path(FieldName) when is_binary(FieldName) -> safe_upload_path(binary_to_list(FieldName));
safe_upload_path(FieldName) when is_list(FieldName) ->
  Check = case upload_destination(FieldName) of
            ok -> symlink_free(FieldName);
            Error -> Error
          end,
  case Check of
    ok -> {ok, FieldName};
    {error, Why} -> {error, {upload_path_rejected, FieldName, Why}}
  end.

%% @doc The name checks of safe_upload_path/1 (no file system access).
-spec upload_destination(binary() | string()) -> ok | {error, term()}.
upload_destination(FieldName) when is_binary(FieldName) -> upload_destination(binary_to_list(FieldName));
upload_destination(FieldName) ->
  JsonFiles = [?JSON_ADDR ++ ?LOCAL_DC_FILE_NAME, ?JSON_ADDR ++ ?LOCAL_COMM_FILE_NAME],
  case lists:member(FieldName, JsonFiles) of
    true -> ok;
    false ->
      case [Rest || Dir <- ?UPLOAD_STAGING_DIRS, lists:prefix(Dir, FieldName),
                    Rest <- [lists:nthtail(length(Dir), FieldName)]] of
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

%% @doc ok when no existing component of Path (a path inside ?NERLNET_UPLOAD_ROOT)
%% is a symlink, the root itself included; components that do not exist yet
%% end the check.
-spec symlink_free(string()) -> ok | {error, {symlink | not_under, string()}}.
symlink_free(Path) ->
  Root = string:trim(?NERLNET_UPLOAD_ROOT, trailing, "/"),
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

% get this host ip 
getdeviceIP() ->
    {ok, IFList} = inet:getifaddrs(),    % IFList format: [{IF_name, [{field, param},{},...]},...]
    SubnetsList = getNerlSubnets(),
    getdeviceIP(IFList, SubnetsList).

getdeviceIP([], SubnetsList) ->
    ?LOG_ERROR(?LOG_HEADER++"No supported interface was found. Current supported interfaces list is: ~p.~nEdit subnets.nerlconfig file to include your network",[SubnetsList]), no_device_ip_in_subnet;
getdeviceIP([IF|IFList], SubnetsList) ->
    {_IF_name, Params} = IF,
    try
        {addr, IF_addr} = lists:keyfind(addr, 1, Params),   % address format: {num, num, num, num}
        DeviceIP = isAddrInSubnets(IF_addr, SubnetsList),
        case DeviceIP of
            notFound -> getdeviceIP(IFList, SubnetsList);
            IP -> IP
        end
    catch error:_E -> getdeviceIP(IFList, SubnetsList)
    end.

getNerlSubnets() ->
    {ok, Data} = file:read_file(?SUBNETS_CONFIG_ADDR),
  Lines = string:split(binary_to_list(Data), "\n", all),
  CleanLines = [string:trim(Line) || Line <- Lines],
  Subnets = [Subnet || Subnet <- CleanLines, Subnet =/= [], hd(Subnet) /= $#],
  lists:sort(Subnets).

ip_list_to_str(IpList) ->
  IpIntListAsStr = lists:flatten(io_lib:format("~p", [IpList])),
  IpIntListAsStrRemovedParenthesis = lists:sublist(IpIntListAsStr,2,length(IpIntListAsStr)-2), % [IP] to IP
  IpString = lists:flatten(string:replace(IpIntListAsStrRemovedParenthesis,",",".",all)), % x,x,x,x to x.x.x.x
  IpString.

isAddrInSubnets(_IF_addr, []) -> notFound;
isAddrInSubnets(IF_addr, [Subnet|SubnetsList]) ->
    %convert IF_addr to IP string
    IpList = tuple_to_list(IF_addr),
    IPString = ip_list_to_str(IpList),
    IPMatch = lists:prefix(Subnet, IPString),
    case IPMatch of
        false -> isAddrInSubnets(IF_addr, SubnetsList);
        true -> IPString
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

%% Entities List must not contain ThisRouter
%% NextHop is the next router for all entities that are not connected with ThisRouter
%% Otherwise , NextHop is an entity of ThisRouter
make_routing_table(Ets,EntitiesList,ThisRouter,NerlnetGraph)->
  GenerateTablesFunc = fun(Entity) -> 
    case digraph:get_short_path(NerlnetGraph,ThisRouter,Entity) of
      false -> ok;
      ShortPath -> NextHop = lists:nth(2,ShortPath),
                  {Name , {Host , Port , _DeviceName}} = digraph:vertex(NerlnetGraph,NextHop),
                  ets:insert(Ets,{Entity,{Name,Host,Port}})
    end % case end
  end, % fun end
  lists:foreach(GenerateTablesFunc, EntitiesList),
  {ThisRouter , {RouterHost , RouterPort , _DeviceName}} = digraph:vertex(NerlnetGraph , ThisRouter),
  ets:insert(Ets , {ThisRouter , {ThisRouter , RouterHost , RouterPort}}).
