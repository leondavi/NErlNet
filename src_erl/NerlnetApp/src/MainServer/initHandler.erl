%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc /updateCSV of the main server: the data of a source piece.
%%%
%%% v2 (?v=2): the fields travel in the query string
%%%   /updateCSV?v=2&index=&total=&source=&workers=w1,w2&phase=&batches=&type=
%%%   and the body is zlib(csv); it is forwarded to the source unchanged.
%%% v1: body zlib("index#total#source#workers#phase#batches#type#csv"); the
%%%   header is split from the binary (no list conversion of the data).
%%% index/total/batches must be integers and source an existing entity name.
%%% The v1 body is inflated with a size bound (?V1_MAX_INFLATED_BYTES,
%%% nerl_tools:bounded_inflate/2): a small remote body cannot expand into
%%% gigabytes (zip bomb).
%%% Replies 200 when the piece was handed to mainGenserver, 409 while the
%%% sources are casting (mainGenserver:busy/2: the piece would be dropped and the
%%% apiServer would wait for update_csv_done), 400 otherwise.
%%% @end
%%% Created : 02. Jan 2021 4:05 AM
%%%-------------------------------------------------------------------
-module(initHandler).
-author("kapelnik").
-export([init/2, dispatch/3, dispatch_v2/3, parse_v1/1, parse_v1/2, parse_v2/2, start/2, stop/1]).
-behaviour(application).
-include("../nerl_tools.hrl").
-include("mainServerDefs.hrl").

%% max size of an inflated v1 body (header + csv of one source piece)
-define(V1_MAX_INFLATED_BYTES, ?CSV_PIECE_MAX_INFLATED_BYTES).

%% {Index, TotalSources, SourceName, WorkersStr, Phase, NumOfBatches, NerlTensorType} - strings
-type csv_fields() :: {string(), string(), string(), string(), string(), string(), string()}.

init(Req0, State = [MainGenServerPid]) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0), % whole body ({more, ...} chunks, long period)
  Qs = cowboy_req:parse_qs(Req1),
  Result = case proplists:get_value(<<"v">>, Qs) of
             ?UPDATE_CSV_V2 -> dispatch_v2(Qs, Body, State);
             _ -> dispatch(updateCSV, Body, State)
           end,
  {Code, ReplyBody} = case Result of
                        ok -> {200, <<"OK">>};
                        {error, {busy, Why}} ->
                          ?LOG_ERROR("updateCSV refused: ~s", [Why]),
                          {409, <<"Busy: main server refused the request, ", Why/binary>>};
                        {error, Reason} ->
                          ?LOG_ERROR("updateCSV rejected: ~p", [Reason]),
                          {400, <<"Bad request">>}
                      end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, ReplyBody, Req1),
  {ok, Req, MainGenServerPid}.

%% @doc v1 body.
-spec dispatch(atom(), binary(), list()) -> ok | {error, term()}.
dispatch(updateCSV, Body, [MainGenServerPid]) ->
  case parse_v1(Body) of
    {ok, Fields, Csv} -> cast_init_csv(MainGenServerPid, Fields, zlib:compress(Csv));
    Error -> Error
  end;
dispatch(Other, _Body, _State) ->
  {error, {unknown_action, Other}}.

%% @doc v2: query string fields, body zlib(csv) forwarded as is.
-spec dispatch_v2([{binary(), binary() | true}], binary(), list()) -> ok | {error, term()}.
dispatch_v2(Qs, Body, [MainGenServerPid]) ->
  case parse_v2(Qs, Body) of
    {ok, Fields} -> cast_init_csv(MainGenServerPid, Fields, Body);
    Error -> Error
  end.

cast_init_csv(Pid, Fields = {Index, TotalSources, SourceName, WorkersStr, Phase, NumOfBatches, NerlTensorType}, DataCompressed) ->
  case validate_fields(Fields) of
    ok ->
      case mainGenserver:busy(update_csv, mainGenserver:control_status(Pid)) of
        {busy, Why} -> {error, {busy, Why}};
        false -> gen_server:cast(Pid, {initCSV, Index, TotalSources, SourceName, WorkersStr, Phase, NumOfBatches, NerlTensorType, DataCompressed})
      end;
    Error -> Error
  end.

%% mainGenserver counts the sources with the integer value of total
%% (string:to_integer: a bad value would leave the apiServer waiting for
%% update_csv_done forever) and makes an atom of the source name
%% (list_to_atom of remote input): reject such pieces here with 400.
validate_fields({Index, TotalSources, SourceName, _WorkersStr, _Phase, NumOfBatches, _NerlTensorType}) ->
  Checks = [{index, is_integer_at_least(Index, 1)},
            {total, is_integer_at_least(TotalSources, 1)},
            {batches, is_integer_at_least(NumOfBatches, 0)},
            {source, is_existing_atom(SourceName)}],
  case [Field || {Field, false} <- Checks] of
    [] -> ok;
    Bad -> {error, {bad_fields, Bad}}
  end.

is_integer_at_least(Str, Min) ->
  try list_to_integer(Str) of
    N -> N >= Min
  catch error:badarg -> false
  end.

is_existing_atom(Str) ->
  try list_to_existing_atom(Str) of
    _ -> true
  catch error:badarg -> false
  end.

%% @doc Splits a v1 body: the 7 header fields (strings) and the csv (binary).
-spec parse_v1(binary()) -> {ok, csv_fields(), binary()} | {error, term()}.
parse_v1(Body) -> parse_v1(Body, ?V1_MAX_INFLATED_BYTES).

%% @doc parse_v1/1 with the max inflated size MaxBytes.
-spec parse_v1(binary(), pos_integer()) -> {ok, csv_fields(), binary()} | {error, term()}.
parse_v1(Body, MaxBytes) ->
  case nerl_tools:bounded_inflate(Body, MaxBytes) of
    {ok, Decoded} -> split_v1(Decoded, ?UPDATE_CSV_V1_HEADER_FIELDS, []);
    {error, too_large} -> {error, {inflated_body_too_large, MaxBytes}};
    {error, {bad_zlib, Reason}} -> {error, {bad_zlib_body, Reason}}
  end.

split_v1(Rest, 0, Acc) ->
  [Index, Total, Source, Workers, Phase, Batches, Type] = lists:reverse(Acc),
  {ok, {Index, Total, Source, Workers, Phase, Batches, Type}, Rest};
split_v1(Bin, N, Acc) ->
  case binary:split(Bin, ?UPDATE_CSV_SEPARATOR) of
    [Field, Rest] -> split_v1(Rest, N - 1, [binary_to_list(Field) | Acc]);
    [_NoSeparator] -> {error, {bad_v1_header, ?UPDATE_CSV_V1_HEADER_FIELDS - N}}
  end.

%% @doc Fields of a v2 query string; the compressed body must not be empty.
-spec parse_v2([{binary(), binary() | true}], binary()) -> {ok, csv_fields()} | {error, term()}.
parse_v2(_Qs, <<>>) -> {error, empty_body};
parse_v2(Qs, _Body) ->
  Keys = [<<"index">>, <<"total">>, <<"source">>, <<"workers">>, <<"phase">>, <<"batches">>, <<"type">>],
  Values = [proplists:get_value(Key, Qs) || Key <- Keys],
  case [Key || {Key, Value} <- lists:zip(Keys, Values), not is_binary(Value) orelse Value =:= <<>>] of
    [] ->
      [Index, Total, Source, Workers, Phase, Batches, Type] = [binary_to_list(V) || V <- Values],
      {ok, {Index, Total, Source, Workers, Phase, Batches, Type}};
    Missing -> {error, {missing_query_fields, Missing}}
  end.

start(_StartType, _StartArgs) ->
  erlang:error(not_implemented).

stop(_State) ->
  erlang:error(not_implemented).
