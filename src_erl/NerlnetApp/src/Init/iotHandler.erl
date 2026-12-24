%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc Device management handler of the initiator listener (port 8484).
%%%
%%% Dispatch state: [Action, InitiatorPid] with Action one of
%%%   isNerlnetDevice - discovery: lets the python side broadcast on the subnet
%%%                     and find every Nerlnet device. Reply (text/plain):
%%%                     nerlnet_available#host_name#"IP"
%%%   reset           - nerlnetInitiator:reset/0, reply {"state": ..., "version": ...}
%%%   restart         - legacy alias of reset (used to restart the OS service)
%%%   status          - GET /status, reply {"state": ..., "version": ...}
%%%
%%% From python:
%%%   requests.post('http://<device>:8484/isNerlnetDevice', data='')
%%%   requests.get('http://<device>:8484/status').json()
%%% From erlang (debug):
%%%   httpc:request(post,{"http://localhost:8484/isNerlnetDevice", [],"application/x-www-form-urlencoded",[]}, [], []).
%%% @end
%%% Created : 01. Jan 2021 4:58 AM
%%%-------------------------------------------------------------------
-module(iotHandler).
-author("kapelnik").

-include("../nerl_tools.hrl").

%% API
-export([init/2]).

-define(JSON_HEADERS, #{<<"content-type">> => <<"application/json">>}).
-define(TEXT_HEADERS, #{<<"content-type">> => <<"text/plain">>}).
-define(MAX_BODY_BYTES, 65536). % management requests carry no meaningful body

init(Req0, State = [Action, _InitiatorPid]) when Action =:= reset; Action =:= restart ->
  case nerlAccess:check(Req0) of % control requests (NERLNET_TOKEN, NERLNET_CONTROL_ALLOW)
    ok -> {ok, handle(Action, discard_body(Req0)), State};
    {deny, Code, Why} ->
      {ok, cowboy_req:reply(Code, ?JSON_HEADERS, jsx:encode(#{<<"error">> => Why}), Req0), State}
  end;
init(Req0, State = [Action, _InitiatorPid]) ->
  Req1 = discard_body(Req0),
  Req = handle(Action, Req1),
  {ok, Req, State}.

handle(isNerlnetDevice, Req) ->
  Reply = io_lib:format("nerlnet_available#host_name#~p", [device_ip()]),
  cowboy_req:reply(200, ?TEXT_HEADERS, Reply, Req);
handle(restart, Req) ->
  handle(reset, Req);
handle(reset, Req) ->
  case nerlnetInitiator:reset() of
    ok ->
      cowboy_req:reply(200, ?JSON_HEADERS, nerlnetInitiator:status_json(), Req);
    {error, Reason} ->
      ?LOG_ERROR("Reset request failed: ~p", [Reason]),
      Body = jsx:encode(#{<<"error">> => <<"reset_failed">>,
                          <<"reason">> => iolist_to_binary(io_lib:format("~0p", [Reason]))}),
      cowboy_req:reply(500, ?JSON_HEADERS, Body, Req)
  end;
handle(status, Req) ->
  cowboy_req:reply(200, ?JSON_HEADERS, nerlnetInitiator:status_json(), Req).

%% The initiator knows the device IP; fall back to resolving it.
device_ip() ->
  case nerlnetInitiator:device_ip() of
    undefined ->
      case nerl_tools:device_ip() of
        {ok, IP, _Source} -> IP;
        {error, _Reason} -> undefined
      end;
    IP -> IP
  end.

discard_body(Req0) ->
  case cowboy_req:has_body(Req0) of
    false -> Req0;
    true ->
      case cowboy_req:read_body(Req0, #{length => ?MAX_BODY_BYTES}) of
        {ok, _Body, Req} -> Req;
        {more, _Partial, Req} -> Req % oversized management body: ignore the rest
      end
  end.
