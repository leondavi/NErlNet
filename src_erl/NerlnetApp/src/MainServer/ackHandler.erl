%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2020, Nerlnet
%%% @doc Acks received by the main server (sources, clients, devices).
%%%
%%% init/2 reads the whole body, dispatch/3 forwards it to mainGenserver
%%% (200 on success, 400 for an unknown action or a malformed body).
%%% @end
%%% Created : 31. Dec 2020 4:41 AM
%%%-------------------------------------------------------------------
-module(ackHandler).
-author("kapelnik").
-behavior(application).

-include("../nerl_tools.hrl").

-export([init/2, dispatch/3, start/2, stop/1]).

init(Req0, State = [Who, MainGenserverPid]) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0), % no 8 MB truncation
  Code = case dispatch(Who, Body, State) of
           ok -> 200;
           {error, Reason} ->
             ?LOG_WARNING("Main server ack ~p rejected: ~p", [Who, Reason]),
             400
         end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, reply_body(Code), Req1),
  {ok, Req, MainGenserverPid}.

-spec dispatch(atom(), binary(), list()) -> ok | {error, term()}.
dispatch(dataReady, Body, State) -> cast_if_entity(sourceAckDataReady, Body, State); % source data is ready
dispatch(sourceDone, Body, State) -> cast_if_entity(sourceDone, Body, State);        % source finished casting
dispatch(clientAck, Body, State) -> cast_if_entity(clientAck, Body, State);          % client received message (new state)
dispatch(jsonReceived, Body, [_Who, Pid]) ->                                         % a device got the jsons and is ready
  %% body: term_to_binary({DeviceName, NumberOfOtherDevices}) (nerlnetDeploy)
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {_DeviceName, NumOfOtherDevices}} when is_integer(NumOfOtherDevices), NumOfOtherDevices >= 0 ->
      gen_server:cast(Pid, {jsonReceived, Body});
    _ -> {error, {bad_body, jsonReceived}}
  end;
%% Sent by apiServers that receive an ack without the protocol v2 header (acks of
%% this main server are direct, nothing waits for a validation any more).
dispatch(apiserver_ack_validation, _Body, _State) -> ok;
dispatch(Other, _Body, _State) -> {error, {unknown_ack, Other}}.

%% Acks of the entities carry term_to_binary(EntityName). mainGenserver decodes
%% the body again with binary_to_term/2 and would crash on a malformed one, so
%% only bodies that decode (safe: no new atoms) to an atom are forwarded.
cast_if_entity(Tag, Body, [_Who, Pid]) ->
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, EntityName} when is_atom(EntityName) -> gen_server:cast(Pid, {Tag, Body});
    _ -> {error, {bad_body, Tag}}
  end.

reply_body(200) -> <<"OK">>;
reply_body(_) -> <<"Bad request">>.

start(_StartType, _StartArgs) ->
  erlang:error(not_implemented).

stop(_State) ->
  erlang:error(not_implemented).
