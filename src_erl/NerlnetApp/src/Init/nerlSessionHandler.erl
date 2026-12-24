%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Session routes of the initiator listener (port 8484).
%%%
%%% Dispatch state: [Action, InitiatorPid] with Action one of
%%%   send_jsons  - POST /sendJsons: one upload at a time on this node (a
%%%                 second concurrent one gets 409 {"error":"upload_in_progress"});
%%%                 jsonHandler stages the files and hands them to the
%%%                 initiator with the session headers x-nerl-session-id /
%%%                 x-nerl-session-name of this request.
%%%   session_end - POST /session/end[?id=<session id>]
%%%                 200 {"result":"ended","session":{..}}       session ended
%%%                 200 {"result":"no_session","session":{..}}  nothing to end
%%%                 409 {"error":"session_mismatch","current_id":".."}
%%%                 405 for another method, 500 when the teardown failed.
%%%   session     - GET /session: {"state","id","name","started_at",
%%%                 "ended_at","last"} (also "session" of GET /status).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlSessionHandler).
-author("David Leon").

-include("../nerl_tools.hrl").

-export([init/2]).

-define(JSON_HEADERS, #{<<"content-type">> => <<"application/json">>}).
-define(MAX_BODY_BYTES, 65536).
-define(UPLOAD_LOCK, nerl_send_jsons_upload). % registered by the handler that receives an upload

init(Req0, State = [Action, _InitiatorPid]) when Action =:= send_jsons; Action =:= session_end ->
  case nerlAccess:check(Req0) of % control requests (NERLNET_TOKEN, NERLNET_CONTROL_ALLOW)
    ok -> control(Req0, State);
    {deny, Code, Why} ->
      {ok, reply(Code, #{<<"error">> => Why}, Req0), State} % body not read: cowboy discards it or closes
  end;
init(Req0, State = [session, _InitiatorPid]) ->
  Req1 = discard_body(Req0),
  Req = cowboy_req:reply(200, ?JSON_HEADERS, jsx:encode(nerlnetInitiator:session_json()), Req1),
  {ok, Req, State}.

control(Req0, [send_jsons, InitiatorPid]) ->
  Meta = nerlnetInitiator:session_meta(cowboy_req:header(<<"x-nerl-session-id">>, Req0),
                                       cowboy_req:header(<<"x-nerl-session-name">>, Req0)),
  %% the registered name is the lock: atomic, and released when this process ends
  case catch register(?UPLOAD_LOCK, self()) of
    true ->
      try jsonHandler:init(Req0, [InitiatorPid, Meta]) of
        {ok, Req, _} -> {ok, Req, [send_jsons, InitiatorPid]}
      after
        catch unregister(?UPLOAD_LOCK)
      end;
    _ ->
      ?LOG_WARNING("/sendJsons refused: another upload is in progress on this device", []),
      {ok, reply(409, #{<<"error">> => <<"upload_in_progress">>,
                        <<"message">> => <<"another /sendJsons upload is in progress on this device; retry when it ends">>},
                 Req0), [send_jsons, InitiatorPid]}
  end;
control(Req0, State = [session_end, _InitiatorPid]) ->
  Req1 = discard_body(Req0),
  Req = case cowboy_req:method(Req1) of
          <<"POST">> -> end_session(Req1);
          _ -> cowboy_req:reply(405, #{<<"content-type">> => <<"application/json">>, <<"allow">> => <<"POST">>},
                                jsx:encode(#{<<"error">> => <<"method_not_allowed">>}), Req1)
        end,
  {ok, Req, State}.

end_session(Req) ->
  Expected = case lists:keyfind(<<"id">>, 1, cowboy_req:parse_qs(Req)) of
               {_, Id} when is_binary(Id), Id =/= <<>> -> Id;
               _ -> undefined
             end,
  case nerlnetInitiator:end_session(Expected) of
    {ok, Result, Session} ->
      reply(200, #{<<"result">> => atom_to_binary(Result), <<"session">> => Session}, Req);
    {error, {session_mismatch, CurrentId}} ->
      reply(409, #{<<"error">> => <<"session_mismatch">>, <<"current_id">> => CurrentId,
                   <<"requested_id">> => Expected}, Req);
    {error, Reason} ->
      ?LOG_ERROR("Session end request failed: ~p", [Reason]),
      reply(500, #{<<"error">> => <<"session_end_failed">>,
                   <<"reason">> => iolist_to_binary(io_lib:format("~0p", [Reason]))}, Req)
  end.

reply(Code, Map, Req) ->
  cowboy_req:reply(Code, ?JSON_HEADERS, jsx:encode(Map), Req).

discard_body(Req0) ->
  case cowboy_req:has_body(Req0) of
    false -> Req0;
    true ->
      case cowboy_req:read_body(Req0, #{length => ?MAX_BODY_BYTES}) of
        {ok, _Body, Req} -> Req;
        {more, _Partial, Req} -> Req
      end
  end.
