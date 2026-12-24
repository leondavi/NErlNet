%%%-------------------------------------------------------------------
%%% @author Tal Kapelnik, Guy Perets, Gal Hilu, Haran Cohen
%%% @copyright (C) 2024, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 02. Jan 2021 4:05 AM
%%%-------------------------------------------------------------------
-module(routingHandler).
-author("kapelnik").
-export([init/2, dispatch/3]).
-include("../nerl_tools.hrl").
-include("../nerlTransport.hrl").

%% handler for routing all messages in the network.
%% Action contains the information about the action performed, and Body contains the information needed for the action

%% State = [Action, RouterPid] or [Action, RouterPid, RouterName]
%% (with the router name, the handler waits for room in the next link before
%% acknowledging: back-pressure towards the sender instead of an unbounded mailbox)
init(Req0, [Action | HandlerState] = State) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0), % all chunks, long period (large weights)
  Code = case dispatch(Action, Body, HandlerState) of
           ok -> 200;
           {error, _} -> 400
         end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, <<" ">>, Req1),
  {ok, Req, State}.

%% @doc K7 dispatch: Body is a legacy router body (term_to_binary of
%% {Dest, {Action, Data}} or {Dests, {Action, Data}}) or a statistics request.
-spec dispatch(atom(), binary(), list()) -> ok | {error, term()}.
dispatch(Action, Body, [RouterPid | Rest]) ->
  case decode(Action, Body) of
    {ok, Term} when Action =:= unicast; Action =:= broadcast ->
      case Rest of
        [RouterName | _] when is_atom(RouterName) ->
          nerlTransport:await_forward_room(RouterName, Term, ?LINK_FORWARD_ADMISSION_MS);
        _ -> ok
      end,
      gen_server:cast(RouterPid, {Action, Term});
    {ok, Term} when Action =:= statistics ->
      gen_server:cast(RouterPid, {statistics, Term});
    {ok, _Term} ->
      gen_server:cast(RouterPid, {bad_message, Action}),
      {error, {unsupported_action, Action}};
    {error, Reason} ->
      ?LOG_ERROR("router dropped a ~p message: ~p", [Action, Reason]),
      gen_server:cast(RouterPid, {bad_message, Action}),
      {error, Reason}
  end.

%% the message body of /unicast and /broadcast stays encoded (forwarded as it is)
decode(Action, Body) when Action =:= unicast; Action =:= broadcast -> nerlTransport:decode_router_body(Body);
decode(_Action, Body) -> nerl_tools:safe_binary_to_term(Body).
