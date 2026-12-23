%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc Catch-all route ("/[...]") of every Nerlnet dispatcher.
%%%
%%% Replies 404 with {"error": "no_route", "path": Path, "entity": Entity}
%%% and logs a warning, so a mistyped or unsupported action is visible to the
%%% sender instead of being acknowledged with 200.
%%% Dispatch state: [EntityName] (the listener/entity that got the request).
%%% @end
%%% Created : 01. Jan 2021 4:58 AM
%%%-------------------------------------------------------------------
-module(noMatchingRouteHandler).
-author("kapelnik").

-include("../nerl_tools.hrl").

%% API
-export([init/2]).

init(Req0, State) ->
  Path = cowboy_req:path(Req0),
  Method = cowboy_req:method(Req0),
  Entity = entity_name(State),
  ?LOG_WARNING("~p: no route for ~s ~s (from ~p)", [Entity, Method, Path, peer(Req0)]),
  Body = jsx:encode(#{<<"error">> => <<"no_route">>,
                      <<"path">> => Path,
                      <<"entity">> => atom_to_binary(Entity)}),
  %% The request body is not read: cowboy discards it or closes the connection.
  Req = cowboy_req:reply(404, #{<<"content-type">> => <<"application/json">>}, Body, Req0),
  {ok, Req, State}.

entity_name([Name | _]) when is_atom(Name) -> Name;
entity_name(_) -> unknown.

peer(Req) ->
  {IP, _Port} = cowboy_req:peer(Req),
  inet:ntoa(IP).
