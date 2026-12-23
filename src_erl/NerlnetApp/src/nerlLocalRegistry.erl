%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Entities of this BEAM that can take a message without HTTP.
%%%
%%% The /nerlFrame route of an entity (nerlFrameHandler:route/1) registers its
%%% action table under the entity process: {{pid, Pid}, Actions}. Names are
%%% bound to processes by the entities themselves (nerlTransport:register_entity/2)
%%% or by the deployment once every entity is up (bind/2): {{name, Name}, Pid}.
%%%
%%% Actions: #{ActionBin => {HandlerMod, ActionAtom, HandlerState}}; the local
%%% fast path of nerlTransport calls HandlerMod:dispatch(ActionAtom, Payload,
%%% HandlerState) exactly like nerlFrameHandler does for a frame.
%%% The table (?LOCAL_REGISTRY_ETS) is owned by nerlLinkRegistry.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLocalRegistry).
-author("David Leon").

-include("nerlTransport.hrl").

-export([register_actions/2, bind/2, unbind/1, lookup/1, actions_of/1, clear/0]).

%% @doc Action table of an entity process.
-spec register_actions(pid(), map()) -> ok.
register_actions(Pid, Actions) when is_pid(Pid), is_map(Actions) ->
  catch ets:insert(?LOCAL_REGISTRY_ETS, {{pid, Pid}, Actions}),
  ok.

%% @doc Binds an entity name to its process.
-spec bind(atom(), pid()) -> ok.
bind(Name, Pid) when is_atom(Name), is_pid(Pid) ->
  catch ets:insert(?LOCAL_REGISTRY_ETS, {{name, Name}, Pid}),
  ok.

-spec unbind(atom()) -> ok.
unbind(Name) ->
  catch ets:delete(?LOCAL_REGISTRY_ETS, {name, Name}),
  ok.

%% @doc Action table of a local, living entity: {ok, Actions} | error.
-spec lookup(atom() | binary()) -> {ok, map()} | error.
lookup(Name) when is_binary(Name) ->
  try lookup(binary_to_existing_atom(Name))
  catch error:badarg -> error
  end;
lookup(Name) when is_atom(Name) ->
  try ets:lookup(?LOCAL_REGISTRY_ETS, {name, Name}) of
    [{_, Pid}] ->
      case is_process_alive(Pid) of
        true -> actions_of(Pid);
        false -> error
      end;
    [] -> error
  catch error:badarg -> error
  end.

-spec actions_of(pid()) -> {ok, map()} | error.
actions_of(Pid) ->
  try ets:lookup(?LOCAL_REGISTRY_ETS, {pid, Pid}) of
    [{_, Actions}] -> {ok, Actions};
    [] -> error
  catch error:badarg -> error
  end.

-spec clear() -> ok.
clear() ->
  catch ets:delete_all_objects(?LOCAL_REGISTRY_ETS),
  ok.
