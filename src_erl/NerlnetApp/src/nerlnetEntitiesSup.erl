%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Supervisor of the Nerlnet entities of this device.
%%%
%%% Children are the entity processes created by nerlnetDeploy from the
%%% distributed configuration (clients, routers, sources, main server).
%%% Strategy one_for_one with temporary children: an entity that crashes is
%%% not restarted (its state belongs to the running experiment), but the crash
%%% is logged by the supervisor and the remaining entities keep running.
%%% nerlnetInitiator empties this supervisor on /reset.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlnetEntitiesSup).
-author("David Leon").

-behaviour(supervisor).

-include("nerlnetApp.hrl").

-export([start_link/0, start_entity/3, stop_all/0, which_entities/0]).
-export([init/1]).

-define(SERVER, ?MODULE).

start_link() ->
  supervisor:start_link({local, ?SERVER}, ?MODULE, []).

%% @doc Starts entity Name with Module:start_link(Args) under this supervisor.
-spec start_entity(atom(), module(), term()) -> {ok, pid()} | {error, term()}.
start_entity(Name, Module, Args) ->
  ChildSpec = #{id => {Module, Name},
                start => {nerlEntityStarter, start_link, [Module, Args]},
                restart => temporary,
                shutdown => ?ENTITY_SHUTDOWN_MS,
                type => worker,
                modules => [Module]},
  case supervisor:start_child(?SERVER, ChildSpec) of
    {ok, Pid} -> {ok, Pid};
    {ok, Pid, _Info} -> {ok, Pid};
    {error, Reason} -> {error, Reason}
  end.

%% @doc Terminates every entity (temporary children are removed on termination).
-spec stop_all() -> ok.
stop_all() ->
  case whereis(?SERVER) of
    undefined -> ok;
    _ ->
      lists:foreach(fun({Id, _Pid, _Type, _Mods}) ->
                        _ = supervisor:terminate_child(?SERVER, Id),
                        _ = supervisor:delete_child(?SERVER, Id) % no-op for temporary children
                    end, supervisor:which_children(?SERVER)),
      ok
  end.

-spec which_entities() -> [{term(), pid() | undefined}].
which_entities() ->
  case whereis(?SERVER) of
    undefined -> [];
    _ -> [{Id, Pid} || {Id, Pid, _Type, _Mods} <- supervisor:which_children(?SERVER)]
  end.

init([]) ->
  SupFlags = #{strategy => one_for_one,
               intensity => ?ENTITIES_SUP_INTENSITY,
               period => ?ENTITIES_SUP_PERIOD_SEC},
  {ok, {SupFlags, []}}.
