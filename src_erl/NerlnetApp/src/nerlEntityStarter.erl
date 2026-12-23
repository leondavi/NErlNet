%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Supervisor start adapter for Nerlnet entities.
%%%
%%% Entity modules (clientStatem, routerGenserver, sourceStatem,
%%% mainGenserver) export start_link(Args) returning a bare Pid. A supervisor
%%% child start function must return {ok, Pid}; this adapter is the child MFA,
%%% so it runs inside the supervisor process and the entity is linked to the
%%% supervisor (nerlnetEntitiesSup) rather than to whoever deployed it.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlEntityStarter).
-author("David Leon").

-export([start_link/2]).

-spec start_link(module(), term()) -> {ok, pid()} | ignore | {error, term()}.
start_link(Module, Args) ->
  try Module:start_link(Args) of
    Pid when is_pid(Pid) -> {ok, Pid};
    {ok, Pid} when is_pid(Pid) -> {ok, Pid};
    ignore -> ignore;
    {error, Reason} -> {error, Reason};
    Other -> {error, {bad_start_return, Module, Other}}
  catch
    Class:Reason ->
      %% start_link funs badmatch on {error, _}; report it as a child start error
      {error, {entity_start_failed, Module, {Class, Reason}}}
  end.
