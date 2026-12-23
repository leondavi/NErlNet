%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Supervisor of the Nerlnet transport.
%%%
%%% nerlTransportSup (rest_for_one)
%%%   nerlLinkRegistry       transport ETS tables, link creation
%%%   nerlFrameReassembler   chunk reassembly table and timeout sweeps
%%%   nerl_link_sender_sup   simple_one_for_one of nerlLinkSender (temporary:
%%%                          a crashed link is recreated on the next send)
%%% The same module implements both supervisors (init(top) / init(links)).
%%% Started by nerlnetApp_sup before the entities, or on demand by
%%% nerlTransport:ensure_started/0 when the transport is used outside the
%%% application (tests, benchmark).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTransportSup).
-author("David Leon").

-behaviour(supervisor).

-include("nerlTransport.hrl").

-export([start_link/0, start/0, start_link_sender/1, stop_link_sender/1]).
-export([init/1]).

-define(SERVER, ?MODULE).
-define(LINKS_SUP, nerl_link_sender_sup).

%% A transport started on demand before the application (start/0, tests) is
%% replaced by one supervised by the caller.
start_link() ->
  case whereis(?SERVER) of
    undefined -> ok;
    Running -> catch gen_server:stop(Running, shutdown, 5000)
  end,
  supervisor:start_link({local, ?SERVER}, ?MODULE, top).

%% @doc Starts the transport without linking it to the caller.
-spec start() -> {ok, pid()} | {error, term()}.
start() ->
  Caller = self(),
  Ref = make_ref(),
  %% started from a helper process that unlinks, so the transport outlives the caller
  {Helper, MonRef} = spawn_monitor(fun() ->
                                       Result = supervisor:start_link({local, ?SERVER}, ?MODULE, top),
                                       case Result of
                                         {ok, Pid} -> unlink(Pid);
                                         _ -> ok
                                       end,
                                       Caller ! {Ref, Result}
                                   end),
  receive
    {Ref, Result} ->
      erlang:demonitor(MonRef, [flush]),
      Result;
    {'DOWN', MonRef, process, Helper, Reason} -> {error, Reason}
  end.

start_link_sender(Opts) ->
  supervisor:start_child(?LINKS_SUP, [Opts]).

stop_link_sender(Pid) ->
  supervisor:terminate_child(?LINKS_SUP, Pid).

init(top) ->
  SupFlags = #{strategy => rest_for_one, intensity => 10, period => 10},
  Children = [#{id => nerlLinkRegistry,
                start => {nerlLinkRegistry, start_link, []},
                restart => permanent, shutdown => 5000, type => worker,
                modules => [nerlLinkRegistry]},
              #{id => nerlFrameReassembler,
                start => {nerlFrameReassembler, start_link, []},
                restart => permanent, shutdown => 5000, type => worker,
                modules => [nerlFrameReassembler]},
              #{id => ?LINKS_SUP,
                start => {supervisor, start_link, [{local, ?LINKS_SUP}, ?MODULE, links]},
                restart => permanent, shutdown => infinity, type => supervisor,
                modules => [?MODULE]}],
  {ok, {SupFlags, Children}};
init(links) ->
  SupFlags = #{strategy => simple_one_for_one, intensity => 50, period => 10},
  Child = #{id => nerlLinkSender,
            start => {nerlLinkSender, start_link, []},
            restart => temporary, shutdown => ?LINK_SHUTDOWN_MS, type => worker,
            modules => [nerlLinkSender]},
  {ok, {SupFlags, [Child]}}.
