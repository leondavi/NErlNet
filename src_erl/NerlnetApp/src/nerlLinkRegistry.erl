%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Registry of the transport: owner of the transport ETS tables and
%%% creator of link senders.
%%%
%%% ?TRANSPORT_ETS (public, read concurrency) holds
%%%   {config, Map}                         transport settings (nerlTransport:configure/1)
%%%   {{link, Key}, #link_ref{}}            link senders, Key = {Origin, Host, Port}
%%%   {{entity, Name}, Map}                 graph / stats ETS of local entities
%%%   {routing_tables, Tables}              nerlRouting:compute/1 tables of the deployment
%%%   {{route, From, Dest}, NextHop}        next hop cache ({Name, Host, Port} | no_route)
%%%   {{fast_ok, From, Dest}, Boolean}      no emulated link on the forwarding path (fast path)
%%%   {{peer, Host, Port}, Name}            entity listening on Host:Port
%%%   {{counter, Name}, N}                  transport counters
%%%   {{deliverer, Entity}, Pid}            in-order local delivery of frames
%%% ?LOCAL_REGISTRY_ETS belongs to nerlLocalRegistry (same owner).
%%%
%%% Lookups never go through this process; only link creation does, so two
%%% senders racing for a new link get the same link sender.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLinkRegistry).
-author("David Leon").

-behaviour(gen_server).

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").

-export([start_link/0, ensure_link/2, lookup_link/1, links/0, stop_links/0, deliverer/1, atomics_ref/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(SERVER, ?MODULE).

start_link() ->
  gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

%% @doc Link sender of Key, started with Opts when it does not exist yet.
%% Opts: host, port, peer, limits, stats_ets, wire, max_chunk, pipelining,
%% link_props, seed, qos (router qos of the origin), failover.
-spec ensure_link(term(), map()) -> {ok, #link_ref{}} | {error, term()}.
ensure_link(Key, Opts) ->
  case lookup_link(Key) of
    {ok, Ref} -> {ok, Ref};
    error -> gen_server:call(?SERVER, {ensure_link, Key, Opts}, infinity)
  end.

-spec lookup_link(term()) -> {ok, #link_ref{}} | error.
lookup_link(Key) ->
  case ets:lookup(?TRANSPORT_ETS, {link, Key}) of
    [{_, Ref}] -> {ok, Ref};
    [] -> error
  end.

-spec links() -> [#link_ref{}].
links() ->
  [Ref || {{link, _}, Ref} <- ets:tab2list(?TRANSPORT_ETS)].

%% @doc Deliverer process of a local entity (see nerlFrameHandler), started on demand.
-spec deliverer(atom() | undefined) -> {ok, pid()} | {error, term()}.
deliverer(Entity) ->
  case ets:lookup(?TRANSPORT_ETS, {deliverer, Entity}) of
    [{_, Pid}] -> {ok, Pid};
    [] ->
      try gen_server:call(?SERVER, {deliverer, Entity}, infinity)
      catch exit:Reason -> {error, Reason}
      end
  end.

%% @doc Stops every link sender (queued messages are discarded).
-spec stop_links() -> ok.
stop_links() -> gen_server:call(?SERVER, stop_links, infinity).

%% @doc Transport atomics (frame message ids, fast path deliveries, see
%% nerlTransport.hrl), created once per BEAM.
-spec atomics_ref() -> atomics:atomics_ref().
atomics_ref() ->
  case persistent_term:get(?TRANSPORT_ATOMICS_KEY, undefined) of
    undefined -> gen_server:call(?SERVER, atomics_ref, infinity);
    Ref -> Ref
  end.

init([]) ->
  process_flag(trap_exit, true),
  _ = new_atomics_ref(),
  ets:new(?TRANSPORT_ETS, [named_table, public, set, {read_concurrency, true}, {write_concurrency, true}]),
  ets:new(?LOCAL_REGISTRY_ETS, [named_table, public, set, {read_concurrency, true}]),
  %% reset_at: time of the last stop_links (nerlTransport:reset/0)
  {ok, #{monitors => #{}, reset_at => undefined}}.

handle_call({ensure_link, Key, Opts}, _From, State = #{monitors := Mons}) ->
  case lookup_link(Key) of
    {ok, Ref} -> {reply, {ok, Ref}, State};
    error when is_integer(map_get(reset_at, State)), is_integer(map_get(configured_at, Opts)),
               map_get(configured_at, Opts) < map_get(reset_at, State) ->
      %% asked with the configuration of a deployment reset since: the link
      %% would outlive the reset and serve the next deployment
      {reply, {error, stale_configuration}, State};
    error ->
      Counters = counters:new(2 * ?NUM_CLASSES, []),
      Peer = maps:get(peer, Opts),
      LinkOpts = Opts#{key => Key, counters => Counters},
      case nerlTransportSup:start_link_sender(LinkOpts) of
        {ok, Pid} ->
          Ref = #link_ref{key = Key, pid = Pid, peer = Peer, counters = Counters,
                          limits = maps:get(limits, Opts), stats_ets = maps:get(stats_ets, Opts, undefined),
                          dropped_key = nerlLinkSender:stat_key(Peer, dropped_queue),
                          head_drop = nerlLinkSender:head_drop(maps:get(qos, Opts, undefined))},
          ets:insert(?TRANSPORT_ETS, {{link, Key}, Ref}),
          MonRef = erlang:monitor(process, Pid),
          {reply, {ok, Ref}, State#{monitors => Mons#{MonRef => Key}}};
        {error, Reason} ->
          ?LOG_ERROR("could not start link sender ~p: ~p", [Key, Reason]),
          {reply, {error, Reason}, State}
      end
  end;
handle_call({deliverer, Entity}, _From, State = #{monitors := Mons}) ->
  case ets:lookup(?TRANSPORT_ETS, {deliverer, Entity}) of
    [{_, Pid}] -> {reply, {ok, Pid}, State};
    [] ->
      %% linked: a registry restart (new, empty transport table) takes its deliverers with it
      %% instead of leaving them waiting forever next to the new ones (exits are trapped here)
      Pid = proc_lib:spawn_link(nerlFrameHandler, deliverer_loop, []),
      ets:insert(?TRANSPORT_ETS, {{deliverer, Entity}, Pid}),
      MonRef = erlang:monitor(process, Pid),
      {reply, {ok, Pid}, State#{monitors => Mons#{MonRef => {deliverer, Entity}}}}
  end;
handle_call(stop_links, _From, State = #{monitors := Mons}) ->
  lists:foreach(fun(#link_ref{key = Key, pid = Pid}) ->
                    ets:delete(?TRANSPORT_ETS, {link, Key}),
                    catch nerlTransportSup:stop_link_sender(Pid)
                end, links()),
  lists:foreach(fun({Key, Pid}) -> ets:delete(?TRANSPORT_ETS, Key), Pid ! stop end,
                ets:match_object(?TRANSPORT_ETS, {{deliverer, '_'}, '_'})),
  [erlang:demonitor(M, [flush]) || M <- maps:keys(Mons)],
  {reply, ok, State#{monitors => #{}, reset_at => erlang:monotonic_time(millisecond)}};
handle_call(atomics_ref, _From, State) ->
  {reply, new_atomics_ref(), State};
handle_call(_Req, _From, State) ->
  {reply, {error, unknown_call}, State}.

handle_cast(_Msg, State) -> {noreply, State}.

handle_info({'DOWN', MonRef, process, Pid, Reason}, State = #{monitors := Mons}) ->
  case maps:take(MonRef, Mons) of
    {{deliverer, Entity}, Mons2} ->
      ets:match_delete(?TRANSPORT_ETS, {{deliverer, Entity}, Pid}),
      Reason =:= normal orelse ?LOG_WARNING("frame deliverer of ~p exited: ~p", [Entity, Reason]),
      {noreply, State#{monitors => Mons2}};
    {Key, Mons2} ->
      %% only remove the entry if it still points at the dead process
      case lookup_link(Key) of
        {ok, #link_ref{pid = Pid}} -> ets:delete(?TRANSPORT_ETS, {link, Key});
        _ -> ok
      end,
      Reason =:= normal orelse Reason =:= shutdown orelse
        ?LOG_WARNING("link sender ~p exited: ~p", [Key, Reason]),
      {noreply, State#{monitors => Mons2}};
    error -> {noreply, State}
  end;
handle_info(_Info, State) -> {noreply, State}.

terminate(_Reason, _State) -> ok.

new_atomics_ref() ->
  case persistent_term:get(?TRANSPORT_ATOMICS_KEY, undefined) of
    undefined ->
      Ref = atomics:new(?TRANSPORT_ATOMICS, [{signed, false}]),
      persistent_term:put(?TRANSPORT_ATOMICS_KEY, Ref),
      Ref;
    Ref -> Ref
  end.
