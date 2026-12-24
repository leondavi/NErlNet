%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc Router entity: forwards legacy /unicast and /broadcast messages.
%%%
%%% The next hop of every destination comes from nerlTransport:route/2: the
%%% routing tables of the deployment (nerlRouting: router policy 0 shortest
%%% path or 1 ECMP, link costs, static routes) or, without them, the shortest
%%% path of the communication graph. Frames (/nerlFrame) are forwarded by
%%% nerlFrameHandler with the same next hops; this process is not involved.
%%% Stats: router.policy (effective policy), router.forwarded, router.no_route
%%% and route.<dest>.<hop> (counted in this process, added to the stats ETS
%%% before the stats are sent; the frame path uses
%%% nerlTransport:note_forwarded/3); with failover
%%% on: router.failover_coverage_pct, router.detours, router.detour_dropped
%%% (nerlDetour, nerlLinkSender).
%%% @end
%%% Created : 27. Apr 2021 11:05 AM
%%%-------------------------------------------------------------------
-module(routerGenserver).
-author("kapelnik").

-behaviour(gen_server).

-include("../nerl_tools.hrl").

%% API
-export([start_link/1]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2,
  code_change/3]).

-define(SERVER, ?MODULE).
-define(UNICAST_ACTION_ATOM, unicast).

-record(router_genserver_state, {myName, nerlnetGraph, msgCounter = 0}).
%%%===================================================================
%%% API
%%%===================================================================

%% @doc Spawns the server and registers the local name (unique)
-spec(start_link(args) ->
  {ok, Pid :: pid()} | ignore | {error, Reason :: term()}).

start_link({MyName, Policy ,NerlnetGraph}) ->
  {ok,Pid} = gen_server:start_link({local, MyName}, ?MODULE, {MyName, Policy ,NerlnetGraph}, []),
  Pid.

%%%===================================================================
%%% gen_server callbacks
%%%===================================================================

%% Policy: the policy code of the DC router entry; the effective policy is the
%% one of the routing tables (an unknown code runs as 0)
init({MyName , Policy , NerlnetGraph}) ->
  nerl_tools:setup_logger(?MODULE),
  nerl_tools:preload_protocol_modules(), % atoms of forwarded messages must exist ([safe] decoding)
  inets:start(),
  ?LOG_NOTICE("Router ~p is connected to: ~p~n",[MyName, [digraph:vertex(NerlnetGraph,Vertex) || Vertex <- digraph:out_neighbours(NerlnetGraph,MyName)]]),
  put(nerlnetGraph, NerlnetGraph),
  put(myName, MyName),
  RouterStatsEts = stats:generate_stats_ets(),
  put(router_stats_ets, RouterStatsEts),
  {EffectivePolicy, FailoverStats} =
    case nerlTransport:routing() of
      undefined -> {0, []};
      Tables = #{router_options := Options, coverage := Coverage} ->
        ?LOG_NOTICE("Router ~p (policy ~p in the DC):~n~ts", [MyName, Policy, nerlRouting:describe(Tables, MyName)]),
        FS = case maps:find(MyName, Options) of
               {ok, #{failover := true}} ->
                 [{'router.failover_coverage_pct', maps:get(pct, maps:get(MyName, Coverage))},
                  {'router.detours', 0}, {'router.detour_dropped', 0}];
               _ -> []
             end,
        {nerlRouting:policy(Tables, MyName), FS}
    end,
  ets:insert(RouterStatsEts, [{'router.policy', EffectivePolicy}, {'router.forwarded', 0}, {'router.no_route', 0}
                              | FailoverStats]),
  %% messages leave through the link senders of this router (nerlTransport):
  %% this process only routes and queues, it never waits for HTTP
  nerlTransport:register_entity(MyName, #{graph => NerlnetGraph, stats_ets => RouterStatsEts}),
  nerlTransport:set_origin(MyName),
  %% messages forwarded by this process are counted here and added to the
  %% stats ETS before the stats are sent (no ETS update per message)
  put(fwd_count, 0),
  put(route_counts, #{}),
  put(route_stats_on, nerlTransport:entity_route_stats(MyName)),
  {ok, #router_genserver_state{msgCounter = 1, myName = MyName, nerlnetGraph = NerlnetGraph}}.

handle_cast(Msg = {statistics , _Body} , State) ->
  RouterStatsEts = get(router_stats_ets),
  stats:count_received(RouterStatsEts, Msg),
  send_statistics(RouterStatsEts),
  {noreply , State};

handle_cast(Msg = {unicast,{Dest, {Action, Data}}}, State = #router_genserver_state{msgCounter = MsgCounter}) ->
  RouterStatsEts = get(router_stats_ets),
  stats:count_received(RouterStatsEts, Msg),
  DestAtom = dest_atom(Dest),
  MyName = get(myName),
  case DestAtom of
    MyName -> handle_own_message(Action, Data);
    _ ->
      case route(DestAtom) of
        undefined -> drop_unknown_destination(Dest, RouterStatsEts);
        NextHop -> forward(NextHop, [DestAtom], Action, Data, RouterStatsEts, true)
      end
  end,
  {noreply, State#router_genserver_state{msgCounter = MsgCounter+1}};

handle_cast(Msg = {broadcast,{DestList, {Action, Data}}}, State) when is_list(DestList) ->
  RouterStatsEts = get(router_stats_ets),
  stats:count_received(RouterStatsEts, Msg),
  %% next hop => destinations through it (unknown destinations are dropped and counted)
  MyName = get(myName),
  MapFunc = fun(Dest, Acc) ->
    DestAtom = dest_atom(Dest),
    case DestAtom =:= MyName orelse route(DestAtom) of
      true -> handle_own_message(Action, Data), Acc;
      undefined -> drop_unknown_destination(Dest, RouterStatsEts), Acc;
      NextHop -> maps:update_with(NextHop, fun(Dests) -> Dests ++ [DestAtom] end, [DestAtom], Acc)
    end
  end,
  NextHopMap = lists:foldl(MapFunc, #{}, DestList),
  maps:foreach(fun(NextHop, Dests) -> forward(NextHop, Dests, Action, Data, RouterStatsEts, true) end, NextHopMap),
  {noreply, State};

handle_cast({bad_message, _Action}, State) ->
  stats:increment_bad_messages(get(router_stats_ets)),
  {noreply, State};

handle_cast(_Request, State) ->
  ?LOG_ERROR("Unrecognized handle cast message! only unicast/broadcast types are allowed"),
  stats:increment_bad_messages(get(router_stats_ets)),
  {noreply, State}.



%% @private
%% @doc Handling call messages
-spec(handle_call(Request :: term(), From :: {pid(), Tag :: term()},
    State :: #router_genserver_state{ }) ->
  {reply, Reply :: term(), NewState :: #router_genserver_state{ }} |
  {reply, Reply :: term(), NewState :: #router_genserver_state{ }, timeout() | hibernate} |
  {noreply, NewState :: #router_genserver_state{ }} |
  {noreply, NewState :: #router_genserver_state{ }, timeout() | hibernate} |
  {stop, Reason :: term(), Reply :: term(), NewState :: #router_genserver_state{ }} |
  {stop, Reason :: term(), NewState :: #router_genserver_state{ }}).
handle_call(sync_stats, _From, State) -> % counts of this process into the stats ETS (tests, tools)
  flush_forwarded(get(router_stats_ets)),
  {reply, ok, State};
handle_call(_Request, _From, State = #router_genserver_state{ }) ->
  ?LOG_ERROR("Wrong handle call message was received!"),
  {reply, ok, State}.


%% @private
%% @doc Handling all non call/cast messages
-spec(handle_info(Info :: timeout() | term(), State :: #router_genserver_state{ }) ->
  {noreply, NewState :: #router_genserver_state{ }} |
  {noreply, NewState :: #router_genserver_state{ }, timeout() | hibernate} |
  {stop, Reason :: term(), NewState :: #router_genserver_state{ }}).
handle_info(_Info, State = #router_genserver_state{ }) ->
  {noreply, State}.

%% @private
%% @doc This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any
%% necessary cleaning up. When it returns, the gen_server terminates
%% with Reason. The return value is ignored.
-spec(terminate(Reason :: (normal | shutdown | {shutdown, term()} | term()),
    State :: #router_genserver_state{}) -> term()).
terminate(_Reason, _State = #router_genserver_state{}) ->
  ok.


%% @private
%% @doc Convert process state when code is changed
-spec(code_change(OldVsn :: term() | {down, term()}, State :: #router_genserver_state{ },
    Extra :: term()) ->
  {ok, NewState :: #router_genserver_state{}} | {error, Reason :: term()}).
code_change(_OldVsn, State = #router_genserver_state{}, _Extra) ->
  {ok, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

dest_atom(Dest) when is_list(Dest) -> list_to_existing_atom_or_undefined(Dest);
dest_atom(Dest) when is_binary(Dest) -> list_to_existing_atom_or_undefined(binary_to_list(Dest));
dest_atom(Dest) -> Dest.

list_to_existing_atom_or_undefined(Str) ->
  try list_to_existing_atom(Str) catch error:badarg -> undefined end.

%% next hop {Name, Host, Port} of a destination, undefined when unknown
route(undefined) -> undefined;
route(Dest) ->
  case nerlTransport:route(get(myName), Dest) of
    no_route -> undefined;
    NextHop -> NextHop
  end.

%% Queues a message on the link towards NextHop without waiting:
%%   next hop is the (single) destination -> /<Action> with the final body
%%   one destination behind the next hop  -> /unicast {Dest, {Action, Data}}
%%   several destinations                 -> /broadcast {Dests, {Action, Data}}
%% The routing handler already waited for room in the link (back-pressure on
%% the sender), so the message is queued even when the link is momentarily
%% over its limit (force): the legacy path never drops a message it accepted.
%% Forwarded: a message received from another entity (router.forwarded and
%% route.<dest>.<hop> count it), not one of the router's own.
forward({Name, Host, Port}, Dests, Action, Data, RouterStatsEts, Forwarded) ->
  Class = nerlTransport:class_of(Action),
  Item = case Dests of
           [Name] -> nerlTransport:final_legacy_item(Class, Name, Action, Data);
           _ -> nerlTransport:legacy_item(Class, Dests, Action, Data, undefined)
         end,
  case nerlTransport:enqueue({get(myName), Host, Port}, Item, force) of
    ok ->
      Forwarded andalso count_forwarded(Name, Dests),
      stats:count_sent(RouterStatsEts, Data);
    {error, Reason} ->
      ?LOG_WARNING("Router ~p dropped ~p to ~p: ~p", [get(myName), Action, Dests, Reason]),
      stats:increment_messages_dropped(RouterStatsEts)
  end.

%% A message addressed to this router itself (e.g. the main server's statistics
%% request sent as /unicast or /broadcast with the router among the destinations)
%% is handled here; it must never be routed: the shortest path from a vertex to
%% itself is a cycle through an unrelated entity.
handle_own_message(Action, _Data) ->
  case action_str(Action) of
    "statistics" -> send_statistics(get(router_stats_ets)); % the message was counted by the caller
    Other ->
      ?LOG_WARNING("Router ~p: unsupported action ~p addressed to the router - ignored", [get(myName), Other]),
      stats:increment_bad_messages(get(router_stats_ets))
  end.

%% statistics of this router to the main server
send_statistics(RouterStatsEts) ->
  MyName = get(myName),
  flush_forwarded(RouterStatsEts),
  log_routing_stats(MyName, RouterStatsEts),
  StatsEtsStr = stats:encode_ets_to_http_bin_str(RouterStatsEts),
  StatisticsBody = {MyName , StatsEtsStr},
  case nerlTransport:route(MyName, ?MAIN_SERVER_ATOM) of
    no_route -> drop_unknown_destination(?MAIN_SERVER_ATOM, RouterStatsEts);
    NextHop -> forward(NextHop, [?MAIN_SERVER_ATOM], atom_to_list(statistics), StatisticsBody, RouterStatsEts, false)
  end.

count_forwarded(Hop, Dests) ->
  put(fwd_count, get(fwd_count) + 1),
  case get(route_stats_on) of
    true -> put(route_counts, lists:foldl(fun(D, M) -> maps:update_with({D, Hop}, fun(N) -> N + 1 end, 1, M) end,
                                          get(route_counts), Dests));
    _ -> ok
  end.

%% router.forwarded and route.<dest>.<hop> counted by this process into the
%% stats ETS (the frame path counts there directly)
flush_forwarded(RouterStatsEts) ->
  case get(fwd_count) of
    N when is_integer(N), N > 0 ->
      ets:update_counter(RouterStatsEts, 'router.forwarded', N, {'router.forwarded', 0}),
      put(fwd_count, 0);
    _ -> ok
  end,
  maps:foreach(fun({D, Hop}, N) ->
                   K = nerlTransport:route_stat_key(D, Hop),
                   ets:update_counter(RouterStatsEts, K, N, {K, 0})
               end, get(route_counts)),
  put(route_counts, #{}).

%% router.*, route.<dest>.<hop> and link health stats in the log, with every statistics request
log_routing_stats(MyName, RouterStatsEts) ->
  Health = [".down", ".down_events", ".detoured", ".dropped_head", ".dropped_stale"],
  Routing = lists:sort([{K, V} || {K, V} <- ets:tab2list(RouterStatsEts), is_atom(K),
                                  KS <- [atom_to_list(K)],
                                  lists:prefix("router.", KS) orelse lists:prefix("route.", KS) orelse
                                    (lists:prefix("link.", KS) andalso lists:any(fun(H) -> lists:suffix(H, KS) end, Health))]),
  ?LOG_NOTICE("Router ~p routing stats: ~ts", [MyName, lists:join(", ", [io_lib:format("~s=~p", [K, V]) || {K, V} <- Routing])]).

action_str(A) when is_atom(A) -> atom_to_list(A);
action_str(A) when is_binary(A) -> binary_to_list(A);
action_str(A) when is_list(A) -> A;
action_str(A) -> A.

%% a message to an entity this router cannot reach is logged and counted, the router keeps running
drop_unknown_destination(Dest, RouterStatsEts) ->
  ?LOG_ERROR("Router ~p: no route to destination ~p - message dropped", [get(myName), Dest]),
  stats:increment_messages_dropped(RouterStatsEts),
  catch ets:update_counter(RouterStatsEts, 'router.no_route', 1, {'router.no_route', 0}),
  ok.
