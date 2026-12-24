%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Statistics of the frame wire (the default wire) counted per
%%% message, as on the legacy wire:
%%%   * a chunked message whose TTL ran out counts once as ttl_expired, not
%%%     once per chunk;
%%%   * a frame addressed to a router and to entities behind it counts once
%%%     as received by the router (the router's own handling counts it).
%%% And forwarding: the order of messages through a router with the local
%%% fast path, the time a router handler waits for room in a full link.
%%% @end
%%%-------------------------------------------------------------------
-module(transport_frame_path_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-define(HOST, "127.0.0.1").
-define(RX_TIMEOUT, 5000).

frame_path_test_() ->
  {setup, fun nerlTransport_tests:setup/0, fun nerlTransport_tests:cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, T} || T <- [
          {"a chunked message with an expired TTL counts once", fun ttl_expired_per_message/0},
          {"a frame for the router and entities behind it is received once", fun router_and_behind_received_once/0},
          {"local fast path at a router: a small message never overtakes a chunked one", fun fast_path_keeps_chunked_order/0},
          {"a router waits for room at most the admission time per request, not per frame", fun forward_admission_bounded/0}]]}
   end}.

ttl_expired_per_message() ->
  nerlTransport_tests:configure(#{<<"wire">> => <<"frame">>}),
  Stats = ets:new(rttl_stats, [set, public]),
  ok = nerlTransport:register_entity(rttl, #{stats_ets => Stats}),
  Whole = (nerlFrame:new(?CLASS_DATA, 9, "batch", <<"far">>, [<<"k">>], crypto:strong_rand_bytes(1000)))#nerl_frame{ttl = 1},
  Chunks = nerlFrame:chunk(Whole, 100),
  ?assertEqual(10, length(Chunks)),
  T0 = maps:get(?STAT_TTL_EXPIRED, nerlTransport:counters(), 0),
  ?assertEqual({ok, 0, 0}, nerlTransport:forward_frames(rttl, Chunks, nowait)),
  ?assertEqual(T0 + 1, maps:get(?STAT_TTL_EXPIRED, nerlTransport:counters())),
  ?assertEqual([{?STAT_TTL_EXPIRED, 1}], ets:lookup(Stats, ?STAT_TTL_EXPIRED)),
  nerlTransport:unregister_entity(rttl),
  ets:delete(Stats).

%% the main server asks every entity for its statistics with one frame
%% through the router (destinations: the router and the entities behind it).
%% The legacy wire counts that message once at the router.
router_and_behind_received_once() ->
  nerlTransport_tests:configure(#{<<"wire">> => <<"frame">>}),
  nerlTransport_tests:flush(),
  PK = nerlTransport_tests:frame_sink(k1),
  PM = nerlTransport_tests:legacy_sink(mainServer),
  Listener = {?MODULE, rst},
  {ok, _} = cowboy:start_clear(Listener, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
  RPort = ranch:get_port(Listener),
  G = digraph:new(),
  digraph:add_vertex(G, rst, {?HOST, RPort, dev}),
  [begin
     digraph:add_vertex(G, N, {?HOST, P, dev}),
     digraph:add_edge(G, rst, N),
     digraph:add_edge(G, N, rst)
   end || {N, P} <- [{k1, PK}, {mainServer, PM}]],
  RPid = routerGenserver:start_link({rst, undefined, G}),
  unlink(RPid),
  ok = cowboy:set_env(Listener, dispatch, nerlnetDeploy:compile_dispatch(rst, nerlnetDeploy:router_routes(RPid))),
  Frame = nerlFrame:new(?CLASS_CONTROL, 41, "statistics", <<"mainServer">>, [<<"rst">>, <<"k1">>], term_to_binary([])),
  {ok, {{_, 200, _}, _, _}} = httpc:request(post, {"http://" ?HOST ":" ++ integer_to_list(RPort) ++ "/nerlFrame", [],
                                                   ?FRAME_CONTENT_TYPE, iolist_to_binary(nerlFrame:encode(Frame))}, [], []),
  receive {frame, k1, <<"statistics">>, _} -> ok after ?RX_TIMEOUT -> error(no_frame_k1) end,
  receive {legacy, mainServer, <<"statistics">>, _, _} -> ok after ?RX_TIMEOUT -> error(no_router_statistics) end,
  ok = gen_server:call(RPid, sync_stats),
  Stats = nerlTransport:entity_stats(rst),
  ?assertEqual(1, stats:get_messages_received(Stats)),
  catch gen_server:stop(RPid),
  catch cowboy:stop_listener(Listener),
  nerlTransport:unregister_entity(rst),
  nerlTransport_tests:stop_sinks([k1, mainServer]),
  digraph:delete(G).

%% localFastPath: a router hands a frame for an entity of its own BEAM to
%% that entity directly. Bug: the chunks of a large message still went
%% over HTTP to the entity while a small message sent after it was handed
%% over at once - it arrived first (e.g. a batch overtaken by the message
%% that ends the phase).
fast_path_keeps_chunked_order() ->
  nerlTransport_tests:configure(#{<<"wire">> => <<"frame">>, <<"localFastPath">> => true, <<"maxChunkBytes">> => 4096}),
  nerlTransport_tests:flush(),
  %% kfp: an entity of this BEAM (this process) with its own listener
  {Path, Mod, St} = nerlFrameHandler:route([{"/batch", nerlTransport_tests, [batch, self()]}], #{entity => kfp}),
  KL = {?MODULE, kfp},
  {ok, _} = cowboy:start_clear(KL, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', [{Path, Mod, St}]}])}}),
  ok = nerlLocalRegistry:bind(kfp, self()),
  RL = {?MODULE, rfp},
  {ok, _} = cowboy:start_clear(RL, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
  RPort = ranch:get_port(RL),
  G = digraph:new(),
  digraph:add_vertex(G, rfp, {?HOST, RPort, dev}),
  digraph:add_vertex(G, kfp, {?HOST, ranch:get_port(KL), dev}),
  digraph:add_edge(G, rfp, kfp), digraph:add_edge(G, kfp, rfp),
  RPid = routerGenserver:start_link({rfp, undefined, G}),
  unlink(RPid),
  ok = cowboy:set_env(RL, dispatch, nerlnetDeploy:compile_dispatch(rfp, nerlnetDeploy:router_routes(RPid))),
  Big = {big, crypto:strong_rand_bytes(20000)},
  %% what a remote sender's link posts: the chunks of Big, then small
  BigF = nerlFrame:new(?CLASS_DATA, 501, "batch", <<"far">>, [<<"kfp">>], term_to_binary(Big)),
  SmallF = nerlFrame:new(?CLASS_DATA, 502, "batch", <<"far">>, [<<"kfp">>], term_to_binary(small)),
  Body = iolist_to_binary([nerlFrame:encode(F) || F <- nerlFrame:chunk(BigF, 4096) ++ [SmallF]]),
  {ok, {{_, 200, _}, _, _}} = httpc:request(post, {"http://" ?HOST ":" ++ integer_to_list(RPort) ++ "/nerlFrame", [],
                                                   ?FRAME_CONTENT_TYPE, Body}, [], []),
  Got = [receive {fast, batch, P} -> binary_to_term(P) after ?RX_TIMEOUT -> error(not_delivered) end || _ <- [1, 2]],
  ?assertEqual([Big, small], Got),
  catch gen_server:stop(RPid),
  catch cowboy:stop_listener(RL),
  catch cowboy:stop_listener(KL),
  nerlLocalRegistry:unbind(kfp),
  nerlTransport:unregister_entity(rfp),
  nerlTransport:reset(),
  digraph:delete(G).

%% A router forwarding a /nerlFrame body waits for room in the next link at
%% most ?LINK_FORWARD_ADMISSION_MS in all, then drops the data frames that
%% found none. Bug: every frame without room waited the whole admission time
%% on its own, so a body of 512 frames for a stalled link held the handler
%% (and the request of the previous hop) for 512 x 5 s.
forward_admission_bounded() ->
  nerlTransport_tests:configure(#{<<"wire">> => <<"frame">>, <<"pipelining">> => 1,
                                  <<"queueLimits">> => #{<<"data">> => 2}}),
  {ok, LSock} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, BhPort} = inet:port(LSock),
  Acceptor = spawn(fun() -> blackhole(LSock) end),
  ok = gen_tcp:controlling_process(LSock, Acceptor),
  G = digraph:new(),
  digraph:add_vertex(G, rbh, {?HOST, 1, dev}),
  digraph:add_vertex(G, bh, {?HOST, BhPort, dev}),
  digraph:add_edge(G, rbh, bh), digraph:add_edge(G, bh, rbh),
  Stats = ets:new(rbh_stats, [set, public]),
  ok = nerlTransport:register_entity(rbh, #{graph => G, stats_ets => Stats}),
  Frame = fun(N) -> nerlFrame:new(?CLASS_DATA, 700 + N, "batch", <<"far">>, [<<"bh">>], term_to_binary(N)) end,
  %% one request in flight that is never answered
  {ok, 1, _} = nerlTransport:forward_frames(rbh, [Frame(0)], nowait),
  {ok, #link_ref{pid = LPid}} = nerlLinkRegistry:lookup_link({rbh, ?HOST, BhPort}),
  wait_until(fun() -> maps:get(inflight, nerlLinkSender:info(LPid)) =:= 1 end),
  T0 = erlang:monotonic_time(millisecond),
  {ok, Queued, _} = nerlTransport:forward_frames(rbh, [Frame(N) || N <- lists:seq(1, 10)], {wait, 500}),
  Elapsed = erlang:monotonic_time(millisecond) - T0,
  ?assertEqual(2, Queued),
  ?assertEqual(8, stats:get_messages_dropped(Stats)),
  ?assert(Elapsed < 1500 * tolerance()),
  nerlTransport:unregister_entity(rbh),
  nerlTransport:reset(),
  exit(Acceptor, kill),
  digraph:delete(G).

blackhole(LSock) ->
  case gen_tcp:accept(LSock) of
    {ok, Sock} -> Pid = spawn(fun() -> receive after infinity -> ok end end),
                  gen_tcp:controlling_process(Sock, Pid),
                  blackhole(LSock);
    _ -> ok
  end.

wait_until(Fun) -> wait_until(Fun, 300).
wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.

%% slack factor of timing bounds (NERLNET_TIMING_TOLERANCE, default 1)
tolerance() ->
  case catch list_to_float(os:getenv("NERLNET_TIMING_TOLERANCE", "1.0")) of
    F when is_float(F), F >= 1.0 -> F;
    _ -> case catch list_to_integer(os:getenv("NERLNET_TIMING_TOLERANCE", "1")) of
           I when is_integer(I), I >= 1 -> float(I);
           _ -> 1.0
         end
  end.
