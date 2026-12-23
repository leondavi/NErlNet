%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of router policies in the runtime (nerlTransport,
%%% routerGenserver, nerlFrameHandler, nerlnetDeploy) on localhost:
%%%   * the route cache follows the routing tables of nerlRouting for every
%%%     golden vector (policies 0/1, link costs, static routes);
%%%   * ECMP end to end on a diamond r1 -> {r2, r3} -> s1..s4 on both wires:
%%%     per-destination order, msgs_sent split over the two links,
%%%     route.<dest>.<hop> and router.* stats;
%%%   * a destination without a route no longer hides the frames forwarded
%%%     to the other next hops (messages_sent, router.no_route);
%%%   * legacy back-pressure waits once per link (not per destination) and
%%%     takes a string destination as one name;
%%%   * nerlnetSettings.routing.ttl is the TTL of new frames;
%%%   * the local fast path checks the links of the real forwarding path;
%%%   * deployment errors and warnings of the routing configuration.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlRouterPolicies_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-export([dispatch/3, topology/2, configure/2, start_routers/2, stop_routers/2, timing_tolerance/0]).

-define(HOST, "127.0.0.1").
-define(RX_TIMEOUT, 5000).

%%% ==================================================================
%%% Fixture
%%% ==================================================================
router_policies_test_() ->
  {setup, fun nerlTransport_tests:setup/0, fun nerlTransport_tests:cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, T} || T <- [{"the route cache follows nerlRouting for every golden vector", fun golden_routes/0},
         {"ECMP diamond, legacy wire", fun() -> diamond(<<"legacy">>) end},
         {"ECMP diamond, frame wire", fun() -> diamond(<<"frame">>) end},
         {"policy 0 diamond keeps one path (baseline)", fun diamond_policy0/0},
         {"static route and link costs on the wire", fun static_route_on_the_wire/0},
         {"a destination without a route does not hide the forwarded frames", fun no_route_group/0},
         {"back-pressure waits once per link", fun await_room_per_link/0},
         {"routing.ttl is the TTL of new frames", fun configured_ttl/0},
         {"the fast path checks the links of the forwarding path", fun fast_path_forwarding_path/0}]]}
   end}.

deploy_routing_test_() ->
  {setup, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1,
   fun(_) -> [{"deployment routing errors, warnings and policies", fun deploy_routing/0}] end}.

%%% ==================================================================
%%% Helpers
%%% ==================================================================

%% settings (nerlnetSettings without batchSize/frequency) + fresh transport
configure(Settings, Opts) ->
  {ok, S} = nerlSettings:parse(maps:merge(#{<<"batchSize">> => 1, <<"frequency">> => 1}, Settings)),
  nerlSettings:store(S),
  ok = nerlTransport:configure(Opts).

%% digraph of Edges (bidirectional pairs added in order, like jsonParser);
%% Ports: #{Name => Port} (missing names get port 1)
topology(Pairs, Ports) ->
  G = digraph:new(),
  Add = fun(V) ->
            case digraph:vertex(G, V) of
              false -> digraph:add_vertex(G, V, {?HOST, maps:get(V, Ports, 1), dev});
              _ -> ok
            end
        end,
  lists:foreach(fun({A, B}) ->
                    Add(A), Add(B),
                    [digraph:add_edge(G, X, Y) || {X, Y} <- [{A, B}, {B, A}],
                                                 not lists:member(Y, digraph:out_neighbours(G, X))]
                end, Pairs),
  G.

%% router listeners first (ports), routerGenservers once the graph exists
listeners(Names) ->
  maps:from_list([begin
                    Listener = {?MODULE, N},
                    catch cowboy:stop_listener(Listener),
                    {ok, _} = cowboy:start_clear(Listener, [{port, 0}],
                                                 #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
                    {N, ranch:get_port(Listener)}
                  end || N <- Names]).

start_routers(Names, G) ->
  [begin
     Pid = routerGenserver:start_link({N, 0, G}),
     unlink(Pid),
     ok = cowboy:set_env({?MODULE, N}, dispatch, nerlnetDeploy:compile_dispatch(N, nerlnetDeploy:router_routes(Pid))),
     {N, Pid}
   end || N <- Names].

stop_routers(Routers, G) ->
  nerlTransport:reset(), % link senders close their connections (sinks stop at once)
  [begin
     catch gen_server:stop(Pid),
     catch cowboy:stop_listener({?MODULE, N}),
     nerlTransport:unregister_entity(N)
   end || {N, Pid} <- Routers],
  catch digraph:delete(G),
  ok.

reg_entity(Name, G) ->
  Stats = ets:new(stats, [set, public]),
  ok = nerlTransport:register_entity(Name, #{graph => G, stats_ets => Stats}),
  Stats.

%% the routerGenservers add what they counted to their stats ETS
sync(Routers) -> [ok = gen_server:call(Pid, sync_stats) || {_, Pid} <- Routers], ok.

stat(Ets, Key) ->
  case ets:lookup(Ets, Key) of
    [{_, V}] -> V;
    [] -> 0
  end.

wait_until(Fun) -> wait_until(Fun, 200).
wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(25), wait_until(Fun, N - 1)
  end.

%% messages of the sinks Names, in arrival order per sink
rx_all(Names, PerSink) ->
  rx_all(maps:from_list([{N, []} || N <- Names]), PerSink, length(Names) * PerSink).

rx_all(Acc, _PerSink, 0) -> maps:map(fun(_, L) -> lists:reverse(L) end, Acc);
rx_all(Acc, PerSink, Left) ->
  receive
    {frame, Name, <<"batch">>, P} -> rx_all(Acc#{Name := [binary_to_term(P) | maps:get(Name, Acc)]}, PerSink, Left - 1);
    {legacy, Name, <<"batch">>, _CType, B} -> rx_all(Acc#{Name := [binary_to_term(B) | maps:get(Name, Acc)]}, PerSink, Left - 1)
  after ?RX_TIMEOUT -> error({missing, Left, Acc})
  end.

dispatch(Action, Payload, [Pid]) ->
  Pid ! {fast, Action, Payload},
  ok.

%% slower machines may stretch upper bounds (NERLNET_TIMING_TOLERANCE=2)
timing_tolerance() ->
  case catch list_to_float(os:getenv("NERLNET_TIMING_TOLERANCE", "1.0")) of
    F when is_float(F), F >= 1.0 -> F;
    _ -> case catch list_to_integer(os:getenv("NERLNET_TIMING_TOLERANCE", "1")) of
           I when is_integer(I), I >= 1 -> float(I);
           _ -> 1.0
         end
  end.

free_port() ->
  {ok, L} = gen_tcp:listen(0, [{reuseaddr, true}]),
  {ok, P} = inet:port(L),
  gen_tcp:close(L),
  P.

%%% ==================================================================
%%% Tests
%%% ==================================================================

%% every golden vector that computes: route/2 gives the next hop of the
%% tables for every pair (installed once per origin)
golden_routes() ->
  Dir = filename:join(nerlRouting_tests:repo_root(), "src_erl/NerlnetApp/test/data/routing"),
  Files = filelib:wildcard(filename:join(Dir, "*.json")),
  ?assert(length(Files) >= 10),
  Checked = lists:foldl(fun(File, N) -> N + golden_routes(File) end, 0, Files),
  ?assert(Checked >= 8).

golden_routes(File) ->
  Case = json:decode(element(2, file:read_file(File))),
  Input = nerlRouting_tests:golden_input(maps:get(<<"input">>, Case)),
  case nerlRouting:compute(Input) of
    {error, _} -> 0;
    {ok, Tables, _, _} ->
      Edges = maps:get(graph, Input),
      G = digraph:new(),
      [digraph:add_vertex(G, V, {?HOST, 1000 + I, dev})
       || {I, V} <- lists:enumerate(lists:usort(lists:append([[A, B] || {A, B} <- Edges])))],
      [digraph:add_edge(G, A, B) || {A, B} <- Edges],
      configure(#{}, #{graph => G, routing => Tables}),
      Vs = digraph:vertices(G),
      lists:foreach(fun(O) ->
                        lists:foreach(fun(D) ->
                                          Got = case nerlTransport:route(O, D) of
                                                  no_route -> no_route;
                                                  {N, ?HOST, Port} ->
                                                    {N, {?HOST, Port, dev}} = digraph:vertex(G, N),
                                                    N
                                                end,
                                          Expected = case O =:= D of
                                                       true -> no_route;
                                                       false -> nerlRouting:next_hop(Tables, O, D)
                                                     end,
                                          ?assertEqual({File, O, D, Expected}, {File, O, D, Got})
                                      end, Vs)
                    end, Vs),
      digraph:delete(G),
      1
  end.

diamond_pairs() ->
  [{src, r1}, {r1, r2}, {r1, r3}] ++ [{R, S} || R <- [r2, r3], S <- [s1, s2, s3, s4]].

%% ECMP diamond: r1 balances s1..s4 over r2 and r3 (s1, s3 via r2; s2, s4
%% via r3), one fixed next hop per destination (order kept end to end)
diamond(Wire) ->
  nerlTransport_tests:flush(),
  Sinks = [s1, s2, s3, s4],
  SinkPorts = maps:from_list([{S, nerlTransport_tests:frame_sink(S)} || S <- Sinks]),
  RPorts = listeners([r1, r2, r3]),
  G = topology(diamond_pairs(), maps:merge(SinkPorts, RPorts)),
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => <<"1">>} || R <- [r1, r2, r3]]},
  {ok, T, _W, _I} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC}),
  configure(#{<<"transport">> => #{<<"wire">> => Wire}}, #{graph => G, routing => T}),
  Routers = start_routers([r1, r2, r3], G),
  SrcStats = reg_entity(src, G),
  nerlTransport:set_origin(src),
  K = 25,
  [ok = nerlTransport:send(src, Sinks, "batch", {seq, I}) || I <- lists:seq(1, K)],
  Rx = rx_all(Sinks, K),
  [?assertEqual({S, [{seq, I} || I <- lists:seq(1, K)]}, {S, maps:get(S, Rx)}) || S <- Sinks],
  R1 = nerlTransport:entity_stats(r1),
  wait_until(fun() -> stat(R1, nerlLinkSender:stat_key(r2, msgs_sent)) =:= K andalso
                        stat(R1, nerlLinkSender:stat_key(r3, msgs_sent)) =:= K end),
  sync(Routers),
  ?assertEqual(1, stat(R1, 'router.policy')),
  ?assertEqual(2 * K, stat(R1, 'router.forwarded')),
  ?assertEqual(0, stat(R1, 'router.no_route')),
  [?assertEqual({D, H, K}, {D, H, stat(R1, nerlTransport:route_stat_key(D, H))})
   || {D, H} <- [{s1, r2}, {s3, r2}, {s2, r3}, {s4, r3}]],
  [?assertEqual({D, H, 0}, {D, H, stat(R1, nerlTransport:route_stat_key(D, H))})
   || {D, H} <- [{s1, r3}, {s3, r3}, {s2, r2}, {s4, r2}]],
  ?assertEqual(K, stat(SrcStats, nerlLinkSender:stat_key(r1, msgs_sent))),
  [?assertEqual(0, stats:get_messages_dropped(nerlTransport:entity_stats(R))) || R <- [r1, r2, r3]],
  ?assertEqual(K, stat(nerlTransport:entity_stats(r2), 'router.forwarded') div 2),
  stop_routers(Routers, G),
  nerlTransport:unregister_entity(src),
  nerlTransport_tests:stop_sinks(Sinks).

%% policy 0 on the same diamond: every destination through r2 (the first
%% out-edge of r1 that reaches it), no route.* stats without routeStats
diamond_policy0() ->
  nerlTransport_tests:flush(),
  Sinks = [s1, s2, s3, s4],
  SinkPorts = maps:from_list([{S, nerlTransport_tests:frame_sink(S)} || S <- Sinks]),
  RPorts = listeners([r1, r2, r3]),
  G = topology(diamond_pairs(), maps:merge(SinkPorts, RPorts)),
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => <<"0">>} || R <- [r1, r2, r3]]},
  {ok, T, _, _} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC}),
  configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>}}, #{graph => G, routing => T}),
  Routers = start_routers([r1, r2, r3], G),
  reg_entity(src, G),
  nerlTransport:set_origin(src),
  [?assertEqual(element(1, nerlTransport:route(r1, S)), lists:nth(2, digraph:get_short_path(G, r1, S))) || S <- Sinks],
  K = 10,
  [ok = nerlTransport:send(src, Sinks, "batch", {seq, I}) || I <- lists:seq(1, K)],
  Rx = rx_all(Sinks, K),
  [?assertEqual([{seq, I} || I <- lists:seq(1, K)], maps:get(S, Rx)) || S <- Sinks],
  R1 = nerlTransport:entity_stats(r1),
  wait_until(fun() -> stat(R1, nerlLinkSender:stat_key(r2, msgs_sent)) =:= K end),
  sync(Routers),
  ?assertEqual(0, stat(R1, nerlLinkSender:stat_key(r3, msgs_sent))),
  ?assertEqual(0, stat(R1, 'router.policy')),
  ?assertEqual(K, stat(R1, 'router.forwarded')),
  ?assertEqual([], [Key || {Key, _} <- ets:tab2list(R1), lists:prefix("route.", atom_to_list(Key))]),
  stop_routers(Routers, G),
  nerlTransport:unregister_entity(src),
  nerlTransport_tests:stop_sinks(Sinks).

%% conn routing: a static route at r1 pins s2 to r3, link cost r1->r3 = 5
%% sends everything else through r2 (policy 0 with costs: Dijkstra)
static_route_on_the_wire() ->
  nerlTransport_tests:flush(),
  Sinks = [s1, s2],
  SinkPorts = maps:from_list([{S, nerlTransport_tests:frame_sink(S)} || S <- Sinks]),
  RPorts = listeners([r1, r2, r3]),
  Pairs = [{src, r1}, {r1, r3}, {r1, r2}] ++ [{R, S} || R <- [r2, r3], S <- Sinks],
  G = topology(Pairs, maps:merge(SinkPorts, RPorts)),
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => <<"0">>} || R <- [r1, r2, r3]],
         <<"nerlnetSettings">> => #{<<"routing">> => #{<<"routeStats">> => true}}},
  Conn = #{<<"routing">> => #{<<"linkCosts">> => #{<<"r1->r3">> => 5},
                              <<"staticRoutes">> => #{<<"r1">> => #{<<"s2">> => <<"r3">>}}}},
  {ok, T, _, Infos} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC, conn => Conn}),
  ?assert(lists:member(<<"static route r1 → s2 via r3: path cost 6 is above the shortest cost 2"/utf8>>, Infos)),
  %% without costs r1 would reach s1 through r3 (its first out-edge)
  ?assertEqual(r3, lists:nth(2, digraph:get_short_path(G, r1, s1))),
  configure(#{<<"transport">> => #{<<"wire">> => <<"legacy">>}, <<"routing">> => #{<<"routeStats">> => true}},
            #{graph => G, routing => T}),
  Routers = start_routers([r1, r2, r3], G),
  reg_entity(src, G),
  nerlTransport:set_origin(src),
  ?assertMatch({r2, _, _}, nerlTransport:route(r1, s1)),
  ?assertMatch({r3, _, _}, nerlTransport:route(r1, s2)),
  K = 5,
  [ok = nerlTransport:send(src, Sinks, "batch", {seq, I}) || I <- lists:seq(1, K)],
  Rx = rx_all(Sinks, K),
  [?assertEqual([{seq, I} || I <- lists:seq(1, K)], maps:get(S, Rx)) || S <- Sinks],
  R1 = nerlTransport:entity_stats(r1),
  wait_until(fun() -> sync(Routers), stat(R1, nerlTransport:route_stat_key(s2, r3)) =:= K end),
  ?assertEqual(K, stat(R1, nerlTransport:route_stat_key(s1, r2))),
  ?assertEqual(0, stat(R1, nerlTransport:route_stat_key(s1, r3))),
  stop_routers(Routers, G),
  nerlTransport:unregister_entity(src),
  nerlTransport_tests:stop_sinks(Sinks).

%% bug: one destination without a route made forward_frames return an error
%% and the handler skipped messages_sent for the frames it did queue
no_route_group() ->
  nerlTransport_tests:flush(),
  P1 = nerlTransport_tests:frame_sink(k1),
  G = topology([{rn, k1}], #{k1 => P1}),
  configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>}}, #{graph => G}),
  Stats = reg_entity(rn, G),
  Ghost = ghost_entity,
  F = nerlFrame:new(?CLASS_DATA, 7, "batch", src, [k1, Ghost], term_to_binary(hello)),
  ok = nerlFrameHandler:handle_body(iolist_to_binary(nerlFrame:encode(F)), #{entity => rn, actions => #{}}),
  receive {frame, k1, <<"batch">>, P} -> ?assertEqual(hello, binary_to_term(P)) after ?RX_TIMEOUT -> error(not_forwarded) end,
  ?assertEqual(1, stats_get(Stats, messages_received)),
  ?assertEqual(1, stats_get(Stats, messages_sent)),
  ?assertEqual(1, stats_get(Stats, messages_dropped)),
  ?assertEqual(1, stat(Stats, 'router.no_route')),
  ?assertEqual(1, stat(Stats, 'router.forwarded')),
  %% chunks count once per message (as the legacy path counts)
  Big = term_to_binary(crypto:strong_rand_bytes(3000)),
  Chunks = nerlFrame:chunk(nerlFrame:new(?CLASS_DATA, 8, "batch", src, [k1], Big), 1024),
  ?assert(length(Chunks) > 1),
  ok = nerlFrameHandler:handle_body(iolist_to_binary([nerlFrame:encode(C) || C <- Chunks]), #{entity => rn, actions => #{}}),
  receive {frame, k1, <<"batch">>, _} -> ok after ?RX_TIMEOUT -> error(chunks_not_forwarded) end,
  ?assertEqual(2, stats_get(Stats, messages_received)),
  ?assertEqual(2, stats_get(Stats, messages_sent)),
  ?assertEqual(2, stat(Stats, 'router.forwarded')),
  nerlTransport:unregister_entity(rn),
  nerlTransport_tests:stop_sinks([k1]),
  digraph:delete(G).

stats_get(Ets, Key) -> stat(Ets, Key).

%% bug: await_forward_room waited per destination (N x the admission time for
%% N destinations behind one congested link) and took a string destination
%% for a list of destinations
await_room_per_link() ->
  {ok, LSock} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, BhPort} = inet:port(LSock),
  Acceptor = spawn(fun() -> blackhole(LSock) end),
  ok = gen_tcp:controlling_process(LSock, Acceptor),
  G = topology([{rq, bh}, {bh, a}, {bh, b}, {bh, c}, {bh, d}, {bh, e}], #{bh => BhPort}),
  configure(#{<<"transport">> => #{<<"wire">> => <<"legacy">>, <<"pipelining">> => 1,
                                   <<"queueLimits">> => #{<<"data">> => 1}}}, #{graph => G}),
  reg_entity(rq, G),
  {bh, Host, Port} = nerlTransport:route(rq, a),
  Item = fun(I) -> nerlTransport:final_legacy_item(?CLASS_DATA, bh, "batch", {n, I}) end,
  ok = nerlTransport:enqueue({rq, Host, Port}, Item(1), nowait), % in flight, never answered
  {ok, Link} = nerlLinkRegistry:lookup_link({rq, Host, Port}),
  wait_until(fun() -> maps:get(inflight, nerlLinkSender:info(Link#link_ref.pid)) =:= 1 end),
  ok = nerlTransport:enqueue({rq, Host, Port}, Item(2), nowait), % fills the data queue
  ?assertEqual(1, nerlLinkSender:queue_depth(Link, ?CLASS_DATA)),
  Ms = 300,
  T0 = erlang:monotonic_time(millisecond),
  ok = nerlTransport:await_forward_room(rq, {[a, b, "c", <<"d">>, e], {"batch", x}}, Ms),
  Elapsed = erlang:monotonic_time(millisecond) - T0,
  ?assert(Elapsed >= Ms - 20),
  ?assert(Elapsed < min(round(2 * Ms * timing_tolerance()), 5 * Ms - 100)), % per destination: 5 x 300 ms
  T1 = erlang:monotonic_time(millisecond),
  ok = nerlTransport:await_forward_room(rq, {"a", {"batch", x}}, Ms), % one destination written as a string
  ?assert(erlang:monotonic_time(millisecond) - T1 >= Ms - 20),
  T2 = erlang:monotonic_time(millisecond),
  ok = nerlTransport:await_forward_room(rq, {"clientIdle", {"batch", x}}, Ms), % unknown name: no wait
  ?assert(erlang:monotonic_time(millisecond) - T2 < Ms),
  nerlTransport:unregister_entity(rq),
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

configured_ttl() ->
  nerlTransport_tests:flush(),
  configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>}, <<"routing">> => #{<<"ttl">> => <<"7">>}}, #{}),
  #link_item{frame = F} = nerlTransport:frame_item(?CLASS_DATA, "batch", <<"src">>, [k1], x),
  ?assertEqual(7, F#nerl_frame.ttl),
  %% forwarded with the TTL decremented
  P1 = nerlTransport_tests:frame_sink(k1),
  RPorts = listeners([rt]),
  G = topology([{src, rt}, {rt, k1}], maps:merge(#{k1 => P1}, RPorts)),
  configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>}, <<"routing">> => #{<<"ttl">> => 2}}, #{graph => G}),
  Routers = start_routers([rt], G),
  reg_entity(src, G),
  nerlTransport:set_origin(src),
  ok = nerlTransport:send(src, [k1], "batch", ttl2), % src -> rt -> k1: 2 hops, delivered with ttl 2
  receive {frame, k1, <<"batch">>, P} -> ?assertEqual(ttl2, binary_to_term(P)) after ?RX_TIMEOUT -> error(ttl2_dropped) end,
  ?assertEqual(0, stat(nerlTransport:entity_stats(rt), ?STAT_TTL_EXPIRED)),
  stop_routers(Routers, G),
  nerlTransport:unregister_entity(src),
  nerlTransport_tests:stop_sinks([k1]).

%% bug: the fast path checked the links of digraph:get_short_path from the
%% sender, not of the path messages take (here a static route through an
%% emulated link)
fast_path_forwarding_path() ->
  nerlTransport_tests:flush(),
  Pairs = [{rs, r1}, {rs, r2}, {r1, kd}, {r2, kd}],
  Ports = #{r1 => free_port(), r2 => free_port(), kd => free_port()},
  Emulated = (nerlLinksProperties:builtin_defaults())#{latencyMs => 5},
  LP = #{default => nerlLinksProperties:builtin_defaults(), {r2, kd} => Emulated},
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => <<"0">>} || R <- [rs, r1, r2]]},
  Run = fun(Conn) ->
            G = topology(Pairs, Ports),
            {ok, T, _, _} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC, conn => Conn}),
            configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>, <<"localFastPath">> => true}},
                      #{graph => G, routing => T, links_properties => LP}),
            reg_entity(rs, G),
            _Route = nerlFrameHandler:route([{"/batch", ?MODULE, [batch, self()]}]),
            ok = nerlLocalRegistry:bind(kd, self()),
            F0 = maps:get(?STAT_FAST_PATH, nerlTransport:counters(), 0),
            _ = nerlTransport:send(rs, [kd], "batch", {fast, 1}),
            Fast = receive {fast, batch, _} -> true after 300 -> false end,
            ?assertEqual(Fast, maps:get(?STAT_FAST_PATH, nerlTransport:counters(), 0) =:= F0 + 1),
            nerlTransport:unregister_entity(rs),
            nerlTransport:reset(),
            digraph:delete(G),
            Fast
        end,
  ?assert(Run(#{})), % rs -> r1 -> kd: no emulated link
  ?assertNot(Run(#{<<"routing">> => #{<<"staticRoutes">> => #{<<"rs">> => #{<<"kd">> => <<"r2">>}}}})).

%% nerlnetDeploy:compute_routing/3: tables, warnings, errors (exact texts of
%% nerlRouting), and the effective policy of a router (router.policy)
deploy_routing() ->
  G = topology([{r1, r2}, {r2, r3}, {r3, r4}, {r4, r1}, {r1, mainServer}, {r1, apiServer}, {r2, c1}, {r3, c2}], #{}),
  DC = fun(Policies) ->
           #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"port">> => <<"1">>, <<"policy">> => P}
                               || {R, P} <- Policies]}
       end,
  {ok, T0} = nerlnetDeploy:compute_routing(G, DC([{r1, 0}, {r2, 0}, {r3, 0}, {r4, 0}]), #{}),
  [?assertEqual({O, D, lists:nth(2, digraph:get_short_path(G, O, D))}, {O, D, nerlRouting:next_hop(T0, O, D)})
   || O <- digraph:vertices(G), D <- digraph:vertices(G), O =/= D],
  {ok, T1} = nerlnetDeploy:compute_routing(G, DC([{r1, <<"1">>}, {r2, 7}, {r3, 0}, {r4, 0}]), #{}),
  ?assertEqual(1, nerlRouting:policy(T1, r1)),
  ?assertEqual(0, nerlRouting:policy(T1, r2)), % unknown code: a warning, runs as 0
  ?assertEqual({error, [<<"static route r1 → c2 via r4 creates a loop: r1 → r4 → r1"/utf8>>]},
               nerlnetDeploy:compute_routing(G, DC([{r1, 0}, {r2, 0}, {r3, 0}, {r4, 0}]),
                                             #{<<"routing">> => #{<<"staticRoutes">> =>
                                                                    #{<<"r1">> => #{<<"c2">> => <<"r4">>},
                                                                      <<"r4">> => #{<<"c2">> => <<"r1">>}}}})),
  ?assertMatch({error, [<<"nerlnetSettings.routing.ttl 2 must be at least the longest forwarding path", _/binary>>]},
               nerlnetDeploy:compute_routing(G, (DC([{r1, 0}, {r2, 0}, {r3, 0}, {r4, 0}]))#{
                                                   <<"nerlnetSettings">> => #{<<"routing">> => #{<<"ttl">> => 2}}}, #{})),
  digraph:delete(G).
