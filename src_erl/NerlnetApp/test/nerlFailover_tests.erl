%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of link health, router failover and outage emulation:
%%%   * failThreshold consecutive connect failures take a link down
%%%     (link.<peer>.down, down_events); an answer brings it up again;
%%%   * on a router with failover on, a down link hands its frames (the
%%%     re-queued ones first) to the loop-free alternate with the REROUTED
%%%     flag and the same TTL; later frames follow; REROUTED frames reaching
%%%     the shim are dropped; statically routed destinations stay;
%%%   * linksProperties outages fail requests without sending them;
%%%   * revert auto: probe, quiet alternates, back to the primary.
%%% Topology: router rf with primary p and alternate a towards d.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFailover_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-define(HOST, "127.0.0.1").
-define(RX_TIMEOUT, 5000).

failover_test_() ->
  {setup, fun nerlTransport_tests:setup/0, fun nerlTransport_tests:cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, T} || T <- [{"health: down after failThreshold failures, up on an answer", fun health/0},
                                   {"failover detours frames to the loop-free alternate", fun detour/0},
                                   {"outage windows fail requests without sending them", fun outages/0},
                                   {"revert auto returns to the primary after the outage", fun revert_auto/0},
                                   {"revert auto: a probe due while the link drains is not lost", fun probe_while_draining/0},
                                   {"failover on an emulated link detours the delay line too", fun detour_emulated/0},
                                   {"emulated link going down mid-pump: the rest is detoured, not failed", fun emulated_down_mid_pump/0}]]}
   end}.

%% an emulated link (bandwidth only: messages leave the emulation at once)
%% in an outage: the first request fails and takes the link down; the
%% requests the same pump pass released after it must go to the alternate,
%% not be issued to the dead primary and dropped
emulated_down_mid_pump() ->
  {APid, APort} = raw_sink(a),
  PPort = free_port(),
  Conn = #{<<"linksProperties">> => #{<<"rf->p">> => #{<<"bandwidthKbps">> => 1000000,
                                                       <<"outages">> => [[0, 60000]]}}},
  Ctx = #{stats := Stats} = setup_rf(#{<<"failover">> => #{<<"failThreshold">> => 1}}, Conn, #{a => APort, p => PPort}),
  {ok, Link} = nerlTransport:link_for({rf, ?HOST, PPort}, nerlTransport:config()),
  Items = [nerlTransport:frame_item(?CLASS_DATA, "batch", <<"rf">>, [d], {data, N}) || N <- lists:seq(1, 5)],
  ok = nerlLinkSender:enqueue_many(Link, Items, nowait), % one message: one pump pass
  Got = [binary_to_term(F#nerl_frame.payload) || F <- rx_n_frames(a, 4)],
  ?assertEqual([{data, N} || N <- lists:seq(2, 5)], Got),
  ?assertEqual(1, link_stat(Stats, p, failed)),
  teardown(Ctx, [APid]).

%% failover on an emulated link (latency): the messages in the emulation
%% delay line when the link goes down are handed to the alternate as well,
%% not sent to the dead primary
detour_emulated() ->
  {APid, APort} = raw_sink(a),
  PPort = free_port(),
  Conn = #{<<"linksProperties">> => #{<<"rf->p">> => #{<<"latencyMs">> => 50}}},
  Ctx = #{stats := Stats} = setup_rf(#{<<"failover">> => #{<<"failThreshold">> => 1}}, Conn, #{a => APort, p => PPort}),
  ok = nerlTransport:send(rf, [d], "pass", fl1),
  [ok = nerlTransport:send(rf, [d], "batch", {data, N}) || N <- lists:seq(1, 5)],
  Got = [binary_to_term(F#nerl_frame.payload) || F <- rx_n_frames(a, 6)],
  ?assertEqual([fl1 | [{data, N} || N <- lists:seq(1, 5)]], Got),
  ?assertEqual(0, link_stat(Stats, p, failed)),
  teardown(Ctx, [APid]).

%% revert auto: the link goes down while a second request is still in flight
%% (draining); the probe that falls due meanwhile must not be lost, so once
%% the primary listens again the link reverts
probe_while_draining() ->
  {APid, APort} = raw_sink(a),
  PPort = free_port(),
  Routing = #{<<"failover">> => #{<<"failThreshold">> => 1, <<"revert">> => <<"auto">>,
                                  <<"holdDownMs">> => 0, <<"revertQuietMs">> => 50}},
  Ctx = #{stats := Stats} = setup_rf(Routing, #{}, #{a => APort, p => PPort}, 2),
  {ok, Link} = nerlTransport:link_for({rf, ?HOST, PPort}, nerlTransport:config()),
  LPid = Link#link_ref.pid,
  [Conn] = [C || {raw, C} <- tuple_to_list(sys:get_state(LPid)), is_pid(C)],
  erlang:suspend_process(Conn), % the connection process holds both requests
  Items = [nerlTransport:legacy_item(?CLASS_DATA, [D], "batch", {n, D}, undefined) || D <- [d, d2]],
  ok = nerlLinkSender:enqueue_many(Link, Items, nowait),
  wait_until(fun() -> maps:get(inflight, nerlLinkSender:info(LPid)) =:= 2 end),
  [Inflight] = [M || M <- tuple_to_list(sys:get_state(LPid)), is_map(M), map_size(M) =:= 2,
                     lists:all(fun is_reference/1, maps:keys(M))],
  [{_, Ref1} | _] = lists:sort([{maps:get(seq, P), R} || {R, P} <- maps:to_list(Inflight)]),
  %% what the connection process reports when the first request cannot connect
  LPid ! {http_batch, 0, [{Ref1, {error, {connect_failed, econnrefused}}}]},
  wait_until(fun() -> maps:get(shim, nerlLinkSender:info(LPid)) =:= draining end),
  timer:sleep(50), % the probe (holdDownMs 0) falls due while draining
  erlang:resume_process(Conn),
  %% the primary listens again
  {ok, L} = gen_tcp:listen(PPort, [binary, {active, false}, {reuseaddr, true}]),
  Test = self(),
  PPid = spawn(fun() -> sink_accept(L, p, Test) end),
  ok = gen_tcp:controlling_process(L, PPid),
  wait_until(fun() -> maps:get(down, nerlLinkSender:info(LPid)) =:= false end, 500),
  ?assertEqual(off, maps:get(shim, nerlLinkSender:info(LPid))),
  ?assertEqual(1, link_stat(Stats, p, down_events)),
  teardown(Ctx, [APid, PPid]).

%%% ==================================================================
%%% Raw sink: answers 200 to every request, reports {raw, Name, Path, Body}
%%% ==================================================================
raw_sink(Name) ->
  Test = self(),
  {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, Port} = inet:port(L),
  Pid = spawn(fun() -> sink_accept(L, Name, Test) end),
  ok = gen_tcp:controlling_process(L, Pid),
  {Pid, Port}.

sink_accept(L, Name, Test) ->
  case gen_tcp:accept(L) of
    {ok, S} ->
      Pid = spawn(fun() -> receive owner -> sink_loop(S, Name, Test, <<>>) end end),
      ok = gen_tcp:controlling_process(S, Pid),
      Pid ! owner,
      sink_accept(L, Name, Test);
    _ -> ok
  end.

sink_loop(S, Name, Test, Buf) ->
  case request(S, Buf) of
    {ok, Path, Body, Rest} ->
      Test ! {raw, Name, Path, Body},
      ok = gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\ncontent-length: 0\r\n\r\n">>),
      sink_loop(S, Name, Test, Rest);
    closed -> ok
  end.

request(S, Buf) ->
  case binary:split(Buf, <<"\r\n\r\n">>) of
    [Head, Rest] ->
      [ReqLine | Lines] = binary:split(Head, <<"\r\n">>, [global]),
      [_, Path | _] = binary:split(ReqLine, <<" ">>, [global]),
      Len = hd([binary_to_integer(string:trim(V)) || Line <- Lines, [K, V] <- [binary:split(Line, <<":">>)],
                                                     string:lowercase(K) =:= <<"content-length">>] ++ [0]),
      body(S, Path, Len, Rest);
    [_] ->
      case gen_tcp:recv(S, 0) of
        {ok, More} -> request(S, <<Buf/binary, More/binary>>);
        _ -> closed
      end
  end.

body(_S, Path, Len, Buf) when byte_size(Buf) >= Len ->
  <<Body:Len/binary, Rest/binary>> = Buf,
  {ok, Path, Body, Rest};
body(S, Path, Len, Buf) ->
  case gen_tcp:recv(S, 0) of
    {ok, More} -> body(S, Path, Len, <<Buf/binary, More/binary>>);
    _ -> closed
  end.

%% frames received by sink Name (probes, empty bodies, are skipped)
rx_frames(Name) ->
  receive
    {raw, Name, <<"/nerlFrame">>, <<>>} -> rx_frames(Name);
    {raw, Name, <<"/nerlFrame">>, Body} -> {ok, Fs} = nerlFrame:decode_all(Body), Fs
  after ?RX_TIMEOUT -> error({no_frames, Name})
  end.

%% N frames received by sink Name (a request may carry several)
rx_n_frames(Name, N) -> rx_n_frames(Name, N, []).
rx_n_frames(_Name, N, Acc) when N =< 0 -> Acc;
rx_n_frames(Name, N, Acc) ->
  Fs = rx_frames(Name),
  rx_n_frames(Name, N - length(Fs), Acc ++ Fs).

rx_none(Name, Ms) ->
  receive
    {raw, Name, <<"/nerlFrame">>, <<>>} -> rx_none(Name, Ms);
    {raw, Name, _, _} = M -> error({unexpected, M})
  after Ms -> ok
  end.

%%% ==================================================================
%%% Fixture
%%% ==================================================================
free_port() ->
  {ok, L} = gen_tcp:listen(0, [{reuseaddr, true}]),
  {ok, P} = inet:port(L),
  gen_tcp:close(L),
  P.

%% rf -> {p, a} -> {d, d2}; rf has failover on; Routing: nerlnetSettings.routing;
%% Conn: conn json (routing, linksProperties); Ports: #{Name => Port}
setup_rf(Routing, Conn, Ports) -> setup_rf(Routing, Conn, Ports, 1).

setup_rf(Routing, Conn, Ports, Pipelining) ->
  nerlTransport_tests:flush(),
  G = nerlRouterPolicies_tests:topology([{rf, p}, {rf, a}, {p, d}, {a, d}, {p, d2}, {a, d2}], Ports),
  Settings = #{<<"transport">> => #{<<"wire">> => <<"frame">>, <<"pipelining">> => Pipelining}, <<"routing">> => Routing},
  DC = #{<<"routers">> => [#{<<"name">> => <<"rf">>, <<"policy">> => <<"0">>, <<"failover">> => <<"true">>},
                           #{<<"name">> => <<"p">>, <<"policy">> => <<"0">>},
                           #{<<"name">> => <<"a">>, <<"policy">> => <<"0">>}],
         <<"nerlnetSettings">> => Settings},
  {ok, T, _, _} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC, conn => Conn}),
  {ok, LP} = nerlLinksProperties:parse(Conn#{<<"connectionsMap">> => #{}}, G),
  nerlRouterPolicies_tests:configure(Settings, #{graph => G, routing => T, links_properties => LP}),
  Stats = ets:new(rf_stats, [set, public]),
  ok = nerlTransport:register_entity(rf, #{graph => G, stats_ets => Stats}),
  nerlTransport:set_origin(rf),
  #{graph => G, tables => T, stats => Stats}.

teardown(#{graph := G}, Pids) ->
  nerlTransport:unregister_entity(rf),
  nerlTransport:reset(),
  [exit(P, kill) || P <- Pids],
  digraph:delete(G).

stat(Ets, Key) ->
  case ets:lookup(Ets, Key) of
    [{_, V}] -> V;
    [] -> 0
  end.

link_stat(Ets, Peer, Stat) -> stat(Ets, nerlLinkSender:stat_key(Peer, Stat)).

wait_until(Fun) -> wait_until(Fun, 300).
wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.

%%% ==================================================================
%%% Tests
%%% ==================================================================

%% a link without failover: telemetry only
health() ->
  PPort = free_port(),
  Ctx = #{stats := Stats} = setup_rf(#{<<"failover">> => #{<<"failThreshold">> => 2}}, #{}, #{p => PPort}),
  Key = {rf2, ?HOST, PPort},
  ok = nerlTransport:register_entity(rf2, #{graph => maps:get(graph, Ctx), stats_ets => Stats}),
  Item = fun(N) -> nerlTransport:final_legacy_item(?CLASS_DATA, p, "batch", {n, N}) end,
  ok = nerlTransport:enqueue(Key, Item(1), nowait),
  wait_until(fun() -> link_stat(Stats, p, failed) =:= 1 end),
  ?assertEqual(0, link_stat(Stats, p, down)),
  ok = nerlTransport:enqueue(Key, Item(2), nowait),
  wait_until(fun() -> link_stat(Stats, p, down) =:= 1 end),
  ?assertEqual(1, link_stat(Stats, p, down_events)),
  %% the peer comes up: the first answer brings the link up
  {ok, L} = gen_tcp:listen(PPort, [binary, {active, false}, {reuseaddr, true}]),
  Test = self(),
  Pid = spawn(fun() -> {ok, S} = gen_tcp:accept(L), sink_loop(S, p, Test, <<>>) end),
  ok = gen_tcp:controlling_process(L, Pid),
  ok = nerlTransport:enqueue(Key, Item(3), nowait),
  receive {raw, p, <<"/batch">>, B} -> ?assertEqual({n, 3}, binary_to_term(B)) after ?RX_TIMEOUT -> error(not_up) end,
  wait_until(fun() -> link_stat(Stats, p, down) =:= 0 end),
  ?assertEqual(1, link_stat(Stats, p, down_events)),
  nerlTransport:unregister_entity(rf2),
  teardown(Ctx, [Pid]).

detour() ->
  {APid, APort} = raw_sink(a),
  PPort = free_port(),
  Conn = #{<<"routing">> => #{<<"staticRoutes">> => #{<<"rf">> => #{<<"d2">> => <<"p">>}}}},
  Ctx = #{stats := Stats, tables := T} =
    setup_rf(#{<<"ttl">> => 9, <<"failover">> => #{<<"failThreshold">> => 2}}, Conn, #{a => APort, p => PPort}),
  ?assertMatch({p, _, PPort}, nerlTransport:route(rf, d)),
  ?assertEqual({a, node}, nerlRouting:alternate(T, rf, d)),
  %% fl (2 retries): the first attempt and the first retry fail, the link goes
  %% down and the re-queued message is detoured
  ok = nerlTransport:send(rf, [d], "pass", {fl, 1}),
  [F1] = rx_frames(a),
  ?assertEqual([<<"d">>], F1#nerl_frame.dsts),
  ?assertEqual(?FRAME_FLAG_REROUTED, F1#nerl_frame.flags band ?FRAME_FLAG_REROUTED),
  ?assertEqual(9, F1#nerl_frame.ttl),
  ?assertEqual({fl, 1}, binary_to_term(F1#nerl_frame.payload)),
  ?assertEqual(1, link_stat(Stats, p, down)),
  ?assertEqual(1, link_stat(Stats, p, down_events)),
  %% later frames go straight to the alternate, in order
  [ok = nerlTransport:send(rf, [d], "batch", {data, N}) || N <- lists:seq(1, 5)],
  Data = rx_n_frames(a, 5),
  ?assertEqual([{data, N} || N <- lists:seq(1, 5)], [binary_to_term(F#nerl_frame.payload) || F <- Data]),
  ?assertEqual(6, stat(Stats, 'router.detours')),
  ?assertEqual(6, link_stat(Stats, p, detoured)),
  %% a frame detoured once is never detoured again
  Rerouted = (nerlFrame:new(?CLASS_DATA, 77, "batch", <<"far">>, [d], term_to_binary(twice)))#nerl_frame{
               flags = ?FRAME_FLAG_LAST bor ?FRAME_FLAG_REROUTED, ttl = 5},
  {ok, _, _} = nerlTransport:forward_frames(rf, [Rerouted], nowait),
  wait_until(fun() -> stat(Stats, 'router.detour_dropped') =:= 1 end),
  rx_none(a, 100),
  %% a statically routed destination stays on the primary
  ok = nerlTransport:send(rf, [d2], "batch", static),
  rx_none(a, 200),
  ?assertEqual(6, stat(Stats, 'router.detours')),
  {ok, Link} = nerlLinkRegistry:lookup_link({rf, ?HOST, PPort}),
  ?assertMatch(#{shim := on, down := true}, nerlLinkSender:info(Link#link_ref.pid)),
  teardown(Ctx, [APid]).

%% outages: [[0, 400]] on src -> k: nothing reaches k during the window
outages() ->
  {KPid, KPort} = raw_sink(k),
  nerlTransport_tests:flush(),
  G = nerlRouterPolicies_tests:topology([{src, k}], #{k => KPort}),
  {ok, LP} = nerlLinksProperties:parse(#{<<"connectionsMap">> => #{},
                                         <<"linksProperties">> => #{<<"src->k">> => #{<<"outages">> => [[0, 400]]}}}, G),
  nerlRouterPolicies_tests:configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>}}, #{graph => G, links_properties => LP}),
  T0 = erlang:monotonic_time(millisecond),
  Stats = ets:new(src_stats, [set, public]),
  ok = nerlTransport:register_entity(src, #{graph => G, stats_ets => Stats}),
  nerlTransport:set_origin(src),
  ok = nerlTransport:send(src, [k], "batch", lost),
  wait_until(fun() -> link_stat(Stats, k, failed) =:= 1 end),
  rx_none(k, 50),
  ?assert(erlang:monotonic_time(millisecond) - T0 < 400),
  timer:sleep(max(0, 420 - (erlang:monotonic_time(millisecond) - T0))),
  ok = nerlTransport:send(src, [k], "batch", delivered),
  [F] = rx_frames(k),
  ?assertEqual(delivered, binary_to_term(F#nerl_frame.payload)),
  ?assertEqual(0, link_stat(Stats, k, down)), % one failure: below failThreshold 3
  nerlTransport:unregister_entity(src),
  nerlTransport:reset(),
  exit(KPid, kill),
  digraph:delete(G).

%% revert auto: an outage of rf -> p takes the link down, frames go to a;
%% after the outage the probe is answered, the alternates are quiet and the
%% link carries frames again
revert_auto() ->
  {APid, APort} = raw_sink(a),
  {PPid, PPort} = raw_sink(p),
  Conn = #{<<"linksProperties">> => #{<<"rf->p">> => #{<<"outages">> => [[0, 500]]}}},
  Routing = #{<<"failover">> => #{<<"failThreshold">> => 1, <<"revert">> => <<"auto">>,
                                  <<"holdDownMs">> => 200, <<"revertQuietMs">> => 100}},
  Ctx = #{stats := Stats} = setup_rf(Routing, Conn, #{a => APort, p => PPort}),
  T0 = erlang:monotonic_time(millisecond),
  ok = nerlTransport:send(rf, [d], "pass", during), % fl: re-queued after the failure, then detoured
  [F1] = rx_frames(a),
  ?assertEqual(during, binary_to_term(F1#nerl_frame.payload)),
  ?assert(erlang:monotonic_time(millisecond) - T0 < 500),
  wait_until(fun() -> link_stat(Stats, p, down) =:= 0 end, 500),
  ?assert(erlang:monotonic_time(millisecond) - T0 >= 500),
  ok = nerlTransport:send(rf, [d], "batch", after_outage),
  [F2] = rx_frames(p),
  ?assertEqual(after_outage, binary_to_term(F2#nerl_frame.payload)),
  ?assertEqual(0, F2#nerl_frame.flags band ?FRAME_FLAG_REROUTED),
  ?assertEqual(1, link_stat(Stats, p, down_events)),
  teardown(Ctx, [APid, PPid]).
