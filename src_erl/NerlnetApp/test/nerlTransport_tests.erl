%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the transport (nerlTransport, nerlLinkSender,
%%% nerlFrameHandler, routerGenserver) on localhost, without a cluster:
%%% frame and legacy delivery, chunking, downgrade, mixed frame/legacy
%%% listeners, WRR order and ordering guarantees, drop policy counters,
%%% reassembly timeout, router pass-through / TTL, routerGenserver enqueue-only
%%% behaviour, apiServer legacy hop and the local fast path.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTransport_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

%% cowboy handler (legacy sinks, gated frame sink) and K7 dispatch of the test sinks
-export([init/2, dispatch/3]).
%% shared with the link emulation tests
-export([setup/0, cleanup/1, configure/1, configure/2, frame_sink/1, legacy_sink/1, graph/1, register_src/1,
         stop_sinks/1, stat/3, flush/0]).

-define(HOST, "127.0.0.1").
-define(RX_TIMEOUT, 5000).

%%% ==================================================================
%%% Fixture
%%% ==================================================================
transport_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun(_) ->
       {inorder,
        [{"frame unicast and chunked delivery", fun frame_delivery/0},
         {"mixed frame / legacy listeners and downgrade", fun mixed_listeners/0},
         {"first message chunked to a legacy listener", fun downgrade_while_chunking/0},
         {"WRR, per-destination order and barriers on a blocked link", fun ordering/0},
         {"drop policy and counters", fun drop_policy/0},
         {"reassembly and timeout", fun reassembly_timeout/0},
         {"router pass-through and TTL", fun router_pass_through/0},
         {"routerGenserver only enqueues", fun router_enqueue_only/0},
         {"legacy wire through the router", fun legacy_via_router/0},
         {"apiServer is always reached with legacy requests", fun api_server_legacy/0},
         {"local fast path", fun local_fast_path/0},
         {"an entity never routes to itself through a cycle", fun no_self_route/0},
         {"router answers a statistics request addressed to itself", fun router_own_statistics/0}]}
   end}.

setup() ->
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, error),
  Holder = case ets:whereis(nerlnet_data) of
             undefined ->
               Self = self(),
               P = spawn(fun() ->
                             ets:new(nerlnet_data, [named_table, public, set]),
                             Self ! ets_ready,
                             receive stop -> ok end
                         end),
               receive ets_ready -> ok end,
               P;
             _ -> undefined
           end,
  nerlTransport:ensure_started(),
  Holder.

cleanup(Holder) ->
  nerlTransport:reset(),
  catch ets:delete(nerlnet_data, nerlnet_settings),
  case Holder of
    undefined -> ok;
    _ -> Holder ! stop
  end,
  logger:set_primary_config(level, notice).

%% transport settings (K6) + fresh transport configuration
configure(Transport) -> configure(Transport, #{}).

configure(Transport, Opts) ->
  {ok, S} = nerlSettings:parse(#{<<"batchSize">> => 1, <<"frequency">> => 1, <<"transport">> => Transport}),
  nerlSettings:store(S),
  ok = nerlTransport:configure(Opts).

%%% ------------------------------------------------------------------
%%% Sinks
%%% ------------------------------------------------------------------

%% frame sink: /nerlFrame (frames to the test process) + legacy /:action
frame_sink(Name) ->
  Routes = [{"/nerlFrame", nerlFrameHandler, #{entity => Name, actions => #{}, default => {?MODULE, #{test => self(), name => Name}}}},
            {"/:action", ?MODULE, {legacy, self(), Name}}],
  start_sink(Name, Routes).

%% legacy-only sink: /nerlFrame answers 404 like an older Nerlnet entity
legacy_sink(Name) ->
  Routes = [{"/nerlFrame", noMatchingRouteHandler, [Name]},
            {"/:action", ?MODULE, {legacy, self(), Name}}],
  start_sink(Name, Routes).

%% frame sink whose requests wait until release_gate/1 (all frames local)
gated_sink(Name) ->
  persistent_term:put({?MODULE, gate, Name}, closed),
  Inner = #{entity => undefined, actions => #{}, default => {?MODULE, #{test => self(), name => Name}}},
  start_sink(Name, [{"/nerlFrame", ?MODULE, {gate, Name, Inner}}]).

release_gate(Name) -> persistent_term:put({?MODULE, gate, Name}, open).

start_sink(Name, Routes) ->
  Listener = {?MODULE, Name},
  catch cowboy:stop_listener(Listener),
  {ok, _} = cowboy:start_clear(Listener, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
  ranch:get_port(Listener).

stop_sinks(Names) -> [catch cowboy:stop_listener({?MODULE, N}) || N <- Names], ok.

init(Req0, {gate, Name, Inner}) ->
  wait_gate(Name),
  nerlFrameHandler:init(Req0, Inner);
init(Req0, State = {legacy, Pid, Name}) ->
  Action = cowboy_req:binding(action, Req0),
  {Req1, Body} = nerl_tools:read_full_body(Req0),
  CType = cowboy_req:header(<<"content-type">>, Req0),
  Pid ! {legacy, Name, Action, CType, Body},
  {ok, cowboy_req:reply(200, #{}, <<>>, Req1), State}.

wait_gate(Name) ->
  case persistent_term:get({?MODULE, gate, Name}, open) of
    open -> ok;
    closed -> timer:sleep(5), wait_gate(Name)
  end.

dispatch(Action, Payload, #{test := Pid, name := Name}) ->
  Pid ! {frame, Name, Action, Payload},
  ok;
dispatch(Action, Payload, [Pid]) ->
  Pid ! {fast, Action, Payload},
  ok.

%% communication graph: src (this test) linked to every node
graph(Nodes) ->
  G = digraph:new(),
  digraph:add_vertex(G, src, {?HOST, 1, dev}),
  lists:foreach(fun({Name, Port}) ->
                    digraph:add_vertex(G, Name, {?HOST, Port, dev}),
                    digraph:add_edge(G, src, Name),
                    digraph:add_edge(G, Name, src)
                end, Nodes),
  G.

register_src(G) ->
  Stats = ets:new(src_stats, [set, public]),
  ok = nerlTransport:register_entity(src, #{graph => G, stats_ets => Stats}),
  nerlTransport:set_origin(src),
  Stats.

rx_frame(Name) ->
  receive {frame, Name, Action, Payload} -> {Action, binary_to_term(Payload)}
  after ?RX_TIMEOUT -> error({no_frame, Name})
  end.

rx_legacy(Name) ->
  receive {legacy, Name, Action, _CType, Body} -> {Action, Body}
  after ?RX_TIMEOUT -> error({no_legacy, Name})
  end.

flush() -> receive _ -> flush() after 0 -> ok end.

stat(Ets, Peer, Stat) ->
  case ets:lookup(Ets, nerlLinkSender:stat_key(Peer, Stat)) of
    [{_, V}] -> V;
    [] -> 0
  end.

rx_n(Name, N) ->
  [begin
     receive {frame, Name, _A, P} -> binary_to_term(P)
     after ?RX_TIMEOUT -> error({timeout, Name, I})
     end
   end || I <- lists:seq(1, N)].

%%% ==================================================================
%%% Tests
%%% ==================================================================
frame_delivery() ->
  configure(#{<<"wire">> => <<"frame">>, <<"maxChunkBytes">> => 65536}),
  P1 = frame_sink(k1),
  G = graph([{k1, P1}]),
  Stats = register_src(G),
  Small = {s1, k1, "w1", 1, <<1, 2, 3>>},
  ok = nerlTransport:send(src, [k1], "batch", Small),
  ?assertEqual({<<"batch">>, Small}, rx_frame(k1)),
  Big = {big, crypto:strong_rand_bytes(300000)}, % 5 chunks
  ok = nerlTransport:send(src, [k1], "batch", Big),
  ?assertEqual({<<"batch">>, Big}, rx_frame(k1)),
  timer:sleep(50),
  ?assertEqual(2, stat(Stats, <<"k1">>, msgs_sent)),
  ?assert(stat(Stats, <<"k1">>, bytes_sent) > 300000),
  ?assertEqual([], nerlFrameReassembler:pending()),
  stop_sinks([k1]),
  digraph:delete(G).

mixed_listeners() ->
  configure(#{<<"wire">> => <<"frame">>, <<"maxChunkBytes">> => 65536}),
  P1 = frame_sink(k1),
  P2 = legacy_sink(k2),
  G = graph([{k1, P1}, {k2, P2}]),
  register_src(G),
  Downgrades0 = maps:get(?STAT_LINK_DOWNGRADES, nerlTransport:counters(), 0),
  Body = {hello, 1},
  ok = nerlTransport:send(src, [k1], "batch", Body),
  ok = nerlTransport:send(src, [k2], "batch", Body),
  ?assertEqual({<<"batch">>, Body}, rx_frame(k1)),
  {<<"batch">>, LegacyBody} = rx_legacy(k2),
  ?assertEqual(Body, binary_to_term(LegacyBody)),
  %% the k2 link stays legacy, also for chunk-sized messages
  Big = {big, crypto:strong_rand_bytes(200000)},
  ok = nerlTransport:send(src, [k2], "batch", Big),
  {<<"batch">>, LegacyBig} = rx_legacy(k2),
  ?assertEqual(Big, binary_to_term(LegacyBig)),
  ?assertEqual(Downgrades0 + 1, maps:get(?STAT_LINK_DOWNGRADES, nerlTransport:counters())),
  Infos = nerlTransport:links_info(),
  [K2Info] = [I || I = #{peer := <<"k2">>} <- Infos],
  [K1Info] = [I || I = #{peer := <<"k1">>} <- Infos],
  ?assertMatch(#{wire := legacy, downgraded := true}, K2Info),
  ?assertMatch(#{wire := frame, downgraded := false}, K1Info),
  stop_sinks([k1, k2]),
  digraph:delete(G).

downgrade_while_chunking() ->
  configure(#{<<"wire">> => <<"frame">>, <<"maxChunkBytes">> => 65536}),
  P3 = legacy_sink(k3),
  G = graph([{k3, P3}]),
  register_src(G),
  Big = {big, crypto:strong_rand_bytes(250000)},
  ok = nerlTransport:send(src, [k3], "batch", Big),
  ok = nerlTransport:send(src, [k3], "end_stream", after_big),
  {<<"batch">>, B1} = rx_legacy(k3),
  ?assertEqual(Big, binary_to_term(B1)),
  {<<"end_stream">>, B2} = rx_legacy(k3),
  ?assertEqual(after_big, binary_to_term(B2)),
  stop_sinks([k3]),
  digraph:delete(G).

ordering() ->
  configure(#{<<"wire">> => <<"frame">>}),
  flush(),
  Port = gated_sink(kg),
  G = graph([{kg, Port}]),
  register_src(G),
  Send = fun(Dests, Action, Tag) -> ok = nerlTransport:send_via(?HOST, Port, Dests, Action, Tag) end,
  Send([x0], "batch", first), % in flight, held by the gate
  timer:sleep(100),
  Send([x1], "batch", d1),
  Send([x1], "batch", d2),
  Send([x2], "statistics", b1),
  Send([x3], "pass", f1),
  Send([x4], "clientIdle", c1),
  Send([x1], "clientIdle", c_after_x1), % same destination as d1/d2: must not overtake them
  Send([x5], "sourceDone", barrier),    % barrier: after everything queued before it
  Send([x6], "clientReady", c2),
  timer:sleep(100),
  release_gate(kg),
  Order = rx_n(kg, 9),
  ?assertEqual(first, hd(Order)),
  Pos = fun(T) -> length(lists:takewhile(fun(X) -> X =/= T end, Order)) end,
  %% control before fl before data/bulk
  ?assert(Pos(c1) < Pos(f1)),
  ?assert(Pos(f1) < Pos(d1)),
  ?assert(Pos(d1) < Pos(d2)),
  ?assert(Pos(f1) < Pos(b1)),
  %% per destination order and barrier
  ?assert(Pos(d2) < Pos(c_after_x1)),
  ?assert(lists:all(fun(T) -> Pos(T) < Pos(barrier) end, [d1, d2, b1, f1, c1, c_after_x1])),
  stop_sinks([kg]),
  digraph:delete(G).

drop_policy() ->
  configure(#{<<"wire">> => <<"frame">>,
              <<"queueLimits">> => #{<<"data">> => 2, <<"bulk">> => 1, <<"fl">> => 1}}),
  flush(),
  Port = gated_sink(kd),
  G = graph([{kd, Port}]),
  Stats = register_src(G),
  Key = {src, ?HOST, Port},
  Item = fun(Class, Tag) -> nerlTransport:frame_item(Class, "x", <<"src">>, [x], Tag) end,
  ok = nerlTransport:enqueue(Key, Item(?CLASS_DATA, inflight), nowait),
  timer:sleep(100), % taken by the link (held by the gate)
  ok = nerlTransport:enqueue(Key, Item(?CLASS_DATA, d1), nowait),
  ok = nerlTransport:enqueue(Key, Item(?CLASS_DATA, d2), nowait),
  ?assertEqual({error, queue_full}, nerlTransport:enqueue(Key, Item(?CLASS_DATA, d3), nowait)),
  ?assertEqual(1, stat(Stats, <<"kd">>, dropped_queue)),
  ok = nerlTransport:enqueue(Key, Item(?CLASS_BULK, b1), nowait),
  ?assertEqual({error, queue_full}, nerlTransport:enqueue(Key, Item(?CLASS_BULK, b2), nowait)),
  %% control is unbounded, fl over its limit is accepted (never dropped)
  [ok = nerlTransport:enqueue(Key, Item(?CLASS_CONTROL, {c, I}), nowait) || I <- lists:seq(1, 20)],
  ok = nerlTransport:enqueue(Key, Item(?CLASS_FL, f1), nowait),
  ok = nerlTransport:enqueue(Key, Item(?CLASS_FL, f2), nowait),
  %% a waiting sender gives up after its admission time
  T0 = erlang:monotonic_time(millisecond),
  ?assertEqual({error, queue_full}, nerlTransport:enqueue(Key, Item(?CLASS_DATA, d4), {wait, 150})),
  ?assert(erlang:monotonic_time(millisecond) - T0 >= 140),
  ?assertEqual(3, stat(Stats, <<"kd">>, dropped_queue)),
  ?assert(stat(Stats, <<"kd">>, queue_max) >= 20),
  %% a waiting sender is admitted when room frees up
  Self = self(),
  spawn(fun() -> Self ! {waited, nerlTransport:enqueue(Key, Item(?CLASS_DATA, d5), {wait, 5000})} end),
  timer:sleep(50),
  release_gate(kd),
  receive {waited, R} -> ?assertEqual(ok, R) after ?RX_TIMEOUT -> error(no_admission) end,
  Delivered = rx_n(kd, 27),
  ?assertEqual(lists:sort([inflight, d1, d2, b1, f1, f2, d5 | [{c, I} || I <- lists:seq(1, 20)]]), lists:sort(Delivered)),
  stop_sinks([kd]),
  digraph:delete(G).

reassembly_timeout() ->
  F = nerlFrame:new(?CLASS_DATA, 77, "batch", s, [k], crypto:strong_rand_bytes(1000)),
  [C0, C1, C2, C3] = nerlFrame:chunk(F, 250),
  ?assertEqual(incomplete, nerlFrameReassembler:add(key_a, C2)),
  ?assertEqual(incomplete, nerlFrameReassembler:add(key_a, C0)),
  ?assertEqual(incomplete, nerlFrameReassembler:add(key_a, C0)), % duplicate ignored
  ?assertEqual(incomplete, nerlFrameReassembler:add(key_a, C3)),
  ?assertEqual({complete, F#nerl_frame.payload}, nerlFrameReassembler:add(key_a, C1)),
  ?assertEqual(incomplete, nerlFrameReassembler:add(key_b, C1)),
  ?assert(lists:member(key_b, nerlFrameReassembler:pending())),
  T0 = maps:get(?STAT_REASSEMBLY_TIMEOUTS, nerlTransport:counters(), 0),
  ok = nerlFrameReassembler:set_timeout(1),
  timer:sleep(10),
  ?assertEqual(1, nerlFrameReassembler:sweep()),
  ok = nerlFrameReassembler:set_timeout(?REASSEMBLY_TIMEOUT_MS),
  ?assertEqual([], nerlFrameReassembler:pending()),
  ?assertEqual(T0 + 1, maps:get(?STAT_REASSEMBLY_TIMEOUTS, nerlTransport:counters())).

%% src -> router r9 -> k1 with frames; a frame with TTL 1 is dropped at r9
router_pass_through() ->
  configure(#{<<"wire">> => <<"frame">>, <<"maxChunkBytes">> => 65536}),
  flush(),
  P1 = frame_sink(k1),
  {RouterPort, RouterPid, G} = start_router(r9, [{k1, P1}]),
  Body = {via, router},
  ok = nerlTransport:send_via(?HOST, RouterPort, [k1], "batch", Body),
  ?assertEqual({<<"batch">>, Body}, rx_frame(k1)),
  Big = {via, crypto:strong_rand_bytes(200000)}, % chunks forwarded as they are
  ok = nerlTransport:send_via(?HOST, RouterPort, [k1], "batch", Big),
  ?assertEqual({<<"batch">>, Big}, rx_frame(k1)),
  ?assert(length(nerlTransport:link_pids(r9)) >= 1),
  Ttl0 = maps:get(?STAT_TTL_EXPIRED, nerlTransport:counters(), 0),
  Frame = (nerlFrame:new(?CLASS_DATA, 5, "batch", src, [k1], term_to_binary(dead)))#nerl_frame{ttl = 1},
  {ok, {{_, 200, _}, _, _}} = httpc:request(post, {"http://127.0.0.1:" ++ integer_to_list(RouterPort) ++ "/nerlFrame", [],
                                                   ?FRAME_CONTENT_TYPE, iolist_to_binary(nerlFrame:encode(Frame))}, [], []),
  ?assertEqual(Ttl0 + 1, maps:get(?STAT_TTL_EXPIRED, nerlTransport:counters())),
  receive {frame, k1, _, _} -> error(ttl_not_enforced) after 200 -> ok end,
  stop_router(r9, RouterPid, G),
  stop_sinks([k1]).

start_router(Name, Nodes) ->
  Listener = {?MODULE, Name},
  catch cowboy:stop_listener(Listener),
  {ok, _} = cowboy:start_clear(Listener, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
  Port = ranch:get_port(Listener),
  G = digraph:new(),
  digraph:add_vertex(G, Name, {?HOST, Port, dev}),
  lists:foreach(fun({N, P}) ->
                    digraph:add_vertex(G, N, {?HOST, P, dev}),
                    digraph:add_edge(G, Name, N),
                    digraph:add_edge(G, N, Name)
                end, Nodes),
  Pid = routerGenserver:start_link({Name, undefined, G}),
  unlink(Pid),
  ok = cowboy:set_env(Listener, dispatch, nerlnetDeploy:compile_dispatch(Name, nerlnetDeploy:router_routes(Pid))),
  {Port, Pid, G}.

stop_router(Name, Pid, G) ->
  catch gen_server:stop(Pid),
  catch cowboy:stop_listener({?MODULE, Name}),
  nerlTransport:unregister_entity(Name),
  digraph:delete(G).

%% the router's next hop never answers: the router keeps serving its mailbox
router_enqueue_only() ->
  configure(#{<<"wire">> => <<"legacy">>}),
  {ok, LSock} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, BhPort} = inet:port(LSock),
  Acceptor = spawn(fun() -> blackhole(LSock) end),
  ok = gen_tcp:controlling_process(LSock, Acceptor),
  {_RouterPort, RouterPid, G} = start_router(r8, [{bh, BhPort}]),
  [gen_server:cast(RouterPid, {unicast, {bh, {"batch", {n, I}}}}) || I <- lists:seq(1, 100)],
  gen_server:cast(RouterPid, {unicast, {bh, {"clientIdle", ctrl}}}),
  T0 = erlang:monotonic_time(millisecond),
  _ = sys:get_state(RouterPid, 2000),
  ?assert(erlang:monotonic_time(millisecond) - T0 < 1000),
  ?assertEqual({message_queue_len, 0}, erlang:process_info(RouterPid, message_queue_len)),
  [Link] = nerlTransport:link_pids(r8),
  timer:sleep(50),
  #{inflight := Inflight, queue_lens := Lens} = nerlLinkSender:info(Link),
  ?assertEqual(1, Inflight),
  ?assertEqual(100, lists:sum(Lens)), % 101 messages: one in flight, the rest queued
  Stats = nerlTransport:entity_stats(r8),
  ?assertEqual(101, stats:get_messages_received(Stats)),
  ?assertEqual(101, stats:get_messages_sent(Stats)),
  stop_router(r8, RouterPid, G),
  exit(Acceptor, kill).

blackhole(LSock) ->
  case gen_tcp:accept(LSock) of
    {ok, Sock} -> Pid = spawn(fun() -> receive after infinity -> ok end end),
                  gen_tcp:controlling_process(Sock, Pid),
                  blackhole(LSock);
    _ -> ok
  end.

legacy_via_router() ->
  configure(#{<<"wire">> => <<"legacy">>}),
  flush(),
  P1 = frame_sink(k1),
  {RouterPort, RouterPid, G} = start_router(r7, [{k1, P1}]),
  Body = {legacy, path},
  ?assertMatch({ok, {{_, 200, _}, _, _}}, nerl_tools:http_router_request(?HOST, RouterPort, [k1], "batch", Body)),
  {<<"batch">>, LegacyBody} = rx_legacy(k1),
  ?assertEqual(Body, binary_to_term(LegacyBody)),
  ?assertEqual({error, empty_destinations}, nerl_tools:http_router_request(?HOST, RouterPort, [], "batch", Body)),
  stop_router(r7, RouterPid, G),
  stop_sinks([k1]).

api_server_legacy() ->
  configure(#{<<"wire">> => <<"frame">>}),
  flush(),
  PA = legacy_sink(apiServer),
  {RouterPort, RouterPid, G} = start_router(r6, [{apiServer, PA}]),
  ok = nerlTransport:send_via(?HOST, RouterPort, [apiServer], "flRound", {json, #{<<"round">> => 3}}),
  receive
    {legacy, apiServer, <<"flRound">>, CType, Json} ->
      ?assertEqual(<<"application/json">>, CType),
      ?assertEqual(#{<<"round">> => 3}, jsx:decode(Json, [return_maps]))
  after ?RX_TIMEOUT -> error(no_api_message)
  end,
  ok = nerlTransport:send_via(?HOST, RouterPort, [apiServer], "ackPy", "update_csv_done"),
  ?assertMatch({<<"ackPy">>, <<"update_csv_done">>}, rx_legacy(apiServer)),
  stop_router(r6, RouterPid, G),
  stop_sinks([apiServer]).

local_fast_path() ->
  configure(#{<<"wire">> => <<"frame">>, <<"localFastPath">> => true}),
  flush(),
  G = graph([{kf, 9}]), % no listener: only the fast path can deliver
  register_src(G),
  _Route = nerlFrameHandler:route([{"/batch", ?MODULE, [batch, self()]}]),
  ok = nerlLocalRegistry:bind(kf, self()),
  F0 = maps:get(?STAT_FAST_PATH, nerlTransport:counters(), 0),
  ok = nerlTransport:send(src, [kf], "batch", {fast, 1}),
  receive {fast, batch, P} -> ?assertEqual({fast, 1}, binary_to_term(P)) after ?RX_TIMEOUT -> error(no_fast_path) end,
  ?assertEqual(F0 + 1, maps:get(?STAT_FAST_PATH, nerlTransport:counters())),
  digraph:delete(G).

%%% ==================================================================
%%% Pure tests
%%% ==================================================================
wrr_test() ->
  Weights = ?WRR_WEIGHTS,
  {Picks, _} = lists:mapfoldl(fun(_, Cur) -> nerlLinkSender:wrr_pick([0, 1, 2, 3], Cur, Weights) end,
                              {0, 0, 0, 0}, lists:seq(1, 15)),
  Count = fun(Q) -> length([P || P <- Picks, P =:= Q]) end,
  ?assertEqual([8, 4, 2, 1], [Count(Q) || Q <- [0, 1, 2, 3]]),
  ?assertEqual(0, hd(Picks)),
  %% smooth: two non-control picks never follow each other
  ?assertNot(lists:any(fun({A, B}) -> A =/= 0 andalso B =/= 0 end, lists:zip(lists:droplast(Picks), tl(Picks)))),
  {Picks2, _} = lists:mapfoldl(fun(_, Cur) -> nerlLinkSender:wrr_pick([2, 3], Cur, Weights) end,
                               {0, 0, 0, 0}, lists:seq(1, 30)),
  ?assertEqual(20, length([P || P <- Picks2, P =:= 2])).

class_of_test() ->
  ?assertEqual(?CLASS_CONTROL, nerlTransport:class_of("clientIdle")),
  ?assertEqual(?CLASS_CONTROL, nerlTransport:class_of(sourceDone)),
  ?assertEqual(?CLASS_CONTROL, nerlTransport:class_of(<<"end_stream">>)),
  ?assertEqual(?CLASS_CONTROL, nerlTransport:class_of("credit")),
  ?assertEqual(?CLASS_FL, nerlTransport:class_of("worker_to_worker_msg")),
  ?assertEqual(?CLASS_FL, nerlTransport:class_of("pass")),
  ?assertEqual(?CLASS_DATA, nerlTransport:class_of("batch")),
  ?assertEqual(?CLASS_DATA, nerlTransport:class_of("batchMulti")),
  ?assertEqual(?CLASS_BULK, nerlTransport:class_of("lossFunction")),
  ?assertEqual(?CLASS_BULK, nerlTransport:class_of("phaseResults")),
  ?assertEqual(?CLASS_BULK, nerlTransport:class_of("statistics")),
  ?assertEqual(?CLASS_BULK, nerlTransport:class_of("somethingNew")).

link_stats_encoding_test() ->
  Ets = stats:generate_stats_ets(),
  Key = nerlLinkSender:stat_key(<<"r1">>, msgs_sent),
  ?assertEqual('link.r1.msgs_sent', Key),
  ets:insert(Ets, {Key, 7}),
  Str = stats:encode_ets_to_http_bin_str(Ets),
  ?assertNotEqual(nomatch, string:find(Str, "link.r1.msgs_sent:7:int#")),
  ?assertEqual(nomatch, string:find(Str, "'")),
  ok = stats:communication_stats_reset(Ets),
  ?assertEqual(0, stats:get_value(Ets, Key)),
  ets:delete(Ets).

legacy_conversion_test() ->
  Payload = term_to_binary({a, "b", <<"c">>}),
  F = nerlFrame:new(?CLASS_DATA, 1, "batch", src, [c1], Payload),
  Item = #link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"c1">>], frame = F},
  #link_item{kind = legacy, path = "batch", body = B1} = nerlTransport:frame_to_legacy(<<"c1">>, Item, F),
  ?assertEqual(Payload, iolist_to_binary(B1)),
  #link_item{path = "unicast", body = B2} = nerlTransport:frame_to_legacy(<<"r1">>, Item, F),
  ?assertEqual({c1, {"batch", {a, "b", <<"c">>}}}, binary_to_term(iolist_to_binary(B2))),
  F2 = F#nerl_frame{dsts = [<<"c1">>, <<"c2">>]},
  #link_item{path = "broadcast", body = B3} = nerlTransport:frame_to_legacy(<<"r1">>, Item, F2),
  ?assertEqual({[c1, c2], {"batch", {a, "b", <<"c">>}}}, binary_to_term(iolist_to_binary(B3))).

%% digraph:get_short_path(G, r1, r1) returns the cycle r1 -> api -> r1: routing
%% an entity to itself must not pick the first hop of that cycle
no_self_route() ->
  configure(#{}),
  G = digraph:new(),
  digraph:add_vertex(G, r1, {?HOST, 9101, dev}),
  digraph:add_vertex(G, api, {?HOST, 9102, dev}),
  digraph:add_edge(G, r1, api),
  digraph:add_edge(G, api, r1),
  ok = nerlTransport:register_entity(r1, #{graph => G, stats_ets => ets:new(r1_stats, [set, public])}),
  ?assertEqual(no_route, nerlTransport:route(r1, r1)),
  ?assertEqual(no_route, nerlTransport:route(r1, <<"r1">>)),
  ?assertMatch({api, _, 9102}, nerlTransport:route(r1, api)),
  digraph:delete(G).

%% the main server asks a router for its statistics with /unicast or /broadcast
%% naming the router itself: the router must answer with its own statistics to
%% the main server instead of routing the request (a cycle through the graph)
router_own_statistics() ->
  configure(#{<<"wire">> => <<"legacy">>}),
  flush(),
  PM = legacy_sink(mainServer),
  {_RouterPort, RouterPid, G} = start_router(r5, [{mainServer, PM}]),
  gen_server:cast(RouterPid, {unicast, {r5, {"statistics", []}}}),
  {<<"statistics">>, B1} = rx_legacy(mainServer),
  ?assertMatch({r5, _}, binary_to_term(B1)),
  gen_server:cast(RouterPid, {broadcast, {["r5"], {"statistics", []}}}),
  {<<"statistics">>, B2} = rx_legacy(mainServer),
  ?assertMatch({r5, _}, binary_to_term(B2)),
  Stats = nerlTransport:entity_stats(r5),
  ?assertEqual(0, stats:get_messages_dropped(Stats)),
  stop_router(r5, RouterPid, G),
  stop_sinks([mainServer]).
