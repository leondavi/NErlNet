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
-define(SINK_IDLE_MS, 200). % scripted sinks close idle connections after this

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
         {"router answers a statistics request addressed to itself", fun router_own_statistics/0},
         {"after the peer closed an idle connection nothing is lost and order is kept", fun idle_close_resend/0},
         {"a 5xx on control: later control to the same destination stays behind it", fun retry_keeps_order/0},
         {"the same on an emulated link (latency): the retry is not overtaken", fun retry_keeps_order_emulated/0},
         {"control survives a burst of failures longer than 300 ms (clientIdle lost = run hangs)", fun control_retry_burst/0},
         {"pipelining 2 and connection: close: unanswered requests re-sent in order", fun pipelined_close_order/0},
         {"window 2: a 5xx on a data post never reorders a later control message", fun data_5xx_keeps_control_order/0},
         {"control is never issued while a retryable request is in flight", fun control_waits_for_retryable/0},
         {"the chunks of one message are pipelined", fun chunks_pipelined/0},
         {"a frame message above the frame limit is refused", fun oversize_message_refused/0},
         {"HTTP client: split, chunked, pipelined and close-delimited responses", fun http_client_responses/0},
         {"a held request is not examined again in full for every queued message", fun held_request_cost/0}]}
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

init(Req0, State = {script, Pid, Name}) ->
  Action = cowboy_req:binding(action, Req0),
  {Req1, Body} = nerl_tools:read_full_body(Req0),
  Tag = case catch binary_to_term(Body) of
          {'EXIT', _} -> Body;
          {_Dest, {_Action, T}} when Action =:= <<"unicast">> -> T; % sent through a "router"
          T -> T
        end,
  {Code, Headers} = script_apply(script_next(Name, Tag)),
  Pid ! {scripted, Name, Action, Tag, Code},
  {ok, cowboy_req:reply(Code, Headers, <<>>, Req1), State};
init(Req0, {gate, Name, Inner}) ->
  wait_gate(Name),
  nerlFrameHandler:init(Req0, Inner);
init(Req0, {gate_n, Name, Inner}) ->
  Seq = atomics:add_get(persistent_term:get({?MODULE, gate_seq, Name}), 1, 1),
  wait_permits(Name, Seq),
  nerlFrameHandler:init(Req0, Inner);
init(Req0, State = {legacy, Pid, Name}) ->
  Action = cowboy_req:binding(action, Req0),
  {Req1, Body} = nerl_tools:read_full_body(Req0),
  CType = cowboy_req:header(<<"content-type">>, Req0),
  Pid ! {legacy, Name, Action, CType, Body},
  {ok, cowboy_req:reply(200, #{}, <<>>, Req1), State}.

%% scripted sink: legacy /:action requests reported to the test process as
%% {scripted, Name, Action, Tag, Code}; the answer to a message comes from its
%% script (script/3), 200 otherwise. ProtoOpts: more cowboy options.
script_sink(Name, ProtoOpts) ->
  Listener = {?MODULE, Name},
  catch cowboy:stop_listener(Listener),
  Routes = [{"/:action", ?MODULE, {script, self(), Name}}],
  {ok, _} = cowboy:start_clear(Listener, [{port, 0}],
                               ProtoOpts#{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
  ranch:get_port(Listener).

%% answers to the next arrivals of Tag: ok | close (200, connection: close) |
%% {Code, keep | close} | {delay, Ms, Answer}
script(Name, Tag, Answers) -> persistent_term:put({?MODULE, script, Name, Tag}, Answers).

script_next(Name, Tag) ->
  case persistent_term:get({?MODULE, script, Name, Tag}, []) of
    [] -> ok;
    [Next | Rest] -> script(Name, Tag, Rest), Next
  end.

script_apply(ok) -> {200, #{}};
script_apply(close) -> {200, #{<<"connection">> => <<"close">>}};
script_apply({Code, keep}) -> {Code, #{}};
script_apply({Code, close}) -> {Code, #{<<"connection">> => <<"close">>}};
script_apply({delay, Ms, Answer}) -> timer:sleep(Ms), script_apply(Answer).

clear_scripts(Name) ->
  [persistent_term:erase(K) || {K = {?MODULE, script, N, _}, _} <- persistent_term:get(), N =:= Name],
  ok.

%% the next N messages the scripted sink answered with 200, in arrival order;
%% messages answered otherwise are skipped
rx_ok(Name, N) -> rx_ok(Name, N, []).
rx_ok(_Name, 0, Acc) -> lists:reverse(Acc);
rx_ok(Name, N, Acc) ->
  receive
    {scripted, Name, _Action, Tag, 200} -> rx_ok(Name, N - 1, [Tag | Acc]);
    {scripted, Name, _Action, _Tag, _Code} -> rx_ok(Name, N, Acc)
  after ?RX_TIMEOUT -> error({timeout, Name, lists:reverse(Acc)})
  end.

%% nothing more arrives at the sink within Ms
rx_none(Name, Ms) ->
  receive {scripted, Name, _, Tag, Code} -> error({unexpected, Name, Tag, Code})
  after Ms -> ok
  end.

wait_until(Fun) -> wait_until(Fun, 200).
wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.

%% waits until a link statistic reaches Value (stats follow the responses)
wait_stat(Ets, Peer, Stat, Value) -> wait_stat(Ets, Peer, Stat, Value, 100).
wait_stat(Ets, Peer, Stat, Value, 0) -> ?assertEqual(Value, stat(Ets, Peer, Stat));
wait_stat(Ets, Peer, Stat, Value, N) ->
  case stat(Ets, Peer, Stat) of
    Value -> ok;
    _ -> timer:sleep(10), wait_stat(Ets, Peer, Stat, Value, N - 1)
  end.

%% request Seq of a counting gate waits until Seq requests are permitted
wait_permits(Name, Seq) ->
  case persistent_term:get({?MODULE, gate_permits, Name}) >= Seq of
    true -> ok;
    false -> timer:sleep(2), wait_permits(Name, Seq)
  end.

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

%% one request in flight (pipelining 1): everything else waits in the queues
ordering() ->
  configure(#{<<"wire">> => <<"frame">>, <<"pipelining">> => 1}),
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
  configure(#{<<"wire">> => <<"frame">>, <<"pipelining">> => 1,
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
  %% the periodic sweep (every ?REASSEMBLY_SWEEP_MS) may have run already
  ?assert(nerlFrameReassembler:sweep() =< 1),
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
  %% bytes of the forwarded frames: their payloads (term_to_binary of the
  %% bodies, the chunks of Big add up to it); the expired frame was received only
  RStats = nerlTransport:entity_stats(r9),
  Fwd = byte_size(term_to_binary(Body)) + byte_size(term_to_binary(Big)),
  ?assertEqual(Fwd + byte_size(term_to_binary(dead)), stats:get_bytes_received(RStats)),
  ?assertEqual(Fwd, stats:get_bytes_sent(RStats)),
  ?assertEqual(stats:get_messages_received(RStats), stats:get_messages_sent(RStats) + 1),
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
  configure(#{<<"wire">> => <<"legacy">>, <<"pipelining">> => 1}),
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
  %% the router forwards the message body without decoding it: the
  %% destination gets the same term, and the router counts the same bytes as
  %% for a decoded message
  Big = {legacy, binary:copy(<<3>>, 300000), [1.5, -2.0]},
  ?assertMatch({ok, _}, nerl_tools:http_router_request(?HOST, RouterPort, [k1], "batch", Big)),
  {<<"batch">>, BigBody} = rx_legacy(k1),
  ?assertEqual(Big, binary_to_term(BigBody)),
  RStats = nerlTransport:entity_stats(r7),
  Sent = erlang:external_size(Body) + erlang:external_size(Big),
  wait_until(fun() -> stats:get_bytes_sent(RStats) =:= Sent end),
  ?assertEqual(erlang:external_size({unicast, {k1, {"batch", Body}}}) + erlang:external_size({unicast, {k1, {"batch", Big}}}),
               stats:get_bytes_received(RStats)),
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

%%% ==================================================================
%%% Link connection: idle close, re-sent requests, ordering, pipelining
%%% (legacy wire: one message per request)
%%% ==================================================================

%% scripted sink Name on a legacy link with the given pipelining
script_setup(Name, Pipelining) -> script_setup(Name, Pipelining, #{}).

script_setup(Name, Pipelining, ProtoOpts) ->
  configure(#{<<"wire">> => <<"legacy">>, <<"pipelining">> => Pipelining}),
  flush(),
  clear_scripts(Name),
  Port = script_sink(Name, ProtoOpts),
  G = graph([{Name, Port}]),
  Stats = register_src(G),
  {G, Stats, Port}.

script_teardown(Name, G) ->
  stop_sinks([Name]),
  clear_scripts(Name),
  digraph:delete(G).

send_k(Name, Action, Tag) -> ok = nerlTransport:send(src, [Name], Action, Tag).

%% The listener closes the idle keep-alive connection (as cowboy does after
%% request_timeout) while the link sender still holds it: the next requests
%% meet a closed socket. Nothing may be lost (data has no retries) and the
%% order must hold, for a control request alone and for pipelined requests.
idle_close_resend() ->
  %% the listener closes connections idle for ?SINK_IDLE_MS
  {G, Stats, _Port} = script_setup(kidle, 2, #{request_timeout => ?SINK_IDLE_MS, idle_timeout => ?SINK_IDLE_MS}),
  send_k(kidle, "clientIdle", c0),
  ?assertEqual([c0], rx_ok(kidle, 1)),
  timer:sleep(3 * ?SINK_IDLE_MS), % the listener has closed the connection
  send_k(kidle, "clientTraining", c1),
  send_k(kidle, "batch", d1),
  send_k(kidle, "clientIdle", c2),
  ?assertEqual([c1, d1, c2], rx_ok(kidle, 3)),
  timer:sleep(3 * ?SINK_IDLE_MS),
  send_k(kidle, "batch", d2), % pipelined on the closed connection
  send_k(kidle, "batch", d3),
  send_k(kidle, "clientIdle", c3),
  ?assertEqual([d2, d3, c3], rx_ok(kidle, 3)),
  rx_none(kidle, 100),
  wait_stat(Stats, <<"kidle">>, msgs_sent, 7),
  ?assertEqual(0, stat(Stats, <<"kidle">>, failed)),
  script_teardown(kidle, G).

%% a control message answered 500 is retried after a backoff: control messages
%% sent after it to the same destination must not overtake it
%% A control message whose loss hangs the experiment (clientIdle, sourceDone) must outlive a
%% short burst of failed requests (seen: ephemeral port exhaustion, eaddrnotavail for a moment):
%% 6 failures in a row (100+200+..+600 ms of backoff) are retried, the message is delivered.
control_retry_burst() ->
  {G, Stats, _Port} = script_setup(kburst, 2),
  script(kburst, c1, lists:duplicate(6, {500, keep})),
  send_k(kburst, "clientIdle", c1),
  ?assertEqual([c1], rx_ok(kburst, 1)),
  ?assertEqual(6, stat(Stats, <<"kburst">>, retries)),
  ?assertEqual(0, stat(Stats, <<"kburst">>, failed)),
  script_teardown(kburst, G).

retry_keeps_order() ->
  {G, Stats, _Port} = script_setup(kretry, 2),
  script(kretry, c1, [{500, keep}]),
  send_k(kretry, "clientTraining", c1),
  send_k(kretry, "clientIdle", c2),
  send_k(kretry, "clientTraining", c3),
  ?assertEqual([c1, c2, c3], rx_ok(kretry, 3)),
  rx_none(kretry, 100),
  ?assertEqual(1, stat(Stats, <<"kretry">>, retries)),
  ?assertEqual(0, stat(Stats, <<"kretry">>, failed)),
  script_teardown(kretry, G).

%% the same with link emulation: the retried request already crossed the
%% emulated link; it must not go through the delay line again behind the
%% messages sent after it
retry_keeps_order_emulated() ->
  flush(),
  clear_scripts(kemu),
  Port = script_sink(kemu, #{}),
  G = graph([{kemu, Port}]),
  {ok, LP} = nerlLinksProperties:parse(#{<<"linksProperties">> => #{<<"src->kemu">> => #{<<"latencyMs">> => 30}}}, G),
  configure(#{<<"wire">> => <<"legacy">>, <<"pipelining">> => 2}, #{links_properties => LP}),
  Stats = register_src(G),
  script(kemu, c1, [{500, keep}]),
  send_k(kemu, "clientTraining", c1),
  send_k(kemu, "clientIdle", c2),
  send_k(kemu, "clientTraining", c3),
  ?assertEqual([c1, c2, c3], rx_ok(kemu, 3)),
  rx_none(kemu, 100),
  ?assertEqual(1, stat(Stats, <<"kemu">>, retries)),
  script_teardown(kemu, G).

%% items handed to the link in one message: the link issues them back to back,
%% so a pipelined request is written before the first response arrives
enqueue_together(Port, Items) ->
  {ok, Link} = nerlTransport:link_for({src, ?HOST, Port}, nerlTransport:config()),
  ok = nerlLinkSender:enqueue_many(Link, Items, nowait).

%% legacy /unicast item through a "router" (the sink) to Dest
via_item(Dest, Action, Tag) ->
  nerlTransport:legacy_item(nerlTransport:class_of(Action), [Dest], Action, Tag, undefined).

%% The listener closes every connection after one request (cowboy
%% max_keepalive 1: "connection: close", a pipelined request is discarded).
%% d1 is answered after a delay, so that the next messages are queued: d2,
%% pipelined on that connection (another destination), is not processed and
%% must be re-sent before d3 and c1 (same destination as d2). The sink stands
%% for a router (/unicast).
pipelined_close_order() ->
  {G, Stats, Port} = script_setup(kclose, 2, #{max_keepalive => 1}),
  Via = fun(Dest, Action, Tag) -> ok = nerlTransport:send_via(?HOST, Port, [Dest], Action, Tag) end,
  script(kclose, d1, [{delay, 100, ok}]),
  enqueue_together(Port, [via_item(x1, "batch", d1), via_item(x2, "batch", d2)]),
  timer:sleep(20),
  Via(x2, "batch", d3),
  Via(x2, "clientIdle", c1),
  ?assertEqual([d1, d2, d3, c1], rx_ok(kclose, 4)),
  rx_none(kclose, 100),
  wait_stat(Stats, <<"kclose">>, msgs_sent, 4),
  ?assertEqual(0, stat(Stats, <<"kclose">>, failed)),
  script_teardown(kclose, G).

%% window 2: c1 is handed to the link together with the data message d1,
%% which is answered 500 and "connection: close" (max_keepalive 1); d1 is
%% dropped (data has no retries): c1 must still be delivered before c2
data_5xx_keeps_control_order() ->
  {G, Stats, Port} = script_setup(kd5, 2, #{max_keepalive => 1}),
  script(kd5, d1, [{delay, 100, {500, keep}}]),
  enqueue_together(Port, [nerlTransport:final_legacy_item(?CLASS_DATA, kd5, "batch", d1),
                          nerlTransport:final_legacy_item(?CLASS_CONTROL, kd5, "clientTraining", c1)]),
  timer:sleep(20),
  send_k(kd5, "clientIdle", c2),
  ?assertEqual([c1, c2], rx_ok(kd5, 2)),
  rx_none(kd5, 100),
  ?assertEqual(1, stat(Stats, <<"kd5">>, failed)),
  script_teardown(kd5, G).

%% pipelining 2: data requests to different destinations are in flight
%% together, not those to the same destination; a control request waits until
%% nothing is in flight, and while it is in flight nothing else is issued
control_waits_for_retryable() ->
  %% scripted answer delays and the sleeps that sample the link in between
  %% scale together on loaded machines (NERLNET_TIMING_TOLERANCE)
  T = fun(Ms) -> round(Ms * slack()) end,
  {G, _Stats, Port} = script_setup(kwait, 2),
  Via = fun(Dest, Action, Tag) -> ok = nerlTransport:send_via(?HOST, Port, [Dest], Action, Tag) end,
  Info = fun() -> [Link] = nerlTransport:link_pids(src), nerlLinkSender:info(Link) end,
  script(kwait, d1, [{delay, T(150), ok}]),
  Via(x1, "batch", d1),
  Via(x2, "batch", d2), % another destination: pipelined
  timer:sleep(T(50)),
  ?assertMatch(#{inflight := 2}, Info()),
  ?assertEqual([d1, d2], lists:sort(rx_ok(kwait, 2))),
  wait_idle(Info),
  script(kwait, d3, [{delay, T(150), ok}]),
  Via(x1, "batch", d3),
  Via(x1, "batch", d3b), % same destination as d3: waits
  Via(x2, "batch", d3c), % and so does everything after it
  timer:sleep(T(50)),
  ?assertMatch(#{inflight := 1, held := true, queue_lens := [0, 0, 1, 0]}, Info()),
  [d3 | Rest3] = rx_ok(kwait, 3), % d3b and d3c (other destinations) may be pipelined
  ?assertEqual([d3b, d3c], lists:sort(Rest3)),
  wait_idle(Info),
  script(kwait, d4, [{delay, T(150), ok}]),
  script(kwait, c1, [{delay, T(150), ok}]),
  Via(x1, "batch", d4),
  Via(x3, "clientTraining", c1), % waits for an empty pipeline
  timer:sleep(T(50)),
  ?assertMatch(#{inflight := 1, held := true}, Info()),
  ?assertEqual([d4], rx_ok(kwait, 1)),
  timer:sleep(T(50)), % c1 in flight now
  Via(x3, "clientIdle", c2),
  Via(x4, "batch", d5),
  timer:sleep(T(30)),
  ?assertMatch(#{inflight := 1, held := false, queue_lens := [1, 0, 1, 0]}, Info()),
  ?assertEqual([c1, c2, d5], rx_ok(kwait, 3)),
  script_teardown(kwait, G).

%% waits until the link has nothing in flight
wait_idle(Info) -> wait_idle(Info, 200).
wait_idle(Info, 0) -> ?assertMatch(#{inflight := 0}, Info());
wait_idle(Info, N) ->
  case Info() of
    #{inflight := 0} -> ok;
    _ -> timer:sleep(5), wait_idle(Info, N - 1)
  end.

%% frame wire, pipelining 2: the chunks of one large message are pipelined; a
%% next message to the same destination waits until they are all answered
chunks_pipelined() ->
  configure(#{<<"wire">> => <<"frame">>, <<"maxChunkBytes">> => 65536, <<"pipelining">> => 2}),
  flush(),
  Port = gated_sink(kchunk),
  G = graph([{kchunk, Port}]),
  register_src(G),
  Big = {big, crypto:strong_rand_bytes(300000)}, % 5 chunks
  ok = nerlTransport:send_via(?HOST, Port, [x1], "batch", Big),
  ok = nerlTransport:send_via(?HOST, Port, [x1], "batch", small),
  timer:sleep(100),
  [Link] = nerlTransport:link_pids(src),
  ?assertMatch(#{inflight := 2}, nerlLinkSender:info(Link)), % two chunks held by the gate
  release_gate(kchunk),
  ?assertEqual([Big, small], rx_n(kchunk, 2)),
  stop_sinks([kchunk]),
  digraph:delete(G).

%% a frame message above the frame limit (FRAME_MAX_INFLATED_BYTES, lowered
%% here) is refused and counted, and nothing reaches the peer
oversize_message_refused() ->
  configure(#{<<"wire">> => <<"frame">>}, #{max_message => 4096}),
  flush(),
  P1 = frame_sink(kbig),
  G = graph([{kbig, P1}]),
  Stats = register_src(G),
  TooLarge0 = maps:get(?STAT_FRAMES_TOO_LARGE, nerlTransport:counters(), 0),
  Big = {big, binary:copy(<<7>>, 5000)},
  ?assertMatch({error, {message_too_large, _, 4096}}, nerlTransport:send(src, [kbig], "batch", Big)),
  ?assertEqual(TooLarge0 + 1, maps:get(?STAT_FRAMES_TOO_LARGE, nerlTransport:counters(), 0)),
  ok = nerlTransport:send(src, [kbig], "batch", {small, 1}),
  ?assertEqual({<<"batch">>, {small, 1}}, rx_frame(kbig)),
  receive {frame, kbig, _, _} = Unexpected -> error({unexpected, Unexpected}) after 100 -> ok end,
  wait_stat(Stats, <<"kbig">>, msgs_sent, 1),
  stop_sinks([kbig]),
  digraph:delete(G).

%%% ==================================================================
%%% HTTP client of the link (responses parsed from a buffer)
%%% ==================================================================

%% Raw TCP peer: answers each request with the next action of its script
%%   {reply, Bin}        send Bin
%%   {reply_split, Bin}  send Bin one byte at a time
%%   {defer, Bin}        send Bin together with the answer to the next request
%%   {reply_close, Bin}  send Bin and close the connection
%% and reports {raw_req, Term} (the decoded body) and {raw_accept, N}.
raw_peer(Script) ->
  Test = self(),
  {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}, {ip, {127, 0, 0, 1}}]),
  {ok, Port} = inet:port(L),
  Pid = spawn(fun() -> raw_accept(L, Test, Script, 1) end),
  ok = gen_tcp:controlling_process(L, Pid),
  {Pid, Port}.

raw_accept(L, Test, Script, N) ->
  case gen_tcp:accept(L) of
    {ok, S} ->
      Test ! {raw_accept, N},
      raw_conn(L, S, Test, raw_conn_loop(S, Test, Script, <<>>, <<>>), N);
    {error, _} -> ok
  end.

raw_conn(L, _S, Test, Script, N) -> raw_accept(L, Test, Script, N + 1).

%% returns the rest of the script when the connection ends
raw_conn_loop(S, Test, Script, Buf, Deferred) ->
  case raw_request(S, Buf) of
    {ok, Body, Rest} ->
      Test ! {raw_req, binary_to_term(Body)},
      case Script of
        [{reply, R} | More] -> ok = gen_tcp:send(S, [Deferred, R]), raw_conn_loop(S, Test, More, Rest, <<>>);
        [{reply_split, R} | More] ->
          ok = gen_tcp:send(S, Deferred),
          [begin ok = gen_tcp:send(S, <<B>>), timer:sleep(1) end || <<B>> <= R],
          raw_conn_loop(S, Test, More, Rest, <<>>);
        [{defer, R} | More] -> raw_conn_loop(S, Test, More, Rest, <<Deferred/binary, R/binary>>);
        [{reply_close, R} | More] -> ok = gen_tcp:send(S, [Deferred, R]), gen_tcp:close(S), More
      end;
    closed -> Script
  end.

raw_request(S, Buf) ->
  case erlang:decode_packet(http_bin, Buf, []) of
    {ok, {http_request, _, _, _}, Rest} -> raw_headers(S, Rest, 0);
    {more, _} ->
      case gen_tcp:recv(S, 0) of
        {ok, D} -> raw_request(S, <<Buf/binary, D/binary>>);
        {error, _} -> closed
      end
  end.

raw_headers(S, Buf, Len) ->
  case erlang:decode_packet(httph_bin, Buf, []) of
    {ok, {http_header, _, 'Content-Length', _, V}, Rest} -> raw_headers(S, Rest, binary_to_integer(V));
    {ok, {http_header, _, _, _, _}, Rest} -> raw_headers(S, Rest, Len);
    {ok, http_eoh, Rest} when byte_size(Rest) >= Len ->
      <<Body:Len/binary, More/binary>> = Rest,
      {ok, Body, More};
    {ok, http_eoh, Rest} ->
      {ok, D} = gen_tcp:recv(S, Len - byte_size(Rest)),
      {ok, <<Rest/binary, D/binary>>, <<>>};
    {more, _} ->
      case gen_tcp:recv(S, 0) of
        {ok, D} -> raw_headers(S, <<Buf/binary, D/binary>>, Len);
        {error, _} -> closed
      end
  end.

rx_raw() ->
  receive {raw_req, T} -> T
  after ?RX_TIMEOUT -> error(no_raw_request)
  end.

rx_accept(N) ->
  receive {raw_accept, N} -> ok
  after ?RX_TIMEOUT -> error({no_accept, N})
  end.

%% The link reads responses into a buffer and parses them itself: a response
%% split in many segments, a chunked one (with a trailer), two pipelined
%% responses in one segment and a response delimited by the end of the
%% connection (HTTP/1.0) are all complete answers; the connection is kept
%% until the peer closes it, and nothing fails.
http_client_responses() ->
  configure(#{<<"wire">> => <<"legacy">>, <<"pipelining">> => 2}),
  flush(),
  Ok = <<"HTTP/1.1 200 OK\r\ncontent-length: 2\r\ncontent-type: text/plain\r\n\r\nok">>,
  Chunked = <<"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n2;x=1\r\nde\r\n0\r\nx-trailer: 1\r\n\r\n">>,
  Http10 = <<"HTTP/1.0 200 OK\r\nserver: raw\r\n\r\nclose-delimited body">>,
  {Peer, Port} = raw_peer([{reply_split, Ok}, {reply, Chunked}, {defer, Ok}, {reply, Ok},
                           {reply_close, Http10}, {reply, Ok}]),
  G = graph([{kraw, Port}]),
  Stats = register_src(G),
  send_k(kraw, "batch", r1),
  rx_accept(1),
  ?assertEqual(r1, rx_raw()),
  wait_stat(Stats, <<"kraw">>, msgs_sent, 1),
  send_k(kraw, "batch", r2),
  ?assertEqual(r2, rx_raw()),
  wait_stat(Stats, <<"kraw">>, msgs_sent, 2),
  %% two data requests to other destinations: pipelined, answered in one segment
  enqueue_together(Port, [via_item(x1, "batch", r3), via_item(x2, "batch", r4)]),
  ?assertEqual([{x1, {"batch", r3}}, {x2, {"batch", r4}}], [rx_raw(), rx_raw()]),
  wait_stat(Stats, <<"kraw">>, msgs_sent, 4),
  send_k(kraw, "batch", r5),
  ?assertEqual(r5, rx_raw()),
  wait_stat(Stats, <<"kraw">>, msgs_sent, 5),
  send_k(kraw, "batch", r6), % on a new connection
  rx_accept(2),
  ?assertEqual(r6, rx_raw()),
  wait_stat(Stats, <<"kraw">>, msgs_sent, 6),
  ?assertEqual(0, stat(Stats, <<"kraw">>, failed)),
  ?assertEqual(0, stat(Stats, <<"kraw">>, retries)),
  receive {raw_accept, _} = A -> error({unexpected, A}) after 50 -> ok end,
  exit(Peer, kill),
  digraph:delete(G).

%% Frame wire, pipelining 2: while a request is in flight, the next request
%% to the same destination is built and held (it may not be pipelined). The
%% held request is not examined again in full for every message the link
%% receives meanwhile: the link work per queued message stays small however
%% large the held request is (a held request of 512 frames used to cost
%% thousands of reductions per message). Order and delivery are unchanged.
held_request_cost() ->
  configure(#{<<"wire">> => <<"frame">>, <<"pipelining">> => 2, <<"queueLimits">> => #{<<"data">> => 0}}),
  flush(),
  Name = kheld,
  persistent_term:put({?MODULE, gate_seq, Name}, atomics:new(1, [])),
  persistent_term:put({?MODULE, gate_permits, Name}, 0),
  Inner = #{entity => undefined, actions => #{}, default => {?MODULE, #{test => self(), name => Name}}},
  Port = start_sink(Name, [{"/nerlFrame", ?MODULE, {gate_n, Name, Inner}}]),
  G = graph([{Name, Port}]),
  register_src(G),
  Via = fun(Tag) -> ok = nerlTransport:send_via(?HOST, Port, [x1], "batch", Tag) end,
  Via(0),                                   % request 1, in flight at the gate
  lists:foreach(Via, lists:seq(1, 600)),    % request 2 is held, the rest queued
  timer:sleep(50),
  [Link] = nerlTransport:link_pids(src),
  persistent_term:put({?MODULE, gate_permits, Name}, 1), % request 1 answered: 2 in flight, a large one held
  wait_held(Link, 200),
  ?assertMatch(#{inflight := 1, held := true}, nerlLinkSender:info(Link)),
  {reductions, R0} = process_info(Link, reductions),
  N = 2000,
  lists:foreach(Via, lists:seq(601, 600 + N)),
  timer:sleep(50), % the link has handled every message
  {reductions, R1} = process_info(Link, reductions),
  PerMsg = (R1 - R0) / N,
  ?debugFmt("link reductions per message with a held request: ~.1f", [PerMsg]),
  ?assert(PerMsg < 1500),
  persistent_term:put({?MODULE, gate_permits, Name}, 1 bsl 30),
  ?assertEqual(lists:seq(0, 600 + N), rx_n(Name, 601 + N)),
  stop_sinks([Name]),
  persistent_term:erase({?MODULE, gate_seq, Name}),
  persistent_term:erase({?MODULE, gate_permits, Name}),
  digraph:delete(G).

wait_held(Link, 0) -> nerlLinkSender:info(Link);
wait_held(Link, K) ->
  case nerlLinkSender:info(Link) of
    #{inflight := 1, held := true, queue_lens := [_, _, Q, _]} when Q > 0 -> ok;
    _ -> timer:sleep(5), wait_held(Link, K - 1)
  end.

%%% ==================================================================
%%% Router bodies forwarded without decoding (legacy wire)
%%% ==================================================================
encoded_body_test_() ->
  Body = {s1, c1, "w1", 7, binary:copy(<<5>>, 1000)},
  Wire = term_to_binary({c1, {"batch", Body}}),
  {ok, {c1, {"batch", Enc = {?ENCODED_BODY, Ext}}}} = nerlTransport:decode_router_body(Wire),
  Final = nerlTransport:final_legacy_item(?CLASS_DATA, c1, "batch", Enc),
  Uni = nerlTransport:legacy_item(?CLASS_DATA, [c1], "batch", Enc, undefined),
  Bc = nerlTransport:legacy_item(?CLASS_DATA, [c1, c2], "batch", Enc, undefined),
  Api = nerlTransport:final_legacy_item(?CLASS_CONTROL, apiServer, "ackPy", element(2, element(2, element(2,
          nerlTransport:decode_router_body(term_to_binary({apiServer, {"ackPy", {json, #{<<"a">> => 1}}}})))))),
  [?_assertEqual(<<131, Ext/binary>>, iolist_to_binary(Final#link_item.body)),
   ?_assertEqual(term_to_binary(Body), iolist_to_binary(Final#link_item.body)),
   ?_assertEqual(byte_size(term_to_binary(Body)), Final#link_item.bytes),
   ?_assertEqual("batch", Final#link_item.path),
   ?_assertEqual(Wire, iolist_to_binary(Uni#link_item.body)),
   ?_assertEqual("unicast", Uni#link_item.path),
   ?_assertEqual(term_to_binary({[c1, c2], {"batch", Body}}), iolist_to_binary(Bc#link_item.body)),
   ?_assertEqual(iolist_size(Bc#link_item.body), Bc#link_item.bytes),
   %% the apiServer gets JSON: the body is decoded for it
   ?_assertEqual(<<"{\"a\":1}">>, iolist_to_binary(Api#link_item.body)),
   %% statistics count an encoded body as the body it encodes
   ?_assertEqual(erlang:external_size(Body), nerlTransport:wire_size(Enc)),
   ?_assertEqual(erlang:external_size({unicast, {c1, {"batch", Body}}}), nerlTransport:wire_size({unicast, {c1, {"batch", Enc}}})),
   ?_assertEqual(erlang:external_size({broadcast, {[c1, c2], {"batch", Body}}}),
                 nerlTransport:wire_size({broadcast, {[c1, c2], {"batch", Enc}}})),
   ?_assertEqual(erlang:external_size({x, [1.5]}), nerlTransport:wire_size({x, [1.5]})),
   %% not the plain layout: decoded as before
   ?_assertEqual({ok, {c1, {batch, 1}}}, nerlTransport:decode_router_body(term_to_binary({c1, {batch, 1}}))),
   ?_assertMatch({error, _}, nerlTransport:decode_router_body(<<131, 1, 2>>))].

%% Timing margin multiplier for loaded or shared machines (CI sets
%% NERLNET_TIMING_TOLERANCE=2).
slack() ->
  case catch list_to_float(os:getenv("NERLNET_TIMING_TOLERANCE", "1.0")) of
    F when is_float(F), F >= 1.0 -> F;
    _ -> case catch list_to_integer(os:getenv("NERLNET_TIMING_TOLERANCE", "1")) of
           I when is_integer(I), I >= 1 -> float(I);
           _ -> 1.0
         end
  end.
