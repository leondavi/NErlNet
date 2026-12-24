%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of router QoS in the link sender (DC router "qos", links
%%% originating at that router): classWeights, dropPolicy head,
%%% maxQueueDelayMs, and forwarded chunked messages dropped as a whole once
%%% one of their chunks is dropped. A raw HTTP peer holds the first request
%%% until the test releases it, so the queues fill in a known state.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlRouterQos_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-define(HOST, "127.0.0.1").
-define(RX_TIMEOUT, 5000).

qos_test_() ->
  {setup, fun nerlTransport_tests:setup/0, fun nerlTransport_tests:cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, T} || T <- [{"classWeights replace the WRR weights", fun class_weights/0},
                                   {"default weights without qos", fun default_weights/0},
                                   {"dropPolicy head keeps the newest items", fun drop_head/0},
                                   {"maxQueueDelayMs drops stale data", fun max_queue_delay/0},
                                   {"a forwarded message with a dropped chunk is dropped whole", fun chunk_drop_whole/0},
                                   {"stale forwarded chunks are decided on the first chunk", fun stale_chunks/0}]]}
   end}.

%%% ==================================================================
%%% Raw peer: reports every request {req, Path, Body}; holds the answer
%%% to the first one until it gets go
%%% ==================================================================
raw_peer() ->
  Test = self(),
  {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, Port} = inet:port(L),
  Pid = spawn(fun() -> peer_accept(L, Test, true) end),
  ok = gen_tcp:controlling_process(L, Pid),
  {Pid, Port}.

peer_accept(L, Test, Hold) ->
  case gen_tcp:accept(L) of
    {ok, S} -> peer_loop(S, Test, Hold, <<>>), peer_accept(L, Test, false);
    _ -> ok
  end.

peer_loop(S, Test, Hold, Buf) ->
  case peer_request(S, Buf) of
    {ok, Path, Body, Rest} ->
      Test ! {req, Path, Body},
      Hold andalso receive go -> ok end,
      ok = gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\ncontent-length: 0\r\n\r\n">>),
      peer_loop(S, Test, false, Rest);
    closed -> ok
  end.

peer_request(S, Buf) ->
  case binary:split(Buf, <<"\r\n\r\n">>) of
    [Head, Rest] ->
      [ReqLine | Lines] = binary:split(Head, <<"\r\n">>, [global]),
      [_, Path | _] = binary:split(ReqLine, <<" ">>, [global]),
      Len = hd([binary_to_integer(string:trim(V)) || Line <- Lines,
                                                     [K, V] <- [binary:split(Line, <<":">>)],
                                                     string:lowercase(K) =:= <<"content-length">>] ++ [0]),
      peer_body(S, Path, Len, Rest);
    [_] ->
      case gen_tcp:recv(S, 0) of
        {ok, More} -> peer_request(S, <<Buf/binary, More/binary>>);
        _ -> closed
      end
  end.

peer_body(_S, Path, Len, Buf) when byte_size(Buf) >= Len ->
  <<Body:Len/binary, Rest/binary>> = Buf,
  {ok, Path, Body, Rest};
peer_body(S, Path, Len, Buf) ->
  case gen_tcp:recv(S, 0) of
    {ok, More} -> peer_body(S, Path, Len, <<Buf/binary, More/binary>>);
    _ -> closed
  end.

%%% ==================================================================
%%% Fixture helpers
%%% ==================================================================

%% link rq -> pk (pk = raw peer); rq is a router with the given qos object
%% (undefined: no qos key); Transport: nerlnetSettings.transport
qos_link(Qos, Transport) ->
  nerlTransport_tests:flush(),
  {PeerPid, Port} = raw_peer(),
  G = nerlRouterPolicies_tests:topology([{rq, pk}], #{pk => Port}),
  Entry = maps:merge(#{<<"name">> => <<"rq">>, <<"policy">> => <<"0">>},
                     case Qos of undefined -> #{}; _ -> #{<<"qos">> => Qos} end),
  {ok, T, _, _} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => #{<<"routers">> => [Entry]}}),
  nerlRouterPolicies_tests:configure(#{<<"transport">> => Transport}, #{graph => G, routing => T}),
  Stats = ets:new(rq_stats, [set, public]),
  ok = nerlTransport:register_entity(rq, #{graph => G, stats_ets => Stats}),
  Key = {rq, ?HOST, Port},
  {ok, Link} = nerlTransport:link_for(Key, nerlTransport:config()),
  #{peer => PeerPid, key => Key, link => Link, stats => Stats, graph => G}.

done(#{peer := PeerPid, graph := G}) ->
  nerlTransport:unregister_entity(rq),
  nerlTransport:reset(),
  exit(PeerPid, kill),
  digraph:delete(G).

legacy(Class, N) ->
  nerlTransport:legacy_item(Class, [list_to_atom("d" ++ integer_to_list(N))], "batch", {n, N}, undefined).

%% the n of every /unicast request received, in order
rx_legacy(Count) ->
  [receive
     {req, <<"/unicast">>, Body} -> {_, {_, {n, N}}} = binary_to_term(Body), N
   after ?RX_TIMEOUT -> error({missing, I})
   end || I <- lists:seq(1, Count)].

rx_none(Ms) ->
  receive {req, _, _} = M -> error({unexpected, M}) after Ms -> ok end.

wait_inflight(Link) ->
  wait_until(fun() -> maps:get(inflight, nerlLinkSender:info(Link#link_ref.pid)) =:= 1 end).

wait_until(Fun) -> wait_until(Fun, 200).
wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.

stat(Ets, Stat) -> nerlTransport_tests:stat(Ets, <<"pk">>, Stat).

legacy_wire(Extra) -> maps:merge(#{<<"wire">> => <<"legacy">>, <<"pipelining">> => 1}, Extra).

%%% ==================================================================
%%% Tests
%%% ==================================================================

%% data 8 / fl 1: data goes first; the first request is held so that the
%% queues fill first
class_weights() ->
  Ctx = #{key := Key, link := Link, peer := Peer} =
    qos_link(#{<<"classWeights">> => #{<<"control">> => 8, <<"fl">> => 1, <<"data">> => 8, <<"bulk">> => 1}},
             legacy_wire(#{})),
  ?assertMatch(#{weights := {8, 1, 8, 1}}, nerlLinkSender:info(Link#link_ref.pid)),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_BULK, 0), nowait),
  [0] = rx_legacy(1),
  wait_inflight(Link),
  [ok = nerlTransport:enqueue(Key, legacy(?CLASS_FL, N), nowait) || N <- lists:seq(1, 4)],
  [ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, N), nowait) || N <- lists:seq(11, 18)],
  Peer ! go,
  Order = rx_legacy(12),
  ?assertEqual([11, 12, 13, 14], lists:sublist(Order, 4)),
  ?assertEqual(lists:seq(1, 4), [N || N <- Order, N < 10]), % order within a class
  done(Ctx).

default_weights() ->
  Ctx = #{key := Key, link := Link, peer := Peer} = qos_link(undefined, legacy_wire(#{})),
  ?assertMatch(#{weights := ?WRR_WEIGHTS}, nerlLinkSender:info(Link#link_ref.pid)),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_BULK, 0), nowait),
  [0] = rx_legacy(1),
  wait_inflight(Link),
  [ok = nerlTransport:enqueue(Key, legacy(?CLASS_FL, N), nowait) || N <- lists:seq(1, 4)],
  [ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, N), nowait) || N <- lists:seq(11, 18)],
  Peer ! go,
  Order = rx_legacy(12),
  ?assertEqual(1, hd(Order)), % fl (weight 4) before data (weight 2)
  done(Ctx).

%% data queue limit 2 with dropPolicy head: the newest items survive, the
%% head drops count as dequeues (a later barrier still goes out), nobody
%% waits for room
drop_head() ->
  Ctx = #{key := Key, link := Link, peer := Peer, stats := Stats} =
    qos_link(#{<<"dropPolicy">> => #{<<"data">> => <<"head">>}},
             legacy_wire(#{<<"queueLimits">> => #{<<"data">> => 2}})),
  ?assertEqual({false, false, true, false}, Link#link_ref.head_drop),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, 0), nowait),
  [0] = rx_legacy(1),
  wait_inflight(Link),
  [ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, N), nowait) || N <- lists:seq(1, 6)],
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, 7), {wait, 5000}), % no wait: drops the head
  T0 = erlang:monotonic_time(millisecond),
  ok = nerlLinkSender:await_room(Link, ?CLASS_DATA, 2000),
  ?assert(erlang:monotonic_time(millisecond) - T0 < 500),
  wait_until(fun() -> stat(Stats, dropped_head) =:= 5 end),
  Barrier = nerlTransport:legacy_item(?CLASS_CONTROL, [dz], "sourceDone", {n, 99}, undefined),
  ok = nerlTransport:enqueue(Key, Barrier, nowait),
  Peer ! go,
  ?assertEqual([6, 7, 99], rx_legacy(3)),
  rx_none(100),
  ?assertEqual(0, stat(Stats, dropped_queue)),
  ?assertMatch(#{queue_lens := [0, 0, 0, 0], reserved := [0, 0, 0, 0]}, nerlLinkSender:info(Link#link_ref.pid)),
  done(Ctx).

%% data older than 100 ms at the head of its queue is dropped; fl is never
max_queue_delay() ->
  Ctx = #{key := Key, link := Link, peer := Peer, stats := Stats} =
    qos_link(#{<<"maxQueueDelayMs">> => #{<<"data">> => 100}}, legacy_wire(#{})),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_BULK, 0), nowait),
  [0] = rx_legacy(1),
  wait_inflight(Link),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, 1), nowait),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_FL, 2), nowait),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, 3), nowait),
  timer:sleep(250),
  Peer ! go,
  ?assertEqual([2], rx_legacy(1)),
  rx_none(100),
  ?assertEqual(2, stat(Stats, dropped_stale)),
  ok = nerlTransport:enqueue(Key, legacy(?CLASS_DATA, 4), nowait),
  ?assertEqual([4], rx_legacy(1)),
  ?assertEqual(2, stat(Stats, dropped_stale)),
  done(Ctx).

%% forwarded chunks (frames already chunked by an earlier hop)
chunk_items(MsgId, Count) ->
  Payload = term_to_binary(binary:copy(<<MsgId>>, 300 * Count)),
  Whole = nerlFrame:new(?CLASS_DATA, MsgId, "batch", <<"far">>, [k9], Payload),
  Chunks = nerlFrame:chunk(Whole, (byte_size(Payload) + Count - 1) div Count),
  ?assertEqual(Count, length(Chunks)),
  [#link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"k9">>], bytes = iolist_size(C#nerl_frame.payload),
              frame = C, header = nerlFrame:encode_header(C)} || C <- Chunks].

whole_item(MsgId) ->
  F = nerlFrame:new(?CLASS_DATA, MsgId, "batch", <<"far">>, [k9], term_to_binary({whole, MsgId})),
  #link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"k9">>], bytes = byte_size(F#nerl_frame.payload),
             frame = F, header = nerlFrame:encode_header(F)}.

%% {MsgId, ChunkIdx} of every frame received
rx_frames(Count) -> rx_frames(Count, []).
rx_frames(0, Acc) -> Acc;
rx_frames(Count, Acc) ->
  receive
    {req, <<"/nerlFrame">>, Body} ->
      {ok, Fs} = nerlFrame:decode_all(Body),
      Got = [{F#nerl_frame.msg_id, F#nerl_frame.chunk_idx} || F <- Fs],
      rx_frames(Count - length(Got), Acc ++ Got)
  after ?RX_TIMEOUT -> error({missing, Count, Acc})
  end.

%% bug: a forwarded chunk dropped on a full queue left the other chunks
%% going out (the receiver waited 30 s for a message it could not complete):
%% the queued earlier chunks and every later chunk are dropped
chunk_drop_whole() ->
  Ctx = #{key := Key, link := Link, peer := Peer, stats := Stats} =
    qos_link(undefined, #{<<"wire">> => <<"frame">>, <<"pipelining">> => 1, <<"queueLimits">> => #{<<"data">> => 1}}),
  ok = nerlTransport:enqueue(Key, whole_item(1), nowait),
  [{1, 0}] = rx_frames(1),
  wait_inflight(Link),
  [C0, C1, C2, C3] = chunk_items(2, 4),
  ok = nerlTransport:enqueue(Key, C0, nowait),
  ?assertEqual({error, queue_full}, nerlTransport:enqueue(Key, C1, nowait)),
  Peer ! go, % C0, queued before the drop, is not sent either: its message cannot complete
  wait_until(fun() -> nerlLinkSender:queue_depth(Link, ?CLASS_DATA) =:= 0 end),
  %% room again (one item at a time: wait for it), but their message lost a chunk
  [ok = nerlTransport:enqueue(Key, I, {wait, 2000}) || I <- [C2, C3, whole_item(3)]],
  ?assertEqual([{3, 0}], rx_frames(1)),
  rx_none(100),
  ?assertEqual(1, stat(Stats, dropped_queue)),
  ?assertMatch(#{dropped_msgs := 0, reserved := [0, 0, 0, 0]}, nerlLinkSender:info(Link#link_ref.pid)),
  done(Ctx).

%% maxQueueDelayMs on forwarded chunks: a stale first chunk drops the
%% message; a fresh first chunk keeps every later chunk however long they wait
stale_chunks() ->
  Ctx = #{key := Key, link := Link, peer := Peer, stats := Stats} =
    qos_link(#{<<"maxQueueDelayMs">> => #{<<"data">> => 100}}, #{<<"wire">> => <<"frame">>, <<"pipelining">> => 1}),
  ok = nerlTransport:enqueue(Key, whole_item(1), nowait),
  [{1, 0}] = rx_frames(1),
  wait_inflight(Link),
  [ok = nerlTransport:enqueue(Key, C, nowait) || C <- chunk_items(2, 3)], % will be stale
  timer:sleep(250),
  Peer ! go,
  rx_none(150),
  ?assertEqual(1, stat(Stats, dropped_stale)),
  [ok = nerlTransport:enqueue(Key, C, nowait) || C <- chunk_items(3, 3)],
  ?assertEqual([{3, 0}, {3, 1}, {3, 2}], lists:sort(rx_frames(3))),
  ?assertMatch(#{dropped_msgs := 0}, nerlLinkSender:info(Link#link_ref.pid)),
  done(Ctx).
