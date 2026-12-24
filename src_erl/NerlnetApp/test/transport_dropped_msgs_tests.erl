%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Regression test: the link sender remembers forwarded chunked
%%% messages with a dropped chunk until their last chunk. A message whose
%%% last chunk never reaches the link (dropped upstream, detoured, sender
%%% gone) must be forgotten once the receiver has given it up (reassembly
%%% timeout), instead of staying for the whole deployment (memory, and every
%%% later item of the link on the slow path).
%%% @end
%%%-------------------------------------------------------------------
-module(transport_dropped_msgs_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("nerlTransport.hrl").

-define(HOST, "127.0.0.1").

dropped_msgs_expire_test_() ->
  {timeout, 120, fun dropped_msgs_expire/0}.

dropped_msgs_expire() ->
  logger:set_primary_config(level, emergency),
  {L, Port} = sink(),
  Counters = counters:new(2 * ?NUM_CLASSES, []),
  Limits = {0, 0, 1, 0},
  Opts = #{key => {rf, ?HOST, Port}, host => ?HOST, port => Port, peer => <<"p">>,
           counters => Counters, limits => Limits, wire => frame, max_chunk => 1048576},
  {ok, Pid} = nerlLinkSender:start_link(Opts),
  unlink(Pid),
  Link = #link_ref{key = {rf, ?HOST, Port}, pid = Pid, peer = <<"p">>, counters = Counters, limits = Limits,
                   stats_ets = undefined, head_drop = {false, false, false, false}},
  %% 10 forwarded messages of 3 chunks: chunk 0 sent, chunk 1 refused (full
  %% data queue), chunk 2 never comes
  lists:foreach(fun(Id) ->
                    ok = nerlLinkSender:enqueue(Link, chunk(Id, 0), nowait),
                    wait_until(fun() -> nerlLinkSender:queue_depth(Link, ?CLASS_DATA) =:= 0 end, 300),
                    counters:add(Counters, ?CLASS_DATA + 1, 1),
                    {error, queue_full} = nerlLinkSender:enqueue(Link, chunk(Id, 1), nowait),
                    counters:sub(Counters, ?CLASS_DATA + 1, 1)
                end, lists:seq(1, 10)),
  _ = nerlLinkSender:info(Pid),
  ?assertMatch(#{dropped_msgs := 10}, nerlLinkSender:info(Pid)),
  timer:sleep(?REASSEMBLY_TIMEOUT_MS + 2 * ?REASSEMBLY_SWEEP_MS),
  ok = nerlLinkSender:enqueue(Link, chunk(99, 0), nowait),
  _ = nerlLinkSender:info(Pid),
  ?assertMatch(#{dropped_msgs := 0}, nerlLinkSender:info(Pid)),
  nerlLinkSender:stop(Pid),
  exit(L, kill),
  logger:set_primary_config(level, notice).

%% a forwarded chunk (received from another entity): chunk Idx of 3
chunk(Id, Idx) ->
  F0 = nerlFrame:new(?CLASS_DATA, Id, <<"batch">>, <<"far">>, [<<"d">>], <<"abc">>),
  Flags = ?FRAME_FLAG_CHUNK bor case Idx of 2 -> ?FRAME_FLAG_LAST; _ -> 0 end,
  F = F0#nerl_frame{flags = Flags, chunk_idx = Idx, chunk_cnt = 3, total_len = 9, ttl = 16},
  #link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"d">>], bytes = 3, barrier = false,
             frame = F, header = nerlFrame:encode_header(F)}.

%% answers 200 to every request
sink() ->
  {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, Port} = inet:port(L),
  Pid = spawn(fun() -> accept(L) end),
  ok = gen_tcp:controlling_process(L, Pid),
  {Pid, Port}.

accept(L) ->
  case gen_tcp:accept(L) of
    {ok, S} ->
      P = spawn(fun() -> receive go -> serve(S, <<>>) end end),
      ok = gen_tcp:controlling_process(S, P),
      P ! go,
      accept(L);
    _ -> ok
  end.

serve(S, Buf) ->
  case binary:split(Buf, <<"\r\n\r\n">>) of
    [Head, Rest] ->
      Len = hd([binary_to_integer(string:trim(V)) || Line <- binary:split(Head, <<"\r\n">>, [global]),
                                                     [K, V] <- [binary:split(Line, <<":">>)],
                                                     string:lowercase(K) =:= <<"content-length">>] ++ [0]),
      body(S, Len, Rest);
    [_] ->
      case gen_tcp:recv(S, 0) of
        {ok, More} -> serve(S, <<Buf/binary, More/binary>>);
        _ -> ok
      end
  end.

body(S, Len, Buf) when byte_size(Buf) >= Len ->
  <<_:Len/binary, Rest/binary>> = Buf,
  ok = gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\ncontent-length: 0\r\n\r\n">>),
  serve(S, Rest);
body(S, Len, Buf) ->
  case gen_tcp:recv(S, 0) of
    {ok, More} -> body(S, Len, <<Buf/binary, More/binary>>);
    _ -> ok
  end.

wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.
