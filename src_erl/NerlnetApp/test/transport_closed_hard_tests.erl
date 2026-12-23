%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Regression test: a peer that accepts the connection and closes it
%%% without answering (a proxy or port forwarder whose backend is gone, e.g.
%%% docker-proxy in front of a stopped container) is a hard failure of the
%%% link (connection_lost), like connect_failed: failThreshold such failures
%%% take the link down, so router failover can detour around it.
%%% @end
%%%-------------------------------------------------------------------
-module(transport_closed_hard_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("nerlTransport.hrl").

-define(HOST, "127.0.0.1").

closed_without_answer_is_hard_failure_test_() ->
  {timeout, 30, fun closed_without_answer/0}.

closed_without_answer() ->
  logger:set_primary_config(level, emergency),
  {Server, Port} = closing_peer(),
  Counters = counters:new(2 * ?NUM_CLASSES, []),
  Limits = {0, 0, 0, 0},
  Stats = ets:new(stats, [set, public]),
  Opts = #{key => {rf, ?HOST, Port}, host => ?HOST, port => Port, peer => <<"p">>,
           counters => Counters, limits => Limits, wire => frame, max_chunk => 1048576, stats_ets => Stats,
           failover => #{enabled => false, fail_threshold => 2, hold_down_ms => 5000,
                         revert => never, revert_quiet_ms => 1000}},
  {ok, Pid} = nerlLinkSender:start_link(Opts),
  unlink(Pid),
  Link = #link_ref{key = {rf, ?HOST, Port}, pid = Pid, peer = <<"p">>, counters = Counters, limits = Limits,
                   stats_ets = Stats, head_drop = {false, false, false, false}},
  [ok = nerlLinkSender:enqueue(Link, item(N), nowait) || N <- [1, 2, 3]],
  %% three data requests (no retries), each answered by a closed connection
  wait_until(fun() -> stat(Stats, failed) =:= 3 end, 300),
  ?assertMatch(#{down := true}, nerlLinkSender:info(Pid)),
  ?assertEqual(1, stat(Stats, down)),
  ?assertEqual(1, stat(Stats, down_events)),
  nerlLinkSender:stop(Pid),
  exit(Server, kill),
  logger:set_primary_config(level, notice).

item(N) ->
  F = (nerlFrame:new(?CLASS_DATA, N, <<"batch">>, <<"rf">>, [<<"d">>], term_to_binary({n, N})))#nerl_frame{ttl = 16},
  #link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"d">>], bytes = byte_size(F#nerl_frame.payload),
             barrier = false, frame = F, header = nerlFrame:encode_header(F)}.

%% reads each request, then closes the connection without a response
closing_peer() ->
  {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
  {ok, Port} = inet:port(L),
  Pid = spawn(fun() -> accept_loop(L) end),
  ok = gen_tcp:controlling_process(L, Pid),
  {Pid, Port}.

accept_loop(L) ->
  case gen_tcp:accept(L) of
    {ok, S} ->
      _ = gen_tcp:recv(S, 0, 1000),
      gen_tcp:close(S),
      accept_loop(L);
    _ -> ok
  end.

stat(Ets, Stat) ->
  case ets:lookup(Ets, nerlLinkSender:stat_key(<<"p">>, Stat)) of
    [{_, V}] -> V;
    [] -> 0
  end.

wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.
