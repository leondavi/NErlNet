%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Regression test: revert auto with holdDownMs 0 on a link whose
%%% primary stays down must not probe in a tight loop (a probe process and a
%%% TCP connect per scheduler turn); probes are spaced by a minimum interval.
%%% @end
%%%-------------------------------------------------------------------
-module(transport_probe_loop_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("nerlTransport.hrl").

-define(HOST, "127.0.0.1").

probe_interval_test_() ->
  {timeout, 30, fun probe_interval/0}.

probe_interval() ->
  logger:set_primary_config(level, emergency),
  Port = free_port(),
  Counters = counters:new(2 * ?NUM_CLASSES, []),
  Limits = {0, 0, 0, 0},
  Opts = #{key => {rf, ?HOST, Port}, host => ?HOST, port => Port, peer => <<"p">>,
           counters => Counters, limits => Limits, wire => frame, max_chunk => 1048576,
           failover => #{enabled => true, fail_threshold => 1, hold_down_ms => 0,
                         revert => auto, revert_quiet_ms => 0}},
  {ok, Pid} = nerlLinkSender:start_link(Opts),
  unlink(Pid),
  Link = #link_ref{key = {rf, ?HOST, Port}, pid = Pid, peer = <<"p">>, counters = Counters, limits = Limits,
                   stats_ets = undefined, head_drop = {false, false, false, false}},
  ok = nerlLinkSender:enqueue(Link, item(1), nowait),
  wait_until(fun() -> maps:get(shim, nerlLinkSender:info(Pid)) =:= on end, 300),
  erlang:trace(Pid, true, ['receive']),
  timer:sleep(1000),
  erlang:trace(Pid, false, ['receive']),
  Probes = count_probes(0),
  ?assert(Probes =< 20),
  nerlLinkSender:stop(Pid),
  logger:set_primary_config(level, notice).

count_probes(N) ->
  receive
    {trace, _, 'receive', probe} -> count_probes(N + 1);
    {trace, _, 'receive', _} -> count_probes(N)
  after 100 -> N
  end.

item(N) ->
  F = (nerlFrame:new(?CLASS_DATA, N, <<"batch">>, <<"rf">>, [<<"d">>], <<"x">>))#nerl_frame{ttl = 16},
  #link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"d">>], bytes = 1, barrier = false,
             frame = F, header = nerlFrame:encode_header(F)}.

free_port() ->
  {ok, L} = gen_tcp:listen(0, [{reuseaddr, true}]),
  {ok, P} = inet:port(L),
  gen_tcp:close(L),
  P.

wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.
