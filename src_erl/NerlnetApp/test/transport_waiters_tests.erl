%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Regression tests: a sender parked on a full queue (enqueue
%%% {wait, Ms}) is admitted as soon as a reservation is released, whatever
%%% the path that releases it (here: a REROUTED frame dropped by the failover
%%% shim), and an admitted item takes the same path as an item that found
%%% room (on a failover shim: it is detoured, not queued for the dead peer).
%%%
%%% The reservation of a sender that is between reserve and cast is
%%% simulated by adding to the link counters directly.
%%% @end
%%%-------------------------------------------------------------------
-module(transport_waiters_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("nerlTransport.hrl").

-define(HOST, "127.0.0.1").

waiter_woken_by_release_test_() ->
  {timeout, 30, fun waiter_woken_by_release/0}.

waiter_woken_by_release() ->
  logger:set_primary_config(level, emergency),
  {Pid, Link = #link_ref{counters = Ref}} = shim_link(),
  %% a sender reserved the only data slot and has not cast its item yet
  counters:add(Ref, ?CLASS_DATA + 1, 1),
  counters:add(Ref, ?CLASS_DATA + 5, 100),
  Test = self(),
  spawn(fun() ->
            T0 = erlang:monotonic_time(millisecond),
            R = nerlLinkSender:enqueue(Link, item(2, 0), {wait, 3000}),
            Test ! {waited, R, erlang:monotonic_time(millisecond) - T0}
        end),
  wait_until(fun() -> maps:get(waiters, nerlLinkSender:info(Pid)) =:= 1 end, 200),
  %% its item arrives: a frame already detoured once, dropped by the shim
  gen_server:cast(Pid, {enq, item(1, ?FRAME_FLAG_REROUTED)}),
  receive
    {waited, Result, Ms} ->
      ?assertEqual(ok, Result),
      ?assert(Ms < 1000)
  after 5000 -> error(no_reply)
  end,
  nerlLinkSender:stop(Pid),
  logger:set_primary_config(level, notice).

%% link rf -> p (nothing listens on p), failover on, failThreshold 1, data
%% queue limit 1: the first frame fails and the link becomes a shim
shim_link() ->
  Port = free_port(),
  Counters = counters:new(2 * ?NUM_CLASSES, []),
  Limits = {0, 0, 1, 0},
  Opts = #{key => {rf, ?HOST, Port}, host => ?HOST, port => Port, peer => <<"p">>,
           counters => Counters, limits => Limits, wire => frame, max_chunk => 1048576,
           failover => #{enabled => true, fail_threshold => 1, hold_down_ms => 5000,
                         revert => never, revert_quiet_ms => 1000}},
  {ok, Pid} = nerlLinkSender:start_link(Opts),
  unlink(Pid),
  Link = #link_ref{key = {rf, ?HOST, Port}, pid = Pid, peer = <<"p">>, counters = Counters, limits = Limits,
                   stats_ets = undefined, head_drop = {false, false, false, false}},
  ok = nerlLinkSender:enqueue(Link, item(0, 0), nowait),
  wait_until(fun() -> maps:get(shim, nerlLinkSender:info(Pid)) =:= on end, 300),
  wait_until(fun() -> nerlLinkSender:queue_depth(Link, ?CLASS_DATA) =:= 0 end, 300),
  {Pid, Link}.

item(N, Flags) ->
  F = (nerlFrame:new(?CLASS_DATA, N, <<"batch">>, <<"rf">>, [<<"d">>], binary:copy(<<N>>, 100)))#nerl_frame{ttl = 16},
  F2 = F#nerl_frame{flags = F#nerl_frame.flags bor Flags},
  #link_item{kind = frame, class = ?CLASS_DATA, dests = [<<"d">>], bytes = 100, barrier = false,
             frame = F2, header = nerlFrame:encode_header(F2)}.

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
