%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Regression test: a link requested with the configuration of the
%%% deployment being reset (a sender that read the configuration before
%%% nerlTransport:reset/0 and asks the registry for the link after its
%%% stop_links) must not be created: it would survive the reset and serve the
%%% next deployment with the settings, link emulation and stats table of the
%%% former one.
%%% @end
%%%-------------------------------------------------------------------
-module(transport_reset_race_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("nerlTransport.hrl").

-define(HOST, "127.0.0.1").

no_link_survives_reset_test_() ->
  {setup, fun setup/0, fun cleanup/1, fun(_) -> {timeout, 30, fun no_link_survives_reset/0} end}.

setup() ->
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, emergency),
  Self = self(),
  Holder = case ets:whereis(nerlnet_data) of
             undefined ->
               P = spawn(fun() -> ets:new(nerlnet_data, [named_table, public, set]), Self ! ready,
                                  receive stop -> ok end end),
               receive ready -> ok end,
               P;
             _ -> undefined
           end,
  {ok, S} = nerlSettings:parse(#{<<"batchSize">> => 1, <<"frequency">> => 1}),
  nerlSettings:store(S),
  ok = nerlTransport:configure(#{}),
  Holder.

cleanup(Holder) ->
  nerlTransport:reset(),
  case Holder of
    undefined -> ok;
    _ -> Holder ! stop
  end,
  logger:set_primary_config(level, notice).

no_link_survives_reset() ->
  Cfg = nerlTransport:config(), % the configuration of the deployment about to be reset
  timer:sleep(5),
  Key = {old_entity, ?HOST, 1},
  Registry = whereis(nerlLinkRegistry),
  sys:suspend(Registry),
  Test = self(),
  spawn(fun() -> ok = nerlTransport:reset(), Test ! reset_done end),
  wait_until(fun() -> queue_len(Registry) =:= 1 end, 200),
  spawn(fun() -> Test ! {link_for, nerlTransport:link_for(Key, Cfg)} end),
  wait_until(fun() -> queue_len(Registry) =:= 2 end, 200),
  sys:resume(Registry),
  receive reset_done -> ok after 10000 -> error(reset_timeout) end,
  receive {link_for, _} -> ok after 10000 -> error(link_for_timeout) end,
  ?assertEqual([], nerlLinkRegistry:links()),
  %% a configuration built after the reset gets its links
  {ok, _} = nerlTransport:link_for(Key, nerlTransport:config()),
  ?assertMatch([_], nerlLinkRegistry:links()).

queue_len(Pid) ->
  {message_queue_len, N} = erlang:process_info(Pid, message_queue_len),
  N.

wait_until(Fun, 0) -> ?assert(Fun());
wait_until(Fun, N) ->
  case Fun() of
    true -> ok;
    false -> timer:sleep(10), wait_until(Fun, N - 1)
  end.
