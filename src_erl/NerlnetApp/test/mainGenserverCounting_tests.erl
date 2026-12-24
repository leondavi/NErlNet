%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of a real mainGenserver: messages counted once.
%%%   * jsonReceived counts devices, not messages: a device whose post is
%%%     retried (the deployment retries /jsonReceived) is one device, and
%%%     received_jsons_done is acked once;
%%%   * a statistics reply of an entity is one received message.
%%% @end
%%%-------------------------------------------------------------------
-module(mainGenserverCounting_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

counting_test_() ->
  [{setup, fun setup/0, fun cleanup/1, fun(P) -> ?_test(json_received_devices(P)) end},
   {setup, fun setup/0, fun cleanup/1, fun(P) -> ?_test(json_received_single_device(P)) end},
   {setup, fun setup/0, fun cleanup/1, fun(P) -> ?_test(statistics_reply_counted_once(P)) end}].

setup() ->
  application:set_env(nerlnetApp, api_notifier_budget_ms, 100), % no apiServer: the acks fall back at once
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, none),
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {r1, 2}, {c1, 3}, {s1, 4}, {apiServer, 9}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{mainServer, r1}, {r1, c1}, {r1, s1}, {r1, apiServer}]],
  Pid = mainGenserver:start_link({mainServer, [c1], 1, #{}, G, dev}),
  unlink(Pid),
  Pid.

cleanup(Pid) ->
  application:unset_env(nerlnetApp, api_notifier_budget_ms),
  catch exit(Pid, kill),
  nerlTransport:reset(),
  logger:set_primary_config(level, notice).

dict(Pid, Key) ->
  {dictionary, D} = erlang:process_info(Pid, dictionary),
  proplists:get_value(Key, D).

cast(Pid, Msg) -> gen_server:cast(Pid, Msg), _ = sys:get_state(Pid), ok.

acks_sent(Pid, Fun) ->
  Before = mainApiNotifier:next_seq(dict(Pid, api_notifier)),
  Fun(),
  mainApiNotifier:next_seq(dict(Pid, api_notifier)) - Before.

json(Pid, Device, Others) -> cast(Pid, {jsonReceived, term_to_binary({Device, Others})}).

%% two other devices; devB's post arrives twice: the cluster is not ready before devC
json_received_devices(P) ->
  ?assertEqual(0, acks_sent(P, fun() -> json(P, dev, 2), json(P, devB, 2), json(P, devB, 2) end)),
  ?assertEqual(1, acks_sent(P, fun() -> json(P, devC, 2), json(P, devC, 2) end)).

json_received_single_device(P) ->
  ?assertEqual(1, acks_sent(P, fun() -> json(P, dev, 0), json(P, dev, 0) end)).

statistics_reply_counted_once(P) ->
  StatsEts = ets:lookup_element(dict(P, etsStats), mainServer, 2),
  cast(P, {statistics, <<"getStatistics">>}),
  Before = stats:get_messages_received(StatsEts),
  cast(P, {statistics, term_to_binary({c1, "messages_received:0:int"})}),
  ?assertEqual(Before + 1, stats:get_messages_received(StatsEts)).
