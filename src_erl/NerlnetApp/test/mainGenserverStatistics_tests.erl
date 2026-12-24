%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Statistics collection of mainGenserver: every getStatistics request
%%% of the apiServer is answered once, after every entity answered THAT
%%% request. Replies of an earlier, unfinished request (an entity that did not
%%% answer, e.g. busy) must not count for the next one, and an entity that
%%% answers twice counts once.
%%% The router of the main server is a legacy sink of nerlTransport_tests: the
%%% statistics report to the apiServer arrives there as /unicast.
%%% @end
%%%-------------------------------------------------------------------
-module(mainGenserverStatistics_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% the sink reports to the process that starts it: setup runs in the test process
statistics_test_() ->
  {timeout, 30, fun() ->
                  Ctx = setup(),
                  try one_report_per_request(Ctx) after cleanup(Ctx) end
                end}.

setup() ->
  Holder = nerlTransport_tests:setup(),
  nerlTransport_tests:configure(#{<<"wire">> => <<"legacy">>}),
  logger:set_primary_config(level, none),
  RouterPort = nerlTransport_tests:legacy_sink(statsRouterR1),
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {statsRouterR1, RouterPort}, {c1, 3}, {s1, 4}, {apiServer, 9}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end
   || {A, B} <- [{mainServer, statsRouterR1}, {statsRouterR1, c1}, {statsRouterR1, s1}, {statsRouterR1, apiServer}]],
  Pid = mainGenserver:start_link({mainServer, [c1], 1, #{}, G, dev}),
  unlink(Pid),
  {Holder, Pid, G}.

cleanup({Holder, Pid, G}) ->
  catch gen_server:stop(Pid),
  nerlTransport_tests:stop_sinks([statsRouterR1]),
  digraph:delete(G),
  nerlTransport_tests:cleanup(Holder).

request(Pid) -> gen_server:cast(Pid, {statistics, <<"getStatistics">>}), _ = sys:get_state(Pid), ok.

reply(Pid, Entity) -> gen_server:cast(Pid, {statistics, term_to_binary({Entity, "stats_of_" ++ atom_to_list(Entity)})}), _ = sys:get_state(Pid), ok.

%% number of statistics reports that reached the apiServer (through the router) within Ms
reports(Ms) ->
  receive
    {legacy, statsRouterR1, <<"unicast">>, _CType, Body} ->
      case catch binary_to_term(Body) of
        {apiServer, {"statistics", _}} -> 1 + reports(Ms);
        _ -> reports(Ms)
      end;
    {legacy, statsRouterR1, _Action, _CType, _Body} -> reports(Ms)
  after Ms -> 0
  end.

one_report_per_request({_Holder, Pid, _G}) ->
  %% entities: statsRouterR1, c1, s1. Request 1: s1 and the router never answer
  request(Pid),
  reply(Pid, c1),
  ?assertEqual(0, reports(300)),
  %% request 2: c1 and s1 answer (c1 twice) - the router has not answered yet
  request(Pid),
  reply(Pid, c1),
  reply(Pid, c1),
  reply(Pid, s1),
  ?assertEqual(0, reports(300)),
  reply(Pid, statsRouterR1),
  ?assertEqual(1, reports(1000)),
  %% request 3 is answered on its own
  request(Pid),
  [reply(Pid, E) || E <- [statsRouterR1, c1, s1]],
  ?assertEqual(1, reports(1000)),
  ?assert(is_process_alive(Pid)).

%% an entity that never answers: at the deadline the others are reported (once)
deadline_test_() ->
  {timeout, 30, fun() ->
                  application:set_env(nerlnetApp, stats_collect_timeout_ms, 500),
                  Ctx = {_, Pid, _} = setup(),
                  try
                    request(Pid),
                    reply(Pid, c1),
                    reply(Pid, statsRouterR1),
                    ?assertEqual(1, reports(1500)), % s1 never answered
                    reply(Pid, s1),                 % late: ignored
                    ?assertEqual(0, reports(800))
                  after
                    cleanup(Ctx),
                    application:unset_env(nerlnetApp, stats_collect_timeout_ms)
                  end
                end}.
