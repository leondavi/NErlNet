%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Defence in depth of mainGenserver: malformed casts (bodies that are
%%% not terms, wrong shapes, unknown entity names, bad numbers) are logged and
%%% counted as bad_messages; the main server keeps running (it is a temporary
%%% child: a crash would end the experiment). No atoms are created from them.
%%% @end
%%%-------------------------------------------------------------------
-module(mainGenserverRobustness_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

malformed_test_() ->
  {setup, fun setup/0, fun cleanup/1, fun(Pid) -> [{timeout, 30, fun() -> malformed(Pid) end}] end}.

setup() ->
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, none),
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {r1, 2}, {c1, 3}, {s1, 4}, {apiServer, 9}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{mainServer, r1}, {r1, c1}, {r1, s1}, {r1, apiServer}]],
  Pid = mainGenserver:start_link({mainServer, [c1], 1, #{}, G, dev}),
  unlink(Pid),
  {Pid, G}.

cleanup({Pid, G}) ->
  catch gen_server:stop(Pid),
  nerlTransport:reset(),
  digraph:delete(G),
  logger:set_primary_config(level, notice).

bad_messages(Pid) ->
  {dictionary, Dict} = erlang:process_info(Pid, dictionary),
  EtsStats = proplists:get_value(etsStats, Dict),
  [{mainServer, StatsEts}] = ets:lookup(EtsStats, mainServer),
  stats:get_bad_messages(StatsEts).

malformed({Pid, _G}) ->
  Casts = [{jsonReceived, <<"not a term">>},
           {jsonReceived, term_to_binary(just_an_atom)},
           {sourceDone, <<131, 1, 2>>},
           {sourceDone, term_to_binary({not_a, name})},
           {sourceAckDataReady, term_to_binary("noSuchSourceXYZ123")},
           {clientAck, term_to_binary(<<"noSuchClientXYZ123">>)},
           {clientAck, <<"junk">>},
           {statistics, <<"junk statistics">>},
           {statistics, term_to_binary({"notAnAtom", "x"})},
           {initCSV, 0, "abc", "s1", "w1", <<"training">>, "1", "float", <<>>},          % total is not a number
           {initCSV, 0, "1", "noSuchSourceXYZ456", "w1", <<"training">>, "1", "float", <<>>},
           {clientsPhaseUpdate, <<"noSuchPhaseXYZ">>},
           {lossFunction, <<"bad loss">>},
           {lossFunctionBatch, <<"bad batch">>},
           {lossFunctionBatch, term_to_binary(not_a_list)},
           {predictRes, <<"bad result">>}],
  Bad0 = bad_messages(Pid),
  [begin gen_server:cast(Pid, C), _ = sys:get_state(Pid) end || C <- Casts],
  ?assert(is_process_alive(Pid)),
  ?assert(bad_messages(Pid) - Bad0 >= 10),
  %% startCasting with an unknown source: dropped, known ones still cast
  gen_server:cast(Pid, {startCasting, <<"noSuchSourceXYZ789">>}),
  _ = sys:get_state(Pid),
  ?assert(is_process_alive(Pid)),
  %% no atom was created from the remote names
  ?assertError(badarg, list_to_existing_atom("noSuchSourceXYZ456")),
  ?assertError(badarg, list_to_existing_atom("noSuchSourceXYZ789")).
