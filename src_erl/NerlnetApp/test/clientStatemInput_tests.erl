%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of clientStatem with malformed /batch, /start_stream and
%%% /end_stream bodies (remote input): the client counts and drops them and
%%% keeps running (it is a temporary child: a crash would end the client and
%%% its workers for the rest of the experiment). Well formed bodies still
%%% reach the worker.
%%% @end
%%%-------------------------------------------------------------------
-module(clientStatemInput_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

state(Ets) -> {client_statem_state, c1, Ets, undefined, []}.

setup() ->
  put(client_stats_ets, stats:generate_stats_ets()),
  put(performance_stats_ets, stats:generate_performance_stats_ets()),
  put(flow_control, #{enabled => false}),
  Workers = ets:new(workers_ets, [set]),
  ets:insert(Workers, {w1, {self(), args}}),
  Ets = ets:new(client_data, [set, public]),
  ets:insert(Ets, [{workers_ets, Workers}, {active_workers_streams, []}, {myName, c1}]),
  put(workers_ets, Workers),
  Ets.

bad() -> stats:get_bad_messages(get(client_stats_ets)).

streams(Ets) -> ets:lookup_element(Ets, active_workers_streams, 2).

flush() -> receive {'$gen_cast', _} = M -> [M | flush()] after 0 -> [] end.

malformed_sample_test() ->
  Ets = setup(),
  [?assertMatch({next_state, Phase, _}, clientStatem:Phase(cast, {sample, Body}, state(Ets)))
   || Phase <- [training, predict],
      Body <- [<<"junk">>, term_to_binary({s1, c1, "w1"}), term_to_binary(ok)]],
  ?assertEqual(6, bad()),
  ?assertEqual([], flush()).

malformed_stream_test() ->
  Ets = setup(),
  Bodies = [<<1, 2, 3>>, term_to_binary({s1, c1}), term_to_binary({s1, c1, c2}), term_to_binary({s1, c1, "w1"})],
  [?assertMatch({keep_state, _}, clientStatem:Phase(cast, {Action, Body}, state(Ets)))
   || Phase <- [training, predict], Action <- [start_stream, end_stream], Body <- Bodies],
  ?assertEqual(16, bad()),
  ?assertEqual([], streams(Ets)), % an unknown worker never enters the active streams
  ?assertEqual([], flush()).

well_formed_test() ->
  Ets = setup(),
  ?assertMatch({next_state, training, _}, clientStatem:training(cast, {sample, term_to_binary({s1, c1, w1, 7, <<1>>})}, state(Ets))),
  ?assertMatch({keep_state, _}, clientStatem:training(cast, {start_stream, term_to_binary({s1, c1, w1})}, state(Ets))),
  ?assertMatch({keep_state, _}, clientStatem:predict(cast, {end_stream, term_to_binary({s1, c1, w1})}, state(Ets))),
  ?assertEqual(0, bad()),
  ?assertEqual([{w1, s1}], streams(Ets)),
  ?assertEqual([{'$gen_cast', {sample, s1, 7, <<1>>}}, {'$gen_cast', {start_stream, s1}},
                {'$gen_cast', {end_stream, s1}}], flush()).
