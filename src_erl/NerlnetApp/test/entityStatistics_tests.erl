%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Statistics requests of the main server are answered by clients and
%%% sources in every state (the main server reports to the apiServer only once
%%% every entity answered), and a client waiting for its workers does not take
%%% {statistics} (or any 1-tuple that is not a phase) for a phase change.
%%% The state functions are called directly with the process dictionary of
%%% the entity; its router is a legacy sink of nerlTransport_tests, where the
%%% statistics to the main server arrive as /unicast.
%%% @end
%%%-------------------------------------------------------------------
-module(entityStatistics_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(ROUTER, entityStatsRouter).

statistics_test_() ->
  {timeout, 60, fun() ->
                  Holder = nerlTransport_tests:setup(),
                  nerlTransport_tests:configure(#{<<"wire">> => <<"legacy">>}),
                  logger:set_primary_config(level, none),
                  Port = nerlTransport_tests:legacy_sink(?ROUTER),
                  try
                    client_answers_in_every_state(Port),
                    client_waiting_for_workers_keeps_its_phase(Port),
                    source_answers_while_casting(Port)
                  after
                    nerlTransport_tests:stop_sinks([?ROUTER]),
                    nerlTransport_tests:cleanup(Holder)
                  end
                end}.

%% the statistics an entity sent to the main server within 1 s
stats_sent(Entity) ->
  receive
    {legacy, ?ROUTER, <<"unicast">>, _CType, Body} ->
      case catch binary_to_term(Body) of
        {mainServer, {"statistics", {Entity, Data}}} -> Data;
        _ -> stats_sent(Entity)
      end;
    {legacy, ?ROUTER, _Action, _CType, _Body} -> stats_sent(Entity)
  after 1000 -> none
  end.

client_dict(Port) ->
  EtsRef = ets:new(client_ets, [set, public]),
  ets:insert(EtsRef, [{my_router, {"127.0.0.1", Port}}, {workersNames, []}]),
  ClientStats = stats:generate_stats_ets(),
  EtsStats = ets:new(ets_stats, [set, public]),
  ets:insert(EtsStats, {statsClient, ClientStats}),
  put(client_data, EtsRef),
  put(ets_stats, EtsStats),
  put(client_stats_ets, ClientStats),
  put(performance_stats_ets, stats:generate_performance_stats_ets()),
  EtsRef.

%% #client_statem_state{myName, etsRef, nextState, waitforWorkers}
client_state(EtsRef, NextState, Waiting) -> {client_statem_state, statsClient, EtsRef, NextState, Waiting}.

client_answers_in_every_state(Port) ->
  EtsRef = client_dict(Port),
  S = client_state(EtsRef, training, []),
  lists:foreach(fun(StateFun) ->
                  Result = clientStatem:StateFun(cast, {statistics}, S),
                  ?assertNotEqual(none, stats_sent(statsClient)),
                  ?assertMatch({keep_state, S}, normalize(Result, StateFun))
                end, [training, predict, idle]).

%% {next_state, Same, S} and {keep_state, S} are the same answer
normalize({next_state, StateFun, S}, StateFun) -> {keep_state, S};
normalize(Other, _StateFun) -> Other.

client_waiting_for_workers_keeps_its_phase(Port) ->
  EtsRef = client_dict(Port),
  S = client_state(EtsRef, training, [w1]),
  ?assertEqual({keep_state, S}, normalize(clientStatem:waitforWorkers(cast, {statistics}, S), waitforWorkers)),
  ?assertNotEqual(none, stats_sent(statsClient)),
  %% a 1-tuple that is not a phase leaves the client waiting for the same phase
  ?assertMatch({_, S}, keep(clientStatem:waitforWorkers(cast, {notAPhase}, S))).

keep({next_state, waitforWorkers, S}) -> {next_state, S};
keep({keep_state, S}) -> {keep_state, S};
keep(Other) -> Other.

source_answers_while_casting(Port) ->
  EtsRef = ets:new(source_ets, [set, public]),
  ets:insert(EtsRef, [{my_name, statsSource}, {my_router, {"127.0.0.1", Port}}]),
  put(source_ets, EtsRef),
  put(source_stats_ets, stats:generate_stats_ets()),
  %% #source_statem_state{ets_ref, batchesList, castingTo, myName, source_pid, transmitter_pid, csvName, nerlTensorType}
  S = {source_statem_state, EtsRef, [], [], statsSource, self(), self(), "", float},
  Result = sourceStatem:castingData(cast, {statistics}, S),
  ?assertNotEqual(none, stats_sent(statsSource)),
  ?assertMatch({_, _}, keep_casting(Result)).

keep_casting({next_state, castingData, S}) -> {next_state, S};
keep_casting({keep_state, S}) -> {keep_state, S};
keep_casting(Other) -> Other.
