%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Communication statistics of sources, routers and the main server:
%%% bytes_received / bytes_sent count the messages they handle and send, as
%%% clients do (external term size of the message: nerl_tools:calculate_size/1).
%%% The peers are legacy sinks of nerlTransport_tests.
%%% @end
%%%-------------------------------------------------------------------
-module(communicationStats_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

communication_stats_test_() ->
  {timeout, 60, fun() ->
                  Holder = nerlTransport_tests:setup(),
                  nerlTransport_tests:configure(#{<<"wire">> => <<"legacy">>}),
                  logger:set_primary_config(level, none),
                  Sinks = [commStatsR0, commStatsC1, commStatsMain, apiServer],
                  Ports = maps:from_list([{S, nerlTransport_tests:legacy_sink(S)} || S <- Sinks]),
                  try
                    source_counts_bytes(Ports),
                    router_counts_bytes(Ports),
                    main_server_counts_bytes(Ports)
                  after
                    nerlTransport_tests:stop_sinks(Sinks),
                    nerlTransport_tests:cleanup(Holder),
                    %% late deliveries from the sinks must not leak into the next test module
                    timer:sleep(50),
                    nerlTransport_tests:flush()
                  end
                end}.

bytes(Ets) -> {stats:get_bytes_received(Ets), stats:get_bytes_sent(Ets)}.

%% messages of a source (state functions called with the process dictionary of the
%% source) and the batches its transmitter sends
source_counts_bytes(Ports) ->
  Port = maps:get(commStatsR0, Ports),
  EtsRef = ets:new(source_ets, [set, public]),
  ets:insert(EtsRef, [{my_name, commStatsSource}, {my_router, {"127.0.0.1", Port}}]),
  StatsEts = stats:generate_stats_ets(),
  put(source_ets, EtsRef),
  put(source_stats_ets, StatsEts),
  %% #source_statem_state{ets_ref, batchesList, castingTo, myName, source_pid, transmitter_pid, csvName, nerlTensorType}
  S = {source_statem_state, EtsRef, [], [], commStatsSource, self(), self(), "", float},
  sourceStatem:idle(cast, {stopCasting}, S),
  ?assertEqual({erlang:external_size({stopCasting}), 0}, bytes(StatsEts)),
  sourceStatem:idle(cast, {statistics}, S), % answered: statistics to the main server
  {Received, Sent} = bytes(StatsEts),
  ?assertEqual(erlang:external_size({stopCasting}) + erlang:external_size({statistics}), Received),
  ?assert(Sent > 0),
  %% a batch of the transmitter
  Tx = ets:new(transmitter_ets, [set, public]),
  ets:insert(Tx, [{my_name, commStatsSource}, {my_router, {"127.0.0.1", Port}}, {batches_skipped, 0},
                  {batches_issue, 0}, {stats_ets, StatsEts}]),
  Batch = {<<1, 2, 3, 4, 5, 6, 7, 8>>, float},
  Msgs = stats:get_messages_sent(StatsEts),
  sourceSendingPolicies:prepare_and_send(Tx, 0, Batch, 7, [{commStatsC1, "w1"}]),
  ?assertEqual(Sent + erlang:external_size({commStatsSource, commStatsC1, "w1", 7, Batch}), stats:get_bytes_sent(StatsEts)),
  ?assertEqual(Msgs + 1, stats:get_messages_sent(StatsEts)).

%% a router counts what it routes (legacy /unicast and /broadcast bodies) and its statistics
router_counts_bytes(Ports) ->
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{commStatsR1, 1}, {commStatsC1, maps:get(commStatsC1, Ports)},
                                                               {commStatsMain, maps:get(commStatsMain, Ports)}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{commStatsR1, commStatsC1}, {commStatsR1, commStatsMain}]],
  Pid = routerGenserver:start_link({commStatsR1, none, G}),
  unlink(Pid),
  try
    {dictionary, Dict} = process_info(Pid, dictionary),
    StatsEts = proplists:get_value(router_stats_ets, Dict),
    Data = {commStatsSource, commStatsC1, w1, 1, {<<0:800>>, float}},
    Msg = {unicast, {commStatsC1, {"batch", Data}}},
    gen_server:cast(Pid, Msg),
    _ = sys:get_state(Pid),
    ?assertEqual(erlang:external_size(Msg), stats:get_bytes_received(StatsEts)),
    ?assertEqual(erlang:external_size(Data), stats:get_bytes_sent(StatsEts)),
    Broadcast = {broadcast, {[commStatsC1, commStatsMain], {"batch", Data}}},
    gen_server:cast(Pid, Broadcast),
    _ = sys:get_state(Pid),
    ?assertEqual(erlang:external_size(Msg) + erlang:external_size(Broadcast), stats:get_bytes_received(StatsEts)),
    ?assertEqual(3 * erlang:external_size(Data), stats:get_bytes_sent(StatsEts))
  after
    catch gen_server:stop(Pid),
    digraph:delete(G)
  end.

%% the main server counts the requests it handles and what it sends (here: the
%% statistics requests to the entities, through its router)
main_server_counts_bytes(Ports) ->
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {commStatsR0, maps:get(commStatsR0, Ports)},
                                                               {commStatsC1, 3}, {apiServer, maps:get(apiServer, Ports)}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end
   || {A, B} <- [{mainServer, commStatsR0}, {commStatsR0, commStatsC1}, {commStatsR0, apiServer}]],
  Pid = mainGenserver:start_link({mainServer, [commStatsC1], 1, #{}, G, dev}),
  unlink(Pid),
  try
    {dictionary, Dict} = process_info(Pid, dictionary),
    StatsEts = ets:lookup_element(proplists:get_value(etsStats, Dict), mainServer, 2),
    Request = {statistics, <<"getStatistics">>},
    gen_server:cast(Pid, Request),
    _ = sys:get_state(Pid),
    ?assertEqual(erlang:external_size(Request), stats:get_bytes_received(StatsEts)),
    ?assertEqual(erlang:external_size(""), stats:get_bytes_sent(StatsEts)), % the request to the entities has no body
    Training = {clientsTraining, <<>>},
    gen_server:cast(Pid, Training),
    _ = sys:get_state(Pid),
    ?assertEqual(erlang:external_size(Request) + erlang:external_size(Training), stats:get_bytes_received(StatsEts)),
    ?assertEqual(erlang:external_size("") + erlang:external_size("mainServer"), stats:get_bytes_sent(StatsEts)) % phase to the clients
  after
    catch gen_server:stop(Pid),
    digraph:delete(G)
  end.
