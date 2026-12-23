%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the timers of clientStatem (state functions called
%%% in the test process, which plays the client):
%%%   * memory sampling: a phase that ends and starts again within one
%%%     sampling interval keeps ONE sampling loop (the timer of the former
%%%     phase must not start a second one);
%%%   * the workers-done monitor ends when its client is gone.
%%% @end
%%%-------------------------------------------------------------------
-module(clientStatemTimers_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(INTERVAL_MS, 1000). % ?MEMORY_SAMPLE_INTERVAL_MS of clientStatem

state(Ets) -> {client_statem_state, c1, Ets, undefined, []}.

setup() ->
  put(client_stats_ets, stats:generate_stats_ets()),
  put(performance_stats_ets, stats:generate_performance_stats_ets()),
  Workers = ets:new(workers_ets, [set]),
  Ets = ets:new(client_data, [set, public]),
  ets:insert(Ets, [{workers_ets, Workers}, {workersNames, []}, {active_workers_streams, []}, {all_workers_done, false},
                   {myName, c1}, {monitoring_workers_done_running, false}]),
  put(workers_ets, Workers),
  put(client_data, Ets),
  Ets.

%% process messages (timers of the client) waiting in the mailbox
infos(Wait) ->
  receive M when not is_tuple(M); element(1, M) =/= '$gen_cast' -> [M | infos(0)]
  after Wait -> []
  end.

%% every process message that arrives within Ms
infos_for(Ms) ->
  Deadline = erlang:monotonic_time(millisecond) + Ms,
  infos_until(Deadline).

infos_until(Deadline) ->
  Left = max(0, Deadline - erlang:monotonic_time(millisecond)),
  receive M when not is_tuple(M); element(1, M) =/= '$gen_cast' -> [M | infos_until(Deadline)]
  after Left -> []
  end.

%% feeds the messages back to the client in state StateName
deliver(StateName, Msgs, S) -> [clientStatem:StateName(info, M, S) || M <- Msgs], ok.

memory_sampling_single_loop_test_() ->
  {timeout, 30, fun() ->
    Ets = setup(),
    S = state(Ets),
    {next_state, waitforWorkers, _} = clientStatem:idle(cast, {training}, S),
    deliver(training, infos(100), S),                         % first sample, re-arms the timer
    {next_state, waitforWorkers, _} = clientStatem:training(cast, {idle}, S),
    {next_state, waitforWorkers, _} = clientStatem:idle(cast, {training}, S), % before the timer fired
    deliver(training, infos(100), S),
    deliver(training, infos_for(?INTERVAL_MS + 300), S),      % the old phase's timer and the new one
    Pending = infos_for(?INTERVAL_MS + 300),
    ?assertEqual(1, length(Pending))
  end}.

workers_done_monitor_ends_with_client_test_() ->
  {timeout, 30, fun() ->
    Ets = ets:new(client_data, [set, public]),
    ets:insert(Ets, [{active_workers_streams, [{w1, s1}]}, {monitoring_workers_done_running, false}]),
    Client = spawn(fun() -> receive stop -> ok end end),
    Before = processes(),
    clientStatem_monitor(Ets, Client),
    timer:sleep(50),
    [Monitor] = processes() -- Before,
    Client ! stop,
    timer:sleep(300),
    ?assertNot(is_process_alive(Monitor)),
    ets:delete(Ets)
  end}.

%% the monitor is started by training/predict {idle} while streams are active
clientStatem_monitor(Ets, ClientPid) ->
  put(my_pid, ClientPid),
  put(client_stats_ets, stats:generate_stats_ets()),
  put(performance_stats_ets, stats:generate_performance_stats_ets()),
  {keep_state, _} = clientStatem:predict(cast, {idle}, state(Ets)),
  ok.
