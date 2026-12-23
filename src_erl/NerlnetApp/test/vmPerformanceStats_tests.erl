%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Performance statistics of the clients measure the Nerlnet VM (the
%%% BEAM process, NIF threads included), not the whole machine: memory is the
%%% resident set size of the VM, CPU utilization the CPU time of the VM over
%%% the phase (statistics(runtime)) per core of the machine.
%%% @end
%%%-------------------------------------------------------------------
-module(vmPerformanceStats_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% resident set size of this OS process, as ps reports it (bytes)
ps_rss() ->
  list_to_integer(string:trim(os:cmd("ps -o rss= -p " ++ os:getpid()))) * 1024.

memory_is_the_vm_rss_test() ->
  Rss = stats:query_memory_usage(),
  ?assert(Rss >= erlang:memory(total) div 2), % the VM heap is part of the RSS
  Ps = ps_rss(),
  ?assert(Rss > Ps div 2 andalso Rss < Ps * 2).

%% burns CPU in N processes for Ms
burn(N, Ms) ->
  Self = self(),
  Until = erlang:monotonic_time(millisecond) + Ms,
  Loop = fun Spin() -> case erlang:monotonic_time(millisecond) < Until of true -> Spin(); false -> ok end end,
  Pids = [spawn_link(fun() -> Loop(), Self ! {done, self()} end) || _ <- lists:seq(1, N)],
  [receive {done, P} -> ok end || P <- Pids],
  ok.

cpu_is_the_vm_cpu_time_per_core_test() ->
  Perf = stats:generate_performance_stats_ets(),
  Cores = stats:get_value(Perf, num_of_cores),
  ?assert(Cores >= 1),
  {R0, _} = erlang:statistics(runtime),
  W0 = erlang:monotonic_time(millisecond),
  stats:reset_query_cpu_util_cores(),
  burn(2, 300),
  stats:update_cpu_util_per_core(Perf, train),
  {R1, _} = erlang:statistics(runtime),
  W1 = erlang:monotonic_time(millisecond),
  Utils = [stats:get_value(Perf, list_to_atom("cpu_train_util_core_" ++ integer_to_list(I))) || I <- lists:seq(0, Cores - 1)],
  %% the same share of every core: VM CPU time / (wall time x cores), in percent
  [U | _] = Utils,
  ?assertEqual([U], lists:usort(Utils)),
  Upper = 100 * (R1 - R0) / max(1, (W1 - W0 - 10) * Cores) + 1,
  ?assert(U > 0),
  ?assert(U =< min(100.0, Upper)),
  %% two busy processes: at least ~1.5 cores of the machine over the phase
  ?assert(U >= 100 * 1.5 / Cores / 2).
