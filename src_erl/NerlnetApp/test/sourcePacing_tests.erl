%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the source pacing schedule (sourceSendingPolicies:pace/1):
%%% the average rate follows the configured frequency, also for intervals that
%%% are not whole milliseconds or are shorter than one millisecond.
%%% @end
%%%-------------------------------------------------------------------
-module(sourcePacing_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

rate(Freq, N) ->
  sourceSendingPolicies:reset_pace(),
  T0 = erlang:monotonic_time(microsecond),
  [sourceSendingPolicies:pace(1000 / Freq) || _ <- lists:seq(1, N)],
  N / ((erlang:monotonic_time(microsecond) - T0) / 1.0e6).

slack() ->
  case os:getenv("NERLNET_TIMING_TOLERANCE") of
    false -> 1.0;
    V -> try list_to_float(V) catch _:_ -> float(list_to_integer(V)) end
  end.

%% never faster than configured (the schedule only sleeps less after a late wake up)
pace_never_faster_test_() ->
  {timeout, 30, fun() ->
    [?assert(rate(F, N) =< F * 1.01) || {F, N} <- [{150, 60}, {700, 300}, {2500, 1000}]]
  end}.

%% close to the configured rate (the former per-send sleep reached 83 % at 150 Hz and 50 % at 1000 Hz)
pace_accuracy_test_() ->
  {timeout, 30, fun() ->
    Min = 1 - 0.05 * slack(),
    [?assert(rate(F, N) >= F * Min) || {F, N} <- [{150, 60}, {1000, 500}, {2500, 1000}]]
  end}.

pace_disabled_test() ->
  sourceSendingPolicies:reset_pace(),
  ?assertEqual(ok, sourceSendingPolicies:pace(0)),
  ?assertEqual(ok, sourceSendingPolicies:pace(-1.0)).
