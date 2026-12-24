%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of a source with input it cannot use: a CSV the Erlang
%%% parser fails on (unknown tensor type, a cell that is not a number, no
%%% rows) and a workers list without a known worker. The source process keeps
%%% running (it is a temporary child: a crash ends it for the experiment) and
%%% no atom is created from the remote tensor type.
%%% @end
%%%-------------------------------------------------------------------
-module(sourceInput_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

setup() ->
  logger:set_primary_config(level, none),
  put(source_stats_ets, stats:generate_stats_ets()).

%% runs F in a fresh process (a crash of the parser must not reach the caller)
isolated(F) ->
  Self = self(),
  {Pid, Ref} = spawn_monitor(fun() -> setup(), Self ! {self(), F(), stats:get_bad_messages(get(source_stats_ets))} end),
  receive
    {Pid, Result, Bad} -> erlang:demonitor(Ref, [flush]), {Result, Bad};
    {'DOWN', Ref, process, Pid, Reason} -> {crashed, Reason}
  end.

bad_csv_test_() ->
  Type = "nerl_source_tests_no_such_type",
  [?_assertEqual({{[], 0}, 1}, isolated(fun() -> sourceStatem:parse_csv_data(s1, 2, "float", <<"1,2\n3,abc\n">>) end)),
   ?_assertEqual({{[], 0}, 1}, isolated(fun() -> sourceStatem:parse_csv_data(s1, 2, "float", <<>>) end)),
   ?_assertEqual({{[], 0}, 1}, isolated(fun() -> sourceStatem:parse_csv_data(s1, 2, Type, <<"1,2\n3,4\n">>) end)),
   ?_assertError(badarg, list_to_existing_atom(Type))].

good_csv_test() ->
  {{Batches, SampleSize}, 0} = isolated(fun() -> sourceStatem:parse_csv_data(s1, 2, "float", <<"1,2\n3,4\n5,6\n7,8\n">>) end),
  ?assertEqual(2, SampleSize),
  ?assertEqual(2, length(Batches)).

%% a stray message in the mailbox of the source while it parses stays there
stray_message_test() ->
  {Result, Bad} = isolated(fun() ->
                               self() ! {'$gen_cast', {statistics}},
                               R = sourceStatem:parse_csv_data(s1, 2, "float", <<"1,2\n3,4\n">>),
                               receive {'$gen_cast', {statistics}} -> R after 0 -> lost_message end
                           end),
  ?assertMatch({[_], 2}, Result),
  ?assertEqual(0, Bad).

no_known_worker_test_() ->
  Ets = fun() -> E = ets:new(t, [set, public]),
                 ets:insert(E, [{batches_skipped, 0}, {batches_sent, 0}, {batches_issue, 0}]), E end,
  [?_assertEqual({0, 0}, isolated(fun() -> E = Ets(), ok = sourceSendingPolicies:send_method_round_robin(E, 2, 0, [], [{<<1>>, float}]),
                                          ets:lookup_element(E, batches_sent, 2) end)),
   ?_assertEqual({0, 0}, isolated(fun() -> E = Ets(), ok = sourceSendingPolicies:send_method_random(E, 2, 0, [], [{<<1>>, float}]),
                                          ets:lookup_element(E, batches_sent, 2) end))].
