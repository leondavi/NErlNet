%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlSettings (defaults, int/string values,
%%% validation errors, ETS backed get/1,2).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlSettings_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(MIN, #{<<"batchSize">> => <<"50">>, <<"frequency">> => <<"60">>}).

defaults_test() ->
  {ok, S} = nerlSettings:parse(?MIN),
  ?assertEqual(50, maps:get(batchSize, S)),
  ?assertEqual(60, maps:get(frequency, S)),
  ?assertEqual(120000, maps:get(workerBatchTimeoutMs, S)),
  ?assertEqual(#{wire => frame, localFastPath => false, maxChunkBytes => 1048576,
                 queueLimits => #{control => 0, fl => 64, data => 256, bulk => 16},
                 pipelining => 2, seed => 0}, maps:get(transport, S)),
  ?assertEqual(#{enabled => false, initialCredits => 8, creditBatch => 4, creditWaitMs => 5000},
               maps:get(flowControl, S)),
  ?assertEqual(#{format => auto, chunkBytes => 4194304, flushIntervalMs => 2000}, maps:get(results, S)),
  %% defaults/0 equals a parse without the required keys
  ?assertEqual(maps:without([batchSize, frequency], S), nerlSettings:defaults()).

int_and_string_values_test() ->
  Input = #{<<"batchSize">> => 10, <<"frequency">> => " 5 ",
            <<"workerBatchTimeoutMs">> => <<"0">>,
            <<"transport">> => #{<<"wire">> => <<"FRAME">>, <<"localFastPath">> => <<"true">>,
                                 <<"maxChunkBytes">> => 2048.0,
                                 <<"queueLimits">> => #{<<"fl">> => <<"8">>, <<"bulk">> => 0}},
            <<"flowControl">> => #{<<"enabled">> => true, <<"creditWaitMs">> => "100"},
            <<"results">> => #{<<"format">> => <<"nres1">>},
            <<"someFutureKey">> => <<"ignored">>},
  {ok, S} = nerlSettings:parse(Input),
  ?assertEqual(10, maps:get(batchSize, S)),
  ?assertEqual(5, maps:get(frequency, S)),
  ?assertEqual(0, maps:get(workerBatchTimeoutMs, S)),
  T = maps:get(transport, S),
  ?assertEqual(frame, maps:get(wire, T)),
  ?assertEqual(true, maps:get(localFastPath, T)),
  ?assertEqual(2048, maps:get(maxChunkBytes, T)),
  ?assertEqual(#{control => 0, fl => 8, data => 256, bulk => 0}, maps:get(queueLimits, T)),
  ?assertEqual(true, maps:get(enabled, maps:get(flowControl, S))),
  ?assertEqual(100, maps:get(creditWaitMs, maps:get(flowControl, S))),
  ?assertEqual(nres1, maps:get(format, maps:get(results, S))),
  ?assertNot(maps:is_key(someFutureKey, S)).

atom_keys_test() ->
  ?assertMatch({ok, #{batchSize := 4, frequency := 2}}, nerlSettings:parse(#{batchSize => 4, frequency => 2})).

errors_test_() ->
  P = fun(Extra) -> nerlSettings:parse(maps:merge(?MIN, Extra)) end,
  [?_assertEqual({error, {batchSize, missing}}, nerlSettings:parse(#{<<"frequency">> => 1})),
   ?_assertEqual({error, {frequency, missing}}, nerlSettings:parse(#{<<"batchSize">> => 1})),
   ?_assertEqual({error, {batchSize, {not_positive, <<"0">>}}}, P(#{<<"batchSize">> => <<"0">>})),
   ?_assertEqual({error, {batchSize, {not_an_integer, <<"5x">>}}}, P(#{<<"batchSize">> => <<"5x">>})),
   ?_assertEqual({error, {batchSize, {not_an_integer, 1.5}}}, P(#{<<"batchSize">> => 1.5})),
   ?_assertEqual({error, {workerBatchTimeoutMs, {negative, -1}}}, P(#{<<"workerBatchTimeoutMs">> => -1})),
   ?_assertEqual({error, {[transport, wire], {not_one_of, [legacy, frame], <<"udp">>}}},
                 P(#{<<"transport">> => #{<<"wire">> => <<"udp">>}})),
   ?_assertEqual({error, {[transport, queueLimits, fl], {negative, <<"-3">>}}},
                 P(#{<<"transport">> => #{<<"queueLimits">> => #{<<"fl">> => <<"-3">>}}})),
   ?_assertEqual({error, {transport, {not_an_object, <<"frame">>}}}, P(#{<<"transport">> => <<"frame">>})),
   ?_assertEqual({error, {[flowControl, enabled], {not_a_boolean, <<"yes">>}}},
                 P(#{<<"flowControl">> => #{<<"enabled">> => <<"yes">>}})),
   ?_assertEqual({error, {nerlnetSettings, {not_an_object, []}}}, nerlSettings:parse([]))].

get_without_table_test() ->
  %% nerlnet_data does not exist in this test process
  ?assertEqual(undefined, ets:whereis(nerlnet_data)),
  ?assertEqual(120000, nerlSettings:get(workerBatchTimeoutMs)),
  ?assertEqual(frame, nerlSettings:get([transport, wire])), % frame is the default wire since 1.7.2
  ?assertEqual(my_default, nerlSettings:get(workerBatchTimeoutMs, my_default)),
  ?assertError({unknown_setting, batchSize}, nerlSettings:get(batchSize)).

get_from_ets_test() ->
  nerlnet_data = ets:new(nerlnet_data, [named_table, set]),
  try
    {ok, S} = nerlSettings:parse(maps:merge(?MIN, #{<<"transport">> => #{<<"wire">> => <<"legacy">>}})),
    true = nerlSettings:store(S),
    ?assertEqual(50, nerlSettings:get(batchSize)),
    ?assertEqual(legacy, nerlSettings:get([transport, wire])),
    ?assertEqual(64, nerlSettings:get([transport, queueLimits, fl])),
    ?assertEqual(legacy, nerlSettings:get([transport, wire], frame)),
    ?assertEqual(none, nerlSettings:get(noSuchKey, none)),
    ?assertError({unknown_setting, noSuchKey}, nerlSettings:get(noSuchKey))
  after
    ets:delete(nerlnet_data)
  end.

%% nerlnetSettings.routing (router policies): ttl 2..255 (initial TTL of the
%% frames), routeStats, failover parameters
routing_test_() ->
  P = fun(Routing) -> nerlSettings:parse(maps:merge(?MIN, #{<<"routing">> => Routing})) end,
  {ok, D} = nerlSettings:parse(?MIN),
  [?_assertEqual(#{ttl => 16, routeStats => false,
                   failover => #{failThreshold => 3, holdDownMs => 5000, revert => never, revertQuietMs => 1000}},
                 maps:get(routing, D)),
   ?_assertMatch({ok, #{routing := #{ttl := 32, routeStats := true,
                                     failover := #{failThreshold := 2, revert := auto, holdDownMs := 0}}}},
                 P(#{<<"ttl">> => <<" 32 ">>, <<"routeStats">> => <<"TRUE">>,
                     <<"failover">> => #{<<"failThreshold">> => 2.0, <<"revert">> => <<"Auto">>,
                                         <<"holdDownMs">> => "0"}})),
   ?_assertMatch({ok, #{routing := #{ttl := 2}}}, P(#{<<"ttl">> => 2})),
   ?_assertMatch({ok, #{routing := #{ttl := 255}}}, P(#{<<"ttl">> => 255})),
   ?_assertEqual({error, {[routing, ttl], {out_of_range, 1, 2, 255}}}, P(#{<<"ttl">> => 1})),
   ?_assertEqual({error, {[routing, ttl], {out_of_range, <<"256">>, 2, 255}}}, P(#{<<"ttl">> => <<"256">>})),
   ?_assertEqual({error, {[routing, ttl], {not_an_integer, <<"x">>}}}, P(#{<<"ttl">> => <<"x">>})),
   ?_assertEqual({error, {[routing, failover, revert], {not_one_of, [never, auto], <<"sometimes">>}}},
                 P(#{<<"failover">> => #{<<"revert">> => <<"sometimes">>}})),
   ?_assertEqual({error, {[routing, failover, failThreshold], {not_positive, 0}}},
                 P(#{<<"failover">> => #{<<"failThreshold">> => 0}})),
   ?_assertEqual({error, {routing, {not_an_object, 5}}}, P(5))].
