%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlnetSettings shuffleEachEpoch: the order in which a
%%% CSV source sends its batches in each training epoch
%%% (sourceSendingPolicies:epoch_order/3) and the setting itself.
%%% @end
%%%-------------------------------------------------------------------
-module(sourceShuffle_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

tx(Config) ->
  Tx = ets:new(tx, [set]),
  Config =/= none andalso ets:insert(Tx, {shuffle_each_epoch, Config}),
  Tx.

order(Config, Epoch) -> sourceSendingPolicies:epoch_order(tx(Config), lists:seq(1, 50), Epoch).

off_keeps_order_test() ->
  ?assertEqual(lists:seq(1, 50), order(none, 0)),
  ?assertEqual(lists:seq(1, 50), order(none, 3)).

permutation_test() ->
  [?assertEqual(lists:seq(1, 50), lists:sort(order({7, source_1}, E))) || E <- lists:seq(0, 4)].

deterministic_test() ->
  ?assertEqual(order({7, source_1}, 2), order({7, source_1}, 2)).

new_order_every_epoch_source_and_seed_test() ->
  Orders = [order({7, source_1}, E) || E <- lists:seq(0, 4)],
  ?assertEqual(5, length(lists:usort(Orders))),
  ?assertNotEqual(lists:seq(1, 50), hd(Orders)),
  ?assertNotEqual(order({7, source_1}, 0), order({7, source_2}, 0)),
  ?assertNotEqual(order({7, source_1}, 0), order({8, source_1}, 0)),
  ?assertNotEqual(order({0, source_1}, 0), order({0, source_1}, 1)). % seed 0 works too

small_lists_test() ->
  ?assertEqual([], sourceSendingPolicies:epoch_order(tx({1, s}), [], 0)),
  ?assertEqual([a], sourceSendingPolicies:epoch_order(tx({1, s}), [a], 0)).

settings_test() ->
  {ok, Default} = nerlSettings:parse(#{<<"batchSize">> => 50, <<"frequency">> => 100}),
  ?assertEqual(#{enabled => false, seed => 0}, maps:get(shuffleEachEpoch, Default)),
  {ok, On} = nerlSettings:parse(#{<<"batchSize">> => 50, <<"frequency">> => 100,
                                  <<"shuffleEachEpoch">> => #{<<"enabled">> => true, <<"seed">> => 42}}),
  ?assertEqual(#{enabled => true, seed => 42}, maps:get(shuffleEachEpoch, On)),
  ?assertMatch({error, _}, nerlSettings:parse(#{<<"batchSize">> => 50, <<"frequency">> => 100,
                                                <<"shuffleEachEpoch">> => #{<<"seed">> => -1}})),
  ?assertMatch({error, _}, nerlSettings:parse(#{<<"batchSize">> => 50, <<"frequency">> => 100,
                                                <<"shuffleEachEpoch">> => #{<<"enabled">> => <<"maybe">>}})).
