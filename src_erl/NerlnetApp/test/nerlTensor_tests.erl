%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlTensor list sums (every element is summed for
%%% any list length - the odd length bug dropped elements).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTensor_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

tensor(I) -> [1.0, 2.0, 1.0, float(I), float(10 * I)].

sum_erl_lengths_test_() ->
  [?_assertEqual([[1.0, 2.0, 1.0, float(lists:sum(lists:seq(1, N))), float(10 * lists:sum(lists:seq(1, N)))]],
                 nerlTensor:sum_nerltensors_lists_erl([tensor(I) || I <- lists:seq(1, N)], erl_float))
   || N <- lists:seq(1, 12)].

pairwise_reduce_test_() ->
  [?_assertEqual(lists:sum(lists:seq(1, N)), nerlTensor:pairwise_reduce(fun(A, B) -> A + B end, lists:seq(1, N)))
   || N <- lists:seq(1, 12)].

empty_test() ->
  ?assertThrow(_, nerlTensor:sum_nerltensors_lists_erl([], erl_float)).
