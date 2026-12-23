%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Tests of the main server /updateCSV parsing (v1 body, v2 query).
%%% bad_v1_header carries the number of header fields that were found.
%%% @end
%%%-------------------------------------------------------------------
-module(initHandler_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(CSV, <<"1,2,3\n4,5,6\n# not a separator of the header\n">>).

v1_body_test() ->
  Body = zlib:compress(<<"1#2#s1#w1,w2#training#10#float#", (?CSV)/binary>>),
  ?assertEqual({ok, {"1", "2", "s1", "w1,w2", "training", "10", "float"}, ?CSV}, initHandler:parse_v1(Body)).

v1_bad_bodies_test() ->
  ?assertMatch({error, {bad_zlib_body, _}}, initHandler:parse_v1(<<"not zlib">>)),
  ?assertEqual({error, {bad_v1_header, 2}}, initHandler:parse_v1(zlib:compress(<<"1#2#s1">>))).

v2_query_test() ->
  Qs = [{<<"v">>, <<"2">>}, {<<"index">>, <<"1">>}, {<<"total">>, <<"2">>}, {<<"source">>, <<"s1">>},
        {<<"workers">>, <<"w1,w2">>}, {<<"phase">>, <<"prediction">>}, {<<"batches">>, <<"5">>}, {<<"type">>, <<"int8">>}],
  ?assertEqual({ok, {"1", "2", "s1", "w1,w2", "prediction", "5", "int8"}}, initHandler:parse_v2(Qs, zlib:compress(?CSV))),
  ?assertEqual({error, {missing_query_fields, [<<"workers">>]}},
               initHandler:parse_v2(lists:keydelete(<<"workers">>, 1, Qs), <<"x">>)),
  ?assertEqual({error, empty_body}, initHandler:parse_v2(Qs, <<>>)).

v2_body_is_forwarded_unchanged_test() ->
  _ = s1, % source names are existing atoms on a deployed main server (jsonParser)
  Qs = [{<<"v">>, <<"2">>}, {<<"index">>, <<"1">>}, {<<"total">>, <<"1">>}, {<<"source">>, <<"s1">>},
        {<<"workers">>, <<"w1">>}, {<<"phase">>, <<"training">>}, {<<"batches">>, <<"3">>}, {<<"type">>, <<"float">>}],
  Body = zlib:compress(?CSV),
  ok = initHandler:dispatch_v2(Qs, Body, [self()]),
  receive {'$gen_cast', Msg} ->
    ?assertEqual({initCSV, "1", "1", "s1", "w1", "training", "3", "float", Body}, Msg)
  after 1000 -> erlang:error(no_cast)
  end.

v1_dispatch_casts_compressed_csv_test() ->
  _ = s1, % source names are existing atoms on a deployed main server (jsonParser)
  Body = zlib:compress(<<"1#1#s1#w1#training#3#float#", (?CSV)/binary>>),
  ok = initHandler:dispatch(updateCSV, Body, [self()]),
  receive {'$gen_cast', {initCSV, "1", "1", "s1", "w1", "training", "3", "float", Compressed}} ->
    ?assertEqual(?CSV, zlib:uncompress(Compressed))
  after 1000 -> erlang:error(no_cast)
  end,
  ?assertMatch({error, _}, initHandler:dispatch(updateCSV, <<"junk">>, [self()])).

%% the v1 body is remote input: its inflated size is bounded (zip bomb), a
%% truncated stream is still rejected
v1_inflate_is_bounded_test() ->
  Header = <<"1#2#s1#w1#training#10#float#">>,
  Bomb = zlib:compress(<<Header/binary, (binary:copy(<<0>>, 8 * 1024 * 1024))/binary>>),
  ?assert(byte_size(Bomb) < 64 * 1024),
  ?assertEqual({error, {inflated_body_too_large, 1024 * 1024}}, initHandler:parse_v1(Bomb, 1024 * 1024)),
  ?assertMatch({ok, {"1", "2", "s1", "w1", "training", "10", "float"}, _}, initHandler:parse_v1(Bomb, 16 * 1024 * 1024)),
  ?assertMatch({error, {bad_zlib_body, _}}, initHandler:parse_v1(binary:part(Bomb, 0, byte_size(Bomb) div 2))),
  ?assertMatch({error, {bad_zlib_body, _}}, initHandler:parse_v1(<<>>)).
