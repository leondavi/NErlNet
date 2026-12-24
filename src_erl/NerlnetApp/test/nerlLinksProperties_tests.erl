%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlLinksProperties (linksProperties in conn_*.json):
%%% defaults, directed/bidirectional links, adjacency and value validation.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLinksProperties_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% Graph like jsonParser builds it: both directions per connectionsMap edge,
%% router <-> apiServer added for the mainServer edge.
graph() ->
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", 8080, d1}) || V <- [mainServer, apiServer, r1, r2, c1, c2, s1]],
  Edges = [{r1, mainServer}, {r1, apiServer}, {r1, c1}, {r1, s1}, {r1, r2}, {r2, c2}],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- Edges],
  G.

conn(Links) -> #{<<"connectionsMap">> => #{}, <<"linksProperties">> => Links}.

with_graph(Fun) ->
  G = graph(),
  try Fun(G) after digraph:delete(G) end.

no_links_properties_test() ->
  with_graph(fun(G) ->
    {ok, Parsed} = nerlLinksProperties:parse(#{<<"connectionsMap">> => #{}}, G),
    ?assertEqual(#{default => nerlLinksProperties:builtin_defaults()}, Parsed),
    ?assertEqual(#{latencyMs => 0, jitterMs => 0, bandwidthKbps => 0, lossPct => 0,
                   queuePkts => 0, lossClasses => [data], outages => []},
                 nerlLinksProperties:lookup(r1, c1, Parsed))
  end).

directed_and_bidirectional_test() ->
  with_graph(fun(G) ->
    Links = #{<<"default">> => #{<<"latencyMs">> => 5, <<"lossClasses">> => [<<"data">>, <<"bulk">>]},
              <<"r1->c1">> => #{<<"latencyMs">> => <<"20">>, <<"jitterMs">> => 2.5},
              <<" r1 <-> r2 ">> => #{<<"bandwidthKbps">> => 1000, <<"lossPct">> => "5"},
              <<"r1->mainServer">> => #{<<"queuePkts">> => 10}},
    {ok, P} = nerlLinksProperties:parse(conn(Links), G),
    Default = maps:get(default, P),
    ?assertEqual(5, maps:get(latencyMs, Default)),
    ?assertEqual([data, bulk], maps:get(lossClasses, Default)),
    R1C1 = nerlLinksProperties:lookup(r1, c1, P),
    ?assertEqual(20, maps:get(latencyMs, R1C1)),
    ?assertEqual(2.5, maps:get(jitterMs, R1C1)),
    ?assertEqual([data, bulk], maps:get(lossClasses, R1C1)), % inherits the default
    %% directed: the reverse direction uses the default
    ?assertEqual(Default, nerlLinksProperties:lookup(c1, r1, P)),
    %% bidirectional: both directions
    ?assertEqual(1000, maps:get(bandwidthKbps, nerlLinksProperties:lookup(r1, r2, P))),
    ?assertEqual(5, maps:get(lossPct, nerlLinksProperties:lookup(r2, r1, P))),
    ?assertEqual(5, maps:get(latencyMs, nerlLinksProperties:lookup(r2, r1, P))),
    ?assertEqual(10, maps:get(queuePkts, nerlLinksProperties:lookup(r1, mainServer, P))),
    ?assertEqual(lists:sort([default, {r1, c1}, {r1, r2}, {r2, r1}, {r1, mainServer}]), lists:sort(maps:keys(P)))
  end).

validation_matrix_test() ->
  with_graph(fun(G) ->
    E = fun(Links) -> nerlLinksProperties:parse(conn(Links), G) end,
    Cases =
      [{{error, {<<"r1->c9">>, {unknown_entity, <<"c9">>}}}, E(#{<<"r1->c9">> => #{}})},
       {{error, {<<"c1->c2">>, {not_adjacent, c1, c2}}}, E(#{<<"c1->c2">> => #{}})},
       {{error, {<<"mainServer<->c1">>, {not_adjacent, mainServer, c1}}}, E(#{<<"mainServer<->c1">> => #{}})},
       {{error, {<<"r1=>c1">>, bad_link_key}}, E(#{<<"r1=>c1">> => #{}})},
       {{error, {<<"->c1">>, bad_link_key}}, E(#{<<"->c1">> => #{}})},
       {{error, {<<"r1->r1">>, self_link}}, E(#{<<"r1->r1">> => #{}})},
       {{error, {<<"r1->c1">>, {latencyMs, {negative, -1}}}}, E(#{<<"r1->c1">> => #{<<"latencyMs">> => -1}})},
       {{error, {<<"r1->c1">>, {lossPct, {above_max, 101, 100}}}}, E(#{<<"r1->c1">> => #{<<"lossPct">> => 101}})},
       {{error, {<<"r1->c1">>, {bandwidthKbps, {not_a_number, <<"fast">>}}}},
        E(#{<<"r1->c1">> => #{<<"bandwidthKbps">> => <<"fast">>}})},
       {{error, {<<"r1->c1">>, {unknown_property, <<"latency">>}}}, E(#{<<"r1->c1">> => #{<<"latency">> => 1}})},
       {{error, {<<"r1->c1">>, {lossClasses, {unknown_class, <<"video">>}}}},
        E(#{<<"r1->c1">> => #{<<"lossClasses">> => [<<"video">>]}})},
       {{error, {<<"r1->c1">>, {lossClasses, {not_a_list, <<"data">>}}}},
        E(#{<<"r1->c1">> => #{<<"lossClasses">> => <<"data">>}})},
       {{error, {<<"default">>, {jitterMs, {negative, <<"-2">>}}}}, E(#{<<"default">> => #{<<"jitterMs">> => <<"-2">>}})},
       {{error, {<<"r1->c1">>, {not_an_object, 5}}}, E(#{<<"r1->c1">> => 5})},
       {{error, {linksProperties, {not_an_object, []}}}, nerlLinksProperties:parse(#{<<"linksProperties">> => []}, G)}],
    lists:foreach(fun({Expected, Actual}) -> ?assertEqual(Expected, Actual) end, Cases),
    %% the same edge defined twice (directed + bidirectional)
    ?assertMatch({error, {_, {duplicate_link, {r1, r2}}}}, E(#{<<"r1->r2">> => #{}, <<"r1<->r2">> => #{}})),
    %% boundaries accepted: zeros, lossPct 100, empty lossClasses, numeric strings
    ?assertMatch({ok, _}, E(#{<<"r1->c1">> => #{<<"lossPct">> => 100, <<"latencyMs">> => 0,
                                                <<"lossClasses">> => [], <<"queuePkts">> => <<"0">>}})),
    ?assertMatch({ok, _}, E(#{<<"r1<->apiServer">> => #{<<"latencyMs">> => <<"1.5">>}}))
  end).

%% JSON arrays where a number or a class name is expected: an {error, _}
%% result (deploy reports invalid_links_properties), never an exception
non_text_lists_test() ->
  with_graph(fun(G) ->
    E = fun(Links) -> nerlLinksProperties:parse(conn(Links), G) end,
    ?assertMatch({error, {<<"r1->c1">>, {latencyMs, {not_a_number, [-1]}}}},
                 E(#{<<"r1->c1">> => #{<<"latencyMs">> => [-1]}})),
    ?assertMatch({error, {<<"r1->c1">>, {lossClasses, {unknown_class, [-1]}}}},
                 E(#{<<"r1->c1">> => #{<<"lossClasses">> => [[-1]]}})),
    ?assertMatch({error, {<<"r1->c1">>, {lossClasses, {unknown_class, [true]}}}},
                 E(#{<<"r1->c1">> => #{<<"lossClasses">> => [[true]]}}))
  end).

%% outages: [[startMs, endMs], ...] windows, sorted, no overlap (touching
%% windows allowed), also in the default
outages_test() ->
  with_graph(fun(G) ->
    E = fun(Links) -> nerlLinksProperties:parse(conn(Links), G) end,
    {ok, P} = E(#{<<"r1->c1">> => #{<<"outages">> => [[<<"60000">>, 61000], [20000, 35000.5], [35000.5, 40000]]},
                  <<"default">> => #{<<"outages">> => [[0, 10]]}}),
    ?assertEqual([{20000, 35000.5}, {35000.5, 40000}, {60000, 61000}], maps:get(outages, nerlLinksProperties:lookup(r1, c1, P))),
    ?assertEqual([{0, 10}], maps:get(outages, nerlLinksProperties:lookup(c1, r1, P))),
    ?assertMatch({ok, _}, E(#{<<"r1->c1">> => #{<<"outages">> => []}})),
    Cases =
      [{{outages, {not_a_list, 5}}, #{<<"outages">> => 5}},
       {{outages, {bad_window, [1]}}, #{<<"outages">> => [[1]]}},
       {{outages, {bad_window, 7}}, #{<<"outages">> => [7]}},
       {{outages, {not_a_number, [<<"a">>, 5]}}, #{<<"outages">> => [[<<"a">>, 5]]}},
       {{outages, {bad_bounds, [5, 5]}}, #{<<"outages">> => [[5, 5]]}},
       {{outages, {bad_bounds, [-1, 5]}}, #{<<"outages">> => [[-1, 5]]}},
       {{outages, {overlap, 150}}, #{<<"outages">> => [[150, 300], [100, 200]]}}],
    [?assertEqual({error, {<<"r1->c1">>, Why}}, E(#{<<"r1->c1">> => Props})) || {Why, Props} <- Cases]
  end).
