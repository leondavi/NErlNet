%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlRouting (router policies routing engine):
%%%   - policy 0 gives the next hop of digraph:get_short_path/3 for every pair
%%%     of every connection map of the repository (graph built like jsonParser);
%%%   - golden vectors of test/data/routing/*.json (shared with the Python and
%%%     Rust implementations, format in test/data/routing/README.md);
%%%   - properties of policy 1 (ECMP) on random strongly connected graphs.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlRouting_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([golden_expected/1, golden_input/1, repo_root/0]).

-define(GOLDEN_DIR, "src_erl/NerlnetApp/test/data/routing").
-define(CONN_GLOBS, ["inputJsonsFiles/ConnectionMap/*.json", "tests/inputJsonsFiles/conn_*.json"]).
%% connection maps jsonParser rejects ("not all entities connected"): none
-define(EXPECTED_SKIPPED, []).

%%% ==================================================================
%%% Policy 0 regression: every connection map of the repository
%%% ==================================================================

policy0_matches_get_short_path_test_() ->
  {timeout, 120,
   fun() ->
       {Checked, Skipped} = lists:foldl(fun check_conn_file/2, {0, []}, conn_files()),
       ?debugFmt("policy 0 checked on ~b connection maps, skipped: ~p", [Checked, Skipped]),
       ?assertEqual(lists:sort(?EXPECTED_SKIPPED), lists:sort(Skipped)),
       ?assert(Checked >= 40)
   end}.

check_conn_file(File, {Checked, Skipped}) ->
  {ok, Bin} = file:read_file(File),
  Conn = jsx:decode(Bin, []),
  {G, Routers} = jsonparser_graph(Conn),
  try
    case length(digraph_utils:strong_components(G)) of
      1 ->
        %% the conn_edges/1 order is the order jsonParser inserts the edges
        ?assertEqual(nerlRouting:graph(G), nerlRouting:graph(nerlRouting:conn_edges(Conn))),
        DC = dc_routers(Routers, <<"0">>),
        {ok, T, _W, _I} = nerlRouting:compute(#{graph => G, dc => DC, conn => #{}}),
        Vs = digraph:vertices(G),
        [?assertEqual({File, From, Dest, short_path_next_hop(G, From, Dest)},
                      {File, From, Dest, nerlRouting:next_hop(T, From, Dest)})
         || From <- Vs, Dest <- Vs],
        %% policy 1 on every router: loop free and router-only when possible
        {ok, T1, _, _} = nerlRouting:compute(#{graph => G, dc => dc_routers(Routers, <<"1">>), conn => #{}}),
        check_ecmp_paths(G, Routers, T1),
        {Checked + 1, Skipped};
      _ -> {Checked, [filename:basename(File) | Skipped]}
    end
  after digraph:delete(G)
  end.

short_path_next_hop(_G, Same, Same) -> no_route;
short_path_next_hop(G, From, Dest) ->
  case digraph:get_short_path(G, From, Dest) of
    [_, Next | _] -> Next;
    false -> no_route
  end.

%% The communication graph exactly as jsonParser:connectRouters/3 builds it
%% (vertices: every name of the map, plus apiServer when mainServer appears).
jsonparser_graph(Conn) ->
  ConnMap = maps:get(<<"connectionsMap">>, Conn),
  Pairs = lists:flatten([[{binary_to_atom(K), binary_to_atom(E)} || E <- Es]
                         || {K, Es} <- maps:to_list(ConnMap)]),
  Names = lists:usort(lists:append([[A, B] || {A, B} <- Pairs])),
  Extra = case lists:member(mainServer, Names) of
            true -> [apiServer];
            false -> []
          end,
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", 8080, d1}) || V <- lists:usort(Names ++ Extra)],
  lists:foreach(fun({R, E}) ->
                    case E of
                      mainServer -> add_edges(G, R, apiServer);
                      _ -> skip
                    end,
                    add_edges(G, R, E)
                end, Pairs),
  {G, lists:usort([binary_to_atom(K) || K <- maps:keys(ConnMap)])}.

add_edges(G, A, B) ->
  Edge = fun(X, Y) -> lists:member(Y, digraph:out_neighbours(G, X)) end,
  Edge(A, B) orelse digraph:add_edge(G, A, B),
  Edge(B, A) orelse digraph:add_edge(G, B, A).

dc_routers(Routers, Policy) ->
  #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => Policy} || R <- Routers]}.

conn_files() ->
  Root = repo_root(),
  lists:usort(lists:append([filelib:wildcard(filename:join(Root, Glob)) || Glob <- ?CONN_GLOBS])).

%%% ==================================================================
%%% Golden vectors
%%% ==================================================================

golden_vectors_test_() ->
  Files = filelib:wildcard(filename:join([repo_root(), ?GOLDEN_DIR, "*.json"])),
  [?_assert(length(Files) >= 15) |
   [{filename:basename(F), fun() -> check_golden(F) end} || F <- Files]].

check_golden(File) ->
  {ok, Bin} = file:read_file(File),
  Case = json:decode(Bin),
  #{<<"input">> := In, <<"expected">> := Expected} = Case,
  case In of
    #{<<"conn">> := #{<<"connectionsMap">> := _} = Conn, <<"edges">> := Edges} ->
      ?assertEqual(Edges, [[atom_to_binary(A), atom_to_binary(B)] || {A, B} <- nerlRouting:conn_edges(Conn)]);
    _ -> ok
  end,
  Actual = golden_expected(nerlRouting:compute(golden_input(In))),
  [?assertEqual({K, maps:get(K, Expected, missing)}, {K, maps:get(K, Actual, missing)})
   || K <- lists:usort(maps:keys(Expected) ++ maps:keys(Actual))].

%% @doc compute/1 input of a golden vector "input" object.
golden_input(In) ->
  Edges = [{binary_to_atom(A), binary_to_atom(B)} || [A, B] <- maps:get(<<"edges">>, In)],
  maps:merge(#{graph => Edges, dc => maps:get(<<"dc">>, In, #{}), conn => maps:get(<<"conn">>, In, #{})},
             case maps:find(<<"routers">>, In) of
               {ok, Rs} -> #{routers => [binary_to_atom(R) || R <- Rs]};
               error -> #{}
             end).

%% @doc "expected" object (as json:decode/1 returns it) of a compute/1 result.
golden_expected({error, Errors}) ->
  #{<<"result">> => <<"error">>, <<"errors">> => Errors};
golden_expected({ok, T, Warnings, Infos}) ->
  #{routers := Routers, settings := S, router_options := Opts, link_costs := Costs} = T,
  B = fun atom_to_binary/1,
  Nested = fun(M, Fun) -> #{B(K) => #{B(D) => Fun(V) || D := V <- Inner} || K := Inner <- M} end,
  #{failover := FO} = S,
  #{<<"result">> => <<"ok">>,
    <<"warnings">> => Warnings,
    <<"infos">> => Infos,
    <<"policies">> => #{B(R) => nerlRouting:policy(T, R) || R <- Routers},
    <<"settings">> => #{<<"ttl">> => maps:get(ttl, S), <<"routeStats">> => maps:get(route_stats, S),
                        <<"wire">> => B(maps:get(wire, S)),
                        <<"failover">> => #{<<"failThreshold">> => maps:get(fail_threshold, FO),
                                            <<"holdDownMs">> => maps:get(hold_down_ms, FO),
                                            <<"revert">> => B(maps:get(revert, FO)),
                                            <<"revertQuietMs">> => maps:get(revert_quiet_ms, FO)}},
    <<"routerOptions">> =>
      #{B(R) => #{<<"failover">> => F,
                  <<"qos">> => #{<<"classWeights">> => #{B(C) => W || C := W <- CW},
                                 <<"dropPolicy">> => #{B(C) => B(P) || C := P <- DP},
                                 <<"maxQueueDelayMs">> => #{B(C) => Ms || C := Ms <- MD}}}
        || R := #{failover := F, qos := #{class_weights := CW, drop_policy := DP,
                                          max_queue_delay_ms := MD}} <- Opts},
    <<"linkCosts">> => maps:from_list([{case K of
                                          default -> <<"default">>;
                                          {X, Y} -> <<(B(X))/binary, "->", (B(Y))/binary>>
                                        end, V} || K := V <- Costs]),
    <<"costsPresent">> => maps:get(costs_present, T),
    <<"nextHops">> => Nested(maps:get(next_hops, T), B),
    <<"candidates">> => Nested(maps:with(Routers, maps:get(candidates, T)), fun(L) -> [B(X) || X <- L] end),
    <<"static">> => Nested(maps:get(static, T), B),
    <<"nextHopWeights">> => Nested(maps:get(next_hop_weights, T), fun(W) -> W end),
    <<"alternates">> => Nested(maps:get(alternates, T),
                               fun({N, P}) -> #{<<"via">> => B(N), <<"protection">> => B(P)} end),
    <<"coverage">> => #{B(R) => #{atom_to_binary(K) => V || K := V <- C} || R := C <- maps:get(coverage, T)},
    <<"longestPath">> => begin
                           {Hops, Path} = maps:get(longest_path, T),
                           #{<<"hops">> => Hops, <<"path">> => [B(X) || X <- Path]}
                         end,
    <<"longestDetour">> => case maps:get(longest_detour, T) of
                             none -> null;
                             {DHops, DPath, At, Via} ->
                               #{<<"hops">> => DHops, <<"path">> => [B(X) || X <- DPath],
                                 <<"at">> => B(At), <<"via">> => B(Via)}
                           end}.

%% @doc Repository root (test/ -> NerlnetApp -> src_erl -> repository).
repo_root() ->
  filename:dirname(filename:dirname(filename:dirname(filename:dirname(filename:absname(?FILE))))).

%%% ==================================================================
%%% Ring4 test topology: ECMP tables of the plan
%%% ==================================================================

ring4_conn() ->
  #{<<"connectionsMap">> => #{<<"r1">> => [<<"mainServer">>, <<"r2">>], <<"r2">> => [<<"r3">>, <<"s1">>],
                              <<"r3">> => [<<"r4">>, <<"c1">>], <<"r4">> => [<<"r1">>, <<"c2">>]}}.

ring4(Policy) ->
  Conn = ring4_conn(),
  {ok, T, W, I} = nerlRouting:compute(#{graph => nerlRouting:conn_edges(Conn),
                                        dc => dc_routers([r1, r2, r3, r4], Policy), conn => Conn}),
  {T, W, I}.

ring4_ecmp_plan_values_test() ->
  {T, [], []} = ring4(<<"1">>),
  Expected = [{r2, c2, r1}, {r2, r4, r3}, {r3, apiServer, r2}, {r3, mainServer, r4}, {r3, r1, r2},
              {r1, c1, r2}, {r1, r3, r4}],
  [?assertEqual({R, D, NH}, {R, D, nerlRouting:next_hop(T, R, D)}) || {R, D, NH} <- Expected],
  ?assertEqual([r1, r3], nerlRouting:candidates(T, r2, c2)),
  ?assertEqual([s1, r2, r1, r4, c2], nerlRouting:path(T, s1, c2)).

ring4_policy0_bfs_test() ->
  {T, [], []} = ring4(<<"0">>),
  ?assertEqual(r2, nerlRouting:next_hop(T, r1, r3)),       % first out-edge of r1 explored first
  ?assertEqual([r2, r1, r4, c2], nerlRouting:path(T, r2, c2)),
  ?assertEqual(no_route, nerlRouting:next_hop(T, r1, r1)),
  ?assertEqual(no_route, nerlRouting:path(T, r1, r1)),
  ?assertEqual(no_route, nerlRouting:next_hop(T, r1, unknown)),
  ?assertEqual(#{}, nerlRouting:table(T, unknown)),
  ?assertEqual(0, nerlRouting:policy(T, c1)),
  ?assertNot(nerlRouting:route_stats_enabled(T, r1)).

describe_test() ->
  {T, _, _} = ring4(<<"1">>),
  Text = nerlRouting:describe(T),
  ?assert(is_binary(Text)),
  ?assertMatch({_, _}, binary:match(Text, <<"router r2: policy 1 (ECMP)">>)),
  ?assertMatch({_, _}, binary:match(Text, <<"apiServer → r1 → r2 → r3 → c1"/utf8>>)),
  One = nerlRouting:describe(T, r3),
  ?assertMatch({_, _}, binary:match(One, <<"mainServer">>)),
  ?assertMatch({_, _}, binary:match(nerlRouting:describe(T, c1), <<"c1: policy 0 (shortest path)">>)),
  ?assert(nerlRouting:route_stats_enabled(T, r2)).

%%% ==================================================================
%%% TTL and failover detours
%%% ==================================================================

dc_failover(Routers, Ttl, Wire) ->
  Routing = case Ttl of
              default -> #{};
              _ -> #{<<"routing">> => #{<<"ttl">> => Ttl}}
            end,
  Transport = case Wire of
                frame -> #{};
                legacy -> #{<<"transport">> => #{<<"wire">> => <<"legacy">>}}
              end,
  #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"failover">> => <<"true">>} || R <- Routers],
    <<"nerlnetSettings">> => maps:merge(Routing, Transport)}.

detour_warnings(W) -> [M || M <- W, binary:match(M, <<"failover detour">>) =/= nomatch].

%% ring of four routers with one leaf each: the longest forwarding path has 4
%% hops, the longest detour 5 (r1 loses r2 and hands s1 to r4, whose path
%% avoids r1: apiServer → r1 → r4 → r3 → r2 → s1)
ring_failover_detour_test() ->
  Conn = ring4_conn(),
  Edges = nerlRouting:conn_edges(Conn),
  Compute = fun(Ttl, Wire) -> nerlRouting:compute(#{graph => Edges, conn => Conn,
                                                    dc => dc_failover([r1, r2, r3, r4], Ttl, Wire)}) end,
  {ok, T, W16, _} = Compute(default, frame),
  ?assertEqual({4, [apiServer, r1, r2, r3, c1]}, maps:get(longest_path, T)),
  ?assertEqual({5, [apiServer, r1, r4, r3, r2, s1], r1, r4}, maps:get(longest_detour, T)),
  ?assertEqual([], detour_warnings(W16)),
  {ok, _, W5, _} = Compute(5, frame),
  ?assertEqual([], detour_warnings(W5)),
  {ok, T4, W4, _} = Compute(4, frame),
  ?assertEqual(maps:get(longest_detour, T), maps:get(longest_detour, T4)),
  ?assertEqual([<<"nerlnetSettings.routing.ttl 4 should be at least 5, the longest path with one failover "
                  "detour (apiServer → r1 → r4 → r3 → r2 → s1, detour at r1 via r4); frames on that "
                  "detour would expire"/utf8>>], detour_warnings(W4)),
  %% below the primary paths it is still an error
  ?assertMatch({error, [<<"nerlnetSettings.routing.ttl 3 must be at least the longest forwarding path", _/binary>>]},
               Compute(3, frame)),
  %% legacy wire: no detours (failover has no effect)
  {ok, TL, WL, _} = Compute(4, legacy),
  ?assertEqual(none, maps:get(longest_detour, TL)),
  ?assertEqual([], detour_warnings(WL)).

failover_off_keeps_the_primary_check_test() ->
  Conn = ring4_conn(),
  DC = (dc_routers([r1, r2, r3, r4], <<"0">>))#{<<"nerlnetSettings">> => #{<<"routing">> => #{<<"ttl">> => 4}}},
  {ok, T, [], []} = nerlRouting:compute(#{graph => nerlRouting:conn_edges(Conn), conn => Conn, dc => DC}),
  ?assertEqual(none, maps:get(longest_detour, T)).

%% a line has no loop-free alternate: nothing to detour
line_without_alternate_test() ->
  Edges = lists:append([[{A, B}, {B, A}] || {A, B} <- [{c1, r1}, {r1, r2}, {r2, r3}, {r3, c2}]]),
  {ok, T, W, _} = nerlRouting:compute(#{graph => Edges, dc => dc_failover([r1, r2, r3], 4, frame)}),
  ?assertEqual({4, [c1, r1, r2, r3, c2]}, maps:get(longest_path, T)),
  ?assertEqual(none, maps:get(longest_detour, T)),
  ?assertEqual([], detour_warnings(W)).

%% the alternate path is much longer than the primary: r1 - r2 direct, the
%% loop-free alternate of r1 goes around r3 r4 r5 (r3 - r1 costs 10, so r3
%% never routes back through r1); only r1 has failover
long_alternate_graph() ->
  Und = [{c1, r1}, {r1, r2}, {r2, c2}, {r1, r3}, {r3, r4}, {r4, r5}, {r5, r2}],
  lists:append([[{A, B}, {B, A}] || {A, B} <- Und]).

long_alternate_dc() ->
  #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"failover">> => atom_to_binary(R =:= r1)}
                      || R <- [r1, r2, r3, r4, r5]],
    <<"nerlnetSettings">> => #{<<"routing">> => #{<<"ttl">> => 5}}}.

long_alternate_routing(Static) ->
  #{<<"routing">> => maps:merge(#{<<"linkCosts">> => #{<<"r1<->r3">> => 10}}, Static)}.

long_alternate_test() ->
  {ok, T, W, _} = nerlRouting:compute(#{graph => long_alternate_graph(), dc => long_alternate_dc(),
                                        conn => long_alternate_routing(#{})}),
  ?assertEqual({r3, link}, nerlRouting:alternate(T, r1, r2)),
  ?assertEqual({r3, link}, nerlRouting:alternate(T, r1, c2)), % r3 reaches c2 through r2
  ?assertEqual({5, [c1, r1, r2, r5, r4, r3]}, maps:get(longest_path, T)),
  ?assertEqual({6, [c1, r1, r3, r4, r5, r2, c2], r1, r3}, maps:get(longest_detour, T)),
  ?assertEqual([<<"nerlnetSettings.routing.ttl 5 should be at least 6, the longest path with one failover "
                  "detour (c1 → r1 → r3 → r4 → r5 → r2 → c2, detour at r1 via r3); frames on that "
                  "detour would expire"/utf8>>], detour_warnings(W)).

%% a static route at the failover router is never detoured: with r1's routes
%% to r2 and c2 pinned the long detours of long_alternate_test disappear
static_routes_are_not_detoured_test() ->
  Static = #{<<"staticRoutes">> => #{<<"r1">> => #{<<"c2">> => <<"r2">>, <<"r2">> => <<"r2">>}}},
  {ok, T, W, _} = nerlRouting:compute(#{graph => long_alternate_graph(), dc => long_alternate_dc(),
                                        conn => long_alternate_routing(Static)}),
  ?assertEqual(none, nerlRouting:alternate(T, r1, c2)),
  ?assertEqual(none, nerlRouting:alternate(T, r1, r2)),
  ?assertMatch({H, _, r1, r3} when H < 6, maps:get(longest_detour, T)),
  ?assertEqual([], detour_warnings(W)).

%% every detour path is a real walk: a forwarding path to the router, one
%% hop to its alternate, a forwarding path to the destination, never back
%% through the router after the detour
random_detour_paths_test_() ->
  {timeout, 120,
   fun() ->
       rand:seed(exsss, {2026, 12, 24}),
       [random_detour_case() || _ <- lists:seq(1, 100)]
   end}.

random_detour_case() ->
  NR = 3 + rand:uniform(6),
  Routers = [list_to_atom("r" ++ integer_to_list(N)) || N <- lists:seq(1, NR)],
  Und = tree(Routers) ++ extra(Routers) ++
        [{list_to_atom("e" ++ integer_to_list(N)), lists:nth(rand:uniform(NR), Routers)}
         || N <- lists:seq(1, 1 + rand:uniform(4))],
  Edges = lists:append([[{X, Y}, {Y, X}] || {X, Y} <- shuffle(Und)]),
  Policy = lists:nth(rand:uniform(2), [<<"0">>, <<"1">>]),
  Failover = [R || R <- Routers, rand:uniform(2) =:= 1],
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => Policy,
                             <<"failover">> => atom_to_binary(lists:member(R, Failover))} || R <- Routers]},
  {ok, T, _, _} = nerlRouting:compute(#{graph => Edges, dc => DC}),
  Br = fun(X, D) ->
           case lists:member(X, Routers) andalso Policy =:= <<"1">> of
             true -> nerlRouting:candidates(T, X, D);
             false -> [nerlRouting:next_hop(T, X, D)]
           end
       end,
  Expected = brute_force_detour(T, Br, Failover),
  case maps:get(longest_detour, T) of
    none -> ?assertEqual(0, Expected);
    {H, Path, At, Via} ->
      ?assertEqual(Expected, H),
      ?assertEqual(H, length(Path) - 1),
      D = lists:last(Path),
      {Before, [At, Via | After]} = lists:splitwith(fun(X) -> X =/= At end, Path),
      ?assert(lists:member(At, Failover)),
      ?assertMatch({Via, _}, nerlRouting:alternate(T, At, D)),
      Walk = fun(W) -> lists:all(fun({X, Y}) -> lists:member(Y, Br(X, D)) end,
                                 lists:zip(lists:droplast(W), tl(W))) end,
      ?assert(Walk(Before ++ [At])),
      ?assert(Walk([Via | After])),
      ?assertNot(lists:member(At, After))
  end.

%% longest detour by enumerating every forwarding walk of every origin
brute_force_detour(T, Br, Failover) ->
  Vs = maps:get(vertices, maps:get(graph, T)),
  Post = fun Post(X, D) when X =:= D -> 0;
             Post(X, D) -> 1 + lists:max([Post(Y, D) || Y <- Br(X, D)])
         end,
  Walks = fun Walks(X, D, K) when X =:= D -> [{D, K}];
              Walks(X, D, K) -> [{X, K} | lists:append([Walks(Y, D, K + 1) || Y <- Br(X, D)])]
          end,
  lists:max([0 | [K + 1 + Post(N, D)
                  || D <- Vs, O <- Vs, O =/= D, {R, K} <- Walks(O, D, 0), lists:member(R, Failover),
                     {N, _} <- [nerlRouting:alternate(T, R, D)]]]).

%%% ==================================================================
%%% Graph forms and defaults
%%% ==================================================================

graph_forms_test() ->
  Edges = [{a, b}, {b, a}, {a, c}, {c, a}, {a, b}, {a, a}],
  G = nerlRouting:graph(Edges),
  ?assertEqual([a, b, c], maps:get(vertices, G)),
  ?assertEqual([b, c, a], maps:get(a, maps:get(out, G))),
  D = digraph:new(),
  try
    [digraph:add_vertex(D, V) || V <- [a, b, c, lonely]],
    [digraph:add_edge(D, X, Y) || {X, Y} <- lists:usort(Edges) -- [{a, a}]],
    GD = nerlRouting:graph(D),
    ?assertEqual([a, b, c, lonely], maps:get(vertices, GD)),
    ?assertEqual([], maps:get(lonely, maps:get(out, GD)))
  after digraph:delete(D)
  end,
  ?assertEqual(G, nerlRouting:graph(G)).

self_loop_is_ignored_test() ->
  %% a router listing itself as a neighbour (conn_2R4C1S_health_david.json before 1.7.2)
  Edges = [{r1, r1}, {r1, c1}, {c1, r1}, {r1, r2}, {r2, r1}, {r2, c2}, {c2, r2}],
  {ok, T, [], []} = nerlRouting:compute(#{graph => Edges, routers => [r1, r2]}),
  ?assertEqual(r2, nerlRouting:next_hop(T, r1, c2)),
  ?assertEqual([c1, r1, r2, c2], nerlRouting:path(T, c1, c2)).

defaults_without_config_test() ->
  {ok, T, [], []} = nerlRouting:compute(#{graph => [{r1, c1}, {c1, r1}]}),
  ?assertEqual([], maps:get(routers, T)),
  ?assertEqual(#{ttl => 16, route_stats => false, wire => frame,
                 failover => #{fail_threshold => 3, hold_down_ms => 5000, revert => never,
                               revert_quiet_ms => 1000}}, maps:get(settings, T)),
  ?assertEqual(c1, nerlRouting:next_hop(T, r1, c1)).

atom_keys_and_non_object_sections_test() ->
  Conn = ring4_conn(),
  {ok, T, _, _} = nerlRouting:compute(#{graph => nerlRouting:conn_edges(Conn),
                                        dc => #{routers => [#{name => <<"r1">>, policy => 1}]},
                                        conn => Conn#{<<"routing">> => #{}}}),
  ?assertEqual(1, nerlRouting:policy(T, r1)),
  ?assertEqual({error, [<<"routing must be an object">>]},
               nerlRouting:compute(#{graph => nerlRouting:conn_edges(Conn), routers => [r1],
                                     conn => Conn#{<<"routing">> => 5}})),
  ?assertEqual({error, [<<"nerlnetSettings.routing must be an object">>]},
               nerlRouting:compute(#{graph => nerlRouting:conn_edges(Conn), routers => [r1],
                                     dc => #{<<"nerlnetSettings">> => #{<<"routing">> => <<"x">>}}})).

%%% ==================================================================
%%% Policy 1 properties on random strongly connected graphs
%%% ==================================================================

ecmp_random_graphs_test_() ->
  {timeout, 120,
   fun() ->
       rand:seed(exsss, {2026, 12, 23}),
       [random_case(I) || I <- lists:seq(1, 150)]
   end}.

random_case(I) ->
  NR = 2 + rand:uniform(7),
  Routers = [list_to_atom("r" ++ integer_to_list(N)) || N <- lists:seq(1, NR)],
  %% random spanning tree + extra router links; ~1/4 of the cases split the
  %% routers in two halves joined only through a non-router (fallback)
  Split = I rem 4 =:= 0 andalso NR >= 4,
  Halves = case Split of
             true -> lists:split(NR div 2, Routers);
             false -> {Routers, []}
           end,
  Core = lists:append([tree(H) ++ extra(H) || H <- tuple_to_list(Halves), H =/= []]),
  Leaves = [{list_to_atom("e" ++ integer_to_list(N)), pick_some(Routers, 1 + rand:uniform(2))}
            || N <- lists:seq(1, 1 + rand:uniform(5))],
  Bridge = case Halves of
             {A, B} when B =/= [] -> [{hub, [hd(A), hd(B)]}];
             _ -> []
           end,
  Undirected = shuffle(Core ++ [{L, R} || {L, Rs} <- Leaves ++ Bridge, R <- Rs]),
  Edges = lists:append([[{X, Y}, {Y, X}] || {X, Y} <- Undirected]),
  DC = dc_routers(Routers, <<"1">>),
  {ok, T, _W, _I} = nerlRouting:compute(#{graph => Edges, dc => DC}),
  G = graph_digraph(Edges),
  try
    check_ecmp_paths(G, Routers, T),
    %% independent of the edge, router and entry order
    {ok, T2, _, _} = nerlRouting:compute(#{graph => shuffle(Edges), routers => shuffle(Routers),
                                           dc => #{<<"routers">> => shuffle(maps:get(<<"routers">>, DC))}}),
    [?assertEqual(nerlRouting:table(T, R), nerlRouting:table(T2, R)) || R <- Routers]
  after digraph:delete(G)
  end.

%% Every router reaches every destination without revisiting a vertex, in
%% the router-only distance and through routers only whenever possible.
check_ecmp_paths(G, Routers, T) ->
  Vs = digraph:vertices(G),
  [begin
     Path = nerlRouting:path(T, R, D),
     ?assertMatch([R | _], Path),
     ?assertEqual(D, lists:last(Path)),
     ?assertEqual(length(Path), length(lists:usort(Path))),
     case router_only_hops(G, Routers, R, D) of
       infinity -> ok;
       Hops ->
         ?assertEqual({R, D, Hops}, {R, D, length(Path) - 1}),
         ?assertEqual([], [V || V <- lists:droplast(tl(Path)), not lists:member(V, Routers)])
     end
   end || R <- Routers, D <- Vs, D =/= R].

%% hops from S to D transiting routers only (independent breadth first search)
router_only_hops(G, Routers, S, D) -> bfs_hops(G, Routers, D, [S], #{S => 0}).

bfs_hops(_G, _Routers, _D, [], _Seen) -> infinity;
bfs_hops(G, Routers, D, Frontier, Seen) ->
  case maps:find(D, Seen) of
    {ok, H} -> H;
    error ->
      {Next, Seen1} =
        lists:foldl(fun(V, {Acc, S}) ->
                        case maps:get(V, S) =:= 0 orelse lists:member(V, Routers) of
                          false -> {Acc, S};
                          true ->
                            lists:foldl(fun(N, {A, S2}) ->
                                            case maps:is_key(N, S2) of
                                              true -> {A, S2};
                                              false -> {[N | A], S2#{N => maps:get(V, S2) + 1}}
                                            end
                                        end, {Acc, S}, digraph:out_neighbours(G, V))
                        end
                    end, {[], Seen}, Frontier),
      bfs_hops(G, Routers, D, Next, Seen1)
  end.

graph_digraph(Edges) ->
  G = digraph:new(),
  [digraph:add_vertex(G, V) || V <- lists:usort(lists:append([[A, B] || {A, B} <- Edges]))],
  [digraph:add_edge(G, A, B) || {A, B} <- lists:usort(Edges)],
  G.

tree([_]) -> [];
tree([First | Rest]) ->
  {Pairs, _} = lists:mapfoldl(fun(V, Placed) ->
                                  {{lists:nth(rand:uniform(length(Placed)), Placed), V}, [V | Placed]}
                              end, [First], Rest),
  Pairs.

extra(Vs) when length(Vs) < 3 -> [];
extra(Vs) ->
  lists:usort([{A, B} || _ <- lists:seq(1, rand:uniform(length(Vs))),
                         A <- [lists:nth(rand:uniform(length(Vs)), Vs)],
                         B <- [lists:nth(rand:uniform(length(Vs)), Vs)], A < B]).

pick_some(List, N) -> lists:sublist(shuffle(List), min(N, length(List))).

shuffle(L) -> [X || {_, X} <- lists:sort([{rand:uniform(), X} || X <- L])].
