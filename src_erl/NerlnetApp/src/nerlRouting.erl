%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Router policies: pure routing engine (no processes, no ETS).
%%%
%%% compute/1 parses and validates the routing configuration and computes the
%%% next-hop table of every entity of the communication graph:
%%%   DC "routers" entries     {"name", "policy", "failover", "qos"}
%%%   conn "routing" section   {"linkCosts", "staticRoutes", "nextHopWeights"}
%%%   nerlnetSettings.routing  {"ttl", "routeStats", "failover": {...}}
%%%
%%% Policies (DC router "policy"): 0 = shortest path (routing table), 1 = ECMP.
%%% An unknown code is a warning and runs as 0; entities that are not routers
%%% always use 0.
%%%
%%% Policy 0 without link costs is exactly the next hop of
%%% digraph:get_short_path/3 (breadth first search over the out-neighbours in
%%% edge insertion order) - the behaviour of every release before router
%%% policies. With link costs (conn routing.linkCosts) policy 0 and policy 1
%%% use Dijkstra with transit limited to routers; policy 0 then picks the
%%% smallest neighbour name among the equal-cost next hops.
%%%
%%% Policy 1 (ECMP): candidates C(S,D) = sorted {N in out(S) : N == D or N is a
%%% router, cost(S,N) + dist(N,D) == dist(S,D)} where dist only transits
%%% routers (unrestricted distances, with a transit warning, when D cannot be
%%% reached through routers only). Destinations are assigned in byte order of
%%% their names: one candidate -> it; otherwise smooth weighted round robin
%%% over the sorted candidate set (one state per distinct set, weights 1, ties
%%% to the smallest name). Static routes (conn routing.staticRoutes) are
%%% applied first and take no part in the round robin. Every origin ->
%%% destination pair has one fixed next hop, so per-destination order holds.
%%%
%%% Validation simulates forwarding from every entity to every destination
%%% following every ECMP branch: a cycle or a missing route is an error, the
%%% longest forwarding path (hops) must not exceed routing.ttl (forwarders drop
%%% a frame that arrives with ttl =< 1, so an H-hop path needs ttl >= H). Loop-free
%%% alternates (RFC 5286, checked on the forwarding graph: every forwarding
%%% path from the alternate to the destination avoids the router) are
%%% computed for every router with their protection (node or link) and the
%%% coverage. A detoured frame keeps its TTL (one detour per frame), so with
%%% failover on (frame wire) the longest path with one detour - a forwarding
%%% path to a failover router, the hop to its alternate, then the longest
%%% forwarding path from the alternate - is computed too; a TTL below it is a
%%% warning (only a link failure would make frames take that path).
%%%
%%% Message texts are a contract shared with the Python (router_policies.py)
%%% and Rust (nerl_model routing.rs) validators; golden vectors live in
%%% test/data/routing/ (format in its README.md). Warnings, infos and errors
%%% are returned sorted (byte order) without duplicates.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlRouting).
-author("David Leon").

-export([compute/1, graph/1, conn_edges/1]).
-export([next_hop/3, table/2, path/3, candidates/3, alternate/3, policy/2,
         route_stats_enabled/2, describe/1, describe/2, policy_name/1]).

-define(POLICY_SHORTEST_PATH, 0).
-define(POLICY_ECMP, 1).
-define(KNOWN_POLICIES, [?POLICY_SHORTEST_PATH, ?POLICY_ECMP]).

-define(DEFAULT_TTL, 16).
-define(MIN_TTL, 2).
-define(MAX_TTL, 255).
-define(DEFAULT_LINK_COST, 1).
-define(MAX_LINK_COST, 65535).
-define(MAX_NEXT_HOP_WEIGHT, 100).
-define(MAX_CLASS_WEIGHT, 64).
-define(TRAFFIC_CLASSES, [control, fl, data, bulk]).
-define(DROPPABLE_CLASSES, [data, bulk]).
-define(DEFAULT_CLASS_WEIGHTS, #{control => 8, fl => 4, data => 2, bulk => 1}).
-define(DEFAULT_FAILOVER, #{fail_threshold => 3, hold_down_ms => 5000,
                            revert => never, revert_quiet_ms => 1000}).
-define(ARROW, " → ").

-type name() :: atom().
-type graph() :: #{vertices := [name()], out := #{name() => [name()]}, in := #{name() => [name()]}}.
-type policy() :: 0 | 1.
-type message() :: binary().
-type qos() :: #{class_weights := #{atom() => pos_integer()},
                 drop_policy := #{atom() => tail | head},
                 max_queue_delay_ms := #{atom() => non_neg_integer()}}.
-type tables() :: #{graph := graph(),
                    routers := [name()],
                    policies := #{name() => policy()},
                    router_options := #{name() => #{failover := boolean(), qos := qos()}},
                    settings := #{ttl := pos_integer(), route_stats := boolean(), failover := map(),
                                  wire := legacy | frame},
                    link_costs := #{default := pos_integer(), {name(), name()} => pos_integer()},
                    costs_present := boolean(),
                    next_hops := #{name() => #{name() => name()}},
                    candidates := #{name() => #{name() => [name()]}},
                    static := #{name() => #{name() => name()}},
                    next_hop_weights := #{name() => #{name() => pos_integer()}},
                    alternates := #{name() => #{name() => {name(), node | link}}},
                    coverage := #{name() => #{covered := non_neg_integer(), total := non_neg_integer(),
                                              pct := non_neg_integer()}},
                    longest_path := {non_neg_integer(), [name()]},
                    longest_detour := {pos_integer(), [name()], name(), name()} | none}.
-type input() :: #{graph := graph() | digraph:graph() | [{name(), name()}],
                   routers => [name()],
                   dc => map(),
                   conn => map()}.
-export_type([graph/0, tables/0, input/0, policy/0]).

%%% ==================================================================
%%% API
%%% ==================================================================

%% @doc Parses the routing configuration and computes every table.
%% Input: graph (graph/1 form, a digraph or an edge list in insertion order),
%% dc (decoded DC json: "routers", "nerlnetSettings"), conn (decoded conn
%% json: "routing"), routers (router names; default: the names of the DC
%% router entries). Returns {ok, Tables, Warnings, Infos} or {error, Errors}.
-spec compute(input()) -> {ok, tables(), [message()], [message()]} | {error, [message()]}.
compute(Input) ->
  G = graph(maps:get(graph, Input)),
  DC = as_map(maps:get(dc, Input, #{})),
  Conn = as_map(maps:get(conn, Input, #{})),
  Index = maps:from_list([{bin(V), V} || V <- vertices(G)]),
  DCRouters = case find(routers, DC) of
                {ok, L} when is_list(L) -> L;
                _ -> []
              end,
  Routers = case maps:find(routers, Input) of
              {ok, Given} -> by_name([R || R <- Given, maps:is_key(R, out_map(G))]);
              error -> by_name(lists:usort([V || E <- DCRouters, is_map(E), {ok, N} <- [find(name, E)],
                                                 is_binary(N), {ok, V} <- [maps:find(N, Index)]]))
            end,
  RouterSet = maps:from_list([{R, true} || R <- Routers]),
  Ctx = #{graph => G, index => Index, routers => Routers, router_set => RouterSet},
  {Options, Policies, W0, E0} = parse_dc_routers(DCRouters, Ctx),
  {Settings, E1} = parse_settings(case find(nerlnetSettings, DC) of {ok, S} -> S; error -> #{} end),
  {Routing, E2} = case find(routing, Conn) of
                    error -> {#{}, []};
                    {ok, R} when is_map(R) -> {R, []};
                    {ok, _} -> {#{}, [msg("routing must be an object", [])]}
                  end,
  {Costs, CostsPresent, E3} = parse_link_costs(Routing, Ctx),
  {Static, E4} = parse_static_routes(Routing, Ctx),
  {Weights, E5} = parse_next_hop_weights(Routing, Ctx),
  case E0 ++ E1 ++ E2 ++ E3 ++ E4 ++ E5 of
    [] ->
      Base = #{graph => G, routers => Routers, router_set => RouterSet,
               policies => Policies, router_options => Options, settings => Settings,
               link_costs => Costs, costs_present => CostsPresent, static => Static,
               next_hop_weights => Weights},
      build(Base, W0);
    Errors -> {error, finish(Errors)}
  end.

%% @doc Graph in the form used here: vertices (byte order) and out-neighbours
%% in edge insertion order (the order digraph:get_short_path/3 explores).
%% Accepts a digraph, an edge list [{From, To}] in insertion order (duplicate
%% edges ignored) or an already converted graph. In-neighbours are kept in
%% byte order (their order has no effect).
-spec graph(graph() | digraph:graph() | [{name(), name()}]) -> graph().
graph(#{vertices := _, out := _, in := _} = G) -> G;
graph(Edges) when is_list(Edges) ->
  Vertices = lists:usort(lists:append([[A, B] || {A, B} <- Edges])),
  Empty = maps:from_list([{V, []} || V <- Vertices]),
  {Out, In, _} =
    lists:foldl(fun({A, B}, {O, I, Seen}) ->
                    case maps:is_key({A, B}, Seen) of
                      true -> {O, I, Seen};
                      false -> {O#{A := [B | maps:get(A, O)]}, I#{B := [A | maps:get(B, I)]},
                                Seen#{{A, B} => true}}
                    end
                end, {Empty, Empty, #{}}, Edges),
  #{vertices => by_name(Vertices),
    out => maps:map(fun(_, L) -> lists:reverse(L) end, Out),
    in => maps:map(fun(_, L) -> by_name(L) end, In)};
graph(Digraph) ->
  %% out_edges/2 is the order get_short_path/3 explores (out_neighbours/2
  %% returns the same vertices reversed)
  Vertices = digraph:vertices(Digraph),
  Edges = [{V, N} || V <- Vertices, E <- digraph:out_edges(Digraph, V),
                     {_, _, N, _} <- [digraph:edge(Digraph, E)]],
  G = graph(Edges),
  Isolated = [V || V <- Vertices, not maps:is_key(V, maps:get(out, G))],
  G#{vertices := by_name(maps:get(vertices, G) ++ Isolated),
     out := maps:merge(maps:from_list([{V, []} || V <- Isolated]), maps:get(out, G)),
     in := maps:merge(maps:from_list([{V, []} || V <- Isolated]), maps:get(in, G))}.

%% @doc Directed edges of a decoded conn json in the order jsonParser adds
%% them to the communication graph: connectionsMap entries in maps:to_list/1
%% order (byte order of the names for up to 32 entries), each listed entity
%% in order; router -> mainServer first adds router <-> apiServer; every
%% connection adds Router -> Entity then Entity -> Router unless present.
-spec conn_edges(map()) -> [{name(), name()}].
conn_edges(Conn) ->
  ConnMap = case find(connectionsMap, Conn) of
              {ok, M} when is_map(M) -> M;
              _ -> #{}
            end,
  Pairs = [{binary_to_atom(K), binary_to_atom(E)} || {K, Es} <- maps:to_list(ConnMap), E <- Es],
  {Edges, _} =
    lists:foldl(fun({R, E}, Acc) ->
                    Acc1 = case E of
                             mainServer -> add_both(R, apiServer, Acc);
                             _ -> Acc
                           end,
                    add_both(R, E, Acc1)
                end, {[], #{}}, Pairs),
  lists:reverse(Edges).

add_both(A, B, Acc) -> add_one(B, A, add_one(A, B, Acc)).
add_one(A, B, {Edges, Seen} = Acc) ->
  case maps:is_key({A, B}, Seen) of
    true -> Acc;
    false -> {[{A, B} | Edges], Seen#{{A, B} => true}}
  end.

%% @doc Next hop from entity From towards Dest, or no_route.
-spec next_hop(tables(), name(), name()) -> name() | no_route.
next_hop(#{next_hops := NH}, From, Dest) ->
  case maps:find(From, NH) of
    {ok, T} -> maps:get(Dest, T, no_route);
    error -> no_route
  end.

%% @doc Next-hop table #{Dest => NextHop} of an origin (empty when unknown).
-spec table(tables(), name()) -> #{name() => name()}.
table(#{next_hops := NH}, Origin) -> maps:get(Origin, NH, #{}).

%% @doc Forwarding path [From, ..., Dest] following the assigned next hops.
-spec path(tables(), name(), name()) -> [name()] | no_route.
path(_Tables, Same, Same) -> no_route;
path(Tables, From, Dest) ->
  follow(Tables, From, Dest, [From], length(vertices(maps:get(graph, Tables)))).

follow(_Tables, Dest, Dest, Acc, _Left) -> lists:reverse(Acc);
follow(_Tables, _At, _Dest, _Acc, 0) -> no_route;
follow(Tables, At, Dest, Acc, Left) ->
  case next_hop(Tables, At, Dest) of
    no_route -> no_route;
    Next ->
      case lists:member(Next, Acc) of
        true -> no_route;
        false -> follow(Tables, Next, Dest, [Next | Acc], Left - 1)
      end
  end.

%% @doc Equal-cost next hops of router Router towards Dest ([] when unknown).
-spec candidates(tables(), name(), name()) -> [name()].
candidates(#{candidates := C}, Router, Dest) -> maps:get(Dest, maps:get(Router, C, #{}), []).

%% @doc Loop-free alternate of router Router towards Dest.
-spec alternate(tables(), name(), name()) -> {name(), node | link} | none.
alternate(#{alternates := A}, Router, Dest) -> maps:get(Dest, maps:get(Router, A, #{}), none).

%% @doc Effective policy of an entity (0 for entities that are not routers).
-spec policy(tables(), name()) -> policy().
policy(#{policies := P}, Name) -> maps:get(Name, P, ?POLICY_SHORTEST_PATH).

%% @doc Whether per-destination route.<dest>.<hop> stats are kept for an
%% entity: routing.routeStats or a policy other than 0.
-spec route_stats_enabled(tables(), name()) -> boolean().
route_stats_enabled(Tables = #{settings := #{route_stats := RouteStats}}, Name) ->
  RouteStats orelse policy(Tables, Name) =/= ?POLICY_SHORTEST_PATH.

-spec policy_name(policy()) -> string().
policy_name(?POLICY_SHORTEST_PATH) -> "shortest path";
policy_name(?POLICY_ECMP) -> "ECMP".

%% @doc Human-readable tables of every router.
-spec describe(tables()) -> binary().
describe(Tables = #{routers := Routers, settings := S, static := Static, costs_present := CP}) ->
  NStatic = lists:sum([map_size(M) || M <- maps:values(Static)]),
  {Hops, LPath} = maps:get(longest_path, Tables),
  Header = io_lib:format("routing: ttl ~b, routeStats ~p, link costs ~ts, static routes ~b, "
                         "longest path ~b hops (~ts)~n",
                         [maps:get(ttl, S), maps:get(route_stats, S), yes_no(CP), NStatic, Hops,
                          path_text(LPath)]),
  unicode:characters_to_binary([Header | [describe(Tables, R) || R <- Routers]]).

%% @doc Human-readable table of one entity.
-spec describe(tables(), name()) -> binary().
describe(Tables = #{router_options := Options, coverage := Coverage}, Name) ->
  Policy = policy(Tables, Name),
  Head = case maps:find(Name, Options) of
           {ok, #{failover := Failover}} ->
             #{covered := C, total := T, pct := P} = maps:get(Name, Coverage),
             io_lib:format("router ~ts: policy ~b (~ts), failover ~ts, alternates cover ~b% (~b of ~b)~n",
                           [bin(Name), Policy, policy_name(Policy), on_off(Failover), P, C, T]);
           error ->
             io_lib:format("~ts: policy ~b (~ts)~n", [bin(Name), Policy, policy_name(Policy)])
         end,
  Static = maps:get(Name, maps:get(static, Tables), #{}),
  Rows = [[bin(D),
           case maps:is_key(D, Static) of
             true -> <<(bin(NH))/binary, " (static)">>;
             false -> bin(NH)
           end,
           integer_to_binary(path_cost(Tables, path(Tables, Name, D))),
           join([bin(C) || C <- candidates(Tables, Name, D)], <<" ">>),
           case alternate(Tables, Name, D) of
             {Alt, Prot} -> <<(bin(Alt))/binary, " (", (atom_to_binary(Prot))/binary, ")">>;
             none -> <<"-">>
           end]
          || {D, NH} <- lists:sort(fun({A, _}, {B, _}) -> bin(A) =< bin(B) end,
                                   maps:to_list(table(Tables, Name)))],
  unicode:characters_to_binary([Head | columns([[<<"destination">>, <<"next hop">>, <<"cost">>,
                                                 <<"candidates">>, <<"alternate">>] | Rows])]).

%%% ==================================================================
%%% Tables
%%% ==================================================================

build(Base, Warnings0) ->
  #{graph := G, router_set := RS, link_costs := Costs, costs_present := CP} = Base,
  Vs = vertices(G),
  CostFun = fun(U, V) -> maps:get({U, V}, Costs, maps:get(default, Costs)) end,
  DistR = maps:from_list([{D, dijkstra_to(G, D, CostFun, RS, true)} || D <- Vs]),
  DistU = maps:from_list([{D, dijkstra_to(G, D, CostFun, RS, false)} || D <- Vs]),
  Sorted = maps:from_list([{V, by_name(lists:usort(maps:get(V, out_map(G))) -- [V])} || V <- Vs]),
  Cand = fun(S, D) -> candidate_set(S, D, Sorted, CostFun, RS, DistR, DistU) end,
  Candidates = maps:from_list([{S, maps:from_list([{D, C} || D <- Vs, D =/= S, C <- [Cand(S, D)], C =/= []])}
                               || S <- Vs]),
  NextHops = maps:from_list([{S, origin_table(S, Base, Candidates, CP)} || S <- Vs]),
  T0 = Base#{next_hops => NextHops, candidates => Candidates, dist_r => DistR, dist_u => DistU,
             cost_fun => CostFun},
  Branches = maps:from_list([{D, branches_to(D, T0)} || D <- Vs]),
  case forwarding_errors(Vs, Branches, T0) of
    [] ->
      {Longest, Memos} = longest_path(Vs, Branches),
      #{settings := #{ttl := Ttl}} = Base,
      case Longest of
        {Hops, LPath} when Ttl < Hops ->
          {error, [msg("nerlnetSettings.routing.ttl ~b must be at least the longest forwarding path "
                       "(~b hops: ~ts)", [Ttl, Hops, path_text(LPath)])]};
        _ -> finish_ok(T0#{longest_path => Longest}, Branches, Memos, Warnings0)
      end;
    Errors -> {error, finish(Errors)}
  end.

finish_ok(T0, Branches, Memos, Warnings0) ->
  #{graph := G, routers := Routers, router_set := RS, policies := Policies,
    router_options := Options, settings := #{wire := Wire, ttl := Ttl}, static := Static,
    next_hop_weights := Weights} = T0,
  Vs = vertices(G),
  {Alternates, Coverage} = alternates(Routers, Vs, Branches, T0),
  Detour = longest_detour(Vs, Branches, Memos, T0#{alternates => Alternates}),
  T1 = T0#{alternates => Alternates, coverage => Coverage, longest_detour => Detour},
  DetourWarn = [msg("nerlnetSettings.routing.ttl ~b should be at least ~b, the longest path with one "
                    "failover detour (~ts, detour at ~ts via ~ts); frames on that detour would expire",
                    [Ttl, DHops, path_text(DPath), bin(At), bin(Via)])
                || {DHops, DPath, At, Via} <- [Detour], Ttl < DHops],
  Transit = [msg("route ~ts → ~ts passes through ~ts; only routers forward legacy messages",
                 [bin(O), bin(D), bin(X)])
             || O <- Vs, D <- Vs, O =/= D, [_, X1 | _] = P <- [path(T1, O, D)],
                [X | _] <- [[V || V <- lists:droplast(tl(P)), not maps:is_key(V, RS)]],
                maps:is_key(O, RS) orelse not maps:is_key(X1, RS)],
  FailoverWarn = [msg("router ~ts: failover has no effect with transport wire legacy (frames only)", [bin(R)])
                  || Wire =:= legacy, R <- Routers, maps:get(failover, maps:get(R, Options))],
  EcmpInfo = [msg("router ~ts: ECMP has no effect (no destination has two equal-cost next hops)", [bin(R)])
              || R <- Routers, maps:get(R, Policies) =:= ?POLICY_ECMP,
                 not lists:any(fun({D, C}) -> length(C) > 1 andalso not is_static(T1, R, D) end,
                               maps:to_list(maps:get(R, maps:get(candidates, T1))))],
  StaticInfo = [msg("static route ~ts → ~ts via ~ts: path cost ~b is above the shortest cost ~b",
                    [bin(R), bin(D), bin(N), PC, SC])
                || {R, M} <- maps:to_list(Static), {D, N} <- maps:to_list(M),
                   PC <- [path_cost(T1, path(T1, R, D))], SC <- [base_dist(T1, R, D)], PC > SC],
  CoverageInfo = [msg("router ~ts: failover covers ~b% of destinations (~b of ~b)", [bin(R), P, C, T])
                  || R <- Routers, maps:get(failover, maps:get(R, Options)),
                     #{covered := C, total := T, pct := P} <- [maps:get(R, Coverage)]],
  WeightsInfo = [msg("router ~ts: nextHopWeights are not applied yet (equal weights are used)", [bin(R)])
                 || R <- maps:keys(Weights)],
  Tables = maps:without([dist_r, dist_u, cost_fun, router_set], T1),
  {ok, Tables, finish(Warnings0 ++ Transit ++ FailoverWarn ++ DetourWarn),
   finish(EcmpInfo ++ StaticInfo ++ CoverageInfo ++ WeightsInfo)}.

%% Equal-cost next hops of S towards D (sorted). Transit through routers only;
%% unrestricted when D is unreachable that way.
candidate_set(S, D, Sorted, CostFun, RS, DistR, DistU) ->
  DR = maps:get(D, DistR),
  case maps:find(S, DR) of
    {ok, DS} ->
      [N || N <- maps:get(S, Sorted), N =:= D orelse maps:is_key(N, RS),
            {ok, DN} <- [maps:find(N, DR)], CostFun(S, N) + DN =:= DS];
    error ->
      DU = maps:get(D, DistU),
      case maps:find(S, DU) of
        {ok, DS} ->
          [N || N <- maps:get(S, Sorted), {ok, DN} <- [maps:find(N, DU)], CostFun(S, N) + DN =:= DS];
        error -> []
      end
  end.

%% Next hop of every destination of origin S.
origin_table(S, #{graph := G, policies := Policies, static := Static}, Candidates, CostsPresent) ->
  Policy = maps:get(S, Policies, ?POLICY_SHORTEST_PATH),
  Pinned = maps:get(S, Static, #{}),
  Cands = maps:get(S, Candidates),
  Dests = by_name(maps:keys(Cands)),
  Free = [D || D <- Dests, not maps:is_key(D, Pinned)],
  Assigned =
    case {Policy, CostsPresent} of
      {?POLICY_ECMP, _} -> ecmp_assign(Free, Cands);
      {_, true} -> maps:from_list([{D, hd(maps:get(D, Cands))} || D <- Free]);
      {_, false} -> maps:with(Free, bfs_next_hops(G, S))
    end,
  maps:merge(Assigned, maps:with(Dests, Pinned)).

%% Smooth weighted round robin per distinct candidate set (weights 1),
%% destinations in byte order.
ecmp_assign(Dests, Cands) ->
  {Assigned, _} =
    lists:foldl(fun(D, {Acc, States}) ->
                    case maps:get(D, Cands) of
                      [Only] -> {Acc#{D => Only}, States};
                      Set ->
                        Cur0 = maps:get(Set, States, maps:from_list([{N, 0} || N <- Set])),
                        Cur1 = maps:map(fun(_, C) -> C + 1 end, Cur0),
                        Pick = wrr_pick(Set, Cur1),
                        Cur2 = Cur1#{Pick := maps:get(Pick, Cur1) - length(Set)},
                        {Acc#{D => Pick}, States#{Set => Cur2}}
                    end
                end, {#{}, #{}}, Dests),
  Assigned.

wrr_pick([First | Rest], Current) ->
  {Pick, _} = lists:foldl(fun(N, {Best, BestC}) ->
                              case maps:get(N, Current) of
                                C when C > BestC -> {N, C};
                                _ -> {Best, BestC}
                              end
                          end, {First, maps:get(First, Current)}, Rest),
  Pick.

%% Next hop of every destination exactly as digraph:get_short_path/3 finds
%% it: breadth first search over out-edges in insertion order, a vertex keeps
%% the first edge that reaches it.
bfs_next_hops(G, S) ->
  Out = out_map(G),
  Q0 = queue:from_list([{S, N} || N <- maps:get(S, Out)]),
  bfs(Q0, Out, S, #{S => S}, #{}).

bfs(Q, Out, S, Seen, NH) ->
  case queue:out(Q) of
    {empty, _} -> NH;
    {{value, {From, To}}, Q1} ->
      case maps:is_key(To, Seen) of
        true -> bfs(Q1, Out, S, Seen, NH);
        false ->
          Hop = case From of
                  S -> To;
                  _ -> maps:get(From, NH)
                end,
          Q2 = lists:foldl(fun(N, QA) -> queue:in({To, N}, QA) end, Q1, maps:get(To, Out)),
          bfs(Q2, Out, S, Seen#{To => true}, NH#{To => Hop})
      end
  end.

%% Distance of every vertex to D (reverse Dijkstra). Restricted: only D and
%% routers may be transited.
dijkstra_to(G, D, CostFun, RS, Restricted) ->
  In = maps:get(in, G),
  dijkstra(gb_sets:singleton({0, D}), In, D, CostFun, RS, Restricted, #{D => 0}, #{}).

dijkstra(Heap, In, D, CostFun, RS, Restricted, Dist, Done) ->
  case gb_sets:is_empty(Heap) of
    true -> Dist;
    false ->
      {{DV, V}, Heap1} = gb_sets:take_smallest(Heap),
      case maps:is_key(V, Done) of
        true -> dijkstra(Heap1, In, D, CostFun, RS, Restricted, Dist, Done);
        false ->
          Transit = (not Restricted) orelse V =:= D orelse maps:is_key(V, RS),
          {Heap2, Dist2} =
            case Transit of
              false -> {Heap1, Dist};
              true ->
                lists:foldl(fun(U, {H, Ds}) ->
                                ND = DV + CostFun(U, V),
                                case maps:find(U, Ds) of
                                  {ok, Old} when Old =< ND -> {H, Ds};
                                  _ -> {gb_sets:add({ND, U}, H), Ds#{U => ND}}
                                end
                            end, {Heap1, Dist}, maps:get(V, In))
            end,
          dijkstra(Heap2, In, D, CostFun, RS, Restricted, Dist2, Done#{V => true})
      end
  end.

%%% ==================================================================
%%% Forwarding simulation
%%% ==================================================================

%% Forwarding branches towards D of every vertex: the static route, every
%% ECMP candidate of a policy 1 router, otherwise the assigned next hop.
branches_to(D, T) ->
  #{graph := G, policies := Policies, static := Static, candidates := C} = T,
  maps:from_list(
    [{X, case maps:find(D, maps:get(X, Static, #{})) of
           {ok, N} -> [N];
           error ->
             case maps:get(X, Policies, ?POLICY_SHORTEST_PATH) of
               ?POLICY_ECMP -> maps:get(D, maps:get(X, C), []);
               _ -> case next_hop(T, X, D) of
                      no_route -> [];
                      N -> [N]
                    end
             end
         end} || X <- vertices(G), X =/= D]).

forwarding_errors(Vs, Branches, T) ->
  NoRoute = [msg("no route from ~ts to ~ts", [bin(X), bin(D)])
             || D <- Vs, X <- Vs, X =/= D, maps:get(X, maps:get(D, Branches)) =:= []],
  Loops = lists:append([loop_error(D, maps:get(D, Branches), Vs, T) || D <- Vs]),
  NoRoute ++ Loops.

loop_error(D, Br, Vs, #{static := Static}) ->
  case find_cycle(Vs, D, Br) of
    none -> [];
    Cycle ->
      StaticAt = [X || X <- Cycle, maps:is_key(D, maps:get(X, Static, #{}))],
      case StaticAt of
        [] ->
          Start = hd(by_name(Cycle)),
          Path = rotate(Cycle, Start),
          [msg("route ~ts → ~ts creates a loop: ~ts", [bin(Start), bin(D), path_text(Path)])];
        _ ->
          Start = hd(by_name(StaticAt)),
          [Start, Via | _] = Path = rotate(Cycle, Start),
          [msg("static route ~ts → ~ts via ~ts creates a loop: ~ts",
               [bin(Start), bin(D), bin(Via), path_text(Path)])]
      end
  end.

%% First cycle of the forwarding graph towards D (depth first from every
%% vertex in byte order, branches in order) as [V1, ..., Vk] (Vk -> V1).
find_cycle(Vs, D, Br) ->
  try
    lists:foldl(fun(V, Color) -> dfs(V, D, Br, Color, []) end, #{}, Vs),
    none
  catch throw:{cycle, Cycle} -> Cycle
  end.

dfs(D, D, _Br, Color, _Stack) -> Color;
dfs(V, D, Br, Color, Stack) ->
  case maps:get(V, Color, white) of
    black -> Color;
    grey ->
      Rev = lists:reverse(Stack),
      throw({cycle, lists:dropwhile(fun(X) -> X =/= V end, Rev)});
    white ->
      Color1 = lists:foldl(fun(N, C) -> dfs(N, D, Br, C, [V | Stack]) end,
                           Color#{V => grey}, maps:get(V, Br, [])),
      Color1#{V => black}
  end.

rotate(Cycle, Start) ->
  {Before, After} = lists:splitwith(fun(X) -> X =/= Start end, Cycle),
  After ++ Before ++ [Start].

%% Longest forwarding path in hops over every origin, destination and branch;
%% ties: first origin, then destination, in byte order, then first branch.
%% Also returns the memo of every destination (#{V => {Hops, Next}}).
longest_path(Vs, Branches) ->
  Memos = maps:from_list(
            [{D, element(2, lists:foldl(fun(V, {_, M}) -> longest_from(V, D, Br, M) end, {0, #{}}, Vs))}
             || D <- Vs, Br <- [maps:get(D, Branches)]]),
  Longest = lists:foldl(
              fun({O, D}, {BH, _} = Best) ->
                  Memo = maps:get(D, Memos),
                  case maps:get(O, Memo) of
                    {H, _} when H > BH -> {H, longest_walk(O, D, Memo)};
                    _ -> Best
                  end
              end, {0, []}, [{O, D} || O <- Vs, D <- Vs, O =/= D]),
  {Longest, Memos}.

longest_from(D, D, _Br, Memo) -> {0, Memo#{D => {0, none}}};
longest_from(V, D, Br, Memo) ->
  case maps:find(V, Memo) of
    {ok, {H, _}} -> {H, Memo};
    error ->
      {Best, Memo1} =
        lists:foldl(fun(N, {{BH, _} = B, M}) ->
                        {H, M1} = longest_from(N, D, Br, M),
                        case H + 1 > BH of
                          true -> {{H + 1, N}, M1};
                          false -> {B, M1}
                        end
                    end, {{-1, none}, Memo}, maps:get(V, Br)),
      {element(1, Best), Memo1#{V => Best}}
  end.

longest_walk(D, D, _Memo) -> [D];
longest_walk(V, D, Memo) ->
  {_, Next} = maps:get(V, Memo),
  [V | longest_walk(Next, D, Memo)].

%% Longest path with one failover detour, {Hops, Path, Router, Alternate} or
%% none: a frame towards D reaches router R (failover on, frame wire) on the
%% longest forwarding path ending at R, R hands it to its alternate N (one
%% hop, same TTL, REROUTED: never detoured again) and N forwards it on its
%% longest forwarding path to D. Static destinations have no alternate.
%% Routers and destinations in byte order, ties keep the first; the path to
%% R comes from the longest-predecessor walk (ties: smallest name), the path
%% from N from the longest forwarding path memo.
longest_detour(Vs, Branches, Memos, T = #{routers := Routers, router_options := Options,
                                         settings := #{wire := Wire}}) ->
  Failover = [R || Wire =/= legacy, R <- Routers, maps:get(failover, maps:get(R, Options))],
  Pres = case Failover of
           [] -> #{};
           _ -> maps:from_list([{D, longest_to(Vs, D, maps:get(D, Branches))} || D <- Vs])
         end,
  {_, Best} =
    lists:foldl(
      fun(R, Acc0) ->
          Alts = maps:get(R, maps:get(alternates, T), #{}),
          lists:foldl(
            fun(D, {BH, _} = Acc) ->
                {N, _} = maps:get(D, Alts),
                Memo = maps:get(D, Memos),
                Pre = maps:get(D, Pres),
                {PreH, _} = maps:get(R, Pre),
                {PostH, _} = maps:get(N, Memo),
                case PreH + 1 + PostH of
                  H when H > BH -> {H, {H, walk_back(R, Pre) ++ longest_walk(N, D, Memo), R, N}};
                  _ -> Acc
                end
            end, Acc0, by_name(maps:keys(Alts)))
      end, {0, none}, Failover),
  Best.

%% Longest forwarding path towards D ending at every vertex: #{V => {Hops,
%% Prev}} (Prev: the predecessor on it, none when V is the origin).
longest_to(Vs, D, Br) ->
  Preds = lists:foldl(fun(X, M) ->
                          lists:foldl(fun(N, M1) -> maps:update_with(N, fun(L) -> [X | L] end, [X], M1) end,
                                      M, maps:get(X, Br, []))
                      end, #{}, by_name([V || V <- Vs, V =/= D])),
  lists:foldl(fun(V, M) -> element(2, longest_to_from(V, Preds, M)) end, #{}, Vs).

longest_to_from(V, Preds, Memo) ->
  case maps:find(V, Memo) of
    {ok, {H, _}} -> {H, Memo};
    error ->
      {Best, Memo1} =
        lists:foldl(fun(X, {{BH, _} = B, M}) ->
                        {H, M1} = longest_to_from(X, Preds, M),
                        case H + 1 > BH of
                          true -> {{H + 1, X}, M1};
                          false -> {B, M1}
                        end
                    end, {{0, none}, Memo}, lists:reverse(maps:get(V, Preds, []))),
      {element(1, Best), Memo1#{V => Best}}
  end.

walk_back(V, Pre) ->
  case maps:get(V, Pre) of
    {_, none} -> [V];
    {_, Prev} -> walk_back(Prev, Pre) ++ [V]
  end.

%% Vertices on any forwarding path from every vertex to D (including both).
reach_sets(Vs, D, Br) ->
  lists:foldl(fun(V, M) -> element(2, reach(V, D, Br, M)) end, #{}, Vs).

reach(D, D, _Br, M) -> {[D], M#{D => [D]}};
reach(V, D, Br, M) ->
  case maps:find(V, M) of
    {ok, S} -> {S, M};
    error ->
      {Sets, M1} = lists:mapfoldl(fun(N, Acc) -> reach(N, D, Br, Acc) end, M, maps:get(V, Br)),
      S = ordsets:add_element(V, ordsets:union(Sets)),
      {S, M1#{V => S}}
  end.

%% Loop-free alternates of every router: neighbour N (router or the
%% destination, not the primary) whose every forwarding path to D avoids the
%% router; node protecting when it also avoids the primary P and D =/= P.
%% Smallest forwarding cost from N to D, then name. Static destinations have
%% none and are left out of the coverage.
alternates(Routers, Vs, Branches, T = #{graph := G, router_set := RS}) ->
  Reach = maps:from_list([{D, reach_sets(Vs, D, maps:get(D, Branches))} || D <- Vs]),
  Out = out_map(G),
  lists:foldl(
    fun(S, {AccA, AccC}) ->
        Dests = [D || D <- by_name(maps:keys(table(T, S))), not is_static(T, S, D)],
        Alts = lists:foldl(
                 fun(D, A) ->
                     P = next_hop(T, S, D),
                     R = maps:get(D, Reach),
                     Qual = [{path_cost(T, alt_path(T, N, D)), bin(N), N,
                              case D =/= P andalso not ordsets:is_element(P, maps:get(N, R)) of
                                true -> node;
                                false -> link
                              end}
                             || N <- by_name(lists:usort(maps:get(S, Out))), N =/= S, N =/= P,
                                N =:= D orelse maps:is_key(N, RS),
                                not ordsets:is_element(S, maps:get(N, R))],
                     case lists:sort(Qual) of
                       [{_, _, N, Prot} | _] -> A#{D => {N, Prot}};
                       [] -> A
                     end
                 end, #{}, Dests),
        Total = length(Dests),
        Covered = map_size(Alts),
        Pct = case Total of
                0 -> 100;
                _ -> Covered * 100 div Total
              end,
        {AccA#{S => Alts}, AccC#{S => #{covered => Covered, total => Total, pct => Pct}}}
    end, {#{}, #{}}, Routers).

alt_path(_T, D, D) -> [D];
alt_path(T, N, D) -> path(T, N, D).

is_static(#{static := Static}, R, D) -> maps:is_key(D, maps:get(R, Static, #{})).

path_cost(_T, no_route) -> 0;
path_cost(#{link_costs := Costs}, Path) ->
  Default = maps:get(default, Costs),
  lists:sum([maps:get(E, Costs, Default) || E <- lists:zip(lists:droplast(Path), tl(Path))]).

%% Shortest cost R -> D by the metric of R (static routes ignored).
base_dist(#{policies := P, costs_present := CP, dist_r := DR, dist_u := DU}, R, D) ->
  case (CP orelse maps:get(R, P, 0) =:= ?POLICY_ECMP) andalso maps:find(R, maps:get(D, DR)) of
    {ok, Dist} -> Dist;
    _ -> maps:get(R, maps:get(D, DU))
  end.

%%% ==================================================================
%%% Parsing: DC router entries
%%% ==================================================================

parse_dc_routers(Entries, #{index := Index, routers := Routers}) ->
  Defaults = maps:from_list([{R, #{failover => false, qos => default_qos()}} || R <- Routers]),
  DefPolicies = maps:from_list([{R, ?POLICY_SHORTEST_PATH} || R <- Routers]),
  Named = [case is_map(E) andalso find(name, E) of
             {ok, N} when is_binary(N) -> {N, E};
             _ -> bad
           end || E <- Entries],
  E0 = [msg("routers: every entry needs a \"name\"", []) || lists:member(bad, Named)],
  Sorted = lists:keysort(1, [X || {_, _} = X <- Named]), % stable: the first entry of a name wins
  {Opts, Pols, W, E, _} =
    lists:foldl(
      fun({N, Entry}, {O, P, Ws, Es, Seen}) ->
          case {maps:is_key(N, Seen), maps:find(N, Index)} of
            {true, _} -> {O, P, Ws, Es ++ [msg("router ~ts: duplicate entry", [N])], Seen};
            {false, error} ->
              {O, P, Ws ++ [msg("router ~ts is not in the communication graph", [N])], Es, Seen#{N => true}};
            {false, {ok, Name}} ->
              case maps:is_key(Name, O) of
                false -> {O, P, Ws, Es, Seen#{N => true}};
                true ->
                  {Policy, PW, PE} = router_policy(N, Entry),
                  {Failover, FE} = router_failover(N, Entry),
                  {Qos, QE} = router_qos(N, Entry),
                  {O#{Name := #{failover => Failover, qos => Qos}}, P#{Name := Policy},
                   Ws ++ PW, Es ++ PE ++ FE ++ QE, Seen#{N => true}}
              end
          end
      end, {Defaults, DefPolicies, [], E0, #{}}, Sorted),
  {Opts, Pols, W, E}.

router_policy(N, Entry) ->
  case find(policy, Entry) of
    error -> {?POLICY_SHORTEST_PATH, [], []};
    {ok, Raw} ->
      case to_integer(Raw) of
        {ok, P} ->
          case lists:member(P, ?KNOWN_POLICIES) of
            true -> {P, [], []};
            false -> {?POLICY_SHORTEST_PATH,
                      [msg("router ~ts: unknown policy ~b, using 0 (shortest path)", [N, P])], []}
          end;
        error -> {?POLICY_SHORTEST_PATH, [], [msg("router ~ts: policy must be an integer", [N])]}
      end
  end.

router_failover(N, Entry) ->
  case find(failover, Entry) of
    error -> {false, []};
    {ok, Raw} ->
      case to_bool(Raw) of
        {ok, B} -> {B, []};
        error -> {false, [msg("router ~ts: failover must be a boolean", [N])]}
      end
  end.

default_qos() ->
  #{class_weights => ?DEFAULT_CLASS_WEIGHTS,
    drop_policy => #{data => tail, bulk => tail},
    max_queue_delay_ms => #{data => 0, bulk => 0}}.

router_qos(N, Entry) ->
  Def = default_qos(),
  case find(qos, Entry) of
    error -> {Def, []};
    {ok, Q} when is_map(Q) ->
      {CW, E1} = class_map(N, Q, classWeights, ?TRAFFIC_CLASSES, maps:get(class_weights, Def),
                           fun(V) -> case to_integer(V) of
                                       {ok, I} when I >= 1, I =< ?MAX_CLASS_WEIGHT -> {ok, I};
                                       _ -> error
                                     end
                           end, "an integer between 1 and 64"),
      {DP, E2} = class_map(N, Q, dropPolicy, ?DROPPABLE_CLASSES, maps:get(drop_policy, Def),
                           fun(V) -> case normalize(V) of
                                       <<"tail">> -> {ok, tail};
                                       <<"head">> -> {ok, head};
                                       _ -> error
                                     end
                           end, "\"tail\" or \"head\""),
      {MD, E3} = class_map(N, Q, maxQueueDelayMs, ?DROPPABLE_CLASSES, maps:get(max_queue_delay_ms, Def),
                           fun(V) -> case to_integer(V) of
                                       {ok, I} when I >= 0 -> {ok, I};
                                       _ -> error
                                     end
                           end, "a non-negative integer"),
      {#{class_weights => CW, drop_policy => DP, max_queue_delay_ms => MD}, E1 ++ E2 ++ E3};
    {ok, _} -> {Def, [msg("router ~ts: qos must be an object", [N])]}
  end.

class_map(N, Qos, Key, Allowed, Defaults, Conv, Expect) ->
  case find(Key, Qos) of
    error -> {Defaults, []};
    {ok, M} when is_map(M) ->
      lists:foldl(
        fun({K, V}, {Acc, Es}) ->
            KB = bin(K),
            case [C || C <- ?TRAFFIC_CLASSES, atom_to_binary(C) =:= KB] of
              [] -> {Acc, Es ++ [msg("router ~ts: unknown traffic class ~ts in qos.~ts", [N, KB, Key])]};
              [C] ->
                case lists:member(C, Allowed) of
                  false ->
                    {Acc, Es ++ [msg("router ~ts: qos.~ts.~ts is not allowed (control and fl messages "
                                     "are never dropped)", [N, Key, KB])]};
                  true ->
                    case Conv(V) of
                      {ok, X} -> {Acc#{C => X}, Es};
                      error -> {Acc, Es ++ [msg("router ~ts: qos.~ts.~ts must be ~ts", [N, Key, KB, Expect])]}
                    end
                end
            end
        end, {Defaults, []}, lists:sort([{bin(K), V} || {K, V} <- maps:to_list(M)]));
    {ok, _} -> {Defaults, [msg("router ~ts: qos.~ts must be an object", [N, Key])]}
  end.

%%% ==================================================================
%%% Parsing: nerlnetSettings.routing
%%% ==================================================================

parse_settings(NS) when is_map(NS) ->
  %% the frame wire is the default (1.7.2); only "legacy" selects the legacy wire
  Wire = case find(transport, NS) of
           {ok, T} when is_map(T) ->
             case find(wire, T) of
               {ok, W} -> case normalize(W) of <<"legacy">> -> legacy; _ -> frame end;
               error -> frame
             end;
           _ -> frame
         end,
  Base = #{ttl => ?DEFAULT_TTL, route_stats => false, failover => ?DEFAULT_FAILOVER, wire => Wire},
  case find(routing, NS) of
    error -> {Base, []};
    {ok, R} when is_map(R) ->
      {Ttl, E1} = setting(R, ttl, ?DEFAULT_TTL,
                          fun(V) -> case to_integer(V) of
                                      {ok, I} when I >= ?MIN_TTL, I =< ?MAX_TTL -> {ok, I};
                                      _ -> error
                                    end
                          end, "nerlnetSettings.routing.ttl must be an integer between 2 and 255"),
      {RS, E2} = setting(R, routeStats, false, fun to_bool/1,
                         "nerlnetSettings.routing.routeStats must be a boolean"),
      {FO, E3} = case find(failover, R) of
                   error -> {?DEFAULT_FAILOVER, []};
                   {ok, F} when is_map(F) -> parse_failover(F);
                   {ok, _} -> {?DEFAULT_FAILOVER, [msg("nerlnetSettings.routing.failover must be an object", [])]}
                 end,
      {Base#{ttl := Ttl, route_stats := RS, failover := FO}, E1 ++ E2 ++ E3};
    {ok, _} -> {Base, [msg("nerlnetSettings.routing must be an object", [])]}
  end;
parse_settings(_) -> {#{ttl => ?DEFAULT_TTL, route_stats => false, failover => ?DEFAULT_FAILOVER,
                        wire => frame}, []}.

parse_failover(F) ->
  Pos = fun(V) -> case to_integer(V) of {ok, I} when I > 0 -> {ok, I}; _ -> error end end,
  NonNeg = fun(V) -> case to_integer(V) of {ok, I} when I >= 0 -> {ok, I}; _ -> error end end,
  P = "nerlnetSettings.routing.failover.",
  {FT, E1} = setting(F, failThreshold, 3, Pos, P ++ "failThreshold must be a positive integer"),
  {HD, E2} = setting(F, holdDownMs, 5000, NonNeg, P ++ "holdDownMs must be a non-negative integer"),
  {RV, E3} = setting(F, revert, never,
                     fun(V) -> case normalize(V) of
                                 <<"never">> -> {ok, never};
                                 <<"auto">> -> {ok, auto};
                                 _ -> error
                               end
                     end, P ++ "revert must be \"never\" or \"auto\""),
  {RQ, E4} = setting(F, revertQuietMs, 1000, NonNeg, P ++ "revertQuietMs must be a non-negative integer"),
  {#{fail_threshold => FT, hold_down_ms => HD, revert => RV, revert_quiet_ms => RQ}, E1 ++ E2 ++ E3 ++ E4}.

setting(Map, Key, Default, Conv, Error) ->
  case find(Key, Map) of
    error -> {Default, []};
    {ok, V} ->
      case Conv(V) of
        {ok, X} -> {X, []};
        error -> {Default, [msg("~ts", [Error])]}
      end
  end.

%%% ==================================================================
%%% Parsing: conn routing
%%% ==================================================================

section(Routing, Key) ->
  case find(Key, Routing) of
    error -> {ok, #{}};
    {ok, M} when is_map(M) -> {ok, M};
    {ok, _} -> {error, [msg("routing.~ts must be an object", [Key])]}
  end.

%% linkCosts: "default", "A->B", "A<->B" (same key rules as linksProperties)
parse_link_costs(Routing, Ctx = #{graph := G}) ->
  case section(Routing, linkCosts) of
    {error, E} -> {#{default => ?DEFAULT_LINK_COST}, false, E};
    {ok, LC} ->
      Entries = lists:sort([{bin(K), V} || {K, V} <- maps:to_list(LC)]),
      {Costs, Errors} =
        lists:foldl(
          fun({<<"default">>, V}, {Acc, Es}) ->
              case link_cost(V) of
                {ok, C} -> {Acc#{default := C}, Es};
                error -> {Acc, Es ++ [cost_error(<<"default">>)]}
              end;
             ({K, V}, {Acc, Es}) ->
              try
                Dirs = link_key(K, Ctx, G),
                C = case link_cost(V) of
                      {ok, C0} -> C0;
                      error -> throw({routing_error, cost_error(K)})
                    end,
                {lists:foldl(fun({A, B} = E, In) ->
                                 case maps:is_key(E, In) of
                                   true -> throw({routing_error,
                                                  msg("linkCosts \"~ts\": duplicate link ~ts->~ts",
                                                      [K, bin(A), bin(B)])});
                                   false -> In#{E => C}
                                 end
                             end, Acc, Dirs), Es}
              catch throw:{routing_error, M} -> {Acc, Es ++ [M]}
              end
          end, {#{default => ?DEFAULT_LINK_COST}, []}, Entries),
      {Costs, Entries =/= [], Errors}
  end.

cost_error(K) -> msg("linkCosts \"~ts\": cost must be an integer between 1 and 65535", [K]).

link_cost(V) ->
  case to_integer(V) of
    {ok, I} when I >= 1, I =< ?MAX_LINK_COST -> {ok, I};
    _ -> error
  end.

link_key(K, #{index := Index}, G) ->
  {FromBin, ToBin, Both} =
    case binary:split(K, <<"<->">>) of
      [F, T] -> {F, T, true};
      [_] -> case binary:split(K, <<"->">>) of
               [F, T] -> {F, T, false};
               [_] -> throw({routing_error, bad_key(K)})
             end
    end,
  Endpoint = fun(B) ->
                 case string:trim(B) of
                   <<>> -> throw({routing_error, bad_key(K)});
                   NB -> case maps:find(NB, Index) of
                           {ok, V} -> V;
                           error -> throw({routing_error, msg("linkCosts \"~ts\": unknown entity ~ts", [K, NB])})
                         end
                 end
             end,
  From = Endpoint(FromBin),
  To = Endpoint(ToBin),
  From =/= To orelse throw({routing_error, msg("linkCosts \"~ts\": a link needs two different entities", [K])}),
  NoLink = fun(A, B) -> throw({routing_error, msg("linkCosts \"~ts\": there is no link ~ts->~ts",
                                                  [K, bin(A), bin(B)])}) end,
  adjacent(G, From, To) orelse NoLink(From, To),
  case Both of
    true -> adjacent(G, To, From) orelse NoLink(To, From), [{From, To}, {To, From}];
    false -> [{From, To}]
  end.

bad_key(K) -> msg("linkCosts \"~ts\": bad link key (use \"A->B\", \"A<->B\" or \"default\")", [K]).

%% staticRoutes: {router: {destination: nextHop}}
parse_static_routes(Routing, #{index := Index, router_set := RS, graph := G}) ->
  case section(Routing, staticRoutes) of
    {error, E} -> {#{}, E};
    {ok, SR} ->
      lists:foldl(
        fun({RB, Routes}, {Acc, Es}) ->
            case maps:find(RB, Index) of
              error -> {Acc, Es ++ [msg("staticRoutes: unknown entity ~ts", [RB])]};
              {ok, R} ->
                case {maps:is_key(R, RS), is_map(Routes)} of
                  {false, _} -> {Acc, Es ++ [msg("staticRoutes: ~ts is not a router", [RB])]};
                  {true, false} -> {Acc, Es ++ [msg("staticRoutes.~ts must be an object", [RB])]};
                  {true, true} ->
                    {M, E2} = lists:foldl(
                                fun({DB, NV}, {MA, EA}) ->
                                    case static_route(R, RB, DB, NV, Index, RS, G) of
                                      {ok, D, N} -> {MA#{D => N}, EA};
                                      {error, Msg} -> {MA, EA ++ [Msg]}
                                    end
                                end, {#{}, []}, lists:sort([{bin(K), V} || {K, V} <- maps:to_list(Routes)])),
                    {case map_size(M) of 0 -> Acc; _ -> Acc#{R => M} end, Es ++ E2}
                end
            end
        end, {#{}, []}, lists:sort([{bin(K), V} || {K, V} <- maps:to_list(SR)]))
  end.

static_route(R, RB, DB, NV, Index, RS, G) ->
  case maps:find(DB, Index) of
    error -> {error, msg("static route ~ts → ~ts: unknown destination ~ts", [RB, DB, DB])};
    {ok, R} -> {error, msg("static route ~ts → ~ts: a router cannot route to itself", [RB, DB])};
    {ok, D} when not is_binary(NV) ->
      {error, msg("static route ~ts → ~ts: next hop must be an entity name (per-class routes are not "
                  "supported)", [RB, bin(D)])};
    {ok, D} ->
      case maps:find(NV, Index) of
        error -> {error, msg("static route ~ts → ~ts via ~ts: unknown entity ~ts", [RB, DB, NV, NV])};
        {ok, N} ->
          case N =/= R andalso adjacent(G, R, N) of
            false -> {error, msg("static route ~ts → ~ts via ~ts: ~ts is not a neighbour of ~ts",
                                 [RB, DB, NV, NV, RB])};
            true when N =/= D, not is_map_key(N, RS) ->
              {error, msg("static route ~ts → ~ts via ~ts: the next hop must be a router or the destination",
                          [RB, DB, NV])};
            true -> {ok, D, N}
          end
      end
  end.

%% nextHopWeights: {router: {neighbour: weight}} - parsed and validated only
parse_next_hop_weights(Routing, #{index := Index, router_set := RS, graph := G}) ->
  case section(Routing, nextHopWeights) of
    {error, E} -> {#{}, E};
    {ok, NW} ->
      lists:foldl(
        fun({RB, Ws}, {Acc, Es}) ->
            case maps:find(RB, Index) of
              error -> {Acc, Es ++ [msg("nextHopWeights: unknown entity ~ts", [RB])]};
              {ok, R} ->
                case {maps:is_key(R, RS), is_map(Ws)} of
                  {false, _} -> {Acc, Es ++ [msg("nextHopWeights: ~ts is not a router", [RB])]};
                  {true, false} -> {Acc, Es ++ [msg("nextHopWeights.~ts must be an object", [RB])]};
                  {true, true} ->
                    {M, E2} = lists:foldl(
                                fun({NB, V}, {MA, EA}) ->
                                    case maps:find(NB, Index) of
                                      error ->
                                        {MA, EA ++ [msg("nextHopWeights.~ts: unknown entity ~ts", [RB, NB])]};
                                      {ok, N} ->
                                        case N =/= R andalso adjacent(G, R, N) of
                                          false ->
                                            {MA, EA ++ [msg("nextHopWeights.~ts: ~ts is not a neighbour of ~ts",
                                                            [RB, NB, RB])]};
                                          true ->
                                            case to_integer(V) of
                                              {ok, I} when I >= 1, I =< ?MAX_NEXT_HOP_WEIGHT -> {MA#{N => I}, EA};
                                              _ -> {MA, EA ++ [msg("nextHopWeights.~ts.~ts must be an integer "
                                                                   "between 1 and 100", [RB, NB])]}
                                            end
                                        end
                                    end
                                end, {#{}, []}, lists:sort([{bin(K), V} || {K, V} <- maps:to_list(Ws)])),
                    {case map_size(M) of 0 -> Acc; _ -> Acc#{R => M} end, Es ++ E2}
                end
            end
        end, {#{}, []}, lists:sort([{bin(K), V} || {K, V} <- maps:to_list(NW)]))
  end.

%%% ==================================================================
%%% Helpers
%%% ==================================================================

vertices(#{vertices := Vs}) -> Vs.
out_map(#{out := Out}) -> Out.

adjacent(G, From, To) -> lists:member(To, maps:get(From, out_map(G), [])).

%% names sorted by the bytes of their text
by_name(Names) -> [N || {_, N} <- lists:sort([{bin(N), N} || N <- Names])].

bin(A) when is_atom(A) -> atom_to_binary(A);
bin(B) when is_binary(B) -> B;
bin(L) when is_list(L) -> unicode:characters_to_binary(L).

as_map(M) when is_map(M) -> M;
as_map(_) -> #{}.

%% JSON objects decode with binary keys; atom keys are accepted too.
find(Key, Map) when is_map(Map) ->
  case maps:find(atom_to_binary(Key), Map) of
    {ok, _} = Found -> Found;
    error -> maps:find(Key, Map)
  end;
find(_Key, _) -> error.

%% Integer, integral float or numeric string (as nerlSettings accepts)
to_integer(I) when is_integer(I) -> {ok, I};
to_integer(F) when is_float(F), F == trunc(F) -> {ok, trunc(F)};
to_integer(B) when is_binary(B) ->
  try {ok, binary_to_integer(string:trim(B))}
  catch error:badarg -> error
  end;
to_integer(_) -> error.

to_bool(V) ->
  case normalize(V) of
    <<"true">> -> {ok, true};
    <<"false">> -> {ok, false};
    _ -> error
  end.

normalize(V) when is_boolean(V) -> atom_to_binary(V);
normalize(V) when is_binary(V) -> string:lowercase(string:trim(V));
normalize(_) -> invalid.

msg(Format, Args) -> unicode:characters_to_binary(io_lib:format(Format, Args)).

finish(Messages) -> lists:usort(Messages).

path_text(Path) -> join([bin(V) || V <- Path], <<?ARROW/utf8>>).

join([], _Sep) -> <<>>;
join([H | T], Sep) -> lists:foldl(fun(X, Acc) -> <<Acc/binary, Sep/binary, X/binary>> end, H, T).

yes_no(true) -> "yes";
yes_no(false) -> "no".
on_off(true) -> "on";
on_off(false) -> "off".

%% left-aligned columns separated by two spaces
columns(Rows) ->
  Widths = lists:foldl(fun(Row, W) -> [max(string:length(C), X) || {C, X} <- lists:zip(Row, W)] end,
                       [0 || _ <- hd(Rows)], Rows),
  [["  ", string:trim(lists:join("  ", [string:pad(C, X) || {C, X} <- lists:zip(Row, Widths)]), trailing),
    "\n"] || Row <- Rows].
