%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the gossip metrics and of the final consensus
%%% (topology.final_consensus "average"):
%%%   * consensus_rounds/3: the smallest R with ||(W - J/n)^R||_F < tol
%%%   * every asynchronous mix is reported (neighbours mixed, silent ones,
%%%     consensus distance ||x_i - mean_j x_j||)
%%%   * real workers on a ring end the phase with the same model, close to the
%%%     average of the peers' models, also peers without data; peers with data
%%%     hold a virtual stream on their client until the consensus ends
%%%   * a neighbour that never answers is mixed without after the timeout
%%%   * the configuration: defaults, accepted values, errors (golden vectors
%%%     shared with src_py/apiServer/collaboration_params.py)
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedGossipConsensus_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(QUIET_MS, 40).
-define(DEADLINE_MS, 20000).

t(L) -> nerlFedTensor:from_list(L, float).

gossip(Peers, Topology) ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"gcons">>, <<"paradigm">> => <<"gossip">>,
             <<"roles">> => #{<<"peers">> => [atom_to_binary(P) || P <- Peers]},
             <<"topology">> => Topology}], #{}),
  C.

consensus_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start() end,
   fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun rounds_full_graph/0, fun rounds_ring_minimal/0, fun rounds_capped/0, fun distance/0,
    fun mix_reports/0, fun config_defaults/0, fun config_golden/0,
    {timeout, 60, fun ring_reaches_consensus/0},
    {timeout, 60, fun silent_neighbour_times_out/0},
    {timeout, 60, fun late_peer_adopts_and_reports/0},
    {timeout, 60, fun no_consensus_by_default/0}]}.

%%% ---- rounds and distance -----------------------------------------------------

%% full graph: Metropolis weights 1/n everywhere, one round is the exact average
rounds_full_graph() ->
  C = gossip([a, b, c, d], #{<<"graph">> => <<"full">>}),
  ?assertEqual(1, nerlFedPeer:consensus_rounds(C, 1.0e-3, 100)).

%% ring of 6: R is minimal (the norm at R - 1 is still >= tol)
rounds_ring_minimal() ->
  Peers = [a, b, c, d, e, f],
  C = gossip(Peers, #{<<"graph">> => <<"ring">>}),
  Tol = 1.0e-3,
  R = nerlFedPeer:consensus_rounds(C, Tol, 1000),
  M = [[maps:get(J, nerlFedConfig:metropolis_weights(I, C), 0.0) - 1 / 6 || J <- Peers] || I <- Peers],
  Norm = fun(K) -> frob(power(M, K)) end,
  ?assert(Norm(R) < Tol),
  ?assert(Norm(R - 1) >= Tol),
  ?assert(R > 1).

rounds_capped() ->
  C = gossip([a, b, c, d, e, f, g, h], #{<<"graph">> => <<"ring">>}),
  ?assertEqual(3, nerlFedPeer:consensus_rounds(C, 1.0e-6, 3)).

power(M, 1) -> M;
power(M, K) -> mul(M, power(M, K - 1)).
mul(A, B) ->
  Bt = [[lists:nth(J, Row) || Row <- B] || J <- lists:seq(1, length(B))],
  [[lists:sum([X * Y || {X, Y} <- lists:zip(Row, Col)]) || Col <- Bt] || Row <- A].
frob(M) -> math:sqrt(lists:sum([X * X || Row <- M, X <- Row])).

distance() ->
  ?assertEqual(null, nerlFedPeer:consensus_distance(t([1.0, 2.0]), [])),
  %% mean of the neighbours [2, 2] -> ||[0, 2] - [2, 2]|| = 2
  ?assert(abs(nerlFedPeer:consensus_distance(t([0.0, 2.0]), [t([1.0, 1.0]), t([3.0, 3.0])]) - 2.0) < 1.0e-6).

%%% ---- per mix reports ---------------------------------------------------------

flush_reports() ->
  receive
    {'$gen_cast', {fl_gossip_report, R}} -> [R | flush_reports()];
    {'$gen_cast', _} -> flush_reports()
  after 0 -> []
  end.

mix_reports() ->
  _ = flush_reports(),
  nerlFedMockNif:new_model(mr_model, [0.0, 2.0]),
  Ets = ets:new(mix_report_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, p1}, {nif_module, nerlFedMockNif}, {model_id, mr_model},
                   {worker_stats_ets, ets:new(mix_report_stats, [set, public])}, {active_streams, []}]),
  C = gossip([p1, p2, p3], #{<<"graph">> => <<"full">>, <<"mix_every_steps">> => 1}),
  {peer, Info, C} = nerlFedConfig:role_of(p1, [C]),
  erase(nerl_fed_peer_shape),
  ok = nerlFedPeer:controller(init, {Ets, {peer, Info, C, p1}}),
  ok = nerlFedPeer:controller(fl, {Ets, {fl_gossip, maps:get(token, C), p2, 1, {full, t([2.0, 2.0])}}}),
  train = nerlFedPeer:controller(post_train, {Ets, undefined}),
  [R1] = flush_reports(),
  ?assertMatch(#{kind := mix, peer := p1, step := 1, mix := 1, mixed := [p2], silent := [p3], num_mixed := 1,
                 neighbours := [p2, p3], final_consensus := none}, R1),
  ?assert(abs(maps:get(consensus_distance, R1) - 2.0) < 1.0e-6),
  _ = jsx:encode(R1),
  %% nothing received: reported with a null distance
  train = nerlFedPeer:controller(post_train, {Ets, undefined}),
  [R2] = flush_reports(),
  ?assertMatch(#{mix := 2, mixed := [], silent := [p2, p3], consensus_distance := null}, R2),
  erase(nerl_fed_peer), erase(nerl_fed_peer_shape),
  ets:delete(Ets).

%%% ---- configuration -----------------------------------------------------------

config_defaults() ->
  #{topology := T} = gossip([a, b, c], #{}),
  ?assertMatch(#{final_consensus := none, consensus_tol := 0.001, consensus_max_rounds := 100,
                 consensus_timeout_ms := 60000}, T).

%% shared with test_collaboration_params.py: same accepted values and messages
config_golden() ->
  Root = filename:dirname(filename:dirname(filename:dirname(filename:dirname(filename:absname(?FILE))))),
  {ok, Bin} = file:read_file(filename:join(Root, "src_erl/NerlnetApp/test/data/collab/consensus_golden.json")),
  #{<<"cases">> := Cases} = jsx:decode(Bin, [return_maps]),
  ?assert(length(Cases) > 5),
  lists:foreach(fun golden_case/1, Cases).

golden_case(Case = #{<<"topology">> := Topo}) ->
  Peers = [atom_to_binary(P) || P <- [p1, p2, p3, p4]],
  Entry = #{<<"name">> => <<"gc">>, <<"paradigm">> => <<"gossip">>, <<"roles">> => #{<<"peers">> => Peers},
            <<"topology">> => Topo},
  Result = try nerlFedConfig:parse_collaborations([Entry], #{}) of
             [C] -> {ok, C}
           catch throw:{nerlfed_config_error, E} -> {error, iolist_to_binary(E)}
           end,
  case {maps:get(<<"error">>, Case), Result} of
    {null, {ok, #{topology := T}}} ->
      [?assertEqual({K, V}, {K, json_value(maps:get(binary_to_atom(K), T))})
       || {K, V} <- maps:to_list(maps:get(<<"normalized">>, Case, #{}))];
    {Expected, {error, Msg}} when is_binary(Expected) ->
      ?assertEqual({Topo, <<"collaboration gc: ", Expected/binary>>}, {Topo, Msg});
    {Expected, Other} -> ?assertEqual({Topo, Expected}, {Topo, Other})
  end.

json_value(V) when is_atom(V) -> atom_to_binary(V);
json_value(V) -> V.

%%% ---- workers -----------------------------------------------------------------

worker_args(ModelId, Init) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, nerlFedMockBackend},
   "0", "none", "none", #{"init" => Init, "target" => Init}}.   % training keeps the model

%% workers of a gossip collaboration; Models = #{Peer => Init}
start_peers(C, Models) ->
  maps:from_list(
    [begin
       ModelId = list_to_atom("gc_" ++ atom_to_list(P)),
       Stats = stats:generate_workers_stats_ets(),
       {peer, Info, C} = nerlFedConfig:role_of(P, [C]),
       Pid = workerGeneric:start_link({P, worker_args(ModelId, Init), fun nerlFedPeer:controller/2,
                                       {peer, Info, C, P}, self(), Stats, self()}),
       {P, {Pid, ModelId}}
     end || {P, Init} <- maps:to_list(Models)]).

%% routes fl messages between the workers (a target that is not running drops them)
%% and collects the client casts; Acc = #{reports, streams}
pump(Workers, Acc) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, _From, To, {msg_with_event, fl, Msg}}} ->
      [gen_statem:cast(Pid, {fl, Msg}) || T <- lists:flatten([To]), {ok, {Pid, _}} <- [maps:find(T, Workers)]],
      pump(Workers, Acc);
    {'$gen_cast', {fl_gossip_report, R}} -> pump(Workers, Acc#{reports => [R | maps:get(reports, Acc)]});
    {'$gen_cast', {start_stream, {worker, W, Target}}} -> pump(Workers, Acc#{streams => [{start, W, Target} | maps:get(streams, Acc)]});
    {'$gen_cast', {stream_ended, {W, Target = {collaboration, _}}}} ->
      pump(Workers, Acc#{streams => [{ended, W, Target} | maps:get(streams, Acc)]});
    {'$gen_cast', _Other} -> pump(Workers, Acc)
  after ?QUIET_MS -> Acc
  end.

pump_until(Workers, Acc, Cond) -> pump_until(Workers, Acc, Cond, erlang:monotonic_time(millisecond) + ?DEADLINE_MS).
pump_until(Workers, Acc0, Cond, Deadline) ->
  Acc = pump(Workers, Acc0),
  case Cond(Acc) of
    true -> Acc;
    false ->
      case erlang:monotonic_time(millisecond) >= Deadline of
        true -> error({condition_not_reached, Acc});
        false -> pump_until(Workers, Acc, Cond, Deadline)
      end
  end.

batch(Src, I) -> {sample, Src, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
state(Pid) -> element(1, sys:get_state(Pid)).
until_state(Pid, State) ->
  case state(Pid) of
    State -> ok;
    _ -> timer:sleep(5), until_state(Pid, State)
  end.
finals(#{reports := Rs}) -> [R || R = #{kind := final} <- Rs].

%% data on p1 and p3 only: p2 and p4 join when the consensus reaches them; all
%% four end with the leader's model, close to the average [2, 3]
ring_reaches_consensus() ->
  _ = flush_reports(),
  C = gossip([p1, p2, p3, p4], #{<<"graph">> => <<"ring">>, <<"mix_every_steps">> => 1000,
                                  <<"final_consensus">> => <<"average">>, <<"consensus_tol">> => 0.0001}),
  Inits = #{p1 => [0.0, 0.0], p2 => [4.0, 0.0], p3 => [0.0, 8.0], p4 => [4.0, 4.0]},
  Workers = start_peers(C, Inits),
  Pids = [Pid || {Pid, _} <- maps:values(Workers)],
  [gen_statem:cast(Pid, {training}) || Pid <- Pids],
  {P1, _} = maps:get(p1, Workers),
  {P3, _} = maps:get(p3, Workers),
  [begin gen_statem:cast(P, {start_stream, S}), gen_statem:cast(P, batch(S, 0)), gen_statem:cast(P, batch(S, 1)),
         gen_statem:cast(P, {end_stream, S}) end || {P, S} <- [{P1, s1}, {P3, s3}]],
  Acc = pump_until(Workers, #{reports => [], streams => []}, fun(A) -> length(finals(A)) =:= 4 end),
  Models = [nerlFedMockNif:values(Id) || {_, Id} <- maps:values(Workers)],
  [First | _] = Models,
  ?assertEqual(lists:duplicate(4, First), Models),                         % identical models
  [?assert(abs(X - A) < 0.01) || {X, A} <- lists:zip(First, [2.0, 3.0])],    % the average
  ?assertEqual(lists:duplicate(4, true), [maps:get(agreed, R) || R <- finals(Acc)]),
  ?assertEqual(lists:duplicate(4, {false, 0}), [{maps:get(late, R), maps:get(late_batches, R)} || R <- finals(Acc)]),
  [?assertNot(maps:is_key(silent, R)) || R <- finals(Acc)],
  Rounds = nerlFedPeer:consensus_rounds(C, 0.0001, 100),
  ?assertEqual(4 * Rounds, length([R || R = #{kind := consensus} <- maps:get(reports, Acc)])),
  %% the consensus distance shrinks round after round
  [D1, DLast] = [maps:get(consensus_distance, R) || R = #{kind := consensus, peer := p1, round := K} <- lists:reverse(maps:get(reports, Acc)),
                                                    K =:= 1 orelse K =:= Rounds],
  ?assert(DLast < D1 / 100),
  %% the peers with data held a virtual stream until the end of the consensus
  Streams = lists:reverse(maps:get(streams, Acc)),
  ?assertEqual(lists:sort([{start, p1}, {start, p3}, {ended, p1}, {ended, p3}]), lists:sort([{E, W} || {E, W, _} <- Streams])),
  [?assertEqual(train, state(Pid)) || Pid <- Pids],
  [gen_statem:cast(Pid, {idle}) || Pid <- Pids],
  _ = pump(Workers, Acc),
  [unlink(Pid) || Pid <- Pids], [exit(Pid, shutdown) || Pid <- Pids].

%% p3 is not running: p1 and p2 mix without it after the timeout and still agree
silent_neighbour_times_out() ->
  _ = flush_reports(),
  C = gossip([p1, p2, p3], #{<<"graph">> => <<"ring">>, <<"mix_every_steps">> => 1000,
                              <<"final_consensus">> => <<"average">>, <<"consensus_timeout_ms">> => 200,
                              <<"consensus_max_rounds">> => 3}),
  Workers = start_peers(C, #{p1 => [0.0, 0.0], p2 => [6.0, 6.0]}),
  Pids = [Pid || {Pid, _} <- maps:values(Workers)],
  [gen_statem:cast(Pid, {training}) || Pid <- Pids],
  {P2, _} = maps:get(p2, Workers),
  [gen_statem:cast(P2, E) || E <- [{start_stream, s2}, batch(s2, 0), {end_stream, s2}]],
  Acc = pump_until(Workers, #{reports => [], streams => []}, fun(A) -> length(finals(A)) =:= 2 end),
  [V1, V2] = [nerlFedMockNif:values(maps:get(P, #{p1 => gc_p1, p2 => gc_p2})) || P <- [p1, p2]],
  ?assertEqual(V1, V2),
  ?assert(lists:all(fun(R) -> maps:get(agreed, R) andalso maps:get(timeouts, R) >= 1 end, finals(Acc))),
  ?assertEqual(train, state(P2)),
  [gen_statem:cast(Pid, {idle}) || Pid <- Pids],
  _ = pump(Workers, Acc),
  [unlink(Pid) || Pid <- Pids], [exit(Pid, shutdown) || Pid <- Pids].

%% p3's data ends after p1, p2 and p4 finished the consensus without it (timeout):
%% p3 adopts the leader's model too (identical models) and its final record says it
%% was late, with the 2 batches it trained after the leader's model arrived
late_peer_adopts_and_reports() ->
  _ = flush_reports(),
  C = gossip([p1, p2, p3, p4], #{<<"graph">> => <<"ring">>, <<"mix_every_steps">> => 1000,
                                  <<"final_consensus">> => <<"average">>, <<"consensus_timeout_ms">> => 200,
                                  <<"consensus_max_rounds">> => 3}),
  Workers = start_peers(C, #{p1 => [0.0, 0.0], p2 => [4.0, 0.0], p3 => [0.0, 8.0], p4 => [4.0, 4.0]}),
  Pids = [Pid || {Pid, _} <- maps:values(Workers)],
  [gen_statem:cast(Pid, {training}) || Pid <- Pids],
  Pid = fun(P) -> element(1, maps:get(P, Workers)) end,
  gen_statem:cast(Pid(p3), {start_stream, s3}),                     % p3 keeps its stream open
  [[gen_statem:cast(Pid(P), E) || E <- [{start_stream, S}, batch(S, 0), {end_stream, S}]]
   || {P, S} <- [{p1, s1}, {p2, s2}, {p4, s4}]],
  Acc1 = pump_until(Workers, #{reports => [], streams => []}, fun(A) -> length(finals(A)) =:= 3 end),
  %% one batch at a time (a batch that arrives while one trains is dropped without flow control)
  [begin gen_statem:cast(Pid(p3), batch(s3, I)), until_state(Pid(p3), train) end || I <- [0, 1]],
  gen_statem:cast(Pid(p3), {end_stream, s3}),
  Acc = pump_until(Workers, Acc1, fun(A) -> length(finals(A)) =:= 4 end),
  Finals = maps:from_list([{maps:get(peer, R), R} || R <- finals(Acc)]),
  ?assertMatch(#{agreed := true, late := true, late_batches := 2}, maps:get(p3, Finals)),
  [?assertMatch(#{agreed := true, late := false, late_batches := 0}, maps:get(P, Finals)) || P <- [p1, p2, p4]],
  Models = [nerlFedMockNif:values(list_to_atom("gc_" ++ atom_to_list(P))) || P <- [p1, p2, p3, p4]],
  ?assertEqual(lists:duplicate(4, hd(Models)), Models),
  [?assertEqual(train, state(P)) || P <- Pids],
  [gen_statem:cast(P, {idle}) || P <- Pids],
  _ = pump(Workers, Acc),
  [unlink(P) || P <- Pids], [exit(P, shutdown) || P <- Pids].

%% without final_consensus nothing changes: no virtual stream, no consensus message
no_consensus_by_default() ->
  _ = flush_reports(),
  C = gossip([p1, p2], #{<<"graph">> => <<"ring">>, <<"mix_every_steps">> => 1000}),
  Workers = start_peers(C, #{p1 => [0.0, 0.0], p2 => [6.0, 6.0]}),
  {P1, _} = maps:get(p1, Workers),
  gen_statem:cast(P1, {training}),
  [gen_statem:cast(P1, E) || E <- [{start_stream, s1}, batch(s1, 0), {end_stream, s1}]],
  Acc = pump(Workers, #{reports => [], streams => []}),
  ?assertEqual([], maps:get(streams, Acc)),
  ?assertEqual([], maps:get(reports, Acc)),
  ?assertEqual([0.0, 0.0], nerlFedMockNif:values(gc_p1)),
  ?assertEqual(train, state(P1)),
  Pids = [Pid || {Pid, _} <- maps:values(Workers)],
  [unlink(Pid) || Pid <- Pids], [exit(Pid, shutdown) || Pid <- Pids].
