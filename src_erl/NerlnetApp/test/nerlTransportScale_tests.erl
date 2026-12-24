%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Transport scalability: per-message state kept off shared tables,
%%% per-router failover rows, linksProperties outside the config row, idle
%%% link senders hibernating.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTransportScale_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-export([dispatch/3]).

-define(T, nerlRouterPolicies_tests).

transport_scale_test_() ->
  {setup, fun nerlTransport_tests:setup/0, fun nerlTransport_tests:cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, T} || T <- [
          {"frame message ids are unique across concurrent senders", fun concurrent_msg_ids/0},
          {"fast path deliveries count without the transport table, reset clears them", fun fast_path_counter/0},
          {"failover rows per router hold the alternates and static routes of the tables", fun detour_rows/0},
          {"a detour does not copy the routing tables", fun detour_without_tables_copy/0},
          {"forwarding paths follow the route cache", fun forwarding_path_route_cache/0},
          {"linksProperties are not part of the config row", fun links_properties_row/0},
          {"an idle link sender hibernates", fun idle_link_hibernates/0},
          {"an idle frame deliverer releases the messages it delivered", fun idle_deliverer_releases/0}]]}
   end}.

frame_settings() -> #{<<"transport">> => #{<<"wire">> => <<"frame">>}}.

%% bug: one counter row of a read_concurrency table serialized every sender
concurrent_msg_ids() ->
  ?T:configure(frame_settings(), #{}),
  Self = self(),
  N = 8, K = 2000,
  Pids = [spawn_link(fun() ->
                         Ids = [Id || _ <- lists:seq(1, K),
                                      #link_item{frame = #nerl_frame{msg_id = Id}} <- [nerlTransport:frame_item(?CLASS_DATA, "batch", <<"s">>, [d], x)]],
                         Self ! {ids, self(), Ids}
                     end) || _ <- lists:seq(1, N)],
  All = lists:append([receive {ids, P, Ids} -> Ids end || P <- Pids]),
  ?assertEqual(N * K, length(All)),
  ?assertEqual(N * K, length(lists:usort(All))),
  ?assertEqual([], ets:lookup(?TRANSPORT_ETS, msg_id)).

fast_path_counter() ->
  ?T:configure(#{<<"transport">> => #{<<"wire">> => <<"frame">>, <<"localFastPath">> => true}}, #{}),
  _ = nerlFrameHandler:route([{"/batch", ?T, [batch, self()]}]), % registers the actions of this process
  ok = nerlLocalRegistry:bind(kfast, self()),
  F0 = maps:get(?STAT_FAST_PATH, nerlTransport:counters(), 0),
  ?assert(nerlTransport:local_deliver(kfast, "batch", fun() -> term_to_binary(one) end)),
  ?assert(nerlTransport:local_deliver(kfast, "batch", fun() -> term_to_binary(two) end)),
  ?assertEqual(F0 + 2, maps:get(?STAT_FAST_PATH, nerlTransport:counters())),
  ?assertEqual([], ets:lookup(?TRANSPORT_ETS, {counter, ?STAT_FAST_PATH})),
  nerlTransport:reset(),
  ?assertEqual(0, maps:get(?STAT_FAST_PATH, nerlTransport:counters(), 0)),
  nerlTransport_tests:flush().

%% ring r1..r4 with one leaf per router, failover on every router
ring() ->
  Rs = [r1, r2, r3, r4],
  Pairs = [{r1, r2}, {r2, r3}, {r3, r4}, {r4, r1}] ++ [{R, list_to_atom(atom_to_list(R) ++ "_e")} || R <- Rs],
  G = ?T:topology(Pairs, #{}),
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => <<"0">>, <<"failover">> => <<"true">>} || R <- Rs]},
  Conn = #{<<"routing">> => #{<<"staticRoutes">> => #{<<"r1">> => #{<<"r3_e">> => <<"r2">>}}}},
  {ok, Tables, _, _} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC, conn => Conn}),
  {G, Tables}.

detour_rows() ->
  {G, Tables} = ring(),
  ?T:configure(frame_settings(), #{graph => G, routing => Tables}),
  #{alternates := Alt, static := Static} = Tables,
  [?assertEqual(#{alternates => maps:get(R, Alt), static => maps:get(R, Static, #{})}, nerlTransport:detour_tables(R))
   || R <- [r1, r2, r3, r4]],
  ?assertEqual(#{r3_e => r2}, maps:get(static, nerlTransport:detour_tables(r1))),
  ?assertEqual(#{alternates => #{}, static => #{}}, nerlTransport:detour_tables(r1_e)), % not a router
  nerlTransport:reset(),
  ?assertEqual(undefined, nerlTransport:detour_tables(r1)),
  ?assertEqual([], ets:match_object(?TRANSPORT_ETS, {{detour_tables, '_'}, '_'})),
  digraph:delete(G).

%% bug: every detoured frame copied the whole routing tables out of ETS. The
%% shim detours through detour_tables/1; with the full tables row removed a
%% detour still finds its alternate.
detour_without_tables_copy() ->
  {G, Tables} = ring(),
  ?T:configure(frame_settings(), #{graph => G, routing => Tables}),
  #{alternates := AltMap, static := Static} = Tables,
  [{Router, Dest} | _] = [{R, D} || {R, A} <- lists:sort(maps:to_list(AltMap)), D <- lists:sort(maps:keys(A)),
                                    not maps:is_key(D, maps:get(R, Static, #{}))],
  ets:delete(?TRANSPORT_ETS, routing_tables), % a detour must not need the whole tables
  F = nerlFrame:new(?CLASS_FL, 1, <<"pass">>, <<"x">>, [Dest], term_to_binary(p)),
  Item = #link_item{kind = frame, class = ?CLASS_FL, dests = [atom_to_binary(Dest)], bytes = 8,
                    frame = F, header = nerlFrame:encode_header(F)},
  ?assertEqual({[], 1}, nerlDetour:detour(Router, [Item])), % queued on the link to its alternate
  nerlTransport:reset(),
  digraph:delete(G).

forwarding_path_route_cache() ->
  {G, Tables} = ring(),
  ?T:configure(frame_settings(), #{graph => G, routing => Tables}),
  Vs = digraph:vertices(G),
  [?assertEqual(nerlRouting:path(Tables, From, To), nerlTransport:forwarding_path(From, To)) || From <- Vs, To <- Vs],
  ?assertEqual([r1, r2, r3, r3_e], nerlTransport:forwarding_path(r1, r3_e)), % static route
  ?assertEqual(no_route, nerlTransport:forwarding_path(r1, nobody_at_all)),
  nerlTransport:reset(),
  digraph:delete(G).

%% config/0 is copied on every send: the parsed linksProperties live under their own key
links_properties_row() ->
  Def = nerlLinksProperties:builtin_defaults(),
  LP = maps:from_list([{default, Def} | [{{list_to_atom("a" ++ integer_to_list(I)), b}, Def#{latencyMs => 5}} || I <- lists:seq(1, 200)]]),
  ?T:configure(frame_settings(), #{links_properties => LP}),
  Cfg = nerlTransport:config(),
  ?assertNot(maps:is_key(links_properties, Cfg)),
  ?assertEqual(paths, maps:get(fast_path_lp, Cfg)),
  ?assert(erts_debug:flat_size(Cfg) < 200),
  ?assertEqual(LP, nerlTransport:links_properties()),
  ?T:configure(frame_settings(), #{links_properties => #{default => Def#{latencyMs => 1}}}),
  ?assertEqual(none, maps:get(fast_path_lp, nerlTransport:config())),
  ?T:configure(frame_settings(), #{}),
  ?assertEqual(all, maps:get(fast_path_lp, nerlTransport:config())),
  ?assertEqual(#{}, nerlTransport:links_properties()),
  nerlTransport:reset(),
  ?assertEqual(#{}, nerlTransport:links_properties()).

%% an idle link sender kept its grown heap and the binaries it referenced
idle_link_hibernates() ->
  ?T:configure(frame_settings(), #{}),
  {ok, Listen} = gen_tcp:listen(0, [binary, {active, false}]),
  {ok, Port} = inet:port(Listen),
  {ok, #link_ref{pid = Pid}} = nerlTransport:link_for({local, "127.0.0.1", Port}, nerlTransport:config()),
  ?assertMatch({memory, M} when M > 300000, process_info(Pid, memory)), % min heap (46422 words)
  timer:sleep(?LINK_HIBERNATE_AFTER_MS + 500),
  {current_function, {_, Fun, _}} = process_info(Pid, current_function),
  ?assert(lists:member(Fun, [hibernate, loop_hibernate])), % erlang:hibernate/3 or gen_server's (OTP 28)
  {memory, Idle} = process_info(Pid, memory),
  ?assert(Idle < 20000),
  ?assertMatch(#{queue_lens := [0, 0, 0, 0]}, nerlLinkSender:info(Pid)), % wakes up and answers
  gen_tcp:close(Listen),
  nerlTransport:reset().

%% bug: the frame deliverer of an entity kept the last messages it delivered
%% (their payload binaries stay referenced from its heap until a collection,
%% and an idle process is never collected): 8 MB per entity after a model
%% or a large batch
idle_deliverer_releases() ->
  ?T:configure(frame_settings(), #{}),
  {ok, Pid} = nerlLinkRegistry:deliverer(kidle),
  Big = binary:copy(<<7>>, 8 * 1024 * 1024),
  F = nerlFrame:new(?CLASS_DATA, 1, <<"batch">>, <<"s">>, [<<"kidle">>], Big),
  Ref = make_ref(),
  Pid ! {deliver, [F], kidle, #{actions => #{}, default => {?MODULE, #{}}}, {self(), Ref}},
  receive {Ref, delivered} -> ok after 5000 -> error(not_delivered) end,
  timer:sleep(?LINK_HIBERNATE_AFTER_MS + 500),
  {binary, Bins} = process_info(Pid, binary),
  ?assertEqual(0, lists:sum([Size || {_, Size, _} <- Bins])),
  nerlTransport:reset().

%% handler of the deliverer test
dispatch(_Action, _Payload, _State) -> ok.
