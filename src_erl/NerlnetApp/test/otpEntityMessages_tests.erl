%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Entities keep running on messages they do not expect: a stray
%%% process message (info) or call is logged, never a crash (entities are
%%% temporary children: a crash ends the experiment), and a gen_server:call
%%% is always answered (a caller never hangs until its timeout).
%%% A clientsPhaseUpdate with an unknown phase changes nothing: the main
%%% server keeps accepting startCasting. Every route of a client listener
%%% has a handler action (no route that always answers 400).
%%% @end
%%%-------------------------------------------------------------------
-module(otpEntityMessages_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

graph() ->
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {otpR1, 2}, {otpC1, 3}, {otpS1, 4}, {apiServer, 9}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{mainServer, otpR1}, {otpR1, otpC1}, {otpR1, otpS1}, {otpR1, apiServer}]],
  G.

setup() ->
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, none),
  graph().

cleanup(G) ->
  nerlTransport:reset(),
  digraph:delete(G),
  logger:set_primary_config(level, notice).

source_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun(G) -> [{timeout, 30, fun() -> source_stray(G) end}] end}.

main_server_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun(G) -> [{timeout, 30, fun() -> main_server_call(G) end},
              {timeout, 30, fun() -> main_server_bad_phase(G) end}] end}.

source_stray(G) ->
  Pid = sourceStatem:start_link({otpS1, #{}, G, 0, 1, 10.0, 1, "0", ""}),
  unlink(Pid),
  Ref = monitor(process, Pid),
  Pid ! unexpected_info,                                   % idle: info
  _ = sys:get_state(Pid),
  ?assert(is_process_alive(Pid)),
  ?assertMatch({error, _}, catch gen_statem:call(Pid, unknown_request, 2000)), % idle: unknown call
  ?assert(is_process_alive(Pid)),
  receive {'DOWN', Ref, process, Pid, _} -> ok after 0 -> ok end,
  catch gen_statem:stop(Pid).

main_server_call(G) ->
  Pid = mainGenserver:start_link({mainServer, [otpC1], 1, #{}, G, dev}),
  unlink(Pid),
  Result = (catch gen_server:call(Pid, unknown_request, 2000)),
  catch gen_server:stop(Pid),
  ?assertNotMatch({'EXIT', {timeout, _}}, Result).

%% sourcesCastingList after startCasting: casting only when the main server accepted it
main_server_bad_phase(G) ->
  Pid = mainGenserver:start_link({mainServer, [otpC1], 1, #{}, G, dev}),
  unlink(Pid),
  gen_server:cast(Pid, {clientsPhaseUpdate, <<"noSuchPhase">>}),
  gen_server:cast(Pid, {startCasting, <<"otpS1">>}),
  State = sys:get_state(Pid),
  catch gen_server:stop(Pid),
  %% #main_genserver_state{state = casting, sourcesCastingList = [otpS1]}
  ?assertEqual(casting, element(3, State)),
  ?assertEqual([otpS1], element(7, State)).

%% each client route reaches an action of clientStateHandler:dispatch/3
client_routes_dispatch_test() ->
  Routes = [R || R = {_Path, clientStateHandler, _} <- nerlnetDeploy:client_routes(self())],
  ?assert(length(Routes) > 0),
  Unsupported = [Path || {Path, clientStateHandler, [Action, _Pid]} <- Routes,
                         {error, {unsupported_action, _}} <- [clientStateHandler:dispatch(Action, term_to_binary(x), [self()])]],
  flush_casts(),
  ?assertEqual([], Unsupported).

flush_casts() -> receive {'$gen_cast', _} -> flush_casts() after 0 -> ok end.
