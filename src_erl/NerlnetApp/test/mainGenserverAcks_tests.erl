%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of a real mainGenserver (started on its own) with acks
%%% it does not wait for and result records it cannot encode:
%%%   * a clientReady / dataReady that is re-sent (control messages may be
%%%     retried by the transport) or stray is not acked to the apiServer again;
%%%   * a predictRes whose tensor is not a binary is dropped, so the linked
%%%     notifier does not crash the main server at the end of the phase.
%%% @end
%%%-------------------------------------------------------------------
-module(mainGenserverAcks_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

acks_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun(P) ->
       {inorder, [?_test(stray_client_ack(P)), ?_test(duplicate_client_ack(P)),
                  ?_test(duplicate_data_ready(P)), ?_test(bad_result_record(P))]}
   end}.

setup() ->
  application:set_env(nerlnetApp, api_notifier_budget_ms, 100), % no apiServer: the acks fall back at once
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, none),
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {r1, 2}, {c1, 3}, {s1, 4}, {apiServer, 9}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{mainServer, r1}, {r1, c1}, {r1, s1}, {r1, apiServer}]],
  Pid = mainGenserver:start_link({mainServer, [c1], 1, #{}, G, dev}),
  unlink(Pid),
  Pid.

cleanup(Pid) ->
  application:unset_env(nerlnetApp, api_notifier_budget_ms),
  catch exit(Pid, kill),
  logger:set_primary_config(level, notice).

notifier(Pid) ->
  {dictionary, D} = erlang:process_info(Pid, dictionary),
  proplists:get_value(api_notifier, D).

cast(Pid, Msg) -> gen_server:cast(Pid, Msg), _ = sys:get_state(Pid), ok.

acks_sent(Pid, Fun) ->
  Before = mainApiNotifier:next_seq(notifier(Pid)),
  Fun(),
  mainApiNotifier:next_seq(notifier(Pid)) - Before.

stray_client_ack(P) ->
  ?assertEqual(0, acks_sent(P, fun() -> cast(P, {clientAck, term_to_binary(c1)}) end)).

duplicate_client_ack(P) ->
  cast(P, {clientsPhaseUpdate, <<"training">>, #{results_format => json}}),
  ?assertEqual(1, acks_sent(P, fun() -> cast(P, {clientAck, term_to_binary(c1)}),
                                        cast(P, {clientAck, term_to_binary(c1)}) end)).

%% two sources announced, only s1 is ready (its dataReady re-sent): no update_csv_done yet
duplicate_data_ready(P) ->
  ?assertEqual(0, acks_sent(P, fun() ->
                                   cast(P, {initCSV, 0, "2", "s1", "w1", <<"training">>, "1", "float", <<>>}),
                                   cast(P, {sourceAckDataReady, term_to_binary(s1)}),
                                   cast(P, {sourceAckDataReady, term_to_binary(s1)})
                               end)).

bad_result_record(P) ->
  cast(P, {clientsPhaseUpdate, <<"prediction">>, #{results_format => json}}),
  cast(P, {predictRes, term_to_binary({c1, s1, {[1, 2, 3], float}, 1.0, "tok", 1, 2})}),
  cast(P, {clientAck, term_to_binary(c1)}), % end of the phase: the results go to the notifier
  _ = (catch mainApiNotifier:sync(notifier(P))),
  timer:sleep(200),
  ?assert(is_process_alive(P)).
