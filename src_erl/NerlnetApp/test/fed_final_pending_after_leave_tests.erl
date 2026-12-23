%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc The stream of a federated client ends while its round update is
%%% unanswered (final update pending), the server does not answer in time
%%% (sync timeout) and the phase ends: the client leaves the collaboration
%%% (pre_idle). A global model of the server that arrives after that (idle)
%%% may be applied, but must not make the client send its final update: it
%%% left, and the update would be aggregated into a round it is not part of.
%%% The test process plays the client statem and the server.
%%% @end
%%%-------------------------------------------------------------------
-module(fed_final_pending_after_leave_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"wfp">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>]},
             <<"round">> => #{<<"local_steps">> => 1},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
state(Pid) -> element(1, sys:get_state(Pid)).
t(L) -> nerlFedTensor:from_list(L, float).

%% next fl message of the worker to the server
fl_sent(Tag) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, w1, ws, {msg_with_event, fl, Msg}}} when element(1, Msg) =:= Tag -> Msg;
    {'$gen_cast', _} -> fl_sent(Tag)
  after 500 -> none
  end.

late_global_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start() end,
   fun(_) -> nerlFedTensor:set_backend(auto) end, {timeout, 30, fun late_global_after_leave/0}}.

late_global_after_leave() ->
  Args = {fp_m1, "", "", "", "", "", "", "", "", "", "", "", {backend_module, nerlFedMockBackend},
          "0", "none", "none", #{"init" => [0.0, 0.0], "target" => [1.0, 1.0]}},
  W = workerGeneric:start_link({w1, Args, fun workerFederatedClient:controller/2,
                                {client, #{server => ws}, collab(), w1}, self(), stats:generate_workers_stats_ets(), self()}),
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, {start_stream, s1}),
  {?FL_JOIN, Token, w1, _} = fl_sent(?FL_JOIN),
  gen_statem:cast(W, {fl, {?FL_JOIN_ACK, Token, ws, 5, 0, {full, t([0.0, 0.0])}, #{round => 0, version => 0}}}),
  %% the last batch and the end of the stream: update sent, final update pending
  gen_statem:cast(W, batch(1)),
  gen_statem:cast(W, {end_stream, s1}),
  {?FL_UPDATE, 5, 0, 0, w1, _, #{final := false}} = fl_sent(?FL_UPDATE),
  ?assertEqual(fl_sync, state(W)),
  %% no answer in time: the sync timeout fires (the worker's own timer message)
  {dictionary, Dict} = process_info(W, dictionary),
  Ref = proplists:get_value({nerl_fed_client_timer, sync_timeout}, Dict),
  W ! {fl_timer, sync_timeout, Ref},
  %% phase end: the client leaves
  gen_statem:cast(W, {idle}),
  {?FL_LEAVE, 5, w1, phase_end} = fl_sent(?FL_LEAVE),
  ?assertEqual(idle, state(W)),
  %% the late global model of the round
  gen_statem:cast(W, {fl, {?FL_GLOBAL, 5, 0, 1, {full, t([0.5, 0.5])}}}),
  ?assertEqual(none, fl_sent(?FL_UPDATE)),
  unlink(W),
  gen_statem:stop(W).
