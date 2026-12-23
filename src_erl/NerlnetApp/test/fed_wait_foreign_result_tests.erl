%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A worker in wait (a batch is in the backend) leaves wait only with
%%% the result of that batch:
%%%   * a post_train_update event (any worker can send one through w2wCom)
%%%     is not the end of the batch: handled at the batch boundary,
%%%   * a loss / predictRes of another batch (source, BatchID) is counted as
%%%     a late result and discarded, not reported as the current batch.
%%% Otherwise the worker hands the next batch to a busy backend and the real
%%% result is discarded as late (its loss never reaches the client).
%%%
%%% This module is also the worker backend (nerlFedMockBackend that can hang).
%%% @end
%%%-------------------------------------------------------------------
-module(fed_wait_foreign_result_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3]).

-define(CTRL, fed_wait_foreign_ctrl).

new_nerlworker_nif(A, B, C, D) -> nerlFedMockBackend:new_nerlworker_nif(A, B, C, D).
start_train_negotiator(A, B) -> nerlFedMockBackend:start_train_negotiator(A, B).
start_predict_negotiator(A, B) -> nerlFedMockBackend:start_predict_negotiator(A, B).
stop_train_negotiator() -> ok.
stop_predict_negotiator() -> ok.
get_weights_nif(M) -> nerlFedMockBackend:get_weights_nif(M).
set_weights_nif(M, Bin, Type) -> nerlFedMockBackend:set_weights_nif(M, Bin, Type).
call_to_train(M, T, B, S) -> backend(fun() -> nerlFedMockBackend:call_to_train(M, T, B, S) end).
call_to_predict(M, T, B, S) -> backend(fun() -> nerlFedMockBackend:call_to_predict(M, T, B, S) end).

backend(Answer) ->
  ets:update_counter(?CTRL, calls, 1),
  case ets:lookup_element(?CTRL, hang, 2) of
    true -> ok;
    false -> Answer()
  end.

setup() ->
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{hang, true}, {calls, 0}]),
                  Parent ! ready,
                  receive stop -> ok end
                end),
  receive ready -> ok end,
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start(),
  Owner.

cleanup(Owner) -> Owner ! stop, nerlFedTensor:set_backend(auto).

foreign_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   [{timeout, 30, fun remote_post_train_update_in_wait/0},
    {timeout, 30, fun loss_of_another_batch_in_wait/0},
    {timeout, 30, fun prediction_of_another_batch_in_wait/0}]}.

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
state(Pid) -> element(1, sys:get_state(Pid)).
loss(I) -> {loss, nerlFedTensor:from_list([0.5], float), 1.0, I, s1}.

start_worker(Name, ModelId) ->
  Stats = stats:generate_workers_stats_ets(),
  Args = {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, ?MODULE},
          "0", "none", "none", #{"init" => [0.0, 0.0], "target" => [1.0, 1.0]}},
  Pid = workerGeneric:start_link({Name, Args, fun workerNN:controller/2, none, self(), Stats, self()}),
  unlink(Pid),
  {Pid, Stats}.

%% client casts of the worker with the given tag, in order, until quiet
client_casts(Tag) ->
  receive
    {'$gen_cast', Msg} when element(1, Msg) =:= Tag -> [Msg | client_casts(Tag)];
    {'$gen_cast', _} -> client_casts(Tag)
  after 100 -> []
  end.

remote_post_train_update_in_wait() ->
  {W, _Stats} = start_worker(wf1, wf_m1),
  W2W = w2wCom:start_link({wf1, self()}),
  unlink(W2W),
  gen_server:cast(W2W, {update_gen_worker_pid, W}),
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, batch(1)),
  ?assertEqual(wait, state(W)),
  %% another worker sends a post_train_update event while batch 1 is in the backend
  {ok, post_train_update} = gen_server:call(W2W, {worker_to_worker_msg, w9, wf1, {msg_with_event, post_train_update, x}}),
  ?assertEqual(wait, state(W)),
  Calls = ets:lookup_element(?CTRL, calls, 2),
  gen_statem:cast(W, batch(2)),                 % not handed to the busy backend
  ?assertEqual(Calls, ets:lookup_element(?CTRL, calls, 2)),
  gen_statem:cast(W, loss(1)),                  % the result of batch 1 is reported
  ?assertMatch([{loss, wf1, s1, _, _, _, 1, _}], client_casts(loss)),
  ?assertEqual(train, state(W)),
  gen_server:stop(W2W),
  gen_statem:stop(W).

loss_of_another_batch_in_wait() ->
  {W, Stats} = start_worker(wf2, wf_m2),
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, batch(1)),
  gen_statem:cast(W, loss(7)),                  % not the batch in the backend
  ?assertEqual(wait, state(W)),
  ?assertEqual([], client_casts(loss)),
  ?assertEqual(1, ets:lookup_element(Stats, late_nif_results, 2)),
  gen_statem:cast(W, loss(1)),
  ?assertMatch([{loss, wf2, s1, _, _, _, 1, _}], client_casts(loss)),
  ?assertEqual(train, state(W)),
  gen_statem:stop(W).

prediction_of_another_batch_in_wait() ->
  {W, Stats} = start_worker(wf3, wf_m3),
  gen_statem:cast(W, {predict}),
  gen_statem:cast(W, batch(1)),
  {Bin, Type} = nerlFedTensor:from_list([0.1, 0.9], float),
  gen_statem:cast(W, {predictRes, Bin, Type, 1.0, 5, s1}),
  ?assertEqual(wait, state(W)),
  ?assertEqual([], client_casts(predictRes)),
  ?assertEqual(1, ets:lookup_element(Stats, late_nif_results, 2)),
  gen_statem:cast(W, {predictRes, Bin, Type, 1.0, 1, s1}),
  ?assertMatch([{predictRes, wf3, s1, _, _, _, 1, _}], client_casts(predictRes)),
  ?assertEqual(predict, state(W)),
  gen_statem:stop(W).
