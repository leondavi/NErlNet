%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc FedProx anchor of a federated client worker. The proximal term
%%% mu/2 ||w - w_global||^2 must pull towards the global model the client
%%% received, also when the client keeps local work on top of it
%%% (participation.unselected rebase, on_wait continue: w = global + progress).
%%% The libtorch worker takes the anchor from its last set_weights, so after a
%%% rebase the worker sets the anchor to the received global model
%%% (set_fedprox_anchor_nif); a plain global model needs no extra call.
%%%
%%% This module is the worker backend: nerlFedMockBackend plus the anchor
%%% semantics of the libtorch worker (set_weights_nif sets the anchor too).
%%% @end
%%%-------------------------------------------------------------------
-module(fedProxAnchor_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3, set_fedprox_anchor_nif/3]).

-define(CTRL, fedprox_anchor_tests_ctrl).
-define(SID, 3).

%%% ---- backend ------------------------------------------------------------------

new_nerlworker_nif(ModelId, Type, Args, TrainParams) -> nerlFedMockBackend:new_nerlworker_nif(ModelId, Type, Args, TrainParams).
start_train_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_train_negotiator(ModelId, WorkerPid).
start_predict_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_predict_negotiator(ModelId, WorkerPid).
stop_train_negotiator() -> nerlFedMockBackend:stop_train_negotiator().
stop_predict_negotiator() -> nerlFedMockBackend:stop_predict_negotiator().
call_to_train(ModelId, Tensor, BatchID, SourceName) -> nerlFedMockBackend:call_to_train(ModelId, Tensor, BatchID, SourceName).
call_to_predict(ModelId, Tensor, BatchID, SourceName) -> nerlFedMockBackend:call_to_predict(ModelId, Tensor, BatchID, SourceName).
get_weights_nif(ModelId) -> nerlFedMockBackend:get_weights_nif(ModelId).

%% like libtorch: set_weights is also the FedProx anchor
set_weights_nif(ModelId, Bin, Type) ->
  record(set_weights, {Bin, Type}),
  nerlFedMockBackend:set_weights_nif(ModelId, Bin, Type).

set_fedprox_anchor_nif(_ModelId, Bin, Type) ->
  record(set_fedprox_anchor, {Bin, Type}),
  ok.

record(Call, Weights) ->
  ets:insert(?CTRL, {anchor, nerlFedTensor:to_list(Weights)}),
  ets:insert(?CTRL, {calls, ets:lookup_element(?CTRL, calls, 2) ++ [Call]}).

anchor() -> ets:lookup_element(?CTRL, anchor, 2).
calls() -> ets:lookup_element(?CTRL, calls, 2).

%%% ---- fixture ------------------------------------------------------------------

setup() ->
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{anchor, none}, {calls, []}]),
                  Parent ! ready,
                  receive stop -> ok end
                end),
  receive ready -> ok end,
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start(),
  Owner.

cleanup(Owner) ->
  Owner ! stop,
  nerlFedTensor:set_backend(auto).

anchor_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   [{timeout, 30, {"rebase: the anchor is the received global model", fun() -> run(fedprox, rebase) end}},
    {timeout, 30, {"plain global model: anchored by set_weights", fun() -> run(fedprox, train) end}},
    {timeout, 30, {"no FedProx: no anchor call", fun() -> run(fedavg, rebase) end}}]}.

collab(Strategy, Unselected) ->
  Entry = #{<<"name">> => <<"fedA">>, <<"token">> => <<"tok">>,
            <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>, <<"w2">>]},
            <<"round">> => #{<<"local_steps">> => 2, <<"buffer_batches">> => 16},
            <<"participation">> => #{<<"fraction">> => 0.5, <<"deadline_ms">> => 0,
                                     <<"unselected">> => atom_to_binary(Unselected)}},
  Entry1 = case Strategy of
             fedprox -> Entry#{<<"strategy">> => #{<<"name">> => <<"fedprox">>, <<"params">> => #{<<"mu">> => 0.1}}};
             fedavg -> Entry
           end,
  [C] = nerlFedConfig:parse_collaborations([Entry1], #{}),
  C.

worker_args(ModelId) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, ?MODULE},
   "0", "none", "none", #{"init" => [5.0, 5.0], "target" => [1.0, 2.0]}}.

t(L) -> nerlFedTensor:from_list(L, float).

wait_state(Pid, Expected, 0) -> ?assertEqual(Expected, element(1, sys:get_state(Pid)));
wait_state(Pid, Expected, N) ->
  case element(1, sys:get_state(Pid)) of
    Expected -> ok;
    _ -> timer:sleep(10), wait_state(Pid, Expected, N - 1)
  end.
batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.

%% joined (global [0, 0]), not sampled: two batches trained, then the global
%% model [10, 10] of round 0 arrives
run(Strategy, Unselected) ->
  ets:insert(?CTRL, [{anchor, none}, {calls, []}]),
  Collab = collab(Strategy, Unselected),
  ModelId = erlang:unique_integer([positive]),
  Stats = stats:generate_workers_stats_ets(),
  W = workerGeneric:start_link({w1, worker_args(ModelId), fun workerFederatedClient:controller/2,
                                {client, #{server => ws}, Collab, w1}, self(), Stats, self()}),
  unlink(W),
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, {start_stream, s1}),
  ?assertEqual(fl_sync, element(1, sys:get_state(W))),
  Cfg = maps:merge(nerlFedConfig:client_cfg(Collab), #{round => 0, version => 0}),
  gen_statem:cast(W, {fl, {?FL_JOIN_ACK, "tok", ws, ?SID, 0, {full, t([0.0, 0.0])}, Cfg}}),
  ?assertEqual(train, element(1, sys:get_state(W))),
  gen_statem:cast(W, batch(0)),
  gen_statem:cast(W, batch(1)),
  wait_state(W, train, 100),
  ets:insert(?CTRL, [{anchor, none}, {calls, []}]),
  gen_statem:cast(W, {fl, {?FL_GLOBAL, ?SID, 0, 1, {full, t([10.0, 10.0])}}}),
  _ = sys:get_state(W),
  Model = nerlFedTensor:to_list(nerlFedMockNif:get_weights_nif(ModelId)),
  case {Strategy, Unselected} of
    {fedprox, rebase} ->
      ?assertNotEqual([10.0, 10.0], Model),            % the local work is kept on top of the global
      ?assertEqual([10.0, 10.0], anchor()),
      ?assertEqual([set_weights, set_fedprox_anchor], calls());
    {fedprox, train} ->
      ?assertEqual([10.0, 10.0], Model),
      ?assertEqual([10.0, 10.0], anchor()),
      ?assertEqual([set_weights], calls());
    {fedavg, rebase} ->
      ?assertEqual([set_weights], calls())
  end,
  gen_statem:stop(W).
