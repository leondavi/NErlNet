%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the ONNX Runtime train / predict negotiators
%%% (nerlOnnxNIF): every batch handed to a negotiator must be answered with a
%%% {loss, ...} / {predictRes, ...} cast, even when the NIF raises (malformed
%%% term -> badarg, library not loaded). A negotiator that dies silently leaves
%%% the worker without results: after workerBatchTimeoutMs it enters degraded
%%% mode and drops every later batch, since the late result never comes.
%%% @end
%%%-------------------------------------------------------------------
-module(onnxNegotiator_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(TIMEOUT, 2000).

recv_cast() ->
  receive {'$gen_cast', Msg} -> Msg
  after ?TIMEOUT -> error(no_result_from_negotiator)
  end.

%% skipped when the ONNX bridge is not built (torch-only builds): the NIF
%% module fails its on_load and is unloaded
negotiator_test_() ->
  case code:ensure_loaded(nerlOnnxNIF) of
    {module, _} ->
      {timeout, 10, [fun train_raise_is_answered/0, fun predict_raise_is_answered/0,
                       fun negotiators_end_with_killed_worker/0]};
    _ -> []
  end.

train_raise_is_answered() ->
  nerlOnnxNIF:start_train_negotiator(9001, self()),
  ok = nerlOnnxNIF:call_to_train(9001, {not_a_binary, float}, 1, src),
  ?assertMatch({loss, _, _, 1, src}, recv_cast()),
  %% the negotiator is still alive: the next batch is answered too
  ok = nerlOnnxNIF:call_to_train(9001, {not_a_binary, float}, 2, src),
  ?assertMatch({loss, _, _, 2, src}, recv_cast()),
  nerlOnnxNIF:stop_train_negotiator().

predict_raise_is_answered() ->
  nerlOnnxNIF:start_predict_negotiator(9002, self()),
  ok = nerlOnnxNIF:call_to_predict(9002, {not_a_binary, float}, 3, src),
  ?assertMatch({predictRes, error, error, _, 3, src}, recv_cast()),
  nerlOnnxNIF:stop_predict_negotiator().

%% A worker killed without terminate (no stop_*_negotiator) must not leak its
%% negotiators; a negotiator crash must not kill the worker either.
negotiators_end_with_killed_worker() ->
  Me = self(),
  Worker = spawn(fun() ->
                   nerlOnnxNIF:start_train_negotiator(9003, self()),
                   nerlOnnxNIF:start_predict_negotiator(9003, self()),
                   Me ! {negotiators, get(nerlnif_train_negotiator_pid), get(nerlnif_predict_negotiator_pid)},
                   receive never -> ok end
                 end),
  {Train, Predict} = receive {negotiators, T, P} -> {T, P} after ?TIMEOUT -> error(no_negotiators) end,
  ?assert(is_pid(Train) andalso is_pid(Predict)),
  Refs = [monitor(process, N) || N <- [Train, Predict]],
  exit(Worker, kill),
  [receive {'DOWN', R, process, _, _} -> ok after ?TIMEOUT -> error(negotiator_leaked) end || R <- Refs],
  %% the other way around: a dead negotiator leaves the worker alive
  Worker2 = spawn(fun() ->
                    nerlOnnxNIF:start_train_negotiator(9004, self()),
                    Me ! {negotiator, get(nerlnif_train_negotiator_pid)},
                    receive never -> ok end
                  end),
  N2 = receive {negotiator, N} -> N after ?TIMEOUT -> error(no_negotiator) end,
  exit(N2, kill),
  timer:sleep(50),
  ?assert(is_process_alive(Worker2)),
  exit(Worker2, kill).
