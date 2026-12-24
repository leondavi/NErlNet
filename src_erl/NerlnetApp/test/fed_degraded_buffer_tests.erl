%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A federated client worker in degraded mode (a batch timed out and
%%% its result never came) buffers the batches and the end of stream that
%%% arrive while it waits for the fl_join_ack. When the ack resumes training
%%% the first buffered batch is dropped (degraded) and the rest of the buffer,
%%% including the end of stream, must still be replayed: otherwise the worker
%%% never reports stream_ended, its client never becomes done and the phase
%%% never ends.
%%%
%%% This module is also the worker backend (delegates to nerlFedMockBackend,
%%% can hang a call like a stuck NIF).
%%% @end
%%%-------------------------------------------------------------------
-module(fed_degraded_buffer_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3]).

-define(CTRL, fed_degraded_buffer_ctrl).
-define(SETTINGS_ETS, nerlnet_data).
-define(TIMEOUT_MS, 100).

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
  case ets:lookup_element(?CTRL, hang, 2) of
    true -> ok;
    false -> Answer()
  end.

hang(Flag) -> ets:insert(?CTRL, {hang, Flag}).

setup() ->
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, {hang, false}),
                  ets:new(?SETTINGS_ETS, [named_table, public, set]),
                  nerlSettings:store(#{workerBatchTimeoutMs => ?TIMEOUT_MS}),
                  Parent ! ready,
                  receive stop -> ok end
                end),
  receive ready -> ok end,
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start(),
  Owner.

cleanup(Owner) ->
  Ref = monitor(process, Owner),
  Owner ! stop,
  receive {'DOWN', Ref, process, Owner, _} -> ok end,
  nerlFedTensor:set_backend(auto).

degraded_buffer_test_() ->
  {setup, fun setup/0, fun cleanup/1, {timeout, 30, fun buffered_end_stream_is_replayed/0}}.

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"wdeg">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>]},
             <<"round">> => #{<<"local_steps">> => 2, <<"buffer_batches">> => 16},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

batch(S, I) -> {sample, S, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
state(Pid) -> element(1, sys:get_state(Pid)).

%% routes fl messages between the worker and the server until quiet; returns
%% the client casts of the worker other than fl (stream_ended, loss, ...)
pump(Server, W, Acc) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, w1, ws, {msg_with_event, fl, Msg}}} ->
      nerlFedServer:deliver(Server, Msg), pump(Server, W, Acc);
    {to, w1, Msg} -> gen_statem:cast(W, {fl, Msg}), pump(Server, W, Acc);
    {'$gen_cast', Other} -> pump(Server, W, [Other | Acc]);
    {report, _} -> pump(Server, W, Acc)
  after 200 -> lists:reverse(Acc)
  end.

buffered_end_stream_is_replayed() ->
  Collab = collab(),
  Me = self(),
  nerlFedMockNif:new_model(deg_ws, [0.0, 0.0]),
  {ok, Server} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [w1],
                                            initial_global => nerlFedMockNif:get_weights_nif(deg_ws),
                                            env => #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
                                                     report => fun(R) -> Me ! {report, R}, ok end}}),
  Stats = stats:generate_workers_stats_ets(),
  Args = {deg_m1, "", "", "", "", "", "", "", "", "", "", "", {backend_module, ?MODULE},
          "0", "none", "none", #{"init" => [1.0, 1.0], "target" => [2.0, 2.0]}},
  W = workerGeneric:start_link({w1, Args, fun workerFederatedClient:controller/2,
                                {client, #{server => ws}, Collab, w1}, self(), Stats, self()}),
  %% phase 1 (predict): the backend hangs, the batch times out -> degraded
  gen_statem:cast(W, {predict}),
  hang(true),
  gen_statem:cast(W, batch(s0, 1)),
  timer:sleep(3 * ?TIMEOUT_MS),
  ?assertEqual(1, ets:lookup_element(Stats, nif_timeouts, 2)),
  gen_statem:cast(W, {idle}),
  hang(false),
  _ = pump(Server, W, []),
  %% phase 2 (training): the stream starts (fl_join, wait for the ack) and the
  %% whole short stream arrives while the worker waits: buffered
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, {start_stream, s1}),
  gen_statem:cast(W, batch(s1, 1)),
  gen_statem:cast(W, {end_stream, s1}),
  ?assertEqual(fl_sync, state(W)),
  Casts = pump(Server, W, []),
  %% the end of stream was replayed after the (dropped) buffered batch
  ?assert(lists:member({stream_ended, {w1, s1}}, Casts)),
  ?assertEqual(1, ets:lookup_element(Stats, batches_dropped_degraded, 2)),
  nerlFedServer:stop(Server),
  unlink(W),
  gen_statem:stop(W).
