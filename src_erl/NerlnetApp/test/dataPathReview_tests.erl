%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit regression tests of the data path between sources, clients and
%%% workers (flow control credits, buffering, batch timeouts, checkpoints):
%%% - a prediction batch that times out with batches and an end of stream
%%%   buffered behind it: the buffer is replayed (dropped in degraded mode,
%%%   the end of stream handled), the phase does not hang;
%%% - the credit of a batch that timed out goes back to its source once (at
%%%   the timeout), the late result returns none;
%%% - an empty prediction batch replayed from the buffer continues the replay;
%%% - a save that fails half way keeps the previous checkpoint and leaves no
%%%   partial file;
%%% - a client starts every phase with no partly counted credits of the
%%%   phase before;
%%% - a source that cannot cut a tile does not spend a credit on it.
%%%
%%% This module is the worker backend (nerlFedMockBackend, a train / predict
%%% call can be held, save / load of the mock weights as files, a save can be
%%% made to fail after writing part of the file); the test process plays the
%%% client statem.
%%% @end
%%%-------------------------------------------------------------------
-module(dataPathReview_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3, save_model_nif/2, load_model_nif/2]).

-define(CTRL, data_path_review_tests_ctrl).
-define(SETTINGS_ETS, nerlnet_data).
-define(CREDITS, 3).
-define(TIMEOUT_MS, 100).

%%% ------------------------------------------------------------------
%%% Backend
%%% ------------------------------------------------------------------

new_nerlworker_nif(ModelId, Type, Args, TrainParams) -> nerlFedMockBackend:new_nerlworker_nif(ModelId, Type, Args, TrainParams).
start_train_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_train_negotiator(ModelId, WorkerPid).
start_predict_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_predict_negotiator(ModelId, WorkerPid).
stop_train_negotiator() -> nerlFedMockBackend:stop_train_negotiator().
stop_predict_negotiator() -> nerlFedMockBackend:stop_predict_negotiator().
get_weights_nif(ModelId) -> nerlFedMockBackend:get_weights_nif(ModelId).
set_weights_nif(ModelId, Bin, Type) -> nerlFedMockBackend:set_weights_nif(ModelId, Bin, Type).

call_to_train(ModelId, Tensor, BatchID, SourceName) ->
  backend_call(fun() -> nerlFedMockBackend:call_to_train(ModelId, Tensor, BatchID, SourceName) end).
call_to_predict(ModelId, Tensor, BatchID, SourceName) ->
  backend_call(fun() -> nerlFedMockBackend:call_to_predict(ModelId, Tensor, BatchID, SourceName) end).

backend_call(Answer) ->
  case ets:lookup_element(?CTRL, hold, 2) of
    true -> ok;
    false -> Answer()
  end.

%% fail_save: the disk fills up after part of the file was written. While a
%% train / predict call is held the save waits for it, like the libtorch and
%% ONNX Runtime workers (every operation of a worker takes its lock).
save_model_nif(ModelId, Path) ->
  wait_unheld(),
  Bin = term_to_binary(nerlFedMockNif:get_weights_nif(ModelId)),
  case ets:lookup_element(?CTRL, fail_save, 2) of
    true ->
      ok = file:write_file(Path, binary:part(Bin, 0, byte_size(Bin) div 2)),
      {error, enospc};
    false -> file:write_file(Path, Bin)
  end.

load_model_nif(ModelId, Path) ->
  wait_unheld(),
  case file:read_file(Path) of
    {ok, Bin} ->
      {W, Type} = binary_to_term(Bin),
      nerlFedMockNif:set_weights_nif(ModelId, W, Type);
    {error, Reason} -> {error, Reason}
  end.

wait_unheld() ->
  case ets:lookup_element(?CTRL, hold, 2) of
    true -> timer:sleep(5), wait_unheld();
    false -> ok
  end.

%%% ------------------------------------------------------------------
%%% Fixture
%%% ------------------------------------------------------------------

setup(Settings) ->
  Runtime = nerl_test_runtime:setup(),
  undefined = ets:whereis(?SETTINGS_ETS),
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{hold, false}, {fail_save, false}]),
                  ets:new(?SETTINGS_ETS, [named_table, public, set]),
                  nerlSettings:store(Settings),
                  Parent ! ready,
                  receive stop -> ok end
                end),
  receive ready -> ok end,
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start(),
  {Owner, Runtime}.

cleanup({Owner, Runtime}) ->
  Ref = monitor(process, Owner),
  Owner ! stop,
  receive {'DOWN', Ref, process, Owner, _} -> ok end,
  nerlFedTensor:set_backend(auto),
  nerl_test_runtime:cleanup(Runtime).

flow_control() -> #{enabled => true, initialCredits => ?CREDITS, creditBatch => 4, creditWaitMs => 5000}.

timeout_flow_control_test_() ->
  {setup, fun() -> setup(#{workerBatchTimeoutMs => ?TIMEOUT_MS, flowControl => flow_control()}) end, fun cleanup/1,
   fun({_Owner, Runtime}) ->
     [{timeout, 30, {"predict timeout replays the buffer", fun predict_timeout_replays_buffer/0}},
      {timeout, 30, {"timed out batch returns its credit once (train)", fun() -> timeout_credit_once(train) end}},
      {timeout, 30, {"timed out batch returns its credit once (predict)", fun() -> timeout_credit_once(predict) end}},
      {timeout, 30, {"checkpoint while degraded", fun() -> degraded_checkpoint_answers(Runtime) end}}]
   end}.

buffer_test_() ->
  {setup, fun() -> setup(#{workerBatchTimeoutMs => 0, flowControl => flow_control()}) end, fun cleanup/1,
   fun({_Owner, Runtime}) ->
     [{timeout, 30, {"empty predict batch from the buffer", fun predict_empty_buffered_continues/0}},
      {timeout, 30, {"predict end of stream from the buffer", fun predict_end_stream_buffered_continues/0}},
      {timeout, 30, {"failed save keeps the checkpoint", fun() -> failed_save_keeps_checkpoint(Runtime) end}}]
   end}.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

worker_args(ModelId) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, ?MODULE},
   "0", "none", "none", #{"init" => [0.0, 0.0], "target" => [1.0, 1.0]}}.

start_worker(Name, ModelId) ->
  Stats = stats:generate_workers_stats_ets(),
  Pid = workerGeneric:start_link({Name, worker_args(ModelId), fun workerNN:controller/2, none, self(), Stats, self()}),
  unlink(Pid),
  {Pid, Stats}.

batch(I) -> batch(s1, I).
batch(Source, I) -> {sample, Source, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
hold(Flag) -> ets:insert(?CTRL, {hold, Flag}).
stat(Stats, Key) -> case ets:lookup(Stats, Key) of [{_, V}] -> V; [] -> 0 end.
state(Pid) -> element(1, sys:get_state(Pid)).

%% every client cast until none arrives for Ms
casts(Ms) ->
  receive {'$gen_cast', Msg} -> [Msg | casts(Ms)]
  after Ms -> []
  end.

flush() -> receive {'$gen_cast', _} -> flush() after 0 -> ok end.

tagged(Tag, Casts) -> [M || M <- Casts, element(1, M) =:= Tag].

loss(BatchID) -> {loss, nerlFedTensor:from_list([0.5], float), 1.0, BatchID, s1}.

%%% ------------------------------------------------------------------
%%% Worker tests
%%% ------------------------------------------------------------------

%% predict: batch 0 in the backend, batches 1 and 2 and the end of the stream
%% buffered behind it; batch 0 never returns. After the timeout the buffered
%% batches are dropped (degraded) and the end of the stream is handled, so the
%% client can end the phase.
predict_timeout_replays_buffer() ->
  {W, Stats} = start_worker(dp_w1, dp_model1),
  gen_statem:cast(W, {predict}),
  gen_statem:cast(W, {start_stream, s1}),
  flush(),
  hold(true),
  [gen_statem:cast(W, batch(I)) || I <- [0, 1, 2]],
  gen_statem:cast(W, {end_stream, s1}),
  ?assertEqual(wait, state(W)),
  Casts = casts(?TIMEOUT_MS * 4),
  ?assertEqual(1, stat(Stats, nif_timeouts)),
  ?assertEqual(2, stat(Stats, batches_dropped_degraded)),
  ?assertEqual([{stream_ended, {dp_w1, s1}}], tagged(stream_ended, Casts)),
  ?assertEqual(predict, state(W)),
  hold(false),
  gen_statem:stop(W).

%% one batch times out: its credit comes back at the timeout (batch_done),
%% the late result neither returns a second credit nor reaches the client
timeout_credit_once(Phase) ->
  Name = list_to_atom("dp_credit_" ++ atom_to_list(Phase)),
  {W, Stats} = start_worker(Name, list_to_atom("dp_model_credit_" ++ atom_to_list(Phase))),
  gen_statem:cast(W, case Phase of train -> {training}; predict -> {predict} end),
  flush(),
  hold(true),
  gen_statem:cast(W, batch(5)),
  Casts = casts(?TIMEOUT_MS * 3),
  ?assertEqual(1, stat(Stats, nif_timeouts)),
  ?assertEqual([{batch_done, s1}], tagged(batch_done, Casts)),
  %% the late result
  Late = case Phase of
           train -> loss(5);
           predict -> {Bin, Type} = nerlFedMockNif:get_weights_nif(list_to_atom("dp_model_credit_predict")),
                      {predictRes, Bin, Type, 1.0, 5, s1}
         end,
  gen_statem:cast(W, Late),
  After = casts(100),
  ?assertEqual([], tagged(batch_done, After)),
  ?assertEqual([], tagged(loss, After) ++ tagged(predictRes, After)),
  ?assertEqual(1, stat(Stats, late_nif_results)),
  hold(false),
  gen_statem:stop(W).

%% a checkpoint request while the backend is still busy with a batch that
%% timed out (degraded): the worker keeps answering (a save would wait for the
%% stuck batch, phase changes too) and handles the request when the late
%% result arrives
degraded_checkpoint_answers(Runtime) ->
  Dir = filename:join([nerl_test_runtime:root(Runtime), "checkpoints", "degraded"]),
  File = filename:join(Dir, "dp_w5.pt"),
  {W, Stats} = start_worker(dp_w5, dp_model5),
  gen_statem:cast(W, {training}),
  flush(),
  hold(true),
  gen_statem:cast(W, batch(0)),
  _ = casts(?TIMEOUT_MS * 3),
  ?assertEqual(1, stat(Stats, nif_timeouts)),
  gen_statem:cast(W, {checkpoint, save, Dir, 7}),
  ?assertEqual(train, element(1, sys:get_state(W, 1000))),
  gen_statem:cast(W, {idle}),
  ?assertEqual(idle, element(1, sys:get_state(W, 1000))),
  ?assertEqual([], tagged(checkpoint_done, casts(100))),
  %% the late result: the backend is free, the deferred save runs
  hold(false),
  gen_statem:cast(W, loss(0)),
  ?assertEqual([{checkpoint_done, 7, dp_w5, save, {ok, File}}], tagged(checkpoint_done, casts(300))),
  gen_statem:cast(W, {checkpoint, save, Dir, 8}),
  ?assertEqual([{checkpoint_done, 8, dp_w5, save, {ok, File}}], tagged(checkpoint_done, casts(300))),
  gen_statem:stop(W).

%% an empty batch buffered during a prediction: replaying it continues with
%% the rest of the buffer (here the end of the stream)
predict_empty_buffered_continues() ->
  {W, _Stats} = start_worker(dp_w3, dp_model3),
  gen_statem:cast(W, {predict}),
  gen_statem:cast(W, {start_stream, s1}),
  flush(),
  hold(true),
  gen_statem:cast(W, batch(0)),
  gen_statem:cast(W, {sample, s1, 1, {<<>>, float}}),
  gen_statem:cast(W, {end_stream, s1}),
  ?assertEqual(wait, state(W)), % batch 0 reached the (held) backend
  hold(false),
  {Bin, Type} = nerlFedMockNif:get_weights_nif(dp_model3),
  gen_statem:cast(W, {predictRes, Bin, Type, 1.0, 0, s1}),
  Casts = casts(200),
  ?assertMatch([{predictRes, dp_w3, s1, _, _, _, 0, _}], tagged(predictRes, Casts)),
  ?assertEqual([{batch_done, s1}], tagged(batch_done, Casts)),
  ?assertEqual([{stream_ended, {dp_w3, s1}}], tagged(stream_ended, Casts)),
  gen_statem:stop(W).

%% two sources predict on one worker: the end of the first stream is replayed
%% from the buffer, the batches and the end of the second stream behind it are
%% replayed too (in order), so both streams end
predict_end_stream_buffered_continues() ->
  {W, _Stats} = start_worker(dp_w6, dp_model6),
  gen_statem:cast(W, {predict}),
  gen_statem:cast(W, {start_stream, s1}),
  gen_statem:cast(W, {start_stream, s2}),
  flush(),
  hold(true),
  gen_statem:cast(W, batch(s1, 0)),
  gen_statem:cast(W, batch(s1, 1)),
  gen_statem:cast(W, {end_stream, s1}),
  gen_statem:cast(W, batch(s2, 0)),
  gen_statem:cast(W, {end_stream, s2}),
  ?assertEqual(wait, state(W)),
  hold(false),
  {Bin, Type} = nerlFedMockNif:get_weights_nif(dp_model6),
  gen_statem:cast(W, {predictRes, Bin, Type, 1.0, 0, s1}),
  Casts = casts(200),
  ?assertEqual([{s1, 0}, {s1, 1}, {s2, 0}], [{S, B} || {predictRes, dp_w6, S, _, _, _, B, _} <- Casts]),
  ?assertEqual([{stream_ended, {dp_w6, s1}}, {stream_ended, {dp_w6, s2}}], tagged(stream_ended, Casts)),
  ?assertEqual(predict, state(W)),
  gen_statem:stop(W).

%% a save that fails after writing part of the file: the checkpoint saved
%% before is still there and loadable, no partial file is left
failed_save_keeps_checkpoint(Runtime) ->
  Dir = filename:join([nerl_test_runtime:root(Runtime), "checkpoints", "dp"]),
  File = filename:join(Dir, "dp_w4.pt"),
  {W, _} = start_worker(dp_w4, dp_model4),
  gen_statem:cast(W, {checkpoint, save, Dir, 1}),
  ?assertMatch([{checkpoint_done, 1, dp_w4, save, {ok, File}}], tagged(checkpoint_done, casts(200))),
  {ok, Good} = file:read_file(File),
  ets:insert(?CTRL, {fail_save, true}),
  gen_statem:cast(W, {checkpoint, save, Dir, 2}),
  ?assertMatch([{checkpoint_done, 2, dp_w4, save, {error, enospc}}], tagged(checkpoint_done, casts(200))),
  ets:insert(?CTRL, {fail_save, false}),
  ?assertEqual({ok, Good}, file:read_file(File)),
  ?assertEqual(["dp_w4.pt"], element(2, file:list_dir(Dir))),
  gen_statem:cast(W, {checkpoint, load, Dir, 3}),
  ?assertMatch([{checkpoint_done, 3, dp_w4, load, {ok, File}}], tagged(checkpoint_done, casts(200))),
  gen_statem:stop(W).

%%% ------------------------------------------------------------------
%%% Client: credits are counted per phase
%%% ------------------------------------------------------------------

client_phase_resets_credit_count_test() ->
  put(client_stats_ets, stats:generate_stats_ets()),
  put(performance_stats_ets, stats:generate_performance_stats_ets()),
  put(flow_control, #{enabled => true, creditBatch => 1000}),
  erase({consumed, s1}),
  Workers = ets:new(workers_ets, [set]),
  ets:insert(Workers, {w1, {self(), args}}),
  Ets = ets:new(client_data, [set, public]),
  ets:insert(Ets, [{workers_ets, Workers}, {workersNames, [w1]}, {active_workers_streams, []},
                   {all_workers_done, true}, {myName, c1}]),
  put(workers_ets, Workers),
  put(client_data, Ets),
  State = {client_statem_state, c1, Ets, undefined, []},
  [clientStatem:training(cast, {batch_done, s1}, State) || _ <- [1, 2, 3]],
  ?assertEqual(3, get({consumed, s1})),
  %% the next phase starts: the 3 batches of the phase before do not count
  ?assertMatch({next_state, waitforWorkers, _}, clientStatem:idle(cast, {training}, State)),
  ?assertEqual(0, case get({consumed, s1}) of undefined -> 0; N -> N end),
  erase(memory_sampling),
  flush(),
  receive {sample_memory, _, _} -> ok after 0 -> ok end.

%%% ------------------------------------------------------------------
%%% Source: a batch that cannot be cut to a tile takes no credit
%%% ------------------------------------------------------------------

source_tile_error_keeps_credit_test() ->
  Credits = ets:new(credits, [set, public]),
  ets:insert(Credits, {c1, ?CREDITS}),
  StatsEts = stats:generate_stats_ets(),
  Tx = ets:new(tx, [set, public]),
  ets:insert(Tx, [{my_router, {"127.0.0.1", 1}}, {my_name, s1}, {batches_skipped, 0}, {batches_issue, 0},
                  {flow_control, wait, flow_control(), Credits, StatsEts}]),
  %% worker w1 takes a 3x8x8 image tile: a 4 value row cannot be cut
  put(nerl_tile_crops, #{w1 => #{image => {3, 8, 8}, rect => {0, 0, 4, 4}, index => 0}}),
  try
    Batch = nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {1, 4, 1}, float),
    sourceSendingPolicies:prepare_and_send(Tx, 0, Batch, 0, [{c1, "w1"}]),
    ?assertEqual(1, ets:lookup_element(Tx, batches_issue, 2)),
    ?assertEqual(?CREDITS, ets:lookup_element(Credits, c1, 2)),
    %% casting over the frame wire (batchMulti) too
    ets:insert(Tx, {batch_multi, true}),
    put(nerl_tile_crops, #{w1 => #{image => {3, 8, 8}, rect => {0, 0, 4, 4}, index => 0},
                           w2 => #{image => {3, 8, 8}, rect => {0, 4, 4, 4}, index => 1}}),
    sourceSendingPolicies:prepare_and_send(Tx, 0, Batch, 1, [{c1, "w1"}, {c1, "w2"}]),
    ?assertEqual(3, ets:lookup_element(Tx, batches_issue, 2)),
    ?assertEqual(?CREDITS, ets:lookup_element(Credits, c1, 2))
  after
    erase(nerl_tile_crops)
  end.
