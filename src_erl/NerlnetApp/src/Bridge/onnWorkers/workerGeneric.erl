-module(workerGeneric).
%%%-------------------------------------------------------------------
%%% @copyright (C) 2023, Nerlnet
%%% @doc
%%% Generic worker state machine (libtorch and ONNX Runtime backends).
%%%
%%% States: idle | train | predict | wait (a train/predict NIF call is in
%%% progress) | fl_sync (collaborative learning: waiting for a global model).
%%% The distributed behaviour of the worker (federated client / server,
%%% gossip peer, fusion, none) is a controller fun called at fixed hooks.
%%%
%%% Collaborative learning messages arrive as {fl, Msg} casts. They are
%%% postponed while a NIF call is in progress (wait), so model weights are
%%% only read or replaced between batches.
%%%
%%% Batches arriving while the worker waits follow the on_wait policy set by
%%% the controller: block (drop - default, original behaviour) | buffer (keep
%%% up to buffer_limit batches, trained afterwards in order) | continue.
%%%
%%% Robustness: a batch handed to the backend arms a state timeout of
%%% workerBatchTimeoutMs (nerlnetSettings, 0 disables). Without a result in
%%% time the worker counts nif_timeouts, returns the batch's flow control
%%% credit (batch_done), handles pending end of streams, replays its buffer and
%%% moves on in degraded mode: incoming batches are dropped (counted as
%%% batches_dropped_degraded) while the backend is still busy. The late result
%%% (stale BatchID) is counted as late_nif_results, discarded, and clears
%%% degraded mode. Unexpected messages are logged and counted, never thrown.
%%% @end
%%% Created : 07. May 2023 21:58
%%%-------------------------------------------------------------------

% includes
-include("../Common/workerDefinitions.hrl").
-include("../../nerl_tools.hrl").
-include("../nerlTensor.hrl").

-behaviour(gen_statem).

%% checkpoint requests received while degraded (process dictionary)
-define(PENDING_CHECKPOINTS_KEY, {?MODULE, pending_checkpoints}).

%% API
-export([start_link/1]).
%% gen_statem callbacks
-export([init/1, format_status/1, state_name/3, handle_event/4, terminate/3,
  code_change/4, callback_mode/0]).
%% States functions
-export([idle/3, train/3, predict/3, wait/3, fl_sync/3]).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc Creates a gen_statem process which calls Module:init/1 to
%% initialize. To ensure a synchronized start-up procedure, this
%% function does not return until Module:init/1 has returned.
start_link(ARGS) ->
  {ok,Pid} = gen_statem:start_link(?MODULE, ARGS, []),
  Pid.

%%%===================================================================
%%% gen_statem callbacks
%%%===================================================================

%% @private
%% @doc distributedBehaviorFunc is the special behavior of the worker regrading the distributed system e.g. federated client/server
init({WorkerName , WorkerArgs , DistributedBehaviorFunc , DistributedWorkerData , ClientPid , WorkerStatsEts , W2WPid}) ->
  nerl_tools:setup_logger(?MODULE),
  {ModelID , ModelType , ModelArgs , LayersSizes,
  LayersTypes, LayersFunctionalityCodes, LearningRate , Epochs,
  OptimizerType, OptimizerArgs , LossMethod , LossArgs, InfraType, DistributedSystemType ,
  DistributedSystemToken, DistributedSystemArgs, TrainParams} = WorkerArgs,
  GenWorkerEts = ets:new(generic_worker,[set, public]),
  put(generic_worker_ets, GenWorkerEts),
  put(client_pid, ClientPid),
  put(worker_stats_ets , WorkerStatsEts),
  ets:insert(GenWorkerEts,{client_pid, ClientPid}),
  ets:insert(GenWorkerEts,{w2wcom_pid, W2WPid}),
  ets:insert(GenWorkerEts,{worker_stats_ets, WorkerStatsEts}),
  ets:insert(GenWorkerEts,{worker_name, WorkerName}),
  ets:insert(GenWorkerEts,{model_id, ModelID}),
  ets:insert(GenWorkerEts,{model_type, ModelType}),
  ets:insert(GenWorkerEts,{model_args, ModelArgs}),
  ets:insert(GenWorkerEts,{layers_types, LayersTypes}),
  ets:insert(GenWorkerEts,{layers_sizes, LayersSizes}),
  ets:insert(GenWorkerEts,{layers_functionality_codes, LayersFunctionalityCodes}),
  ets:insert(GenWorkerEts,{loss_method, LossMethod}),
  ets:insert(GenWorkerEts,{loss_args, LossArgs}),
  ets:insert(GenWorkerEts,{learning_rate, LearningRate}),
  ets:insert(GenWorkerEts,{epochs, Epochs}),
  ets:insert(GenWorkerEts,{optimizer, OptimizerType}),
  ets:insert(GenWorkerEts,{optimizer_args, OptimizerArgs}),
  ets:insert(GenWorkerEts,{distributed_system_args, DistributedSystemArgs}),
  ets:insert(GenWorkerEts,{distributed_system_token, DistributedSystemToken}),
  ets:insert(GenWorkerEts,{distributed_system_type, DistributedSystemType}),
  InfraModule = select_infra_module(InfraType),
  ets:insert(GenWorkerEts,{infra_type, InfraType}),
  ets:insert(GenWorkerEts,{nif_module, InfraModule}),
  ets:insert(GenWorkerEts,{train_params, TrainParams}),
  put(nif_module, InfraModule),
  ets:insert(GenWorkerEts,{handshake_done, false}),
  ets:insert(GenWorkerEts,{active_streams, []}),
  ets:insert(GenWorkerEts,{stream_occuring, false}),
  ets:insert(GenWorkerEts,{end_streams_waiting_list, []}), % Waiting list of messages from client to end_stream with source
  {OnWait, BufferLimit} = default_on_wait(),
  ets:insert(GenWorkerEts,{?WORKER_ETS_ON_WAIT_KEY, OnWait}),
  ets:insert(GenWorkerEts,{?WORKER_ETS_BUFFER_LIMIT_KEY, BufferLimit}),
  ets:insert(GenWorkerEts,{?WORKER_ETS_BATCH_TIMEOUT_KEY, read_batch_timeout_ms()}),
  % robustness counters are reported (as 0) even when nothing went wrong
  ets:insert_new(WorkerStatsEts, [{Key, 0} || Key <- ?WORKER_ROBUSTNESS_STATS]),

  %% libtorch and ONNX Runtime workers share one NIF interface; legacy OpenNN
  %% definitions were converted to libtorch train params by clientWorkersFunctions
  %% init_checkpoint is read here (start from saved weights), not by the backend
  {InitCheckpoint, BackendTrainParams} = take_init_checkpoint(TrainParams),
  Res = nif_call(new_nerlworker_nif, [ModelID, DistributedSystemType, DistributedSystemArgs, BackendTrainParams]),
  if
    Res == ok -> nif_created_successfully;
    true -> nif_failed_to_create,
            ?LOG_ERROR("Failed to create worker ~p: ~p\n",[WorkerName, Res]),
            exit(nif_failed_to_create)
  end,
  % the model exists from here on: controllers may read its weights at init. A failure before the
  % worker is up removes it (nobody else knows this ModelID until the deployment's teardown)
  try
    load_init_checkpoint(WorkerName, ModelID, InitCheckpoint),
    DistributedBehaviorFunc(init,{GenWorkerEts, DistributedWorkerData}),
    DistributedBehaviorFunc(pre_idle,{GenWorkerEts, DistributedWorkerData})
  catch Class:Reason:Stack ->
    _ = (catch nif_call(remove_nerlworker_nif, [ModelID])),
    erlang:raise(Class, Reason, Stack)
  end,
  %% Starting negotiators processes for train and predict
  WorkerPid = self(),
  nif_call(start_train_negotiator, [ModelID, WorkerPid]),
  nif_call(start_predict_negotiator, [ModelID, WorkerPid]),
  {ok, idle, #workerGeneric_state{myName = WorkerName , modelID = ModelID , distributedBehaviorFunc = DistributedBehaviorFunc , distributedWorkerData = DistributedWorkerData, postBatchFunc = ?EMPTY_FUNC, nifModule = InfraModule}}.

%% @private
callback_mode() ->
  state_functions.

%% @private
format_status(Status) ->
  Status.

%% @private
state_name(_EventType, _EventContent, State = #workerGeneric_state{}) ->
  NextStateName = next_state,
  {next_state, NextStateName, State}.

%% @private
handle_event(_EventType, _EventContent, _StateName, State = #workerGeneric_state{}) ->
  NextStateName = the_next_state_name,
  {next_state, NextStateName, State}.

%% @private
terminate(_Reason, _StateName, _State) ->
  % stop negotiators
  nif_call(stop_train_negotiator, []),
  nif_call(stop_predict_negotiator, []),
  ok.

%% @private
code_change(_OldVsn, StateName, State = #workerGeneric_state{}, _Extra) ->
  {ok, StateName, State}.

%%%===================================================================
%%% States
%%%===================================================================

%% ---------------------------------- idle ----------------------------------

% Go from idle to train
idle(cast, {training}, State = #workerGeneric_state{myName = MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  put(phase, training),
  ets:update_element(get(generic_worker_ets), active_streams, {?ETS_KEYVAL_VAL_IDX, []}),
  PostIdle = DistributedBehaviorFunc(post_idle, {get(generic_worker_ets), train}),
  update_client_avilable_worker(MyName),
  ?LOG_INFO("Worker ~p is switching to phase train",[MyName]),
  NewState = State#workerGeneric_state{lastPhase = train, buffer = queue:new(), buffered = 0},
  case PostIdle of
    ?WORKER_STATE_FL_SYNC -> {next_state, fl_sync, NewState};  % e.g. waiting for the initial global model
    _ -> {next_state, train, NewState}
  end;

% Go from idle to predict
idle(cast, {predict}, State = #workerGeneric_state{myName = MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  put(phase, predict),
  ets:update_element(get(generic_worker_ets), active_streams, {?ETS_KEYVAL_VAL_IDX, []}),
  DistributedBehaviorFunc(post_idle, {get(generic_worker_ets), predict}),
  update_client_avilable_worker(MyName),
  ?LOG_INFO("Worker ~p is switching to phase predict",[MyName]),
  {next_state, predict, State#workerGeneric_state{lastPhase = predict, buffer = queue:new(), buffered = 0}};

% collaborative learning message while idle (e.g. the final global model): safe to apply
idle(cast, {fl, Msg}, State) ->
  handle_fl(Msg, idle, State);

idle(cast, Result, State) when element(1, Result) =:= loss; element(1, Result) =:= predictRes ->
  late_result(Result, idle, State);

idle(info, Info, State) ->
  handle_info_event(Info, idle, State);

idle(cast, {checkpoint, Op, Dir, ReqId}, State) ->
  checkpoint(Op, Dir, ReqId, State),
  keep_state_and_data;

idle(cast, _Param, State = #workerGeneric_state{myName = _MyName}) ->
  {next_state, idle, State}.

%% ---------------------------------- wait ----------------------------------
%% Waiting for receiving results or loss function
%% only the result of the batch in the backend ends wait: a result of another
%% batch (source, BatchID) is counted as late and discarded
wait(cast, Result = {loss, _Loss, _TrainTime, BatchID, SourceName}, State = #workerGeneric_state{currentBatchID = CurrentID, currentSource = CurrentSource})
  when BatchID =/= CurrentID; SourceName =/= CurrentSource ->
  foreign_result(Result, State);
wait(cast, Result = {predictRes, _Pred, _Type, _TimeNif, BatchID, SourceName}, State = #workerGeneric_state{currentBatchID = CurrentID, currentSource = CurrentSource})
  when BatchID =/= CurrentID; SourceName =/= CurrentSource ->
  foreign_result(Result, State);

%% Got nan or inf from loss function - Error, loss function too big for double
wait(cast, {loss, nan , TrainTime , BatchID , SourceName}, State = #workerGeneric_state{myName = MyName, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stats:increment_by_value(get(worker_stats_ets), nan_loss_count, 1),
  stats:add_worker_batch_time(get(worker_stats_ets), train, TrainTime),
  BatchTimeStamp = erlang:system_time(nanosecond),
  WorkerToken = ets:lookup_element(get(generic_worker_ets), distributed_system_token, ?ETS_KEYVAL_VAL_IDX),
  % same message shape as a regular loss (the client statem matches 8 elements)
  gen_statem:cast(get(client_pid),{loss, MyName , SourceName ,nan , TrainTime, WorkerToken ,BatchID, BatchTimeStamp}),
  NextStateBehavior = DistributedBehaviorFunc(post_train, {get(generic_worker_ets), #{n => State#workerGeneric_state.batchSize, loss => nan}}),
  EndStreamRes = handle_end_stream_waiting_list(DistributedBehaviorFunc, train),
  after_train(merge_next(NextStateBehavior, EndStreamRes), State);

wait(cast, {loss, {LossTensor, LossTensorType} , TrainTime , BatchID , SourceName}, State = #workerGeneric_state{myName = MyName, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stats:add_worker_batch_time(get(worker_stats_ets), train, TrainTime),
  BatchTimeStamp = erlang:system_time(nanosecond),
  WorkerToken = ets:lookup_element(get(generic_worker_ets), distributed_system_token, ?ETS_KEYVAL_VAL_IDX),
  gen_statem:cast(get(client_pid),{loss, MyName, SourceName ,{LossTensor, LossTensorType} , TrainTime , WorkerToken, BatchID , BatchTimeStamp}),
  PostTrainData = #{n => State#workerGeneric_state.batchSize, loss => {LossTensor, LossTensorType}},
  NextStateBehavior = DistributedBehaviorFunc(post_train, {get(generic_worker_ets), PostTrainData}),
  EndStreamRes = handle_end_stream_waiting_list(DistributedBehaviorFunc, train),
  after_train(merge_next(NextStateBehavior, EndStreamRes), State);

%% the backend failed to predict this batch: logged and counted, never forwarded as a result
wait(cast, {predictRes, error, error, TimeNif, BatchID , SourceName}, State = #workerGeneric_state{myName = MyName, nextState = NextState, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  ?LOG_ERROR("Worker ~p failed to predict batch ~p of source ~p", [MyName, BatchID, SourceName]),
  stats:add_worker_batch_time(get(worker_stats_ets), predict, TimeNif),
  stats:increment_bad_messages(get(worker_stats_ets)),
  ets:update_counter(get(worker_stats_ets), batches_dropped_predict, 1),
  batch_done(SourceName),
  handle_end_stream_waiting_list(DistributedBehaviorFunc, predict),
  after_predict(NextState, State);

wait(cast, {predictRes, PredNerlTensor, PredNerlTensorType, TimeNif, BatchID , SourceName}, State = #workerGeneric_state{myName = MyName, nextState = NextState, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stats:add_worker_batch_time(get(worker_stats_ets), predict, TimeNif),
  BatchTimeStamp = erlang:system_time(nanosecond),
  WorkerToken = ets:lookup_element(get(generic_worker_ets), distributed_system_token, ?ETS_KEYVAL_VAL_IDX),
  gen_statem:cast(get(client_pid),{predictRes,MyName, SourceName, {PredNerlTensor, PredNerlTensorType}, TimeNif , WorkerToken, BatchID , BatchTimeStamp}),
  % controllers receive the prediction (fusion members forward it to their fuser)
  DistributedBehaviorFunc(post_predict, {get(generic_worker_ets), {prediction, SourceName, BatchID, {PredNerlTensor, PredNerlTensorType}}}),
  handle_end_stream_waiting_list(DistributedBehaviorFunc, predict),
  after_predict(NextState, State);

wait(cast, {end_stream , StreamName}, State = #workerGeneric_state{buffered = Buffered}) when Buffered > 0 ->
  % batches are buffered: the end of the stream is handled after them
  {keep_state, enqueue(end_stream_event(StreamName), State)};
wait(cast, {end_stream , StreamName}, State = #workerGeneric_state{myName = _MyName}) ->
  CurrentEndStreamWaitingList = ets:lookup_element(get(generic_worker_ets), end_streams_waiting_list, ?ETS_KEYVAL_VAL_IDX),
  NewEndStreamWaitingList = CurrentEndStreamWaitingList ++ [StreamName],
  ets:update_element(get(generic_worker_ets), end_streams_waiting_list, {?ETS_KEYVAL_VAL_IDX, NewEndStreamWaitingList}),
  % handled when the result of the current batch arrives
  {next_state, wait, State};

%% a post_train_update event (w2wCom, from another worker) is not the end of
%% the batch in the backend: handled at the batch boundary
wait(cast, {post_train_update, _Data}, _State) ->
  {keep_state_and_data, [postpone]};

% This state happens when worker is busy with sample that sent by source X but source Y just its stream
wait(cast,  {start_stream , StreamName}, State = #workerGeneric_state{lastPhase = LastPhase, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stream_handler(start_stream, LastPhase, StreamName, DistributedBehaviorFunc),
  {keep_state, State};

% weights are only accessed between batches
wait(cast, {fl, _Msg}, _State) ->
  {keep_state_and_data, [postpone]};

% checkpoints too (saved / loaded between batches)
wait(cast, {checkpoint, _Op, _Dir, _ReqId}, _State) ->
  {keep_state_and_data, [postpone]};

% CANNOT HAPPEN
wait(cast, {idle}, State= #workerGeneric_state{myName = MyName, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  logger:warning("Worker ~p got idle message in wait state, going to idle state but this is an unexpected behavior",[MyName]),
  Phase = get(phase),
  DistributedBehaviorFunc(pre_idle, {get(generic_worker_ets), Phase}),
  update_client_avilable_worker(MyName),
  {next_state, idle, State#workerGeneric_state{nextState = idle}};

wait(cast, {training}, State) ->
  {next_state, wait, State#workerGeneric_state{nextState = train}};

wait(cast, {predict}, State) ->
  {next_state, wait, State#workerGeneric_state{nextState = predict}};

%% Worker in wait can't treat incoming batches: on_wait policy (drop by default)
wait(cast, BatchTuple , State) when element(1, BatchTuple) == sample ->
  {keep_state, on_wait_batch(BatchTuple, State)};

%% no result from the backend in workerBatchTimeoutMs: degraded mode, move on
wait(state_timeout, ?WORKER_BATCH_TIMEOUT_EVENT(SourceName, BatchID), State = #workerGeneric_state{myName = MyName, nextState = NextState,
                                                                                               lastPhase = LastPhase, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  ?LOG_ERROR("Worker ~p: no result for batch ~p of source ~p after ~p ms - degraded mode, incoming batches are dropped until the late result arrives",
             [MyName, BatchID, SourceName, batch_timeout_ms()]),
  count(?WORKER_STATS_NIF_TIMEOUTS, 1),
  % the batch is done for flow control: its credit goes back now (the late
  % result is discarded and returns none)
  batch_done(SourceName),
  Phase = case LastPhase of
            predict -> predict;
            _ -> train
          end,
  % end of streams that arrived during the batch would otherwise never be handled
  EndStreamRes = handle_end_stream_waiting_list(DistributedBehaviorFunc, Phase),
  State1 = State#workerGeneric_state{degraded = true, timedOutBatch = {SourceName, BatchID}},
  % batches and end of streams buffered behind the batch are replayed (dropped
  % in degraded mode, end of streams handled): nothing else would replay them
  case NextState of
    train -> after_train(merge_next(train, EndStreamRes), State1);
    predict -> after_predict(predict, State1);
    _ -> {next_state, NextState, State1}
  end;

wait(info, Info, State) ->
  handle_info_event(Info, wait, State);

wait(cast, Data, State) ->
  unknown_message(wait, Data, State).

%% -------------------------------- fl_sync ---------------------------------
%% Waiting for a global model (collaborative learning round / join / final sync)
fl_sync(cast, {fl, Msg}, State) ->
  handle_fl(Msg, fl_sync, State);

%% the model is replaced by the global one: checkpoints wait for it
fl_sync(cast, {checkpoint, _Op, _Dir, _ReqId}, _State) ->
  {keep_state_and_data, [postpone]};

fl_sync(cast, BatchTuple, State) when element(1, BatchTuple) == sample ->
  {keep_state, on_wait_batch(BatchTuple, State)};

fl_sync(cast, {end_stream, StreamName}, State) ->
  {keep_state, enqueue(end_stream_event(StreamName), State)};

fl_sync(cast, {start_stream, StreamName}, State = #workerGeneric_state{distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stream_handler(start_stream, train, StreamName, DistributedBehaviorFunc),
  {keep_state, State};

% phase changes wait for the global model (the controller times out if the server is gone)
fl_sync(cast, {idle}, _State) ->
  {keep_state_and_data, [postpone]};
fl_sync(cast, {training}, _State) ->
  keep_state_and_data;
fl_sync(cast, {predict}, _State) ->
  {keep_state_and_data, [postpone]};
%% (only the controller ends fl_sync: handled once training resumes)
fl_sync(cast, {post_train_update, _Data}, _State) ->
  {keep_state_and_data, [postpone]};

fl_sync(cast, Result, State) when element(1, Result) =:= loss; element(1, Result) =:= predictRes ->
  late_result(Result, fl_sync, State);

fl_sync(info, Info, State) ->
  handle_info_event(Info, fl_sync, State);

fl_sync(cast, Data, State) ->
  unknown_message(fl_sync, Data, State).

%% --------------------------------- train ----------------------------------
%% degraded: the backend is still busy with a batch that timed out
train(cast, {sample, SourceName, BatchID, _Tensor}, State = #workerGeneric_state{degraded = true}) ->
  drop_degraded(SourceName, BatchID, State),
  % a dropped batch may be a buffered one: replay the next buffered event
  % (e.g. a buffered end of stream), nothing else would
  continue_train(State);

train(cast, {sample, SourceName, BatchID ,{<<>>, _Type}}, State) ->
  ?LOG_WARNING("Empty sample received , batch id: ~p~n",[BatchID]),
  batch_done(SourceName),
  WorkerStatsEts = get(worker_stats_ets),
  stats:increment_by_value(WorkerStatsEts , empty_batches , 1),
  continue_train(State#workerGeneric_state{nextState = train , currentBatchID = BatchID});

train(cast, {sample, SourceName ,BatchID ,{NerlTensorOfSamples, NerlTensorType}}, State = #workerGeneric_state{modelID = ModelId, distributedBehaviorFunc = DistributedBehaviorFunc, distributedWorkerData = DistributedWorkerData, myName = _MyName}) ->
    DistributedBehaviorFunc(pre_train, {get(generic_worker_ets),DistributedWorkerData}),
    WorkersStatsEts = get(worker_stats_ets),
    stats:increment_by_value(WorkersStatsEts , batches_received_train , 1),
    nif_call(call_to_train, [ModelId , {NerlTensorOfSamples, NerlTensorType} , BatchID , SourceName]),
    {next_state, wait, State#workerGeneric_state{nextState = train, currentBatchID = BatchID, currentSource = SourceName,
                                                 batchSize = batch_size(NerlTensorOfSamples, NerlTensorType)},
     batch_timeout_actions(SourceName, BatchID)};

train(cast, {set_weights, Weights}, State = #workerGeneric_state{modelID = ModelId}) ->
  nif_call(call_to_set_weights, [ModelId, Weights]),
  {next_state, train, State};

train(cast, {post_train_update , Weights}, State = #workerGeneric_state{myName = _MyName, distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  DistributedBehaviorFunc(post_train, {get(generic_worker_ets), Weights}),
  {next_state, train, State};

train(cast, {start_stream , StreamName}, State = #workerGeneric_state{myName = _MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  % a collaborative learning client may wait for the global model before its first batch
  Res = stream_handler(start_stream, train, StreamName, DistributedBehaviorFunc),
  after_controller(Res, train, State);

train(cast, {end_stream , StreamName}, State = #workerGeneric_state{myName = _MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  Res = stream_handler(end_stream, train, StreamName, DistributedBehaviorFunc),
  after_train(Res, State);

train(cast, {fl, Msg}, State) ->
  handle_fl(Msg, train, State);

train(cast, {checkpoint, Op, Dir, ReqId}, State) ->
  checkpoint(Op, Dir, ReqId, State),
  keep_state_and_data;

train(cast, {idle}, State = #workerGeneric_state{myName = MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  update_client_avilable_worker(MyName),
  DistributedBehaviorFunc(pre_idle, {get(generic_worker_ets), train}),
  report_unprocessed_buffer(State),
  erlang:garbage_collect(), % free memory when phase is changed to idle
  {next_state, idle, State#workerGeneric_state{buffer = queue:new(), buffered = 0}};

train(cast, Result, State) when element(1, Result) =:= loss; element(1, Result) =:= predictRes ->
  late_result(Result, train, State);

train(info, Info, State) ->
  handle_info_event(Info, train, State);

train(cast, Data, State) ->
  unknown_message(train, Data, State).

%% -------------------------------- predict ---------------------------------
predict(cast, {sample, SourceName, BatchID, _Tensor}, State = #workerGeneric_state{degraded = true}) ->
  drop_degraded(SourceName, BatchID, State),
  after_predict(predict, State); % a dropped batch may be a buffered one: replay the next buffered event

predict(cast, {sample, SourceName, BatchID, {<<>>, _Type}}, State) ->
  ?LOG_WARNING("Received empty tensor , batch id: ~p",[BatchID]),
  batch_done(SourceName),
  WorkersStatsEts = get(worker_stats_ets),
  stats:increment_bad_messages(WorkersStatsEts),
  % may be a buffered batch: replay the next buffered event (e.g. an end of stream)
  after_predict(predict, State#workerGeneric_state{nextState = predict , currentBatchID = BatchID});

% send predict sample to worker
predict(cast, {sample , SourceName , BatchID , {PredictBatchTensor, Type}}, State = #workerGeneric_state{modelID = ModelId, distributedBehaviorFunc = DistributedBehaviorFunc, distributedWorkerData = DistributedWorkerData}) ->
    DistributedBehaviorFunc(pre_predict, {get(generic_worker_ets),DistributedWorkerData}),
    WorkersStatsEts = get(worker_stats_ets),
    stats:increment_by_value(WorkersStatsEts , batches_received_predict , 1),
    nif_call(call_to_predict, [ModelId , {PredictBatchTensor, Type} , BatchID, SourceName]),
    {next_state, wait, State#workerGeneric_state{nextState = predict , currentBatchID = BatchID, currentSource = SourceName},
     batch_timeout_actions(SourceName, BatchID)};

predict(cast, {start_stream , SourceName}, State = #workerGeneric_state{myName = _MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stream_handler(start_stream, predict, SourceName, DistributedBehaviorFunc),
  {next_state, predict, State};

predict(cast, {end_stream , SourceName}, State = #workerGeneric_state{myName = _MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  stream_handler(end_stream, predict, SourceName, DistributedBehaviorFunc),
  % may be a buffered end of stream: replay what was buffered behind it
  after_predict(predict, State);

predict(cast, {fl, Msg}, State) ->
  handle_fl(Msg, predict, State);

predict(cast, {checkpoint, Op, Dir, ReqId}, State) ->
  checkpoint(Op, Dir, ReqId, State),
  keep_state_and_data;

predict(cast, {idle}, State = #workerGeneric_state{myName = MyName , distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  update_client_avilable_worker(MyName),
  DistributedBehaviorFunc(pre_idle, {get(generic_worker_ets), predict}),
  report_unprocessed_buffer(State),
  erlang:garbage_collect(), % free memory when phase is changed to idle
  {next_state, idle, State#workerGeneric_state{buffer = queue:new(), buffered = 0}};

predict(cast, Result, State) when element(1, Result) =:= loss; element(1, Result) =:= predictRes ->
  late_result(Result, predict, State);

predict(info, Info, State) ->
  handle_info_event(Info, predict, State);

predict(cast, Data, State) ->
  unknown_message(predict, Data, State).

%%%===================================================================
%%% Internal functions
%%%===================================================================

%% Updates the client that worker is available
update_client_avilable_worker(MyName) ->
  gen_statem:cast(get(client_pid),{stateChange,MyName}).

%% a batch of SourceName that ends without a loss / prediction (dropped, empty,
%% failed): the client returns its flow control credit
batch_done(SourceName) ->
  gen_statem:cast(get(client_pid), {batch_done, SourceName}).

%% unexpected messages are logged and counted, never crash the worker
unknown_message(StateName, Data, State) ->
  ?LOG_ERROR("Worker ~p got an unknown message in state ~p: ~p", [State#workerGeneric_state.myName, StateName, Data]),
  stats:increment_bad_messages(get(worker_stats_ets)),
  {keep_state, State}.

%% ---- batch timeout / degraded mode ---------------------------------------------

%% workerBatchTimeoutMs of nerlnetSettings (built-in default without stored settings)
read_batch_timeout_ms() ->
  try nerlSettings:get(?WORKER_SETTING_BATCH_TIMEOUT) of
    Ms when is_integer(Ms), Ms >= 0 -> Ms;
    Other -> ?LOG_WARNING("Invalid ~p ~p - using ~p ms", [?WORKER_SETTING_BATCH_TIMEOUT, Other, ?WORKER_DEFAULT_BATCH_TIMEOUT_MS]),
             ?WORKER_DEFAULT_BATCH_TIMEOUT_MS
  catch _:_ -> ?WORKER_DEFAULT_BATCH_TIMEOUT_MS
  end.

batch_timeout_ms() ->
  ets:lookup_element(get(generic_worker_ets), ?WORKER_ETS_BATCH_TIMEOUT_KEY, ?ETS_KEYVAL_VAL_IDX).

%% state timeout armed with every batch handed to the backend (cancelled by leaving wait)
batch_timeout_actions(SourceName, BatchID) ->
  case batch_timeout_ms() of
    0 -> [];
    Ms -> [{state_timeout, Ms, ?WORKER_BATCH_TIMEOUT_EVENT(SourceName, BatchID)}]
  end.

drop_degraded(SourceName, BatchID, #workerGeneric_state{myName = MyName, timedOutBatch = TimedOut}) ->
  N = count(?WORKER_STATS_BATCHES_DROPPED_DEGRADED, 1),
  batch_done(SourceName),
  % log the first drop and then every 100th
  case N rem 100 of
    1 -> ?LOG_WARNING("Worker ~p degraded (batch ~p timed out): dropped batch ~p of source ~p (~p dropped so far)",
                      [MyName, TimedOut, BatchID, SourceName, N]);
    _ -> ok
  end,
  keep_state_and_data.

%% a result in wait that is not the one of the batch in the backend
foreign_result(Result, #workerGeneric_state{myName = MyName, currentBatchID = CurrentID, currentSource = CurrentSource}) ->
  {BatchID, SourceName} = result_batch(Result),
  count(?WORKER_STATS_LATE_NIF_RESULTS, 1),
  ?LOG_WARNING("Worker ~p: result of batch ~p of source ~p discarded (waiting for batch ~p of source ~p)",
               [MyName, BatchID, SourceName, CurrentID, CurrentSource]),
  keep_state_and_data.

%% a train / predict result outside wait: the result of a batch that timed out
late_result(Result, StateName, State = #workerGeneric_state{myName = MyName, timedOutBatch = TimedOut}) ->
  {BatchID, SourceName} = result_batch(Result),
  count(?WORKER_STATS_LATE_NIF_RESULTS, 1),
  case TimedOut of
    {SourceName, BatchID} ->
      ?LOG_WARNING("Worker ~p: late result of batch ~p of source ~p discarded (state ~p) - leaving degraded mode",
                   [MyName, BatchID, SourceName, StateName]);
    _ ->
      ?LOG_WARNING("Worker ~p: unexpected result of batch ~p of source ~p discarded (state ~p, timed out batch ~p)",
                   [MyName, BatchID, SourceName, StateName, TimedOut])
  end,
  % the backend is free again: checkpoint requests deferred while degraded are handled now
  {keep_state, State#workerGeneric_state{degraded = false, timedOutBatch = undefined}, take_pending_checkpoints()}.

result_batch({loss, _Loss, _Time, BatchID, SourceName}) -> {BatchID, SourceName};
result_batch({predictRes, _Pred, _Type, _Time, BatchID, SourceName}) -> {BatchID, SourceName};
result_batch(_Other) -> {undefined, undefined}.

%% worker statistics counter (keys outside the stats module defaults are created on first use)
count(Key, N) ->
  try ets:update_counter(get(worker_stats_ets), Key, N, {Key, 0})
  catch error:badarg -> 0
  end.

%% ---- collaborative learning --------------------------------------------------

%% a collaborative learning message, at a batch boundary
handle_fl(Msg, StateName, State = #workerGeneric_state{distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  Res = DistributedBehaviorFunc(fl, {get(generic_worker_ets), Msg}),
  after_controller(Res, StateName, State).

%% timers armed by controllers (erlang:send_after to the worker) and other info messages
handle_info_event({fl_timer, _Kind, _Ref}, wait, _State) ->
  {keep_state_and_data, [postpone]};
handle_info_event(Info = {fl_timer, _Kind, _Ref}, StateName, State = #workerGeneric_state{distributedBehaviorFunc = DistributedBehaviorFunc}) ->
  Res = DistributedBehaviorFunc(fl_timeout, {get(generic_worker_ets), Info}),
  after_controller(Res, StateName, State);
handle_info_event(Info, _StateName, _State) ->
  ?LOG_WARNING("Worker ignored info message ~p", [Info]),
  keep_state_and_data.

%% controller answers: resume (leave fl_sync) | fl_sync (wait for a global model) | ok
after_controller(resume, fl_sync, State) -> continue_train(State);
after_controller(?WORKER_STATE_FL_SYNC, StateName, State) when StateName =:= train; StateName =:= fl_sync ->
  {next_state, fl_sync, State};
after_controller(_Other, _StateName, State) -> {keep_state, State}.

%% next state after a trained batch / end of stream: train (replaying buffered events) or fl_sync
after_train(?WORKER_STATE_FL_SYNC, State) -> {next_state, fl_sync, State};
after_train(wait, State) -> {next_state, fl_sync, State}; % legacy controllers ask to wait for weights
after_train(_Train, State) -> continue_train(State).

merge_next(?WORKER_STATE_FL_SYNC, _EndStreamResults) -> ?WORKER_STATE_FL_SYNC;
merge_next(wait, _EndStreamResults) -> ?WORKER_STATE_FL_SYNC;
merge_next(Next, EndStreamResults) ->
  case lists:member(?WORKER_STATE_FL_SYNC, EndStreamResults) of
    true -> ?WORKER_STATE_FL_SYNC;
    false -> Next
  end.

%% train state, replaying the oldest buffered event first
continue_train(State = #workerGeneric_state{buffer = Q}) ->
  case queue:out(Q) of
    {empty, _} -> {next_state, train, State};
    {{value, Event}, Q1} ->
      Buffered = case element(1, Event) of
                   sample -> State#workerGeneric_state.buffered - 1;
                   _ -> State#workerGeneric_state.buffered
                 end,
      {next_state, train, State#workerGeneric_state{buffer = Q1, buffered = max(Buffered, 0)}, [{next_event, cast, Event}]}
  end.

%% predict state after a prediction, replaying the oldest buffered event first
after_predict(predict, State = #workerGeneric_state{buffer = Q}) ->
  case queue:out(Q) of
    {empty, _} -> {next_state, predict, State};
    {{value, Event}, Q1} ->
      Buffered = case element(1, Event) of
                   sample -> State#workerGeneric_state.buffered - 1;
                   _ -> State#workerGeneric_state.buffered
                 end,
      {next_state, predict, State#workerGeneric_state{buffer = Q1, buffered = max(Buffered, 0)}, [{next_event, cast, Event}]}
  end;
after_predict(NextState, State) -> {next_state, NextState, State}.

%% on_wait policy of a worker without a controller policy: with flow control
%% (nerlnetSettings flowControl) a source has up to initialCredits batches in
%% flight per client, which the worker buffers instead of dropping
default_on_wait() ->
  case catch nerlSettings:get(flowControl) of
    #{enabled := true, initialCredits := Credits} when is_integer(Credits), Credits > 0 -> {buffer, Credits};
    _ -> {?WORKER_DEFAULT_ON_WAIT, ?WORKER_DEFAULT_BUFFER_LIMIT}
  end.

%% a batch arrived while the worker waits
on_wait_batch(BatchTuple, State = #workerGeneric_state{lastPhase = LastPhase, buffered = Buffered}) ->
  GenWorkerEts = get(generic_worker_ets),
  Policy = ets:lookup_element(GenWorkerEts, ?WORKER_ETS_ON_WAIT_KEY, ?ETS_KEYVAL_VAL_IDX),
  Limit = ets:lookup_element(GenWorkerEts, ?WORKER_ETS_BUFFER_LIMIT_KEY, ?ETS_KEYVAL_VAL_IDX),
  case (LastPhase =:= train orelse LastPhase =:= predict) andalso Policy =/= block andalso Buffered < Limit of
    true ->
      stats:increment_by_value(get(worker_stats_ets), batches_buffered, 1),
      enqueue(BatchTuple, State#workerGeneric_state{buffered = Buffered + 1});
    false ->
      batch_done(element(2, BatchTuple)),
      case LastPhase of
        train -> ets:update_counter(get(worker_stats_ets), batches_dropped_train , 1);
        predict -> ets:update_counter(get(worker_stats_ets), batches_dropped_predict , 1);
        _ -> ok
      end,
      State
  end.

enqueue(Event, State = #workerGeneric_state{buffer = Q}) ->
  State#workerGeneric_state{buffer = queue:in(Event, Q)}.

end_stream_event(StreamName) -> {end_stream, StreamName}.

%% buffered batches that were never trained (phase ended) are counted as dropped
report_unprocessed_buffer(#workerGeneric_state{buffered = 0}) -> ok;
report_unprocessed_buffer(#workerGeneric_state{buffered = N, myName = MyName, lastPhase = LastPhase}) ->
  ?LOG_WARNING("Worker ~p: ~p buffered batches were not processed before the phase ended", [MyName, N]),
  Key = case LastPhase of predict -> batches_dropped_predict; _ -> batches_dropped_train end,
  ets:update_counter(get(worker_stats_ets), Key, N).

%% number of samples (rows) of a batch NerlTensor, 1 when unknown
batch_size(Binary, Type) ->
  try nerlFedTensor:dims({Binary, Type}) of
    {X, _Y, _Z} when is_integer(X), X > 0 -> X;
    _ -> 1
  catch _:_ -> 1
  end.

%% ---- streams -------------------------------------------------------------------

stream_handler(StreamPhase , ModelPhase , StreamName , DistributedBehaviorFunc) ->
  GenWorkerEts = get(generic_worker_ets),
  MyName = ets:lookup_element(GenWorkerEts, worker_name, ?ETS_KEYVAL_VAL_IDX),
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  ActiveStreams = ets:lookup_element(GenWorkerEts, active_streams, ?ETS_KEYVAL_VAL_IDX),
  NewActiveStreams =
      case StreamPhase of
          start_stream -> ActiveStreams ++ [{MyName, StreamName}];
          end_stream -> gen_statem:cast(ClientPid, {stream_ended, {MyName, StreamName}}),
                        ActiveStreams -- [{MyName, StreamName}]
      end,
  ets:update_element(GenWorkerEts, active_streams, {?ETS_KEYVAL_VAL_IDX, NewActiveStreams}),
  DistributedBehaviorFunc(StreamPhase, {GenWorkerEts, [StreamName , ModelPhase]}).

%% handles the end_stream messages that arrived during the last batch; returns the controller results
handle_end_stream_waiting_list(DistributedBehaviorFunc, ModelPhase) ->
  EndStreamWaitingList = ets:lookup_element(get(generic_worker_ets), end_streams_waiting_list, ?ETS_KEYVAL_VAL_IDX),
  Func = fun(StreamName) ->
            Res = stream_handler(end_stream, ModelPhase, StreamName, DistributedBehaviorFunc),
            CurrentEndStreamWaitingList = ets:lookup_element(get(generic_worker_ets), end_streams_waiting_list, ?ETS_KEYVAL_VAL_IDX),
            NewEndStreamWaitingList = CurrentEndStreamWaitingList -- [StreamName],
            ets:update_element(get(generic_worker_ets), end_streams_waiting_list, {?ETS_KEYVAL_VAL_IDX, NewEndStreamWaitingList}),
            Res
          end,
  lists:map(Func, EndStreamWaitingList).

%% ---- checkpoints ---------------------------------------------------------------

%% saveModels / loadModels for this worker (Dir: resolved and checked by the
%% client, nerlCheckpoint): <Dir>/<worker>.pt | .onnx; the result goes back to
%% the client as {checkpoint_done, ReqId, Worker, Op, {ok, File} | {error, Reason}}
%% Degraded (the backend is still busy with a batch that timed out): a save /
%% load would wait for the backend's lock and the worker would stop answering
%% (phase changes included) for as long as that batch runs. The request is
%% kept and handled when the late result arrives (late_result/3); a backend
%% that never answers leaves it to the main server's checkpoint deadline.
checkpoint(Op, Dir, ReqId, #workerGeneric_state{myName = MyName, degraded = true, timedOutBatch = TimedOut}) ->
  ?LOG_WARNING("Worker ~p: model ~p deferred until the backend returns batch ~p", [MyName, Op, TimedOut]),
  put(?PENDING_CHECKPOINTS_KEY, pending_checkpoints() ++ [{checkpoint, Op, Dir, ReqId}]);
checkpoint(Op, Dir, ReqId, #workerGeneric_state{myName = MyName, modelID = ModelId, nifModule = Module}) ->
  File = nerlCheckpoint:worker_file(Dir, MyName, Module),
  Result = try checkpoint_op(Op, Module, ModelId, File)
           catch Class:Reason -> {error, {Class, Reason}}
           end,
  case Result of
    {ok, _} -> ?LOG_NOTICE("Worker ~p: model ~p ~ts", [MyName, done_word(Op), File]);
    {error, Why} -> ?LOG_ERROR("Worker ~p: model ~p ~ts failed: ~p", [MyName, Op, File, Why])
  end,
  gen_statem:cast(get(client_pid), {checkpoint_done, ReqId, MyName, Op, Result}).

pending_checkpoints() ->
  case get(?PENDING_CHECKPOINTS_KEY) of
    undefined -> [];
    Pending -> Pending
  end.

%% checkpoint requests deferred while degraded, as events of the current state
%% (handled at once in idle / train / predict, postponed in fl_sync)
take_pending_checkpoints() ->
  Pending = pending_checkpoints(),
  erase(?PENDING_CHECKPOINTS_KEY),
  [{next_event, cast, Request} || Request <- Pending].

done_word(save) -> saved_to;
done_word(load) -> loaded_from.

%% saved under a temporary name next to the file and renamed when complete: a
%% save that fails or stops half way (disk full, node stopped) never replaces
%% or truncates the checkpoint saved before
checkpoint_op(save, Module, ModelId, File) ->
  case filelib:ensure_dir(File) of
    ok ->
      Partial = partial_file(File),
      Result = try nif_result(Module:save_model_nif(ModelId, Partial), File)
               catch Class:Reason0 -> {error, {Class, Reason0}}
               end,
      case Result of
        {ok, _} ->
          case file:rename(Partial, File) of
            ok -> {ok, File};
            {error, RenameReason} -> _ = file:delete(Partial), {error, {rename, RenameReason}}
          end;
        Error -> _ = file:delete(Partial), Error
      end;
    {error, Reason} -> {error, {mkdir, Reason}}
  end;
checkpoint_op(load, Module, ModelId, File) ->
  case erlang:function_exported(Module, load_model_nif, 2) of
    false -> {error, load_not_supported_by_backend};
    true ->
      case filelib:is_regular(File) of
        true -> nif_result(Module:load_model_nif(ModelId, File), File);
        false -> {error, no_such_checkpoint}
      end
  end;
checkpoint_op(Op, _Module, _ModelId, _File) -> {error, {unknown_checkpoint_op, Op}}.

%% <dir>/<worker>.partial-<N>.pt | .onnx (same directory: the rename is atomic;
%% same extension: backends may choose the format by it)
partial_file(File) ->
  filename:rootname(File) ++ ".partial-" ++ integer_to_list(erlang:unique_integer([positive])) ++ filename:extension(File).

nif_result(ok, File) -> {ok, File};
nif_result({error, Reason}, _File) -> {error, Reason};
nif_result(Other, _File) -> {error, Other}.

%% {Path | none, TrainParams without init_checkpoint}
take_init_checkpoint(TrainParams) when is_map(TrainParams) ->
  case maps:take(?WORKER_TRAIN_PARAM_INIT_CHECKPOINT, TrainParams) of
    {Path, Rest} -> {Path, Rest};
    error -> {none, TrainParams}
  end;
take_init_checkpoint(TrainParams) -> {none, TrainParams}.

%% train param init_checkpoint: the worker starts from saved weights (libtorch);
%% a checkpoint that cannot be read fails the worker like a bad model would
load_init_checkpoint(_WorkerName, _ModelId, none) -> ok;
load_init_checkpoint(WorkerName, ModelId, Path) ->
  Module = get_backend_module(),
  Result = case nerlCheckpoint:init_checkpoint_file(Path) of
             {ok, File} -> checkpoint_op(load, Module, ModelId, File);
             Error -> Error
           end,
  case Result of
    {ok, File2} -> ?LOG_NOTICE("Worker ~p starts from checkpoint ~ts", [WorkerName, File2]);
    {error, Reason} ->
      ?LOG_ERROR("Worker ~p: init_checkpoint ~p cannot be loaded: ~p", [WorkerName, Path, Reason]),
      exit({init_checkpoint_failed, Reason})
  end.

%% ---- backend -------------------------------------------------------------------

get_backend_module() ->
  case get(nif_module) of
    undefined -> ets:lookup_element(get(generic_worker_ets), nif_module, ?ETS_KEYVAL_VAL_IDX);
    Module -> Module
  end.

nif_call(Function, Args) when is_atom(Function), is_list(Args) ->
  Module = get_backend_module(),
  erlang:apply(Module, Function, Args).

%% backend NIF module of a worker: libtorch (primary) or ONNX Runtime
%% ({backend_module, Module} plugs a test double with the same interface)
select_infra_module({backend_module, Module}) when is_atom(Module) -> Module;
select_infra_module(InfraType) ->
  case normalize_infra_type(InfraType) of
    torch -> nerlTorchNIF;
    onnx -> nerlOnnxNIF;
    Other ->
      ?LOG_ERROR("Unsupported infrastructure type ~p~n", [InfraType]),
      exit({unsupported_infra_type, Other})
  end.

%% "opennn" / "0" / missing (legacy definitions) run on libtorch
normalize_infra_type(Value) when is_list(Value) ->
  case string:lowercase(string:trim(Value)) of
    "" -> torch;
    "0" -> torch;
    "opennn" -> torch;
    "onn" -> torch;
    "torch" -> torch;
    "2" -> torch;
    "onnx" -> onnx;
    "3" -> onnx;
    Lower -> Lower
  end;
normalize_infra_type(Value) when is_atom(Value) -> normalize_infra_type(atom_to_list(Value));
normalize_infra_type(Value) when is_binary(Value) -> normalize_infra_type(binary_to_list(Value));
normalize_infra_type(Value) when is_integer(Value) -> normalize_infra_type(integer_to_list(Value));
normalize_infra_type(Other) -> Other.
