%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 14. Apr 2021 9:57 AM
%%%-------------------------------------------------------------------
-module(clientStatem).
-author("kapelnik").
-include("../nerl_tools.hrl").
-include("../Stats/stats.hrl").
-behaviour(gen_statem).

%% API
-export([start_link/1, predict/3]).

%% gen_statem callbacks
-export([init/1, format_status/1, handle_event/4, terminate/3,
  code_change/4, callback_mode/0, idle/3, training/3,waitforWorkers/3]).


-import(clientWorkersFunctions,[createWorkers/2]).
-import(nerlTensor,[validate_nerltensor_erl/1]).


-define(ETS_KV_VAL_IDX, 2). % key value pairs --> value index is 2
-define(WORKER_PID_IDX, 1).
-define(W2W_PID_IDX, 2).
-define(SERVER, ?MODULE).
-define(MEMORY_SAMPLE_INTERVAL_MS, 1000). % memory usage sampling period during a phase
-define(FL_ROUND_ACTION, "flRound").      % apiServer route of collaborative learning round records
-define(GOSSIP_MIX_ACTION, "gossipMix").  % apiServer route of gossip mix records
%% loss reports are sent to the main server in batches (lossFunctionBatch)
-define(LOSS_BATCH_ACTION, "lossFunctionBatch").
-define(LOSS_BATCH_SIZE, 16).              % flush after this many loss reports
-define(LOSS_BATCH_FLUSH_MS, 500).         % ... or after this time
-define(CREDIT_ACTION, "credit").          % flow control (K12): credits back to a source

%% client ETS table: {WorkerName, WorkerPid, WorkerArgs, TimingTuple}
%   myName - Client Name,
%   federatedServer - fed server name,
%   workersMap - this clients workers on this machine, each entry holds: WorkerName, WorkerPid, WorkerArgs, {0,0,0.0} (timing map), MissedBatches
%   NerlnetGraph, all connections needed for this client
%   msgCounter - gather messages statistics
%   timingMap - gather Timing statistics: timingMap = #{{WorkerName1=>{LastBatchReceivedTime,totalBatches,AverageTrainingime},{Worker2,..}, ...}

-record(client_statem_state, {myName, etsRef,nextState,waitforWorkers=[]}).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc Creates a gen_statem process which calls Module:init/1 to
%% initialize. To ensure a synchronized start-up procedure, this
%% function does not return until Module:init/1 has returned.

%%Arguments from Cowboy Server
%%return gen_statem's Pid to Cowboy Server
%%Client_StateM_Args= {self(),RouterPort},
start_link(Args) ->
  nerl_tools:setup_logger(?MODULE),
  {ok,Pid} = gen_statem:start_link(?MODULE, Args, []),
  Pid.

%%%===================================================================
%%% gen_statem callbacks
%%%===================================================================

%% @private
%% @doc Whenever a gen_statem is started using gen_statem:start/[3,4] or
%% gen_statem:start_link/[3,4], this function is called by the new
%% process to initialize.
%% initialize and go to state - idle


%%  NerlClientsArgs=[{MyName,Workers,ConnectionsMap},...], Workers = list of maps of name and args
%%  init nerlClient with given workers and parameters, and build a map :#{workerName=>WorkerPid,...}
init({MyName,NerlnetGraph, ClientWorkers , WorkerShaMap , WorkerToClientMap , ShaToModelArgsMap}) ->
  inets:start(),
  nerl_tools:preload_protocol_modules(), % atoms of inter-entity messages must exist ([safe] decoding)
  ?LOG_INFO("Client ~p is connected to: ~p~n",[MyName, [digraph:vertex(NerlnetGraph,Vertex) || Vertex <- digraph:out_neighbours(NerlnetGraph,MyName)]]),
  % nerl_tools:start_connection([digraph:vertex(NerlnetGraph,Vertex) || Vertex <- digraph:out_neighbours(NerlnetGraph,MyName)]),
  EtsRef = ets:new(client_data, [set, public]), %% client_data is responsible for functional attributes
  EtsStats = ets:new(ets_stats, [set]), %% ets_stats is responsible for holding all the ets stats (client + workers)
  ClientStatsEts = stats:generate_stats_ets(), %% client stats ets inside ets_stats
  % TODO add flag to control generate performance stats ets
  ClientPerformanceEts = stats:generate_performance_stats_ets(), %% client performance stats ets inside ets_stats
  ets:insert(EtsStats, {MyName, ClientStatsEts}),
  ets:insert(EtsStats, {performance_stats, ClientPerformanceEts}),
  put(ets_stats, EtsStats),
  ets:insert(EtsRef, {workerToClient, WorkerToClientMap}), % All workers in the network (map to their client)
  ets:insert(EtsRef, {workersNames, ClientWorkers}), % All THIS Client's workers
  ets:insert(EtsRef, {nerlnetGraph, NerlnetGraph}),
  ets:insert(EtsRef, {myName, MyName}),
  MyWorkersToShaMap = maps:filter(fun(Worker , _SHA) -> lists:member(Worker , ClientWorkers) end , WorkerShaMap),
  ets:insert(EtsRef, {workers_to_sha_map, MyWorkersToShaMap}),
  ets:insert(EtsRef, {sha_to_models_map , ShaToModelArgsMap}),
  ets:insert(EtsRef, {w2wcom_pids, #{}}),
  ets:insert(EtsRef, {all_workers_done, false}),
  ets:insert(EtsRef, {num_of_fed_servers, 0}), % Will stay 0 if non-federated
  {MyRouterHost,MyRouterPort} = nerl_tools:getShortPath(MyName,?MAIN_SERVER_ATOM, NerlnetGraph),
  ets:insert(EtsRef, {my_router,{MyRouterHost,MyRouterPort}}),
  ets:insert(EtsRef, {monitoring_workers_done_running, false}),
  clientWorkersFunctions:create_workers(MyName , EtsRef , ShaToModelArgsMap , EtsStats),
  %% send pre_idle signal to workers
  WorkersNames = clientWorkersFunctions:get_workers_names(EtsRef),
  Pids = [clientWorkersFunctions:get_worker_pid(EtsRef , WorkerName) || WorkerName <- WorkersNames],
  [gen_statem:cast(WorkerPid, {pre_idle}) || WorkerPid <- Pids],
  NumOfFedServers = ets:lookup_element(EtsRef, num_of_fed_servers, ?DATA_IDX), % When non-federated exp this value is 0
  ets:insert(EtsRef, {num_of_training_workers, length(ClientWorkers) - NumOfFedServers}), % This number will not change 
  ets:insert(EtsRef, {training_workers, 0}), % will be updated in idle -> training & end_stream
  ets:insert(EtsRef, {active_workers_streams, []}),
  % update dictionary
  WorkersEts = ets:lookup_element(EtsRef , workers_ets , ?DATA_IDX),
  put(workers_ets, WorkersEts),
  put(nerlnetGraph, NerlnetGraph),
  put(client_data, EtsRef),
  put(ets_stats, EtsStats),
  put(client_stats_ets , ClientStatsEts),
  put(performance_stats_ets , ClientPerformanceEts),
  put(my_pid , self()),
  %% outgoing messages are queued on this client's link senders (per-link stats in the client stats)
  nerlTransport:register_entity(MyName, #{graph => NerlnetGraph, stats_ets => ClientStatsEts}),
  nerlTransport:set_origin(MyName),

  {ok, idle, #client_statem_state{myName= MyName, etsRef = EtsRef}}.

%% @private
%% @doc This function is called by a gen_statem when it needs to find out the callback mode of the callback module.
callback_mode() -> state_functions.

%% @private
%% @doc Called (1) whenever sys:get_status/1,2 is called by gen_statem or
%% (2) when gen_statem terminates abnormally.
%% This callback is optional.
format_status(Status) -> Status.

%% ==============STATES=================
waitforWorkers(cast, In = {stateChange,WorkerName}, State = #client_statem_state{myName = MyName,waitforWorkers = WaitforWorkers,nextState = NextState, etsRef = _EtsRef}) ->
  NewWaitforWorkers = WaitforWorkers -- [WorkerName],
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  case NewWaitforWorkers of % TODO Guy here we need to check for keep alive with workers
    [] ->   send_client_is_ready(MyName), % when all workers done their work
            stats:increment_messages_sent(ClientStatsEts),
            ?LOG_INFO("Client ~p and its workers are ready~n",[MyName]),
            {next_state, NextState, State#client_statem_state{waitforWorkers = []}};
    _  ->   {next_state, waitforWorkers, State#client_statem_state{waitforWorkers = NewWaitforWorkers}}
  end;

waitforWorkers(cast, In = {worker_to_worker_msg, FromWorker, ToWorker, Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  handle_w2w_msg(EtsRef, FromWorker, ToWorker, Data),
  {keep_state, State};

%% statistics are answered in every state (the main server waits for every entity)
waitforWorkers(cast, {statistics}, State) ->
  send_statistics(State),
  {keep_state, State};

%% a phase change of the main server; other 1-tuples are not phases and must not
%% be forwarded to the workers as one (they never acknowledge it: the client would wait forever)
waitforWorkers(cast, In = {NewState}, State = #client_statem_state{myName = _MyName, etsRef = EtsRef})
  when NewState =:= training; NewState =:= predict; NewState =:= idle ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  % ?LOG_INFO("~p in waiting going to state ~p~n",[MyName, State]),
  Workers =  clientWorkersFunctions:get_workers_names(EtsRef),
  cast_message_to_workers(EtsRef, {NewState}), %% This function increments the number of sent messages in stats ets
  {next_state, waitforWorkers, State#client_statem_state{nextState = NewState, waitforWorkers = Workers}};


waitforWorkers(cast, EventContent, State = #client_statem_state{myName = MyName, etsRef = EtsRef}) ->
  case common_event(EventContent, EtsRef) of
    handled -> {keep_state, State};
    not_handled ->
      ClientStatsEts = get(client_stats_ets),
      stats:increment_messages_received(ClientStatsEts),
      stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(EventContent)),
      ?LOG_WARNING("client ~p waitforWorkers ignored!!!:  ~p ~n",[MyName, EventContent]),
      {next_state, waitforWorkers, State}
  end;

waitforWorkers(info, Info, State) -> handle_info_event(Info, waitforWorkers, State).
  

%% initiating workers when they include federated workers. init stage == handshake between federated worker client and server
idle(cast, In = {worker_to_worker_msg, FromWorker, ToWorker, Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  handle_w2w_msg(EtsRef, FromWorker, ToWorker, Data),
  {keep_state, State};

idle(cast, _In = {statistics}, State) ->
  send_statistics(State),
  erlang:garbage_collect(), % free memory when phase is changed to idle
  {next_state, idle, State};

% Main Server triggers this state
idle(cast, In = {training}, State = #client_statem_state{myName = _MyName, etsRef = EtsRef}) ->
  erlang:garbage_collect(), % free memory when phase is changed to training
  ClientStatsEts = get(client_stats_ets),
  PerformanceStatsEts = get(performance_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  ets:update_element(EtsRef, all_workers_done, {?DATA_IDX, false}),
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, []}), % streams of a new phase
  reset_credit_counts(), % sources start the phase with fresh credits
  MessageToCast = {training},
  cast_message_to_workers(EtsRef, MessageToCast),
  stats:performance_stats_reset(PerformanceStatsEts),
  stats:communication_stats_reset(ClientStatsEts),
  stats:tic(ClientStatsEts, time_train_total),
  stats:reset_query_cpu_util_cores(),
  start_memory_sampling(train),
  {next_state, waitforWorkers, State#client_statem_state{waitforWorkers =  clientWorkersFunctions:get_workers_names(EtsRef), nextState = training}};

idle(cast, In = {predict}, State = #client_statem_state{etsRef = EtsRef}) ->
  erlang:garbage_collect(), % free memory when phase is changed to predict
  ClientStatsEts = get(client_stats_ets),
  PerformanceStatsEts = get(performance_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  ets:update_element(EtsRef, all_workers_done, {?DATA_IDX, false}), % a new phase: workers are not done
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, []}), % streams of a new phase
  reset_credit_counts(), % sources start the phase with fresh credits
  MessageToCast = {predict},
  cast_message_to_workers(EtsRef, MessageToCast),
  stats:performance_stats_reset(PerformanceStatsEts),
  stats:communication_stats_reset(ClientStatsEts),
  stats:tic(ClientStatsEts, time_predict_total), 
  stats:reset_query_cpu_util_cores(),
  start_memory_sampling(predict),
  {next_state, waitforWorkers, State#client_statem_state{waitforWorkers = clientWorkersFunctions:get_workers_names(EtsRef),nextState = predict}};

idle(cast, EventContent, State = #client_statem_state{etsRef = EtsRef , myName = MyName}) ->
  case common_event(EventContent, EtsRef) of
    handled -> {keep_state, State};
    not_handled ->
      ClientStatsEts = get(client_stats_ets),
      stats:increment_bad_messages(ClientStatsEts),
      ?LOG_WARNING("~p Unrecognized Message!!!:  ~p",[MyName , EventContent]),
      {keep_state, State}
  end;

idle(info, Info, State) -> handle_info_event(Info, idle, State).

%% passing Data from worker to worker e.g. (FedClient to FedServer)
training(cast, MessageIn = {update, {From, To, Data}}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(MessageIn)),
  WorkerOfThisClient = ets:member(EtsRef, To),
  if WorkerOfThisClient -> 
    TargetWorkerPID = ets:lookup_element(EtsRef, To, ?WORKER_PID_IDX),
    gen_statem:cast(TargetWorkerPID,{update,From,To, Data}),
    stats:increment_messages_sent(ClientStatsEts),
    stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(Data));
  true ->
    DestClient = maps:get(To, ets:lookup_element(EtsRef, workerToClient, ?ETS_KV_VAL_IDX)),
    MessageBody = term_to_binary({DestClient, update, {From, To, Data}}),
    {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
    nerl_tools:http_router_request(RouterHost, RouterPort, [DestClient], atom_to_list(pass), MessageBody),
    stats:increment_messages_sent(ClientStatsEts),
    stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(MessageBody))
  end,
  {keep_state, State};


training(cast, In = {worker_to_worker_msg, FromWorker, ToWorker, Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  handle_w2w_msg(EtsRef, FromWorker, ToWorker, Data),
  {keep_state, State};
  
% TODO Validate this state - sample and empty list 
training(cast, _In = {sample,[]}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_bad_messages(ClientStatsEts),
  ?LOG_ERROR("client got empty Vector",[]),
  {next_state, training, State#client_statem_state{etsRef = EtsRef}};

training(cast, In = {sample,Body}, State = #client_statem_state{etsRef = EtsRef}) ->
  sample(EtsRef, In, Body),
  {next_state, training, State#client_statem_state{etsRef = EtsRef}};

%% one batch of a source for several workers (casting policy, sent once per client: batchMulti)
training(cast, In = {sample_multi, Body}, State = #client_statem_state{etsRef = EtsRef}) ->
  sample_multi(EtsRef, In, Body),
  {next_state, training, State};

% This action is used for start_stream triggered from a clients' worker and not source
training(cast, {start_stream , {worker, WorkerName, TargetPair}}, State = #client_statem_state{etsRef = EtsRef}) ->
  ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, ListOfActiveWorkersSources ++ [{WorkerName, TargetPair}]}),
  {keep_state, State};

% This action is used for start_stream triggered from a source per worker
training(cast, In = {start_stream , Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  source_stream(start_stream, EtsRef, In, Data),
  {keep_state, State};


training(cast, In = {end_stream , Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  source_stream(end_stream, EtsRef, In, Data),
  {keep_state, State};

training(cast, In = {stream_ended , Pair}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
  UpdatedListOfActiveWorkersSources = ListOfActiveWorkersSources -- [Pair],
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, UpdatedListOfActiveWorkersSources}),
  case length(UpdatedListOfActiveWorkersSources) of 
    0 ->  ets:update_element(EtsRef, all_workers_done, {?DATA_IDX, true});
    _ ->  ok
  end,
  {next_state, training, State#client_statem_state{etsRef = EtsRef}};

% From MainServer
training(cast, In = {idle}, State = #client_statem_state{myName = MyName, etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  ClientPerformanceEts = get(performance_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  MessageToCast = {idle},
  WorkersDone = workers_done(EtsRef),
  case WorkersDone of
    true ->   flush_loss(),
              cast_message_to_workers(EtsRef, MessageToCast),
              Workers =  clientWorkersFunctions:get_workers_names(EtsRef),
              ?LOG_INFO("~p sent idle to workers: ~p , waiting for confirmation...~n",[MyName, ets:lookup_element(EtsRef, workersNames, ?DATA_IDX)]),
              Elapsed = stats:toc(ClientStatsEts, time_train_total),
              stats:increment_time_train_total(ClientPerformanceEts, Elapsed),
              stats:update_cpu_util_per_core(ClientPerformanceEts, train), % Update CPU utilization for training phase
              {next_state, waitforWorkers, State#client_statem_state{etsRef = EtsRef, waitforWorkers = Workers , nextState = idle}};
    false ->  MyPid = get(my_pid),
              start_monitor_workers_done(EtsRef, MyPid),
              {keep_state, State#client_statem_state{etsRef = EtsRef}}
  end;

training(cast, {statistics}, State) ->
  send_statistics(State),
  {keep_state, State};

training(cast, _In = {predict}, State = #client_statem_state{myName = MyName, etsRef = EtsRef}) ->
  ?LOG_ERROR("Wrong request , client ~p can't go from training to predict directly", [MyName]),
  {next_state, training, State#client_statem_state{etsRef = EtsRef}};


training(cast, In = {loss, WorkerName ,SourceName ,LossTensor ,TimeNIF , WorkerToken,BatchID ,BatchTS}, State = #client_statem_state{myName = MyName,etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  ClientPerformanceEts = get(performance_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  stats:increment_time_train_active(ClientPerformanceEts, trunc(TimeNIF)), % in microseconds
  MessageBody = {WorkerName , SourceName , LossTensor , TimeNIF , WorkerToken, BatchID , BatchTS},
  buffer_loss(MessageBody), % sent to the main server as lossFunctionBatch
  batch_consumed(EtsRef, SourceName), % flow control: the worker is done with this batch
  stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(MessageBody)),
  {next_state, training, State#client_statem_state{myName = MyName,etsRef = EtsRef}};

training(cast, EventContent, State = #client_statem_state{etsRef = EtsRef, myName = MyName}) ->
  case common_event(EventContent, EtsRef) of
    handled -> {keep_state, State};
    not_handled ->
      ?LOG_WARNING("client ~p training ignored!!!:  ~p ~n!!!",[MyName, EventContent]),
      ClientStatsEts = get(client_stats_ets),
      stats:increment_bad_messages(ClientStatsEts),
      stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(EventContent)),
      {next_state, training, State#client_statem_state{etsRef = EtsRef}}
  end;

training(info, Info, State) -> handle_info_event(Info, training, State).

predict(cast, In = {sample,Body}, State = #client_statem_state{etsRef = EtsRef}) ->
  sample(EtsRef, In, Body),
  {next_state, predict, State#client_statem_state{etsRef = EtsRef}};

predict(cast, In = {sample_multi, Body}, State = #client_statem_state{etsRef = EtsRef}) ->
  sample_multi(EtsRef, In, Body),
  {next_state, predict, State};

% This action is used for start_stream triggered from a clients' worker and not source
predict(cast, {start_stream , {worker, WorkerName, TargetName}}, State = #client_statem_state{etsRef = EtsRef}) ->
  ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, ListOfActiveWorkersSources ++ [{WorkerName, TargetName}]}),
  {keep_state, State};

% This action is used for start_stream triggered from a source per worker
predict(cast, In = {start_stream , Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  source_stream(start_stream, EtsRef, In, Data),
  {keep_state, State};

predict(cast, In = {end_stream , Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  source_stream(end_stream, EtsRef, In, Data),
  {keep_state, State};

predict(cast, In = {stream_ended , Pair}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
  UpdatedListOfActiveWorkersSources = ListOfActiveWorkersSources -- [Pair],
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, UpdatedListOfActiveWorkersSources}),
  case length(UpdatedListOfActiveWorkersSources) of 
    0 ->  ets:update_element(EtsRef, all_workers_done, {?DATA_IDX, true});
    _ ->  ok
  end,
  {next_state, predict, State#client_statem_state{etsRef = EtsRef}};


% From MainServer
predict(cast, In = {idle}, State = #client_statem_state{myName = MyName, etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  ClientPerformanceEts = get(performance_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  MessageToCast = {idle},
  WorkersDone = workers_done(EtsRef),
  case WorkersDone of
    true ->   cast_message_to_workers(EtsRef, MessageToCast),
              Workers =  clientWorkersFunctions:get_workers_names(EtsRef),
              ?LOG_INFO("~p sent idle to workers: ~p , waiting for confirmation...~n",[MyName, ets:lookup_element(EtsRef, workersNames, ?DATA_IDX)]),
              Elapsed = stats:toc(ClientStatsEts, time_predict_total),
              stats:increment_time_predict_total(ClientPerformanceEts, Elapsed),
              stats:update_cpu_util_per_core(ClientPerformanceEts, predict), % Update CPU utilization for predict phase
              {next_state, waitforWorkers, State#client_statem_state{etsRef = EtsRef, waitforWorkers = Workers , nextState = idle}};
    false ->  
              MyPid = get(my_pid),
              start_monitor_workers_done(EtsRef, MyPid), % ← Pass EtsRef
              {keep_state, State}
  end;

predict(cast, In = {predictRes,WorkerName, SourceName ,{PredictNerlTensor, NetlTensorType} , TimeTook , WorkerToken, BatchID , BatchTS}, State = #client_statem_state{myName = _MyName, etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  ClientPerformanceEts = get(performance_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),

  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  MessageBody = {WorkerName, SourceName, {PredictNerlTensor , NetlTensorType}, TimeTook, WorkerToken, BatchID, BatchTS}, %% SHOULD INCLUDE TYPE?
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], atom_to_list(predictRes), MessageBody),
  
  stats:increment_messages_sent(ClientStatsEts),
  stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(MessageBody)),
  stats:increment_time_predict_active(ClientPerformanceEts, trunc(TimeTook)), % in microseconds
  batch_consumed(EtsRef, SourceName), % flow control: the worker is done with this batch
  {next_state, predict, State#client_statem_state{etsRef = EtsRef}};

% TODO from predict directly to training?!?!?
predict(cast, {statistics}, State) ->
  send_statistics(State),
  {keep_state, State};

predict(cast,_In = {training}, State = #client_statem_state{myName = MyName}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_bad_messages(ClientStatsEts),
  ?LOG_ERROR("client ~p got training request in predict state",[MyName]),
  {next_state, predict, State#client_statem_state{nextState = predict}};

predict(cast, In = {worker_to_worker_msg, FromWorker, ToWorker, Data}, State = #client_statem_state{etsRef = EtsRef}) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  handle_w2w_msg(EtsRef, FromWorker, ToWorker, Data),
  {keep_state, State};

%% The source sends message to main server that it has finished
%% The main server updates its' clients to move to state 'idle'

predict(cast, EventContent, State = #client_statem_state{etsRef = EtsRef}) ->
  case common_event(EventContent, EtsRef) of
    handled -> {keep_state, State};
    not_handled ->
      ClientStatsEts = get(client_stats_ets),
      stats:increment_bad_messages(ClientStatsEts),
      stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(EventContent)),
      ?LOG_WARNING("client predict ignored:  ~p ~n",[EventContent]),
      {next_state, predict, State#client_statem_state{etsRef = EtsRef}}
  end;

predict(info, Info, State) -> handle_info_event(Info, predict, State).


%% @private
%% @doc If callback_mode is handle_event_function, then whenever a
%% gen_statem receives an event from call/2,  cast/2, or as a normal
%% process message, this function is called.
handle_event(_EventType, _EventContent, _StateName, State = #client_statem_state{}) ->
NextStateName = the_next_state_name,
{next_state, NextStateName, State}.

%% @private
%% @doc This function is called by a gen_statem when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any
%% necessary cleaning up. When it returns, the gen_statem terminates with
%% Reason. The return value is ignored.
terminate(_Reason, _StateName, _State = #client_statem_state{}) ->
ok.

%% @private
%% @doc Convert process state when code is changed
code_change(_OldVsn, StateName, State = #client_statem_state{}, _Extra) ->
{ok, StateName, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

% Sends to main server that client is ready
send_client_is_ready(MyName) ->
  flush_loss(), % every loss report of the phase precedes clientReady (same link, same destination)
  EtsRef = get(client_data),
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  %%  send an ACK to mainserver that the client is ready
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], atom_to_list(clientReady), MyName).


%% The workers of this client are done when no stream (data stream of a source,
%% or virtual stream of a collaborative learning server / fuser) is active.
%% The main server sends idle after every source finished casting, so all
%% streams of the phase have started by then; a client whose workers received
%% no stream in this phase is done immediately.
workers_done(EtsRef) ->
  ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX) =:= [].

%% Check if monitor is running using ETS instead of process dictionary
query_monitor_workers_done_status(EtsRef) ->
  case ets:lookup(EtsRef, monitoring_workers_done_running) of
    [] -> false;
    [{monitoring_workers_done_running, Status}] -> Status
  end.


%% This function spawns a process that monitors when all workers are done
%% and then triggers the statem to send idle message to all workers
start_monitor_workers_done(EtsRef, ClientPid) ->
  MonitorStatus = query_monitor_workers_done_status(EtsRef),
  case MonitorStatus of
    true -> ok; % already running
    false ->
      % Update ETS that monitor is running
      ets:insert(EtsRef, {monitoring_workers_done_running, true}),
      spawn(fun() -> monitor_workers_done(EtsRef, ClientPid) end)
  end.

%% Sends idle to all workers when all are done. Ends with its client (the
%% session ended, the client stopped): it never outlives it.
monitor_workers_done(EtsRef, ClientPid) ->
  MonRef = erlang:monitor(process, ClientPid),
  monitor_workers_done(EtsRef, ClientPid, MonRef).

monitor_workers_done(EtsRef, ClientPid, MonRef) ->
  WorkersDone = try workers_done(EtsRef) catch error:badarg -> client_gone end,
  case WorkersDone of
    true ->
      erlang:demonitor(MonRef, [flush]),
      gen_statem:cast(ClientPid, {idle}),
      % Update ETS that monitor is not running
      ets:insert(EtsRef, {monitoring_workers_done_running, false});
    client_gone -> ok;
    false ->
      receive {'DOWN', MonRef, process, ClientPid, _} -> ok
      after 10 -> monitor_workers_done(EtsRef, ClientPid, MonRef)
      end
  end.

cast_message_to_workers(EtsRef, Msg) ->
  ClientStatsEts = get(client_stats_ets),
  Workers = ets:lookup_element(EtsRef, workersNames, ?ETS_KV_VAL_IDX),
  Func = fun(WorkerName) ->
    WorkerPid = clientWorkersFunctions:get_worker_pid(EtsRef, WorkerName), 
    gen_statem:cast(WorkerPid, Msg),
    stats:increment_messages_sent(ClientStatsEts)
  end,
  lists:foreach(Func, Workers).

%% statistics of the client, its performance and its workers to the main server
send_statistics(#client_statem_state{myName = MyName, etsRef = EtsRef}) ->
  flush_loss(),
  EtsStats = get(ets_stats),
  ClientStatsEts = get(client_stats_ets),
  ClientStatsEncStr = stats:encode_ets_to_http_bin_str(ClientStatsEts),
  stats:increment_messages_received(ClientStatsEts),
  ListStatsEts = ets:tab2list(EtsStats) -- [{MyName , ClientStatsEts}],
  PerformenceStatsEts = get(performance_stats_ets),
  ClientPerformenceStatsEncStr = ?PERF_STATS_SEPERATOR ++ stats:encode_ets_to_http_bin_str(PerformenceStatsEts) ++ ?PERF_STATS_SEPERATOR,
  WorkersStatsEncStr = create_encoded_stats_str(ListStatsEts),
  DataToSend = ClientStatsEncStr ++ ClientPerformenceStatsEncStr ++ WorkersStatsEncStr,
  StatsBody = {MyName , DataToSend},
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], atom_to_list(statistics), StatsBody),
  stats:increment_messages_sent(ClientStatsEts).

create_encoded_stats_str(ListStatsEts) ->
  Func = fun({WorkerName , StatsEts}) ->
    WorkerEncStatsStr = stats:encode_workers_ets_to_http_bin_str(StatsEts),
    %% |w1&bytes_sent:6.0:float#bad_messages:0:int....|
    ?API_SERVER_ENTITY_SEPERATOR ++ atom_to_list(WorkerName) ++ ?WORKER_SEPERATOR ++ WorkerEncStatsStr
    end,
  lists:flatten(lists:map(Func , ListStatsEts)).

%% outbound / forwarded worker to worker message. ToWorker is a worker name
%% (unicast) or a list of worker names (multicast: one message per remote
%% client through the router broadcast path, local targets delivered directly)
handle_w2w_msg(EtsRef, FromWorker, ToWorkers, Data) when is_list(ToWorkers) ->
  ClientStatsEts = get(client_stats_ets),
  WorkersOfThisClient = ets:lookup_element(EtsRef, workersNames, ?DATA_IDX),
  {Local, Remote} = lists:partition(fun(W) -> lists:member(W, WorkersOfThisClient) end, ToWorkers),
  deliver_w2w_locally(EtsRef, FromWorker, Local, Data),
  WorkerToClient = ets:lookup_element(EtsRef, workerToClient, ?ETS_KV_VAL_IDX),
  DestClients = lists:usort([C || W <- Remote, {ok, C} <- [maps:find(W, WorkerToClient)]]),
  case DestClients of
    [] -> ok;
    _ ->
      MessageBody = {worker_to_worker_msg, FromWorker, Remote, Data},
      {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
      nerl_tools:http_router_request(RouterHost, RouterPort, DestClients, atom_to_list(worker_to_worker_msg), MessageBody),
      stats:increment_messages_sent(ClientStatsEts),
      stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(MessageBody))
  end;
handle_w2w_msg(EtsRef, FromWorker, ToWorker, Data) ->
  ClientStatsEts = get(client_stats_ets),
  WorkersOfThisClient = ets:lookup_element(EtsRef, workersNames, ?DATA_IDX),
  WorkerOfThisClient = lists:member(ToWorker, WorkersOfThisClient),
  case WorkerOfThisClient of
    true -> deliver_w2w_locally(EtsRef, FromWorker, [ToWorker], Data);
    _ ->
      %% Send to the correct client
      case maps:find(ToWorker, ets:lookup_element(EtsRef, workerToClient, ?ETS_KV_VAL_IDX)) of
        {ok, DestClient} ->
          MessageBody = {worker_to_worker_msg, FromWorker, ToWorker, Data},
          {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
          nerl_tools:http_router_request(RouterHost, RouterPort, [DestClient], atom_to_list(worker_to_worker_msg), MessageBody),
          stats:increment_messages_sent(ClientStatsEts),
          stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(MessageBody));
        error ->
          stats:increment_bad_messages(ClientStatsEts),
          ?LOG_ERROR("worker to worker message from ~p to unknown worker ~p dropped", [FromWorker, ToWorker])
      end
  end.

%% delivers to workers of this client only (inbound multicast is never forwarded again)
deliver_w2w_locally(EtsRef, FromWorker, ToWorkers, Data) ->
  ClientStatsEts = get(client_stats_ets),
  WorkersOfThisClient = ets:lookup_element(EtsRef, workersNames, ?DATA_IDX),
  W2WPidsMap = ets:lookup_element(EtsRef, w2wcom_pids, ?DATA_IDX),
  lists:foreach(fun(ToWorker) ->
                  case lists:member(ToWorker, WorkersOfThisClient) andalso maps:find(ToWorker, W2WPidsMap) of
                    {ok, TargetWorkerW2WPID} ->
                      case catch gen_server:call(TargetWorkerW2WPID, {worker_to_worker_msg, FromWorker, ToWorker, Data}) of
                        {ok, _Reply} -> stats:increment_messages_sent(ClientStatsEts);
                        Error -> ?LOG_ERROR("w2w delivery to ~p failed: ~p", [ToWorker, Error])
                      end;
                    _ -> ok % not a worker of this client
                  end
                end, ToWorkers).

%% events every state handles the same way; returns handled | not_handled
common_event(In = {w2w_multicast_in, FromWorker, ToWorkers, Data}, EtsRef) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts, nerl_tools:calculate_size(In)),
  deliver_w2w_locally(EtsRef, FromWorker, ToWorkers, Data),
  handled;
common_event({fl_round_report, Record}, EtsRef) ->
  %% per round collaborative learning record of a local FL server -> apiServer (/flRound)
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  nerl_tools:http_router_request(RouterHost, RouterPort, [?API_SERVER_ATOM], ?FL_ROUND_ACTION, {json, Record}),
  stats:increment_messages_sent(get(client_stats_ets)),
  handled;
common_event({fl_gossip_report, Record}, EtsRef) ->
  %% per mix record of a local gossip peer -> apiServer (/gossipMix)
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  nerl_tools:http_router_request(RouterHost, RouterPort, [?API_SERVER_ATOM], ?GOSSIP_MIX_ACTION, {json, Record}),
  stats:increment_messages_sent(get(client_stats_ets)),
  handled;
%% virtual streams of collaborative learning servers (busy while their clients train)
common_event({start_stream, {worker, WorkerName, TargetPair}}, EtsRef) ->
  ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, ListOfActiveWorkersSources ++ [{WorkerName, TargetPair}]}),
  handled;
common_event({stream_ended, Pair}, EtsRef) ->
  ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
  ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, ListOfActiveWorkersSources -- [Pair]}),
  handled;
%% saveModels / loadModels of the main server for the workers of this client
common_event({models_checkpoint, Body}, EtsRef) ->
  models_checkpoint(EtsRef, Body),
  handled;
common_event({checkpoint_done, ReqId, Worker, Op, Result}, EtsRef) ->
  checkpoint_done(EtsRef, ReqId, Worker, Op, Result),
  handled;
%% a batch a worker dropped or could not process (flow control: its credit goes back)
common_event({batch_done, SourceName}, EtsRef) ->
  batch_consumed(EtsRef, SourceName),
  handled;
common_event(_EventContent, _EtsRef) -> not_handled.

%% loss reports waiting longer than ?LOSS_BATCH_FLUSH_MS
handle_info_event(flush_loss, _StateName, State) ->
  put(loss_flush_timer, undefined),
  flush_loss(),
  {keep_state, State};
%% memory usage is sampled on a timer during a phase (not per batch); every
%% phase has its own sampling id, so the pending timer of a phase that ended
%% (and started again within one interval) never starts a second loop
handle_info_event({sample_memory, Phase, Id}, StateName, State) when StateName =:= training; StateName =:= predict; StateName =:= waitforWorkers ->
  case get(memory_sampling) of
    {Phase, Id} ->
      case Phase of
        train -> perf_stats_memory_usage_update_train();
        predict -> perf_stats_memory_usage_update_predict()
      end,
      erlang:send_after(?MEMORY_SAMPLE_INTERVAL_MS, self(), {sample_memory, Phase, Id});
    _ -> ok % sampling of an older phase
  end,
  {keep_state, State};
handle_info_event({sample_memory, Phase, Id}, _StateName, State) ->
  case get(memory_sampling) of
    {Phase, Id} -> put(memory_sampling, undefined); % phase ended: stop sampling
    _ -> ok
  end,
  {keep_state, State};
handle_info_event(Info, _StateName, State) ->
  ?LOG_WARNING("client ignored info message ~p", [Info]),
  {keep_state, State}.

start_memory_sampling(Phase) ->
  Id = make_ref(),
  put(memory_sampling, {Phase, Id}),
  self() ! {sample_memory, Phase, Id}.

%% a batch for a worker of this client
deliver_sample(EtsRef, SourceName, ClientName, WorkerNameStr, BatchID, BatchOfSamples) ->
  ClientStatsEts = get(client_stats_ets),
  WorkerName = worker_atom(WorkerNameStr),
  case ets:member(get(workers_ets), WorkerName) of
    true ->
      WorkerPid = clientWorkersFunctions:get_worker_pid(EtsRef , WorkerName),
      gen_statem:cast(WorkerPid, {sample, SourceName ,BatchID ,BatchOfSamples}),
      stats:increment_messages_sent(ClientStatsEts),
      stats:increment_bytes_sent(ClientStatsEts , nerl_tools:calculate_size(BatchOfSamples));
    false -> ?LOG_ERROR("Given worker ~p isn't found in client ~p",[WorkerName, ClientName])
  end.

%% batch body of a source (remote input): {SourceName, ClientName, WorkerName,
%% BatchID, Batch}; a body that does not decode to it is counted as a bad
%% message and dropped (the client keeps running)
sample(EtsRef, In, Body) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {SourceName, ClientName, WorkerNameStr, BatchID, BatchOfSamples}} ->
      deliver_sample(EtsRef, SourceName, ClientName, WorkerNameStr, BatchID, BatchOfSamples);
    Other ->
      stats:increment_bad_messages(ClientStatsEts),
      ?LOG_ERROR("client dropped a bad batch body: ~P", [Other, 10])
  end.

%% start_stream / end_stream of a source for one worker of this client:
%% {SourceName, ClientName, WorkerName}. A body that does not decode or names
%% a worker this client does not have is counted as a bad message and dropped
%% (it never enters the active streams).
source_stream(Action, EtsRef, In, Data) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  Worker = case nerl_tools:safe_binary_to_term(Data) of
             {ok, {SourceName0, _ClientName, WorkerName0}} ->
               WorkersEts = ets:lookup_element(EtsRef, workers_ets, ?DATA_IDX),
               case ets:lookup(WorkersEts, WorkerName0) of
                 [{_, {WorkerPid0, _WorkerArgs}}] -> {ok, SourceName0, WorkerName0, WorkerPid0};
                 _ -> {error, {unknown_worker, WorkerName0}}
               end;
             Other -> {error, Other}
           end,
  case Worker of
    {ok, SourceName, WorkerName, WorkerPid} ->
      Action =:= start_stream andalso
        begin
          ListOfActiveWorkersSources = ets:lookup_element(EtsRef, active_workers_streams, ?DATA_IDX),
          ets:update_element(EtsRef, active_workers_streams, {?DATA_IDX, ListOfActiveWorkersSources ++ [{WorkerName, SourceName}]})
        end,
      gen_statem:cast(WorkerPid, {Action, SourceName});
    {error, Reason} ->
      stats:increment_bad_messages(ClientStatsEts),
      ?LOG_ERROR("client dropped a bad ~p body: ~P", [Action, Reason, 10])
  end.

%% batchMulti body: {SourceName, [{ClientName, WorkerName}], BatchID, Batch}; only
%% the pairs of this client are delivered
sample_multi(EtsRef, In, Body) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  stats:increment_bytes_received(ClientStatsEts , nerl_tools:calculate_size(In)),
  MyName = ets:lookup_element(EtsRef, myName, ?DATA_IDX),
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {SourceName, Pairs, BatchID, Batch}} when is_list(Pairs) ->
      Mine = [W || {C, W} <- Pairs, C =:= MyName],
      [deliver_sample(EtsRef, SourceName, MyName, W, BatchID, Batch) || W <- Mine],
      ok;
    Other ->
      stats:increment_bad_messages(ClientStatsEts),
      ?LOG_ERROR("client ~p dropped a bad batchMulti body: ~p", [MyName, Other])
  end.

%% Flow control (K12, nerlnetSettings flowControl): after every creditBatch
%% batches of a source that the workers are done with (trained, predicted,
%% dropped or failed - not merely received), creditBatch credits go back to
%% that source, so a source never runs ahead of its workers by more than its
%% credits.
batch_consumed(EtsRef, SourceName) ->
  case get(flow_control) of
    undefined -> put(flow_control, nerlSettings:get(flowControl)), batch_consumed(EtsRef, SourceName);
    #{enabled := false} -> ok;
    #{enabled := true, creditBatch := CreditBatch} ->
      Key = {consumed, SourceName},
      Consumed = case get(Key) of undefined -> 1; N -> N + 1 end,
      case Consumed >= CreditBatch of
        true ->
          put(Key, 0),
          MyName = ets:lookup_element(EtsRef, myName, ?DATA_IDX),
          {RouterHost, RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
          nerl_tools:http_router_request(RouterHost, RouterPort, [SourceName], ?CREDIT_ACTION, {MyName, SourceName, CreditBatch}),
          stats:increment_messages_sent(get(client_stats_ets));
        false -> put(Key, Consumed)
      end
  end.

%% A source starts every casting with initialCredits per client (the credits of
%% the phase before are void), so batches counted towards a credit message in
%% the phase before must not count in the next one: they would return credits
%% the source never spent and let it run ahead of the workers' buffers.
reset_credit_counts() ->
  [erase(Key) || {Key = {consumed, _}, _} <- get()],
  ok.

%% Model checkpoints (nerlCheckpoint): body {Op, ReqId, Workers, Dir} from the
%% main server; the directory is resolved and checked on this device, every
%% worker of this client in Workers saves / loads its model at its next batch
%% boundary and answers checkpoint_done, which goes back to the main server.
models_checkpoint(EtsRef, Body) ->
  ClientStatsEts = get(client_stats_ets),
  stats:increment_messages_received(ClientStatsEts),
  WorkersEts = ets:lookup_element(EtsRef, workers_ets, ?DATA_IDX),
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {Op, ReqId, Workers, Dir}} when (Op =:= save orelse Op =:= load), is_integer(ReqId), is_list(Workers) ->
      Mine = [W || W <- Workers, is_atom(W), ets:member(WorkersEts, W)],
      case nerlCheckpoint:resolve_dir(Dir) of
        {ok, AbsDir} ->
          [gen_statem:cast(clientWorkersFunctions:get_worker_pid(EtsRef, W), {checkpoint, Op, AbsDir, ReqId}) || W <- Mine];
        {error, Reason} ->
          ?LOG_WARNING("client: checkpoint directory ~p refused: ~p", [Dir, Reason]),
          [checkpoint_done(EtsRef, ReqId, W, Op, {error, Reason}) || W <- Mine]
      end;
    Other ->
      stats:increment_bad_messages(ClientStatsEts),
      ?LOG_ERROR("client dropped a bad modelsCheckpoint body: ~P", [Other, 10])
  end.

checkpoint_done(EtsRef, ReqId, Worker, Op, Result) ->
  Wire = case Result of
           {ok, File} -> {ok, unicode:characters_to_binary(File)};
           {error, Reason} -> {error, iolist_to_binary(io_lib:format("~0p", [Reason]))}
         end,
  {RouterHost, RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], "modelsCheckpointDone", {ReqId, Worker, Op, Wire}),
  stats:increment_messages_sent(get(client_stats_ets)).

%% loss reports of the workers: batched, flushed by count, time, phase end
buffer_loss(MessageBody) ->
  Buffer = [MessageBody | case get(loss_buffer) of undefined -> []; B -> B end],
  put(loss_buffer, Buffer),
  case length(Buffer) >= ?LOSS_BATCH_SIZE of
    true -> flush_loss();
    false ->
      case get(loss_flush_timer) of
        undefined -> put(loss_flush_timer, erlang:send_after(?LOSS_BATCH_FLUSH_MS, self(), flush_loss));
        _ -> ok
      end
  end.

flush_loss() ->
  case get(loss_buffer) of
    undefined -> ok;
    [] -> ok;
    Buffer ->
      put(loss_buffer, []),
      case get(loss_flush_timer) of
        undefined -> ok;
        Timer -> erlang:cancel_timer(Timer), put(loss_flush_timer, undefined)
      end,
      {RouterHost, RouterPort} = ets:lookup_element(get(client_data), my_router, ?DATA_IDX),
      nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], ?LOSS_BATCH_ACTION, lists:reverse(Buffer)),
      stats:increment_messages_sent(get(client_stats_ets))
  end.

%% worker names arrive as strings from sources: never create atoms from network input
worker_atom(Name) when is_atom(Name) -> Name;
worker_atom(Name) when is_binary(Name) -> worker_atom(binary_to_list(Name));
worker_atom(Name) when is_list(Name) ->
  try list_to_existing_atom(Name) catch error:badarg -> undefined end.

perf_stats_memory_usage_update_train() ->
  % memory usage update
  PerformanceStatsEts = get(performance_stats_ets),
  MemoryUsageValue = stats:query_memory_usage(),
  stats:update_memory_peak_usage_train(PerformanceStatsEts, MemoryUsageValue),
  stats:update_memory_train_ema_usage(PerformanceStatsEts, MemoryUsageValue).

perf_stats_memory_usage_update_predict() ->
  % memory usage update
  PerformanceStatsEts = get(performance_stats_ets),
  MemoryUsageValue = stats:query_memory_usage(),
  stats:update_memory_peak_usage_predict(PerformanceStatsEts, MemoryUsageValue),
  stats:update_memory_predict_ema_usage(PerformanceStatsEts, MemoryUsageValue).