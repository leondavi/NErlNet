%%%-------------------------------------------------------------------
%%% @authors Guy Perts, Tal Kapelnik, David Leon
%%% 
%%% Nerlnet - Source Entity FSM
%%% License: https://github.com/leondavi/NErlNet/blob/master/LICENSE
%%%-------------------------------------------------------------------
-module(sourceStatem).
-author("kapelnik").

-behaviour(gen_statem).

-include("../nerl_tools.hrl").
-include("../source_definitions_ag.hrl").
-include("sourceDefs.hrl").

%% API
-export([start_link/1, get_source_nif_ref/1, inflate_csv/1, inflate_csv/2]).
%% gen_statem callbacks
-export([state_name/3, handle_event/4, terminate/3, code_change/4, callback_mode/0]).
%% states and misc
-export([init/1,  idle/3, castingData/3, transmitter/8]).
-export([parse_csv_data/4]). % unit tests: test/sourceInput_tests.erl
%% utils


%% imports
-import(sourceSendingPolicies, [send_method_casting/5, send_method_round_robin/5, send_method_random/5]).

-record(source_statem_state, {ets_ref, batchesList = [], castingTo=[], myName, source_pid, transmitter_pid = none,csvName="", nerlTensorType}).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc Creates a gen_statem process which calls Module:init/1 to
%% initialize. To ensure a synchronized start-up procedure, this
%% function does not return until Module:init/1 has returned.

%%Arguments from Cowboy Server
%%return Pid to Cowboy Server
start_link(SourceStatemArgs) ->
    {ok,Pid} = gen_statem:start_link(?MODULE, SourceStatemArgs, []),
    Pid.

%% Native stream handle of a sensor/camDummy source ({ok, Ref} | {error, Reason}).
%% Used by the HTTP /pushSamples handler to push NRLS frames without passing
%% the payload through the state machine.
get_source_nif_ref(SourcePid) ->
    gen_statem:call(SourcePid, get_source_nif_ref, ?SOURCE_PUSH_CALL_TIMEOUT_MS).

%%%===================================================================
%%% gen_statem callbacks
%%%===================================================================

%% @private
%% @doc Whenever a gen_statem is started using gen_statem:start/[3,4] or
%% gen_statem:start_link/[3,4], this function is called by the new
%% process to initialize.
%%initialize and go to state - idle
init({MyName, WorkersMap, NerlnetGraph, Policy, BatchSize, Frequency , Epochs, Type, SourceArgs}) ->
  nerl_tools:setup_logger(?MODULE),
  inets:start(),
  ?LOG_INFO("Source ~p is connected to: ~p~n",[MyName, [digraph:vertex(NerlnetGraph,Vertex) || Vertex <- digraph:out_neighbours(NerlnetGraph,MyName)]]),
  ?LOG_INFO("BatchSize: ~p",[BatchSize]),
  put(myName , MyName),
  EtsRef = ets:new(source_data, [set]),
  EtsStatsRef = stats:generate_stats_ets(),

  ets:insert(EtsRef, {nerlnet_graph, NerlnetGraph}),
  ets:insert(EtsRef, {workers_map, WorkersMap}),
  ets:insert(EtsRef, {total_messages_ctr, 0}),
  ets:insert(EtsRef, {batches_sent_ctr, 0}),
  ets:insert(EtsRef, {new_batch_id_val, 0}),
  ets:insert(EtsRef, {my_name, MyName}),
  ets:insert(EtsRef, {frequency, Frequency}),
  ets:insert(EtsRef, {time_interval_ms, 1000/Frequency}), % time between two sends (ms, float: no rounding of the frequency)
  ets:insert(EtsRef, {batch_size, BatchSize}),
  ets:insert(EtsRef, {method, Policy}),
  ets:insert(EtsRef, {epochs, Epochs}),
  ets:insert(EtsRef, {num_of_batches, 0}),
  ets:insert(EtsRef, {type, Type}), %% csv / camDummy / sensor (DC code)
  ets:insert(EtsRef, {source_args, SourceArgs}),
  ets:insert(EtsRef, {sample_size, none}),
  ets:insert(EtsRef, {workers_list, []}),
  ets:insert(EtsRef, {csv_name, ""}), % not in use
  ets:insert(EtsRef, {stats_ets, EtsStatsRef}),
  ets:insert(EtsRef, {current_phase, none}),
  
  {MyRouterHost,MyRouterPort} = nerl_tools:getShortPath(MyName,?MAIN_SERVER_ATOM, NerlnetGraph),
  ets:insert(EtsRef, {my_router,{MyRouterHost,MyRouterPort}}),

  % Updating dictionary
  put(nerlnetGraph, NerlnetGraph),
  put(source_ets, EtsRef),
  put(source_stats_ets, EtsStatsRef),
  %% Live sources open their driver now (sockets listen, capture starts)
  SourceNifRef = case sourceStream:is_stream_source_type(Type) of
    true ->
      case sourceStream:create_source(MyName, Type, BatchSize, SourceArgs) of
        {ok, Ref} -> stop_stream_on_exit(MyName, Ref), Ref;
        {error, Reason} ->
          ?LOG_ERROR("Source ~p failed to open its stream (args: ~p): ~p", [MyName, SourceArgs, Reason]),
          none
      end;
    false -> none
  end,
  ets:insert(EtsRef, {source_nif_ref, SourceNifRef}),
  %% flow control (K12): credits per client, written by this process, taken by the transmitter
  ets:insert(EtsRef, {credits_ets, ets:new(source_credits, [set, public])}),
  ets:insert(EtsRef, {flow_control, nerlSettings:get(flowControl)}),
  %% batches leave through this source's link senders (per-link stats, K11)
  nerlTransport:register_entity(MyName, #{graph => NerlnetGraph, stats_ets => EtsStatsRef}),
  nerlTransport:set_origin(MyName),
  {ok, idle, #source_statem_state{ets_ref = EtsRef, castingTo = []}}.

%% @private
%% @doc This function is called by a gen_statem when it needs to find out
%% the callback mode of the callback module.
callback_mode() ->
  state_functions.

%% @private
%% @doc There should be one instance of this function for each possible
%% state name.  If callback_mode is state_functions, one of these
%% functions is called when gen_statem receives and event from
%% call/2, cast/2, or as a normal process message.
state_name(_EventType, _EventContent, State = #source_statem_state{}) ->
  NextStateName = next_state,
  {next_state, NextStateName, State}.


%% This cast receive a list of samples to load to the records batchList
%% (CsvBinary: the CSV piece inflated by castingHandler with inflate_csv/1)
idle(cast, Msg = {batchList, WorkersList, Phase, NumOfBatches, NerlTensorType, CsvBinary}, State) ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  BatchSize = ets:lookup_element(EtsRef, batch_size, ?DATA_IDX),
  {NerlTensorBatchesList, SampleSize} =
    case ets:lookup_element(EtsRef, source_nif_ref, ?DATA_IDX) of
      none -> parse_csv_data(MyName, BatchSize, NerlTensorType, CsvBinary);
      SourceNifRef ->
        %% live source: the CSV piece is ignored, data comes from the sensor driver
        ?LOG_NOTICE("Source ~p (stream) phase ~p: ~p batches of type ~s", [MyName, Phase, NumOfBatches, NerlTensorType]),
        sourceStream:configure_phase(SourceNifRef, NerlTensorType, BatchSize, MyName),
        {[], maps:get(sample_size, sourceNIF:source_info_nif(SourceNifRef))}
    end,
  ets:update_element(EtsRef, workers_list, [{?DATA_IDX, WorkersList}]),
  ets:update_element(EtsRef, num_of_batches, [{?DATA_IDX, NumOfBatches}]),
  ets:update_element(EtsRef, current_phase, [{?DATA_IDX, Phase}]),
  ets:insert(EtsRef, {nerlTensorType, NerlTensorType}),
  stats:count_received(StatsEtsRef, Msg),
  ?LOG_NOTICE("Source ~p, workers are: ~p", [MyName, WorkersList]),
  ?LOG_NOTICE("Source ~p, sample size: ~p", [MyName, SampleSize]),
  ets:update_element(EtsRef, sample_size, [{?DATA_IDX, SampleSize}]),
  ?LOG_INFO("Source ~p updated transmission list, total available batches to send: ~p~n",[MyName, NumOfBatches]),
  %%  send an ACK to mainserver that the CSV file is ready
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], atom_to_list(dataReady), MyName),
  ?LOG_INFO("~p Ready for casting",[MyName]),
  stats:count_sent(StatsEtsRef, MyName),
  %% hibernate: a full sweep once this message is gone frees the inflated CSV piece and the batches
  %% of the previous phase (both promoted to the old heap while the batches were parsed)
  {next_state, idle, State#source_statem_state{batchesList = NerlTensorBatchesList, nerlTensorType = NerlTensorType}, [hibernate]};


%% This cast spawns a transmitter of data stream towards NerlClient by casting batches of data from parsed csv file given by cowboy source_server
idle(cast, Msg = {startCasting,_Body}, State = #source_statem_state{batchesList = BatchesList}) ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),

  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  Frequency = ets:lookup_element(EtsRef, frequency, ?DATA_IDX),
  BatchSize = ets:lookup_element(EtsRef, batch_size, ?DATA_IDX),
  SampleSize = ets:lookup_element(EtsRef, sample_size, ?DATA_IDX),
  Epochs = ets:lookup_element(EtsRef, epochs, ?DATA_IDX),
  WorkersList = ets:lookup_element(EtsRef, workers_list, ?DATA_IDX),
  Phase = ets:lookup_element(EtsRef, current_phase, ?DATA_IDX),

  %% UserLimitNumberOfBatchesToSendInt = list_to_integer(UserLimitNumberOfBatchesToSend),
  %% BatchesToSend = min(length(BatchesList), UserLimitNumberOfBatchesToSendInt),
  BatchesToSend = case ets:lookup_element(EtsRef, source_nif_ref, ?DATA_IDX) of
                    none -> length(BatchesList);
                    _StreamRef -> ets:lookup_element(EtsRef, num_of_batches, ?DATA_IDX)
                  end,
  BatchesListFinal = lists:sublist(BatchesList, BatchesToSend), % Batches list with respect of constraint UserLimitNumberOfBatchesToSendInt

  % TODO consider add offset value from API
  ?LOG_NOTICE("~p - starts casting of phase ~p to workers: ~p",[MyName, Phase, WorkersList]),
  ?LOG_NOTICE("Frequency: ~pHz [Batches/Second]",[Frequency]),
  ?LOG_NOTICE("Batch size: ~p", [BatchSize]),
  ?LOG_NOTICE("Sample size = ~p",[SampleSize]),
  ?LOG_NOTICE("# of batches to send is ~p ",[BatchesToSend]),
  if
    Epochs =:= 0 ->
      ?LOG_WARNING("Source ~p is casting for 0 rounds of all data (source epochs)",[MyName]);
    true -> ok
  end,

  TransmitterPID =  spawnTransmitter(EtsRef, WorkersList, BatchesListFinal, BatchesToSend),
  {next_state, castingData, State#source_statem_state{transmitter_pid = TransmitterPID}};

idle(cast, Msg = {startCasting}, State) ->
  ?LOG_ERROR("Should not get start casting in idle - start casting is only after setting the phase type"),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),
  {keep_state, State};

idle({call, From}, get_source_nif_ref, State) ->
  {keep_state, State, [{reply, From, source_nif_ref_reply()}]};


idle(cast, Msg = {stopCasting}, State) ->
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),
  {next_state, idle, State};

idle(cast, {statistics}, State) ->
  send_statistics(),
  {next_state, idle, State#source_statem_state{}};

idle(cast, {credit, Body}, State) ->
  add_credits(Body),
  {keep_state, State};

idle(cast, EventContent, State) ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, EventContent),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  ?LOG_WARNING("Source ~p receives an unexpected cast event in idle state!",[MyName]),
  {next_state, idle, State#source_statem_state{}};

idle(EventType, EventContent, State) ->
  unexpected_event(idle, EventType, EventContent, State).

%%waiting for ether data list of sample been sent to finish OR stop message from main server.
castingData(cast, Msg = {stopCasting}, State = #source_statem_state{transmitter_pid = TransmitterPID}) ->
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),
  %% The transmitter stops before its next batch, sends end_stream to the workers
  %% and reports finishedCasting, which returns the source to idle (sourceDone).
  TransmitterPID ! {stopCasting},
  {keep_state, State};

castingData({call, From}, get_source_nif_ref, State) ->
  {keep_state, State, [{reply, From, source_nif_ref_reply()}]};

castingData(cast, Msg = {startCasting}, State) ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  ?LOG_WARNING("~p is already casting, but received a startCasting message",[MyName]),
  {next_state, castingData, State};

castingData(cast, Msg = {leftOvers,_Tail}, State) ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  ?LOG_ERROR("Source ~p got leftOvers unhandled case of castingData state - Currently Deprecated!",[MyName]),
  {next_state, idle, State};

castingData(cast, Msg = {finishedCasting, BatchesSent}, State) ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, Msg),
  %% source finished casting %%
  stats:increment_by_value(StatsEtsRef, batches_sent, BatchesSent),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  %%  send an ACK to mainserver that the CSV file is ready
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], atom_to_list(sourceDone), MyName),
  stats:count_sent(StatsEtsRef, MyName),
  {next_state, idle, State#source_statem_state{transmitter_pid = none}};

%% statistics are answered while casting too (the main server waits for every entity)
castingData(cast, {statistics}, State) ->
  send_statistics(),
  {keep_state, State};

castingData(cast, {credit, Body}, State) ->
  add_credits(Body),
  {keep_state, State};

castingData(cast, _EventContent, State = #source_statem_state{ets_ref = EtsRef}) ->
  StatsEtsRef = get(source_stats_ets),
  stats:increment_bad_messages(StatsEtsRef),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  ?LOG_WARNING("Source ~p Received cast event during castingData state",[MyName]),
  {next_state, castingData, State#source_statem_state{}};

castingData(EventType, EventContent, State) ->
  unexpected_event(castingData, EventType, EventContent, State).

%% a call or a process message no state expects: answered / logged and
%% counted, never a crash (the source is a temporary child of the experiment)
unexpected_event(StateName, EventType, EventContent, State) ->
  catch stats:increment_bad_messages(get(source_stats_ets)),
  ?LOG_WARNING("Source ~p ignored ~p event in state ~p: ~P", [get(myName), EventType, StateName, EventContent, 10]),
  case EventType of
    {call, From} -> {keep_state, State, [{reply, From, {error, unknown_request}}]};
    _ -> {keep_state, State}
  end.

%% @private
%% @doc If callback_mode is handle_event_function, then whenever a
%% gen_statem receives an event from call/2,  cast/2, or as a normal
%% process message, this function is called.
handle_event(_EventType, _EventContent, _StateName, State = #source_statem_state{}) ->
  NextStateName = the_next_state_name,
  {next_state, NextStateName, State}.

%% @private
%% @doc This function is called by a gen_statem when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any
%% necessary cleaning up. When it returns, the gen_statem terminates with
%% Reason. The return value is ignored.
terminate(_Reason, _StateName, _State = #source_statem_state{}) ->
  ok.

%% @private
%% @doc Convert process state when code is changed
code_change(_OldVsn, StateName, State = #source_statem_state{}, _Extra) ->
  {ok, StateName, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

%% The native stream source (capture / accept / client threads, a bound socket) lives until its
%% resource is garbage collected - copies of the reference also sit in the transmitter and in cowboy
%% handlers - and its destructor then joins the threads on whatever scheduler collects it. This
%% process does not trap exits (a teardown kills it with the supervisor's shutdown), so terminate/3
%% cannot stop it: a watcher stops the source as soon as this process ends, for any reason, which
%% closes its socket before the next deployment binds the same port.
stop_stream_on_exit(MyName, SourceNifRef) ->
  Owner = self(),
  _ = spawn(fun() ->
                MRef = erlang:monitor(process, Owner),
                receive
                  {'DOWN', MRef, process, Owner, _Reason} ->
                    case catch sourceNIF:source_stop_nif(SourceNifRef) of
                      ok -> ok;
                      Other -> ?LOG_WARNING("Source ~p: stopping its native stream failed: ~p", [MyName, Other])
                    end
                end
            end),
  ok.

%%% spawnTransmitter - creates a transmitter process to send batches
%%% Flow: transmitter -> transmit_func -> send_policy_<policy> -> prepare_send -> sendBatch
%% statistics of the source to the main server
send_statistics() ->
  EtsRef = get(source_ets),
  StatsEtsRef = get(source_stats_ets),
  stats:count_received(StatsEtsRef, {statistics}),
  MyName = ets:lookup_element(EtsRef, my_name, ?DATA_IDX),
  StatsEtsStr = stats:encode_ets_to_http_bin_str(StatsEtsRef),
  StatisticsBody = {MyName , StatsEtsStr},
  {RouterHost,RouterPort} = ets:lookup_element(EtsRef, my_router, ?DATA_IDX),
  nerl_tools:http_router_request(RouterHost, RouterPort, [?MAIN_SERVER_ATOM], atom_to_list(statistics), StatisticsBody),
  stats:count_sent(StatsEtsRef, StatisticsBody).

spawnTransmitter(SourceEtsRef, WorkersListOfNames, BatchesListToSend, NumOfBatches)->
  WorkersMap = ets:lookup_element(SourceEtsRef, workers_map, ?DATA_IDX),
  Method = ets:lookup_element(SourceEtsRef, method , ?DATA_IDX),
  TimeInterval_ms = ets:lookup_element(SourceEtsRef, time_interval_ms, ?DATA_IDX), % frequency to time interval duration in milliseconds between each send
  ClientWorkerPairs = nerl_tools:get_client_worker_pairs(WorkersListOfNames,WorkersMap,[]),
  Phase = ets:lookup_element(SourceEtsRef, current_phase, ?DATA_IDX),
  MyName = ets:lookup_element(SourceEtsRef, my_name, ?DATA_IDX),
  Epochs = case Phase of
    ?PHASE_TRAINING_ATOM -> ets:lookup_element(SourceEtsRef, epochs, ?DATA_IDX);
    ?PHASE_PREDICTION_ATOM -> 1; % In prediction phase, we send only a single epoch always!
    _ -> ?LOG_ERROR("Source ~p has an unknown phase: ~p - sending a single epoch",[MyName, Phase]), 1
  end,
  ?LOG_NOTICE("Source ~p # of epochs ~p", [MyName, Epochs]),
  SourcePid = self(),
  TimeIntervalWithOverheadFactor = TimeInterval_ms * ?SENDING_FREQUENCY_OVERHEAD_FIX_FACTOR_PERC,
  spawn_link(?MODULE,transmitter,[TimeIntervalWithOverheadFactor,SourceEtsRef, SourcePid ,Epochs, ClientWorkerPairs, BatchesListToSend, Method, NumOfBatches]).

transmitter(TimeInterval_ms, SourceEtsRef, SourcePid, Epochs ,ClientWorkerPairs, BatchesListToSend, Method, NumOfBatches) ->
  MyName = ets:lookup_element(SourceEtsRef, my_name, ?DATA_IDX),
  TransmitterEts = ets:new(transmitter_ets, [set]), % allow transmitter process to edit
  {SourceRouterHost,SourceRouterPort} = ets:lookup_element(SourceEtsRef, my_router, ?DATA_IDX),
  ets:insert(TransmitterEts, {my_name, MyName}),
  ets:insert(TransmitterEts, {my_router, {SourceRouterHost,SourceRouterPort}}),
  ets:insert(TransmitterEts, {batches_sent, 0}),
  ets:insert(TransmitterEts, {batches_issue, 0}),
  ets:insert(TransmitterEts, {batches_skipped, 0}),
  ets:insert(TransmitterEts, {current_batch_id, 0}),
  ets:insert(TransmitterEts, {stats_ets, ets:lookup_element(SourceEtsRef, stats_ets, ?DATA_IDX)}), % communication stats of the source
  nerlTransport:set_origin(MyName), % this process sends on behalf of the source
  init_flow_control(SourceEtsRef, TransmitterEts, ClientWorkerPairs),
  sourceSendingPolicies:reset_pace(),
  init_shuffle(SourceEtsRef, TransmitterEts, MyName),
  ets:insert(TransmitterEts, {batch_multi, batch_multi_enabled(Method, ClientWorkerPairs)}),
  % Message to all workrers : "start_stream" , TRANSFER TO FUNCTIONS
  {RouterHost, RouterPort} = ets:lookup_element(TransmitterEts, my_router, ?DATA_IDX),
  %% the pairs hold workers of the experiment only (nerl_tools:get_client_worker_pairs/3): existing atoms
  FuncStart = fun({ClientName, WorkerNameStr}) ->
    ToSend = {MyName, ClientName, list_to_existing_atom(WorkerNameStr)},
    sourceSendingPolicies:count_sent(TransmitterEts, nerl_tools:http_router_request(RouterHost, RouterPort, [ClientName], atom_to_list(start_stream), ToSend), ToSend)
  end,
  lists:foreach(FuncStart, ClientWorkerPairs),
  TransmissionStart = erlang:timestamp(),
  SendFunc = case ets:lookup_element(SourceEtsRef, source_nif_ref, ?DATA_IDX) of
    none ->
      fun() ->
        case integer_to_list(Method) of % Method is given as an integer
          ?SOURCE_POLICY_CASTING_IDX -> sourceSendingPolicies:send_method_casting(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend);
          ?SOURCE_POLICY_ROUNDROBIN_IDX -> sourceSendingPolicies:send_method_round_robin(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend);
          ?SOURCE_POLICY_RANDOM_IDX ->  sourceSendingPolicies:send_method_random(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend);
          _Default -> sourceSendingPolicies:send_method_casting(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend)
        end
      end;
    SourceNifRef ->
      fun() -> sourceStream:transmit(TransmitterEts, SourceNifRef, NumOfBatches, TimeInterval_ms, ClientWorkerPairs, Method) end
  end,
  try SendFunc()
  catch
    throw:stop_casting -> ?LOG_NOTICE("Source ~p stopped casting on request", [MyName])
  end,
  TransmissionTimeTook_sec = timer:now_diff(erlang:timestamp(), TransmissionStart) / 1000000,
  % Message to workers : "end_stream"
  FuncEnd = fun({ClientName, WorkerNameStr}) ->
    ToSend = {MyName, ClientName, list_to_existing_atom(WorkerNameStr)},
    sourceSendingPolicies:count_sent(TransmitterEts, nerl_tools:http_router_request(RouterHost, RouterPort, [ClientName], atom_to_list(end_stream), ToSend), ToSend)
  end,
  lists:foreach(FuncEnd, ClientWorkerPairs),
  ErrorBatches = ets:lookup_element(TransmitterEts, batches_issue, ?DATA_IDX),
  SkippedBatches = ets:lookup_element(TransmitterEts, batches_skipped, ?DATA_IDX),
  BatchesSent = ets:lookup_element(TransmitterEts, batches_sent, ?DATA_IDX),

  if 
    SkippedBatches > 0 -> ?LOG_WARNING("Source ~p skipped ~p Batches", [MyName, SkippedBatches]);
    true -> ok
  end,

  if 
    ErrorBatches > 0 -> ?LOG_ERROR("Source ~p had ~p Batches with errors", [MyName, ErrorBatches]);
    true -> ok
  end,

  gen_statem:cast(SourcePid,{finishedCasting,BatchesSent}),
  ActualFrequency = if
    BatchesSent > 0, TransmissionTimeTook_sec > 0 -> BatchesSent / TransmissionTimeTook_sec;
    true -> 0.0
  end,
  ?LOG_INFO("Source ~p Actual Frequency: ~p [B/Sec]",[MyName, ActualFrequency]),
  StatsEtsRef = ets:lookup_element(SourceEtsRef, stats_ets, ?DATA_IDX),
  stats:set_value(StatsEtsRef, actual_frequency, ActualFrequency),
  ets:delete(TransmitterEts).

%% Flow control (K12): every {client, worker} batch takes a credit of the
%% client; clients return creditBatch credits after creditBatch batches. A CSV
%% source without credit waits up to creditWaitMs and then sends anyway
%% (credit_timeouts); a sensor stream drops the batch (batches_dropped_no_credit).
init_flow_control(SourceEtsRef, TransmitterEts, ClientWorkerPairs) ->
  FlowControl = ets:lookup_element(SourceEtsRef, flow_control, ?DATA_IDX),
  CreditsEts = ets:lookup_element(SourceEtsRef, credits_ets, ?DATA_IDX),
  StatsEts = ets:lookup_element(SourceEtsRef, stats_ets, ?DATA_IDX),
  Mode = case {maps:get(enabled, FlowControl, false), ets:lookup_element(SourceEtsRef, source_nif_ref, ?DATA_IDX)} of
           {false, _} -> off;
           {true, none} -> wait;   % CSV source
           {true, _Stream} -> drop % sensor stream
         end,
  case Mode of
    off -> ok;
    _ ->
      Initial = maps:get(initialCredits, FlowControl),
      %% a new casting starts with fresh credits (credits of the former phase are void)
      [ets:insert(CreditsEts, {Client, Initial}) || Client <- lists:usort([C || {C, _W} <- ClientWorkerPairs])]
  end,
  ets:insert(TransmitterEts, {flow_control, Mode, FlowControl, CreditsEts, StatsEts}).

%% nerlnetSettings shuffleEachEpoch: CSV sources of a training phase send their
%% batches in a new (seeded) order every epoch (sourceSendingPolicies:epoch_order/3)
init_shuffle(SourceEtsRef, TransmitterEts, MyName) ->
  Csv = ets:lookup_element(SourceEtsRef, source_nif_ref, ?DATA_IDX) =:= none,
  Training = ets:lookup_element(SourceEtsRef, current_phase, ?DATA_IDX) =:= ?PHASE_TRAINING_ATOM,
  case catch nerlSettings:get(shuffleEachEpoch) of
    #{enabled := true, seed := Seed} when Csv, Training ->
      ets:insert(TransmitterEts, {shuffle_each_epoch, {Seed, MyName}});
    _ -> ok
  end.

%% {ClientName, SourceName, N} from a client
add_credits(Body) ->
  EtsRef = get(source_ets),
  CreditsEts = ets:lookup_element(EtsRef, credits_ets, ?DATA_IDX),
  StatsEts = get(source_stats_ets),
  stats:count_received(StatsEts, {credit, Body}),
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {ClientName, _SourceName, N}} when is_atom(ClientName), is_integer(N), N > 0 ->
      ets:update_counter(CreditsEts, ClientName, N, {ClientName, 0});
    Other ->
      stats:increment_bad_messages(StatsEts),
      ?LOG_WARNING("Source ~p: bad credit message ~p", [get(myName), Other])
  end.

%% casting policy over the frame wire: one batchMulti message per batch for all
%% clients (routers regroup it by next hop) instead of one message per worker
batch_multi_enabled(Method, ClientWorkerPairs) ->
  integer_to_list(Method) =:= ?SOURCE_POLICY_CASTING_IDX andalso length(ClientWorkerPairs) > 1
    andalso nerlSettings:get([transport, wire]) =:= frame. % the built-in default (frame) when no settings are stored

%% Reply for get_source_nif_ref calls
source_nif_ref_reply() ->
  case ets:lookup_element(get(source_ets), source_nif_ref, ?DATA_IDX) of
    none -> {error, not_a_stream_source};
    Ref -> {ok, Ref}
  end.

%% @doc CSV of a zlib CSV piece from the main server. Remote input: the
%% inflated size is bounded by ?CSV_PIECE_MAX_INFLATED_BYTES (zip bomb) and a
%% corrupt piece is an error (castingHandler answers 400), never a crash.
-spec inflate_csv(term()) -> {ok, binary()} | {error, term()}.
inflate_csv(CompressedData) -> inflate_csv(CompressedData, ?CSV_PIECE_MAX_INFLATED_BYTES).

-spec inflate_csv(term(), pos_integer()) -> {ok, binary()} | {error, term()}.
inflate_csv(CompressedData, MaxBytes) when is_binary(CompressedData) ->
  case nerl_tools:bounded_inflate(CompressedData, MaxBytes) of
    {ok, CsvBinary} -> {ok, CsvBinary};
    {error, too_large} -> {error, {csv_piece_too_large, MaxBytes}};
    {error, {bad_zlib, Reason}} -> {error, {bad_csv_piece, Reason}}
  end;
inflate_csv(_CompressedData, _MaxBytes) -> {error, {bad_csv_piece, not_a_binary}}.

%% CSV piece from the API server (inflated, inflate_csv/1) -> NerlTensor batches.
%% Native parser (sourceNIF, binaries end to end); falls back to the Erlang parser.
parse_csv_data(MyName, BatchSize, NerlTensorType, CsvBinary) ->
  ?LOG_NOTICE("Source ~p, Receiving and parsing data", [MyName]),
  case catch sourceNIF:parse_csv(CsvBinary, BatchSize, NerlTensorType) of
    {ok, Batches, SampleSize, _NumOfSamples} -> {Batches, SampleSize};
    Other ->
      ?LOG_WARNING("Source ~p native CSV parser unavailable (~p) - using the Erlang parser", [MyName, Other]),
      erlang_parse_csv(MyName, BatchSize, NerlTensorType, CsvBinary)
  end.

%% The Erlang parser runs in its own process: it crashes on a CSV it cannot
%% parse (unknown type, a cell that is not a number, no rows) and its
%% receive loops must not take the messages of this source. A failed parse
%% is logged and counted (bad_messages); the source keeps running with no
%% batch and still acks dataReady, so the experiment does not wait forever.
erlang_parse_csv(MyName, BatchSize, NerlTensorType, CsvBinary) ->
  {Pid, Ref} = spawn_monitor(fun() ->
                                 exit({parsed, parser:parseCSV(MyName, BatchSize, NerlTensorType, binary_to_list(CsvBinary))})
                             end),
  receive
    {'DOWN', Ref, process, Pid, {parsed, {Batches, SampleSize}}} when is_list(Batches), is_integer(SampleSize) ->
      {Batches, SampleSize};
    {'DOWN', Ref, process, Pid, Reason} ->
      ?LOG_ERROR("Source ~p could not parse its CSV data (type ~p): ~P - no batch to send",
                 [MyName, NerlTensorType, Reason, 12]),
      catch stats:increment_bad_messages(get(source_stats_ets)),
      {[], 0}
  end.
