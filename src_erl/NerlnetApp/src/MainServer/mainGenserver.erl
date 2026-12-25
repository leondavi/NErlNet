%%%-------------------------------------------------------------------
%%% @author Tal Kapelnik, Haran Cohen, Guy Perets, David Leon
%%% @copyright (C) 2024, Nerlnet
%%% @doc Main server of a Nerlnet cluster.
%%%
%%% Messages to the apiServer (acks, phase results) are handed to the linked
%%% mainApiNotifier process (protocol v2, FIFO, never blocks this server).
%%% Phase results are kept as {KeyBin, NerlTensorBin} records in
%%% phase_res_data_ets and reach the apiServer as
%%%   - NRES v1 chunks (results format nres1, negotiated per phase by
%%%     clientsPhaseUpdate): flushed every results.chunkBytes bytes or
%%%     results.flushIntervalMs ms, the LAST chunk right before the ack that
%%%     ends the phase
%%%   - one legacy json message (results format json) before that ack.
%%% Busy refusals: after every message the server publishes its control status
%%% in its process dictionary (?CONTROL_STATUS_PD_KEY); the HTTP handlers read
%%% it (control_status/1) and answer 409 to a clientsPhaseUpdate, startCasting
%%% or updateCSV that busy/2 refuses, instead of a 200 for a request that would
%%% be dropped (the apiServer would wait for its ack forever) or that would
%%% corrupt the running phase. The server applies busy/2 again on arrival.
%%% @end
%%% Created : 27. Apr 2021 3:35 AM
%%%-------------------------------------------------------------------
-module(mainGenserver).
-author("kapelnik").

-behaviour(gen_server).
-include("../nerl_tools.hrl").
-include("../Stats/stats.hrl").
-include("mainServerDefs.hrl").

%% API
-export([start_link/1]).
-export([control_status/1, busy/2]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(SERVER, ?MODULE).
-define(CONTROL_STATUS_PD_KEY, nerl_main_control_status).


-record(main_genserver_state, {myName, state, workersMap, clients, nerlnetGraph, sourcesCastingList = [], sourcesWaitingList = [], clientsWaitingList = [], statisticsMap, total_sources=0, sources_data_ready_ctr = 0}).

%%%===============================================================
%%% API
%%%===================================================================

%% @doc Spawns the server and registers the local name (unique)
-spec(start_link(args) ->
  {ok, Pid :: pid()} | ignore | {error, Reason :: term()}).
start_link(Args) ->
  {ok,Gen_Server_Pid} = gen_server:start_link({local, ?SERVER}, ?MODULE, Args, []),
  Gen_Server_Pid.

%% nothing calls the main server: an unexpected call is answered, the caller never hangs
handle_call(Call, _From, State) ->
    ?LOG_WARNING("main server ignored call ~P", [Call, 10]),
    {reply, {error, unknown_request}, State}.


%%%===================================================================
%%% gen_server callbacks
%%%===================================================================

%% @private
%% @doc Initializes the server
-spec(init(Args :: term()) ->
{ok, State :: #main_genserver_state{}} | {ok, State :: #main_genserver_state{}, timeout() | hibernate} |
{stop, Reason :: term()} | ignore).

init({MyName,ClientsNames,BatchSize,WorkersMap,NerlnetGraph , DeviceName}) ->
  nerl_tools:setup_logger(?MODULE),
  inets:start(),
  MyNameStr = atom_to_list(MyName),
  ?MAIN_SERVER_ATOM = MyName, % must be identical
  ?LOG_NOTICE("Main Server starts"),
  ConnectedEntities = [digraph:vertex(NerlnetGraph,Vertex) || Vertex <- digraph:out_neighbours(NerlnetGraph,?MAIN_SERVER_ATOM)],
  ?LOG_NOTICE("Main Server is connected to: ~p~n",[ConnectedEntities]),
  MainServerEts = ets:new(main_server_ets , [set]),
  PhaseResultDataEts = ets:new(phase_res_data_ets, [set]),
  put(main_server_ets, MainServerEts),
  put(phase_res_data_ets, PhaseResultDataEts),
  put(nerlnet_graph, NerlnetGraph),
  put(device_name, DeviceName),
  put(active_phase, none),
  put(curr_phase_ack, undefined),
  EtsStats = ets:new(stats , [set]),
  put(etsStats, EtsStats), %% All entities including mainServer ets tables statistics
  Entities = [digraph:vertex(NerlnetGraph,Vertex) || Vertex <- digraph:vertices(NerlnetGraph)--[?API_SERVER_ATOM]],
  EntitiesNames = [Name || {Name, _CommTuple} <- Entities],
  generate_stats_ets_tables(EntitiesNames),
  ets:insert(MainServerEts , {entities_names_list , EntitiesNames -- [?MAIN_SERVER_ATOM]}),
  ets:insert(MainServerEts , {batch_size , BatchSize}),
  ets:insert(MainServerEts , {workers_map , WorkersMap}),
  ets:insert(MainServerEts , {clients_names_list , ClientsNames}),
  ets:insert(MainServerEts , {stats_pending_entities, []}), % entities that did not answer the current getStatistics yet
  ets:insert(MainServerEts , {json_received_devices, []}), % devices that reported their JSONs (once each)
  ets:insert(MainServerEts , {json_received_acked, false}),
  % Getting the router that main server is connected with
  {MyRouterHost,MyRouterPort} = nerl_tools:getShortPath(MyName,hd(ClientsNames),get(nerlnet_graph)),
  ets:insert(MainServerEts, {my_router,{MyRouterHost,MyRouterPort}}),
  {ok, NotifierPid} = start_api_notifier(NerlnetGraph, {MyRouterHost, MyRouterPort}),
  %% messages through routers leave via this entity's link senders (per-link stats, K11)
  nerlTransport:register_entity(MyName, #{graph => NerlnetGraph, stats_ets => get_entity_stats_ets(?MAIN_SERVER_ATOM)}),
  nerlTransport:set_origin(MyName),
  put(api_notifier, NotifierPid),
  init_results_state(),
  State = #main_genserver_state{myName = MyNameStr , state=idle, total_sources=0, sources_data_ready_ctr = 0},
  publish_control_status({noreply, State}),
  {ok, State}.


%% Every request (messages of the entities and the apiServer): bytes_received of the
%% main server, as clients count them; the clauses of handle_request/2 count the messages
handle_cast(Request, State) ->
  count_received_bytes(Request),
  Result = handle_request(Request, State),
  publish_control_status(Result),
  Result.

%%% ------------------------------------------------------------------
%%% Control status (busy refusals)
%%% ------------------------------------------------------------------
-type control_status() :: #{state := idle | casting, sources_waiting := boolean(),
                            clients_waiting := boolean(), phase_ack := atom()}.

publish_control_status({noreply, #main_genserver_state{state = MainState, sourcesWaitingList = Sources,
                                                       clientsWaitingList = Clients}}) ->
  put(?CONTROL_STATUS_PD_KEY, #{state => MainState, sources_waiting => Sources =/= [],
                                clients_waiting => Clients =/= [], phase_ack => get(curr_phase_ack)}).

control_status_of(#main_genserver_state{} = State) ->
  publish_control_status({noreply, State}),
  get(?CONTROL_STATUS_PD_KEY).

%% @doc The control status the main server Pid published (undefined: none yet,
%% not a main server, or not alive). Never blocks on the server.
-spec control_status(pid()) -> control_status() | undefined.
control_status(Pid) when is_pid(Pid) ->
  case catch erlang:process_info(Pid, {dictionary, ?CONTROL_STATUS_PD_KEY}) of
    {{dictionary, ?CONTROL_STATUS_PD_KEY}, Status} when is_map(Status) -> Status;
    _ -> undefined
  end;
control_status(_) -> undefined.

%% @doc false, or {busy, Why} when the main server must refuse the request:
%%   phase_update   while the sources are casting (it would drop the results of the
%%                  running phase, change its results tag and move the clients)
%%   start_casting  unless idle with no source and no client still awaited (dropped)
%%   update_csv     unless idle (a piece is dropped while the sources are casting)
-spec busy(phase_update | start_casting | update_csv, control_status() | undefined) -> false | {busy, binary()}.
busy(_Kind, undefined) -> false;
busy(phase_update, #{state := casting}) -> {busy, <<"the sources are casting a phase">>};
busy(phase_update, _Status) -> false;
busy(start_casting, #{state := casting}) -> {busy, <<"the sources are casting a phase">>};
busy(start_casting, #{sources_waiting := true}) -> {busy, <<"sources are still waiting for their data">>};
busy(start_casting, #{clients_waiting := true}) -> {busy, <<"clients have not reached the phase yet">>};
busy(start_casting, _Status) -> false;
busy(update_csv, #{state := casting}) -> {busy, <<"the sources are casting a phase">>};
busy(update_csv, _Status) -> false.

handle_request({initCSV, _Index, TotalSources, SourceName, WorkersList, Phase, NumOfBatches, NerlTensorType, DataCompressed}, State = #main_genserver_state{state = idle}) ->
  %% remote input: the source must be an entity of the experiment, the total a number
  case {string:to_integer(TotalSources), known_atom(SourceName)} of
    {{TotalSourcesInt, _Rest}, SourceAtom} when is_integer(TotalSourcesInt), SourceAtom =/= undefined ->
      {noreply, init_csv(TotalSourcesInt, SourceAtom, WorkersList, Phase, NumOfBatches, NerlTensorType, DataCompressed, State)};
    Bad ->
      bad_message(initCSV, {TotalSources, SourceName, Bad}),
      {noreply, State}
  end;

%% a source piece while the sources are casting: dropped (the piece holds the
%% whole compressed csv: it is never written to the log)
handle_request({initCSV, _Index, _TotalSources, SourceName, _WorkersList, _Phase, _NumOfBatches, _NerlTensorType, _DataCompressed},
               State = #main_genserver_state{state = MainState}) ->
  ?LOG_ERROR("updateCSV of source ~P dropped: the main server is ~p, pieces are accepted when it is idle",
             [SourceName, 4, MainState]),
  catch stats:increment_bad_messages(get_entity_stats_ets(?MAIN_SERVER_ATOM)),
  {noreply, State};

handle_request({restart, _Body} , State = #main_genserver_state{}) ->
  ?LOG_NOTICE("*************NERLNET RESTARTING*************"),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  restart_devices(get(nerlnet_graph), get(api_notifier)), % runs in its own process
  {noreply, State#main_genserver_state{}};

%% model checkpoints (nerlCheckpoint): saveModels / loadModels of the apiServer,
%% one modelsCheckpointDone per worker from its client
handle_request({Op, Body}, State) when Op =:= saveModels; Op =:= loadModels ->
  stats:increment_messages_received(get_entity_stats_ets(?MAIN_SERVER_ATOM)),
  case nerlCheckpoint:parse_request(Body) of
    {ok, Request} -> start_checkpoint(checkpoint_op(Op), Request);
    Bad -> bad_message(Op, Bad)
  end,
  {noreply, State};

handle_request({modelsCheckpointDone, Body}, State) ->
  stats:increment_messages_received(get_entity_stats_ets(?MAIN_SERVER_ATOM)),
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {ReqId, Worker, Op, Result}} -> checkpoint_result(ReqId, Worker, Op, Result);
    Bad -> bad_message(modelsCheckpointDone, Bad)
  end,
  {noreply, State};

handle_request({jsonReceived,Body}, State = #main_genserver_state{}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {DeviceName, TotalNumberOfDevices}} when is_integer(TotalNumberOfDevices) ->
      json_received(DeviceName, TotalNumberOfDevices, StatsEts);
    Bad -> bad_message(jsonReceived, Bad)
  end,
  {noreply, State#main_genserver_state{}};

% Updating mainserver process dict with active phase!
% (old handlers cast without options: legacy json results)
handle_request({clientsPhaseUpdate , Phase}, State = #main_genserver_state{}) ->
  handle_request({clientsPhaseUpdate , Phase, #{results_format => json}}, State);

%% An unknown phase changes nothing: no client is asked to move, so none is
%% awaited (a waiting list would block every later startCasting).
handle_request({clientsPhaseUpdate , Phase, PhaseOpts}, State = #main_genserver_state{myName = MyName}) ->
  ?LOG_INFO("Received clientsPhaseUpdate message with phase ~p",[Phase]),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  PhaseClient = case busy(phase_update, control_status_of(State)) of
                  {busy, Why} -> {busy, Why};
                  false -> phase_client(Phase)
                end,
  case PhaseClient of
    {busy, Reason} ->
      %% a request that raced with the start of casting (the handler answers 409 otherwise)
      ?LOG_ERROR("clientsPhaseUpdate ~P refused: ~s", [Phase, 4, Reason]),
      stats:increment_bad_messages(StatsEts),
      {noreply, State};
    undefined ->
      ?LOG_ERROR("Wrong phase was received: ~p",[Phase]),
      stats:increment_bad_messages(StatsEts),
      {noreply, State};
    {ActivePhase, ClientAction} ->
      put(curr_phase_ack , update_phase_done),
      new_results_phase(maps:get(results_format, PhaseOpts, json), maps:get(results_tag, PhaseOpts, 0)),
      stats:increment_messages_received(StatsEts),
      put(active_phase, ActivePhase),
      update_clients_phase(ClientAction, MyName),
      ListOfClients = ets:lookup_element(get(main_server_ets), clients_names_list, ?DATA_IDX),
      {noreply, State#main_genserver_state{clientsWaitingList = ListOfClients}}
  end;

handle_request({clientsTraining, Body}, State = #main_genserver_state{state = casting}) ->
  ?LOG_WARNING("Received training request during casting phase",[]),
  ?LOG_INFO("Body content ~P",[Body, 20]),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  stats:increment_bad_messages(StatsEts),
  {noreply, State#main_genserver_state{}};

handle_request({clientsTraining, _Body}, State = #main_genserver_state{myName = MyName}) ->
%%  send router http request, to route this message to all sensors
  ?LOG_INFO("Casts the training phase message to all clients"),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  ClientTrainingAction = clientTraining, % client! not clients!
  update_clients_phase(ClientTrainingAction, MyName), % update all clients with clientsTraining phase
  stats:increment_messages_sent(StatsEts),
  ListOfClients = ets:lookup_element(get(main_server_ets), clients_names_list, ?DATA_IDX),
  {noreply, State#main_genserver_state{clientsWaitingList = ListOfClients}};

handle_request({clientsPredict, Body}, State = #main_genserver_state{state = casting}) ->
  ?LOG_WARNING("Received prediction request during casting phase",[]),
  ?LOG_INFO("Body content ~P",[Body, 20]),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  stats:increment_bad_messages(StatsEts),
  {noreply, State#main_genserver_state{}};

handle_request({clientsPredict,_Body}, State = #main_genserver_state{myName = MyName}) ->
  %  send router http request, to rout this message to all sensors
  %  updating all clients on clientsPredict state
  ?LOG_INFO("Casts the prediction phase message to all clients"),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  PhaseAtom = clientPredict,
  update_clients_phase(PhaseAtom, MyName),
  stats:increment_messages_sent(StatsEts),
  ListOfClients = ets:lookup_element(get(main_server_ets), clients_names_list, ?DATA_IDX),

  {noreply, State#main_genserver_state{clientsWaitingList = ListOfClients}};


handle_request({statistics,Body}, State = #main_genserver_state{myName = MyName}) ->
    StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
    stats:increment_messages_received(StatsEts),
    if Body == <<"getStatistics">> ->   %% initial message from APIServer, get stats from entities
        %% a new request: replies still missing from an earlier one do not count for it
        ets:insert(get(main_server_ets), {stats_pending_entities, ets:lookup_element(get(main_server_ets), entities_names_list, ?DATA_IDX)}),
        %% an entity that never answers (crashed, unreachable) must not cost the whole report:
        %% at the deadline the statistics of the entities that answered are sent
        Round = make_ref(),
        put(stats_round, Round),
        erlang:send_after(application:get_env(nerlnetApp, stats_collect_timeout_ms, ?STATS_COLLECT_TIMEOUT_MS), self(), {stats_deadline, Round}),
        statistics_requests_to_entities(), % Broadcast sends - worth 1 message
        stats:increment_messages_sent(StatsEts);
      Body == <<>> ->  ?LOG_ERROR("~p: Wrong statistics message",[MyName]);

      true ->
          %% statistics arrived from Entity
          case nerl_tools:safe_binary_to_term(Body) of
            {ok, {From, StatsEtsEncStr}} when is_atom(From), is_list(StatsEtsEncStr) ->
              %% a flat character list: it is concatenated into the report (list_to_binary)
              case io_lib:latin1_char_list(StatsEtsEncStr) of
                true -> entity_statistics_received(From, StatsEtsEncStr);
                false -> bad_message(statistics, {From, StatsEtsEncStr})
              end;
            Bad -> bad_message(statistics, Bad)
          end
      end,
    {noreply, State#main_genserver_state{}};

%% Trigerred when Source finished to cast all of its batches.
%% sourcesCastingList - List of sources that are still casting - this function  removes the source from this list
handle_request({sourceDone,Body}, State = #main_genserver_state{myName = MyName, sourcesCastingList = SourcesCastingList}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  case decoded_name(Body) of
    undefined -> bad_message(sourceDone, Body), {noreply, State};
    SourceName -> source_done(SourceName, MyName, SourcesCastingList, StatsEts, State)
  end;

% Each update CSV process generates sourceAck that is sent to main server when all sources are ready
handle_request({sourceAckDataReady,Body}, State = #main_genserver_state{sourcesWaitingList = WaitingList, total_sources = TotalSources, sources_data_ready_ctr = SourcesDataReadyCtr}) ->
    StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
    stats:increment_messages_received(StatsEts),
    case decoded_name(Body) of
      undefined -> bad_message(dataReady, Body), {noreply, State};
      SourceName -> source_data_ready(SourceName, WaitingList, TotalSources, SourcesDataReadyCtr, State)
    end;

handle_request({clientAck,Body}, State = #main_genserver_state{clientsWaitingList = WaitingList}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  case decoded_name(Body) of
    undefined -> bad_message(clientAck, Body), {noreply, State};
    ClientName -> client_ack(ClientName, WaitingList, State)
  end;

%%TODO change Client_Names to list of clients
handle_request({startCasting,SourcesNames}, State = #main_genserver_state{state = idle, sourcesCastingList=CastingList, sourcesWaitingList = [], clientsWaitingList = []}) ->
  put(curr_phase_ack , start_casting_done),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  SourcesList = re:split(binary_to_list(SourcesNames), "," , [{return, list}]), 
  %% NumOfSampleToSend = lists:last(Splitted),
  %% Sources = lists:sublist(Splitted,length(Splitted)-1),
  %% only sources of the experiment (no atoms from remote input)
  {SourcesAtoms, Unknown} = lists:partition(fun(A) -> A =/= undefined end, [known_atom(N) || N <- SourcesList]),
  Unknown =/= [] andalso bad_message(startCasting, SourcesNames),
  sources_start_casting(SourcesAtoms), % each source gets a unicast message of start casting action
  stats:increment_messages_sent(StatsEts, length(SourcesAtoms)),
  {noreply, State#main_genserver_state{ state = casting, sourcesCastingList = CastingList++SourcesAtoms}};


handle_request({startCasting,_SourceNames}, State = #main_genserver_state{sourcesWaitingList = SourcesWaiting, clientsWaitingList = ClientsWaiting}) ->
  ?LOG_WARNING("There are Sources and Clients that are still waiting! ~p",[{SourcesWaiting, ClientsWaiting}]),
  {noreply, State};


handle_request({stopCasting, SourceName}, State = #main_genserver_state{state = casting}) ->
    StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
    stats:increment_messages_received(StatsEts),
  
    {RouterHost,RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
    % TODO - implement in source this function when SourceStatem is in cast mode
    ?LOG_ERROR("Unsupported yet"),
    %{RouterHost,RouterPort} = maps:get(list_to_atom(binary_to_list(Source_Names)),ConnectionMap),
    case known_atom(SourceName) of
      undefined -> bad_message(stopCasting, SourceName);
      SourceAtom -> router_request(RouterHost, RouterPort, [SourceAtom], atom_to_list(stopCasting), "")
    end,
    {noreply, State#main_genserver_state{state = idle}};

handle_request({lossFunction,<<>>}, State = #main_genserver_state{}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_bad_messages(StatsEts),
  ?LOG_ERROR("Empty loss function body received"),
  {noreply, State#main_genserver_state{}};

% sending loss to ApiServer when data of loss is received from worker (through client)
% trainRes
handle_request({lossFunction,Body}, State = #main_genserver_state{myName = MyName}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  try binary_to_term(Body, [safe]) of
    Report -> store_loss(MyName, Report)
  catch Err:E ->
        ?LOG_ERROR("~p Error receiving loss function ~P",[MyName, {Err,E}, 20])
  end,
  {noreply, State#main_genserver_state{}};

% loss reports batched by a client: list of lossFunction bodies (decoded terms)
handle_request({lossFunctionBatch,Body}, State = #main_genserver_state{myName = MyName}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  stats:increment_messages_received(StatsEts),
  try binary_to_term(Body, [safe]) of
    Reports when is_list(Reports) -> lists:foreach(fun(Report) -> store_loss(MyName, Report) end, Reports);
    Other -> stats:increment_bad_messages(StatsEts),
             ?LOG_ERROR("~p Wrong loss function batch received: ~P", [MyName, Other, 20])
  catch Err:E ->
        stats:increment_bad_messages(StatsEts),
        ?LOG_ERROR("~p Error receiving loss function batch ~P",[MyName, {Err,E}, 20])
  end,
  {noreply, State#main_genserver_state{}};


% predictRes
handle_request({predictRes,Body}, State) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  _BatchSize = ets:lookup_element(get(main_server_ets), batch_size, ?DATA_IDX),
  stats:increment_messages_received(StatsEts),
  try 
      {WorkerName, SourceName, {NerlTensor, NerlTensorType}, TimeNIF , WorkerToken, BatchID, BatchTS} = binary_to_term(Body, [safe]),
      % data is encoded in key with separators as follows:
      % WorkerName + SourceName + BatchID + BatchTS + TimeNIF + WorkerToken + NerlTensorType
      Key = nerlResultsCodec:result_key(WorkerName, SourceName, BatchID, BatchTS, TimeNIF, WorkerToken, NerlTensorType),
      store_phase_result_data_to_send_ets(Key, NerlTensor)
  catch Err:E ->  
    bad_message(predictRes, {Err, E})
  end,
  {noreply, State};


%% another device did not deploy this session (nerlnetDeploy): the apiServer
%% raises it at once (main_server_error) instead of waiting for its timeout
handle_request({device_deploy_failed, Msg}, State) when is_binary(Msg) ->
  ?LOG_ERROR("~ts", [Msg]),
  catch stats:increment_bad_messages(get_entity_stats_ets(?MAIN_SERVER_ATOM)),
  mainApiNotifier:main_server_error(get(api_notifier), Msg),
  {noreply, State};

% outcome of a delivery of mainApiNotifier (statistics of the main server)
handle_request({api_notifier_report, Event}, State = #main_genserver_state{}) ->
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM),
  case Event of
    {sent, _Kind} -> stats:increment_messages_sent(StatsEts);
    {fallback, _Kind, _Why} -> stats:increment_messages_sent(StatsEts);
    _Failed -> stats:increment_bad_messages(StatsEts)
  end,
  {noreply, State};

handle_request(Request, State = #main_genserver_state{}) ->
  ?LOG_ERROR("main server cast ignored request ~P",[Request, 20]),
  {noreply, State}.

%% @private
%% @doc Handling all non call/cast messages
-spec(handle_info(Info :: timeout() | term(), State :: #main_genserver_state{}) ->
{noreply, NewState :: #main_genserver_state{}} |
{noreply, NewState :: #main_genserver_state{}, timeout() | hibernate} |
{stop, Reason :: term(), NewState :: #main_genserver_state{}}).
handle_info(flush_results, State = #main_genserver_state{}) ->
  put(results_flush_timer, undefined),
  case get(results_format) =:= nres1 andalso ets:info(get(phase_res_data_ets), size) > 0 of
    true -> flush_results(false);
    false -> ok
  end,
  {noreply, State};
handle_info({stats_deadline, Round}, State = #main_genserver_state{}) ->
  MainServerEts = get(main_server_ets),
  case get(stats_round) =:= Round andalso ets:lookup_element(MainServerEts, stats_pending_entities, ?DATA_IDX) of
    Missing when is_list(Missing), Missing =/= [] ->
      ?LOG_WARNING("Statistics: no answer from ~p within ~p ms - sending the statistics of the other entities",
                   [Missing, application:get_env(nerlnetApp, stats_collect_timeout_ms, ?STATS_COLLECT_TIMEOUT_MS)]),
      ets:insert(MainServerEts, {stats_pending_entities, []}),
      send_statistics_report(ets:lookup_element(MainServerEts, entities_names_list, ?DATA_IDX) -- Missing);
    _ -> ok % answered in time, or a newer request
  end,
  {noreply, State};
handle_info({checkpoint_deadline, ReqId}, State = #main_genserver_state{}) ->
  case get({checkpoint, ReqId}) of
    undefined -> ok;
    #{pending := Pending} ->
      ?LOG_WARNING("Checkpoint request ~p: no answer from ~p within ~p ms", [ReqId, Pending, ?CHECKPOINT_TIMEOUT_MS]),
      finish_checkpoint(ReqId)
  end,
  {noreply, State};
handle_info(_Info, State = #main_genserver_state{}) ->
{noreply, State}.


%% @private
%% @doc This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any
%% necessary cleaning up. When it returns, the gen_server terminates
%% with Reason. The return value is ignored.
-spec(terminate(Reason :: (normal | shutdown | {shutdown, term()} | term()),
    State :: #main_genserver_state{}) -> term()).
terminate(_Reason, _State = #main_genserver_state{}) ->
ok.

%% @private
%% @doc Convert process state when code is changed
-spec(code_change(OldVsn :: term() | {down, term()}, State :: #main_genserver_state{},
Extra :: term()) ->
{ok, NewState :: #main_genserver_state{}} | {error, Reason :: term()}).
code_change(_OldVsn, State = #main_genserver_state{}, _Extra) ->
{ok, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

%% the phase of a clientsPhaseUpdate body and the client action of that phase
phase_client(Phase) ->
  case catch iolist_to_binary(Phase) of
    <<"training">> -> {training, clientTraining};
    <<"prediction">> -> {prediction, clientPredict};
    _Else -> undefined
  end.

%% the internal reports of mainApiNotifier are not communication
count_received_bytes({api_notifier_report, _Event}) -> ok;
count_received_bytes({device_deploy_failed, _Msg}) -> ok;
count_received_bytes(Request) ->
  catch stats:add_bytes_received(get_entity_stats_ets(?MAIN_SERVER_ATOM), Request),
  ok.

%% bytes_sent of the main server (the callers count the messages)
router_request(RouterHost, RouterPort, Destinations, ActionStr, MessageBody) ->
  Result = nerl_tools:http_router_request(RouterHost, RouterPort, Destinations, ActionStr, MessageBody),
  catch stats:add_bytes_sent(get_entity_stats_ets(?MAIN_SERVER_ATOM), MessageBody),
  Result.

update_clients_phase(PhaseAtom, MessageBody) when is_atom(PhaseAtom) ->
  ListOfClients = ets:lookup_element(get(main_server_ets), clients_names_list, ?DATA_IDX),
  {RouterHost,RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
  ActionStr = atom_to_list(PhaseAtom),
  DestinationsList = ListOfClients,
  router_request(RouterHost, RouterPort, DestinationsList, ActionStr, MessageBody).

% Sends requests for statisics from all entities excludes main server
statistics_requests_to_entities() ->
  ListOfEntities = ets:lookup_element(get(main_server_ets), entities_names_list, ?DATA_IDX),
  % remove mainServer from the list
  %DestinationsList = lists:map(fun({Entity , CommTuple}) when Entity =/= ?MAIN_SERVER_ATOM -> {Entity, CommTuple} end, ListOfEntities),
  {RouterHost,RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
  ActionStr = atom_to_list(statistics),
  MessageBody = "", % there is no need for body in statistics request
  router_request(RouterHost, RouterPort, ListOfEntities, ActionStr, MessageBody).

generate_stats_ets_tables(EntitiesNamesList) ->
  MainServerEtsStats = get(etsStats),
  Func = 
    fun(Name) ->
        EntityStatsEts = stats:generate_stats_ets(),
        ets:insert(MainServerEtsStats, {Name, EntityStatsEts})
    end,
  lists:foreach(Func, EntitiesNamesList).

get_entity_stats_ets(EntityName) ->
  MainServerEtsStats = get(etsStats),
  ets:lookup_element(MainServerEtsStats, EntityName , ?DATA_IDX).

get_entity_stats_ets_str(EntityName) ->
  MainServerEtsStats = get(etsStats),
  ets:lookup_element(MainServerEtsStats, EntityName , ?DATA_IDX).

set_entity_stats_ets_str(EntityName , StatsEncStr) ->
  MainServerEtsStats = get(etsStats),
  %% the first report of an entity replaces the table made for it at init: delete it (the main
  %% server's own table is never replaced, see entity_statistics_received/2)
  case ets:lookup(MainServerEtsStats, EntityName) of
    [{_, OldTable}] when is_reference(OldTable) -> catch ets:delete(OldTable);
    _ -> ok
  end,
  ets:insert(MainServerEtsStats, {EntityName, StatsEncStr}).


sources_start_casting([])->done;
sources_start_casting([CurrSource|RemainingSources]) ->
  ?LOG_NOTICE("Sending start casting command to: ~p",[CurrSource]),
  ActionStr = atom_to_list(startCasting),
  {RouterHost,RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
  router_request(RouterHost, RouterPort, [CurrSource], ActionStr, []),
  sources_start_casting(RemainingSources).


%% Acks go through mainApiNotifier (direct POST /ackPy, FIFO with the results)
ack(MsgStr) ->
  mainApiNotifier:ack(get(api_notifier), MsgStr).

start_api_notifier(NerlnetGraph, {RouterHost, RouterPort}) ->
  {ApiHost, ApiPort} = case digraph:vertex(NerlnetGraph, ?API_SERVER_ATOM) of
                         {?API_SERVER_ATOM, {Host, Port, _DeviceName}} -> {Host, Port};
                         false -> {undefined, undefined}
                       end,
  MainServerPid = self(),
  StatsEts = get_entity_stats_ets(?MAIN_SERVER_ATOM), % public: the notifier counts the bytes it delivers
  %% nerlnetApp env api_notifier_budget_ms: retry budget of a message (tests without an apiServer)
  mainApiNotifier:start_link(#{api_host => ApiHost, api_port => ApiPort,
      budget_ms => application:get_env(nerlnetApp, api_notifier_budget_ms, ?API_NOTIFIER_BUDGET_MS),
      router_fun => fun(Action, Body) -> nerl_tools:http_router_request(RouterHost, RouterPort, [?API_SERVER_ATOM], Action, Body) end,
      report_fun => fun(Event) -> gen_server:cast(MainServerPid, {api_notifier_report, Event}) end,
      bytes_fun => fun(Bytes) -> stats:increment_bytes_sent(StatsEts, Bytes) end}).

%%% ------------------------------------------------------------------
%%% Phase results
%%% ------------------------------------------------------------------
init_results_state() ->
  put(results_format, json),
  put(results_phase_seq, 0),
  put(results_tag, 0),
  put(results_chunk_seq, 0),
  put(results_pending_bytes, 0),
  put(results_flush_timer, undefined),
  put(results_chunk_bytes, nerlSettings:get([results, chunkBytes])),
  put(results_flush_interval_ms, nerlSettings:get([results, flushIntervalMs])).

%% Tag: results tag of the phase run (x-nerl-results-tag, 0 = none), written
%% into every NRES chunk of the phase
new_results_phase(Format, Tag) ->
  case ets:info(get(phase_res_data_ets), size) of
    0 -> ok;
    Stale ->
      ?LOG_WARNING("Dropping ~p results that were not sent before the new phase", [Stale]),
      clean_phase_result_data_to_send_ets()
  end,
  cancel_flush_timer(),
  put(results_format, Format),
  put(results_tag, Tag),
  put(results_phase_seq, get(results_phase_seq) + 1),
  put(results_chunk_seq, 0),
  put(results_pending_bytes, 0),
  ?LOG_INFO("Phase results format: ~p, tag: ~p", [Format, Tag]).

%% statistics of one entity for the current getStatistics request; when every
%% entity answered it: one report to the apiServer. A reply of an entity that
%% is not pending (duplicate, late answer of an earlier request, unknown name,
%% the main server itself) is ignored: it must neither complete the request
%% early nor replace the main server's own statistics table.
entity_statistics_received(From, StatsEtsEncStr) ->
  %% the message was counted by handle_request({statistics, _})
  MainServerEts = get(main_server_ets),
  Pending = ets:lookup_element(MainServerEts, stats_pending_entities, ?DATA_IDX),
  case lists:member(From, Pending) of
    false ->
      ?LOG_WARNING("statistics of ~p ignored: no getStatistics request is waiting for it", [From]),
      ignored;
    true ->
      set_entity_stats_ets_str(From, StatsEtsEncStr),
      case Pending -- [From] of
        [] ->  %% got stats from all entities
          ets:insert(MainServerEts, {stats_pending_entities, []}),
          send_statistics_report(ets:lookup_element(MainServerEts, entities_names_list, ?DATA_IDX));
        StillPending ->
          ets:insert(MainServerEts, {stats_pending_entities, StillPending}),
          wait_for_more_stats
      end
  end.

%% one statistics report to the apiServer: Entities (that answered this request) and the main server
send_statistics_report(Entities) ->
  MainServerEts = get(main_server_ets),
  Func = fun(Entity) ->
    EntityStatsEncStr = get_entity_stats_ets_str(Entity),
    atom_to_list(Entity) ++ ?API_SERVER_WITHIN_ENTITY_SEPERATOR ++ EntityStatsEncStr ++ ?API_SERVER_ENTITY_SEPERATOR
  end,
  MainServerEncStatsEts = stats:encode_ets_to_http_bin_str(get_entity_stats_ets_str(?MAIN_SERVER_ATOM)),
  MainServerStr = atom_to_list(?MAIN_SERVER_ATOM) ++ ?API_SERVER_WITHIN_ENTITY_SEPERATOR ++ MainServerEncStatsEts ++ ?API_SERVER_ENTITY_SEPERATOR,
  StatsToSend = lists:flatten([Func(Entity) || Entity <- Entities] ++ MainServerStr), % add main server to the list
  {RouterHost,RouterPort} = ets:lookup_element(MainServerEts, my_router, ?DATA_IDX),
  router_request(RouterHost,RouterPort, [?API_SERVER_ATOM], atom_to_list(statistics), list_to_binary(StatsToSend)).

%% a source finished casting; the last one moves the clients to idle. A
%% sourceDone of a source that is not casting (a re-sent control message, a
%% late one) is dropped: it must not move the clients to idle again.
source_done(SourceName, MyName, SourcesCastingList, StatsEts, State) ->
  case lists:member(SourceName, SourcesCastingList) of
    true -> source_done_member(SourceName, MyName, SourcesCastingList, StatsEts, State);
    false -> bad_message(sourceDone_not_casting, SourceName), {noreply, State}
  end.

source_done_member(SourceName, MyName, SourcesCastingList, StatsEts, State) ->
  UpdatedSourcesCastingList = SourcesCastingList--[SourceName],
  NextState =
    case UpdatedSourcesCastingList of
      [] -> % the list is empty - all sources were done casting their batches
        ?LOG_NOTICE("[Main-Server] All sources finished casting"),
        update_clients_phase(clientIdle, MyName),
        ListOfClients = ets:lookup_element(get(main_server_ets), clients_names_list, ?DATA_IDX),
        stats:increment_messages_sent(StatsEts),
        State#main_genserver_state{state = idle, sourcesCastingList = UpdatedSourcesCastingList, clientsWaitingList = ListOfClients, total_sources = 0};
      _ -> State#main_genserver_state{state = casting, sourcesCastingList = UpdatedSourcesCastingList}
    end,
  {noreply, NextState}.

%% the data of a source is ready; the apiServer streams each source separately,
%% so readiness is counted against the total of sources it announced. Only a
%% source that waits for its data counts (a re-sent dataReady must not
%% complete update_csv_done while another source is not ready).
source_data_ready(SourceName, WaitingList, TotalSources, SourcesDataReadyCtr, State) ->
  case lists:member(SourceName, WaitingList) of
    true -> source_data_ready_member(SourceName, WaitingList, TotalSources, SourcesDataReadyCtr, State);
    false -> bad_message(dataReady_not_waiting, SourceName), {noreply, State}
  end.

source_data_ready_member(SourceName, WaitingList, TotalSources, SourcesDataReadyCtr, State) ->
  NewWaitingList = WaitingList--[SourceName],
  SourcesDataReadyCtrNew = SourcesDataReadyCtr + 1,
  if
    SourcesDataReadyCtrNew =:= TotalSources ->
      ack(atom_to_list(update_csv_done)),
      {noreply, State#main_genserver_state{sourcesWaitingList = NewWaitingList, sources_data_ready_ctr = 0}};
    true -> {noreply, State#main_genserver_state{sourcesWaitingList = NewWaitingList, sources_data_ready_ctr = SourcesDataReadyCtrNew}}
  end.

%% a client reached the new phase; the last one completes the phase. A
%% clientReady of a client that is not awaited (a re-sent control message, a
%% stray one before any phase) is dropped: acking again would answer a wait
%% of the apiServer that belongs to a later phase.
client_ack(ClientName, WaitingList, State) ->
  case lists:member(ClientName, WaitingList) of
    true -> client_ack_member(ClientName, WaitingList, State);
    false -> bad_message(clientAck_not_waiting, ClientName), {noreply, State}
  end.

client_ack_member(ClientName, WaitingList, State) ->
  NewWaitingList = WaitingList--[ClientName], % waitingList is initialized in clientsTraining or clientsPredict handl cast calls
  if length(NewWaitingList) == 0 ->
       CurrPhaseAck = get(curr_phase_ack),
       % results first: the notifier delivers them before the ack (FIFO)
       send_phase_results(CurrPhaseAck =:= start_casting_done),
       ack(atom_to_list(CurrPhaseAck));
     true -> ok
  end,
  {noreply, State#main_genserver_state{clientsWaitingList = NewWaitingList}}.

%% updateCSV of one source (validated initCSV)
init_csv(TotalSourcesInt, SourceAtom, WorkersList, Phase, NumOfBatches, NerlTensorType, DataCompressed,
         State = #main_genserver_state{sourcesWaitingList = SourcesWaitingList, total_sources = TotalSourcesOld,
                                       sources_data_ready_ctr = SourcesDataReadyCtrOld}) ->
  {RouterHost,RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
  ActionStr = atom_to_list(updateCSV),
  WorkersListSeperated = string:split(WorkersList, ",", all),
  MessageBody = {WorkersListSeperated, Phase, NumOfBatches, NerlTensorType, DataCompressed},
  router_request(RouterHost,RouterPort, [SourceAtom], ActionStr, MessageBody), % update the source with its data
  UpdatedSourceWaitingList = SourcesWaitingList++[SourceAtom],
  {SourcesDataReadyCtr, NewTotalSources} =
    if
      TotalSourcesOld =/= TotalSourcesInt -> {0, TotalSourcesInt};
      true -> {SourcesDataReadyCtrOld, TotalSourcesOld}
    end,
  State#main_genserver_state{sourcesWaitingList = UpdatedSourceWaitingList, total_sources = NewTotalSources,
                             sources_data_ready_ctr = SourcesDataReadyCtr}.

%% a device reports it got the JSONs: {DeviceName, NumberOfOtherDevices}.
%% Devices are counted, not messages: the deployment retries /jsonReceived,
%% so one device may report twice; received_jsons_done is acked once, when
%% every other device (or, on a single device, this one) reported.
json_received(DeviceName, TotalNumberOfDevices, StatsEts) ->
  MainServerEts = get(main_server_ets),
  ?LOG_NOTICE("Device ~p received the json files and is ready to start", [DeviceName]),
  Devices = ets:lookup_element(MainServerEts, json_received_devices, ?DATA_IDX),
  NewDevices = case DeviceName =:= get(device_name) orelse lists:member(DeviceName, Devices) of
                 true -> Devices;
                 false -> [DeviceName | Devices]
               end,
  ets:insert(MainServerEts, {json_received_devices, NewDevices}),
  Ready = TotalNumberOfDevices =:= 0 orelse length(NewDevices) >= TotalNumberOfDevices,
  case Ready andalso not ets:lookup_element(MainServerEts, json_received_acked, ?DATA_IDX) of
    true ->
      ets:insert(MainServerEts, {json_received_acked, true}),
      ack(atom_to_list(received_jsons_done)),
      stats:increment_messages_sent(StatsEts);
    false -> ok
  end.

%% Remote input never creates atoms: names of existing entities only (undefined otherwise)
known_atom(Name) when is_atom(Name) -> Name;
known_atom(Name) when is_binary(Name) -> known_atom(binary_to_list(Name));
known_atom(Name) when is_list(Name) ->
  try list_to_existing_atom(string:trim(Name)) catch error:_ -> undefined end;
known_atom(_) -> undefined.

%%% ------------------------------------------------------------------
%%% Model checkpoints
%%% ------------------------------------------------------------------
checkpoint_op(saveModels) -> save;
checkpoint_op(loadModels) -> load.

%% sends the request to the clients of the workers; the report goes to the
%% apiServer (action modelsCheckpoint) when every worker answered or at the deadline
start_checkpoint(Op, #{request := ReqId, workers := Requested, dir := Dir}) ->
  WorkersMap = ets:lookup_element(get(main_server_ets), workers_map, ?DATA_IDX), % worker -> client
  Workers = case Requested of
              all -> lists:sort(maps:keys(WorkersMap));
              List -> List
            end,
  {Known, Unknown} = lists:partition(fun(W) -> maps:is_key(W, WorkersMap) end, Workers),
  Results = maps:from_list([{W, {error, <<"unknown_worker">>}} || W <- Unknown]),
  case get({checkpoint, ReqId}) of
    undefined -> ok;
    _ -> ?LOG_WARNING("Checkpoint request ~p replaces a pending request with the same id", [ReqId])
  end,
  put({checkpoint, ReqId}, #{op => Op, dir => Dir, pending => Known, results => Results}),
  {RouterHost, RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
  Clients = lists:usort([maps:get(W, WorkersMap) || W <- Known]),
  lists:foreach(fun(Client) ->
                    Mine = [W || W <- Known, maps:get(W, WorkersMap) =:= Client],
                    router_request(RouterHost, RouterPort, [Client], "modelsCheckpoint", {Op, ReqId, Mine, Dir})
                end, Clients),
  ?LOG_NOTICE("Checkpoint request ~p: ~p models of ~p workers (directory ~p)", [ReqId, Op, length(Known), Dir]),
  case Known of
    [] -> finish_checkpoint(ReqId);
    _ -> erlang:send_after(?CHECKPOINT_TIMEOUT_MS, self(), {checkpoint_deadline, ReqId})
  end.

checkpoint_result(ReqId, Worker, Op, Result) ->
  case get({checkpoint, ReqId}) of
    #{op := Op, pending := Pending, results := Results} = Req ->
      case lists:member(Worker, Pending) of
        true ->
          Rest = Pending -- [Worker],
          put({checkpoint, ReqId}, Req#{pending := Rest, results := Results#{Worker => Result}}),
          Rest =:= [] andalso finish_checkpoint(ReqId);
        false -> ?LOG_WARNING("Checkpoint request ~p: unexpected answer of ~p ignored", [ReqId, Worker])
      end;
    _ -> ?LOG_WARNING("Checkpoint answer of ~p for request ~p ignored (no such request)", [Worker, ReqId])
  end.

%% json report to the apiServer: {"request", "op", "dir", "results": {worker:
%% {"ok", "path" | "error"}}, "missing": [workers that did not answer]}
finish_checkpoint(ReqId) ->
  #{op := Op, dir := Dir, pending := Pending, results := Results} = erase({checkpoint, ReqId}),
  Entry = fun({ok, Path}) -> #{<<"ok">> => true, <<"path">> => Path};
             ({error, Why}) -> #{<<"ok">> => false, <<"error">> => Why}
          end,
  Report = #{<<"request">> => ReqId, <<"op">> => atom_to_binary(Op),
             <<"dir">> => case Dir of undefined -> null; _ -> Dir end,
             <<"results">> => maps:from_list([{atom_to_binary(W), Entry(R)} || {W, R} <- maps:to_list(Results)]),
             <<"missing">> => [atom_to_binary(W) || W <- Pending]},
  {RouterHost, RouterPort} = ets:lookup_element(get(main_server_ets), my_router, ?DATA_IDX),
  router_request(RouterHost, RouterPort, [?API_SERVER_ATOM], "modelsCheckpoint", jsx:encode(Report)).

%% a malformed message is logged and counted; the main server keeps running
bad_message(What, Detail) ->
  ?LOG_ERROR("Main server dropped a malformed ~p message: ~P", [What, Detail, 20]),
  catch stats:increment_bad_messages(get_entity_stats_ets(?MAIN_SERVER_ATOM)),
  ok.

%% decoded entity name of an ack body (term_to_binary(Name)) or undefined
decoded_name(Body) ->
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, Name} when is_atom(Name) -> Name;
    {ok, Name} when is_list(Name); is_binary(Name) -> known_atom(Name);
    _ -> undefined
  end.

%% one loss report of a worker (lossFunction body, also an element of lossFunctionBatch);
%% remote input: a report the key cannot be made of is dropped (it crashed the
%% main server inside a batch)
store_loss(MyName, {WorkerName , SourceName , nan , _TimeNIF , _WorkerToken, BatchID , _BatchTS}) ->
  % diverged batch (loss is nan / inf): counted by the worker statistics (nan_loss_count)
  ?LOG_WARNING("~p: nan loss of worker ~p (source ~p, batch ~p)", [MyName, WorkerName, SourceName, BatchID]);
store_loss(_MyName, {WorkerName , SourceName , {LossNerlTensor , LossNerlTensorType} , TimeNIF , WorkerToken, BatchID , BatchTS} = Report) ->
  % data is encoded in key with separators as follows:
  % WorkerName + SourceName + BatchID + BatchTS + TimeNIF + WorkerToken + LossNerlTensorType
  try nerlResultsCodec:result_key(WorkerName, SourceName, BatchID, BatchTS, TimeNIF, WorkerToken, LossNerlTensorType) of
    Key -> store_phase_result_data_to_send_ets(Key, LossNerlTensor)
  catch error:_ -> bad_message(loss_report, Report)
  end;
store_loss(MyName, Other) ->
  ?LOG_ERROR("~p Wrong loss function pattern received from client and its worker ~P", [MyName, Other, 20]),
  catch stats:increment_bad_messages(get_entity_stats_ets(?MAIN_SERVER_ATOM)),
  ok.

%% a record the results codec cannot encode (remote input: a tensor that is
%% not a binary, a key above ?NRES_MAX_KEY_BYTES) is dropped here; stored, it
%% would crash the linked notifier, and the main server with it, at the next
%% flush or at the end of the phase
store_phase_result_data_to_send_ets(KeyBin, NerlTensorBin)
    when not is_binary(KeyBin); not is_binary(NerlTensorBin);
         byte_size(KeyBin) > ?NRES_MAX_KEY_BYTES; byte_size(NerlTensorBin) > 16#FFFFFFFF ->
  bad_message(result_record, {KeyBin, NerlTensorBin});
store_phase_result_data_to_send_ets(KeyBin, NerlTensorBin) ->
  ets:insert(get(phase_res_data_ets), {KeyBin, NerlTensorBin}),
  case get(results_format) of
    nres1 ->
      PendingBytes = get(results_pending_bytes) + nerlResultsCodec:record_size(KeyBin, NerlTensorBin),
      put(results_pending_bytes, PendingBytes),
      case PendingBytes >= get(results_chunk_bytes) of
        true -> flush_results(false);
        false -> ensure_flush_timer()
      end;
    json -> ok
  end.

%% PhaseEnd = all clients are idle after casting: the results of the phase are complete
send_phase_results(PhaseEnd) ->
  case get(results_format) of
    nres1 when PhaseEnd -> flush_results(true); % LAST chunk (may hold no record)
    nres1 -> ok;
    json ->
      case ets:tab2list(get(phase_res_data_ets)) of
        [] -> ok;
        Records ->
          Action = case get(active_phase) of
                     prediction -> ?API_SERVER_ACTION_PRED_RES;
                     _Training -> ?API_SERVER_ACTION_TRAIN_RES
                   end,
          mainApiNotifier:legacy_results(get(api_notifier), Action, Records),
          clean_phase_result_data_to_send_ets() % getting ready for next phase after data was sent to APIServer
      end
  end.

flush_results(Last) ->
  cancel_flush_timer(),
  Records = ets:tab2list(get(phase_res_data_ets)),
  clean_phase_result_data_to_send_ets(),
  ChunkSeq = get(results_chunk_seq),
  Header = #{phase => get(active_phase), last => Last, phase_seq => get(results_phase_seq), chunk_seq => ChunkSeq,
             tag => get(results_tag)},
  mainApiNotifier:results_chunk(get(api_notifier), Header, Records),
  put(results_chunk_seq, ChunkSeq + 1),
  put(results_pending_bytes, 0).

ensure_flush_timer() ->
  case get(results_flush_timer) of
    undefined -> put(results_flush_timer, erlang:send_after(get(results_flush_interval_ms), self(), flush_results));
    _Running -> ok
  end.

cancel_flush_timer() ->
  case get(results_flush_timer) of
    undefined -> ok;
    TimerRef -> erlang:cancel_timer(TimerRef), put(results_flush_timer, undefined)
  end.

clean_phase_result_data_to_send_ets() ->
  ets:delete_all_objects(get(phase_res_data_ets)).

%%% ------------------------------------------------------------------
%%% Restart: every Nerlnet device goes back to waiting for its JSONs
%%% ------------------------------------------------------------------
%% The other devices are reset in parallel (POST :8484/reset), then
%% restart_done is acked and finally this device is reset (that stops this
%% server and its notifier, so it must come last). Runs in its own process.
restart_devices(NerlnetGraph, NotifierPid) ->
  {?MAIN_SERVER_ATOM, {MyIP, _MyPort, _MyDevice}} = digraph:vertex(NerlnetGraph, ?MAIN_SERVER_ATOM),
  DevicesIPs = lists:usort([IP || V <- digraph:vertices(NerlnetGraph) -- [?API_SERVER_ATOM],
                                  {_, {IP, _Port, _Device}} <- [digraph:vertex(NerlnetGraph, V)]]),
  OtherIPs = DevicesIPs -- [MyIP],
  spawn(fun() ->
      Self = self(),
      Pids = [spawn(fun() -> Self ! {reset_result, IP, reset_device(IP)} end) || IP <- OtherIPs],
      Results = [receive {reset_result, IP, Result} -> {IP, Result}
                 after ?DEVICE_RESET_TIMEOUT_MS + 1000 -> {IP, timeout} end || {IP, _Pid} <- lists:zip(OtherIPs, Pids)],
      case [R || R = {_IP, Res} <- Results, Res =/= ok] of
        [] -> ok;
        Failed -> ?LOG_ERROR("Restart: devices that were not reset: ~p", [Failed])
      end,
      mainApiNotifier:ack(NotifierPid, atom_to_list(restart_done)),
      catch mainApiNotifier:sync(NotifierPid),
      ?LOG_NOTICE("Restart: resetting this device (~s)", [MyIP]),
      case catch nerlnetInitiator:reset() of
        ok -> ok;
        Other -> ?LOG_ERROR("Restart: reset of this device failed: ~p", [Other])
      end
    end),
  ok.

reset_device(IP) ->
  URL = "http://" ++ IP ++ ":" ++ integer_to_list(?NERLNET_INIT_PORT) ++ ?DEVICE_RESET_PATH,
  case httpc:request(post, {URL, nerlAccess:token_headers(), ?HTTP_CONTENT_TYPE_FORM_URLENCODED, <<>>},
                     [{timeout, ?DEVICE_RESET_TIMEOUT_MS}, {connect_timeout, ?DEVICE_RESET_CONNECT_TIMEOUT_MS}],
                     [{body_format, binary}]) of
    {ok, {{_, Code, _}, _, _}} when Code >= 200, Code < 300 -> ok;
    Other -> Other
  end.
