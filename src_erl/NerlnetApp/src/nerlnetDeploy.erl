%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Deployment of the distributed configuration on this device.
%%%
%%% Called by nerlnetInitiator (inside its process, so nerlnet_data and the
%%% communication digraph are owned by the initiator) once the dc/conn JSONs
%%% were stored in the jsons dir of the runtime root (nerl_paths:json_dir/0):
%%%   1. parse the JSONs (jsonParser -> nerlnet_data ETS) and the settings
%%%   2. start every entity of this device under nerlnetEntitiesSup and its
%%%      cowboy listener (dispatchers end with the 404 catch-all route)
%%%   3. main server device: send the JSONs (+ Torch artifacts) to the other
%%%      devices in parallel, body built once as a binary (nerlMultipart)
%%%   4. notify the main server with /jsonReceived (retried)
%%% Steps 3-4 run in background processes; deploy/1 returns once the local
%%% entities are up. Listener names are the entity names; each one is recorded
%%% (persistent_term ?DEPLOYED_LISTENERS_KEY) before it is started, so a
%%% restarted initiator stops the listeners of a deployment that was killed
%%% half way (nerlnet_data dies with the initiator) - no port_in_use next time.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlnetDeploy).
-author("David Leon").

-include("nerlTransport.hrl").
-include("nerl_tools.hrl").
-include("nerlnetApp.hrl").
-include("nerlSettings.hrl").
-include("dc_definitions_ag.hrl").

-export([deploy/1, device_listeners/0, cleanup_data/0]).
-export([compile_dispatch/2, client_routes/1, source_routes/1, router_routes/1, main_server_routes/1]).
-export([start_listener/3]).
-export([local_json_files/0, torch_payloads/1]). % unit tests: test/nerlDeployPaths_tests.erl
-export([compute_routing/3]).
-export([watch_device/3, send_jsons_to_device/4, post_json_received/4]). % unit tests: test/nerlDeployWatch_tests.erl

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% @doc Deploys the JSONs found in nerl_paths:json_dir/0. Returns the cowboy listener
%% names started on this device.
-spec deploy(ThisDeviceIP :: string()) -> {ok, [atom()]} | {error, term()}.
deploy(ThisDeviceIP) ->
  try do_deploy(ThisDeviceIP)
  catch
    throw:{deploy_error, Reason} -> {error, Reason};
    Class:Reason:Stack -> {error, {Class, Reason, Stack}}
  end.

%% @doc Listener names of every entity of this device according to nerlnet_data
%% (used to clean a deployment that failed half way). [] when not parsed.
-spec device_listeners() -> [atom()].
device_listeners() ->
  case ets:whereis(?NERLNET_DATA_ETS) of
    undefined -> [];
    _ ->
      Clients = [Name || {Name, _} <- lookup(deviceClients, [])],
      Routers = maps:keys(lookup(routers, #{})),
      Sources = maps:keys(lookup(sources, #{})),
      MainServer = case ets:member(?NERLNET_DATA_ETS, ?MAIN_SERVER_ATOM) of
                     true -> [?MAIN_SERVER_ATOM];
                     false -> []
                   end,
      Clients ++ Routers ++ Sources ++ MainServer
  end.

%% @doc Deletes the communication digraph and nerlnet_data (owner process only).
-spec cleanup_data() -> ok.
cleanup_data() ->
  case ets:whereis(?NERLNET_DATA_ETS) of
    undefined -> ok;
    _ ->
      case catch ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX) of
        {'EXIT', _} -> ok;
        Graph -> catch digraph:delete(Graph)
      end,
      case catch ets:delete(?NERLNET_DATA_ETS) of
        true -> ok;
        {'EXIT', Reason} -> ?LOG_WARNING("Could not delete ~p: ~p", [?NERLNET_DATA_ETS, Reason])
      end,
      ok
  end.

%% @doc Compiles a dispatcher: Routes followed by the 404 catch-all of Entity.
-spec compile_dispatch(atom(), list()) -> cowboy_router:dispatch_rules().
compile_dispatch(Entity, Routes) ->
  cowboy_router:compile([{'_', Routes ++ [{"/[...]", noMatchingRouteHandler, [Entity]}]}]).

%%% ------------------------------------------------------------------
%%% Dispatch tables
%%% {HostMatch, list({PathMatch, Handler, InitialState})}: the last element
%%% becomes the State argument of the handler's init/2.
%%% ------------------------------------------------------------------
client_routes(ClientStatemPid) ->
  with_frame_route(
  [{"/statistics", clientStateHandler, [statistics, ClientStatemPid]},
   {"/clientTraining", clientStateHandler, [training, ClientStatemPid]},
   {"/clientIdle", clientStateHandler, [idle, ClientStatemPid]},
   {"/clientPredict", clientStateHandler, [predict, ClientStatemPid]},
   {"/batch", clientStateHandler, [batch, ClientStatemPid]},
   {"/batchMulti", clientStateHandler, [batchMulti, ClientStatemPid]}, % one batch for several workers
   {"/worker_to_worker_msg", clientStateHandler, [worker_to_worker_msg, ClientStatemPid]},
   {"/start_stream", clientStateHandler, [start_stream, ClientStatemPid]},
   {"/end_stream", clientStateHandler, [end_stream, ClientStatemPid]},
   {"/modelsCheckpoint", clientStateHandler, [modelsCheckpoint, ClientStatemPid]}]). % saveModels / loadModels of its workers

source_routes(SourceStatemPid) ->
  with_frame_route(
  [{"/updateCSV", castingHandler, [csv, SourceStatemPid]},
   {"/startCasting", castingHandler, [startCasting, SourceStatemPid]},
   {"/stopCasting", castingHandler, [stopCasting, SourceStatemPid]},
   {"/statistics", castingHandler, [statistics, SourceStatemPid]},
   {"/pushSamples", castingHandler, [pushSamples, SourceStatemPid]}, % NRLS frames from sensors (sensor sources)
   {"/credit", castingHandler, [credit, SourceStatemPid]}]). % flow control credits of the clients (K12)

%% The router name in the handler state lets routingHandler wait for room in
%% the next link (back-pressure) before acknowledging a message.
router_routes(RouterGenServerPid) ->
  Name = case erlang:process_info(RouterGenServerPid, registered_name) of
           {registered_name, RegName} -> RegName;
           _ -> undefined
         end,
  Routes = [{"/unicast", routingHandler, [unicast, RouterGenServerPid, Name]},
            {"/broadcast", routingHandler, [broadcast, RouterGenServerPid, Name]},
            {"/statistics", routingHandler, [statistics, RouterGenServerPid, Name]}],
  FrameOpts = case Name of undefined -> #{}; _ -> #{entity => Name} end,
  Routes ++ [nerlFrameHandler:route(Routes, FrameOpts)].

%% Routes plus the NerlFrame route (K9) dispatching frames to the same handlers
%% (the entity is the name of the cowboy listener)
with_frame_route(Routes) -> Routes ++ [nerlFrameHandler:route(Routes)].

main_server_routes(MainGenServerPid) ->
  Routes = main_server_action_routes(MainGenServerPid),
  %% main server handlers take the whole route state in dispatch/3
  Routes ++ [nerlFrameHandler:route(Routes, #{handler_state => full})].

main_server_action_routes(MainGenServerPid) ->
  [{"/jsonReceived", [], ackHandler, [jsonReceived, MainGenServerPid]},
   {"/updateCSV", [], initHandler, [MainGenServerPid]},
   {"/lossFunction", [], actionHandler, [lossFunction, MainGenServerPid]},
   {"/lossFunctionBatch", [], actionHandler, [lossFunctionBatch, MainGenServerPid]}, % loss reports batched by clients
   {"/predictRes", [], actionHandler, [predictRes, MainGenServerPid]},
   {"/dataReady", [], ackHandler, [dataReady, MainGenServerPid]},
   {"/sourceDone", [], ackHandler, [sourceDone, MainGenServerPid]},
   {"/clientReady", [], ackHandler, [clientAck, MainGenServerPid]}, % when client is ready for phase
   {"/clientsTraining", [], actionHandler, [clientsTraining, MainGenServerPid]},
   {"/statistics", [], actionHandler, [statistics, MainGenServerPid]},
   {"/clientsPredict", [], actionHandler, [clientsPredict, MainGenServerPid]},
   {"/startCasting", [], actionHandler, [startCasting, MainGenServerPid]},
   {"/stopCasting", [], actionHandler, [stopCasting, MainGenServerPid]},
   {"/clientsPhaseUpdate", [], actionHandler, [clientsPhaseUpdate, MainGenServerPid]},
   {"/restart", [], actionHandler, [restart, MainGenServerPid]}, % reset every device, then ack restart_done
   {"/saveModels", [], actionHandler, [saveModels, MainGenServerPid]},   % model checkpoints (nerlCheckpoint)
   {"/loadModels", [], actionHandler, [loadModels, MainGenServerPid]},
   {"/modelsCheckpointDone", [], actionHandler, [modelsCheckpointDone, MainGenServerPid]}, % result of one worker
   {"/apiserver_ack_validation", [], ackHandler, [apiserver_ack_validation, MainGenServerPid]}].

%%% ------------------------------------------------------------------
%%% Deployment steps
%%% ------------------------------------------------------------------
do_deploy(ThisDeviceIP) ->
  {ok, _} = application:ensure_all_started(inets), % httpc for the inter-device messages
  {DCFile, CommFile} = local_json_files(),
  ?LOG_INFO("DC file local path: ~p", [DCFile]),
  ?LOG_INFO("Communication map file local path: ~p", [CommFile]),
  DCJsonFileBytes = read_json_file(DCFile),
  CommunicationMapFileBytes = read_json_file(CommFile),
  DCMap = decode_json(dc, DCJsonFileBytes),
  CommunicationMap = decode_json(conn, CommunicationMapFileBytes),
  validate_jsons(DCMap, CommunicationMap, ThisDeviceIP), % before any atom is created from them

  jsonParser:parseJsons(DCMap, CommunicationMap, ThisDeviceIP), % nerlnet_data ETS from this point
  store_settings(DCMap),
  start_transport(DCMap, CommunicationMap), % before the entities: they register with the transport
  nerlnetApp_app:start_log(deploy_parsed, ok),

  Routers = ets:lookup_element(?NERLNET_DATA_ETS, routers, ?DATA_IDX), % RouterName => {Port, Policy}
  BatchSize = ets:lookup_element(?NERLNET_DATA_ETS, batchSize, ?DATA_IDX),
  ClientListeners = create_clients_and_workers(),
  RouterListeners = create_routers(Routers),
  SourceListeners = create_sources(BatchSize),

  HostOfMainServer = ets:member(?NERLNET_DATA_ETS, ?MAIN_SERVER_ATOM),
  ThisDeviceName = maps:get(ThisDeviceIP, ets:lookup_element(?NERLNET_DATA_ETS, ipv4_to_devices, ?DATA_IDX)),
  DevicesMap = ets:lookup_element(?NERLNET_DATA_ETS, devices_map, ?DATA_IDX), % DeviceName => {IPv4, Entities}
  OtherDevices = maps:to_list(maps:remove(ThisDeviceName, DevicesMap)), % [{DeviceNameAtom, {IPv4, Entities}}, ..]
  MainServerListeners = create_main_server(HostOfMainServer, BatchSize, ThisDeviceName),
  Listeners = ClientListeners ++ RouterListeners ++ SourceListeners ++ MainServerListeners,
  nerlTransport:bind_local_entities(), % local fast path for every entity of this device
  nerlnetApp_app:start_log(deploy_entities_ready, Listeners),

  case HostOfMainServer of
    true -> send_jsons_to_other_devices(DCJsonFileBytes, CommunicationMapFileBytes, OtherDevices);
    false -> ok % other devices only notify the main server that they are ready
  end,
  notify_json_received(ThisDeviceName, length(OtherDevices)),
  {ok, Listeners}.

%% @doc Local dc/conn JSONs stored by jsonHandler (runtime root jsons/).
-spec local_json_files() -> {DCFile :: string(), CommFile :: string()}.
local_json_files() ->
  JsonDir = nerl_paths:json_dir(),
  {filename:join(JsonDir, ?LOCAL_DC_FILE_NAME), filename:join(JsonDir, ?LOCAL_COMM_FILE_NAME)}.

read_json_file(Path) ->
  case file:read_file(Path) of
    {ok, Bytes} -> Bytes;
    {error, Reason} -> throw({deploy_error, {json_read_failed, Path, Reason}})
  end.

decode_json(Which, Bytes) ->
  try jsx:decode(Bytes, []) of
    Map when is_map(Map) -> Map;
    Other -> throw({deploy_error, {json_not_an_object, Which, Other}})
  catch error:Reason -> throw({deploy_error, {json_invalid, Which, Reason}})
  end.

%% nerlDcValidate: bounded atoms, configuration mistakes with their JSON path
validate_jsons(DCMap, CommunicationMap, ThisDeviceIP) ->
  case nerlDcValidate:validate(DCMap, CommunicationMap, ThisDeviceIP) of
    {ok, Warnings} ->
      [?LOG_WARNING("~ts", [W]) || W <- Warnings],
      Warnings =/= [] andalso nerlnetApp_app:start_log(deploy_warnings, Warnings),
      ok;
    {error, Errors} ->
      [?LOG_ERROR("~ts", [E]) || E <- Errors],
      throw({deploy_error, {invalid_dc, Errors}})
  end.

%% nerlnetSettings typed copy (K6); jsonParser may already have stored one
store_settings(DCMap) ->
  case ets:member(?NERLNET_DATA_ETS, ?NERL_SETTINGS_ETS_KEY) of
    true -> ok;
    false ->
      case nerlSettings:parse(maps:get(?DC_KEY_NERLNET_SETTINGS_STR_BIN, DCMap, #{})) of
        {ok, Settings} -> nerlSettings:store(Settings), ok;
        {error, Reason} -> throw({deploy_error, {invalid_nerlnet_settings, Reason}})
      end
  end.

%% Transport of this deployment (resets links of a former one): transport
%% settings (K6), linksProperties of the conn JSON (K10, applied by link
%% emulation; also disables the local fast path on emulated links) and the
%% routing tables (router policies, conn routing, nerlnetSettings.routing).
start_transport(DCMap, CommunicationMap) ->
  NerlnetGraph = ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX),
  LinksProperties = case nerlLinksProperties:parse(CommunicationMap, NerlnetGraph) of
                      {ok, Parsed} -> Parsed;
                      {error, Reason} -> throw({deploy_error, {invalid_links_properties, Reason}})
                    end,
  ets:insert(?NERLNET_DATA_ETS, {links_properties, LinksProperties}),
  Routing = case compute_routing(NerlnetGraph, DCMap, CommunicationMap) of
              {ok, Tables} -> Tables;
              {error, Errors} -> throw({deploy_error, {invalid_routing, Errors}})
            end,
  ok = nerlTransport:configure(#{graph => NerlnetGraph, links_properties => LinksProperties, routing => Routing}),
  nerlnetApp_app:start_log(deploy_transport, nerlSettings:get([transport, wire])).

%% @doc Routing tables of a deployment (nerlRouting:compute/1) from the
%% communication graph, the DC json (router policies and options,
%% nerlnetSettings.routing) and the conn json (routing section). Warnings and
%% infos are logged and written to the start log; errors are logged and
%% returned (the deployment fails with {invalid_routing, Errors}).
-spec compute_routing(digraph:graph(), map(), map()) -> {ok, nerlRouting:tables()} | {error, [binary()]}.
compute_routing(Graph, DCMap, CommunicationMap) ->
  case nerlRouting:compute(#{graph => nerlRouting:graph(Graph), dc => DCMap, conn => CommunicationMap}) of
    {ok, Tables, Warnings, Infos} ->
      [?LOG_WARNING("routing: ~ts", [W]) || W <- Warnings],
      [?LOG_INFO("routing: ~ts", [I]) || I <- Infos],
      nerlnetApp_app:start_log(deploy_routing, #{warnings => Warnings, infos => Infos,
                                                 longest_path => element(1, maps:get(longest_path, Tables))}),
      ?LOG_INFO("~ts", [nerlRouting:describe(Tables)]),
      {ok, Tables};
    {error, Errors} ->
      [?LOG_ERROR("routing: ~ts", [E]) || E <- Errors],
      nerlnetApp_app:start_log(deploy_routing_failed, Errors),
      {error, Errors}
  end.

create_clients_and_workers() ->
  ClientsAndWorkers = ets:lookup_element(?NERLNET_DATA_ETS, deviceClients, ?DATA_IDX), % [{Name, {Port, ClientWorkers, WorkerShaMap, WorkerToClientMap}}]
  NerlnetGraph = ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX),
  ShaToModelArgsMap = ets:lookup_element(?NERLNET_DATA_ETS, sha_to_models_map, ?DATA_IDX),
  Func = fun({Client, {Port, ClientWorkers, WorkerShaMap, WorkerToClientMap}}) ->
      port_validator(Port, Client),
      ClientStatemArgs = {Client, NerlnetGraph, ClientWorkers, WorkerShaMap, WorkerToClientMap, ShaToModelArgsMap},
      ClientStatemPid = start_entity(Client, clientStatem, ClientStatemArgs),
      start_listener(Client, Port, compile_dispatch(Client, client_routes(ClientStatemPid)))
    end,
  lists:map(Func, ClientsAndWorkers).

create_sources(BatchSize) ->
  NerlnetGraph = ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX),
  WorkersMap = ets:lookup_element(?NERLNET_DATA_ETS, workers, ?DATA_IDX),
  SourcesMap = ets:lookup_element(?NERLNET_DATA_ETS, sources, ?DATA_IDX),
  Func = fun(SourceName, {SourcePort, SourcePolicy, SourceFrequency, SourceEpochs, SourceType, SourceArgs}, Acc) ->
      port_validator(SourcePort, SourceName),
      SourceStatemArgs = {SourceName, WorkersMap, NerlnetGraph, SourcePolicy, BatchSize, SourceFrequency, SourceEpochs, SourceType, SourceArgs},
      %% gen_statem keeps the source database; cowboy handlers update it
      SourceStatemPid = start_entity(SourceName, sourceStatem, SourceStatemArgs),
      [start_listener(SourceName, SourcePort, compile_dispatch(SourceName, source_routes(SourceStatemPid))) | Acc]
    end,
  lists:reverse(maps:fold(Func, [], SourcesMap)).

create_routers(MapOfRouters) ->
  NerlnetGraph = ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX),
  Func = fun(RouterName, {Port, Policy}, Acc) ->
      port_validator(Port, RouterName),
      RouterGenServerArgs = {RouterName, Policy, NerlnetGraph},
      RouterGenServerPid = start_entity(RouterName, routerGenserver, RouterGenServerArgs),
      [start_listener(RouterName, Port, compile_dispatch(RouterName, router_routes(RouterGenServerPid))) | Acc]
    end,
  lists:reverse(maps:fold(Func, [], MapOfRouters)).

create_main_server(false, _BatchSize, _DeviceName) -> [];
create_main_server(true, BatchSize, DeviceName) ->
  Name = ?MAIN_SERVER_ATOM,
  {Port, _Args} = ets:lookup_element(?NERLNET_DATA_ETS, ?MAIN_SERVER_ATOM, ?DATA_IDX),
  port_validator(Port, Name),
  Clients = ets:lookup_element(?NERLNET_DATA_ETS, clients, ?DATA_IDX), % ClientName => {Workers, Port}
  ClientsNames = maps:keys(Clients),
  WorkersMap = ets:lookup_element(?NERLNET_DATA_ETS, workers, ?DATA_IDX),
  NerlnetGraph = ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX),
  MainGenServerArgs = {Name, ClientsNames, BatchSize, WorkersMap, NerlnetGraph, DeviceName},
  MainGenServerPid = start_entity(Name, mainGenserver, MainGenServerArgs),
  [start_listener(Name, Port, compile_dispatch(Name, main_server_routes(MainGenServerPid)))].

start_entity(Name, Module, Args) ->
  case nerlnetEntitiesSup:start_entity(Name, Module, Args) of
    {ok, Pid} ->
      nerlnetApp_app:start_log({entity_started, Name}, Module),
      Pid;
    {error, Reason} ->
      nerlnetApp_app:start_log({entity_failed, Name}, Reason),
      throw({deploy_error, {entity_start_failed, Name, Reason}})
  end.

%% cowboy:start_clear(Name, TransOpts, ProtoOpts) - an http listener named after the entity,
%% recorded first (see the module doc)
start_listener(Name, Port, Dispatch) ->
  Recorded = persistent_term:get(?DEPLOYED_LISTENERS_KEY, []),
  lists:member(Name, Recorded) orelse persistent_term:put(?DEPLOYED_LISTENERS_KEY, [Name | Recorded]),
  %% keep idle keep-alive connections open longer than link senders do (cowboy
  %% closes an idle connection after request_timeout, 5 s by default)
  ProtoOpts = #{env => #{dispatch => Dispatch}, idle_timeout => ?LISTENER_IDLE_TIMEOUT_MS,
                request_timeout => ?LISTENER_IDLE_TIMEOUT_MS},
  case cowboy:start_clear(Name, [{port, Port}], ProtoOpts) of
    {ok, _ListenerPid} ->
      nerlnetApp_app:start_log({listener_ready, Name}, Port),
      Name;
    {error, Reason} ->
      nerlnetApp_app:start_log({listener_failed, Name}, {Port, Reason}),
      ?LOG_ERROR("Listener ~p failed to bind port ~p: ~p", [Name, Port, Reason]),
      throw({deploy_error, {listener_failed, Name, Port, Reason}})
  end.

%% Probe with reuseaddr like ranch does, so a port released by /reset (with
%% connections in TIME_WAIT) is not reported as busy.
port_validator(Port, EntityName) ->
  case gen_tcp:listen(Port, [{reuseaddr, true}]) of
    {ok, Socket} ->
      ok = gen_tcp:close(Socket);
    {error, Reason} ->
      ?LOG_ERROR("Nerlnet entity: ~p uses port ~p and it must be free (~p)", [EntityName, Port, Reason]),
      ?LOG_ERROR("You can take the following steps:", []),
      ?LOG_ERROR("1. Change port in DC file to free port", []),
      ?LOG_ERROR("2. Find the process that uses port ~p using the command: sudo fuser -k ~p/tcp and terminate it (Risky approach)", [Port, Port]),
      ?LOG_ERROR("3. Kill Erlang beam instances on this machine: sudo pkill beam", []),
      throw({deploy_error, {port_in_use, EntityName, Port}})
  end.

%%% ------------------------------------------------------------------
%%% Inter-device messages
%%% ------------------------------------------------------------------
send_jsons_to_other_devices(_DCJsonFileBytes, _CommunicationMapFileBytes, []) ->
  ?LOG_INFO("This experiment is running on a single device!", []);
send_jsons_to_other_devices(DCJsonFileBytes, CommunicationMapFileBytes, Devices) ->
  Boundary = nerlMultipart:new_boundary(?DEPLOY_MULTIPART_BOUNDARY_PREFIX),
  %% Field name = logical destination path (relative to the runtime root of the
  %% receiver), file name = basename (receiver contract of jsonHandler)
  BaseFiles = [{?LOGICAL_DC_FILE, ?LOCAL_DC_FILE_NAME, DCJsonFileBytes},
               {?LOGICAL_COMM_FILE, ?LOCAL_COMM_FILE_NAME, CommunicationMapFileBytes}],
  Body = nerlMultipart:build(Boundary, [], BaseFiles ++ gather_torch_payloads()), % built once, shared
  ContentType = nerlMultipart:content_type(Boundary),
  nerlnetApp_app:start_log(deploy_send_jsons, {length(Devices), byte_size(Body)}),
  %% the session id every device takes from the DC file ("nerlnetSession", set by the apiServer)
  SessionId = maps:get(id, nerlnetInitiator:dc_session_meta(element(1, local_json_files())), undefined),
  %% One process per device: a slow or dead device does not delay the others
  lists:foreach(fun(Device) -> spawn(fun() -> send_jsons_to_device(Device, ContentType, Body, SessionId) end) end, Devices).

%% @doc POST /sendJsons to one device, then watch its deployment. A failure
%% is reported only while this device still runs the session SessionId: the
%% request may take up to ?DEPLOY_SEND_JSONS_TIMEOUT_MS, and a session that
%% ended meanwhile must not fail the apiServer wait of the next one.
-spec send_jsons_to_device({atom(), {string(), term()}}, string(), binary(), binary() | undefined) -> ok.
send_jsons_to_device({DeviceNameAtom, {IPv4, _Entities}}, ContentType, Body, SessionId) ->
  URL = "http://" ++ IPv4 ++ ":" ++ integer_to_list(remote_init_port()) ++ "/sendJsons",
  ?LOG_INFO("Sending jsons to ~p (~s)", [DeviceNameAtom, URL]),
  Result = httpc:request(post, {URL, nerlAccess:token_headers(), ContentType, Body},
                         [{timeout, ?DEPLOY_SEND_JSONS_TIMEOUT_MS}, {connect_timeout, ?DEPLOY_CONNECT_TIMEOUT_MS}],
                         [{body_format, binary}]),
  case Result of
    {ok, {{_, Code, _}, _, _}} when Code >= 200, Code < 300 ->
      nerlnetApp_app:start_log({deploy_send_jsons_done, DeviceNameAtom}, Code),
      %% the multipart body (DC, connection map, every torch model) is dead here but survived the
      %% request on the old heap: a full sweep frees it before this process idles in watch_device
      erlang:garbage_collect(),
      watch_device(DeviceNameAtom, IPv4, SessionId);
    Other ->
      nerlnetApp_app:start_log({deploy_send_jsons_failed, DeviceNameAtom}, Other),
      ?LOG_ERROR("Sending jsons to ~p (~s) failed: ~P", [DeviceNameAtom, URL, Other, 12]),
      case same_session(SessionId) of
        true -> report_device_failure(DeviceNameAtom, IPv4, ["the configuration could not be sent: ", send_failure(Other)]);
        false -> ?LOG_NOTICE("Session ~s ended: the failure of ~p is not reported", [SessionId, DeviceNameAtom])
      end
  end,
  ok.

%% the session of this device is still SessionId (undefined: an older apiServer, cannot tell)
same_session(undefined) -> true;
same_session(SessionId) -> maps:get(id, nerlnetInitiator:session_info(), undefined) =:= SessionId.

%% A device that got the JSONs deploys on its own: its failure (port in use,
%% a configuration error, a missing backend) is visible only in its GET
%% /status. Polled until the device runs the session, its deployment of the
%% session failed (reported to the apiServer at once instead of a timeout of
%% the apiServer), this device moved to another session, or
%% ?DEPLOY_WATCH_MAX_MS passed. Without a session id in the DC file (older
%% apiServer) a session cannot be told apart: not watched.
watch_device(_Device, _IPv4, undefined) -> ok;
watch_device(Device, IPv4, SessionId) ->
  watch_device(Device, IPv4, SessionId, erlang:monotonic_time(millisecond) + ?DEPLOY_WATCH_MAX_MS).

watch_device(Device, IPv4, SessionId, Deadline) ->
  timer:sleep(?DEPLOY_WATCH_INTERVAL_MS),
  Local = maps:get(id, nerlnetInitiator:session_info(), undefined),
  case Local =:= SessionId andalso erlang:monotonic_time(millisecond) < Deadline of
    false -> ok; % redeployed, ended, or watched long enough
    true ->
      case device_session(IPv4) of
        {deployed, SessionId} -> nerlnetApp_app:start_log({deploy_device_ready, Device}, SessionId);
        {failed, SessionId, LastError} ->
          nerlnetApp_app:start_log({deploy_device_failed, Device}, LastError),
          report_device_failure(Device, IPv4, ["deployment failed: ", LastError]);
        _ -> watch_device(Device, IPv4, SessionId, Deadline)
      end
  end.

%% {deployed, Id} | {failed, Id, LastError} | other (still deploying, unreachable, an older session)
device_session(IPv4) ->
  URL = "http://" ++ IPv4 ++ ":" ++ integer_to_list(remote_init_port()) ++ "/status",
  case httpc:request(get, {URL, []}, [{timeout, ?DEPLOY_WATCH_REQUEST_MS}, {connect_timeout, ?DEPLOY_WATCH_REQUEST_MS}],
                     [{body_format, binary}]) of
    {ok, {{_, 200, _}, _, Body}} ->
      try jsx:decode(Body, [return_maps]) of
        #{<<"session">> := #{<<"state">> := <<"deployed">>, <<"id">> := Id}} -> {deployed, Id};
        #{<<"session">> := #{<<"state">> := <<"no_session">>,
                             <<"last">> := #{<<"id">> := Id, <<"end_reason">> := <<"deploy_failed">>}}} = Status ->
          {failed, Id, maps:get(<<"lastError">>, Status, <<"no reason reported">>)};
        _ -> pending
      catch _:_ -> pending
      end;
    _ -> pending
  end.

%% main_server_error|<reason> to the apiServer (through the main server of this device)
report_device_failure(Device, IPv4, Why) ->
  Msg = unicode:characters_to_binary(io_lib:format("device ~s (~s): ~ts", [Device, IPv4, Why])),
  Short = case byte_size(Msg) > ?DEPLOY_FAILURE_MAX_BYTES of
            true -> <<(binary:part(Msg, 0, ?DEPLOY_FAILURE_MAX_BYTES))/binary, "...">>;
            false -> Msg
          end,
  ?LOG_ERROR("~ts", [Short]),
  gen_server:cast(?MAIN_SERVER_ATOM_GENSERVER, {device_deploy_failed, Short}).

%% the initiator port of the other devices (app env remote_init_port: tests)
remote_init_port() -> application:get_env(?NERLNET_APP_NAME, remote_init_port, ?NERLNET_INIT_PORT).

send_failure({ok, {{_, Code, _}, _, Body}}) ->
  io_lib:format("HTTP ~b ~ts", [Code, binary:part(Body, 0, min(byte_size(Body), 200))]);
send_failure({error, {failed_connect, _}}) -> "Nerlnet is not running there (connection refused or no route)";
send_failure({error, timeout}) -> "no answer (timeout)";
send_failure(Other) -> io_lib:format("~0P", [Other, 8]).

gather_torch_payloads() ->
  case catch ets:lookup_element(?NERLNET_DATA_ETS, torch_models_map, ?DATA_IDX) of
    {'EXIT', _} -> [];
    TorchMap ->
      Payloads = torch_payloads(TorchMap),
      case Payloads of
        [] -> [];
        _ ->
          ?LOG_INFO("Replicating ~p Torch artifact(s) with distributed config", [length(Payloads)]),
          Payloads
      end
  end.

%% @doc Multipart files replicating the staged Torch models of TorchMap
%% (jsonParser torch_models_map): {LogicalFieldName, FileName, Bytes}.
-spec torch_payloads(map()) -> [{string(), string(), binary()}].
torch_payloads(TorchMap) ->
  lists:flatmap(fun build_torch_payload/1, maps:to_list(TorchMap)).

build_torch_payload({_Sha, TorchMeta}) ->
  case string:trim(maps:get(path, TorchMeta, "")) of
    "" -> [];
    <<>> -> [];
    Path ->
      %% the field name is the destination on the devices: only staged paths
      %% (<staging dir>/<sha>/<file>, set by the apiServer) are accepted there;
      %% it is sent logical (relative to the runtime root), read from ours
      case nerl_tools:upload_destination(Path) of
        ok ->
          {ok, Logical} = nerl_paths:logical_name(Path),
          {ok, AbsPath} = nerl_paths:logical_to_path(Logical),
          case file:read_file(AbsPath) of
            {ok, Bin} -> [{Logical, filename:basename(Logical), Bin}]; % binary content (no list expansion)
            {error, Reason} ->
              ?LOG_ERROR("Failed to read Torch model at ~p: ~p", [AbsPath, Reason]),
              []
          end;
        {error, Why} ->
          ?LOG_WARNING("Torch model ~p is not replicated: not a staged upload path (~p)", [Path, Why]),
          []
      end
  end.

%% Tells the main server this device is deployed: {DeviceName, NumberOfOtherDevices}
notify_json_received(ThisDeviceName, NumOfOtherDevices) ->
  NerlnetGraph = ets:lookup_element(?NERLNET_DATA_ETS, communicationGraph, ?DATA_IDX),
  {?MAIN_SERVER_ATOM, {MainServerIP, MainServerPort, _MainServerDeviceName}} = digraph:vertex(NerlnetGraph, ?MAIN_SERVER_ATOM),
  URL = "http://" ++ MainServerIP ++ ":" ++ integer_to_list(MainServerPort) ++ "/jsonReceived",
  Body = term_to_binary({ThisDeviceName, NumOfOtherDevices}),
  SessionId = maps:get(id, nerlnetInitiator:session_info(), undefined),
  spawn(fun() -> post_json_received(URL, Body, 1, SessionId) end),
  ok.

%% @doc /jsonReceived to the main server, retried while this device runs the
%% session SessionId: the body names no session, so a retry of an ended one
%% would count this device as deployed in the next session of the main server.
-spec post_json_received(string(), binary(), pos_integer(), binary() | undefined) -> ok.
post_json_received(URL, Body, Attempt, SessionId) ->
  Result = httpc:request(post, {URL, [], ?HTTP_CONTENT_TYPE_FORM_URLENCODED, Body},
                         [{timeout, ?DEPLOY_JSON_RECEIVED_TIMEOUT_MS}, {connect_timeout, ?DEPLOY_CONNECT_TIMEOUT_MS}],
                         [{body_format, binary}]),
  case Result of
    {ok, {{_, Code, _}, _, _}} when Code >= 200, Code < 300 ->
      nerlnetApp_app:start_log(deploy_json_received, {Attempt, Code});
    Other when Attempt < ?DEPLOY_JSON_RECEIVED_ATTEMPTS ->
      ?LOG_WARNING("jsonReceived to ~s failed (attempt ~p): ~P - retrying", [URL, Attempt, Other, 12]),
      timer:sleep(?DEPLOY_JSON_RECEIVED_BACKOFF_MS * Attempt),
      case same_session(SessionId) of
        true -> post_json_received(URL, Body, Attempt + 1, SessionId);
        false -> ?LOG_NOTICE("Session ~s ended: jsonReceived is not sent again", [SessionId])
      end;
    Other ->
      nerlnetApp_app:start_log(deploy_json_received_failed, Other),
      ?LOG_ERROR("jsonReceived to ~s failed after ~p attempts: ~P", [URL, Attempt, Other, 12])
  end,
  ok.

lookup(Key, Default) ->
  case ets:lookup(?NERLNET_DATA_ETS, Key) of
    [{Key, Value}] -> Value;
    [] -> Default
  end.
