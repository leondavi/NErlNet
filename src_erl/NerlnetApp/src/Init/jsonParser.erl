%%%-------------------------------------------------------------------
%%% @authors Haran Cohen, David Leon, Tal Kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 14. May 2021 4:48 AM
%%%-------------------------------------------------------------------
-module(jsonParser).
-include("../nerl_tools.hrl").
-include("../dc_definitions_ag.hrl").
-include("../worker_definitions_ag.hrl").
-include("../Bridge/torchWorkers/torchDefs.hrl").
-ifdef(TEST).
-export([onnx_training_artifacts/1, get_onnx_models/1]). %% unit tests: test/onnxIntegration_tests.erl
-export([get_models/1]). %% unit tests: test/nerlDeployPaths_tests.erl
-endif.
-export([parseJsons/3, json_to_ets/2]).
%% numeric DC fields (JSON numbers or numeric strings), exported for the unit tests
-export([json_int/2, json_int_field/2, parse_settings/1]).
-export([normalize_param_value/1]). %% unit tests: test/jsonParserParams_tests.erl

-if(?DC_DISTRIBUTED_SYSTEM_TYPE_NONE_IDX_STR =/= "0").
-error("Auto generated definitions are not valid, none-distributed system type should be 0").
-endif.

%% ONNX Runtime model fields of a model_sha entry
-define(ONNX_PATH_FIELD_BIN, <<"onnx_path">>).
-define(ONNX_CHECKSUM_FIELD_BIN, <<"onnx_checksum">>).
-define(ONNX_FP16_PATH_FIELD_BIN, <<"onnx_fp16_path">>).
-define(ONNX_TRAINING_ARTIFACT_KEYS, [<<"training_model">>, <<"eval_model">>, <<"optimizer_model">>, <<"checkpoint">>]).
-define(ONNX_TRAINING_ARTIFACTS_FIELD_BIN, <<"onnx_training_artifacts">>). %% apiServer alone + all network 
-define(ETS_DATA_IDX, 2).
-define(PORT_IDX, 1). % port is always at the first index of any entity that has a port!
-define(NERLNET_DATA_ETS_LOG_NAME, "nerlnet_data_ets.log"). % in nerl_paths:logs_dir/0

is_special_entity(EntityName) ->  lists:member(EntityName, ?LIST_OF_SPECIAL_SERVERS).

get_special_entities(DCMap, DeviceEntities)->
  SpecialEntities = [ Entity || Entity <- DeviceEntities, is_special_entity(Entity)],
  Func = fun(SpecialEntityName) ->
    EntityMap = maps:get(atom_to_binary(SpecialEntityName), DCMap),
    Port = json_int_field(EntityMap, ?DC_PORT_FIELD_STR_BIN),
    Args = binary_to_list(maps:get(?DC_ARGS_FIELD_STR_BIN, EntityMap)),
    {SpecialEntityName, {Port, Args}}
  end,
  [Func(E) || E <- SpecialEntities].

get_clients_map([],ClientsMap) -> ClientsMap;
get_clients_map([Client|Clients],ClientsMap)->
  ClientName = binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN,Client)),
  Workers = [ list_to_atom(WorkerStr) || WorkerStr <- re:split(binary_to_list(maps:get(?DC_WORKERS_FIELD_STR_BIN,Client)),",",[{return,list}])],    %% TODO: implement as function
  Port =  json_int_field(Client, ?DC_PORT_FIELD_STR_BIN),
  NewMap = maps:put(ClientName, {Workers, Port}, ClientsMap),
  get_clients_map(Clients,NewMap).

get_devices(DCMap) -> 
  Devices = maps:get(?DC_KEY_DEVICES_STR_BIN,DCMap),
  DeviceNameToIPv4EntitiesFunc = fun(DeviceMap) ->
    IPv4 = binary_to_list(maps:get(?DC_IPV4_FIELD_STR_BIN,DeviceMap)),
    DeviceName = binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN,DeviceMap)), 
    Entities = [ list_to_atom(EntityStr) || EntityStr <- re:split(binary_to_list(maps:get(?DC_ENTITIES_FIELD_STR_BIN,DeviceMap)),",",[{return,list}])],
    {DeviceName , {IPv4, Entities}}
  end,
  DeviceNameToIPv4EntitiesList = [DeviceNameToIPv4EntitiesFunc(D) || D <- Devices],
  IPv4ToDeviceNameMap = maps:from_list(lists:map(fun({DeviceName, {IPv4, _Entities}}) -> {IPv4, DeviceName} end, DeviceNameToIPv4EntitiesList)),
  DeviceNameToIPv4EntitiesMap = maps:from_list(DeviceNameToIPv4EntitiesList),
  {IPv4ToDeviceNameMap, DeviceNameToIPv4EntitiesMap}.
  



get_device_clients(DCMap, DeviceEntities) -> get_device_clients(DCMap, DeviceEntities, false).
get_device_clients(DCMap, DeviceEntities, PrintLog) ->
  AllClients = [ ClientMap || ClientMap <- maps:get(?DC_KEY_CLIENTS_STR_BIN,DCMap) ],
  DeviceClients = [ ClientMap || ClientMap <- AllClients, lists:member(binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN, ClientMap)), DeviceEntities) ],
  Func = fun(ClientMap) -> 
    Name = binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN,ClientMap)),
    Port = json_int_field(ClientMap, ?DC_PORT_FIELD_STR_BIN),
    ClientWorkers = [ list_to_atom(WorkerStr) || WorkerStr <- re:split(binary_to_list(maps:get(?DC_WORKERS_FIELD_STR_BIN,ClientMap)),",",[{return,list}])],
    WorkersMaps = maps:get(?DC_WORKERS_FIELD_STR_BIN, DCMap), 
    WorkerShaList = lists:map(fun(WorkerMap) -> % Returns a list of tuples [{WorkerName, SHA},...]
                              { maps:get(?DC_NAME_FIELD_STR_BIN, WorkerMap) , 
                                maps:get(?DC_WORKER_MODEL_SHA_FIELD_STR_BIN , WorkerMap)} 
                                end, 
                              WorkersMaps),
    WorkerShaMap = maps:from_list(lists:map(fun({WorkerName, SHA}) -> {binary_to_atom(WorkerName), binary_to_list(SHA)} end, WorkerShaList)),
    if PrintLog ->
      ?LOG_NOTICE("Client Name: ~p Port: ~p Client Workers ~p",[Name,Port,ClientWorkers]);
      true -> skip
    end,
    {Name,{Port,ClientWorkers,WorkerShaMap,get_workers_map(AllClients, #{})}}
  end,
  [Func(S) || S <- DeviceClients]. % list of tuples: [Name,{Port,WorkersMap}]

get_models(ShaToModelMaps) ->
  maps:fold(fun(ShaBin, ModelParams, {ModelsAcc, TorchAcc}) ->
    ModelType = get_string_field(ModelParams, ?WORKER_FIELD_KEY_MODEL_TYPE_BIN),
    ModelArgs = get_string_field(ModelParams, ?WORKER_FIELD_KEY_MODEL_ARGS_BIN),
    LayersSizes = get_string_field(ModelParams, ?WORKER_FIELD_KEY_LAYER_SIZES_LIST_BIN),
    LayersTypes = get_string_field(ModelParams, ?WORKER_FIELD_KEY_LAYER_TYPES_LIST_BIN),
    LayersFunctions = get_string_field(ModelParams, ?WORKER_FIELD_KEY_LAYERS_FUNCTIONS_BIN),
    LossMethod = get_string_field(ModelParams, ?WORKER_FIELD_KEY_LOSS_METHOD_BIN),
    LossArgs = get_string_field(ModelParams, ?WORKER_FIELD_KEY_LOSS_ARGS_BIN),
    LearningRate = get_string_field(ModelParams, ?WORKER_FIELD_KEY_LEARNING_RATE_BIN),
    Epochs = get_string_field(ModelParams, ?WORKER_FIELD_KEY_EPOCHS_BIN),
    Optimizer = get_string_field(ModelParams, ?WORKER_FIELD_KEY_OPTIMIZER_TYPE_BIN),
    OptimizerArgs = get_string_field(ModelParams, ?WORKER_FIELD_KEY_OPTIMIZER_ARGS_BIN),
    InfraType = get_string_field(ModelParams, ?WORKER_FIELD_KEY_INFRA_TYPE_BIN),
    DistributedSystemType = get_string_field(ModelParams, ?WORKER_FIELD_KEY_DISTRIBUTED_SYSTEM_TYPE_BIN),
    DistributedSystemArgs = get_string_field(ModelParams, ?WORKER_FIELD_KEY_DISTRIBUTED_SYSTEM_ARGS_BIN),
    DistributedSystemToken = get_string_field(ModelParams, ?WORKER_FIELD_KEY_DISTRIBUTED_SYSTEM_TOKEN_BIN),
    TrainParams = extract_train_params(ModelParams),
    ModelTuple = {ModelType, ModelArgs , LayersSizes, LayersTypes, LayersFunctions, LossMethod, LossArgs, LearningRate, Epochs, Optimizer, OptimizerArgs, InfraType, DistributedSystemType, DistributedSystemArgs, DistributedSystemToken, TrainParams},
    Sha = binary_to_list(ShaBin),
    ModelsAcc2 = maps:put(Sha, ModelTuple, ModelsAcc),
    TorchAcc2 = maybe_add_torch_metadata(Sha, InfraType, ModelParams, TorchAcc),
    {ModelsAcc2, TorchAcc2}
  end, {#{}, #{}}, ShaToModelMaps).

get_string_field(Map, Key) ->
  get_string_field(Map, Key, "").

get_string_field(Map, Key, Default) ->
  case maps:get(Key, Map, undefined) of
    undefined -> Default;
    Value -> normalize_param_value(Value)
  end.

extract_train_params(ModelParams) ->
  TrainParams = case maps:get(<<"train_params">>, ModelParams, undefined) of
    undefined -> #{};
    ParamsMap when is_map(ParamsMap) ->
      maps:from_list([
        {normalize_param_key(Key), normalize_param_value(Value)}
        || {Key, Value} <- maps:to_list(ParamsMap)
      ]);
    _Other -> #{}
  end,
  %% torch workers: a layer-spec model ("torch_model_spec") replaces a TorchScript file
  case maps:get(?TORCH_MODEL_SPEC_FIELD_STR_BIN, ModelParams, undefined) of
    undefined -> TrainParams;
    Spec -> TrainParams#{?TORCH_MODEL_SPEC_TRAIN_PARAM => normalize_param_value(Spec)}
  end.

normalize_param_key(Key) -> normalize_param_text(Key).

%% JSON values of the DC file (jsx: strings are binaries, arrays are lists).
%% An array keeps its JSON text ([100,10] -> "[100,10]", the shape format the
%% bridges accept) instead of becoming a charlist ("d\n").
normalize_param_value(Value) when is_list(Value) -> json_array_text(Value);
normalize_param_value(Value) -> normalize_param_text(Value).

json_array_text(List) ->
  try binary_to_list(iolist_to_binary(jsx:encode(List)))
  catch error:_ -> lists:flatten(io_lib:format("~p", [List]))
  end.

normalize_param_text(Text) when is_binary(Text) -> binary_to_list(Text);
normalize_param_text(Text) when is_list(Text) -> Text;
normalize_param_text(Text) when is_atom(Text) -> atom_to_list(Text);
normalize_param_text(Text) when is_integer(Text) -> integer_to_list(Text);
normalize_param_text(Text) when is_float(Text) ->
  lists:flatten(io_lib:format("~p", [Text]));
normalize_param_text(Text) ->
  lists:flatten(io_lib:format("~p", [Text])).

maybe_add_torch_metadata(Sha, InfraType, ModelParams, TorchAcc) ->
  case string:lowercase(InfraType) of
    "torch" ->
      case maps:get(<<"pt_path">>, ModelParams, undefined) of
        undefined -> TorchAcc;
        PtPathBin ->
          Path = binary_to_list(PtPathBin),
          ArtifactName = case string:trim(Path) of
                            "" -> "";
                            Trimmed -> filename:basename(Trimmed)
                          end,
          FormatBin = maps:get(<<"pt_format">>, ModelParams, <<"torchscript">>),
          ChecksumBin = maps:get(<<"pt_checksum">>, ModelParams, <<>>),
          DescriptionBin = maps:get(<<"pt_description">>, ModelParams, <<>>),
          TorchMeta = #{path => Path,
                        artifact_name => ArtifactName,
                        format => binary_to_list(FormatBin),
                        checksum => binary_to_list(ChecksumBin),
                        description => binary_to_list(DescriptionBin)},
          maps:put(Sha, TorchMeta, TorchAcc)
      end;
    _ -> TorchAcc
  end.

%% ONNX Runtime models: "onnx_path" (model file), "onnx_checksum" and the optional
%% "onnx_training_artifacts" (ORT training artifacts) of models with infraType onnx / 3
get_onnx_models(ShaToModelMaps) ->
  maps:fold(fun(ShaBin, ModelParams, Acc) ->
    InfraType = string:lowercase(get_string_field(ModelParams, ?WORKER_FIELD_KEY_INFRA_TYPE_BIN)),
    case lists:member(InfraType, ["onnx", "3"]) of
      false -> Acc;
      true ->
        Path = string:trim(get_string_field(ModelParams, ?ONNX_PATH_FIELD_BIN)),
        Meta = #{path => Path,
                 artifact_name => case Path of "" -> ""; _ -> filename:basename(Path) end,
                 checksum => get_string_field(ModelParams, ?ONNX_CHECKSUM_FIELD_BIN),
                 fp16_path => string:trim(get_string_field(ModelParams, ?ONNX_FP16_PATH_FIELD_BIN)),
                 training_artifacts => onnx_training_artifacts(maps:get(?ONNX_TRAINING_ARTIFACTS_FIELD_BIN, ModelParams, undefined))},
        maps:put(binary_to_list(ShaBin), Meta, Acc)
    end
  end, #{}, ShaToModelMaps).

%% normalized collaborations (nerlFedConfig); configuration errors stop the device with a clear message
parse_collaborations(JsonDCMap) ->
  try nerlFedConfig:from_dc(JsonDCMap) of
    Collaborations ->
      [?LOG_NOTICE("Collaboration ~s (~p, token ~p): ~p", [maps:get(name, C), maps:get(paradigm, C), maps:get(token, C), maps:get(roles, C)])
       || C <- Collaborations],
      Collaborations
  catch throw:{nerlfed_config_error, Msg} ->
    ?LOG_ERROR("Invalid collaboration configuration: ~s", [Msg]),
    throw({invalid_collaborations, Msg})
  end.

generate_workers_map([],WorkersMap,_ClientName)->WorkersMap;
generate_workers_map([Worker|Workers],WorkersMap,ClientName)->
  generate_workers_map(Workers,maps:put(Worker, ClientName,WorkersMap),ClientName). 

%%returns a map for all workers  - key workerName, Value ClientName
get_workers_map([],WorkersMap)->WorkersMap;
get_workers_map([ClientMap|Clients],WorkersMap)->
  ClientName = list_to_atom(binary_to_list(maps:get(?DC_NAME_FIELD_STR_BIN,ClientMap))),
  Workers = [ list_to_atom(WorkerStr) || WorkerStr <- re:split(binary_to_list(maps:get(?DC_WORKERS_FIELD_STR_BIN,ClientMap)),",",[{return,list}])],    %% TODO: implement as function
  NewMap = generate_workers_map(Workers,WorkersMap,ClientName),
  get_workers_map(Clients,NewMap).

get_device_sources(DCMap, DeviceEntities) ->
  HostSources = [ SourceMap || SourceMap <- maps:get(?DC_KEY_SOURCES_STR_BIN,DCMap), lists:member(binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN, SourceMap)), DeviceEntities) ],
  Func = fun(SourceMap) -> 
    SourceName = binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN,SourceMap)),
    SourcePort = json_int_field(SourceMap, ?DC_PORT_FIELD_STR_BIN),
    SourcePolicy = json_int_field(SourceMap, ?DC_POLICY_FIELD_STR_BIN), 
    SourceEpochs = json_int_field(SourceMap, ?DC_EPOCHS_FIELD_STR_BIN),
    SourceType = binary_to_atom(maps:get(?DC_TYPE_FIELD_STR_BIN, SourceMap)),
    SourceFrequency = json_int_field(SourceMap, ?DC_KEY_FREQUENCY_STR_BIN),
    SourceArgs = binary_to_list(maps:get(?DC_ARGS_FIELD_STR_BIN, SourceMap, <<>>)), % optional - sensor driver spec
    {SourceName,{SourcePort,SourcePolicy,SourceFrequency,SourceEpochs,SourceType,SourceArgs}}
  end,
  [Func(S) || S <- HostSources]. % list of tuples: [{SourceName,{Port,Policy,Frequency,Epochs,Type,Args}}]

get_device_routers(DCMap, DeviceEntities) ->
  RouterMapsList = maps:get(?DC_KEY_ROUTERS_STR_BIN,DCMap),
  RouterNamesAndMaps = lists:map(fun(RouterMap) -> {binary_to_atom(maps:get(?DC_NAME_FIELD_STR_BIN, RouterMap)) , RouterMap} end, RouterMapsList),
  DeviceRouters = [{RouterName , RouterMap} || {RouterName , RouterMap} <- RouterNamesAndMaps, lists:member(RouterName, DeviceEntities)], 
  Func = fun({RouterName , RouterMap}) -> 
    RouterPort = json_int_field(RouterMap, ?DC_PORT_FIELD_STR_BIN),
    RouterPolicy = json_int_field(RouterMap, ?DC_POLICY_FIELD_STR_BIN),
    {RouterName,{RouterPort,RouterPolicy}}
  end,
  [Func(R) || R <- DeviceRouters]. 

%% ------------------- numeric DC fields -------------------
%% DC json numeric fields (ports, policies, epochs, frequency, batchSize) may be
%% JSON numbers (50) or numeric strings ("50"). Invalid values throw
%% {deploy_error, {invalid_dc_field, Field, Value}} (reported by nerlnetDeploy).

%% @doc Integer value of a numeric DC field.
-spec json_int(Field :: term(), Value :: term()) -> integer().
json_int(_Field, Value) when is_integer(Value) -> Value;
json_int(Field, Value) when is_float(Value) ->
  case Value == trunc(Value) of
    true -> trunc(Value);
    false -> invalid_dc_field(Field, Value)
  end;
json_int(Field, Value) when is_binary(Value) ->
  try binary_to_integer(string:trim(Value))
  catch error:badarg -> invalid_dc_field(Field, Value)
  end;
json_int(Field, Value) when is_list(Value) ->
  case unicode:characters_to_binary(Value) of
    Bin when is_binary(Bin) ->
      try binary_to_integer(string:trim(Bin))
      catch error:badarg -> invalid_dc_field(Field, Value)
      end;
    _ -> invalid_dc_field(Field, Value)
  end;
json_int(Field, Value) -> invalid_dc_field(Field, Value).

%% @doc Integer value of the numeric field Key of a decoded DC json object.
-spec json_int_field(Map :: map(), Key :: binary()) -> integer().
json_int_field(Map, Key) ->
  case maps:find(Key, Map) of
    {ok, Value} ->
      try json_int(Key, Value)
      catch throw:{deploy_error, {invalid_dc_field, Key, Value}} -> % the entity names the field in the message
        throw({deploy_error, {invalid_dc_field, Key, Value, maps:get(?DC_NAME_FIELD_STR_BIN, Map, undefined)}})
      end;
    error -> throw({deploy_error, {missing_dc_field, Key, maps:get(?DC_NAME_FIELD_STR_BIN, Map, undefined)}})
  end.

invalid_dc_field(Field, Value) ->
  ?LOG_ERROR("DC json field ~p must be an integer (a number or a numeric string), got ~p", [Field, Value]),
  throw({deploy_error, {invalid_dc_field, Field, Value}}).

%% @doc nerlnetSettings typed by nerlSettings (batchSize/frequency accept numbers or numeric strings).
-spec parse_settings(map()) -> map().
parse_settings(NerlNetSettings) ->
  case nerlSettings:parse(NerlNetSettings) of
    {ok, Settings} -> Settings;
    {error, Reason} ->
      ?LOG_ERROR("Invalid nerlnetSettings in the DC json: ~p", [Reason]),
      throw({deploy_error, {invalid_nerlnet_settings, Reason}})
  end.

%% ------------------- nerlnet data ets creation -----------------
%% Stores json files data into ets table called nerlnet_data
%% return the ets name
%% --------------------------------------------------------------
json_to_ets(IPv4, JsonDCMap) ->
  % Auto generated definitions validated at compile time
  % update DeviceName
  ets:insert(nerlnet_data, {?DC_IPV4_FIELD_ATOM, IPv4}),
  ets:insert(nerlnet_data, {ipv4_bin, list_to_binary(IPv4)}), %% ? is this needed
  ?LOG_NOTICE("Device IP=~p~n",[IPv4]),

  % Get NerlNetSettings, batch size, frequency etc.. (typed by nerlSettings, numbers or numeric strings)
  NerlNetSettings = parse_settings(maps:get(?DC_KEY_NERLNET_SETTINGS_STR_BIN,JsonDCMap)),
  nerlSettings:store(NerlNetSettings), % {nerlnet_settings, Map} - read with nerlSettings:get/1,2
  BatchSize = maps:get(batchSize, NerlNetSettings),
  Frequency = maps:get(frequency, NerlNetSettings),
  
  ets:insert(nerlnet_data, {?DC_KEY_FREQUENCY_ATOM,Frequency}),
  ets:insert(nerlnet_data, {?DC_KEY_BATCH_SIZE_ATOM,BatchSize}),

  JsonClients = maps:get(?DC_KEY_CLIENTS_STR_BIN,JsonDCMap),
  MapOfClients = get_clients_map(JsonClients, #{}), % each client has {WorkersList, Port}
  ets:insert(nerlnet_data, {?DC_KEY_CLIENTS_ATOM, MapOfClients}),

  %%  get workers to clients map
  MapOfWorkers = get_workers_map(JsonClients, #{}),
  ets:insert(nerlnet_data, {?DC_KEY_WORKERS_ATOM, MapOfWorkers}),

  MapSHAToModelArgs = maps:get(?DC_KEY_MODEL_SHA_STR_BIN, JsonDCMap), % Map of MapShaToModel to ModelArgs
  {SHAToModelArgsMap, TorchModelsMap} = get_models(MapSHAToModelArgs), 
  ets:insert(nerlnet_data, {sha_to_models_map, SHAToModelArgsMap}),
  ets:insert(nerlnet_data, {torch_models_map, TorchModelsMap}),
  ets:insert(nerlnet_data, {onnx_models_map, get_onnx_models(MapSHAToModelArgs)}),
  % raw model fields (legacy OpenNN-style definitions are converted to libtorch from these)
  % batchSize is added (when absent) so converted legacy models get the right batch dimension
  ets:insert(nerlnet_data, {sha_to_model_fields, maps:from_list([{binary_to_list(Sha), add_batch_size_field(Fields, BatchSize)}
                                                                  || {Sha, Fields} <- maps:to_list(MapSHAToModelArgs)])}),

  % collaborative learning: "collaborations" + legacy distributedSystemType groups
  Collaborations = parse_collaborations(JsonDCMap),
  ets:insert(nerlnet_data, {collaborations, Collaborations}),

  {IPv4ToDeviceNameMap, DeviceNameToIPv4EntitiesMap} = get_devices(JsonDCMap), % get all hosts 
  ets:insert(nerlnet_data, {ipv4_to_devices,IPv4ToDeviceNameMap}),
  ets:insert(nerlnet_data, {devices_map,DeviceNameToIPv4EntitiesMap}),
  %%  retrive this device entities
  DeviceName = maps:get(IPv4, IPv4ToDeviceNameMap), 
  ?LOG_NOTICE("Device Name: ~p IPv4: ~p~n", [DeviceName , IPv4]),
  ets:insert(nerlnet_data, {device_name, DeviceName}),

  {IPv4 , DeviceEntities} = maps:get(DeviceName, DeviceNameToIPv4EntitiesMap),
  ets:insert(nerlnet_data, {device_entities, DeviceEntities}),
  ?LOG_NOTICE("Device Entities: ~p", [DeviceEntities]),
  DeviceSpecialEntities = get_special_entities(JsonDCMap, DeviceEntities),
  SpecialEntityAttributeFunc = fun(SpecialEntity) -> ets:insert(nerlnet_data,SpecialEntity) end,
  lists:foreach(SpecialEntityAttributeFunc, DeviceSpecialEntities),
  ?LOG_NOTICE("Device special entities: ~p", [DeviceSpecialEntities]),
  %%  retrive THIS device Clients And Workers
  ?LOG_NOTICE("Adding Device Entities:"),
  ets:insert(nerlnet_data, {deviceClients, get_device_clients(JsonDCMap, DeviceEntities, true)}),

  %%  retrive this device of sources, [{SourceName, {Port, Method}}]
  Sources = get_device_sources(JsonDCMap, DeviceEntities),
  ets:insert(nerlnet_data, {sources, maps:from_list(Sources)}), % Stores list of sources in ets as {SourceName, {Port, Method}}

  %%  retrive THIS device Routers, returns a list of tuples:[{RoutersArgumentsMap, ConnectionMap},..]
  Routers = get_device_routers(JsonDCMap, DeviceEntities),
  %% {RouterName, {Port, Policy}}: Policy is the DC policy code; routing itself
  %% (policy 0 shortest path / 1 ECMP, router options, conn routing section)
  %% is computed by nerlRouting at deployment (nerlnetDeploy:compute_routing/3)
  ets:insert(nerlnet_data, {routers, maps:from_list(Routers)}).


%% all data of host is stored to an ets named table: nerlnet_data
parseJsons(DCMap,CommunicationMap, ThisDeviceIP)->
  nerl_tools:setup_logger(?MODULE),
  % create nerlnet_data ets
  ets:new(nerlnet_data,[named_table, set]),
  
  % ets name is nerlnet_data
  json_to_ets(ThisDeviceIP, DCMap),
  
  % use the nerlnet_data ets from this point
  %%This function returns a graph G, represents all the connections in nerlnet. each entitie should have a copy of it.
  NerlnetGraph = digraph:new(),
  ets:insert(nerlnet_data, {communicationGraph, NerlnetGraph}),

  NerlnetGraph = buildCommunicationGraph(DCMap, CommunicationMap),

  % Sources = ets:lookup_element(nerlnet_data, sources, ?ETS_DATA_IDX),
  % VerticesNames = digraph:vertices(NerlnetGraph),
  % SourcesInGraph = [S || S <- maps:keys(Sources), lists:member(S, VerticesNames)],

  % AllCreated = length(maps:keys(Sources)) == length(SourcesInGraph),
  % if AllCreated -> cont;
  % true -> throw("not all sources connected!!") end,

  % add graph to ets
  % save log of data extracted from json

  save_nerlnet_data_log().

%% Dump of nerlnet_data for debugging: logs/nerlnet_data_ets.log in the
%% private runtime root (temp file + rename). A failure is logged, never fatal.
save_nerlnet_data_log() ->
  try
    LogFile = filename:join(nerl_paths:logs_dir(), ?NERLNET_DATA_ETS_LOG_NAME),
    Tmp = LogFile ++ ".tmp-" ++ integer_to_list(erlang:unique_integer([positive])),
    Result = case nerl_paths:ensure_private_dir(filename:dirname(LogFile)) of
               ok ->
                 case ets:tab2file(nerlnet_data, Tmp) of
                   ok -> file:rename(Tmp, LogFile);
                   Error -> _ = file:delete(Tmp), Error
                 end;
               Error -> Error
             end,
    case Result of
      ok -> ?LOG_NOTICE("Saved nerlnet_data to log file: ~ts", [LogFile]);
      {error, Reason} -> ?LOG_WARNING("Saving nerlnet_data to ~ts failed: ~p", [LogFile, Reason])
    end
  catch Class:Exception ->
    ?LOG_WARNING("Saving nerlnet_data log failed: ~p:~p", [Class, Exception])
  end,
  ok.

%%---------------------------- Graph part ---------------------------------%%

%% This graph represents the connections withing NerlNet. edge=connection between two entities in the net, vertices = etities.
%The vaule of each of the vertices contains the tuple {Host,Port} with the host and port of the cowboy server connected to the entitie.
%TODO extract graph properties and info (longest path, vertices etc.)
buildCommunicationGraph(DCMap, CommunicationMap)->
  %Start building the graph one device at a time, than connect all routers with communicationMap json.
  DevicesMap = ets:lookup_element(nerlnet_data, devices_map, ?ETS_DATA_IDX), % Map of device name to {IPv4 , Entities} in ETS_DATA_IDX
  NerlnetGraph = ets:lookup_element(nerlnet_data, communicationGraph, ?ETS_DATA_IDX),
  % adding vertices to graph
  Func = fun(DeviceName, {IPv4 , DeviceEntities}) -> 
      add_device_vertices(NerlnetGraph, DCMap, DeviceName , IPv4, DeviceEntities) end, % add all entities vertices include mainServer and serverAPI
  maps:foreach(Func , DevicesMap),

  connectRouters(NerlnetGraph,DCMap,CommunicationMap),
  
  NerlnetGraph.

% add all entities vertices of given device include mainServer and serverAPI to NerlnetGraph
add_device_vertices(NerlnetGraph, DCMap , DeviceName , IPv4 , DeviceEntities)->
  DeviceRouters = get_device_routers(DCMap, DeviceEntities),
  DeviceSources = get_device_sources(DCMap, DeviceEntities),
  DeviceClients = get_device_clients(DCMap, DeviceEntities),
  DeviceSpecialEntities = get_special_entities(DCMap, DeviceEntities),

  DeviceEntitiesMap = maps:from_list(DeviceRouters ++ DeviceSources ++ DeviceClients ++ DeviceSpecialEntities),
  
  AddEntityToGraph = fun(EntityName, EntityData) -> 
      EntityPort = element(?PORT_IDX, EntityData),
      digraph:add_vertex(NerlnetGraph,EntityName, {IPv4, EntityPort , DeviceName})
      end,

  maps:foreach(AddEntityToGraph , DeviceEntitiesMap),
  NerlnetGraph.



%%connects all the routers in the network by the json configuration received in CommunicationMapAdderess
connectRouters(Graph,_DCMap,CommunicationMap) -> 

    ConnectionsMapList = maps:to_list(maps:get(?CONN_MAP_FIELD_BIN,CommunicationMap)),
    %% names that are not entities of the DC were reported by nerlDcValidate (ignored)
    Known = fun(Bin) -> try binary_to_existing_atom(Bin) of A -> digraph:vertex(Graph, A) =/= false andalso {true, A} catch error:badarg -> false end end,
    TranslateJsonNamesToAtoms = fun({NameBin, EntitiesBin}) ->
      case Known(NameBin) of
        {true, Name} -> [ {Name, Entity} || EntityBin <- EntitiesBin, {true, Entity} <- [Known(EntityBin)]];
        false -> []
      end
    end,
    RoutersEdges = lists:flatten(lists:map(TranslateJsonNamesToAtoms, ConnectionsMapList)),
    ?LOG_INFO("RoutersEdges:~p~n",[RoutersEdges]),
    AddEdgesFunc = fun({Router,Entity}) -> 
                      case Entity of 
                        ?MAIN_SERVER_ATOM -> add_edges(Graph , Router , ?API_SERVER_ATOM);
                        _ -> skip end, 
                      add_edges(Graph,Router,Entity)  end,
    lists:foreach(AddEdgesFunc, RoutersEdges),
    StrongComponents = digraph_utils:strong_components(Graph),
    ?LOG_INFO("Graph update - strong components: ~p",[StrongComponents]),
    case StrongComponents of
      [_] -> cont;
      _ ->
        %% the entities outside the largest component (with mainServer) are the unreachable ones
        Main = hd([C || C <- StrongComponents, lists:member(?MAIN_SERVER_ATOM, C)] ++ [lists:last(lists:sort(fun(A, B) -> length(A) =< length(B) end, StrongComponents))]),
        Unreachable = lists:sort(lists:append(StrongComponents -- [Main]) -- [?API_SERVER_ATOM]),
        ?LOG_ERROR("Not all entities are connected (connectionsMap): unreachable ~p", [Unreachable]),
        throw({deploy_error, {graph_not_connected, Unreachable}})
    end.

% returns true if edge appears in graph or false if not
edge_in_graph(Graph, Vertex1, Vertex2) when is_atom(Vertex1) and is_atom(Vertex2) ->  
  EdgesTmp = [ digraph:edge(Graph, Edge) || Edge <- digraph:edges(Graph, Vertex1)],
  Edges = lists:map(fun({_, V1, V2, _}) -> {V1, V2} end, EdgesTmp),
  lists:member({Vertex1, Vertex2},Edges).


add_edges(Graph, Vertex1, Vertex2) ->
  EdgeA = edge_in_graph(Graph,Vertex1,Vertex2),
  EdgeB = edge_in_graph(Graph,Vertex2,Vertex1),
  if 
    EdgeA -> skip; % appears in graph then don't add 
    true -> digraph:add_edge(Graph,Vertex1,Vertex2)
  end,
  if 
    EdgeB -> skip; % appears in graph then don't add 
    true -> digraph:add_edge(Graph,Vertex2,Vertex1)
  end.

%% Model fields enriched with the DC batch size for nerlLegacyModel (keeps an explicit value).
add_batch_size_field(Fields, BatchSize) when is_map(Fields), is_integer(BatchSize) ->
  case maps:is_key(<<"batchSize">>, Fields) of
    true -> Fields;
    false -> Fields#{<<"batchSize">> => integer_to_binary(BatchSize)}
  end;
add_batch_size_field(Fields, _BatchSize) -> Fields.

%% "onnx_training_artifacts": either an object {training_model, eval_model, optimizer_model,
%% checkpoint} (paths) -> #{"training_model" => Path, ...}, or a directory / file path string.
onnx_training_artifacts(undefined) -> "";
onnx_training_artifacts(Artifacts) when is_map(Artifacts) ->
  maps:from_list([{binary_to_list(Key), string:trim(normalize_param_text(maps:get(Key, Artifacts)))}
                  || Key <- ?ONNX_TRAINING_ARTIFACT_KEYS, maps:is_key(Key, Artifacts)]);
onnx_training_artifacts(Path) -> string:trim(normalize_param_text(Path)).
