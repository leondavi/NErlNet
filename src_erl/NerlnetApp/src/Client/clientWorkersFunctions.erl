
-module(clientWorkersFunctions).
-author("Guy").

-include("../nerl_tools.hrl").
-include("../worker_definitions_ag.hrl").
-include("../Bridge/Federated/nerlFed.hrl").

-ifdef(TEST).
-export([onnx_artifact_params/2, prepare_onnx_train_params/3]). %% unit tests: test/onnxIntegration_tests.erl
-export([resolve_torch_model_path/2]). %% unit tests: test/nerlDeployPaths_tests.erl
-export([add_collaboration_train_params/2]). %% unit tests: test/nerlFedConfig_tests.erl
-endif.
-export([create_workers/4]).
-export([get_worker_pid/2 , get_worker_stats_ets/2 , get_workers_names/1]).

%% Distributed behaviour (controller fun + its data) of a worker.
%% Collaborations (federated / hierarchical / gossip / fusion, including legacy
%% distributedSystemType 1-6 lowered by nerlFedConfig) give the role; type 7
%% (tiles) and 0 (none) keep the plain worker behaviour.
get_distributed_worker_behavior(ClientEtsRef, DistributedSystemType , WorkerName , DistributedSystemArgs , DistributedSystemToken) ->
  case nerlFedConfig:role_of(WorkerName, get_collaborations()) of
    {Role, Info, Collab} ->
      case lists:member(Role, [server, aggregator, fuser]) of
        true -> % no local training data: not counted as a training worker
          NumOfFedServers = ets:lookup_element(ClientEtsRef, num_of_fed_servers, ?DATA_IDX),
          ets:update_element(ClientEtsRef, num_of_fed_servers, {?DATA_IDX, NumOfFedServers + 1});
        false -> ok
      end,
      {role_controller(Role), {Role, Info, Collab, WorkerName}};
    none ->
      case DistributedSystemType of
        ?DC_DISTRIBUTED_SYSTEM_TYPE_TILES_IDX_STR -> {fun workerNN:controller/2, {tiles, DistributedSystemArgs, DistributedSystemToken}};
        _ -> {fun workerNN:controller/2, none}
      end
  end.

role_controller(client) -> fun workerFederatedClient:controller/2;
role_controller(server) -> fun workerFederatedServer:controller/2;
role_controller(aggregator) -> fun workerFederatedServer:controller/2;
role_controller(peer) -> fun nerlFedPeer:controller/2;
role_controller(member) -> fun nerlFedFusion:controller/2;
role_controller(fuser) -> fun nerlFedFusion:controller/2.

%% collaborations of the experiment (nerlFedConfig, stored by jsonParser)
get_collaborations() ->
  case catch ets:lookup_element(nerlnet_data, collaborations, ?DATA_IDX) of
    {'EXIT', _} -> [];
    Collabs -> Collabs
  end.

%% Collaboration train params:
%%   seed       - the same initial weights in every member (derived from the token
%%                unless the model sets one), so round 0 starts aligned
%%   fedprox_mu - FedProx proximal coefficient for client workers
add_collaboration_train_params(WorkerName, TrainParams) ->
  case nerlFedConfig:role_of(WorkerName, get_collaborations()) of
    none -> TrainParams;
    {Role, _Info, Collab = #{token := Token}} ->
      Seeded = maps:merge(#{?FL_TRAIN_PARAM_SEED => integer_to_list(erlang:phash2(Token, 1 bsl 31))}, TrainParams),
      case {Role, Collab} of
        {client, #{strategy := #{name := fedprox, params := Params}}} ->
          Mu = maps:get(mu, Params, ?FL_DEFAULT_FEDPROX_MU),
          Seeded#{?FL_TRAIN_PARAM_FEDPROX_MU => lists:flatten(io_lib:format("~p", [float(Mu)]))};
        _ -> Seeded
      end
  end.

%% DC model fields as backend train params when the key is absent and the field is set
add_model_field_train_params(TrainParams, Fields) ->
  lists:foldl(fun({Key, Value}, Acc) ->
                Str = string:trim(normalize_string(Value)),
                case maps:is_key(Key, Acc) orelse Str =:= "" orelse string:lowercase(Str) =:= "none" of
                  true -> Acc;
                  false -> Acc#{Key => Str}
                end
              end, TrainParams, Fields).

%% Create workers for clients
%% 
%% ets tree structure: ClientETS -> WorkersETS -> {WorkerName, {WorkerStatsETS , WorkerPid, WorkerArgs}}
create_workers(ClientName, ClientEtsRef , ShaToModelArgsMap , EtsStats) ->
  CLIENT_WORKES_MAPS_TUPLE_IDX = 2,
  ClientsMap = maps:from_list(ets:lookup_element(nerlnet_data, deviceClients, ?DATA_IDX)), % This is the format of hostClients {Name,{Port,ClientWorkers,ClientWorkersMaps}}
  ClientWorkers = element(CLIENT_WORKES_MAPS_TUPLE_IDX,maps:get(ClientName, ClientsMap)), 
  WorkersETS = ets:new(workers_ets,[set]),
  TorchModelsMap = get_nerlnet_data(torch_models_map),
  OnnxModelsMap = get_nerlnet_data(onnx_models_map),

  Func = fun(WorkerName) -> 
    ModelID = erlang:unique_integer([positive]),
    WorkerStatsETS = stats:generate_workers_stats_ets(),
    {ok , SHA} = maps:find(WorkerName , ets:lookup_element(ClientEtsRef, workers_to_sha_map, ?DATA_IDX)),
    {ModelType, ModelArgs, LayersSizes, LayersTypes, LayersFunctions, LossMethod, LossArgs,
    LearningRate, Epochs, Optimizer, OptimizerArgs, DeclaredInfraType, DistributedSystemType, 
    DistributedSystemArgs, DistributedSystemToken, TrainParams} = maps:get(SHA, ShaToModelArgsMap),
    {InfraType, ResolvedModelArgs, BackendTrainParams0} =
      prepare_backend(backend_of(DeclaredInfraType), WorkerName, SHA, ModelArgs, TrainParams, TorchModelsMap, OnnxModelsMap),
    %% model level fields of the DC reach the backend as train params (explicit train_params win)
    BackendTrainParams = add_model_field_train_params(BackendTrainParams0,
                           [{"lr", LearningRate}, {"epochs", Epochs}, {"optimizer", Optimizer},
                            {"optimizer_args", OptimizerArgs}, {"loss", LossMethod}]),
    PreparedTrainParams = add_collaboration_train_params(WorkerName, BackendTrainParams),
    MyClientPid = self(),
    {DistributedBehaviorFunc , DistributedWorkerData} = get_distributed_worker_behavior(ClientEtsRef, DistributedSystemType , WorkerName , DistributedSystemArgs , DistributedSystemToken),
    W2wComPid = w2wCom:start_link({WorkerName, MyClientPid}), % TODO Switch to monitor instead of link
    w2wCom:set_stats_ets(W2wComPid, WorkerStatsETS),

    WorkerArgs = {ModelID , ModelType , ResolvedModelArgs , LayersSizes, LayersTypes, LayersFunctions, LearningRate , Epochs, 
                  Optimizer, OptimizerArgs , LossMethod , LossArgs, InfraType, DistributedSystemType , DistributedSystemToken, DistributedSystemArgs, PreparedTrainParams},
    WorkerPid = workerGeneric:start_link({WorkerName , WorkerArgs , DistributedBehaviorFunc , DistributedWorkerData , MyClientPid , WorkerStatsETS , W2wComPid}),
    gen_server:cast(W2wComPid, {update_gen_worker_pid, WorkerPid}),
    ets:insert(WorkersETS, {WorkerName, {WorkerPid, WorkerArgs}}), 
    ets:insert(EtsStats, {WorkerName, WorkerStatsETS}),
    W2WPidMap = ets:lookup_element(ClientEtsRef, w2wcom_pids, ?DATA_IDX),
    W2WPidMapNew = maps:put(WorkerName, W2wComPid, W2WPidMap),
    ets:update_element(ClientEtsRef, w2wcom_pids, {?DATA_IDX, W2WPidMapNew}),

    WorkerName
  end,
  lists:foreach(Func, ClientWorkers),   %% TODO: collect forbidden names (keys of ets:insert)
  ets:insert(ClientEtsRef, {workers_ets, WorkersETS}).

%%% ------------------------------------------------------------------
%%% Backends: libtorch (primary) and ONNX Runtime. Legacy OpenNN-style
%%% definitions (infraType "opennn" / "0" / missing) run on libtorch: their
%%% layer fields are converted by nerlLegacyModel:to_torch_train_params/1.
%%% ------------------------------------------------------------------

backend_of(InfraType) ->
  case string:lowercase(string:trim(normalize_string(InfraType))) of
    "torch" -> torch;
    "2" -> torch;
    "onnx" -> onnx;
    "3" -> onnx;
    Legacy when Legacy =:= ""; Legacy =:= "0"; Legacy =:= "opennn"; Legacy =:= "onn" -> legacy;
    Other -> throw({unsupported_infra_type, Other})
  end.

%% -> {InfraType for workerGeneric, ModelArgs, TrainParams}
prepare_backend(torch, _WorkerName, SHA, ModelArgs, TrainParams, TorchModelsMap, _OnnxModelsMap) ->
  ResolvedModelArgs = maybe_apply_torch_model_args("torch", ModelArgs, SHA, TorchModelsMap),
  {"torch", ResolvedModelArgs, prepare_train_params("torch", TrainParams, SHA, TorchModelsMap, ResolvedModelArgs)};
prepare_backend(onnx, _WorkerName, SHA, ModelArgs, TrainParams, _TorchModelsMap, OnnxModelsMap) ->
  {"onnx", ModelArgs, prepare_onnx_train_params(TrainParams, SHA, OnnxModelsMap)};
prepare_backend(legacy, WorkerName, SHA, ModelArgs, TrainParams, _TorchModelsMap, _OnnxModelsMap) ->
  Fields = maps:get(SHA, get_nerlnet_data(sha_to_model_fields), #{}),
  case legacy_to_torch(Fields) of
    {ok, LegacyParams, Warnings} ->
      [?LOG_WARNING("~p (legacy OpenNN definition, runs on libtorch): ~s", [WorkerName, W]) || W <- Warnings],
      %% explicit train_params of the model override the converted ones
      {"torch", ModelArgs, maps:merge(ensure_string_map(LegacyParams), ensure_string_map(TrainParams))};
    {error, Reason} ->
      ?LOG_ERROR("~p: legacy OpenNN model ~s cannot be converted to libtorch: ~p", [WorkerName, SHA, Reason]),
      throw({legacy_model_conversion_failed, WorkerName, Reason})
  end.

%% converter of legacy layer definitions (Bridge/torchWorkers/nerlLegacyModel)
legacy_to_torch(Fields) ->
  case code:ensure_loaded(nerlLegacyModel) of
    {module, nerlLegacyModel} -> nerlLegacyModel:to_torch_train_params(Fields);
    {error, What} -> {error, {nerl_legacy_model_unavailable, What}}
  end.

prepare_onnx_train_params(TrainParams, SHA, OnnxModelsMap) ->
  Normalized = ensure_string_map(TrainParams),
  ShaKey = normalize_string(SHA),
  case maps:get(ShaKey, OnnxModelsMap, undefined) of
    undefined -> Normalized;
    Meta ->
      ModelPath = staged_or_declared(ShaKey, maps:get(path, Meta, ""), nerl_paths:onnx_dir()),
      Fp16Params = case maps:get(fp16_path, Meta, "") of
                     "" -> #{};
                     Fp16Path -> #{"model_fp16_path" => staged_or_declared(ShaKey, Fp16Path, nerl_paths:onnx_dir())}
                   end,
      maps:merge(Normalized, maps:merge(#{"model_path" => ModelPath,
                                          "model_sha" => ShaKey,
                                          "model_checksum" => maps:get(checksum, Meta, "")},
                                        maps:merge(Fp16Params, onnx_artifact_params(ShaKey, maps:get(training_artifacts, Meta, "")))))
  end.

%% the apiServer stages shipped files under <Base>/<sha>/<file name>; else the
%% declared path (logical and legacy "/tmp/nerlnet/..." paths are mapped into
%% the runtime root, other absolute paths are files of this device)
staged_or_declared(ShaKey, DeclaredPath, BaseDir) ->
  Staged = filename:join([BaseDir, sanitize_sha(ShaKey), filename:basename(string:trim(DeclaredPath))]),
  case filelib:is_file(Staged) orelse filelib:is_dir(Staged) of
    true -> Staged;
    false -> declared_path(DeclaredPath)
  end.

declared_path(DeclaredPath) ->
  case nerl_paths:resolve_declared(DeclaredPath) of
    undefined -> DeclaredPath;
    Local -> Local
  end.

get_worker_stats_ets(ClientEtsRef , WorkerName) ->
  WorkersETS = ets:lookup_element(ClientEtsRef, workers_ets, ?DATA_IDX),
  {WorkerStatsETS , _WorkerPid , _WorkerArgs} = ets:lookup_element(WorkersETS, WorkerName, ?DATA_IDX),
  WorkerStatsETS.

get_worker_pid(ClientEtsRef , WorkerName) ->
  WorkersETS = ets:lookup_element(ClientEtsRef, workers_ets, ?DATA_IDX),
  {WorkerPid , _WorkerArgs} = ets:lookup_element(WorkersETS, WorkerName, ?DATA_IDX),
  WorkerPid.

get_workers_names(ClientEtsRef) ->
  WorkersETS = ets:lookup_element(ClientEtsRef, workers_ets, ?DATA_IDX),
  _WorkersNames = [WorkerName || {WorkerName, _Val} <- ets:tab2list(WorkersETS)].

prepare_train_params(InfraType, TrainParams, SHA, TorchModelsMap, ModelPath) ->
  Normalized = ensure_string_map(TrainParams),
  case is_torch_infra(InfraType) of
    false -> Normalized;
    true ->
      ShaKey = normalize_string(SHA),
      TorchMeta = maps:get(ShaKey, TorchModelsMap, #{}),
      Format = maps:get(format, TorchMeta, "torchscript"),
      Checksum = maps:get(checksum, TorchMeta, ""),
      Description = maps:get(description, TorchMeta, ""),
      SystemParams = #{
        "model_path" => ModelPath,
        "model_sha" => ShaKey,
        "model_format" => Format,
        "model_checksum" => Checksum,
        "model_description" => Description
      },
      maps:merge(Normalized, SystemParams)
  end.

ensure_string_map(undefined) -> #{};
ensure_string_map(Map) when is_map(Map) ->
  maps:from_list([
    {normalize_string(Key), normalize_string(Value)}
    || {Key, Value} <- maps:to_list(Map)
  ]);
ensure_string_map(List) when is_list(List) ->
  ensure_string_map(maps:from_list(List));
ensure_string_map(_) -> #{}.

  



%% a map stored by jsonParser in nerlnet_data (#{} when absent)
get_nerlnet_data(Key) ->
  case catch ets:lookup_element(nerlnet_data, Key, ?DATA_IDX) of
    {'EXIT', _} -> #{};
    Map -> Map
  end.

maybe_apply_torch_model_args(InfraType, ModelArgs, SHA, TorchModelsMap) ->
  case is_torch_infra(InfraType) of
    false -> ModelArgs;
    true ->
      ShaKey = normalize_string(SHA),
      case maps:get(ShaKey, TorchModelsMap, undefined) of
        undefined -> ModelArgs;
        TorchMeta ->
          case resolve_torch_model_path(ShaKey, TorchMeta) of
            undefined -> ModelArgs;
            ResolvedPath ->
              ensure_torch_model_available(ResolvedPath, ShaKey),
              ResolvedPath
          end
      end
  end.

is_torch_infra(InfraType) ->
  Lower = string:lowercase(normalize_string(InfraType)),
  lists:member(Lower, ["torch", "2"]).

normalize_string(Value) when is_list(Value) ->
  case io_lib:printable_list(Value) of
    true -> Value;
    false -> lists:flatten(io_lib:format("~p", [Value]))
  end;
normalize_string(Value) when is_binary(Value) -> binary_to_list(Value);
normalize_string(Value) when is_atom(Value) -> atom_to_list(Value);
normalize_string(Value) when is_integer(Value) -> integer_to_list(Value);
normalize_string(Other) -> lists:flatten(io_lib:format("~p", [Other])).

ensure_torch_model_available(Path, Sha) ->
  case filelib:is_file(Path) of
    true -> ok;
    false ->
      ?LOG_ERROR("Torch model ~p expected at ~p but not found", [Sha, Path]),
      throw({missing_torch_model, Sha, Path})
  end.

resolve_torch_model_path(ShaKey, TorchMeta) ->
  CandidatePaths = build_torch_model_candidate_paths(ShaKey, TorchMeta),
  case find_existing_candidate(CandidatePaths) of
    undefined ->
      case CandidatePaths of
        [First | _] -> First;
        [] -> undefined
      end;
    Found -> Found
  end.

build_torch_model_candidate_paths(ShaKey, TorchMeta) ->
  RawPath = maps:get(path, TorchMeta, ""),
  ArtifactName = torch_artifact_name(TorchMeta, RawPath),
  Primary = maybe_abs_path(RawPath),
  Staged = build_staged_candidate(ShaKey, ArtifactName),
  compact_candidates([Staged, Primary]). % the staged copy (shipped with the DC) first

build_staged_candidate(_ShaKey, undefined) -> undefined;
build_staged_candidate(_ShaKey, "") -> undefined;
build_staged_candidate(ShaKey, ArtifactName) ->
  SafeSha = sanitize_sha(ShaKey),
  case SafeSha of
    "" -> undefined;
    _ ->
      filename:join([nerl_paths:torch_dir(), SafeSha, ArtifactName])
  end.

torch_artifact_name(TorchMeta, RawPath) ->
  case maps:get(artifact_name, TorchMeta, undefined) of
    undefined -> derive_artifact_name(RawPath);
    Name when is_list(Name) ->
      case string:trim(Name) of
        "" -> derive_artifact_name(RawPath);
        Trimmed -> Trimmed
      end;
    _Other -> derive_artifact_name(RawPath)
  end.

derive_artifact_name(RawPath) ->
  case normalize_and_trim(RawPath) of
    "" -> undefined;
    Trimmed -> filename:basename(Trimmed)
  end.

maybe_abs_path(Value) when is_binary(Value) -> maybe_abs_path(binary_to_list(Value));
maybe_abs_path(Value) when is_list(Value) ->
  case normalize_and_trim(Value) of
    "" -> undefined;
    Trimmed -> nerl_paths:resolve_declared(Trimmed) % logical / legacy -> runtime root
  end;
maybe_abs_path(_) -> undefined.

normalize_and_trim(Value) when is_list(Value) -> string:trim(Value);
normalize_and_trim(Value) -> normalize_and_trim(normalize_string(Value)).

compact_candidates(Candidates) -> compact_candidates(Candidates, []).

compact_candidates([], Acc) -> lists:reverse(Acc);
compact_candidates([undefined | Rest], Acc) -> compact_candidates(Rest, Acc);
compact_candidates([Candidate | Rest], Acc) ->
  case lists:member(Candidate, Acc) of
    true -> compact_candidates(Rest, Acc);
    false -> compact_candidates(Rest, [Candidate | Acc])
  end.

find_existing_candidate([]) -> undefined;
find_existing_candidate([Candidate | Rest]) ->
  case filelib:is_file(Candidate) of
    true -> Candidate;
    false -> find_existing_candidate(Rest)
  end.

sanitize_sha(ShaKey) ->
  lists:filter(fun(Char) -> is_alphanumeric(Char) end, ShaKey).

is_alphanumeric(Char) when Char >= $0, Char =< $9 -> true;
is_alphanumeric(Char) when Char >= $A, Char =< $Z -> true;
is_alphanumeric(Char) when Char >= $a, Char =< $z -> true;
is_alphanumeric(_) -> false.

%% ONNX Runtime training artifacts -> the train params read by the ONNX bridge
%% ("training_model", "eval_model", "optimizer_model", "checkpoint"; see src_cpp/onnxBridge/onnxDefinitions.h).
%% Object form: each file is staged under <base>/<sha>/<file>. Directory form: the directory's
%% files are staged side by side with the standard ORT artifact names.
onnx_artifact_params(_ShaKey, "") -> #{};
onnx_artifact_params(ShaKey, Artifacts) when is_map(Artifacts) ->
  maps:map(fun(_Key, Path) -> staged_or_declared(ShaKey, Path, nerl_paths:onnx_dir()) end, Artifacts);
onnx_artifact_params(ShaKey, ArtifactsDir) ->
  Staged = filename:join(nerl_paths:onnx_dir(), sanitize_sha(ShaKey)),
  Dir = case filelib:is_dir(Staged) of true -> Staged; false -> declared_path(ArtifactsDir) end,
  #{"training_artifacts" => Dir,
    "training_model" => filename:join(Dir, "training_model.onnx"),
    "eval_model" => filename:join(Dir, "eval_model.onnx"),
    "optimizer_model" => filename:join(Dir, "optimizer_model.onnx"),
    "checkpoint" => filename:join(Dir, "checkpoint")}.
