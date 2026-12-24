%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc End to end test of the logical wire paths of a deployment, in a
%%% fresh runtime root:
%%%   1. the apiServer posts /sendJsons (the real jsonHandler behind cowboy)
%%%      with the field names "jsons/dc.json", "jsons/conn.json",
%%%      "torch/models/pt/<sha>/<file>", "onnx/models/<sha>/<file>" (and one
%%%      legacy "/tmp/nerlnet/..." field), and a dc.json whose pt_path,
%%%      onnx_path, onnx_fp16_path and onnx_training_artifacts (directory
%%%      "onnx/models/<sha>" and object form) use the same logical strings
%%%   2. the upload is staged, the initiator installs it (here: the test, as
%%%      nerlnetInitiator does, jsonHandler:install_upload/1) into the runtime
%%%      root and nerlnetDeploy reads the dc/conn JSONs from there
%%%   3. the model paths of the dc.json resolve (jsonParser ->
%%%      clientWorkersFunctions) to the staged files
%%%   4. the main server replicates the staged Torch models with logical
%%%      field names (nerlnetDeploy:torch_payloads/1), which another device
%%%      (a second runtime root) stores at the same logical places.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDeployPaths_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(SINK, nerlDeployPathsTestsInitiator). % registered: jsonHandler notifies it
-define(BOUNDARY, <<"------NerlnetFormBoundaryDeployPaths">>).

deploy_paths_test_() ->
  {setup,
   fun() ->
       Env = nerl_test_runtime:setup(),
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       Routes = [{"/sendJsons", jsonHandler, [?SINK]}],
       {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
       {Env, ranch:get_port(?MODULE)}
   end,
   fun({Env, _Port}) ->
       cowboy:stop_listener(?MODULE),
       nerl_test_runtime:cleanup(Env)
   end,
   fun({Env, Port}) ->
       {timeout, 60, fun() -> deploy_paths(Env, Port) end}
   end}.

dc_json() ->
  OnnxDir3 = <<"onnx/models/onnxsha3">>,
  #{<<"model_sha">> =>
      #{<<"torchsha1">> => #{<<"infraType">> => <<"torch">>, <<"pt_path">> => <<"torch/models/pt/torchsha1/model.pt">>},
        <<"torchsha5">> => #{<<"infraType">> => <<"torch">>,
                             <<"pt_path">> => <<"/tmp/nerlnet/torch/models/pt/torchsha5/legacy.pt">>}, % older sender
        <<"onnxsha2">> => #{<<"infraType">> => <<"onnx">>,
                            <<"onnx_path">> => <<"onnx/models/onnxsha2/model.onnx">>,
                            <<"onnx_fp16_path">> => <<"onnx/models/onnxsha2/model_fp16.onnx">>},
        <<"onnxsha3">> => #{<<"infraType">> => <<"onnx">>,
                            <<"onnx_path">> => <<OnnxDir3/binary, "/eval_model.onnx">>,
                            <<"onnx_training_artifacts">> => OnnxDir3},                              % directory form
        <<"onnxsha4">> => #{<<"infraType">> => <<"3">>,
                            <<"onnx_path">> => <<"onnx/models/onnxsha4/model.onnx">>,
                            <<"onnx_training_artifacts">> =>                                          % object form
                              #{<<"training_model">> => <<"onnx/models/onnxsha4/training_model.onnx">>,
                                <<"eval_model">> => <<"onnx/models/onnxsha4/eval_model.onnx">>,
                                <<"optimizer_model">> => <<"onnx/models/onnxsha4/optimizer_model.onnx">>,
                                <<"checkpoint">> => <<"onnx/models/onnxsha4/checkpoint">>}}}}.

%% {field name, bytes} of the model files posted with the JSONs
model_files() ->
  [{"torch/models/pt/torchsha1/model.pt", <<"pt-1">>},
   {"/tmp/nerlnet/torch/models/pt/torchsha5/legacy.pt", <<"pt-5">>},
   {"onnx/models/onnxsha2/model.onnx", <<"onnx-2">>},
   {"onnx/models/onnxsha2/model_fp16.onnx", <<"onnx-2-fp16">>}] ++
  [{"onnx/models/onnxsha3/" ++ F, list_to_binary("sha3-" ++ F)}
   || F <- ["training_model.onnx", "eval_model.onnx", "optimizer_model.onnx", "checkpoint"]] ++
  [{"onnx/models/onnxsha4/" ++ F, list_to_binary("sha4-" ++ F)}
   || F <- ["model.onnx", "training_model.onnx", "training_model.onnx.data", "eval_model.onnx",
            "optimizer_model.onnx", "checkpoint"]].

deploy_paths(Env, Port) ->
  Root = nerl_test_runtime:root(Env),
  DCBytes = jsx:encode(dc_json()),
  ConnBytes = <<"{\"connectionsMap\": {}}">>,
  Files = [{"jsons/dc.json", "dc.json", DCBytes}, {"jsons/conn.json", "conn.json", ConnBytes}] ++
          [{Field, filename:basename(Field), Bytes} || {Field, Bytes} <- model_files()],

  %% 1-2. /sendJsons -> runtime root, initiator notified with the local paths
  true = register(?SINK, self()),
  try
    ?assertEqual({200, <<"nerlnet starting">>}, post(Port, Files)),
    DCFile = Root ++ "/jsons/dc.json",
    ConnFile = Root ++ "/jsons/conn.json",
    receive {jsonUpload, Stage, _Meta} -> ?assertEqual(ok, jsonHandler:install_upload(Stage))
    after 5000 -> erlang:error(no_upload)
    end,
    ?assertEqual({DCFile, ConnFile}, nerlnetDeploy:local_json_files()),
    ?assertEqual({ok, DCBytes}, file:read_file(DCFile)),
    ?assertEqual({ok, ConnBytes}, file:read_file(ConnFile)),
    [?assertEqual({ok, Bytes}, file:read_file(local(Root, Field))) || {Field, Bytes} <- model_files()],

    %% 3. model paths of the stored dc.json -> the staged files
    {ok, Stored} = file:read_file(DCFile),
    ModelSha = maps:get(<<"model_sha">>, jsx:decode(Stored, [return_maps])),
    {_Models, TorchMap} = jsonParser:get_models(ModelSha),
    OnnxMap = jsonParser:get_onnx_models(ModelSha),
    ?assertEqual(Root ++ "/torch/models/pt/torchsha1/model.pt",
                 clientWorkersFunctions:resolve_torch_model_path("torchsha1", maps:get("torchsha1", TorchMap))),
    ?assertEqual(Root ++ "/torch/models/pt/torchsha5/legacy.pt",
                 clientWorkersFunctions:resolve_torch_model_path("torchsha5", maps:get("torchsha5", TorchMap))),
    P2 = clientWorkersFunctions:prepare_onnx_train_params(#{}, "onnxsha2", OnnxMap),
    ?assertEqual(Root ++ "/onnx/models/onnxsha2/model.onnx", maps:get("model_path", P2)),
    ?assertEqual(Root ++ "/onnx/models/onnxsha2/model_fp16.onnx", maps:get("model_fp16_path", P2)),
    P3 = clientWorkersFunctions:prepare_onnx_train_params(#{}, "onnxsha3", OnnxMap),
    Dir3 = Root ++ "/onnx/models/onnxsha3",
    ?assertEqual(Dir3, maps:get("training_artifacts", P3)),
    ?assertEqual(Dir3 ++ "/eval_model.onnx", maps:get("model_path", P3)),
    [?assertEqual(Dir3 ++ "/" ++ F, maps:get(K, P3))
     || {K, F} <- [{"training_model", "training_model.onnx"}, {"eval_model", "eval_model.onnx"},
                   {"optimizer_model", "optimizer_model.onnx"}, {"checkpoint", "checkpoint"}]],
    P4 = clientWorkersFunctions:prepare_onnx_train_params(#{}, "onnxsha4", OnnxMap),
    Dir4 = Root ++ "/onnx/models/onnxsha4",
    ?assertEqual(Dir4 ++ "/model.onnx", maps:get("model_path", P4)),
    [?assertEqual(Dir4 ++ "/" ++ F, maps:get(K, P4))
     || {K, F} <- [{"training_model", "training_model.onnx"}, {"eval_model", "eval_model.onnx"},
                   {"optimizer_model", "optimizer_model.onnx"}, {"checkpoint", "checkpoint"}]],
    [?assert(filelib:is_regular(maps:get(K, P)))
     || P <- [P2, P3, P4], K <- maps:keys(P), lists:member(K, ["model_path", "model_fp16_path", "training_model",
                                                               "eval_model", "optimizer_model", "checkpoint"])],

    %% 4. replication by the main server: logical field names (legacy prefix
    %% dropped), read from this root; another device stores them in its own root
    Payloads = lists:sort(nerlnetDeploy:torch_payloads(TorchMap)),
    ?assertEqual([{"torch/models/pt/torchsha1/model.pt", "model.pt", <<"pt-1">>},
                  {"torch/models/pt/torchsha5/legacy.pt", "legacy.pt", <<"pt-5">>}], Payloads),
    Other = nerl_test_runtime:scratch_dir("nerlnet-eunit-device2"),
    OtherRoot = Other ++ "/run",
    try
      true = os:putenv("NERLNET_RUNTIME_DIR", OtherRoot),
      ?assertEqual({200, <<"nerlnet starting">>},
                   post(Port, [{"jsons/dc.json", "dc.json", DCBytes}, {"jsons/conn.json", "conn.json", ConnBytes}
                               | Payloads])),
      receive {jsonUpload, Stage2, _} -> ?assertEqual(ok, jsonHandler:install_upload(Stage2))
      after 5000 -> erlang:error(no_upload)
      end,
      ?assertEqual({OtherRoot ++ "/jsons/dc.json", OtherRoot ++ "/jsons/conn.json"}, nerlnetDeploy:local_json_files()),
      ?assertEqual({ok, <<"pt-1">>}, file:read_file(OtherRoot ++ "/torch/models/pt/torchsha1/model.pt")),
      ?assertEqual({ok, <<"pt-5">>}, file:read_file(OtherRoot ++ "/torch/models/pt/torchsha5/legacy.pt"))
    after
      os:putenv("NERLNET_RUNTIME_DIR", Root),
      file:del_dir_r(Other)
    end,
    %% the first device's files are untouched by the second one
    ?assertEqual({ok, <<"pt-1">>}, file:read_file(Root ++ "/torch/models/pt/torchsha1/model.pt"))
  after
    unregister(?SINK)
  end.

local(Root, "/tmp/nerlnet/" ++ Logical) -> Root ++ "/" ++ Logical;
local(Root, Logical) -> Root ++ "/" ++ Logical.

post(Port, Files) ->
  Body = nerlMultipart:build(?BOUNDARY, [], Files),
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/sendJsons",
  {ok, {{_, Code, _}, _, Reply}} = httpc:request(post, {URL, [], nerlMultipart:content_type(?BOUNDARY), Body},
                                                 [{timeout, 10000}], [{body_format, binary}]),
  {Code, Reply}.
