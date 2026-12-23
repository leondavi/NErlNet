%%%-------------------------------------------------------------------
%%% @author David Leon
%%% ONNX worker integration: DC fields -> parsed metadata -> NIF train params.
%%%-------------------------------------------------------------------
-module(onnxIntegration_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(SHA, "abc123").

object_artifacts_parsed_test() ->
    Artifacts = #{<<"training_model">> => <<"a/training_model.onnx">>, <<"eval_model">> => <<"a/eval_model.onnx">>,
                  <<"optimizer_model">> => <<"a/optimizer_model.onnx">>, <<"checkpoint">> => <<"a/checkpoint">>},
    Parsed = jsonParser:onnx_training_artifacts(Artifacts),
    ?assertEqual("a/training_model.onnx", maps:get("training_model", Parsed)),
    ?assertEqual("a/checkpoint", maps:get("checkpoint", Parsed)),
    ?assertEqual("", jsonParser:onnx_training_artifacts(undefined)),
    ?assertEqual("some/dir", jsonParser:onnx_training_artifacts(<<" some/dir ">>)).

get_onnx_models_reads_fp16_and_artifacts_test() ->
    Models = #{<<?SHA>> => #{<<"infraType">> => <<"onnx">>, <<"onnx_path">> => <<"m/model.onnx">>,
                             <<"onnx_fp16_path">> => <<"m/model_fp16.onnx">>,
                             <<"onnx_training_artifacts">> => #{<<"checkpoint">> => <<"m/ckpt">>}},
               <<"torchsha">> => #{<<"infraType">> => <<"torch">>}},
    Map = jsonParser:get_onnx_models(Models),
    ?assertEqual([?SHA], maps:keys(Map)),
    Meta = maps:get(?SHA, Map),
    ?assertEqual("m/model_fp16.onnx", maps:get(fp16_path, Meta)),
    ?assertEqual(#{"checkpoint" => "m/ckpt"}, maps:get(training_artifacts, Meta)).

train_params_use_bridge_keys_test() ->
    Meta = #{path => "m/model.onnx", checksum => "", fp16_path => "m/model_fp16.onnx",
             training_artifacts => #{"training_model" => "m/t.onnx", "eval_model" => "m/e.onnx",
                                     "optimizer_model" => "m/o.onnx", "checkpoint" => "m/c"}},
    Params = clientWorkersFunctions:prepare_onnx_train_params(#{"lr" => "0.01"}, ?SHA, #{?SHA => Meta}),
    %% nothing is staged in this test, so the declared paths are used
    ?assertEqual("m/model.onnx", maps:get("model_path", Params)),
    ?assertEqual("m/model_fp16.onnx", maps:get("model_fp16_path", Params)),
    ?assertEqual("m/t.onnx", maps:get("training_model", Params)),
    ?assertEqual("m/e.onnx", maps:get("eval_model", Params)),
    ?assertEqual("m/o.onnx", maps:get("optimizer_model", Params)),
    ?assertEqual("m/c", maps:get("checkpoint", Params)),
    ?assertEqual("0.01", maps:get("lr", Params)).

directory_artifacts_expand_to_standard_names_test() ->
    Params = clientWorkersFunctions:onnx_artifact_params(?SHA, "/declared/artifacts"),
    ?assertEqual("/declared/artifacts/training_model.onnx", maps:get("training_model", Params)),
    ?assertEqual("/declared/artifacts/checkpoint", maps:get("checkpoint", Params)),
    ?assertEqual(#{}, clientWorkersFunctions:onnx_artifact_params(?SHA, "")).
