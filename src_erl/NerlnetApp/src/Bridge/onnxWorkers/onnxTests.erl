%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% onnxTests - unit tests of the ONNX Runtime workers NIF (nerlOnnxNIF) in the BEAM.
%%%
%%% Run from a directory with the compiled modules (nerlOnnxNIF, nerlTensorNIF, onnxTests):
%%%   NERLNET_BUILD_DIR=<build dir> erl -noshell -eval 'onnxTests:run_tests(), halt().'
%%% The test models are read from $NERLNET_ONNX_TEST_ASSETS, default
%%% <Nerlnet home>/src_cpp/onnxBridge/tests/assets (home/0 of nerl_paths.hrl:
%%% $NERLNET_HOME, $NERLNET_PATH, the checkout holding this beam, install.conf).
%%%
%%% Covers: NIF loading (with libnerltensor_nif alongside), runtime info, model
%%% inspection, prediction against the numpy references, quantized (float16 /
%%% uint8) batches, federated weights exchange and averaging with nerlTensorNIF,
%%% save / reload, the train / predict negotiators, the inference-only train
%%% reply, concurrency and error paths (errors are returned, never crash the VM).
%%% Exits non-zero on failure.
%%%-------------------------------------------------------------------
-module(onnxTests).
-author("David Leon").

-include("onnxDefs.hrl").

-export([run_tests/0]).

-define(PRINT_PREFIX, "[ONNX TEST] ").
-define(TOL, 1.0e-5).
-define(TOL_FP16, 3.0e-3).

%%% ------------------------------------------------------------------
%%% Runner
%%% ------------------------------------------------------------------

%% home/0, build_dir/0, ... (local functions: usable inside -on_load)
-include("../../nerl_paths.hrl").

run_tests() ->
      Tests = [{onnx_nif_loads, fun test_nif_loads/0},
               {nerltensor_nif_alongside, fun test_nerltensor_nif_alongside/0},
               {inspect_model, fun test_inspect_model/0},
               {predict_reference, fun test_predict_reference/0},
               {quantized_batches, fun test_quantized_batches/0},
               {conv_model, fun test_conv_model/0},
               {weights_exchange_fedavg, fun test_weights_exchange/0},
               {save_and_reload, fun test_save_and_reload/0},
               {negotiators, fun test_negotiators/0},
               {inference_only_training, fun test_inference_only_training/0},
               {concurrent_predict, fun test_concurrent_predict/0},
               {error_paths, fun test_error_paths/0},
               {torch_and_onnx_in_one_vm, fun test_torch_and_onnx_in_one_vm/0},
               {clean_vm_shutdown, fun test_clean_vm_shutdown/0}],
      Results = [run_test(Name, Fun) || {Name, Fun} <- Tests],
      Failed = [Name || {Name, failed} <- Results],
      print("~p tests, ~p failed ~p", [length(Results), length(Failed), Failed]),
      case Failed of
            [] -> print("ONNX tests completed"), ok;
            _ -> erlang:halt(1)
      end.

run_test(Name, Fun) ->
      try timer:tc(Fun) of
            {Micros, skip} -> print("~p SKIPPED (~.1f ms)", [Name, Micros / 1000]), {Name, skipped};
            {Micros, _} -> print("~p ok (~.1f ms)", [Name, Micros / 1000]), {Name, ok}
      catch
            Class:Reason:Stack ->
                  print("~p FAILED ~p:~p~n    ~p", [Name, Class, Reason, lists:sublist(Stack, 4)]),
                  {Name, failed}
      end.

print(Text) -> io:format(?PRINT_PREFIX ++ Text ++ "~n").
print(Format, Args) -> io:format(?PRINT_PREFIX ++ Format ++ "~n", Args).

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

assets_dir() ->
      case os:getenv("NERLNET_ONNX_TEST_ASSETS") of
            V when is_list(V), V =/= "" -> V;
            _ ->
                  Base = case home() of
                               {ok, Home} -> Home;
                               {error, Reason} -> print("~ts", [Reason]), "."
                         end,
                  filename:join(Base, "src_cpp/onnxBridge/tests/assets")
      end.

asset(Name) -> filename:join(assets_dir(), Name).

model_id() -> erlang:unique_integer([positive]).

mlp_params() -> mlp_params("mlp_5_8_3.onnx").
mlp_params(Model) ->
      #{"model_path" => asset(Model), "execution_provider" => "cpu", "intra_op_threads" => "1"}.

new_worker(Params) -> new_worker(Params, "0").
new_worker(Params, DsType) ->
      Id = model_id(),
      ok = nerlOnnxNIF:new_nerlworker_nif(Id, DsType, "", Params),
      Id.

%% {InputShape, InputValues, OutputShape, OutputValues} of a <model>.ref.txt file
reference(Name) ->
      {ok, Text} = file:read_file(asset(Name)),
      Lines = [string:split(L, " ", all) || L <- string:split(string:trim(binary_to_list(Text)), "\n", all)],
      Map = maps:from_list([{K, [to_number(V) || V <- Vs, V =/= ""]} || [K | Vs] <- Lines]),
      Shape = fun(Key) -> [round(D) || D <- maps:get(Key, Map)] end,
      {Shape("input_shape"), maps:get("input", Map), Shape("output_shape"), maps:get("output", Map)}.

to_number(S) ->
      try list_to_float(S) catch error:badarg -> float(list_to_integer(S)) end.

encode(Rows, Values, Type) ->
      Cols = length(Values) div Rows,
      nerlTensorNIF:encode_nif([float(Rows), float(Cols), 1.0 | Values], Type).

values_of({Bin, Type}) ->
      {[_X, _Y, _Z | Values], _} = nerlTensorNIF:decode_nif(Bin, Type),
      Values.

dims_of({Bin, Type}) ->
      {[X, Y, Z | _], _} = nerlTensorNIF:decode_nif(Bin, Type),
      {round(X), round(Y), round(Z)}.

predict(Id, {Bin, Type}) ->
      {nerlnif, PredBin, PredType, Time} = nerlOnnxNIF:predict_nif(Id, Bin, Type),
      true = is_float(Time) andalso Time >= 0.0,
      {PredBin, PredType}.

max_abs_diff(A, B) when length(A) =:= length(B) ->
      lists:max([abs(X - Y) || {X, Y} <- lists:zip(A, B)]).

assert_close(Got, Expected, Tol) ->
      Diff = max_abs_diff(Got, Expected),
      case Diff =< Tol of
            true -> ok;
            false -> erlang:error({not_close, Diff, Tol})
      end.

is_error({error, Msg}) when is_binary(Msg) -> true;
is_error(_) -> false.

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

test_nif_loads() ->
      done = nerlOnnxNIF:nif_preload(),
      Info = nerlOnnxNIF:get_onnx_info_nif(),
      #{version := Version, providers := Providers, training_api := Training} = Info,
      true = is_binary(Version) andalso lists:member(<<"CPUExecutionProvider">>, Providers),
      print("ONNX Runtime ~s providers ~p training API ~p", [Version, Providers, Training]),
      true = is_list(nerlOnnxNIF:get_active_models_ids_list()).

test_nerltensor_nif_alongside() ->
      true = nerlTensorNIF:is_loaded(),
      {Bin, float} = encode(1, [1.0, 2.0], float),
      ok = nerlOnnxNIF:printTensor(Bin, float),
      {[1.0, 2.0, 1.0, 1.0, 2.0], erl_float} = nerlOnnxNIF:decode_nif(Bin, float).

test_inspect_model() ->
      #{opset := 17, inputs := [Input], outputs := [Output], weights_count := 75} =
            nerlOnnxNIF:inspect_model_nif(asset("mlp_5_8_3.onnx")),
      #{name := <<"input">>, type := <<"float">>, shape := [-1, 5]} = Input,
      #{name := <<"probs">>, shape := [-1, 3]} = Output,
      true = is_error(nerlOnnxNIF:inspect_model_nif("/nonexistent.onnx")).

test_predict_reference() ->
      {[4, 5], X, [4, 3], Y} = reference("mlp_5_8_3.ref.txt"),
      Id = new_worker(mlp_params()),
      Pred = predict(Id, encode(4, X, float)),
      {_, float} = Pred,
      {4, 3, 1} = dims_of(Pred),
      assert_close(values_of(Pred), Y, ?TOL),
      #{kind := <<"inference">>, trainable := false, execution_provider := <<"cpu">>, param_count := 75} =
            nerlOnnxNIF:get_model_info_nif(Id),
      75 = nerlOnnxNIF:get_param_count_nif(Id),
      true = lists:member(Id, nerlOnnxNIF:get_active_models_ids_list()),
      ok = nerlOnnxNIF:remove_nerlworker_nif(Id),
      false = lists:member(Id, nerlOnnxNIF:get_active_models_ids_list()).

test_quantized_batches() ->
      {_, X, _, Y} = reference("mlp_5_8_3.ref.txt"),
      Id = new_worker(mlp_params()),
      % FP32 sensor batch quantized to FP16 on the wire, fed to the FP32 model
      {Bin32, float} = encode(4, X, float),
      {Bin16, float16} = nerlTensorNIF:convert_nif(Bin32, float, float16),
      assert_close(values_of(predict(Id, {Bin16, float16})), Y, ?TOL_FP16),
      % float16 model input fed directly by float16 batches; predictions encoded as float16 on request
      Id16 = new_worker((mlp_params("mlp_5_8_3_fp16in.onnx"))#{"output_type" => "float16"}),
      Pred16 = predict(Id16, {Bin16, float16}),
      {_, float16} = Pred16,
      assert_close(values_of(Pred16), Y, ?TOL_FP16),
      % match_input: switches to the float16 variant only for half precision batches
      IdM = new_worker((mlp_params())#{"model_fp16_path" => asset("mlp_5_8_3_fp16in.onnx"), "model_dtype" => "match_input"}),
      assert_close(values_of(predict(IdM, {Bin16, float16})), Y, ?TOL_FP16),
      assert_close(values_of(predict(IdM, {Bin32, float})), Y, ?TOL),
      #{fp16_variant := true} = nerlOnnxNIF:get_model_info_nif(IdM),
      % uint8 batch scaled by input_scale
      IdQ = new_worker((mlp_params())#{"input_scale" => "1/10"}),
      Q = values_of(predict(IdQ, encode(1, [10, 20, 0, 5, 30], uint8))),
      F = values_of(predict(IdQ, encode(1, [1.0, 2.0, 0.0, 0.5, 3.0], float))),
      assert_close(Q, F, 1.0e-6),
      [ok = nerlOnnxNIF:remove_nerlworker_nif(I) || I <- [Id, Id16, IdM, IdQ]].

test_conv_model() ->
      {[3, 1, 6, 6], X, [3, 4], Y} = reference("conv_small.ref.txt"),
      Id = new_worker(#{<<"model_path">> => list_to_binary(asset("conv_small.onnx")), <<"input_tensor_shape">> => <<"[3, 1, 6, 6]">>,
                        <<"execution_provider">> => <<"cpu">>}),
      Pred = predict(Id, encode(3, X, float)),
      {3, 4, 1} = dims_of(Pred),
      assert_close(values_of(Pred), Y, 1.0e-4),
      ok = nerlOnnxNIF:remove_nerlworker_nif(Id).

test_weights_exchange() ->
      {_, X, _, Y} = reference("mlp_5_8_3.ref.txt"),
      A = new_worker(mlp_params()),
      B = new_worker(mlp_params()),
      {WBin, float} = Weights = nerlOnnxNIF:call_to_get_weights(A),
      75 = length(values_of(Weights)),
      % zero weights on B -> uniform softmax
      {Zero, float} = nerlTensorNIF:scalar_multiplication_nif(WBin, float, 0.0),
      ok = nerlOnnxNIF:call_to_set_weights(B, {Zero, float}),
      assert_close(values_of(predict(B, encode(4, X, float))), lists:duplicate(12, 1 / 3), 1.0e-6),
      % FedAvg of (W, 0) = W / 2, then x2 restores W: the reference output again
      {Avg, float} = nerlTensorNIF:average([{WBin, float}, {Zero, float}]),
      {Restored, float} = nerlTensorNIF:scalar_multiplication_nif(Avg, float, 2.0),
      ok = nerlOnnxNIF:set_weights_nif(B, Restored, float),
      assert_close(values_of(predict(B, encode(4, X, float))), Y, ?TOL),
      % weights sent as float16 (quantized update) are accepted
      {W16, float16} = nerlTensorNIF:convert_nif(WBin, float, float16),
      ok = nerlOnnxNIF:set_weights_nif(B, W16, float16),
      assert_close(values_of(predict(B, encode(4, X, float))), Y, 1.0e-2),
      % wrong size -> error, model unchanged
      {Short, float} = encode(1, lists:duplicate(10, 0.0), float),
      true = is_error(nerlOnnxNIF:set_weights_nif(B, Short, float)),
      {error, {bad_weights, _}} = nerlOnnxNIF:call_to_set_weights(B, not_a_tensor),
      [ok = nerlOnnxNIF:remove_nerlworker_nif(I) || I <- [A, B]].

test_save_and_reload() ->
      {_, X, _, _} = reference("mlp_5_8_3.ref.txt"),
      A = new_worker(mlp_params()),
      {WBin, float} = nerlOnnxNIF:get_weights_nif(A),
      {Half, float} = nerlTensorNIF:scalar_multiplication_nif(WBin, float, 0.5),
      ok = nerlOnnxNIF:set_weights_nif(A, Half, float),
      Expected = values_of(predict(A, encode(4, X, float))),
      Path = filename:join(os:getenv("TMPDIR", "/tmp"), "nerlnet_onnx_erl_saved.onnx"),
      ok = nerlOnnxNIF:save_model_nif(A, Path),
      B = new_worker(#{"model_path" => Path, "execution_provider" => "cpu"}),
      assert_close(values_of(predict(B, encode(4, X, float))), Expected, 1.0e-7),
      ok = file:delete(Path),
      [ok = nerlOnnxNIF:remove_nerlworker_nif(I) || I <- [A, B]].

test_negotiators() ->
      {_, X, _, Y} = reference("mlp_5_8_3.ref.txt"),
      Id = new_worker(mlp_params()),
      Self = self(),
      nerlOnnxNIF:start_predict_negotiator(Id, Self),
      nerlOnnxNIF:start_train_negotiator(Id, Self),
      ok = nerlOnnxNIF:call_to_predict(Id, encode(4, X, float), 7, s1),
      receive
            {'$gen_cast', {predictRes, PredBin, float, Time, 7, s1}} when is_float(Time) ->
                  assert_close(values_of({PredBin, float}), Y, ?TOL)
      after 10000 -> erlang:error(no_predict_result)
      end,
      % a bad batch is reported as {predictRes, error, error, 0.0, ...}
      ok = nerlOnnxNIF:call_to_predict(Id, encode(1, [1.0, 2.0], float), 8, s1),
      receive {'$gen_cast', {predictRes, error, error, +0.0, 8, s1}} -> ok
      after 10000 -> erlang:error(no_predict_error_result)
      end,
      % inference-only training -> nan loss
      ok = nerlOnnxNIF:call_to_train(Id, encode(4, lists:duplicate(32, 0.5), float), 9, s1),
      receive {'$gen_cast', {loss, nan, +0.0, 9, s1}} -> ok
      after 10000 -> erlang:error(no_train_result)
      end,
      ok = nerlOnnxNIF:stop_predict_negotiator(),
      ok = nerlOnnxNIF:stop_train_negotiator(),
      ok = nerlOnnxNIF:stop_train_negotiator(), % idempotent
      ok = nerlOnnxNIF:remove_nerlworker_nif(Id).

test_inference_only_training() ->
      Id = new_worker(mlp_params()),
      {Bin, float} = encode(4, lists:duplicate(32, 0.5), float),
      Reply = nerlOnnxNIF:train_nif(Id, Bin, float),
      {error, ?ONNX_INFERENCE_ONLY_MSG} = Reply,
      true = nerlOnnxNIF:is_inference_only_error(Reply),
      undefined = nerlOnnxNIF:train_accuracy_nif(Id),   % no training forward pass: no accuracy
      {error, _} = nerlOnnxNIF:train_accuracy_nif(model_id()),
      ok = nerlOnnxNIF:update_nerlworker_train_params_nif(Id, "0.01", "2", "", "", ""),
      case nerlOnnxNIF:get_onnx_info_nif() of
            #{training_api := false} ->
                  % artifacts on a build without the Training API: inference-only worker
                  P = (mlp_params())#{"training_model" => "t.onnx", "optimizer_model" => "o.onnx", "checkpoint" => "c.ckpt"},
                  Id2 = new_worker(P),
                  #{trainable := false} = nerlOnnxNIF:get_model_info_nif(Id2),
                  {error, _} = nerlOnnxNIF:new_nerlworker_nif(model_id(), "0", "", maps:remove("model_path", P)),
                  ok = nerlOnnxNIF:remove_nerlworker_nif(Id2);
            _ -> ok
      end,
      ok = nerlOnnxNIF:remove_nerlworker_nif(Id).

test_concurrent_predict() ->
      {_, X, _, Y} = reference("mlp_5_8_3.ref.txt"),
      Id = new_worker(mlp_params()),
      Batch = encode(4, X, float),
      Parent = self(),
      Pids = [spawn_link(fun() ->
                    [assert_close(values_of(predict(Id, Batch)), Y, ?TOL) || _ <- lists:seq(1, 25)],
                    Parent ! {done, self()}
              end) || _ <- lists:seq(1, 8)],
      [receive {done, P} -> ok after 30000 -> erlang:error(timeout) end || P <- Pids],
      ok = nerlOnnxNIF:remove_nerlworker_nif(Id).

test_error_paths() ->
      true = is_error(nerlOnnxNIF:new_nerlworker_nif(model_id(), "0", "", #{"model_path" => "/nonexistent.onnx"})),
      true = is_error(nerlOnnxNIF:new_nerlworker_nif(model_id(), "0", "", #{"model_path" => asset("mlp_5_8_3.onnx"),
                                                                             "execution_provider" => "tpu"})),
      true = is_error(nerlOnnxNIF:new_nerlworker_nif(model_id(), "0", "", #{})),
      ok = nerlOnnxNIF:test_nerlworker_nif(model_id(), "0", "", mlp_params()),
      true = is_error(nerlOnnxNIF:test_nerlworker_nif(model_id(), "0", "", #{"model_path" => "nope.onnx"})),
      Id = new_worker(mlp_params()),
      true = is_error(nerlOnnxNIF:new_nerlworker_nif(Id, "0", "", mlp_params())), % duplicate id
      {BadShape, float} = encode(4, lists:duplicate(24, 0.1), float),
      true = is_error(nerlOnnxNIF:predict_nif(Id, BadShape, float)),
      {Bin, float} = encode(4, lists:duplicate(20, 0.1), float),
      true = is_error(nerlOnnxNIF:predict_nif(Id, Bin, double)),                   % wrong declared type
      true = is_error(nerlOnnxNIF:predict_nif(Id, binary:part(Bin, 0, 11), float)), % truncated
      true = is_error(nerlOnnxNIF:predict_nif(123456789, Bin, float)),              % unknown model
      true = is_error(nerlOnnxNIF:get_weights_nif(123456789)),
      true = is_error(nerlOnnxNIF:remove_nerlworker_nif(123456789)),
      true = is_error(nerlOnnxNIF:get_distributed_system_train_labels_count_nif(Id)),
      true = is_error(nerlOnnxNIF:save_model_nif(Id, "/nonexistent_dir/x.onnx")),
      {'EXIT', {badarg, _}} = catch nerlOnnxNIF:predict_nif(Id, not_a_binary, float),
      {'EXIT', {badarg, _}} = catch nerlOnnxNIF:predict_nif(Id, Bin, not_a_type),
      {'EXIT', {badarg, _}} = catch nerlOnnxNIF:new_nerlworker_nif(-1, "0", "", mlp_params()),
      % the worker still works after all of the above
      {_, X, _, Y} = reference("mlp_5_8_3.ref.txt"),
      assert_close(values_of(predict(Id, encode(4, X, float))), Y, ?TOL),
      ok = nerlOnnxNIF:remove_nerlworker_nif(Id).

%% Both worker infrastructures loaded in one BEAM (as nerlnetApp does): a libtorch
%% worker trains while an ONNX worker predicts, and each module only reaches its own
%% workers. Skipped when nerlTorchNIF / libnerlnet_torch.so is not available.
test_torch_and_onnx_in_one_vm() ->
      case catch nerlTorchNIF:nif_preload() of
            done -> torch_and_onnx_in_one_vm();
            Other -> print("nerlTorchNIF not available (~p)", [Other]), skip
      end.

torch_and_onnx_in_one_vm() ->
      {_, X, _, Y} = reference("mlp_5_8_3.ref.txt"),
      TorchId = model_id(),
      TorchParams = #{"model_spec" => "linear(in=4,out=16); relu(); linear(in=16,out=2)", "input_tensor_shape" => "[8, 4]",
                      "labels_shape" => "[8, 2]", "lr" => "0.01", "optimizer" => "adam", "loss" => "cross_entropy", "seed" => "7"},
      ok = nerlTorchNIF:new_nerlworker_nif(TorchId, "0", "", TorchParams),
      OnnxId = new_worker(mlp_params()),
      Rows = lists:append([[0.1 * I, 0.2, -0.3, 0.4, 1.0, 0.0] || I <- lists:seq(1, 8)]),
      {TorchBatch, float} = encode(8, Rows, float),
      Parent = self(),
      Trainer = spawn_link(fun() ->
                    [{nerlnif, _, float, _} = nerlTorchNIF:train_nif(TorchId, TorchBatch, float) || _ <- lists:seq(1, 20)],
                    Parent ! {trained, self()}
                end),
      [assert_close(values_of(predict(OnnxId, encode(4, X, float))), Y, ?TOL) || _ <- lists:seq(1, 20)],
      receive {trained, Trainer} -> ok after 60000 -> erlang:error(torch_train_timeout) end,
      % each infrastructure refuses the other's model ids
      true = is_error(nerlOnnxNIF:get_weights_nif(TorchId)),
      true = is_error(nerlTorchNIF:get_weights_nif(OnnxId)),
      true = is_error(nerlOnnxNIF:remove_nerlworker_nif(TorchId)),
      {_, float} = nerlTorchNIF:get_weights_nif(TorchId),
      ok = nerlTorchNIF:remove_nerlworker_nif(TorchId),
      ok = nerlOnnxNIF:remove_nerlworker_nif(OnnxId).

%% halt() of a VM with live ONNX (and torch, when available) workers must exit with
%% status 0: ONNX Runtime's environment has to be released before its own static
%% objects are destroyed (see src_cpp/onnxBridge/OnnxRuntimeEnv.cpp). Runs a child VM.
test_clean_vm_shutdown() ->
      Erl = case os:find_executable("erl") of
                  false -> erlang:error(erl_not_found);
                  Path -> Path
            end,
      Dirs = lists:usort([filename:dirname(code:which(M)) || M <- [?MODULE, nerlOnnxNIF, nerlTensorNIF]] ++
                         [filename:dirname(F) || F <- [code:which(nerlTorchNIF)], is_list(F)]),
      Torch = case catch nerlTorchNIF:nif_preload() of done -> "true"; _ -> "false" end,
      Model = asset("mlp_5_8_3.onnx"),
      Eval = lists:flatten(io_lib:format(
               "ok = nerlOnnxNIF:new_nerlworker_nif(1, \"0\", \"\", #{\"model_path\" => ~p}),"
               "{B, float} = nerlTensorNIF:encode_nif([2.0, 5.0, 1.0 | lists:duplicate(10, 0.5)], float),"
               "{nerlnif, _, _, _} = nerlOnnxNIF:predict_nif(1, B, float),"
               "case ~s of true -> ok = nerlTorchNIF:new_nerlworker_nif(2, \"0\", \"\", "
               "#{\"model_spec\" => \"linear(in=4,out=2)\", \"input_tensor_shape\" => \"[2, 4]\"}); false -> ok end,"
               "halt(0).", [Model, Torch])),
      Args = lists:append([["-pa", D] || D <- Dirs]) ++ ["-noshell", "-eval", Eval],
      Port = open_port({spawn_executable, Erl}, [exit_status, stderr_to_stdout, binary, {args, Args}]),
      {Status, Output} = collect_port(Port, []),
      print("child VM (torch loaded: ~s) exit status ~p", [Torch, Status]),
      case Status of
            0 -> ok;
            _ -> erlang:error({unclean_vm_shutdown, Status, lists:sublist(binary:split(Output, <<"\n">>, [global, trim]), 1, 20) -- [<<>>]})
      end.

collect_port(Port, Acc) ->
      receive
            {Port, {data, Data}} -> collect_port(Port, [Data | Acc]);
            {Port, {exit_status, Status}} -> {Status, iolist_to_binary(lists:reverse(Acc))}
      after 60000 -> erlang:error(child_vm_timeout)
      end.
