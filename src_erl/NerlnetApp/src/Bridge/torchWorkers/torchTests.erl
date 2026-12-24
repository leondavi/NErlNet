%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% torchTests - unit tests of the libtorch workers NIF (nerlTorchNIF).
%%%
%%% Run (from a directory with the compiled modules, see tests/NerlnetNIFTorchTest.sh):
%%%   NERLNET_BUILD_DIR=<build dir> erl -noshell -eval 'torchTests:run_tests(), halt().'
%%%
%%% Covers: NIF loading (with libnerltensor_nif alongside), NerlTensor codec for
%%% every type, layer-spec workers (MLP / CNN / LSTM / GRU / Transformer), training
%%% on float and float16 batches, prediction, federated weights exchange, the
%%% FedProx train param (fedprox_mu, as clientWorkersFunctions passes it), runtime
%%% updates, checkpoints, the train / predict negotiators, concurrency and error
%%% paths (errors are returned, never crash the VM). Exits non-zero on failure.
%%%-------------------------------------------------------------------
-module(torchTests).
-author("David Leon").

-include("torchTestsDefs.hrl").

-export([run_tests/0]).

%%% ------------------------------------------------------------------
%%% Runner
%%% ------------------------------------------------------------------

%% home/0, build_dir/0, ... (local functions: usable inside -on_load)
-include("../../nerl_paths.hrl").

run_tests() ->
      Tests = [{torch_nif_loads, fun test_torch_nif_loads/0},
               {nerltensor_nif_alongside, fun test_nerltensor_nif_alongside/0},
               {encode_decode_all_types, fun test_encode_decode_all_types/0},
               {tensor_math, fun test_tensor_math/0},
               {spec_worker_train_predict, fun test_spec_worker_train_predict/0},
               {float16_batches, fun test_float16_batches/0},
               {architectures, fun test_architectures/0},
               {weights_exchange, fun test_weights_exchange/0},
               {fedprox_proximal_term, fun test_fedprox_proximal_term/0},
               {fedprox_anchor, fun test_fedprox_anchor/0},
               {train_accuracy, fun test_train_accuracy/0},
               {update_and_checkpoint, fun test_update_and_checkpoint/0},
               {optimizers_and_schedules, fun test_optimizers_and_schedules/0},
               {negotiators, fun test_negotiators/0},
               {concurrent_train_predict, fun test_concurrent_train_predict/0},
               {error_paths, fun test_error_paths/0},
               {torchscript_model, fun test_torchscript_model/0}],
      Results = [run_test(Name, Fun) || {Name, Fun} <- Tests],
      Failed = [Name || {Name, failed} <- Results],
      print("~p tests, ~p failed ~p", [length(Results), length(Failed), Failed]),
      case Failed of
            [] -> print("Torch tests completed"), ok;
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

print(Text) -> io:format(?NERLTEST_PRINT_STR ++ Text ++ "~n").
print(Format, Args) -> io:format(?NERLTEST_PRINT_STR ++ Format ++ "~n", Args).

expect(true, _What) -> ok;
expect(false, What) -> erlang:error({expectation_failed, What}).

%%% ------------------------------------------------------------------
%%% Data helpers
%%% ------------------------------------------------------------------

%% Rows of the synthetic task: 4 features around +-2 and a one-hot label of 2 classes.
blobs_rows(N) ->
      [blob_row(rand:uniform(2) - 1) || _ <- lists:seq(1, N)].

blob_row(Class) ->
      Center = case Class of 0 -> -2.0; 1 -> 2.0 end,
      Features = [Center + (rand:uniform() - 0.5) || _ <- lists:seq(1, ?TORCH_TEST_FEATURES)],
      OneHot = case Class of 0 -> [1.0, 0.0]; 1 -> [0.0, 1.0] end,
      {Features, OneHot}.

%% {Binary, Type} with rows of [features | labels] (train) or [features] (predict).
train_batch(Rows, Type) -> encode_rows([F ++ L || {F, L} <- Rows], Type).
predict_batch(Rows, Type) -> encode_rows([F || {F, _L} <- Rows], Type).

encode_rows(Rows = [First | _], Type) ->
      Cols = length(First),
      nerlTorchNIF:encode_nif([float(length(Rows)), float(Cols), 1.0 | lists:append(Rows)], Type).

decode_values({Binary, Type}) ->
      {[_X, _Y, _Z | Values], _ListType} = nerlTorchNIF:decode_nif(Binary, Type),
      Values.

%% Accuracy of predictions (2 logits per row) against the rows' labels.
accuracy(Rows, PredBinary, PredType) ->
      Logits = decode_values({PredBinary, PredType}),
      Pairs = lists:zip(pairs(Logits), Rows),
      Correct = length([ok || {{A, B}, {_F, [L0, _L1]}} <- Pairs, (A > B) == (L0 > 0.5)]),
      Correct / length(Rows).

pairs([]) -> [];
pairs([A, B | Rest]) -> [{A, B} | pairs(Rest)].

loss_value({?TORCH_NIF_RESULT_TAG, LossBin, float, _Time}) ->
      [Loss] = decode_values({LossBin, float}),
      Loss.

new_worker(Params) ->
      ModelId = erlang:unique_integer([positive]),
      ok = nerlTorchNIF:new_nerlworker_nif(ModelId, "0", "", Params),
      ModelId.

remove_worker(ModelId) -> ok = nerlTorchNIF:remove_nerlworker_nif(ModelId).

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

test_torch_nif_loads() ->
      done = nerlTorchNIF:nif_preload(),
      Info = nerlTorchNIF:get_torch_info_nif(),
      expect(is_binary(maps:get(version, Info)), torch_version),
      print("libtorch ~s cuda=~p mps=~p threads=~p", [maps:get(version, Info), maps:get(cuda, Info), maps:get(mps, Info), maps:get(num_threads, Info)]),
      expect(is_list(nerlTorchNIF:get_active_models_ids_list()), active_models).

%% libnerltensor_nif.so (quantization / FL math) loads in the same VM as the torch NIF.
test_nerltensor_nif_alongside() ->
      case code:ensure_loaded(nerlTensorNIF) of
            {module, nerlTensorNIF} ->
                  expect(nerlTensorNIF:is_loaded(), nerltensor_nif_loaded),
                  {Bin32, float} = predict_batch(blobs_rows(4), float),
                  {Bin16, float16} = nerlTensorNIF:convert(Bin32, float, float16),
                  expect(byte_size(Bin16) < byte_size(Bin32), fp16_smaller),
                  % the torch NIF decodes what nerlTensorNIF quantized
                  expect(length(decode_values({Bin16, float16})) == 4 * ?TORCH_TEST_FEATURES, fp16_decodes);
            _ ->
                  print("nerlTensorNIF module not in the code path"),
                  skip
      end.

test_encode_decode_all_types() ->
      lists:foreach(
            fun(_) ->
                  lists:foreach(
                        fun(Type) ->
                              X = rand:uniform(6), Y = rand:uniform(6),
                              IsFloat = lists:member(Type, ?TORCH_BINARY_FLOAT_TYPES),
                              Data = [case IsFloat of true -> float(rand:uniform(64)) / 4; false -> rand:uniform(100) end
                                      || _ <- lists:seq(1, X * Y)],
                              Dims = case IsFloat of true -> [float(X), float(Y), 1.0]; false -> [X, Y, 1] end,
                              {Bin, Type} = nerlTorchNIF:encode_nif(Dims ++ Data, Type),
                              {Decoded, ListType} = nerlTorchNIF:decode_nif(Bin, Type),
                              expect(ListType == nerlTorchNIF:erl_type_conversion(Type), {list_type, Type}),
                              expect(Decoded == Dims ++ Data, {roundtrip, Type})
                        end, nerlTorchNIF:get_all_binary_types())
            end, lists:seq(1, ?TORCH_TEST_ENCODE_ROUNDS)),
      % dims that do not match the data length raise badarg
      expect(catch_class(fun() -> nerlTorchNIF:encode_nif([2.0, 2.0, 1.0, 1.0], float) end) == {error, badarg}, encode_bad_dims),
      expect(catch_class(fun() -> nerlTorchNIF:decode_nif(<<1, 2, 3>>, float16) end) == {error, badarg}, decode_truncated).

test_tensor_math() ->
      {A, float} = nerlTorchNIF:encode_nif([2.0, 2.0, 1.0, 1.0, 2.0, 3.0, 4.0], float),
      {B, float} = nerlTorchNIF:encode_nif([2.0, 2.0, 1.0, 0.5, 0.5, 0.5, 0.5], float),
      {Sum, float} = nerlTorchNIF:nerltensor_sum_nif(A, B, float),
      expect(decode_values({Sum, float}) == [1.5, 2.5, 3.5, 4.5], sum),
      {Scaled, float} = nerlTorchNIF:nerltensor_scalar_multiplication_nif(A, float, 0.5),
      expect(decode_values({Scaled, float}) == [0.5, 1.0, 1.5, 2.0], scale),
      {A16, float16} = nerlTorchNIF:encode_nif([2.0, 2.0, 1.0, 1.0, 2.0, 3.0, 4.0], float16),
      {Sum16, float16} = nerlTorchNIF:nerltensor_sum_nif(A16, A16, float16),
      expect(decode_values({Sum16, float16}) == [2.0, 4.0, 6.0, 8.0], sum_float16),
      ok = nerlTorchNIF:printTensor(A16, float16).

test_spec_worker_train_predict() ->
      ModelId = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      EvalRows = blobs_rows(64),
      {EvalBin, float} = predict_batch(EvalRows, float),
      {nerlnif, Pred0, float, _} = nerlTorchNIF:predict_nif(ModelId, EvalBin, float),
      Acc0 = accuracy(EvalRows, Pred0, float),
      Losses = [begin
                      {Bin, Type} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
                      loss_value(nerlTorchNIF:train_nif(ModelId, Bin, Type))
                end || _ <- lists:seq(1, ?TORCH_TEST_TRAIN_ROUNDS)],
      {nerlnif, Pred1, float, Time} = nerlTorchNIF:predict_nif(ModelId, EvalBin, float),
      Acc1 = accuracy(EvalRows, Pred1, float),
      print("MLP: loss ~.4f -> ~.4f, accuracy ~.2f -> ~.2f, predict ~.1f us", [hd(Losses), lists:last(Losses), Acc0, Acc1, Time]),
      expect(lists:last(Losses) < hd(Losses) / 4, loss_decreases),
      expect(Acc1 > 0.95, accuracy),
      % prediction of rows that still carry their labels
      {FullBin, float} = train_batch(EvalRows, float),
      {nerlnif, _, float, _} = nerlTorchNIF:predict_nif(ModelId, FullBin, float),
      Info = nerlTorchNIF:get_model_info_nif(ModelId),
      expect(maps:get(kind, Info) == <<"spec">> andalso maps:get(param_count, Info) == 4 * 16 + 16 + 16 * 2 + 2, model_info),
      expect(nerlTorchNIF:get_param_count_nif(ModelId) == 114, param_count),
      remove_worker(ModelId).

%% Quantized wire format: float16 batches, model_dtype match_input runs the model in half precision.
test_float16_batches() ->
      ModelId = new_worker(maps:put("model_dtype", "match_input", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      Losses = [begin
                      {Bin, float16} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float16),
                      loss_value(nerlTorchNIF:train_nif(ModelId, Bin, float16))
                end || _ <- lists:seq(1, ?TORCH_TEST_TRAIN_ROUNDS)],
      expect(lists:last(Losses) < hd(Losses), fp16_loss_decreases),
      expect(maps:get(dtype, nerlTorchNIF:get_model_info_nif(ModelId)) == <<"Half">>, model_in_half),
      EvalRows = blobs_rows(32),
      {EvalBin, float16} = predict_batch(EvalRows, float16),
      {nerlnif, Pred, float, _} = nerlTorchNIF:predict_nif(ModelId, EvalBin, float16),
      Acc = accuracy(EvalRows, Pred, float),
      print("float16 batches: loss ~.4f -> ~.4f, accuracy ~.2f", [hd(Losses), lists:last(Losses), Acc]),
      expect(Acc > 0.9, fp16_accuracy),
      % output_type float16: quantized predictions on the wire
      ok = nerlTorchNIF:remove_nerlworker_nif(ModelId),
      ModelId2 = new_worker(maps:put("output_type", "float16", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      {nerlnif, _Pred16, float16, _} = nerlTorchNIF:predict_nif(ModelId2, EvalBin, float16),
      remove_worker(ModelId2).

test_architectures() ->
      lists:foreach(
            fun({Name, Spec, Features}) ->
                  Params = #{"model_spec" => Spec, "input_tensor_shape" => "[8," ++ integer_to_list(Features) ++ "]",
                             "labels_shape" => "[8,2]", "loss" => "mse", "seed" => "1"},
                  ModelId = new_worker(Params),
                  Rows = [lists:duplicate(Features, rand:uniform()) ++ [1.0, 0.0] || _ <- lists:seq(1, 8)],
                  {Bin, float} = encode_rows(Rows, float),
                  {nerlnif, _Loss, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
                  {nerlnif, Pred, float, _} = nerlTorchNIF:predict_nif(ModelId, Bin, float),
                  expect(length(decode_values({Pred, float})) == 16, {Name, prediction_size}),
                  remove_worker(ModelId)
            end, ?TORCH_TEST_ARCHITECTURES).

%% get_weights_nif / set_weights_nif: the API of the federated learning subsystem.
test_weights_exchange() ->
      A = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      B = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      {W0, float} = nerlTorchNIF:get_weights_nif(A),
      expect({W0, float} == nerlTorchNIF:get_weights_nif(B), same_seed_same_init),
      expect(length(decode_values({W0, float})) == nerlTorchNIF:get_param_count_nif(A), weights_length),
      {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
      {nerlnif, _, float, _} = nerlTorchNIF:train_nif(A, Bin, float),
      WA = nerlTorchNIF:call_to_get_weights(A),
      expect(WA /= {W0, float}, weights_changed),
      ok = nerlTorchNIF:call_to_set_weights(B, WA),
      expect(nerlTorchNIF:get_weights_nif(B) == WA, set_get_roundtrip),
      % federated average of A and B through the tensor NIFs
      {WABin, float} = WA,
      {SumBin, float} = nerlTorchNIF:nerltensor_sum_nif(WABin, W0, float),
      {AvgBin, float} = nerlTorchNIF:nerltensor_scalar_multiplication_nif(SumBin, float, 0.5),
      ok = nerlTorchNIF:set_weights_nif(B, AvgBin, float),
      % quantized (float16) weights are accepted
      {[X, Y, Z | Values], erl_float} = nerlTorchNIF:decode_nif(WABin, float),
      {W16, float16} = nerlTorchNIF:encode_nif([X, Y, Z | Values], float16),
      ok = nerlTorchNIF:set_weights_nif(B, W16, float16),
      % wrong sizes are rejected
      {Short, float} = nerlTorchNIF:encode_nif([3.0, 1.0, 1.0, 1.0, 2.0, 3.0], float),
      {error, _} = nerlTorchNIF:set_weights_nif(B, Short, float),
      {error, {bad_weights, _}} = nerlTorchNIF:call_to_set_weights(B, not_weights),
      remove_worker(A),
      remove_worker(B).

%% fedprox_mu (the train param clientWorkersFunctions adds to fedprox clients, "~p" of a float)
%% reaches the worker: after set_weights (the global model) the second local step is pulled
%% back towards the global model, mu = 0 trains as before.
test_fedprox_proximal_term() ->
      Sgd = maps:merge(?TORCH_TEST_MLP_TRAIN_PARAMS, #{"optimizer" => "sgd", "momentum" => "0", "lr" => "0.1"}),
      Mu = lists:flatten(io_lib:format("~p", [float(0.5)])),
      Plain = new_worker(Sgd),
      Zero = new_worker(Sgd#{"fedprox_mu" => "0.0"}),
      Prox = new_worker(Sgd#{"fedprox_mu" => Mu}),
      Workers = [Plain, Zero, Prox],
      expect(maps:get(fedprox_mu, nerlTorchNIF:get_model_info_nif(Prox)) == 0.5, fedprox_mu_reaches_nif),
      expect(maps:get(fedprox_mu, nerlTorchNIF:get_model_info_nif(Plain)) == 0.0, fedprox_mu_default_off),
      Global = nerlTorchNIF:get_weights_nif(Plain),
      [ok = nerlTorchNIF:call_to_set_weights(W, Global) || W <- Workers],
      Batches = [train_batch(blobs_rows(?TORCH_TEST_BATCH), float) || _ <- [1, 2]],
      Step = fun({Bin, float}) -> [{nerlnif, _, float, _} = nerlTorchNIF:train_nif(W, Bin, float) || W <- Workers] end,
      Step(hd(Batches)), % starts at the global model: no proximal gradient yet
      expect(nerlTorchNIF:get_weights_nif(Prox) == nerlTorchNIF:get_weights_nif(Plain), fedprox_first_step_plain),
      Step(lists:last(Batches)),
      Dist = fun(W) -> math:sqrt(lists:sum([(A - B) * (A - B) || {A, B} <- lists:zip(decode_values(nerlTorchNIF:get_weights_nif(W)),
                                                                                       decode_values(Global))])) end,
      expect(Dist(Prox) < Dist(Plain), {fedprox_closer_to_global, Dist(Prox), Dist(Plain)}),
      expect(nerlTorchNIF:get_weights_nif(Zero) == nerlTorchNIF:get_weights_nif(Plain), fedprox_mu_zero_unchanged),
      {error, _} = nerlTorchNIF:new_nerlworker_nif(erlang:unique_integer([positive]), "0", "", Sgd#{"fedprox_mu" => "-1"}),
      lists:foreach(fun remove_worker/1, Workers).

%% set_fedprox_anchor_nif: a client that keeps local work on top of the global model
%% (w = global + progress) sets those weights and anchors the proximal term at the
%% global model: its next step is pulled towards the global model; anchored at the
%% set weights (set_weights_nif alone) the step is plain.
test_fedprox_anchor() ->
      Sgd = maps:merge(?TORCH_TEST_MLP_TRAIN_PARAMS, #{"optimizer" => "sgd", "momentum" => "0", "lr" => "0.1",
                                                      "fedprox_mu" => lists:flatten(io_lib:format("~p", [float(0.5)]))}),
      Plain = new_worker(maps:remove("fedprox_mu", Sgd)),
      SetOnly = new_worker(Sgd),
      Anchored = new_worker(Sgd),
      Global = nerlTorchNIF:get_weights_nif(Plain),
      {Bin1, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
      {nerlnif, _, float, _} = nerlTorchNIF:train_nif(Plain, Bin1, float),
      {RBin, RType} = Rebased = nerlTorchNIF:get_weights_nif(Plain), % global + one batch of local progress
      {GBin, GType} = Global,
      [ok = nerlTorchNIF:set_weights_nif(W, RBin, RType) || W <- [Plain, SetOnly, Anchored]],
      ok = nerlTorchNIF:set_fedprox_anchor_nif(Anchored, GBin, GType),
      expect(nerlTorchNIF:get_weights_nif(Anchored) == Rebased, fedprox_anchor_keeps_weights),
      {Bin2, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
      [{nerlnif, _, float, _} = nerlTorchNIF:train_nif(W, Bin2, float) || W <- [Plain, SetOnly, Anchored]],
      Dist = fun(W) -> math:sqrt(lists:sum([(A - B) * (A - B) || {A, B} <- lists:zip(decode_values(nerlTorchNIF:get_weights_nif(W)),
                                                                                       decode_values(Global))])) end,
      expect(nerlTorchNIF:get_weights_nif(SetOnly) == nerlTorchNIF:get_weights_nif(Plain), fedprox_set_weights_anchor_plain_step),
      expect(Dist(Anchored) < Dist(SetOnly), {fedprox_anchor_pulls_to_global, Dist(Anchored), Dist(SetOnly)}),
      %% wrong sizes are rejected; a worker without fedprox_mu accepts and ignores an anchor
      {Short, float} = nerlTorchNIF:encode_nif([3.0, 1.0, 1.0, 1.0, 2.0, 3.0], float),
      {error, _} = nerlTorchNIF:set_fedprox_anchor_nif(Anchored, Short, float),
      ok = nerlTorchNIF:set_fedprox_anchor_nif(Plain, GBin, GType),
      lists:foreach(fun remove_worker/1, [Plain, SetOnly, Anchored]).

%% train_accuracy_nif: the accuracy of the forward pass of the last train loss (the
%% federated global_accuracy): undefined before training, in [0, 1] after a batch,
%% high once the separable blobs are learned; errors for unknown models.
test_train_accuracy() ->
      ModelId = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      undefined = nerlTorchNIF:train_accuracy_nif(ModelId),
      Accuracies = [begin
                          {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
                          {nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
                          A = nerlTorchNIF:train_accuracy_nif(ModelId),
                          expect(is_float(A) andalso A >= 0.0 andalso A =< 1.0, {accuracy_in_range, A}),
                          A
                    end || _ <- lists:seq(1, 30)],
      expect(lists:last(Accuracies) >= 0.9, {accuracy_learned, Accuracies}),
      {error, _} = nerlTorchNIF:train_accuracy_nif(erlang:unique_integer([positive])),
      remove_worker(ModelId).

test_update_and_checkpoint() ->
      ModelId = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      ok = nerlTorchNIF:update_nerlworker_train_params_nif(ModelId, "0.001", "2", "sgd", "momentum=0.8", ""),
      expect(maps:get(optimizer, nerlTorchNIF:get_model_info_nif(ModelId)) == <<"sgd">>, optimizer_updated),
      {error, _} = nerlTorchNIF:update_nerlworker_train_params_nif(ModelId, "", "", "newton", "", ""),
      {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
      {nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
      Checkpoint = checkpoint_path(),
      ok = nerlTorchNIF:save_model_nif(ModelId, Checkpoint),
      Other = new_worker(maps:put("seed", "99", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      expect(nerlTorchNIF:get_weights_nif(Other) /= nerlTorchNIF:get_weights_nif(ModelId), different_init),
      ok = nerlTorchNIF:load_model_nif(Other, Checkpoint),
      expect(nerlTorchNIF:get_weights_nif(Other) == nerlTorchNIF:get_weights_nif(ModelId), checkpoint_roundtrip),
      {error, _} = nerlTorchNIF:load_model_nif(Other, "/nonexistent/checkpoint.pt"),
      file:delete(Checkpoint),
      remove_worker(ModelId),
      remove_worker(Other).

%% a fresh name in the temp dir of this user
checkpoint_path() ->
      Tmp = case os:getenv("TMPDIR") of
                  "/" ++ _ = Dir -> Dir;
                  _ -> "/tmp"
            end,
      filename:join(Tmp, ?TORCH_TEST_CHECKPOINT_PREFIX ++ os:getpid() ++ "-"
                         ++ integer_to_list(erlang:unique_integer([positive])) ++ ".pt").

%% Every optimizer trains through the NIF; schedules drive the lr reported by get_model_info_nif/1.
test_optimizers_and_schedules() ->
      lists:foreach(
            fun({Optimizer, Lr}) ->
                  Params = maps:merge(?TORCH_TEST_MLP_TRAIN_PARAMS, #{"optimizer" => Optimizer, "lr" => Lr}),
                  ModelId = new_worker(Params),
                  {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
                  {nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
                  expect(maps:get(optimizer, nerlTorchNIF:get_model_info_nif(ModelId)) == list_to_binary(Optimizer), {optimizer, Optimizer}),
                  remove_worker(ModelId)
            end, ?TORCH_TEST_OPTIMIZERS),
      Scheduled = maps:merge(?TORCH_TEST_MLP_TRAIN_PARAMS,
                             #{"lr" => "0.08", "lr_scheduler" => "step", "lr_scheduler_args" => "step_size=1,gamma=0.5",
                               "grad_accum_steps" => "1", "label_smoothing" => "0.05", "class_weights" => "1x2", "init" => "xavier_uniform"}),
      ModelId = new_worker(Scheduled),
      Info0 = nerlTorchNIF:get_model_info_nif(ModelId),
      expect(maps:get(lr_scheduler, Info0) == <<"step">> andalso abs(maps:get(lr, Info0) - 0.08) < 1.0e-12, scheduler_info),
      {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
      [{nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float) || _ <- lists:seq(1, 3)],
      Info3 = nerlTorchNIF:get_model_info_nif(ModelId),
      expect(abs(maps:get(lr, Info3) - 0.01) < 1.0e-12 andalso maps:get(optimizer_steps, Info3) == 3, scheduled_lr),
      % runtime switch to a new optimizer
      ok = nerlTorchNIF:update_nerlworker_train_params_nif(ModelId, "", "", "lion", "weight_decay=0.01", ""),
      {nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
      {error, _} = nerlTorchNIF:new_nerlworker_nif(erlang:unique_integer([positive]), "0", "",
                                                   maps:put("lr_scheduler", "onecycle", ?TORCH_TEST_MLP_TRAIN_PARAMS)), % needs total_steps
      remove_worker(ModelId).

%% The negotiators turn NIF results (and errors) into the worker's casts.
test_negotiators() ->
      ModelId = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      Self = self(),
      nerlTorchNIF:start_train_negotiator(ModelId, Self),
      nerlTorchNIF:start_predict_negotiator(ModelId, Self),
      {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
      ok = nerlTorchNIF:call_to_train(ModelId, {Bin, float}, 1, s1),
      {loss, {_LossBin, float}, _T1, 1, s1} = receive_cast(),
      ok = nerlTorchNIF:call_to_train(ModelId, {<<0, 1, 2>>, float}, 2, s1),
      {loss, nan, _T2, 2, s1} = receive_cast(),                    % error -> nan loss, worker not blocked
      {PBin, float} = predict_batch(blobs_rows(8), float),
      ok = nerlTorchNIF:call_to_predict(ModelId, {PBin, float}, 3, s1),
      {predictRes, _Pred, float, _T3, 3, s1} = receive_cast(),
      ok = nerlTorchNIF:call_to_predict(ModelId, {<<0, 1, 2>>, float}, 4, s1),
      {predictRes, ?TORCH_PREDICT_ERROR, ?TORCH_PREDICT_ERROR, _T4, 4, s1} = receive_cast(),
      nerlTorchNIF:stop_train_negotiator(),
      nerlTorchNIF:stop_predict_negotiator(),
      remove_worker(ModelId).

receive_cast() ->
      receive
            {'$gen_cast', Msg} -> Msg
      after ?TORCH_TEST_REPLY_TIMEOUT_MS -> erlang:error(negotiator_timeout)
      end.

%% Train and predict the same worker from many processes (dirty schedulers, per worker lock).
test_concurrent_train_predict() ->
      ModelId = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      Parent = self(),
      Pids = [spawn(fun() ->
                        Result = catch begin
                              {Bin, float} = train_batch(blobs_rows(?TORCH_TEST_BATCH), float),
                              {nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
                              {PBin, float} = predict_batch(blobs_rows(8), float),
                              {nerlnif, _, float, _} = nerlTorchNIF:predict_nif(ModelId, PBin, float),
                              _ = nerlTorchNIF:get_weights_nif(ModelId),
                              ok
                        end,
                        Parent ! {done, self(), Result}
                  end) || _ <- lists:seq(1, ?TORCH_TEST_CONCURRENT_PROCS)],
      [receive {done, Pid, Result} -> expect(Result == ok, {concurrent, Result})
       after ?TORCH_TEST_REPLY_TIMEOUT_MS -> erlang:error(concurrent_timeout) end || Pid <- Pids],
      remove_worker(ModelId).

%% Errors are returned as {error, Reason} (or badarg for malformed terms), never crash the VM.
test_error_paths() ->
      Unknown = erlang:unique_integer([positive]),
      {Bin, float} = train_batch(blobs_rows(4), float),
      {error, _} = nerlTorchNIF:train_nif(Unknown, Bin, float),
      {error, _} = nerlTorchNIF:predict_nif(Unknown, Bin, float),
      {error, _} = nerlTorchNIF:get_weights_nif(Unknown),
      {error, _} = nerlTorchNIF:remove_nerlworker_nif(Unknown),
      {error, BadSpec} = nerlTorchNIF:new_nerlworker_nif(Unknown, "0", "", maps:put("model_spec", "linera(in=4,out=2)", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      expect(binary:match(BadSpec, <<"did you mean 'linear'">>) /= nomatch, bad_spec_message),
      {error, ShapeErr} = nerlTorchNIF:new_nerlworker_nif(Unknown, "0", "", maps:put("input_tensor_shape", "[32, 5]", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      expect(binary:match(ShapeErr, <<"layer 0">>) /= nomatch, shape_error_names_layer),
      {error, _} = nerlTorchNIF:new_nerlworker_nif(Unknown, "0", "", maps:remove("model_spec", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      {error, _} = nerlTorchNIF:new_nerlworker_nif(Unknown, "0", "", maps:put("loss", "hinge", ?TORCH_TEST_MLP_TRAIN_PARAMS)),
      {error, badarg} = catch_class(fun() -> nerlTorchNIF:new_nerlworker_nif(Unknown, "0", "", ['not', a, map]) end),
      {error, badarg} = catch_class(fun() -> nerlTorchNIF:train_nif(Unknown, not_a_binary, float) end),
      ModelId = new_worker(?TORCH_TEST_MLP_TRAIN_PARAMS),
      {error, _} = nerlTorchNIF:new_nerlworker_nif(ModelId, "0", "", ?TORCH_TEST_MLP_TRAIN_PARAMS), % duplicate id
      {error, _} = nerlTorchNIF:train_nif(ModelId, <<1, 2, 3, 4, 5>>, float),                     % malformed tensor
      {error, _} = nerlTorchNIF:train_nif(ModelId, Bin, unknown_type),
      {Odd, float} = nerlTorchNIF:encode_nif([1.0, 5.0, 1.0, 1.0, 2.0, 3.0, 4.0, 5.0], float),
      {error, _} = nerlTorchNIF:train_nif(ModelId, Odd, float),                                     % not whole samples
      % test_nerlworker_nif validates without registering
      Before = lists:sort(nerlTorchNIF:get_active_models_ids_list()),
      ok = nerlTorchNIF:test_nerlworker_nif(Unknown, "0", "", ?TORCH_TEST_MLP_TRAIN_PARAMS),
      expect(lists:sort(nerlTorchNIF:get_active_models_ids_list()) == Before, test_worker_not_registered),
      remove_worker(ModelId).

%% Optional: a TorchScript model generated by tests/NerlnetNIFTorchTest.sh.
test_torchscript_model() ->
      Root = case home() of {ok, Home} -> Home; {error, _} -> "." end,
      ModelPath = filename:join(Root, ?TORCH_TEST_MODEL_PERCEPTRON_RELATIVE_PATH),
      case filelib:is_regular(ModelPath) of
            false -> print("no TorchScript test model at ~s", [ModelPath]), skip;
            true ->
                  Features = ?TORCH_TEST_MODEL_PERCEPTRON_INPUTS, Labels = ?TORCH_TEST_MODEL_PERCEPTRON_LABELS,
                  Params = #{"model_path" => ModelPath, "input_tensor_shape" => "[16," ++ integer_to_list(Features) ++ "]",
                             "labels_shape" => "[16," ++ integer_to_list(Labels) ++ "]", "loss" => "mse", "w_init_rand" => "true"},
                  ModelId = new_worker(Params),
                  Rows = [[rand:uniform() || _ <- lists:seq(1, Features + Labels)] || _ <- lists:seq(1, 16)],
                  {Bin, float} = encode_rows(Rows, float),
                  {nerlnif, _, float, _} = nerlTorchNIF:train_nif(ModelId, Bin, float),
                  {nerlnif, _, float, _} = nerlTorchNIF:predict_nif(ModelId, Bin, float),
                  {W, float} = nerlTorchNIF:get_weights_nif(ModelId),
                  ok = nerlTorchNIF:set_weights_nif(ModelId, W, float),
                  expect(maps:get(kind, nerlTorchNIF:get_model_info_nif(ModelId)) == <<"torchscript">>, torchscript_kind),
                  remove_worker(ModelId)
      end.

catch_class(Fun) ->
      try Fun() of
            Value -> {ok, Value}
      catch
            error:badarg -> {error, badarg};
            Class:Reason -> {Class, Reason}
      end.
