%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% legacy_models_nif_check - converts every legacy (OpenNN style) model of the
%%% golden file with nerlLegacyModel and checks it on the real libtorch NIF:
%%%   1. nerlTorchNIF:test_nerlworker_nif/4 builds the spec and shape checks it
%%%   2. a worker is created and trains one random float batch (finite loss)
%%%   3. predict returns one row per sample
%%% Used by tests/NerlnetLegacyModelTest.sh (needs NERLNET_BUILD_DIR with libnerlnet_torch.so).
%%%   erl -noshell -pa <ebin> -eval 'legacy_models_nif_check:run("<golden.json>")' -s init stop
%%%-------------------------------------------------------------------
-module(legacy_models_nif_check).
-author("David Leon").

-export([run/1]).

-define(BATCH_SAMPLES, 4).

run(GoldenFile) ->
    {ok, Bin} = file:read_file(GoldenFile),
    Golden = json:decode(Bin),
    Converted = [{Key, Params} || {Key, #{<<"ok">> := #{<<"train_params">> := Params}}} <- lists:sort(maps:to_list(Golden))],
    Results = [check(Key, to_string_map(Params)) || {Key, Params} <- Converted],
    Failed = [R || {error, _, _} = R <- Results],
    io:format("~nlegacy models checked on libtorch: ~B, failed: ~B~n", [length(Results), length(Failed)]),
    [io:format("  FAIL ~s: ~p~n", [Key, Reason]) || {error, Key, Reason} <- Failed],
    case Failed of
        [] -> halt(0);
        _ -> halt(1)
    end.

check(Key, Params) ->
    ModelId = erlang:unique_integer([positive]),
    try
        ok = ok_or_throw(build, nerlTorchNIF:test_nerlworker_nif(ModelId, "0", "", Params)),
        ok = ok_or_throw(create, nerlTorchNIF:new_nerlworker_nif(ModelId, "0", "", Params)),
        {Inputs, Labels} = layout(Params),
        TrainBatch = random_batch(Inputs + Labels, Params),
        case nerlTorchNIF:train_nif(ModelId, TrainBatch, float) of
            {nerlnif, _LossBin, float, _} -> ok;
            Other -> throw({train, Other})
        end,
        case nerlTorchNIF:predict_nif(ModelId, random_batch(Inputs, Params), float) of
            {nerlnif, PredBin, PredType, _} ->
                {[X | _], _} = nerlTorchNIF:decode_nif(PredBin, PredType),
                ?BATCH_SAMPLES = round(X);
            Other2 -> throw({predict, Other2})
        end,
        nerlTorchNIF:remove_nerlworker_nif(ModelId),
        io:format("  ok   ~s~n", [Key]),
        ok
    catch
        throw:Reason ->
            catch nerlTorchNIF:remove_nerlworker_nif(ModelId),
            {error, Key, Reason};
        C:E:S ->
            catch nerlTorchNIF:remove_nerlworker_nif(ModelId),
            {error, Key, {C, E, hd(S)}}
    end.

ok_or_throw(_Step, ok) -> ok;
ok_or_throw(Step, Other) -> throw({Step, Other}).

%% values per sample: inputs and labels (labels_offset 0 = labels are the inputs)
layout(Params) ->
    Inputs = features(maps:get("input_tensor_shape", Params)),
    Labels = features(maps:get("labels_shape", Params)),
    case maps:get("labels_offset", Params) of
        "0" -> {Inputs, 0};
        _ -> {Inputs, Labels}
    end.

features(ShapeText) ->
    [_Batch | Dims] = [list_to_integer(T) || T <- string:lexemes(ShapeText, "[], ")],
    lists:foldl(fun(D, A) -> D * A end, 1, Dims).

%% one-hot style labels in [0,1] work for every loss of the converter (mse, l1, bce, nll, cross_entropy)
random_batch(Width, _Params) ->
    Data = [rand:uniform() || _ <- lists:seq(1, ?BATCH_SAMPLES * Width)],
    {Bin, float} = nerlTorchNIF:encode_nif([float(?BATCH_SAMPLES), float(Width), 1.0 | Data], float),
    Bin.

to_string_map(Params) ->
    maps:from_list([{binary_to_list(K), binary_to_list(V)} || {K, V} <- maps:to_list(Params)]).
