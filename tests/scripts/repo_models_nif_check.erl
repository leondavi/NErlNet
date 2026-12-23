%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% repo_models_nif_check - checks every libtorch layer-spec model (infraType "torch"
%%% with "torch_model_spec") of the configuration files shipped in the repository on
%%% the real libtorch NIF:
%%%   1. nerlTorchNIF:test_nerlworker_nif/4 builds the spec and shape checks it
%%%   2. a worker is created and trains one random float batch (finite loss)
%%%   3. predict returns one row per sample
%%% Train params are built like jsonParser does: the "train_params" object plus
%%% "torch_model_spec" as "model_spec". TorchScript entries (pt_path only) are skipped.
%%% Needs NERLNET_BUILD_DIR with libnerlnet_torch.so:
%%%   erl -noshell -pa <ebin> -eval 'repo_models_nif_check:run("<repo root>")' -s init stop
%%%-------------------------------------------------------------------
-module(repo_models_nif_check).
-author("David Leon").

-export([run/1, run/2]).

-define(BATCH_SAMPLES, 4).
-define(CONFIG_DIRS, ["inputJsonsFiles", "examples", "tests/inputJsonsFiles", "tests/inputTorchJsonsFiles"]).

run(Root) -> run(Root, ?CONFIG_DIRS).

run(Root, Dirs) ->
    Files = lists:usort(lists:append([filelib:wildcard(Dir ++ "/**/*.json", Root) ++ filelib:wildcard(Dir ++ "/**/*.json.noip", Root)
                                      || Dir <- Dirs])),
    Models = lists:append([spec_models(File, read_json(filename:join(Root, File))) || File <- Files]),
    Results = [check(Key, Params) || {Key, Params} <- Models],
    Failed = [R || {error, _, _} = R <- Results],
    io:format("~nrepository torch spec models checked on libtorch: ~B, failed: ~B~n", [length(Results), length(Failed)]),
    [io:format("  FAIL ~s: ~p~n", [Key, Reason]) || {error, Key, Reason} <- Failed],
    case Failed of
        [] -> halt(0);
        _ -> halt(1)
    end.

read_json(Path) ->
    {ok, Bin} = file:read_file(Path),
    try json:decode(Bin) catch _:_ -> undefined end.

%% [{"file#sha", TrainParams}] of the layer-spec torch models of a DC or of a single worker file
spec_models(File, #{<<"model_sha">> := Models}) when is_map(Models) ->
    [{File ++ "#" ++ binary_to_list(Sha), train_params(Model)}
     || {Sha, Model} <- lists:sort(maps:to_list(Models)), is_spec_model(Model)];
spec_models(File, #{<<"infraType">> := _} = Model) ->
    case is_spec_model(Model) of
        true -> [{File, train_params(Model)}];
        false -> []
    end;
spec_models(_File, _Doc) -> [].

is_spec_model(#{<<"infraType">> := Infra, <<"torch_model_spec">> := Spec}) when is_binary(Spec), Spec =/= <<>> ->
    lists:member(string:lowercase(Infra), [<<"torch">>, <<"2">>]);
is_spec_model(_) -> false.

train_params(Model) ->
    Params = maps:get(<<"train_params">>, Model, #{}),
    Base = maps:from_list([{to_string(K), to_string(V)} || {K, V} <- maps:to_list(Params)]),
    Base#{"model_spec" => to_string(maps:get(<<"torch_model_spec">>, Model))}.

to_string(B) when is_binary(B) -> binary_to_list(B);
to_string(I) when is_integer(I) -> integer_to_list(I);
to_string(F) when is_float(F) -> float_to_list(F, [short]);
to_string(L) when is_list(L) -> "[" ++ lists:join(",", [to_string(X) || X <- L]) ++ "]";
to_string(true) -> "true";
to_string(false) -> "false".

check(Key, Params) ->
    ModelId = erlang:unique_integer([positive]),
    try
        ok = ok_or_throw(build, nerlTorchNIF:test_nerlworker_nif(ModelId, "0", "", Params)),
        ok = ok_or_throw(create, nerlTorchNIF:new_nerlworker_nif(ModelId, "0", "", Params)),
        {Inputs, Labels} = layout(Params),
        case nerlTorchNIF:train_nif(ModelId, random_batch(Inputs + Labels), float) of
            {nerlnif, _LossBin, float, _} -> ok;
            Other -> throw({train, Other})
        end,
        case nerlTorchNIF:predict_nif(ModelId, random_batch(Inputs), float) of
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
    case maps:get("labels_offset", Params, "default") of
        "0" -> {Inputs, 0};
        _ -> {Inputs, Labels}
    end.

features(ShapeText) ->
    [_Batch | Dims] = [list_to_integer(T) || T <- string:lexemes(ShapeText, "[], ")],
    lists:foldl(fun(D, A) -> D * A end, 1, Dims).

%% labels in [0,1] work for every loss used by the repository models (mse, l1, bce, nll, cross_entropy)
random_batch(Width) ->
    Data = [rand:uniform() || _ <- lists:seq(1, ?BATCH_SAMPLES * Width)],
    {Bin, float} = nerlTorchNIF:encode_nif([float(?BATCH_SAMPLES), float(Width), 1.0 | Data], float),
    Bin.
