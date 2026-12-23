%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlLegacyModel - converts a legacy (OpenNN style) worker definition into
%%% libtorch train params, so distributed configs written for the removed OpenNN
%%% backend (infraType "opennn" / "0") keep working on libtorch workers.
%%%
%%%   to_torch_train_params(ModelFieldsMap) -> {ok, TrainParamsMap, Warnings} | {error, Reason}
%%%
%%% ModelFieldsMap is a model_sha entry of a distributed config (keys and values
%%% may be binaries, strings, atoms or numbers). The optional key "batchSize"
%%% (nerlnetSettings.batchSize) sets the batch dim of the shapes (default 1).
%%% TrainParamsMap holds string keys and values for nerlTorchNIF:new_nerlworker_nif/4:
%%%   model_spec (libtorch layer-spec DSL), lr, epochs, optimizer, loss,
%%%   input_tensor_shape, labels_shape, labels_offset and, when given by the
%%%   legacy definition, momentum, weight_decay, eps, betas, nesterov,
%%%   grad_clip, batch_size, seed.
%%% Warnings lists every approximation (strings). The same mapping is implemented
%%% by src_py/autogen/legacy_worker_converter.py (outputs are compared by tests).
%%%
%%% Errors:
%%%   {missing_field, Name} | {invalid_field, Name, Value}
%%%   {field_length_mismatch, NumSizes, NumTypes, NumFunctions}
%%%   {layer_size_entry, Index, Message}            malformed layersSizes entry
%%%   {unsupported_legacy_layer, Index, LayerName}  not expressible as a sequential model
%%%                                                 (Addition, Concatenation, GroupedQueryAttention,
%%%                                                 Upsampling, LayerNorm r<k>, causal MultiHeadAttention)
%%%   {invalid_legacy_layer, Index, Message}        inconsistent definition (shapes, codes)
%%%
%%% ---------------------------------------------------------------------------
%%% Legacy worker definition (codes of src_py/autogen/JsonElementWorkerDefinitions.py)
%%% ---------------------------------------------------------------------------
%%% layerTypesList / layers_functions / layersSizes are comma separated, one entry per layer.
%%%
%%% | Code | Layer                 | Functionality map | Size entry (layersSizes)                              |
%%% |------|-----------------------|-------------------|-------------------------------------------------------|
%%% | 0    | Default               | - (rejected)      | -                                                     |
%%% | 1    | Scaling               | Scaling           | feature shape N, TxF or HxWxC                         |
%%% | 2    | Conv                  | Activation        | HxWxC k<kh>x<kw>[x<cin>]x<filters> s<sh>[x<sw>] p<p>  |
%%% |      |                       |                   |   t<1 Same, 0 Valid> [b]                              |
%%% | 3    | Perceptron            | Activation        | N [b] [d<dropout %>]                                  |
%%% | 4    | Pooling               | Pooling           | HxWxC k<ph>x<pw> s<sh>x<sw> p<ph>x<pw>                |
%%% | 5    | Probabilistic         | Probabilistic     | N                                                     |
%%% | 6    | LSTM                  | Activation        | N [q] (input TxF)                                     |
%%% | 7    | Reccurrent            | Activation        | N [q] (input TxF)                                     |
%%% | 8    | Unscaling             | Unscaling         | feature shape                                         |
%%% | 9    | Flatten               | Flatten           | any                                                   |
%%% | 10   | Bounding              | Bounding          | feature shape [l<min>u<max>]                          |
%%% | 11   | Activation            | Activation        | feature shape                                         |
%%% | 12   | Embedding             | Embedding         | VxSxD (vocabulary x sequence x embedding) [d]         |
%%% | 13   | MultiHeadAttention    | AttentionMask     | h<heads> [d] (input SxD)                              |
%%% | 14   | LayerNorm             | Normalization     | [r<k>] residual with layer k                          |
%%% | 15   | SequencePooling       | Pooling           | SxD -> D                                              |
%%% | 16   | Addition              | -                 | r<k>                                                  |
%%% | 17   | TransformerEncoder    | Activation (FF)   | h<heads> f<ff> [d]                                    |
%%% | 18   | GroupedQueryAttention | -                 | h<q_heads> g<kv_heads>                                |
%%% | 19   | Upsampling            | -                 | u<factor>                                             |
%%% | 20   | Concatenation         | -                 | r<k>                                                  |
%%%
%%% Size entry grammar (both the legacy form "28x28x1k5x5x1x6p0s1t1" and the extended one):
%%%     entry  := [dims] {param}
%%%     dims   := INT {'x' INT}                 e.g. "128", "28x28x1", "16x32"
%%%     param  := LETTER [value]                e.g. "k5x5x1x6", "s2", "t1", "b", "d20"
%%%     value  := NUM {'x' NUM}                 NUM may be negative / decimal ("l-1.5u2")
%%%     LETTER := any lower case letter except 'x'. A letter without a value is a flag.
%%% Letters: k kernel/pool, s stride, p padding, t conv type, b batch normalization,
%%% d dropout percent, h heads, g kv heads, f feed-forward size, r source layer index
%%% (0 based position in layersSizes), q return sequences, u upsampling factor
%%% (Bounding: upper bound), l lower bound, i<dims> explicit input shape of a first layer.
%%% The first layer defines the input shape; later layers take the shape of their
%%% predecessor (declared dims are validated with a warning). A Dense layer after an
%%% HxWxC output gets an implicit Flatten. Image/sequence samples are flattened
%%% row-major (HxWxC: channel fastest) - the converted spec starts with the matching
%%% reshape (+ permute to libtorch's channels first layout).
%%%
%%% Functionality maps:
%%%   Activation:    1 Threshold, 2 Sign, 3 Logistic, 4 Tanh, 5 Linear, 6 ReLU, 7 eLU, 8 SeLU,
%%%                  9 Soft-plus, 10 Soft-sign, 11 Hard-sigmoid, 12 GELU, 13 GELU-Tanh, 14 SiLU,
%%%                  15 LeakyReLU, 16 Softmax
%%%   Probabilistic: 1 Binary, 2 Logistic, 3 Competitive, 4 Softmax
%%%   Scaling:       1 none, 2 MinMax, 3 MeanStd, 4 STD, 5 Log, 6 ImageMinMax
%%%   Unscaling:     1 none, 2 MinMax, 3 MeanStd, 4 STD, 5 Log
%%%   Pooling:       1 none, 2 Max, 3 Avg, 4 FirstToken (SequencePooling)
%%%   Bounding:      1 none, 2 bounding        Flatten: 0
%%%   Embedding:     1 plain, 2 positional     AttentionMask: 1 none, 2 causal
%%%   Normalization: 1 LayerNorm, 2 RMSNorm
%%% Model types: 0 nn, 1 approximation, 2 classification, 3 forecasting, 4 image_classification,
%%%   5 text_classification, 6 text_generation, 7 auto_association, 8 autoencoder, 9 ae_classifier
%%% Losses: 1 SSE, 2 MSE, 3 NSE, 4 MinkowskiE, 5 WSE, 6 CEE, 7 MAE, 8 CEE3D
%%% Optimizers: 0 GD, 1 CGD, 2 SGD, 3 QuasiNeuton, 4 LVM, 5 ADAM
%%% optimizerArgs: batch_size=N, beta1, beta2, epsilon, momentum, nesterov=0|1, decay, clip, damping
%%% lossArgs: reg=L1|L2|None, reg_weight=<float>, minkowski=<float>
%%%-------------------------------------------------------------------
-module(nerlLegacyModel).
-author("David Leon").

-include("nerlLegacyModel.hrl").

-export([to_torch_train_params/1]).
-export([parse_layer_spec/1, parse_layer_specs/1, format_number/1]).

%%% ==================================================================
%%% API
%%% ==================================================================

-spec to_torch_train_params(map()) -> {ok, #{string() => string()}, [string()]} | {error, term()}.
to_torch_train_params(Fields) when is_map(Fields) ->
    try convert(Fields)
    catch
        throw:{legacy_error, Reason} -> {error, Reason}
    end;
to_torch_train_params(_Other) ->
    {error, {invalid_field, "model", not_a_map}}.

%% Parses one layersSizes entry -> {ok, #{text, dims, params}} | {error, Message}
parse_layer_spec(Entry) ->
    Text = string:lowercase(strip_entry(to_text(Entry))),
    case Text of
        "" -> {error, "empty layer size entry"};
        _ ->
            try
                {Dims, Rest} = case number_start(Text) of
                                   true ->
                                       {Numbers, R} = read_number_list(Text),
                                       {[to_dim(N, Text) || N <- Numbers], R};
                                   false -> {[], Text}
                               end,
                {ok, #{text => Text, dims => Dims, params => read_params(Rest, Text, #{})}}
            catch
                throw:{spec_error, Message} -> {error, Message}
            end
    end.

%% Parses a whole layersSizes field -> {ok, [Spec]} | {error, {layer_size_entry, Index, Message}}
parse_layer_specs(LayersSizes) ->
    Entries = string:split(to_text(LayersSizes), ",", all),
    parse_entries(Entries, 0, []).

%% Number formatting shared with the Python converter: integers and integral floats
%% without a fraction, other floats in fixed point (10 decimals, trailing zeros removed).
format_number(N) when is_integer(N) -> integer_to_list(N);
format_number(N) when is_float(N) ->
    case N == float(trunc(N)) andalso abs(N) < 1.0e15 of
        true -> integer_to_list(trunc(N));
        false ->
            Fixed = lists:flatten(io_lib:format("~.10f", [N])),
            string:trim(string:trim(Fixed, trailing, "0"), trailing, ".")
    end.

%%% ==================================================================
%%% Conversion
%%% ==================================================================

convert(Fields) ->
    Sizes = required(Fields, ?LEGACY_FIELD_LAYER_SIZES),
    Types = parse_int_list(required(Fields, ?LEGACY_FIELD_LAYER_TYPES), ?LEGACY_FIELD_LAYER_TYPES),
    Funcs = parse_int_list(required(Fields, ?LEGACY_FIELD_LAYERS_FUNCTIONS), ?LEGACY_FIELD_LAYERS_FUNCTIONS),
    Specs = case parse_layer_specs(Sizes) of
                {ok, S} -> S;
                {error, SpecError} -> fail(SpecError)
            end,
    NumLayers = length(Specs),
    case {length(Types), length(Funcs)} of
        {NumLayers, NumLayers} -> ok;
        {NT, NF} -> fail({field_length_mismatch, NumLayers, NT, NF})
    end,
    Layers = [{Idx, Type, Func, Spec} || {Idx, {Type, {Func, Spec}}} <- lists:zip(lists:seq(0, NumLayers - 1),
                                                                                lists:zip(Types, lists:zip(Funcs, Specs)))],
    lists:foreach(fun check_supported/1, Layers),

    ModelType = normalize_code(optional(Fields, ?LEGACY_FIELD_MODEL_TYPE, "0")),
    Lr = required_number(Fields, ?LEGACY_FIELD_LR, positive),
    Epochs = required_number(Fields, ?LEGACY_FIELD_EPOCHS, positive_integer),
    Batch = batch_size(Fields),
    LossArgs = parse_key_values(optional(Fields, ?LEGACY_FIELD_LOSS_ARGS, ""), ?LEGACY_FIELD_LOSS_ARGS),
    LossCode = normalize_loss(required(Fields, ?LEGACY_FIELD_LOSS_METHOD)),

    [{0, FirstType, _FirstFunc, FirstSpec} | _] = Layers,
    InputShape = first_input_shape(0, FirstType, FirstSpec),
    InputFeatures = numel(InputShape),
    State0 = #{shape => InputShape, layers => lists:reverse(input_layers(InputShape)), warnings => []},
    #{shape := OutShape, layers := RevLayers, warnings := RevWarnings} = lists:foldl(fun convert_layer/2, State0, Layers),
    case lists:any(fun is_trainable_layer/1, RevLayers) of
        true -> ok;
        false -> fail({invalid_legacy_layer, 0, "the model has no trainable layers"})
    end,

    {LossName, SpecLayers, LossWarnings} = loss(LossCode, lists:reverse(RevLayers), LossArgs),
    {OptParams, OptWarnings} = optimizer(Fields),
    {RegParams, RegWarnings} = regularization(LossArgs),
    {LabelParams, LabelWarnings} = labels(ModelType, Batch, InputFeatures, numel(OutShape), length(Layers) - 1),
    Params = lists:foldl(fun maps:merge/2, #{},
                         [OptParams, RegParams, LabelParams, seed(Fields),
                          #{?TP_MODEL_SPEC => lists:flatten(lists:join(?T_LAYER_SEPARATOR, SpecLayers)),
                            ?TP_LR => Lr,
                            ?TP_EPOCHS => Epochs,
                            ?TP_LOSS => LossName,
                            ?TP_INPUT_SHAPE => shape_param(Batch, InputFeatures)}]),
    Warnings = lists:reverse(RevWarnings) ++ LossWarnings ++ OptWarnings ++ RegWarnings ++ LabelWarnings,
    {ok, Params, Warnings}.

check_supported({Idx, Type, Func, Spec}) ->
    Unsupported = lists:member(Type, ?LEGACY_UNSUPPORTED_LAYERS)
        orelse (Type =:= ?L_LAYERNORM andalso has(Spec, ?SPEC_RESIDUAL_SOURCE))
        orelse (Type =:= ?L_MULTIHEADATTENTION andalso Func =:= ?ATTENTION_MASK_CAUSAL),
    case Unsupported of
        true -> fail({unsupported_legacy_layer, Idx, unsupported_name(Type)});
        false when Type =:= ?L_DEFAULT -> fail({invalid_legacy_layer, Idx, "type 0 (Default) is not a concrete layer type"});
        false ->
            case maps:is_key(Type, ?LEGACY_LAYER_NAMES) of
                true -> ok;
                false -> fail({invalid_legacy_layer, Idx, "unknown layer type " ++ integer_to_list(Type)})
            end
    end.

unsupported_name(?L_LAYERNORM) -> "LayerNorm(residual r<k>)";
unsupported_name(?L_MULTIHEADATTENTION) -> "MultiHeadAttention(causal mask)";
unsupported_name(Type) -> layer_name(Type).

layer_name(Type) -> maps:get(Type, ?LEGACY_LAYER_NAMES, "Unknown(" ++ integer_to_list(Type) ++ ")").

%% Input shape defined by the first layer: {flat, F} | {seq, S, D} | {img, H, W, C}
first_input_shape(Idx, Type, Spec) ->
    case has(Spec, ?SPEC_INPUT_SHAPE) of
        true -> shape_from(Idx, int_values(Idx, Spec, ?SPEC_INPUT_SHAPE));
        false ->
            Dims = dims(Spec),
            if
                Type =:= ?L_CONV; Type =:= ?L_POOLING ->
                    case length(Dims) >= 2 of
                        true -> {img, dim(Spec, 0, 1), dim(Spec, 1, 1), dim(Spec, 2, 1)};
                        false -> invalid(Idx, "a first image layer needs HxWxC dims")
                    end;
                Type =:= ?L_SCALING; Type =:= ?L_UNSCALING; Type =:= ?L_BOUNDING;
                Type =:= ?L_ACTIVATION; Type =:= ?L_FLATTEN ->
                    shape_from(Idx, Dims);
                Type =:= ?L_EMBEDDING ->
                    case Dims of
                        [_V, S, _D] -> {flat, S};
                        _ -> invalid(Idx, "Embedding needs VxSxD (vocabulary x sequence x embedding)")
                    end;
                true ->
                    invalid(Idx, "cannot be the first layer without an explicit input shape i<dims> (e.g. i16x8)")
            end
    end.

shape_from(_Idx, [F]) -> {flat, F};
shape_from(_Idx, [S, D]) -> {seq, S, D};
shape_from(_Idx, [H, W, C]) -> {img, H, W, C};
shape_from(Idx, _) -> invalid(Idx, "a layer shape must have 1 to 3 dimensions").

%% Samples arrive flattened row-major; restore the layer shape (channels first for images).
input_layers({flat, _}) -> [];
input_layers({seq, S, D}) -> [layer("reshape", [{"shape", dims_text([S, D])}])];
input_layers({img, H, W, 1}) -> [layer("reshape", [{"shape", dims_text([1, H, W])}])];
input_layers({img, H, W, C}) ->
    [layer("reshape", [{"shape", dims_text([H, W, C])}]), layer("permute", [{"dims", "0x3x1x2"}])].

%%% ------------------------------------------------------------------
%%% Layers
%%% ------------------------------------------------------------------

convert_layer({Idx, Type, Func, Spec}, State = #{shape := Shape, layers := L, warnings := W}) ->
    {NewLayers, NewShape, Warnings} = layer_to_torch(Type, {Idx, Type}, Func, Spec, Shape),
    State#{shape := NewShape, layers := lists:reverse(NewLayers) ++ L, warnings := lists:reverse(Warnings) ++ W}.

%% -> {[TorchLayer], NewShape, [Warning]}
layer_to_torch(?L_SCALING, Ctx = {Idx, _}, Func, Spec, Shape) ->
    W = dims_mismatch(Ctx, Spec, Shape, Idx > 0),
    case Func of
        ?SCALING_NONE -> {[], Shape, W};
        _ ->
            case maps:find(Func, ?SCALING_METHODS) of
                {ok, Method} -> {[layer(?T_SCALING, [{"method", Method}])], Shape, W};
                error -> invalid(Idx, "unknown scaling method code " ++ integer_to_list(Func))
            end
    end;
layer_to_torch(?L_UNSCALING, {Idx, _}, Func, _Spec, Shape) ->
    case Func of
        ?SCALING_NONE -> {[], Shape, []};
        _ ->
            case maps:find(Func, ?UNSCALING_METHODS) of
                {ok, Method} -> {[layer(?T_UNSCALING, [{"method", Method}])], Shape, []};
                error -> invalid(Idx, "unknown unscaling method code " ++ integer_to_list(Func))
            end
    end;
layer_to_torch(?L_BOUNDING, Ctx = {Idx, _}, Func, Spec, Shape) ->
    case Func of
        ?BOUNDING_NONE -> {[], Shape, []};
        ?BOUNDING_BOUNDING ->
            Keys = [{"min", format_number(value(Spec, ?SPEC_LOWER_BOUND, 0))} || has_value(Spec, ?SPEC_LOWER_BOUND)] ++
                   [{"max", format_number(value(Spec, ?SPEC_UPPER_BOUND, 0))} || has_value(Spec, ?SPEC_UPPER_BOUND)],
            case Keys of
                [] -> {[], Shape, [warning(Ctx, "no bounds given (l<min>u<max>) - layer skipped")]};
                _ -> {[layer(?T_BOUNDING, Keys)], Shape, []}
            end;
        _ -> invalid(Idx, "unknown bounding method code " ++ integer_to_list(Func))
    end;
layer_to_torch(?L_ACTIVATION, Ctx, Func, _Spec, Shape) ->
    {Layers, W} = activation(Ctx, Func, Shape),
    {Layers, Shape, W};
layer_to_torch(?L_FLATTEN, _Ctx, _Func, _Spec, Shape = {flat, _}) ->
    {[], Shape, []};
layer_to_torch(?L_FLATTEN, _Ctx, _Func, _Spec, Shape) ->
    {[layer("flatten", [])], {flat, numel(Shape)}, []};
layer_to_torch(Type, Ctx = {Idx, _}, Func, Spec, Shape) when Type =:= ?L_PERCEPTRON; Type =:= ?L_PROBABILISTIC ->
    Neurons = dim(Spec, 0, 0),
    positive_or_invalid(Idx, [Neurons], "needs the number of neurons"),
    {Pre, InFeatures, OutShape} = case Shape of
                                      {img, _, _, _} -> {[layer("flatten", [])], numel(Shape), {flat, Neurons}};
                                      {flat, F} -> {[], F, {flat, Neurons}};
                                      {seq, S, D} -> {[], D, {seq, S, Neurons}}
                                  end,
    Linear = layer("linear", [{"in", integer_to_list(InFeatures)}, {"out", integer_to_list(Neurons)}]),
    {Norm, NormW} = case {has(Spec, ?SPEC_BATCH_NORM), OutShape} of
                        {false, _} -> {[], []};
                        {true, {flat, _}} -> {[layer("batchnorm1d", [{"features", integer_to_list(Neurons)}])], []};
                        {true, _} -> {[], [warning(Ctx, "batch normalization over a sequence is not supported - skipped")]}
                    end,
    {Act, ActW} = case Type of
                      ?L_PERCEPTRON -> activation(Ctx, Func, OutShape);
                      ?L_PROBABILISTIC -> probabilistic_activation(Ctx, Func, Neurons, OutShape)
                  end,
    {Pre ++ [Linear] ++ Norm ++ Act ++ dropout(Ctx, Spec), OutShape, NormW ++ ActW};
layer_to_torch(?L_CONV, Ctx = {Idx, _}, Func, Spec, Shape) ->
    {img, H, W, C} = require_image(Idx, Shape),
    MismatchW = dims_mismatch(Ctx, Spec, Shape, Idx > 0),
    {KH, KW, Filters, KernelW} =
        case int_values(Idx, Spec, ?SPEC_KERNEL) of
            [A, B, Cin, Fs] when Cin =/= C ->
                {A, B, Fs, [warning(Ctx, "kernel channels " ++ integer_to_list(Cin) ++ " differ from the input channels " ++
                                         integer_to_list(C) ++ " - using " ++ integer_to_list(C))]};
            [A, B, _Cin, Fs] -> {A, B, Fs, []};
            [A, B, Fs] -> {A, B, Fs, []};
            _ -> invalid(Idx, "kernel must be k<kh>x<kw>x<cin>x<filters> or k<kh>x<kw>x<filters>")
        end,
    positive_or_invalid(Idx, [KH, KW, Filters], "kernel sizes and filters must be positive"),
    [SH, SW] = pair_value(Idx, Spec, ?SPEC_STRIDE, 1),
    positive_or_invalid(Idx, [SH, SW], "strides must be positive"),
    {[PH, PW], PadW} =
        case has(Spec, ?SPEC_CONV_TYPE) of
            false -> {pair_value(Idx, Spec, ?SPEC_PADDING, 0), []};
            true ->
                case int_value(Idx, Spec, ?SPEC_CONV_TYPE, 0) =:= ?CONV_TYPE_SAME of
                    false -> {[0, 0], []};
                    true when KH rem 2 =:= 0; KW rem 2 =:= 0 ->
                        {[0, 0], [warning(Ctx, "Same convolution needs odd kernels - using Valid")]};
                    true -> {[(KH - 1) div 2, (KW - 1) div 2], []}
                end
        end,
    OutShape = {img, conv_out(Idx, H, KH, SH, PH), conv_out(Idx, W, KW, SW, PW), Filters},
    Conv = layer("conv2d", [{"in", integer_to_list(C)}, {"out", integer_to_list(Filters)}, {"k", pair_text(KH, KW)}] ++
                           [{"stride", pair_text(SH, SW)} || {SH, SW} =/= {1, 1}] ++
                           [{"padding", pair_text(PH, PW)} || {PH, PW} =/= {0, 0}]),
    Norm = [layer("batchnorm2d", [{"features", integer_to_list(Filters)}]) || has(Spec, ?SPEC_BATCH_NORM)],
    {Act, ActW} = activation(Ctx, Func, OutShape),
    {[Conv] ++ Norm ++ Act ++ dropout(Ctx, Spec), OutShape, MismatchW ++ KernelW ++ PadW ++ ActW};
layer_to_torch(?L_POOLING, Ctx = {Idx, _}, Func, Spec, Shape) ->
    {img, H, W, C} = require_image(Idx, Shape),
    MismatchW = dims_mismatch(Ctx, Spec, Shape, Idx > 0),
    Name = case Func of
               ?POOLING_NONE -> none;
               ?POOLING_MAX -> "maxpool2d";
               ?POOLING_AVG -> "avgpool2d";
               ?POOLING_FIRSTTOKEN -> invalid(Idx, "FirstToken pooling applies to SequencePooling only");
               _ -> invalid(Idx, "unknown pooling method code " ++ integer_to_list(Func))
           end,
    case Name of
        none -> {[], Shape, MismatchW}; % pass-through pooling
        _ ->
            [KH, KW] = pair_value(Idx, Spec, ?SPEC_KERNEL, ?DEFAULT_POOL_SIZE),
            positive_or_invalid(Idx, [KH, KW], "pool sizes must be positive"),
            [SH, SW] = case has_value(Spec, ?SPEC_STRIDE) of
                           true -> pair_value(Idx, Spec, ?SPEC_STRIDE, 1);
                           false -> [KH, KW]
                       end,
            positive_or_invalid(Idx, [SH, SW], "strides must be positive"),
            [PH, PW] = pair_value(Idx, Spec, ?SPEC_PADDING, 0),
            case PH >= 0 andalso PW >= 0 andalso PH * 2 =< KH andalso PW * 2 =< KW of
                true -> ok;
                false -> invalid(Idx, "padding must be at most half of the pool size")
            end,
            OutShape = {img, conv_out(Idx, H, KH, SH, PH), conv_out(Idx, W, KW, SW, PW), C},
            Pool = layer(Name, [{"k", pair_text(KH, KW)}] ++
                               [{"stride", pair_text(SH, SW)} || {SH, SW} =/= {KH, KW}] ++
                               [{"padding", pair_text(PH, PW)} || {PH, PW} =/= {0, 0}]),
            {[Pool], OutShape, MismatchW}
    end;
layer_to_torch(Type, Ctx = {Idx, _}, Func, Spec, Shape) when Type =:= ?L_LSTM; Type =:= ?L_RECURRENT ->
    {T, F} = case Shape of
                 {seq, S0, D0} -> {S0, D0};
                 _ -> invalid(Idx, "expects an input of shape TxF (time steps x features), got " ++ shape_text(Shape))
             end,
    Units = dim(Spec, 0, 0),
    positive_or_invalid(Idx, [Units], "needs the number of units"),
    {Out, OutShape} = case has(Spec, ?SPEC_RETURN_SEQUENCE) of
                          true -> {"seq", {seq, T, Units}};
                          false -> {"last", {flat, Units}}
                      end,
    Common = [{"in", integer_to_list(F)}, {"hidden", integer_to_list(Units)}],
    case Type of
        ?L_LSTM ->
            LstmW = [warning(Ctx, "libtorch LSTM cells use tanh - activation code " ++ integer_to_list(Func) ++ " ignored")
                     || Func =/= ?A_TANH],
            {[layer("lstm", Common ++ [{"out", Out}])], OutShape, LstmW};
        ?L_RECURRENT ->
            {Nonlinearity, RnnW} =
                case Func of
                    ?A_TANH -> {"tanh", []};
                    ?A_RELU -> {"relu", []};
                    _ -> {"tanh", [warning(Ctx, "recurrent activation code " ++ integer_to_list(Func) ++
                                                " is not available (tanh|relu) - using tanh")]}
                end,
            {[layer("rnn", Common ++ [{"nonlinearity", Nonlinearity}, {"out", Out}])], OutShape, RnnW}
    end;
layer_to_torch(?L_EMBEDDING, Ctx = {Idx, _}, Func, Spec, Shape) ->
    {V, S, D} = case dims(Spec) of
                    [V0, S0, D0] -> {V0, S0, D0};
                    _ -> invalid(Idx, "Embedding needs VxSxD (vocabulary x sequence x embedding)")
                end,
    case Shape of
        {flat, S} -> ok;
        _ -> invalid(Idx, "expects token ids of shape " ++ integer_to_list(S) ++ ", got " ++ shape_text(Shape))
    end,
    Embedding = layer("embedding", [{"num", integer_to_list(V)}, {"dim", integer_to_list(D)}]),
    case Func of
        ?EMBEDDING_PLAIN -> {[Embedding] ++ dropout(Ctx, Spec), {seq, S, D}, []};
        ?EMBEDDING_POSITIONAL ->
            Positional = layer("positional_encoding", [{"dim", integer_to_list(D)}, {"max_len", integer_to_list(S)}] ++
                                                      [{"dropout", P} || P <- dropout_probability(Ctx, Spec)]),
            {[Embedding, Positional], {seq, S, D},
             [warning(Ctx, "the sqrt(D) scaling of the legacy positional embedding is not applied")]};
        _ -> invalid(Idx, "unknown embedding method code " ++ integer_to_list(Func))
    end;
layer_to_torch(?L_MULTIHEADATTENTION, Ctx = {Idx, _}, Func, Spec, Shape) ->
    {_S, D} = require_sequence(Idx, Shape),
    Heads = heads(Idx, Spec, D),
    case Func of
        ?ATTENTION_MASK_NONE -> ok;
        _ -> invalid(Idx, "unknown attention mask code " ++ integer_to_list(Func))
    end,
    Keys = [{"dim", integer_to_list(D)}, {"heads", integer_to_list(Heads)}] ++
           [{"dropout", P} || P <- dropout_probability(Ctx, Spec)],
    {[layer("multihead_attention", Keys)], Shape, []};
layer_to_torch(?L_LAYERNORM, Ctx = {Idx, _}, Func, _Spec, Shape) ->
    {_S, D} = require_sequence(Idx, Shape),
    Norm = layer("layernorm", [{"shape", integer_to_list(D)}, {"eps", "0.000001"}]),
    case Func of
        ?NORMALIZATION_LAYERNORM -> {[Norm], Shape, []};
        ?NORMALIZATION_RMSNORM ->
            {[Norm], Shape, [warning(Ctx, "RMSNorm is not available in the layer-spec DSL - using layernorm (mean centered)")]};
        _ -> invalid(Idx, "unknown normalization method code " ++ integer_to_list(Func))
    end;
layer_to_torch(?L_SEQUENCEPOOLING, {Idx, _}, Func, _Spec, Shape) ->
    {_S, D} = require_sequence(Idx, Shape),
    Mode = case Func of
               ?POOLING_NONE -> "mean";
               ?POOLING_MAX -> "max";
               ?POOLING_AVG -> "mean";
               ?POOLING_FIRSTTOKEN -> "first";
               _ -> invalid(Idx, "unknown pooling method code " ++ integer_to_list(Func))
           end,
    {[layer("seq_pool", [{"mode", Mode}])], {flat, D}, []};
layer_to_torch(?L_TRANSFORMERENCODER, Ctx = {Idx, _}, Func, Spec, Shape) ->
    {_S, D} = require_sequence(Idx, Shape),
    Heads = heads(Idx, Spec, D),
    FeedForward = int_value(Idx, Spec, ?SPEC_FEED_FORWARD, ?TRANSFORMER_FF_MULTIPLIER * D),
    positive_or_invalid(Idx, [FeedForward], "f<feed forward size> must be positive"),
    Dropout = case dropout_probability(Ctx, Spec) of
                  [P] -> P;
                  [] -> "0"
              end,
    {Activation, ActW} = case Func of
                             ?A_RELU -> {"relu", []};
                             ?A_GELU -> {"gelu", []};
                             ?A_GELU_TANH -> {"gelu", [warning(Ctx, "GELU-Tanh feed-forward activation -> gelu (exact)")]};
                             _ -> {"relu", [warning(Ctx, "feed-forward activation code " ++ integer_to_list(Func) ++
                                                         " is not available (relu|gelu) - using relu")]}
                         end,
    Layer = layer("transformer_encoder", [{"d_model", integer_to_list(D)}, {"nhead", integer_to_list(Heads)},
                                          {"ff", integer_to_list(FeedForward)}, {"layers", "1"}, {"dropout", Dropout},
                                          {"activation", Activation}, {"norm_first", "0"}]),
    {[Layer], Shape, ActW}.

%%% ------------------------------------------------------------------
%%% Activations
%%% ------------------------------------------------------------------

activation(Ctx = {Idx, _}, Code, Shape) ->
    case Code of
        ?A_THRESHOLD ->
            {[layer("hardtanh", [{"min", "0"}, {"max", "1"}])],
             [warning(Ctx, "activation Threshold (step) is not differentiable - using hardtanh(min=0,max=1)")]};
        ?A_SIGN -> {[layer("tanh", [])], [warning(Ctx, "activation Sign is not differentiable - using tanh")]};
        ?A_LOGISTIC -> {[layer("sigmoid", [])], []};
        ?A_TANH -> {[layer("tanh", [])], []};
        ?A_LINEAR -> {[], []};
        ?A_RELU -> {[layer("relu", [])], []};
        ?A_ELU -> {[layer("elu", [])], []};
        ?A_SELU -> {[layer("selu", [])], []};
        ?A_SOFT_PLUS -> {[layer("softplus", [])], []};
        ?A_SOFT_SIGN -> {[layer("softsign", [])], []};
        ?A_HARD_SIGMOID -> {[layer("hardsigmoid", [])], []};
        ?A_GELU -> {[layer("gelu", [])], []};
        ?A_GELU_TANH -> {[layer("gelu", [{"approx", "tanh"}])], []};
        ?A_SILU -> {[layer("silu", [])], []};
        ?A_LEAKYRELU -> {[layer("leaky_relu", [])], []};
        ?A_SOFTMAX -> {[softmax(Shape)], []};
        _ -> invalid(Idx, "unknown activation code " ++ integer_to_list(Code))
    end.

probabilistic_activation(Ctx, Code, Neurons, Shape) ->
    case Code of
        ?P_BINARY -> {[layer("sigmoid", [])], []};
        ?P_LOGISTIC -> {[layer("sigmoid", [])], []};
        ?P_COMPETITIVE ->
            {Layers, W} = probabilistic_softmax(Ctx, Neurons, Shape),
            {Layers, [warning(Ctx, "probabilistic activation Competitive -> softmax") | W]};
        ?P_SOFTMAX -> probabilistic_softmax(Ctx, Neurons, Shape);
        _ ->
            {Layers, W} = activation(Ctx, Code, Shape),
            {Layers, [warning(Ctx, "probabilistic activation code " ++ integer_to_list(Code) ++
                                   " is interpreted as an ActivationFunctionsMap code") | W]}
    end.

probabilistic_softmax(Ctx, Neurons, _Shape) when Neurons =< 1 ->
    {[layer("sigmoid", [])], [warning(Ctx, "softmax over a single output - using sigmoid")]};
probabilistic_softmax(_Ctx, _Neurons, Shape) ->
    {[softmax(Shape)], []}.

%% softmax over the features: dim 1 for (N, F) and (N, C, H, W), dim 2 for (N, S, D)
softmax({seq, _, _}) -> layer("softmax", [{"dim", "2"}]);
softmax(_) -> layer("softmax", [{"dim", "1"}]).

%%% ------------------------------------------------------------------
%%% Loss, optimizer, regularization, labels
%%% ------------------------------------------------------------------

%% -> {LossName, SpecLayers (the output layer may change), Warnings}
loss(Code, Layers, LossArgs) ->
    case Code of
        ?LOSS_MSE -> {"mse", Layers, []};
        ?LOSS_SSE -> {"mse", Layers, [loss_warning("SSE (sum) -> mse (mean): same minimizer, gradients scaled by 1/N")]};
        ?LOSS_NSE -> {"mse", Layers, [loss_warning("NSE (normalized squared error) -> mse")]};
        ?LOSS_WSE -> {"mse", Layers, [loss_warning("WSE (weighted squared error) -> mse (class weights are not applied)")]};
        ?LOSS_MAE -> {"l1", Layers, []};
        ?LOSS_MINKOWSKI ->
            Exponent = case maps:find("minkowski", LossArgs) of
                           {ok, Text} -> number_or_fail(?LEGACY_FIELD_LOSS_ARGS, Text);
                           error -> ?MINKOWSKI_DEFAULT_EXPONENT
                       end,
            Name = if
                       Exponent =< ?MINKOWSKI_L1_BELOW -> "l1";
                       Exponent >= ?MINKOWSKI_L2_ABOVE -> "mse";
                       true -> "smooth_l1"
                   end,
            {Name, Layers, [loss_warning("MinkowskiE (exponent " ++ format_number(Exponent) ++ ") -> " ++ Name)]};
        ?LOSS_CEE -> cross_entropy(Layers, []);
        ?LOSS_CEE3D -> cross_entropy(Layers, [loss_warning("CEE3D (token cross entropy) -> cross entropy over the last dim")]);
        Other -> fail({invalid_field, ?LEGACY_FIELD_LOSS_METHOD, Other})
    end.

%% CEE: OpenNN computed the cross entropy of the output probabilities. On libtorch a
%% softmax output becomes log_softmax + nll (same loss, numerically stable), a sigmoid
%% output uses bce, any other output is treated as logits (cross_entropy adds the softmax).
cross_entropy(Layers, W) ->
    {Init, Last} = lists:split(length(Layers) - 1, Layers),
    case Last of
        ["softmax(" ++ Rest] ->
            {"nll", Init ++ ["log_softmax(" ++ Rest],
             W ++ [loss_warning("CEE with a softmax output -> log_softmax + nll (predictions are log-probabilities)")]};
        ["sigmoid()"] -> {"bce", Layers, W};
        _ -> {"cross_entropy", Layers,
              W ++ [loss_warning("CEE without a softmax / sigmoid output -> cross_entropy over the logits")]}
    end.

loss_warning(Message) -> "loss: " ++ Message.
optimizer_warning(Message) -> "optimizer: " ++ Message.

%% -> {Params, Warnings}
optimizer(Fields) ->
    Code = normalize_optimizer(optional(Fields, ?LEGACY_FIELD_OPTIMIZER, ?OPT_ADAM)),
    Args = parse_key_values(optional(Fields, ?LEGACY_FIELD_OPTIMIZER_ARGS, ""), ?LEGACY_FIELD_OPTIMIZER_ARGS),
    {Name, Base, W0} =
        case Code of
            ?OPT_GD -> {"sgd", #{?TP_BATCH_SIZE => "0"}, []};
            ?OPT_SGD -> {"sgd", #{}, []};
            ?OPT_ADAM -> {"adam", #{}, []};
            ?OPT_CGD -> {"adam", #{}, [optimizer_warning("CGD (conjugate gradient) is not available - using adam")]};
            ?OPT_QUASINEWTON -> {"adam", #{}, [optimizer_warning("QuasiNewton is not available - using adam")]};
            ?OPT_LVM -> {"adam", #{}, [optimizer_warning("LVM (Levenberg-Marquardt) is not available - using adam")]};
            Other -> {"adam", #{}, [optimizer_warning("unknown optimizer code " ++ Other ++ " - using adam")]}
        end,
    {Params, RevW} = lists:foldl(fun(Key, Acc) -> optimizer_arg(Key, maps:get(Key, Args), Name, Code, Acc) end,
                                 {Base, []}, lists:sort(maps:keys(Args))),
    Params1 = case Name =:= "sgd" andalso not maps:is_key(?TP_MOMENTUM, Params) of
                  true -> Params#{?TP_MOMENTUM => "0"}; % legacy (stochastic) gradient descent has no momentum by default
                  false -> Params
              end,
    Params2 = case maps:is_key(beta1, Params1) orelse maps:is_key(beta2, Params1) of
                  false -> Params1;
                  true ->
                      Betas = maps:get(beta1, Params1, ?ADAM_DEFAULT_BETA1) ++ "x" ++ maps:get(beta2, Params1, ?ADAM_DEFAULT_BETA2),
                      (maps:without([beta1, beta2], Params1))#{?TP_BETAS => Betas}
              end,
    {Params2#{?TP_OPTIMIZER => Name}, W0 ++ lists:reverse(RevW)}.

optimizer_arg(Key, Value, Name, Code, {Params, W}) ->
    Numeric = fun() -> number_or_fail(?LEGACY_FIELD_OPTIMIZER_ARGS, Value), Value end,
    case Key of
        "batch_size" when Code =:= ?OPT_GD ->
            {Params, [optimizer_warning("GD trains on the whole batch - batch_size ignored") | W]};
        "batch_size" ->
            case integer_or_fail(?LEGACY_FIELD_OPTIMIZER_ARGS, Value) >= 0 of
                true -> {Params#{?TP_BATCH_SIZE => Value}, W};
                false -> fail({invalid_field, ?LEGACY_FIELD_OPTIMIZER_ARGS, Value})
            end;
        "momentum" when Name =:= "sgd" -> {Params#{?TP_MOMENTUM => Numeric()}, W};
        "nesterov" when Name =:= "sgd" -> {Params#{?TP_NESTEROV => Numeric()}, W};
        "beta1" when Name =:= "adam" -> {Params#{beta1 => Numeric()}, W};
        "beta2" when Name =:= "adam" -> {Params#{beta2 => Numeric()}, W};
        "epsilon" when Name =:= "adam" -> {Params#{?TP_EPS => Numeric()}, W};
        "clip" -> {Params#{?TP_GRAD_CLIP => Numeric()}, W};
        _ -> {Params, [optimizer_warning("argument '" ++ Key ++ "' is not used by " ++ Name ++ " - ignored") | W]}
    end.

%% lossArgs reg=L2 -> weight_decay (reg_weight, default 0.01)
regularization(LossArgs) ->
    case string:lowercase(maps:get("reg", LossArgs, "")) of
        "l2" ->
            Weight = maps:get("reg_weight", LossArgs, ?L2_DEFAULT_REG_WEIGHT),
            number_or_fail(?LEGACY_FIELD_LOSS_ARGS, Weight),
            {#{?TP_WEIGHT_DECAY => Weight}, []};
        "l1" -> {#{}, ["regularization: L1 is not available - ignored"]};
        Empty when Empty =:= ""; Empty =:= "none"; Empty =:= "noregularization" -> {#{}, []};
        Other -> {#{}, ["regularization: unknown method '" ++ Other ++ "' - ignored"]}
    end.

%% Auto association models train on [features] rows (the labels are the inputs).
labels(ModelType, Batch, InputFeatures, OutputCount, LastIdx) ->
    case lists:member(ModelType, ?MODEL_TYPES_AUTOENCODER) of
        true when OutputCount =/= InputFeatures ->
            invalid(LastIdx, "autoencoder output size " ++ integer_to_list(OutputCount) ++ " differs from its input size " ++
                             integer_to_list(InputFeatures));
        true ->
            AecW = ["model: ae_classifier anomaly thresholding (modelArgs) is not available on libtorch - "
                    "predictions are reconstructions" || ModelType =:= ?MODEL_TYPE_AE_CLASSIFIER],
            {#{?TP_LABELS_OFFSET => "0", ?TP_LABELS_SHAPE => shape_param(Batch, InputFeatures)}, AecW};
        false ->
            {#{?TP_LABELS_OFFSET => "default", ?TP_LABELS_SHAPE => shape_param(Batch, OutputCount)}, []}
    end.

%% Federated workers start from identical weights: a seed derived from the federation token.
seed(Fields) ->
    case string:trim(optional(Fields, ?LEGACY_FIELD_DS_TYPE, "0")) of
        "0" -> #{};
        _ -> #{?TP_SEED => integer_to_list(fnv1a(string:trim(optional(Fields, ?LEGACY_FIELD_DS_TOKEN, ""))) band ?SEED_MASK)}
    end.

fnv1a(Text) ->
    lists:foldl(fun(Byte, Hash) -> ((Hash bxor Byte) * ?FNV_PRIME) band 16#FFFFFFFF end,
                ?FNV_OFFSET, binary_to_list(unicode:characters_to_binary(Text))).

batch_size(Fields) ->
    case first_present(Fields, ?LEGACY_FIELD_BATCH_SIZES) of
        undefined -> ?LEGACY_DEFAULT_BATCH_SIZE;
        {Name, Value} ->
            case string:to_integer(string:trim(Value)) of
                {N, []} when is_integer(N), N > 0 -> integer_to_list(N);
                _ -> fail({invalid_field, Name, Value})
            end
    end.

%%% ------------------------------------------------------------------
%%% Layer helpers
%%% ------------------------------------------------------------------

%% layers holding trainable parameters (a model without any cannot be trained)
is_trainable_layer(Layer) ->
    lists:member(lists:takewhile(fun(C) -> C =/= $( end, Layer), ?T_TRAINABLE_LAYERS).

layer(Name, []) -> Name ++ "()";
layer(Name, Keys) -> lists:flatten([Name, "(", lists:join(",", [K ++ "=" ++ V || {K, V} <- Keys]), ")"]).

dropout(Ctx, Spec) -> [layer("dropout", [{"p", P}]) || P <- dropout_probability(Ctx, Spec)].

%% [] | [ProbabilityText]
dropout_probability({Idx, _}, Spec) ->
    case has_value(Spec, ?SPEC_DROPOUT) of
        false -> [];
        true ->
            Percent = value(Spec, ?SPEC_DROPOUT, 0),
            if
                Percent < 0; Percent >= 100 -> invalid(Idx, "dropout percent must be in [0,100)");
                Percent == 0 -> [];
                true -> [format_number(Percent / 100)]
            end
    end.

heads(Idx, Spec, D) ->
    Heads = int_value(Idx, Spec, ?SPEC_HEADS, 1),
    case Heads > 0 andalso D rem Heads =:= 0 of
        true -> Heads;
        false -> invalid(Idx, "h<heads> must divide the embedding dimension " ++ integer_to_list(D))
    end.

require_image(_Idx, Shape = {img, _, _, _}) -> Shape;
require_image(Idx, Shape) -> invalid(Idx, "expects an input of shape HxWxC, got " ++ shape_text(Shape)).

require_sequence(_Idx, {seq, S, D}) -> {S, D};
require_sequence(Idx, Shape) -> invalid(Idx, "expects an input of shape SxD (sequence x embedding), got " ++ shape_text(Shape)).

conv_out(Idx, Size, Kernel, Stride, Padding) ->
    case Padding >= 0 andalso Size + 2 * Padding >= Kernel of
        true -> (Size + 2 * Padding - Kernel) div Stride + 1;
        false -> invalid(Idx, "the kernel does not fit the input (output size is not positive)")
    end.

positive_or_invalid(Idx, Values, Message) ->
    case lists:all(fun(V) -> V > 0 end, Values) of
        true -> ok;
        false -> invalid(Idx, Message)
    end.

%% OpenNN validated declared dims against the previous output (warning, the actual shape wins)
dims_mismatch(_Ctx, _Spec, _Shape, false) -> [];
dims_mismatch(Ctx, Spec, Shape, true) ->
    Dims = dims(Spec),
    case Dims =:= [] orelse has(Spec, ?SPEC_INPUT_SHAPE) orelse Dims =:= shape_dims(Shape) of
        true -> [];
        false ->
            [warning(Ctx, "declared input " ++ dims_text(Dims) ++ " differs from the previous layer output " ++
                          shape_text(Shape) ++ " - using " ++ shape_text(Shape))]
    end.

warning({Idx, Type}, Message) ->
    "layer " ++ integer_to_list(Idx) ++ " (" ++ layer_name(Type) ++ "): " ++ Message.

invalid(Idx, Message) -> fail({invalid_legacy_layer, Idx, Message}).

fail(Reason) -> throw({legacy_error, Reason}).

shape_dims({flat, F}) -> [F];
shape_dims({seq, S, D}) -> [S, D];
shape_dims({img, H, W, C}) -> [H, W, C].

shape_text(Shape) -> dims_text(shape_dims(Shape)).

numel(Shape) -> lists:foldl(fun(D, Acc) -> D * Acc end, 1, shape_dims(Shape)).

dims_text(Dims) -> lists:flatten(lists:join("x", [integer_to_list(D) || D <- Dims])).

pair_text(A, A) -> integer_to_list(A);
pair_text(A, B) -> integer_to_list(A) ++ "x" ++ integer_to_list(B).

shape_param(Batch, Features) -> "[" ++ Batch ++ "," ++ integer_to_list(Features) ++ "]".

%%% ------------------------------------------------------------------
%%% Layer size entry parser (the grammar of the module doc)
%%% ------------------------------------------------------------------

parse_entries([], _Idx, Acc) -> {ok, lists:reverse(Acc)};
parse_entries([Entry | Rest], Idx, Acc) ->
    case parse_layer_spec(Entry) of
        {ok, Spec} -> parse_entries(Rest, Idx + 1, [Spec | Acc]);
        {error, Message} -> {error, {layer_size_entry, Idx, Message}}
    end.

%% tolerate surrounding blanks, brackets and quotes from JSON lists ("[5", "3]")
strip_entry(Text) ->
    Front = lists:dropwhile(fun(C) -> lists:member(C, "[\" \t\r\n") end, Text),
    lists:reverse(lists:dropwhile(fun(C) -> lists:member(C, "]\" \t\r\n") end, lists:reverse(Front))).

is_digit(C) -> C >= $0 andalso C =< $9.

number_start([C | _]) when C >= $0, C =< $9; C =:= $. -> true;
number_start([S, N | _]) when S =:= $-; S =:= $+ -> is_digit(N) orelse N =:= $.;
number_start(_) -> false.

%% [+-]digits[.digits] -> {integer() | float(), Rest}
read_number(Text) ->
    {Sign, S1} = case Text of
                     [$- | R] -> {"-", R};
                     [$+ | R] -> {"", R};
                     _ -> {"", Text}
                 end,
    {Int, S2} = lists:splitwith(fun is_digit/1, S1),
    case S2 of
        [$. | S3] ->
            {Frac, S4} = lists:splitwith(fun is_digit/1, S3),
            case Int ++ Frac of
                [] -> throw({spec_error, "expected a number in '" ++ Text ++ "'"});
                _ -> {list_to_float(Sign ++ zero_if_empty(Int) ++ "." ++ zero_if_empty(Frac)), S4}
            end;
        _ when Int =:= [] -> throw({spec_error, "expected a number in '" ++ Text ++ "'"});
        _ -> {list_to_integer(Sign ++ Int), S2}
    end.

zero_if_empty([]) -> "0";
zero_if_empty(Digits) -> Digits.

read_number_list(Text) ->
    {First, Rest} = read_number(Text),
    read_more_numbers(Rest, [First]).

read_more_numbers([$x | Rest], Acc) ->
    case number_start(Rest) of
        true ->
            {N, Rest2} = read_number(Rest),
            read_more_numbers(Rest2, [N | Acc]);
        false -> throw({spec_error, "expected a number after 'x' in 'x" ++ Rest ++ "'"})
    end;
read_more_numbers(Rest, Acc) -> {lists:reverse(Acc), Rest}.

read_params([], _Text, Params) -> Params;
read_params([Letter | Rest], Text, Params) ->
    case Letter >= $a andalso Letter =< $z andalso Letter =/= $x of
        false -> throw({spec_error, "unexpected character '" ++ [Letter] ++ "' in '" ++ Text ++ "'"});
        true ->
            {Values, Rest2} = case number_start(Rest) of
                                  true -> read_number_list(Rest);
                                  false -> {[], Rest}
                              end,
            case maps:is_key(Letter, Params) of
                true -> throw({spec_error, "parameter '" ++ [Letter] ++ "' given twice in '" ++ Text ++ "'"});
                false -> read_params(Rest2, Text, Params#{Letter => Values})
            end
    end.

to_dim(N, Text) ->
    case integral(N) of
        {ok, D} when D > 0 -> D;
        _ -> throw({spec_error, "layer dimensions must be positive integers in '" ++ Text ++ "'"})
    end.

integral(N) when is_integer(N) -> {ok, N};
integral(N) when is_float(N), N == trunc(N) -> {ok, trunc(N)};
integral(_) -> error.

dims(#{dims := Dims}) -> Dims.
dim(#{dims := Dims}, Idx, _Default) when Idx < length(Dims) -> lists:nth(Idx + 1, Dims);
dim(_Spec, _Idx, Default) -> Default.
has(#{params := Params}, Letter) -> maps:is_key(Letter, Params).
values(#{params := Params}, Letter) -> maps:get(Letter, Params, []).
has_value(Spec, Letter) -> values(Spec, Letter) =/= [].
value(Spec, Letter, Default) ->
    case values(Spec, Letter) of
        [] -> Default;
        [V | _] -> V
    end.

int_values(Idx, Spec, Letter) ->
    [case integral(V) of
         {ok, I} -> I;
         error -> invalid(Idx, "parameter '" ++ [Letter] ++ "' must be an integer")
     end || V <- values(Spec, Letter)].

int_value(Idx, Spec, Letter, Default) ->
    case int_values(Idx, Spec, Letter) of
        [] -> Default;
        [V | _] -> V
    end.

%% "s2" -> [2,2], "s2x1" -> [2,1], missing -> [Default, Default]
pair_value(Idx, Spec, Letter, Default) ->
    case int_values(Idx, Spec, Letter) of
        [] -> [Default, Default];
        [A] -> [A, A];
        [A, B | _] -> [A, B]
    end.

%%% ------------------------------------------------------------------
%%% Field helpers
%%% ------------------------------------------------------------------

%% value of a field (binary, string or atom key); blank values count as missing
lookup(Fields, Name) ->
    lookup_keys(Fields, [list_to_binary(Name), Name, list_to_atom(Name)]).

lookup_keys(_Fields, []) -> undefined;
lookup_keys(Fields, [Key | Keys]) ->
    case maps:find(Key, Fields) of
        {ok, Value} ->
            Text = to_text(Value),
            case string:trim(Text) of
                "" -> lookup_keys(Fields, Keys);
                _ -> Text
            end;
        error -> lookup_keys(Fields, Keys)
    end.

first_present(_Fields, []) -> undefined;
first_present(Fields, [Name | Names]) ->
    case lookup(Fields, Name) of
        undefined -> first_present(Fields, Names);
        Value -> {Name, Value}
    end.

required(Fields, Name) ->
    case lookup(Fields, Name) of
        undefined -> fail({missing_field, Name});
        Value -> Value
    end.

optional(Fields, Name, Default) ->
    case lookup(Fields, Name) of
        undefined -> Default;
        Value -> Value
    end.

required_number(Fields, Name, Kind) ->
    Text = string:trim(required(Fields, Name)),
    Valid = case Kind of
                positive -> number_or_fail(Name, Text) > 0;
                positive_integer -> integer_or_fail(Name, Text) > 0
            end,
    case Valid of
        true -> Text;
        false -> fail({invalid_field, Name, Text})
    end.

%% "0.01", "5", "1e-05", "3.0E+2" -> number (else invalid_field)
number_or_fail(Name, Text0) ->
    Text = string:trim(Text0),
    case re:run(Text, "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$", [{capture, none}]) of
        match ->
            Normalized = normalize_float_text(Text),
            case catch list_to_float(Normalized) of
                F when is_float(F) -> F;
                _ -> fail({invalid_field, Name, Text0})
            end;
        nomatch -> fail({invalid_field, Name, Text0})
    end.

%% list_to_float/1 needs "D.D[eX]"
normalize_float_text(Text) ->
    {Mantissa, Exponent} = case string:split(string:lowercase(Text), "e") of
                               [M, E] -> {M, "e" ++ E};
                               [M] -> {M, ""}
                           end,
    {Sign, Digits} = case Mantissa of
                         [$+ | R] -> {"", R};
                         [$- | R] -> {"-", R};
                         _ -> {"", Mantissa}
                     end,
    Fixed = case string:split(Digits, ".") of
                [I, F] -> zero_if_empty(I) ++ "." ++ zero_if_empty(F);
                [I] -> I ++ ".0"
            end,
    Sign ++ Fixed ++ Exponent.

integer_or_fail(Name, Text0) ->
    case string:to_integer(string:trim(Text0)) of
        {I, []} when is_integer(I) -> I;
        _ -> fail({invalid_field, Name, Text0})
    end.

parse_int_list(Text, Name) ->
    [case string:to_integer(strip_entry(E)) of
         {I, []} when is_integer(I) -> I;
         _ -> fail({invalid_field, Name, Text})
     end || E <- string:split(Text, ",", all)].

%% "key=value,key=value" (',' or ';' separated, keys case-insensitive); tokens without '=' are ignored
parse_key_values(Text, Name) ->
    Tokens = [string:trim(T) || T <- string:lexemes(Text, ",;")],
    lists:foldl(fun(Token, Acc) ->
                        case string:split(Token, "=") of
                            [Key, Value] ->
                                case string:trim(Key) of
                                    "" -> fail({invalid_field, Name, Text});
                                    K -> Acc#{string:lowercase(K) => string:trim(Value)}
                                end;
                            _ -> Acc
                        end
                end, #{}, [T || T <- Tokens, T =/= ""]).

normalize_code(Text) -> string:lowercase(string:trim(Text)).

normalize_loss(Text) ->
    Code = normalize_code(Text),
    maps:get(Code, ?LOSS_NAMES, Code).

normalize_optimizer(Text) ->
    Code = normalize_code(Text),
    maps:get(Code, ?OPT_NAMES, Code).

to_text(V) when is_binary(V) -> unicode:characters_to_list(V);
to_text(null) -> "";
to_text(undefined) -> "";
to_text(V) when is_atom(V) -> atom_to_list(V);
to_text(V) when is_integer(V) -> integer_to_list(V);
to_text(V) when is_float(V) -> format_number(V);
to_text([]) -> "";
to_text(V) when is_list(V) ->
    case io_lib:printable_unicode_list(V) of
        true -> V;
        false -> lists:flatten(lists:join(",", [to_text(E) || E <- V]))
    end;
to_text(V) -> lists:flatten(io_lib:format("~p", [V])).
