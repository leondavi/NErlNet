%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlLegacyModel definitions - legacy (OpenNN style) worker definition
%%% codes and the libtorch layer-spec vocabulary they are converted to.
%%% The codes mirror src_py/autogen/JsonElementWorkerDefinitions.py (legacy
%%% conversion vocabulary) and src_py/autogen/legacy_worker_converter.py.
%%%-------------------------------------------------------------------

%% ---- worker definition fields (keys of a model_sha entry) ----
-define(LEGACY_FIELD_MODEL_TYPE, "modelType").
-define(LEGACY_FIELD_MODEL_ARGS, "modelArgs").
-define(LEGACY_FIELD_LAYER_SIZES, "layersSizes").
-define(LEGACY_FIELD_LAYER_TYPES, "layerTypesList").
-define(LEGACY_FIELD_LAYERS_FUNCTIONS, "layers_functions").
-define(LEGACY_FIELD_LOSS_METHOD, "lossMethod").
-define(LEGACY_FIELD_LOSS_ARGS, "lossArgs").
-define(LEGACY_FIELD_LR, "lr").
-define(LEGACY_FIELD_EPOCHS, "epochs").
-define(LEGACY_FIELD_OPTIMIZER, "optimizer").
-define(LEGACY_FIELD_OPTIMIZER_ARGS, "optimizerArgs").
-define(LEGACY_FIELD_DS_TYPE, "distributedSystemType").
-define(LEGACY_FIELD_DS_TOKEN, "distributedSystemToken").
%% Nerlnet batch size (nerlnetSettings.batchSize of the distributed config), optional
-define(LEGACY_FIELD_BATCH_SIZES, ["batchSize", "batch_size_nerlnet", "nerlnet_batch_size"]).
-define(LEGACY_DEFAULT_BATCH_SIZE, "1").

%% ---- layer types (LayerTypeMap) ----
-define(L_DEFAULT, 0).
-define(L_SCALING, 1).
-define(L_CONV, 2).
-define(L_PERCEPTRON, 3).
-define(L_POOLING, 4).
-define(L_PROBABILISTIC, 5).
-define(L_LSTM, 6).
-define(L_RECURRENT, 7).
-define(L_UNSCALING, 8).
-define(L_FLATTEN, 9).
-define(L_BOUNDING, 10).
-define(L_ACTIVATION, 11).
-define(L_EMBEDDING, 12).
-define(L_MULTIHEADATTENTION, 13).
-define(L_LAYERNORM, 14).
-define(L_SEQUENCEPOOLING, 15).
-define(L_ADDITION, 16).
-define(L_TRANSFORMERENCODER, 17).
-define(L_GROUPEDQUERYATTENTION, 18).
-define(L_UPSAMPLING, 19).
-define(L_CONCATENATION, 20).

-define(LEGACY_LAYER_NAMES,
        #{0 => "Default", 1 => "Scaling", 2 => "Conv", 3 => "Perceptron", 4 => "Pooling",
          5 => "Probabilistic", 6 => "LSTM", 7 => "Recurrent", 8 => "Unscaling", 9 => "Flatten",
          10 => "Bounding", 11 => "Activation", 12 => "Embedding", 13 => "MultiHeadAttention",
          14 => "LayerNorm", 15 => "SequencePooling", 16 => "Addition", 17 => "TransformerEncoder",
          18 => "GroupedQueryAttention", 19 => "Upsampling", 20 => "Concatenation"}).

%% layers the libtorch layer-spec DSL (a sequential model) cannot express
-define(LEGACY_UNSUPPORTED_LAYERS, [?L_ADDITION, ?L_GROUPEDQUERYATTENTION, ?L_UPSAMPLING, ?L_CONCATENATION]).

%% ---- ActivationFunctionsMap ----
-define(A_THRESHOLD, 1).
-define(A_SIGN, 2).
-define(A_LOGISTIC, 3).
-define(A_TANH, 4).
-define(A_LINEAR, 5).
-define(A_RELU, 6).
-define(A_ELU, 7).
-define(A_SELU, 8).
-define(A_SOFT_PLUS, 9).
-define(A_SOFT_SIGN, 10).
-define(A_HARD_SIGMOID, 11).
-define(A_GELU, 12).
-define(A_GELU_TANH, 13).
-define(A_SILU, 14).
-define(A_LEAKYRELU, 15).
-define(A_SOFTMAX, 16).

%% ---- ProbabilisticActivationFunctionMap ----
-define(P_BINARY, 1).
-define(P_LOGISTIC, 2).
-define(P_COMPETITIVE, 3).
-define(P_SOFTMAX, 4).

%% ---- Scaling / Unscaling / Pooling / Bounding / Embedding / AttentionMask / Normalization ----
-define(SCALING_NONE, 1).
-define(SCALING_METHODS, #{2 => "minmax", 3 => "meanstd", 4 => "std", 5 => "log", 6 => "image_minmax"}).
-define(UNSCALING_METHODS, #{2 => "minmax", 3 => "meanstd", 4 => "std", 5 => "log"}).
-define(POOLING_NONE, 1).
-define(POOLING_MAX, 2).
-define(POOLING_AVG, 3).
-define(POOLING_FIRSTTOKEN, 4).
-define(BOUNDING_NONE, 1).
-define(BOUNDING_BOUNDING, 2).
-define(EMBEDDING_PLAIN, 1).
-define(EMBEDDING_POSITIONAL, 2).
-define(ATTENTION_MASK_NONE, 1).
-define(ATTENTION_MASK_CAUSAL, 2).
-define(NORMALIZATION_LAYERNORM, 1).
-define(NORMALIZATION_RMSNORM, 2).

%% ---- ModelTypeMapping (auto association models train on [features] rows) ----
-define(MODEL_TYPES_AUTOENCODER, ["7", "8", "9"]).
-define(MODEL_TYPE_AE_CLASSIFIER, "9").

%% ---- OptimizerTypeMapping ----
-define(OPT_GD, "0").
-define(OPT_CGD, "1").
-define(OPT_SGD, "2").
-define(OPT_QUASINEWTON, "3").
-define(OPT_LVM, "4").
-define(OPT_ADAM, "5").
-define(OPT_NAMES, #{"gd" => "0", "cgd" => "1", "sgd" => "2", "quasineuton" => "3", "quasinewton" => "3",
                     "lvm" => "4", "adam" => "5"}).

%% ---- LossMethodMapping ----
-define(LOSS_SSE, "1").
-define(LOSS_MSE, "2").
-define(LOSS_NSE, "3").
-define(LOSS_MINKOWSKI, "4").
-define(LOSS_WSE, "5").
-define(LOSS_CEE, "6").
-define(LOSS_MAE, "7").
-define(LOSS_CEE3D, "8").
-define(LOSS_NAMES, #{"sse" => "1", "mse" => "2", "nse" => "3", "minkowskie" => "4", "wse" => "5",
                      "cee" => "6", "mae" => "7", "cee3d" => "8"}).
-define(MINKOWSKI_DEFAULT_EXPONENT, 1.5).
-define(MINKOWSKI_L1_BELOW, 1.25).
-define(MINKOWSKI_L2_ABOVE, 1.75).
-define(L2_DEFAULT_REG_WEIGHT, "0.01").

%% ---- layer size entry letters ([dims]{param}) ----
-define(SPEC_KERNEL, $k).
-define(SPEC_STRIDE, $s).
-define(SPEC_PADDING, $p).
-define(SPEC_CONV_TYPE, $t).          % 1 Same, 0 Valid
-define(SPEC_BATCH_NORM, $b).
-define(SPEC_DROPOUT, $d).            % percent
-define(SPEC_HEADS, $h).
-define(SPEC_KV_HEADS, $g).
-define(SPEC_FEED_FORWARD, $f).
-define(SPEC_RESIDUAL_SOURCE, $r).
-define(SPEC_RETURN_SEQUENCE, $q).
-define(SPEC_UPPER_BOUND, $u).
-define(SPEC_LOWER_BOUND, $l).
-define(SPEC_INPUT_SHAPE, $i).
-define(CONV_TYPE_SAME, 1).
-define(DEFAULT_POOL_SIZE, 2).
-define(TRANSFORMER_FF_MULTIPLIER, 4).

%% ---- libtorch layer-spec names used by the conversion (src_cpp/torchBridge/Readme.md) ----
-define(T_SCALING, "scaling").        % scaling(method=minmax|meanstd|std|log|image_minmax)
-define(T_UNSCALING, "unscaling").    % unscaling(method=minmax|meanstd|std|log)
-define(T_BOUNDING, "bounding").      % bounding(min=..,max=..) (clamp, bounds optional)
-define(T_LAYER_SEPARATOR, "; ").
-define(T_TRAINABLE_LAYERS, ["linear", "conv2d", "batchnorm1d", "batchnorm2d", "layernorm", "embedding", "lstm", "rnn",
                             "multihead_attention", "transformer_encoder"]).

%% ---- train params produced (src_cpp/torchBridge/torchDefinitions.h) ----
-define(TP_MODEL_SPEC, "model_spec").
-define(TP_LR, "lr").
-define(TP_EPOCHS, "epochs").
-define(TP_OPTIMIZER, "optimizer").
-define(TP_LOSS, "loss").
-define(TP_INPUT_SHAPE, "input_tensor_shape").
-define(TP_LABELS_SHAPE, "labels_shape").
-define(TP_LABELS_OFFSET, "labels_offset").
-define(TP_MOMENTUM, "momentum").
-define(TP_WEIGHT_DECAY, "weight_decay").
-define(TP_EPS, "eps").
-define(TP_BETAS, "betas").
-define(TP_NESTEROV, "nesterov").
-define(TP_GRAD_CLIP, "grad_clip").
-define(TP_BATCH_SIZE, "batch_size").
-define(TP_SEED, "seed").
-define(ADAM_DEFAULT_BETA1, "0.9").
-define(ADAM_DEFAULT_BETA2, "0.999").

%% FNV-1a (32 bit): deterministic seed of a federation token (same in the Python converter)
-define(FNV_OFFSET, 2166136261).
-define(FNV_PRIME, 16777619).
-define(SEED_MASK, 16#7FFFFFFF).
