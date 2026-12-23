%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlOnnxNIF definitions - ONNX Runtime workers (libnerlnet_onnx.so).
%%% See src_cpp/onnxBridge/README.md.
%%%-------------------------------------------------------------------
-ifndef(NERL_ONNX_DEFS_HRL).
-define(NERL_ONNX_DEFS_HRL, true).

%% ---- native library ----
-define(NERLONNX_LIB, "libnerlnet_onnx").
-define(NERLONNX_LIB_ENV, "NERLONNX_LIB").                  % overrides the library name
-define(NERLONNX_PATH_ENV, "NERLNET_PATH").                 % overrides ?NERLONNX_DEFAULT_PATH (e.g. a git checkout)
-define(NERLONNX_BUILD_DIR_ENV, "NERLNET_BUILD_DIR").       % overrides <NERLNET_PATH>/build/release
-define(NERLONNX_BUILD_TYPE_ENV, "NERL_BUILD_TYPE").        % overrides the "/build/release" suffix
-define(NERLONNX_DEFAULT_PATH, "/usr/local/lib/nerlnet-lib/NErlNet").
-define(NERLONNX_BUILD_SUFFIX, "/build/release").

%% ---- DC model entry (infraType "onnx" | "3") ----
-define(ONNX_INFRA_TYPE_STR, "onnx").
-define(ONNX_INFRA_TYPE_CODE_STR, "3").
-define(ONNX_PATH_FIELD_STR_BIN, <<"onnx_path">>).                       % -> train param "model_path"
-define(ONNX_FP16_PATH_FIELD_STR_BIN, <<"onnx_fp16_path">>).             % -> train param "model_fp16_path"
-define(ONNX_CHECKSUM_FIELD_STR_BIN, <<"onnx_checksum">>).
-define(ONNX_TRAINING_ARTIFACTS_FIELD_STR_BIN, <<"onnx_training_artifacts">>).
%% onnx_training_artifacts keys, passed to the NIF as train params of the same name
-define(ONNX_TRAINING_ARTIFACT_KEYS, ["training_model", "eval_model", "optimizer_model", "checkpoint"]).
-define(ONNX_MODEL_PATH_TRAIN_PARAM, "model_path").
-define(ONNX_FP16_PATH_TRAIN_PARAM, "model_fp16_path").

%% ---- NerlTensor types accepted by the ONNX NIFs ----
%% Legacy layout (dims as the element type) + compact quantized layout (dims as uint32).
-define(ONNX_BINARY_FLOAT_TYPES, [float, double, float16, bfloat16]).
-define(ONNX_BINARY_INT_TYPES, [int32, int16, uint8, int8]).
-define(ONNX_LIST_TYPES, [erl_float, erl_int]).
-define(ONNX_WEIGHTS_TYPE, float).                          % get_weights_nif/1 always returns float
-define(ONNX_NUMOF_DIMS, 3).

%% ---- NIF results ----
%% Atom tagging train / predict results (same as NERLNIF_ATOM_STR in common_definitions.h).
-define(ONNX_NIF_RESULT_TAG, nerlnif).
%% Failures reach the worker state machine like the torch bridge reports them:
%%   predict -> {predictRes, error, error, 0.0, BatchId, Source}
%%   train   -> {loss, nan, 0.0, BatchId, Source}            (counted in nan_loss_count)
-define(ONNX_PREDICT_ERROR, error).
-define(ONNX_TRAIN_ERROR_LOSS, nan).
-define(ONNX_ERROR_TIME_US, 0.0).
%% Reply of train_nif/3 for inference-only workers (exact binary).
-define(ONNX_INFERENCE_ONLY_MSG,
        <<"onnx worker is inference-only: provide onnx_training_artifacts with an ORT training build or use infraType torch">>).

%% ---- negotiators ----
-define(ONNX_TRAIN_NEGOTIATOR_KEY, nerlnif_train_negotiator_pid).
-define(ONNX_PREDICT_NEGOTIATOR_KEY, nerlnif_predict_negotiator_pid).
-define(ONNX_STOP_TRAIN_MSG, {nerlnif_stop_train}).
-define(ONNX_STOP_PREDICT_MSG, {nerlnif_stop_predict}).

-endif.
