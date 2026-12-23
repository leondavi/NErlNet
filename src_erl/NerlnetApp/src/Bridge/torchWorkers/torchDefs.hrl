%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% nerlTorchNIF definitions - libtorch workers (libnerlnet_torch.so).
%%% See src_cpp/torchBridge/Readme.md.
%%%-------------------------------------------------------------------

-include("../nerlTensor.hrl").

%% ---- native library ----
-define(NERLTORCH_LIB, "libnerlnet_torch").
-define(NERLTORCH_LIB_ENV, "NERLTORCH_LIB").                % overrides the library name
-define(NERLTORCH_PATH_ENV, "NERLNET_PATH").                % overrides ?NERLNET_PATH (e.g. a git checkout)
-define(NERLTORCH_BUILD_DIR_ENV, "NERLNET_BUILD_DIR").      % overrides <NERLNET_PATH>/build/release
-define(NERLTORCH_BUILD_TYPE_ENV, "NERL_BUILD_TYPE").       % overrides the "/build/release" suffix

%% DC model entry field: torch layer-spec model (src_cpp/torchBridge/Readme.md), an
%% alternative to a TorchScript file (pt_path). Passed to the NIF as train param "model_spec".
-define(TORCH_MODEL_SPEC_FIELD_STR_BIN, <<"torch_model_spec">>).
-define(TORCH_MODEL_SPEC_TRAIN_PARAM, "model_spec").

%% ---- NerlTensor types accepted by the torch NIFs ----
%% Legacy layout (dims as the element type) + compact quantized layout (dims as uint32).
-define(TORCH_BINARY_FLOAT_TYPES, [float, double, float16, bfloat16]).
-define(TORCH_BINARY_INT_TYPES, [int32, int16, uint8, int8]).
-define(TORCH_WEIGHTS_TYPE, float).                         % get_weights_nif/1 always returns float

%% ---- NIF results ----
%% Atom tagging train / predict results (same as NERLNIF_ATOM_STR in common_definitions.h).
-define(TORCH_NIF_RESULT_TAG, nerlnif).
%% A failed prediction is reported to the worker as {predictRes, ?TORCH_PREDICT_ERROR, ?TORCH_PREDICT_ERROR, 0.0, BatchId, Source}
%% so its state machine never waits forever; the error itself is logged.
-define(TORCH_PREDICT_ERROR, error).
%% A failed training step is reported as a nan loss (counted in nan_loss_count) and logged.
-define(TORCH_TRAIN_ERROR_LOSS, nan).
-define(TORCH_ERROR_TIME_US, 0.0).
