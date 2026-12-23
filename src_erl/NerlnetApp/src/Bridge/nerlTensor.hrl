-define (LIST_GROUP_NERLTENSOR_TYPE, [erl_float, erl_int]).
%% Binary NerlTensor types (see src_cpp/nerltensor/NerlTensorCodec.h)
%% legacy layout (dims stored as the element type): float, double, int32, int16
%% compact layout (dims stored as 3 x uint32):      float16, bfloat16, uint8, int8 (quantized wire formats)
-define (LIST_BINARY_INT_NERLTENSOR_TYPE, [int32, int16, uint8, int8]).
-define (LIST_BINARY_FLOAT_NERLTENSOR_TYPE, [float, double, float16, bfloat16]).

-define(NUMOF_DIMS,3).
% nif return timeouts
-define(PREDICT_TIMEOUT,6000000). % 600 seconds limit for prediction results
-define(TRAIN_TIMEOUT,6000000). % 600 seconds limit for training results

%% Nerlnet installation / build directory (native libraries: nerlTorchNIF, nerlTensorNIF, ...)
-define(NERLNET_PATH,"/usr/local/lib/nerlnet-lib/NErlNet").
-define(NERLNET_PATH_ENV,"NERLNET_PATH").           % overrides ?NERLNET_PATH (e.g. a git checkout)
-define(NERLNET_BUILD_DIR_ENV,"NERLNET_BUILD_DIR").  % overrides the whole build directory
-define(BUILD_TYPE_DEBUG,"debug").
-define(BUILD_TYPE_RELEASE,"/build/release").


% -define(LOG_HEADER, atom_to_list(?MODULE) ++ "/" ++ atom_to_list(?FUNCTION_NAME) ++ "@" ++ integer_to_list(?LINE) ++ ": " ).

% bytes_str: list of chars in Erlang and std::string in NIF
% float32/double: list of floats in Erlang
% int32: list of integers in Erlang

-define(nerlTensorAsList(_nerlTensor), [#_nerlTensor.x,#_nerlTensor.y,#_nerlTensor.z]++#_nerlTensor.data).

-define(NERL_TYPES,
        [{Key, erl_int} || Key <- ?LIST_BINARY_INT_NERLTENSOR_TYPE] ++
        [{Key, erl_float} || Key <- ?LIST_BINARY_FLOAT_NERLTENSOR_TYPE]).
