%% nerlTensorNIF definitions (libnerltensor_nif.so) - backend independent NerlTensor ops

-define(NERLTENSOR_NIF_LIB, "libnerltensor_nif").
-define(NERLTENSOR_NIF_DEFAULT_PATH, "/usr/local/lib/nerlnet-lib/NErlNet").
-define(NERLTENSOR_NIF_PATH_ENV, "NERLNET_PATH").
-define(NERLTENSOR_NIF_BUILD_DIR_ENV, "NERLNET_BUILD_DIR").
-define(NERLTENSOR_NIF_BUILD_SUFFIX, "/build/release").

%% NerlTensor binary types.
%% Legacy layout  (dims stored as the element type): float, double, int32, int16
%% Compact layout (dims stored as 3 x uint32):        float16, bfloat16, uint8, int8
-define(NERLTENSOR_LEGACY_TYPES, [float, double, int32, int16]).
-define(NERLTENSOR_COMPACT_TYPES, [float16, bfloat16, uint8, int8]).
-define(NERLTENSOR_FLOAT_TYPES, [float, double, float16, bfloat16]).
-define(NERLTENSOR_INT_TYPES, [int32, int16, uint8, int8]).
