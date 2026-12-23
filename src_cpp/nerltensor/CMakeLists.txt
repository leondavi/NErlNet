#****************************************************
# NerlTensor codec + nerlTensorNIF (libnerltensor_nif.so)
#
#   nerltensorCodec   STATIC: types, layouts, FP16/BF16 quantization,
#                     encode/decode/convert/sum/scale and federated learning
#                     ops: weighted sum, axpby, element-wise maps, L2 norm,
#                     Krum distances, median / trimmed mean, gaussian noise,
#                     per-chunk int8 quantization (no Erlang deps)
#                     + update compression codecs (stochastic / delta int8,
#                     top-k / rand-k, error feedback) and the streaming
#                     weighted sum accumulator (NerlTensorCompression)
#   nerlTensorNIF     OBJECT: Erlang module nerlTensorNIF
#   nerltensor_tests  native unit tests
#   nerltensor_bench  codec throughput benchmark (bench/codec_bench.cpp)
# *****************************************************/

project(nerltensor)

add_library(nerltensorCodec STATIC "NerlTensorCodec.h" "NerlTensorCodec.cpp"
                                   "NerlTensorCompression.h" "NerlTensorCompression.cpp")
target_include_directories(nerltensorCodec PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")

add_library(nerlTensorNIF OBJECT "NerlTensorNIF.cpp")
target_link_libraries(nerlTensorNIF PUBLIC nerltensorCodec nerl_nif_base)

add_executable(nerltensor_tests EXCLUDE_FROM_ALL "tests/nerltensor_tests.cpp")
target_link_libraries(nerltensor_tests PRIVATE nerltensorCodec)

add_executable(nerltensor_bench EXCLUDE_FROM_ALL "bench/codec_bench.cpp")
target_link_libraries(nerltensor_bench PRIVATE nerltensorCodec)
