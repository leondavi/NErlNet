#****************************************************
# Authors: David Leon
#
# @copyright Copyright (c) 2021 Nerlnet
# *****************************************************/
#
# ONNX Runtime workers bridge (libnerlnet_onnx.so, Erlang module nerlOnnxNIF).
#
# ONNX Runtime is located (first match wins):
#   1. -DONNXRUNTIME_ROOT=<dir>  or  $ONNXRUNTIME_ROOT
#   2. build/onnx_env.sh written by ./NerlnetInstall.sh --onnx
#   3. Homebrew (brew install onnxruntime), /usr/local, /usr, /opt/onnxruntime
# Both layouts are supported:
#   <root>/include/onnxruntime/onnxruntime_cxx_api.h   (Homebrew, CMake installs, distro packages)
#   <root>/include/onnxruntime_cxx_api.h               (official release tarballs)
#   <root>/lib/libonnxruntime.{so,dylib}
#
# The Training API is compiled in when the package ships
# onnxruntime_training_cxx_api.h (official onnxruntime-training-* builds);
# -DNERLONNX_TRAINING=ON|OFF overrides the detection (default AUTO).

project(onnxBridge)

set(NERLONNX_TRAINING AUTO CACHE STRING "Compile the ONNX Runtime Training API support (AUTO|ON|OFF)")
set_property(CACHE NERLONNX_TRAINING PROPERTY STRINGS AUTO ON OFF)

# ---------------------------------------------------------------------------
# Locate ONNX Runtime
# ---------------------------------------------------------------------------
set(_ort_roots "")
if(ONNXRUNTIME_ROOT)
    list(APPEND _ort_roots "${ONNXRUNTIME_ROOT}")
elseif(DEFINED ENV{ONNXRUNTIME_ROOT} AND NOT "$ENV{ONNXRUNTIME_ROOT}" STREQUAL "")
    list(APPEND _ort_roots "$ENV{ONNXRUNTIME_ROOT}")
else()
    set(_ort_env_file "${CMAKE_SOURCE_DIR}/build/onnx_env.sh")
    if(EXISTS "${_ort_env_file}")
        file(STRINGS "${_ort_env_file}" _ort_env_line REGEX "^export ONNXRUNTIME_ROOT=")
        if(_ort_env_line)
            string(REGEX REPLACE "^export ONNXRUNTIME_ROOT=\"?([^\"]*)\"?$" "\\1" _ort_env_root "${_ort_env_line}")
            message(STATUS "[NERLNET] ONNX Runtime from build/onnx_env.sh: ${_ort_env_root}")
            list(APPEND _ort_roots "${_ort_env_root}")
        endif()
    endif()
    list(APPEND _ort_roots
        /opt/homebrew/opt/onnxruntime
        /usr/local/opt/onnxruntime
        /opt/onnxruntime
        /usr/local
        /usr)
endif()

set(NERL_ORT_INCLUDE_DIR "")
set(NERL_ORT_LIBRARY "")
foreach(_root IN LISTS _ort_roots)
    foreach(_inc "${_root}/include/onnxruntime" "${_root}/include")
        if(EXISTS "${_inc}/onnxruntime_cxx_api.h")
            find_library(_ort_lib_candidate NAMES onnxruntime PATHS "${_root}/lib" "${_root}/lib64" NO_DEFAULT_PATH)
            if(_ort_lib_candidate)
                set(NERL_ORT_INCLUDE_DIR "${_inc}")
                set(NERL_ORT_LIBRARY "${_ort_lib_candidate}")
                set(NERL_ORT_ROOT "${_root}")
            endif()
            unset(_ort_lib_candidate CACHE)
            break()
        endif()
    endforeach()
    if(NERL_ORT_LIBRARY)
        break()
    endif()
endforeach()

if(NOT NERL_ORT_LIBRARY)
    message(FATAL_ERROR
        "[NERLNET] ONNX Runtime not found (searched: ${_ort_roots}).\n"
        "  Options:\n"
        "   * ./NerlnetInstall.sh --onnx               (downloads the official build, writes build/onnx_env.sh)\n"
        "   * ./NerlnetInstall.sh --onnx-from-brew     (macOS: brew install onnxruntime)\n"
        "   * pass -DONNXRUNTIME_ROOT=<dir> (or export ONNXRUNTIME_ROOT) pointing to a directory with\n"
        "     include/onnxruntime_cxx_api.h (or include/onnxruntime/...) and lib/libonnxruntime.*\n"
        "   * build without ONNX workers: -DNERLONNX=OFF\n")
endif()

get_filename_component(_ort_lib_real "${NERL_ORT_LIBRARY}" REALPATH)
get_filename_component(_ort_lib_dir "${NERL_ORT_LIBRARY}" DIRECTORY)
# Runtime search path of the NIF module (top level CMakeLists.txt), like libtorch's.
set(NERL_ONNX_LIB_DIR "${_ort_lib_dir}" CACHE INTERNAL "ONNX Runtime library directory (rpath of libnerlnet_onnx.so)")

set(_ort_training_header "${NERL_ORT_INCLUDE_DIR}/onnxruntime_training_cxx_api.h")
if(NERLONNX_TRAINING STREQUAL "ON")
    if(NOT EXISTS "${_ort_training_header}")
        message(FATAL_ERROR "[NERLNET] -DNERLONNX_TRAINING=ON but ${_ort_training_header} does not exist "
                            "(install a training build: ./NerlnetInstall.sh --onnx --onnx-training)")
    endif()
    set(_ort_training 1)
elseif(NERLONNX_TRAINING STREQUAL "OFF")
    set(_ort_training 0)
elseif(EXISTS "${_ort_training_header}")
    set(_ort_training 1)
else()
    set(_ort_training 0)
endif()

message(STATUS "[NERLNET] ONNX Runtime: ${_ort_lib_real}")
message(STATUS "[NERLNET] ONNX Runtime headers: ${NERL_ORT_INCLUDE_DIR} (training API: ${_ort_training})")

add_library(nerl_onnxruntime INTERFACE)
target_include_directories(nerl_onnxruntime SYSTEM INTERFACE "${NERL_ORT_INCLUDE_DIR}")
target_link_libraries(nerl_onnxruntime INTERFACE "${NERL_ORT_LIBRARY}")
target_compile_definitions(nerl_onnxruntime INTERFACE NERL_ONNX_TRAINING=${_ort_training})

set(_onnx_warnings -Wall -Wextra -Wpedantic -Wshadow -Wno-unused-parameter)

# ---------------------------------------------------------------------------
# onnxBridgeCore (STATIC): sessions, training, model reader, tensor codec.
# No Erlang dependency - shared by the NIF module and the native tests.
# ---------------------------------------------------------------------------
set(ONNX_CORE_SRC
    "onnxDefinitions.h"
    "OnnxTrainConfig.h"        "OnnxTrainConfig.cpp"
    "OnnxModelProto.h"         "OnnxModelProto.cpp"
    "OnnxTensorCodec.h"        "OnnxTensorCodec.cpp"
    "OnnxRuntimeEnv.h"         "OnnxRuntimeEnv.cpp"
    "OnnxExecutionProvider.h"  "OnnxExecutionProvider.cpp"
    "OnnxSession.h"            "OnnxSession.cpp"
    "OnnxTrainer.h"            "OnnxTrainer.cpp"          "onnxTrainingApi.h"
    "OnnxTempDir.h"            "OnnxTempDir.cpp"
    "NerlWorkerOnnx.h"         "NerlWorkerOnnx.cpp"
    )

add_library(onnxBridgeCore STATIC ${ONNX_CORE_SRC})
target_link_libraries(onnxBridgeCore PUBLIC nerl_onnxruntime nerltensorCodec common)
target_include_directories(onnxBridgeCore PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_compile_options(onnxBridgeCore PRIVATE ${_onnx_warnings})

# ---------------------------------------------------------------------------
# onnxBridge (OBJECT): the NIF layer -> libnerlnet_onnx.so (top level CMake)
# ---------------------------------------------------------------------------
set(ONNX_NIF_SRC
    "onnxNifUtils.h"
    "NerlWorkerOnnxNIF.h"
    "onnxNIF.h"
    "onnxNIF.cpp"
    )

add_library(${PROJECT_NAME} OBJECT ${ONNX_NIF_SRC})
target_link_libraries(${PROJECT_NAME} PUBLIC onnxBridgeCore nerl_nif_base)
target_compile_options(${PROJECT_NAME} PRIVATE -Wall -Wextra -Wno-unused-parameter -Wno-missing-field-initializers)

# ---------------------------------------------------------------------------
# Native tests (not built by default):
#   cmake --build <build> --target onnx_bridge_tests && <build>/src_cpp/onnxBridge/onnx_bridge_tests
# ---------------------------------------------------------------------------
add_executable(onnx_bridge_tests EXCLUDE_FROM_ALL "tests/onnx_bridge_tests.cpp")
target_link_libraries(onnx_bridge_tests PRIVATE onnxBridgeCore)
target_compile_options(onnx_bridge_tests PRIVATE ${_onnx_warnings})
target_compile_definitions(onnx_bridge_tests PRIVATE NERL_ONNX_TEST_ASSETS="${CMAKE_CURRENT_SOURCE_DIR}/tests/assets")
set_target_properties(onnx_bridge_tests PROPERTIES BUILD_RPATH "${_ort_lib_dir}")
