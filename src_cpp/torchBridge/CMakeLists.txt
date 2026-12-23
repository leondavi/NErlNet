#****************************************************
# Authors: David Leon
# 29/10/2021
#
# @copyright Copyright (c) 2021 Nerlnet
# *****************************************************/
#
# libtorch workers bridge.
#
# libtorch is located (first match wins):
#   1. -DTorch_DIR=<dir with TorchConfig.cmake>  /  -DTORCH_CMAKE_PREFIX=<same>
#   2. -DTORCH_ROOT=<libtorch root>  or  $TORCH_ROOT
#   3. torch installed in the active Python (pip install torch) - works on macOS arm64
#   4. common locations: /usr/local/lib/libtorch, /opt/libtorch, ~/libtorch,
#      Homebrew's pytorch formula.

project(torchBridge)

# find_package(Torch) honors TORCH_ROOT (<PackageName>_ROOT) as a search prefix.
if(POLICY CMP0144)
    cmake_policy(SET CMP0144 NEW)
endif()

set(_torch_hints "")
if(TORCH_CMAKE_PREFIX)
    list(APPEND _torch_hints "${TORCH_CMAKE_PREFIX}")
endif()
if(NOT TORCH_ROOT AND DEFINED ENV{TORCH_ROOT})
    set(TORCH_ROOT "$ENV{TORCH_ROOT}")
endif()
if(TORCH_ROOT)
    list(APPEND _torch_hints "${TORCH_ROOT}/share/cmake/Torch")
endif()

if(NOT Torch_DIR AND NOT _torch_hints)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        execute_process(
            COMMAND "${Python3_EXECUTABLE}" -c "import torch, os; print(os.path.join(torch.utils.cmake_prefix_path, 'Torch'))"
            OUTPUT_VARIABLE _py_torch_dir
            OUTPUT_STRIP_TRAILING_WHITESPACE
            RESULT_VARIABLE _py_torch_rc
            ERROR_QUIET)
        if(_py_torch_rc EQUAL 0 AND EXISTS "${_py_torch_dir}/TorchConfig.cmake")
            message(STATUS "[NERLNET] Using libtorch from Python torch package: ${_py_torch_dir}")
            list(APPEND _torch_hints "${_py_torch_dir}")
        endif()
    endif()
endif()

list(APPEND _torch_hints
    /usr/local/lib/libtorch/share/cmake/Torch
    /opt/libtorch/share/cmake/Torch
    "$ENV{HOME}/libtorch/share/cmake/Torch"
    /opt/homebrew/opt/pytorch/share/cmake/Torch
    /usr/local/opt/pytorch/share/cmake/Torch)

find_package(Torch CONFIG HINTS ${_torch_hints})
if(NOT Torch_FOUND)
    message(FATAL_ERROR
        "[NERLNET] libtorch not found.\n"
        "  Options:\n"
        "   * ./NerlnetInstall.sh --torch   (writes build/torch_env.sh)\n"
        "   * pip install torch              (in the python3 found by CMake)\n"
        "   * download libtorch from https://pytorch.org and pass -DTORCH_ROOT=<dir>\n")
endif()

# Directory with libtorch's shared libraries -> rpath of the NIF module.
get_filename_component(_torch_cfg_dir "${Torch_DIR}" ABSOLUTE)
get_filename_component(_torch_root "${_torch_cfg_dir}/../../.." ABSOLUTE)
set(NERL_TORCH_LIB_DIR "${_torch_root}/lib")
# Cache entry (not PARENT_SCOPE): the top-level CMakeLists.txt reads it for the NIF rpath.
set(NERL_TORCH_LIB_DIR "${NERL_TORCH_LIB_DIR}" CACHE INTERNAL "libtorch shared library directory")
message(STATUS "[NERLNET] libtorch ${Torch_VERSION} at ${_torch_root}")

# ---------------------------------------------------------------------------
# torchBridgeCore (STATIC): models, layer-spec DSL, training, tensor codec.
# No Erlang dependency - shared by the NIF module and the native tests.
# ---------------------------------------------------------------------------
set(TORCH_CORE_SRC
    "torchDefinitions.h"
    "TorchTensorCodec.h"      "TorchTensorCodec.cpp"
    "TorchModelSpec.h"        "TorchModelSpec.cpp"
    "TorchLayers.h"           "TorchLayers.cpp"
    "TorchModelBuilder.h"     "TorchModelBuilder.cpp"
    "TorchModel.h"            "TorchModel.cpp"
    "TorchTrainConfig.h"      "TorchTrainConfig.cpp"
    "TorchOptim.h"            "TorchOptim.cpp"
    "TorchOptimizersExtra.h"  "TorchOptimizersExtra.cpp"
    "TorchLrScheduler.h"      "TorchLrScheduler.cpp"
    "TorchDevice.h"           "TorchDevice.cpp"
    "NerlWorkerTorch.h"       "NerlWorkerTorch.cpp"
    )

add_library(torchBridgeCore STATIC ${TORCH_CORE_SRC})
target_link_libraries(torchBridgeCore PUBLIC ${TORCH_LIBRARIES} nerltensorCodec common)
target_include_directories(torchBridgeCore PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}" ${TORCH_INCLUDE_DIRS})

# TORCH_CXX_FLAGS (e.g. -D_GLIBCXX_USE_CXX11_ABI=0 on old Linux wheels) must match libtorch.
if(TORCH_CXX_FLAGS)
    separate_arguments(_torch_flags UNIX_COMMAND "${TORCH_CXX_FLAGS}")
    target_compile_options(torchBridgeCore PUBLIC ${_torch_flags})
endif()

# ---------------------------------------------------------------------------
# torchBridge (OBJECT): the NIF layer -> libnerlnet_torch.so (top level CMake)
# ---------------------------------------------------------------------------
set(TORCH_NIF_SRC
    "torchNifUtils.h"
    "torchTensorNIF.h"
    "NerlWorkerTorchNIF.h"
    "torchNIF.h"
    "torchNIF.cpp"
    )

add_library(${PROJECT_NAME} OBJECT ${TORCH_NIF_SRC})
target_link_libraries(${PROJECT_NAME} PUBLIC torchBridgeCore nerl_nif_base)

# ---------------------------------------------------------------------------
# Native tests (not built by default):
#   cmake --build <build> --target torch_bridge_tests && <build>/src_cpp/torchBridge/torch_bridge_tests
# ---------------------------------------------------------------------------
add_executable(torch_bridge_tests EXCLUDE_FROM_ALL "tests/torch_bridge_tests.cpp")
target_link_libraries(torch_bridge_tests PRIVATE torchBridgeCore)
if(NERL_TORCH_LIB_DIR)
    set_target_properties(torch_bridge_tests PROPERTIES BUILD_RPATH "${NERL_TORCH_LIB_DIR}")
endif()
