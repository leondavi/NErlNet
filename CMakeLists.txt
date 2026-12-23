#****************************************************
# Authors: David Leon
# 29/10/2021
#
# @copyright Copyright (c) 2021 Nerlnet
# *****************************************************/
#
# Nerlnet native (NIF) libraries.
#
# Produces Erlang-loadable NIF modules in the build directory:
#   libnerlnet_torch.so  - libtorch workers        (target nerlnet_torch, -DNERLTORCH=ON)
#   libnerlnet_onnx.so   - ONNX Runtime workers    (target nerlnet_onnx,  -DNERLONNX=ON)
#   libsource_nif.so     - source data/sensor NIF  (target source_nif)
#   libnerltensor_nif.so - NerlTensor ops + quantization, any backend (target nerltensor_nif)
#
# NIF modules are always suffixed ".so" (erlang:load_nif/2 appends ".so" on every
# Unix, including macOS), and on macOS they are linked with
# "-undefined dynamic_lookup" so the enif_* symbols resolve from the running BEAM.
#
# Worker backends: libtorch (-DNERLTORCH=ON, the primary backend) and ONNX Runtime
# (-DNERLONNX=ON). The OpenNN backend was removed in 1.7.0: legacy OpenNN worker
# definitions run on libtorch (converted by nerlLegacyModel).

cmake_minimum_required(VERSION 3.16.3 FATAL_ERROR)
project(nerlnet
        VERSION 1.7.1
        DESCRIPTION "Nerlnet Distributed Machine Learning Research Platform"
        LANGUAGES C CXX)

# CMake >= 4 refuses subprojects declaring cmake_minimum_required < 3.5.
if(NOT DEFINED CMAKE_POLICY_VERSION_MINIMUM)
    set(CMAKE_POLICY_VERSION_MINIMUM 3.5)
endif()

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)      # everything ends up inside a NIF module
set(BUILD_SHARED_LIBS OFF)                   # helper libs (common, codecs) are static
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
endif()
set(CMAKE_CXX_FLAGS_RELEASE "-O3" CACHE STRING "Release flags" FORCE)
set(CMAKE_C_FLAGS_RELEASE   "-O3" CACHE STRING "Release flags" FORCE)

# ---------------------------------------------------------------------------
# Options
# ---------------------------------------------------------------------------
option(NERLONN       "Removed in 1.7.0 (OpenNN workers) - must stay OFF"            OFF)
option(NERLWOLF      "Use Wolfram Engine workers extension"                         OFF)
option(NERLTORCH     "Build the libtorch workers bridge (see TORCH_ROOT / Torch_DIR)" OFF)
option(NERLONNX      "Build the ONNX Runtime workers bridge (see ONNXRUNTIME_ROOT)"  OFF)
option(USE_OpenMP    "Link OpenMP into the NIF modules (not needed by Nerlnet code)" OFF)
option(NERL_RASPI    "Raspberry Pi build"                                           OFF)
option(NERL_NATIVE   "Optimize for the build machine (-march/-mcpu=native)"         OFF)
# NIF input is validated by real checks (never assert), so Release builds define
# NDEBUG (also disables libtorch debug assertions). Turn ON to keep asserts.
option(NERLNET_ENABLE_ASSERTS "Keep assert() checks in Release builds"            OFF)
set(NERL_OPENCV AUTO CACHE STRING "Build the OpenCV camera driver of the source NIF (AUTO|ON|OFF)")
set_property(CACHE NERL_OPENCV PROPERTY STRINGS AUTO ON OFF)
set(TORCH_ROOT "" CACHE PATH "libtorch root directory (contains share/cmake/Torch)")
set(ONNXRUNTIME_ROOT "" CACHE PATH "ONNX Runtime root directory (contains include/ and lib/libonnxruntime.*)")

if(NOT NERLNET_ENABLE_ASSERTS)
    add_compile_definitions($<$<CONFIG:Release>:NDEBUG>)
else()
    # CMake's default RelWithDebInfo / MinSizeRel flags carry -DNDEBUG: drop it so the
    # option keeps asserts in every optimized configuration, not only Release.
    foreach(_cfg RELWITHDEBINFO MINSIZEREL)
        foreach(_lang C CXX)
            string(REPLACE "-DNDEBUG" "" CMAKE_${_lang}_FLAGS_${_cfg} "${CMAKE_${_lang}_FLAGS_${_cfg}}")
        endforeach()
    endforeach()
endif()

if(NERLONN)
    message(FATAL_ERROR "[NERLNET] OpenNN was removed in 1.7.0; use NERLTORCH/NERLONNX "
                        "(configure with -DNERLONN=OFF -DNERLTORCH=ON). Legacy OpenNN worker definitions "
                        "(infraType opennn / 0) run on libtorch.")
endif()

if(NERL_RASPI)
    message(STATUS "[NERLNET] Raspberry Pi build")
endif()

if(NERL_NATIVE)
    include(CheckCXXCompilerFlag)
    check_cxx_compiler_flag("-march=native" NERL_HAS_MARCH_NATIVE)
    if(NERL_HAS_MARCH_NATIVE)
        add_compile_options(-march=native)
    else()
        check_cxx_compiler_flag("-mcpu=native" NERL_HAS_MCPU_NATIVE)
        if(NERL_HAS_MCPU_NATIVE)
            add_compile_options(-mcpu=native)
        endif()
    endif()
endif()

# ---------------------------------------------------------------------------
# Erlang NIF headers (erl_nif.h)
# ---------------------------------------------------------------------------
if(NOT ERLANG_NIF_INCLUDE_DIR)
    find_program(ERL_EXECUTABLE erl)
    if(ERL_EXECUTABLE)
        execute_process(
            COMMAND "${ERL_EXECUTABLE}" -noshell -eval "io:format(\"~s\", [code:root_dir()])" -s init stop
            OUTPUT_VARIABLE NERL_ERL_ROOT
            OUTPUT_STRIP_TRAILING_WHITESPACE
            ERROR_QUIET)
    endif()
    find_path(ERLANG_NIF_INCLUDE_DIR erl_nif.h
        HINTS "${NERL_ERL_ROOT}/usr/include"
        PATHS /usr/local/lib/erlang/usr/include
              /opt/homebrew/lib/erlang/usr/include
              /usr/lib/erlang/usr/include
              /usr/lib64/erlang/usr/include)
endif()
if(NOT ERLANG_NIF_INCLUDE_DIR)
    message(FATAL_ERROR "[NERLNET] erl_nif.h not found. Install Erlang/OTP (>= 25) and make sure 'erl' is in PATH, "
                        "or pass -DERLANG_NIF_INCLUDE_DIR=<otp>/usr/include")
endif()
message(STATUS "[NERLNET] Erlang NIF headers: ${ERLANG_NIF_INCLUDE_DIR}")

# Common interface for every NIF-side target.
add_library(nerl_nif_base INTERFACE)
target_include_directories(nerl_nif_base INTERFACE
    "${ERLANG_NIF_INCLUDE_DIR}"
    "${CMAKE_CURRENT_SOURCE_DIR}/src_cpp/nifpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/src_cpp/simple-cpp-logger/include")
target_compile_definitions(nerl_nif_base INTERFACE
    LOGGER_MAX_LOG_LEVEL_PRINTED=6
    LOGGER_PREFIX_LEVEL=2
    LOGGER_ENABLE_COLORS=1
    LOGGER_ENABLE_COLORS_ON_USER_HEADER=0)

# libatomic: required by some Linux toolchains (e.g. 32-bit ARM); never on macOS.
if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    find_library(NERL_ATOMIC_LIB NAMES atomic libatomic.so.1)
    if(NERL_ATOMIC_LIB)
        target_link_libraries(nerl_nif_base INTERFACE "${NERL_ATOMIC_LIB}")
    endif()
endif()

# Threads (sensor drivers run background capture threads)
set(THREADS_PREFER_PTHREAD_FLAG ON)
find_package(Threads REQUIRED)
target_link_libraries(nerl_nif_base INTERFACE Threads::Threads ${CMAKE_DL_LIBS})

# ---------------------------------------------------------------------------
# OpenMP (AppleClang needs Homebrew's libomp)
# ---------------------------------------------------------------------------
# libtorch on macOS bundles its own libomp.dylib; linking Homebrew's libomp as
# well puts two OpenMP runtimes in the BEAM, which segfaults at the first
# training step (no "OMP: Error #15" warning). Nerlnet's own code does not
# need OpenMP, so keep only libtorch's runtime.
if(APPLE AND NERLTORCH AND USE_OpenMP)
    message(STATUS "[NERLNET] libtorch bundles libomp: Homebrew OpenMP disabled")
    set(USE_OpenMP OFF CACHE BOOL "Use OpenMP (libomp from Homebrew on macOS)" FORCE)
endif()

if(USE_OpenMP)
    if(APPLE AND NOT OpenMP_ROOT)
        foreach(_omp_prefix /opt/homebrew/opt/libomp /usr/local/opt/libomp)
            if(EXISTS "${_omp_prefix}/include/omp.h")
                set(OpenMP_ROOT "${_omp_prefix}")
                break()
            endif()
        endforeach()
    endif()
    find_package(OpenMP)
    if(OpenMP_CXX_FOUND)
        message(STATUS "[NERLNET] OpenMP enabled (${OpenMP_CXX_LIB_NAMES})")
        # Global so that every static helper library also gets "#pragma omp".
        separate_arguments(_omp_cxx_opts UNIX_COMMAND "${OpenMP_CXX_FLAGS}")
        add_compile_options("$<$<COMPILE_LANGUAGE:CXX>:${_omp_cxx_opts}>")
        if(OpenMP_CXX_INCLUDE_DIRS)
            include_directories(${OpenMP_CXX_INCLUDE_DIRS})
        endif()
        target_link_libraries(nerl_nif_base INTERFACE OpenMP::OpenMP_CXX)
    else()
        message(STATUS "[NERLNET] OpenMP not found - building single threaded")
        if(APPLE)
            message(STATUS "[NERLNET]   hint: brew install libomp")
        endif()
    endif()
endif()

# ---------------------------------------------------------------------------
# Helper: turn an OBJECT library into a loadable NIF module
# ---------------------------------------------------------------------------
function(nerlnet_add_nif_module name object_lib)
    add_library(${name} MODULE)
    target_link_libraries(${name} PRIVATE ${object_lib} nerl_nif_base)
    set_target_properties(${name} PROPERTIES
        PREFIX "lib"
        SUFFIX ".so"
        LIBRARY_OUTPUT_DIRECTORY "${CMAKE_BINARY_DIR}"
        CXX_VISIBILITY_PRESET default)
    if(APPLE)
        target_link_options(${name} PRIVATE "LINKER:-undefined,dynamic_lookup")
    endif()
endfunction()

###########################
# adding sub directories
###########################
add_subdirectory(src_cpp)

if(NOT NERLTORCH AND NOT NERLONNX)
    message(WARNING "[NERLNET] Neither libtorch (-DNERLTORCH) nor ONNX Runtime (-DNERLONNX) workers are enabled; "
                    "only the source and NerlTensor NIFs will be built.")
endif()

nerlnet_add_nif_module(source_nif  sourceNIF)
nerlnet_add_nif_module(nerltensor_nif nerlTensorNIF)   # backend independent tensor ops / quantization

if(NERLWOLF)
    nerlnet_add_nif_module(nerlnet_wolf wolframBridge)
endif()

if(NERLTORCH)
    nerlnet_add_nif_module(nerlnet_torch torchBridge)
    if(NERL_TORCH_LIB_DIR)
        # Find libtorch's dylibs/so's at runtime without DYLD/LD_LIBRARY_PATH.
        set_target_properties(nerlnet_torch PROPERTIES
            BUILD_RPATH "${NERL_TORCH_LIB_DIR}"
            INSTALL_RPATH "${NERL_TORCH_LIB_DIR}")
    endif()
endif()

if(NERLONNX)
    nerlnet_add_nif_module(nerlnet_onnx onnxBridge)   # libnerlnet_onnx.so - ONNX Runtime workers
    if(NERL_ONNX_LIB_DIR)
        # Find libonnxruntime at runtime without DYLD/LD_LIBRARY_PATH.
        set_target_properties(nerlnet_onnx PROPERTIES
            BUILD_RPATH "${NERL_ONNX_LIB_DIR}"
            INSTALL_RPATH "${NERL_ONNX_LIB_DIR}")
    endif()
endif()
