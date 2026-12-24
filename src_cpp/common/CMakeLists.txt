#****************************************************
# Authors: David Leon
#
# @copyright Copyright (c) 2021 Nerlnet
# *****************************************************/
#
# Backend independent helpers shared by the worker NIF modules (libtorch, ONNX Runtime):
# the thread safe worker registry (BridgeController), the NIF exception barrier
# (nifGuard.h) and the NerlWorker base class. Must stay free of backend dependencies.

project(common)

set(SRC_CODE
    "common_definitions.h"
    "nifGuard.h"
    "nerlWorker.cpp"
    "nerlWorker.h"
    "utilities.cpp"
    "utilities.h"
    "worker_definitions_ag.h"
    "bridgeController.h"
    "trainAccuracy.h"
    )

# Static + PIC: linked into every NIF module.
add_library(common STATIC ${SRC_CODE})
target_include_directories(common PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_link_libraries(common PUBLIC nerl_nif_base)
