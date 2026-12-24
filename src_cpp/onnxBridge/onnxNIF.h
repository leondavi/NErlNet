/*****************************************************
 * Authors: David Leon
 *
 * onnxNIF - NIF function table of the Erlang module nerlOnnxNIF
 * (libnerlnet_onnx.so).
 *
 * Scheduling: anything that touches a worker (and may wait for its lock while
 * it trains) or may take more than ~1 ms runs on a dirty scheduler
 * (ERL_NIF_DIRTY_JOB_CPU_BOUND, file I/O on IO bound), never on a normal
 * scheduler. The NIFs execute inline and return their result.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include "NerlWorkerOnnxNIF.h"

namespace nerlnet::onnxbridge::nif
{

constexpr unsigned DIRTY_CPU = ERL_NIF_DIRTY_JOB_CPU_BOUND;
constexpr unsigned DIRTY_IO = ERL_NIF_DIRTY_JOB_IO_BOUND;

static ErlNifFunc nif_funcs[] = {
    // registry
    {"get_active_models_ids_list", 0, get_active_models_ids_list_nif, 0},
    {"printTensor", 2, print_tensor_nif, DIRTY_IO},
    // worker lifecycle
    {"new_nerlworker_nif", 4, new_nerlworker_nif, DIRTY_CPU},
    {"test_nerlworker_nif", 4, test_nerlworker_nif, DIRTY_CPU},
    {"remove_nerlworker_nif", 1, remove_nerlworker_nif, DIRTY_CPU},
    {"update_nerlworker_train_params_nif", 6, update_nerlworker_train_params_nif, DIRTY_CPU},
    // train / predict
    {"train_nif", 3, train_nif, DIRTY_CPU},
    {"predict_nif", 3, predict_nif, DIRTY_CPU},
    // federated learning
    {"get_weights_nif", 1, get_weights_nif, DIRTY_CPU},
    {"set_weights_nif", 3, set_weights_nif, DIRTY_CPU},
    {"train_accuracy_nif", 1, train_accuracy_nif, DIRTY_CPU},
    {"get_param_count_nif", 1, get_param_count_nif, DIRTY_CPU},
    {"get_distributed_system_train_labels_count_nif", 1, get_distributed_system_train_labels_count_nif, DIRTY_CPU},
    // checkpoints / introspection
    {"save_model_nif", 2, save_model_nif, DIRTY_IO},
    {"get_model_info_nif", 1, get_model_info_nif, DIRTY_CPU},
    {"get_onnx_info_nif", 0, get_onnx_info_nif, DIRTY_CPU},
    {"inspect_model_nif", 1, inspect_model_nif, DIRTY_IO},
};

} // namespace nerlnet::onnxbridge::nif
