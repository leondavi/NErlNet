/*****************************************************
 * Authors: David Leon
 *
 * TorchDevice - compute device selection and libtorch runtime information.
 *
 *   "cpu"           CPU
 *   "cuda"/"cuda:N" NVIDIA GPU (Linux, CUDA build of libtorch)
 *   "mps"           Apple GPU (macOS arm64, Metal Performance Shaders)
 *   "auto"          cuda if available, else mps if available, else cpu
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <string>

#include "torchDefinitions.h"

namespace nerlnet::torchbridge
{

bool cuda_available();
int64_t cuda_device_count();
bool mps_available();

/// Resolves a device spec. Throws TorchBridgeError when an explicit device is unavailable.
torch::Device resolve_device(const std::string &spec);

/// libtorch version string, e.g. "2.5.1".
std::string torch_version();

/**
 * One time runtime setup (NIF load): limits libtorch inter-op threads (unused by
 * the bridge) to avoid oversubscribing edge devices that run several workers.
 * NERLTORCH_INTEROP_THREADS overrides the default of 1, NERLTORCH_NUM_THREADS sets
 * the default intra-op threads.
 */
void configure_torch_runtime();

/**
 * Intra-op threads of a worker whose train params do not set num_threads:
 * NERLTORCH_NUM_THREADS when set, otherwise the libtorch default of this
 * process shared by the workers of this process (at least 1), so several
 * workers training at once on the dirty CPU schedulers do not each start a
 * full OpenMP team (oversubscription).
 */
int default_intra_op_threads(std::size_t workers_in_process);

} // namespace nerlnet::torchbridge
