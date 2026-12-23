/*****************************************************
 * Authors: David Leon
 *
 * onnxTrainingApi - includes the ONNX Runtime Training C++ API.
 *
 * Must be the first include of a translation unit: onnxruntime_cxx_api.h
 * defines Ort::detail::Base<T>, whose destructor calls Ort::OrtRelease(T*).
 * The training overloads of OrtRelease are only declared later (in
 * onnxruntime_training_cxx_api.h), which strict two-phase lookup (clang /
 * AppleClang) rejects. Declaring them before onnxruntime_cxx_api.h is seen
 * makes the header compile with every compiler.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

struct OrtCheckpointState;
struct OrtTrainingSession;

namespace Ort
{
inline void OrtRelease(OrtCheckpointState *ptr);
inline void OrtRelease(OrtTrainingSession *ptr);
} // namespace Ort

#include <onnxruntime_training_cxx_api.h>
