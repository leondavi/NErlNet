/*****************************************************
 * Authors: David Leon
 *
 * NerlWorkerOnnx - a Nerlnet worker backed by ONNX Runtime.
 *
 * Owns:
 *   - the inference model (onnx_path) and, optionally, its float16 variant
 *     (onnx_fp16_path) selected by the model_dtype policy
 *   - an OnnxTrainer when onnx_training_artifacts are given and the ONNX
 *     Runtime build has the Training API (otherwise the worker is inference-only)
 *
 * Batch layout (same as the torch workers): a Nerlnet batch is a matrix with
 * one sample per row, [inputs | labels] (labels at labels_offset).
 * input_tensor_shape / labels_shape are batch first; when they are missing the
 * fixed dims of the model's declared input / output are used. Predict batches
 * may hold rows of inputs only or inputs | labels (labels are dropped).
 *
 * Quantized inputs: batches may arrive in any NerlTensor type and are converted
 * straight into the element type the model declares (float16 batches feed a
 * float16 model without conversion, uint8 batches feeding a float model are
 * scaled by input_scale, ...). With model_dtype=match_input a float16 /
 * bfloat16 batch switches to the float16 variant of the model when available.
 *
 * Thread safety: every public operation locks the worker.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <vector>

#include "../common/nerlWorker.h"
#include "OnnxSession.h"
#include "OnnxTensorCodec.h"
#include "OnnxTrainConfig.h"
#include "OnnxTrainer.h"

namespace nerlnet::onnxbridge
{

class NerlWorkerOnnx : public NerlWorker
{
public:
    struct TrainResult
    {
        float loss{0.0F};
        bool finite{true}; // false: the loss was NaN / inf and the optimizer step was skipped
    };

    struct Info
    {
        std::string kind;               // inference | training
        std::string execution_provider; // cpu | coreml | cuda | tensorrt
        std::string model_path;
        std::string model_dtype_policy;
        std::string input_name, input_type, output_name, output_type;
        Shape input_shape, output_shape; // declared (-1 = dynamic)
        int64_t opset{0};
        int64_t ir_version{0};
        std::string producer;
        int64_t weights_count{0};
        int64_t param_count{0};
        bool trainable{false};
        bool fp16_variant{false};
    };

    NerlWorkerOnnx(int distributed_system_type, std::string distributed_system_args_str, TrainParamsMap train_params);
    /// Releases the ONNX Runtime objects, or leaks them when the process is exiting (OnnxRuntimeEnv.h).
    ~NerlWorkerOnnx() override;

    /// True when the worker has a training session.
    bool trainable() const { return _trainer != nullptr; }

    /// Trains on a batch ([samples, inputs | labels]) for `epochs` passes. Throws when not trainable.
    TrainResult train_batch(const NerlTensorView &batch);

    /// Accuracy of the forward pass of the last train step (trainAccuracy.h, argmax classification).
    /// Needs a training model whose second output holds the predictions (generate_training_artifacts.py
    /// --predictions-output); empty otherwise, for regression and after a non finite loss.
    std::optional<double> last_train_accuracy();

    /// Predicts a batch. Returns the selected model output as float32 (batch first).
    OnnxRunResult predict_batch(const NerlTensorView &batch);

    /// NerlTensor type predictions are encoded with (train param output_type, default float).
    NerlTensorType prediction_type() const { return _config.output_type; }

    /// Flat float32 weights: training parameters, or the inference model's floating initializers.
    std::vector<float> get_weights();
    void set_weights(const std::vector<float> &values);
    int64_t param_count();
    int64_t weights_count();

    /// Runtime updates of lr / epochs / batch_size (optimizer and loss are fixed by the artifacts).
    void update_train_params(const TrainParamsMap &updates);

    /// Writes the current model as an inference .onnx file.
    void save_model(const std::string &path);

    Info info();

    /// Per class label counts of the last trained batch (weighted federated averaging).
    std::shared_ptr<std::vector<int>> get_distributed_system_train_labels_count() override;

private:
    struct BatchLayout
    {
        Shape sample_shape;       // input dims without the batch dim
        Shape label_sample_shape; // label dims without the batch dim
        int64_t input_span{0};
        int64_t label_span{0};
        int64_t labels_offset{0};
        int64_t sample_span{0};
        bool valid{false}; // labels known: train batches can be split
    };

    void init_layout();
    OnnxSession &select_session(NerlTensorType input_type);
    void refresh_inference_model();
    std::vector<unsigned char> gather(const NerlTensorView &batch, int64_t samples, int64_t row_span, int64_t offset, int64_t span,
                                      int32_t dst_type) const;
    std::vector<unsigned char> gather_labels(const NerlTensorView &batch, int64_t samples, const OnnxValueInfo &declared,
                                             Shape &labels_shape);
    void record_label_counts(const NerlTensorView &batch, int64_t samples);
    std::optional<double> step_accuracy(const NerlTensorView &batch, int64_t start, int64_t len, const std::vector<float> &predictions) const;

    std::mutex _mutex;
    TrainParamsMap _train_params;
    OnnxTrainConfig _config;
    std::unique_ptr<OnnxSession> _model;      // float32 / declared-type inference model
    std::unique_ptr<OnnxSession> _model_fp16; // optional half precision variant (lazy)
    bool _fp16_variant_usable{true};
    std::unique_ptr<OnnxTrainer> _trainer;
    bool _inference_stale{false}; // trained since the inference model was exported
    std::string _training_disabled_reason;
    BatchLayout _layout;
    std::vector<float> _label_counts;
    std::optional<double> _last_accuracy; // accuracy of the forward pass of the last train step
};

} // namespace nerlnet::onnxbridge
