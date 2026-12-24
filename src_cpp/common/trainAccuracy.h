/*****************************************************
 * Authors: David Leon
 *
 * trainAccuracy - accuracy of a training forward pass (backend independent).
 *
 * Federated rounds report global_accuracy next to global_loss: the accuracy of
 * the same pre-step forward pass whose loss the worker reports. The backends
 * keep the predictions and labels of that pass and call train_accuracy():
 *
 *   predictions  samples x pred_cols  (row-major float32, model outputs)
 *   labels       samples x label_cols (row-major float32, the batch labels)
 *
 * Modes:
 *   Argmax        classification by the largest output (cross_entropy, nll,
 *                 kl_div, mse / l1 / huber on one-hot labels, ONNX Runtime):
 *                   label_cols == 1          class indices (integers in [0, pred_cols))
 *                   label_cols == pred_cols  one-hot / probability rows (non-negative,
 *                                            summing to 1): argmax(label) is the class
 *                 one output per sample is regression: no accuracy.
 *   Binary        bce (probabilities): every output element is a binary decision,
 *                 prediction >= 0.5 vs a 0 / 1 label (binary and multi-label accuracy)
 *   BinaryLogits  bce_logits: as Binary with the threshold at 0 (logits)
 *
 * Labels that do not fit the mode (continuous targets, out of range classes,
 * rows not summing to 1) mean the task is not a classification: the result is
 * empty and nothing is reported.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cmath>
#include <cstdint>
#include <optional>
#include <string>

namespace nerlnet
{

enum class AccuracyMode
{
    Argmax,
    Binary,
    BinaryLogits
};

/// Accuracy mode of a loss name (torch worker loss names, see TorchOptim.h).
inline AccuracyMode accuracy_mode_for_loss(const std::string &loss)
{
    if (loss == "bce") return AccuracyMode::Binary;
    if (loss == "bce_logits") return AccuracyMode::BinaryLogits;
    return AccuracyMode::Argmax;
}

namespace accuracy_detail
{

constexpr double kRowSumTolerance = 1e-3;

inline int64_t argmax(const float *row, int64_t cols)
{
    int64_t best = 0;
    for (int64_t c = 1; c < cols; c++)
    {
        if (row[c] > row[best]) best = c; // first maximum wins (ties)
    }
    return best;
}

inline bool is_binary_label(float value) { return value == 0.0F || value == 1.0F; }

} // namespace accuracy_detail

/// Fraction of correctly classified samples (or output elements in the binary modes), in [0, 1];
/// empty when the predictions / labels are not a classification task (see the header).
inline std::optional<double> train_accuracy(const float *predictions, int64_t samples, int64_t pred_cols, const float *labels,
                                            int64_t label_cols, AccuracyMode mode)
{
    using namespace accuracy_detail;
    if (predictions == nullptr || labels == nullptr || samples <= 0 || pred_cols <= 0 || label_cols <= 0) return std::nullopt;

    if (mode == AccuracyMode::Binary || mode == AccuracyMode::BinaryLogits)
    {
        if (label_cols != pred_cols) return std::nullopt;
        const float threshold = mode == AccuracyMode::Binary ? 0.5F : 0.0F;
        const int64_t n = samples * pred_cols;
        int64_t correct = 0;
        for (int64_t i = 0; i < n; i++)
        {
            if (!is_binary_label(labels[i])) return std::nullopt; // soft / continuous targets
            const bool positive = predictions[i] >= threshold;
            if (positive == (labels[i] == 1.0F)) correct++;
        }
        return static_cast<double>(correct) / static_cast<double>(n);
    }

    if (pred_cols < 2) return std::nullopt; // one output per sample: regression
    int64_t correct = 0;
    for (int64_t s = 0; s < samples; s++)
    {
        const float *pred = predictions + s * pred_cols;
        const float *label = labels + s * label_cols;
        int64_t target = 0;
        if (label_cols == 1)
        {
            const float value = label[0];
            if (!std::isfinite(value) || value < 0.0F || value != std::floor(value) || value >= static_cast<float>(pred_cols))
            {
                return std::nullopt; // not a class index
            }
            target = static_cast<int64_t>(value);
        }
        else if (label_cols == pred_cols)
        {
            double sum = 0.0;
            for (int64_t c = 0; c < label_cols; c++)
            {
                if (!(label[c] >= 0.0F)) return std::nullopt; // negative or NaN: not a probability row
                sum += label[c];
            }
            if (std::fabs(sum - 1.0) > kRowSumTolerance) return std::nullopt;
            target = argmax(label, label_cols);
        }
        else
        {
            return std::nullopt;
        }
        if (argmax(pred, pred_cols) == target) correct++;
    }
    return static_cast<double>(correct) / static_cast<double>(samples);
}

} // namespace nerlnet
