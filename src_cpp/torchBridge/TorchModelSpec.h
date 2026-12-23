/*****************************************************
 * Authors: David Leon
 *
 * TorchModelSpec - parser of the torch layer-spec DSL ("torch_model_spec").
 *
 * Grammar (whitespace and newlines are free, '#' starts a comment to end of line):
 *
 *   spec   := layer ( sep layer )* [';']     sep := ';' | newline
 *   layer  := name [ '(' [ arg ( ',' arg )* ] ')' ]
 *   arg    := key '=' value
 *   value  := any text without ',' ';' '(' ')' '='   (numbers, words, shapes "1x28x28")
 *
 * Example:
 *   conv2d(in=1,out=16,k=3,padding=1); relu(); maxpool2d(k=2);
 *   flatten(); linear(in=3136,out=10); log_softmax(dim=1)
 *
 * Names and keys are case-insensitive (normalized to lower case). Syntax errors
 * throw ModelSpecError with the line / column of the offending character.
 * Semantics (known layers / keys / values) are validated by TorchModelBuilder.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <cstddef>
#include <map>
#include <string>
#include <vector>

#include "torchDefinitions.h"

namespace nerlnet::torchbridge
{

/// Syntax or semantic error in a model spec (message includes the position / layer).
class ModelSpecError : public TorchBridgeError
{
public:
    using TorchBridgeError::TorchBridgeError;
};

/// One layer of a spec: name(key=value, ...).
struct LayerSpec
{
    std::string name;                        // lower case, e.g. "conv2d"
    std::map<std::string, std::string> args; // lower case keys, trimmed values
    size_t index{0};                         // position in the model (0 based)
    size_t line{1};                          // 1 based position of the name in the spec text
    size_t column{1};

    /// "conv2d (layer 2, line 1, column 31)" - used in error messages.
    std::string where() const;
};

/// Parses a spec. Throws ModelSpecError (with line/column) on syntax errors or an empty spec.
std::vector<LayerSpec> parse_model_spec(const std::string &spec);

/// Splits a shape / list value ("1x28x28", "0x2x1", "-1") into integers. Throws ModelSpecError.
std::vector<int64_t> parse_int_list(const std::string &value, const std::string &context);

} // namespace nerlnet::torchbridge
