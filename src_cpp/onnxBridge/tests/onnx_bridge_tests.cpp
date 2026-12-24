/*****************************************************
 * Authors: David Leon
 *
 * Native tests of the ONNX Runtime workers bridge (no Erlang, no Python).
 *
 *   cmake --build <build> --target onnx_bridge_tests
 *   <build>/src_cpp/onnxBridge/onnx_bridge_tests [assets_dir]
 *
 * Uses the tiny models and numpy references in tests/assets (generated once by
 * tests/assets/make_test_assets.py and committed).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <cstdio>
#include <fstream>
#include <functional>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

#include "NerlWorkerOnnx.h"
#include "OnnxModelProto.h"
#include "OnnxRuntimeEnv.h"
#include "OnnxTempDir.h"
#include "OnnxTensorCodec.h"
#include "../../common/trainAccuracy.h"

using namespace nerlnet::onnxbridge;

namespace
{

std::string g_assets = NERL_ONNX_TEST_ASSETS;
int g_failures = 0;
int g_checks = 0;

#define CHECK(cond)                                                                                                                  \
    do                                                                                                                               \
    {                                                                                                                                \
        g_checks++;                                                                                                                  \
        if (!(cond))                                                                                                                 \
        {                                                                                                                            \
            g_failures++;                                                                                                            \
            std::cerr << "  FAILED " << __FILE__ << ":" << __LINE__ << ": " #cond << std::endl;                                    \
        }                                                                                                                            \
    } while (0)

template <typename Fn>
bool throws(Fn &&fn, const std::string &needle = "")
{
    try
    {
        fn();
    }
    catch (const std::exception &e)
    {
        if (needle.empty() || std::string(e.what()).find(needle) != std::string::npos) return true;
        std::cerr << "  unexpected message: " << e.what() << std::endl;
        return false;
    }
    return false;
}

std::string asset(const std::string &name) { return g_assets + "/" + name; }

struct Reference
{
    Shape input_shape, output_shape;
    std::vector<float> input;
    std::vector<double> output;
};

Reference load_reference(const std::string &name)
{
    Reference ref;
    std::ifstream file(asset(name));
    std::string line;
    while (std::getline(file, line))
    {
        std::istringstream iss(line);
        std::string key;
        iss >> key;
        double v;
        while (iss >> v)
        {
            if (key == "input_shape") ref.input_shape.push_back(static_cast<int64_t>(v));
            if (key == "input") ref.input.push_back(static_cast<float>(v));
            if (key == "output_shape") ref.output_shape.push_back(static_cast<int64_t>(v));
            if (key == "output") ref.output.push_back(v);
        }
    }
    if (ref.input.empty() || ref.output.empty()) throw std::runtime_error("cannot read reference " + name);
    return ref;
}

/// Encodes rows x cols floats as a NerlTensor of type t.
std::vector<unsigned char> nerltensor_of(const std::vector<float> &values, size_t rows, NerlTensorType t)
{
    std::vector<unsigned char> bin(nerltensor::nerltensor_binary_size(t, values.size()));
    nerltensor::encode_nerltensor(values.data(), rows, values.size() / rows, t, bin.data());
    return bin;
}

OnnxRunResult predict(NerlWorkerOnnx &w, const std::vector<float> &values, size_t rows, NerlTensorType t = NerlTensorType::Float)
{
    const std::vector<unsigned char> bin = nerltensor_of(values, rows, t);
    return w.predict_batch(view_nerltensor(bin.data(), bin.size(), t));
}

double max_abs_diff(const std::vector<float> &a, const std::vector<double> &b)
{
    if (a.size() != b.size()) return 1e9;
    double m = 0;
    for (size_t i = 0; i < a.size(); i++) m = std::max(m, std::abs(static_cast<double>(a[i]) - b[i]));
    return m;
}

TrainParamsMap mlp_params(const std::string &model = "mlp_5_8_3.onnx")
{
    return {{"model_path", asset(model)}, {"execution_provider", "cpu"}, {"intra_op_threads", "1"}};
}

void run(const char *name, const std::function<void()> &test)
{
    const int before = g_failures;
    try
    {
        test();
    }
    catch (const std::exception &e)
    {
        g_failures++;
        std::cerr << "  FAILED (exception) " << e.what() << std::endl;
    }
    std::cout << (g_failures == before ? "[ OK ] " : "[FAIL] ") << name << std::endl;
}

// ---------------------------------------------------------------------------

void test_config()
{
    CHECK(throws([] { parse_train_config({}); }, "needs a model"));
    CHECK(throws([] { parse_train_config({{"model_path", "x.onnx"}, {"execution_provider", "tpu"}}); }, "execution_provider"));
    CHECK(throws([] { parse_train_config({{"model_path", "x.onnx"}, {"graph_optimization", "max"}}); }, "graph_optimization"));
    CHECK(throws([] { parse_train_config({{"model_path", "x.onnx"}, {"input_tensor_shape", "[0, 5]"}}); }, "positive"));
    CHECK(throws([] { parse_train_config({{"model_path", "x.onnx"}, {"training_model", "t.onnx"}}); }, "optimizer_model"));
    CHECK(throws([] { parse_train_config({{"model_path", "x.onnx"}, {"output_type", "int8"}}); }, "output_type"));
    const OnnxTrainConfig c = parse_train_config({{"onnx_path", "x.onnx"},
                                                  {"execution_provider", "CoreML"},
                                                  {"input_tensor_shape", "[50, 1, 28, 28]"},
                                                  {"graph_optimization", "basic"},
                                                  {"input_scale", "1/255"},
                                                  {"lr", "0.01"},
                                                  {"model_dtype", "match_input"}});
    CHECK(c.model_path == "x.onnx");
    CHECK(c.execution_provider == ExecutionProviderKind::CoreML);
    CHECK((c.input_shape == Shape{50, 1, 28, 28}));
    CHECK(c.graph_optimization == GraphOptimization::Basic);
    CHECK(std::abs(c.input_scale - 1.0 / 255) < 1e-12);
    CHECK(c.learning_rate_set && c.learning_rate == 0.01);
    CHECK(c.model_dtype == ModelDtypePolicy::MatchInput);
}

void test_model_reader()
{
    const OnnxModelInfo m = read_onnx_model(asset("mlp_5_8_3.onnx"), true);
    CHECK(m.ir_version == 8);
    CHECK(m.default_opset() == 17);
    CHECK(m.inputs.size() == 1 && m.inputs[0].name == "input" && m.inputs[0].elem_type == onnx_dtype::FLOAT);
    CHECK((m.inputs[0].dims == Shape{-1, 5}) && m.inputs[0].dim_params[0] == "batch");
    CHECK(m.outputs.size() == 1 && m.outputs[0].name == "probs");
    CHECK(m.initializers.size() == 4);
    CHECK(m.floating_initializer_elements() == 8 * 5 + 8 + 3 * 8 + 3);
    CHECK(m.initializers[0].name == "fc1.weight" && (m.initializers[0].dims == Shape{8, 5}) && m.initializers[0].values.size() == 40);

    const OnnxModelInfo fp16 = read_onnx_model(asset("mlp_5_8_3_fp16in.onnx"), false);
    CHECK(fp16.inputs[0].elem_type == onnx_dtype::FLOAT16);

    // Malformed input never crashes: truncated / garbage bytes -> OnnxBridgeError.
    std::vector<unsigned char> bytes = read_file_bytes(asset("mlp_5_8_3.onnx"));
    for (size_t cut : {size_t(1), size_t(7), bytes.size() / 2, bytes.size() - 3})
    {
        CHECK(throws([&] { parse_onnx_model(bytes.data(), cut, true); }, "malformed"));
    }
    const std::vector<unsigned char> garbage = {0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF};
    CHECK(throws([&] { parse_onnx_model(garbage.data(), garbage.size(), false); }));
    CHECK(throws([&] { replace_initializer_data(bytes.data(), bytes.size(), {{"no_such_weight", {0, 0, 0, 0}}}); }, "not found"));
}

void test_predict_reference()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    NerlWorkerOnnx w(0, "", mlp_params());
    const OnnxRunResult r = predict(w, ref.input, 4);
    CHECK((r.shape == Shape{4, 3}));
    CHECK(max_abs_diff(r.values, ref.output) < 1e-5);
    CHECK(!w.trainable());
    const NerlWorkerOnnx::Info info = w.info();
    CHECK(info.kind == "inference" && info.execution_provider == "cpu" && info.input_name == "input" && info.opset == 17);
    CHECK(info.weights_count == 75 && w.param_count() == 75);
    CHECK(!w.last_train_accuracy()); // inference-only: no training forward pass
}

/// The accuracy the training path reports (argmax mode) on the reference model's predictions.
void test_train_accuracy()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    const std::vector<float> probs(ref.output.begin(), ref.output.end()); // 4 x 3
    std::vector<float> indices, onehot;
    for (size_t s = 0; s < 4; s++)
    {
        const auto row = probs.begin() + static_cast<long>(s * 3);
        const auto cls = static_cast<float>(std::max_element(row, row + 3) - row);
        const float label = s == 0 ? static_cast<float>((static_cast<int>(cls) + 1) % 3) : cls; // first sample wrong
        indices.push_back(label);
        for (int c = 0; c < 3; c++) onehot.push_back(static_cast<float>(c) == label ? 1.0F : 0.0F);
    }
    using nerlnet::AccuracyMode;
    CHECK(nerlnet::train_accuracy(probs.data(), 4, 3, indices.data(), 1, AccuracyMode::Argmax) == 0.75);
    CHECK(nerlnet::train_accuracy(probs.data(), 4, 3, onehot.data(), 3, AccuracyMode::Argmax) == 0.75);
    CHECK(!nerlnet::train_accuracy(probs.data(), 12, 1, probs.data(), 1, AccuracyMode::Argmax)); // one output: regression
}

void test_dynamic_batch()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    NerlWorkerOnnx w(0, "", mlp_params());
    // 1 row
    const OnnxRunResult one = predict(w, std::vector<float>(ref.input.begin(), ref.input.begin() + 5), 1);
    CHECK((one.shape == Shape{1, 3}));
    CHECK(max_abs_diff(one.values, std::vector<double>(ref.output.begin(), ref.output.begin() + 3)) < 1e-5);
    // 12 rows (reference repeated 3 times)
    std::vector<float> x;
    std::vector<double> y;
    for (int k = 0; k < 3; k++)
    {
        x.insert(x.end(), ref.input.begin(), ref.input.end());
        y.insert(y.end(), ref.output.begin(), ref.output.end());
    }
    const OnnxRunResult many = predict(w, x, 12);
    CHECK((many.shape == Shape{12, 3}));
    CHECK(max_abs_diff(many.values, y) < 1e-5);
}

void test_labels_dropped_and_layout()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    TrainParamsMap p = mlp_params();
    p["input_tensor_shape"] = "[4, 5]";
    p["labels_shape"] = "[4, 3]";
    NerlWorkerOnnx w(0, "", p);
    std::vector<float> rows; // [inputs | one-hot labels]
    for (int s = 0; s < 4; s++)
    {
        rows.insert(rows.end(), ref.input.begin() + s * 5, ref.input.begin() + s * 5 + 5);
        rows.insert(rows.end(), {0.0F, 1.0F, 0.0F});
    }
    const OnnxRunResult r = predict(w, rows, 4);
    CHECK((r.shape == Shape{4, 3}));
    CHECK(max_abs_diff(r.values, ref.output) < 1e-5);
    // A batch that is neither inputs nor inputs|labels rows is rejected.
    CHECK(throws([&] { predict(w, std::vector<float>(4 * 7, 0.5F), 4); }, "does not match"));
}

void test_quantized_inputs()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    {
        // float16 batch -> float32 model (converted while feeding)
        NerlWorkerOnnx w(0, "", mlp_params());
        const OnnxRunResult r = predict(w, ref.input, 4, NerlTensorType::Float16);
        CHECK(max_abs_diff(r.values, ref.output) < 3e-3);
        const OnnxRunResult b = predict(w, ref.input, 4, NerlTensorType::BFloat16);
        CHECK(max_abs_diff(b.values, ref.output) < 3e-2);
    }
    {
        // model declaring a float16 input: float32 batches are converted, float16 batches feed it directly
        NerlWorkerOnnx w(0, "", mlp_params("mlp_5_8_3_fp16in.onnx"));
        CHECK(w.info().input_type == "float16");
        CHECK(max_abs_diff(predict(w, ref.input, 4).values, ref.output) < 3e-3);
        CHECK(max_abs_diff(predict(w, ref.input, 4, NerlTensorType::Float16).values, ref.output) < 3e-3);
    }
    {
        // match_input: float16 batches switch to the float16 variant, float32 batches use the float32 model
        TrainParamsMap p = mlp_params();
        p["model_fp16_path"] = asset("mlp_5_8_3_fp16in.onnx");
        p["model_dtype"] = "match_input";
        NerlWorkerOnnx w(0, "", p);
        CHECK(max_abs_diff(predict(w, ref.input, 4, NerlTensorType::Float16).values, ref.output) < 3e-3);
        CHECK(max_abs_diff(predict(w, ref.input, 4).values, ref.output) < 1e-5);
        CHECK(w.info().fp16_variant);
    }
    {
        // uint8 batch scaled by input_scale: x = q / 10
        TrainParamsMap p = mlp_params();
        p["input_scale"] = "1/10";
        NerlWorkerOnnx w(0, "", p);
        std::vector<float> q = {10, 20, 0, 5, 30};
        const OnnxRunResult r = predict(w, q, 1, NerlTensorType::UInt8);
        const OnnxRunResult f = predict(w, {1.0F, 2.0F, 0.0F, 0.5F, 3.0F}, 1);
        CHECK(max_abs_diff(r.values, std::vector<double>(f.values.begin(), f.values.end())) < 1e-6);
    }
    {
        // predictions encoded as float16 on request
        TrainParamsMap p = mlp_params();
        p["output_type"] = "float16";
        NerlWorkerOnnx w(0, "", p);
        CHECK(w.prediction_type() == NerlTensorType::Float16);
    }
}

void test_external_data_model()
{
    // Weights in a side file: loaded from the model path, predictions match, weights exchange refused.
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    NerlWorkerOnnx w(0, "", mlp_params("mlp_5_8_3_ext.onnx"));
    CHECK(max_abs_diff(predict(w, ref.input, 4).values, ref.output) < 1e-5);
    CHECK(throws([&] { w.get_weights(); }, "external data"));
    CHECK(throws([&] { w.set_weights(std::vector<float>(75, 0.0F)); }, "external data"));
}

void test_fixed_batch_chunking()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    NerlWorkerOnnx w(0, "", mlp_params("mlp_5_8_3_b1.onnx"));
    const OnnxRunResult r = predict(w, ref.input, 4); // model batch is 1: 4 runs
    CHECK((r.shape == Shape{4, 3}));
    CHECK(max_abs_diff(r.values, ref.output) < 1e-5);
}

void test_conv_model()
{
    const Reference ref = load_reference("conv_small.ref.txt");
    TrainParamsMap p = {{"model_path", asset("conv_small.onnx")}, {"execution_provider", "cpu"}, {"input_tensor_shape", "[3, 1, 6, 6]"}};
    NerlWorkerOnnx w(0, "", p);
    const OnnxRunResult r = predict(w, ref.input, 3); // rows of 36 values reshaped to [3, 1, 6, 6]
    CHECK((r.shape == Shape{3, 4}));
    CHECK(max_abs_diff(r.values, ref.output) < 1e-4);
    // Without input_tensor_shape the fixed dims of the model input ([N, 1, 6, 6]) are used.
    NerlWorkerOnnx w2(0, "", {{"model_path", asset("conv_small.onnx")}, {"execution_provider", "cpu"}});
    CHECK(max_abs_diff(predict(w2, ref.input, 3).values, ref.output) < 1e-4);
}

void test_execution_provider_fallback()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    for (const char *ep : {"auto", "coreml", "cuda", "tensorrt"})
    {
        TrainParamsMap p = mlp_params();
        p["execution_provider"] = ep;
        NerlWorkerOnnx w(0, "", p);
        const std::string selected = w.info().execution_provider;
        const bool expected = provider_available(std::string(ep) == "coreml" ? EP_COREML
                                                 : std::string(ep) == "cuda" ? EP_CUDA
                                                 : std::string(ep) == "tensorrt" ? EP_TENSORRT
                                                                                : EP_CPU);
        if (std::string(ep) != "auto") CHECK(selected == (expected ? std::string(ep) : std::string("cpu")));
        std::cout << "       " << ep << " -> " << selected << std::endl;
        CHECK(max_abs_diff(predict(w, ref.input, 4).values, ref.output) < (selected == "cpu" ? 1e-5 : 5e-3));
    }
    {
        // All graph optimization levels and thread settings load and agree.
        for (const char *level : {"disabled", "basic", "extended", "all"})
        {
            TrainParamsMap p = mlp_params();
            p["graph_optimization"] = level;
            p["inter_op_threads"] = "2";
            NerlWorkerOnnx w(0, "", p);
            CHECK(max_abs_diff(predict(w, ref.input, 4).values, ref.output) < 1e-5);
        }
    }
}

void test_error_paths()
{
    CHECK(throws([] { NerlWorkerOnnx w(0, "", {{"model_path", "/nonexistent/model.onnx"}}); }, "cannot open"));
    const std::string bad = private_temp_file("_bad_model.onnx");
    {
        std::ofstream f(bad, std::ios::binary);
        f << "this is not an onnx model";
    }
    CHECK(throws([&] { NerlWorkerOnnx w(0, "", {{"model_path", bad}}); }, "cannot load ONNX model"));
    std::remove(bad.c_str());
    CHECK(throws([] { NerlWorkerOnnx w(0, "", {{"model_path", asset("mlp_5_8_3.onnx")}, {"input_name", "nope"}}); }, "no input named"));

    NerlWorkerOnnx w(0, "", mlp_params());
    // wrong shape: 6 features per row
    CHECK(throws([&] { predict(w, std::vector<float>(4 * 6, 0.1F), 4); }, "does not match"));
    // wrong dtype: a float16 binary declared as double fails NerlTensor validation
    const std::vector<unsigned char> h = nerltensor_of(std::vector<float>(10, 1.0F), 2, NerlTensorType::Float16);
    CHECK(throws([&] { view_nerltensor(h.data(), h.size(), NerlTensorType::Double); }, "bad NerlTensor"));
    // truncated binary
    const std::vector<unsigned char> f = nerltensor_of(std::vector<float>(10, 1.0F), 2, NerlTensorType::Float);
    CHECK(throws([&] { view_nerltensor(f.data(), f.size() - 1, NerlTensorType::Float); }, "bad NerlTensor"));
    // shape check: input_tensor_shape inconsistent with the model -> clear inference error
    TrainParamsMap p = mlp_params();
    p["input_tensor_shape"] = "[4, 6]";
    NerlWorkerOnnx w6(0, "", p);
    CHECK(throws([&] { predict(w6, std::vector<float>(4 * 6, 0.1F), 4); }, "inference failed"));
}

void test_training_availability()
{
    NerlWorkerOnnx w(0, "", mlp_params());
    std::vector<float> rows(4 * 8, 0.0F);
    const std::vector<unsigned char> bin = nerltensor_of(rows, 4, NerlTensorType::Float);
    CHECK(throws([&] { w.train_batch(view_nerltensor(bin.data(), bin.size(), NerlTensorType::Float)); }, INFERENCE_ONLY_MSG));
    std::cout << "       training API: compiled=" << NERL_ONNX_TRAINING << " runtime=" << training_api_runtime_available() << std::endl;
    if (!training_api_available())
    {
        // Artifacts with an inference model: the worker degrades to inference-only.
        TrainParamsMap p = mlp_params();
        p["training_model"] = "t.onnx";
        p["optimizer_model"] = "o.onnx";
        p["checkpoint"] = "c.ckpt";
        NerlWorkerOnnx inf(0, "", p);
        CHECK(!inf.trainable());
        CHECK(throws([&] { inf.train_batch(view_nerltensor(bin.data(), bin.size(), NerlTensorType::Float)); }, "inference-only"));
        // Artifacts only: nothing can run -> creation fails with the inference-only message.
        p.erase("model_path");
        CHECK(throws([&] { NerlWorkerOnnx none(0, "", p); }, "inference-only"));
    }
}

void test_weights_exchange()
{
    const Reference ref = load_reference("mlp_5_8_3.ref.txt");
    NerlWorkerOnnx w(0, "", mlp_params());
    const std::vector<float> original = w.get_weights();
    CHECK(original.size() == 75);
    const OnnxModelInfo m = read_onnx_model(asset("mlp_5_8_3.onnx"), true);
    CHECK(std::equal(m.initializers[0].values.begin(), m.initializers[0].values.end(), original.begin()));

    // All zero weights -> logits 0 -> uniform softmax.
    w.set_weights(std::vector<float>(75, 0.0F));
    CHECK(w.get_weights() == std::vector<float>(75, 0.0F));
    const OnnxRunResult uniform = predict(w, ref.input, 4);
    CHECK(max_abs_diff(uniform.values, std::vector<double>(12, 1.0 / 3.0)) < 1e-6);

    // Restore, then save / reload: predictions match the reference again.
    w.set_weights(original);
    CHECK(max_abs_diff(predict(w, ref.input, 4).values, ref.output) < 1e-5);
    std::vector<float> doubled = original;
    for (float &v : doubled) v *= 2.0F;
    w.set_weights(doubled);
    const std::vector<float> doubled_pred = predict(w, ref.input, 4).values;
    const std::string saved = private_temp_file("_saved_model.onnx");
    w.save_model(saved);
    NerlWorkerOnnx reloaded(0, "", {{"model_path", saved}, {"execution_provider", "cpu"}});
    CHECK(reloaded.get_weights() == doubled);
    CHECK(max_abs_diff(predict(reloaded, ref.input, 4).values, std::vector<double>(doubled_pred.begin(), doubled_pred.end())) < 1e-7);
    std::remove(saved.c_str());

    // Errors keep the current model.
    CHECK(throws([&] { w.set_weights(std::vector<float>(74, 0.0F)); }, "75"));
    std::vector<float> nan_weights = original;
    nan_weights[3] = NAN;
    CHECK(throws([&] { w.set_weights(nan_weights); }, "not finite"));
    CHECK(w.get_weights() == doubled);

    // NerlTensor wire shape of the flat weights.
    CHECK((wire_shape_for_flat(75, NerlTensorType::Float) == Shape{75}));
    const Shape big = wire_shape_for_flat((size_t(1) << 24) + 2, NerlTensorType::Float); // > 2^24: folded into X * Y
    CHECK(big.size() == 2 && big[0] * big[1] == (int64_t(1) << 24) + 2 && big[0] <= (int64_t(1) << 24));
    // Encode / view round trip with folded dims.
    const std::vector<float> data(2 * 3 * 4 * 5, 1.5F);
    const NerlDims dims = nerltensor_dims_of({2, 3, 4, 5});
    CHECK((dims == NerlDims{2, 3, 20}));
    std::vector<unsigned char> enc(encoded_size(data.size(), NerlTensorType::Float16));
    encode_floats(data.data(), data.size(), dims, NerlTensorType::Float16, enc.data());
    const NerlTensorView v = view_nerltensor(enc.data(), enc.size(), NerlTensorType::Float16);
    CHECK(v.num_elements == data.size() && (v.shape() == Shape{2, 3, 20}));
}

void test_update_params_and_labels_count()
{
    TrainParamsMap p = mlp_params();
    NerlWorkerOnnx w(3, "", p);
    w.update_train_params({{"lr", "0.05"}, {"epochs", "2"}, {"optimizer", "adam"}}); // optimizer ignored (fixed by artifacts)
    CHECK(throws([&] { w.update_train_params({{"epochs", "0"}}); }, "epochs"));
    CHECK(w.get_distributed_system_train_labels_count()->empty());
}

/// On-device training (ONNX Runtime training builds only). Artifacts of a 5 -> 8 -> 3
/// logits MLP (input "input", output "output", CrossEntropy) generated with
/// src_py/onnxTools/generate_training_artifacts.py, in $NERL_ONNX_TRAINING_ARTIFACTS
/// together with the inference model model.onnx.
void test_training()
{
    const char *dir = std::getenv("NERL_ONNX_TRAINING_ARTIFACTS");
    if (!training_api_available() || !dir)
    {
        std::cout << "       skipped (needs a training build and NERL_ONNX_TRAINING_ARTIFACTS)" << std::endl;
        return;
    }
    const std::string d = dir;
    TrainParamsMap p = {{"model_path", d + "/model.onnx"},
                        {"training_model", d + "/training_model.onnx"},
                        {"eval_model", d + "/eval_model.onnx"},
                        {"optimizer_model", d + "/optimizer_model.onnx"},
                        {"checkpoint", d + "/checkpoint"},
                        {"input_tensor_shape", "[30, 5]"},
                        {"labels_shape", "[30, 3]"},
                        {"lr", "0.05"},
                        {"execution_provider", "cpu"}};
    // 3 separable blobs: class c has feature c shifted by +3; rows [5 features | one-hot]
    auto make_batch = [](int seed, std::vector<int> &classes) {
        std::vector<float> rows;
        classes.clear();
        uint32_t state = static_cast<uint32_t>(seed) * 2654435761U + 1;
        auto rnd = [&]() {
            state = state * 1664525U + 1013904223U;
            return static_cast<float>(state >> 8) / 16777216.0F - 0.5F;
        };
        for (int s = 0; s < 30; s++)
        {
            const int c = s % 3;
            classes.push_back(c);
            for (int f = 0; f < 5; f++) rows.push_back(rnd() + (f == c ? 3.0F : 0.0F));
            for (int k = 0; k < 3; k++) rows.push_back(k == c ? 1.0F : 0.0F);
        }
        return rows;
    };
    NerlWorkerOnnx a(3, "", p); // weighted federated client: label counts recorded
    CHECK(a.trainable() && a.info().kind == "training");
    std::vector<int> classes;
    float first = 0, last = 0;
    for (int step = 0; step < 60; step++)
    {
        const std::vector<unsigned char> bin = nerltensor_of(make_batch(step, classes), 30, NerlTensorType::Float);
        const NerlWorkerOnnx::TrainResult r = a.train_batch(view_nerltensor(bin.data(), bin.size(), NerlTensorType::Float));
        CHECK(r.finite);
        if (step == 0) first = r.loss;
        last = r.loss;
    }
    std::cout << "       loss " << first << " -> " << last << std::endl;
    CHECK(last < first * 0.5F);
    CHECK((*a.get_distributed_system_train_labels_count() == std::vector<int>{10, 10, 10}));

    // Predict through the exported inference model: inputs | labels rows, labels dropped.
    const std::vector<float> test_rows = make_batch(1000, classes);
    const OnnxRunResult pred = predict(a, test_rows, 30);
    CHECK((pred.shape == Shape{30, 3}));
    int correct = 0;
    for (int s = 0; s < 30; s++)
    {
        const auto *row = pred.values.data() + s * 3;
        correct += static_cast<int>(std::max_element(row, row + 3) - row) == classes[static_cast<size_t>(s)];
    }
    std::cout << "       accuracy " << correct << "/30" << std::endl;
    CHECK(correct >= 27);

    // Federated weights: trainable parameters, FedAvg into a fresh worker.
    const std::vector<float> wa = a.get_weights();
    CHECK(static_cast<int64_t>(wa.size()) == a.param_count() && wa.size() == 75);
    NerlWorkerOnnx b(0, "", p);
    const std::vector<float> wb = b.get_weights();
    std::vector<float> avg(wa.size());
    for (size_t i = 0; i < wa.size(); i++) avg[i] = 0.5F * (wa[i] + wb[i]);
    b.set_weights(avg);
    CHECK(b.get_weights() == avg);
    b.set_weights(wa);
    CHECK(max_abs_diff(predict(b, test_rows, 30).values, std::vector<double>(pred.values.begin(), pred.values.end())) < 1e-5);
    CHECK(throws([&] { b.set_weights(std::vector<float>(10, 0.0F)); }, "set_weights"));

    // Export the trained model and reload it as an inference-only worker.
    const std::string saved = private_temp_file("_trained.onnx");
    a.save_model(saved);
    NerlWorkerOnnx inf(0, "", {{"model_path", saved}, {"input_tensor_shape", "[30, 5]"}, {"labels_shape", "[30, 3]"}, {"execution_provider", "cpu"}});
    CHECK(max_abs_diff(predict(inf, test_rows, 30).values, std::vector<double>(pred.values.begin(), pred.values.end())) < 1e-5);
    std::remove(saved.c_str());

    // Runtime lr update and a float16 training batch.
    a.update_train_params({{"lr", "0.01"}});
    const std::vector<unsigned char> half = nerltensor_of(make_batch(7, classes), 30, NerlTensorType::Float16);
    CHECK(a.train_batch(view_nerltensor(half.data(), half.size(), NerlTensorType::Float16)).finite);
}

bool starts_with(const std::string &s, const std::string &prefix) { return s.compare(0, prefix.size(), prefix) == 0; }

bool is_private_0700_dir(const std::string &path)
{
    struct stat st{};
    return ::lstat(path.c_str(), &st) == 0 && S_ISDIR(st.st_mode) && st.st_uid == ::geteuid() && (st.st_mode & 0777) == 0700;
}

std::string parent_dir(const std::string &path) { return path.substr(0, path.find_last_of('/')); }

/// Temporary model files live in a private mkdtemp directory, never at a predictable shared path.
void test_private_temp_dir()
{
    char base_buf[] = "/tmp/nerlnet-onnx-test-XXXXXX";
    CHECK(::mkdtemp(base_buf) != nullptr);
    const std::string base = base_buf;
    const std::string runtime = base + "/run";
    const std::string tmp = base + "/tmp";
    CHECK(::mkdir(runtime.c_str(), 0700) == 0);
    CHECK(::mkdir(tmp.c_str(), 0700) == 0);

    // A private runtime root is preferred over TMPDIR.
    const std::string a = create_private_temp_dir(runtime, tmp);
    const std::string b = create_private_temp_dir(runtime + "/", tmp);
    CHECK(starts_with(a, runtime + "/nerlnet-onnx-") && is_private_0700_dir(a));
    CHECK(starts_with(b, runtime + "/nerlnet-onnx-") && a != b);

    // Unset, missing, group/other-writable or symlinked runtime roots fall back to TMPDIR.
    const std::string c = create_private_temp_dir("", tmp);
    CHECK(parent_dir(c) == tmp && is_private_0700_dir(c));
    CHECK(parent_dir(create_private_temp_dir(base + "/missing", tmp)) == tmp);
    const std::string shared = base + "/shared";
    CHECK(::mkdir(shared.c_str(), 0700) == 0 && ::chmod(shared.c_str(), 0777) == 0);
    CHECK(!is_private_dir_candidate(shared));
    CHECK(parent_dir(create_private_temp_dir(shared, tmp)) == tmp);
    const std::string link = base + "/link";
    CHECK(::symlink(runtime.c_str(), link.c_str()) == 0);
    CHECK(!is_private_dir_candidate(link));
    CHECK(parent_dir(create_private_temp_dir(link, tmp)) == tmp);
    CHECK(throws([&] { create_private_temp_dir("", base + "/no/such/dir"); }, "private temporary directory"));

    // Process directory: created once, re-created (from $NERLNET_RUNTIME_DIR) when removed; files are unique.
    const std::string earlier = private_temp_dir(); // earlier tests already created it (from TMPDIR)
    CHECK(is_private_0700_dir(earlier) && private_temp_dir() == earlier);
    CHECK(::rmdir(earlier.c_str()) == 0);            // empty: every test removed its files
    const char *old_runtime = std::getenv("NERLNET_RUNTIME_DIR");
    const std::string saved = old_runtime ? old_runtime : "";
    ::setenv("NERLNET_RUNTIME_DIR", runtime.c_str(), 1);
    const std::string dir = private_temp_dir();
    CHECK(parent_dir(dir) == runtime && is_private_0700_dir(dir));
    CHECK(private_temp_dir() == dir);
    const std::string f1 = private_temp_file(".onnx");
    const std::string f2 = private_temp_file(".onnx");
    CHECK(parent_dir(f1) == dir && parent_dir(f2) == dir && f1 != f2);
    CHECK(f1.size() > 5 && f1.compare(f1.size() - 5, 5, ".onnx") == 0);
    CHECK(::rmdir(dir.c_str()) == 0);
    const std::string recreated = private_temp_dir();
    CHECK(recreated != dir && is_private_0700_dir(recreated));
    if (old_runtime) ::setenv("NERLNET_RUNTIME_DIR", saved.c_str(), 1); else ::unsetenv("NERLNET_RUNTIME_DIR");

    CHECK(std::system(("rm -rf '" + base + "'").c_str()) == 0);
}

/// Exit status of a child process that runs body() and then exit(0)s with ONNX Runtime alive.
int child_exit_status(const std::function<void()> &body)
{
    std::cout.flush();
    const pid_t pid = fork();
    if (pid == 0)
    {
        if (!std::freopen("/dev/null", "w", stdout) || !std::freopen("/dev/null", "w", stderr)) _exit(3);
        try
        {
            body();
        }
        catch (...)
        {
            _exit(2);
        }
        std::exit(0); // runs atexit handlers and static destructors, like halt() of the BEAM
    }
    int status = 0;
    if (pid < 0 || waitpid(pid, &status, 0) != pid) return -1;
    return WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
}

/// Process shutdown with live workers must not abort (ONNX Runtime static destruction order).
/// Runs in forked children before the parent touches ONNX Runtime.
void test_clean_process_exit()
{
    // Worker held by a static created after the Env: destroyed before the exit handler.
    CHECK(child_exit_status([] {
              configure_onnx_runtime();
              static std::unique_ptr<NerlWorkerOnnx> worker;
              worker = std::make_unique<NerlWorkerOnnx>(0, "", mlp_params());
              (void)predict(*worker, std::vector<float>(10, 0.5F), 2);
          }) == 0);
    // Worker held by a static created before the Env (like a registry another NIF created first):
    // destroyed after the exit handler, so the worker must leak its sessions.
    CHECK(child_exit_status([] {
              static std::unique_ptr<NerlWorkerOnnx> early;
              configure_onnx_runtime();
              early = std::make_unique<NerlWorkerOnnx>(0, "", mlp_params());
              (void)predict(*early, std::vector<float>(10, 0.5F), 2);
          }) == 0);
    // Only the Env (no worker).
    CHECK(child_exit_status([] { configure_onnx_runtime(); }) == 0);
}

} // namespace

int main(int argc, char **argv)
{
    if (argc > 1) g_assets = argv[1];
    run("clean process exit with live workers (forked)", test_clean_process_exit);
    configure_onnx_runtime();
    std::cout << "ONNX Runtime " << ort_version() << ", assets: " << g_assets << std::endl;
    run("config parsing", test_config);
    run("onnx model reader", test_model_reader);
    run("predict vs numpy reference", test_predict_reference);
    run("train accuracy (argmax)", test_train_accuracy);
    run("dynamic batch", test_dynamic_batch);
    run("labels dropped / layout", test_labels_dropped_and_layout);
    run("quantized inputs (float16, bfloat16, uint8)", test_quantized_inputs);
    run("fixed batch chunking", test_fixed_batch_chunking);
    run("external data model", test_external_data_model);
    run("conv model", test_conv_model);
    run("execution provider fallback", test_execution_provider_fallback);
    run("error paths", test_error_paths);
    run("training availability", test_training_availability);
    run("weights exchange (federated)", test_weights_exchange);
    run("train params update / label counts", test_update_params_and_labels_count);
    run("on-device training (training builds)", test_training);
    run("private temporary model directory", test_private_temp_dir);
    std::cout << g_checks << " checks, " << g_failures << " failures" << std::endl;
    return g_failures == 0 ? 0 : 1;
}
