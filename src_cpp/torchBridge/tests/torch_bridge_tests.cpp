/*****************************************************
 * Authors: David Leon
 *
 * Native unit tests of the libtorch workers bridge (torchBridgeCore).
 *
 *   cmake --build <build> --target torch_bridge_tests
 *   <build>/src_cpp/torchBridge/torch_bridge_tests [filter]
 *
 * Covers: layer-spec DSL parsing / errors, every DSL layer, forward shapes of
 * MLP / CNN / LSTM / GRU / Transformer specs, training convergence, federated
 * weights exchange, FedProx proximal term, quantized (compact) NerlTensor decoding, model_dtype
 * policies, devices, checkpoints and runtime train params updates.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include <cmath>
#include <cstdio>
#include <functional>
#include <map>
#include <set>
#include <string>
#include <vector>

#include "NerlWorkerTorch.h"
#include "TorchDevice.h"
#include "TorchLrScheduler.h"
#include "TorchModelBuilder.h"
#include "TorchOptim.h"
#include "TorchTensorCodec.h"
#include "optimizer_reference_data.h"
#include "../common/trainAccuracy.h"

using namespace nerlnet::torchbridge;

namespace
{

// ---------------------------------------------------------------------------
// Minimal test harness
// ---------------------------------------------------------------------------
int g_checks = 0, g_failures = 0;

#define EXPECT(cond)                                                                \
    do                                                                             \
    {                                                                              \
        g_checks++;                                                                \
        if (!(cond))                                                               \
        {                                                                          \
            g_failures++;                                                          \
            std::fprintf(stderr, "  FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
        }                                                                          \
    } while (0)

/// Runs f and returns the exception message ("" if nothing was thrown).
template <typename F>
std::string error_of(F &&f)
{
    try
    {
        f();
    }
    catch (const c10::Error &e)
    {
        return e.what_without_backtrace();
    }
    catch (const std::exception &e)
    {
        return e.what();
    }
    return "";
}

bool contains(const std::string &text, const std::string &part) { return text.find(part) != std::string::npos; }

#define EXPECT_THROWS_WITH(expr, part)                                                              \
    do                                                                                             \
    {                                                                                              \
        const std::string _msg = error_of([&] { expr; });                                          \
        EXPECT(!_msg.empty() && contains(_msg, part));                                              \
        if (_msg.empty() || !contains(_msg, part))                                                 \
            std::fprintf(stderr, "    expected error containing '%s', got '%s'\n", part, _msg.c_str()); \
    } while (0)

std::vector<int64_t> sizes(const TorchTensor &t) { return t.sizes().vec(); }

/// A NerlTensor binary holding rows (N, F) in wire type t, decoded back zero-copy (the NIF path).
struct WireBatch
{
    std::vector<unsigned char> bytes;
    DecodedNerlTensor decoded;
};

WireBatch to_wire(const TorchTensor &rows, NerlTensorType t)
{
    WireBatch wb;
    wb.bytes = encode_nerltensor(rows, t);
    wb.decoded = decode_nerltensor(wb.bytes.data(), wb.bytes.size(), t);
    return wb;
}

/// Two well separated gaussian blobs: [x0..x3 | one-hot(2)].
TorchTensor blobs_batch(int64_t n, int64_t seed)
{
    torch::manual_seed(static_cast<uint64_t>(seed));
    TorchTensor cls = torch::randint(0, 2, {n}, torch::kLong);
    TorchTensor centers = torch::where(cls.unsqueeze(1) == 1, torch::full({n, 4}, 2.0), torch::full({n, 4}, -2.0));
    TorchTensor x = centers + 0.5 * torch::randn({n, 4});
    TorchTensor y = torch::nn::functional::one_hot(cls, 2).to(torch::kFloat);
    return torch::cat({x, y}, 1);
}

TrainParamsMap mlp_params()
{
    return {{"model_spec", "linear(in=4,out=16); relu(); linear(in=16,out=2)"},
            {"input_tensor_shape", "[32, 4]"},
            {"labels_shape", "[32, 2]"},
            {"lr", "0.01"},
            {"optimizer", "adam"},
            {"loss", "cross_entropy"},
            {"seed", "7"}};
}

// ---------------------------------------------------------------------------
// DSL parsing
// ---------------------------------------------------------------------------
void test_dsl_parse()
{
    auto layers = parse_model_spec("conv2d(in=1,out=16,k=3,padding=1); relu(); maxpool2d(k=2);\n flatten(); linear(in=3136,out=10); log_softmax(dim=1)");
    EXPECT(layers.size() == 6);
    EXPECT(layers[0].name == "conv2d" && layers[0].args.at("padding") == "1");
    EXPECT(layers[1].name == "relu" && layers[1].args.empty());
    EXPECT(layers[3].line == 2);
    EXPECT(layers[5].args.at("dim") == "1");

    // comments, trailing ';', bare names, upper case
    layers = parse_model_spec("# mlp\nLinear(IN=4, out=2); # hidden\n ReLU;");
    EXPECT(layers.size() == 2 && layers[0].args.at("in") == "4" && layers[1].name == "relu");

    // newlines separate layers too (NerlDesigner multi-line format)
    layers = parse_model_spec("conv2d(in=1,out=4,k=3x3)\nrelu()\n\nflatten();\nlinear(in=4,out=2)");
    EXPECT(layers.size() == 4 && layers[3].name == "linear" && layers[3].line == 5);

    EXPECT_THROWS_WITH(parse_model_spec(""), "empty");
    EXPECT_THROWS_WITH(parse_model_spec("linear(in=4,out=2) relu()"), "line 1, column 20");
    EXPECT_THROWS_WITH(parse_model_spec("linear(in=4,out=2); relu(\n"), "expected a key");
    EXPECT_THROWS_WITH(parse_model_spec("linear(in=4 out=2)"), "expected ',' or ')'");
    EXPECT_THROWS_WITH(parse_model_spec("linear(in=,out=2)"), "missing value for key 'in'");
    EXPECT_THROWS_WITH(parse_model_spec("linear(in=4,in=2)"), "duplicate key 'in'");
    EXPECT_THROWS_WITH(parse_model_spec("relu();\n  linear(in 4)"), "line 2, column 13");
    EXPECT(parse_int_list("1x28x28", "t") == (std::vector<int64_t>{1, 28, 28}));
    EXPECT(parse_int_list("-1", "t") == (std::vector<int64_t>{-1}));
    EXPECT_THROWS_WITH(parse_int_list("1xax3", "t"), "not an integer");
}

void test_dsl_semantic_errors()
{
    EXPECT_THROWS_WITH(build_spec_model("linera(in=4,out=2)"), "did you mean 'linear'");
    EXPECT_THROWS_WITH(build_spec_model("relu(); linear(in=4,outs=2)"), "unknown key 'outs'");
    EXPECT_THROWS_WITH(build_spec_model("relu(); linear(in=4,outs=2)"), "layer 1");
    EXPECT_THROWS_WITH(build_spec_model("linear(in=4)"), "missing required key 'out'");
    EXPECT_THROWS_WITH(build_spec_model("linear(in=four,out=2)"), "must be an integer");
    EXPECT_THROWS_WITH(build_spec_model("linear(in=0,out=2)"), "must be > 0");
    EXPECT_THROWS_WITH(build_spec_model("dropout(p=1.5)"), "[0, 1)");
    EXPECT_THROWS_WITH(build_spec_model("gelu(approx=fast)"), "none|tanh");
    EXPECT_THROWS_WITH(build_spec_model("multihead_attention(dim=10,heads=3)"), "divisible");
    EXPECT_THROWS_WITH(build_spec_model("relu(x=1)"), "takes no keys");
    EXPECT_THROWS_WITH(build_spec_model("permute(dims=0x2x2)"), "permutation");
    EXPECT_THROWS_WITH(build_spec_model("conv2d(in=1,out=2,k=3x3x3)"), "1 or 2 values");
    EXPECT_THROWS_WITH(build_spec_model("conv1d(in=1,out=2,k=3,padding=-1)"), "must be >= 0");
    EXPECT_THROWS_WITH(build_spec_model("maxpool2d(stride=2)"), "missing required key 'k'");

    // dry run names the failing layer
    SpecModel model = build_spec_model("linear(in=5,out=3); relu(); linear(in=4,out=2)");
    EXPECT_THROWS_WITH(dry_run(model, {5}), "layer 2");
    EXPECT_THROWS_WITH(dry_run(model, {5}), "input shape [2, 3]");
}

// ---------------------------------------------------------------------------
// Every layer of the DSL builds and runs
// ---------------------------------------------------------------------------
void test_every_layer()
{
    struct Case
    {
        std::string spec;
        std::vector<int64_t> sample;
        std::vector<int64_t> expected; // output shape incl. batch 2 (empty = do not check)
    };
    const std::vector<Case> cases = {
        {"linear(in=4,out=3,bias=0)", {4}, {2, 3}},
        {"bilinear(in1=3,in2=2,out=4)", {5}, {2, 4}},
        {"conv1d(in=2,out=4,k=3,padding=1)", {2, 8}, {2, 4, 8}},
        {"conv2d(in=1,out=4,k=3,stride=2,dilation=1,groups=1)", {1, 9, 9}, {2, 4, 4, 4}},
        {"conv3d(in=1,out=2,k=2)", {1, 4, 4, 4}, {2, 2, 3, 3, 3}},
        {"conv_transpose1d(in=2,out=3,k=2,stride=2)", {2, 4}, {2, 3, 8}},
        {"conv_transpose2d(in=2,out=1,k=3,stride=2,padding=1,output_padding=1)", {2, 4, 4}, {2, 1, 8, 8}},
        {"conv2d(in=1,out=2,k=3x1,stride=1x2,padding=1x0)", {1, 6, 6}, {2, 2, 6, 3}},
        {"maxpool2d(k=2x1)", {1, 4, 4}, {2, 1, 2, 4}},
        {"adaptive_avgpool2d(out=2x3)", {3, 6, 6}, {2, 3, 2, 3}},
        {"maxpool1d(k=2)", {3, 8}, {2, 3, 4}},
        {"maxpool2d(k=2,stride=1)", {1, 4, 4}, {2, 1, 3, 3}},
        {"maxpool3d(k=2)", {1, 4, 4, 4}, {2, 1, 2, 2, 2}},
        {"avgpool1d(k=2)", {3, 8}, {2, 3, 4}},
        {"avgpool2d(k=2,padding=1)", {1, 4, 4}, {2, 1, 3, 3}},
        {"avgpool3d(k=2)", {1, 4, 4, 4}, {2, 1, 2, 2, 2}},
        {"adaptive_avgpool1d(out=2)", {3, 9}, {2, 3, 2}},
        {"adaptive_avgpool2d(out=1)", {3, 5, 5}, {2, 3, 1, 1}},
        {"adaptive_maxpool1d(out=3)", {2, 9}, {2, 2, 3}},
        {"adaptive_maxpool2d(out=2)", {2, 6, 6}, {2, 2, 2, 2}},
        {"batchnorm1d(features=4,eps=1e-3,momentum=0.2)", {4}, {2, 4}},
        {"batchnorm2d(features=3)", {3, 4, 4}, {2, 3, 4, 4}},
        {"batchnorm3d(features=2)", {2, 2, 2, 2}, {2, 2, 2, 2, 2}},
        {"layernorm(shape=4,eps=1e-6)", {3, 4}, {2, 3, 4}},
        {"groupnorm(groups=2,channels=4)", {4, 3}, {2, 4, 3}},
        {"instancenorm1d(features=3)", {3, 5}, {2, 3, 5}},
        {"instancenorm2d(features=3)", {3, 4, 4}, {2, 3, 4, 4}},
        {"dropout(p=0.2)", {4}, {2, 4}},
        {"dropout2d()", {3, 4, 4}, {2, 3, 4, 4}},
        {"alpha_dropout(p=0.1)", {4}, {2, 4}},
        {"flatten()", {2, 3, 4}, {2, 24}},
        {"flatten(start=2,end=-1)", {2, 3, 4}, {2, 2, 12}},
        {"unflatten(dim=1,shape=2x3)", {6}, {2, 2, 3}},
        {"reshape(shape=1x28x28)", {784}, {2, 1, 28, 28}},
        {"reshape(shape=-1x4)", {8}, {2, 2, 4}},
        {"permute(dims=0x2x1)", {3, 5}, {2, 5, 3}},
        {"embedding(num=10,dim=4,padding_idx=0)", {6}, {2, 6, 4}},
        {"lstm(in=3,hidden=5)", {7, 3}, {2, 7, 5}},
        {"lstm(in=3,hidden=5,layers=2,bidirectional=1,dropout=0.1,out=last)", {7, 3}, {2, 10}},
        {"gru(in=3,hidden=4,out=last)", {6, 3}, {2, 4}},
        {"rnn(in=1,hidden=4,nonlinearity=relu)", {6}, {2, 6, 4}},
        {"multihead_attention(dim=8,heads=2,dropout=0.1)", {5, 8}, {2, 5, 8}},
        {"positional_encoding(dim=7,max_len=10)", {5, 7}, {2, 5, 7}},
        {"transformer_encoder(d_model=8,nhead=2,ff=16,layers=2,dropout=0,activation=gelu,norm_first=1)", {5, 8}, {2, 5, 8}},
        {"seq_pool(mode=mean)", {5, 8}, {2, 8}},
        {"seq_pool(mode=max)", {5, 8}, {2, 8}},
        {"seq_pool(mode=last)", {5, 8}, {2, 8}},
        {"seq_pool(mode=first,dim=1)", {5, 8}, {2, 8}},
        {"seq_pool(mode=sum,dim=2)", {5, 8}, {2, 5}},
        {"scaling(method=minmax)", {4}, {2, 4}},
        {"scaling(method=meanstd)", {4}, {2, 4}},
        {"scaling(method=image_minmax)", {1, 4, 4}, {2, 1, 4, 4}},
        {"unscaling(method=meanstd,mean=3,std=2)", {4}, {2, 4}},
        {"bounding(min=-1,max=1)", {4}, {2, 4}},
        {"relu()", {4}, {2, 4}},
        {"relu6()", {4}, {2, 4}},
        {"leaky_relu(slope=0.2)", {4}, {2, 4}},
        {"prelu(params=4)", {4}, {2, 4}},
        {"elu(alpha=0.5)", {4}, {2, 4}},
        {"selu()", {4}, {2, 4}},
        {"celu(alpha=2)", {4}, {2, 4}},
        {"gelu(approx=tanh)", {4}, {2, 4}},
        {"silu()", {4}, {2, 4}},
        {"mish()", {4}, {2, 4}},
        {"sigmoid()", {4}, {2, 4}},
        {"tanh()", {4}, {2, 4}},
        {"hardtanh(min=-2,max=2)", {4}, {2, 4}},
        {"hardswish()", {4}, {2, 4}},
        {"hardsigmoid()", {4}, {2, 4}},
        {"softplus(beta=2)", {4}, {2, 4}},
        {"softsign()", {4}, {2, 4}},
        {"tanhshrink()", {4}, {2, 4}},
        {"softmax(dim=1)", {4}, {2, 4}},
        {"log_softmax()", {4}, {2, 4}},
        {"identity()", {4}, {2, 4}},
    };

    std::set<std::string> covered;
    for (const Case &c : cases)
    {
        const std::string err = error_of([&] {
            SpecModel model = build_spec_model(c.spec);
            covered.insert(model.layers.front().name);
            const auto out = dry_run(model, c.sample);
            if (!c.expected.empty() && out != c.expected)
            {
                throw std::runtime_error("output shape " + c10::str(c10::IntArrayRef(out)) + ", expected " +
                                         c10::str(c10::IntArrayRef(c.expected)));
            }
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    layer case '%s': %s\n", c.spec.c_str(), err.c_str());
    }
    for (const auto &sig : supported_layers())
    {
        EXPECT(covered.count(sig.name) == 1);
        if (!covered.count(sig.name)) std::fprintf(stderr, "    layer '%s' has no test case\n", sig.name.c_str());
    }
}

/// Values of the legacy (OpenNN style) layers used by converted worker definitions.
void test_legacy_layers()
{
    { // layer values (no autograd)
        torch::NoGradGuard no_grad;
        const TorchTensor x = torch::tensor({1.0F, 10.0F, 3.0F, 30.0F, 5.0F, 50.0F}).reshape({3, 2}); // 3 samples, 2 features
        auto run = [](const std::string &spec, const TorchTensor &in) { return build_spec_model(spec).sequential->forward(in); };

        const TorchTensor mm = run("scaling(method=minmax)", x);
        EXPECT(torch::allclose(mm, torch::tensor({-1.0F, -1.0F, 0.0F, 0.0F, 1.0F, 1.0F}).reshape({3, 2})));
        EXPECT(torch::allclose(run("scaling(method=minmax,min=0,max=1)", x).select(0, 2), torch::ones({2})));
        const TorchTensor ms = run("scaling(method=meanstd)", x);
        EXPECT(torch::allclose(ms.mean(0), torch::zeros({2}), 1e-5, 1e-5) && torch::allclose(ms.std(0, false), torch::ones({2}), 1e-4, 1e-4));
        EXPECT(torch::allclose(run("scaling(method=std)", x).std(0, false), torch::ones({2}), 1e-4, 1e-4));
        EXPECT(torch::allclose(run("scaling(method=log)", x).select(0, 0), torch::zeros({2})));
        EXPECT(torch::allclose(run("scaling(method=image_minmax)", torch::full({1, 2}, 255.0)), torch::ones({1, 2})));
        EXPECT(torch::equal(run("scaling(method=none)", x), x));
        // a single sample has no spread: finite output
        EXPECT(torch::isfinite(run("scaling(method=meanstd)", x.narrow(0, 0, 1))).all().item<bool>());

        EXPECT(torch::equal(run("unscaling(method=meanstd)", x), x)); // no stats configured -> identity
        EXPECT(torch::allclose(run("unscaling(method=meanstd,mean=1,std=2)", x), x * 2 + 1));
        EXPECT(torch::allclose(run("unscaling(method=minmax,min=0,max=10)", torch::tensor({-1.0F, 1.0F}).reshape({1, 2})),
                               torch::tensor({0.0F, 10.0F}).reshape({1, 2})));
        // scaling(minmax) followed by unscaling with the same statistics restores the values
        EXPECT(torch::allclose(run("unscaling(method=log,min=1)", run("scaling(method=log)", x.narrow(1, 0, 1))), x.narrow(1, 0, 1), 1e-5, 1e-5));
        EXPECT(torch::equal(run("bounding(min=2,max=20)", x), x.clamp(2, 20)));
        EXPECT(torch::equal(run("bounding(max=4)", x), x.clamp_max(4)));
        EXPECT_THROWS_WITH(build_spec_model("scaling(method=zscore)"), "minmax");
        EXPECT_THROWS_WITH(build_spec_model("unscaling(method=image_minmax)"), "none|minmax|meanstd|std|log");
        EXPECT_THROWS_WITH(build_spec_model("bounding(min=3,max=1)"), "min must be <= max");
    }

    // an OpenNN style perceptron (scaling -> dense -> probabilistic) trains
    auto params = mlp_params();
    params["model_spec"] = "scaling(method=meanstd); linear(in=4,out=8); tanh(); linear(in=8,out=2); softmax(dim=1); bounding(min=0,max=1)";
    params["loss"] = "mse";
    NerlWorkerTorch worker(0, "", params);
    WireBatch wb = to_wire(blobs_batch(32, 21), NerlTensorType::Float);
    EXPECT(worker.train_batch(wb.decoded.tensor).finite);
}

// ---------------------------------------------------------------------------
// Forward shapes of complete architectures
// ---------------------------------------------------------------------------
void test_architectures()
{
    struct Arch
    {
        const char *name;
        std::string spec;
        std::vector<int64_t> sample;
        std::vector<int64_t> expected;
    };
    const std::vector<Arch> archs = {
        {"MLP", "linear(in=8,out=32); relu(); dropout(p=0.1); linear(in=32,out=3); softmax(dim=1)", {8}, {2, 3}},
        {"CNN", "reshape(shape=1x28x28); conv2d(in=1,out=16,k=3,padding=1); batchnorm2d(features=16); relu(); maxpool2d(k=2);"
                "flatten(); linear(in=3136,out=10); log_softmax(dim=1)",
         {784}, {2, 10}},
        {"LSTM", "reshape(shape=20x3); lstm(in=3,hidden=16,layers=2,out=last); linear(in=16,out=4)", {60}, {2, 4}},
        {"GRU", "reshape(shape=20x3); gru(in=3,hidden=8,bidirectional=1); seq_pool(mode=mean); linear(in=16,out=1)", {60}, {2, 1}},
        {"Transformer", "embedding(num=50,dim=16); positional_encoding(dim=16,max_len=64); "
                        "transformer_encoder(d_model=16,nhead=4,ff=32,layers=2,dropout=0.1,activation=gelu); "
                        "seq_pool(mode=mean); linear(in=16,out=3)",
         {12}, {2, 3}},
    };
    for (const Arch &a : archs)
    {
        const std::string err = error_of([&] {
            SpecModel model = build_spec_model(a.spec);
            const auto out = dry_run(model, a.sample);
            if (out != a.expected) throw std::runtime_error("output shape " + c10::str(c10::IntArrayRef(out)));
            // a training step through autograd works too
            model.sequential->train();
            TorchTensor x = a.spec.rfind("embedding", 0) == 0 ? torch::randint(0, 50, {4, a.sample[0]}).to(torch::kFloat)
                                                              : torch::randn(std::vector<int64_t>{4, a.sample[0]});
            model.sequential->forward(x).sum().backward();
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    %s: %s\n", a.name, err.c_str());
    }
}

/// The torch presets of NerlDesigner (src_rs/nerl_model/src/presets.rs) with its default train params.
void test_designer_presets()
{
    struct Preset
    {
        const char *name;
        std::string spec;
        const char *loss;
        std::string input_shape;  // incl. batch
        std::string labels_shape; // incl. batch
        int64_t token_range;      // > 0: inputs are token ids
    };
    const std::vector<Preset> presets = {
        {"mlp", "linear(in=5,out=32); relu(); dropout(p=0.1); linear(in=32,out=3); log_softmax(dim=1)", "nll", "[50, 5]", "[50, 3]", 0},
        {"cnn", "conv2d(in=1,out=16,k=3,padding=1); batchnorm2d(features=16); relu(); maxpool2d(k=2); conv2d(in=16,out=32,k=3,padding=1); "
                "relu(); maxpool2d(k=2); flatten(); linear(in=1568,out=128); relu(); dropout(p=0.25); linear(in=128,out=10); log_softmax(dim=1)",
         "nll", "[50, 1, 28, 28]", "[50, 10]", 0},
        {"lstm", "lstm(in=5,hidden=64,layers=2,dropout=0.1,out=last); linear(in=64,out=1)", "mse", "[50, 20, 5]", "[50, 1]", 0},
        {"gru", "gru(in=8,hidden=32,bidirectional=1,out=last); linear(in=64,out=4); log_softmax(dim=1)", "nll", "[50, 30, 8]", "[50, 4]", 0},
        {"transformer", "embedding(num=10000,dim=64); positional_encoding(dim=64,max_len=512); transformer_encoder(d_model=64,nhead=4,ff=128,"
                        "layers=2,dropout=0.1,activation=gelu); seq_pool(mode=mean); linear(in=64,out=2); log_softmax(dim=1)",
         "nll", "[50, 128]", "[50, 2]", 10000},
        {"autoencoder", "linear(in=10,out=32); relu(); linear(in=32,out=8); relu(); linear(in=8,out=32); relu(); linear(in=32,out=10); sigmoid()",
         "mse", "[50, 10]", "[50, 10]", 0},
    };
    for (const Preset &p : presets)
    {
        const std::string err = error_of([&] {
            TrainParamsMap params = {{"model_spec", p.spec}, {"lr", "0.001"}, {"epochs", "1"}, {"optimizer", "adam"}, {"loss", p.loss},
                                     {"batch_size", "50"}, {"input_tensor_shape", p.input_shape}, {"labels_shape", p.labels_shape},
                                     {"labels_offset", "default"}, {"w_init_rand", "True"}, {"device", "cpu"}};
            NerlWorkerTorch worker(0, "", params);
            const auto in = parse_shape_value(p.input_shape), lab = parse_shape_value(p.labels_shape);
            int64_t in_span = 1, lab_span = 1;
            for (size_t i = 1; i < in.size(); i++) in_span *= in[i];
            for (size_t i = 1; i < lab.size(); i++) lab_span *= lab[i];
            TorchTensor inputs = p.token_range > 0 ? torch::randint(0, p.token_range, {8, in_span}).to(torch::kFloat) : torch::randn({8, in_span});
            TorchTensor labels = torch::nn::functional::one_hot(torch::randint(0, lab_span, {8}, torch::kLong), lab_span).to(torch::kFloat);
            if (lab_span == 1) labels = torch::rand({8, 1});
            WireBatch wb = to_wire(torch::cat({inputs, labels}, 1), NerlTensorType::Float);
            if (!worker.train_batch(wb.decoded.tensor).finite) throw std::runtime_error("non finite loss");
            WireBatch probe = to_wire(inputs, NerlTensorType::Float);
            const TorchTensor pred = worker.predict_batch(probe.decoded.tensor);
            if (pred.size(0) != 8 || pred.numel() != 8 * lab_span) throw std::runtime_error("prediction shape " + c10::str(pred.sizes()));
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    preset %s: %s\n", p.name, err.c_str());
    }
}

// ---------------------------------------------------------------------------
// Training
// ---------------------------------------------------------------------------
void test_training_converges()
{
    NerlWorkerTorch worker(0, "", mlp_params());
    const TorchTensor eval = blobs_batch(64, 1000);
    auto eval_loss = [&] {
        WireBatch wb = to_wire(eval.narrow(1, 0, 4).contiguous(), NerlTensorType::Float);
        TorchTensor logits = worker.predict_batch(wb.decoded.tensor);
        return torch::nn::functional::cross_entropy(logits, eval.narrow(1, 4, 2).argmax(1)).item<float>();
    };
    const float before = eval_loss();
    float last = 0;
    for (int i = 0; i < 40; i++)
    {
        WireBatch wb = to_wire(blobs_batch(32, i), NerlTensorType::Float);
        EXPECT(wb.decoded.zero_copy);
        auto result = worker.train_batch(wb.decoded.tensor);
        EXPECT(result.finite);
        last = result.loss;
    }
    const float after = eval_loss();
    std::printf("    MLP cross_entropy: eval loss %.4f -> %.4f (last train loss %.4f)\n", before, after, last);
    EXPECT(after < before * 0.25F);

    // accuracy on the eval batch
    WireBatch wb = to_wire(eval.narrow(1, 0, 4).contiguous(), NerlTensorType::Float);
    const TorchTensor pred = worker.predict_batch(wb.decoded.tensor).argmax(1);
    const double acc = pred.eq(eval.narrow(1, 4, 2).argmax(1)).to(torch::kFloat).mean().item<double>();
    EXPECT(acc > 0.95);

    // predict also accepts rows of [inputs | labels]
    WireBatch full = to_wire(eval, NerlTensorType::Float);
    EXPECT(sizes(worker.predict_batch(full.decoded.tensor)) == (std::vector<int64_t>{64, 2}));
}

void test_losses_and_optimizers()
{
    for (const char *opt : {"sgd", "adam", "adamw", "rmsprop", "adagrad", "2", "5"})
    {
        auto params = mlp_params();
        params["optimizer"] = opt;
        params["optimizer_args"] = "weight_decay=1e-4";
        params["grad_clip"] = "1.0";
        params["batch_size"] = "8";
        params["shuffle"] = "true";
        params["epochs"] = "2";
        const std::string err = error_of([&] {
            NerlWorkerTorch worker(0, "", params);
            WireBatch wb = to_wire(blobs_batch(32, 3), NerlTensorType::Float);
            if (!worker.train_batch(wb.decoded.tensor).finite) throw std::runtime_error("non finite loss");
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    optimizer %s: %s\n", opt, err.c_str());
    }
    struct L
    {
        const char *loss;
        const char *head;
    };
    for (const L &l : std::vector<L>{{"mse", ""}, {"l1", ""}, {"smooth_l1", ""}, {"huber", ""}, {"cross_entropy", ""},
                                     {"bce", "; sigmoid()"}, {"bce_logits", ""}, {"nll", "; log_softmax(dim=1)"},
                                     {"kl_div", "; log_softmax(dim=1)"}, {"6", ""}})
    {
        auto params = mlp_params();
        params["loss"] = l.loss;
        params["model_spec"] = std::string("linear(in=4,out=16); relu(); linear(in=16,out=2)") + l.head;
        const std::string err = error_of([&] {
            NerlWorkerTorch worker(0, "", params);
            WireBatch wb = to_wire(blobs_batch(32, 4), NerlTensorType::Float);
            if (!worker.train_batch(wb.decoded.tensor).finite) throw std::runtime_error("non finite loss");
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    loss %s: %s\n", l.loss, err.c_str());
    }
    // class index labels (one label column) with cross_entropy
    auto params = mlp_params();
    params["labels_shape"] = "[32]";
    NerlWorkerTorch worker(0, "", params);
    TorchTensor rows = blobs_batch(32, 5);
    TorchTensor indexed = torch::cat({rows.narrow(1, 0, 4), rows.narrow(1, 4, 2).argmax(1, true).to(torch::kFloat)}, 1);
    WireBatch wb = to_wire(indexed, NerlTensorType::Float);
    EXPECT(worker.train_batch(wb.decoded.tensor).finite);

    // invalid configurations fail at creation
    params = mlp_params();
    params["loss"] = "hinge";
    EXPECT_THROWS_WITH(NerlWorkerTorch(0, "", params), "train param 'loss'");
    params = mlp_params();
    params["optimizer"] = "newton";
    EXPECT_THROWS_WITH(NerlWorkerTorch(0, "", params), "train param 'optimizer'");
    params = mlp_params();
    params["device"] = "tpu";
    EXPECT_THROWS_WITH(NerlWorkerTorch(0, "", params), "train param 'device'");
    params = mlp_params();
    params.erase("model_spec");
    EXPECT_THROWS_WITH(NerlWorkerTorch(0, "", params), "needs a model");
    params = mlp_params();
    params["model_path"] = "/nonexistent/model.pt";
    params.erase("model_spec");
    EXPECT_THROWS_WITH(NerlWorkerTorch(0, "", params), "does not exist");
    params = mlp_params();
    params["input_tensor_shape"] = "[32, 5]";
    EXPECT_THROWS_WITH(NerlWorkerTorch(0, "", params), "layer 0");

    // a batch that is not a whole number of samples
    NerlWorkerTorch w2(0, "", mlp_params());
    WireBatch bad = to_wire(torch::randn({5, 7}), NerlTensorType::Float);
    EXPECT_THROWS_WITH(w2.train_batch(bad.decoded.tensor), "whole number of samples");
}

void test_labels_shape_inferred_and_counts()
{
    auto params = mlp_params();
    params.erase("labels_shape");
    NerlWorkerTorch worker(3 /* FedClientWeightedAvgClassification */, "", params);
    WireBatch wb = to_wire(blobs_batch(32, 6), NerlTensorType::Float);
    EXPECT(worker.train_batch(wb.decoded.tensor).finite);
    auto counts = worker.get_distributed_system_train_labels_count();
    EXPECT(counts->size() == 2 && (*counts)[0] + (*counts)[1] == 32);
}

// ---------------------------------------------------------------------------
// Optimizers, learning rate schedules and training controls
// ---------------------------------------------------------------------------

/// Every optimizer replays a PyTorch reference trajectory (tests/optimizer_reference_data.h).
void test_optimizer_reference()
{
    using namespace optimizer_reference;
    const auto f64 = torch::TensorOptions().dtype(torch::kDouble);
    for (const Case &c : kCases)
    {
        const std::string err = error_of([&] {
            const TorchTrainConfig config = parse_train_config(c.train_params);
            TorchTensor p = torch::tensor(kP0, f64).requires_grad_(true);
            const TorchTensor target = torch::tensor(kC, f64), w = torch::tensor(kW, f64);
            auto optimizer = make_optimizer(config, {p}, false);
            auto closure = [&]() -> TorchTensor {
                optimizer->zero_grad();
                TorchTensor loss = (w * (p - target).pow(2)).sum() + 0.05 * p.pow(4).sum();
                loss.backward();
                return loss;
            };
            for (int step = 0; step < c.steps; step++)
            {
                if (optimizer_needs_closure(config.optimizer))
                {
                    optimizer->step(closure);
                }
                else
                {
                    closure();
                    optimizer->step();
                }
            }
            const double diff = (p.detach() - torch::tensor(c.expected, f64)).abs().max().item<double>();
            if (diff > 1e-9) throw std::runtime_error("max |diff| vs PyTorch = " + std::to_string(diff));
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    optimizer case %s: %s\n", c.name, err.c_str());
    }
}

/// Every optimizer fits a small linear regression through the worker.
void test_optimizer_convergence()
{
    const std::vector<std::pair<const char *, const char *>> optimizers = {
        {"sgd", "0.05"},   {"adam", "0.1"},  {"adamw", "0.1"},  {"rmsprop", "0.05"},  {"adagrad", "0.5"}, {"lbfgs", "0.5"},
        {"adamax", "0.2"}, {"nadam", "0.1"}, {"radam", "0.1"}, {"adadelta", "10.0"}, {"lion", "0.03"}};
    const TorchTensor true_w = torch::tensor({1.0F, -2.0F, 0.5F, 3.0F}).reshape({4, 1});
    auto make_batch = [&](int64_t seed) {
        torch::manual_seed(static_cast<uint64_t>(seed));
        const TorchTensor x = torch::randn({32, 4});
        return torch::cat({x, x.matmul(true_w) + 0.7}, 1);
    };
    for (const auto &opt : optimizers)
    {
        const std::string err = error_of([&] {
            TrainParamsMap params = {{"model_spec", "linear(in=4,out=1)"}, {"input_tensor_shape", "[32, 4]"}, {"labels_shape", "[32, 1]"},
                                     {"loss", "mse"}, {"optimizer", opt.first}, {"lr", opt.second}, {"epochs", "5"}, {"seed", "3"}};
            NerlWorkerTorch worker(0, "", params);
            const TorchTensor eval = make_batch(1000);
            auto eval_mse = [&] {
                WireBatch x = to_wire(eval.narrow(1, 0, 4).contiguous(), NerlTensorType::Float);
                return torch::mse_loss(worker.predict_batch(x.decoded.tensor), eval.narrow(1, 4, 1)).item<float>();
            };
            const float first = eval_mse();
            for (int i = 0; i < 80; i++)
            {
                WireBatch wb = to_wire(make_batch(i), NerlTensorType::Float);
                if (!worker.train_batch(wb.decoded.tensor).finite) throw std::runtime_error("non finite loss");
            }
            const float last = eval_mse();
            if (!(last < first * 0.01F))
            {
                throw std::runtime_error("eval mse " + std::to_string(first) + " -> " + std::to_string(last));
            }
            std::printf("    %-8s eval mse %.4f -> %.6f\n", opt.first, first, last);
        });
        EXPECT(err.empty());
        if (!err.empty()) std::fprintf(stderr, "    convergence %s: %s\n", opt.first, err.c_str());
    }
}

/// Schedules replay PyTorch's torch.optim.lr_scheduler trajectories; warm up composes.
void test_lr_schedulers()
{
    using namespace optimizer_reference;
    for (const Schedule &sched : kSchedules)
    {
        TrainParamsMap params = sched.train_params;
        params["lr"] = std::to_string(kScheduleLr);
        LrScheduler scheduler(parse_train_config(params));
        double max_diff = 0.0;
        for (size_t i = 0; i < sched.lrs.size(); i++)
        {
            max_diff = std::max(max_diff, std::fabs(scheduler.current_lr() - sched.lrs[i]));
            scheduler.step(kPlateauLosses[i]);
        }
        EXPECT(max_diff < 1e-9);
        if (max_diff >= 1e-9) std::fprintf(stderr, "    schedule %s: max |lr diff| = %g\n", sched.name, max_diff);
    }
    // linear warm up in front of a step schedule
    LrScheduler warm(parse_train_config({{"lr", "0.1"}, {"lr_scheduler", "step"}, {"step_size", "2"}, {"warmup_steps", "4"}}));
    const std::vector<double> expected = {0.025, 0.05, 0.075, 0.1, 0.1, 0.1, 0.01, 0.01};
    for (double lr : expected)
    {
        EXPECT(std::fabs(warm.current_lr() - lr) < 1e-12);
        warm.step(0.0);
    }
    LrScheduler warmup_only(parse_train_config({{"lr", "0.2"}, {"lr_scheduler", "linear_warmup"}, {"warmup_steps", "2"}}));
    EXPECT(warmup_only.active() && std::fabs(warmup_only.current_lr() - 0.1) < 1e-12);
    EXPECT(!LrScheduler(parse_train_config({{"lr", "0.2"}})).active());

    EXPECT_THROWS_WITH(parse_train_config({{"lr_scheduler", "triangle"}}), "train param 'lr_scheduler'");
    EXPECT_THROWS_WITH(parse_train_config({{"lr_scheduler", "step"}}), "step_size");
    EXPECT_THROWS_WITH(parse_train_config({{"lr_scheduler", "onecycle"}}), "total_steps");
    EXPECT_THROWS_WITH(parse_train_config({{"lr_scheduler", "multistep"}, {"milestones", "5x3"}}), "increasing");
    EXPECT_THROWS_WITH(parse_train_config({{"lr_scheduler_args", "speed=2"}}), "unknown key 'speed'");
    EXPECT_THROWS_WITH(parse_train_config({{"lr_scheduler_step", "minute"}}), "batch|epoch");

    // worker integration: per batch / per epoch units, current lr in info()
    auto params = mlp_params();
    params["lr"] = "0.08";
    params["lr_scheduler"] = "step";
    params["lr_scheduler_args"] = "step_size=1,gamma=0.5";
    NerlWorkerTorch worker(0, "", params);
    WireBatch wb = to_wire(blobs_batch(32, 30), NerlTensorType::Float);
    for (int i = 0; i < 3; i++) worker.train_batch(wb.decoded.tensor);
    EXPECT(std::fabs(worker.info().lr - 0.01) < 1e-12 && worker.info().scheduler_steps == 3 && worker.info().optimizer_steps == 3);
    params["lr_scheduler_step"] = "epoch";
    params["epochs"] = "2";
    params["batch_size"] = "8"; // 4 optimizer updates per epoch
    NerlWorkerTorch per_epoch(0, "", params);
    per_epoch.train_batch(wb.decoded.tensor);
    EXPECT(per_epoch.info().scheduler_steps == 2 && per_epoch.info().optimizer_steps == 8);
    EXPECT(std::fabs(per_epoch.info().lr - 0.02) < 1e-12);
    params = mlp_params();
    params["warmup_steps"] = "4";
    NerlWorkerTorch warming(0, "", params);
    EXPECT(std::fabs(warming.info().lr - 0.0025) < 1e-12); // lr 0.01 / 4 before the first update
    warming.update_train_params({{"lr_scheduler", "exponential"}, {"gamma", "0.5"}, {"warmup_steps", "0"}});
    EXPECT(warming.info().lr_scheduler == "exponential" && std::fabs(warming.info().lr - 0.01) < 1e-12);
}

void test_training_controls()
{
    // gradient accumulation: two half batches == one full batch update (plain sgd, mean loss)
    auto params = mlp_params();
    params["optimizer"] = "sgd";
    params["momentum"] = "0";
    params["loss"] = "mse";
    NerlWorkerTorch full(0, "", params);
    params["grad_accum_steps"] = "2";
    NerlWorkerTorch accum(0, "", params);
    const TorchTensor rows = blobs_batch(32, 40);
    const TorchTensor w0 = accum.get_weights();
    WireBatch first_half = to_wire(rows.narrow(0, 0, 16).contiguous(), NerlTensorType::Float);
    WireBatch second_half = to_wire(rows.narrow(0, 16, 16).contiguous(), NerlTensorType::Float);
    accum.train_batch(first_half.decoded.tensor);
    EXPECT(torch::equal(accum.get_weights(), w0) && accum.info().optimizer_steps == 0); // still accumulating
    accum.train_batch(second_half.decoded.tensor);
    EXPECT(accum.info().optimizer_steps == 1);
    WireBatch whole = to_wire(rows, NerlTensorType::Float);
    full.train_batch(whole.decoded.tensor);
    EXPECT(torch::allclose(accum.get_weights(), full.get_weights(), 1e-5, 1e-6));

    // label smoothing and class weights reach the loss
    TorchTrainConfig ce = parse_train_config({{"loss", "cross_entropy"}, {"label_smoothing", "0.1"}, {"class_weights", "1.0x3.0"}});
    const TorchTensor logits = torch::tensor({2.0F, -1.0F, 0.5F, 1.5F}).reshape({2, 2});
    const TorchTensor onehot = torch::tensor({1.0F, 0.0F, 0.0F, 1.0F}).reshape({2, 2});
    namespace F = torch::nn::functional;
    const TorchTensor expected_ce = F::cross_entropy(logits, onehot, F::CrossEntropyFuncOptions().label_smoothing(0.1).weight(torch::tensor({1.0F, 3.0F})));
    EXPECT(torch::allclose(compute_loss(ce, logits, onehot), expected_ce));
    TorchTrainConfig nll = parse_train_config({{"loss", "nll"}, {"class_weights", "2x1"}});
    const TorchTensor logp = torch::log_softmax(logits, 1);
    EXPECT(torch::allclose(compute_loss(nll, logp, onehot),
                           F::nll_loss(logp, torch::tensor({0, 1}, torch::kLong), F::NLLLossFuncOptions().weight(torch::tensor({2.0F, 1.0F})))));
    TorchTrainConfig bad = parse_train_config({{"loss", "nll"}, {"class_weights", "1x1x1"}});
    EXPECT_THROWS_WITH(compute_loss(bad, logp, onehot), "class_weights has 3 values");
    EXPECT_THROWS_WITH(parse_train_config({{"label_smoothing", "1.5"}}), "label_smoothing");

    // max_grad_norm is an alias of grad_clip
    EXPECT(parse_train_config({{"max_grad_norm", "2.5"}}).grad_clip == 2.5);

    // weight init of linear / conv layers
    auto init_params = mlp_params();
    init_params["model_spec"] = "conv1d(in=1,out=4,k=1); flatten(); linear(in=16,out=16); relu(); linear(in=16,out=2)";
    init_params["input_tensor_shape"] = "[32, 1, 4]";
    init_params["init"] = "zeros";
    NerlWorkerTorch zeros(0, "", init_params);
    WireBatch probe = to_wire(torch::randn({2, 4}), NerlTensorType::Float);
    EXPECT(torch::isfinite(zeros.predict_batch(probe.decoded.tensor)).all().item<bool>());
    init_params["init"] = "orthogonal";
    for (const char *init : {"orthogonal", "xavier_uniform", "xavier_normal", "kaiming_uniform", "kaiming_normal"})
    {
        init_params["init"] = init;
        NerlWorkerTorch a(0, "", init_params), b(0, "", init_params);
        EXPECT(torch::equal(a.get_weights(), b.get_weights())); // seeded
    }
    {
        // direct check on the model: zeros / orthogonal
        auto model = make_spec_model("linear(in=8,out=8); relu(); linear(in=8,out=3)");
        model->apply_weight_init(WeightInit::Orthogonal);
        const TorchTensor w = model->layer_weights().front();
        EXPECT(model->layer_weights().size() == 2);
        EXPECT(torch::allclose(w.matmul(w.t()), torch::eye(8), 1e-4, 1e-4));
        model->apply_weight_init(WeightInit::Zeros);
        for (const auto &lw : model->layer_weights()) EXPECT(lw.abs().sum().item<float>() == 0.0F);
    }
    EXPECT_THROWS_WITH(parse_train_config({{"init", "magic"}}), "train param 'init'");

    // lbfgs keeps working after a federated weights update (its history is reset)
    auto lb = mlp_params();
    lb["optimizer"] = "lbfgs";
    lb["lr"] = "0.5";
    NerlWorkerTorch lbfgs(0, "", lb);
    WireBatch wb = to_wire(blobs_batch(32, 41), NerlTensorType::Float);
    EXPECT(lbfgs.train_batch(wb.decoded.tensor).finite);
    lbfgs.set_weights(lbfgs.get_weights());
    EXPECT(lbfgs.train_batch(wb.decoded.tensor).finite);

    // optimizer option validation
    EXPECT_THROWS_WITH(parse_train_config({{"optimizer", "sgd"}, {"nesterov", "1"}, {"momentum", "0"}}), "nesterov");
    EXPECT_THROWS_WITH(parse_train_config({{"line_search_fn", "backtracking"}}), "none|strong_wolfe");
    EXPECT_THROWS_WITH(parse_train_config({{"optimizer_args", "warp=9"}}), "unknown key 'warp'");
    EXPECT_THROWS_WITH(parse_train_config({{"betas", "0.9x1.5"}}), "betas");
}

// ---------------------------------------------------------------------------
// Federated learning: weights exchange
// ---------------------------------------------------------------------------
void test_weights_exchange()
{
    auto params = mlp_params();
    params["model_spec"] = "linear(in=4,out=8); batchnorm1d(features=8); relu(); linear(in=8,out=2)";
    NerlWorkerTorch a(0, "", params), b(0, "", params);
    const int64_t n_params = a.param_count();
    EXPECT(n_params == 4 * 8 + 8 + 8 + 8 + 8 * 2 + 2);
    EXPECT(a.weights_count() == n_params + 16); // + BatchNorm running mean / var
    if (a.weights_count() != n_params + 16) std::fprintf(stderr, "    weights_count=%lld params=%lld\n", (long long)a.weights_count(), (long long)n_params);

    // same seed -> identical initial weights (federated clients start in sync)
    EXPECT(torch::equal(a.get_weights(), b.get_weights()));

    WireBatch wb = to_wire(blobs_batch(32, 8), NerlTensorType::Float);
    a.train_batch(wb.decoded.tensor);
    const TorchTensor wa = a.get_weights();
    EXPECT(!torch::equal(wa, b.get_weights()));

    // round trip through the wire format (NerlTensor float) is exact
    const auto bytes = encode_nerltensor(wa.reshape(wire_shape_for_flat(wa.numel(), NerlTensorType::Float)), NerlTensorType::Float);
    const DecodedNerlTensor decoded = decode_nerltensor(bytes.data(), bytes.size(), NerlTensorType::Float);
    b.set_weights(decoded.tensor);
    EXPECT(torch::equal(b.get_weights(), wa));

    // identical weights -> identical predictions
    WireBatch probe = to_wire(blobs_batch(16, 9).narrow(1, 0, 4).contiguous(), NerlTensorType::Float);
    EXPECT(torch::allclose(a.predict_batch(probe.decoded.tensor), b.predict_batch(probe.decoded.tensor)));

    EXPECT_THROWS_WITH(b.set_weights(torch::zeros({wa.numel() - 1})), "expected");
    TorchTensor poisoned = wa.clone();
    poisoned[0] = NAN;
    EXPECT_THROWS_WITH(b.set_weights(poisoned), "NaN");
    EXPECT(torch::equal(b.get_weights(), wa)); // unchanged after rejected updates

    // float16 weights (quantized exchange) are accepted
    const auto half_bytes = encode_nerltensor(wa, NerlTensorType::Float16);
    b.set_weights(decode_nerltensor(half_bytes.data(), half_bytes.size(), NerlTensorType::Float16).tensor);
    EXPECT(torch::allclose(b.get_weights(), wa, 1e-2, 1e-2));

    // excluding buffers
    params["fl_include_buffers"] = "false";
    NerlWorkerTorch c(0, "", params);
    EXPECT(c.weights_count() == n_params);

    // long vectors fold into exact float dims
    EXPECT(wire_shape_for_flat(100, NerlTensorType::Float) == (std::vector<int64_t>{100}));
    const auto folded = wire_shape_for_flat(int64_t(1) << 25, NerlTensorType::Float);
    EXPECT(folded.size() == 2 && folded[0] * folded[1] == (int64_t(1) << 25));
}

// ---------------------------------------------------------------------------
// Federated learning: FedProx proximal term (fedprox_mu)
// ---------------------------------------------------------------------------
double distance(const TorchTensor &a, const TorchTensor &b) { return (a - b).norm().item<double>(); }

void test_fedprox()
{
    auto params = mlp_params();
    params["optimizer"] = "sgd";
    params["momentum"] = "0";
    params["lr"] = "0.1";
    NerlWorkerTorch init(0, "", params);
    const TorchTensor global = init.get_weights(); // the model received from the server

    auto prox_params = params;
    prox_params["fedprox_mu"] = "0.5";
    auto zero_params = params;
    zero_params["fedprox_mu"] = "0";
    NerlWorkerTorch plain(0, "", params), zero(0, "", zero_params), prox(0, "", prox_params);
    for (NerlWorkerTorch *w : {&plain, &zero, &prox}) w->set_weights(global);

    WireBatch b1 = to_wire(blobs_batch(32, 60), NerlTensorType::Float);
    WireBatch b2 = to_wire(blobs_batch(32, 61), NerlTensorType::Float);
    // step 1 starts at w = w_global: the proximal gradient mu (w - w_global) is zero
    for (NerlWorkerTorch *w : {&plain, &zero, &prox}) w->train_batch(b1.decoded.tensor);
    EXPECT(torch::equal(prox.get_weights(), plain.get_weights()));
    const TorchTensor w1 = plain.get_weights();
    // step 2 (plain sgd): w2_prox = w2_plain - lr * mu * (w1 - w_global)
    for (NerlWorkerTorch *w : {&plain, &zero, &prox}) w->train_batch(b2.decoded.tensor);
    EXPECT(torch::allclose(plain.get_weights() - prox.get_weights(), 0.1 * 0.5 * (w1 - global), 1e-4, 1e-6));
    EXPECT(torch::equal(zero.get_weights(), plain.get_weights())); // mu = 0: unchanged training

    // more local steps: the proximal term keeps the model closer to the global model
    for (int i = 0; i < 20; i++)
    {
        WireBatch wb = to_wire(blobs_batch(32, 62 + i), NerlTensorType::Float);
        plain.train_batch(wb.decoded.tensor);
        prox.train_batch(wb.decoded.tensor);
    }
    const double d_plain = distance(plain.get_weights(), global), d_prox = distance(prox.get_weights(), global);
    EXPECT(d_prox < d_plain);
    if (!(d_prox < d_plain)) std::fprintf(stderr, "    ||w - w_global||: fedprox %g, plain %g\n", d_prox, d_plain);

    // every set_weights (a new round) refreshes the snapshot: a new global model at the current weights
    const TorchTensor round2 = prox.get_weights();
    NerlWorkerTorch round_plain(0, "", params);
    round_plain.set_weights(round2);
    prox.set_weights(round2);
    prox.train_batch(b1.decoded.tensor);
    round_plain.train_batch(b1.decoded.tensor);
    EXPECT(torch::equal(prox.get_weights(), round_plain.get_weights()));

    // no global model received yet: no proximal term
    NerlWorkerTorch fresh_prox(0, "", prox_params), fresh_plain(0, "", params);
    for (int i = 0; i < 3; i++)
    {
        fresh_prox.train_batch(b1.decoded.tensor);
        fresh_plain.train_batch(b1.decoded.tensor);
    }
    EXPECT(torch::equal(fresh_prox.get_weights(), fresh_plain.get_weights()));

    // closure optimizers (lbfgs) and half precision models train with the term
    auto lb = prox_params;
    lb["optimizer"] = "lbfgs";
    lb["lr"] = "0.5";
    NerlWorkerTorch lbfgs(0, "", lb);
    lbfgs.set_weights(global);
    EXPECT(lbfgs.train_batch(b1.decoded.tensor).finite && lbfgs.train_batch(b2.decoded.tensor).finite);
    auto bf = prox_params;
    bf["model_dtype"] = "bfloat16";
    NerlWorkerTorch bf16(0, "", bf);
    bf16.set_weights(global);
    EXPECT(bf16.train_batch(b1.decoded.tensor).finite && bf16.train_batch(b2.decoded.tensor).finite);
    if (!resolve_device("auto").is_cpu())
    {
        // accelerator: float16 inputs switch the model to Half after the snapshot (taken in float32)
        auto acc = prox_params;
        acc["device"] = "auto";
        NerlWorkerTorch gpu(0, "", acc);
        gpu.set_weights(global);
        WireBatch half = to_wire(blobs_batch(32, 63), NerlTensorType::Float16);
        EXPECT(gpu.train_batch(half.decoded.tensor).finite && gpu.train_batch(half.decoded.tensor).finite);
        EXPECT(distance(gpu.get_weights(), global) > 0.0);
    }

    EXPECT_THROWS_WITH(parse_train_config({{"fedprox_mu", "-0.1"}}), "fedprox_mu");
    EXPECT(parse_train_config({{"fedprox_mu", "0.01"}}).fedprox_mu == 0.01);
    EXPECT(prox.info().fedprox_mu == 0.5 && plain.info().fedprox_mu == 0.0);
}

// ---------------------------------------------------------------------------
// Codec / quantized inputs
// ---------------------------------------------------------------------------
void test_codec()
{
    const TorchTensor values = torch::tensor({0.5F, -1.25F, 2.0F, 3.5F, 0.0F, 100.0F}).reshape({2, 3});
    struct T
    {
        NerlTensorType type;
        c10::ScalarType dtype;
    };
    for (const T &t : std::vector<T>{{NerlTensorType::Float, torch::kFloat}, {NerlTensorType::Double, torch::kDouble},
                                     {NerlTensorType::Float16, torch::kHalf}, {NerlTensorType::BFloat16, torch::kBFloat16},
                                     {NerlTensorType::Int32, torch::kInt}, {NerlTensorType::Int16, torch::kShort},
                                     {NerlTensorType::UInt8, torch::kByte}, {NerlTensorType::Int8, torch::kChar}})
    {
        const auto bytes = encode_nerltensor(values, t.type);
        EXPECT(bytes.size() == nerltensor::nerltensor_binary_size(t.type, 6));
        const DecodedNerlTensor d = decode_nerltensor(bytes.data(), bytes.size(), t.type);
        EXPECT(d.tensor.scalar_type() == t.dtype);
        EXPECT(sizes(d.tensor) == (std::vector<int64_t>{2, 3}));
        EXPECT(d.dims[0] == 2 && d.dims[1] == 3 && d.dims[2] == 1);
        // cross-check against the shared codec
        const nerltensor::Decoded ref = nerltensor::decode(bytes.data(), bytes.size(), t.type);
        const TorchTensor got = d.tensor.to(torch::kDouble).reshape({-1});
        for (size_t i = 0; i < ref.values.size(); i++) EXPECT(got[static_cast<int64_t>(i)].item<double>() == ref.values[i]);
    }
    // uint8 saturates and rounds, int8 saturates
    const auto u8 = encode_nerltensor(torch::tensor({-3.0F, 1.6F, 300.0F}), NerlTensorType::UInt8);
    const auto u8d = decode_nerltensor(u8.data(), u8.size(), NerlTensorType::UInt8).tensor.to(torch::kInt);
    EXPECT(u8d[0][0].item<int>() == 0 && u8d[1][0].item<int>() == 2 && u8d[2][0].item<int>() == 255);

    // rank 4 folds into Z, copy=true owns its data
    const auto r4 = encode_nerltensor(torch::ones({2, 3, 4, 5}), NerlTensorType::Float16);
    const DecodedNerlTensor r4d = decode_nerltensor(r4.data(), r4.size(), NerlTensorType::Float16, /*copy=*/true);
    EXPECT(r4d.dims[2] == 20 && !r4d.zero_copy && sizes(r4d.tensor) == (std::vector<int64_t>{2, 3, 20}));

    // malformed binaries are rejected (no out of bounds reads)
    auto truncated = encode_nerltensor(values, NerlTensorType::Float16);
    truncated.pop_back();
    EXPECT(!error_of([&] { decode_nerltensor(truncated.data(), truncated.size(), NerlTensorType::Float16); }).empty());
    EXPECT(!error_of([&] { decode_nerltensor(truncated.data(), 3, NerlTensorType::Float); }).empty());
    // dims that a float16 legacy header could not hold are fine in compact headers, int16 headers reject them
    EXPECT(!error_of([&] { encode_nerltensor(torch::zeros({40000, 1}), NerlTensorType::Int16); }).empty());
}

void test_quantized_training()
{
    // float16 wire batches, model_dtype=match_input -> model runs in float16
    auto params = mlp_params();
    params["model_dtype"] = "match_input";
    NerlWorkerTorch worker(0, "", params);
    WireBatch wb = to_wire(blobs_batch(32, 11), NerlTensorType::Float16);
    EXPECT(wb.decoded.tensor.scalar_type() == torch::kHalf);
    const std::string err = error_of([&] {
        for (int i = 0; i < 5; i++)
        {
            if (!worker.train_batch(wb.decoded.tensor).finite) throw std::runtime_error("non finite loss");
        }
    });
    if (err.empty())
    {
        EXPECT(worker.info().dtype == "Half");
        WireBatch probe = to_wire(blobs_batch(8, 12).narrow(1, 0, 4).contiguous(), NerlTensorType::Float16);
        const TorchTensor pred = worker.predict_batch(probe.decoded.tensor);
        EXPECT(pred.scalar_type() == torch::kHalf && torch::isfinite(pred).all().item<bool>());
        EXPECT(worker.prediction_type(NerlTensorType::Float16) == NerlTensorType::Float);
        // a float32 batch moves the model back to float32
        WireBatch f32 = to_wire(blobs_batch(32, 13), NerlTensorType::Float);
        EXPECT(worker.train_batch(f32.decoded.tensor).finite);
        EXPECT(worker.info().dtype == "Float");
        std::printf("    model_dtype=match_input: float16 training / inference on CPU OK\n");
    }
    else
    {
        std::printf("    SKIP float16 compute on CPU not supported by this libtorch: %s\n", err.c_str());
    }

    // bfloat16 wire batch, auto policy on CPU keeps float32 parameters
    params = mlp_params();
    NerlWorkerTorch auto_worker(0, "", params);
    WireBatch bf = to_wire(blobs_batch(32, 14), NerlTensorType::BFloat16);
    EXPECT(bf.decoded.tensor.scalar_type() == torch::kBFloat16);
    EXPECT(auto_worker.train_batch(bf.decoded.tensor).finite);
    EXPECT(auto_worker.info().dtype == "Float");

    // explicit bfloat16 model
    params["model_dtype"] = "bfloat16";
    NerlWorkerTorch bf_worker(0, "", params);
    EXPECT(bf_worker.info().dtype == "BFloat16");
    EXPECT(bf_worker.train_batch(bf.decoded.tensor).finite);

    // uint8 inputs (e.g. pixels) scaled by input_scale; labels are not scaled
    params = mlp_params();
    params["input_scale"] = "1/255";
    NerlWorkerTorch u8_worker(0, "", params);
    TorchTensor rows = blobs_batch(32, 15);
    TorchTensor pixels = torch::cat({((rows.narrow(1, 0, 4) + 4) * 30).clamp(0, 255), rows.narrow(1, 4, 2)}, 1);
    WireBatch u8 = to_wire(pixels, NerlTensorType::UInt8);
    EXPECT(u8.decoded.tensor.scalar_type() == torch::kByte);
    EXPECT(u8_worker.train_batch(u8.decoded.tensor).finite);
    EXPECT(sizes(u8_worker.predict_batch(to_wire(pixels.narrow(1, 0, 4).contiguous(), NerlTensorType::UInt8).decoded.tensor)) ==
          (std::vector<int64_t>{32, 2}));
}

// ---------------------------------------------------------------------------
// Devices
// ---------------------------------------------------------------------------
void test_devices()
{
    const torch::Device device = resolve_device("auto");
    std::printf("    libtorch %s, cuda=%d, mps=%d -> device auto = %s\n", torch_version().c_str(), cuda_available(),
                mps_available(), device.str().c_str());
    if (cuda_available())
        EXPECT(device.is_cuda());
    else if (mps_available())
        EXPECT(device.is_mps());
    else
        EXPECT(device.is_cpu());
    if (!mps_available()) EXPECT_THROWS_WITH(resolve_device("mps"), "not available");
    if (!cuda_available()) EXPECT_THROWS_WITH(resolve_device("cuda:0"), "not available");

    auto params = mlp_params();
    params["device"] = "auto";
    const std::string err = error_of([&] {
        NerlWorkerTorch worker(0, "", params);
        WireBatch wb = to_wire(blobs_batch(32, 16), NerlTensorType::Float);
        float first = 0, last = 0;
        for (int i = 0; i < 20; i++)
        {
            auto r = worker.train_batch(wb.decoded.tensor);
            if (!r.finite) throw std::runtime_error("non finite loss");
            (i == 0 ? first : last) = r.loss;
        }
        if (!(last < first)) throw std::runtime_error("loss did not decrease on " + worker.info().device);
        const TorchTensor pred = worker.predict_batch(to_wire(blobs_batch(4, 17).narrow(1, 0, 4).contiguous(), NerlTensorType::Float).decoded.tensor);
        if (!pred.device().is_cpu()) throw std::runtime_error("prediction not returned on the CPU");
        const TorchTensor w = worker.get_weights();
        worker.set_weights(w);
        // float16 inputs on an accelerator with model_dtype=auto -> half precision model
        if (!device.is_cpu())
        {
            WireBatch half = to_wire(blobs_batch(32, 18), NerlTensorType::Float16);
            if (!worker.train_batch(half.decoded.tensor).finite) throw std::runtime_error("non finite half loss");
            if (worker.info().dtype != "Half") throw std::runtime_error("auto policy did not switch to Half on " + device.str());
        }
        std::printf("    device=auto worker trained on %s (dtype %s)\n", worker.info().device.c_str(), worker.info().dtype.c_str());
    });
    EXPECT(err.empty());
    if (!err.empty()) std::fprintf(stderr, "    device auto: %s\n", err.c_str());
}

// ---------------------------------------------------------------------------
// Checkpoints / runtime updates
// ---------------------------------------------------------------------------
void test_checkpoint_and_update()
{
    NerlWorkerTorch a(0, "", mlp_params());
    WireBatch wb = to_wire(blobs_batch(32, 19), NerlTensorType::Float);
    a.train_batch(wb.decoded.tensor);
    const std::string path = "/tmp/nerlnet_torch_bridge_test_checkpoint.pt";
    a.save_model(path);
    auto params = mlp_params();
    params["seed"] = "99";
    NerlWorkerTorch b(0, "", params);
    EXPECT(!torch::equal(a.get_weights(), b.get_weights()));
    b.load_model(path);
    EXPECT(torch::equal(a.get_weights(), b.get_weights()));
    // a checkpoint whose first layer fits but whose last layer does not: refused, and
    // the model keeps all its weights (nothing is copied before every tensor is checked)
    auto wide = mlp_params();
    wide["model_spec"] = "linear(in=4,out=16); relu(); linear(in=16,out=3)";
    wide["labels_shape"] = "[32, 3]";
    NerlWorkerTorch c(0, "", wide);
    const TorchTensor c_before = c.get_weights().clone();
    EXPECT_THROWS_WITH(c.load_model(path), "has shape");
    EXPECT(torch::equal(c_before, c.get_weights()));
    std::remove(path.c_str());
    EXPECT_THROWS_WITH(b.load_model("/nonexistent/ckpt.pt"), "");

    // FedProx anchor: set_weights anchors at the weights it sets; set_fedprox_anchor moves
    // the anchor (here to b's weights) without touching the model
    auto prox_params = mlp_params();
    prox_params["fedprox_mu"] = "0.5";
    NerlWorkerTorch p(0, "", prox_params);
    const TorchTensor w_local = a.get_weights();
    const TorchTensor w_global = b.get_weights() + 0.25;
    p.set_weights(w_local);
    EXPECT(p.proximal_term() == 0.0);
    p.set_fedprox_anchor(w_global);
    EXPECT(torch::equal(p.get_weights(), w_local));
    const double expected_term = 0.5 * 0.5 * (w_local - w_global).to(torch::kDouble).pow(2).sum().item<double>();
    EXPECT(std::abs(p.proximal_term() - expected_term) < 1e-6 * std::max(1.0, expected_term));
    EXPECT_THROWS_WITH(p.set_fedprox_anchor(torch::zeros({3})), "set_fedprox_anchor: expected");
    a.set_fedprox_anchor(w_global); // no fedprox_mu: ignored
    EXPECT(a.proximal_term() == 0.0);

    // runtime updates: lr / optimizer / loss, validated before applying
    a.update_train_params({{"lr", "0.001"}, {"optimizer", "sgd"}, {"optimizer_args", "momentum=0.5,nesterov=1"}, {"epochs", "3"}});
    EXPECT(a.info().optimizer == "sgd");
    EXPECT(a.train_batch(wb.decoded.tensor).finite);
    EXPECT_THROWS_WITH(a.update_train_params({{"loss", "nope"}}), "train param 'loss'");
    EXPECT(a.info().loss == "cross_entropy"); // unchanged after a rejected update
    EXPECT_THROWS_WITH(a.update_train_params({{"model_spec", "linear(in=4,out=2)"}}), "cannot replace the model");
}

// ---------------------------------------------------------------------------
// Training accuracy (federated global_accuracy)
// ---------------------------------------------------------------------------
void test_train_accuracy_helper()
{
    using nerlnet::AccuracyMode;
    using nerlnet::train_accuracy;
    const float pred[] = {0.1F, 0.9F, 0.8F, 0.2F, 0.3F, 0.7F, 0.6F, 0.4F}; // argmax 1 0 1 0
    const float onehot[] = {0, 1, 1, 0, 1, 0, 1, 0};                     // classes 1 0 0 0
    const float indices[] = {1, 0, 0, 0};
    EXPECT(train_accuracy(pred, 4, 2, onehot, 2, AccuracyMode::Argmax) == 0.75);
    EXPECT(train_accuracy(pred, 4, 2, indices, 1, AccuracyMode::Argmax) == 0.75);
    const float soft[] = {0.2F, 0.8F, 0.6F, 0.4F, 0.3F, 0.7F, 0.9F, 0.1F}; // probability rows: argmax 1 0 1 0
    EXPECT(train_accuracy(pred, 4, 2, soft, 2, AccuracyMode::Argmax) == 1.0);
    // not a classification: continuous targets, out of range / fractional classes, one output
    const float regression[] = {0.5F, 2.0F, -1.0F, 0.3F, 0.1F, 0.1F, 3.0F, 1.0F};
    EXPECT(!train_accuracy(pred, 4, 2, regression, 2, AccuracyMode::Argmax));
    const float out_of_range[] = {1, 0, 2, 0};
    EXPECT(!train_accuracy(pred, 4, 2, out_of_range, 1, AccuracyMode::Argmax));
    const float fractional[] = {1, 0, 0.5F, 0};
    EXPECT(!train_accuracy(pred, 4, 2, fractional, 1, AccuracyMode::Argmax));
    EXPECT(!train_accuracy(pred, 8, 1, regression, 1, AccuracyMode::Argmax));
    EXPECT(!train_accuracy(pred, 2, 4, onehot, 2, AccuracyMode::Argmax)); // label / output widths differ
    EXPECT(!train_accuracy(pred, 0, 2, onehot, 2, AccuracyMode::Argmax));
    // binary: every element vs a 0 / 1 label, threshold 0.5 (bce) or 0 (bce_logits)
    const float probs[] = {0.9F, 0.2F, 0.6F, 0.4F};
    const float bits[] = {1, 0, 0, 0};
    EXPECT(train_accuracy(probs, 4, 1, bits, 1, AccuracyMode::Binary) == 0.75);
    const float logits[] = {2.0F, -1.0F, 0.5F, -0.1F};
    EXPECT(train_accuracy(logits, 4, 1, bits, 1, AccuracyMode::BinaryLogits) == 0.75);
    EXPECT(train_accuracy(probs, 2, 2, bits, 2, AccuracyMode::Binary) == 0.75); // multi-label
    const float soft_bits[] = {1, 0, 0.5F, 0};
    EXPECT(!train_accuracy(probs, 4, 1, soft_bits, 1, AccuracyMode::Binary));
    EXPECT(nerlnet::accuracy_mode_for_loss("bce") == AccuracyMode::Binary);
    EXPECT(nerlnet::accuracy_mode_for_loss("bce_logits") == AccuracyMode::BinaryLogits);
    EXPECT(nerlnet::accuracy_mode_for_loss("cross_entropy") == AccuracyMode::Argmax);
}

/// Fraction of rows whose argmax matches the argmax of the one-hot labels.
double argmax_accuracy(const TorchTensor &pred, const TorchTensor &onehot)
{
    return pred.argmax(1).eq(onehot.argmax(1)).to(torch::kDouble).mean().item<double>();
}

void test_train_accuracy()
{
    // one-hot labels: the accuracy of the forward pass of the reported loss (before the step)
    NerlWorkerTorch worker(0, "", mlp_params());
    EXPECT(!worker.last_train_accuracy()); // nothing trained yet
    const TorchTensor rows = blobs_batch(32, 90);
    WireBatch wb = to_wire(rows, NerlTensorType::Float);
    const double expected = argmax_accuracy(worker.predict_batch(wb.decoded.tensor), rows.narrow(1, 4, 2));
    EXPECT(worker.train_batch(wb.decoded.tensor).finite);
    const auto acc = worker.last_train_accuracy();
    EXPECT(acc && *acc == expected);
    for (int i = 0; i < 30; i++)
    {
        WireBatch b = to_wire(blobs_batch(32, 91 + i), NerlTensorType::Float);
        worker.train_batch(b.decoded.tensor);
    }
    const auto trained = worker.last_train_accuracy();
    EXPECT(trained && *trained >= 0.9); // separable blobs
    if (trained && *trained < 0.9) std::fprintf(stderr, "    trained accuracy %g\n", *trained);

    // class index labels (one value per sample)
    auto index_params = mlp_params();
    index_params["labels_shape"] = "[32, 1]";
    NerlWorkerTorch indexed(0, "", index_params);
    const TorchTensor idx_rows = torch::cat({rows.narrow(1, 0, 4), rows.narrow(1, 4, 2).argmax(1, true).to(torch::kFloat)}, 1);
    WireBatch ib = to_wire(idx_rows, NerlTensorType::Float);
    const double idx_expected = argmax_accuracy(indexed.predict_batch(ib.decoded.tensor), rows.narrow(1, 4, 2));
    EXPECT(indexed.train_batch(ib.decoded.tensor).finite);
    const auto idx_acc = indexed.last_train_accuracy();
    EXPECT(idx_acc && *idx_acc == idx_expected);

    // mse on one-hot labels is still a classification
    auto mse_params = mlp_params();
    mse_params["loss"] = "mse";
    NerlWorkerTorch mse(0, "", mse_params);
    EXPECT(mse.train_batch(wb.decoded.tensor).finite);
    EXPECT(mse.last_train_accuracy().has_value());

    // regression (one continuous output): no accuracy
    auto reg_params = mlp_params();
    reg_params["model_spec"] = "linear(in=4,out=8); relu(); linear(in=8,out=1)";
    reg_params["labels_shape"] = "[32, 1]";
    reg_params["loss"] = "mse";
    NerlWorkerTorch reg(0, "", reg_params);
    const TorchTensor reg_rows = torch::cat({rows.narrow(1, 0, 4), rows.narrow(1, 0, 1) * 0.37 + 0.11}, 1);
    WireBatch rb = to_wire(reg_rows, NerlTensorType::Float);
    EXPECT(reg.train_batch(rb.decoded.tensor).finite);
    EXPECT(!reg.last_train_accuracy());

    // binary classification with one logit (bce_logits): threshold 0
    auto bin_params = reg_params;
    bin_params["loss"] = "bce_logits";
    NerlWorkerTorch bin(0, "", bin_params);
    const TorchTensor bin_labels = rows.narrow(1, 5, 1); // class 1 indicator
    WireBatch bb = to_wire(torch::cat({rows.narrow(1, 0, 4), bin_labels}, 1), NerlTensorType::Float);
    const TorchTensor logits = bin.predict_batch(bb.decoded.tensor).reshape({-1});
    const double bin_expected = (logits >= 0).eq(bin_labels.reshape({-1}) == 1).to(torch::kDouble).mean().item<double>();
    EXPECT(bin.train_batch(bb.decoded.tensor).finite);
    const auto bin_acc = bin.last_train_accuracy();
    EXPECT(bin_acc && *bin_acc == bin_expected);

    // mini-batches: the accuracy of the last mini-batch (whose loss is reported) stays in [0, 1]
    auto mini_params = mlp_params();
    mini_params["batch_size"] = "8";
    mini_params["epochs"] = "2";
    NerlWorkerTorch mini(0, "", mini_params);
    EXPECT(mini.train_batch(wb.decoded.tensor).finite);
    const auto mini_acc = mini.last_train_accuracy();
    EXPECT(mini_acc && *mini_acc >= 0.0 && *mini_acc <= 1.0);
    // lbfgs (closure): the first evaluation of the step
    auto lbfgs_params = mlp_params();
    lbfgs_params["optimizer"] = "lbfgs";
    lbfgs_params["lr"] = "0.5";
    NerlWorkerTorch lbfgs(0, "", lbfgs_params);
    const double lbfgs_expected = argmax_accuracy(lbfgs.predict_batch(wb.decoded.tensor), rows.narrow(1, 4, 2));
    EXPECT(lbfgs.train_batch(wb.decoded.tensor).finite);
    const auto lbfgs_acc = lbfgs.last_train_accuracy();
    EXPECT(lbfgs_acc && *lbfgs_acc == lbfgs_expected);
}

} // namespace

int main(int argc, char **argv)
{
    const std::string filter = argc > 1 ? argv[1] : "";
    const std::vector<std::pair<const char *, std::function<void()>>> tests = {
        {"dsl_parse", test_dsl_parse},
        {"dsl_semantic_errors", test_dsl_semantic_errors},
        {"every_layer", test_every_layer},
        {"legacy_layers", test_legacy_layers},
        {"architectures", test_architectures},
        {"designer_presets", test_designer_presets},
        {"training_converges", test_training_converges},
        {"losses_and_optimizers", test_losses_and_optimizers},
        {"labels_shape_inferred_and_counts", test_labels_shape_inferred_and_counts},
        {"optimizer_reference", test_optimizer_reference},
        {"optimizer_convergence", test_optimizer_convergence},
        {"lr_schedulers", test_lr_schedulers},
        {"training_controls", test_training_controls},
        {"weights_exchange", test_weights_exchange},
        {"fedprox", test_fedprox},
        {"train_accuracy_helper", test_train_accuracy_helper},
        {"train_accuracy", test_train_accuracy},
        {"codec", test_codec},
        {"quantized_training", test_quantized_training},
        {"devices", test_devices},
        {"checkpoint_and_update", test_checkpoint_and_update},
    };
    for (const auto &test : tests)
    {
        if (!filter.empty() && std::string(test.first).find(filter) == std::string::npos) continue;
        const int failures_before = g_failures;
        std::printf("[torch_bridge_tests] %s\n", test.first);
        const std::string err = error_of(test.second);
        if (!err.empty())
        {
            g_failures++;
            std::fprintf(stderr, "  FAIL %s threw: %s\n", test.first, err.c_str());
        }
        std::printf("  %s\n", g_failures == failures_before ? "ok" : "FAILED");
    }
    std::printf("[torch_bridge_tests] %d checks, %d failures\n", g_checks, g_failures);
    return g_failures == 0 ? 0 : 1;
}
