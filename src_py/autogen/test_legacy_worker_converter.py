################################################
# Nerlnet - 2021 GPL-3.0 license
# Authors: David Leon
################################################
"""Tests of legacy_worker_converter.py.

The legacy (OpenNN style) models are read from the frozen fixtures in
src_erl/NerlnetApp/test/data/legacy_models/ (copies of the configuration files the
repository shipped before they were converted to native torch entries). The golden file
src_erl/NerlnetApp/test/data/legacy_models_golden.json is checked by these tests (Python)
and by nerlLegacyModel_tests.erl (Erlang): both converters must produce it exactly.
Regenerate it after an intended mapping change with (from the repository root):

    cd src_erl/NerlnetApp/test/data/legacy_models && \\
      find inputJsonsFiles examples tests/inputJsonsFiles \\( -name '*.json' -o -name '*.json.noip' \\) -print0 | \\
      xargs -0 python3 ../../../../../src_py/autogen/legacy_worker_converter.py golden \\
      ../legacy_models_golden.json --cases ../legacy_models_cases.json

Run: python3 -m unittest discover -s src_py/autogen -p 'test_legacy_worker_converter.py'
"""
import glob
import importlib.util
import json
import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))


def _load_autogen_file(name: str):
    """
    Loads src_py/autogen/<name>.py under a private module name.
    Inserting src_py/autogen into sys.path (and importing the bare names) would
    shadow the nerlPlanner shims of the same names for every test that runs after
    this one in the same process (tests/test_defs_drift.py).
    """
    spec = importlib.util.spec_from_file_location(f"_test_legacy_converter_{name}", os.path.join(HERE, f"{name}.py"))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


conv = _load_autogen_file("legacy_worker_converter")
defs = _load_autogen_file("JsonElementWorkerDefinitions")

REPO = os.path.dirname(os.path.dirname(HERE))
GOLDEN = os.path.join(REPO, "src_erl/NerlnetApp/test/data/legacy_models_golden.json")
CASES = os.path.join(REPO, "src_erl/NerlnetApp/test/data/legacy_models_cases.json")
FIXTURES = os.path.join(REPO, "src_erl/NerlnetApp/test/data/legacy_models")
MODEL_DIRS = ["inputJsonsFiles", "examples", "tests/inputJsonsFiles"]


def repository_model_files():
    files = []
    for d in MODEL_DIRS:
        for pattern in ("*.json", "*.json.noip"):
            files += glob.glob(os.path.join(FIXTURES, d, "**", pattern), recursive=True)
    return sorted(set(files))


class GoldenTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        with open(GOLDEN) as f:
            cls.golden = json.load(f)
        with open(CASES) as f:
            cls.cases = json.load(f)
        cls.current = conv.golden_entries(repository_model_files(), FIXTURES, cls.cases)

    def test_golden_is_current(self):
        self.assertEqual(sorted(self.golden), sorted(self.current))
        for key, value in self.current.items():
            with self.subTest(model=key):
                self.assertEqual(self.golden[key], value)

    def test_every_repository_worker_converts(self):
        repository = {k: v for k, v in self.current.items() if not k.startswith("cases#")}
        self.assertGreaterEqual(len(repository), 50)
        failures = {k: v["error"] for k, v in repository.items() if "error" in v}
        self.assertEqual(failures, {})

    def test_converted_specs_use_known_layers(self):
        known = {"linear", "conv2d", "maxpool2d", "avgpool2d", "batchnorm1d", "batchnorm2d", "layernorm", "dropout",
                 "flatten", "reshape", "permute", "embedding", "lstm", "rnn", "multihead_attention",
                 "positional_encoding", "transformer_encoder", "seq_pool", "scaling", "unscaling", "bounding",
                 "relu", "elu", "selu", "gelu", "silu", "sigmoid", "tanh", "hardtanh", "hardsigmoid", "softplus",
                 "softsign", "leaky_relu", "softmax", "log_softmax"}
        for key, value in self.current.items():
            if "ok" not in value:
                continue
            for layer in value["ok"]["train_params"]["model_spec"].split(";"):
                self.assertIn(layer.strip().split("(")[0], known, key)


class MappingTest(unittest.TestCase):
    def test_layer_codes_match_definitions(self):
        for name, code in defs.LayerTypeMap.items():
            self.assertIn(int(code), conv.LEGACY_LAYER_NAMES, name)

    def test_activation_codes_match_definitions(self):
        self.assertEqual(sorted(int(c) for c in defs.ActivationFunctionsMap.values()), sorted(conv.ACTIVATIONS))

    def test_loss_and_optimizer_codes_match_definitions(self):
        self.assertEqual(sorted(defs.LossMethodMapping.values()), sorted(set(conv.LOSS_NAMES.values())))
        self.assertEqual(sorted(defs.OptimizerTypeMapping.values()), sorted(set(conv.OPT_NAMES.values())))

    def test_scaling_codes_match_definitions(self):
        self.assertEqual(sorted(int(c) for c in defs.ScalingMethodMap.values()),
                         sorted([conv.SCALING_NONE] + list(conv.SCALING_METHODS)))
        self.assertEqual(sorted(int(c) for c in defs.UnScalingMethodMap.values()),
                         sorted([conv.SCALING_NONE] + list(conv.UNSCALING_METHODS)))


class ConverterTest(unittest.TestCase):
    BASE = {"lr": "0.001", "epochs": "1", "lossMethod": "2"}

    def convert(self, **fields):
        d = dict(self.BASE)
        d.update(fields)
        return conv.convert(d)

    def test_unsupported_layer_reports_index(self):
        status, reason = self.convert(layersSizes="8x16,h4,r0,4", layerTypesList="1,13,16,15", layers_functions="1,1,1,2")
        self.assertEqual(status, "error")
        self.assertEqual(reason, ("unsupported_legacy_layer", 2, "Addition"))

    def test_softmax_cross_entropy_becomes_log_softmax_nll(self):
        status, params, warnings = self.convert(layersSizes="4,3", layerTypesList="1,5", layers_functions="1,4", lossMethod="6")
        self.assertEqual(status, "ok")
        self.assertEqual(params["model_spec"], "linear(in=4,out=3); log_softmax(dim=1)")
        self.assertEqual(params["loss"], "nll")

    def test_raises_on_error(self):
        with self.assertRaises(conv.LegacyConversionError):
            conv.to_torch_train_params({"layersSizes": "4,3"})

    def test_convert_dc_cli(self):
        dc = os.path.join(FIXTURES, "inputJsonsFiles/DistributedConfig/dc_fed_5d_5w_2r_2s_4c.json")
        with tempfile.TemporaryDirectory() as tmp:
            out = os.path.join(tmp, "dc_torch.json")
            subprocess.run([sys.executable, os.path.join(HERE, "legacy_worker_converter.py"), "convert-dc", dc, "-o", out],
                           check=True, capture_output=True)
            with open(out) as f:
                doc = json.load(f)
        with open(dc) as f:
            original = json.load(f)
        self.assertEqual(sorted(doc["model_sha"]), sorted(original["model_sha"]))
        for sha, entry in doc["model_sha"].items():
            self.assertEqual(entry["infraType"], "torch")
            self.assertTrue(entry["torch_model_spec"].startswith("reshape(shape=1x28x28)"))
            self.assertEqual(entry["train_params"]["input_tensor_shape"], "[20,784]")   # nerlnetSettings.batchSize
            self.assertEqual(entry["distributedSystemToken"], original["model_sha"][sha]["distributedSystemToken"])
        self.assertEqual(doc["workers"], original["workers"])

    def test_native_entries_have_no_opennn_fields(self):
        dc = os.path.join(FIXTURES, "inputJsonsFiles/DistributedConfig/dc_fed_5d_5w_2r_2s_4c.json")
        with open(dc) as f:
            original = json.load(f)
        doc, report = conv.convert_dc(original)
        self.assertTrue(all(status == "converted" for _, status, _ in report))
        for sha, entry in doc["model_sha"].items():
            self.assertEqual(list(entry), ["infraType", "distributedSystemType", "distributedSystemArgs",
                                           "distributedSystemToken", "torch_model_spec", "train_params"])
            self.assertEqual(list(entry["train_params"])[:3], ["lr", "epochs", "optimizer"])
            self.assertIn("seed", entry["train_params"])             # federated group: same initial weights
            self.assertEqual(conv.legacy_models_of(doc), [])

    def test_rewrite_keeps_formatting(self):
        # 2 space indentation, only the model entry is rewritten
        doc = {"nerlnetSettings": {"batchSize": "8"}, "workers": [{"name": "w1", "model_sha": "abc"}],
               "model_sha": {"abc": {"layersSizes": "4,3", "layerTypesList": "1,3", "layers_functions": "1,5",
                                     "lossMethod": "2", "lr": "0.01", "epochs": "1", "infraType": "0",
                                     "_doc_lossMethod": " SSE:1 | MSE:2 |"}}}
        text = json.dumps(doc, indent=2).replace('"workers": [', '"workers":  [')   # a non canonical spacing
        new_doc, _ = conv.convert_dc(doc)
        out = conv.rewrite_text(text, doc, new_doc)
        self.assertEqual(json.loads(out), new_doc)
        self.assertIn('"workers":  [', out)
        self.assertIn('\n    "abc": {\n      "infraType": "torch",', out)
        self.assertNotIn("_doc_", out)
        self.assertEqual(new_doc["model_sha"]["abc"]["train_params"]["input_tensor_shape"], "[8,4]")

    def test_convert_worker_cli(self):
        worker = os.path.join(FIXTURES, "inputJsonsFiles/Workers/worker_fed_client.json")
        with tempfile.TemporaryDirectory() as tmp:
            out = os.path.join(tmp, "worker.json")
            subprocess.run([sys.executable, os.path.join(HERE, "legacy_worker_converter.py"), "convert-worker", worker,
                            "-o", out, "--batch-size", "50"], check=True, capture_output=True)
            with open(out) as f:
                text = f.read()
        entry = json.loads(text)
        self.assertTrue(text.endswith("}\n"))
        self.assertEqual(entry["infraType"], "torch")
        self.assertEqual(entry["torch_model_spec"], "linear(in=5,out=10); relu(); linear(in=10,out=5); relu(); "
                                                    "linear(in=5,out=3); hardsigmoid(); linear(in=3,out=3); softmax(dim=1)")
        self.assertEqual(entry["train_params"]["input_tensor_shape"], "[50,5]")
        self.assertFalse(any(k.startswith("_doc_") or k in ("layersSizes", "modelType", "lossMethod") for k in entry))


def repository_config_files():
    files = []
    for d in MODEL_DIRS + ["tests/inputTorchJsonsFiles"]:
        for pattern in ("*.json", "*.json.noip"):
            files += glob.glob(os.path.join(REPO, d, "**", pattern), recursive=True)
    return sorted(set(files))


class RepositoryFilesTest(unittest.TestCase):
    """The configuration files shipped in the repository use native torch / ONNX entries only."""

    def test_no_legacy_models_left(self):
        legacy = {}
        for path in repository_config_files():
            with open(path) as f:
                try:
                    doc = json.load(f)
                except ValueError:
                    continue
            if isinstance(doc, dict) and conv.legacy_models_of(doc):
                legacy[os.path.relpath(path, REPO)] = [sha for sha, _ in conv.legacy_models_of(doc)]
        self.assertEqual(legacy, {})


if __name__ == "__main__":
    unittest.main()
