"""ONNX assets: object-form training artifacts and fp16 models are shipped and rewritten for devices.
Authors: David Leon"""
import json
import os
import sys
import tempfile
import unittest
from contextlib import ExitStack

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

from networkComponents import NetworkComponents, ONNX_TRAINING_ARTIFACT_KEYS  # noqa: E402
from apiServer import ApiServer  # noqa: E402


class OnnxAssetsTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        d = self.tmp.name
        for name in ("model.onnx", "model_fp16.onnx", "training_model.onnx", "eval_model.onnx",
                     "optimizer_model.onnx", "checkpoint"):
            with open(os.path.join(d, name), "wb") as f:
                f.write(name.encode())
        self.entry = {"infraType": "onnx", "onnx_path": os.path.join(d, "model.onnx"),
                      "onnx_fp16_path": os.path.join(d, "model_fp16.onnx"),
                      "onnx_training_artifacts": {k: os.path.join(d, "checkpoint" if k == "checkpoint" else f"{k}.onnx")
                                                  for k in ONNX_TRAINING_ARTIFACT_KEYS}}

    def tearDown(self):
        self.tmp.cleanup()

    def _assets(self):
        nc = NetworkComponents.__new__(NetworkComponents)
        nc.model_sha_map = {"sha1": self.entry}
        return nc._extract_onnx_assets()

    def test_every_file_is_shipped(self):
        assets = self._assets()
        fields = sorted(a["path_field"] for a in assets.values())
        self.assertIn("onnx_path", fields)
        self.assertIn("onnx_fp16_path", fields)
        for key in ONNX_TRAINING_ARTIFACT_KEYS:
            self.assertIn(f"onnx_training_artifacts.{key}", fields)
        self.assertTrue(all(a["remote_path"].startswith("/tmp/nerlnet/onnx/models/sha1/") for a in assets.values()))

    def test_dc_rewrite_targets_nested_fields(self):
        dc_path = os.path.join(self.tmp.name, "dc.json")
        with open(dc_path, "w") as f:
            json.dump({"model_sha": {"sha1": self.entry}}, f)
        api = ApiServer.__new__(ApiServer)
        with ExitStack() as stack:
            stream = api._prepare_dc_stream(stack, dc_path, self._assets())
            dc = json.loads(stream.read())
        entry = dc["model_sha"]["sha1"]
        self.assertEqual(entry["onnx_path"], "/tmp/nerlnet/onnx/models/sha1/model.onnx")
        self.assertEqual(entry["onnx_fp16_path"], "/tmp/nerlnet/onnx/models/sha1/model_fp16.onnx")
        self.assertEqual(entry["onnx_training_artifacts"]["checkpoint"], "/tmp/nerlnet/onnx/models/sha1/checkpoint")
        self.assertEqual(entry["onnx_training_artifacts"]["training_model"],
                         "/tmp/nerlnet/onnx/models/sha1/training_model.onnx")

    def test_directory_form_skips_hidden_files(self):
        artifacts_dir = os.path.join(self.tmp.name, "artifacts")
        os.makedirs(artifacts_dir)
        for name in ("training_model.onnx", "checkpoint", ".DS_Store", ".checkpoint.swp"):
            with open(os.path.join(artifacts_dir, name), "wb") as f:
                f.write(name.encode())
        self.entry = {"infraType": "onnx", "onnx_path": os.path.join(self.tmp.name, "model.onnx"),
                      "onnx_training_artifacts": artifacts_dir}
        remote = sorted(a["remote_path"] for a in self._assets().values()
                        if a["path_field"] == "onnx_training_artifacts")
        self.assertEqual(remote, ["/tmp/nerlnet/onnx/models/sha1/checkpoint",
                                  "/tmp/nerlnet/onnx/models/sha1/training_model.onnx"])


if __name__ == "__main__":
    unittest.main()
