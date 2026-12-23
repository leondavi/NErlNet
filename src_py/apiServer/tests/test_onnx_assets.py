"""ONNX assets: object-form training artifacts and fp16 models are shipped and rewritten for devices.
Authors: David Leon"""
import json
import os
import re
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
        self.assertTrue(all(a["remote_path"].startswith("onnx/models/sha1/") for a in assets.values()))

    def test_dc_rewrite_targets_nested_fields(self):
        dc_path = os.path.join(self.tmp.name, "dc.json")
        with open(dc_path, "w") as f:
            json.dump({"model_sha": {"sha1": self.entry}}, f)
        api = ApiServer.__new__(ApiServer)
        with ExitStack() as stack:
            stream = api._prepare_dc_stream(stack, dc_path, self._assets())
            dc = json.loads(stream.read())
        entry = dc["model_sha"]["sha1"]
        self.assertEqual(entry["onnx_path"], "onnx/models/sha1/model.onnx")
        self.assertEqual(entry["onnx_fp16_path"], "onnx/models/sha1/model_fp16.onnx")
        self.assertEqual(entry["onnx_training_artifacts"]["checkpoint"], "onnx/models/sha1/checkpoint")
        self.assertEqual(entry["onnx_training_artifacts"]["training_model"],
                         "onnx/models/sha1/training_model.onnx")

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
        self.assertEqual(remote, ["onnx/models/sha1/checkpoint",
                                  "onnx/models/sha1/training_model.onnx"])


DEVICE_NAME = re.compile(r"[A-Za-z0-9._-]{1,128}")  # nerl_tools:upload_name/1


class DeviceUploadNamesTests(unittest.TestCase):
    """Staged names follow the device upload rules (nerl_tools:upload_destination/1) and never collide."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()

    def tearDown(self):
        self.tmp.cleanup()

    def _file(self, relative, content=None):
        path = os.path.join(self.tmp.name, relative)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "wb") as f:
            f.write((content if content is not None else relative).encode())
        return path

    def _components(self, model_sha_map):
        nc = NetworkComponents.__new__(NetworkComponents)
        nc.model_sha_map = model_sha_map
        return nc

    def test_fp32_and_fp16_with_the_same_file_name_are_rejected(self):
        fp32, fp16 = self._file("fp32/mnist.onnx"), self._file("fp16/mnist.onnx")
        nc = self._components({"sha1": {"infraType": "onnx", "onnx_path": fp32, "onnx_fp16_path": fp16}})
        with self.assertRaises(ValueError) as info:
            nc._extract_onnx_assets()
        self.assertIn(fp32, str(info.exception))
        self.assertIn(fp16, str(info.exception))

    def test_the_same_file_in_two_fields_is_shipped_once(self):
        model = self._file("model.onnx")
        nc = self._components({"sha1": {"infraType": "onnx", "onnx_path": model, "onnx_fp16_path": model}})
        assets = nc._extract_onnx_assets()
        self.assertEqual({a["remote_path"] for a in assets.values()}, {"onnx/models/sha1/model.onnx"})
        api = ApiServer.__new__(ApiServer)
        with ExitStack() as stack:
            fields = [field for field, _ in api._build_torch_file_payloads(stack, assets)]
        self.assertEqual(fields, ["onnx/models/sha1/model.onnx"])  # one multipart part per device path

    def test_names_the_devices_reject_are_reported_before_upload(self):
        for name in ("my model (1).onnx", "mod\u00e8le.onnx", "model.bin", "m" * 124 + ".onnx"):
            path = self._file(name)
            nc = self._components({"sha1": {"infraType": "onnx", "onnx_path": path}})
            with self.assertRaises(ValueError, msg=name) as info:
                nc._extract_onnx_assets()
            self.assertIn(path, str(info.exception))

    def test_torch_names_the_devices_reject_are_reported(self):
        path = self._file("my net.pt")
        nc = self._components({"sha1": {"infraType": "torch", "pt_path": path}})
        with self.assertRaises(ValueError) as info:
            nc._extract_torch_assets()
        self.assertIn(path, str(info.exception))

    def test_directory_form_file_with_a_rejected_extension_is_reported(self):
        model = self._file("model.onnx")
        notes = self._file("artifacts/notes.txt")
        self._file("artifacts/checkpoint")
        nc = self._components({"sha1": {"infraType": "onnx", "onnx_path": model,
                                        "onnx_training_artifacts": os.path.dirname(notes)}})
        with self.assertRaises(ValueError) as info:
            nc._extract_onnx_assets()
        self.assertIn(notes, str(info.exception))

    def test_non_ascii_sha_gives_an_ascii_device_directory(self):
        model = self._file("model.onnx")
        pt = self._file("model.pt")
        nc = self._components({"sha\u00e91": {"infraType": "onnx", "onnx_path": model},
                               "t\u00f6rch2": {"infraType": "torch", "pt_path": pt}})
        for asset in list(nc._extract_onnx_assets().values()) + list(nc._extract_torch_assets().values()):
            for component in asset["remote_path"].split("/"):
                self.assertIsNotNone(DEVICE_NAME.fullmatch(component), asset["remote_path"])

    def test_valid_names_are_accepted(self):
        model = self._file("Model-v1.2_final.ONNX")
        data = self._file("Model-v1.2_final.ONNX.data")
        ckpt = self._file("artifacts/checkpoint")
        self._file("artifacts/training_model.onnx")
        nc = self._components({"sha1": {"infraType": "onnx", "onnx_path": model,
                                        "onnx_training_artifacts": os.path.dirname(ckpt)}})
        self.assertEqual(len(nc._extract_onnx_assets()), 3)
        self.assertTrue(os.path.isfile(data))


def _pb_key(field, wire):
    return _pb_varint(field << 3 | wire)


def _pb_varint(value):
    out = bytearray()
    while True:
        byte = value & 0x7F
        value >>= 7
        out.append(byte | (0x80 if value else 0))
        if not value:
            return bytes(out)


def _pb_bytes(field, payload):
    return _pb_key(field, 2) + _pb_varint(len(payload)) + payload


def onnx_with_external_data(location):
    """A minimal ModelProto whose initializer 'w' keeps its data in the file `location`."""
    entry = _pb_bytes(1, b"location") + _pb_bytes(2, location.encode())
    initializer = (_pb_key(1, 0) + _pb_varint(2) + _pb_key(2, 0) + _pb_varint(1) + _pb_bytes(8, b"w")
                   + _pb_bytes(13, entry) + _pb_key(14, 0) + _pb_varint(1))
    return _pb_key(1, 0) + _pb_varint(7) + _pb_bytes(7, _pb_bytes(5, initializer))


class ExternalDataTests(unittest.TestCase):
    """ONNX external data files are staged next to their model (the devices load them relative to it)."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()

    def tearDown(self):
        self.tmp.cleanup()

    def _write(self, name, content):
        path = os.path.join(self.tmp.name, name)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "wb") as f:
            f.write(content)
        return path

    def _assets(self, entry):
        nc = NetworkComponents.__new__(NetworkComponents)
        nc.model_sha_map = {"sha1": entry}
        return nc._extract_onnx_assets()

    def test_external_data_file_is_shipped_and_not_written_into_the_dc(self):
        model = self._write("big/model.onnx", onnx_with_external_data("model.onnx.data"))
        data = self._write("big/model.onnx.data", b"\0" * 8)
        assets = self._assets({"infraType": "onnx", "onnx_path": model})
        staged = {a["remote_path"]: a["local_path"] for a in assets.values()}
        self.assertEqual(staged, {"onnx/models/sha1/model.onnx": model, "onnx/models/sha1/model.onnx.data": data})

        dc_path = self._write("dc.json", json.dumps({"model_sha": {"sha1": {"infraType": "onnx", "onnx_path": model}}}).encode())
        api = ApiServer.__new__(ApiServer)
        with ExitStack() as stack:
            dc = json.loads(api._prepare_dc_stream(stack, dc_path, assets).read())
            fields = [field for field, _ in api._build_torch_file_payloads(stack, assets)]
        self.assertEqual(dc["model_sha"]["sha1"], {"infraType": "onnx", "onnx_path": "onnx/models/sha1/model.onnx"})
        self.assertEqual(sorted(fields), ["onnx/models/sha1/model.onnx", "onnx/models/sha1/model.onnx.data"])

    def test_missing_or_unshippable_external_data_is_reported(self):
        missing = self._write("a/model.onnx", onnx_with_external_data("model.onnx.data"))
        with self.assertRaises(ValueError) as info:
            self._assets({"infraType": "onnx", "onnx_path": missing})
        self.assertIn("model.onnx.data", str(info.exception))
        nested = self._write("b/model.onnx", onnx_with_external_data("weights/model.data"))
        self._write("b/weights/model.data", b"x")
        with self.assertRaises(ValueError) as info:
            self._assets({"infraType": "onnx", "onnx_path": nested})
        self.assertIn("weights/model.data", str(info.exception))
        bad_extension = self._write("c/model.onnx", onnx_with_external_data("model.bin"))
        bin_path = self._write("c/model.bin", b"x")
        with self.assertRaises(ValueError) as info:
            self._assets({"infraType": "onnx", "onnx_path": bad_extension})
        self.assertIn(bin_path, str(info.exception))

    def test_model_without_external_data_or_not_parsable_ships_alone(self):
        model = self._write("model.onnx", b"not a protobuf model")
        self.assertEqual([a["remote_path"] for a in self._assets({"infraType": "onnx", "onnx_path": model}).values()],
                         ["onnx/models/sha1/model.onnx"])


if __name__ == "__main__":
    unittest.main()
