#!/usr/bin/env python3
"""
Authors: David Leon

inspect_onnx.py - describes an .onnx model as JSON for NerlDesigner / NerlWorld.

    python3 src_py/onnxTools/inspect_onnx.py model.onnx [--batch-size 50] [--labels 3] [--pretty]

Needs no third party package (pure Python protobuf reader). Output:

    {
      "path": "...", "size_bytes": 1234, "sha256": "...",
      "ir_version": 8, "opset": 17, "opsets": {"": 17}, "producer": "pytorch 2.5",
      "inputs":  [{"name": "input", "type": "float", "shape": ["batch", 5], "nerltensor_type": "float"}],
      "outputs": [{"name": "probs", "type": "float", "shape": ["batch", 3], "nerltensor_type": "float"}],
      "initializers": 4, "weights_count": 75, "external_data": false,
      "dynamic_batch": true,
      "nerlnet": {                       # ready to paste into a DC model entry
        "infraType": "onnx",
        "onnx_path": "...", "onnx_checksum": "<sha256>",
        "train_params": {"input_tensor_shape": [50, 5], "labels_shape": [50, 3], "input_name": "input", ...}
      },
      "warnings": [...]
    }

Exit codes: 0 ok, 1 unreadable / invalid model.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from onnx_model_reader import OnnxFormatError, read_model  # noqa: E402


def sha256_of(path: str) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def describe(path: str, batch_size: int = 0, labels: int = 0) -> dict:
    info = read_model(path)
    warnings = []
    if len(info.inputs) != 1:
        warnings.append(f"model has {len(info.inputs)} inputs; Nerlnet ONNX workers feed a single input tensor")
    first_in = info.inputs[0] if info.inputs else None
    first_out = info.outputs[0] if info.outputs else None
    dynamic_batch = bool(first_in and first_in.has_shape and first_in.dims and not isinstance(first_in.dims[0], int))
    if first_in and first_in.dims and isinstance(first_in.dims[0], int) and first_in.dims[0] > 0:
        warnings.append(f"fixed batch size {first_in.dims[0]}: Nerlnet runs larger batches in chunks; "
                        "export with a dynamic batch axis for best performance")
    if any(i.external for i in info.initializers):
        warnings.append("initializers use external data files: ship them next to the model; weights exchange is unsupported")

    train_params = {}
    if first_in is not None:
        sample = first_in.dims[1:] if first_in.has_shape else []
        if sample and all(isinstance(d, int) for d in sample):
            train_params["input_tensor_shape"] = [batch_size or (first_in.dims[0] if isinstance(first_in.dims[0], int) else 1)] + sample
        else:
            warnings.append("input sample dims are dynamic: set input_tensor_shape in train_params")
        train_params["input_name"] = first_in.name
        if first_in.elem_type not in ("float", "float16", "double", "bfloat16", "uint8", "int8", "int16", "int32", "int64"):
            warnings.append(f"input element type {first_in.elem_type} is not fed by NerlTensors")
    if first_out is not None:
        train_params["output_name"] = first_out.name
        out_sample = first_out.dims[1:] if first_out.has_shape else []
        if labels:
            train_params["labels_shape"] = [train_params.get("input_tensor_shape", [batch_size or 1])[0], labels]
        elif out_sample and all(isinstance(d, int) for d in out_sample):
            train_params["labels_shape"] = [train_params.get("input_tensor_shape", [batch_size or 1])[0]] + out_sample

    checksum = sha256_of(path)
    return {
        "path": os.path.abspath(path),
        "size_bytes": os.path.getsize(path),
        "sha256": checksum,
        "ir_version": info.ir_version,
        "opset": info.default_opset,
        "opsets": {domain: version for domain, version in info.opsets},
        "producer": (info.producer_name + " " + info.producer_version).strip(),
        "graph_name": info.graph_name,
        "inputs": [v.to_dict() for v in info.inputs],
        "outputs": [v.to_dict() for v in info.outputs],
        "initializers": len(info.initializers),
        "weights_count": info.weights_count,
        "external_data": any(i.external for i in info.initializers),
        "dynamic_batch": dynamic_batch,
        "nerlnet": {
            "infraType": "onnx",
            "onnx_path": path,
            "onnx_checksum": checksum,
            "train_params": train_params,
        },
        "warnings": warnings,
    }


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="Describe an ONNX model as JSON (for NerlDesigner / NerlWorld).")
    parser.add_argument("model", help="path to the .onnx file")
    parser.add_argument("--batch-size", type=int, default=0, help="batch size used in the suggested train_params")
    parser.add_argument("--labels", type=int, default=0, help="labels per sample (default: the output size)")
    parser.add_argument("--pretty", action="store_true", help="indent the JSON output")
    args = parser.parse_args(argv)
    try:
        result = describe(args.model, args.batch_size, args.labels)
    except (OSError, OnnxFormatError) as e:
        json.dump({"path": args.model, "error": str(e)}, sys.stdout)
        sys.stdout.write("\n")
        return 1
    json.dump(result, sys.stdout, indent=2 if args.pretty else None)
    sys.stdout.write("\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
