#!/usr/bin/env python3
"""
Authors: David Leon

export_torch_to_onnx.py - exports a PyTorch model to ONNX for Nerlnet ONNX workers.

Sources (one of):
    --pt model.pt                TorchScript archive (torch.jit.save / Nerlnet pt_path)
    --spec "linear(in=5,out=8); relu(); linear(in=8,out=3)"
    --spec-file model.spec       Nerlnet layer-spec DSL (torch_model_spec, see src_cpp/torchBridge/Readme.md)
    --module pkg.mod:factory     Python callable returning an nn.Module (e.g. your own model class)

    python3 src_py/onnxTools/export_torch_to_onnx.py --spec "linear(in=5,out=8); relu(); linear(in=8,out=3)" \\
        --input-shape 5 --output model.onnx [--fp16] [--state-dict weights.pt] [--opset 17]

--input-shape is the per-sample shape (without the batch dim): "5", "1x28x28", "[20, 3]".
The batch axis is dynamic (named "batch") unless --static-batch N is given.
--fp16 also writes <output>_fp16.onnx (model and input in float16) for workers
with "model_dtype": "match_input" / "float16" and "onnx_fp16_path".
--softmax appends a softmax over dim 1 (classification probabilities).
The export is verified with onnxruntime (when installed) against PyTorch.

Prints a JSON summary (paths, sha256, inputs / outputs) on success.
"""
from __future__ import annotations

import argparse
import hashlib
import importlib
import json
import os
import re
import sys
from typing import List

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))


def parse_shape(text: str) -> List[int]:
    # only integers separated by 'x', ',' or blanks (optionally in brackets): "2.5" or "-5"
    # must be rejected, not silently read as [2, 5] / [5]
    if not re.fullmatch(r"\s*\[?\s*\d+(?:\s*[x,\s]\s*\d+)*\s*\]?\s*", text):
        raise ValueError(f"invalid shape '{text}'")
    dims = [int(t) for t in re.findall(r"\d+", text)]
    if not dims or any(d <= 0 for d in dims):
        raise ValueError(f"invalid shape '{text}'")
    return dims


def sha256_of(path: str) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def load_model(args):
    import torch

    if args.pt:
        jit = getattr(torch, "jit", None)
        if jit is None or not hasattr(jit, "load"):
            raise SystemExit(f"PyTorch {torch.__version__} cannot load TorchScript archives (no torch.jit); "
                             "use --spec / --module, or a PyTorch release with TorchScript support")
        return jit.load(args.pt, map_location="cpu")
    if args.spec or args.spec_file:
        from torch_spec import build_model

        spec = args.spec if args.spec else open(args.spec_file, encoding="utf-8").read()
        return build_model(spec)
    if args.module:
        module_name, _, attr = args.module.partition(":")
        factory = getattr(importlib.import_module(module_name), attr or "model")
        return factory() if callable(factory) and not isinstance(factory, torch.nn.Module) else factory
    raise SystemExit("give a model: --pt, --spec, --spec-file or --module")


def make_example(model, batch, sample_shape, dtype):
    """Random example input; token ids in [0, num) for models starting with an embedding."""
    import torch
    from torch_spec import TokenEmbedding

    first = next(iter(model.children()), None) if isinstance(model, torch.nn.Sequential) else None
    if isinstance(first, torch.nn.Sequential):
        first = next(iter(first.children()), None)
    if isinstance(first, (TokenEmbedding, torch.nn.Embedding)):
        num = first.embedding.num_embeddings if isinstance(first, TokenEmbedding) else first.num_embeddings
        return torch.randint(0, num, (batch, *sample_shape)).to(dtype)
    return torch.randn(batch, *sample_shape, dtype=dtype)


def export(model, sample_shape, output, opset, static_batch, input_name, output_name, dtype):
    import torch

    batch = static_batch or 2
    example = make_example(model, batch, sample_shape, dtype)
    dynamic_axes = None if static_batch else {input_name: {0: "batch"}, output_name: {0: "batch"}}
    kwargs = dict(input_names=[input_name], output_names=[output_name], opset_version=opset, dynamic_axes=dynamic_axes,
                  do_constant_folding=True)
    try:
        torch.onnx.export(model, (example,), output, dynamo=False, **kwargs)  # TorchScript exporter: stable dynamic_axes
    except TypeError:
        torch.onnx.export(model, (example,), output, **kwargs)  # torch versions without the dynamo flag
    return example


def verify(model, example, path, input_name):
    """Max abs difference between PyTorch and onnxruntime on the example (None if onnxruntime is missing)."""
    try:
        import numpy as np
        import onnxruntime as ort
    except ImportError:
        return None
    import torch

    with torch.no_grad():
        expected = model(example)
    if isinstance(expected, (tuple, list)):
        expected = expected[0]
    session = ort.InferenceSession(path, providers=["CPUExecutionProvider"])
    got = session.run(None, {input_name: example.numpy()})[0]
    return float(np.abs(got.astype(np.float64) - expected.double().numpy()).max())


def main(argv=None) -> int:
    p = argparse.ArgumentParser(description="Export a PyTorch / Nerlnet layer-spec model to ONNX.")
    src = p.add_mutually_exclusive_group(required=True)
    src.add_argument("--pt", help="TorchScript archive (.pt)")
    src.add_argument("--spec", help="Nerlnet layer-spec DSL string")
    src.add_argument("--spec-file", help="file holding a layer-spec DSL")
    src.add_argument("--module", help="python 'package.module:factory' returning an nn.Module")
    p.add_argument("--input-shape", required=True, help="per-sample input shape without the batch dim, e.g. 5 or 1x28x28")
    p.add_argument("--output", "-o", required=True, help="output .onnx path")
    p.add_argument("--state-dict", help="load these weights (torch.save(state_dict)) before exporting")
    p.add_argument("--opset", type=int, default=17, help="ONNX opset (default 17)")
    p.add_argument("--static-batch", type=int, default=0, help="fixed batch size instead of a dynamic batch axis")
    p.add_argument("--input-name", default="input")
    p.add_argument("--output-name", default="output")
    p.add_argument("--softmax", action="store_true", help="append softmax(dim=1) to the model")
    p.add_argument("--fp16", action="store_true", help="also write <output>_fp16.onnx (float16 model and input)")
    p.add_argument("--seed", type=int, default=0, help="torch.manual_seed for spec models without --state-dict")
    args = p.parse_args(argv)

    try:
        import torch
    except ImportError:
        print("PyTorch is required: pip install torch onnx onnxruntime (onnxscript for torch >= 2.6)", file=sys.stderr)
        return 2

    torch.manual_seed(args.seed)
    sample_shape = parse_shape(args.input_shape)
    model = load_model(args)
    if args.state_dict:
        model.load_state_dict(torch.load(args.state_dict, map_location="cpu"))
    if args.softmax:
        model = torch.nn.Sequential(model, torch.nn.Softmax(dim=1))
    model.eval()

    outputs = []
    example = export(model, sample_shape, args.output, args.opset, args.static_batch, args.input_name, args.output_name, torch.float32)
    outputs.append({"path": args.output, "dtype": "float32", "sha256": sha256_of(args.output),
                    "max_abs_diff_vs_torch": verify(model, example, args.output, args.input_name)})
    if args.fp16:
        root, ext = os.path.splitext(args.output)
        fp16_path = f"{root}_fp16{ext or '.onnx'}"
        export(model.half(), sample_shape, fp16_path, args.opset, args.static_batch, args.input_name, args.output_name, torch.float16)
        outputs.append({"path": fp16_path, "dtype": "float16", "sha256": sha256_of(fp16_path)})

    from onnx_model_reader import read_model

    info = read_model(args.output)
    summary = {
        "models": outputs,
        "opset": info.default_opset,
        "inputs": [v.to_dict() for v in info.inputs],
        "outputs": [v.to_dict() for v in info.outputs],
        "weights_count": info.weights_count,
        "dc_model_entry": {"infraType": "onnx", "onnx_path": args.output, "onnx_checksum": outputs[0]["sha256"],
                           **({"onnx_fp16_path": outputs[1]["path"]} if args.fp16 else {})},
    }
    json.dump(summary, sys.stdout, indent=2)
    sys.stdout.write("\n")
    diff = outputs[0]["max_abs_diff_vs_torch"]
    if diff is not None and diff > 1e-3:
        print(f"warning: onnxruntime differs from PyTorch by {diff:.3g}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
