#!/usr/bin/env python3
"""
Authors: David Leon

generate_training_artifacts.py - prepares an ONNX model for on-device training
by Nerlnet ONNX workers (ONNX Runtime Training API).

    python3 src_py/onnxTools/generate_training_artifacts.py model.onnx --out-dir artifacts \\
        --loss crossentropy --optimizer adamw [--frozen fc1.weight,...] [--requires-grad ...] \\
        [--no-predictions-output]

Writes training_model.onnx, eval_model.onnx, optimizer_model.onnx and checkpoint
into --out-dir and prints the "onnx_training_artifacts" block of the DC model
entry (paths relative to the current directory):

    "onnx_training_artifacts": {
        "training_model": "artifacts/training_model.onnx",
        "eval_model": "artifacts/eval_model.onnx",
        "optimizer_model": "artifacts/optimizer_model.onnx",
        "checkpoint": "artifacts/checkpoint"
    }

Requirements: `pip install onnx onnxruntime-training torch` (onnxruntime.training
imports PyTorch; the CPU wheel is enough). The last onnxruntime-training release is 1.19.2: PyPI wheels exist for
Linux x86_64 with Python 3.8 - 3.11 only, and the C/C++ training packages for
Linux x64 / aarch64 and Windows; there are no macOS training builds. Generate the
artifacts on Linux x86_64 (or in an amd64 container) and ship them to the
devices; Nerlnet workers need a training-enabled ONNX Runtime
(./NerlnetInstall.sh --onnx --onnx-training) to train on them.

Loss choices (labels input "labels"):
    crossentropy  int64 class indices [batch]  (Nerlnet one-hot label rows are converted with argmax)
    mse | l1      float labels [batch, outputs]
    bce           float labels in [0, 1] [batch, outputs] (BCEWithLogits)

The training model also outputs the model predictions (the inference model's
first output) after the loss, so a worker can report the accuracy of the same
forward pass as its loss (federated global_accuracy, classification models).
Workers that only read the loss are unaffected; --no-predictions-output writes
a training model with the loss as its only output.
"""
from __future__ import annotations

import argparse
import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

INSTALL_HELP = """onnxruntime.training is not installed.

  pip install onnx onnxruntime-training torch  (wheels: Linux x86_64, Python 3.8 - 3.11, last release 1.19.2;
                                               onnxruntime.training imports torch, the CPU wheel is enough)

There are no macOS / aarch64 wheels: generate the artifacts on Linux x86_64, e.g. in a container:
  docker run --rm --platform linux/amd64 -v "$PWD:/w" -w /w python:3.11 sh -c \\
    "pip install 'numpy<2' onnx==1.16.2 onnxruntime-training==1.19.2 torch==2.4.1 --extra-index-url https://download.pytorch.org/whl/cpu \\
     && python src_py/onnxTools/generate_training_artifacts.py ...")
and copy the four files to the devices."""


def trainable_initializers(model, frozen, requires_grad):
    """Names of the floating point initializers to train (all but frozen, or exactly requires_grad)."""
    floating = {1, 10, 11, 16}
    names = [init.name for init in model.graph.initializer if init.data_type in floating and len(init.dims) > 0]
    if requires_grad:
        missing = [n for n in requires_grad if n not in names]
        if missing:
            raise SystemExit(f"--requires-grad names not found among the model initializers: {missing}")
        return list(requires_grad), [n for n in names if n not in requires_grad]
    trainable = [n for n in names if n not in frozen]
    return trainable, [n for n in names if n in frozen]


def predictions_output(model, disabled):
    """Name of the model output added to the training model after the loss (None: loss only)."""
    if disabled or not model.graph.output:
        return None
    return model.graph.output[0].name


def main(argv=None) -> int:
    p = argparse.ArgumentParser(description="Generate ONNX Runtime training artifacts for Nerlnet ONNX workers.")
    p.add_argument("model", help="inference .onnx model (e.g. from export_torch_to_onnx.py)")
    p.add_argument("--out-dir", required=True, help="directory for the four artifacts")
    p.add_argument("--loss", choices=["crossentropy", "mse", "l1", "bce"], default="crossentropy")
    p.add_argument("--optimizer", choices=["adamw", "sgd"], default="adamw")
    p.add_argument("--frozen", default="", help="comma separated initializers that stay fixed")
    p.add_argument("--requires-grad", default="", help="comma separated initializers to train (default: all floating ones)")
    p.add_argument("--no-predictions-output", action="store_true",
                   help="training model outputs the loss only (default: loss, then the model predictions)")
    args = p.parse_args(argv)

    try:
        import onnx
        from onnxruntime.training import artifacts
    except ImportError as e:
        print(INSTALL_HELP + f"\n\n(import error: {e})", file=sys.stderr)
        return 2

    model = onnx.load(args.model)
    frozen = [n for n in args.frozen.split(",") if n]
    requires = [n for n in args.requires_grad.split(",") if n]
    trainable, fixed = trainable_initializers(model, frozen, requires)
    if not trainable:
        raise SystemExit("no trainable initializers")

    loss = {"crossentropy": artifacts.LossType.CrossEntropyLoss, "mse": artifacts.LossType.MSELoss,
            "l1": artifacts.LossType.L1Loss, "bce": artifacts.LossType.BCEWithLogitsLoss}[args.loss]
    optimizer = {"adamw": artifacts.OptimType.AdamW, "sgd": artifacts.OptimType.SGD}[args.optimizer]
    os.makedirs(args.out_dir, exist_ok=True)
    common = dict(requires_grad=trainable, frozen_params=fixed, loss=loss, optimizer=optimizer, artifact_directory=args.out_dir)
    predictions = predictions_output(model, args.no_predictions_output)
    if predictions:
        try:
            artifacts.generate_artifacts(model, additional_output_names=[predictions], **common)
        except TypeError:  # onnxruntime-training without additional_output_names
            print("warning: this onnxruntime-training cannot add the predictions output; "
                  "workers will not report a training accuracy", file=sys.stderr)
            artifacts.generate_artifacts(model, **common)
    else:
        artifacts.generate_artifacts(model, **common)

    paths = {
        "training_model": os.path.join(args.out_dir, "training_model.onnx"),
        "eval_model": os.path.join(args.out_dir, "eval_model.onnx"),
        "optimizer_model": os.path.join(args.out_dir, "optimizer_model.onnx"),
        "checkpoint": os.path.join(args.out_dir, "checkpoint"),
    }
    missing = [k for k, v in paths.items() if not os.path.exists(v)]
    if missing:
        print(f"onnxruntime did not write: {missing}", file=sys.stderr)
        return 1
    labels_dtype = "int64" if args.loss == "crossentropy" else "float32"
    json.dump({"onnx_training_artifacts": paths, "trainable": trainable, "frozen": fixed,
               "train_params_hint": {"labels_dtype": labels_dtype}}, sys.stdout, indent=2)
    sys.stdout.write("\n")
    return 0


if __name__ == "__main__":
    sys.exit(main())
