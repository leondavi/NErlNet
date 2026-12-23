# ONNX Runtime workers with FP16 (quantized) batches

1 source, 2 clients, 4 ONNX Runtime workers on the synthetic 3-gaussians dataset.

* **Model** - a 5 -> 16 -> 3 MLP written in the torch layer-spec DSL and exported to ONNX
  (dynamic batch axis) together with its float16 variant:

  ```bash
  python3 src_py/onnxTools/export_torch_to_onnx.py \
      --spec "linear(in=5,out=16); relu(); linear(in=16,out=3)" --input-shape 5 \
      --output examples/onnx/s1_w4_synthetic/models/synthetic_mlp.onnx --fp16 --seed 42
  ```

  The shipped weights are the seeded initialization (the example shows the flow, not
  accuracy): export your trained model the same way (`--state-dict weights.pt`).
* **Quantization** - the source streams `float16` batches (`nerltensorType`), half of the
  FP32 bytes on the wire. `w1`, `w2` (`model_dtype: float32`) convert them while feeding the
  float32 model; `w3`, `w4` (`model_dtype: match_input` + `onnx_fp16_path`) switch to the
  float16 model, so the edge device computes in half precision.
* **Execution provider** - `auto`: CoreML on Apple Silicon (official ONNX Runtime build),
  CUDA when available, else CPU.

| File | Purpose |
|------|---------|
| `dc_onnx_s1_w4.json` | distributed config: inference workers (any ONNX Runtime build) |
| `dc_onnx_training_s1_w4.json` | distributed config: on-device training workers (training builds, see below) |
| `conn_onnx_s1_w4.json` | connections map |
| `exp_onnx_s1_w4.json` | experiment flow (training + prediction, float16 batches) |
| `models/` | `synthetic_mlp.onnx`, `synthetic_mlp_fp16.onnx` |

Requirements: `./NerlnetInstall.sh --onnx` and `./NerlnetBuild.sh --infra onnx` (or `all`).
Set the device `ipv4` in the distributed config before running.

**Inference-only workers and the training phase.** With an ONNX Runtime build without the
Training API (Homebrew, the official inference packages) the workers answer every training
batch with `{error, <<"onnx worker is inference-only: ...">>}`, which the worker reports as a
`nan` loss; the prediction phase runs normally. To train on the devices:

```bash
# Linux x86_64 (or an amd64 container): artifacts next to the model
pip install "numpy<2" onnx==1.16.2 onnxruntime-training==1.19.2 torch==2.4.1 --extra-index-url https://download.pytorch.org/whl/cpu
python3 src_py/onnxTools/generate_training_artifacts.py examples/onnx/s1_w4_synthetic/models/synthetic_mlp.onnx \
    --out-dir examples/onnx/s1_w4_synthetic/models/artifacts --loss crossentropy --optimizer adamw
# every Linux device (x64 / aarch64)
./NerlnetInstall.sh --onnx --onnx-training && ./NerlnetBuild.sh --infra onnx
```

then run with `dc_onnx_training_s1_w4.json`. See
[src_cpp/onnxBridge/README.md](../../../src_cpp/onnxBridge/README.md) for every option.
