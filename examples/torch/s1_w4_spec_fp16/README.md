# Torch layer-spec model with FP16 (quantized) batches

1 source, 2 clients, 4 libtorch workers on the synthetic 3-gaussians dataset.

* **Model** - built from the `torch_model_spec` layer-spec DSL (no TorchScript file).
* **Training** - AdamW with a cosine learning rate schedule after 10 warm up updates,
  label smoothing, gradient clipping and Kaiming initialization (all train_params).
* **Quantization** - the experiment flow streams batches as `float16` (`nerltensorType`),
  half of the FP32 bytes on the wire; the workers use `model_dtype: match_input`, so the
  model runs in float16 when the batches are float16 (losses are computed in float32).

| File | Purpose |
|------|---------|
| `dc_torch_spec_fp16_s1_w4.json` | distributed config: entities + the torch model entry |
| `conn_torch_spec_fp16_s1_w4.json` | connections map |
| `exp_torch_spec_fp16_s1_w4.json` | experiment flow (training + prediction, float16 batches) |

Requirements: `./NerlnetInstall.sh --torch` and `./NerlnetBuild.sh --infra torch` (or `all`).
Set the device `ipv4` in the distributed config before running. See
[src_cpp/torchBridge/Readme.md](../../../src_cpp/torchBridge/Readme.md) for every option.
