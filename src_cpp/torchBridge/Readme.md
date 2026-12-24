# Nerlnet libtorch workers (torchBridge)

The torch bridge lets a Nerlnet worker run on **libtorch** (the C++ core of PyTorch).
Workers are described in the distributed config either by a **layer-spec DSL**
(`torch_model_spec`, no file needed - this is what NerlDesigner generates) or by a
**TorchScript** file exported from Python (`pt_path`). Both kinds train, predict,
take part in **federated learning** (weights exchange) and accept **quantized
batches** (float16 / bfloat16 / uint8 / int8) on CPU, Apple GPUs (MPS) and NVIDIA GPUs (CUDA).

- [Architecture](#architecture)
- [Installation](#installation)
- [Platform notes: macOS (MPS) and Linux (CUDA)](#platform-notes)
- [Model entry in the distributed config](#model-entry-in-the-distributed-config)
- [Layer-spec DSL reference](#layer-spec-dsl-reference)
- [train_params reference](#train_params-reference)
- [Quantized inputs](#quantized-inputs)
- [Federated learning](#federated-learning)
- [Erlang API (nerlTorchNIF)](#erlang-api-nerltorchnif)
- [Testing](#testing)
- [Troubleshooting](#troubleshooting)

---

## Architecture

```
 Erlang (NerlnetApp)                          C++ (libnerlnet_torch.so)
 ─────────────────────────────────────        ─────────────────────────────────────────────
 workerGeneric ──nif_call──► nerlTorchNIF ──► torchNIF.h            NIF table (dirty schedulers)
   │                          │                 ├─ NerlWorkerTorchNIF.h  worker NIFs
   │  {loss,..}/{predictRes,..}                 ├─ torchTensorNIF.h      NerlTensor ops
   └◄── train / predict negotiators ◄───────────┴─ torchNifUtils.h      terms + exception barrier
                                                        │
                                          torchBridgeCore (static, no Erlang dependency)
                                                        │
        ┌──────────────────────┬────────────────────────┼───────────────────────┬──────────────────┐
  NerlWorkerTorch        TorchModel                TorchTrainConfig        TorchOptim (+Extra) TorchTensorCodec
  train / predict /      SpecTorchModel ◄─ TorchModelBuilder ◄─ TorchModelSpec (DSL parser)    NerlTensor <-> tensor
  weights / checkpoints  ScriptTorchModel (TorchScript)        TorchLayers (custom modules)    (nerltensorCodec)
  per worker mutex       TorchDevice (cpu / cuda / mps)                           TorchLrScheduler
```

| File | Role |
|------|------|
| `torchNIF.h/.cpp` | NIF function table, `ERL_NIF_INIT(nerlTorchNIF, ...)`, runtime setup on load |
| `NerlWorkerTorchNIF.h` | worker NIFs: create / remove / train / predict / weights / checkpoints / info |
| `torchTensorNIF.h` | `encode_nif`, `decode_nif`, sum, scalar multiplication, `printTensor` (all NerlTensor types) |
| `torchNifUtils.h` | Erlang term helpers and the exception barrier (`badarg` / `{error, Msg}`) |
| `NerlWorkerTorch.h/.cpp` | the worker: batch layout, dtype policy, training loop, weights exchange |
| `TorchModel.h/.cpp` | one interface over spec models and TorchScript models |
| `TorchModelSpec.h/.cpp` | DSL parser with line / column error messages |
| `TorchModelBuilder.h/.cpp` | table driven DSL -> `torch::nn::Sequential`, shape check (dry run) |
| `TorchLayers.h/.cpp` | batch-first recurrent / attention / transformer / pooling / shape modules |
| `TorchTrainConfig.h/.cpp` | typed + validated `train_params` |
| `TorchOptim.h/.cpp` | optimizer factory and losses |
| `TorchOptimizersExtra.h/.cpp` | adamax, nadam, radam, adadelta, lion (PyTorch semantics) |
| `TorchLrScheduler.h/.cpp` | learning rate schedules and linear warm up |
| `TorchDevice.h/.cpp` | device selection, libtorch runtime info |
| `TorchTensorCodec.h/.cpp` | zero-copy NerlTensor decoding, encoding with dims folding |
| `tests/torch_bridge_tests.cpp` | native unit tests |
| `tests/optimizer_reference_data.h` | PyTorch reference trajectories (`tests/generate_optimizer_reference.py`) |

Design points:

- **Never blocks a normal scheduler.** Every NIF that touches a worker runs on a dirty
  CPU scheduler (checkpoints on dirty IO) and returns its result directly. The Erlang
  train / predict *negotiator* process of each worker calls the NIF and casts the result
  to the worker state machine, so the worker stays responsive while a batch trains.
- **Never crashes the VM.** Every NIF body runs behind an exception barrier: malformed
  Erlang terms raise `badarg`, everything else (unknown model, bad tensor, shape mismatch,
  libtorch errors) returns `{error, <<"message">>}`. Failed train steps reach the worker as
  a `nan` loss, failed predictions as `{predictRes, error, error, ...}` - the worker never waits forever.
- **Zero-copy input.** Batches are decoded with `torch::from_blob` over the Erlang binary
  (validated by `nerltensorCodec`), including the compact quantized types.
- **Thread safe.** The model registry is guarded by a `shared_mutex`; each worker has its own
  mutex, so train / predict / weights calls of one worker are serialized while different
  workers run in parallel.
- **Fail fast.** `train_params` and the model are validated when the worker is created; the
  spec is shape-checked with a dry forward pass and errors name the failing layer.

## Installation

One command installs libtorch for the device and writes `build/torch_env.sh`
(flags provided by `NerlnetInstall.sh`):

```bash
./NerlnetInstall.sh --torch                 # auto: CUDA build if an NVIDIA GPU is found, MPS on Apple silicon, else CPU
nerlnet build --infra torch             # libtorch workers (--infra all builds every backend)
```

| `NerlnetInstall.sh` flag | Meaning |
|------|---------|
| `--torch [auto\|cpu\|cu118\|cu121\|cu124]` | libtorch variant (default `auto`) |
| `--torch-version <x.y.z>` | libtorch version (e.g. `2.5.1`) |
| `--torch-dir <path>` | where libtorch is unpacked |
| `--torch-from-pip` | reuse the `torch` installed in the active venv / `python3` |
| `--torch-uninstall` | remove the libtorch installed by the script and `build/torch_env.sh` |

`nerlnet build` sources `build/torch_env.sh`. Manual CMake builds find libtorch in this order:
`-DTorch_DIR=<dir with TorchConfig.cmake>` / `-DTORCH_CMAKE_PREFIX`, `-DTORCH_ROOT` or `$TORCH_ROOT`,
the `torch` package of the `python3` found by CMake, then common locations
(`/usr/local/lib/libtorch`, `/opt/libtorch`, `~/libtorch`, Homebrew's `pytorch`):

```bash
source build/torch_env.sh
cmake -S . -B build/release -DNERLTORCH=ON -DNERLONN=OFF -DTORCH_ROOT=$TORCH_ROOT
cmake --build build/release --target nerlnet_torch nerltensor_nif source_nif
```

The NIF module embeds an rpath to libtorch's `lib` directory, so no
`LD_LIBRARY_PATH` / `DYLD_LIBRARY_PATH` is needed at runtime.

## Platform notes

**macOS (Apple silicon).** libtorch for macOS arm64 ships with Metal (MPS) support.
Use `"device": "mps"` or `"auto"`. MPS has no float64: inputs are cast to the model
dtype (float32 / float16) before they reach the GPU. libtorch bundles its own OpenMP
runtime (`libomp.dylib`); a process must not load a second OpenMP runtime (see
[Troubleshooting](#troubleshooting)).

**Linux (CUDA).** Install a CUDA build (`--torch cu121`, `cu124`, ...) matching the
driver, then use `"device": "cuda"`, `"cuda:1"` or `"auto"`. Inputs are copied to the
GPU with non-blocking copies; predictions are returned to the CPU contiguous.

**Edge devices (Raspberry Pi / Jetson).** Use `--torch-from-pip` with a wheel built for
the board, or a vendor libtorch with `--torch-dir`.

`"device": "auto"` picks CUDA, then MPS, then CPU. The default is `cpu`: small edge models
with several workers per device are usually fastest on the CPU.

**Threads with several workers.** A worker without `num_threads` uses the libtorch default
of the node divided by the number of torch workers on that node (at least 1;
`NERLTORCH_NUM_THREADS` overrides the default), set on every train / predict call. Before
1.7.2 each worker started the full libtorch default, and the OpenMP thread teams of workers
training at the same time spun against each other: measured on a 10-core Mac with 4 / 8
workers, 1.4x to 2.8x more samples per second with the split (up to 15x in the worst case).
An explicit `num_threads` still wins for its worker.

**MPS (Apple GPU) with several workers.** All workers of a node share one Metal device and
queue, and every batch waits for the GPU twice (loss check, loss value). Measured on an M-series
Mac: a small CNN (two conv layers, batch 64) trains at about 12 000 samples/s with one MPS
worker, but 8 000 to 11 000 samples/s in total with 2 to 4 MPS workers in the same node; a
784-256-128-10 MLP trains 12x faster on the CPU (one thread) than on MPS. Use one MPS worker
per node for larger models and the CPU for small models.

## Model entry in the distributed config

A torch worker is a `model_sha` entry with `"infraType": "torch"` and one of:

**Layer-spec DSL** (recommended, generated by NerlDesigner):

```json
"mnist_cnn": {
  "infraType": "torch",
  "distributedSystemType": "0",
  "distributedSystemArgs": "",
  "distributedSystemToken": "none",
  "torch_model_spec": "reshape(shape=1x28x28); conv2d(in=1,out=16,k=3,padding=1); relu(); maxpool2d(k=2); flatten(); linear(in=3136,out=10); log_softmax(dim=1)",
  "train_params": {
    "lr": "0.001", "optimizer": "adam", "loss": "nll",
    "input_tensor_shape": [64, 784], "labels_shape": [64, 10],
    "device": "auto", "model_dtype": "match_input", "seed": "42"
  }
}
```

**TorchScript file** exported from Python with `torch.jit.script(model).save("model.pt")`:

```json
"perceptron": {
  "infraType": "torch",
  "pt_path": "examples/torch/s1_w4_syntetic/models/synthetic_torch_example.pt",
  "pt_format": "torchscript",
  "pt_checksum": "",
  "pt_description": "pre-trained perceptron",
  "train_params": { "lr": "0.001", "input_tensor_shape": [50, 5], "labels_shape": [50, 3] }
}
```

`torch_model_spec` reaches the worker as the train param `model_spec`, `pt_path` as
`model_path`; when both are present the spec wins. Examples:
[examples/torch/s1_w4_syntetic](../../examples/torch/s1_w4_syntetic) (TorchScript) and
[examples/torch/s1_w4_spec_fp16](../../examples/torch/s1_w4_spec_fp16) (DSL + float16 batches).

## Layer-spec DSL reference

```
spec  := layer ( (';' | newline) layer )* [';']        '#' starts a comment
layer := name [ '(' [ key=value ( ',' key=value )* ] ')' ]
```

Names and keys are case-insensitive. Shapes and lists use `x`: `shape=1x28x28`,
`dims=0x2x1`. Spatial keys of convolution / pooling layers (`k`, `stride`, `padding`,
`dilation`, `output_padding`, adaptive `out`) take one value for every dim (`k=3`) or one
value per dim (`k=3x5`). Booleans are `0/1` (or `true/false`). Values in brackets are defaults; keys
without a default are required. Every layer is batch first: dense `(N, F)`, images
`(N, C, H, W)`, sequences `(N, S, E)`.

**Dense and convolution**

| Layer | Keys | Notes |
|-------|------|-------|
| `linear` | `in`, `out`, `bias[1]` | |
| `bilinear` | `in1`, `in2`, `out` | input last dim = `in1+in2` (split into x1, x2), or `in1` when `in1 == in2` (x1 = x2) |
| `conv1d` `conv2d` `conv3d` | `in`, `out`, `k`, `stride[1]`, `padding[0]`, `dilation[1]`, `groups[1]`, `bias[1]` | |
| `conv_transpose1d` `conv_transpose2d` | `in`, `out`, `k`, `stride[1]`, `padding[0]`, `output_padding[0]`, `groups[1]`, `dilation[1]`, `bias[1]` | |

**Pooling**

| Layer | Keys |
|-------|------|
| `maxpool1d` `maxpool2d` `maxpool3d` | `k`, `stride[=k]`, `padding[0]` |
| `avgpool1d` `avgpool2d` `avgpool3d` | `k`, `stride[=k]`, `padding[0]` |
| `adaptive_avgpool1d` `adaptive_avgpool2d` | `out` |
| `adaptive_maxpool1d` `adaptive_maxpool2d` | `out` |

**Normalization and regularization**

| Layer | Keys |
|-------|------|
| `batchnorm1d` `batchnorm2d` `batchnorm3d` | `features`, `eps[1e-5]`, `momentum[0.1]` |
| `layernorm` | `shape` (e.g. `64` or `10x64`), `eps[1e-5]` |
| `groupnorm` | `groups`, `channels`, `eps[1e-5]` |
| `instancenorm1d` `instancenorm2d` | `features`, `eps[1e-5]`, `affine[0]` |
| `dropout` `dropout2d` `alpha_dropout` | `p[0.5]` |

**Shape**

| Layer | Keys | Notes |
|-------|------|-------|
| `flatten` | `start[1]`, `end[-1]` | |
| `unflatten` | `dim`, `shape` | `unflatten(dim=1,shape=4x8)` |
| `reshape` | `shape` | batch dim kept: `(N, 784)` + `shape=1x28x28` -> `(N, 1, 28, 28)`; one `-1` allowed |
| `permute` | `dims` | includes the batch dim, e.g. `0x2x1` |

**Sequence models**

| Layer | Keys | Notes |
|-------|------|-------|
| `embedding` | `num`, `dim`, `padding_idx[-1]` | float token ids are rounded to int64 |
| `lstm` `gru` | `in`, `hidden`, `layers[1]`, `bidirectional[0]`, `dropout[0]`, `out[seq\|last]` | `seq`: `(N, S, H·D)`; `last`: final hidden state of the last layer, `(N, H·D)` |
| `rnn` | same + `nonlinearity[tanh\|relu]` | |
| `multihead_attention` | `dim`, `heads`, `dropout[0]` | self-attention, `dim % heads == 0` |
| `positional_encoding` | `dim`, `max_len[5000]`, `dropout[0]` | sinusoidal, not trained / not exchanged |
| `transformer_encoder` | `d_model`, `nhead`, `ff[2048]`, `layers[1]`, `dropout[0.1]`, `activation[relu\|gelu]`, `norm_first[0]` | PyTorch `TransformerEncoderLayer` semantics; pre-norm adds a final LayerNorm |
| `seq_pool` | `mode[mean\|max\|last\|first\|sum]`, `dim[1]` | reduces the sequence dim |

A 2-D input `(N, F)` to a recurrent layer is one time step when `F == in`, or a sequence
of scalars when `in == 1`; otherwise use `reshape(shape=SxF)` first.

**Legacy (OpenNN style) layers** - used by worker definitions converted from the former
OpenNN layer lists (layer sizes / types / functions)

| Layer | Keys | Notes |
|-------|------|-------|
| `scaling` | `method[minmax\|meanstd\|std\|log\|image_minmax\|none]`, `min[-1]`, `max[1]` | per-batch input normalization computed from the batch itself, per feature (dim 0): `minmax` -> `[min, max]`, `meanstd` -> `(x-mean)/std`, `std` -> `x/std`, `log` -> `log(1 + x - batch_min)`, `image_minmax` -> `x/255`. No parameters |
| `unscaling` | `method[minmax\|meanstd\|std\|log\|none]`, `min`, `max`, `mean`, `std`, `min_range[-1]`, `max_range[1]` | maps outputs back to target units with *configured* statistics (minmax: `min`,`max`; meanstd: `mean`,`std`; std: `std`; log: `min`). Without them the layer is the identity (train and predict) |
| `bounding` | `min`, `max` (each optional) | clamps the values |

Per-batch statistics make `scaling` independent of a dataset pass, but small predict
batches see small spreads (a single sample is mapped to `min` / 0); prefer normalized data
or `batchnorm1d` / `layernorm` for new models.

**Activations**

| Layer | Keys | | Layer | Keys |
|-------|------|-|-------|------|
| `relu` | | | `sigmoid` | |
| `relu6` | | | `tanh` | |
| `leaky_relu` | `slope[0.01]` | | `hardtanh` | `min[-1]`, `max[1]` |
| `prelu` | `params[1]` | | `hardswish` | |
| `elu` | `alpha[1]` | | `hardsigmoid` | |
| `selu` | | | `softplus` | `beta[1]` |
| `celu` | `alpha[1]` | | `softsign` | |
| `gelu` | `approx[none\|tanh]` | | `tanhshrink` | |
| `silu` | | | `softmax` | `dim[1]` |
| `mish` | | | `log_softmax` | `dim[1]` |
| `identity` | | | | |

**Examples**

```text
# MLP classifier
linear(in=8,out=64); relu(); dropout(p=0.2); linear(in=64,out=3)

# CNN on flattened 28x28 images
reshape(shape=1x28x28); conv2d(in=1,out=16,k=3,padding=1); batchnorm2d(features=16); relu(); maxpool2d(k=2);
conv2d(in=16,out=32,k=3,padding=1); relu(); adaptive_avgpool2d(out=1); flatten(); linear(in=32,out=10)

# LSTM on a window of 20 steps x 3 sensor channels (flattened rows of 60 values)
reshape(shape=20x3); lstm(in=3,hidden=32,layers=2,dropout=0.1,out=last); linear(in=32,out=4)

# Transformer encoder over token ids
embedding(num=1000,dim=64); positional_encoding(dim=64,max_len=256);
transformer_encoder(d_model=64,nhead=4,ff=128,layers=2,activation=gelu,norm_first=1); seq_pool(mode=mean); linear(in=64,out=2)
```

**Validation.** Unknown layers (`linera` -> *did you mean 'linear'?*), unknown or missing
keys and bad values are reported with the layer index and its line / column, e.g.
`model_spec: linear (layer 2, line 1, column 31): unknown key 'outs' (allowed: in, out, bias)`.
With `input_tensor_shape` set, a dry forward pass checks the shapes at worker creation:
`shape check failed at linear (layer 4, ...) with input shape [2, 3200]: mat1 and mat2 shapes cannot be multiplied`.
Layer modules are named `0, 1, ...` like PyTorch's `nn.Sequential`, so parameter names match a Python `state_dict`.

## train_params reference

All values are strings in the distributed config (JSON numbers / arrays are accepted too).
Lists use `x` (`1.0x2.0`, `10x20x30`); `key=value` lists (`optimizer_args`, `lr_scheduler_args`)
are separated by `,`.

**General**

| Key | Default | Description |
|-----|---------|-------------|
| `lr` (`learning_rate`) | `0.001` | learning rate (the base lr of a schedule) |
| `epochs` | `1` | local passes over every received batch |
| `optimizer` (`optim`) | `adam` | see [Optimizers](#optimizers) (legacy codes: 0-2 = sgd, 3-5 = adam) |
| `optimizer_args` | | `key=value` list of any optimizer hyper-parameter below; wins over the flat keys |
| `loss` (`loss_method`) | `mse` | `mse`, `l1`, `smooth_l1`, `huber`, `cross_entropy`, `bce`, `bce_logits`, `nll`, `kl_div` (legacy codes: 1,2,3,5 = mse, 4,7 = l1, 6,8 = cross_entropy) |
| `huber_delta` | `1.0` | delta of the huber loss |
| `label_smoothing` | `0` | cross_entropy label smoothing, in `[0, 1)` |
| `class_weights` | uniform | cross_entropy / nll per class weights, e.g. `1.0x2.0x1.0` (one per model output) |
| `grad_clip` (`max_grad_norm`) | `0` (off) | max global L2 norm of the gradients |
| `grad_accum_steps` | `1` | micro-batches whose gradients are accumulated per optimizer update (also across received batches) |
| `batch_size` | `0` (whole batch) | mini-batch size inside a received Nerlnet batch. The loss reported for a received batch is the loss of its last mini-batch in the last local epoch (the batch mean loss with the defaults `batch_size` 0 and `epochs` 1) |
| `shuffle` | `false` | shuffle samples before mini-batching |
| `input_tensor_shape` | | `[batch, d1, ...]` - every sample is reshaped to `[d1, ...]` (train and predict). Enables the shape check |
| `labels_shape` | model output | `[batch, l1, ...]`; when missing it is inferred from the model output (one value per output) |
| `labels_offset` | `default` | column where labels start; `default` = right after the inputs |
| `init` | `default` | weights of linear / bilinear / conv layers: `default` (libtorch = PyTorch init), `xavier_uniform`, `xavier_normal`, `kaiming_uniform`, `kaiming_normal`, `orthogonal`, `zeros` (biases keep their init) |
| `w_init_rand` | `false` | re-initialize TorchScript parameters N(0, 0.02) (spec models are always freshly initialized) |
| `seed` | | seeds the initialization: workers with the same seed start from identical weights (federated learning) |
| `device` | `cpu` | `auto`, `cpu`, `cuda`, `cuda:N`, `mps` |
| `num_threads` | libtorch default / torch workers of the node | intra-op threads used by this worker (see [Platform notes](#platform-notes)) |
| `model_dtype` | `auto` | `auto`, `float32`, `float16`, `bfloat16`, `match_input` - see [Quantized inputs](#quantized-inputs) |
| `input_scale` | `1` | multiplies integer inputs (uint8 / int8 / int16 / int32), e.g. `1/255` for pixels; labels are not scaled |
| `output_type` | `float` (`double` for double inputs) | NerlTensor type of predictions, e.g. `float16` for quantized results |
| `fl_include_buffers` | `true` | weights exchange includes floating point buffers (BatchNorm running statistics) |
| `init_checkpoint` | | start from saved weights: a file written by `save_models()` (relative to `<runtime>/checkpoints`, e.g. `exp1/worker_1.pt`); read by the Erlang worker, see [docs/DataPath.md](../../docs/DataPath.md#model-checkpoints) |
| `fl_reset_optimizer` | `false` | reset the optimizer state when federated weights are set (lbfgs always resets) |
| `fedprox_mu` | `0` | FedProx proximal coefficient: every optimizer update adds the gradient of `mu/2 ‖w − w_global‖²`, `w_global` = the weights of the last `set_weights_nif` (the round's global model) or `set_fedprox_anchor_nif`. Set by the client for `fedprox` collaborations (`strategy.params.mu`); `0` or no global model yet = plain training |

### Optimizers

`sgd`, `adam`, `adamw`, `rmsprop`, `adagrad` and `lbfgs` are libtorch's; `adamax`, `nadam`,
`radam`, `adadelta` and `lion` are implemented in `TorchOptimizersExtra.h` with PyTorch
semantics. All of them are checked step by step against PyTorch reference trajectories
(`tests/optimizer_reference_data.h`, generated by `tests/generate_optimizer_reference.py`).
Hyper-parameters are flat train_params or `optimizer_args` entries; unset values take the
PyTorch default of the optimizer (except `lr`, which is shared and defaults to `0.001`).

| Optimizer | Keys (default) |
|-----------|----------------|
| `sgd` | `momentum` (`0.9` - Nerlnet default), `dampening` (`0`), `nesterov` (`false`), `weight_decay` (`0`) |
| `adam` | `betas` (`0.9x0.999`, or `beta1` / `beta2`), `eps` (`1e-8`), `weight_decay` (`0`), `amsgrad` (`false`) |
| `adamw` | as adam, `weight_decay` (`0.01`) |
| `rmsprop` | `alpha` (`0.99`), `eps` (`1e-8`), `momentum` (`0`), `centered` (`false`), `weight_decay` (`0`) |
| `adagrad` | `lr_decay` (`0`), `initial_accumulator_value` (`0`), `eps` (`1e-10`), `weight_decay` (`0`) |
| `lbfgs` | `history_size` (`100`), `max_iter` (`20` iterations per step), `line_search_fn` (`none` \| `strong_wolfe`) - re-evaluates the loss with a closure; `grad_accum_steps` is ignored; typical `lr` `0.1`-`1` |
| `adamax` | `betas` (`0.9x0.999`), `eps` (`1e-8`), `weight_decay` (`0`) - PyTorch default lr `0.002` |
| `nadam` | `betas` (`0.9x0.999`), `eps` (`1e-8`), `weight_decay` (`0`), `momentum_decay` (`0.004`), `decoupled_weight_decay` (`false`) - PyTorch default lr `0.002` |
| `radam` | `betas` (`0.9x0.999`), `eps` (`1e-8`), `weight_decay` (`0`), `decoupled_weight_decay` (`false`) |
| `adadelta` | `rho` (`0.9`), `eps` (`1e-6`), `weight_decay` (`0`) - PyTorch default lr `1.0` |
| `lion` | `betas` (`0.9x0.99`), `weight_decay` (`0`, decoupled) - use a 3-10x smaller lr than adam |

For float16 models every `eps` is raised to at least `1e-4`. The optimizer state is reset when the
model dtype or device changes, on `load_model_nif`, and on `set_weights_nif` for `lbfgs` or with
`fl_reset_optimizer`; `set_weights_nif` always drops accumulated gradients.

**FedProx**: with `fedprox_mu > 0`, `set_weights_nif` also snapshots the trainable parameters (in
the model dtype / device). The proximal gradient `mu (w − w_global)` is added once per optimizer
update, before gradient clipping (after `grad_accum_steps` micro-batches); `lbfgs` minimizes the
loss plus the proximal term. Reported losses are the task loss without the term. `load_model_nif`
drops the snapshot. `set_fedprox_anchor_nif` replaces the snapshot without changing the model: a
federated client that keeps local work on top of the received global model (`on_wait: continue`,
`participation.unselected: rebase`, weights = global + local progress) sets those weights and then
anchors the proximal term at the global model. A checkpoint that does not fit the model (a missing
tensor or another shape) is refused before any weight is copied: the model stays unchanged.

### Learning rate schedules

| `lr_scheduler` | Keys (default) | lr at scheduler step t |
|----------------|----------------|------------------------|
| `none` (default) | | `lr` |
| `step` | `step_size` (required), `gamma` (`0.1`) | `lr * gamma^floor(t / step_size)` |
| `multistep` | `milestones` (required, e.g. `10x20x30`), `gamma` (`0.1`) | `lr * gamma^(milestones passed)` |
| `exponential` | `gamma` (`0.95`) | `lr * gamma^t` |
| `cosine` | `t_max` (required), `eta_min` (`0`) | `eta_min + (lr - eta_min)(1 + cos(pi t / t_max)) / 2` |
| `cosine_warm_restarts` | `t_0` (required), `t_mult` (`1`), `eta_min` (`0`) | SGDR cosine cycles of `t_0`, `t_0 * t_mult`, ... |
| `onecycle` | `total_steps` (required), `max_lr` (`lr`), `pct_start` (`0.3`), `div_factor` (`25`), `final_div_factor` (`1e4`) | cosine from `max_lr / div_factor` up to `max_lr`, then down to `max_lr / div_factor / final_div_factor` |
| `plateau` | `factor` (`0.1`), `patience` (`10`), `threshold` (`1e-4`), `min_lr` (`0`) | `lr *= factor` when the train loss did not improve (relative threshold) for more than `patience` steps |
| `linear_warmup` | `warmup_steps` | constant `lr` after the warm up |

- `warmup_steps` (`0`) adds a linear warm up in front of any schedule: step `t < warmup_steps`
  uses `lr * (t + 1) / warmup_steps`, then the schedule starts at its own step 0.
- `lr_scheduler_step` (`batch`): one scheduler step per optimizer update (`batch`, after every
  mini-batch / accumulated update) or per local epoch over a received batch (`epoch`).
  `total_steps`, `t_max`, `step_size`, ... count in that unit.
- Schedule keys are flat train_params or `lr_scheduler_args` entries (`"lr_scheduler_args": "step_size=10,gamma=0.5"`).
- Every schedule is checked against `torch.optim.lr_scheduler` trajectories. The current lr is reported by
  `get_model_info_nif/1` (`lr`, `lr_scheduler`, `optimizer_steps`, `scheduler_steps`).

Example:

```json
"train_params": {
  "lr": "0.003", "optimizer": "adamw", "optimizer_args": "weight_decay=0.05,betas=0.9x0.98",
  "lr_scheduler": "cosine", "lr_scheduler_args": "t_max=2000,eta_min=1e-5", "warmup_steps": "100",
  "loss": "cross_entropy", "label_smoothing": "0.1", "class_weights": "1x1x3",
  "grad_accum_steps": "4", "max_grad_norm": "1.0", "init": "kaiming_uniform", "seed": "42"
}
```

**Batch layout.** A Nerlnet batch is a matrix with one sample per row, `[inputs | labels]`.
Training splits each row at `labels_offset`; prediction accepts rows of inputs only or full
rows (the labels are dropped). Label handling follows the loss: `cross_entropy` accepts one-hot
/ probability rows or one class index per sample; `nll` accepts both (one-hot -> argmax); `bce`,
`bce_logits` and the regression losses take targets with the prediction's element count.
A non finite loss skips the optimizer step (and drops the accumulation window) and is reported as a `nan` loss.

`update_nerlworker_train_params_nif` changes `lr`, `epochs`, `optimizer`, `optimizer_args` and
`loss` at runtime (validated first). The optimizer is rebuilt when an optimizer key changes, the
schedule restarts from step 0 when `lr` or a schedule key changes.

**Environment variables.** `NERLTORCH_NUM_THREADS` (default intra-op threads),
`NERLTORCH_INTEROP_THREADS` (inter-op pool, default 1 - the bridge does not use it).

## Quantized inputs

Sources may stream batches in compact NerlTensor types to cut bandwidth:

| Wire type | Bytes / value | torch dtype | Typical use |
|-----------|---------------|-------------|-------------|
| `float` | 4 | float32 | default |
| `float16` | 2 | float16 | sensor data quantized from FP32 by Nerlnet |
| `bfloat16` | 2 | bfloat16 | wide range, low precision |
| `uint8` / `int8` | 1 | uint8 / int8 | images, quantized sensors (+ `input_scale`) |
| `double`, `int32`, `int16` | 8 / 4 / 2 | float64 / int32 / int16 | legacy |

The worker fits the model to the incoming data with `model_dtype`:

| `model_dtype` | Model parameters |
|---------------|------------------|
| `auto` (default) | float32 on CPU; on CUDA / MPS the model switches to half precision when the batches are float16 / bfloat16 |
| `match_input` | follows the batches: float16 / bfloat16 batches -> model in that dtype, any other type -> float32 |
| `float32` / `float16` / `bfloat16` | fixed; batches are cast to it |

A dtype switch moves the model and resets the optimizer state (logged once per switch).
Losses are always computed in float32, Adam's epsilon is raised to `1e-4` for float16 models,
and integer inputs are converted to float32 (times `input_scale`). float16 training and
inference on the CPU are verified with libtorch 2.5.1 and 2.16 (Apple silicon); older libtorch
releases may lack some float16 CPU kernels. On CPUs float16 is mainly a bandwidth / memory
saving - float32 compute is usually as fast, so `auto` keeps float32 there.

## Federated learning

Every torch worker exposes the weights API used by Nerlnet's federated workers
(the ONNX Runtime bridge implements the same worker API):

| NIF | Returns |
|-----|---------|
| `get_weights_nif(ModelId)` | `{Binary, float}` - flat float32 NerlTensor: parameters in `named_parameters` order, then floating point buffers (`fl_include_buffers`) |
| `set_weights_nif(ModelId, Binary, Type)` | `ok` \| `{error, Reason}` - any float type (`float`, `double`, `float16`, `bfloat16`); size and finiteness are checked, the model is unchanged on error |
| `set_fedprox_anchor_nif(ModelId, Binary, Type)` | `ok` \| `{error, Reason}` - FedProx `w_global` from weights in the `get_weights_nif` layout (checked like `set_weights_nif`); the model is unchanged, ignored without `fedprox_mu` |
| `get_param_count_nif(ModelId)` | number of trainable parameters |
| `get_distributed_system_train_labels_count_nif(ModelId)` | `{Binary, float}` per class label counts of the last batch (weighted averaging) |

`nerlTorchNIF:call_to_get_weights/1` and `call_to_set_weights/2` wrap them for the federated
server / clients; `nerltensor_sum_nif/3` and `nerltensor_scalar_multiplication_nif/3` average
weights of any NerlTensor type (float16 weights halve the exchanged bytes). Give the workers of
a federation the same `seed` so they start from identical weights. Vectors longer than 2^24
values are folded into `[X, Y, 1]` so float headers stay exact.

## Erlang API (nerlTorchNIF)

| Function | Result |
|----------|--------|
| `new_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)` | `ok` \| `{error, Msg}` |
| `test_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)` | validates (build + shape check) without registering |
| `remove_nerlworker_nif(ModelId)` | `ok` \| `{error, Msg}` |
| `update_nerlworker_train_params_nif(ModelId, Lr, Epochs, Optimizer, OptimizerArgs, Loss)` | `ok` \| `{error, Msg}` (`""` keeps a value) |
| `train_nif(ModelId, Binary, Type)` | `{nerlnif, LossBinary, float, TimeUs}` \| `{nerlnif, nan, TimeUs}` \| `{error, Msg}` |
| `predict_nif(ModelId, Binary, Type)` | `{nerlnif, PredBinary, PredType, TimeUs}` \| `{error, Msg}` |
| `save_model_nif(ModelId, Path)` / `load_model_nif(ModelId, Path)` | checkpoint: TorchScript archive (pt_path models) or `torch::save` archive (spec models) |
| `get_model_info_nif(ModelId)` | `#{kind, device, dtype, model_dtype, optimizer, loss, lr, lr_scheduler, fedprox_mu, optimizer_steps, scheduler_steps, param_count, weights_count, layers, output_shape}` |
| `get_torch_info_nif()` | `#{version, cuda, cuda_devices, mps, num_threads, num_interop_threads}` |
| `encode_nif/2`, `decode_nif/2`, `nerltensor_sum_nif/3`, `nerltensor_scalar_multiplication_nif/3`, `printTensor/2` | NerlTensor helpers, every type |
| `start_/stop_train_negotiator`, `start_/stop_predict_negotiator`, `call_to_train/4`, `call_to_predict/4` | used by `workerGeneric` |

The library is loaded from `$NERLNET_BUILD_DIR/libnerlnet_torch.so`, else from
`<home>/build/release`, where `<home>` is the first of `$NERLNET_HOME`, `$NERLNET_PATH`, the
checkout that contains the loaded beam files, and `NERLNET_HOME` in `~/.nerlnet/install.conf`
(see [docs/Install.md](../../docs/Install.md#path-resolution)). No system-wide link is used.

## Testing

```bash
# native unit tests (DSL, every layer, training, optimizers vs PyTorch, schedules, weights, quantization, devices, checkpoints)
cmake --build build/release --target torch_bridge_tests
./build/release/src_cpp/torchBridge/torch_bridge_tests            # optional filter: ... torch_bridge_tests optimizer

# regenerate the PyTorch reference trajectories (any python with torch)
python3 src_cpp/torchBridge/tests/generate_optimizer_reference.py > src_cpp/torchBridge/tests/optimizer_reference_data.h

# Erlang NIF tests (torchTests.erl)
./tests/NerlnetNIFTorchTest.sh
```

## Troubleshooting

| Symptom | Fix |
|---------|-----|
| `libtorch not found` at configure time | `./NerlnetInstall.sh --torch`, or pass `-DTORCH_ROOT=<libtorch>` / `-DTorch_DIR=<.../share/cmake/Torch>` |
| `failed_to_load_torch_nif ... image not found` / `cannot open shared object` | rebuild after moving libtorch (the rpath points to the old location) or `source build/torch_env.sh` |
| crash in `libomp` (`__kmp_*`) or `OMP: Error #15` on macOS | two OpenMP runtimes in one process: libtorch's bundled `libomp.dylib` and Homebrew's. Build without Homebrew OpenMP: `-DUSE_OpenMP=OFF` (setting `KMP_DUPLICATE_LIB_OK` does not help) |
| `{error, <<"... unknown layer ...">>}` when the worker is created | fix the `torch_model_spec`; the message names the layer, line and column |
| `shape check failed at <layer> ...` | `input_tensor_shape` does not match the first layer, or a layer's `in` does not match the previous output |
| `train batch with N elements ... is not a whole number of samples` | the batch width differs from inputs + labels (`input_tensor_shape`, `labels_shape`, `labels_offset`) |
| `device 'cuda' requested but CUDA is not available` | install a CUDA build (`--torch cu121`) or use `"device": "auto"` |
| `nan` losses | lower `lr`, set `max_grad_norm`, add `warmup_steps`, or use `model_dtype: float32` for float16 batches |
| `ABI` / `undefined symbol ... cxx11` link errors on Linux | the libtorch build must match the compiler ABI; `TORCH_CXX_FLAGS` from `TorchConfig.cmake` is applied automatically - use the cxx11 ABI libtorch download |
