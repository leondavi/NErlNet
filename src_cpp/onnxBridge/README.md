# Nerlnet ONNX Runtime workers (onnxBridge)

ONNX Runtime is Nerlnet's second worker backend, next to libtorch. An ONNX worker runs
any model exported to `.onnx` (PyTorch, TensorFlow/Keras via tf2onnx, scikit-learn via
skl2onnx, ...) on the edge device, uses the device's accelerator through ONNX Runtime
execution providers (CoreML on Apple silicon, CUDA / TensorRT on NVIDIA), takes quantized
(float16 / bfloat16 / uint8 / int8) batches, exchanges its weights for federated learning
and, with a training-enabled ONNX Runtime, trains on the device.

ONNX workers implement the same Erlang worker API as the torch workers (`nerlOnnxNIF` ≡
`nerlTorchNIF`), so a cluster can mix both and every distributed system type (federated
averaging, ...) works with either.

* [Architecture](#architecture)
* [Installation](#installation)
* [Model entry in the distributed config](#model-entry-in-the-distributed-config)
* [train_params reference](#train_params-reference)
* [Execution providers](#execution-providers)
* [Training support](#training-support)
* [PyTorch → ONNX workflow](#pytorch--onnx-workflow)
* [Quantized inputs](#quantized-inputs)
* [Federated learning](#federated-learning)
* [Erlang API (nerlOnnxNIF)](#erlang-api-nerlonnxnif)
* [Testing](#testing)
* [Troubleshooting](#troubleshooting)

## Architecture

```
 Erlang (BEAM)                                  libnerlnet_onnx.so
 ─────────────                                  ──────────────────
 workerGeneric ── nif_call ──► nerlOnnxNIF ───► onnxNIF.h        NIF table (dirty CPU / IO schedulers)
 federated workers ─────────►  (negotiators)    NerlWorkerOnnxNIF.h  term <-> C++, nif_guard (no exception reaches the VM)
                                                NerlWorkerOnnx   batch layout, model selection, train / predict, weights
                                                 ├─ OnnxSession       Ort::Session + IoBinding, fixed-batch chunking, weights
                                                 ├─ OnnxTrainer       Ort::TrainingSession (training builds only)
                                                 ├─ OnnxExecutionProvider  EP selection + CPU fallback, threads, graph opt
                                                 ├─ OnnxTensorCodec   NerlTensor <-> ONNX element types (zero copy when possible)
                                                 ├─ OnnxModelProto    dependency free .onnx reader / initializer writer
                                                 ├─ OnnxTrainConfig   validated train_params
                                                 └─ OnnxRuntimeEnv    process wide Ort::Env, providers, Training API probe
                                                nerltensorCodec  shared NerlTensor codec (src_cpp/nerltensor)
```

* Every NIF that touches a model runs on a dirty scheduler and returns its result directly;
  the train / predict negotiator processes turn results into the worker's `{loss, ...}` /
  `{predictRes, ...}` casts, exactly like the torch bridge.
* Workers are registered in the shared `BridgeController` registry; each NIF module only
  accepts its own workers (`"model id N belongs to another infrastructure"`).
* Every NIF body runs inside `nif_guard`: malformed terms raise `badarg`, everything else
  (bad tensors, bad shapes, ONNX Runtime errors) returns `{error, <<"nif_name: message">>}`.
* Process exit: ONNX Runtime keeps its environment in a library static that, if still alive at
  exit, is destroyed after the mutex of ORT's default logger and aborts the process
  (`mutex lock failed: Invalid argument`, ORT 1.22). `OnnxRuntimeEnv` releases the
  environment from an `atexit` handler registered right after creating it, and workers
  destroyed later (static registries) leak their sessions, so `halt()` exits with status 0.
  Covered by forked-child tests (native) and a child VM test (`clean_vm_shutdown`).
* `OnnxModelProto` reads `.onnx` files without protobuf / onnx: opset, IO declarations and
  initializers (the weights of inference models). Weight replacement rewrites the serialized
  model and reloads the session, so updated models can be saved as regular `.onnx` files.

Files (mirroring `src_cpp/torchBridge`):

| File | Role |
|------|------|
| `onnxNIF.cpp` / `onnxNIF.h` | NIF entry point (`nerlOnnxNIF`) and function table |
| `NerlWorkerOnnxNIF.h` | worker NIFs (Erlang API) |
| `onnxNifUtils.h` | term helpers, exception barrier |
| `NerlWorkerOnnx.*` | the worker |
| `OnnxSession.*` | inference session, IoBinding, chunking, weights |
| `OnnxTrainer.*`, `onnxTrainingApi.h` | Training API session |
| `OnnxExecutionProvider.*` | execution providers and session options |
| `OnnxTensorCodec.*` | NerlTensor ↔ ONNX tensors |
| `OnnxModelProto.*` | `.onnx` reader / writer |
| `OnnxTrainConfig.*` | `train_params` parsing |
| `OnnxRuntimeEnv.*` | `Ort::Env`, version, providers |
| `tests/` | native tests + test models (`tests/assets/make_test_assets.py` regenerates them) |

## Installation

One command, no sudo (writes `build/onnx_env.sh`, which the build picks up):

```bash
./NerlnetInstall.sh --onnx                  # official build: CoreML on Apple silicon, CPU / CUDA on Linux
./NerlnetInstall.sh --torch --onnx          # both backends (--infra all)
./NerlnetInstall.sh --onnx cuda             # Linux x64: CUDA + TensorRT providers
./NerlnetInstall.sh --onnx --onnx-training  # Linux x64 / aarch64: build with the Training API (1.19.2)
./NerlnetInstall.sh --onnx-from-brew        # macOS: Homebrew's onnxruntime (CPU only)
./NerlnetInstall.sh --onnx --onnx-dir /opt/onnxruntime-1.32.0   # use an existing ONNX Runtime root
./NerlnetInstall.sh --onnx-uninstall

nerlnet build --infra onnx              # or --infra all (libtorch + ONNX Runtime)
```

Packages come from <https://github.com/microsoft/onnxruntime/releases> (verified with a
HEAD request; `--onnx-version x.y.z` picks another release, `NERLNET_ONNX_SHA256` checks the
archive). Defaults: 1.32.0 (macOS arm64, Linux x64 / aarch64), 1.23.2 on Intel Macs (the last
`osx-x86_64` package), 1.19.2 with `--onnx-training`.

CMake (`-DNERLONNX=ON`) locates ONNX Runtime from, in order: `-DONNXRUNTIME_ROOT=<dir>` /
`$ONNXRUNTIME_ROOT`, `build/onnx_env.sh`, Homebrew, `/usr/local`, `/usr`, `/opt/onnxruntime`.
Both layouts work: `include/onnxruntime_cxx_api.h` (release tarballs) and
`include/onnxruntime/onnxruntime_cxx_api.h` (Homebrew, CMake installs). The library is found
at run time through an embedded rpath (no `LD_LIBRARY_PATH` / `DYLD_*` needed).

```bash
cmake -S . -B build/release -DNERLONNX=ON -DNERLTORCH=OFF -DONNXRUNTIME_ROOT=/path/to/onnxruntime
cmake --build build/release --target nerlnet_onnx nerltensor_nif source_nif
```

## Model entry in the distributed config

```json
"mnist_cnn_onnx": {
  "infraType": "onnx",
  "distributedSystemType": "0",
  "distributedSystemArgs": "",
  "distributedSystemToken": "none",
  "onnx_path": "models/mnist_cnn.onnx",
  "onnx_fp16_path": "models/mnist_cnn_fp16.onnx",
  "onnx_checksum": "<sha256 of onnx_path>",
  "onnx_training_artifacts": {
    "training_model": "models/artifacts/training_model.onnx",
    "eval_model": "models/artifacts/eval_model.onnx",
    "optimizer_model": "models/artifacts/optimizer_model.onnx",
    "checkpoint": "models/artifacts/checkpoint"
  },
  "train_params": {
    "execution_provider": "auto", "intra_op_threads": "2", "inter_op_threads": "1",
    "graph_optimization": "all", "input_name": "input", "output_name": "output",
    "input_tensor_shape": [64, 1, 28, 28], "labels_shape": [64, 10], "labels_offset": "default",
    "lr": "0.001", "batch_size": "0", "model_dtype": "match_input"
  }
}
```

* `infraType`: `"onnx"` (code `"3"`).
* `onnx_path`: the inference model, shipped to the devices like torch's `pt_path`; reaches the
  worker as train param `model_path`. `onnx_fp16_path` (optional) → `model_fp16_path`.
* `onnx_training_artifacts` (optional): the four files of
  `src_py/onnxTools/generate_training_artifacts.py`, shipped to the devices; each key reaches
  the worker as the train param of the same name.
* `onnx_checksum`: sha256 of `onnx_path` (`inspect_onnx.py` prints it).

`python3 src_py/onnxTools/inspect_onnx.py model.onnx --batch-size 64` prints the model's
inputs / outputs / opset and a ready-to-paste entry with `input_tensor_shape`, `labels_shape`,
`input_name` and `output_name` filled in (no third party packages needed).

## train_params reference

All values are strings (JSON numbers / arrays are accepted). Bad values fail at worker
creation with a message naming the key.

| Key | Default | Meaning |
|-----|---------|---------|
| `model_path` (`onnx_path`) | - | inference model |
| `model_fp16_path` (`onnx_fp16_path`) | - | float16 variant of the model (see [Quantized inputs](#quantized-inputs)) |
| `training_model`, `eval_model`, `optimizer_model`, `checkpoint` | - | training artifacts (all but `eval_model` required together) |
| `execution_provider` | `auto` | `auto` \| `cpu` \| `coreml` \| `cuda` \| `tensorrt` |
| `device_id` | `0` | CUDA / TensorRT device |
| `intra_op_threads`, `inter_op_threads` | `0` (ONNX Runtime default) | thread pools; `inter_op_threads > 1` enables parallel execution |
| `graph_optimization` | `all` | `all` \| `extended` \| `basic` \| `disabled` |
| `input_name`, `output_name` | first input / output | IO to use (models must have one input) |
| `input_tensor_shape` | fixed dims of the model input | batch first, e.g. `[50, 5]`, `[64, 1, 28, 28]` |
| `labels_shape` | training labels input / model output | batch first, e.g. `[50, 3]` |
| `labels_offset` | `default` (= input span) | column of the first label in a batch row |
| `labels_dtype` | `auto` (from the training model) | `float32` \| `int64` \| `int32` when the model does not declare it |
| `model_dtype` | `auto` | `auto` \| `float32` \| `float16` \| `match_input` |
| `input_scale` | `1` | multiplies integer batches feeding floating inputs (`"1/255"` for uint8 images) |
| `output_type` | `float` | prediction NerlTensor type: `float` \| `double` \| `float16` \| `bfloat16` |
| `lr` | the optimizer model's | learning rate (training) |
| `epochs` | `1` | local passes over every batch (training) |
| `batch_size` | `0` (whole batch) | mini-batch inside a Nerlnet batch (training). The loss reported for a batch is the loss of its last mini-batch in the last local epoch (the batch mean loss with the defaults `batch_size` 0 and `epochs` 1) |
| `fl_trainable_only` | `true` | training workers exchange trainable parameters only |

Batch layout: like torch workers, a Nerlnet batch has one sample per row,
`[inputs | labels]`. Train batches are split with `input_tensor_shape` / `labels_shape` /
`labels_offset`; predict batches may hold rows of inputs only or inputs | labels (the labels
are dropped). Each row is reshaped to the model input (e.g. 784 values → `1x28x28`).
Integer labels (`CrossEntropyLoss` artifacts) are class indices: one-hot label rows are
converted with argmax.

## Execution providers

| `execution_provider` | Provider | Available in |
|----------------------|----------|--------------|
| `cpu` | CPU | every build |
| `coreml` | CoreML (Neural Engine / GPU / CPU, `MLProgram`) | official macOS packages (not Homebrew) |
| `cuda` | CUDA | `onnxruntime-linux-x64-gpu*` packages (+ CUDA / cuDNN on the device) |
| `tensorrt` | TensorRT, CUDA registered as fallback | GPU packages + TensorRT on the device |
| `auto` | CoreML on macOS, else CUDA, else CPU | - |

A provider missing from the build, or failing to register / to compile the model, falls back
to CPU with a warning - the worker always comes up. Nodes an accelerator cannot run are
placed on CPU by ONNX Runtime itself. `get_model_info_nif/1` reports the provider in use and
`get_onnx_info_nif/0` the providers of the loaded library. Inputs and outputs are bound with
`Ort::IoBinding`; outputs are always copied back to CPU memory.

## Training support

**Status (verified December 2026):**

* The ONNX Runtime *Training API* (`OrtTrainingApi`, `onnxruntime_training_cxx_api.h`) is
  only compiled into the dedicated **onnxruntime-training** packages. Microsoft published them
  up to **1.19.2** for **Linux x64 / aarch64** and Windows; there has never been a macOS
  training package, and the regular packages (1.20+ including 1.32.0, and Homebrew) return
  `GetTrainingApi() == nullptr`.
* The bridge compiles the trainer when the headers are present (`NERL_ONNX_TRAINING=1`,
  detected by CMake; `-DNERLONNX_TRAINING=ON|OFF|AUTO`) and checks the library at run time.
  The trainer was validated end to end against `onnxruntime-training-linux-x64-1.19.2`
  (loss 1.21 → 0.01, 30/30 accuracy, weights exchange, export, float16 batches).
* Without the Training API an ONNX worker is **inference-only**: `train_nif/3` returns
  `{error, <<"onnx worker is inference-only: provide onnx_training_artifacts with an ORT training build or use infraType torch">>}`
  (reported to the worker as a `nan` loss, logged once per model). A worker configured with
  training artifacts on a build without the API comes up inference-only (warning) when it
  has an `onnx_path`, and fails to start otherwise.
* For training on macOS / the newest ONNX Runtime releases use `infraType: "torch"` -
  libtorch is Nerlnet's primary training backend. A mixed cluster (torch workers train,
  ONNX workers infer on accelerators) is supported.

On-device training flow (per batch): `TrainStep` → `OptimizerStep` → `LazyResetGrad`; a non
finite loss skips the optimizer step and is reported as `{nerlnif, nan, TimeUs}`. Predictions
after training run on an inference model exported from the training session
(`ExportModelForInferencing`, needs `eval_model`), refreshed lazily after training or weight
updates. `save_model_nif/2` writes that inference model.

## PyTorch → ONNX workflow

```bash
pip install torch onnx onnxruntime onnxscript

# 1. layer-spec DSL (the torch_model_spec of torch workers), TorchScript, or your own nn.Module
python3 src_py/onnxTools/export_torch_to_onnx.py \
    --spec "reshape(shape=1x28x28); conv2d(in=1,out=16,k=3,padding=1); relu(); maxpool2d(k=2); flatten(); linear(in=3136,out=10)" \
    --input-shape 784 --output models/mnist_cnn.onnx --fp16 [--state-dict trained.pt] [--softmax]
python3 src_py/onnxTools/export_torch_to_onnx.py --pt model.pt --input-shape 5 --output model.onnx
python3 src_py/onnxTools/export_torch_to_onnx.py --module mypkg.models:make_model --input-shape 3x32x32 --output m.onnx

# 2. describe it / get the DC entry
python3 src_py/onnxTools/inspect_onnx.py models/mnist_cnn.onnx --batch-size 64 --pretty

# 3. optional: training artifacts (Linux x86_64, see generate_training_artifacts.py --help)
python3 src_py/onnxTools/generate_training_artifacts.py models/mnist_cnn.onnx --out-dir models/artifacts --loss crossentropy
```

`export_torch_to_onnx.py` rebuilds DSL models in Python with the semantics and parameter
names of the C++ builder (`0.weight`, `0.bias`, ...), exports with a dynamic batch axis
(`--static-batch N` to fix it), verifies the ONNX model against PyTorch with onnxruntime and
prints the DC entry. Embedding models get integer example inputs automatically. The legacy
OpenNN style `scaling` / `unscaling` layers (per-batch statistics) are not exported.
PyTorch releases without TorchScript cannot read `.pt` archives (use `--spec` / `--module`).

## Quantized inputs

Sources may send FP32 data as `float16` / `bfloat16` (or `uint8` / `int8`) NerlTensors
(`nerltensorType` of the experiment flow). The worker converts every batch straight into the
element type the model declares - there is no intermediate float32 copy when the types
already match (the NerlTensor binary is fed to ONNX Runtime directly):

| Batch | Model input | What happens |
|-------|-------------|--------------|
| `float16` | float32 | converted while feeding |
| `float16` | float16 | zero copy |
| `uint8` / `int8` | float | converted and multiplied by `input_scale` |
| `float` | float16 | converted (round to nearest even) |
| any | uint8 / int8 / int32 / int64 | rounded and saturated |

`model_dtype` picks the model the edge device runs:

* `auto` / `float32` - the `onnx_path` model, whatever the batch type.
* `float16` - the `onnx_fp16_path` variant (half precision compute, half the weights memory).
* `match_input` - `float16` / `bfloat16` batches run the float16 variant, other batches the
  float32 model: the model follows the incoming data type.

Predictions are encoded as `float` NerlTensors (`output_type` for `double` / `float16` /
`bfloat16`). Create the float16 variant with `export_torch_to_onnx.py --fp16`.

## Federated learning

`get_weights_nif/1` returns one flat float32 NerlTensor, `set_weights_nif/3` accepts any
floating NerlTensor type of the same length (e.g. a `float16` quantized update):

* **training workers** - the checkpoint parameters (trainable only unless
  `fl_trainable_only=false`), via `ToBuffer` / `FromBuffer`;
* **inference workers** - every floating point initializer in graph order (weights, biases,
  batch-norm statistics). New values are written into the serialized model and the session is
  reloaded, so an inference-only device can receive aggregated weights from a federated
  server and keep serving with them; `save_model_nif/2` writes the updated `.onnx`.

Server-side aggregation (FedAvg, robust rules, compression) is backend independent
(`Bridge/Federated`, `nerlTensorNIF`). Workers of one federation must share the model
architecture (and weight order: export all ONNX workers from the same model).
`get_distributed_system_train_labels_count_nif/1` supports the weighted averaging types.

## Erlang API (nerlOnnxNIF)

Same contract as `nerlTorchNIF`:

| Function | Result |
|----------|--------|
| `new_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)` | `ok \| {error, Bin}` |
| `test_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)` | `ok \| {error, Bin}` (validate only) |
| `remove_nerlworker_nif(ModelId)` | `ok \| {error, Bin}` |
| `update_nerlworker_train_params_nif(ModelId, Lr, Epochs, Opt, OptArgs, Loss)` | `ok \| {error, Bin}` (optimizer / loss are fixed by the artifacts) |
| `train_nif(ModelId, Bin, Type)` | `{nerlnif, LossBin, float, TimeUs} \| {nerlnif, nan, TimeUs} \| {error, Bin}` |
| `predict_nif(ModelId, Bin, Type)` | `{nerlnif, PredBin, PredType, TimeUs} \| {error, Bin}` |
| `call_to_train/4`, `call_to_predict/4` | negotiator protocol; errors → `{loss, nan, 0.0, B, S}` / `{predictRes, error, error, 0.0, B, S}` |
| `get_weights_nif(ModelId)` / `call_to_get_weights/1` | `{Bin, float}` |
| `set_weights_nif(ModelId, Bin, Type)` / `call_to_set_weights/2` | `ok \| {error, R}` |
| `get_param_count_nif(ModelId)` | `integer()` |
| `get_distributed_system_train_labels_count_nif(ModelId)` | `{Bin, float}` |
| `save_model_nif(ModelId, Path)` | `ok \| {error, Bin}` |
| `get_model_info_nif(ModelId)` | `#{kind, execution_provider, input_shape, output_shape, opset, param_count, ...}` |
| `get_onnx_info_nif()` | `#{version, api_version, providers, training_api, training_compiled}` |
| `inspect_model_nif(Path)` | `#{ir_version, opset, producer, inputs, outputs, initializers, weights_count}` |
| `printTensor(Bin, Type)`, `get_active_models_ids_list()` | |

The library is loaded from `$NERLNET_BUILD_DIR/libnerlnet_onnx.so`, else from
`<home>/build/release`, where `<home>` is the first of `$NERLNET_HOME`, `$NERLNET_PATH`, the
checkout that contains the loaded beam files, and `NERLNET_HOME` in `~/.nerlnet/install.conf`
(see [docs/Install.md](../../docs/Install.md#path-resolution)). NerlTensor helpers
(`encode_nif`, `decode_nif`, `nerltensor_conversion`, ...) delegate to `nerlTensorNIF`.

### Temporary files

Predicting after on-device training exports the trained inference model to a file and reloads it
(ONNX Runtime has no in-memory export). These files are written only inside a private directory
created once per process with `mkdtemp` (mode `0700`): `$NERLNET_RUNTIME_DIR/nerlnet-onnx-XXXXXX`
when `NERLNET_RUNTIME_DIR` is a directory owned by the user with no group/other write permission,
else `${TMPDIR:-/tmp}/nerlnet-onnx-XXXXXX`. Each file is deleted right after it is loaded, the
directory is re-created if a tmp cleaner removes it, and it is removed at exit (`OnnxTempDir.h`).

## Testing

```bash
# native tests (no Erlang, no Python): load, predict vs numpy references, dynamic batch, fixed batch
# chunking, float16 / bfloat16 / uint8 inputs, EP fallback, error paths, weights exchange, save / reload
cmake --build build/release --target onnx_bridge_tests && build/release/src_cpp/onnxBridge/onnx_bridge_tests
# training builds: also on-device training with artifacts of a 5->8->3 logits MLP (model.onnx + the four files)
NERL_ONNX_TRAINING_ARTIFACTS=/path/to/artifacts build/release/src_cpp/onnxBridge/onnx_bridge_tests

# Erlang NIF tests (onnxTests.erl): compile nerlOnnxNIF, nerlTensorNIF, onnxTests (+ nerlTorchNIF to also test
# both infrastructures in one VM) into a directory, then
NERLNET_BUILD_DIR=$PWD/build/release NERLNET_PATH=$PWD erl -noshell -eval 'onnxTests:run_tests(), halt().'
```

## Troubleshooting

| Symptom | Fix |
|---------|-----|
| CMake: `ONNX Runtime not found` | `./NerlnetInstall.sh --onnx`, or `-DONNXRUNTIME_ROOT=<dir>` |
| Hundreds of `Schema error: Trying to register schema ...` lines when a model loads | Homebrew's onnxruntime packaging (it links a shared libonnx); harmless. Use the official build: `./NerlnetInstall.sh --onnx` |
| `execution provider 'coreml' is not available ... using cpu` | Homebrew build (CPU only): install the official package |
| `onnx worker is inference-only ...` | the library has no Training API: `--onnx --onnx-training` (Linux) or `infraType: "torch"` |
| `model has N inputs; Nerlnet ONNX workers feed a single input tensor` | export a single-input model (wrap extra inputs as constants) |
| `predict batch with ... does not match the model input` | set `input_tensor_shape` (and `labels_shape` for inputs \| labels rows) |
| `inference failed for input shape ...` | `input_tensor_shape` disagrees with the model's fixed dims (`inspect_onnx.py` shows them) |
| `initializer ... uses external data` | models > 2 GB store weights in side files: inference works if they sit next to the model, weights exchange does not |
| `libonnxruntime... image not found` at load | the build embedded the rpath of the ONNX Runtime it was built with; rebuild after moving / uninstalling it (or `. build/onnx_env.sh`) |
| fixed batch warning from `inspect_onnx.py` | the model was exported with a static batch: it still works (chunked), re-export with a dynamic axis for speed |
