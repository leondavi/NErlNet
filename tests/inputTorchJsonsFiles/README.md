# Torch Test JSON Inputs

This directory mirrors `tests/inputJsonsFiles` but describes a single-device deployment where all workers use the Torch bridge. Key differences:

- Distributed config template (`dc_torch_synt_1d_2c_1s_4r_4w.json.noip`) sets `infraType` to `"torch"` for all worker models and adds a `pt_path` attribute that points to a TorchScript `.pt` artifact under `models/`.
- `train_params` must describe how the flattened Nerltensor splits into features vs. labels using `input_tensor_shape`, `labels_offset` (per-sample column offset; `"default"` means labels appear immediately after the feature columns), and `labels_shape`; keep these values aligned with the experiment batch/feature counts so Torch workers can reconstruct tensors correctly.
- Optional `w_init_rand` flag randomizes the TorchScript parameters one time after the model loads; set it to the string `"True"` when you need each worker to start from fresh weights. The template also sets `"seed"` so the initialisation is reproducible.
- Experiment/connection maps are copies of the synthetic baseline so the Python acceptance test can reuse the same dataset and routing topology.
- `baseline/` reuses the OpenNN reference metrics so the torch full-flow harness can compare results until torch-specific baselines are produced.

`tests/NerlnetFullFlowTorchTest.sh` writes the actual DC into a temporary work directory: `x.x.x.x` becomes the
device IP (127.0.0.1 unless `--device-ip` / `NERLNET_DEVICE_IP` is given) and the relative `pt_path` becomes an
absolute path to the tracked `models/placeholder_perceptron.pt`. The test never modifies tracked files;
`--regen-model` generates a fresh model with `tests/scripts/generate_torch_test_model.py` into the work directory
instead, and `--record-baseline [--runs N]` records new baseline files into `baseline/`.
