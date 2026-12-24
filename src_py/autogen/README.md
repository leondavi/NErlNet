# NErlNet Autogen Library

This directory contains the auto-generation scripts and their dependencies that were moved from the `nerlPlanner` module to create a reusable autogen library.

## Files

### Main Exporters
- `CppHeadersExporter.py` - Generates C++ header files with auto-generated definitions
- `ErlHeadersExporter.py` - Generates Erlang header (.hrl) files with auto-generated definitions

### Dependencies
- `CppHeadersExporterDefs.py` - Definitions for C++ header generation
- `ErlHeadersExporterDefs.py` - Definitions for Erlang header generation
- `JsonDistributedConfigDefs.py` - Distributed configuration definitions
- `JsonElementWorkerDefinitions.py` - Worker element definitions (the layer / activation / loss / optimizer
  codes are the legacy OpenNN-style vocabulary, converted to libtorch by `legacy_worker_converter.py`)
- `legacy_worker_converter.py` - legacy worker definition -> libtorch train params (same mapping as
  `src_erl/NerlnetApp/src/Bridge/torchWorkers/nerlLegacyModel.erl`); CLI `convert-dc`, `show`, `golden`
- `test_legacy_worker_converter.py` - its tests (shared golden file with the Erlang EUnit tests)
- `JsonElementsDefinitions.py` - General element definitions
- `Definitions.py` - Global definitions and constants
- `logger.py` - Logging utilities

## Usage

The scripts are used by the build system (`nerlnet build`, i.e. `./NerlnetInstall.sh build`) to generate auto-generated header files for both C++ and Erlang components of the NErlNet system.

### Example usage:
```bash
# Generate C++ headers
python3 src_py/autogen/CppHeadersExporter.py --output path/to/output.h

# Generate Erlang headers
python3 src_py/autogen/ErlHeadersExporter.py --gen_worker_fields_hrl --output path/to/output.hrl
```

### Legacy (OpenNN style) workers
OpenNN was removed in Nerlnet 1.7.0. Distributed configs with `infraType` `"opennn"` / `"0"` still run:
the model fields are converted to a libtorch layer-spec model when the cluster starts.
Every configuration file shipped in the repository (`inputJsonsFiles/`, `examples/`, `tests/`) is already
written with native torch entries; the original legacy files are kept as frozen test fixtures in
`src_erl/NerlnetApp/test/data/legacy_models/` (same relative paths) for the converter tests.
```bash
python3 src_py/autogen/legacy_worker_converter.py show src_erl/NerlnetApp/test/data/legacy_models/inputJsonsFiles/DistributedConfig/dc_fed_5d_5w_2r_2s_4c.json
python3 src_py/autogen/legacy_worker_converter.py convert-dc <dc.json> -o <dc_torch.json>   # native torch entries
python3 src_py/autogen/legacy_worker_converter.py convert-worker <worker.json> --in-place     # a single worker file
python3 -m unittest discover -s src_py/autogen -p 'test_legacy_worker_converter.py'
```
`convert-dc` / `convert-worker` keep the formatting of the file (only the converted model entries are
rewritten) and write `infraType` `"torch"`, the distributed system fields, `torch_model_spec` and
`train_params`; the OpenNN fields and their `_doc_*` strings are dropped. `--batch-size N` overrides the
Nerlnet batch size used for `input_tensor_shape` / `labels_shape` (default: `nerlnetSettings.batchSize`, else 1).
