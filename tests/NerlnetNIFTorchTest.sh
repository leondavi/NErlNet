#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetNIFTorchTest.sh - unit tests of the libtorch worker NIF
# (libnerlnet_torch.so) through torchTests.erl. Generates the TorchScript test
# models first. Requires ./NerlnetInstall.sh --torch and
# ./NerlnetBuild.sh (--infra torch|all; torch is the default).
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-TORCH-NIF-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

SkipModels=0

usage()
{
    cat <<EOF
${C_BOLD}NerlnetNIFTorchTest.sh${C_RESET} - run the libtorch NIF unit tests (torchTests:run_tests/0).

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetNIFTorchTest.sh [--skip-models] [-v|--verbose] [--no-color] [-h|--help]

  --skip-models   Reuse existing TorchScript models instead of regenerating them

Requires: build/torch_env.sh (./NerlnetInstall.sh --torch), libnerlnet_torch.so
(./NerlnetBuild.sh --infra torch|all) and a python with torch for the model generator
(NERLNET_TEST_PYTHON, the tests venv from 'source tests/set_env.sh --torch', or python3).
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --skip-models) SkipModels=1 ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "Nerlnet libtorch NIF test"
nerl_test_init
nerl_require erl "erlang-nox erlang-dev" erlang
[ -f "$NERLNET_TORCH_ENV_FILE" ] || nerl_die "missing $NERLNET_TORCH_ENV_FILE" "Run ./NerlnetInstall.sh --torch first."
# shellcheck disable=SC1090
. "$NERLNET_TORCH_ENV_FILE"
nerl_built_lib nerlnet_torch >/dev/null || nerl_die "libnerlnet_torch.so is not built" \
    "Build the libtorch workers: ./NerlnetBuild.sh --infra torch (or --infra all)"
nerl_info "libtorch: $(nerl_torch_status)"

BRIDGE_DIR="$NERLNET_PATH/src_erl/NerlnetApp/src/Bridge"
TORCH_DIR="$BRIDGE_DIR/torchWorkers"
TEST_DIR="$NERLNET_PATH/build/test/torchNifTest"
MODELS_DIR="$NERLNET_PATH/tests/inputTorchJsonsFiles/models"
LOG_FILE="$NERLNET_TEST_LOG_DIR/nerlnet_torch_nif_test-$(date +%Y-%m-%d_%H_%M_%S).log"

nerl_step "Generate TorchScript test models"
if [ "$SkipModels" = 1 ]; then
    nerl_step_done skipped
else
    PY="$(nerl_test_python)"
    nerl_info "Using python: $PY"
    nerl_test_generate_torch_model "$PY" "$MODELS_DIR/placeholder_perceptron.pt"
    nerl_test_generate_torch_model "$PY" "$MODELS_DIR/placeholder_autoencoder.pt" --input-size 32 --hidden-sizes 16 8 4 8 16 --labels 32
    nerl_test_generate_torch_model "$PY" "$MODELS_DIR/placeholder_cnn.pt" --input-size 784 --hidden-sizes 128 64 --labels 10
    nerl_step_done ok
fi

nerl_step "Prepare $TEST_DIR"
rm -rf "$TEST_DIR"
mkdir -p "$TEST_DIR/torchWorkers"
for f in nerlTorchNIF.erl torchDefs.hrl torchTests.erl torchTestsDefs.hrl torchTestsModels.hrl; do
    cp "$TORCH_DIR/$f" "$TEST_DIR/torchWorkers/$f"
done
for f in nerl.erl nerlTensor.hrl nerlTensor.erl nerlTensorNIF.erl nerlTensorNIF.hrl layers_types_ag.hrl models_types_ag.hrl; do
    cp "$BRIDGE_DIR/$f" "$TEST_DIR/$f"
done
# the NIFs load from the build directory of this checkout
export NERLNET_BUILD_DIR="${NERLNET_BUILD_DIR:-$NERLNET_PATH/build/release}"
nerl_test_raspi_preload
nerl_step_done ok

nerl_step "Compile and run torchTests"
rc=0
nerl_test_run_erl "$TEST_DIR" "$LOG_FILE" \
    'compile:file("nerl.erl"), compile:file("nerlTensor.erl"), compile:file("nerlTensorNIF.erl"), compile:file("torchWorkers/nerlTorchNIF.erl"), compile:file("torchWorkers/torchTests.erl"), torchTests:run_tests().' \
    || rc=$?
if [ "$rc" -eq 0 ]; then nerl_step_done ok; else nerl_step_done failed; fi
nerl_test_finish "$rc" "libtorch NIF test"
