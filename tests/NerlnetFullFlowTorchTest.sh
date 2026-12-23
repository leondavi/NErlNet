#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetFullFlowTorchTest.sh - end-to-end test with libtorch workers: starts
# NerlnetApp, runs the synthetic distributed experiment through the apiServer
# and compares with tests/inputTorchJsonsFiles/baseline.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-FULL-FLOW-TORCH-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

usage()
{
    cat <<EOF
${C_BOLD}NerlnetFullFlowTorchTest.sh${C_RESET} - end-to-end Nerlnet experiment with libtorch workers.

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetFullFlowTorchTest.sh [options]

Options:
  --manual-start    NerlnetApp is already running; do not start/stop it automatically
  -v, --verbose     Print executed commands
      --no-color    Disable colors
  -h, --help        Show this help

Requires build/torch_env.sh (./NerlnetInstall.sh --torch), libnerlnet_torch.so
(./NerlnetBuild.sh --infra torch|all) and a python with torch (NERLNET_TEST_PYTHON or
'source tests/set_env.sh --torch').
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --manual-start) export NERLNET_MANUAL_START=1 ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "Nerlnet full-flow test (libtorch)"
nerl_test_init
[ -f "$NERLNET_TORCH_ENV_FILE" ] || nerl_die "missing $NERLNET_TORCH_ENV_FILE" "Run ./NerlnetInstall.sh --torch first."
# shellcheck disable=SC1090
. "$NERLNET_TORCH_ENV_FILE"
if [ -z "${NERLNET_MANUAL_START:-}" ]; then
    unset NERLNET_MANUAL_START
    nerl_built_lib nerlnet_torch >/dev/null || nerl_die "libnerlnet_torch.so is not built" \
        "Build it with ./NerlnetBuild.sh --infra torch (or all)"
    nerl_require_built_libs
else
    nerl_info "Manual start mode - make sure NerlnetApp is already running"
fi

INPUT_DIR="$TESTS_PATH/inputTorchJsonsFiles"
export TEST_BASELINE_DIR="$INPUT_DIR/baseline"
export TEST_BASELINE_MODEL_FILENAME="model_perf_synt_1d_2c_4r_4w.csv"
export TEST_BASELINE_MODEL_STATS="$TEST_BASELINE_DIR/$TEST_BASELINE_MODEL_FILENAME"
export TEST_BASELINE_LOSS_MIN_FILENAME="min_loss_dict_synt_1d_2c_4r_4w.json"
export TEST_BASELINE_LOSS_MIN="$TEST_BASELINE_DIR/$TEST_BASELINE_LOSS_MIN_FILENAME"
export TEST_BASELINE_MODEL_PICKLE="model_perf_synt_1d_2c_4r_4w.pickle"

nerl_step "Generate TorchScript test model"
nerl_test_generate_torch_model "$(nerl_test_python)" "$INPUT_DIR/models/placeholder_perceptron.pt"
nerl_step_done ok

rc=0
nerl_test_full_flow "$INPUT_DIR" \
    "$INPUT_DIR/dc_torch_synt_1d_2c_1s_4r_4w.json.noip" \
    "$INPUT_DIR/dc_torch_synt_1d_2c_1s_4r_4w.json" || rc=$?
nerl_test_finish "$rc" "Full-flow test (libtorch)"
