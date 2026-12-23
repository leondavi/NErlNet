#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetFullFlowTorchTest.sh - end-to-end test with libtorch workers that load
# a TorchScript model (pt_path): starts NerlnetApp, runs the synthetic
# distributed experiment through the apiServer and compares with
# tests/inputTorchJsonsFiles/baseline. Uses the tracked TorchScript model
# (the DC re-initialises its weights with a seed); --regen-model generates a
# fresh one into the temporary work directory instead.
# No system link, no edits to config/* or tracked files (see testing.sh).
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
${C_BOLD}NerlnetFullFlowTorchTest.sh${C_RESET} - end-to-end Nerlnet experiment with libtorch (TorchScript) workers.

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetFullFlowTorchTest.sh [options]

      --regen-model      Generate a fresh TorchScript model into the work directory (needs a
                         python with torch: NERLNET_TEST_PYTHON or 'source tests/set_env.sh --torch')
$NERL_TEST_FULL_FLOW_HELP

Requires build/torch_env.sh (./NerlnetInstall.sh --infra torch) and libnerlnet_torch.so
(./NerlnetBuild.sh --infra torch|all).
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --regen-model) NERL_TEST_REGEN_MODEL=1 ;;   # read by nerl_test_full_flow
        *)
            if nerl_test_full_flow_option "$1" $# "${2:-}"; then shift "$NERL_TEST_SHIFT"; continue; fi
            nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "Nerlnet full-flow test (libtorch)"
nerl_test_init
[ -f "$NERLNET_TORCH_ENV_FILE" ] || nerl_die "missing $NERLNET_TORCH_ENV_FILE" "Run ./NerlnetInstall.sh --infra torch first."
# shellcheck disable=SC1090
. "$NERLNET_TORCH_ENV_FILE"
if [ -z "${NERLNET_MANUAL_START:-}" ]; then
    nerl_built_lib nerlnet_torch >/dev/null || nerl_die "libnerlnet_torch.so is not built in $NERLNET_BUILD_DIR" \
        "Build it with ./NerlnetBuild.sh --infra torch (or all), or pass --build-dir"
    nerl_require_built_libs
fi

INPUT_DIR="$TESTS_PATH/inputTorchJsonsFiles"
export TEST_BASELINE_DIR="$INPUT_DIR/baseline"
export TEST_BASELINE_MODEL_FILENAME="model_perf_synt_1d_2c_4r_4w.csv"
export TEST_BASELINE_MODEL_STATS="$TEST_BASELINE_DIR/$TEST_BASELINE_MODEL_FILENAME"
export TEST_BASELINE_LOSS_MIN_FILENAME="min_loss_dict_synt_1d_2c_4r_4w.json"
export TEST_BASELINE_LOSS_MIN="$TEST_BASELINE_DIR/$TEST_BASELINE_LOSS_MIN_FILENAME"
export TEST_BASELINE_META="$TEST_BASELINE_DIR/baseline_meta.json"

rc=0
nerl_test_full_flow torchfullflow "$INPUT_DIR" \
    "$INPUT_DIR/dc_torch_synt_1d_2c_1s_4r_4w.json.noip" \
    "$INPUT_DIR/conn_torch_synt_1d_2c_1s_4r_4w.json" \
    "$INPUT_DIR/exp_torch_synt_1d_2c_1s_4r_4w.json" || rc=$?
nerl_test_finish "$rc" "Full-flow test (libtorch)"
