#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetFullFlowTest.sh - end-to-end test: starts NerlnetApp on this machine,
# runs a synthetic distributed experiment (1 source, 2 clients, 4 routers,
# 4 workers) through the apiServer and compares the results with the baseline
# in tests/inputJsonsFiles/baseline. The workers are native libtorch entries
# (torch_model_spec + train_params, converted from the former OpenNN definitions;
# the train params are identical to what nerlLegacyModel produced at load time).
# The baseline files were recorded on OpenNN and should be regenerated on libtorch.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-FULL-FLOW-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

usage()
{
    cat <<EOF
${C_BOLD}NerlnetFullFlowTest.sh${C_RESET} - end-to-end Nerlnet experiment with legacy worker definitions (libtorch).

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetFullFlowTest.sh [options]

Options:
  --manual-start    NerlnetApp is already running (e.g. ./NerlnetRun.sh in another terminal);
                    do not start/stop it automatically
  -v, --verbose     Print executed commands
      --no-color    Disable colors
  -h, --help        Show this help

Environment: NERLNET_DEVICE_IP (override the detected IP), NERLNET_RUNNING_TIMEOUT_SEC (default 30).
Config files touched (config/subnets.nerlconfig, config/jsonsDir.nerlconfig) are always restored.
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
nerl_banner "Nerlnet full-flow test (legacy workers on libtorch)"
nerl_test_init
if [ -z "${NERLNET_MANUAL_START:-}" ]; then
    unset NERLNET_MANUAL_START
    nerl_built_lib nerlnet_torch >/dev/null || nerl_die "libnerlnet_torch.so is not built" \
        "Build it with ./NerlnetBuild.sh --infra torch (or all)"
    nerl_require_built_libs
else
    nerl_info "Manual start mode - make sure NerlnetApp is already running"
fi

INPUT_DIR="$TESTS_PATH/inputJsonsFiles"
export TEST_BASELINE_DIR="$INPUT_DIR/baseline"
export TEST_BASELINE_MODEL_FILENAME="model_perf_synt_1d_2c_4r_4w.csv"
export TEST_BASELINE_MODEL_STATS="$TEST_BASELINE_DIR/$TEST_BASELINE_MODEL_FILENAME"
export TEST_BASELINE_LOSS_MIN_FILENAME="min_loss_dict_synt_1d_2c_4r_4w.json"
export TEST_BASELINE_LOSS_MIN="$TEST_BASELINE_DIR/$TEST_BASELINE_LOSS_MIN_FILENAME"

rc=0
nerl_test_full_flow "$INPUT_DIR" \
    "$INPUT_DIR/dc_test_synt_1d_2c_1s_4r_4w.json.noip" \
    "$INPUT_DIR/dc_test_synt_1d_2c_1s_4r_4w.json" || rc=$?
nerl_test_finish "$rc" "Full-flow test (legacy workers on libtorch)"
