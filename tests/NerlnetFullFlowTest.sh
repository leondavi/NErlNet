#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetFullFlowTest.sh - end-to-end test: starts NerlnetApp on this machine,
# runs a synthetic distributed experiment (1 source, 2 clients, 4 routers,
# 4 workers) through the apiServer and compares the results with the baseline
# in tests/inputJsonsFiles/baseline. The workers are native libtorch entries
# (torch_model_spec + train_params, converted from the former OpenNN definitions).
# No system link, no edits to config/* or tracked files (see testing.sh).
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

$NERL_TEST_FULL_FLOW_HELP

Environment:
  NERLNET_FULL_FLOW_VARIANT=ecmp      same experiment and baseline with ECMP (policy 1) on every router
  NERLNET_FULL_FLOW_VARIANT=failover  same experiment and baseline, frame wire, an outage of r2->r1
                                      during training detoured by the router failover
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        *)
            if nerl_test_full_flow_option "$1" $# "${2:-}"; then shift "$NERL_TEST_SHIFT"; continue; fi
            nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "Nerlnet full-flow test (legacy workers on libtorch)"
nerl_test_init
if [ -z "${NERLNET_MANUAL_START:-}" ]; then
    nerl_built_lib nerlnet_torch >/dev/null || nerl_die "libnerlnet_torch.so is not built in $NERLNET_BUILD_DIR" \
        "Build it with nerlnet build --infra torch (or all), or pass --build-dir"
    nerl_require_built_libs
fi

INPUT_DIR="$TESTS_PATH/inputJsonsFiles"
export TEST_BASELINE_DIR="$INPUT_DIR/baseline"
export TEST_BASELINE_MODEL_FILENAME="model_perf_synt_1d_2c_4r_4w.csv"
export TEST_BASELINE_MODEL_STATS="$TEST_BASELINE_DIR/$TEST_BASELINE_MODEL_FILENAME"
export TEST_BASELINE_LOSS_MIN_FILENAME="min_loss_dict_synt_1d_2c_4r_4w.json"
export TEST_BASELINE_LOSS_MIN="$TEST_BASELINE_DIR/$TEST_BASELINE_LOSS_MIN_FILENAME"
export TEST_BASELINE_META="$TEST_BASELINE_DIR/baseline_meta.json"

# Variant (NERLNET_FULL_FLOW_VARIANT, default: none): the same experiment and
# baseline with another router configuration.
#   ecmp      policy 1 (equal-cost multipath) on every router, routing.routeStats on
#   failover  frame wire, failover on every router, the link r2->r1 is down
#             20-26 s after deployment (linksProperties outages): r2 detours the
#             batches of c2 through r3 (its loop-free alternate)
VARIANT="${NERLNET_FULL_FLOW_VARIANT:-}"
DC_NOIP="$INPUT_DIR/dc_test_synt_1d_2c_1s_4r_4w.json.noip"
CONN="$INPUT_DIR/conn_test_synt_1d_2c_1s_4r_4w.json"
TITLE="Full-flow test (legacy workers on libtorch)"
case "$VARIANT" in
    "") ;;
    ecmp)
        DC_NOIP="$INPUT_DIR/dc_test_synt_1d_2c_1s_4r_4w_ecmp.json.noip"
        TITLE="$TITLE, ECMP routers" ;;
    failover)
        DC_NOIP="$INPUT_DIR/dc_test_synt_1d_2c_1s_4r_4w_failover.json.noip"
        CONN="$INPUT_DIR/conn_test_synt_1d_2c_1s_4r_4w_failover.json"
        TITLE="$TITLE, router failover" ;;
    *) nerl_die "unknown NERLNET_FULL_FLOW_VARIANT '$VARIANT'" "Known variants: ecmp, failover" ;;
esac
[ -z "$VARIANT" ] || nerl_kv "Variant" "$VARIANT ($(basename "$DC_NOIP"), $(basename "$CONN"))"

rc=0
nerl_test_full_flow "fullflow${VARIANT:+_$VARIANT}" "$INPUT_DIR" \
    "$DC_NOIP" \
    "$CONN" \
    "$INPUT_DIR/exp_test_synt_1d_2c_1s_4r_4w.json" || rc=$?
nerl_test_finish "$rc" "$TITLE"
