#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetNIFOnnxTest.sh - unit tests of the ONNX Runtime worker NIF
# (libnerlnet_onnx.so) through onnxTests.erl. Requires ./NerlnetInstall.sh --onnx
# and ./NerlnetBuild.sh --infra onnx|all.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-ONNX-NIF-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

BuildDir=""

usage()
{
    cat <<USAGE
${C_BOLD}NerlnetNIFOnnxTest.sh${C_RESET} - run the ONNX Runtime NIF unit tests (onnxTests:run_tests/0).

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetNIFOnnxTest.sh [--build-dir <dir>] [-v|--verbose] [--no-color] [-h|--help]

  --build-dir <dir>   Directory with libnerlnet_onnx.so and libnerltensor_nif.so
                      (default: \$NERLNET_BUILD_DIR or build/release)

Requires: libnerlnet_onnx.so (./NerlnetInstall.sh --onnx, ./NerlnetBuild.sh --infra onnx|all).
Training tests run only against an ONNX Runtime training build (Linux; --onnx-training).
USAGE
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --build-dir) nerl_need_value "$1" $# "${2:-}"; BuildDir="$2"; shift ;;
        --build-dir=*) BuildDir="${1#*=}" ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "Nerlnet ONNX Runtime NIF test"
# No system-wide link needed: the NIFs and test assets are located
# through NERLNET_BUILD_DIR / NERLNET_PATH (this checkout).
export NERLNET_PATH="$NERLNET_REPO" NERLNET_HOME="$NERLNET_REPO"
NERLNET_TEST_LOG_DIR="$NERLNET_PATH/build/test/logs"
mkdir -p "$NERLNET_TEST_LOG_DIR"
nerl_require erl "erlang-nox erlang-dev" erlang

export NERLNET_BUILD_DIR="${BuildDir:-${NERLNET_BUILD_DIR:-$NERLNET_PATH/build/release}}"
case "$NERLNET_BUILD_DIR" in /*) ;; *) NERLNET_BUILD_DIR="$PWD/$NERLNET_BUILD_DIR" ;; esac  # NIFs load after cd: keep it absolute
export NERLNET_PATH
for lib in libnerlnet_onnx.so libnerltensor_nif.so; do
    [ -f "$NERLNET_BUILD_DIR/$lib" ] || nerl_die "$NERLNET_BUILD_DIR/$lib is not built" \
        "Build the ONNX workers: ./NerlnetBuild.sh --infra onnx (or --infra all)"
done

BRIDGE_DIR="$NERLNET_PATH/src_erl/NerlnetApp/src/Bridge"
ONNX_DIR="$BRIDGE_DIR/onnxWorkers"
TEST_DIR="$NERLNET_PATH/build/test/onnxNifTest"
LOG_FILE="$NERLNET_TEST_LOG_DIR/nerlnet_onnx_nif_test-$(date +%Y-%m-%d_%H_%M_%S).log"

nerl_step "Compile into $TEST_DIR/ebin"
rm -rf "$TEST_DIR"
mkdir -p "$TEST_DIR/ebin"
# Compiled from the source tree so relative includes (e.g. ../../nerl_paths.hrl) resolve.
ErlSources=("$BRIDGE_DIR/nerlTensorNIF.erl" "$ONNX_DIR/nerlOnnxNIF.erl" "$ONNX_DIR/onnxTests.erl")
# torch NIF (when built) so the torch + ONNX in one VM / clean shutdown checks run too
if [ -f "$NERLNET_BUILD_DIR/libnerlnet_torch.so" ]; then
    ErlSources[${#ErlSources[@]}]="$BRIDGE_DIR/torchWorkers/nerlTorchNIF.erl"
fi
erlc -o "$TEST_DIR/ebin" "${ErlSources[@]}" || nerl_die "compiling the ONNX NIF test modules failed"
nerl_step_done ok

nerl_step "Run onnxTests"
rc=0
nerl_test_run_erl "$TEST_DIR" "$LOG_FILE" 'code:add_patha("ebin"), onnxTests:run_tests().' || rc=$?
if [ "$rc" -eq 0 ]; then nerl_step_done ok; else nerl_step_done failed; fi
nerl_test_finish "$rc" "ONNX Runtime NIF test"
