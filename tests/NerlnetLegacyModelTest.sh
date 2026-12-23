#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetLegacyModelTest.sh - legacy (OpenNN style) worker definitions on libtorch.
# The OpenNN backend was removed in 1.7.0; its worker definitions are converted
# to libtorch train params by nerlLegacyModel (Erlang) / legacy_worker_converter.py.
#   1. Python converter tests  (src_py/autogen/test_legacy_worker_converter.py)
#   2. Erlang EUnit tests       (nerlLegacyModel_tests: every legacy model of the
#                                frozen fixtures src_erl/NerlnetApp/test/data/legacy_models/,
#                                golden file shared with Python)
#   3. libtorch check           (every converted legacy model and every torch spec
#                                model of the repository configuration files builds,
#                                trains and predicts through nerlTorchNIF; needs
#                                libnerlnet_torch.so)
# Works from a git checkout (no system-wide link needed).
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-LEGACY-MODEL-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

# This checkout, whatever NERLNET_PATH/NERLNET_HOME the shell inherited (no system link).
export NERLNET_PATH="$NERLNET_REPO" NERLNET_HOME="$NERLNET_REPO"
BUILD_DIR="${NERLNET_BUILD_DIR:-$NERLNET_PATH/build/release}"
RUN_NIF=1
FAILED_SUITES=""

usage()
{
    cat <<EOF
${C_BOLD}NerlnetLegacyModelTest.sh${C_RESET} - legacy (OpenNN style) worker definitions on libtorch.

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetLegacyModelTest.sh [options]

Options:
  --build-dir <dir>   CMake build directory (default: \$NERLNET_BUILD_DIR or build/release)
  --skip-nif          Skip the libtorch check (converter tests only)
  -v, --verbose       Print executed commands
      --no-color      Disable colors
  -h, --help          Show this help

The libtorch check needs libnerlnet_torch.so (./NerlnetBuild.sh --infra torch|all);
it is skipped with a warning when they are not built. Logs go to build/test/logs/.
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --build-dir) nerl_need_value "$1" $# "${2:-}"; BUILD_DIR="$2"; shift ;;
        --build-dir=*) BUILD_DIR="${1#*=}" ;;
        --skip-nif) RUN_NIF=0 ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
case "$BUILD_DIR" in /*) ;; *) BUILD_DIR="$PWD/$BUILD_DIR" ;; esac  # NIFs load after cd: keep it absolute
LOG_DIR="$NERLNET_PATH/build/test/logs"
TEST_DIR="$NERLNET_PATH/build/test/legacyModelTest"
GOLDEN="$NERLNET_PATH/src_erl/NerlnetApp/test/data/legacy_models_golden.json"
STAMP="$(date +%Y-%m-%d_%H_%M_%S)"
mkdir -p "$LOG_DIR"

suite_failed()
{
    FAILED_SUITES="${FAILED_SUITES:+$FAILED_SUITES, }$1"
    nerl_step_done failed
}

nerl_banner "Nerlnet legacy model test"
nerl_kv "Nerlnet path" "$NERLNET_PATH"
nerl_kv "Build dir" "$BUILD_DIR"
nerl_require erl "erlang-nox erlang-dev" erlang

# 1. Python converter
nerl_step "Python converter (legacy_worker_converter.py)"
PY="$(nerl_find_python)" || nerl_die "python3 not found"
if ( cd "$NERLNET_PATH" && "$PY" -m unittest discover -s src_py/autogen -p 'test_legacy_worker_converter.py' -v ) \
        > "$LOG_DIR/legacy_converter_py-$STAMP.log" 2>&1; then
    nerl_step_done ok
else
    tail -n 30 "$LOG_DIR/legacy_converter_py-$STAMP.log" >&2
    suite_failed "python converter"
fi

# 2. Erlang EUnit (compiles the application with its dependencies)
nerl_step "Erlang EUnit (nerlLegacyModel_tests)"
nerl_require rebar3 rebar3 rebar3
if ( cd "$NERLNET_PATH/src_erl/NerlnetApp" && \
        REBAR_BASE_DIR="${REBAR_BASE_DIR:-$NERLNET_PATH/build/rebar}" rebar3 eunit --module=nerlLegacyModel_tests ) \
        > "$LOG_DIR/legacy_converter_erl-$STAMP.log" 2>&1; then
    grep -E "tests?, 0 failures|passed" "$LOG_DIR/legacy_converter_erl-$STAMP.log" | tail -n 1 || true
    nerl_step_done ok
else
    tail -n 40 "$LOG_DIR/legacy_converter_erl-$STAMP.log" >&2
    suite_failed "erlang eunit"
fi

# 3. libtorch: every converted model builds, trains one batch and predicts
nerl_step "libtorch check of every converted model"
if [ "$RUN_NIF" = 0 ]; then
    nerl_step_done skipped
elif [ ! -f "$BUILD_DIR/libnerlnet_torch.so" ]; then
    nerl_warn "libnerlnet_torch.so not found in $BUILD_DIR - skipping (./NerlnetBuild.sh --infra torch)"
    nerl_step_done skipped
else
    BRIDGE_DIR="$NERLNET_PATH/src_erl/NerlnetApp/src/Bridge"
    rm -rf "$TEST_DIR"
    mkdir -p "$TEST_DIR/ebin"
    nerl_test_raspi_preload
    rc=0
    erlc -o "$TEST_DIR/ebin" "$BRIDGE_DIR/torchWorkers/nerlTorchNIF.erl" \
        "$NERLNET_PATH/tests/scripts/legacy_models_nif_check.erl" \
        "$NERLNET_PATH/tests/scripts/repo_models_nif_check.erl" || rc=$?
    if [ "$rc" -eq 0 ]; then
        NERLNET_BUILD_DIR="$BUILD_DIR" erl -noshell -pa "$TEST_DIR/ebin" \
            -eval "legacy_models_nif_check:run(\"$GOLDEN\")" -s init stop \
            > "$LOG_DIR/legacy_models_nif-$STAMP.log" 2>&1 || rc=$?
        grep -E "legacy models checked|FAIL" "$LOG_DIR/legacy_models_nif-$STAMP.log" || tail -n 30 "$LOG_DIR/legacy_models_nif-$STAMP.log"
    fi
    # the native torch entries of the repository configuration files (converted from the legacy ones)
    if [ "$rc" -eq 0 ]; then
        NERLNET_BUILD_DIR="$BUILD_DIR" erl -noshell -pa "$TEST_DIR/ebin" \
            -eval "repo_models_nif_check:run(\"$NERLNET_PATH\")" -s init stop \
            > "$LOG_DIR/repo_models_nif-$STAMP.log" 2>&1 || rc=$?
        grep -E "repository torch spec models checked|FAIL" "$LOG_DIR/repo_models_nif-$STAMP.log" || tail -n 30 "$LOG_DIR/repo_models_nif-$STAMP.log"
    fi
    if [ "$rc" -eq 0 ]; then nerl_step_done ok; else suite_failed "libtorch check"; fi
fi

if [ -n "$FAILED_SUITES" ]; then
    nerl_test_finish 1 "Legacy model test ($FAILED_SUITES)"
fi
nerl_test_finish 0 "Legacy model test"
