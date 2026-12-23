#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetSourceNifTest.sh - Source NIF / nerlTensorNIF / sensor SDK tests:
#   1. native C++ tests      (source_core_tests, nerltensor_tests)
#   2. Erlang tests in BEAM  (testSourceNIF: CSV parsing, streams, quantization, TCP, plugins)
#   3. Python sensor SDK     (src_py/nerlSensors)
# Works from a git checkout (no system-wide link needed).
# Exit status: 0 all passed, 1 a suite failed / libraries missing, 2 bad argument.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="SOURCE-NIF-TEST"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=../scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

# This checkout, whatever NERLNET_PATH/NERLNET_HOME the shell inherited (no system link).
export NERLNET_PATH="$NERLNET_REPO" NERLNET_HOME="$NERLNET_REPO"
BUILD_DIR="${NERLNET_BUILD_DIR:-$NERLNET_PATH/build/release}"
RUN_NATIVE=1
RUN_PYTHON=1
FAILED_SUITES=""

usage()
{
    cat <<EOF
${C_BOLD}NerlnetSourceNifTest.sh${C_RESET} - Source NIF, nerlTensorNIF and sensor SDK tests.

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetSourceNifTest.sh [options]

Options:
  --build-dir <dir>   CMake build directory (default: \$NERLNET_BUILD_DIR or build/release)
  --skip-native       Skip the native C++ tests (source_core_tests, nerltensor_tests)
  --skip-python       Skip the Python sensor SDK tests (src_py/nerlSensors)
  -v, --verbose       Print executed commands
      --no-color      Disable colors
  -h, --help          Show this help

Suites: native C++ -> Erlang testSourceNIF (in BEAM) -> Python nerlSensors.
Exit status: 0 all passed, 1 a suite failed or libraries are missing, 2 bad argument.
Requires libsource_nif.so and libnerltensor_nif.so (./NerlnetBuild.sh).
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --build-dir) NERL_EXIT_CODE=2 nerl_need_value "$1" $# "${2:-}"; BUILD_DIR="$2"; shift ;;
        --build-dir=*) BUILD_DIR="${1#*=}" ;;
        --skip-native) RUN_NATIVE=0 ;;
        --skip-python) RUN_PYTHON=0 ;;
        *) nerl_parse_common_flag "$1" || NERL_EXIT_CODE=2 nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
case "$BUILD_DIR" in /*) ;; *) BUILD_DIR="$PWD/$BUILD_DIR" ;; esac  # NIFs load after cd: keep it absolute
LOG_DIR="$NERLNET_PATH/build/test/logs"
mkdir -p "$LOG_DIR"

# Record a failed suite (the script keeps going and reports at the end).
suite_failed()
{
    FAILED_SUITES="${FAILED_SUITES:+$FAILED_SUITES, }$1"
    nerl_step_done failed
}

nerl_banner "Nerlnet source NIF tests"
nerl_kv "Nerlnet path" "$NERLNET_PATH"
nerl_kv "Build dir" "$BUILD_DIR"

for lib in libsource_nif.so libnerltensor_nif.so; do
    if [ ! -f "$BUILD_DIR/$lib" ]; then
        nerl_die "$BUILD_DIR/$lib not found" \
            "Build first: ./NerlnetBuild.sh (or cmake --build $BUILD_DIR --target source_nif nerltensor_nif)"
    fi
done

# 1. Native C++ tests -----------------------------------------------------
nerl_step "Native C++ tests (source_core_tests, nerltensor_tests)"
if [ "$RUN_NATIVE" = 1 ]; then
    native_log="$LOG_DIR/source_native_build.log"
    if cmake --build "$BUILD_DIR" --target source_core_tests nerltensor_tests nerl_sensor_example > "$native_log" 2>&1; then
        native_ok=1
        "$BUILD_DIR/src_cpp/nerltensor/nerltensor_tests" || { nerl_error "nerltensor_tests failed"; native_ok=0; }
        TMP_DATA="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-source-tests.XXXXXX")"
        nerl_on_exit "rm -rf '$TMP_DATA'"
        "$BUILD_DIR/src_cpp/source/source_core_tests" "$TMP_DATA" || { nerl_error "source_core_tests failed"; native_ok=0; }
        if [ "$native_ok" = 1 ]; then nerl_step_done ok; else suite_failed "native"; fi
    else
        nerl_error "could not build the native tests in $BUILD_DIR - last lines of $native_log:"
        tail -n 20 "$native_log" | sed 's/^/      /' >&2
        suite_failed "native (build)"
    fi
else
    nerl_step_done skipped
fi

# 2. Erlang tests (compiled into a temporary directory) ---------------------
nerl_step "Erlang testSourceNIF (BEAM)"
nerl_require erl "erlang-nox erlang-dev" erlang
ERL_TMP="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-source-erl.XXXXXX")"
nerl_on_exit "rm -rf '$ERL_TMP'"
SRC="$NERLNET_PATH/src_erl/NerlnetApp/src"
# Compiled from the source tree so relative includes (e.g. ../nerl_paths.hrl) resolve.
if (cd "$ERL_TMP" && erlc -o "$ERL_TMP" "$SRC/Source/sourceNIF.erl" "$SRC/Source/testSourceNIF.erl" "$SRC/Bridge/nerlTensorNIF.erl" && \
    NERLNET_BUILD_DIR="$BUILD_DIR" erl -noshell \
        -eval 'R = testSourceNIF:run_tests(), halt(case R of ok -> 0; _ -> 1 end).'); then
    nerl_step_done ok
else
    suite_failed "Erlang testSourceNIF"
fi

# 3. Python sensor SDK ------------------------------------------------------
nerl_step "Python sensor SDK (nerlSensors)"
if [ "$RUN_PYTHON" = 1 ]; then
    PY="$(nerl_find_python)" || nerl_die "python3 not found" "$(nerl_pkg_hint python3 python)"
    if (cd "$NERLNET_PATH/src_py" && "$PY" -m unittest nerlSensors.tests.test_protocol); then
        nerl_step_done ok
    else
        suite_failed "nerlSensors"
    fi
else
    nerl_step_done skipped
fi

nerl_print_summary "Source NIF test summary"
if [ -z "$FAILED_SUITES" ]; then
    nerl_test_finish 0 "Source NIF tests"
fi
nerl_error "failed suite(s): $FAILED_SUITES"
nerl_test_finish 1 "Source NIF tests"
