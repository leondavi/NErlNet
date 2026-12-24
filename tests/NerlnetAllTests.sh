#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetAllTests.sh - run every Nerlnet test suite that applies to this build
# and print one summary. Suites whose libraries are not built are skipped with a
# reason. Every suite runs from this checkout (no system-wide link needed).
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET-ALL-TESTS"
# shellcheck source=../scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

TESTS_DIR="$NERLNET_REPO/tests"
BUILD_DIR="${NERLNET_BUILD_DIR:-$NERLNET_REPO/build/release}"
ALL_SUITES="install runargs planner source legacy torchnif onnxnif fullflow torchfullflow"
Only=""
Skip=""
FullFlow=0
FailFast=0
RequireAll=0

# Result table (parallel indexed arrays - bash 3.2 has no associative arrays).
R_NAMES=(); R_STATUS=(); R_TIMES=(); R_NOTES=()

usage()
{
    cat <<EOF
${C_BOLD}NerlnetAllTests.sh${C_RESET} - run all applicable Nerlnet test suites with one summary.

${C_BOLD}Usage:${C_RESET} ./tests/NerlnetAllTests.sh [options]

Suites:
  install         installer: build command, hardware detection, recommendations, sudo consent,
                  dry-run, one-line install.sh (NerlnetInstallTest.sh, offline)
  runargs         NerlnetRun.sh argument handling: --device-ip, --build-dir, daemon units
                  (NerlnetRunArgsTest.sh, starts no node)
  planner         NerlnetPlanner.sh deprecation launcher (NerlnetPlannerLauncherTest.sh)
  source          Source NIF / nerlTensorNIF / sensor SDK (NerlnetSourceNifTest.sh)
  legacy          legacy (OpenNN style) workers on libtorch (NerlnetLegacyModelTest.sh; the libtorch
                  check inside it needs libnerlnet_torch.so)
  torchnif        libtorch worker NIF          (NerlnetNIFTorchTest.sh, needs libnerlnet_torch.so)
  onnxnif         ONNX Runtime worker NIF      (NerlnetNIFOnnxTest.sh, needs libnerlnet_onnx.so)
  fullflow        end-to-end experiment with libtorch workers (synthetic data)
                  (NerlnetFullFlowTest.sh, only with --full-flow)
  torchfullflow   end-to-end libtorch experiment (NerlnetFullFlowTorchTest.sh, only with --full-flow)

Options:
      --only <list>      Comma separated suites to run (e.g. --only source,legacy)
      --skip <list>      Comma separated suites to skip
      --full-flow        Also run the (slow) end-to-end experiments
      --build-dir <dir>  Native build directory passed to every suite (default: $BUILD_DIR)
      --fail-fast        Stop at the first failing suite
      --require-all      Treat skipped suites as failures (CI)
$NERL_COMMON_FLAGS_HELP

Exit status: 0 when no suite failed, 1 otherwise. Logs: build/test/logs/.
EOF
}

while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        --only) nerl_need_value "$1" $# "${2:-}"; Only="$2"; shift ;;
        --only=*) Only="${1#*=}" ;;
        --skip) nerl_need_value "$1" $# "${2:-}"; Skip="$2"; shift ;;
        --skip=*) Skip="${1#*=}" ;;
        --full-flow) FullFlow=1 ;;
        --build-dir) nerl_need_value "$1" $# "${2:-}"; BUILD_DIR="$2"; shift ;;
        --build-dir=*) BUILD_DIR="${1#*=}" ;;
        --fail-fast) FailFast=1 ;;
        --require-all) RequireAll=1 ;;
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

# Validate suite names in --only/--skip.
for s in $(echo "$Only,$Skip" | tr ',' ' '); do
    case " $ALL_SUITES " in *" $s "*) ;; *) nerl_die "unknown suite '$s'" "Valid suites: $ALL_SUITES" ;; esac
done

nerl_strict
case "$BUILD_DIR" in /*) ;; *) BUILD_DIR="$PWD/$BUILD_DIR" ;; esac

in_list() { case ",$2," in *",$1,"*) return 0 ;; *) return 1 ;; esac; }

record()
{
    R_NAMES[${#R_NAMES[@]}]="$1"; R_STATUS[${#R_STATUS[@]}]="$2"
    R_TIMES[${#R_TIMES[@]}]="$3"; R_NOTES[${#R_NOTES[@]}]="$4"
}

# Reason a suite cannot run here, or nothing if it can.
skip_reason()
{
    case "$1" in
        onnxnif)
            [ -f "$BUILD_DIR/libnerlnet_onnx.so" ] || echo "libnerlnet_onnx.so not built (--infra onnx|all)"
            return ;;
    esac
    case "$1" in
        torchnif|fullflow|torchfullflow)
            [ -f "$BUILD_DIR/libnerlnet_torch.so" ] || { echo "libnerlnet_torch.so not built (--infra torch|all)"; return; } ;;
    esac
    case "$1" in
        fullflow|torchfullflow) [ "$FullFlow" = 1 ] || { echo "end-to-end suite (use --full-flow)"; return; } ;;
    esac
}

# Run one suite. Arguments stay quoted so checkouts / --build-dir paths with
# spaces work (an echoed command line would be word-split).
run_suite()
{
    case "$1" in
        install) /bin/bash "$TESTS_DIR/NerlnetInstallTest.sh" ;;
        runargs) /bin/bash "$TESTS_DIR/NerlnetRunArgsTest.sh" --build-dir "$BUILD_DIR" ;;
        planner) /bin/bash "$TESTS_DIR/NerlnetPlannerLauncherTest.sh" ;;
        source) /bin/bash "$TESTS_DIR/NerlnetSourceNifTest.sh" --build-dir "$BUILD_DIR" ;;
        legacy) /bin/bash "$TESTS_DIR/NerlnetLegacyModelTest.sh" --build-dir "$BUILD_DIR" ;;
        torchnif) /bin/bash "$TESTS_DIR/NerlnetNIFTorchTest.sh" --build-dir "$BUILD_DIR" ;;
        onnxnif) /bin/bash "$TESTS_DIR/NerlnetNIFOnnxTest.sh" --build-dir "$BUILD_DIR" ;;
        fullflow) /bin/bash "$TESTS_DIR/NerlnetFullFlowTest.sh" --build-dir "$BUILD_DIR" ;;
        torchfullflow) /bin/bash "$TESTS_DIR/NerlnetFullFlowTorchTest.sh" --build-dir "$BUILD_DIR" ;;
    esac
}

nerl_banner "Nerlnet test suites"
nerl_kv "Build dir" "$BUILD_DIR"
nerl_kv "Backends" "$( [ -f "$BUILD_DIR/libnerlnet_torch.so" ] && printf 'torch ')$( [ -f "$BUILD_DIR/libnerlnet_onnx.so" ] && printf 'onnx')"

failed=0
for suite in $ALL_SUITES; do
    if [ -n "$Only" ] && ! in_list "$suite" "$Only"; then continue; fi
    if [ -n "$Skip" ] && in_list "$suite" "$Skip"; then record "$suite" skipped 0 "--skip"; continue; fi
    reason="$(skip_reason "$suite")"
    if [ -n "$reason" ]; then
        nerl_info "${C_DIM}$S_SKIP skipping $suite: $reason${C_RESET}"
        record "$suite" skipped 0 "$reason"
        continue
    fi
    printf '\n%s%s%s Suite: %s%s\n' "$C_BOLD$C_CYAN" "$S_STEP" "" "$suite" "$C_RESET"
    t0=$SECONDS
    rc=0
    run_suite "$suite" || rc=$?
    took=$((SECONDS - t0))
    if [ "$rc" -eq 0 ]; then
        record "$suite" ok "$took" ""
    else
        record "$suite" failed "$took" "exit $rc"
        failed=$((failed + 1))
        if [ "$FailFast" = 1 ]; then nerl_warn "--fail-fast: stopping after $suite"; break; fi
    fi
done

printf '\n%sTest summary%s\n' "$C_BOLD" "$C_RESET"
skipped=0
i=0
while [ "$i" -lt ${#R_NAMES[@]} ]; do
    case "${R_STATUS[$i]}" in
        ok) sym="$C_GREEN$S_OK PASS$C_RESET" ;;
        skipped) sym="$C_DIM$S_SKIP SKIP$C_RESET"; skipped=$((skipped + 1)) ;;
        *) sym="$C_RED$S_ERR FAIL$C_RESET" ;;
    esac
    printf '  %b  %-14s %8s  %s%s%s\n' "$sym" "${R_NAMES[$i]}" "$(nerl_fmt_duration "${R_TIMES[$i]}")" "$C_DIM" "${R_NOTES[$i]}" "$C_RESET"
    i=$((i + 1))
done
printf '  %sTotal: %s%s\n' "$C_DIM" "$(nerl_fmt_duration $((SECONDS - NERLNET_SCRIPT_START)))" "$C_RESET"

if [ "$RequireAll" = 1 ] && [ "$skipped" -gt 0 ]; then
    nerl_error "$skipped suite(s) skipped and --require-all was given"
    exit 1
fi
if [ "$failed" -gt 0 ]; then
    nerl_error "$failed suite(s) failed"
    exit 1
fi
nerl_ok "${C_BOLD}All executed suites passed${C_RESET}"
