# shellcheck shell=bash
# -----------------------------------------------------------------------------
# build.sh - configure and build the Nerlnet native libraries (NIFs) with CMake
# and prepare the Erlang tooling. Implements `NerlnetInstall.sh build` (same as
# `nerlnet build`); `NerlnetInstall.sh install` runs it as its last step.
# Part of the Nerlnet script helpers; sourced by NerlnetInstall.sh after
# scripts/lib/nerlnet_common.sh and scripts/lib/onnx.sh.
# bash 3.2 compatible (macOS /bin/bash).
#
# NERLNET_BUILD_NESTED=1 (set by the installer) prints the phases as sub-steps of
# the installer's "Build" step instead of a stand-alone run with its own banner.
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_BUILD_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_BUILD_SH_LOADED=1

# ----------------------------------------------------------------------------
# Defaults (B_ prefix: kept apart from the installer's own options)
# ----------------------------------------------------------------------------
# Native build directory: --build-dir, else NERLNET_BUILD_DIR, else build/release.
B_BUILD_DIR="${NERLNET_BUILD_DIR:-$NERLNET_REPO/build/release}"
B_INPUT_DATA_DIR="$NERLNET_REPO/inputDataDir"
B_Branch=""
B_JobsNum="$(nerl_default_jobs)"
B_NerlWolf=OFF
B_NerlTorch=ON
B_NerlOnnx=OFF
B_NerlOpenCV=""
B_NerlRaspi="auto"
B_BuildType="Release"
B_DebugSymbols=OFF
B_Infra=""
B_InfraOrigin="default"
B_DoClean=0
B_CleanOnly=0
B_RunAutogen=1
B_TorchRootArg=""
B_OnnxRootArg=""
B_Targets=()
B_ExtraCmakeArgs=()
B_NESTED="${NERLNET_BUILD_NESTED:-0}"
B_PHASE=""
B_PHASE_START=0

nerl_build_usage()
{
    cat <<EOF
${C_BOLD}nerlnet build${C_RESET} (same as ${C_BOLD}./NerlnetInstall.sh build${C_RESET}) - configure and build the
Nerlnet native libraries (CMake) and prepare the Erlang tooling. 'install' runs it as its last step.

${C_BOLD}Usage:${C_RESET} nerlnet build [options] [-DVAR=VALUE ...]

Worker backends:
  -i, --infra <torch|onnx|all>   Which worker backends to build:
                                   torch -> nerlnet_torch                 (-DNERLTORCH=ON, default)
                                   onnx  -> nerlnet_onnx                  (-DNERLONNX=ON)
                                   all   -> nerlnet_torch + nerlnet_onnx  (both ON)
                                 source_nif and nerltensor_nif are always built. The choice is kept in
                                 build/nerlnet_build.conf; without --infra the last choice
                                 (or the one made by 'install') is reused, else torch.
                                 OpenNN was removed in 1.7.0: 'opennn' / 'openn' are accepted
                                 (deprecated) and select torch - legacy OpenNN worker definitions
                                 run on libtorch.
      --torch-root <dir>         libtorch / pip-torch root to use (overrides build/torch_env.sh)
      --onnxruntime-root <dir>   ONNX Runtime root to use (overrides build/onnx_env.sh; alias --onnx-root)

Build options:
  -j, --jobs <N>                 Parallel build jobs (default: number of CPUs = $B_JobsNum)
  -w, --wolf [ON|OFF]            Build the Wolfram Engine workers extension (default: OFF)
      --opencv [on|off|auto]     OpenCV camera driver of the source NIF (-DNERL_OPENCV=ON|OFF|AUTO;
                                 default: CMake's default; --opencv alone = on)
      --raspi | --no-raspi       Force/disable Raspberry Pi tuning (-DNERL_RASPI=ON|OFF;
                                 default: auto-detected, here: $(nerl_is_raspi && echo ON || echo OFF))
      --build-type <type>        Release (default), RelWithDebInfo, Debug, MinSizeRel
  -g, --debug-build              Add compiler debug symbols (-g)
      --no-debug-build           Do not add -g (default)
      --no-autogen               Do not regenerate the auto-generated C++/Erlang headers
      --build-dir <dir>          CMake build directory (default: \$NERLNET_BUILD_DIR or build/release);
                                 'nerlnet run' and the tests take the same --build-dir
  -DVAR=VALUE                    Extra definition passed verbatim to cmake

Maintenance:
  -c, --clean                    Remove the build directory, build/rebar and build/test, then exit
                                 (build/torch_env.sh and build/nerlnet_build.conf are kept)
      --rebuild                  Clean, then build
  -p, --pull <branch>            git checkout -f <branch> && git pull (DISCARDS local changes;
                                 asks first unless --yes)

$NERL_COMMON_FLAGS_HELP

${C_BOLD}Installing libtorch / ONNX Runtime (no root):${C_RESET}
  nerlnet install --infra torch             # auto: CPU/CUDA on Linux, MPS on Apple Silicon
  nerlnet install --torch-from-pip          # reuse torch from the active python/venv
  nerlnet build --infra torch --torch-root /path/to/libtorch   # use your own copy

${C_BOLD}Examples:${C_RESET}
  nerlnet build                             # reuse the last backend choice (default: torch)
  nerlnet build --infra all -j 8            # libtorch and ONNX Runtime workers
  nerlnet build --infra onnx                # ONNX Runtime workers only
  nerlnet build --rebuild --yes             # clean rebuild without prompting
  nerlnet build --dry-run --infra all       # show environment + commands, change nothing
EOF
}

# ----------------------------------------------------------------------------
# Phases: stand-alone steps, or sub-steps of the installer's "Build" step
# ----------------------------------------------------------------------------
nerl_build_phase()
{
    if [ "$B_NESTED" != 1 ]; then nerl_step "$1"; return 0; fi
    nerl__build_phase_close ok
    B_PHASE="$1"; B_PHASE_START=$SECONDS
    printf '%s   %s%s %s%s\n' "$(nerl__prefix)" "$C_CYAN" "$S_STEP" "$1" "$C_RESET"
}

nerl__build_phase_close()
{
    [ -n "$B_PHASE" ] || return 0
    local took=$((SECONDS - B_PHASE_START)) status="$1"
    case "$status" in
        ok) printf '%s     %s%s%s %s %s(%s)%s\n' "$(nerl__prefix)" "$C_GREEN" "$S_OK" "$C_RESET" "$B_PHASE" "$C_DIM" "$(nerl_fmt_duration "$took")" "$C_RESET" ;;
        skipped) printf '%s     %s%s %s skipped%s\n' "$(nerl__prefix)" "$C_DIM" "$S_SKIP" "$B_PHASE" "$C_RESET" ;;
        warn) printf '%s     %s%s%s %s finished with warnings\n' "$(nerl__prefix)" "$C_YELLOW" "$S_WARN" "$C_RESET" "$B_PHASE" ;;
    esac
    B_PHASE=""
}

nerl_build_phase_done()
{
    if [ "$B_NESTED" != 1 ]; then nerl_step_done "${1:-ok}"; return 0; fi
    nerl__build_phase_close "${1:-ok}"
}

# ----------------------------------------------------------------------------
# Argument parsing
# ----------------------------------------------------------------------------
nerl__build_optional_bool()
{
    local v
    if [ -n "${1:-}" ] && v="$(nerl_onoff "$1")"; then echo "$v"; return 0; fi
    return 1
}

nerl_build_parse_args()
{
    local v
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) nerl_build_usage; exit 0 ;;
            -i|--infra) nerl_need_value "$1" $# "${2:-}"; B_Infra="$2"; B_InfraOrigin="command line"; shift ;;
            --infra=*) B_Infra="${1#*=}"; B_InfraOrigin="command line" ;;
            -j|--jobs) nerl_need_value "$1" $# "${2:-}"; B_JobsNum="$2"; shift ;;
            --jobs=*) B_JobsNum="${1#*=}" ;;
            -j[0-9]*) B_JobsNum="${1#-j}" ;;
            -w|--wolf)
                if v="$(nerl__build_optional_bool "${2:-}")"; then B_NerlWolf="$v"; shift; else B_NerlWolf=ON; fi ;;
            --wolf=*) B_NerlWolf="$(nerl_onoff "${1#*=}")" || nerl_die "invalid value for --wolf: '${1#*=}' (use ON or OFF)" ;;
            --opencv)
                if [ "$(nerl_lower "${2:-}")" = auto ]; then B_NerlOpenCV=AUTO; shift
                elif v="$(nerl__build_optional_bool "${2:-}")"; then B_NerlOpenCV="$v"; shift
                else B_NerlOpenCV=ON; fi ;;
            --opencv=*)
                if [ "$(nerl_lower "${1#*=}")" = auto ]; then B_NerlOpenCV=AUTO
                else B_NerlOpenCV="$(nerl_onoff "${1#*=}")" || nerl_die "invalid value for --opencv: '${1#*=}' (use on, off or auto)"; fi ;;
            --no-opencv) B_NerlOpenCV=OFF ;;
            --raspi) B_NerlRaspi=ON ;;
            --no-raspi) B_NerlRaspi=OFF ;;
            --build-type) nerl_need_value "$1" $# "${2:-}"; B_BuildType="$2"; shift ;;
            --build-type=*) B_BuildType="${1#*=}" ;;
            -g|--debug-build) B_DebugSymbols=ON ;;
            --no-debug-build) B_DebugSymbols=OFF ;;
            --torch-root) nerl_need_value "$1" $# "${2:-}"; B_TorchRootArg="$2"; shift ;;
            --torch-root=*) B_TorchRootArg="${1#*=}" ;;
            --onnxruntime-root|--onnx-root) nerl_need_value "$1" $# "${2:-}"; B_OnnxRootArg="$2"; shift ;;
            --onnxruntime-root=*|--onnx-root=*) B_OnnxRootArg="${1#*=}" ;;
            --no-autogen) B_RunAutogen=0 ;;
            --build-dir) nerl_need_value "$1" $# "${2:-}"; B_BUILD_DIR="$2"; shift ;;
            --build-dir=*) B_BUILD_DIR="${1#*=}" ;;
            -c|--clean) B_DoClean=1; B_CleanOnly=1 ;;
            --rebuild) B_DoClean=1; B_CleanOnly=0 ;;
            -p|--pull) nerl_need_value "$1" $# "${2:-}"; B_Branch="$2"; shift ;;
            --pull=*) B_Branch="${1#*=}" ;;
            -D?*) B_ExtraCmakeArgs[${#B_ExtraCmakeArgs[@]}]="$1" ;;
            *) nerl_parse_common_flag "$1" || nerl_die "unknown build option: '$1'" "Run 'nerlnet build --help' for the list of options." ;;
        esac
        shift
    done

    if ! nerl_is_uint "$B_JobsNum" || [ "$B_JobsNum" -lt 1 ]; then
        nerl_die "invalid --jobs value '$B_JobsNum' (expected a positive integer)"
    fi
    [ -n "$B_BUILD_DIR" ] || nerl_die "--build-dir needs a directory"
    nerl_set_build_dir "$B_BUILD_DIR"
    B_BUILD_DIR="$NERLNET_BUILD_DIR"
    case "$(nerl_lower "$B_BuildType")" in
        release) B_BuildType=Release ;;
        debug) B_BuildType=Debug ;;
        relwithdebinfo) B_BuildType=RelWithDebInfo ;;
        minsizerel) B_BuildType=MinSizeRel ;;
        *) nerl_die "invalid --build-type '$B_BuildType'" "Use one of: Release, RelWithDebInfo, Debug, MinSizeRel" ;;
    esac

    if [ -z "$B_Infra" ]; then
        B_Infra="$(nerl_read_build_conf NERLNET_INFRA 2>/dev/null || true)"
        if [ -n "$B_Infra" ]; then B_InfraOrigin="build/nerlnet_build.conf"; else B_Infra="torch"; fi
    fi
    B_Infra="$(nerl_normalize_infra "$B_Infra")" || \
        nerl_die "invalid worker backend selection '$B_Infra'" "Use --infra torch, --infra onnx or --infra all"
    case "$B_Infra" in
        torch) B_NerlTorch=ON;  B_NerlOnnx=OFF; B_Targets=(nerlnet_torch) ;;
        onnx)  B_NerlTorch=OFF; B_NerlOnnx=ON;  B_Targets=(nerlnet_onnx) ;;
        all)   B_NerlTorch=ON;  B_NerlOnnx=ON;  B_Targets=(nerlnet_torch nerlnet_onnx) ;;
    esac
    # The source NIF and the nerlTensor NIF are needed whatever worker backend is used.
    B_Targets[${#B_Targets[@]}]="source_nif"
    B_Targets[${#B_Targets[@]}]="nerltensor_nif"
    if [ "$B_NerlWolf" = ON ]; then B_Targets[${#B_Targets[@]}]="nerlnet_wolf"; fi
    if [ "$B_NerlRaspi" = auto ]; then
        if nerl_is_raspi; then B_NerlRaspi=ON; else B_NerlRaspi=OFF; fi
    fi
}

# ----------------------------------------------------------------------------
# Phases
# ----------------------------------------------------------------------------
nerl__build_clean()
{
    nerl_build_phase "Clean build artefacts"
    local targets=() d
    for d in build/release build/rebar build/test; do
        if [ -e "$NERLNET_REPO/$d" ]; then targets[${#targets[@]}]="$NERLNET_REPO/$d"; fi
    done
    # A custom --build-dir is removed only when it is a CMake build directory.
    case "$B_BUILD_DIR" in
        "$NERLNET_REPO/build/release") ;;
        *) if [ -f "$B_BUILD_DIR/CMakeCache.txt" ]; then targets[${#targets[@]}]="$B_BUILD_DIR"
           elif [ -e "$B_BUILD_DIR" ]; then nerl_warn "not removing $B_BUILD_DIR (no CMakeCache.txt - not a CMake build directory)"; fi ;;
    esac
    if [ ${#targets[@]} -eq 0 ]; then
        nerl_info "Nothing to clean."
        nerl_build_phase_done skipped
        return 0
    fi
    nerl_info "The following directories will be removed:"
    for d in "${targets[@]}"; do nerl_note "$d"; done
    if [ -f "$NERLNET_TORCH_ENV_FILE" ]; then nerl_note "(keeping $NERLNET_TORCH_ENV_FILE)"; fi
    nerl_confirm "Remove these build directories?" || nerl_die "clean aborted" "Use --yes to skip this prompt."
    nerl_run rm -rf "${targets[@]}"
    nerl_build_phase_done ok
}

nerl__build_git_pull()
{
    nerl_build_phase "Update sources from git (branch: $B_Branch)"
    nerl_require git git git
    local dirty
    dirty="$(git -C "$NERLNET_REPO" status --porcelain --untracked-files=no 2>/dev/null || true)"
    if [ -n "$dirty" ]; then
        nerl_warn "These local changes will be DISCARDED by 'git checkout -f':"
        printf '%s\n' "$dirty" | head -n 20 | while IFS= read -r l; do nerl_note "$l"; done
    else
        nerl_info "Working tree is clean."
    fi
    nerl_confirm "Run 'git checkout -f $B_Branch' and pull from origin?" || \
        nerl_die "git update aborted" "Use --yes to skip this prompt, or drop --pull."
    nerl_run git -C "$NERLNET_REPO" fetch origin "$B_Branch"
    nerl_run git -C "$NERLNET_REPO" checkout -f "$B_Branch"
    nerl_run git -C "$NERLNET_REPO" pull --ff-only origin "$B_Branch"
    nerl_run git -C "$NERLNET_REPO" submodule update --init --recursive
    nerl_build_phase_done ok
}

nerl__build_preflight()
{
    nerl_build_phase "Preflight checks"
    local problems=0 v

    if ! nerl_have cmake; then
        nerl_error "cmake not found"
        nerl_hint "$(nerl_pkg_hint cmake cmake)"
        problems=$((problems + 1))
    else
        v="$(nerl_cmake_version)"
        if ! nerl_version_ge "$v" "3.16.3"; then
            nerl_error "cmake $v is too old (need >= 3.16.3)"
            nerl_hint "$(nerl_pkg_hint cmake cmake)  or (no root)  nerlnet install --cmake-binary"
            problems=$((problems + 1))
        fi
    fi

    if ! nerl_cxx >/dev/null; then
        nerl_error "no C++ compiler found (c++, g++ or clang++)"
        if nerl_is_macos; then nerl_hint "xcode-select --install"
        else nerl_hint "$(nerl_pkg_hint "build-essential" "llvm" "gcc-c++ make")"; fi
        problems=$((problems + 1))
    fi
    if ! nerl_have make && ! nerl_have ninja; then
        nerl_error "neither make nor ninja found (needed by CMake)"
        if nerl_is_macos; then nerl_hint "xcode-select --install"; else nerl_hint "$(nerl_pkg_hint make make)"; fi
        problems=$((problems + 1))
    fi

    if ! nerl_have erl; then
        nerl_error "Erlang (erl) not found - needed for the NIF headers and to run Nerlnet"
        nerl_hint "$(nerl_pkg_hint erlang erlang)  (Linux, no root: nerlnet install --erlang-from-source)"
        problems=$((problems + 1))
    else
        local erl_root
        erl_root="$(nerl_erlang_root || true)"
        if [ -n "$erl_root" ] && ! ls "$erl_root"/usr/include/erl_nif.h "$erl_root"/erts-*/include/erl_nif.h >/dev/null 2>&1; then
            nerl_warn "erl_nif.h not found under $erl_root - install the Erlang development headers"
            nerl_hint "$(nerl_pkg_hint "erlang-dev" erlang)"
        fi
    fi

    if nerl_is_macos; then
        if ! xcode-select -p >/dev/null 2>&1; then
            nerl_warn "Xcode Command Line Tools not found"
            nerl_hint "xcode-select --install"
        fi
    fi

    # Submodules needed by every backend.
    local subs="src_cpp/nifpp src_cpp/simple-cpp-logger" sub missing_sub=""
    for sub in $subs; do
        if [ -z "$(ls -A "$NERLNET_REPO/$sub" 2>/dev/null)" ]; then missing_sub="$missing_sub $sub"; fi
    done
    if [ -n "$missing_sub" ]; then
        if nerl_have git && [ -e "$NERLNET_REPO/.git" ]; then
            nerl_warn "git submodules not initialised:$missing_sub - initialising them now"
            # shellcheck disable=SC2086
            nerl_run git -C "$NERLNET_REPO" submodule update --init --recursive $missing_sub
        else
            nerl_error "git submodules missing:$missing_sub"
            nerl_hint "git submodule update --init --recursive  (or clone with --recurse-submodules)"
            problems=$((problems + 1))
        fi
    fi

    if [ "$problems" -gt 0 ]; then
        nerl_die "$problems prerequisite(s) missing - fix the errors above and re-run." \
            "./NerlnetInstall.sh --system-deps print shows the one command that installs them for your platform."
    fi

    nerl_build_phase_done ok
}

nerl__build_configure_torch()
{
    nerl_build_phase "Locate libtorch"
    if [ -n "$B_TorchRootArg" ]; then
        [ -d "$B_TorchRootArg" ] || nerl_die "--torch-root '$B_TorchRootArg' does not exist"
        TORCH_ROOT="$(nerl_realpath "$B_TorchRootArg")"
        TORCH_CMAKE_PREFIX="$TORCH_ROOT/share/cmake/Torch"
        nerl_info "Using --torch-root $TORCH_ROOT"
    elif [ -n "${TORCH_ROOT:-}" ] || [ -n "${Torch_DIR:-}" ]; then
        nerl_info "Using torch from the environment (TORCH_ROOT=${TORCH_ROOT:-<unset>} Torch_DIR=${Torch_DIR:-<unset>})"
        if [ -z "${TORCH_CMAKE_PREFIX:-}" ]; then
            if [ -n "${Torch_DIR:-}" ]; then TORCH_CMAKE_PREFIX="$Torch_DIR"
            else TORCH_CMAKE_PREFIX="$TORCH_ROOT/share/cmake/Torch"; fi
        fi
    elif [ -f "$NERLNET_TORCH_ENV_FILE" ]; then
        # shellcheck disable=SC1090
        . "$NERLNET_TORCH_ENV_FILE"
        nerl_info "Loaded $NERLNET_TORCH_ENV_FILE"
    else
        nerl_die "libtorch is required for --infra $B_Infra but none was found." \
            "Install it with one command (no root): nerlnet install --infra torch" \
            "or reuse pip torch: nerlnet install --torch-from-pip" \
            "or point to your own copy: --torch-root <dir> (or export TORCH_ROOT / Torch_DIR)" \
            "or build only ONNX Runtime workers: nerlnet build --infra onnx"
    fi
    if [ -n "${TORCH_ROOT:-}" ] && [ ! -d "$TORCH_ROOT" ]; then
        nerl_die "TORCH_ROOT '$TORCH_ROOT' does not exist" "Re-run: nerlnet install --torch"
    fi
    if [ -n "${TORCH_CMAKE_PREFIX:-}" ] && [ ! -f "$TORCH_CMAKE_PREFIX/TorchConfig.cmake" ]; then
        nerl_die "TorchConfig.cmake not found in $TORCH_CMAKE_PREFIX" \
            "Re-install with: nerlnet install --torch (or pass a valid --torch-root)"
    fi
    nerl_kv "TORCH_ROOT" "${TORCH_ROOT:-<unset>}"
    nerl_kv "Torch_DIR" "${TORCH_CMAKE_PREFIX:-<unset>}"
    if [ -n "${TORCH_VERSION:-}" ]; then nerl_kv "Version" "${TORCH_VERSION}${TORCH_VARIANT:+ ($TORCH_VARIANT)}"; fi
    if [ -n "${TORCH_CXX_FLAGS:-}" ]; then nerl_kv "Torch flags" "$TORCH_CXX_FLAGS"; fi
    nerl_build_phase_done ok
}

nerl__build_configure_onnx()
{
    nerl_build_phase "Locate ONNX Runtime"
    if [ -n "$B_OnnxRootArg" ]; then
        nerl_onnx_dir_valid "$B_OnnxRootArg" || nerl_die "--onnxruntime-root '$B_OnnxRootArg' has no include/onnxruntime_cxx_api.h + lib/libonnxruntime.*"
        ONNXRUNTIME_ROOT="$(nerl_realpath "$B_OnnxRootArg")"
        nerl_info "Using --onnxruntime-root $ONNXRUNTIME_ROOT"
    elif [ -n "${ONNXRUNTIME_ROOT:-}" ]; then
        nerl_info "Using ONNX Runtime from the environment (ONNXRUNTIME_ROOT=$ONNXRUNTIME_ROOT)"
    elif [ -f "$NERLNET_ONNX_ENV_FILE" ]; then
        # shellcheck disable=SC1090
        . "$NERLNET_ONNX_ENV_FILE"
        nerl_info "Loaded $NERLNET_ONNX_ENV_FILE"
    elif ONNXRUNTIME_ROOT="$(nerl_brew_prefix onnxruntime 2>/dev/null)" && nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
        nerl_info "Using Homebrew's onnxruntime at $ONNXRUNTIME_ROOT ('nerlnet install --onnx' installs the official build with CoreML)"
    else
        unset ONNXRUNTIME_ROOT
        nerl_die "ONNX Runtime is required for --infra $B_Infra but none was found." \
            "Install it with one command (no root): nerlnet install --infra onnx" \
            "or point to your own copy: --onnxruntime-root <dir> (or export ONNXRUNTIME_ROOT)" \
            "or build only libtorch workers: nerlnet build --infra torch"
    fi
    if ! nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
        nerl_die "ONNXRUNTIME_ROOT '$ONNXRUNTIME_ROOT' has no include/onnxruntime_cxx_api.h + lib/libonnxruntime.*" \
            "Re-run: nerlnet install --onnx (or pass a valid --onnxruntime-root)"
    fi
    export ONNXRUNTIME_ROOT
    nerl_kv "ONNXRUNTIME_ROOT" "$ONNXRUNTIME_ROOT"
    nerl_kv "Version" "$(nerl_onnx_dir_version "$ONNXRUNTIME_ROOT" 2>/dev/null || echo unknown)${ONNXRUNTIME_VARIANT:+ ($ONNXRUNTIME_VARIANT)}"
    if [ "$(nerl_onnx_dir_training "$ONNXRUNTIME_ROOT")" = 1 ]; then
        nerl_kv "Training API" "yes (on-device training of ONNX workers)"
    else
        nerl_kv "Training API" "no (ONNX workers are inference-only; nerlnet install --onnx --onnx-training on Linux)"
    fi
    nerl_build_phase_done ok
}

nerl__build_autogen()
{
    nerl_build_phase "Generate auto-generated headers"
    if [ "$B_RunAutogen" != 1 ]; then
        nerl_info "--no-autogen: using the headers committed in the repository."
        nerl_build_phase_done skipped
        return 0
    fi
    local py
    if ! py="$(nerl_find_python)"; then
        nerl_warn "python3 not found - using the auto-generated headers committed in the repository"
        nerl_hint "$(nerl_pkg_hint python3 python)"
        nerl_build_phase_done warn
        return 0
    fi
    local erl_src="$NERLNET_REPO/src_erl/NerlnetApp/src"
    local ag="$NERLNET_REPO/src_py/autogen"
    nerl_run "$py" "$ag/CppHeadersExporter.py" --output "$NERLNET_REPO/src_cpp/common/worker_definitions_ag.h"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_worker_fields_hrl --output "$erl_src/worker_definitions_ag.hrl"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_dc_fields_hrl     --output "$erl_src/dc_definitions_ag.hrl"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_source_fields_hrl --output "$erl_src/source_definitions_ag.hrl"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_router_fields_hrl --output "$erl_src/router_definitions_ag.hrl"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_layers_type_hrl   --output "$erl_src/Bridge/layers_types_ag.hrl"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_models_types_hrl  --output "$erl_src/Bridge/models_types_ag.hrl"
    nerl_run "$py" "$ag/ErlHeadersExporter.py" --gen_collaboration_fields_hrl --output "$erl_src/collaboration_definitions_ag.hrl"
    nerl_build_phase_done ok
}

nerl__build_cmake_configure()
{
    nerl_build_phase "Configure CMake ($B_BuildType)"
    local cmd=(cmake -S "$NERLNET_REPO" -B "$B_BUILD_DIR"
        "-DCMAKE_BUILD_TYPE=$B_BuildType"
        "-DNERLONN=OFF"
        "-DNERLTORCH=$B_NerlTorch"
        "-DNERLONNX=$B_NerlOnnx"
        "-DNERLWOLF=$B_NerlWolf"
        "-DNERL_RASPI=$B_NerlRaspi")
    if [ -n "$B_NerlOpenCV" ]; then cmd[${#cmd[@]}]="-DNERL_OPENCV=$B_NerlOpenCV"; fi
    # Always pass the flags: CMake caches CMAKE_<LANG>_FLAGS, so a build after a
    # --debug-build one would otherwise keep -g although --no-debug-build is the default.
    local base_cflags="${CMAKE_C_FLAGS:-${CFLAGS:-}}" base_cxxflags="${CMAKE_CXX_FLAGS:-${CXXFLAGS:-}}"
    if [ "$B_DebugSymbols" = ON ]; then
        nerl_info "Compiler debug symbols enabled (-g)"
        cmd[${#cmd[@]}]="-DCMAKE_C_FLAGS=${base_cflags:+$base_cflags }-g"
        cmd[${#cmd[@]}]="-DCMAKE_CXX_FLAGS=${base_cxxflags:+$base_cxxflags }-g"
    else
        cmd[${#cmd[@]}]="-DCMAKE_C_FLAGS=$base_cflags"
        cmd[${#cmd[@]}]="-DCMAKE_CXX_FLAGS=$base_cxxflags"
    fi
    if [ "$B_NerlTorch" = ON ]; then
        if [ -n "${TORCH_ROOT:-}" ]; then cmd[${#cmd[@]}]="-DTORCH_ROOT=$TORCH_ROOT"; fi
        if [ -n "${TORCH_CMAKE_PREFIX:-}" ]; then
            cmd[${#cmd[@]}]="-DTORCH_CMAKE_PREFIX=$TORCH_CMAKE_PREFIX"
            cmd[${#cmd[@]}]="-DTorch_DIR=$TORCH_CMAKE_PREFIX"
        fi
        if [ -n "${TORCH_CXX_FLAGS:-}" ]; then cmd[${#cmd[@]}]="-DTORCH_CXX_FLAGS=$TORCH_CXX_FLAGS"; fi
    fi
    if [ "$B_NerlOnnx" = ON ]; then
        # without a root the onnxBridge CMake searches build/onnx_env.sh, then the usual prefixes
        if [ -n "$B_OnnxRootArg" ]; then cmd[${#cmd[@]}]="-DONNXRUNTIME_ROOT=$(nerl_realpath "$B_OnnxRootArg")"
        elif [ -n "${ONNXRUNTIME_ROOT:-}" ]; then cmd[${#cmd[@]}]="-DONNXRUNTIME_ROOT=$ONNXRUNTIME_ROOT"; fi
    fi
    if [ "$B_NerlRaspi" = ON ]; then nerl_info "Raspberry Pi tuning enabled (-DNERL_RASPI=ON)"; fi
    if [ ${#B_ExtraCmakeArgs[@]} -gt 0 ]; then cmd=("${cmd[@]}" "${B_ExtraCmakeArgs[@]}"); fi
    nerl_on_fail_hint "If CMake failed: inspect the messages above, $B_BUILD_DIR/CMakeFiles/CMakeConfigureLog.yaml, or try: nerlnet build --rebuild"
    nerl_run "${cmd[@]}"
    nerl_build_phase_done ok
}

nerl__build_cmake_build()
{
    nerl_build_phase "Build: ${B_Targets[*]} (jobs: $B_JobsNum)"
    nerl_run cmake --build "$B_BUILD_DIR" --parallel "$B_JobsNum" --target "${B_Targets[@]}"
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        local t lib found
        for t in "${B_Targets[@]}"; do
            found=""
            for lib in "$B_BUILD_DIR/lib$t.dylib" "$B_BUILD_DIR/lib$t.so"; do
                if [ -f "$lib" ]; then found="$lib"; fi
            done
            case "$found" in
                "") nerl_warn "expected library lib$t.so was not found in $B_BUILD_DIR" ;;
                *.dylib) nerl_warn "$found has a .dylib suffix but Erlang's load_nif expects lib$t.so" ;;
                *) nerl_note "built $(basename "$found") ($(du -h "$found" | awk '{print $1}'))" ;;
            esac
        done
    fi
    nerl_build_phase_done ok
}

nerl__build_check_rebar3()
{
    nerl_build_phase "Check rebar3 (Erlang build tool)"
    local local_rebar="$NERLNET_REPO/src_erl/rebar3/rebar3"
    if nerl_have rebar3; then
        nerl_info "rebar3 found: $(command -v rebar3)"
        nerl_build_phase_done ok
        return 0
    fi
    if [ ! -x "$local_rebar" ]; then
        if [ ! -x "$NERLNET_REPO/src_erl/rebar3/bootstrap" ]; then
            nerl_warn "rebar3 is not installed and the src_erl/rebar3 submodule is empty"
            nerl_hint "$(nerl_pkg_hint rebar3 rebar3)  or  git submodule update --init src_erl/rebar3"
            nerl_build_phase_done warn
            return 0
        fi
        nerl_info "Bootstrapping rebar3 from src_erl/rebar3"
        nerl_run_in "$NERLNET_REPO/src_erl/rebar3" ./bootstrap
    fi
    nerl_warn "rebar3 is built at $local_rebar but is not in PATH"
    nerl_hint "'nerlnet install' puts it in $(nerl_prefix)/bin (no root), or: $(nerl_pkg_hint rebar3 rebar3)"
    nerl_build_phase_done warn
}

# ----------------------------------------------------------------------------
# Entry point: nerl_build_main ARGS...
# ----------------------------------------------------------------------------
nerl_build_main()
{
    nerl_build_parse_args "$@"
    nerl_strict
    if [ "$B_NESTED" = 1 ]; then NERL_SUMMARY_ON_EXIT=0; else NERL_SUMMARY_ON_EXIT=1; fi

    if [ "$B_NESTED" != 1 ]; then
        nerl_banner "Nerlnet $(nerl_checkout_version 2>/dev/null || echo '') - build"
        nerl_env_summary --full
        printf '\n%sBuild configuration%s\n' "$C_BOLD" "$C_RESET"
    fi
    nerl_kv "Backends" "$B_Infra  (from $B_InfraOrigin; NERLTORCH=$B_NerlTorch NERLONNX=$B_NerlOnnx)"
    nerl_kv "Targets" "${B_Targets[*]}"
    nerl_kv "Build type" "$B_BuildType$( [ "$B_DebugSymbols" = ON ] && printf ' + -g')"
    nerl_kv "Jobs" "$B_JobsNum"
    if [ "$B_NerlWolf" = ON ]; then nerl_kv "Wolfram" "$B_NerlWolf"; fi
    if [ "$B_NerlRaspi" = ON ]; then nerl_kv "Raspberry Pi" "$B_NerlRaspi"; fi
    if [ -n "$B_NerlOpenCV" ]; then nerl_kv "OpenCV" "$B_NerlOpenCV"; fi
    nerl_kv "Build dir" "$B_BUILD_DIR"
    if [ ${#B_ExtraCmakeArgs[@]} -gt 0 ]; then nerl_kv "Extra CMake" "${B_ExtraCmakeArgs[*]}"; fi
    if [ "$NERLNET_DRY_RUN" = 1 ] && [ "$B_NESTED" != 1 ]; then nerl_warn "dry-run: commands are printed, not executed"; fi

    if [ -n "$B_Branch" ]; then nerl__build_git_pull; fi
    if [ "$B_DoClean" = 1 ]; then
        nerl__build_clean
        if [ "$B_CleanOnly" = 1 ]; then
            nerl_info "Clean finished. Run 'nerlnet build' to build again."
            return 0
        fi
    fi

    nerl__build_preflight
    if [ "$B_NerlTorch" = ON ]; then nerl__build_configure_torch; fi
    if [ "$B_NerlOnnx" = ON ]; then nerl__build_configure_onnx; fi
    nerl__build_autogen
    nerl__build_cmake_configure
    nerl__build_cmake_build
    if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_write_build_conf NERLNET_INFRA "$B_Infra"; fi
    nerl__build_check_rebar3
    if [ ! -d "$B_INPUT_DATA_DIR" ]; then
        nerl_run mkdir -p "$B_INPUT_DATA_DIR"
        if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_info "Created $B_INPUT_DATA_DIR - put your input data there."; fi
    fi

    if [ "$B_NESTED" = 1 ]; then
        nerl__build_phase_close ok
        return 0
    fi
    nerl_step_done ok
    nerl_print_summary "Build summary"
    # shellcheck disable=SC2034  # read by the exit trap (exec.sh)
    NERL_SUMMARY_ON_EXIT=0
    printf '\n'
    nerl_ok "${C_BOLD}Nerlnet build completed${C_RESET} (backends: $B_Infra)"
    printf '%sNext steps:%s\n' "$C_BOLD" "$C_RESET"
    local bd_arg=""
    if [ "$B_BUILD_DIR" != "$NERLNET_REPO/build/release" ]; then bd_arg=" --build-dir $(nerl_quote_cmd "$B_BUILD_DIR")"; fi
    if [ "$B_NerlTorch" = ON ]; then printf '  -  ./tests/NerlnetNIFTorchTest.sh%s      # sanity-check the libtorch NIF\n' "$bd_arg"; fi
    if [ "$B_NerlOnnx" = ON ]; then
        printf '  -  cmake --build %s --target onnx_bridge_tests && %s/src_cpp/onnxBridge/onnx_bridge_tests\n' "$(nerl_quote_cmd "$B_BUILD_DIR")" "$(nerl_quote_cmd "$B_BUILD_DIR")"
    fi
    printf '  -  nerlnet run daemon start%s          # start Nerlnet on this device\n' "$bd_arg"
    printf '  -  nerlnet world                       # run experiments from NerlWorld\n'
    printf '  -  nerlnet jupyter                     # control experiments from Jupyter\n'
    printf '  -  nerlnet designer                    # design workers, clusters and experiments\n'
}
