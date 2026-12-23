#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetBuild.sh - configure and build the Nerlnet native libraries (NIFs).
# Run ./NerlnetBuild.sh --help for usage.
# -----------------------------------------------------------------------------

# Resolve the repository directory (works through symlinks to this script).
_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLNET BUILD"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=scripts/lib/onnx.sh
. "$NERLNET_REPO/scripts/lib/onnx.sh"

# ----------------------------------------------------------------------------
# Defaults
# ----------------------------------------------------------------------------
# Native build directory: --build-dir, else NERLNET_BUILD_DIR, else build/release.
BUILD_DIR="${NERLNET_BUILD_DIR:-$NERLNET_REPO/build/release}"
INPUT_DATA_DIR="$NERLNET_REPO/inputDataDir"
Branch=""
JobsNum="$(nerl_default_jobs)"
NerlWolf=OFF
NerlTorch=ON
NerlOnnx=OFF
NerlOpenCV=""
NerlRaspi="auto"
BuildType="Release"
EnableDebugSymbols=OFF
InfraTarget=""
InfraOrigin="default"
DoClean=0
CleanOnly=0
RunAutogen=1
TorchRootArg=""
OnnxRootArg=""
BuildTargets=()
ExtraCmakeArgs=()

usage()
{
    cat <<EOF
${C_BOLD}NerlnetBuild.sh${C_RESET} - configure and build Nerlnet native libraries (CMake) and
prepare the Erlang tooling.

${C_BOLD}Usage:${C_RESET} ./NerlnetBuild.sh [options] [-DVAR=VALUE ...]

Worker backends:
  -i, --infra <torch|onnx|all>   Which worker backends to build:
                                   torch -> nerlnet_torch                 (-DNERLTORCH=ON, default)
                                   onnx  -> nerlnet_onnx                  (-DNERLONNX=ON)
                                   all   -> nerlnet_torch + nerlnet_onnx  (both ON)
                                 source_nif and nerltensor_nif are always built. The choice is kept in
                                 build/nerlnet_build.conf; without --infra the last choice
                                 (or the one made by NerlnetInstall.sh) is reused, else torch.
                                 OpenNN was removed in 1.7.0: 'opennn' / 'openn' are accepted
                                 (deprecated) and select torch - legacy OpenNN worker definitions
                                 run on libtorch.
      --torch-root <dir>         libtorch / pip-torch root to use (overrides build/torch_env.sh)
      --onnxruntime-root <dir>   ONNX Runtime root to use (overrides build/onnx_env.sh)

Build options:
  -j, --jobs <N>                 Parallel build jobs (default: number of CPUs = $JobsNum)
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
                                 NerlnetRun.sh and the tests take the same --build-dir
  -DVAR=VALUE                    Extra definition passed verbatim to cmake

Maintenance:
  -c, --clean                    Remove the build directory, build/rebar and build/test, then exit
                                 (build/torch_env.sh and build/nerlnet_build.conf are kept)
      --rebuild                  Clean, then build
  -p, --pull <branch>            git checkout -f <branch> && git pull (DISCARDS local changes;
                                 asks first unless --yes)

$NERL_COMMON_FLAGS_HELP

${C_BOLD}Installing libtorch (needed for --infra torch|all, the default):${C_RESET}
  ./NerlnetInstall.sh --infra torch         # auto: CPU/CUDA on Linux, arm64 (MPS) on macOS, no root
  ./NerlnetInstall.sh --torch-from-pip      # reuse torch from the active python/venv
  ./NerlnetBuild.sh --infra torch --torch-root /path/to/libtorch   # use your own copy

${C_BOLD}Examples:${C_RESET}
  ./NerlnetBuild.sh                         # reuse the last backend choice (default: torch)
  ./NerlnetBuild.sh --infra all -j 8        # libtorch and ONNX Runtime workers
  ./NerlnetBuild.sh --infra onnx            # ONNX Runtime workers only
  ./NerlnetBuild.sh --rebuild --yes         # clean rebuild without prompting
  ./NerlnetBuild.sh --dry-run --infra all   # show environment + commands, change nothing

On macOS install the toolchain with: brew install cmake erlang rebar3 python
EOF
}

# ----------------------------------------------------------------------------
# Argument parsing
# ----------------------------------------------------------------------------
take_optional_bool()
{
    local v
    if [ -n "${1:-}" ] && v="$(nerl_onoff "$1")"; then echo "$v"; return 0; fi
    return 1
}

parse_args()
{
    local v
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            -i|--infra) nerl_need_value "$1" $# "${2:-}"; InfraTarget="$2"; InfraOrigin="command line"; shift ;;
            --infra=*) InfraTarget="${1#*=}"; InfraOrigin="command line" ;;
            -j|--jobs) nerl_need_value "$1" $# "${2:-}"; JobsNum="$2"; shift ;;
            --jobs=*) JobsNum="${1#*=}" ;;
            -j[0-9]*) JobsNum="${1#-j}" ;;
            -w|--wolf)
                if v="$(take_optional_bool "${2:-}")"; then NerlWolf="$v"; shift; else NerlWolf=ON; fi ;;
            --wolf=*) NerlWolf="$(nerl_onoff "${1#*=}")" || nerl_die "invalid value for --wolf: '${1#*=}' (use ON or OFF)" ;;
            --opencv)
                if [ "$(nerl_lower "${2:-}")" = auto ]; then NerlOpenCV=AUTO; shift
                elif v="$(take_optional_bool "${2:-}")"; then NerlOpenCV="$v"; shift
                else NerlOpenCV=ON; fi ;;
            --opencv=*)
                if [ "$(nerl_lower "${1#*=}")" = auto ]; then NerlOpenCV=AUTO
                else NerlOpenCV="$(nerl_onoff "${1#*=}")" || nerl_die "invalid value for --opencv: '${1#*=}' (use on, off or auto)"; fi ;;
            --no-opencv) NerlOpenCV=OFF ;;
            --raspi) NerlRaspi=ON ;;
            --no-raspi) NerlRaspi=OFF ;;
            --build-type) nerl_need_value "$1" $# "${2:-}"; BuildType="$2"; shift ;;
            --build-type=*) BuildType="${1#*=}" ;;
            -g|--debug-build) EnableDebugSymbols=ON ;;
            --no-debug-build) EnableDebugSymbols=OFF ;;
            --torch-root) nerl_need_value "$1" $# "${2:-}"; TorchRootArg="$2"; shift ;;
            --torch-root=*) TorchRootArg="${1#*=}" ;;
            --onnxruntime-root|--onnx-root) nerl_need_value "$1" $# "${2:-}"; OnnxRootArg="$2"; shift ;;
            --onnxruntime-root=*|--onnx-root=*) OnnxRootArg="${1#*=}" ;;
            --no-autogen) RunAutogen=0 ;;
            --build-dir) nerl_need_value "$1" $# "${2:-}"; BUILD_DIR="$2"; shift ;;
            --build-dir=*) BUILD_DIR="${1#*=}" ;;
            -c|--clean) DoClean=1; CleanOnly=1 ;;
            --rebuild) DoClean=1; CleanOnly=0 ;;
            -p|--pull) nerl_need_value "$1" $# "${2:-}"; Branch="$2"; shift ;;
            --pull=*) Branch="${1#*=}" ;;
            -D?*) ExtraCmakeArgs[${#ExtraCmakeArgs[@]}]="$1" ;;
            *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
        esac
        shift
    done

    if ! nerl_is_uint "$JobsNum" || [ "$JobsNum" -lt 1 ]; then
        nerl_die "invalid --jobs value '$JobsNum' (expected a positive integer)"
    fi
    [ -n "$BUILD_DIR" ] || nerl_die "--build-dir needs a directory"
    nerl_set_build_dir "$BUILD_DIR"
    BUILD_DIR="$NERLNET_BUILD_DIR"
    case "$(nerl_lower "$BuildType")" in
        release) BuildType=Release ;;
        debug) BuildType=Debug ;;
        relwithdebinfo) BuildType=RelWithDebInfo ;;
        minsizerel) BuildType=MinSizeRel ;;
        *) nerl_die "invalid --build-type '$BuildType'" "Use one of: Release, RelWithDebInfo, Debug, MinSizeRel" ;;
    esac

    if [ -z "$InfraTarget" ]; then
        InfraTarget="$(nerl_read_build_conf NERLNET_INFRA 2>/dev/null || true)"
        if [ -n "$InfraTarget" ]; then InfraOrigin="build/nerlnet_build.conf"; else InfraTarget="torch"; fi
    fi
    InfraTarget="$(nerl_normalize_infra "$InfraTarget")" || \
        nerl_die "invalid worker backend selection '$InfraTarget'" "Use --infra torch, --infra onnx or --infra all"
    case "$InfraTarget" in
        torch) NerlTorch=ON;  NerlOnnx=OFF; BuildTargets=(nerlnet_torch) ;;
        onnx)  NerlTorch=OFF; NerlOnnx=ON;  BuildTargets=(nerlnet_onnx) ;;
        all)   NerlTorch=ON;  NerlOnnx=ON;  BuildTargets=(nerlnet_torch nerlnet_onnx) ;;
    esac
    # The source NIF and the nerlTensor NIF are needed whatever worker backend is used.
    BuildTargets[${#BuildTargets[@]}]="source_nif"
    BuildTargets[${#BuildTargets[@]}]="nerltensor_nif"
    if [ "$NerlWolf" = ON ]; then BuildTargets[${#BuildTargets[@]}]="nerlnet_wolf"; fi
    if [ "$NerlRaspi" = auto ]; then
        if nerl_is_raspi; then NerlRaspi=ON; else NerlRaspi=OFF; fi
    fi
}

# ----------------------------------------------------------------------------
# Steps
# ----------------------------------------------------------------------------
clean_build()
{
    nerl_step "Clean build artefacts"
    local targets=() d
    for d in build/release build/rebar build/test; do
        if [ -e "$NERLNET_REPO/$d" ]; then targets[${#targets[@]}]="$NERLNET_REPO/$d"; fi
    done
    # A custom --build-dir is removed only when it is a CMake build directory.
    case "$BUILD_DIR" in
        "$NERLNET_REPO/build/release") ;;
        *) if [ -f "$BUILD_DIR/CMakeCache.txt" ]; then targets[${#targets[@]}]="$BUILD_DIR"
           elif [ -e "$BUILD_DIR" ]; then nerl_warn "not removing $BUILD_DIR (no CMakeCache.txt - not a CMake build directory)"; fi ;;
    esac
    if [ ${#targets[@]} -eq 0 ]; then
        nerl_info "Nothing to clean."
        nerl_step_done skipped
        return 0
    fi
    nerl_info "The following directories will be removed:"
    for d in "${targets[@]}"; do nerl_note "$d"; done
    if [ -f "$NERLNET_TORCH_ENV_FILE" ]; then nerl_note "(keeping $NERLNET_TORCH_ENV_FILE)"; fi
    nerl_confirm "Remove these build directories?" || nerl_die "clean aborted" "Use --yes to skip this prompt."
    nerl_run rm -rf "${targets[@]}"
    nerl_step_done ok
}

git_pull()
{
    nerl_step "Update sources from git (branch: $Branch)"
    nerl_require git git git
    local dirty
    dirty="$(git -C "$NERLNET_REPO" status --porcelain --untracked-files=no 2>/dev/null || true)"
    if [ -n "$dirty" ]; then
        nerl_warn "These local changes will be DISCARDED by 'git checkout -f':"
        printf '%s\n' "$dirty" | head -n 20 | while IFS= read -r l; do nerl_note "$l"; done
    else
        nerl_info "Working tree is clean."
    fi
    nerl_confirm "Run 'git checkout -f $Branch' and pull from origin?" || \
        nerl_die "git update aborted" "Use --yes to skip this prompt, or drop --pull."
    nerl_run git -C "$NERLNET_REPO" fetch origin "$Branch"
    nerl_run git -C "$NERLNET_REPO" checkout -f "$Branch"
    nerl_run git -C "$NERLNET_REPO" pull --ff-only origin "$Branch"
    nerl_run git -C "$NERLNET_REPO" submodule update --init --recursive
    nerl_step_done ok
}

preflight()
{
    nerl_step "Preflight checks"
    local problems=0 v

    if ! nerl_have cmake; then
        nerl_error "cmake not found"
        nerl_hint "$(nerl_pkg_hint cmake cmake)"
        problems=$((problems + 1))
    else
        v="$(nerl_cmake_version)"
        if ! nerl_version_ge "$v" "3.16.3"; then
            nerl_error "cmake $v is too old (need >= 3.16.3)"
            nerl_hint "$(nerl_pkg_hint cmake cmake)  or (no root)  ./NerlnetInstall.sh --cmake-binary"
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
        nerl_hint "$(nerl_pkg_hint erlang erlang)  (Linux, no root: ./NerlnetInstall.sh --erlang-from-source)"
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

    # Submodules needed by the selected backends.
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

    nerl_step_done ok
}

configure_torch()
{
    nerl_step "Locate libtorch"
    if [ -n "$TorchRootArg" ]; then
        [ -d "$TorchRootArg" ] || nerl_die "--torch-root '$TorchRootArg' does not exist"
        TORCH_ROOT="$(nerl_realpath "$TorchRootArg")"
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
        nerl_die "libtorch is required for --infra $InfraTarget but none was found." \
            "Install it with one command (no root): ./NerlnetInstall.sh --infra torch" \
            "or reuse pip torch: ./NerlnetInstall.sh --torch-from-pip" \
            "or point to your own copy: --torch-root <dir> (or export TORCH_ROOT / Torch_DIR)" \
            "or build only ONNX Runtime workers: ./NerlnetBuild.sh --infra onnx"
    fi
    if [ -n "${TORCH_ROOT:-}" ] && [ ! -d "$TORCH_ROOT" ]; then
        nerl_die "TORCH_ROOT '$TORCH_ROOT' does not exist" "Re-run ./NerlnetInstall.sh --torch"
    fi
    if [ -n "${TORCH_CMAKE_PREFIX:-}" ] && [ ! -f "$TORCH_CMAKE_PREFIX/TorchConfig.cmake" ]; then
        nerl_die "TorchConfig.cmake not found in $TORCH_CMAKE_PREFIX" \
            "Re-install with ./NerlnetInstall.sh --torch (or pass a valid --torch-root)"
    fi
    nerl_kv "TORCH_ROOT" "${TORCH_ROOT:-<unset>}"
    nerl_kv "Torch_DIR" "${TORCH_CMAKE_PREFIX:-<unset>}"
    if [ -n "${TORCH_VERSION:-}" ]; then nerl_kv "Version" "${TORCH_VERSION}${TORCH_VARIANT:+ ($TORCH_VARIANT)}"; fi
    if [ -n "${TORCH_CXX_FLAGS:-}" ]; then nerl_kv "Torch flags" "$TORCH_CXX_FLAGS"; fi
    nerl_step_done ok
}

configure_onnx()
{
    nerl_step "Locate ONNX Runtime"
    if [ -n "$OnnxRootArg" ]; then
        nerl_onnx_dir_valid "$OnnxRootArg" || nerl_die "--onnxruntime-root '$OnnxRootArg' has no include/onnxruntime_cxx_api.h + lib/libonnxruntime.*"
        ONNXRUNTIME_ROOT="$(nerl_realpath "$OnnxRootArg")"
        nerl_info "Using --onnxruntime-root $ONNXRUNTIME_ROOT"
    elif [ -n "${ONNXRUNTIME_ROOT:-}" ]; then
        nerl_info "Using ONNX Runtime from the environment (ONNXRUNTIME_ROOT=$ONNXRUNTIME_ROOT)"
    elif [ -f "$NERLNET_ONNX_ENV_FILE" ]; then
        # shellcheck disable=SC1090
        . "$NERLNET_ONNX_ENV_FILE"
        nerl_info "Loaded $NERLNET_ONNX_ENV_FILE"
    elif ONNXRUNTIME_ROOT="$(nerl_brew_prefix onnxruntime 2>/dev/null)" && nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
        nerl_info "Using Homebrew's onnxruntime at $ONNXRUNTIME_ROOT (./NerlnetInstall.sh --onnx installs the official build with CoreML)"
    else
        unset ONNXRUNTIME_ROOT
        nerl_die "ONNX Runtime is required for --infra $InfraTarget but none was found." \
            "Install it with one command (no root): ./NerlnetInstall.sh --infra onnx" \
            "or point to your own copy: --onnxruntime-root <dir> (or export ONNXRUNTIME_ROOT)" \
            "or build only libtorch workers: ./NerlnetBuild.sh --infra torch"
    fi
    if ! nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
        nerl_die "ONNXRUNTIME_ROOT '$ONNXRUNTIME_ROOT' has no include/onnxruntime_cxx_api.h + lib/libonnxruntime.*" \
            "Re-run ./NerlnetInstall.sh --onnx (or pass a valid --onnxruntime-root)"
    fi
    export ONNXRUNTIME_ROOT
    nerl_kv "ONNXRUNTIME_ROOT" "$ONNXRUNTIME_ROOT"
    nerl_kv "Version" "$(nerl_onnx_dir_version "$ONNXRUNTIME_ROOT" 2>/dev/null || echo unknown)${ONNXRUNTIME_VARIANT:+ ($ONNXRUNTIME_VARIANT)}"
    if [ "$(nerl_onnx_dir_training "$ONNXRUNTIME_ROOT")" = 1 ]; then
        nerl_kv "Training API" "yes (on-device training of ONNX workers)"
    else
        nerl_kv "Training API" "no (ONNX workers are inference-only; ./NerlnetInstall.sh --onnx --onnx-training on Linux)"
    fi
    nerl_step_done ok
}

run_autogen()
{
    nerl_step "Generate auto-generated headers"
    if [ "$RunAutogen" != 1 ]; then
        nerl_info "--no-autogen: using the headers committed in the repository."
        nerl_step_done skipped
        return 0
    fi
    local py
    if ! py="$(nerl_find_python)"; then
        nerl_warn "python3 not found - using the auto-generated headers committed in the repository"
        nerl_hint "$(nerl_pkg_hint python3 python)"
        nerl_step_done warn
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
    nerl_step_done ok
}

cmake_configure()
{
    nerl_step "Configure CMake ($BuildType)"
    local cmd=(cmake -S "$NERLNET_REPO" -B "$BUILD_DIR"
        "-DCMAKE_BUILD_TYPE=$BuildType"
        "-DNERLONN=OFF"
        "-DNERLTORCH=$NerlTorch"
        "-DNERLONNX=$NerlOnnx"
        "-DNERLWOLF=$NerlWolf"
        "-DNERL_RASPI=$NerlRaspi")
    if [ -n "$NerlOpenCV" ]; then cmd[${#cmd[@]}]="-DNERL_OPENCV=$NerlOpenCV"; fi
    # Always pass the flags: CMake caches CMAKE_<LANG>_FLAGS, so a build after a
    # --debug-build one would otherwise keep -g although --no-debug-build is the default.
    local base_cflags="${CMAKE_C_FLAGS:-${CFLAGS:-}}" base_cxxflags="${CMAKE_CXX_FLAGS:-${CXXFLAGS:-}}"
    if [ "$EnableDebugSymbols" = ON ]; then
        nerl_info "Compiler debug symbols enabled (-g)"
        cmd[${#cmd[@]}]="-DCMAKE_C_FLAGS=${base_cflags:+$base_cflags }-g"
        cmd[${#cmd[@]}]="-DCMAKE_CXX_FLAGS=${base_cxxflags:+$base_cxxflags }-g"
    else
        cmd[${#cmd[@]}]="-DCMAKE_C_FLAGS=$base_cflags"
        cmd[${#cmd[@]}]="-DCMAKE_CXX_FLAGS=$base_cxxflags"
    fi
    if [ "$NerlTorch" = ON ]; then
        if [ -n "${TORCH_ROOT:-}" ]; then cmd[${#cmd[@]}]="-DTORCH_ROOT=$TORCH_ROOT"; fi
        if [ -n "${TORCH_CMAKE_PREFIX:-}" ]; then
            cmd[${#cmd[@]}]="-DTORCH_CMAKE_PREFIX=$TORCH_CMAKE_PREFIX"
            cmd[${#cmd[@]}]="-DTorch_DIR=$TORCH_CMAKE_PREFIX"
        fi
        if [ -n "${TORCH_CXX_FLAGS:-}" ]; then cmd[${#cmd[@]}]="-DTORCH_CXX_FLAGS=$TORCH_CXX_FLAGS"; fi
    fi
    if [ "$NerlOnnx" = ON ]; then
        # without a root the onnxBridge CMake searches build/onnx_env.sh, then the usual prefixes
        if [ -n "$OnnxRootArg" ]; then cmd[${#cmd[@]}]="-DONNXRUNTIME_ROOT=$(nerl_realpath "$OnnxRootArg")"
        elif [ -n "${ONNXRUNTIME_ROOT:-}" ]; then cmd[${#cmd[@]}]="-DONNXRUNTIME_ROOT=$ONNXRUNTIME_ROOT"; fi
    fi
    if [ "$NerlRaspi" = ON ]; then nerl_info "Raspberry Pi tuning enabled (-DNERL_RASPI=ON)"; fi
    if [ ${#ExtraCmakeArgs[@]} -gt 0 ]; then cmd=("${cmd[@]}" "${ExtraCmakeArgs[@]}"); fi
    nerl_on_fail_hint "If CMake failed: inspect the messages above, $BUILD_DIR/CMakeFiles/CMakeConfigureLog.yaml, or try ./NerlnetBuild.sh --rebuild"
    nerl_run "${cmd[@]}"
    nerl_step_done ok
}

cmake_build()
{
    nerl_step "Build: ${BuildTargets[*]} (jobs: $JobsNum)"
    nerl_run cmake --build "$BUILD_DIR" --parallel "$JobsNum" --target "${BuildTargets[@]}"
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        local t lib found
        for t in "${BuildTargets[@]}"; do
            found=""
            for lib in "$BUILD_DIR/lib$t.dylib" "$BUILD_DIR/lib$t.so"; do
                if [ -f "$lib" ]; then found="$lib"; fi
            done
            case "$found" in
                "") nerl_warn "expected library lib$t.so was not found in $BUILD_DIR" ;;
                *.dylib) nerl_warn "$found has a .dylib suffix but Erlang's load_nif expects lib$t.so" ;;
                *) nerl_note "built $(basename "$found") ($(du -h "$found" | awk '{print $1}'))" ;;
            esac
        done
    fi
    nerl_step_done ok
}

save_build_conf()
{
    [ "$NERLNET_DRY_RUN" = 1 ] && return 0
    nerl_write_build_conf NERLNET_INFRA "$InfraTarget"
}

check_rebar3()
{
    nerl_step "Check rebar3 (Erlang build tool)"
    local local_rebar="$NERLNET_REPO/src_erl/rebar3/rebar3"
    if nerl_have rebar3; then
        nerl_info "rebar3 found: $(command -v rebar3)"
        nerl_step_done ok
        return 0
    fi
    if [ ! -x "$local_rebar" ]; then
        if [ ! -x "$NERLNET_REPO/src_erl/rebar3/bootstrap" ]; then
            nerl_warn "rebar3 is not installed and the src_erl/rebar3 submodule is empty"
            nerl_hint "$(nerl_pkg_hint rebar3 rebar3)  or  git submodule update --init src_erl/rebar3"
            nerl_step_done warn
            return 0
        fi
        nerl_info "Bootstrapping rebar3 from src_erl/rebar3"
        nerl_run_in "$NERLNET_REPO/src_erl/rebar3" ./bootstrap
    fi
    nerl_warn "rebar3 is built at $local_rebar but is not in PATH"
    nerl_hint "./NerlnetInstall.sh puts it in $(nerl_prefix)/bin (no root), or: $(nerl_pkg_hint rebar3 rebar3)"
    nerl_step_done warn
}

# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------
main()
{
    parse_args "$@"
    nerl_strict
    NERL_SUMMARY_ON_EXIT=1

    nerl_banner "Nerlnet Build"
    nerl_env_summary --full
    printf '\n%sBuild configuration%s\n' "$C_BOLD" "$C_RESET"
    nerl_kv "Backends" "$InfraTarget  (from $InfraOrigin; NERLTORCH=$NerlTorch NERLONNX=$NerlOnnx)"
    nerl_kv "Targets" "${BuildTargets[*]}"
    nerl_kv "Build type" "$BuildType$( [ "$EnableDebugSymbols" = ON ] && printf ' + -g')"
    nerl_kv "Jobs" "$JobsNum"
    nerl_kv "Wolfram" "$NerlWolf"
    nerl_kv "Raspberry Pi" "$NerlRaspi"
    if [ -n "$NerlOpenCV" ]; then nerl_kv "OpenCV" "$NerlOpenCV"; fi
    nerl_kv "Build dir" "$BUILD_DIR"
    if [ ${#ExtraCmakeArgs[@]} -gt 0 ]; then nerl_kv "Extra CMake" "${ExtraCmakeArgs[*]}"; fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_warn "dry-run: commands are printed, not executed"; fi

    if [ -n "$Branch" ]; then git_pull; fi
    if [ "$DoClean" = 1 ]; then
        clean_build
        if [ "$CleanOnly" = 1 ]; then
            nerl_info "Clean finished. Run ./NerlnetBuild.sh to build again."
            return 0
        fi
    fi

    preflight
    if [ "$NerlTorch" = ON ]; then configure_torch; fi
    if [ "$NerlOnnx" = ON ]; then configure_onnx; fi
    run_autogen
    cmake_configure
    cmake_build
    save_build_conf
    check_rebar3
    if [ ! -d "$INPUT_DATA_DIR" ]; then
        nerl_run mkdir -p "$INPUT_DATA_DIR"
        if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_info "Created $INPUT_DATA_DIR - put your input data there."; fi
    fi

    nerl_step_done ok
    nerl_print_summary "Build summary"
    NERL_SUMMARY_ON_EXIT=0
    printf '\n'
    nerl_ok "${C_BOLD}Nerlnet build completed${C_RESET} (backends: $InfraTarget)"
    printf '%sNext steps:%s\n' "$C_BOLD" "$C_RESET"
    local bd_arg=""
    if [ "$BUILD_DIR" != "$NERLNET_REPO/build/release" ]; then bd_arg=" --build-dir $(nerl_quote_cmd "$BUILD_DIR")"; fi
    if [ "$NerlTorch" = ON ]; then printf '  -  ./tests/NerlnetNIFTorchTest.sh%s      # sanity-check the libtorch NIF\n' "$bd_arg"; fi
    if [ "$NerlOnnx" = ON ]; then
        printf '  -  cmake --build %s --target onnx_bridge_tests && %s/src_cpp/onnxBridge/onnx_bridge_tests\n' "$(nerl_quote_cmd "$BUILD_DIR")" "$(nerl_quote_cmd "$BUILD_DIR")"
    fi
    printf '  -  ./NerlnetRun.sh%s                     # start Nerlnet on this device\n' "$bd_arg"
    printf '  -  ./NerlnetJupyterLaunch.sh           # control experiments from Jupyter\n'
    printf '  -  ./NerlDesigner.sh                   # design workers, clusters and experiments\n'
}

main "$@"
