#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetInstall.sh - guided per-user installation and build of Nerlnet on
# Linux and macOS. Nerlnet itself never needs root: everything goes under your
# prefix (default ~/.local) and ~/.nerlnet. Missing system packages come from
# Homebrew on macOS; on Debian/Ubuntu the installer shows the exact
# `sudo apt-get ...` command and runs it only after you confirm in a terminal
# (otherwise it prints it and exits with code 2).
#
#   ./NerlnetInstall.sh [COMMAND] [OPTIONS]
#   (same as: nerlnet install|build|uninstall|doctor|status|upgrade|prune|env|migrate)
#
# Run ./NerlnetInstall.sh --help for usage.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLNET INSTALL"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=scripts/lib/onnx.sh
. "$NERLNET_REPO/scripts/lib/onnx.sh"
# shellcheck source=scripts/lib/build.sh
. "$NERLNET_REPO/scripts/lib/build.sh"
# shellcheck source=scripts/lib/hwdetect.sh
. "$NERLNET_REPO/scripts/lib/hwdetect.sh"

# ----------------------------------------------------------------------------
# Defaults
# ----------------------------------------------------------------------------
NERLNET_VERSION_STR="$(nerl_checkout_version 2>/dev/null || echo unknown)"
OTP_VERSION="${NERLNET_OTP_VERSION:-28.0}"
CMAKE_BIN_VERSION="${NERLNET_CMAKE_VERSION:-3.31.6}"
REBAR3_VERSION="${NERLNET_REBAR3_VERSION:-3.24.0}"
RC_MARKER="nerlnet"

Command="install"
CommandArgs=()            # remaining args for doctor / passthrough
BuildArgs=()              # arguments of the build command
Deprecations=()
PrefixArg=""
Infra=""
InfraOrigin=""
SystemDeps="check"        # check | print | install | skip
ErlangFromSource=0
CmakeBinary=0
JobsNum="$(nerl_default_jobs)"
JobsGiven=0
AllowRoot=0
Force=0
ModifyPath=""             # ask | yes | no (empty: ask on a terminal, else no)
DoPython=1
PythonGiven=0
VenvArg=""
PythonExe=""
Extras=""
Apps="auto"               # auto | 1 | 0
Desktop=""                # empty: on with --apps
DoBuild=1
BuildDirArg=""            # --build-dir for the build step
TorchRequested=0
TorchVariant="auto"
TorchVersion=""
TorchRoot=""
TorchDirArg=""
TorchFromPip=0
TorchForce=0
TorchSelftest=1
TORCH_SUMMARY=""
TORCH_FINAL_ROOT=""
OnnxRequested=0
OnnxVariant="auto"
OnnxVersion=""
OnnxRoot=""
OnnxDirArg=""
OnnxFromBrew=0
OnnxTraining=0
OnnxForce=0
OnnxSelftest=1
ONNX_SUMMARY=""
ONNX_FINAL_ROOT=""
# uninstall
UninstallComponents=""
KeepDeps=0
KeepVenv=0
Purge=0
PurgeBuild=0
# prune
PruneRustTarget=0
PruneUnusedDeps=0
PruneDownloads=0
# upgrade / env / doctor
UpgradeTo=""
EnvShell=""
PrintDetection=0
STEP_CHANGED=0
PATH_CHANGED=0
LOCK_DIR=""

usage()
{
    cat <<EOF
${C_BOLD}NerlnetInstall.sh${C_RESET} $NERLNET_VERSION_STR - install and build Nerlnet for your user on Linux or macOS.
Nerlnet goes under the prefix (default ~/.local) and ~/.nerlnet; it never needs root.

${C_BOLD}Usage:${C_RESET} ./NerlnetInstall.sh [COMMAND] [OPTIONS]     (or: nerlnet COMMAND [OPTIONS])
One line, from nothing (macOS, Debian, Ubuntu):
  curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash

${C_BOLD}Commands:${C_RESET}
  install                  Install or update (default; safe to re-run, unchanged steps are skipped).
                           In a terminal it detects your hardware, recommends libtorch / ONNX Runtime
                           builds and asks a few questions; --yes accepts the recommendations.
  build [OPTIONS]          Build the native libraries (same as 'nerlnet build'; 'build --help')
  uninstall                Remove what the installer created (see the uninstall options)
  doctor [--deep] [--json] Check the installation; every problem comes with a fix command
  status                   Show what is installed and where
  upgrade [--to REF]       git fetch + fast-forward (or checkout REF), then re-run install
  prune                    Show/free disk space: --unused-deps, --rust-target, --downloads
  env [--shell SHELL]      Print the PATH setup for bash|zsh|fish: eval "\$(nerlnet env)"
  migrate                  Remove the pre-1.7 /usr/local/lib/nerlnet-lib link (prints the
                           command when it is not yours to remove)
  help                     Show this help

${C_BOLD}Install options:${C_RESET}
  --prefix DIR             Install prefix (env NERLNET_PREFIX; default ~/.local)
  -i, --infra torch|onnx|all   Worker backends (default: previous choice; the guided menu on a terminal;
                           the recommendation with --yes; else torch)
  -t, --torch [auto|cpu|cuXXX|mps]  libtorch build (auto: CUDA if an NVIDIA driver is found, MPS on Apple Silicon)
      --torch-version V    libtorch version (default $(nerl_torch_default_version))
      --torch-root DIR     Use an existing libtorch (adopted as external, never deleted)
      --torch-from-pip     Use the torch of the active venv / python3
      --torch-force        Re-download / re-configure libtorch   --torch-no-selftest
  -o, --onnx [auto|cpu|coreml|cuda|cuda12|cuda13]  ONNX Runtime build
      --onnx-version V     ONNX Runtime version (default $(nerl_onnx_default_version))
      --onnx-training      Build with the Training API (Linux; onnxruntime-training $NERLNET_ONNX_TRAINING_VERSION)
      --onnx-root DIR      Use an existing ONNX Runtime (external)   --onnx-from-brew (macOS)
      --onnx-force         Re-download / re-configure ONNX Runtime  --onnx-no-selftest
  --python | --no-python   Create the Python environment (default: yes)
  --venv DIR               Python venv (default <prefix>/lib/nerlnet/venv)   --python-exe EXE
  --extras LIST            Python extras: jupyter,torch,onnx,dev (default follows --infra)
  --apps | --no-apps       Build NerlDesigner/NerlWorld (default: when cargo is found)
  --desktop | --no-desktop Desktop entries / ~/Applications apps (default: with --apps)
  --build | --no-build     Build the native libraries at the end (default: yes)
  --build-dir DIR          CMake build directory of that build (default: \$NERLNET_BUILD_DIR or build/release)
  --system-deps MODE       check (default: on a terminal, offers to install missing packages - Homebrew
                           on macOS, confirmed 'sudo apt-get' on Debian/Ubuntu - else prints the command
                           and exits 2) | print (print the package command and exit) |
                           install (Homebrew; apt-get through sudo in a terminal; root in a container) | skip
  --no-system-deps         Same as --system-deps skip
  --erlang-from-source[=V] Linux: build Erlang/OTP V (default $OTP_VERSION) into <prefix>/lib/nerlnet/tools
  --cmake-binary[=V]       Install the official CMake V (default $CMAKE_BIN_VERSION) into <prefix>/lib/nerlnet/tools
  --modify-path ask|yes|no Add <prefix>/bin to PATH in your shell rc file (default: ask on a terminal)
  --require-checksums      Refuse archives without a known SHA-256
  --offline                No network: use the download cache only
  --keep-downloads         Keep downloaded archives in the cache
  --force                  Replace files not written by the installer / modified by hand
  -j, --jobs N             Parallel jobs for builds (default $JobsNum)
  --allow-root             Allow running as root outside a container (not recommended)
  --print-detection        Print the hardware detection and the recommendation, then exit

${C_BOLD}Uninstall options:${C_RESET}
  --component LIST         Only torch,onnx,python,apps,desktop,tools,path,core
  --keep-deps              Keep libtorch / ONNX Runtime / toolchain    --keep-venv   Keep the venv
  --purge                  Also delete ~/.nerlnet (settings, json), state and cache (asks first)
  --purge-build            Also delete this checkout's build/ directory
  --force                  Also remove files modified after installation

${C_BOLD}Prune options:${C_RESET} --unused-deps  --rust-target  --downloads

$NERL_COMMON_FLAGS_HELP

${C_BOLD}Exit codes:${C_RESET} 0 ok, 1 error, 2 required system packages missing (command printed), 3 doctor found problems

${C_BOLD}Examples:${C_RESET}
  ./NerlnetInstall.sh                                  # guided install (detects the hardware, asks)
  ./NerlnetInstall.sh --yes                            # recommended setup for this machine, no questions
  ./NerlnetInstall.sh --infra all --yes                # libtorch + ONNX Runtime, no questions
  ./NerlnetInstall.sh build --infra all -j 8           # rebuild the native libraries
  ./NerlnetInstall.sh --system-deps print              # the one command that installs system packages
  ./NerlnetInstall.sh --torch-root ~/libtorch --no-apps
  nerlnet doctor ; nerlnet status ; nerlnet uninstall

Deprecated (still accepted for one release): --deps, -e/--erlang, -c/--cmake, -a/--all, --torch-dir,
--onnx-dir, --torch-uninstall, --onnx-uninstall, --no-link.
EOF
}

# ----------------------------------------------------------------------------
# Argument parsing
# ----------------------------------------------------------------------------
is_onnx_variant() { case "$1" in auto|cpu|coreml|cuda|cuda12|cuda13) return 0 ;; *) return 1 ;; esac; }
is_torch_variant() { case "$1" in auto|cpu|mps|cu[0-9]*) return 0 ;; *) return 1 ;; esac; }
deprecated() { Deprecations[${#Deprecations[@]}]="$1"; }

parse_args()
{
    if [ $# -gt 0 ]; then
        case "$1" in
            install|uninstall|doctor|status|upgrade|prune|env|migrate) Command="$1"; shift ;;
            build) Command="build"; shift; BuildArgs=("$@"); return 0 ;;
            help) usage; exit 0 ;;
        esac
    fi
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            --prefix) nerl_need_value "$1" $# "${2:-}"; PrefixArg="$2"; shift ;;
            --prefix=*) PrefixArg="${1#*=}" ;;
            -i|--infra) nerl_need_value "$1" $# "${2:-}"; Infra="$2"; InfraOrigin="command line"; shift ;;
            --infra=*) Infra="${1#*=}"; InfraOrigin="command line" ;;
            -t|--torch)
                TorchRequested=1
                if [ -n "${2:-}" ] && is_torch_variant "$2"; then TorchVariant="$2"; shift; fi ;;
            --torch=*) TorchRequested=1; TorchVariant="${1#*=}"
                is_torch_variant "$TorchVariant" || nerl_die "invalid --torch variant '$TorchVariant'" "Use auto, cpu, mps or cuXXX (e.g. cu121, cu124)" ;;
            --torch-version) nerl_need_value "$1" $# "${2:-}"; TorchVersion="$2"; TorchRequested=1; shift ;;
            --torch-version=*) TorchVersion="${1#*=}"; TorchRequested=1 ;;
            --torch-root) nerl_need_value "$1" $# "${2:-}"; TorchRoot="$2"; TorchRequested=1; shift ;;
            --torch-root=*) TorchRoot="${1#*=}"; TorchRequested=1 ;;
            --torch-dir) nerl_need_value "$1" $# "${2:-}"; TorchDirArg="$2"; TorchRequested=1; shift
                deprecated "--torch-dir is deprecated: use --torch-root DIR for an existing libtorch (downloads go to <prefix>/lib/nerlnet/libtorch)" ;;
            --torch-dir=*) TorchDirArg="${1#*=}"; TorchRequested=1
                deprecated "--torch-dir is deprecated: use --torch-root DIR for an existing libtorch" ;;
            --torch-from-pip) TorchFromPip=1; TorchRequested=1 ;;
            --torch-force) TorchForce=1; TorchRequested=1 ;;
            --torch-no-selftest) TorchSelftest=0 ;;
            --torch-uninstall) Command="uninstall"; UninstallComponents="${UninstallComponents:+$UninstallComponents,}torch"
                deprecated "--torch-uninstall is deprecated: use 'uninstall --component torch'" ;;
            -o|--onnx)
                OnnxRequested=1
                if [ -n "${2:-}" ] && is_onnx_variant "$2"; then OnnxVariant="$2"; shift; fi ;;
            --onnx=*) OnnxRequested=1; OnnxVariant="${1#*=}"
                is_onnx_variant "$OnnxVariant" || nerl_die "invalid --onnx variant '$OnnxVariant'" "Use auto, cpu, coreml, cuda, cuda12 or cuda13" ;;
            --onnx-version) nerl_need_value "$1" $# "${2:-}"; OnnxVersion="$2"; OnnxRequested=1; shift ;;
            --onnx-version=*) OnnxVersion="${1#*=}"; OnnxRequested=1 ;;
            --onnx-root) nerl_need_value "$1" $# "${2:-}"; OnnxRoot="$2"; OnnxRequested=1; shift ;;
            --onnx-root=*) OnnxRoot="${1#*=}"; OnnxRequested=1 ;;
            --onnx-dir) nerl_need_value "$1" $# "${2:-}"; OnnxDirArg="$2"; OnnxRequested=1; shift
                deprecated "--onnx-dir is deprecated: use --onnx-root DIR for an existing ONNX Runtime" ;;
            --onnx-dir=*) OnnxDirArg="${1#*=}"; OnnxRequested=1
                deprecated "--onnx-dir is deprecated: use --onnx-root DIR for an existing ONNX Runtime" ;;
            --onnx-training) OnnxTraining=1; OnnxRequested=1 ;;
            --onnx-from-brew) OnnxFromBrew=1; OnnxRequested=1 ;;
            --onnx-force) OnnxForce=1; OnnxRequested=1 ;;
            --onnx-no-selftest) OnnxSelftest=0 ;;
            --onnx-uninstall) Command="uninstall"; UninstallComponents="${UninstallComponents:+$UninstallComponents,}onnx"
                deprecated "--onnx-uninstall is deprecated: use 'uninstall --component onnx'" ;;
            --python) DoPython=1; PythonGiven=1 ;;
            --no-python) DoPython=0; PythonGiven=1 ;;
            --venv) nerl_need_value "$1" $# "${2:-}"; VenvArg="$2"; shift ;;
            --venv=*) VenvArg="${1#*=}" ;;
            --python-exe) nerl_need_value "$1" $# "${2:-}"; PythonExe="$2"; shift ;;
            --python-exe=*) PythonExe="${1#*=}" ;;
            --extras) nerl_need_value "$1" $# "${2:-}"; Extras="$2"; shift ;;
            --extras=*) Extras="${1#*=}" ;;
            --apps) Apps=1 ;;
            --no-apps) Apps=0 ;;
            --desktop) Desktop=1 ;;
            --no-desktop) Desktop=0 ;;
            --build) DoBuild=1 ;;
            --no-build) DoBuild=0 ;;
            --build-dir) nerl_need_value "$1" $# "${2:-}"; BuildDirArg="$2"; shift ;;
            --build-dir=*) BuildDirArg="${1#*=}" ;;
            --system-deps) nerl_need_value "$1" $# "${2:-}"; SystemDeps="$2"; shift ;;
            --system-deps=*) SystemDeps="${1#*=}" ;;
            --no-system-deps) SystemDeps="skip" ;;
            -d|--deps) SystemDeps="install"; deprecated "$1 is deprecated: use --system-deps install" ;;
            --erlang-from-source) ErlangFromSource=1 ;;
            --erlang-from-source=*) ErlangFromSource=1; OTP_VERSION="${1#*=}" ;;
            -e|--erlang) ErlangFromSource=1; deprecated "$1 is deprecated: use --erlang-from-source" ;;
            --cmake-binary) CmakeBinary=1 ;;
            --cmake-binary=*) CmakeBinary=1; CMAKE_BIN_VERSION="${1#*=}" ;;
            -c|--cmake) CmakeBinary=1; deprecated "$1 is deprecated: use --cmake-binary" ;;
            -a|--all) ErlangFromSource=1; CmakeBinary=1; deprecated "$1 is deprecated: use --erlang-from-source --cmake-binary" ;;
            --no-link) deprecated "--no-link is deprecated and ignored: Nerlnet no longer creates /usr/local/lib/nerlnet-lib" ;;
            --modify-path) nerl_need_value "$1" $# "${2:-}"; ModifyPath="$2"; shift ;;
            --modify-path=*) ModifyPath="${1#*=}" ;;
            --require-checksums) NERLNET_REQUIRE_CHECKSUMS=1 ;;
            --offline) NERLNET_OFFLINE=1 ;;
            --keep-downloads) NERLNET_KEEP_DOWNLOADS=1 ;;
            --force) Force=1 ;;
            -j|--jobs) nerl_need_value "$1" $# "${2:-}"; JobsNum="$2"; JobsGiven=1; shift ;;
            --jobs=*) JobsNum="${1#*=}"; JobsGiven=1 ;;
            --allow-root) AllowRoot=1 ;;
            --print-detection) PrintDetection=1 ;;
            --component) nerl_need_value "$1" $# "${2:-}"; UninstallComponents="${UninstallComponents:+$UninstallComponents,}$2"; shift ;;
            --component=*) UninstallComponents="${UninstallComponents:+$UninstallComponents,}${1#*=}" ;;
            --keep-deps) KeepDeps=1 ;;
            --keep-venv) KeepVenv=1 ;;
            --purge) Purge=1 ;;
            --purge-build) PurgeBuild=1 ;;
            --rust-target) PruneRustTarget=1 ;;
            --unused-deps) PruneUnusedDeps=1 ;;
            --downloads) PruneDownloads=1 ;;
            --to) nerl_need_value "$1" $# "${2:-}"; UpgradeTo="$2"; shift ;;
            --to=*) UpgradeTo="${1#*=}" ;;
            --shell) nerl_need_value "$1" $# "${2:-}"; EnvShell="$2"; shift ;;
            --shell=*) EnvShell="${1#*=}" ;;
            --deep|--json) CommandArgs[${#CommandArgs[@]}]="$1" ;;
            *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
        esac
        shift
    done
    export NERLNET_REQUIRE_CHECKSUMS NERLNET_OFFLINE
    if [ "${NERLNET_KEEP_DOWNLOADS:-0}" = 1 ]; then export NERLNET_KEEP_DOWNLOADS; fi

    if ! nerl_is_uint "$JobsNum" || [ "$JobsNum" -lt 1 ]; then nerl_die "invalid --jobs value '$JobsNum'"; fi
    case "$SystemDeps" in check|print|install|skip) ;; *) nerl_die "invalid --system-deps '$SystemDeps'" "Use check, print, install or skip" ;; esac
    case "$ModifyPath" in ""|ask|yes|no) ;; *) nerl_die "invalid --modify-path '$ModifyPath'" "Use ask, yes or no" ;; esac
    if [ -n "$TorchVersion" ] && ! grep -Eq '^[0-9]+\.[0-9]+(\.[0-9]+)?$' <<< "$TorchVersion"; then
        nerl_die "invalid --torch-version '$TorchVersion' (expected x.y.z, e.g. 2.5.1)"
    fi
    if [ -n "$OnnxVersion" ] && ! grep -Eq '^[0-9]+\.[0-9]+\.[0-9]+$' <<< "$OnnxVersion"; then
        nerl_die "invalid --onnx-version '$OnnxVersion' (expected x.y.z, e.g. $(nerl_onnx_default_version))"
    fi
    if [ -n "$Infra" ]; then
        Infra="$(nerl_normalize_infra "$Infra")" || nerl_die "invalid --infra value" "Use torch, onnx or all"
    fi
    if [ -n "$Extras" ]; then
        local e
        for e in $(printf '%s' "$Extras" | tr ',' ' '); do
            case "$e" in jupyter|torch|onnx|dev) ;; *) nerl_die "invalid --extras entry '$e'" "Use a comma separated list of jupyter, torch, onnx, dev" ;; esac
        done
    fi
    if [ -n "$UninstallComponents" ]; then
        local c
        for c in $(printf '%s' "$UninstallComponents" | tr ',' ' '); do
            case "$c" in torch|onnx|python|apps|desktop|tools|path|core) ;; *) nerl_die "invalid --component '$c'" "Use torch, onnx, python, apps, desktop, tools, path or core" ;; esac
        done
    fi

    # Resolve the prefix once; every helper (nerl_prefix, child scripts) sees it.
    if [ -n "$PrefixArg" ]; then
        NERLNET_PREFIX="$(nerl_abspath "$PrefixArg")"
        export NERLNET_PREFIX
    fi
    if [ -n "$BuildDirArg" ]; then
        BuildDirArg="$(nerl_abspath "$BuildDirArg")"
        NERLNET_BUILD_DIR="$BuildDirArg"; export NERLNET_BUILD_DIR
        NERLNET_RELEASE_DIR="$BuildDirArg"
    fi
    if [ -n "$PythonExe" ]; then
        nerl_have "$PythonExe" || [ -x "$PythonExe" ] || nerl_die "--python-exe '$PythonExe' not found"
        NERLNET_PYTHON="$PythonExe"; export NERLNET_PYTHON
    fi
}

print_deprecations()
{
    local d
    for d in ${Deprecations[@]+"${Deprecations[@]}"}; do nerl_warn "$d"; done
}

# ----------------------------------------------------------------------------
# Safety: root guard, lock, disk space
# ----------------------------------------------------------------------------
guard_root()
{
    if [ "$AllowRoot" = 1 ] || nerl_in_docker; then return 0; fi
    if [ -n "${SUDO_USER:-}" ] || [ "$(id -u)" -eq 0 ]; then
        nerl_die "do not run the Nerlnet installer as root or through sudo" \
            "Nerlnet installs into your home directory (default ~/.local and ~/.nerlnet) and never needs root." \
            "Run it as your own user: ./NerlnetInstall.sh $Command" \
            "System packages: './NerlnetInstall.sh --system-deps print' prints the one command that needs root." \
            "Inside a container, or if you really mean it: add --allow-root"
    fi
}

release_lock()
{
    if [ -n "$LOCK_DIR" ] && [ -d "$LOCK_DIR" ]; then rm -rf "$LOCK_DIR"; fi
    LOCK_DIR=""
}

# Take P/share/nerlnet/.lock (mkdir is atomic). Stale locks of dead processes are taken over.
acquire_lock()
{
    [ "$NERLNET_DRY_RUN" = 1 ] && return 0
    local data lock pid
    data="$(nerl_datadir)"
    nerl_mkdir_tracked "$data" core container
    lock="$data/.lock"
    if ! mkdir "$lock" 2>/dev/null; then
        pid="$(cat "$lock/pid" 2>/dev/null || true)"
        if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
            nerl_die "another Nerlnet installer is running (pid $pid)" \
                "Wait for it to finish. If it is not running, remove $lock"
        fi
        nerl_warn "removing a stale installer lock (pid ${pid:-unknown})"
        rm -rf "$lock"
        mkdir "$lock" || nerl_die "cannot create the lock $lock"
    fi
    printf '%s\n' "$$" > "$lock/pid"
    LOCK_DIR="$lock"
    nerl_on_exit release_lock
}

# Free KB on the filesystem holding PATH (nearest existing ancestor).
free_kb()
{
    local d="$1"
    while [ ! -d "$d" ] && [ "$d" != "/" ]; do d="$(dirname "$d")"; done
    df -Pk "$d" 2>/dev/null | awk 'NR == 2 { print $4 }'
}

fmt_mb() { awk -v k="$1" 'BEGIN { if (k >= 1048576) printf "%.1f GB", k / 1048576; else printf "%d MB", k / 1024 }'; }

dir_kb() { du -sk "$1" 2>/dev/null | awk '{ print $1 }'; }

# ----------------------------------------------------------------------------
# Generated files (wrappers, env files): idempotent, manifest-tracked
# ----------------------------------------------------------------------------
squote() { printf "'%s'" "$(printf '%s' "$1" | sed "s/'/'\\\\''/g")"; }

# write_generated DEST MODE COMPONENT GENERATOR [ARGS...]
# Writes the generator's output to DEST atomically. Unchanged content keeps the
# file (and its mtime). Files not written by us, or edited by hand, are kept
# unless --force.
write_generated()
{
    local dest="$1" mode="$2" comp="$3" gen="$4"; shift 4
    local tmp recorded cur
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        if [ -f "$dest" ] && [ "$("$gen" "$@")" = "$(cat "$dest")" ]; then
            nerl_note "unchanged: $dest"
        else
            nerl_info "[dry-run] would write $dest"
        fi
        return 0
    fi
    if [ -e "$dest" ] || [ -L "$dest" ]; then
        recorded="$(nerl_manifest_meta "$dest" 2>/dev/null || true)"
        if [ -z "$recorded" ] && [ "$Force" != 1 ]; then
            if [ -f "$dest" ] && [ "$("$gen" "$@")" = "$(cat "$dest")" ]; then
                nerl_manifest_add_file "$dest" "$comp"
                nerl_note "unchanged: $dest"
                return 0
            fi
            nerl_warn "kept $dest: it exists and was not written by the Nerlnet installer (use --force to replace it)"
            STEP_WARN=1
            return 0
        fi
        if [ -n "$recorded" ] && [ "$recorded" != "-" ] && [ "$Force" != 1 ] && [ -f "$dest" ]; then
            cur="$(nerl_sha256 "$dest")"
            if [ "$cur" != "$recorded" ]; then
                nerl_warn "kept $dest: it was modified by hand (use --force to replace it)"
                STEP_WARN=1
                return 0
            fi
        fi
    fi
    nerl_mkdir_tracked "$(dirname "$dest")" "$comp" container
    tmp="$(mktemp "$(dirname "$dest")/.nerlnet-gen.XXXXXX")"
    "$gen" "$@" > "$tmp"
    chmod "$mode" "$tmp"
    if [ -f "$dest" ] && [ ! -L "$dest" ] && cmp -s "$tmp" "$dest"; then
        rm -f "$tmp"
        if [ "$(nerl_stat_mode "$dest")" != "$mode" ]; then chmod "$mode" "$dest"; fi
        nerl_manifest_add_file "$dest" "$comp"
        nerl_note "unchanged: $dest"
        return 0
    fi
    local verb="created"
    [ -e "$dest" ] && verb="updated"
    rm -f "$dest" 2>/dev/null || true
    mv -f "$tmp" "$dest"
    nerl_manifest_add_file "$dest" "$comp"
    STEP_CHANGED=1
    nerl_ok "$verb $dest"
}

gen_wrapper_nerlnet()
{
    local home="$1"
    cat <<EOF
#!/bin/sh
# nerlnet - command wrapper generated by NerlnetInstall.sh (re-run the installer to update it).
NERLNET_HOME=$(squote "$home")
if [ ! -x "\$NERLNET_HOME/bin/nerlnet" ]; then
    echo "nerlnet: the Nerlnet checkout was not found at \$NERLNET_HOME (moved or deleted?)." >&2
    echo "nerlnet: run ./NerlnetInstall.sh from the checkout's current location to update this command." >&2
    exit 1
fi
exec "\$NERLNET_HOME/bin/nerlnet" "\$@"
EOF
}

# gen_wrapper_app HOME LIBDIR BIN SCRIPT
gen_wrapper_app()
{
    local home="$1" libdir="$2" bin="$3" script="$4"
    cat <<EOF
#!/bin/sh
# $bin - application wrapper generated by NerlnetInstall.sh (re-run the installer to update it).
NERLNET_HOME=$(squote "$home")
if [ ! -d "\$NERLNET_HOME" ]; then
    echo "$bin: the Nerlnet checkout was not found at \$NERLNET_HOME (moved or deleted?)." >&2
    echo "$bin: run ./NerlnetInstall.sh from the checkout's current location to update this command." >&2
    exit 1
fi
NERLNET_PATH="\$NERLNET_HOME"
export NERLNET_HOME NERLNET_PATH
for _bin in $(squote "$libdir/apps/$bin") "\$NERLNET_HOME/src_rs/target/release/$bin"; do
    if [ -x "\$_bin" ]; then exec "\$_bin" "\$@"; fi
done
exec "\$NERLNET_HOME/$script" "\$@"
EOF
}

gen_env_sh()
{
    local prefix="$1"
    cat <<EOF
# Nerlnet environment (POSIX shells) - generated by NerlnetInstall.sh.
# Source it:  . $(squote "$prefix/share/nerlnet/nerlnet-env.sh")
case ":\${PATH:-}:" in
    *:$(squote "$prefix/bin"):*) ;;
    *) PATH=$(squote "$prefix/bin")"\${PATH:+:\$PATH}"; export PATH ;;
esac
NERLNET_PREFIX=$(squote "$prefix")
export NERLNET_PREFIX
EOF
}

gen_env_fish()
{
    local prefix="$1"
    cat <<EOF
# Nerlnet environment (fish) - generated by NerlnetInstall.sh.
# Source it:  source $(squote "$prefix/share/nerlnet/nerlnet-env.fish")
if not contains -- $(squote "$prefix/bin") \$PATH
    set -gx PATH $(squote "$prefix/bin") \$PATH
end
set -gx NERLNET_PREFIX $(squote "$prefix")
EOF
}

# ----------------------------------------------------------------------------
# Legacy (/usr/local/lib/nerlnet-lib) detection and migration
# ----------------------------------------------------------------------------
LEGACY_ITEMS=""

legacy_rebar3_is_ours()
{
    local t
    [ -L "$NERLNET_LEGACY_REBAR3" ] || return 1
    t="$(readlink "$NERLNET_LEGACY_REBAR3")"
    case "$t" in */src_erl/rebar3/rebar3) return 0 ;; esac
    return 1
}

# Sets LEGACY_ITEMS (space separated: link log dir rebar3). Returns 1 when nothing is found.
legacy_scan()
{
    LEGACY_ITEMS=""
    if [ -L "$NERLNET_LEGACY_LINK" ] || [ -e "$NERLNET_LEGACY_LINK" ]; then LEGACY_ITEMS="$LEGACY_ITEMS link"; fi
    if [ -d "$NERLNET_LEGACY_LOG_DIR" ]; then LEGACY_ITEMS="$LEGACY_ITEMS log"; fi
    if [ -d "$NERLNET_LEGACY_LIB_DIR" ]; then LEGACY_ITEMS="$LEGACY_ITEMS dir"; fi
    if legacy_rebar3_is_ours; then LEGACY_ITEMS="$LEGACY_ITEMS rebar3"; fi
    [ -n "$LEGACY_ITEMS" ]
}

legacy_describe()
{
    local t
    case " $LEGACY_ITEMS " in *" link "*)
        if [ -L "$NERLNET_LEGACY_LINK" ]; then t="$(readlink "$NERLNET_LEGACY_LINK")"; nerl_kv "old link" "$NERLNET_LEGACY_LINK -> $t"
        else nerl_kv "old link" "$NERLNET_LEGACY_LINK (a real directory, not a link)"; fi ;;
    esac
    case " $LEGACY_ITEMS " in *" log "*) nerl_kv "old log dir" "$NERLNET_LEGACY_LOG_DIR" ;; esac
    case " $LEGACY_ITEMS " in *" rebar3 "*) nerl_kv "old rebar3" "$NERLNET_LEGACY_REBAR3 -> $(readlink "$NERLNET_LEGACY_REBAR3")" ;; esac
}

# Remove what we may remove without root; print the exact command for the rest.
# Returns 0 when nothing is left, 1 otherwise.
legacy_migrate()
{
    local interactive_ok=0 parts="" left=0
    legacy_scan || { nerl_ok "no pre-1.7 installation found ($NERLNET_LEGACY_LIB_DIR)"; return 0; }
    nerl_info "Found leftovers of the pre-1.7 installation (Nerlnet no longer uses them):"
    legacy_describe
    if [ "$NERLNET_ASSUME_YES" = 1 ] || [ "$NERLNET_DRY_RUN" = 1 ]; then interactive_ok=1
    elif [ -t 0 ] && nerl_confirm "Remove them now (only what you can remove without root)?" y; then interactive_ok=1; fi

    # The link: a symlink can be removed when its directory is writable.
    case " $LEGACY_ITEMS " in *" link "*)
        if [ -L "$NERLNET_LEGACY_LINK" ]; then
            if [ "$interactive_ok" = 1 ] && [ -w "$NERLNET_LEGACY_LIB_DIR" ]; then
                nerl_run rm -f "$NERLNET_LEGACY_LINK" && STEP_CHANGED=1
            else
                parts="${parts:+$parts && }sudo rm -f $NERLNET_LEGACY_LINK"
            fi
        else
            nerl_warn "$NERLNET_LEGACY_LINK is a real directory - not touched; move it away yourself if it is not needed"
            left=1
        fi ;;
    esac
    case " $LEGACY_ITEMS " in *" log "*)
        if [ "$interactive_ok" = 1 ] && [ -w "$NERLNET_LEGACY_LIB_DIR" ] && [ -w "$NERLNET_LEGACY_LOG_DIR" ] \
            && [ -z "$(find "$NERLNET_LEGACY_LOG_DIR" ! -user "$(id -u)" 2>/dev/null | head -n 1)" ]; then
            nerl_run rm -rf "$NERLNET_LEGACY_LOG_DIR" && STEP_CHANGED=1
        else
            parts="${parts:+$parts && }sudo rm -rf $NERLNET_LEGACY_LOG_DIR"
        fi ;;
    esac
    case " $LEGACY_ITEMS " in *" dir "*)
        if [ "$NERLNET_DRY_RUN" = 1 ]; then
            if [ -w "$(dirname "$NERLNET_LEGACY_LIB_DIR")" ] && [ "$interactive_ok" = 1 ]; then nerl_run rmdir "$NERLNET_LEGACY_LIB_DIR"
            else parts="${parts:+$parts && }sudo rmdir $NERLNET_LEGACY_LIB_DIR"; fi
        elif [ -n "$(ls -A "$NERLNET_LEGACY_LIB_DIR" 2>/dev/null)" ]; then
            [ -z "$parts" ] && left=1
            parts="${parts:+$parts && }sudo rmdir $NERLNET_LEGACY_LIB_DIR"
        elif [ "$interactive_ok" = 1 ] && [ -w "$(dirname "$NERLNET_LEGACY_LIB_DIR")" ]; then
            nerl_run rmdir "$NERLNET_LEGACY_LIB_DIR" && STEP_CHANGED=1
        else
            parts="${parts:+$parts && }sudo rmdir $NERLNET_LEGACY_LIB_DIR"
        fi ;;
    esac
    case " $LEGACY_ITEMS " in *" rebar3 "*)
        if [ "$interactive_ok" = 1 ] && [ -w "$(dirname "$NERLNET_LEGACY_REBAR3")" ]; then
            nerl_run rm -f "$NERLNET_LEGACY_REBAR3" && STEP_CHANGED=1
        else
            parts="${parts:+$parts && }sudo rm $NERLNET_LEGACY_REBAR3"
        fi ;;
    esac
    if [ -n "$parts" ]; then
        if [ "$interactive_ok" = 1 ]; then
            nerl_warn "the rest is not writable by you (root-owned); Nerlnet never runs sudo. Remove it yourself with:"
        else
            nerl_info "Remove them yourself with:"
        fi
        printf '\n    %s\n\n' "$parts"
        return 1
    fi
    [ "$left" = 0 ] || return 1
    [ "$NERLNET_DRY_RUN" = 1 ] || nerl_ok "pre-1.7 leftovers removed"
    return 0
}

# ----------------------------------------------------------------------------
# Install steps
# ----------------------------------------------------------------------------
step_begin() { nerl_step "$1"; STEP_CHANGED=0; STEP_WARN=0; }
step_end()
{
    if [ "${STEP_WARN:-0}" = 1 ]; then nerl_step_done warn
    elif [ "$STEP_CHANGED" = 1 ]; then nerl_step_done ok
    else nerl_step_done unchanged; fi
}

want_torch() { case "$Infra" in torch|all) return 0 ;; esac; [ "$TorchRequested" = 1 ]; }
want_onnx()  { case "$Infra" in onnx|all) return 0 ;; esac; [ "$OnnxRequested" = 1 ]; }

default_extras()
{
    case "$Infra" in
        torch) echo "torch" ;;
        onnx) echo "onnx" ;;
        *) echo "torch,onnx" ;;
    esac
}

venv_path()
{
    if [ -n "$VenvArg" ]; then nerl_abspath "$VenvArg"; return; fi
    if [ -n "${NERLNET_VENV_PATH:-}" ]; then nerl_abspath "$NERLNET_VENV_PATH"; return; fi
    local v
    v="$(nerl_install_conf_get NERLNET_VENV_PATH 2>/dev/null || true)"
    if [ -n "$v" ]; then echo "$v"; return; fi
    printf '%s/venv' "$(nerl_libdir)"
}

resolve_apps()
{
    if [ "$Apps" = auto ]; then
        if nerl_find_cargo >/dev/null 2>&1; then Apps=1; else Apps=0; fi
    fi
    if [ -z "$Desktop" ]; then Desktop="$Apps"; fi
}

resolve_modify_path()
{
    if [ -n "$ModifyPath" ]; then return 0; fi
    if [ -t 0 ] && [ -t 1 ] && [ "$NERLNET_ASSUME_YES" != 1 ]; then ModifyPath="ask"; else ModifyPath="no"; fi
}

path_has_bindir()
{
    case ":${PATH:-}:" in *":$(nerl_bindir):"*) return 0 ;; esac
    return 1
}

# rc file for the user's login shell (empty for unknown shells).
rc_file_for_shell()
{
    case "$(basename "${1:-${SHELL:-}}")" in
        zsh) printf '%s/.zshrc' "${ZDOTDIR:-$HOME}" ;;
        bash) if nerl_is_macos; then printf '%s/.bash_profile' "$HOME"; else printf '%s/.bashrc' "$HOME"; fi ;;
        fish) printf '%s/fish/conf.d/nerlnet.fish' "${XDG_CONFIG_HOME:-$HOME/.config}" ;;
        *) return 1 ;;
    esac
}

# ----------------------------------------------------------------------------
# Guided setup: hardware detection, recommendation, menu
# ----------------------------------------------------------------------------
# A person at a terminal who can answer questions (not --yes).
can_ask() { [ -t 0 ] && [ -t 1 ] && [ "$NERLNET_ASSUME_YES" != 1 ]; }

backend_flags_given()
{
    [ -n "$Infra" ] || [ "$TorchRequested" = 1 ] || [ "$TorchFromPip" = 1 ] || [ "$OnnxRequested" = 1 ]
}

# menu_pick QUESTION DEFAULT ITEM... - numbered menu; sets MENU_PICK (1-based).
menu_pick()
{
    local q="$1" def="$2" i=1 item reply tries=0; shift 2
    printf '\n%s%s%s\n' "$C_BOLD" "$q" "$C_RESET"
    for item in "$@"; do
        printf '  %s[%d]%s %s\n' "$C_CYAN" "$i" "$C_RESET" "$item"
        i=$((i + 1))
    done
    while :; do
        printf 'Choice [1-%d, default %s]: ' "$#" "$def"
        read -r reply || reply=""
        reply="${reply:-$def}"
        if nerl_is_uint "$reply" && [ "$reply" -ge 1 ] && [ "$reply" -le "$#" ]; then MENU_PICK="$reply"; return 0; fi
        tries=$((tries + 1))
        if [ "$tries" -ge 3 ]; then nerl_die "no valid choice" "Run again, or choose with flags (--infra torch|onnx|all, --yes)"; fi
        printf '  %splease type a number between 1 and %d%s\n' "$C_YELLOW" "$#" "$C_RESET"
    done
}

# Default libtorch build for [2]/[4] when the recommendation dropped libtorch.
default_torch_variant()
{
    local v
    if [ -n "$REC_TORCH_VARIANT" ] && [ "$REC_TORCH_VARIANT" != pip ]; then echo "$REC_TORCH_VARIANT"; return; fi
    case "$NERL_OS:$NERL_ARCH" in
        macos:arm64) echo mps ;;
        linux:x86_64) if v="$(nerl_hw_torch_cuda_for_driver "${HW_GPU_CUDA:-}")"; then echo "$v"; else echo cpu; fi ;;
        *) echo auto ;;
    esac
}

default_onnx_variant()
{
    if [ -n "$REC_ONNX_VARIANT" ]; then echo "$REC_ONNX_VARIANT"; return; fi
    case "$NERL_OS:$NERL_ARCH" in macos:arm64) echo coreml ;; *) echo cpu ;; esac
}

# set_torch_choice MODE VARIANT - MODE: keep | download | frompip | pip | root:<dir>
set_torch_choice()
{
    case "$1" in
        keep) ;;
        frompip) TorchFromPip=1 ;;
        pip) TorchVariant=auto ;;
        root:*) TorchRoot="${1#root:}" ;;
        *) case "$2" in ""|pip) TorchVariant=auto ;; *) TorchVariant="$2" ;; esac ;;
    esac
}

set_onnx_choice()
{
    case "$1" in
        keep) ;;
        brew) OnnxFromBrew=1 ;;
        root:*) OnnxRoot="${1#root:}" ;;
        *) case "$2" in
               training) OnnxTraining=1; OnnxVariant=cpu ;;
               "") OnnxVariant=auto ;;
               *) OnnxVariant="$2" ;;
           esac ;;
    esac
}

apply_recommendation()
{
    Infra="${REC_INFRA:-torch}"
    [ -n "$REC_TORCH" ] && set_torch_choice "$REC_TORCH" "$REC_TORCH_VARIANT"
    [ -n "$REC_ONNX" ] && set_onnx_choice "$REC_ONNX" "$REC_ONNX_VARIANT"
    if [ "$JobsGiven" = 0 ] && [ "$REC_JOBS" != "$JobsNum" ]; then JobsNum="$REC_JOBS"; fi
}

# Ask for a directory that holds an existing build (customize menu).
ask_dir()
{
    local prompt="$1" reply
    printf '%s: ' "$prompt"
    read -r reply || reply=""
    case "$reply" in "~"/*) reply="$HOME/${reply#\~/}" ;; esac
    printf '%s' "$reply"
}

customize_backends()
{
    local items=() modes=() v t o text
    # libtorch
    if [ "$HW_TORCH_CONFIGURED" = 1 ]; then items[${#items[@]}]="keep the configured libtorch $HW_TORCH_DESC"; modes[${#modes[@]}]="keep:"; fi
    for v in $(nerl_hw_torch_variants); do
        if [ "$v" = pip ]; then text="$(nerl_hw_backend_text torch pip pip "$(nerl_torch_default_version)")"
        else text="$(nerl_hw_backend_text torch download "$v" "$(nerl_torch_default_version)")"; fi
        case "$v" in cu*)
            if [ -n "$HW_GPU_CUDA" ] && [ "$(nerl__cuda_num "$v")" -gt "$(nerl__cuda_num "$HW_GPU_CUDA")" ]; then text="$text ${C_YELLOW}(needs a newer NVIDIA driver)${C_RESET}"; fi
            if [ -z "$HW_GPU_CUDA" ]; then text="$text ${C_DIM}(no NVIDIA GPU found)${C_RESET}"; fi ;;
        esac
        items[${#items[@]}]="$text"; modes[${#modes[@]}]="download:$v"
    done
    if [ -n "$HW_TORCH_PIP" ]; then items[${#items[@]}]="use the torch in $(dirname "$(dirname "$HW_TORCH_PIP")") (--torch-from-pip, no download)"; modes[${#modes[@]}]="frompip:"; fi
    items[${#items[@]}]="use an existing libtorch directory (--torch-root)"; modes[${#modes[@]}]="root:"
    items[${#items[@]}]="no libtorch"; modes[${#modes[@]}]="none:"
    menu_pick "libtorch (training and inference workers)" 1 "${items[@]}"
    t="${modes[$((MENU_PICK - 1))]}"
    case "$t" in
        root:) v="$(ask_dir "libtorch directory (contains share/cmake/Torch)")"
               nerl_torch_dir_valid "$v" || nerl_die "$v has no share/cmake/Torch/TorchConfig.cmake"
               set_torch_choice "root:$v" "" ;;
        none:) ;;
        *) set_torch_choice "${t%%:*}" "${t#*:}" ;;
    esac

    # ONNX Runtime
    items=(); modes=()
    if [ "$HW_ONNX_CONFIGURED" = 1 ]; then items[${#items[@]}]="keep the configured ONNX Runtime $HW_ONNX_DESC"; modes[${#modes[@]}]="keep:"; fi
    for v in $(nerl_hw_onnx_variants); do
        if [ "$v" = training ]; then
            text="$(nerl_hw_backend_text onnx download training "$NERLNET_ONNX_TRAINING_VERSION") - on-device training of ONNX workers"
        else
            text="$(nerl_hw_backend_text onnx download "$v" "$(nerl_onnx_default_version)")"
            case "$v" in cuda*) [ -n "$HW_GPU_CUDA" ] || text="$text ${C_DIM}(no NVIDIA GPU found)${C_RESET}"
                [ -n "$HW_CUDART" ] || text="$text ${C_DIM}(needs the CUDA runtime + cuDNN 9 installed)${C_RESET}" ;; esac
        fi
        items[${#items[@]}]="$text"; modes[${#modes[@]}]="download:$v"
    done
    if [ -n "$HW_ONNX_BREW" ]; then items[${#items[@]}]="use Homebrew's onnxruntime (CPU only, no download)"; modes[${#modes[@]}]="brew:"; fi
    items[${#items[@]}]="use an existing ONNX Runtime directory (--onnx-root)"; modes[${#modes[@]}]="root:"
    items[${#items[@]}]="no ONNX Runtime"; modes[${#modes[@]}]="none:"
    menu_pick "ONNX Runtime (runs exported .onnx models)" 1 "${items[@]}"
    o="${modes[$((MENU_PICK - 1))]}"
    case "$o" in
        root:) v="$(ask_dir "ONNX Runtime directory (contains include/ and lib/)")"
               nerl_onnx_dir_valid "$v" || nerl_die "$v is not an ONNX Runtime root (include/onnxruntime_cxx_api.h + lib/libonnxruntime.*)"
               set_onnx_choice "root:$v" "" ;;
        none:) ;;
        *) set_onnx_choice "${o%%:*}" "${o#*:}" ;;
    esac
    case "$t:$o" in
        none:*none:*) nerl_die "choose at least one worker backend" "Run again and pick libtorch, ONNX Runtime or both" ;;
        none:*) Infra=onnx ;;
        *:none:*) Infra=torch ;;
        *) Infra=all ;;
    esac
    [ "${t%%:*}" = none ] || TorchRequested=1
    [ "${o%%:*}" = none ] || OnnxRequested=1
    nerl_note "other versions: --torch-version V / --onnx-version V (see --help)"
}

# The menu of the guided setup. Sets Infra and the variants.
guided_backends()
{
    local rec_text t o
    if [ -n "$REC_INFRA" ]; then
        case "$REC_INFRA" in all) rec_text="libtorch + ONNX Runtime" ;; torch) rec_text="libtorch" ;; onnx) rec_text="ONNX Runtime" ;; esac
        [ "$REC_TORCH" = download ] && rec_text="$rec_text, libtorch $REC_TORCH_VARIANT"
        [ "$REC_ONNX" = download ] && rec_text="$rec_text, ONNX Runtime $REC_ONNX_VARIANT"
    else
        rec_text="nothing prebuilt for this platform - use Customize"
    fi
    t="$(default_torch_variant)"; o="$(default_onnx_variant)"
    menu_pick "How do you want to install Nerlnet?" 1 \
        "Recommended ${C_DIM}($rec_text)${C_RESET}" \
        "libtorch only ${C_DIM}(training + inference; CPU, CUDA or Apple MPS)${C_RESET}" \
        "ONNX Runtime only ${C_DIM}(smallest; runs exported .onnx models)${C_RESET}" \
        "Both libtorch and ONNX Runtime" \
        "Customize ${C_DIM}(choose each build)${C_RESET}"
    case "$MENU_PICK" in
        1) if [ -z "$REC_INFRA" ]; then customize_backends; else apply_recommendation; fi; InfraOrigin="recommended (guided setup)" ;;
        2) Infra=torch; set_torch_choice "${REC_TORCH:-download}" "$t"; InfraOrigin="guided setup" ;;
        3) Infra=onnx; set_onnx_choice "${REC_ONNX:-download}" "$o"; InfraOrigin="guided setup" ;;
        4) Infra=all; set_torch_choice "${REC_TORCH:-download}" "$t"; set_onnx_choice "${REC_ONNX:-download}" "$o"; InfraOrigin="guided setup" ;;
        5) customize_backends; InfraOrigin="guided setup (customized)" ;;
    esac
    if [ "$JobsGiven" = 0 ] && [ "$REC_JOBS" != "$JobsNum" ]; then JobsNum="$REC_JOBS"; fi
}

# Extras of the guided setup: Python + Jupyter, desktop apps, PATH.
guided_extras()
{
    printf '\n%sExtras%s\n' "$C_BOLD" "$C_RESET"
    if [ "$PythonGiven" = 0 ]; then
        if nerl_confirm "Python environment for the experiment API and notebooks ($(venv_path), ~1.2 GB)?" y; then DoPython=1; else DoPython=0; fi
    fi
    if [ "$DoPython" = 1 ] && [ -z "$Extras" ]; then
        if nerl_confirm "Add JupyterLab to it (nerlnet jupyter)?" y; then Extras="$(default_extras),jupyter"; fi
    fi
    if [ "$Apps" = auto ]; then
        if [ -n "$HW_CARGO" ]; then
            if nerl_confirm "Build the desktop apps NerlDesigner and NerlWorld (Rust, a few minutes)?" y; then Apps=1; else Apps=0; fi
        else
            Apps=0
            nerl_note "Rust was not found: NerlDesigner and NerlWorld need it (https://rustup.rs) - install it later and re-run, or start them with 'nerlnet designer' / 'nerlnet world'."
        fi
    fi
    if [ "$Apps" = 1 ] && [ -z "$Desktop" ]; then
        local where="your applications menu"
        nerl_is_macos && where="$HOME/Applications"
        if nerl_confirm "Add NerlDesigner and NerlWorld to $where?" y; then Desktop=1; else Desktop=0; fi
    fi
    if [ -z "$ModifyPath" ]; then
        if path_has_bindir; then ModifyPath=no
        else
            local rc
            if rc="$(rc_file_for_shell "$(basename "${SHELL:-sh}")")" && nerl_confirm "Add $(nerl_bindir) to PATH in $rc (so 'nerlnet' works in new terminals)?" y; then
                ModifyPath=yes
            else
                ModifyPath=no
            fi
        fi
    fi
}

# Detection + recommendation printed before the plan; the menu when nothing was chosen.
choose_infra()
{
    nerl_hw_detect
    nerl_hw_recommend
    printf '\n'
    nerl_hw_print_detected
    if [ -n "$Infra" ]; then nerl_hw_print_recommendation; return 0; fi
    local torch_req=0
    if [ "$TorchRequested" = 1 ] || [ "$TorchFromPip" = 1 ]; then torch_req=1; fi
    if [ "$OnnxRequested" = 1 ]; then
        if [ "$torch_req" = 1 ]; then Infra="all"; InfraOrigin="--torch and --onnx"
        else Infra="onnx"; InfraOrigin="--onnx"; fi
        nerl_hw_print_recommendation; return 0
    fi
    if [ "$torch_req" = 1 ]; then Infra="torch"; InfraOrigin="--torch"; nerl_hw_print_recommendation; return 0; fi
    nerl_hw_print_recommendation

    local saved
    saved="$(nerl_install_conf_get NERLNET_INFRA 2>/dev/null || nerl_read_build_conf NERLNET_INFRA 2>/dev/null || true)"
    if [ -n "$saved" ]; then saved="$(nerl_normalize_infra "$saved" 2>/dev/null || echo torch)"; fi
    if can_ask; then
        if [ -n "$saved" ]; then nerl_note "previous installation: $saved"; fi
        guided_backends
        guided_extras
    elif [ -n "$saved" ]; then
        Infra="$saved"; InfraOrigin="previous installation"
    elif [ "$NERLNET_ASSUME_YES" = 1 ] && [ -n "$REC_INFRA" ]; then
        apply_recommendation; InfraOrigin="recommended for this machine (--yes)"
    else
        Infra="torch"; InfraOrigin="default"
    fi
}

# Erlang: the distribution's package is too old (or erl is too old) on Linux.
offer_erlang_from_source()
{
    [ "$ErlangFromSource" = 0 ] && nerl_is_linux || return 0
    [ "$SystemDeps" = skip ] && return 0
    if nerl_sysdep_check erlang; then return 0; fi
    local otp
    otp="$(nerl_erlang_otp 2>/dev/null || true)"
    if [ -z "$otp" ] && ! nerl_distro_erlang_too_old; then return 0; fi   # the distro package is fine
    if [ -n "$otp" ] && nerl_is_uint "$otp" && [ "$otp" -ge "$NERLNET_OTP_MIN" ]; then return 0; fi  # only headers missing
    printf '\n%sErlang/OTP%s\n' "$C_BOLD" "$C_RESET"
    if [ -n "$otp" ]; then
        nerl_warn "Erlang/OTP $otp is installed, but Nerlnet needs OTP >= $NERLNET_OTP_MIN ($NERLNET_OTP_RECOMMENDED recommended)."
    else
        nerl_warn "$(nerl_os_pretty) ships Erlang/OTP < $NERLNET_OTP_MIN, but Nerlnet needs OTP >= $NERLNET_OTP_MIN ($NERLNET_OTP_RECOMMENDED recommended)."
    fi
    can_ask || return 0   # sysdeps prints the advice and exits 2
    menu_pick "How do you want to get a recent Erlang/OTP?" 1 \
        "Build OTP $OTP_VERSION from source into $(tools_dir) ${C_DIM}(no root; ~15 min; needs the ncurses and OpenSSL headers)${C_RESET}" \
        "Install it from a package repository myself ${C_DIM}(prints the commands, then stops)${C_RESET}"
    if [ "$MENU_PICK" = 1 ]; then
        ErlangFromSource=1
        return 0
    fi
    printf '\n'
    case "$(nerl_distro_id)" in
        ubuntu)
            nerl_info "Ubuntu: RabbitMQ's Erlang PPA has current OTP releases:"
            printf '\n    %s\n\n' "sudo add-apt-repository -y ppa:rabbitmq/rabbitmq-erlang && sudo apt-get update && sudo apt-get install -y erlang-nox erlang-dev" ;;
        *)
            nerl_info "Debian: add the Erlang packages of RabbitMQ (https://www.rabbitmq.com/docs/install-debian#apt-quick-start-cloudsmith)"
            nerl_info "or Erlang Solutions (https://www.erlang-solutions.com/downloads/), then: sudo apt-get install -y erlang-nox erlang-dev" ;;
    esac
    nerl_info "Then run the installer again."
    NERL_SUMMARY_ON_EXIT=0
    exit 2
}

# ---- 1. system packages ----
step_system_deps()
{
    step_begin "System packages ($SystemDeps)"
    local need_erl=1 need_cmake=1 rc=0
    [ "$ErlangFromSource" = 1 ] && need_erl=0
    [ "$CmakeBinary" = 1 ] && need_cmake=0
    nerl_sysdeps_run "$SystemDeps" "$need_erl" "$need_cmake" "$ErlangFromSource" "$Apps" || rc=$?
    if [ "$rc" -eq 2 ]; then
        nerl_step_done failed
        NERL_SUMMARY_ON_EXIT=0
        exit 2
    fi
    [ "$SystemDeps" = install ] && STEP_CHANGED=1
    step_end
}

# ---- 2. legacy ----
step_legacy()
{
    legacy_scan || return 0
    step_begin "Clean up the pre-1.7 installation"
    if ! legacy_migrate; then STEP_WARN=1; fi
    step_end
}

# ---- 3. submodules ----
step_submodules()
{
    step_begin "Check git submodules"
    local subs="src_cpp/nifpp src_cpp/simple-cpp-logger" sub missing=""
    for sub in $subs; do
        if [ -z "$(ls -A "$NERLNET_REPO/$sub" 2>/dev/null)" ]; then missing="$missing $sub"; fi
    done
    if [ -z "$missing" ]; then
        nerl_note "present: $subs"
        step_end
        return 0
    fi
    if ! nerl_have git || [ ! -e "$NERLNET_REPO/.git" ]; then
        nerl_die "submodules missing:$missing and this is not a git checkout" \
            "Clone with: git clone --recurse-submodules https://github.com/leondavi/NErlNet.git"
    fi
    [ "$NERLNET_OFFLINE" = 1 ] && nerl_die "submodules missing:$missing (offline mode)" "Run: git submodule update --init --recursive"
    # shellcheck disable=SC2086
    nerl_run git -C "$NERLNET_REPO" submodule update --init --recursive $missing
    STEP_CHANGED=1
    step_end
}

# ---- 4. toolchain ----
tools_dir() { printf '%s/tools' "$(nerl_libdir)"; }

# link_tool TARGET NAME COMPONENT - P/bin/NAME -> TARGET (only if P/bin/NAME is free or ours)
link_tool()
{
    local target="$1" name="$2" comp="$3" link
    link="$(nerl_bindir)/$name"
    if [ -L "$link" ] && [ "$(readlink "$link")" = "$target" ]; then
        nerl_manifest_add symlink "$link" "$target" "$comp"
        return 0
    fi
    if { [ -e "$link" ] || [ -L "$link" ]; } && ! nerl_manifest_has "$link" && [ "$Force" != 1 ]; then
        nerl_warn "kept $link (not created by Nerlnet); $name is available at $target"
        STEP_WARN=1
        return 0
    fi
    nerl_mkdir_tracked "$(nerl_bindir)" core container
    nerl_run ln -sfn "$target" "$link"
    nerl_manifest_add symlink "$link" "$target" "$comp"
    STEP_CHANGED=1
}

step_erlang_from_source()
{
    step_begin "Erlang/OTP $OTP_VERSION from source"
    if nerl_is_macos; then
        nerl_die "--erlang-from-source is for Linux; on macOS use Homebrew" "brew install erlang   (or --system-deps install)"
    fi
    local dest name url work major
    dest="$(tools_dir)/otp-$OTP_VERSION"
    if [ -x "$dest/bin/erl" ] && [ "$Force" != 1 ]; then
        nerl_note "already built: $dest"
    else
        name="otp_src_$OTP_VERSION.tar.gz"
        url="${NERLNET_OTP_BASE_URL:-https://github.com/erlang/otp/releases/download}/OTP-$OTP_VERSION/$name"
        nerl_fetch_verified "$url" "$name" || nerl_die "could not obtain a verified copy of $name"
        work="$(nerl_cache_dir)/build/otp-$OTP_VERSION"
        nerl_mkdir_tracked "$(tools_dir)" tools container
        nerl_run rm -rf "$work"
        nerl_run mkdir -p "$work"
        nerl_run tar -xzf "$NERL_FETCHED_FILE" -C "$work" --strip-components=1
        nerl_run_in "$work" ./configure --prefix="$dest" --without-javac --without-wx --without-odbc --without-debugger --without-observer --without-et
        nerl_run make -C "$work" -j"$JobsNum"
        nerl_run make -C "$work" install
        nerl_manifest_add dir-owned "$dest" tree tools
        nerl_run rm -rf "$work"
        if [ "$NERLNET_DRY_RUN" != 1 ]; then rmdir "$(dirname "$work")" 2>/dev/null || true; fi
        if ! nerl_keep_downloads; then nerl_run rm -f "$NERL_FETCHED_FILE"; fi
        STEP_CHANGED=1
    fi
    local b
    for b in erl erlc escript epmd ct_run dialyzer typer; do
        if [ -e "$dest/bin/$b" ] || [ "$NERLNET_DRY_RUN" = 1 ]; then link_tool "$dest/bin/$b" "$b" tools; fi
    done
    major="${OTP_VERSION%%.*}"
    PATH="$(nerl_bindir):$PATH"; export PATH
    nerl_note "OTP $major is used through $(nerl_bindir)/erl"
    step_end
}

step_cmake_binary()
{
    step_begin "CMake $CMAKE_BIN_VERSION (official binary)"
    local plat name url dest bindir
    case "$NERL_OS:$NERL_ARCH" in
        linux:x86_64) plat="linux-x86_64" ;;
        linux:aarch64|linux:arm64) plat="linux-aarch64" ;;
        macos:*) plat="macos-universal" ;;
        *) nerl_die "no official CMake binary for $NERL_OS/$NERL_ARCH" "$(nerl_pkg_hint cmake cmake)" ;;
    esac
    name="cmake-$CMAKE_BIN_VERSION-$plat.tar.gz"
    dest="$(tools_dir)/cmake-$CMAKE_BIN_VERSION"
    if nerl_is_macos; then bindir="$dest/CMake.app/Contents/bin"; else bindir="$dest/bin"; fi
    if [ -x "$bindir/cmake" ] && [ "$Force" != 1 ]; then
        nerl_note "already installed: $dest"
    else
        url="${NERLNET_CMAKE_BASE_URL:-https://github.com/Kitware/CMake/releases/download}/v$CMAKE_BIN_VERSION/$name"
        local expected=""
        if ! nerl_checksum_pinned "$name" >/dev/null && [ "$NERLNET_OFFLINE" != 1 ] && [ "$NERLNET_DRY_RUN" != 1 ]; then
            # Kitware publishes cmake-<v>-SHA-256.txt next to the archives.
            expected="$(curl -fsSL --connect-timeout 15 "${url%/*}/cmake-$CMAKE_BIN_VERSION-SHA-256.txt" 2>/dev/null \
                | awk -v n="$name" '$2 == n { print $1; exit }')" || expected=""
        fi
        nerl_fetch_verified "$url" "$name" "$expected" || nerl_die "could not obtain a verified copy of $name"
        nerl_mkdir_tracked "$(tools_dir)" tools container
        nerl_run rm -rf "$dest"
        nerl_run mkdir -p "$dest"
        nerl_run tar -xzf "$NERL_FETCHED_FILE" -C "$dest" --strip-components=1
        nerl_manifest_add dir-owned "$dest" tree tools
        if ! nerl_keep_downloads; then nerl_run rm -f "$NERL_FETCHED_FILE"; fi
        STEP_CHANGED=1
    fi
    local b
    for b in cmake ctest cpack; do link_tool "$bindir/$b" "$b" tools; done
    PATH="$(nerl_bindir):$PATH"; export PATH
    step_end
}

step_rebar3()
{
    step_begin "rebar3 (Erlang build tool)"
    local dest link
    dest="$(tools_dir)/rebar3"
    link="$(nerl_bindir)/rebar3"
    if nerl_have rebar3 && [ "$(command -v rebar3)" != "$link" ]; then
        nerl_note "using $(command -v rebar3)"
        step_end
        return 0
    fi
    if [ -x "$dest/rebar3" ] && [ "$Force" != 1 ]; then
        nerl_note "already installed: $dest/rebar3"
        link_tool "$dest/rebar3" rebar3 tools
        step_end
        return 0
    fi
    nerl_have erl || [ "$NERLNET_DRY_RUN" = 1 ] || nerl_die "Erlang is required to run rebar3" \
        "$(nerl_pkg_hint "erlang-nox erlang-dev" erlang)  (or --erlang-from-source on Linux)"
    nerl_mkdir_tracked "$dest" tools tree
    local sub="$NERLNET_REPO/src_erl/rebar3"
    if [ -x "$sub/rebar3" ] || { [ "$NERLNET_OFFLINE" = 1 ] && [ -x "$sub/bootstrap" ]; }; then
        # The repository's rebar3 submodule (already bootstrapped, or bootstrap it offline).
        if [ ! -x "$sub/rebar3" ]; then nerl_run_in "$sub" ./bootstrap; fi
        nerl_run cp "$sub/rebar3" "$dest/rebar3.tmp"
    else
        local name="rebar3-$REBAR3_VERSION"
        nerl_fetch_verified "${NERLNET_REBAR3_URL:-https://github.com/erlang/rebar3/releases/download/$REBAR3_VERSION/rebar3}" "$name" \
            || nerl_die "could not obtain a verified copy of rebar3 $REBAR3_VERSION"
        nerl_run cp "$NERL_FETCHED_FILE" "$dest/rebar3.tmp"
        if ! nerl_keep_downloads; then nerl_run rm -f "$NERL_FETCHED_FILE"; fi
    fi
    nerl_run chmod 755 "$dest/rebar3.tmp"
    nerl_run mv -f "$dest/rebar3.tmp" "$dest/rebar3"
    link_tool "$dest/rebar3" rebar3 tools
    STEP_CHANGED=1
    step_end
}

# ---- 5. libtorch ----
record_root()  # record_root ROOT COMPONENT OWNED_DIR
{
    local root="$1" comp="$2" owned="$3"
    case "$root/" in
        "$owned"/*)
            if nerl_manifest_has "$root"; then nerl_manifest_add dir-owned "$root" tree "$comp"
            else
                # Installed by an earlier Nerlnet version into our directory: ours.
                nerl_mkdir_tracked "$owned" "$comp" container
                nerl_manifest_add dir-owned "$root" tree "$comp"
            fi ;;
        *) nerl_manifest_add external "$root" "$comp" "$comp" ;;
    esac
}

torch_configure_from_python()
{
    local py info root prefix ver var abi flags="" source="$2"
    for py in $1; do
        info="$(nerl_torch_probe_python "$py" || true)"
        [ -n "$info" ] || { nerl_debug "no torch in $py"; continue; }
        IFS='|' read -r root prefix ver var abi <<EOF
$info
EOF
        nerl_info "Found torch $ver ($var) in $py"
        if nerl_is_linux && [ -n "$abi" ]; then flags="-D_GLIBCXX_USE_CXX11_ABI=$abi"; fi
        nerl_torch_dir_valid "$root" || nerl_die "torch in $py has no CMake config at $root/share/cmake/Torch"
        nerl_torch_write_env "$root" "$prefix" "$ver" "$var" "$flags" "$source"
        TORCH_SEL_ROOT="$root"; TORCH_SEL_PREFIX="$prefix"; TORCH_SEL_FLAGS="$flags"
        TORCH_SUMMARY="torch $ver ($var) from $py"
        return 0
    done
    return 1
}

torch_finish()
{
    TORCH_FINAL_ROOT="$TORCH_SEL_ROOT"
    if [ "$TorchSelftest" = 1 ] && [ -n "$TORCH_SEL_ROOT" ] && [ "$STEP_CHANGED" = 1 ]; then
        if ! nerl_torch_selftest "$TORCH_SEL_ROOT" "$TORCH_SEL_PREFIX" "$TORCH_SEL_FLAGS"; then
            nerl_hint "libtorch is configured, but the self-test failed - see the messages above."
            STEP_WARN=1
        fi
    fi
    step_end
}

step_torch()
{
    step_begin "libtorch"
    TORCH_SEL_ROOT=""; TORCH_SEL_PREFIX=""; TORCH_SEL_FLAGS=""
    local TorchDir before
    TorchDir="${TorchDirArg:+$(nerl_abspath "$TorchDirArg")}"
    [ -n "$TorchDir" ] || TorchDir="$(nerl_torch_default_dir)"
    before="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"

    # 0) --torch-dir pointing at an existing libtorch (deprecated spelling of --torch-root).
    if [ -z "$TorchRoot" ] && [ -n "$TorchDirArg" ] && nerl_torch_dir_valid "$TorchDir"; then TorchRoot="$TorchDir"; fi

    # 1) Adopt an existing libtorch (external, never deleted).
    if [ -n "$TorchRoot" ]; then
        local root ver var flags=""
        root="$(nerl_realpath "$(nerl_abspath "$TorchRoot")")"
        nerl_torch_dir_valid "$root" || nerl_die "--torch-root $TorchRoot has no share/cmake/Torch/TorchConfig.cmake" \
            "Point it at the libtorch root (the directory with include/, lib/ and share/)."
        ver="$(nerl_torch_dir_version "$root" 2>/dev/null || echo unknown)"
        var="$(nerl_torch_dir_variant "$root")"
        if nerl_is_linux; then flags="-D_GLIBCXX_USE_CXX11_ABI=1"; fi
        nerl_info "Using the existing libtorch $ver ($var) at $root (external: never deleted by Nerlnet)"
        [ "$before" = "$root" ] || STEP_CHANGED=1
        nerl_torch_write_env "$root" "$root/share/cmake/Torch" "$ver" "$var" "$flags" external
        nerl_manifest_add external "$root" libtorch torch
        TORCH_SEL_ROOT="$root"; TORCH_SEL_PREFIX="$root/share/cmake/Torch"; TORCH_SEL_FLAGS="$flags"
        TORCH_SUMMARY="libtorch $ver ($var) at $root (external)"
        torch_finish; return 0
    fi

    # 2) pip torch on request.
    if [ "$TorchFromPip" = 1 ]; then
        if ! torch_configure_from_python "$(nerl_torch_candidate_pythons)" pip; then
            nerl_die "no python with torch found" "Activate the venv that has torch, or let Nerlnet download libtorch: ./NerlnetInstall.sh --torch"
        fi
        nerl_manifest_add external "$TORCH_SEL_ROOT" pip-torch torch
        [ "$before" = "$TORCH_SEL_ROOT" ] || STEP_CHANGED=1
        torch_finish; return 0
    fi

    # 3) Keep a valid existing configuration.
    local cur_root cur_ver cur_var cur_src
    cur_root="$before"
    cur_ver="$(nerl_torch_env_get TORCH_VERSION 2>/dev/null || true)"
    cur_var="$(nerl_torch_env_get TORCH_VARIANT 2>/dev/null || true)"
    cur_src="$(nerl_torch_env_get TORCH_SOURCE 2>/dev/null || true)"
    if [ "$TorchForce" = 0 ] && [ -n "$cur_root" ] && nerl_torch_dir_valid "$cur_root" \
        && { [ -z "$TorchVersion" ] || [ "$TorchVersion" = "$cur_ver" ]; } \
        && { [ "$TorchVariant" = auto ] || [ "$TorchVariant" = "$cur_var" ]; }; then
        nerl_note "libtorch $cur_ver ($cur_var) already configured at $cur_root (--torch-force to reinstall)"
        case "$cur_src" in
            download) record_root "$cur_root" torch "$TorchDir" ;;
            *) nerl_manifest_add external "$cur_root" libtorch torch ;;
        esac
        TORCH_SUMMARY="libtorch $cur_ver ($cur_var) at $cur_root"
        TORCH_FINAL_ROOT="$cur_root"
        step_end; return 0
    fi

    # 4) TORCH_ROOT / Torch_DIR from the environment.
    if [ "$TorchForce" = 0 ] && [ -z "$TorchVersion" ] && { [ -n "${TORCH_ROOT:-}" ] || [ -n "${Torch_DIR:-}" ]; }; then
        local eroot="${TORCH_ROOT:-}"
        if [ -z "$eroot" ]; then eroot="$(cd -P "$Torch_DIR/../../.." 2>/dev/null && pwd)" || eroot=""; fi
        if [ -n "$eroot" ] && nerl_torch_dir_valid "$eroot"; then
            local ever eflags=""
            ever="$(nerl_torch_dir_version "$eroot" || echo unknown)"
            if nerl_is_linux; then eflags="${TORCH_CXX_FLAGS:--D_GLIBCXX_USE_CXX11_ABI=1}"; fi
            nerl_info "Using TORCH_ROOT from the environment: $eroot"
            nerl_torch_write_env "$eroot" "$eroot/share/cmake/Torch" "$ever" "$(nerl_torch_dir_variant "$eroot")" "$eflags" env
            nerl_manifest_add external "$eroot" libtorch torch
            TORCH_SEL_ROOT="$eroot"; TORCH_SEL_PREFIX="$eroot/share/cmake/Torch"; TORCH_SEL_FLAGS="$eflags"
            TORCH_SUMMARY="libtorch $ever at $eroot (from TORCH_ROOT)"
            STEP_CHANGED=1
            torch_finish; return 0
        fi
        nerl_warn "TORCH_ROOT/Torch_DIR is set but has no TorchConfig.cmake - ignoring it"
    fi

    # 5) Download the official build.
    local version="${TorchVersion:-$(nerl_torch_default_version)}"
    local variant="$TorchVariant" url_variant method="zip" driver=""
    if nerl_is_macos; then
        case "$NERL_ARCH" in arm64) variant="mps" ;; *) variant="cpu" ;; esac
        url_variant="cpu"
        case "$TorchVariant" in auto|cpu|mps) ;; *) nerl_warn "--torch $TorchVariant is not available on macOS; using the $variant build" ;; esac
    elif nerl_is_linux && [ "$NERL_ARCH" = "x86_64" ]; then
        if [ "$variant" = auto ] || [ "$variant" = mps ]; then
            variant="cpu"
            if driver="$(nerl_cuda_driver_version)"; then
                nerl_info "NVIDIA GPU detected (driver supports CUDA $driver) - looking for a matching libtorch $version build..."
                local cuda
                if cuda="$(nerl_torch_pick_cuda_variant "$version" "$driver")"; then
                    if nerl_confirm "Download the CUDA build ($cuda, ~2.5 GB) instead of the CPU build (~200 MB)?" y; then variant="$cuda"; fi
                else
                    nerl_warn "no CUDA build of libtorch $version supports CUDA $driver - using CPU"
                fi
            fi
        fi
        url_variant="$variant"
    else
        method="pip"; variant="cpu"
        nerl_info "No official libtorch zip for $NERL_OS/$NERL_ARCH - installing torch $version with pip into a private venv"
    fi

    if [ "$method" = pip ]; then
        local venv="$TorchDir/pip-$version"
        nerl_torch_install_pip_venv "$version" "$venv"
        STEP_CHANGED=1
        if [ "$NERLNET_DRY_RUN" = 1 ]; then step_end; return 0; fi
        torch_configure_from_python "$venv/bin/python" download || nerl_die "torch import failed in $venv"
        torch_finish; return 0
    fi

    local dest="$TorchDir/$version-$variant"
    if [ "$TorchForce" = 0 ] && nerl_torch_dir_valid "$dest" && [ "$(nerl_torch_dir_version "$dest" 2>/dev/null)" = "$version" ]; then
        nerl_note "libtorch $version ($variant) already present at $dest"
        record_root "$dest" torch "$TorchDir"
    else
        local url
        nerl_info "Checking that libtorch $version ($variant) exists for $NERL_OS/$NERL_ARCH..."
        if ! url="$(nerl_torch_find_url "$version" "$url_variant")"; then
            if [ "$variant" != cpu ] && [ "$variant" != mps ]; then
                nerl_warn "libtorch $version is not published for $variant - falling back to CPU"
                variant="cpu"; url_variant="cpu"; dest="$TorchDir/$version-cpu"
                url="$(nerl_torch_find_url "$version" cpu)" || url=""
            else
                url=""
            fi
        fi
        if [ -z "$url" ]; then
            local why="at $NERLNET_TORCH_BASE_URL"
            [ "$NERLNET_OFFLINE" = 1 ] && why="in the download cache $(nerl_downloads_dir) (offline)"
            nerl_die "libtorch $version is not available for $NERL_OS/$NERL_ARCH $why" \
                "Choose another version (--torch-version), use an existing one (--torch-root DIR), or --torch-from-pip"
        fi
        nerl_torch_install_zip "$url" "$dest"
    fi
    [ "$before" = "$dest" ] || STEP_CHANGED=1
    local flags=""
    if nerl_is_linux; then flags="-D_GLIBCXX_USE_CXX11_ABI=1"; fi
    nerl_torch_write_env "$dest" "$dest/share/cmake/Torch" "$version" "$variant" "$flags" download
    TORCH_SEL_ROOT="$dest"; TORCH_SEL_PREFIX="$dest/share/cmake/Torch"; TORCH_SEL_FLAGS="$flags"
    TORCH_SUMMARY="libtorch $version ($variant) at $dest"
    torch_finish
}

# ---- 6. ONNX Runtime ----
onnx_configure_existing()
{
    local root="$1" source="$2" ver training variant="cpu"
    ver="$(nerl_onnx_dir_version "$root" || echo unknown)"
    training="$(nerl_onnx_dir_training "$root")"
    if nerl_is_macos && [ -f "$(nerl_onnx_include_dir "$root")/coreml_provider_factory.h" ]; then variant="coreml"; fi
    nerl_onnx_write_env "$root" "$ver" "$variant" "$training" "$source"
    ONNX_SEL_ROOT="$root"
    ONNX_SUMMARY="ONNX Runtime $ver ($variant, training API: $training) at $root ($source)"
}

onnx_finish()
{
    ONNX_FINAL_ROOT="$ONNX_SEL_ROOT"
    if [ "$OnnxSelftest" = 1 ] && [ -n "$ONNX_SEL_ROOT" ] && [ "$STEP_CHANGED" = 1 ]; then
        if ! nerl_onnx_selftest "$ONNX_SEL_ROOT"; then
            nerl_hint "ONNX Runtime is configured, but the self-test failed - see the messages above."
            STEP_WARN=1
        fi
    fi
    step_end
}

step_onnx()
{
    step_begin "ONNX Runtime"
    ONNX_SEL_ROOT=""
    local OnnxDir before
    OnnxDir="${OnnxDirArg:+$(nerl_abspath "$OnnxDirArg")}"
    [ -n "$OnnxDir" ] || OnnxDir="$(nerl_onnx_default_dir)"
    before="$(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"

    if [ "$OnnxTraining" = 1 ] && ! nerl_is_linux; then
        nerl_die "ONNX Runtime training builds exist only for Linux x64 / aarch64; none for $NERL_OS" \
            "Inference works everywhere: ./NerlnetInstall.sh --onnx" "For on-device training use libtorch workers: --torch"
    fi
    if [ -z "$OnnxRoot" ] && [ -n "$OnnxDirArg" ] && nerl_onnx_dir_valid "$OnnxDir"; then OnnxRoot="$OnnxDir"; fi

    # 1) Homebrew (external).
    if [ "$OnnxFromBrew" = 1 ]; then
        nerl_have brew || nerl_die "--onnx-from-brew needs Homebrew" "Install it from https://brew.sh, or drop --onnx-from-brew"
        if ! brew list --formula onnxruntime >/dev/null 2>&1; then nerl_run brew install onnxruntime; STEP_CHANGED=1; fi
        if [ "$NERLNET_DRY_RUN" = 1 ] && ! brew list --formula onnxruntime >/dev/null 2>&1; then step_end; return 0; fi
        OnnxRoot="$(nerl_brew_prefix onnxruntime)" || nerl_die "brew --prefix onnxruntime failed"
        nerl_note "Homebrew's onnxruntime has the CPU execution provider only (the official build adds CoreML)."
    fi

    # 2) Adopt an existing root (external, never deleted).
    if [ -n "$OnnxRoot" ]; then
        local root src=external
        root="$(nerl_abspath "$OnnxRoot")"
        nerl_onnx_dir_valid "$root" || nerl_die "--onnx-root $OnnxRoot has no include/onnxruntime_cxx_api.h + lib/libonnxruntime.*"
        [ "$OnnxFromBrew" = 1 ] && src=brew
        nerl_info "Using the existing ONNX Runtime at $root (external: never deleted by Nerlnet)"
        [ "$before" = "$root" ] || STEP_CHANGED=1
        onnx_configure_existing "$root" "$src"
        nerl_manifest_add external "$root" onnxruntime onnx
        onnx_finish; return 0
    fi

    # 3) Keep a valid existing configuration.
    local cur_root cur_ver cur_var cur_train cur_src
    cur_root="$before"
    cur_ver="$(nerl_onnx_env_get ONNXRUNTIME_VERSION 2>/dev/null || true)"
    cur_var="$(nerl_onnx_env_get ONNXRUNTIME_VARIANT 2>/dev/null || true)"
    cur_train="$(nerl_onnx_env_get ONNXRUNTIME_TRAINING 2>/dev/null || true)"
    cur_src="$(nerl_onnx_env_get ONNXRUNTIME_SOURCE 2>/dev/null || true)"
    if [ "$OnnxForce" = 0 ] && [ -n "$cur_root" ] && nerl_onnx_dir_valid "$cur_root" \
        && { [ -z "$OnnxVersion" ] || [ "$OnnxVersion" = "$cur_ver" ]; } \
        && { [ "$OnnxVariant" = auto ] || [ "$OnnxVariant" = "$cur_var" ]; } \
        && { [ "$OnnxTraining" = 0 ] || [ "$cur_train" = 1 ]; }; then
        nerl_note "ONNX Runtime $cur_ver ($cur_var) already configured at $cur_root (--onnx-force to reinstall)"
        case "$cur_src" in
            download) record_root "$cur_root" onnx "$OnnxDir" ;;
            *) nerl_manifest_add external "$cur_root" onnxruntime onnx ;;
        esac
        ONNX_SUMMARY="ONNX Runtime $cur_ver ($cur_var) at $cur_root"
        ONNX_FINAL_ROOT="$cur_root"
        step_end; return 0
    fi

    # 4) ONNXRUNTIME_ROOT from the environment.
    if [ "$OnnxForce" = 0 ] && [ -z "$OnnxVersion" ] && [ -n "${ONNXRUNTIME_ROOT:-}" ]; then
        if nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
            nerl_info "Using ONNXRUNTIME_ROOT from the environment: $ONNXRUNTIME_ROOT"
            onnx_configure_existing "$ONNXRUNTIME_ROOT" env
            nerl_manifest_add external "$ONNXRUNTIME_ROOT" onnxruntime onnx
            STEP_CHANGED=1
            onnx_finish; return 0
        fi
        nerl_warn "ONNXRUNTIME_ROOT is set but is not an ONNX Runtime root - ignoring it"
    fi

    # 5) Download the official build.
    local version variant="$OnnxVariant" driver="" label
    if [ "$OnnxTraining" = 1 ]; then
        version="${OnnxVersion:-$NERLNET_ONNX_TRAINING_VERSION}"
        if ! nerl_version_ge "$NERLNET_ONNX_TRAINING_VERSION" "$version"; then
            nerl_die "no onnxruntime-training package exists for $version (the last one is $NERLNET_ONNX_TRAINING_VERSION)"
        fi
        variant="cpu"
    else
        version="${OnnxVersion:-$(nerl_onnx_default_version)}"
        if nerl_is_macos; then
            case "$NERL_ARCH" in arm64) variant="coreml" ;; *) variant="cpu" ;; esac
            case "$OnnxVariant" in cuda*) nerl_warn "--onnx $OnnxVariant is not available on macOS; using the $variant build" ;; esac
        elif [ "$variant" = auto ] || [ "$variant" = coreml ]; then
            variant="cpu"
            if nerl_is_linux && [ "$NERL_ARCH" = x86_64 ] && driver="$(nerl_cuda_driver_version)"; then
                nerl_info "NVIDIA GPU detected (driver supports CUDA $driver)"
                if nerl_confirm "Download the CUDA build of ONNX Runtime $version?" y; then
                    variant="cuda"
                    case "$(nerl__cuda_num "$driver")" in 13[0-9]) variant="cuda13" ;; esac
                fi
            fi
        fi
    fi
    label="$variant"; if [ "$OnnxTraining" = 1 ]; then label="training"; fi

    local dest="$OnnxDir/$version-$label"
    if [ "$OnnxForce" = 0 ] && nerl_onnx_dir_valid "$dest"; then
        nerl_note "ONNX Runtime $version ($label) already present at $dest"
        record_root "$dest" onnx "$OnnxDir"
    else
        local url
        nerl_info "Checking that ONNX Runtime $version ($label) exists for $NERL_OS/$NERL_ARCH..."
        if ! url="$(nerl_onnx_find_url "$version" "$variant" "$OnnxTraining")"; then
            if [ "$OnnxTraining" = 0 ] && [ "$variant" != cpu ] && [ "$variant" != coreml ]; then
                nerl_warn "ONNX Runtime $version has no $variant package for $NERL_OS/$NERL_ARCH - falling back to CPU"
                variant="cpu"; label="cpu"; dest="$OnnxDir/$version-cpu"
                url="$(nerl_onnx_find_url "$version" cpu 0)" || url=""
            else
                url=""
            fi
        fi
        if [ -z "$url" ]; then
            local why="at $NERLNET_ONNX_BASE_URL"
            [ "$NERLNET_OFFLINE" = 1 ] && why="in the download cache $(nerl_downloads_dir) (offline)"
            nerl_die "ONNX Runtime $version ($label) is not available for $NERL_OS/$NERL_ARCH $why" \
                "Choose another version (--onnx-version) or use your own build: --onnx-root DIR (macOS: --onnx-from-brew)"
        fi
        nerl_onnx_install_tgz "$url" "$dest"
    fi
    [ "$before" = "$dest" ] || STEP_CHANGED=1
    local training=0
    if [ "$NERLNET_DRY_RUN" != 1 ]; then training="$(nerl_onnx_dir_training "$dest")"; fi
    nerl_onnx_write_env "$dest" "$version" "$label" "$training" download
    ONNX_SEL_ROOT="$dest"
    ONNX_SUMMARY="ONNX Runtime $version ($label) at $dest"
    onnx_finish
}

# ---- 7. Python ----
step_python()
{
    local venv extras existed=0
    venv="$(venv_path)"
    extras="${Extras:-$(default_extras)}"
    step_begin "Python environment ($extras)"
    if ! type nerl_pyenv_ensure >/dev/null 2>&1; then
        nerl_note "Python environment setup is not available yet (scripts/lib/pyenv.sh is missing) - skipped"
        nerl_step_done skipped
        return 0
    fi
    [ -d "$venv" ] && existed=1
    case "$venv/" in
        "$(nerl_libdir)"/*) nerl_mkdir_tracked "$(dirname "$venv")" python container ;;
    esac
    local before=""
    [ -f "$venv/pyvenv.cfg" ] && before="$(ls -l "$venv/pyvenv.cfg" 2>/dev/null)"
    nerl_pyenv_ensure "$venv" "$extras" || nerl_die "could not set up the Python environment at $venv"
    case "$venv/" in
        "$(nerl_libdir)"/*) nerl_manifest_add dir-owned "$venv" tree python ;;
        *)
            if [ "$existed" = 1 ] && ! nerl_manifest_has "$venv"; then nerl_manifest_add external "$venv" venv python
            else nerl_manifest_add dir-owned "$venv" tree python; fi ;;
    esac
    VENV_FINAL="$venv"
    if [ "$existed" = 0 ] || [ "$before" != "$(ls -l "$venv/pyvenv.cfg" 2>/dev/null)" ]; then STEP_CHANGED=1; fi
    step_end
}

# ---- 8. Apps ----
step_apps()
{
    step_begin "Desktop apps (NerlDesigner, NerlWorld)"
    if ! type nerl_apps_install >/dev/null 2>&1; then
        nerl_note "app installation is not available yet (scripts/lib/apps.sh is missing) - skipped;"
        nerl_note "the nerldesigner/nerlworld commands build and start the apps from the checkout"
        nerl_step_done skipped
        return 0
    fi
    nerl_apps_install "$(nerl_prefix)" "$Desktop" || { nerl_warn "the desktop apps could not be installed"; STEP_WARN=1; }
    STEP_CHANGED=1
    step_end
}

# ---- 9. commands, env files, install.conf ----
write_install_conf()
{
    local conf udir
    conf="$(nerl_install_conf_path)"
    udir="$(nerl_user_dir)"
    nerl_mkdir_tracked "$udir" core container
    local before=""
    [ -f "$conf" ] && before="$(cat "$conf")"
    local old_schema
    old_schema="$(nerl_install_conf_get NERLNET_INSTALL_SCHEMA 2>/dev/null || true)"
    if [ -n "$old_schema" ] && [ "$old_schema" != "$NERLNET_INSTALL_SCHEMA_VERSION" ]; then
        nerl_info "install.conf schema $old_schema -> $NERLNET_INSTALL_SCHEMA_VERSION"
    fi
    nerl_install_conf_set NERLNET_INSTALL_SCHEMA "$NERLNET_INSTALL_SCHEMA_VERSION"
    nerl_install_conf_set NERLNET_VERSION "$NERLNET_VERSION_STR"
    nerl_install_conf_set NERLNET_INSTALL_MODE checkout
    nerl_install_conf_set NERLNET_HOME "$NERLNET_REPO"
    nerl_install_conf_set NERLNET_PREFIX "$(nerl_prefix)"
    nerl_install_conf_set NERLNET_INFRA "$Infra"
    nerl_install_conf_set NERLNET_VENV_PATH "${VENV_FINAL:-$(venv_path)}"
    nerl_install_conf_set NERLNET_TORCH_ROOT "${TORCH_FINAL_ROOT:-$(nerl_install_conf_get NERLNET_TORCH_ROOT 2>/dev/null || true)}"
    nerl_install_conf_set NERLNET_ONNX_ROOT "${ONNX_FINAL_ROOT:-$(nerl_install_conf_get NERLNET_ONNX_ROOT 2>/dev/null || true)}"
    nerl_manifest_add file "$conf" - core
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        if [ "$before" != "$(cat "$conf")" ]; then STEP_CHANGED=1; nerl_ok "wrote $conf"; else nerl_note "unchanged: $conf"; fi
    fi
}

step_commands()
{
    step_begin "Commands and environment files"
    local bindir data home libdir
    bindir="$(nerl_bindir)"; data="$(nerl_datadir)"; home="$NERLNET_REPO"; libdir="$(nerl_libdir)"
    write_generated "$bindir/nerlnet" 755 core gen_wrapper_nerlnet "$home"
    write_generated "$bindir/nerldesigner" 755 core gen_wrapper_app "$home" "$libdir" nerldesigner NerlDesigner.sh
    write_generated "$bindir/nerlworld" 755 core gen_wrapper_app "$home" "$libdir" nerlworld NerlWorld.sh
    write_generated "$data/nerlnet-env.sh" 644 core gen_env_sh "$(nerl_prefix)"
    write_generated "$data/nerlnet-env.fish" 644 core gen_env_fish "$(nerl_prefix)"
    write_install_conf
    if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_write_build_conf NERLNET_INFRA "$Infra"; fi
    step_end
}

# ---- 10. PATH ----
rc_block_content()
{
    local env_file="$1"
    printf '# >>> %s >>>\n' "$RC_MARKER"
    printf '# Added by NerlnetInstall.sh (removed by: nerlnet uninstall). Puts %s on PATH.\n' "$(nerl_bindir)"
    printf 'if [ -f %s ]; then . %s; fi\n' "$(squote "$env_file")" "$(squote "$env_file")"
    printf '# <<< %s <<<\n' "$RC_MARKER"
}

# Ensure the rc block in FILE (replaced when its content differs).
rc_block_install()
{
    local file="$1" env_file="$2" want cur tmp
    want="$(rc_block_content "$env_file")"
    if [ -f "$file" ]; then
        cur="$(awk -v b="# >>> $RC_MARKER >>>" -v e="# <<< $RC_MARKER <<<" '$0 == b { s = 1 } s { print } s && $0 == e { s = 0 }' "$file")"
        if [ "$cur" = "$want" ]; then
            nerl_note "unchanged: PATH block in $file"
            nerl_manifest_add rc-block "$file" "$RC_MARKER" path
            return 0
        fi
    fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_info "[dry-run] would add the PATH block to $file"; return 0; fi
    if [ -n "${cur:-}" ]; then nerl_rc_block_remove "$file" "$RC_MARKER"; fi
    nerl_mkdir_tracked "$(dirname "$file")" path container
    if [ -s "$file" ] && [ -n "$(tail -c 1 "$file")" ]; then printf '\n' >> "$file"; fi
    printf '%s\n' "$want" >> "$file"
    nerl_manifest_add rc-block "$file" "$RC_MARKER" path
    STEP_CHANGED=1; PATH_CHANGED=1
    nerl_ok "added the PATH block to $file"
}

step_path()
{
    step_begin "Shell PATH ($ModifyPath)"
    local rc shell_name env_file
    shell_name="$(basename "${SHELL:-sh}")"
    if [ "$ModifyPath" = no ]; then
        if path_has_bindir; then nerl_note "$(nerl_bindir) is already on PATH"; else nerl_note "not modifying shell files (--modify-path no)"; fi
        nerl_step_done skipped; return 0
    fi
    if [ "$ModifyPath" = ask ] && path_has_bindir; then
        nerl_note "$(nerl_bindir) is already on PATH"
        nerl_step_done skipped; return 0
    fi
    if ! rc="$(rc_file_for_shell "$shell_name")"; then
        nerl_warn "unknown shell '$shell_name': add $(nerl_bindir) to PATH yourself (or source $(nerl_datadir)/nerlnet-env.sh)"
        STEP_WARN=1; step_end; return 0
    fi
    if [ "$ModifyPath" = ask ] && ! nerl_confirm "Add $(nerl_bindir) to PATH in $rc?" y; then
        nerl_note "not modified; source $(nerl_datadir)/nerlnet-env.sh to use the commands"
        nerl_step_done skipped; return 0
    fi
    if [ "$shell_name" = fish ]; then
        write_generated "$rc" 644 path gen_rc_fish
        [ "$STEP_CHANGED" = 1 ] && PATH_CHANGED=1
    else
        env_file="$(nerl_datadir)/nerlnet-env.sh"
        rc_block_install "$rc" "$env_file"
    fi
    step_end
}

gen_rc_fish()
{
    printf '# Added by NerlnetInstall.sh (removed by: nerlnet uninstall).\n'
    printf 'if test -f %s\n    source %s\nend\n' "$(squote "$(nerl_datadir)/nerlnet-env.fish")" "$(squote "$(nerl_datadir)/nerlnet-env.fish")"
}

# ---- 11. build ----
step_build()
{
    step_begin "Build the native libraries"
    local args=(--infra "$Infra" --yes)
    if [ "$JobsGiven" = 1 ] || [ "$JobsNum" != "$(nerl_default_jobs)" ]; then args[${#args[@]}]="--jobs"; args[${#args[@]}]="$JobsNum"; fi
    if [ -n "$BuildDirArg" ]; then args[${#args[@]}]="--build-dir"; args[${#args[@]}]="$BuildDirArg"; fi
    if [ -n "${NO_COLOR:-}" ]; then args[${#args[@]}]="--no-color"; fi
    if [ "$NERLNET_VERBOSE" = 1 ]; then args[${#args[@]}]="-v"; fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run "$NERLNET_REPO/NerlnetInstall.sh" build "${args[@]}"
        step_end; return 0
    fi
    # The build runs as its own process (strict mode, its own error handling); its
    # phases are printed as sub-steps of this step.
    if ! NERLNET_DRY_RUN=0 NERLNET_BUILD_NESTED=1 NERLNET_COMPONENT="$NERLNET_COMPONENT" \
        "$NERLNET_REPO/NerlnetInstall.sh" build "${args[@]}"; then
        nerl_error "the build failed - the installation itself is complete"
        nerl_hint "Fix the error above and run: nerlnet build --infra $Infra"
        STEP_WARN=1; step_end; return 0
    fi
    STEP_CHANGED=1
    # (the one-line installer runs 'nerlnet doctor' itself afterwards)
    if type nerl_doctor >/dev/null 2>&1 && [ "${NERLNET_INSTALL_NO_DOCTOR:-0}" != 1 ]; then
        nerl_info "Quick check (nerlnet doctor):"
        ( nerl_doctor ) || { nerl_warn "doctor reported problems - run: nerlnet doctor"; STEP_WARN=1; }
    fi
    step_end
}

# ----------------------------------------------------------------------------
# Plan screen
# ----------------------------------------------------------------------------
PLAN_KB=0
plan_add_kb() { PLAN_KB=$((PLAN_KB + $1)); }

# plan_torch_line / plan_onnx_line set PLAN_LINE (and add to PLAN_KB; no subshell).
plan_torch_line()
{
    local cur v
    if [ -n "$TorchRoot" ]; then PLAN_LINE="use existing $TorchRoot (external)"; return; fi
    if [ "$TorchFromPip" = 1 ]; then PLAN_LINE="use pip torch from the active Python"; return; fi
    cur="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
    if [ "$TorchForce" = 0 ] && [ -z "$TorchVersion" ] && [ -n "$cur" ] && nerl_torch_dir_valid "$cur"; then
        PLAN_LINE="keep $cur"; return
    fi
    v="${TorchVersion:-$(nerl_torch_default_version)}"
    local var="$TorchVariant" dl inst
    if [ "$var" = auto ]; then
        case "$NERL_OS:$NERL_ARCH" in
            macos:arm64) var=mps ;; macos:*|linux:x86_64) var=cpu ;; *) var=pip ;;
        esac
    fi
    read -r dl inst <<EOF
$(nerl_hw_size torch "$var")
EOF
    plan_add_kb $(( (dl + inst) * 1024 ))
    if [ "$var" = pip ]; then
        PLAN_LINE="$(nerl_hw_backend_text torch pip pip "$v") into $(nerl_torch_default_dir)"
    else
        PLAN_LINE="download $(nerl_hw_backend_text torch download "$var" "$v") into $(nerl_torch_default_dir)"
    fi
}

plan_onnx_line()
{
    local cur
    if [ -n "$OnnxRoot" ]; then PLAN_LINE="use existing $OnnxRoot (external)"; return; fi
    if [ "$OnnxFromBrew" = 1 ]; then PLAN_LINE="use Homebrew's onnxruntime (external)"; return; fi
    cur="$(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"
    if [ "$OnnxForce" = 0 ] && [ -z "$OnnxVersion" ] && [ -n "$cur" ] && nerl_onnx_dir_valid "$cur"; then
        PLAN_LINE="keep $cur"; return
    fi
    local var="$OnnxVariant" v dl inst
    v="${OnnxVersion:-$(nerl_onnx_default_version)}"
    if [ "$OnnxTraining" = 1 ]; then var=training; v="${OnnxVersion:-$NERLNET_ONNX_TRAINING_VERSION}"
    elif [ "$var" = auto ]; then case "$NERL_OS:$NERL_ARCH" in macos:arm64) var=coreml ;; *) var=cpu ;; esac
    elif [ "$var" = cuda ]; then var=cuda12; fi
    read -r dl inst <<EOF
$(nerl_hw_size onnx "$var")
EOF
    plan_add_kb $(( (dl + inst) * 1024 ))
    PLAN_LINE="download $(nerl_hw_backend_text onnx download "$var" "$v") into $(nerl_onnx_default_dir)"
}

show_plan()
{
    local free need venv
    venv="$(venv_path)"
    printf '\n%sInstallation plan%s\n' "$C_BOLD" "$C_RESET"
    nerl_kv "Checkout" "$NERLNET_REPO (Nerlnet $NERLNET_VERSION_STR)"
    nerl_kv "Prefix" "$(nerl_prefix)   (commands in $(nerl_bindir))"
    nerl_kv "User dir" "$(nerl_user_dir)   (install.conf; your settings are kept)"
    nerl_kv "Backends" "$Infra   (from $InfraOrigin)"
    nerl_kv "System pkgs" "$SystemDeps"
    if [ "$ErlangFromSource" = 1 ]; then nerl_kv "Erlang/OTP" "build $OTP_VERSION into $(tools_dir)"; plan_add_kb 800000; fi
    if [ "$CmakeBinary" = 1 ]; then nerl_kv "CMake" "install $CMAKE_BIN_VERSION into $(tools_dir)"; plan_add_kb 200000; fi
    if want_torch; then plan_torch_line; nerl_kv "libtorch" "$PLAN_LINE"; fi
    if want_onnx; then plan_onnx_line; nerl_kv "ONNX Runtime" "$PLAN_LINE"; fi
    if [ "$DoPython" = 1 ]; then
        nerl_kv "Python" "venv $venv (extras: ${Extras:-$(default_extras)})"
        [ -d "$venv" ] || plan_add_kb 1200000
    else
        nerl_kv "Python" "skip"
    fi
    if [ "$Apps" = 1 ]; then nerl_kv "Apps" "NerlDesigner + NerlWorld (desktop entries: $([ "$Desktop" = 1 ] && echo yes || echo no))"; plan_add_kb 150000
    else nerl_kv "Apps" "skip (wrappers start them from the checkout)"; fi
    case "$ModifyPath" in
        yes) nerl_kv "Shell PATH" "add $(nerl_bindir) to $(rc_file_for_shell "$(basename "${SHELL:-sh}")" 2>/dev/null || echo 'your shell rc file')" ;;
        no) nerl_kv "Shell PATH" "$(path_has_bindir && echo "$(nerl_bindir) is already on PATH" || echo "not changed (source $(nerl_datadir)/nerlnet-env.sh)")" ;;
        *) nerl_kv "Shell PATH" "$ModifyPath" ;;
    esac
    if [ "$DoBuild" = 1 ]; then nerl_kv "Build" "nerlnet build --infra $Infra (-j $JobsNum) into $(nerl_abspath "${NERLNET_BUILD_DIR:-$NERLNET_REPO/build/release}")"; plan_add_kb 400000; else nerl_kv "Build" "skip (--no-build)"; fi
    free="$(free_kb "$(nerl_prefix)")"
    need=$((PLAN_KB + 50000))
    if [ -n "$free" ]; then
        nerl_kv "Disk" "about $(fmt_mb "$need") needed, $(fmt_mb "$free") free on the prefix filesystem"
        if [ "$free" -lt "$need" ]; then
            if [ "$Force" = 1 ]; then nerl_warn "not enough free disk space (continuing because of --force)"
            else nerl_die "not enough free disk space: about $(fmt_mb "$need") needed, $(fmt_mb "$free") free" \
                "Free space (nerlnet prune), choose another --prefix, or use --force to try anyway"; fi
        fi
    fi
    printf '\n'
}

# ----------------------------------------------------------------------------
# Commands
# ----------------------------------------------------------------------------
count_install_steps()
{
    local n=0
    [ "$SystemDeps" = install ] && n=$((n + 1))
    legacy_scan && n=$((n + 1))
    n=$((n + 2))                                   # submodules, rebar3
    [ "$ErlangFromSource" = 1 ] && n=$((n + 1))
    [ "$CmakeBinary" = 1 ] && n=$((n + 1))
    want_torch && n=$((n + 1))
    want_onnx && n=$((n + 1))
    [ "$DoPython" = 1 ] && n=$((n + 1))
    [ "$Apps" = 1 ] && n=$((n + 1))
    n=$((n + 2))                                   # commands, PATH
    [ "$DoBuild" = 1 ] && n=$((n + 1))
    echo "$n"
}

cmd_install()
{
    guard_root
    if [ "$PrintDetection" = 1 ]; then
        NERL_SUMMARY_ON_EXIT=0
        nerl_hw_detect; nerl_hw_recommend
        nerl_hw_print_detected; nerl_hw_print_recommendation
        printf '\n'; nerl_hw_dump
        return 0
    fi
    if [ "$SystemDeps" != print ]; then nerl_banner "Nerlnet $NERLNET_VERSION_STR - guided installation"; fi
    print_deprecations
    if [ "$SystemDeps" = print ]; then
        local need_erl=1 need_cmake=1
        [ "$ErlangFromSource" = 1 ] && need_erl=0
        [ "$CmakeBinary" = 1 ] && need_cmake=0
        NERL_SUMMARY_ON_EXIT=0
        resolve_apps
        nerl_sysdeps_run print "$need_erl" "$need_cmake" "$ErlangFromSource" "$Apps"
        return 0
    fi
    nerl_kv "Checkout" "$NERLNET_REPO"
    nerl_kv "Install into" "$(nerl_prefix)   (Nerlnet never needs root)"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_warn "dry-run: nothing will be changed; commands are printed instead"; fi
    if can_ask && ! backend_flags_given; then
        nerl_note "Detecting this machine to recommend the right libtorch / ONNX Runtime builds..."
    fi
    choose_infra
    resolve_apps
    resolve_modify_path

    # Erlang first (on old distributions the package is too old), then the other
    # system packages - before anything is changed.
    offer_erlang_from_source
    # --system-deps install that cannot install anything here (Linux, no terminal to
    # confirm sudo, not root in a container) fails now, before anything is written.
    local deps_early=0
    if [ "$SystemDeps" = install ] && ! nerl_is_macos && ! { [ "$(id -u)" -eq 0 ] && nerl_in_docker; } \
        && ! { [ -t 0 ] && [ -t 1 ]; }; then deps_early=1; fi
    if [ "$SystemDeps" = check ] || [ "$deps_early" = 1 ]; then
        printf '\n%sSystem packages%s\n' "$C_BOLD" "$C_RESET"
        local need_erl=1 need_cmake=1 rc=0
        [ "$ErlangFromSource" = 1 ] && need_erl=0
        [ "$CmakeBinary" = 1 ] && need_cmake=0
        nerl_sysdeps_run check "$need_erl" "$need_cmake" "$ErlangFromSource" "$Apps" || rc=$?
        if [ "$rc" -eq 2 ]; then NERL_SUMMARY_ON_EXIT=0; exit 2; fi
    fi
    if legacy_scan; then
        printf '\n'; nerl_warn "a pre-1.7 installation was found (it is cleaned up during the install):"; legacy_describe
    fi

    show_plan
    if [ "$NERLNET_DRY_RUN" != 1 ] && ! nerl_confirm "Proceed with the installation?" y; then
        nerl_info "Nothing was changed."
        NERL_SUMMARY_ON_EXIT=0
        return 0
    fi

    acquire_lock
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        NERLNET_LOG_FILE="$(nerl_datadir)/install.log"
        export NERLNET_LOG_FILE
        nerl__logf info "=== install $NERLNET_VERSION_STR from $NERLNET_REPO (prefix $(nerl_prefix), infra $Infra) ==="
        nerl_manifest_add file "$NERLNET_LOG_FILE" - core
    fi

    NERL_STEP_TOTAL="$(count_install_steps)"
    if [ "$SystemDeps" = install ]; then step_system_deps; fi
    step_legacy
    step_submodules
    if [ "$ErlangFromSource" = 1 ]; then step_erlang_from_source; fi
    if [ "$CmakeBinary" = 1 ]; then step_cmake_binary; fi
    step_rebar3
    if want_torch; then step_torch; fi
    if want_onnx; then step_onnx; fi
    if [ "$DoPython" = 1 ]; then step_python; fi
    if [ "$Apps" = 1 ]; then step_apps; fi
    step_commands
    step_path
    if [ "$DoBuild" = 1 ]; then step_build; fi

    NERL_SUMMARY_ON_EXIT=0
    nerl_print_summary "Install summary"
    printf '\n'
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_info "${C_BOLD}Dry run finished - nothing was changed.${C_RESET} Re-run without --dry-run to install."
        return 0
    fi
    install_final_report
}

install_final_report()
{
    local bindir venv home="$NERLNET_REPO" ex
    bindir="$(nerl_bindir)"
    nerl_ok "${C_BOLD}Nerlnet $NERLNET_VERSION_STR is installed${C_RESET} (backends: $Infra)"
    nerl_kv "Checkout" "$home"
    if [ -n "$TORCH_SUMMARY" ]; then nerl_kv "libtorch" "$TORCH_SUMMARY"; fi
    if [ -n "$ONNX_SUMMARY" ]; then nerl_kv "ONNX Runtime" "$ONNX_SUMMARY"; fi
    if [ "$DoPython" = 1 ]; then
        venv="${VENV_FINAL:-$(venv_path)}"
        nerl_kv "Python" "$venv (extras: ${Extras:-$(default_extras)})"
    fi
    if [ "$DoBuild" = 1 ]; then nerl_kv "Native libs" "$(nerl_built_backends 2>/dev/null || true) in ${NERLNET_BUILD_DIR:-$home/build/release}"; fi
    nerl_kv "Commands" "$bindir/nerlnet, nerldesigner, nerlworld"
    if [ "$Apps" = 1 ]; then
        if nerl_is_macos && [ "$Desktop" = 1 ]; then nerl_kv "Desktop apps" "$HOME/Applications/NerlDesigner.app, NerlWorld.app"
        elif [ "$Desktop" = 1 ]; then nerl_kv "Desktop apps" "NerlDesigner, NerlWorld (applications menu)"
        else nerl_kv "Desktop apps" "$(nerl_libdir)/apps"; fi
    fi
    nerl_kv "Registry" "$(nerl_install_conf_path)   (uninstall: nerlnet uninstall)"
    nerl_kv "Log" "$(nerl_datadir)/install.log"

    printf '\n%sNext steps%s\n' "$C_BOLD" "$C_RESET"
    local n=1 bd=""
    if [ -n "$BuildDirArg" ] && [ "$BuildDirArg" != "$home/build/release" ]; then bd=" --build-dir $(nerl_quote_cmd "$BuildDirArg")"; fi
    if ! path_has_bindir; then
        if [ "$PATH_CHANGED" = 1 ] || [ -n "$(nerl_manifest_entries path)" ]; then
            printf '  %d. Open a new terminal (or run: . %s)\n' "$n" "$(nerl_datadir)/nerlnet-env.sh"
        else
            printf '  %d. Put the commands on PATH: . %s   (or re-run with --modify-path yes)\n' "$n" "$(nerl_datadir)/nerlnet-env.sh"
        fi
        n=$((n + 1))
    fi
    if [ "$DoBuild" = 0 ]; then printf '  %d. nerlnet build --infra %s        # build the native libraries\n' "$n" "$Infra"; n=$((n + 1)); fi
    printf '  %d. nerlnet doctor%s                      # verify the installation\n' "$n" "$bd"; n=$((n + 1))
    printf '  %d. nerlnet run daemon start --device-ip 127.0.0.1%s   # start Nerlnet on this machine\n' "$n" "$bd"; n=$((n + 1))
    ex="$home/examples/local_single_machine"
    if [ -d "$ex" ]; then
        printf '  %d. nerlnet world %s   # first experiment: press Run\n' "$n" "$(nerl_quote_cmd "$ex")"; n=$((n + 1))
    fi
    if [ "$DoPython" = 1 ]; then printf '  %d. nerlnet jupyter                     # or drive experiments from Python notebooks\n' "$n"; n=$((n + 1)); fi
    printf '  %d. nerlnet designer                    # design your own workers and clusters\n' "$n"
    printf '\n  %sGuide: https://leondavi.github.io/NErlNet/get-started.html · docs/Install.md%s\n' "$C_DIM" "$C_RESET"
}

# ---- --purge helpers ----
# Datasets downloaded by the Python package: $NERLNET_DATA_DIR, else <cache>/data.
purge_data_dir()
{
    if [ -n "${NERLNET_DATA_DIR:-}" ]; then nerl_abspath "$NERLNET_DATA_DIR"; else printf '%s/data' "$(nerl_cache_dir)"; fi
}

# Runtime root directory to delete (the nerlnet/ parent of .../nerlnet/run), or nothing
# when NERLNET_RUNTIME_DIR points somewhere of the user's choosing.
purge_runtime_root()
{
    local rt
    [ -z "${NERLNET_RUNTIME_DIR:-}" ] || return 0
    rt="$(nerl_runtime_dir)"
    case "$rt" in
        */nerlnet/run) dirname "$rt" ;;
        */nerlnet-[0-9]*) printf '%s\n' "$rt" ;;
    esac
}

size_of() { if [ -e "$1" ] && [ ! -L "$1" ]; then fmt_mb "$(dir_kb "$1")"; else echo "-"; fi; }

# Delete PATH without ever following symlinks: a symlink is removed itself (its target is
# kept); a directory is removed with rm -rf, which does not descend into symlinks.
purge_path()
{
    local p="$1"
    if [ -L "$p" ]; then
        nerl_note "$p is a symlink - removing the link only (its target is kept)"
        nerl_run rm -f "$p"
        return 0
    fi
    [ -e "$p" ] || return 0
    if ! nerl_manifest_path_safe "$p"; then nerl_warn "not deleting $p (unsafe path)"; return 1; fi
    nerl_run rm -rf "$p"
}

uninstall_selected()  # uninstall_selected COMPONENT -> 0 when this component is removed
{
    local c="$1"
    if [ -n "$UninstallComponents" ]; then
        case ",$UninstallComponents," in *",$c,"*) return 0 ;; esac
        return 1
    fi
    if [ "$KeepDeps" = 1 ]; then case "$c" in torch|onnx|tools) return 1 ;; esac; fi
    if [ "$KeepVenv" = 1 ] && [ "$c" = python ]; then return 1; fi
    return 0
}

cmd_uninstall()
{
    guard_root
    nerl_banner "Nerlnet - uninstall"
    print_deprecations
    NERL_SUMMARY_ON_EXIT=0
    local manifest conf full=1 udir sdir cdir
    manifest="$(nerl_manifest_file)"
    conf="$(nerl_install_conf_path)"
    udir="$(nerl_user_dir)"; sdir="$(nerl_state_dir)"; cdir="$(nerl_cache_dir)"
    if [ -n "$UninstallComponents" ] || [ "$KeepDeps" = 1 ] || [ "$KeepVenv" = 1 ]; then full=0; fi
    [ "$NERLNET_DRY_RUN" = 1 ] && nerl_warn "dry-run: nothing will be changed"

    printf '%sUninstall plan%s\n' "$C_BOLD" "$C_RESET"
    nerl_kv "Prefix" "$(nerl_prefix)"
    if [ -f "$manifest" ]; then
        local c n
        for c in core path tools torch onnx python apps desktop; do
            n="$(nerl_manifest_entries "$c" | awk -F '\t' '$1 != "external"' | grep -c . || true)"
            [ "$n" -gt 0 ] || continue
            if uninstall_selected "$c"; then nerl_kv "remove" "$c ($n items)"; else nerl_kv "keep" "$c ($n items)"; fi
        done
        nerl_manifest_entries | awk -F '\t' '$1 == "external" { print $2 }' | while IFS= read -r c; do nerl_kv "keep" "$c (external)"; done
    else
        nerl_info "No installation manifest at $manifest - nothing recorded to remove."
    fi
    local datadir rtroot purge_data=0
    datadir="$(purge_data_dir)"; rtroot="$(purge_runtime_root)"
    if [ "$Purge" = 1 ]; then
        nerl_kv "purge" "$udir  (settings, json; $(size_of "$udir"))"
        nerl_kv "purge" "$sdir  (state, logs; $(size_of "$sdir"))"
        nerl_kv "purge" "$cdir  (cache; $(size_of "$cdir") incl. datasets)"
        if [ -n "$rtroot" ]; then nerl_kv "purge" "$rtroot  (runtime files; $(size_of "$rtroot"))"; fi
        if [ -e "$datadir" ]; then
            case "$datadir/" in
                "$cdir"/*) nerl_kv "datasets" "$datadir  ($(size_of "$datadir")) - asked separately" ;;
                *) nerl_kv "keep" "$datadir  (NERLNET_DATA_DIR, datasets outside the cache; delete it yourself)" ;;
            esac
        fi
    else
        nerl_kv "keep" "$udir/settings.json, $udir/json (use --purge to delete)"
    fi
    [ "$PurgeBuild" = 1 ] && nerl_kv "purge" "$NERLNET_REPO/build"
    printf '\n'
    if [ ! -f "$manifest" ] && [ "$Purge" = 0 ] && [ "$PurgeBuild" = 0 ]; then return 0; fi
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        nerl_confirm "Proceed with the uninstall?" n || { nerl_info "Nothing was changed."; return 0; }
        if [ "$Purge" = 1 ] && [ "$NERLNET_ASSUME_YES" != 1 ]; then
            nerl_confirm "--purge also deletes your settings and JSON files in $udir. Really delete them?" n || { nerl_info "Nothing was changed."; return 0; }
        fi
        if [ "$Purge" = 1 ] && [ -e "$datadir" ] && [ ! -L "$datadir" ]; then
            case "$datadir/" in "$cdir"/*)
                if nerl_confirm "Also delete the downloaded datasets in $datadir ($(size_of "$datadir"))?" n; then purge_data=1
                else nerl_info "Keeping the datasets in $datadir"; fi ;;
            esac
        fi
    else
        purge_data=1
    fi
    if [ -f "$manifest" ]; then acquire_lock; fi

    # Apps first (their own uninstaller may know more than the manifest).
    if type nerl_apps_uninstall >/dev/null 2>&1 && { uninstall_selected apps || uninstall_selected desktop; } && [ -f "$manifest" ]; then
        nerl_apps_uninstall || nerl_warn "the app uninstaller reported a problem"
    fi

    local kept=0 removed=0 remaining=""
    if [ -f "$manifest" ]; then
        local kind path meta comp
        while IFS="$NERL_TAB" read -r kind path meta comp; do
            [ -n "$kind" ] || continue
            uninstall_selected "$comp" || continue
            # install.conf goes last: it is how a later run finds this prefix.
            if [ "$full" = 1 ] && [ "$path" = "$conf" ]; then continue; fi
            # The metadata directory and its parents go last (after the manifest itself).
            if [ "$full" = 1 ] && [ "$kind" = dir-owned ] && [ "$meta" = container ]; then
                case "$(nerl_datadir)/" in "$path"/*) remaining="$remaining$path
"; continue ;; esac
            fi
            if nerl_manifest_undo "$kind" "$path" "$meta" "$Force"; then
                nerl_manifest_remove "$path"; removed=$((removed + 1))
            else
                if [ "$kind" = dir-owned ] && [ "$meta" = container ]; then remaining="$remaining$path
"; else kept=$((kept + 1)); fi
            fi
        done <<EOF
$(nerl_manifest_entries_reversed "")
EOF
    fi

    # Per-checkout env files when a dependency component is removed on its own.
    if [ "$full" = 0 ] && [ "$NERLNET_DRY_RUN" != 1 ]; then
        if uninstall_selected torch && [ -n "$UninstallComponents" ]; then
            local r; r="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
            if [ -n "$r" ] && [ ! -d "$r" ]; then rm -f "$NERLNET_TORCH_ENV_FILE"; nerl_ok "removed $NERLNET_TORCH_ENV_FILE"; fi
        fi
        if uninstall_selected onnx && [ -n "$UninstallComponents" ]; then
            local o; o="$(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"
            if [ -n "$o" ] && [ ! -d "$o" ]; then rm -f "$NERLNET_ONNX_ENV_FILE"; nerl_ok "removed $NERLNET_ONNX_ENV_FILE"; fi
        fi
    fi

    if [ "$full" = 1 ]; then
        # The manifest is complete only when nothing was kept.
        if [ "$kept" -eq 0 ] && nerl_manifest_has "$conf"; then
            if nerl_manifest_undo file "$conf" - 0; then nerl_manifest_remove "$conf"; removed=$((removed + 1)); fi
        elif [ "$kept" -gt 0 ]; then
            nerl_note "kept $conf so that 'nerlnet uninstall --force' finds this installation"
        fi
        if [ "$kept" -eq 0 ] && [ "$NERLNET_DRY_RUN" != 1 ]; then
            release_lock
            local left
            left="$(nerl_manifest_entries | awk -F '\t' '!($1 == "dir-owned" && $3 == "container")' | grep -c . || true)"
            if [ "$left" -eq 0 ]; then rm -f "$manifest" "$(nerl_datadir)/install.log"; fi
        fi
        local p
        while IFS= read -r p; do
            [ -n "$p" ] || continue
            if nerl_manifest_undo dir-owned "$p" container 0; then nerl_manifest_remove "$p"; fi
        done <<EOF
$remaining
EOF
    fi

    if [ "$Purge" = 1 ]; then
        local d rt
        rt="$(nerl_runtime_dir)"
        for d in "$udir" "$sdir" "$(nerl_libdir)/libtorch/.downloads" "$(nerl_libdir)/onnxruntime/.downloads"; do
            purge_path "$d" || true
        done
        # The cache: everything, or everything but data/ when the datasets are kept.
        if [ "$purge_data" = 1 ] || [ -L "$cdir" ] || [ ! -e "$datadir" ]; then
            purge_path "$cdir" || true
        elif [ -d "$cdir" ]; then
            for d in "$cdir"/* "$cdir"/.[!.]*; do
                [ -e "$d" ] || [ -L "$d" ] || continue
                [ "$d" = "$datadir" ] && continue
                purge_path "$d" || true
            done
        fi
        if [ -n "$rtroot" ]; then purge_path "$rtroot" || true; fi
        # Empty Nerlnet directories left in the prefix.
        for d in "$(nerl_libdir)/libtorch" "$(nerl_libdir)/onnxruntime" "$(nerl_libdir)" "$(nerl_datadir)"; do
            if [ -d "$d" ] && [ -z "$(ls -A "$d" 2>/dev/null)" ]; then nerl_run rmdir "$d"; fi
        done
        # Parents of the state/cache/runtime directories that are now empty (e.g. ~/.cache
        # created for the download cache): rmdir only, up to (not including) $HOME.
        for d in "$(dirname "$sdir")" "$(dirname "$cdir")" "$(dirname "$(dirname "$rt")")"; do
            while [ -n "$d" ] && [ "$d" != "$HOME" ] && [ "$d" != "/" ]; do
                case "$d/" in "$HOME"/*) ;; *) break ;; esac
                if ! { [ -d "$d" ] && [ -z "$(ls -A "$d" 2>/dev/null)" ]; }; then break; fi
                nerl_run rmdir "$d" 2>/dev/null || break
                d="$(dirname "$d")"
            done
        done
    fi
    if [ "$PurgeBuild" = 1 ] && [ -d "$NERLNET_REPO/build" ]; then
        if [ "$NERLNET_DRY_RUN" = 1 ] || [ "$NERLNET_ASSUME_YES" = 1 ] || nerl_confirm "Delete $NERLNET_REPO/build?" n; then
            nerl_run rm -rf "$NERLNET_REPO/build"
        fi
    fi

    printf '\n'
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_info "Dry run finished - nothing was changed."; return 0; fi
    if [ "$kept" -gt 0 ]; then
        nerl_warn "$kept item(s) were kept (see the warnings above); re-run with --force to remove them"
    fi
    nerl_ok "Uninstall finished ($removed item(s) removed)"
    if [ "$Purge" = 0 ] && [ "$full" = 1 ]; then nerl_note "your settings and JSON files in $udir were kept (--purge deletes them)"; fi
    if [ -d "$NERLNET_REPO/build" ] && [ "$PurgeBuild" = 0 ] && [ "$full" = 1 ]; then nerl_note "the checkout's build/ directory was kept (--purge-build deletes it)"; fi
    if legacy_scan; then nerl_note "pre-1.7 leftovers exist: run 'nerlnet migrate'"; fi
}

cmd_status()
{
    NERL_SUMMARY_ON_EXIT=0
    local conf home installed=0
    conf="$(nerl_install_conf_path)"
    printf '%sNerlnet %s%s  (checkout %s)\n' "$C_BOLD" "$NERLNET_VERSION_STR" "$C_RESET" "$NERLNET_REPO"
    if [ -f "$conf" ]; then installed=1; fi
    nerl_kv "Installed" "$([ "$installed" = 1 ] && echo "yes ($conf)" || echo "no - run ./NerlnetInstall.sh")"
    if [ "$installed" = 1 ]; then
        home="$(nerl_install_conf_get NERLNET_HOME || true)"
        nerl_kv "Home" "$home$([ "$home" = "$NERLNET_REPO" ] || printf ' %s(another checkout)%s' "$C_YELLOW" "$C_RESET")"
        nerl_kv "Version" "$(nerl_install_conf_get NERLNET_VERSION || true) (installed), $NERLNET_VERSION_STR (checkout)"
        nerl_kv "Mode" "$(nerl_install_conf_get NERLNET_INSTALL_MODE || true)"
        nerl_kv "Backends" "$(nerl_install_conf_get NERLNET_INFRA || true)"
        nerl_kv "libtorch" "$(nerl_install_conf_get NERLNET_TORCH_ROOT || true)"
        nerl_kv "ONNX Runtime" "$(nerl_install_conf_get NERLNET_ONNX_ROOT || true)"
        nerl_kv "Venv" "$(nerl_install_conf_get NERLNET_VENV_PATH || true)"
    fi
    nerl_kv "Prefix" "$(nerl_prefix)"
    nerl_kv "On PATH" "$(path_has_bindir && echo yes || echo "no ($(nerl_bindir); source $(nerl_datadir)/nerlnet-env.sh)")"
    if [ -f "$(nerl_manifest_file)" ]; then
        local summary
        summary="$(nerl_manifest_entries | awk -F '\t' '{ n[$4]++ } END { for (c in n) printf "%s:%d ", c, n[c] }')"
        nerl_kv "Manifest" "$(nerl_manifest_entries | grep -c .) entries ($summary)"
    else
        nerl_kv "Manifest" "none"
    fi
    nerl_kv "State" "$(nerl_state_dir)"
    nerl_kv "Cache" "$(nerl_cache_dir)"
    nerl_kv "Runtime" "$(nerl_runtime_dir)"
    if legacy_scan; then nerl_kv "Legacy" "${C_YELLOW}pre-1.7 link found ($NERLNET_LEGACY_LIB_DIR) - run: nerlnet migrate${C_RESET}"; fi
    return 0
}

cmd_doctor()
{
    NERL_SUMMARY_ON_EXIT=0
    if ! type nerl_doctor >/dev/null 2>&1; then
        nerl_warn "nerlnet doctor is not available yet in this checkout (scripts/lib/doctor.sh is missing)"
        nerl_hint "Use 'nerlnet status' for now."
        return 0
    fi
    local rc=0
    nerl_doctor ${CommandArgs[@]+"${CommandArgs[@]}"} || rc=$?
    if [ "$rc" -ne 0 ]; then exit 3; fi
    return 0
}

cmd_env()
{
    NERL_SUMMARY_ON_EXIT=0
    local sh="${EnvShell:-$(basename "${SHELL:-sh}")}" prefix
    prefix="$(nerl_prefix)"
    case "$sh" in
        fish) gen_env_fish "$prefix" | grep -v '^#' ;;
        bash|zsh|sh|dash|ksh) gen_env_sh "$prefix" | grep -v '^#' ;;
        *) nerl_die "unsupported shell '$sh'" "Use --shell bash, zsh or fish" ;;
    esac
}

cmd_migrate()
{
    guard_root
    NERL_SUMMARY_ON_EXIT=0
    nerl_banner "Nerlnet - migrate from the pre-1.7 installation"
    [ "$NERLNET_DRY_RUN" = 1 ] && nerl_warn "dry-run: nothing will be changed"
    if legacy_migrate; then return 0; fi
    return 1
}

prune_candidates()  # prints "path<TAB>reason" for removable unused dependency directories
{
    local base keep_t keep_o d
    keep_t="$(nerl_install_conf_get NERLNET_TORCH_ROOT 2>/dev/null || true) $(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
    keep_o="$(nerl_install_conf_get NERLNET_ONNX_ROOT 2>/dev/null || true) $(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"
    for base in "$(nerl_torch_default_dir)" "$(nerl_onnx_default_dir)"; do
        [ -d "$base" ] || continue
        for d in "$base"/* "$base"/.downloads "$base"/.extract-*; do
            [ -d "$d" ] || continue
            case " $keep_t $keep_o " in *" $d "*) continue ;; esac
            case "$(nerl_manifest_get "$d" 2>/dev/null || true)" in external*) continue ;; esac
            printf '%s\t%s\n' "$d" "not used by the current configuration"
        done
    done
}

cmd_prune()
{
    guard_root
    NERL_SUMMARY_ON_EXIT=0
    nerl_banner "Nerlnet - prune"
    [ "$NERLNET_DRY_RUN" = 1 ] && nerl_warn "dry-run: nothing will be changed"
    local cands d kb total=0 any=0 target="$NERLNET_REPO/src_rs/target" dl
    cands="$(prune_candidates)"
    printf '%sUnused libtorch / ONNX Runtime versions%s (--unused-deps)\n' "$C_BOLD" "$C_RESET"
    if [ -z "$cands" ]; then nerl_note "none"; fi
    while IFS="$NERL_TAB" read -r d _; do
        [ -n "$d" ] || continue
        kb="$(dir_kb "$d")"; total=$((total + ${kb:-0}))
        nerl_kv "$(fmt_mb "${kb:-0}")" "$d"
    done <<EOF
$cands
EOF
    dl="$(nerl_downloads_dir)"
    printf '%sDownload cache%s (--downloads)\n' "$C_BOLD" "$C_RESET"
    if [ -d "$dl" ] && [ -n "$(ls -A "$dl" 2>/dev/null)" ]; then nerl_kv "$(fmt_mb "$(dir_kb "$dl")")" "$dl"; else nerl_note "empty"; fi
    printf '%sRust build cache%s (--rust-target)\n' "$C_BOLD" "$C_RESET"
    if [ -d "$target" ]; then nerl_kv "$(fmt_mb "$(dir_kb "$target")")" "$target"; else nerl_note "none"; fi

    if [ "$PruneUnusedDeps" = 0 ] && [ "$PruneRustTarget" = 0 ] && [ "$PruneDownloads" = 0 ]; then
        printf '\n'; nerl_hint "Nothing removed. Choose what to free: --unused-deps, --downloads, --rust-target"
        return 0
    fi
    printf '\n'
    if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_confirm "Delete the selected items?" n || { nerl_info "Nothing was changed."; return 0; }; fi
    if [ "$PruneUnusedDeps" = 1 ] && [ -n "$cands" ]; then
        acquire_lock
        while IFS="$NERL_TAB" read -r d _; do
            [ -n "$d" ] || continue
            if nerl_manifest_path_safe "$d"; then nerl_run rm -rf "$d"; nerl_manifest_remove "$d"; any=1; fi
        done <<EOF
$cands
EOF
    fi
    if [ "$PruneDownloads" = 1 ] && [ -d "$dl" ]; then nerl_run rm -rf "$dl"; any=1; fi
    if [ "$PruneRustTarget" = 1 ] && [ -d "$target" ]; then nerl_run rm -rf "$target"; any=1; fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_info "Dry run finished - nothing was changed."
    elif [ "$any" = 1 ]; then nerl_ok "pruned"; else nerl_note "nothing to delete"; fi
}

cmd_upgrade()
{
    guard_root
    NERL_SUMMARY_ON_EXIT=0
    nerl_banner "Nerlnet - upgrade (checkout mode)"
    [ -e "$NERLNET_REPO/.git" ] || nerl_die "$NERLNET_REPO is not a git checkout" "Download the new release and run its NerlnetInstall.sh"
    nerl_have git || nerl_die "git is required to upgrade" "$(nerl_pkg_hint git git)"
    if [ -n "$(git -C "$NERLNET_REPO" status --porcelain --untracked-files=no 2>/dev/null)" ] && [ "$Force" != 1 ]; then
        nerl_die "the checkout has uncommitted changes" "Commit or stash them first (git stash), or use --force"
    fi
    local old new branch
    old="$NERLNET_VERSION_STR"
    nerl_run git -C "$NERLNET_REPO" fetch --tags origin
    if [ -n "$UpgradeTo" ]; then
        nerl_run git -C "$NERLNET_REPO" checkout "$UpgradeTo"
        branch="$(git -C "$NERLNET_REPO" symbolic-ref -q --short HEAD 2>/dev/null || true)"
        if [ -n "$branch" ] && git -C "$NERLNET_REPO" rev-parse -q --verify "@{u}" >/dev/null 2>&1; then
            nerl_run git -C "$NERLNET_REPO" merge --ff-only "@{u}"
        fi
    else
        branch="$(git -C "$NERLNET_REPO" symbolic-ref -q --short HEAD 2>/dev/null || true)"
        [ -n "$branch" ] || nerl_die "the checkout is on a detached HEAD" "Use --to <tag|branch>"
        nerl_run git -C "$NERLNET_REPO" pull --ff-only
    fi
    nerl_run git -C "$NERLNET_REPO" submodule update --init --recursive
    new="$(head -n 1 "$NERLNET_REPO/VERSION" 2>/dev/null | tr -d '[:space:]' || echo unknown)"
    nerl_info "Checkout version: $old -> $new"

    # Re-run the (possibly new) installer with the recorded choices.
    local args=(install "--prefix=$(nerl_prefix)")
    local infra="${Infra:-$(nerl_install_conf_get NERLNET_INFRA 2>/dev/null || true)}"
    [ -n "$infra" ] && args[${#args[@]}]="--infra=$infra"
    [ "$NERLNET_ASSUME_YES" = 1 ] && args[${#args[@]}]="--yes"
    [ "$NERLNET_DRY_RUN" = 1 ] && args[${#args[@]}]="--dry-run"
    [ "$DoBuild" = 0 ] && args[${#args[@]}]="--no-build"
    [ "$DoPython" = 0 ] && args[${#args[@]}]="--no-python"
    [ "$Apps" = 0 ] && args[${#args[@]}]="--no-apps"
    [ "$SystemDeps" != check ] && args[${#args[@]}]="--system-deps=$SystemDeps"
    [ -n "$ModifyPath" ] && args[${#args[@]}]="--modify-path=$ModifyPath"
    [ "$NERLNET_REQUIRE_CHECKSUMS" = 1 ] && args[${#args[@]}]="--require-checksums"
    nerl_info "Re-running the installation: ./NerlnetInstall.sh ${args[*]}"
    # (with --dry-run the child installer is a dry run too)
    "$NERLNET_REPO/NerlnetInstall.sh" "${args[@]}"
    if [ -n "$(prune_candidates)" ]; then nerl_note "older dependency versions are kept side by side: 'nerlnet prune --unused-deps' frees them"; fi
}

# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------
main()
{
    parse_args "$@"
    if [ "$Command" = build ]; then
        [ "${NERLNET_BUILD_NESTED:-0}" = 1 ] || NERLNET_COMPONENT="NERLNET BUILD"
        nerl_build_main ${BuildArgs[@]+"${BuildArgs[@]}"}
        return $?
    fi
    # Pin the prefix for this run (install.conf may be rewritten or removed meanwhile).
    NERLNET_PREFIX="$(nerl_prefix)"
    export NERLNET_PREFIX
    nerl_strict
    NERL_SUMMARY_ON_EXIT=1
    case "$Command" in
        install) cmd_install ;;
        uninstall) cmd_uninstall ;;
        doctor) cmd_doctor ;;
        status) cmd_status ;;
        upgrade) cmd_upgrade ;;
        prune) cmd_prune ;;
        env) cmd_env ;;
        migrate) cmd_migrate ;;
    esac
}

main "$@"
