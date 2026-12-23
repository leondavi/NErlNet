#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetInstall.sh - one-time setup of a Nerlnet device:
#   * worker backend selection (libtorch, ONNX Runtime or both)
#   * optional toolchain packages (Homebrew on macOS, apt/dnf on Linux)
#   * rebar3 and the /usr/local/lib/nerlnet-lib/NErlNet link the runtime expects
#   * libtorch download/configuration (no sudo needed) -> build/torch_env.sh
# Run as a regular user; sudo is requested only for the steps that need it.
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

# ----------------------------------------------------------------------------
# Defaults
# ----------------------------------------------------------------------------
REBAR3_LOCAL="$NERLNET_REPO/src_erl/rebar3/rebar3"
REBAR3_SYMLINK="/usr/local/bin/rebar3"
OTP_VERSION="${NERLNET_OTP_VERSION:-28.0}"
CMAKE_SRC_VERSION="${NERLNET_CMAKE_VERSION:-3.26.3}"

Infra=""
InfraOrigin=""
InstallDeps=0
InstallErlang=0
InstallCmake=0
InstallAll=0
DoLink=1
JobsNum="$(nerl_default_jobs)"
TorchRequested=0          # any --torch* flag given
TorchVariant="auto"       # auto | cpu | cuXXX
TorchVersion=""           # empty -> nerl_torch_default_version
TorchDir=""
TorchFromPip=0
TorchUninstall=0
TorchForce=0
TorchSelftest=1
TORCH_SUMMARY=""
OnnxRequested=0           # any --onnx* flag given
OnnxVariant="auto"        # auto | cpu | coreml | cuda | cuda12 | cuda13
OnnxVersion=""            # empty -> nerl_onnx_default_version
OnnxDir=""
OnnxFromBrew=0
OnnxTraining=0
OnnxUninstall=0
OnnxForce=0
OnnxSelftest=1
ONNX_SUMMARY=""

usage()
{
    cat <<EOF
${C_BOLD}NerlnetInstall.sh${C_RESET} - set up this device for Nerlnet. Run it as a regular user;
sudo is requested only for system locations (/usr/local/lib/nerlnet-lib, /usr/local/bin).

${C_BOLD}Usage:${C_RESET} ./NerlnetInstall.sh [options]

Worker backends:
  -i, --infra <torch|onnx|all>   Backends this device will use. Without it an interactive menu
                                 is shown on a terminal; otherwise the previous choice or 'torch'
                                 is used. torch/all also install libtorch. The choice is saved for
                                 ./NerlnetBuild.sh. ('opennn' / 'openn' are deprecated aliases of
                                 torch: OpenNN was removed in 1.7.0.)

Installing libtorch (no sudo, one command):
  -t, --torch [auto|cpu|cuXXX]   Install libtorch (default: auto). auto picks the CUDA build that
                                 matches your NVIDIA driver (asks first on a terminal), otherwise
                                 CPU on Linux, and the arm64 build (with MPS) on Apple Silicon.
                                 Implies --infra torch unless --infra is given.
      --torch-version <x.y.z>    libtorch version (default: $(nerl_torch_default_version); verified with a HEAD request)
      --torch-dir <path>         Where libtorch is unpacked (default: $(nerl_torch_default_dir))
      --torch-from-pip           Reuse the torch installed in the active venv / python3
                                 (torch.utils.cmake_prefix_path) instead of downloading
      --torch-force              Re-download/re-configure even if a matching install exists
      --torch-no-selftest        Skip compiling the small libtorch self-test program
      --torch-uninstall          Remove the libtorch installed by this script and build/torch_env.sh
  Downloads resume automatically if interrupted. Set NERLNET_TORCH_SHA256 to verify a checksum.
  Linux aarch64 (no official libtorch zip): torch is pip-installed into a private venv instead.

Installing ONNX Runtime (no sudo, one command):
  -o, --onnx [auto|cpu|coreml|cuda] Install the official ONNX Runtime build (default: auto). auto picks
                                 CoreML on Apple Silicon, the CUDA build when an NVIDIA driver is found
                                 (asks first on a terminal), else CPU. Implies --infra onnx unless
                                 --infra is given (--torch and --onnx together: --infra all).
      --onnx-version <x.y.z>     ONNX Runtime version (default: $(nerl_onnx_default_version); verified with a HEAD request)
      --onnx-dir <path>          Where ONNX Runtime is unpacked (default: $(nerl_onnx_default_dir)),
                                 or an existing ONNX Runtime root (include/ + lib/) to use as is
      --onnx-training            Install a build with the Training API (on-device training / federated
                                 learning of ONNX workers): onnxruntime-training $NERLNET_ONNX_TRAINING_VERSION, Linux x64 / aarch64 only
      --onnx-from-brew           macOS: use Homebrew's onnxruntime (brew install onnxruntime; CPU only)
      --onnx-force               Re-download/re-configure even if a matching install exists
      --onnx-no-selftest         Skip compiling the small ONNX Runtime self-test program
      --onnx-uninstall           Remove the ONNX Runtime installed by this script and build/onnx_env.sh
  Set NERLNET_ONNX_SHA256 to verify the archive checksum.

Toolchain:
  -d, --deps                     Install toolchain packages: Homebrew on macOS (cmake erlang rebar3
                                 python graphviz), apt/dnf on Linux (build tools, cmake,
                                 python3-venv, unzip, ...)
  -e, --erlang                   Build Erlang/OTP $OTP_VERSION from source (Linux) / brew install erlang (macOS)
  -c, --cmake                    Build CMake $CMAKE_SRC_VERSION from source (Linux) / brew install cmake (macOS)
  -a, --all                      --erlang and --cmake (asks for confirmation)
  -j, --jobs <N>                 Parallel jobs for source builds (default: $JobsNum)
      --no-link                  Do not create $NERLNET_LINK

$NERL_COMMON_FLAGS_HELP

${C_BOLD}Examples:${C_RESET}
  ./NerlnetInstall.sh                       # interactive: choose backends, link this checkout
  ./NerlnetInstall.sh --infra torch --yes   # non-interactive libtorch setup
  ./NerlnetInstall.sh --torch               # libtorch (auto CPU/CUDA/MPS)
  ./NerlnetInstall.sh --infra torch --torch cpu --torch-version 2.5.1
  ./NerlnetInstall.sh --torch-from-pip      # reuse pip torch from the active venv
  ./NerlnetInstall.sh --deps                # macOS: brew install the whole toolchain
  ./NerlnetInstall.sh --torch-uninstall
  ./NerlnetInstall.sh --onnx                # ONNX Runtime (auto CPU/CoreML/CUDA)
  ./NerlnetInstall.sh --torch --onnx        # both worker backends
  ./NerlnetInstall.sh --onnx --onnx-training   # Linux: ONNX Runtime with on-device training

After installing: ./NerlnetBuild.sh, then ./NerlnetRun.sh (./NerlnetRun.sh daemon enable starts
Nerlnet automatically at boot/login).
EOF
}

# ----------------------------------------------------------------------------
# Argument parsing
# ----------------------------------------------------------------------------
is_onnx_variant()
{
    case "$1" in auto|cpu|coreml|cuda|cuda12|cuda13) return 0 ;; *) return 1 ;; esac
}

is_torch_variant()
{
    case "$1" in auto|cpu|cu[0-9]*) return 0 ;; *) return 1 ;; esac
}

parse_args()
{
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            -i|--infra) nerl_need_value "$1" $# "${2:-}"; Infra="$2"; InfraOrigin="command line"; shift ;;
            --infra=*) Infra="${1#*=}"; InfraOrigin="command line" ;;
            -t|--torch)
                TorchRequested=1
                if [ -n "${2:-}" ] && is_torch_variant "$2"; then TorchVariant="$2"; shift; fi ;;
            --torch=*) TorchRequested=1; TorchVariant="${1#*=}"
                is_torch_variant "$TorchVariant" || nerl_die "invalid --torch variant '$TorchVariant'" "Use auto, cpu or cuXXX (e.g. cu121, cu124)" ;;
            --torch-version) nerl_need_value "$1" $# "${2:-}"; TorchVersion="$2"; TorchRequested=1; shift ;;
            --torch-version=*) TorchVersion="${1#*=}"; TorchRequested=1 ;;
            --torch-dir) nerl_need_value "$1" $# "${2:-}"; TorchDir="$2"; TorchRequested=1; shift ;;
            --torch-dir=*) TorchDir="${1#*=}"; TorchRequested=1 ;;
            --torch-from-pip) TorchFromPip=1; TorchRequested=1 ;;
            --torch-force) TorchForce=1; TorchRequested=1 ;;
            --torch-no-selftest) TorchSelftest=0 ;;
            --torch-uninstall) TorchUninstall=1 ;;
            -o|--onnx)
                OnnxRequested=1
                if [ -n "${2:-}" ] && is_onnx_variant "$2"; then OnnxVariant="$2"; shift; fi ;;
            --onnx=*) OnnxRequested=1; OnnxVariant="${1#*=}"
                is_onnx_variant "$OnnxVariant" || nerl_die "invalid --onnx variant '$OnnxVariant'" "Use auto, cpu, coreml or cuda" ;;
            --onnx-version) nerl_need_value "$1" $# "${2:-}"; OnnxVersion="$2"; OnnxRequested=1; shift ;;
            --onnx-version=*) OnnxVersion="${1#*=}"; OnnxRequested=1 ;;
            --onnx-dir) nerl_need_value "$1" $# "${2:-}"; OnnxDir="$2"; OnnxRequested=1; shift ;;
            --onnx-dir=*) OnnxDir="${1#*=}"; OnnxRequested=1 ;;
            --onnx-training) OnnxTraining=1; OnnxRequested=1 ;;
            --onnx-from-brew) OnnxFromBrew=1; OnnxRequested=1 ;;
            --onnx-force) OnnxForce=1; OnnxRequested=1 ;;
            --onnx-no-selftest) OnnxSelftest=0 ;;
            --onnx-uninstall) OnnxUninstall=1 ;;
            -d|--deps) InstallDeps=1 ;;
            -e|--erlang) InstallErlang=1 ;;
            -c|--cmake) InstallCmake=1 ;;
            -a|--all) InstallAll=1 ;;
            -j|--jobs) nerl_need_value "$1" $# "${2:-}"; JobsNum="$2"; shift ;;
            --jobs=*) JobsNum="${1#*=}" ;;
            --no-link) DoLink=0 ;;
            *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
        esac
        shift
    done
    if ! nerl_is_uint "$JobsNum" || [ "$JobsNum" -lt 1 ]; then
        nerl_die "invalid --jobs value '$JobsNum'"
    fi
    if [ -n "$TorchVersion" ] && ! grep -Eq '^[0-9]+\.[0-9]+(\.[0-9]+)?$' <<< "$TorchVersion"; then
        nerl_die "invalid --torch-version '$TorchVersion' (expected x.y.z, e.g. 2.5.1)"
    fi
    if [ -n "$Infra" ]; then
        Infra="$(nerl_normalize_infra "$Infra")" || nerl_die "invalid --infra value" "Use torch, onnx or all"
    fi
    if [ -z "$TorchDir" ]; then TorchDir="$(nerl_torch_default_dir)"; fi
    if [ -n "$OnnxVersion" ] && ! grep -Eq '^[0-9]+\.[0-9]+\.[0-9]+$' <<< "$OnnxVersion"; then
        nerl_die "invalid --onnx-version '$OnnxVersion' (expected x.y.z, e.g. $(nerl_onnx_default_version))"
    fi
    if [ -z "$OnnxDir" ]; then OnnxDir="$(nerl_onnx_default_dir)"; fi
}

# ----------------------------------------------------------------------------
# Helpers
# ----------------------------------------------------------------------------
# The human user owning the files (the invoking user under sudo).
target_user() { printf '%s' "${SUDO_USER:-$(id -un)}"; }

# True if DIR (or its nearest existing parent) is writable by us.
can_write()
{
    local d="$1"
    while [ ! -e "$d" ] && [ "$d" != "/" ]; do d="$(dirname "$d")"; done
    [ -w "$d" ]
}

# Run CMD with sudo only when TARGET_DIR isn't writable.
run_maybe_sudo()
{
    local dir="$1"; shift
    if can_write "$dir"; then nerl_run "$@"; else nerl_sudo "$@"; fi
}

# Interactive backend menu (only on a terminal).
choose_infra()
{
    if [ -n "$Infra" ]; then return 0; fi
    if [ "$OnnxRequested" = 1 ]; then
        if [ "$TorchRequested" = 1 ] || [ "$TorchFromPip" = 1 ]; then
            Infra="all"; InfraOrigin="--torch and --onnx"
        else
            Infra="onnx"; InfraOrigin="--onnx (use --infra all for libtorch + ONNX Runtime)"
        fi
        return 0
    fi
    if [ "$TorchRequested" = 1 ] || [ "$TorchFromPip" = 1 ]; then
        Infra="torch"; InfraOrigin="--torch (use --infra all for libtorch + ONNX Runtime)"
        return 0
    fi
    local saved
    saved="$(nerl_read_build_conf NERLNET_INFRA 2>/dev/null || true)"
    if [ -n "$saved" ]; then saved="$(nerl_normalize_infra "$saved" 2>/dev/null || echo torch)"; fi
    if [ -t 0 ] && [ "$NERLNET_ASSUME_YES" != 1 ]; then
        local def=1 reply
        case "$saved" in onnx) def=2 ;; all) def=3 ;; esac
        printf '\n%sWhich worker backends should this device use?%s\n' "$C_BOLD" "$C_RESET"
        printf '  1) libtorch only           %s(downloads libtorch: CPU, CUDA or Apple MPS)%s\n' "$C_DIM" "$C_RESET"
        printf '  2) ONNX Runtime only       %s(runs exported .onnx models)%s\n' "$C_DIM" "$C_RESET"
        printf '  3) libtorch + ONNX Runtime %s(both worker types)%s\n' "$C_DIM" "$C_RESET"
        printf 'Choice [1-3, default %s]: ' "$def"
        read -r reply || reply=""
        case "${reply:-$def}" in
            1) Infra=torch ;; 2) Infra=onnx ;; 3) Infra=all ;;
            *) nerl_die "invalid choice '$reply'" "Run again, or pass --infra torch|onnx|all" ;;
        esac
        InfraOrigin="interactive menu"
    elif [ -n "$saved" ]; then
        Infra="$saved"; InfraOrigin="build/nerlnet_build.conf"
    else
        Infra="torch"; InfraOrigin="default (non-interactive)"
    fi
}

# True when only libtorch flags were given (base setup may then be skipped
# if it would need sudo, keeping `--torch` sudo-free).
torch_only_invocation()
{
    { [ "$TorchRequested" = 1 ] || [ "$OnnxRequested" = 1 ]; } && [ "$InstallDeps" = 0 ] && [ "$InstallErlang" = 0 ] \
        && [ "$InstallCmake" = 0 ] && [ "$InstallAll" = 0 ] && [ "$InfraOrigin" != "command line" ]
}

# ----------------------------------------------------------------------------
# Steps: toolchain
# ----------------------------------------------------------------------------
step_deps()
{
    nerl_step "Install toolchain packages"
    if nerl_is_macos; then
        nerl_have brew || nerl_die "Homebrew is required to install packages on macOS" \
            'Install it from https://brew.sh then re-run ./NerlnetInstall.sh --deps' \
            "Also make sure the Xcode Command Line Tools are installed: xcode-select --install"
        local want="cmake erlang rebar3 python graphviz git" missing="" f
        for f in $want; do
            if ! brew list --formula "$f" >/dev/null 2>&1; then missing="$missing $f"; fi
        done
        if [ -z "$missing" ]; then
            nerl_info "All Homebrew packages already installed ($want)."
        else
            # shellcheck disable=SC2086
            nerl_run brew install $missing
        fi
        if ! xcode-select -p >/dev/null 2>&1; then
            nerl_warn "Xcode Command Line Tools missing - run: xcode-select --install"
        fi
    elif nerl_have apt-get; then
        local pkgs="build-essential cmake git curl unzip pkg-config python3 python3-venv python3-pip libncurses-dev libssl-dev libjpeg-dev iproute2 graphviz"
        if ! nerl_have erl; then pkgs="$pkgs erlang-nox erlang-dev"; fi
        nerl_sudo apt-get update
        # shellcheck disable=SC2086
        nerl_sudo env DEBIAN_FRONTEND=noninteractive apt-get install -y $pkgs
    elif nerl_have dnf; then
        local pkgs="gcc gcc-c++ make cmake git curl unzip python3 python3-pip ncurses-devel openssl-devel libjpeg-turbo-devel iproute graphviz"
        if ! nerl_have erl; then pkgs="$pkgs erlang"; fi
        # shellcheck disable=SC2086
        nerl_sudo dnf install -y $pkgs
    else
        nerl_warn "No supported package manager found (brew, apt-get, dnf)."
        nerl_hint "Install manually: C++17 compiler, cmake >= 3.16, Erlang/OTP >= 25 (+ headers), python3 (+venv), unzip, git"
        nerl_step_done warn
        return 0
    fi
    local otp
    otp="$(nerl_erlang_otp 2>/dev/null || true)"
    if [ -n "$otp" ] && [ "$otp" -lt 25 ] 2>/dev/null; then
        nerl_warn "Erlang/OTP $otp is older than the minimum (25)"
        nerl_hint "Use ./NerlnetInstall.sh --erlang to build OTP $OTP_VERSION from source"
    fi
    nerl_step_done ok
}

step_erlang()
{
    nerl_step "Install Erlang/OTP"
    if nerl_is_macos; then
        nerl_require brew brew brew "https://brew.sh"
        nerl_run brew install erlang rebar3
        nerl_step_done ok
        return 0
    fi
    if nerl_have erl; then
        nerl_warn "Erlang/OTP $(nerl_erlang_otp) is already installed at $(command -v erl)"
        nerl_hint "Purge older Erlang packages first to avoid conflicts (e.g. sudo apt-get purge 'erlang*')."
        nerl_confirm "Build and install OTP $OTP_VERSION from source anyway?" || { nerl_step_done skipped; return 0; }
    fi
    if nerl_have apt-get; then
        nerl_sudo apt-get update
        nerl_sudo env DEBIAN_FRONTEND=noninteractive apt-get install -y make gcc g++ libncurses-dev libssl-dev git
    fi
    nerl_require git git git
    local work
    work="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-otp.XXXXXX")"
    nerl_on_exit "rm -rf '$work'"
    nerl_run git clone --depth 1 --branch "OTP-$OTP_VERSION" https://github.com/erlang/otp.git "$work/otp"
    nerl_run_in "$work/otp" ./configure
    nerl_run_in "$work/otp" make -j"$JobsNum"
    run_maybe_sudo /usr/local/lib make -C "$work/otp" install
    nerl_step_done ok
}

step_cmake()
{
    nerl_step "Install CMake"
    if nerl_is_macos; then
        nerl_require brew brew brew "https://brew.sh"
        nerl_run brew install cmake
        nerl_step_done ok
        return 0
    fi
    if nerl_have apt-get; then
        nerl_sudo apt-get update
        nerl_sudo env DEBIAN_FRONTEND=noninteractive apt-get install -y make gcc g++ libssl-dev
    fi
    local work tarball="cmake-$CMAKE_SRC_VERSION.tar.gz"
    work="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-cmake.XXXXXX")"
    nerl_on_exit "rm -rf '$work'"
    nerl_download "https://github.com/Kitware/CMake/releases/download/v$CMAKE_SRC_VERSION/$tarball" "$work/$tarball"
    nerl_run tar -xzf "$work/$tarball" -C "$work"
    nerl_run_in "$work/cmake-$CMAKE_SRC_VERSION" ./bootstrap --parallel="$JobsNum"
    nerl_run_in "$work/cmake-$CMAKE_SRC_VERSION" make -j"$JobsNum"
    run_maybe_sudo /usr/local/bin make -C "$work/cmake-$CMAKE_SRC_VERSION" install
    nerl_step_done ok
}

# ----------------------------------------------------------------------------
# Steps: Nerlnet base setup
# ----------------------------------------------------------------------------
step_submodules()
{
    nerl_step "Check git submodules"
    local subs="src_cpp/nifpp src_cpp/simple-cpp-logger" sub missing=""
    if ! nerl_have rebar3; then subs="$subs src_erl/rebar3"; fi
    for sub in $subs; do
        if [ -z "$(ls -A "$NERLNET_REPO/$sub" 2>/dev/null)" ]; then missing="$missing $sub"; fi
    done
    if [ -z "$missing" ]; then
        nerl_info "Submodules present:${subs:+ $subs}"
        nerl_step_done ok
        return 0
    fi
    if ! nerl_have git || [ ! -e "$NERLNET_REPO/.git" ]; then
        nerl_die "submodules missing:$missing and this is not a git checkout" \
            "Clone with: git clone --recurse-submodules https://github.com/leondavi/NErlNet.git"
    fi
    # shellcheck disable=SC2086
    nerl_run git -C "$NERLNET_REPO" submodule update --init --recursive $missing
    nerl_step_done ok
}

step_rebar3()
{
    nerl_step "rebar3 (Erlang build tool)"
    if nerl_have rebar3; then
        nerl_info "rebar3 already available: $(command -v rebar3)"
        nerl_step_done ok
        return 0
    fi
    nerl_have erl || nerl_die "Erlang is required to bootstrap rebar3" \
        "$(nerl_pkg_hint "erlang-nox erlang-dev" erlang)  (or ./NerlnetInstall.sh --deps / --erlang)"
    if nerl_is_macos && nerl_have brew; then
        nerl_run brew install rebar3
        nerl_step_done ok
        return 0
    fi
    if [ ! -x "$REBAR3_LOCAL" ]; then
        nerl_run_in "$NERLNET_REPO/src_erl/rebar3" ./bootstrap
    fi
    nerl_run chmod 755 "$REBAR3_LOCAL"
    nerl_info "Linking $REBAR3_SYMLINK -> $REBAR3_LOCAL"
    run_maybe_sudo "$(dirname "$REBAR3_SYMLINK")" mkdir -p "$(dirname "$REBAR3_SYMLINK")"
    run_maybe_sudo "$(dirname "$REBAR3_SYMLINK")" ln -sfn "$REBAR3_LOCAL" "$REBAR3_SYMLINK"
    nerl_step_done ok
}

step_link()
{
    nerl_step "Link this checkout to $NERLNET_LINK"
    local status user
    status="$(nerl_link_status)"
    user="$(target_user)"
    if [ "$status" = ok ]; then
        nerl_info "$NERLNET_LINK already points to this checkout."
    else
        if [ -e "$NERLNET_LINK" ] && [ ! -L "$NERLNET_LINK" ]; then
            nerl_die "$NERLNET_LINK is a real directory, not a link (another Nerlnet copy?)" \
                "Move it away (e.g. sudo mv $NERLNET_LINK $NERLNET_LINK.bak) and re-run."
        fi
        if [ "${status#other:}" != "$status" ]; then
            nerl_warn "$NERLNET_LINK currently points to ${status#other:} - it will be re-linked to $NERLNET_REPO"
        fi
        if [ ! -d "$NERLNET_LIB_DIR" ] || [ ! -w "$NERLNET_LIB_DIR" ]; then
            nerl_info "Creating $NERLNET_LIB_DIR owned by $user (needs sudo once)"
            run_maybe_sudo "$NERLNET_LIB_DIR" mkdir -p "$NERLNET_LIB_DIR"
            if ! nerl_in_docker; then run_maybe_sudo "$NERLNET_LIB_DIR" chown "$user" "$NERLNET_LIB_DIR"; fi
        fi
        run_maybe_sudo "$NERLNET_LIB_DIR" ln -sfn "$NERLNET_REPO" "$NERLNET_LINK"
        nerl_ok "$NERLNET_LINK -> $NERLNET_REPO"
    fi
    if [ ! -d "$NERLNET_LOG_DIR" ]; then
        run_maybe_sudo "$NERLNET_LOG_DIR" mkdir -p "$NERLNET_LOG_DIR"
        if ! nerl_in_docker; then run_maybe_sudo "$NERLNET_LOG_DIR" chown "$user" "$NERLNET_LOG_DIR"; fi
    fi
    nerl_step_done ok
}

# ----------------------------------------------------------------------------
# Steps: libtorch
# ----------------------------------------------------------------------------
torch_uninstall()
{
    nerl_step "Uninstall libtorch"
    local root src
    root="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
    src="$(nerl_torch_env_get TORCH_SOURCE 2>/dev/null || true)"
    if [ -z "$root" ]; then
        nerl_info "No libtorch configured in $NERLNET_TORCH_ENV_FILE."
    else
        case "$root" in
            "$TorchDir"/*)
                # Remove the top-level entry under TorchDir (e.g. 2.5.1-cpu or pip-2.5.1).
                local rel="${root#"$TorchDir"/}" top
                top="$TorchDir/${rel%%/*}"
                nerl_info "libtorch installed by Nerlnet: $top"
                if nerl_confirm "Delete $top?"; then nerl_run rm -rf "$top"; fi ;;
            *)
                nerl_info "libtorch at $root (source: ${src:-unknown}) was not installed by Nerlnet - leaving it in place." ;;
        esac
    fi
    if [ -f "$NERLNET_TORCH_ENV_FILE" ]; then nerl_run rm -f "$NERLNET_TORCH_ENV_FILE"; fi
    if [ -d "$TorchDir/.downloads" ]; then nerl_run rm -rf "$TorchDir/.downloads"; fi
    nerl_ok "libtorch configuration removed. Build ONNX Runtime workers only with ./NerlnetBuild.sh --infra onnx"
    nerl_step_done ok
}

# Configure torch from a python that has it installed. Returns 1 if none.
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
        if nerl_is_linux && [ "$abi" = 0 ] && [ "$source" = pip ]; then
            nerl_warn "this torch wheel uses the pre-cxx11 ABI (-D_GLIBCXX_USE_CXX11_ABI=0)."
            nerl_hint "Nerlnet's libtorch workers are compiled with that flag; if linking fails, use ./NerlnetInstall.sh --torch instead."
        fi
        nerl_torch_dir_valid "$root" || nerl_die "torch in $py has no CMake config at $root/share/cmake/Torch"
        nerl_torch_write_env "$root" "$prefix" "$ver" "$var" "$flags" "$source"
        TORCH_SEL_ROOT="$root"; TORCH_SEL_PREFIX="$prefix"; TORCH_SEL_FLAGS="$flags"
        TORCH_SUMMARY="torch $ver ($var) from $py"
        return 0
    done
    return 1
}

step_torch()
{
    nerl_step "Install libtorch"
    TORCH_SEL_ROOT=""; TORCH_SEL_PREFIX=""; TORCH_SEL_FLAGS=""

    # 1) Reuse pip torch on request.
    if [ "$TorchFromPip" = 1 ]; then
        if ! torch_configure_from_python "$(nerl_torch_candidate_pythons)" pip; then
            local hint="pip install torch"
            if nerl_is_linux; then hint="pip install torch --index-url https://download.pytorch.org/whl/cpu"; fi
            nerl_die "no python with torch found (checked: \$VIRTUAL_ENV, ${NERLNET_VENV_PATH:-$NERLNET_REPO/.venv}, python3)" \
                "Activate the venv that has torch, or install it: $hint" \
                "Or let Nerlnet download libtorch: ./NerlnetInstall.sh --torch"
        fi
        torch_finish
        return 0
    fi

    # 2) Keep a valid existing configuration unless asked otherwise.
    local cur_root cur_ver cur_var
    cur_root="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
    cur_ver="$(nerl_torch_env_get TORCH_VERSION 2>/dev/null || true)"
    cur_var="$(nerl_torch_env_get TORCH_VARIANT 2>/dev/null || true)"
    if [ "$TorchForce" = 0 ] && [ -n "$cur_root" ] && nerl_torch_dir_valid "$cur_root" \
        && { [ -z "$TorchVersion" ] || [ "$TorchVersion" = "$cur_ver" ]; } \
        && { [ "$TorchVariant" = auto ] || [ "$TorchVariant" = "$cur_var" ]; }; then
        nerl_ok "libtorch $cur_ver ($cur_var) is already configured at $cur_root"
        nerl_note "use --torch-force to reinstall, or --torch-version/--torch <variant> to change it"
        TORCH_SUMMARY="libtorch $cur_ver ($cur_var) at $cur_root (reused)"
        nerl_step_done ok
        return 0
    fi

    # 3) Explicit TORCH_ROOT / Torch_DIR from the environment.
    if [ "$TorchForce" = 0 ] && [ -z "$TorchVersion" ] && { [ -n "${TORCH_ROOT:-}" ] || [ -n "${Torch_DIR:-}" ]; }; then
        local eroot="${TORCH_ROOT:-}"
        if [ -z "$eroot" ]; then eroot="$(cd -P "$Torch_DIR/../../.." 2>/dev/null && pwd || true)"; fi
        if [ -n "$eroot" ] && nerl_torch_dir_valid "$eroot"; then
            local ever flags=""
            ever="$(nerl_torch_dir_version "$eroot" || echo unknown)"
            if nerl_is_linux; then flags="${TORCH_CXX_FLAGS:--D_GLIBCXX_USE_CXX11_ABI=1}"; fi
            nerl_info "Using TORCH_ROOT from the environment: $eroot"
            nerl_torch_write_env "$eroot" "$eroot/share/cmake/Torch" "$ever" "${TORCH_VARIANT:-unknown}" "$flags" env
            TORCH_SEL_ROOT="$eroot"; TORCH_SEL_PREFIX="$eroot/share/cmake/Torch"; TORCH_SEL_FLAGS="$flags"
            TORCH_SUMMARY="libtorch $ever at $eroot (from TORCH_ROOT)"
            torch_finish
            return 0
        fi
        nerl_warn "TORCH_ROOT/Torch_DIR is set but has no TorchConfig.cmake - ignoring it"
    fi

    # 4) Download the official libtorch build for this platform.
    local version="${TorchVersion:-$(nerl_torch_default_version)}"
    local variant="$TorchVariant" url_variant method="zip" driver=""
    if nerl_is_macos; then
        case "$NERL_ARCH" in arm64) variant="mps" ;; *) variant="cpu" ;; esac
        url_variant="cpu"
        if [ "$TorchVariant" != auto ] && [ "$TorchVariant" != cpu ]; then
            nerl_warn "--torch $TorchVariant is not available on macOS; using the $variant build"
        fi
    elif nerl_is_linux && [ "$NERL_ARCH" = "x86_64" ]; then
        if [ "$variant" = auto ]; then
            variant="cpu"
            if driver="$(nerl_cuda_driver_version)"; then
                nerl_info "NVIDIA GPU detected (driver supports CUDA $driver) - looking for a matching libtorch $version build..."
                local cuda
                if cuda="$(nerl_torch_pick_cuda_variant "$version" "$driver")"; then
                    if nerl_confirm "Download the CUDA build ($cuda, ~2.5 GB) instead of the CPU build (~200 MB)?" y; then
                        variant="$cuda"
                    fi
                else
                    nerl_warn "no CUDA build of libtorch $version supports CUDA $driver - using CPU"
                fi
            else
                nerl_info "No NVIDIA GPU detected - using the CPU build"
            fi
        fi
        url_variant="$variant"
    else
        method="pip"
        variant="cpu"
        nerl_info "No official libtorch zip for $NERL_OS/$NERL_ARCH - installing torch $version with pip into a private venv"
    fi

    if [ "$method" = pip ]; then
        local venv="$TorchDir/pip-$version"
        nerl_run mkdir -p "$TorchDir"
        nerl_torch_install_pip_venv "$version" "$venv"
        if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_step_done ok; return 0; fi
        torch_configure_from_python "$venv/bin/python" download || nerl_die "torch import failed in $venv"
        torch_finish
        return 0
    fi

    local dest="$TorchDir/$version-$variant"
    if [ "$TorchForce" = 0 ] && nerl_torch_dir_valid "$dest" && [ "$(nerl_torch_dir_version "$dest" 2>/dev/null)" = "$version" ]; then
        nerl_ok "libtorch $version ($variant) already present at $dest - skipping download"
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
            nerl_die "libtorch $version is not available for $NERL_OS/$NERL_ARCH at $NERLNET_TORCH_BASE_URL" \
                "Choose another version, e.g. --torch-version $(nerl_torch_default_version)" \
                "or reuse pip torch with --torch-from-pip"
        fi
        nerl_run mkdir -p "$TorchDir"
        nerl_torch_install_zip "$url" "$dest"
    fi

    local flags=""
    if nerl_is_linux; then flags="-D_GLIBCXX_USE_CXX11_ABI=1"; fi
    nerl_torch_write_env "$dest" "$dest/share/cmake/Torch" "$version" "$variant" "$flags" download
    TORCH_SEL_ROOT="$dest"; TORCH_SEL_PREFIX="$dest/share/cmake/Torch"; TORCH_SEL_FLAGS="$flags"
    TORCH_SUMMARY="libtorch $version ($variant) at $dest"
    torch_finish
}

# Self-test + close the step.
torch_finish()
{
    if [ "$TorchSelftest" = 1 ] && [ -n "$TORCH_SEL_ROOT" ]; then
        if nerl_torch_selftest "$TORCH_SEL_ROOT" "$TORCH_SEL_PREFIX" "$TORCH_SEL_FLAGS"; then
            nerl_step_done ok
        else
            nerl_hint "libtorch is configured, but the self-test failed - see the messages above."
            nerl_step_done warn
        fi
    else
        nerl_step_done ok
    fi
}

# ----------------------------------------------------------------------------
# Steps: ONNX Runtime
# ----------------------------------------------------------------------------
onnx_uninstall()
{
    nerl_step "Uninstall ONNX Runtime"
    local root src
    root="$(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"
    src="$(nerl_onnx_env_get ONNXRUNTIME_SOURCE 2>/dev/null || true)"
    if [ -z "$root" ]; then
        nerl_info "No ONNX Runtime configured in $NERLNET_ONNX_ENV_FILE."
    else
        case "$root" in
            "$OnnxDir"/*)
                nerl_info "ONNX Runtime installed by Nerlnet: $root"
                if nerl_confirm "Delete $root?"; then nerl_run rm -rf "$root"; fi ;;
            *)
                nerl_info "ONNX Runtime at $root (source: ${src:-unknown}) was not installed by Nerlnet - leaving it in place." ;;
        esac
    fi
    if [ -f "$NERLNET_ONNX_ENV_FILE" ]; then nerl_run rm -f "$NERLNET_ONNX_ENV_FILE"; fi
    if [ -d "$OnnxDir/.downloads" ]; then nerl_run rm -rf "$OnnxDir/.downloads"; fi
    nerl_ok "ONNX Runtime configuration removed. Build libtorch workers only with ./NerlnetBuild.sh --infra torch"
    nerl_step_done ok
}

# Configure an existing ONNX Runtime root (env / --onnx-dir / Homebrew). Args: ROOT SOURCE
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

step_onnx()
{
    nerl_step "Install ONNX Runtime"
    ONNX_SEL_ROOT=""

    if [ "$OnnxTraining" = 1 ] && ! nerl_is_linux; then
        nerl_die "ONNX Runtime training builds exist only for Linux x64 / aarch64 (and Windows); none for $NERL_OS" \
            "Inference works everywhere: ./NerlnetInstall.sh --onnx" \
            "For on-device training on this device use libtorch workers: ./NerlnetInstall.sh --torch"
    fi

    # 1) Homebrew on request (macOS, CPU execution provider only).
    if [ "$OnnxFromBrew" = 1 ]; then
        nerl_have brew || nerl_die "--onnx-from-brew needs Homebrew" "Install it from https://brew.sh, or drop --onnx-from-brew"
        if ! brew list --formula onnxruntime >/dev/null 2>&1; then nerl_run brew install onnxruntime; fi
        local brew_root
        brew_root="$(nerl_brew_prefix onnxruntime)" || nerl_die "brew --prefix onnxruntime failed"
        nerl_note "Homebrew's onnxruntime has the CPU execution provider only and prints harmless 'Schema error' lines"
        nerl_note "when a model loads; ./NerlnetInstall.sh --onnx installs the official build (CoreML, quiet)."
        onnx_configure_existing "$brew_root" brew
        onnx_finish
        return 0
    fi

    # 2) --onnx-dir pointing to an existing ONNX Runtime root: use it as is.
    if nerl_onnx_dir_valid "$OnnxDir"; then
        nerl_info "Using the ONNX Runtime at --onnx-dir $OnnxDir"
        onnx_configure_existing "$(nerl_realpath "$OnnxDir")" env
        onnx_finish
        return 0
    fi

    # 3) Keep a valid existing configuration unless asked otherwise.
    local cur_root cur_ver cur_var cur_train
    cur_root="$(nerl_onnx_env_get ONNXRUNTIME_ROOT 2>/dev/null || true)"
    cur_ver="$(nerl_onnx_env_get ONNXRUNTIME_VERSION 2>/dev/null || true)"
    cur_var="$(nerl_onnx_env_get ONNXRUNTIME_VARIANT 2>/dev/null || true)"
    cur_train="$(nerl_onnx_env_get ONNXRUNTIME_TRAINING 2>/dev/null || true)"
    if [ "$OnnxForce" = 0 ] && [ -n "$cur_root" ] && nerl_onnx_dir_valid "$cur_root" \
        && { [ -z "$OnnxVersion" ] || [ "$OnnxVersion" = "$cur_ver" ]; } \
        && { [ "$OnnxVariant" = auto ] || [ "$OnnxVariant" = "$cur_var" ]; } \
        && { [ "$OnnxTraining" = 0 ] || [ "$cur_train" = 1 ]; }; then
        nerl_ok "ONNX Runtime $cur_ver ($cur_var) is already configured at $cur_root"
        nerl_note "use --onnx-force to reinstall, or --onnx-version/--onnx <variant> to change it"
        ONNX_SUMMARY="ONNX Runtime $cur_ver ($cur_var) at $cur_root (reused)"
        nerl_step_done ok
        return 0
    fi

    # 4) ONNXRUNTIME_ROOT from the environment.
    if [ "$OnnxForce" = 0 ] && [ -z "$OnnxVersion" ] && [ -n "${ONNXRUNTIME_ROOT:-}" ]; then
        if nerl_onnx_dir_valid "$ONNXRUNTIME_ROOT"; then
            nerl_info "Using ONNXRUNTIME_ROOT from the environment: $ONNXRUNTIME_ROOT"
            onnx_configure_existing "$ONNXRUNTIME_ROOT" env
            onnx_finish
            return 0
        fi
        nerl_warn "ONNXRUNTIME_ROOT is set but has no include/onnxruntime_cxx_api.h + lib/libonnxruntime.* - ignoring it"
    fi

    # 5) Download the official build for this platform.
    local version variant="$OnnxVariant" driver="" label
    if [ "$OnnxTraining" = 1 ]; then
        version="${OnnxVersion:-$NERLNET_ONNX_TRAINING_VERSION}"
        if ! nerl_version_ge "$NERLNET_ONNX_TRAINING_VERSION" "$version"; then
            nerl_die "no onnxruntime-training package exists for $version (the last one is $NERLNET_ONNX_TRAINING_VERSION)" \
                "Drop --onnx-version, or use --onnx-version $NERLNET_ONNX_TRAINING_VERSION"
        fi
        variant="cpu"
    else
        version="${OnnxVersion:-$(nerl_onnx_default_version)}"
        if nerl_is_macos; then
            case "$NERL_ARCH" in arm64) variant="coreml" ;; *) variant="cpu" ;; esac
            if [ "$OnnxVariant" = cuda ] || [ "$OnnxVariant" = cuda12 ] || [ "$OnnxVariant" = cuda13 ]; then
                nerl_warn "--onnx $OnnxVariant is not available on macOS; using the $variant build"
            fi
        elif [ "$variant" = auto ] || [ "$variant" = coreml ]; then
            variant="cpu"
            if nerl_is_linux && [ "$NERL_ARCH" = x86_64 ] && driver="$(nerl_cuda_driver_version)"; then
                nerl_info "NVIDIA GPU detected (driver supports CUDA $driver)"
                if nerl_confirm "Download the CUDA build of ONNX Runtime $version (CUDA + TensorRT execution providers)?" y; then
                    variant="cuda"
                    case "$(nerl__cuda_num "$driver")" in 13[0-9]) variant="cuda13" ;; esac
                fi
            fi
        fi
    fi
    label="$variant"; if [ "$OnnxTraining" = 1 ]; then label="training"; fi

    local dest="$OnnxDir/$version-$label"
    if [ "$OnnxForce" = 0 ] && nerl_onnx_dir_valid "$dest"; then
        nerl_ok "ONNX Runtime $version ($label) already present at $dest - skipping download"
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
            nerl_die "ONNX Runtime $version ($label) is not published for $NERL_OS/$NERL_ARCH at $NERLNET_ONNX_BASE_URL" \
                "Choose another version, e.g. --onnx-version $(nerl_onnx_default_version)" \
                "or point to your own build: --onnx-dir <root> (macOS: --onnx-from-brew)"
        fi
        nerl_run mkdir -p "$OnnxDir"
        nerl_onnx_install_tgz "$url" "$dest"
    fi
    local training=0
    if [ "$NERLNET_DRY_RUN" != 1 ]; then training="$(nerl_onnx_dir_training "$dest")"; fi
    nerl_onnx_write_env "$dest" "$version" "$label" "$training" download
    ONNX_SEL_ROOT="$dest"
    ONNX_SUMMARY="ONNX Runtime $version ($label) at $dest"
    onnx_finish
}

# Self-test + close the step.
onnx_finish()
{
    if [ "$OnnxSelftest" = 1 ] && [ -n "$ONNX_SEL_ROOT" ]; then
        if nerl_onnx_selftest "$ONNX_SEL_ROOT"; then
            nerl_step_done ok
        else
            nerl_hint "ONNX Runtime is configured, but the self-test failed - see the messages above."
            nerl_step_done warn
        fi
    else
        nerl_step_done ok
    fi
}

# Hand files created under sudo back to the invoking user.
step_fix_ownership()
{
    [ "$(id -u)" -eq 0 ] && [ -n "${SUDO_USER:-}" ] && ! nerl_in_docker || return 0
    local p real home repo
    home="$(nerl_realpath "$(nerl_user_home)")"
    repo="$(nerl_realpath "$NERLNET_REPO")"
    for p in "$NERLNET_REPO/build" "$NERLNET_REPO/src_erl/rebar3" "$TorchDir" "$OnnxDir" "$NERLNET_LOG_DIR"; do
        [ -e "$p" ] || continue
        # --torch-dir / --onnx-dir may name an existing system installation used as is
        # (e.g. --onnx-dir /usr): never chown -R anything outside the repository, the
        # user's home or Nerlnet's own log directory.
        real="$(nerl_realpath "$p")"
        case "$real" in
            "$repo"/*|"$home"/*|"$(nerl_realpath "$NERLNET_LOG_DIR")") nerl_run chown -R "$SUDO_USER" "$p" ;;
            *) nerl_warn "not changing the ownership of $p (outside $home and the repository)" ;;
        esac
    done
    if [ -d "$NERLNET_LIB_DIR" ]; then nerl_run chown "$SUDO_USER" "$NERLNET_LIB_DIR"; fi
}

# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------
main()
{
    parse_args "$@"
    nerl_strict
    NERL_SUMMARY_ON_EXIT=1

    nerl_banner "Nerlnet Install"
    nerl_env_summary --full
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_warn "dry-run: commands are printed, not executed"; fi
    if [ "$(id -u)" -eq 0 ] && [ -n "${SUDO_USER:-}" ]; then
        nerl_note "Running through sudo is not required anymore - the script asks for sudo only when needed."
    fi

    if [ "$TorchUninstall" = 1 ] || [ "$OnnxUninstall" = 1 ]; then
        if [ "$TorchUninstall" = 1 ]; then torch_uninstall; fi
        if [ "$OnnxUninstall" = 1 ]; then onnx_uninstall; fi
        return 0
    fi

    choose_infra
    printf '\n'
    nerl_kv "Backends" "$Infra  (from $InfraOrigin)"
    case "$Infra" in torch|all) nerl_kv "libtorch dir" "$TorchDir" ;; esac
    case "$Infra" in onnx|all) nerl_kv "ONNX Runtime dir" "$OnnxDir" ;; esac

    if [ "$InstallAll" = 1 ]; then
        if nerl_confirm "Install Erlang/OTP and CMake (from source on Linux, Homebrew on macOS)?"; then
            InstallErlang=1; InstallCmake=1
        else
            nerl_info "Skipping Erlang/CMake installation."
        fi
    fi
    if [ "$InstallDeps" = 1 ]; then step_deps; fi
    if [ "$InstallErlang" = 1 ]; then step_erlang; fi
    if [ "$InstallCmake" = 1 ]; then step_cmake; fi

    step_submodules

    # Base setup (rebar3 + link). Keep `--torch` sudo-free: skip what needs root.
    local need_priv=0
    if ! nerl_have rebar3 && ! can_write "$(dirname "$REBAR3_SYMLINK")" && ! { nerl_is_macos && nerl_have brew; }; then need_priv=1; fi
    if [ "$DoLink" = 1 ] && [ "$(nerl_link_status)" != ok ] && ! can_write "$NERLNET_LIB_DIR"; then need_priv=1; fi
    if torch_only_invocation && [ "$need_priv" = 1 ] && [ "$(id -u)" -ne 0 ]; then
        nerl_warn "Skipping rebar3/link setup because it needs sudo (run ./NerlnetInstall.sh once without --torch for that)."
    else
        step_rebar3
        if [ "$DoLink" = 1 ]; then step_link; fi
    fi

    case "$Infra" in
        torch|all) step_torch ;;
        *) if [ "$TorchRequested" = 1 ]; then step_torch; fi ;;
    esac
    case "$Infra" in
        onnx|all) step_onnx ;;
        *) if [ "$OnnxRequested" = 1 ]; then step_onnx; fi ;;
    esac

    if [ "$NERLNET_DRY_RUN" != 1 ]; then nerl_write_build_conf NERLNET_INFRA "$Infra"; fi
    step_fix_ownership

    nerl_step_done ok
    nerl_print_summary "Install summary"
    NERL_SUMMARY_ON_EXIT=0
    printf '\n'
    nerl_ok "${C_BOLD}Nerlnet install completed${C_RESET} (backends: $Infra)"
    if [ -n "$TORCH_SUMMARY" ]; then nerl_kv "libtorch" "$TORCH_SUMMARY"; fi
    if [ -n "$ONNX_SUMMARY" ]; then nerl_kv "ONNX Runtime" "$ONNX_SUMMARY"; fi
    case "$(nerl_link_status)" in
        ok) nerl_kv "Nerlnet link" "$NERLNET_LINK -> $NERLNET_REPO" ;;
        *) nerl_kv "Nerlnet link" "${C_YELLOW}not set - run ./NerlnetInstall.sh (without --torch/--no-link)${C_RESET}" ;;
    esac
    printf '%sNext steps:%s\n' "$C_BOLD" "$C_RESET"
    case "$Infra" in
        onnx)  printf '  1. ./NerlnetBuild.sh --infra onnx       # build the ONNX Runtime workers\n' ;;
        all)   printf '  1. ./NerlnetBuild.sh --infra all        # build libtorch + ONNX Runtime workers\n' ;;
        *)     printf '  1. ./NerlnetBuild.sh --infra torch      # build the libtorch workers\n' ;;
    esac
    printf '  2. ./NerlnetRun.sh                      # run Nerlnet (or: ./NerlnetRun.sh daemon start)\n'
    printf '  3. ./NerlnetRun.sh daemon enable        # optional: start Nerlnet at boot/login\n'
}

main "$@"
