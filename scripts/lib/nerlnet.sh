# shellcheck shell=bash
# -----------------------------------------------------------------------------
# nerlnet.sh - Nerlnet conventions: runtime environment (no system link), legacy
# link detection, device IP validation, worker backends, built libs, env summary, CLI helpers.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------
# Variables defined here are consumed by the sourcing scripts.
# shellcheck disable=SC2034

# ----------------------------------------------------------------------------
# Fallbacks for the layout helpers of paths.sh / manifest.sh (sourced before
# this file by nerlnet_common.sh). They only matter when this file is sourced
# on its own; the semantics follow the per-user layout contract.
# ----------------------------------------------------------------------------
if ! type nerl_state_dir >/dev/null 2>&1; then
    nerl_state_dir() { printf '%s' "${NERLNET_STATE_DIR:-${XDG_STATE_HOME:-$HOME/.local/state}/nerlnet}"; }
fi
if ! type nerl_runtime_dir >/dev/null 2>&1; then
    # Private runtime root: NERLNET_RUNTIME_DIR, else the per-user cache, else ${TMPDIR:-/tmp}/nerlnet-<uid>.
    nerl_runtime_dir()
    {
        if [ -n "${NERLNET_RUNTIME_DIR:-}" ]; then printf '%s' "$NERLNET_RUNTIME_DIR"; return 0; fi
        if [ -n "${HOME:-}" ] && [ -d "$HOME" ] && [ -w "$HOME" ]; then
            case "$(uname -s)" in
                Darwin) printf '%s' "$HOME/Library/Caches/nerlnet/run" ;;
                *) printf '%s' "${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet/run" ;;
            esac
            return 0
        fi
        printf '%s' "${TMPDIR:-/tmp}/nerlnet-$(id -u)"
    }
fi
if ! type nerl_prefix >/dev/null 2>&1; then
    nerl_prefix() { printf '%s' "${NERLNET_PREFIX:-$HOME/.local}"; }
fi
if ! type nerl_libdir >/dev/null 2>&1; then
    nerl_libdir() { printf '%s/lib/nerlnet' "$(nerl_prefix)"; }
fi
if ! type nerl_abspath >/dev/null 2>&1; then
    nerl_abspath() { case "$1" in /*) printf '%s' "$1" ;; *) printf '%s/%s' "$(pwd -P)" "$1" ;; esac; }
fi
if ! type nerl_install_conf_get >/dev/null 2>&1; then
    nerl_install_conf_get() { return 1; }
fi

# nerl_manifest_track KIND PATH META COMPONENT - record PATH in the install
# manifest when manifest.sh is loaded (installer runs); a no-op otherwise.
nerl_manifest_track()
{
    if type nerl_manifest_add >/dev/null 2>&1; then nerl_manifest_add "$@"; fi
}

# ----------------------------------------------------------------------------
# Runtime environment exported to every child (rebar3, the Erlang VM, python)
# ----------------------------------------------------------------------------
# Nerlnet locates its repository from the script that runs (this checkout).
# Contract: NERLNET_HOME and NERLNET_PATH are both accepted and hold the same value.

# nerl_set_build_dir DIR - use DIR (absolute or relative to $PWD) as the native
# build directory (NIFs). Updates NERLNET_BUILD_DIR and NERLNET_RELEASE_DIR.
nerl_set_build_dir()
{
    NERLNET_BUILD_DIR="$(nerl_abspath "$1")"
    NERLNET_RELEASE_DIR="$NERLNET_BUILD_DIR"
    export NERLNET_BUILD_DIR
}

# nerl_export_runtime_env - export NERLNET_HOME, NERLNET_PATH, NERLNET_BUILD_DIR
# (default <repo>/build/release), REBAR_BASE_DIR (default <repo>/build/rebar),
# NERLNET_STATE_DIR and NERLNET_RUNTIME_DIR. A different NERLNET_HOME/NERLNET_PATH
# inherited from the environment is reported and replaced by this checkout.
nerl_export_runtime_env()
{
    local home="$NERLNET_REPO" var val
    for var in NERLNET_HOME NERLNET_PATH; do
        eval "val=\"\${$var:-}\""
        if [ -n "$val" ] && [ "$(nerl_realpath "$val" 2>/dev/null || printf '%s' "$val")" != "$(nerl_realpath "$home")" ]; then
            nerl_warn "$var=$val differs from this checkout - using $home"
        fi
    done
    NERLNET_HOME="$home"
    NERLNET_PATH="$home"
    export NERLNET_HOME NERLNET_PATH
    nerl_set_build_dir "${NERLNET_BUILD_DIR:-$home/build/release}"
    REBAR_BASE_DIR="$(nerl_abspath "${REBAR_BASE_DIR:-$home/build/rebar}")"
    NERLNET_STATE_DIR="$(nerl_state_dir)"
    NERLNET_RUNTIME_DIR="$(nerl_runtime_dir)"
    export REBAR_BASE_DIR NERLNET_STATE_DIR NERLNET_RUNTIME_DIR
}

# nerl_release_bin - path of the nerlnetApp release start script. Candidates
# (the newest existing one wins): REBAR_BASE_DIR/nerlnetApp,
# REBAR_BASE_DIR/default/rel/nerlnetApp, then the same two under <repo>/build/rebar.
# Prints the first candidate when none exists yet.
nerl_release_bin()
{
    local base="${REBAR_BASE_DIR:-$NERLNET_REPO/build/rebar}" c best="" first=""
    for c in "$base/nerlnetApp/bin/nerlnetApp" \
             "$base/default/rel/nerlnetApp/bin/nerlnetApp" \
             "$NERLNET_REPO/build/rebar/nerlnetApp/bin/nerlnetApp" \
             "$NERLNET_REPO/build/rebar/default/rel/nerlnetApp/bin/nerlnetApp"; do
        [ -n "$first" ] || first="$c"
        [ -x "$c" ] || continue
        if [ -z "$best" ] || [ "$c" -nt "$best" ]; then best="$c"; fi
    done
    printf '%s\n' "${best:-$first}"
}

# nerl_ensure_private_dir DIR [ROOT] - create DIR (mode 0700) and verify that DIR
# and every directory between ROOT (default: DIR) and DIR is a real directory
# (not a symlink) owned by this user without group/other write permission.
# ROOT's parent must be ours, or root-owned with the sticky bit (/tmp).
# Prints an error and returns 1 when a component is unsafe.
nerl_ensure_private_dir()
{
    local dir="$1" root="${2:-$1}" uid parent rel cur comp
    dir="$(nerl_abspath "$dir")"; root="$(nerl_abspath "$root")"
    case "$dir/" in "$root"/*) ;; *) nerl_error "$dir is not below $root"; return 1 ;; esac
    uid="$(id -u)"
    parent="$(dirname "$root")"
    if [ ! -e "$parent" ]; then
        if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then nerl_run mkdir -p "$parent"
        else ( umask 077 && mkdir -p "$parent" ) || { nerl_error "cannot create $parent"; return 1; }; fi
    fi
    if [ -d "$parent" ]; then
        local powner pmode
        powner="$(nerl__stat_owner "$parent")"; pmode="$(nerl__stat_mode "$parent")"
        if [ "$powner" != "$uid" ] && ! { [ "$powner" = 0 ] && nerl__mode_sticky "$pmode"; }; then
            nerl_error "unsafe runtime location: $parent is owned by uid $powner (not you, not a sticky root dir)"
            return 1
        fi
    fi
    rel="${dir#"$root"}"; rel="${rel#/}"
    cur="$root"
    while :; do
        if [ -L "$cur" ]; then nerl_error "unsafe runtime directory: $cur is a symlink"; return 1; fi
        if [ ! -e "$cur" ]; then
            if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
                nerl_run mkdir -m 700 "$cur"
            else
                ( umask 077 && mkdir "$cur" ) 2>/dev/null || { [ -d "$cur" ] && [ ! -L "$cur" ]; } || {
                    nerl_error "cannot create $cur"; return 1; }
            fi
        fi
        if [ -e "$cur" ]; then
            if [ ! -d "$cur" ] || [ -L "$cur" ]; then nerl_error "unsafe runtime directory: $cur is not a directory"; return 1; fi
            if [ "$(nerl__stat_owner "$cur")" != "$uid" ]; then
                nerl_error "unsafe runtime directory: $cur is owned by uid $(nerl__stat_owner "$cur"), not you ($uid)"
                return 1
            fi
            if nerl__mode_group_other_writable "$(nerl__stat_mode "$cur")"; then
                nerl_error "unsafe runtime directory: $cur is writable by group/others (chmod go-w \"$cur\")"
                return 1
            fi
        fi
        [ -n "$rel" ] || break
        comp="${rel%%/*}"
        case "$rel" in */*) rel="${rel#*/}" ;; *) rel="" ;; esac
        [ -n "$comp" ] || continue
        cur="$cur/$comp"
    done
    return 0
}

# Owner uid / octal permission bits of a path (GNU and BSD stat).
nerl__stat_owner() { stat -c %u "$1" 2>/dev/null || stat -f %u "$1" 2>/dev/null; }
nerl__stat_mode()  { stat -c %a "$1" 2>/dev/null || stat -f %Lp "$1" 2>/dev/null; }
nerl__mode_group_other_writable()
{
    local m="$1" g o
    m="$(printf '%04d' "$m" 2>/dev/null || printf '%s' "$m")"
    g="${m%?}"; g="${g#"${g%?}"}"; o="${m#"${m%?}"}"
    case "$g" in 2|3|6|7) return 0 ;; esac
    case "$o" in 2|3|6|7) return 0 ;; esac
    return 1
}
nerl__mode_sticky()
{
    local m="$1"
    [ "${#m}" -ge 4 ] || return 1
    case "${m%???}" in 1|3|5|7) return 0 ;; esac
    return 1
}

# ----------------------------------------------------------------------------
# Legacy (<= 1.6) system link - detection only, never used
# ----------------------------------------------------------------------------
# nerl_detect_legacy_link - print one line per leftover of the old sudo install:
#   link<TAB><path><TAB><target>    the checkout link inside the legacy lib dir
#   log<TAB><path><TAB>-            its log directory
#   dir<TAB><path><TAB>-            the legacy lib dir itself
#   rebar3<TAB><path><TAB><target>  a rebar3 symlink that points into a checkout
# Returns 0 when something was found, 1 otherwise. The locations are overridable
# with NERLNET_LEGACY_LIB_DIR / NERLNET_LEGACY_REBAR3 (tests).
nerl_detect_legacy_link()
{
    local dir="${NERLNET_LEGACY_LIB_DIR:-}" rebar="${NERLNET_LEGACY_REBAR3:-/usr/local/bin/rebar3}" found=1 t
    [ -n "$dir" ] || return 1
    if [ -L "$dir/NErlNet" ] || [ -e "$dir/NErlNet" ]; then
        t="$(readlink "$dir/NErlNet" 2>/dev/null || printf -- '-')"
        printf 'link\t%s\t%s\n' "$dir/NErlNet" "$t"; found=0
    fi
    if [ -d "$dir/log" ]; then printf 'log\t%s\t-\n' "$dir/log"; found=0; fi
    if [ -d "$dir" ]; then printf 'dir\t%s\t-\n' "$dir"; found=0; fi
    if [ -L "$rebar" ]; then
        t="$(readlink "$rebar" 2>/dev/null || true)"
        case "$t" in
            */src_erl/rebar3/*) printf 'rebar3\t%s\t%s\n' "$rebar" "$t"; found=0 ;;
        esac
    fi
    return "$found"
}

# nerl_legacy_cleanup_cmd - the exact command line that removes the legacy items
# (printed for the user, never run). Returns 1 when nothing is left.
nerl_legacy_cleanup_cmd()
{
    local kind path target cmd="" found
    found="$(nerl_detect_legacy_link || true)"
    [ -n "$found" ] || return 1
    while IFS="$NERL__TAB" read -r kind path target; do
        case "$kind" in
            link) cmd="${cmd:+$cmd && }sudo rm -f $path" ;;
            log) cmd="${cmd:+$cmd && }sudo rm -rf $path" ;;
            dir) cmd="${cmd:+$cmd && }sudo rmdir $path" ;;
            rebar3) cmd="${cmd:+$cmd && }sudo rm $path" ;;
        esac
    done <<NERL_LEGACY_ITEMS
$found
NERL_LEGACY_ITEMS
    [ -n "$cmd" ] || return 1
    printf '%s\n' "$cmd"
}
NERL__TAB="$(printf '\t')"

# ----------------------------------------------------------------------------
# Device IP override (NerlnetRun.sh --device-ip, NERLNET_DEVICE_IP)
# ----------------------------------------------------------------------------
# nerl_local_ipv4s - IPv4 addresses of this machine's interfaces, one per line
# (127.0.0.1 included). NERLNET_LOCAL_IPV4S (space separated) overrides it (tests).
nerl_local_ipv4s()
{
    if [ -n "${NERLNET_LOCAL_IPV4S:-}" ]; then
        printf '%s\n' "$NERLNET_LOCAL_IPV4S" | tr ' ' '\n' | grep -v '^$'
        return 0
    fi
    {
        printf '127.0.0.1\n'
        if nerl_is_linux && nerl_have ip; then
            ip -4 -o addr show 2>/dev/null | awk '{ split($4, a, "/"); print a[1] }'
        elif nerl_have ifconfig; then
            ifconfig 2>/dev/null | awk '/inet / { sub("addr:", "", $2); print $2 }'
        fi
        if nerl_is_linux && nerl_have hostname; then hostname -I 2>/dev/null | tr ' ' '\n'; fi
    } | grep -E '^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+$' | sort -u
}

# nerl_ipv4_valid IP - true for a dotted-quad IPv4 address (octets 0-255, no leading zeros).
nerl_ipv4_valid()
{
    local ip="$1" o rest n=0
    case "$ip" in ''|*[!0-9.]*|.*|*.|*..*) return 1 ;; esac
    rest="$ip."
    while [ -n "$rest" ]; do
        o="${rest%%.*}"; rest="${rest#*.}"
        n=$((n + 1))
        case "$o" in ''|0?*) return 1 ;; esac
        if [ "${#o}" -gt 3 ] || [ "$o" -gt 255 ]; then return 1; fi
    done
    [ "$n" -eq 4 ]
}

# nerl_validate_device_ip IP - 0 when IP is an IPv4 address of this machine
# (127.0.0.1 is always accepted), 1 for a malformed address, 2 when not local.
nerl_validate_device_ip()
{
    local ip="$1"
    nerl_ipv4_valid "$ip" || return 1
    [ "$ip" = 127.0.0.1 ] && return 0
    nerl_local_ipv4s | grep -qxF "$ip" || return 2
    return 0
}

# ----------------------------------------------------------------------------
# Worker backends (torch | onnx | all) and the persisted build choice
# ----------------------------------------------------------------------------
NERLNET_BUILD_CONF="$NERLNET_REPO/build/nerlnet_build.conf"
# Native build directory (NIFs): NERLNET_BUILD_DIR, default <repo>/build/release.
NERLNET_RELEASE_DIR="${NERLNET_BUILD_DIR:-$NERLNET_REPO/build/release}"

# Normalise a backend selection; prints torch|onnx|all, returns 1 if invalid.
# OpenNN was removed in 1.7.0: opennn / openn / onn are accepted (deprecated) and mean torch
# (legacy OpenNN worker definitions run on libtorch).
nerl_normalize_infra()
{
    case "$(nerl_lower "$1")" in
        opennn|openn|onn)
            nerl_warn "the OpenNN backend was removed in Nerlnet 1.7.0 - '$1' now selects libtorch (torch)"
            echo torch ;;
        torch|libtorch) echo torch ;;
        onnx|onnxruntime|ort) echo onnx ;;
        all|both) echo all ;;
        *) return 1 ;;
    esac
}

# nerl_read_build_conf KEY - value from build/nerlnet_build.conf (never sourced).
nerl_read_build_conf()
{
    [ -f "$NERLNET_BUILD_CONF" ] || return 1
    local v
    v="$(sed -n "s/^$1=//p" "$NERLNET_BUILD_CONF" | tail -n 1)"
    [ -n "$v" ] || return 1
    echo "$v"
}

# nerl_write_build_conf KEY VALUE - update one key, keeping the others.
nerl_write_build_conf()
{
    local key="$1" value="$2" tmp
    mkdir -p "$(dirname "$NERLNET_BUILD_CONF")"
    tmp="$(mktemp "$NERLNET_BUILD_CONF.XXXXXX")"
    {
        echo "# Nerlnet build choices - written by NerlnetBuild.sh / NerlnetInstall.sh"
        if [ -f "$NERLNET_BUILD_CONF" ]; then grep -v -e "^$key=" -e '^#' "$NERLNET_BUILD_CONF" || true; fi
        echo "$key=$value"
    } > "$tmp"
    mv "$tmp" "$NERLNET_BUILD_CONF"
}

# Path of a built NIF library (lib<name>.so) or nothing.
nerl_built_lib()
{
    if [ -f "$NERLNET_RELEASE_DIR/lib$1.so" ]; then echo "$NERLNET_RELEASE_DIR/lib$1.so"; return 0; fi
    return 1
}

# Space separated list of worker backends whose NIF is built ("torch onnx").
nerl_built_backends()
{
    local out=""
    if nerl_built_lib nerlnet_torch >/dev/null; then out="torch"; fi
    if nerl_built_lib nerlnet_onnx >/dev/null; then out="${out:+$out }onnx"; fi
    echo "$out"
}

# Die unless source_nif, nerltensor_nif and at least one worker NIF are built.
nerl_require_built_libs()
{
    local backends
    backends="$(nerl_built_backends)"
    if [ ! -d "$NERLNET_RELEASE_DIR" ]; then
        nerl_die "Nerlnet native libraries are not built ($NERLNET_RELEASE_DIR is missing)." \
            "Run ./NerlnetBuild.sh first (--infra torch|onnx|all; libtorch is the default)."
    fi
    if [ -z "$backends" ]; then
        nerl_die "no worker NIF found in $NERLNET_RELEASE_DIR (need libnerlnet_torch.so and/or libnerlnet_onnx.so)." \
            "Run ./NerlnetBuild.sh --infra torch|onnx|all"
    fi
    local lib
    for lib in source_nif nerltensor_nif; do
        if ! nerl_built_lib "$lib" >/dev/null; then
            nerl_die "lib$lib.so is missing from $NERLNET_RELEASE_DIR" "Run ./NerlnetBuild.sh again (it builds source_nif and nerltensor_nif)."
        fi
    done
    nerl_debug "built worker backends: $backends"
}

# ----------------------------------------------------------------------------
# Environment summary
# ----------------------------------------------------------------------------
# nerl_env_summary [--full]  - print OS/toolchain/python/torch details.
nerl_env_summary()
{
    local full="${1:-}"
    local v py otp erl_root
    printf '%sEnvironment%s\n' "$C_BOLD" "$C_RESET"
    nerl_kv "OS" "$(nerl_os_pretty) ($NERL_ARCH)$(nerl_is_raspi && printf ' [Raspberry Pi]')$(nerl_in_docker && printf ' [docker]')"
    nerl_kv "CPUs" "$(nerl_nproc)"
    nerl_kv "Shell" "bash $BASH_VERSION"
    nerl_kv "Repository" "$NERLNET_REPO"
    v="$(nerl_install_conf_get NERLNET_HOME 2>/dev/null || true)"
    if [ -z "$v" ]; then
        v="${C_DIM}not registered (running from this checkout; ./NerlnetInstall.sh registers it)${C_RESET}"
    elif [ "$(nerl_realpath "$v" 2>/dev/null || printf '%s' "$v")" = "$(nerl_realpath "$NERLNET_REPO")" ]; then
        v="prefix $(nerl_prefix) ${C_GREEN}(this checkout)${C_RESET}"
    else
        v="${C_YELLOW}registered checkout is $v${C_RESET} (prefix $(nerl_prefix))"
    fi
    nerl_kv "Install" "$v"
    if nerl_detect_legacy_link >/dev/null 2>&1; then
        nerl_kv "Legacy link" "${C_YELLOW}found in ${NERLNET_LEGACY_LIB_DIR:-} (unused; ./NerlnetInstall.sh migrate)${C_RESET}"
    fi
    if [ "$full" = "--full" ]; then
        v="$(nerl_cxx_version 2>/dev/null || true)"; nerl_kv "C++ compiler" "${v:-${C_RED}not found${C_RESET}}"
        v="$(nerl_cmake_version 2>/dev/null || true)"; nerl_kv "CMake" "${v:-${C_RED}not found${C_RESET}}"
        otp="$(nerl_erlang_otp 2>/dev/null || true)"
        if [ -n "$otp" ]; then
            erl_root="$(nerl_erlang_root 2>/dev/null || true)"
            nerl_kv "Erlang/OTP" "$otp ($erl_root)"
        else
            nerl_kv "Erlang/OTP" "${C_RED}not found${C_RESET}"
        fi
        if nerl_have rebar3; then nerl_kv "rebar3" "$(command -v rebar3)"
        elif [ -x "$NERLNET_REPO/src_erl/rebar3/rebar3" ]; then nerl_kv "rebar3" "$NERLNET_REPO/src_erl/rebar3/rebar3 (not in PATH)"
        else nerl_kv "rebar3" "${C_YELLOW}not found${C_RESET}"; fi
    fi
    py="$(nerl_find_python 2>/dev/null || true)"
    if [ -n "$py" ]; then nerl_kv "Python" "$(nerl_python_version "$py") ($py)"
    else nerl_kv "Python" "${C_YELLOW}not found${C_RESET}"; fi
    nerl_kv "Virtualenv" "${VIRTUAL_ENV:-none active}"
    if [ "$full" = "--full" ]; then
        nerl_kv "libtorch" "$(nerl_torch_status)"
        v="$(nerl_built_backends)"
        nerl_kv "Built NIFs" "${v:-none yet (./NerlnetBuild.sh)}"
    fi
}

# ----------------------------------------------------------------------------
# Help helpers
# ----------------------------------------------------------------------------
# Common flags shared by most scripts; parse with nerl_parse_common_flag.
NERL_COMMON_FLAGS_HELP="Common options:
  -y, --yes          Assume \"yes\" for all confirmations (non-interactive / CI)
  -n, --dry-run      Print what would be done without changing anything
  -v, --verbose      Print every executed command
      --no-color     Disable colored output (or set NO_COLOR=1)
  -h, --help         Show this help and exit"

# Returns 0 if "$1" was a common flag (and applies it), 1 otherwise.
nerl_parse_common_flag()
{
    case "$1" in
        -y|--yes) NERLNET_ASSUME_YES=1 ;;
        -n|--dry-run) NERLNET_DRY_RUN=1 ;;
        -v|--verbose) NERLNET_VERBOSE=1 ;;
        --no-color) nerl_disable_color ;;
        *) return 1 ;;
    esac
    return 0
}

# Standard error for a missing option value.
nerl_need_value()
{
    # $1 = option name, $2 = number of remaining args (including option), $3 = next arg
    if [ "$2" -lt 2 ] || [ -z "${3:-}" ]; then
        nerl_die "option '$1' requires a value" "Run '$(basename "$0") --help' for usage."
    fi
}

nerl_unknown_arg()
{
    nerl_die "unknown argument: '$1'" "Run '$(basename "$0") --help' for the list of options."
}
