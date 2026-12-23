# shellcheck shell=bash
# -----------------------------------------------------------------------------
# nerlnet.sh - Nerlnet conventions: install link, worker backends, built libs, env summary, CLI helpers.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------
# Variables defined here are consumed by the sourcing scripts.
# shellcheck disable=SC2034

# ----------------------------------------------------------------------------
# The /usr/local/lib/nerlnet-lib/NErlNet convention
# ----------------------------------------------------------------------------
# Prints the physical path the link resolves to, or nothing when missing.
nerl_link_target()
{
    [ -e "$NERLNET_LINK" ] || return 1
    nerl_realpath "$NERLNET_LINK"
}

# Status: "ok", "missing", or "other:<path>".
nerl_link_status()
{
    local target repo
    if ! target="$(nerl_link_target)"; then echo "missing"; return 0; fi
    repo="$(nerl_realpath "$NERLNET_REPO")"
    if [ "$target" = "$repo" ]; then echo "ok"; else echo "other:$target"; fi
}

# Warn (or die with --strict as $1) when this checkout isn't the linked one.
# The Erlang runtime, rebar3 config and apiServer hard-code $NERLNET_LINK.
nerl_check_link()
{
    local mode="${1:-warn}" status
    status="$(nerl_link_status)"
    case "$status" in
        ok) nerl_debug "$NERLNET_LINK -> $NERLNET_REPO" ; return 0 ;;
        missing)
            if [ "$mode" = "strict" ]; then
                nerl_die "$NERLNET_LINK does not exist - Nerlnet's Erlang and Python code expect the repository there." \
                    "Run ./NerlnetInstall.sh once (it creates the link, using sudo only for that step)" \
                    "or manually: sudo mkdir -p $NERLNET_LIB_DIR && sudo ln -sfn \"$NERLNET_REPO\" $NERLNET_LINK"
            fi
            nerl_warn "$NERLNET_LINK does not exist (Nerlnet runtime expects the repository there)."
            nerl_hint "Run ./NerlnetInstall.sh to create it."
            return 1 ;;
        other:*)
            local other="${status#other:}"
            if [ "$mode" = "strict" ]; then
                nerl_die "$NERLNET_LINK points to another checkout: $other (this one is $NERLNET_REPO)." \
                    "Nerlnet would run code from $other. Re-link with: ./NerlnetInstall.sh  (or sudo ln -sfn \"$NERLNET_REPO\" $NERLNET_LINK)" \
                    "Or run the scripts from $other instead."
            fi
            nerl_warn "$NERLNET_LINK points to another checkout: $other"
            nerl_hint "This checkout is $NERLNET_REPO; the Erlang runtime and apiServer will use $other."
            nerl_hint "Re-link with ./NerlnetInstall.sh (or: sudo ln -sfn \"$NERLNET_REPO\" $NERLNET_LINK)"
            return 1 ;;
    esac
}

# ----------------------------------------------------------------------------
# Worker backends (torch | onnx | all) and the persisted build choice
# ----------------------------------------------------------------------------
NERLNET_BUILD_CONF="$NERLNET_REPO/build/nerlnet_build.conf"
NERLNET_RELEASE_DIR="$NERLNET_REPO/build/release"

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
    case "$(nerl_link_status)" in
        ok) v="$NERLNET_LINK ${C_GREEN}(linked to this checkout)${C_RESET}" ;;
        missing) v="${C_YELLOW}missing${C_RESET} ($NERLNET_LINK)" ;;
        other:*) v="${C_YELLOW}points to $(nerl_link_target)${C_RESET}" ;;
    esac
    nerl_kv "Nerlnet link" "$v"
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
