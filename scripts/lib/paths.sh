# shellcheck shell=bash
# -----------------------------------------------------------------------------
# paths.sh - the per-user (sudo-free) Nerlnet install layout and the install
# registry U/install.conf. Part of the Nerlnet script helpers; sourced by
# scripts/lib/nerlnet_common.sh. bash 3.2 compatible (macOS /bin/bash).
#
# Layout (P = install prefix, U = user directory):
#   P/bin/{nerlnet,nerldesigner,nerlworld}   command wrappers
#   P/lib/nerlnet/                           libtorch/, onnxruntime/, tools/, venv/, apps/
#   P/share/nerlnet/                         manifest.tsv, nerlnet-env.{sh,fish}, install.log, .lock
#   U/install.conf                           install registry (key=value, never sourced)
#   U/settings.json, U/json/                 user data (kept by uninstall)
#   ${XDG_STATE_HOME:-~/.local/state}/nerlnet   state and logs
#   ${XDG_CACHE_HOME:-~/.cache}/nerlnet         cache (downloads/)
#
# Contract functions (used by other scripts - keep names and semantics):
#   nerl_prefix nerl_libdir nerl_datadir nerl_bindir nerl_user_dir
#   nerl_state_dir nerl_cache_dir nerl_runtime_dir
#   nerl_install_conf_path nerl_install_conf_get KEY nerl_install_conf_set KEY VALUE
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_PATHS_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_PATHS_SH_LOADED=1

# shellcheck disable=SC2034  # used by NerlnetInstall.sh
NERLNET_INSTALL_SCHEMA_VERSION=1

# Strip trailing slashes (but keep "/").
nerl__path_trim()
{
    local p="$1"
    while [ "${#p}" -gt 1 ] && [ "${p%/}" != "$p" ]; do p="${p%/}"; done
    printf '%s' "$p"
}

# Make PATH absolute (relative to the current directory) without requiring it to exist.
nerl_abspath()
{
    local p="$1"
    # shellcheck disable=SC2088
    case "$p" in
        "~") p="$HOME" ;;
        "~/"*) p="$HOME/${p#\~/}" ;;
        /*) ;;
        *) p="$(pwd -P)/$p" ;;
    esac
    nerl__path_trim "$p"
}

# U: the user directory (settings, json, install.conf). NERLNET_USER_DIR overrides.
nerl_user_dir()
{
    nerl__path_trim "${NERLNET_USER_DIR:-$HOME/.nerlnet}"
}

nerl_install_conf_path() { printf '%s/install.conf' "$(nerl_user_dir)"; }

# nerl_install_conf_get KEY - value of KEY in U/install.conf (last wins).
# Returns 1 when the file or the key is missing. The file is parsed, never sourced.
nerl_install_conf_get()
{
    local key="$1" file v
    file="$(nerl_install_conf_path)"
    [ -f "$file" ] || return 1
    case "$key" in ''|*[!A-Za-z0-9_]*) return 1 ;; esac
    grep -q "^$key=" "$file" 2>/dev/null || return 1
    v="$(sed -n "s/^$key=//p" "$file" | tail -n 1)"
    printf '%s\n' "$v"
}

# nerl_install_conf_set KEY VALUE - set one key in U/install.conf atomically
# (write a temp file in the same directory, then rename). Keeps the other keys
# and their order. Honours NERLNET_DRY_RUN (prints, writes nothing).
nerl_install_conf_set()
{
    local key="$1" value="$2" file dir tmp
    case "$key" in
        ''|[0-9]*|*[!A-Za-z0-9_]*) nerl_error "install.conf: invalid key '$key'"; return 1 ;;
    esac
    case "$value" in
        *"
"*) nerl_error "install.conf: the value of $key must be a single line"; return 1 ;;
    esac
    file="$(nerl_install_conf_path)"
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
        printf '%s %s[dry-run]%s set %s=%s in %s\n' "$(nerl__prefix)" "$C_YELLOW" "$C_RESET" "$key" "$value" "$file"
        return 0
    fi
    dir="$(dirname "$file")"
    mkdir -p "$dir" || return 1
    tmp="$(mktemp "$dir/.install.conf.XXXXXX")" || return 1
    if [ -f "$file" ]; then
        awk -v k="$key" -v v="$value" '
            BEGIN { done = 0 }
            index($0, k "=") == 1 { if (!done) { print k "=" v; done = 1 } ; next }
            { print }
            END { if (!done) print k "=" v }' "$file" > "$tmp" || { rm -f "$tmp"; return 1; }
    else
        {
            printf '# Nerlnet install registry - written by NerlnetInstall.sh. key=value, never sourced.\n'
            printf '%s=%s\n' "$key" "$value"
        } > "$tmp" || { rm -f "$tmp"; return 1; }
    fi
    if [ -f "$file" ] && cmp -s "$tmp" "$file"; then rm -f "$tmp"; return 0; fi
    chmod 644 "$tmp" 2>/dev/null || true
    mv -f "$tmp" "$file"
}

# P: install prefix. NERLNET_PREFIX -> install.conf -> ~/.local
nerl_prefix()
{
    local p="${NERLNET_PREFIX:-}"
    if [ -z "$p" ]; then p="$(nerl_install_conf_get NERLNET_PREFIX 2>/dev/null || true)"; fi
    if [ -z "$p" ]; then p="$HOME/.local"; fi
    nerl__path_trim "$p"
}

nerl_bindir()  { printf '%s/bin' "$(nerl_prefix)"; }
nerl_libdir()  { printf '%s/lib/nerlnet' "$(nerl_prefix)"; }
nerl_datadir() { printf '%s/share/nerlnet' "$(nerl_prefix)"; }

# State and logs (NerlnetRun daemon pid/log, ETS dumps). NERLNET_STATE_DIR overrides.
nerl_state_dir()
{
    nerl__path_trim "${NERLNET_STATE_DIR:-${XDG_STATE_HOME:-$HOME/.local/state}/nerlnet}"
}

# Cache (downloads/). NERLNET_CACHE_DIR overrides.
nerl_cache_dir()
{
    nerl__path_trim "${NERLNET_CACHE_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet}"
}

# True when HOME is usable for per-user files (set, a directory we own and can write).
nerl__home_usable()
{
    [ -n "${HOME:-}" ] && [ -d "$HOME" ] && [ -w "$HOME" ] || return 1
    [ "$(nerl_stat_uid "$HOME" 2>/dev/null)" = "$(id -u)" ]
}

# Runtime root used by the Erlang/Python runtime for transient files (jsons/,
# torch/models/pt/<sha>/, onnx/models/<sha>/, run/, logs/, results/, temp_data/).
# Same resolution as the Erlang/Python/Rust resolvers:
#   $NERLNET_RUNTIME_DIR
#   Linux: ${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet/run   macOS: $HOME/Library/Caches/nerlnet/run
#   HOME unusable: ${TMPDIR:-/tmp}/nerlnet-<uid>
# Pure: prints the path, creates nothing (see nerl_runtime_dir_ensure).
nerl_runtime_dir()
{
    if [ -n "${NERLNET_RUNTIME_DIR:-}" ]; then nerl__path_trim "$NERLNET_RUNTIME_DIR"; return 0; fi
    if nerl__home_usable; then
        if [ "$(uname -s 2>/dev/null)" = Darwin ]; then
            nerl__path_trim "$HOME/Library/Caches/nerlnet/run"
        else
            nerl__path_trim "${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet/run"
        fi
        return 0
    fi
    nerl__path_trim "${TMPDIR:-/tmp}"
    printf '/nerlnet-%s\n' "$(id -u)"
}

# Owner uid / permission bits (octal) of a path, GNU and BSD stat.
nerl_stat_uid()
{
    stat -c %u "$1" 2>/dev/null || stat -f %u "$1" 2>/dev/null
}
nerl_stat_mode()
{
    stat -c %a "$1" 2>/dev/null || stat -f %Lp "$1" 2>/dev/null
}

# True when DIR is a real directory owned by us with no group/other write bits.
nerl__dir_private_ok()
{
    local d="$1" mode
    [ -d "$d" ] && [ ! -L "$d" ] || return 1
    [ "$(nerl_stat_uid "$d")" = "$(id -u)" ] || return 1
    mode="$(nerl_stat_mode "$d")" || return 1
    [ $(( 8#$mode & 8#022 )) -eq 0 ]
}

# nerl_runtime_dir_ensure [SUBDIR...] - create the runtime root (mode 0700, umask 077)
# and the given subdirectories, and validate them: the root's parent must be ours
# (or root-owned with the sticky bit, e.g. /tmp); the root and every component
# below it must be directories owned by us without group/other write.
# Prints the root on success; returns 1 with an error otherwise.
nerl_runtime_dir_ensure()
{
    local root parent puid pmode sub d rel part
    root="$(nerl_runtime_dir)"
    parent="$(dirname "$root")"
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then printf '%s\n' "$root"; return 0; fi
    ( umask 077 && mkdir -p "$root" ) || { nerl_error "cannot create the runtime directory $root"; return 1; }
    chmod 700 "$root" 2>/dev/null || true
    puid="$(nerl_stat_uid "$parent")"
    if [ "$puid" != "$(id -u)" ]; then
        pmode="$(nerl_stat_mode "$parent")"
        if [ "$puid" != 0 ] || [ $(( 8#${pmode:-0} & 8#1000 )) -eq 0 ]; then
            nerl_error "unsafe runtime directory parent $parent (owner uid $puid, mode $pmode)"
            nerl_hint "Set NERLNET_RUNTIME_DIR to a directory you own."
            return 1
        fi
    fi
    if ! nerl__dir_private_ok "$root"; then
        nerl_error "unsafe runtime directory $root (must be a directory owned by you, not group/other writable)"
        nerl_hint "Fix with: chmod 700 '$root'  (or set NERLNET_RUNTIME_DIR)"
        return 1
    fi
    for sub in "$@"; do
        ( umask 077 && mkdir -p "$root/$sub" ) || { nerl_error "cannot create $root/$sub"; return 1; }
        d="$root"; rel="$sub"
        while [ -n "$rel" ]; do
            part="${rel%%/*}"
            if [ "$part" = "$rel" ]; then rel=""; else rel="${rel#*/}"; fi
            [ -n "$part" ] || continue
            d="$d/$part"
            if ! nerl__dir_private_ok "$d"; then
                nerl_error "unsafe runtime directory $d (must be owned by you, not group/other writable)"
                return 1
            fi
        done
    done
    printf '%s\n' "$root"
}

# Version of this checkout (VERSION file at the repository root).
nerl_checkout_version()
{
    local f="${NERLNET_REPO:-}/VERSION"
    if [ -f "$f" ]; then head -n 1 "$f" | tr -d '[:space:]'; return 0; fi
    return 1
}
