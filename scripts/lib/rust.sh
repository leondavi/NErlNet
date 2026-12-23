# shellcheck shell=bash
# -----------------------------------------------------------------------------
# rust.sh - build (when needed) and launch the Rust applications in src_rs/
# (NerlDesigner, NerlWorld), or use the copy installed in P/lib/nerlnet/apps.
# Used by NerlDesigner.sh / NerlWorld.sh.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------

NERLNET_RUST_WS="$NERLNET_REPO/src_rs"
NERLNET_RUST_MANIFEST="$NERLNET_RUST_WS/Cargo.toml"

# Locate cargo (PATH first, then the default rustup location). Prints its path.
nerl_find_cargo()
{
    if nerl_have cargo; then command -v cargo; return 0; fi
    local c="${CARGO_HOME:-$HOME/.cargo}/bin/cargo"
    if [ -x "$c" ]; then echo "$c"; return 0; fi
    return 1
}

nerl_require_cargo()
{
    local cargo
    if cargo="$(nerl_find_cargo)"; then
        if ! nerl_have cargo; then
            # stderr: callers capture stdout as the cargo path ($(nerl_require_cargo)).
            nerl_note "using $cargo (not in PATH; add it with: source \"\$HOME/.cargo/env\")" >&2
        fi
        echo "$cargo"
        return 0
    fi
    nerl_error "Rust (cargo) is required to build this application but was not found."
    nerl_hint "Install Rust with rustup:  curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh"
    if nerl_is_macos; then nerl_hint "or with Homebrew:  brew install rustup && rustup-init"; fi
    nerl_hint "then open a new terminal (or: source \"\$HOME/.cargo/env\") and re-run this script."
    exit 1
}

# True when BIN is missing or any source in the workspace is newer than it.
nerl_rust_needs_build()
{
    local bin="$1" newer
    [ -x "$bin" ] || return 0
    newer="$(find "$NERLNET_RUST_WS" -path "$NERLNET_RUST_WS/target" -prune -o -type f \
        \( -name '*.rs' -o -name 'Cargo.toml' -o -name 'Cargo.lock' -o -path '*/assets/*' \) \
        -newer "$bin" -print 2>/dev/null | head -n 1)"
    [ -n "$newer" ]
}

# Hints for typical native-dependency build failures of the GUI crates.
nerl_rust_build_hints()
{
    nerl_hint "Make sure your toolchain is recent: rustup update"
    if nerl_is_linux; then
        nerl_hint "GUI system libraries: $(nerl_pkg_hint "pkg-config libx11-dev libxkbcommon-dev libwayland-dev libxcursor-dev libxrandr-dev libxi-dev libgl1-mesa-dev" "")"
    elif nerl_is_macos; then
        nerl_hint "Xcode Command Line Tools are required: xcode-select --install"
    fi
    nerl_hint "Re-run with --verbose to see the full cargo command."
}

# nerl_rust_build PACKAGE BIN PROFILE(release|debug) JOBS
nerl_rust_build()
{
    local package="$1" bin="$2" profile="$3" jobs="$4" cargo
    cargo="$(nerl_require_cargo)" || exit 1
    [ -f "$NERLNET_RUST_MANIFEST" ] || nerl_die "Rust workspace not found at $NERLNET_RUST_MANIFEST"
    local cmd=("$cargo" build --manifest-path "$NERLNET_RUST_MANIFEST" -p "$package" --bin "$bin" -j "$jobs")
    if [ "$profile" = release ]; then cmd[${#cmd[@]}]="--release"; fi
    nerl_info "Building $bin ($profile) - the first build downloads crates and can take a few minutes"
    if ! nerl_run "${cmd[@]}"; then
        nerl_error "cargo build failed"
        nerl_rust_build_hints
        exit 1
    fi
}

# Warn when no graphical display is reachable (Linux/SSH sessions).
nerl_check_display()
{
    if nerl_is_linux && [ -z "${DISPLAY:-}" ] && [ -z "${WAYLAND_DISPLAY:-}" ]; then
        nerl_warn "no graphical display detected (DISPLAY/WAYLAND_DISPLAY unset)"
        nerl_hint "Run it on a desktop session, or over SSH with X forwarding: ssh -X <host>"
    fi
}

# nerl_installed_app_bin BIN - the binary installed by NerlnetInstall.sh
# (P/lib/nerlnet/apps/BIN), if present.
nerl_installed_app_bin()
{
    local b
    b="$(nerl_libdir)/apps/$1"
    if [ -x "$b" ]; then printf '%s\n' "$b"; return 0; fi
    return 1
}

# nerl_rust_app_bin PACKAGE BIN PROFILE JOBS REBUILD - the binary to launch:
# builds src_rs when cargo is available and the binary is missing/outdated
# (or REBUILD=1); without cargo an existing checkout build or the installed copy
# (P/lib/nerlnet/apps) is used. Prints the path.
nerl_rust_app_bin()
{
    local package="$1" bin="$2" profile="$3" jobs="$4" rebuild="${5:-0}" target installed t0
    target="$NERLNET_RUST_WS/target/$profile/$bin"
    if [ "$rebuild" = 1 ] || nerl_rust_needs_build "$target"; then
        if [ "$rebuild" != 1 ] && ! nerl_find_cargo >/dev/null; then
            if [ -x "$target" ]; then
                nerl_note "cargo not found - using the existing (possibly outdated) build $target" >&2
                printf '%s\n' "$target"; return 0
            fi
            if installed="$(nerl_installed_app_bin "$bin")"; then
                nerl_note "cargo not found - using the installed $installed" >&2
                printf '%s\n' "$installed"; return 0
            fi
        fi
        [ "$rebuild" = 1 ] || nerl_info "$bin is missing or older than its sources" >&2
        t0=$SECONDS
        nerl_rust_build "$package" "$bin" "$profile" "$jobs" >&2
        nerl_ok "Built $target ($(nerl_fmt_duration $((SECONDS - t0))))" >&2
    else
        nerl_debug "up to date: $target"
    fi
    printf '%s\n' "$target"
}
