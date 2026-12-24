# shellcheck shell=bash
# -----------------------------------------------------------------------------
# onnx.sh - ONNX Runtime discovery and installation for Nerlnet.
# Part of the Nerlnet script helpers; sourced by NerlnetInstall.sh (install and build)
# after scripts/lib/nerlnet_common.sh (uses its logging,
# platform and download helpers). bash 3.2 compatible (macOS /bin/bash).
#
# Used by NerlnetInstall.sh (--onnx*, never needs root) and its build command.
# The result of an installation is build/onnx_env.sh which exports:
#   ONNXRUNTIME_ROOT      root with include/ and lib/libonnxruntime.* (official tarball or Homebrew layout)
#   ONNXRUNTIME_VERSION   e.g. 1.32.0
#   ONNXRUNTIME_VARIANT   cpu | coreml | cuda | cuda12 | cuda13
#   ONNXRUNTIME_TRAINING  1 when the build has the Training API (on-device training)
#   ONNXRUNTIME_SOURCE    download | brew | external | env
#   LD_LIBRARY_PATH (Linux) / DYLD_FALLBACK_LIBRARY_PATH (macOS) runtime fallback
#
# Official packages: https://github.com/microsoft/onnxruntime/releases
#   onnxruntime-osx-arm64-<v>.tgz            (CPU + CoreML execution providers)
#   onnxruntime-osx-x86_64-<v>.tgz           (Intel Macs, last published in 1.23.x)
#   onnxruntime-linux-x64-<v>.tgz            (CPU)
#   onnxruntime-linux-x64-gpu[_cuda12|_cuda13]-<v>.tgz (CUDA / TensorRT providers)
#   onnxruntime-linux-aarch64-<v>.tgz        (CPU, Raspberry Pi 64 bit / Jetson CPU)
#   onnxruntime-training-linux-{x64,aarch64}-<v>.tgz  (Training API, last published in 1.19.2;
#                                             no macOS training packages exist)
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_ONNX_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_ONNX_SH_LOADED=1

NERLNET_ONNX_ENV_FILE="$NERLNET_REPO/build/onnx_env.sh"
NERLNET_ONNX_BASE_URL="${NERLNET_ONNX_BASE_URL:-https://github.com/microsoft/onnxruntime/releases/download}"
# shellcheck disable=SC2034  # used by NerlnetInstall.sh
NERLNET_ONNX_TRAINING_VERSION="1.19.2"   # last release with onnxruntime-training-* packages

# ----------------------------------------------------------------------------
# Defaults
# ----------------------------------------------------------------------------
# Recent stable ONNX Runtime for this platform (NERLNET_ONNX_VERSION overrides).
nerl_onnx_default_version()
{
    if [ -n "${NERLNET_ONNX_VERSION:-}" ]; then echo "$NERLNET_ONNX_VERSION"; return; fi
    if nerl_is_macos && [ "$NERL_ARCH" = "x86_64" ]; then
        echo "1.23.2"   # last release with an osx-x86_64 package
    else
        echo "1.32.0"
    fi
}

# Where downloaded ONNX Runtime builds live: P/lib/nerlnet/onnxruntime (NERLNET_ONNX_DIR overrides).
nerl_onnx_default_dir()
{
    printf '%s' "${NERLNET_ONNX_DIR:-$(nerl_libdir)/onnxruntime}"
}

# ----------------------------------------------------------------------------
# Status of the configured ONNX Runtime (build/onnx_env.sh)
# ----------------------------------------------------------------------------
# Prints KEY from onnx_env.sh without polluting the caller's environment.
nerl_onnx_env_get()
{
    [ -f "$NERLNET_ONNX_ENV_FILE" ] || return 1
    ( unset ONNXRUNTIME_ROOT ONNXRUNTIME_VERSION ONNXRUNTIME_VARIANT ONNXRUNTIME_TRAINING ONNXRUNTIME_SOURCE
      # shellcheck disable=SC1090
      . "$NERLNET_ONNX_ENV_FILE" >/dev/null 2>&1
      eval "printf '%s' \"\${$1:-}\"" )
}

nerl_onnx_status()
{
    if [ -n "${ONNXRUNTIME_ROOT:-}" ]; then
        echo "ONNXRUNTIME_ROOT=$ONNXRUNTIME_ROOT (from environment)"
    elif [ -f "$NERLNET_ONNX_ENV_FILE" ]; then
        local root ver var
        root="$(nerl_onnx_env_get ONNXRUNTIME_ROOT)"
        ver="$(nerl_onnx_env_get ONNXRUNTIME_VERSION)"
        var="$(nerl_onnx_env_get ONNXRUNTIME_VARIANT)"
        if [ -n "$root" ] && [ -d "$root" ]; then
            echo "${ver:-?}${var:+ ($var)} at $root"
        else
            echo "build/onnx_env.sh points to missing '$root' - re-run ./NerlnetInstall.sh --onnx"
        fi
    else
        echo "not installed (./NerlnetInstall.sh --onnx)"
    fi
}

# ----------------------------------------------------------------------------
# Layout helpers
# ----------------------------------------------------------------------------
# Include directory holding onnxruntime_cxx_api.h (tarball: include/, Homebrew: include/onnxruntime/).
nerl_onnx_include_dir()
{
    local d
    for d in "$1/include" "$1/include/onnxruntime"; do
        if [ -f "$d/onnxruntime_cxx_api.h" ]; then echo "$d"; return 0; fi
    done
    return 1
}

nerl_onnx_dir_valid()
{
    nerl_onnx_include_dir "$1" >/dev/null || return 1
    ls "$1"/lib/libonnxruntime.* >/dev/null 2>&1 || ls "$1"/lib64/libonnxruntime.* >/dev/null 2>&1
}

# 1 when the package ships the Training C++ API header.
nerl_onnx_dir_training()
{
    local inc
    inc="$(nerl_onnx_include_dir "$1")" || { echo 0; return; }
    if [ -f "$inc/onnxruntime_training_cxx_api.h" ]; then echo 1; else echo 0; fi
}

# Version recorded in a package (VERSION_NUMBER file or the library name).
nerl_onnx_dir_version()
{
    local d="$1" lib
    if [ -f "$d/VERSION_NUMBER" ]; then head -n 1 "$d/VERSION_NUMBER"; return 0; fi
    for lib in "$d"/lib/libonnxruntime.so.[0-9]*.[0-9]*.[0-9]* "$d"/lib/libonnxruntime.[0-9]*.[0-9]*.[0-9]*.dylib; do
        [ -e "$lib" ] || continue
        basename "$lib" | sed -E 's/^libonnxruntime\.(so\.)?([0-9]+\.[0-9]+\.[0-9]+).*/\2/'
        return 0
    done
    return 1
}

# ----------------------------------------------------------------------------
# Release archives
# ----------------------------------------------------------------------------
# Candidate archive names for VERSION / VARIANT / TRAINING on this platform (one per line).
# Returns 1 when no official package exists for the platform.
nerl_onnx_archive_names()
{
    local version="$1" variant="$2" training="$3"
    if [ "$training" = 1 ]; then
        nerl_is_linux || return 1
        case "$NERL_ARCH" in
            x86_64) echo "onnxruntime-training-linux-x64-${version}.tgz" ;;
            aarch64|arm64) echo "onnxruntime-training-linux-aarch64-${version}.tgz" ;;
            *) return 1 ;;
        esac
        return 0
    fi
    if nerl_is_macos; then
        case "$NERL_ARCH" in
            arm64) echo "onnxruntime-osx-arm64-${version}.tgz" ;;
            x86_64) echo "onnxruntime-osx-x86_64-${version}.tgz"; echo "onnxruntime-osx-universal2-${version}.tgz" ;;
            *) return 1 ;;
        esac
        return 0
    fi
    if nerl_is_linux; then
        case "$NERL_ARCH" in
            x86_64)
                case "$variant" in
                    cuda13) echo "onnxruntime-linux-x64-gpu_cuda13-${version}.tgz" ;;
                    cuda12) echo "onnxruntime-linux-x64-gpu_cuda12-${version}.tgz"; echo "onnxruntime-linux-x64-gpu-${version}.tgz" ;;
                    cuda)   echo "onnxruntime-linux-x64-gpu-${version}.tgz"
                            echo "onnxruntime-linux-x64-gpu_cuda12-${version}.tgz"
                            echo "onnxruntime-linux-x64-gpu_cuda13-${version}.tgz" ;;
                    *)      echo "onnxruntime-linux-x64-${version}.tgz" ;;
                esac ;;
            aarch64|arm64) echo "onnxruntime-linux-aarch64-${version}.tgz" ;;
            *) return 1 ;;
        esac
        return 0
    fi
    return 1
}

# First "<url>" from nerl_onnx_archive_names that exists (HEAD request), or return 1.
nerl_onnx_find_url()
{
    local name url
    if [ "${NERLNET_OFFLINE:-0}" = 1 ]; then
        for name in $(nerl_onnx_archive_names "$1" "$2" "$3"); do
            if [ -f "$(nerl_downloads_dir)/$name" ]; then echo "$NERLNET_ONNX_BASE_URL/v$1/$name"; return 0; fi
        done
        return 1
    fi
    for name in $(nerl_onnx_archive_names "$1" "$2" "$3"); do
        url="$NERLNET_ONNX_BASE_URL/v$1/$name"
        nerl_debug "probing $url"
        if nerl_url_exists "$url"; then echo "$url"; return 0; fi
    done
    return 1
}

# Download URL (verified, see checksums.sh) and extract it atomically into DEST
# (an ONNX Runtime root). DEST is recorded in the manifest (component onnx).
nerl_onnx_install_tgz()
{
    local url="$1" dest="$2"
    local parent archive name tmp top
    parent="$(dirname "$dest")"
    name="$(basename "$url")"
    nerl_require tar tar gnu-tar "to extract ONNX Runtime"
    nerl_fetch_verified "$url" "$name" "${NERLNET_ONNX_SHA256:-}" || \
        nerl_die "could not obtain a verified copy of $name"
    archive="$NERL_FETCHED_FILE"
    nerl_mkdir_tracked "$parent" onnx container
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run tar -xzf "$archive" -C "$parent/.extract-XXXXXX"
        nerl_run mv "$parent/.extract-XXXXXX/${name%.tgz}" "$dest"
        if ! nerl_keep_downloads; then nerl_run rm -f "$archive"; fi
        return 0
    fi

    local sha
    sha="$(nerl_sha256 "$archive")"
    tmp="$(mktemp -d "$parent/.extract-XXXXXX")"
    nerl_on_exit "rm -rf '$tmp'"
    nerl_info "Extracting to a temporary directory..."
    if ! tar -xzf "$archive" -C "$tmp"; then
        rm -f "$archive"
        nerl_die "failed to extract $name (corrupted download?)" \
            "The archive was removed; re-run the same command to download it again."
    fi
    top="$(find "$tmp" -mindepth 1 -maxdepth 1 -type d | head -n 1)"
    if [ -z "$top" ] || ! nerl_onnx_dir_valid "$top"; then
        nerl_die "the archive does not contain include/onnxruntime_cxx_api.h and lib/libonnxruntime.*" "URL: $url"
    fi
    if [ -e "$dest" ]; then rm -rf "$dest.old"; mv "$dest" "$dest.old"; fi
    mv "$top" "$dest"
    rm -rf "$dest.old" "$tmp"
    printf '%s\n' "$sha" > "$dest/.nerlnet-archive-sha256"
    nerl_manifest_add dir-owned "$dest" tree onnx
    if ! nerl_keep_downloads; then rm -f "$archive"; fi
    nerl_ok "ONNX Runtime extracted to $dest"
}

# ----------------------------------------------------------------------------
# build/onnx_env.sh
# ----------------------------------------------------------------------------
# Args: ROOT VERSION VARIANT TRAINING SOURCE
nerl_onnx_write_env()
{
    local root="$1" version="$2" variant="$3" training="$4" source="$5" libdir="$1/lib"
    if [ ! -d "$libdir" ] && [ -d "$root/lib64" ]; then libdir="$root/lib64"; fi
    local libvar="LD_LIBRARY_PATH" libtail="\${LD_LIBRARY_PATH:+:\$LD_LIBRARY_PATH}"
    if nerl_is_macos; then
        libvar="DYLD_FALLBACK_LIBRARY_PATH"
        libtail=":\${DYLD_FALLBACK_LIBRARY_PATH:-\$HOME/lib:/usr/local/lib:/usr/lib}"
    fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_info "[dry-run] would write $NERLNET_ONNX_ENV_FILE (ONNXRUNTIME_ROOT=$root)"
        return 0
    fi
    local out
    mkdir -p "$(dirname "$NERLNET_ONNX_ENV_FILE")"
    out="$(mktemp "$NERLNET_ONNX_ENV_FILE.XXXXXX")"
    cat > "$out" <<EOF
#!/usr/bin/env bash
# Generated by NerlnetInstall.sh - do not edit by hand.
# Source it to build/run Nerlnet's ONNX Runtime workers: . build/onnx_env.sh
# Re-generate with ./NerlnetInstall.sh --onnx (or --onnx-from-brew / --onnx-dir).

export ONNXRUNTIME_SOURCE="$source"
export ONNXRUNTIME_VERSION="$version"
export ONNXRUNTIME_VARIANT="$variant"
export ONNXRUNTIME_TRAINING="$training"
export ONNXRUNTIME_ROOT="$root"
export ONNXRUNTIME_LIB_DIR="$libdir"

# Runtime fallback only - the CMake build embeds an rpath to \$ONNXRUNTIME_LIB_DIR.
case ":\${$libvar:-}:" in
    *":$libdir:"*) ;;
    *) export $libvar="$libdir$libtail" ;;
esac
EOF
    if [ -f "$NERLNET_ONNX_ENV_FILE" ] && cmp -s "$out" "$NERLNET_ONNX_ENV_FILE"; then
        rm -f "$out"
        nerl_ok "$NERLNET_ONNX_ENV_FILE is up to date"
        return 0
    fi
    chmod 755 "$out"
    mv -f "$out" "$NERLNET_ONNX_ENV_FILE"
    nerl_ok "Wrote $NERLNET_ONNX_ENV_FILE"
}

# ----------------------------------------------------------------------------
# Self-test: compile a tiny program, print version / providers / training API.
# ----------------------------------------------------------------------------
nerl_onnx_selftest()
{
    local root="$1" dir inc libdir cxx rc=0 out
    cxx="$(nerl_cxx)" || { nerl_warn "no C++ compiler - skipping the ONNX Runtime self-test"; return 1; }
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_info "[dry-run] would compile and run an ONNX Runtime self-test against $root"
        return 0
    fi
    inc="$(nerl_onnx_include_dir "$root")" || { nerl_warn "self-test: no headers under $root"; return 1; }
    libdir="$root/lib"; [ -d "$libdir" ] || libdir="$root/lib64"
    dir="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-onnx-selftest.XXXXXX")"
    nerl_on_exit "rm -rf '$dir'"
    cat > "$dir/main.cpp" <<'EOF'
// Nerlnet ONNX Runtime self-test: prints the version, the execution providers and the Training API status.
#include <onnxruntime_cxx_api.h>
#include <iostream>
int main() {
    Ort::Env env(ORT_LOGGING_LEVEL_WARNING, "nerlnet_selftest");
    std::cout << "onnxruntime_version=" << Ort::GetVersionString() << "\n";
    std::cout << "providers=";
    for (const auto &p : Ort::GetAvailableProviders()) std::cout << p << " ";
    std::cout << "\ntraining_api=" << (Ort::GetApi().GetTrainingApi(ORT_API_VERSION) ? "yes" : "no") << "\n";
    return 0;
}
EOF
    nerl_info "Compiling a test program against ONNX Runtime..."
    if ! "$cxx" -std=c++17 "$dir/main.cpp" -I"$inc" -L"$libdir" -lonnxruntime -Wl,-rpath,"$libdir" -o "$dir/selftest" \
        > "$dir/build.log" 2>&1; then
        nerl_warn "self-test: compiling against ONNX Runtime failed"
        tail -n 15 "$dir/build.log" | sed 's/^/      /' >&2
        return 1
    fi
    out="$("$dir/selftest" 2>&1)" || rc=$?
    printf '%s\n' "$out" | sed 's/^/      /'
    if [ "$rc" -ne 0 ]; then
        nerl_warn "self-test program failed (exit $rc)"
        return 1
    fi
    nerl_ok "ONNX Runtime self-test passed"
}
