# shellcheck shell=bash
# -----------------------------------------------------------------------------
# torch.sh - libtorch discovery and installation for Nerlnet.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
#
# Used by NerlnetInstall.sh (--torch*, never needs sudo) and NerlnetBuild.sh.
# The result of an installation is build/torch_env.sh which exports:
#   TORCH_ROOT          libtorch root (contains include/, lib/, share/cmake/Torch)
#   TORCH_CMAKE_PREFIX  $TORCH_ROOT/share/cmake/Torch (pass as -DTorch_DIR)
#   TORCH_VERSION       e.g. 2.5.1
#   TORCH_VARIANT       cpu | cuXXX | mps
#   TORCH_CXX_FLAGS     ABI flag on Linux (e.g. -D_GLIBCXX_USE_CXX11_ABI=1)
#   LD_LIBRARY_PATH (Linux) / DYLD_FALLBACK_LIBRARY_PATH (macOS) runtime fallback
# -----------------------------------------------------------------------------

NERLNET_TORCH_ENV_FILE="$NERLNET_REPO/build/torch_env.sh"
NERLNET_TORCH_BASE_URL="${NERLNET_TORCH_BASE_URL:-https://download.pytorch.org/libtorch}"
# Known CUDA builds, newest first; filtered by driver support and probed by HEAD.
NERLNET_TORCH_CUDA_VARIANTS="cu130 cu129 cu128 cu126 cu124 cu121 cu118"

# ----------------------------------------------------------------------------
# Defaults
# ----------------------------------------------------------------------------
# Recent stable libtorch for this platform (NERLNET_TORCH_VERSION overrides).
nerl_torch_default_version()
{
    if [ -n "${NERLNET_TORCH_VERSION:-}" ]; then echo "$NERLNET_TORCH_VERSION"; return; fi
    if nerl_is_macos && [ "$NERL_ARCH" = "x86_64" ]; then
        echo "2.2.2"   # last libtorch release for Intel Macs
    else
        echo "2.5.1"
    fi
}

# Home directory of the human user (the invoking user when run through sudo).
nerl_user_home()
{
    if [ -n "${SUDO_USER:-}" ] && [ "$(id -u)" -eq 0 ]; then
        eval "printf '%s' ~$SUDO_USER"
    else
        printf '%s' "$HOME"
    fi
}

# Where downloaded libtorch builds live (NERLNET_TORCH_DIR overrides).
nerl_torch_default_dir()
{
    printf '%s' "${NERLNET_TORCH_DIR:-$(nerl_user_home)/.local/lib/nerlnet/libtorch}"
}

# ----------------------------------------------------------------------------
# Status of the configured torch (build/torch_env.sh)
# ----------------------------------------------------------------------------
# Prints KEY from torch_env.sh without polluting the caller's environment.
nerl_torch_env_get()
{
    [ -f "$NERLNET_TORCH_ENV_FILE" ] || return 1
    ( unset TORCH_ROOT TORCH_VERSION TORCH_VARIANT TORCH_CMAKE_PREFIX TORCH_SOURCE
      # shellcheck disable=SC1090
      . "$NERLNET_TORCH_ENV_FILE" >/dev/null 2>&1
      eval "printf '%s' \"\${$1:-}\"" )
}

nerl_torch_status()
{
    if [ -n "${TORCH_ROOT:-}" ]; then
        echo "TORCH_ROOT=$TORCH_ROOT (from environment)"
    elif [ -f "$NERLNET_TORCH_ENV_FILE" ]; then
        local root ver var
        root="$(nerl_torch_env_get TORCH_ROOT)"
        ver="$(nerl_torch_env_get TORCH_VERSION)"
        var="$(nerl_torch_env_get TORCH_VARIANT)"
        if [ -n "$root" ] && [ -d "$root" ]; then
            echo "${ver:-?}${var:+ ($var)} at $root"
        else
            echo "build/torch_env.sh points to missing '$root' - re-run ./NerlnetInstall.sh --torch"
        fi
    else
        echo "not installed (./NerlnetInstall.sh --torch)"
    fi
}

# ----------------------------------------------------------------------------
# Network helpers
# ----------------------------------------------------------------------------
# True if URL answers 200 to a HEAD request (redirects followed).
nerl_url_exists()
{
    if nerl_have curl; then
        curl -sfIL -o /dev/null --connect-timeout 15 --max-time 60 "$1"
    elif nerl_have wget; then
        wget -q --spider --timeout=15 "$1"
    else
        return 1
    fi
}

# Resumable download with progress: nerl_download_resumable URL FILE
# Writes FILE.part first and renames it when complete.
nerl_download_resumable()
{
    local url="$1" out="$2" part="$2.part" rc=0
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run curl -fL -C - --retry 3 -o "$part" "$url"
        return 0
    fi
    if nerl_have curl; then
        local progress="-sS"
        if [ -t 2 ]; then progress="-#"; fi
        if [ -s "$part" ]; then nerl_info "Resuming partial download ($(du -h "$part" | awk '{print $1}') so far)"; fi
        curl -fL "$progress" -C - --retry 3 --retry-delay 3 --connect-timeout 20 -o "$part" "$url" || rc=$?
        if [ "$rc" -eq 33 ] || [ "$rc" -eq 36 ]; then
            # Server refused the byte range: start over.
            nerl_warn "resume not possible (curl exit $rc) - restarting the download"
            rm -f "$part"; rc=0
            curl -fL "$progress" --retry 3 --retry-delay 3 --connect-timeout 20 -o "$part" "$url" || rc=$?
        fi
    elif nerl_have wget; then
        wget -c --tries=3 -O "$part" "$url" || rc=$?
    else
        nerl_die "neither curl nor wget is available" "$(nerl_pkg_hint curl curl)"
    fi
    if [ "$rc" -ne 0 ]; then
        nerl_error "download failed (exit $rc): $url"
        nerl_hint "Re-run the same command to resume; the partial file is kept at $part"
        return "$rc"
    fi
    mv "$part" "$out"
}

# ----------------------------------------------------------------------------
# Platform / variant resolution
# ----------------------------------------------------------------------------
# Highest CUDA version supported by the NVIDIA driver (e.g. 12.4) or nothing.
nerl_cuda_driver_version()
{
    nerl_have nvidia-smi || return 1
    local v
    v="$(nvidia-smi 2>/dev/null | sed -n 's/.*CUDA Version: *\([0-9][0-9.]*\).*/\1/p' | head -n 1)"
    [ -n "$v" ] || return 1
    echo "$v"
}

# "12.4" -> 124, "cu124" -> 124
nerl__cuda_num()
{
    local v="${1#cu}"
    case "$v" in
        *.*) echo $(( ${v%%.*} * 10 + $(echo "${v#*.}" | cut -c1) )) ;;
        *) echo "$v" ;;
    esac
}

# Candidate archive URLs for VERSION/VARIANT on this platform (one per line).
# Returns 1 when no official libtorch zip exists for this platform.
nerl_torch_archive_urls()
{
    local version="$1" variant="$2" enc="%2B"
    if nerl_is_macos; then
        case "$NERL_ARCH" in
            arm64) echo "$NERLNET_TORCH_BASE_URL/cpu/libtorch-macos-arm64-${version}.zip" ;;
            x86_64) echo "$NERLNET_TORCH_BASE_URL/cpu/libtorch-macos-x86_64-${version}.zip" ;;
            *) return 1 ;;
        esac
        return 0
    fi
    if nerl_is_linux && [ "$NERL_ARCH" = "x86_64" ]; then
        echo "$NERLNET_TORCH_BASE_URL/${variant}/libtorch-cxx11-abi-shared-with-deps-${version}${enc}${variant}.zip"
        # Starting with 2.7 the cxx11 ABI is the default and newer releases drop the prefix.
        if nerl_version_ge "$version" "2.7.0"; then
            echo "$NERLNET_TORCH_BASE_URL/${variant}/libtorch-shared-with-deps-${version}${enc}${variant}.zip"
        fi
        return 0
    fi
    return 1
}

# First URL from nerl_torch_archive_urls that exists (HEAD), or return 1.
nerl_torch_find_url()
{
    local u
    for u in $(nerl_torch_archive_urls "$1" "$2"); do
        nerl_debug "probing $u"
        if nerl_url_exists "$u"; then echo "$u"; return 0; fi
    done
    return 1
}

# Best CUDA variant for VERSION given driver CUDA DRIVER_VER (probes the server).
nerl_torch_pick_cuda_variant()
{
    local version="$1" driver_num v
    driver_num="$(nerl__cuda_num "$2")"
    for v in $NERLNET_TORCH_CUDA_VARIANTS; do
        [ "$(nerl__cuda_num "$v")" -le "$driver_num" ] || continue
        if nerl_torch_find_url "$version" "$v" >/dev/null; then echo "$v"; return 0; fi
    done
    return 1
}

# ----------------------------------------------------------------------------
# Python / pip torch
# ----------------------------------------------------------------------------
# Python interpreters worth checking for an installed torch, in priority order.
nerl_torch_candidate_pythons()
{
    if [ -n "${VIRTUAL_ENV:-}" ] && [ -x "$VIRTUAL_ENV/bin/python" ]; then echo "$VIRTUAL_ENV/bin/python"; fi
    local venv="${NERLNET_VENV_PATH:-$NERLNET_REPO/.venv}"
    if [ -x "$venv/bin/python" ]; then echo "$venv/bin/python"; fi
    local p
    p="$(nerl_find_python 2>/dev/null || true)"
    if [ -n "$p" ]; then echo "$p"; fi
}

# nerl_torch_probe_python PY - prints "root|cmake_prefix|version|variant|abi" if torch importable.
nerl_torch_probe_python()
{
    "$1" - <<'PY' 2>/dev/null
import os, torch
root = os.path.dirname(torch.__file__)
prefix = os.path.join(torch.utils.cmake_prefix_path, "Torch")
ver = torch.__version__.split("+")[0]
if torch.version.cuda:
    variant = "cu" + torch.version.cuda.replace(".", "")
elif getattr(torch.backends, "mps", None) is not None and torch.backends.mps.is_built():
    variant = "mps"
else:
    variant = "cpu"
abi = ""
try:
    abi = str(int(torch._C._GLIBCXX_USE_CXX11_ABI))
except Exception:
    pass
print("|".join([root, prefix, ver, variant, abi]))
PY
}

# ----------------------------------------------------------------------------
# Installation primitives
# ----------------------------------------------------------------------------
# Version string recorded inside a libtorch directory ("2.5.1+cpu" -> 2.5.1).
nerl_torch_dir_version()
{
    local d="$1"
    if [ -f "$d/build-version" ]; then sed 's/+.*//' "$d/build-version" | head -n 1; return 0; fi
    if [ -f "$d/include/torch/csrc/api/include/torch/version.h" ]; then
        awk '/define TORCH_VERSION_(MAJOR|MINOR|PATCH)/ { v = v (v == "" ? "" : ".") $3 } END { print v }' \
            "$d/include/torch/csrc/api/include/torch/version.h"
        return 0
    fi
    return 1
}

nerl_torch_dir_valid() { [ -f "$1/share/cmake/Torch/TorchConfig.cmake" ]; }

# Download URL and extract it atomically into DEST (a libtorch root).
nerl_torch_install_zip()
{
    local url="$1" dest="$2"
    local parent archive_name archive tmp
    parent="$(dirname "$dest")"
    archive_name="$(basename "$url" | sed 's/%2B/+/g')"
    archive="$parent/.downloads/$archive_name"
    nerl_require unzip unzip unzip "to extract libtorch"
    nerl_run mkdir -p "$parent/.downloads"

    if [ -f "$archive" ]; then
        nerl_info "Reusing downloaded archive $archive"
    else
        nerl_info "Downloading $url"
        nerl_download_resumable "$url" "$archive"
    fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run unzip -q "$archive" -d "$parent/.extract-XXXXXX"
        nerl_run mv "$parent/.extract-XXXXXX/libtorch" "$dest"
        return 0
    fi

    local sha
    sha="$(nerl_sha256 "$archive")"
    nerl_info "sha256: $sha"
    if [ -n "${NERLNET_TORCH_SHA256:-}" ] && [ "$sha" != "$NERLNET_TORCH_SHA256" ]; then
        rm -f "$archive"
        nerl_die "checksum mismatch for $archive_name (expected $NERLNET_TORCH_SHA256)" \
            "The corrupted archive was removed; re-run to download it again."
    fi

    tmp="$(mktemp -d "$parent/.extract-XXXXXX")"
    nerl_on_exit "rm -rf '$tmp'"
    nerl_info "Extracting to a temporary directory..."
    if ! unzip -q "$archive" -d "$tmp"; then
        rm -f "$archive"
        nerl_die "failed to extract $archive_name (corrupted download?)" \
            "The archive was removed; re-run the same command to download it again."
    fi
    nerl_torch_dir_valid "$tmp/libtorch" || \
        nerl_die "the archive does not contain libtorch/share/cmake/Torch/TorchConfig.cmake" "URL: $url"
    if [ -e "$dest" ]; then rm -rf "$dest.old"; mv "$dest" "$dest.old"; fi
    mv "$tmp/libtorch" "$dest"
    rm -rf "$dest.old" "$tmp"
    printf '%s\n' "$sha" > "$dest/.nerlnet-archive-sha256"
    if [ "${NERLNET_TORCH_KEEP_ARCHIVE:-0}" != 1 ]; then rm -f "$archive"; fi
    nerl_ok "libtorch extracted to $dest"
}

# Create a private venv in DEST and pip-install torch VERSION into it
# (used where no official libtorch zip exists, e.g. Linux aarch64).
nerl_torch_install_pip_venv()
{
    local version="$1" dest="$2" py
    py="$(nerl_find_python)" || nerl_die "python3 is required to install torch on $NERL_OS/$NERL_ARCH" \
        "$(nerl_pkg_hint "python3 python3-venv" python)"
    if [ ! -x "$dest/bin/python" ]; then
        nerl_run "$py" -m venv "$dest" || nerl_die "could not create a virtualenv at $dest" \
            "$(nerl_pkg_hint python3-venv python)"
    fi
    nerl_run "$dest/bin/python" -m pip install --quiet --upgrade pip
    nerl_run "$dest/bin/python" -m pip install "torch==$version" || \
        nerl_die "pip could not install torch==$version for $NERL_ARCH" \
            "Pick another version with --torch-version, or install torch yourself and use --torch-from-pip"
}

# Write build/torch_env.sh.
# Args: ROOT CMAKE_PREFIX VERSION VARIANT CXX_FLAGS SOURCE
nerl_torch_write_env()
{
    local root="$1" prefix="$2" version="$3" variant="$4" cxxflags="$5" source="$6"
    # On macOS a set DYLD_FALLBACK_LIBRARY_PATH replaces dyld's defaults, so keep them.
    # Linux: never leave an empty entry (it would mean "current directory").
    local libvar="LD_LIBRARY_PATH" libtail="\${LD_LIBRARY_PATH:+:\$LD_LIBRARY_PATH}"
    if nerl_is_macos; then
        libvar="DYLD_FALLBACK_LIBRARY_PATH"
        libtail=":\${DYLD_FALLBACK_LIBRARY_PATH:-\$HOME/lib:/usr/local/lib:/usr/lib}"
    fi
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run write "$NERLNET_TORCH_ENV_FILE" "TORCH_ROOT=$root"
        return 0
    fi
    mkdir -p "$(dirname "$NERLNET_TORCH_ENV_FILE")"
    cat > "$NERLNET_TORCH_ENV_FILE" <<EOF
#!/usr/bin/env bash
# Generated by NerlnetInstall.sh on $(date '+%Y-%m-%d %H:%M:%S') - do not edit by hand.
# Source it to build/run Nerlnet's libtorch workers: . build/torch_env.sh
# Re-generate with ./NerlnetInstall.sh --torch (or --torch-from-pip).

export TORCH_SOURCE="$source"
export TORCH_VERSION="$version"
export TORCH_VARIANT="$variant"
export TORCH_ROOT="$root"
export TORCH_CMAKE_PREFIX="$prefix"
export TORCH_CXX_FLAGS="$cxxflags"
export TORCH_LIB_DIR="$root/lib"
export TORCH_INCLUDE_MAIN="$root/include"
export TORCH_INCLUDE_API="$root/include/torch/csrc/api/include"
export TORCH_INCLUDE="$root/include:$root/include/torch/csrc/api/include"

# Runtime fallback only - the CMake build embeds an rpath to \$TORCH_ROOT/lib.
case ":\${$libvar:-}:" in
    *":$root/lib:"*) ;;
    *) export $libvar="$root/lib$libtail" ;;
esac

case ":\${CMAKE_PREFIX_PATH:-}:" in
    *":$prefix:"*) ;;
    *) export CMAKE_PREFIX_PATH="$prefix\${CMAKE_PREFIX_PATH:+:\$CMAKE_PREFIX_PATH}" ;;
esac
EOF
    if nerl_is_macos; then
        cat >> "$NERLNET_TORCH_ENV_FILE" <<'EOF'

# libtorch for macOS bundles its own libomp: never link a second OpenMP runtime
# (Homebrew's libomp) into the same process - Nerlnet builds with USE_OpenMP=OFF.
EOF
    fi
    chmod +x "$NERLNET_TORCH_ENV_FILE"
    nerl_ok "Wrote $NERLNET_TORCH_ENV_FILE"
}

# Compile and run a tiny program against libtorch. Args: ROOT CMAKE_PREFIX CXX_FLAGS
nerl_torch_selftest()
{
    local root="$1" prefix="$2" cxxflags="$3" dir rc=0
    nerl_have cmake || { nerl_warn "cmake not found - skipping the libtorch self-test"; return 1; }
    nerl_cxx >/dev/null || { nerl_warn "no C++ compiler - skipping the libtorch self-test"; return 1; }
    if [ "$NERLNET_DRY_RUN" = 1 ]; then
        nerl_run cmake -S "<tmp>/selftest" -B "<tmp>/selftest/build" "-DTorch_DIR=$prefix"
        return 0
    fi
    dir="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-torch-selftest.XXXXXX")"
    nerl_on_exit "rm -rf '$dir'"
    cat > "$dir/CMakeLists.txt" <<'EOF'
cmake_minimum_required(VERSION 3.18)
project(nerlnet_torch_selftest CXX)
find_package(Torch REQUIRED)
add_executable(selftest main.cpp)
target_link_libraries(selftest "${TORCH_LIBRARIES}")
set_property(TARGET selftest PROPERTY CXX_STANDARD 17)
EOF
    cat > "$dir/main.cpp" <<'EOF'
// Nerlnet libtorch self-test: prints the version and available accelerators.
#include <torch/torch.h>
#include <iostream>
#if defined(__has_include)
#  if __has_include(<torch/mps.h>)
#    include <torch/mps.h>
#    define NERL_HAVE_MPS_API 1
#  endif
#endif
int main() {
    torch::Tensor a = torch::ones({2, 3});
    torch::Tensor b = torch::full({3, 2}, 2.0);
    const double v = torch::matmul(a, b).sum().item<double>();  // expect 24
    std::cout << "libtorch_version=" << TORCH_VERSION_MAJOR << "." << TORCH_VERSION_MINOR
              << "." << TORCH_VERSION_PATCH << "\n";
    std::cout << "cuda_available=" << (torch::cuda::is_available() ? "yes" : "no")
              << " cuda_devices=" << torch::cuda::device_count() << "\n";
#ifdef NERL_HAVE_MPS_API
    std::cout << "mps_available=" << (torch::mps::is_available() ? "yes" : "no") << "\n";
#else
    std::cout << "mps_available=n/a\n";
#endif
    std::cout << "matmul_check=" << (v == 24.0 ? "ok" : "FAILED") << "\n";
    return v == 24.0 ? 0 : 1;
}
EOF
    local cfg=(cmake -S "$dir" -B "$dir/build" -DCMAKE_BUILD_TYPE=Release
        "-DTorch_DIR=$prefix" "-DCMAKE_PREFIX_PATH=$root" -DCMAKE_POLICY_VERSION_MINIMUM=3.5)
    if [ -n "$cxxflags" ]; then cfg[${#cfg[@]}]="-DCMAKE_CXX_FLAGS=$cxxflags"; fi
    nerl_info "Compiling a test program against libtorch (takes ~30s)..."
    if ! "${cfg[@]}" > "$dir/configure.log" 2>&1; then
        nerl_warn "self-test: CMake could not configure against libtorch"
        tail -n 15 "$dir/configure.log" | sed 's/^/      /' >&2
        if grep -qi cuda "$dir/configure.log"; then
            nerl_hint "CUDA builds of libtorch need the CUDA toolkit (nvcc) installed to compile against them."
        fi
        return 1
    fi
    if ! cmake --build "$dir/build" --parallel "$(nerl_nproc)" > "$dir/build.log" 2>&1; then
        nerl_warn "self-test: compiling against libtorch failed"
        tail -n 15 "$dir/build.log" | sed 's/^/      /' >&2
        return 1
    fi
    local out
    out="$("$dir/build/selftest" 2>&1)" || rc=$?
    printf '%s\n' "$out" | sed 's/^/      /'
    if [ "$rc" -ne 0 ]; then
        nerl_warn "self-test program failed (exit $rc)"
        return 1
    fi
    nerl_ok "libtorch self-test passed"
}
