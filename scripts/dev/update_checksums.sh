#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# update_checksums.sh - download release archives and pin their SHA-256 in
# scripts/lib/checksums.txt (the table NerlnetInstall.sh verifies against).
#
# Every value written here is computed from a real download; nothing is ever
# typed in by hand. For ONNX Runtime assets the hash is cross-checked against
# the GitHub release "digest" when the API answers.
#
# Usage:
#   scripts/dev/update_checksums.sh                 # the default set (small/medium archives)
#   scripts/dev/update_checksums.sh --all           # also the multi-GB CUDA builds
#   scripts/dev/update_checksums.sh URL [URL...]    # specific archives
#   scripts/dev/update_checksums.sh --list          # print the URLs of the sets
# Options:
#   --keep DIR    keep the downloaded archives in DIR (default: a temp dir, removed)
#   --dry-run     hash, but do not modify checksums.txt
# bash 3.2 compatible (macOS /bin/bash).
# -----------------------------------------------------------------------------
set -euo pipefail

HERE="$(cd -P "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd -P "$HERE/../.." && pwd)"
TABLE="$REPO/scripts/lib/checksums.txt"

TORCH="https://download.pytorch.org/libtorch"
ORT="https://github.com/microsoft/onnxruntime/releases/download"
CMAKE_V="3.31.6"
CMAKE="https://github.com/Kitware/CMake/releases/download/v$CMAKE_V"
REBAR3_V="3.24.0"
OTP_V="28.0"

default_set()
{
    cat <<EOF
$TORCH/cpu/libtorch-macos-arm64-2.5.1.zip
$TORCH/cpu/libtorch-cxx11-abi-shared-with-deps-2.5.1%2Bcpu.zip
$TORCH/cpu/libtorch-macos-x86_64-2.2.2.zip
$ORT/v1.32.0/onnxruntime-osx-arm64-1.32.0.tgz
$ORT/v1.32.0/onnxruntime-linux-x64-1.32.0.tgz
$ORT/v1.32.0/onnxruntime-linux-aarch64-1.32.0.tgz
$ORT/v1.23.2/onnxruntime-osx-x86_64-1.23.2.tgz
$ORT/v1.19.2/onnxruntime-training-linux-x64-1.19.2.tgz
$ORT/v1.19.2/onnxruntime-training-linux-aarch64-1.19.2.tgz
$CMAKE/cmake-$CMAKE_V-linux-x86_64.tar.gz
$CMAKE/cmake-$CMAKE_V-linux-aarch64.tar.gz
$CMAKE/cmake-$CMAKE_V-macos-universal.tar.gz
https://github.com/erlang/rebar3/releases/download/$REBAR3_V/rebar3
https://github.com/erlang/otp/releases/download/OTP-$OTP_V/otp_src_$OTP_V.tar.gz
EOF
}

large_set()
{
    cat <<EOF
$TORCH/cu118/libtorch-cxx11-abi-shared-with-deps-2.5.1%2Bcu118.zip
$TORCH/cu121/libtorch-cxx11-abi-shared-with-deps-2.5.1%2Bcu121.zip
$TORCH/cu124/libtorch-cxx11-abi-shared-with-deps-2.5.1%2Bcu124.zip
$ORT/v1.32.0/onnxruntime-linux-x64-gpu_cuda12-1.32.0.tgz
$ORT/v1.32.0/onnxruntime-linux-x64-gpu_cuda13-1.32.0.tgz
EOF
}

# Name under which an URL is pinned (the decoded basename; rebar3 gets its version).
pin_name()
{
    local base
    base="$(basename "$1" | sed 's/%2B/+/g')"
    case "$1" in
        */erlang/rebar3/releases/download/*/rebar3)
            base="rebar3-$(basename "$(dirname "$1")")" ;;
    esac
    printf '%s' "$base"
}

sha256_of()
{
    if command -v sha256sum >/dev/null 2>&1; then sha256sum "$1" | awk '{print $1}'
    else shasum -a 256 "$1" | awk '{print $1}'; fi
}

# GitHub release asset digest ("sha256:<hex>") for ORT URLs, or nothing.
github_digest()
{
    local url="$1" tag name py
    case "$url" in https://github.com/microsoft/onnxruntime/releases/download/*) ;; *) return 0 ;; esac
    tag="$(basename "$(dirname "$url")")"; name="$(basename "$url")"
    py="$(command -v python3 || true)"; [ -n "$py" ] || return 0
    curl -fsSL --connect-timeout 15 --max-time 60 \
        "https://api.github.com/repos/microsoft/onnxruntime/releases/tags/$tag" 2>/dev/null \
      | "$py" -I -c 'import json,sys
name=sys.argv[1]
try:
    d=json.load(sys.stdin)
except Exception:
    sys.exit(0)
for a in d.get("assets", []):
    if a.get("name")==name and str(a.get("digest","")).startswith("sha256:"):
        print(a["digest"][7:]); break' "$name" || true
}

set_pin()
{
    local name="$1" sha="$2" tmp
    tmp="$(mktemp "$TABLE.XXXXXX")"
    if [ -f "$TABLE" ]; then
        awk -v n="$name" '$1 != n' "$TABLE" > "$tmp"
    fi
    printf '%s %s\n' "$name" "$sha" >> "$tmp"
    # keep comments first, then sorted entries
    { grep '^#' "$tmp" || true; grep -v '^#' "$tmp" | grep -v '^[[:space:]]*$' | sort; } > "$tmp.s"
    mv "$tmp.s" "$TABLE"; rm -f "$tmp"
}

KEEP=""; DRY=0; URLS=""
while [ $# -gt 0 ]; do
    case "$1" in
        --all) URLS="$URLS
$(default_set)
$(large_set)" ;;
        --list) printf 'default:\n%s\nlarge (--all):\n%s\n' "$(default_set)" "$(large_set)"; exit 0 ;;
        --keep) KEEP="$2"; shift ;;
        --dry-run) DRY=1 ;;
        -h|--help) sed -n '2,20p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
        http*://*) URLS="$URLS
$1" ;;
        *) echo "unknown argument: $1" >&2; exit 1 ;;
    esac
    shift
done
[ -n "$URLS" ] || URLS="$(default_set)"

if [ -n "$KEEP" ]; then mkdir -p "$KEEP"; WORK="$KEEP"
else WORK="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-checksums.XXXXXX")"; trap 'rm -rf "$WORK"' EXIT; fi

if [ ! -f "$TABLE" ]; then
    printf '%s\n' "# Nerlnet pinned SHA-256 of release archives: <archive-basename> <sha256>" \
        "# Generated by scripts/dev/update_checksums.sh from real downloads - do not edit by hand." > "$TABLE"
fi

fail=0
for url in $URLS; do
    [ -n "$url" ] || continue
    name="$(pin_name "$url")"
    file="$WORK/$name"
    echo "==> $name"
    if [ ! -s "$file" ]; then
        if ! curl -fL --retry 3 --retry-delay 3 --connect-timeout 20 -sS -o "$file.part" "$url"; then
            echo "    download failed - not pinned" >&2; rm -f "$file.part"; fail=1; continue
        fi
        mv "$file.part" "$file"
    fi
    sha="$(sha256_of "$file")"
    echo "    sha256 $sha"
    gh="$(github_digest "$url")"
    if [ -n "$gh" ]; then
        if [ "$gh" = "$sha" ]; then echo "    matches the GitHub release digest"
        else echo "    MISMATCH with the GitHub release digest ($gh) - not pinned" >&2; fail=1; continue; fi
    fi
    if [ "$DRY" = 1 ]; then echo "    (dry-run: not written)"; else set_pin "$name" "$sha"; fi
    if [ -z "$KEEP" ]; then rm -f "$file"; fi
done
echo "Table: $TABLE"
exit "$fail"
