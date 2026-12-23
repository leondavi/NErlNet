# shellcheck shell=bash
# -----------------------------------------------------------------------------
# checksums.sh - verified, resumable downloads of release archives.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh
# after paths.sh. bash 3.2 compatible (macOS /bin/bash).
#
# Verification order for an archive NAME (its basename):
#   1. an explicit expected value (e.g. NERLNET_TORCH_SHA256)       -> must match
#   2. the pinned table scripts/lib/checksums.txt                   -> must match
#   3. the GitHub release asset digest (github.com/.../releases/...) -> must match
#   4. the hash seen the first time (cache/checksums-tofu.txt)      -> must match
#   5. otherwise trust on first use with a warning, or fail with --require-checksums
# A mismatch always deletes the archive and fails. Cached archives are verified
# again every time they are used. Downloads go to $(nerl_cache_dir)/downloads and
# resume from NAME.part when interrupted.
#
# Knobs: NERLNET_REQUIRE_CHECKSUMS=1  NERLNET_OFFLINE=1  NERLNET_CHECKSUMS_FILE=<table>
# Contract function: nerl_verify_checksum FILE NAME [URL] [EXPECTED]
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_CHECKSUMS_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_CHECKSUMS_SH_LOADED=1

NERLNET_REQUIRE_CHECKSUMS="${NERLNET_REQUIRE_CHECKSUMS:-0}"
NERLNET_OFFLINE="${NERLNET_OFFLINE:-0}"

nerl_checksum_table() { printf '%s' "${NERLNET_CHECKSUMS_FILE:-$NERLNET_SCRIPTS_LIB_DIR/checksums.txt}"; }
nerl_downloads_dir()  { printf '%s/downloads' "$(nerl_cache_dir)"; }
nerl__tofu_file()     { printf '%s/checksums-tofu.txt' "$(nerl_cache_dir)"; }

# nerl_checksum_pinned NAME - pinned sha256 of NAME, or return 1.
nerl_checksum_pinned()
{
    local table v
    table="$(nerl_checksum_table)"
    [ -f "$table" ] || return 1
    v="$(awk -v n="$1" '$1 == n && $2 ~ /^[0-9a-f]+$/ && length($2) == 64 { print $2; exit }' "$table")"
    [ -n "$v" ] || return 1
    printf '%s\n' "$v"
}

# nerl_checksum_remote URL - sha256 published by GitHub for a release asset URL, or return 1.
nerl_checksum_remote()
{
    local url="$1" rest owner repo tag name py
    [ "$NERLNET_OFFLINE" = 1 ] && return 1
    case "$url" in https://github.com/*/*/releases/download/*/*) ;; *) return 1 ;; esac
    rest="${url#https://github.com/}"
    owner="${rest%%/*}"; rest="${rest#*/}"
    repo="${rest%%/*}"; rest="${rest#*/releases/download/}"
    tag="${rest%%/*}"; name="${rest#*/}"
    py="$(nerl_find_python 2>/dev/null)" || return 1
    nerl_have curl || return 1
    local v
    v="$(curl -fsSL --connect-timeout 10 --max-time 30 \
            "https://api.github.com/repos/$owner/$repo/releases/tags/$tag" 2>/dev/null \
        | "$py" -I -c 'import json, sys
name = sys.argv[1]
try:
    data = json.load(sys.stdin)
except Exception:
    sys.exit(0)
for a in data.get("assets", []):
    d = str(a.get("digest") or "")
    if a.get("name") == name and d.startswith("sha256:") and len(d) == 71:
        print(d[7:])
        break' "$name" 2>/dev/null)" || true
    [ -n "$v" ] || return 1
    printf '%s\n' "$v"
}

nerl__tofu_get()
{
    local f
    f="$(nerl__tofu_file)"
    [ -f "$f" ] || return 1
    awk -v n="$1" '$1 == n { v = $2 } END { if (v != "") print v; else exit 1 }' "$f"
}

nerl__tofu_set()
{
    local f
    f="$(nerl__tofu_file)"
    mkdir -p "$(dirname "$f")" 2>/dev/null || return 0
    printf '%s %s\n' "$1" "$2" >> "$f"
}

# nerl_verify_checksum FILE NAME [URL] [EXPECTED]
# 0 = accepted, 1 = rejected (on a mismatch FILE is deleted).
nerl_verify_checksum()
{
    local file="$1" name="$2" url="${3:-}" expected="${4:-}" sha want source
    [ -f "$file" ] || { nerl_error "checksum: $file does not exist"; return 1; }
    sha="$(nerl_sha256 "$file")"
    if [ -n "$expected" ]; then
        want="$expected"; source="the expected value you provided"
    elif want="$(nerl_checksum_pinned "$name")"; then
        source="the pinned checksum (scripts/lib/checksums.txt)"
    elif [ -n "$url" ] && want="$(nerl_checksum_remote "$url")"; then
        source="the GitHub release digest"
    elif want="$(nerl__tofu_get "$name")"; then
        source="the checksum recorded when it was first downloaded"
    else
        want=""
    fi
    if [ -n "$want" ]; then
        if [ "$sha" = "$want" ]; then
            nerl_ok "sha256 verified against $source: $name"
            return 0
        fi
        rm -f "$file"
        nerl_error "checksum mismatch for $name"
        nerl_hint "expected $want ($source)"
        nerl_hint "got      $sha - the archive was deleted; re-run to download it again"
        return 1
    fi
    if [ "$NERLNET_REQUIRE_CHECKSUMS" = 1 ]; then
        nerl_error "no known checksum for $name and --require-checksums is set (sha256 $sha)"
        nerl_hint "Pin it with scripts/dev/update_checksums.sh, or drop --require-checksums to trust it on first use."
        return 1
    fi
    nerl_warn "no pinned checksum for $name - trusting it on first use (sha256 $sha)"
    nerl_hint "Later downloads must match this hash; use --require-checksums to refuse unpinned archives."
    nerl__tofu_set "$name" "$sha"
    return 0
}

# ----------------------------------------------------------------------------
# Network helpers
# ----------------------------------------------------------------------------
# True if URL answers 200 to a HEAD request (redirects followed).
nerl_url_exists()
{
    [ "$NERLNET_OFFLINE" = 1 ] && return 1
    case "$1" in
        file://*) [ -f "${1#file://}" ]; return ;;
    esac
    if nerl_have curl; then
        curl -sfIL -o /dev/null --connect-timeout 15 --max-time 60 "$1"
    elif nerl_have wget; then
        wget -q --spider --timeout=15 "$1"
    else
        return 1
    fi
}

# Sets NERL_CURL_CMD (array) to the exact curl command used to download URL into PART.
nerl__curl_cmd()
{
    local url="$1" part="$2" progress="-sS"
    if [ -t 2 ] && [ "${NERLNET_DRY_RUN:-0}" != 1 ]; then progress="-#"; fi
    NERL_CURL_CMD=(curl -fL "$progress" -C - --retry 3 --retry-delay 3 --connect-timeout 20 -o "$part" "$url")
}

# Resumable download with progress: nerl_download_resumable URL FILE
# Writes FILE.part first and renames it when complete. In dry-run mode prints
# the exact command that would run.
nerl_download_resumable()
{
    local url="$1" out="$2" part="$2.part" rc=0
    if [ "$NERLNET_OFFLINE" = 1 ]; then
        nerl_error "offline mode: cannot download $url"
        return 1
    fi
    if nerl_have curl; then
        nerl__curl_cmd "$url" "$part"
        if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
            nerl_run "${NERL_CURL_CMD[@]}"
            return 0
        fi
        if [ -s "$part" ]; then nerl_info "Resuming partial download ($(du -h "$part" | awk '{print $1}') so far)"; fi
        nerl_debug "+ $(nerl_quote_cmd "${NERL_CURL_CMD[@]}")"
        "${NERL_CURL_CMD[@]}" || rc=$?
        if [ "$rc" -eq 33 ] || [ "$rc" -eq 36 ]; then
            # Server refused the byte range: start over.
            nerl_warn "resume not possible (curl exit $rc) - restarting the download"
            rm -f "$part"; rc=0
            nerl__curl_cmd "$url" "$part"
            "${NERL_CURL_CMD[@]}" || rc=$?
        fi
    elif nerl_have wget; then
        if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then nerl_run wget -c --tries=3 -O "$part" "$url"; return 0; fi
        wget -c --tries=3 -O "$part" "$url" || rc=$?
    else
        nerl_die "neither curl nor wget is available" "$(nerl_pkg_hint curl curl)"
    fi
    if [ "$rc" -ne 0 ]; then
        nerl_error "download failed (exit $rc): $url"
        nerl_hint "Re-run the same command to resume; the partial file is kept at $part"
        return "$rc"
    fi
    mv -f "$part" "$out"
}

# nerl_fetch_verified URL [NAME] [EXPECTED_SHA256]
# Make a verified copy of URL available in the downloads cache; sets NERL_FETCHED_FILE.
# Reuses (and re-verifies) a cached archive, resumes a partial one, fails on a mismatch.
nerl_fetch_verified()
{
    local url="$1" name="${2:-}" expected="${3:-}" dir file pinned
    [ -n "$name" ] || name="$(basename "$url" | sed 's/%2B/+/g')"
    dir="$(nerl_downloads_dir)"
    file="$dir/$name"
    # shellcheck disable=SC2034  # read by the callers
    NERL_FETCHED_FILE="$file"
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
        if [ -f "$file" ]; then
            nerl_info "[dry-run] would re-verify the cached archive $file"
        else
            nerl_run mkdir -p "$dir"
            nerl_download_resumable "$url" "$file"
        fi
        if pinned="$(nerl_checksum_pinned "$name")"; then
            nerl_note "[dry-run] would verify sha256 $pinned (pinned)"
        else
            nerl_note "[dry-run] $name has no pinned checksum (GitHub digest or trust on first use)"
        fi
        return 0
    fi
    mkdir -p "$dir" || return 1
    if [ -f "$file" ]; then
        nerl_info "Using the cached archive $file"
    else
        if [ "$NERLNET_OFFLINE" = 1 ]; then
            nerl_error "offline mode: $name is not in the download cache ($dir)"
            nerl_hint "Copy the archive there, or re-run without --offline."
            return 1
        fi
        nerl_info "Downloading $url"
        nerl_download_resumable "$url" "$file" || return 1
    fi
    nerl_verify_checksum "$file" "$name" "$url" "$expected"
}
