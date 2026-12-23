# shellcheck shell=bash
# -----------------------------------------------------------------------------
# manifest.sh - record of everything NerlnetInstall.sh writes, so uninstall can
# remove exactly that (in reverse order) and re-runs stay idempotent.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh
# after paths.sh. bash 3.2 compatible (macOS /bin/bash).
#
# File: P/share/nerlnet/manifest.tsv, one entry per line, TAB separated:
#   kind <TAB> path <TAB> meta <TAB> component
# kind:
#   file       meta = sha256 of the content we wrote ("-": remove without check)
#   dir-owned  meta = "tree" (whole tree is ours, rm -rf) or
#                     "container" (we created it; removed only when empty)
#   symlink    meta = link target
#   rc-block   path = shell rc file, meta = block marker name (e.g. nerlnet):
#              the lines between "# >>> nerlnet >>>" and "# <<< nerlnet <<<"
#   external   adopted, never deleted (meta = short description)
# component: core | path | tools | torch | onnx | python | apps | desktop | data
#
# Entries are upserted by path: a path keeps the position of its first
# insertion, so identical re-runs rewrite the manifest identically. Nothing is
# written in dry-run mode (NERLNET_DRY_RUN=1).
#
# Contract functions: nerl_manifest_add KIND PATH META COMPONENT (+ helpers below).
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_MANIFEST_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_MANIFEST_SH_LOADED=1

NERL_TAB="$(printf '\t')"

nerl_manifest_file() { printf '%s/manifest.tsv' "$(nerl_datadir)"; }

# Reject values that would break the TSV format.
nerl__manifest_field_ok()
{
    case "$1" in
        *"$NERL_TAB"*|*"
"*) return 1 ;;
    esac
    return 0
}

# nerl_manifest_add KIND PATH META COMPONENT
nerl_manifest_add()
{
    local kind="$1" path="$2" meta="${3:--}" comp="${4:-core}" file dir tmp
    case "$kind" in
        file|dir-owned|symlink|rc-block|external) ;;
        *) nerl_error "manifest: unknown kind '$kind' for $path"; return 1 ;;
    esac
    case "$path" in /*) ;; *) nerl_error "manifest: path must be absolute: $path"; return 1 ;; esac
    if ! nerl__manifest_field_ok "$path" || ! nerl__manifest_field_ok "$meta" || ! nerl__manifest_field_ok "$comp"; then
        nerl_error "manifest: tabs/newlines are not supported in '$path'"
        return 1
    fi
    [ -n "$meta" ] || meta="-"
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
        nerl_debug "manifest (dry-run): $kind $path $meta $comp"
        return 0
    fi
    file="$(nerl_manifest_file)"
    dir="$(dirname "$file")"
    mkdir -p "$dir" || return 1
    tmp="$(mktemp "$dir/.manifest.XXXXXX")" || return 1
    if [ -f "$file" ]; then
        awk -F '\t' -v OFS='\t' -v k="$kind" -v p="$path" -v m="$meta" -v c="$comp" '
            BEGIN { done = 0 }
            $2 == p { if (!done) { print k, p, m, c; done = 1 } ; next }
            { print }
            END { if (!done) print k, p, m, c }' "$file" > "$tmp" || { rm -f "$tmp"; return 1; }
    else
        printf '%s\t%s\t%s\t%s\n' "$kind" "$path" "$meta" "$comp" > "$tmp" || { rm -f "$tmp"; return 1; }
    fi
    if [ -f "$file" ] && cmp -s "$tmp" "$file"; then rm -f "$tmp"; return 0; fi
    mv -f "$tmp" "$file"
}

# nerl_manifest_add_file PATH COMPONENT - record a file with the sha256 of its current content.
nerl_manifest_add_file()
{
    local sha="-"
    if [ "${NERLNET_DRY_RUN:-0}" != 1 ] && [ -f "$1" ]; then sha="$(nerl_sha256 "$1")"; fi
    nerl_manifest_add file "$1" "$sha" "${2:-core}"
}

# nerl_manifest_remove PATH - drop the entry for PATH.
nerl_manifest_remove()
{
    local path="$1" file tmp
    [ "${NERLNET_DRY_RUN:-0}" = 1 ] && return 0
    file="$(nerl_manifest_file)"
    [ -f "$file" ] || return 0
    tmp="$(mktemp "$(dirname "$file")/.manifest.XXXXXX")" || return 1
    awk -F '\t' -v p="$path" '$2 != p' "$file" > "$tmp" || { rm -f "$tmp"; return 1; }
    mv -f "$tmp" "$file"
}

# nerl_manifest_get PATH - prints "kind<TAB>meta<TAB>component" for PATH, returns 1 if absent.
nerl_manifest_get()
{
    local file out
    file="$(nerl_manifest_file)"
    [ -f "$file" ] || return 1
    out="$(awk -F '\t' -v OFS='\t' -v p="$1" '$2 == p { print $1, $3, $4; exit }' "$file")"
    [ -n "$out" ] || return 1
    printf '%s\n' "$out"
}

nerl_manifest_has() { nerl_manifest_get "$1" >/dev/null 2>&1; }

# nerl_manifest_meta PATH - recorded meta (sha256 / target / marker) for PATH.
nerl_manifest_meta()
{
    local e
    e="$(nerl_manifest_get "$1")" || return 1
    printf '%s\n' "$e" | cut -f 2
}

# nerl_manifest_entries [COMPONENT] - all entries (optionally of one component), in order.
nerl_manifest_entries()
{
    local file
    file="$(nerl_manifest_file)"
    [ -f "$file" ] || return 0
    if [ -n "${1:-}" ]; then
        awk -F '\t' -v c="$1" '$4 == c' "$file"
    else
        cat "$file"
    fi
}

# nerl_manifest_entries_reversed [COMPONENT]
nerl_manifest_entries_reversed()
{
    nerl_manifest_entries "${1:-}" | awk '{ a[NR] = $0 } END { for (i = NR; i > 0; i--) print a[i] }'
}

# ----------------------------------------------------------------------------
# Tracked writes
# ----------------------------------------------------------------------------
# nerl_mkdir_tracked DIR COMPONENT [META] - mkdir -p DIR, recording every directory
# this call creates: missing parents as "container", DIR itself as META
# (default "container"; use "tree" for directories whose whole content is ours).
# An existing DIR is recorded with META "tree" only if it is already recorded.
nerl_mkdir_tracked()
{
    local dir="$1" comp="${2:-core}" meta="${3:-container}" d missing="" m
    dir="$(nerl_abspath "$dir")"
    d="$dir"
    while [ ! -d "$d" ] && [ "$d" != "/" ]; do
        missing="$d
$missing"
        d="$(dirname "$d")"
    done
    if [ -z "$missing" ]; then
        # Already there: keep (or refresh) an existing record only.
        if nerl_manifest_has "$dir"; then
            m="$(nerl_manifest_meta "$dir")"
            if [ "$meta" = tree ] && [ "$m" != tree ]; then nerl_manifest_add dir-owned "$dir" tree "$comp"; fi
        fi
        return 0
    fi
    nerl_run mkdir -p "$dir" || return 1
    local IFS_SAVE="$IFS"
    IFS='
'
    for d in $missing; do
        [ -n "$d" ] || continue
        # Shared parents (P/lib, P/lib/nerlnet, ...) belong to core, the leaf to COMPONENT.
        if [ "$d" = "$dir" ]; then nerl_manifest_add dir-owned "$d" "$meta" "$comp"
        else nerl_manifest_add dir-owned "$d" container core; fi
    done
    IFS="$IFS_SAVE"
}

# ----------------------------------------------------------------------------
# Removal (used by uninstall / prune)
# ----------------------------------------------------------------------------
# True when PATH may be deleted recursively: absolute, normalised, deep enough and
# not one of the important roots (/, $HOME, the prefix, the checkout or its parents).
nerl_manifest_path_safe()
{
    local p="$1" r
    case "$p" in
        /*) ;;
        *) return 1 ;;
    esac
    case "$p" in
        */../*|*/..|*/./*|*/.|*//*) return 1 ;;
    esac
    # at least two path components (/a/b)
    case "${p#/}" in */*) ;; *) return 1 ;; esac
    for r in / "$HOME" "$HOME/.local" "$HOME/.config" "$HOME/Applications" "$(nerl_prefix)" \
             "$(nerl_prefix)/bin" "$(nerl_prefix)/lib" "$(nerl_prefix)/share" /usr /usr/local /opt /Applications; do
        [ "$p" = "$(nerl__path_trim "$r")" ] && return 1
    done
    # Never a directory that contains the checkout.
    if [ -n "${NERLNET_REPO:-}" ]; then
        case "$NERLNET_REPO/" in "$p"/*) return 1 ;; esac
    fi
    return 0
}

# Prints the external entries located inside DIR (they must survive rm -rf DIR).
nerl__manifest_externals_under()
{
    local file
    file="$(nerl_manifest_file)"
    [ -f "$file" ] || return 0
    awk -F '\t' -v d="$1/" '$1 == "external" && index($2 "/", d) == 1 { print $2 }' "$file"
}

# Remove the "# >>> MARKER >>>" ... "# <<< MARKER <<<" block from FILE (exactly those lines).
# The file is rewritten in place (cat >) so symlinked dotfiles and permissions survive.
nerl_rc_block_remove()
{
    local file="$1" marker="${2:-nerlnet}" tmp
    [ -f "$file" ] || return 0
    grep -qF "# >>> $marker >>>" "$file" || return 0
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
        nerl_run remove-block "$file" "# >>> $marker >>>"
        return 0
    fi
    tmp="$(mktemp "${TMPDIR:-/tmp}/nerlnet-rc.XXXXXX")" || return 1
    awk -v b="# >>> $marker >>>" -v e="# <<< $marker <<<" '
        $0 == b { skip = 1; next }
        skip && $0 == e { skip = 0; next }
        !skip { print }' "$file" > "$tmp" || { rm -f "$tmp"; return 1; }
    cat "$tmp" > "$file"
    rm -f "$tmp"
    # A file that only held our block (we created it) is removed.
    if [ ! -s "$file" ]; then rm -f "$file"; fi
}

# nerl_manifest_undo KIND PATH META [FORCE] - remove one recorded item.
# Returns 0 when the item is gone (removed or already absent: drop the entry),
# 1 when it was kept (modified by the user, external, non-empty container...).
nerl_manifest_undo()
{
    local kind="$1" path="$2" meta="$3" force="${4:-0}" cur ext
    case "$kind" in
        file)
            if [ ! -e "$path" ] && [ ! -L "$path" ]; then return 0; fi
            if [ "$meta" != "-" ] && [ "$force" != 1 ] && [ -f "$path" ] && [ ! -L "$path" ]; then
                cur="$(nerl_sha256 "$path")"
                if [ "$cur" != "$meta" ]; then
                    nerl_warn "kept $path: it was modified after installation (use --force to remove it)"
                    return 1
                fi
            fi
            nerl_run rm -f "$path" ;;
        dir-owned)
            if [ ! -d "$path" ] || [ -L "$path" ]; then
                if [ -L "$path" ]; then nerl_warn "kept $path: now a symlink, not the directory we created"; return 1; fi
                return 0
            fi
            if [ "$meta" = container ]; then
                if [ -n "$(ls -A "$path" 2>/dev/null)" ]; then
                    nerl_debug "kept $path (not empty)"
                    return 1
                fi
                nerl_run rmdir "$path" 2>/dev/null || return 1
                return 0
            fi
            if ! nerl_manifest_path_safe "$path"; then
                nerl_warn "refusing to delete $path recursively (unsafe path) - remove it by hand if needed"
                return 1
            fi
            ext="$(nerl__manifest_externals_under "$path")"
            if [ -n "$ext" ]; then
                nerl_warn "kept $path: it contains an adopted (external) installation: $ext"
                return 1
            fi
            nerl_run rm -rf "$path" ;;
        symlink)
            if [ ! -L "$path" ]; then
                if [ -e "$path" ]; then nerl_warn "kept $path: no longer a symlink"; return 1; fi
                return 0
            fi
            cur="$(readlink "$path")"
            if [ "$cur" != "$meta" ] && [ "$force" != 1 ]; then
                nerl_warn "kept $path: it now points to $cur (use --force to remove it)"
                return 1
            fi
            nerl_run rm -f "$path" ;;
        rc-block)
            nerl_rc_block_remove "$path" "$meta" || return 1 ;;
        external)
            nerl_info "kept $path (adopted, not installed by Nerlnet)"
            return 0 ;;
        *)
            nerl_warn "manifest: unknown kind '$kind' for $path - kept"
            return 1 ;;
    esac
}
