# shellcheck shell=bash
# -----------------------------------------------------------------------------
# apps.sh - install the Nerlnet desktop applications (NerlDesigner, NerlWorld)
# per user, without root: release binaries in P/lib/nerlnet/apps, plus
#   Linux: freedesktop .desktop entries and a hicolor icon
#   macOS: minimal ~/Applications/<App>.app bundles (Info.plist with
#          LSEnvironment NERLNET_HOME, .icns icon, ad-hoc code signature)
# Every created path is recorded in the install manifest when manifest.sh is
# loaded (nerl_manifest_add), so uninstall removes exactly that.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash).
#
# Contract:
#   nerl_apps_install PREFIX DESKTOP     DESKTOP: 1|yes|on to add menu entries / .app bundles
#   nerl_apps_uninstall [PREFIX]         remove what nerl_apps_install created
# Knobs: NERLNET_APPS_PREBUILT_DIR=<dir with nerldesigner/nerlworld> skips cargo;
#   NERLNET_APPS_JOBS cargo jobs; XDG_DATA_HOME (Linux), HOME (macOS ~/Applications).
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_APPS_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_APPS_SH_LOADED=1

NERL_APPS_BINS="nerldesigner nerlworld"
NERL_APPS_ICON_ID="org.nerlnet.Nerlnet"

nerl__apps_title()
{
    case "$1" in nerldesigner) echo NerlDesigner ;; nerlworld) echo NerlWorld ;; *) echo "$1" ;; esac
}
nerl__apps_comment()
{
    case "$1" in
        nerldesigner) echo "Design Nerlnet workers, clusters, communication maps and experiments" ;;
        nerlworld) echo "Run, monitor and explore Nerlnet experiments" ;;
    esac
}
nerl__apps_mime()
{
    case "$1" in nerldesigner) echo "application/json;" ;; *) echo "" ;; esac
}
nerl__apps_truthy() { case "$(nerl_lower "${1:-0}")" in 1|yes|on|true|y) return 0 ;; *) return 1 ;; esac; }
nerl_apps_dir() { printf '%s/lib/nerlnet/apps' "${1:-$(nerl_prefix)}"; }
nerl__apps_xdg_data() { printf '%s' "${XDG_DATA_HOME:-$HOME/.local/share}"; }
nerl__apps_desktop_file() { printf '%s/applications/org.nerlnet.%s.desktop' "$(nerl__apps_xdg_data)" "$(nerl__apps_title "$1")"; }
nerl__apps_icon_file() { printf '%s/icons/hicolor/512x512/apps/%s.png' "$(nerl__apps_xdg_data)" "$NERL_APPS_ICON_ID"; }
nerl__apps_bundle() { printf '%s/Applications/%s.app' "$HOME" "$(nerl__apps_title "$1")"; }

# mkdir -p that records new directories in the manifest (component $2).
nerl__apps_mkdir()
{
    local dir="$1" comp="$2" meta="${3:-container}"
    if type nerl_mkdir_tracked >/dev/null 2>&1; then
        nerl_mkdir_tracked "$dir" "$comp" "$meta"
    else
        nerl_run mkdir -p "$dir"
    fi
}

# Record a written file with its checksum (no-op without manifest.sh / in dry-run).
nerl__apps_track_file()
{
    if type nerl_manifest_add_file >/dev/null 2>&1; then nerl_manifest_add_file "$1" "$2"; fi
}

# Write stdin to FILE atomically (temp file + rename); dry-run prints instead.
nerl__apps_write()
{
    local file="$1" mode="${2:-644}" tmp
    if [ "${NERLNET_DRY_RUN:-0}" = 1 ]; then
        cat >/dev/null
        printf '%s %s[dry-run]%s write %s\n' "$(nerl__prefix)" "$C_YELLOW" "$C_RESET" "$file"
        return 0
    fi
    tmp="$(mktemp "$(dirname "$file")/.nerlnet-apps.XXXXXX")" || return 1
    cat > "$tmp" || { rm -f "$tmp"; return 1; }
    chmod "$mode" "$tmp"
    mv -f "$tmp" "$file"
}

# Build both apps in release mode (or take them from NERLNET_APPS_PREBUILT_DIR).
# Prints the directory holding the binaries.
nerl__apps_build()
{
    if [ -n "${NERLNET_APPS_PREBUILT_DIR:-}" ]; then
        local b
        for b in $NERL_APPS_BINS; do
            [ -x "$NERLNET_APPS_PREBUILT_DIR/$b" ] || { nerl_error "$NERLNET_APPS_PREBUILT_DIR/$b not found"; return 1; }
        done
        printf '%s\n' "$NERLNET_APPS_PREBUILT_DIR"
        return 0
    fi
    local cargo jobs="${NERLNET_APPS_JOBS:-$(nerl_default_jobs)}"
    if ! cargo="$(nerl_find_cargo)"; then
        nerl_error "Rust (cargo) is needed to build NerlDesigner and NerlWorld but was not found"
        nerl_hint "Install Rust with rustup (no root): curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh"
        return 1
    fi
    [ -f "$NERLNET_RUST_MANIFEST" ] || { nerl_error "Rust workspace not found at $NERLNET_RUST_MANIFEST"; return 1; }
    nerl_info "Building NerlDesigner and NerlWorld (cargo build --release; the first build takes a few minutes)" >&2
    if ! nerl_run "$cargo" build --release --manifest-path "$NERLNET_RUST_MANIFEST" \
            -p nerl_designer -p nerl_world -j "$jobs" >&2; then
        nerl_error "cargo build failed"
        nerl_rust_build_hints
        return 1
    fi
    printf '%s\n' "$NERLNET_RUST_WS/target/release"
}

# Install the two binaries into P/lib/nerlnet/apps (siblings: each app finds the other).
nerl__apps_install_bins()
{
    local src="$1" dest="$2" b
    nerl__apps_mkdir "$dest" apps container || return 1
    for b in $NERL_APPS_BINS; do
        if [ "${NERLNET_DRY_RUN:-0}" != 1 ] && [ -f "$dest/$b" ] && cmp -s "$src/$b" "$dest/$b"; then
            nerl_debug "unchanged: $dest/$b"
        else
            nerl_run install -m 755 "$src/$b" "$dest/$b.nerlnet-new" || return 1
            nerl_run mv -f "$dest/$b.nerlnet-new" "$dest/$b" || return 1
        fi
        nerl__apps_track_file "$dest/$b" apps
    done
    nerl_ok "Installed $(printf '%s ' $NERL_APPS_BINS)into $dest"
}

# ----------------------------------------------------------------------------
# Linux: freedesktop entries
# ----------------------------------------------------------------------------
nerl__apps_linux_desktop()
{
    local prefix="$1" appsdir="$2" data icon b f title
    data="$(nerl__apps_xdg_data)"
    icon="$(nerl__apps_icon_file)"
    nerl__apps_mkdir "$data/applications" desktop || return 1
    nerl__apps_mkdir "$(dirname "$icon")" desktop || return 1
    local png="$NERLNET_REPO/src_rs/assets/nerlnet_app_icon.png"
    if [ -f "$png" ]; then
        if [ "${NERLNET_DRY_RUN:-0}" = 1 ] || ! cmp -s "$png" "$icon" 2>/dev/null; then
            nerl_run install -m 644 "$png" "$icon" || return 1
        fi
        nerl__apps_track_file "$icon" desktop
    else
        nerl_warn "icon not found: $png (menu entries get a generic icon)"
    fi
    for b in $NERL_APPS_BINS; do
        title="$(nerl__apps_title "$b")"
        f="$(nerl__apps_desktop_file "$b")"
        {
            printf '[Desktop Entry]\n'
            printf 'Type=Application\n'
            printf 'Version=1.0\n'
            printf 'Name=%s\n' "$title"
            printf 'GenericName=Nerlnet %s\n' "$( [ "$b" = nerldesigner ] && echo Designer || echo Runner)"
            printf 'Comment=%s\n' "$(nerl__apps_comment "$b")"
            printf 'Exec=%s/bin/%s %%F\n' "$prefix" "$b"
            printf 'TryExec=%s/%s\n' "$appsdir" "$b"
            printf 'Icon=%s\n' "$NERL_APPS_ICON_ID"
            printf 'Terminal=false\n'
            printf 'Categories=Development;Science;\n'
            printf 'Keywords=nerlnet;machine learning;distributed;\n'
            [ -z "$(nerl__apps_mime "$b")" ] || printf 'MimeType=%s\n' "$(nerl__apps_mime "$b")"
            printf 'StartupWMClass=%s\n' "$b"
            printf 'X-Nerlnet-Generated=true\n'
        } | nerl__apps_write "$f" 644 || return 1
        nerl__apps_track_file "$f" desktop
    done
    if nerl_have update-desktop-database; then nerl_run update-desktop-database -q "$data/applications" || true; fi
    if nerl_have gtk-update-icon-cache && [ -f "$data/icons/hicolor/index.theme" ]; then
        nerl_run gtk-update-icon-cache -q -t "$data/icons/hicolor" || true
    fi
    nerl_ok "Menu entries: $(nerl__apps_desktop_file nerldesigner), $(nerl__apps_desktop_file nerlworld)"
}

# ----------------------------------------------------------------------------
# macOS: ~/Applications/<App>.app
# ----------------------------------------------------------------------------
xml__esc() { printf '%s' "$1" | sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g'; }

# nerl__apps_icns OUT - build an .icns from the 512 px app icon (sips + iconutil).
nerl__apps_icns()
{
    local out="$1" png="$NERLNET_REPO/src_rs/assets/nerlnet_app_icon.png" tmp set s
    [ -f "$png" ] || { nerl_warn "icon not found: $png"; return 1; }
    if ! nerl_have sips || ! nerl_have iconutil; then nerl_warn "sips/iconutil not found - the app gets a generic icon"; return 1; fi
    [ "${NERLNET_DRY_RUN:-0}" = 1 ] && { nerl_run iconutil -c icns -o "$out" "<iconset from $png>"; return 0; }
    tmp="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-icns.XXXXXX")" || return 1
    set="$tmp/nerlnet.iconset"
    mkdir -p "$set"
    for s in 16 32 128 256 512; do
        sips -z "$s" "$s" "$png" --out "$set/icon_${s}x${s}.png" >/dev/null 2>&1 || true
        if [ "$s" -le 256 ]; then
            sips -z $((s * 2)) $((s * 2)) "$png" --out "$set/icon_${s}x${s}@2x.png" >/dev/null 2>&1 || true
        fi
    done
    local rc=0
    iconutil -c icns -o "$out" "$set" >/dev/null 2>&1 || rc=$?
    rm -rf "$tmp"
    [ "$rc" -eq 0 ] || { nerl_warn "iconutil failed - the app gets a generic icon"; return 1; }
}

nerl__apps_mac_bundle()
{
    local prefix="$1" appsdir="$2" b="$3" title app version id
    title="$(nerl__apps_title "$b")"
    app="$(nerl__apps_bundle "$b")"
    id="org.nerlnet.$title"
    version="$(nerl_checkout_version 2>/dev/null || true)"; version="${version:-0.0.0}"
    # Re-create the bundle from scratch (never touch a bundle that is not ours).
    if [ -e "$app" ] || [ -L "$app" ]; then
        if [ -L "$app" ] || ! grep -q "<string>$id</string>" "$app/Contents/Info.plist" 2>/dev/null; then
            nerl_warn "$app exists and was not created by Nerlnet - leaving it alone"
            return 1
        fi
        nerl_run rm -rf "$app" || return 1
    fi
    nerl_run mkdir -p "$app/Contents/MacOS" "$app/Contents/Resources" || return 1
    nerl_run install -m 755 "$appsdir/$b" "$app/Contents/MacOS/$b" || return 1
    local icon_key=""
    if nerl__apps_icns "$app/Contents/Resources/nerlnet.icns"; then icon_key="nerlnet"; fi
    {
        cat <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
    <key>CFBundleName</key><string>$title</string>
    <key>CFBundleDisplayName</key><string>$title</string>
    <key>CFBundleIdentifier</key><string>$id</string>
    <key>CFBundleExecutable</key><string>$b</string>
    <key>CFBundlePackageType</key><string>APPL</string>
    <key>CFBundleShortVersionString</key><string>$(xml__esc "$version")</string>
    <key>CFBundleVersion</key><string>$(xml__esc "$version")</string>
    <key>CFBundleInfoDictionaryVersion</key><string>6.0</string>
PLIST
        [ -z "$icon_key" ] || printf '    <key>CFBundleIconFile</key><string>%s</string>\n' "$icon_key"
        cat <<PLIST
    <key>LSMinimumSystemVersion</key><string>11.0</string>
    <key>LSApplicationCategoryType</key><string>public.app-category.developer-tools</string>
    <key>NSHighResolutionCapable</key><true/>
    <key>LSEnvironment</key>
    <dict>
        <key>NERLNET_HOME</key><string>$(xml__esc "$NERLNET_REPO")</string>
        <key>NERLNET_PREFIX</key><string>$(xml__esc "$prefix")</string>
    </dict>
</dict>
</plist>
PLIST
    } | nerl__apps_write "$app/Contents/Info.plist" 644 || return 1
    if [ "${NERLNET_DRY_RUN:-0}" != 1 ]; then
        plutil -lint "$app/Contents/Info.plist" >/dev/null 2>&1 || { nerl_error "invalid Info.plist in $app"; return 1; }
    fi
    if nerl_have codesign; then
        nerl_run codesign --force --sign - "$app" >/dev/null 2>&1 || nerl_warn "ad-hoc code signing of $app failed (the app still runs locally)"
    fi
    if type nerl_manifest_add >/dev/null 2>&1; then nerl_manifest_add dir-owned "$app" tree desktop; fi
    nerl_ok "$title.app -> $app"
}

nerl__apps_mac_desktop()
{
    local prefix="$1" appsdir="$2" b rc=0
    nerl__apps_mkdir "$HOME/Applications" desktop || return 1
    for b in $NERL_APPS_BINS; do
        nerl__apps_mac_bundle "$prefix" "$appsdir" "$b" || rc=1
    done
    # Finder, Launchpad and Spotlight pick up bundles in ~/Applications by themselves.
    return "$rc"
}

# ----------------------------------------------------------------------------
# Contract
# ----------------------------------------------------------------------------
# nerl_apps_install PREFIX DESKTOP
nerl_apps_install()
{
    local prefix desktop="${2:-1}" src appsdir
    prefix="$(nerl_abspath "${1:-$(nerl_prefix)}")"
    appsdir="$(nerl_apps_dir "$prefix")"
    src="$(nerl__apps_build)" || return 1
    nerl__apps_install_bins "$src" "$appsdir" || return 1
    if nerl__apps_truthy "$desktop"; then
        if nerl_is_macos; then
            nerl__apps_mac_desktop "$prefix" "$appsdir" || return 1
        elif nerl_is_linux; then
            nerl__apps_linux_desktop "$prefix" "$appsdir" || return 1
        fi
    fi
    return 0
}

# Remove PATH if it is recorded in the manifest (honouring its checksum) or,
# without a record, only when CHECK confirms it is ours.
nerl__apps_remove()
{
    local path="$1" kind="$2" check="$3" entry k m
    [ -e "$path" ] || [ -L "$path" ] || { type nerl_manifest_remove >/dev/null 2>&1 && nerl_manifest_remove "$path"; return 0; }
    if type nerl_manifest_get >/dev/null 2>&1 && entry="$(nerl_manifest_get "$path")"; then
        k="$(printf '%s\n' "$entry" | cut -f 1)"; m="$(printf '%s\n' "$entry" | cut -f 2)"
        if nerl_manifest_undo "$k" "$path" "$m" "${NERLNET_FORCE:-0}"; then nerl_manifest_remove "$path"; fi
        return 0
    fi
    if eval "$check"; then
        if [ "$kind" = dir ]; then nerl_run rm -rf "$path"; else nerl_run rm -f "$path"; fi
    else
        nerl_warn "kept $path (not created by Nerlnet)"
    fi
}

# nerl_apps_uninstall [PREFIX] - remove the binaries, menu entries, icon and .app bundles.
nerl_apps_uninstall()
{
    local prefix appsdir b f app
    prefix="$(nerl_abspath "${1:-$(nerl_prefix)}")"
    appsdir="$(nerl_apps_dir "$prefix")"
    for b in $NERL_APPS_BINS; do
        nerl__apps_remove "$appsdir/$b" file "true"
        f="$(nerl__apps_desktop_file "$b")"
        nerl__apps_remove "$f" file "grep -q '^X-Nerlnet-Generated=true' '$f'"
        app="$(nerl__apps_bundle "$b")"
        nerl__apps_remove "$app" dir "grep -q '<string>org.nerlnet.$(nerl__apps_title "$b")</string>' '$app/Contents/Info.plist'"
    done
    f="$(nerl__apps_icon_file)"
    nerl__apps_remove "$f" file "cmp -s '$NERLNET_REPO/src_rs/assets/nerlnet_app_icon.png' '$f'"
    # Empty directories we created (recorded containers only).
    if [ -d "$appsdir" ] && [ -z "$(ls -A "$appsdir" 2>/dev/null)" ]; then
        nerl_run rmdir "$appsdir" 2>/dev/null || true
        if type nerl_manifest_remove >/dev/null 2>&1; then nerl_manifest_remove "$appsdir"; fi
    fi
    if nerl_is_linux && nerl_have update-desktop-database && [ -d "$(nerl__apps_xdg_data)/applications" ]; then
        nerl_run update-desktop-database -q "$(nerl__apps_xdg_data)/applications" || true
    fi
    nerl_ok "Desktop applications removed"
}
