#!/usr/bin/env bash
# Screenshots of every page of NerlDesigner and NerlWorld, dark and light, at
# a small, a default and a large window size, for visual reviews and
# before/after comparisons. Nothing is written to the projects.
#
#   src_rs/tools/ui_snapshots.sh OUT_DIR [PROJECT_DIR]
#
# PROJECT_DIR defaults to examples/local_single_machine. Uses the release
# binaries in $CARGO_TARGET_DIR (or src_rs/target) and a scratch HOME so the
# user's settings and recent projects are not touched.
set -euo pipefail
here="$(cd "$(dirname "$0")/.." && pwd)"
out="${1:?usage: ui_snapshots.sh OUT_DIR [PROJECT_DIR]}"
project="${2:-$here/../examples/local_single_machine}"
target="${CARGO_TARGET_DIR:-$here/target}"
designer="$target/release/nerldesigner"
world="$target/release/nerlworld"
[ -x "$designer" ] && [ -x "$world" ] || (cd "$here" && cargo build --release)
home="$(mktemp -d)"
trap 'rm -rf "$home"' EXIT
mkdir -p "$home/.config/nerlworld"
echo '{"show_splash": false}' > "$home/.config/nerlworld/settings.json"

sizes="1100x700 1440x900 1920x1200"
pages="workspace setup variants doctor cluster machines network hosts run monitor runs results compare export"
for theme in dark light; do
  for size in $sizes; do
    d="$out/designer/${theme}_$size"
    mkdir -p "$d"
    HOME="$home" NERLDESIGNER_SNAPSHOT="$d" NERLDESIGNER_SIZE="$size" NERLDESIGNER_SNAPSHOT_THEME="$theme" \
      "$designer" "$project" >/dev/null 2>&1 || echo "designer $theme $size: exit $?"
    for dialog in about shortcuts palette library empty; do
      HOME="$home" NERLDESIGNER_SNAPSHOT="$d/$dialog" NERLDESIGNER_SIZE="$size" NERLDESIGNER_SNAPSHOT_THEME="$theme" \
        NERLDESIGNER_SNAPSHOT_DIALOG="$dialog" NERLDESIGNER_SNAPSHOT_ONLY=01 "$designer" "$project" >/dev/null 2>&1 || true
    done
    w="$out/world/${theme}_$size"
    mkdir -p "$w"
    run_world() { HOME="$home" XDG_CONFIG_HOME="$home/.config" "$world" --theme "$theme" --size "$size" "$@" "$project" >/dev/null 2>&1 || true; }
    for p in $pages; do run_world --page "$p" --screenshot "$w/$p.png"; done
    for t in overview training prediction communication federated reproducibility; do
      run_world --page results --tab "$t" --screenshot "$w/results_$t.png"
    done
    for c in prepare execution results; do run_world --card "$c" --screenshot-after 4 --screenshot "$w/card_$c.png"; done
    run_world --dialog about --page workspace --screenshot "$w/about.png"
  done
done
echo "screenshots in $out"
