# shellcheck shell=bash
# -----------------------------------------------------------------------------
# nerlnet_common.sh - entry point of the shared helpers used by the Nerlnet
# shell scripts (NerlnetBuild.sh, NerlnetInstall.sh, NerlnetRun.sh, tests/...).
#
# Source it from a script with a path resolved relative to that script, e.g.:
#
#   NERLNET_REPO="$(cd -P "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
#   NERLNET_COMPONENT="NERLNET BUILD"          # log prefix: [NERLNET BUILD]
#   . "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
#
# The helpers are grouped by concern:
#   log.sh       colored [PREFIX] logging, step headers with timing, summaries
#   exec.sh      strict mode + traps, dry-run aware execution, prompts
#   platform.sh  OS/arch detection, GNU/BSD portable helpers, tool discovery
#   paths.sh     per-user install layout (prefix, state, cache) + U/install.conf
#   manifest.sh  P/share/nerlnet/manifest.tsv: what the installer wrote (uninstall)
#   checksums.sh pinned SHA-256 table, verified resumable downloads
#   sysdeps.sh   system package detection and per-distro install commands
#   nerlnet.sh   runtime environment, worker backends, env summary
#   torch.sh     libtorch discovery, download, torch_env.sh and self-test
#   rust.sh      build-if-needed + launch of the Rust apps in src_rs/
#   pyenv.sh, apps.sh, doctor.sh  (optional) Python env, desktop apps, doctor
#
# Nothing here needs root: Nerlnet installs per user (no /usr/local paths).
#
# Compatible with bash 3.2 (macOS /bin/bash) and newer: no associative arrays,
# no mapfile, no ${var,,}, and array expansions are guarded for `set -u`.
#
# Environment knobs honoured by every script:
#   NO_COLOR=1           disable colors (https://no-color.org)
#   FORCE_COLOR=1        force colors even when stdout is not a terminal
#   NERLNET_VERBOSE=1    print every command that is executed
#   NERLNET_DRY_RUN=1    print commands instead of executing them
#   NERLNET_ASSUME_YES=1 answer "yes" to every confirmation prompt (CI)
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_COMMON_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_COMMON_SH_LOADED=1

NERLNET_SCRIPTS_LIB_DIR="$(cd -P "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

# ----------------------------------------------------------------------------
# Legacy location (detection / migration only - never used as a fallback).
# Nerlnet <= 1.6 linked the checkout to /usr/local/lib/nerlnet-lib/NErlNet with sudo.
# ----------------------------------------------------------------------------
NERLNET_LEGACY_LIB_DIR="${NERLNET_LEGACY_LIB_DIR:-/usr/local/lib/nerlnet-lib}"
# shellcheck disable=SC2034  # used by NerlnetInstall.sh (migrate)
NERLNET_LEGACY_LINK="$NERLNET_LEGACY_LIB_DIR/NErlNet"
# shellcheck disable=SC2034
NERLNET_LEGACY_LOG_DIR="$NERLNET_LEGACY_LIB_DIR/log"
# shellcheck disable=SC2034  # used by NerlnetInstall.sh (migrate)
NERLNET_LEGACY_REBAR3="${NERLNET_LEGACY_REBAR3:-/usr/local/bin/rebar3}"

NERLNET_COMPONENT="${NERLNET_COMPONENT:-NERLNET}"
NERLNET_VERBOSE="${NERLNET_VERBOSE:-0}"
NERLNET_DRY_RUN="${NERLNET_DRY_RUN:-0}"
NERLNET_ASSUME_YES="${NERLNET_ASSUME_YES:-0}"
NERLNET_SCRIPT_START=$SECONDS

# Repository root (scripts/lib/ -> repo) unless the caller already resolved it.
if [ -z "${NERLNET_REPO:-}" ]; then
    NERLNET_REPO="$(cd -P "$NERLNET_SCRIPTS_LIB_DIR/../.." && pwd)"
fi

# shellcheck source=scripts/lib/log.sh
. "$NERLNET_SCRIPTS_LIB_DIR/log.sh"
# shellcheck source=scripts/lib/exec.sh
. "$NERLNET_SCRIPTS_LIB_DIR/exec.sh"
# shellcheck source=scripts/lib/platform.sh
. "$NERLNET_SCRIPTS_LIB_DIR/platform.sh"
# shellcheck source=scripts/lib/paths.sh
. "$NERLNET_SCRIPTS_LIB_DIR/paths.sh"
# shellcheck source=scripts/lib/manifest.sh
. "$NERLNET_SCRIPTS_LIB_DIR/manifest.sh"
# shellcheck source=scripts/lib/checksums.sh
. "$NERLNET_SCRIPTS_LIB_DIR/checksums.sh"
# shellcheck source=scripts/lib/sysdeps.sh
. "$NERLNET_SCRIPTS_LIB_DIR/sysdeps.sh"

# Runtime root for transient files (decided in paths.sh: nerl_runtime_dir).
# shellcheck disable=SC2034  # used by the sourcing scripts
NERLNET_TMP_DIR="$(nerl_runtime_dir)"

# shellcheck source=scripts/lib/nerlnet.sh
. "$NERLNET_SCRIPTS_LIB_DIR/nerlnet.sh"
# shellcheck source=scripts/lib/torch.sh
. "$NERLNET_SCRIPTS_LIB_DIR/torch.sh"
# shellcheck source=scripts/lib/rust.sh
. "$NERLNET_SCRIPTS_LIB_DIR/rust.sh"

# Optional helpers provided by other parts of the tree (sourced when present).
for _nerl_opt in pyenv.sh apps.sh doctor.sh; do
    if [ -f "$NERLNET_SCRIPTS_LIB_DIR/$_nerl_opt" ]; then
        # shellcheck disable=SC1090
        . "$NERLNET_SCRIPTS_LIB_DIR/$_nerl_opt"
    fi
done
unset _nerl_opt
