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
#   exec.sh      strict mode + traps, dry-run aware execution, sudo, prompts
#   platform.sh  OS/arch detection, GNU/BSD portable helpers, tool discovery
#   nerlnet.sh   /usr/local/lib/nerlnet-lib link, worker backends, env summary
#   torch.sh     libtorch discovery, download, torch_env.sh and self-test
#   rust.sh      build-if-needed + launch of the Rust apps in src_rs/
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
# Global constants (the Erlang/Python code hard-codes these locations)
# ----------------------------------------------------------------------------
NERLNET_LIB_DIR="${NERLNET_LIB_DIR:-/usr/local/lib/nerlnet-lib}"
NERLNET_LINK="$NERLNET_LIB_DIR/NErlNet"
NERLNET_LOG_DIR="${NERLNET_LOG_DIR:-$NERLNET_LIB_DIR/log}"
# shellcheck disable=SC2034  # used by the sourcing scripts
NERLNET_TMP_DIR="/tmp/nerlnet"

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
# shellcheck source=scripts/lib/nerlnet.sh
. "$NERLNET_SCRIPTS_LIB_DIR/nerlnet.sh"
# shellcheck source=scripts/lib/torch.sh
. "$NERLNET_SCRIPTS_LIB_DIR/torch.sh"
# shellcheck source=scripts/lib/rust.sh
. "$NERLNET_SCRIPTS_LIB_DIR/rust.sh"
