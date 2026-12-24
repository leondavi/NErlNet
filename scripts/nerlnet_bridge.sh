#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# nerlnet_bridge.sh - `nerlnet bridge`: the NerlWorld bridge on this host.
#
#   nerlnet bridge                 serve the bridge protocol on stdin/stdout
#                                  (NerlWorld starts this over SSH when its main
#                                  server connection is "SSH": docs/RemoteController.md)
#   nerlnet bridge probe --json    print facts about this host for NerlWorld's Doctor
#                                  [--bind IP:PORT ...] also tests that a listener can bind
#
# stdout is the protocol channel: everything this script (and the helpers it
# sources) prints goes to stderr; only the bridge writes to stdout.
#
# Interpreter: NERLNET_PYTHON, else the Nerlnet venv (NERLNET_VENV_PATH ->
# U/install.conf -> P/lib/nerlnet/venv -> <checkout>/.venv), else python3.
# Exit codes: the bridge's own, 4 when no Python interpreter is found.
# bash 3.2 compatible (macOS /bin/bash). Never needs root.
# -----------------------------------------------------------------------------

# keep the protocol channel on fd 3; the script itself talks on stderr
exec 3>&1 1>&2

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
NERLNET_COMPONENT="NERLNET BRIDGE"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

NERLNET_HOME="$NERLNET_REPO"
NERLNET_PATH="$NERLNET_REPO"
export NERLNET_HOME NERLNET_PATH

bridge_py="$NERLNET_REPO/src_py/nerlWorldBridge/bridge.py"
if [ ! -f "$bridge_py" ]; then
    echo "nerlnet bridge: $bridge_py is missing (a Nerlnet older than 1.7.3?) - run 'nerlnet upgrade' on $(hostname)" >&2
    exit 127
fi

py=""
if [ -n "${NERLNET_PYTHON:-}" ] && [ -x "${NERLNET_PYTHON}" ]; then
    py="$NERLNET_PYTHON"
elif command -v nerl_pyenv_find_venv >/dev/null 2>&1 && venv="$(nerl_pyenv_find_venv)"; then
    py="$venv/bin/python"
    PATH="$venv/bin:$PATH"
    export PATH
elif command -v python3 >/dev/null 2>&1; then
    py="$(command -v python3)"
    echo "nerlnet bridge: no Nerlnet venv found, using $py (create one with: nerlnet jupyter --env-only)" >&2
fi
if [ -z "$py" ]; then
    echo "nerlnet bridge: python3 not found on $(hostname) - install Python 3 and run: nerlnet install" >&2
    exit 4
fi

exec "$py" -u "$bridge_py" --nerlnet-path "$NERLNET_REPO" "$@" 1>&3 3>&-
