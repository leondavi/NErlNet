#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetPlanner.sh - launch NerlPlanner (src_py/nerlPlanner), the legacy
# PySimpleGUI tool that generates Nerlnet DC / connection-map / experiment
# JSON files. NerlDesigner (./NerlDesigner.sh) is its modern replacement.
# Run ./NerlnetPlanner.sh --help for usage.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLPLANNER"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

NERLPLANNER_DIR="$NERLNET_REPO/src_py/nerlPlanner"
NERLPLANNER_MAIN_PY="$NERLPLANNER_DIR/main.py"
NERLPLANNER_REQUIREMENTS="$NERLPLANNER_DIR/requirements.txt"
VenvPath="${NERLPLANNER_VENV_PATH:-${XDG_CACHE_HOME:-$HOME/.cache}/nerlnet/nerlplanner-venv}"
Reinstall=0
CheckOnly=0

usage()
{
    cat <<EOF
${C_BOLD}NerlnetPlanner.sh${C_RESET} - launch NerlPlanner (legacy JSON generator for Nerlnet).
Tip: ./NerlDesigner.sh is the modern designer and covers all NerlPlanner features.

${C_BOLD}Usage:${C_RESET} ./NerlnetPlanner.sh [options]

Options:
      --venv-path <dir>  Virtualenv location (default: $VenvPath; or NERLPLANNER_VENV_PATH)
      --reinstall        Re-create the virtualenv and re-install the requirements
      --check            Only check the prerequisites (graphviz, tkinter, python)
$NERL_COMMON_FLAGS_HELP

${C_BOLD}Prerequisites:${C_RESET}
  Graphviz ('dot') and Python with tkinter:
    Debian/Ubuntu: sudo apt-get install graphviz python3-tk python3-venv
    macOS:         brew install graphviz python-tk@<your python version, e.g. 3.13>
EOF
}

parse_args()
{
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            --venv-path) nerl_need_value "$1" $# "${2:-}"; VenvPath="$2"; shift ;;
            --venv-path=*) VenvPath="${1#*=}" ;;
            --reinstall) Reinstall=1 ;;
            --check) CheckOnly=1 ;;
            *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
        esac
        shift
    done
}

check_prerequisites()
{
    nerl_step "Check prerequisites"
    local problems=0 py
    py="$(nerl_find_python)" || nerl_die "python3 not found" "$(nerl_pkg_hint "python3 python3-venv python3-tk" "python python-tk")"
    nerl_info "Python $(nerl_python_version "$py") ($py)"
    if ! nerl_have dot; then
        nerl_error "Graphviz ('dot') not found - NerlPlanner draws the network graph with it"
        nerl_hint "$(nerl_pkg_hint graphviz graphviz)"
        problems=$((problems + 1))
    fi
    if ! "$py" -c 'import tkinter' >/dev/null 2>&1; then
        nerl_error "tkinter is not available for $py - NerlPlanner's GUI needs it"
        nerl_hint "$(nerl_pkg_hint python3-tk "python-tk@$("$py" -c 'import sys;print("%d.%d"%sys.version_info[:2])')")"
        problems=$((problems + 1))
    fi
    if ! "$py" -m venv --help >/dev/null 2>&1; then
        nerl_error "the python venv module is missing"
        nerl_hint "$(nerl_pkg_hint python3-venv python)"
        problems=$((problems + 1))
    fi
    if nerl_is_linux && [ -z "${DISPLAY:-}" ] && [ -z "${WAYLAND_DISPLAY:-}" ]; then
        nerl_warn "no graphical display detected - NerlPlanner is a desktop GUI (try ssh -X)"
    fi
    [ "$problems" -eq 0 ] || nerl_die "$problems prerequisite(s) missing (see above)"
    PLANNER_BASE_PY="$py"
    nerl_step_done ok
}

# Only ever delete a directory that really is a Python venv (pyvenv.cfg present):
# a mistyped NERLPLANNER_VENV / venv path must never wipe user data.
remove_venv_dir()
{
    [ -d "$1" ] || return 0
    if [ ! -f "$1/pyvenv.cfg" ] && [ -n "$(ls -A "$1" 2>/dev/null)" ]; then
        nerl_die "refusing to delete $1: it is not a Python virtual environment (no pyvenv.cfg)" \
            "Choose an empty or venv directory for the NerlPlanner environment."
    fi
    nerl_run rm -rf "$1"
}

setup_venv()
{
    nerl_step "Python environment ($VenvPath)"
    if [ "$Reinstall" = 1 ]; then remove_venv_dir "$VenvPath"; fi
    if [ -d "$VenvPath" ] && ! "$VenvPath/bin/python" -c 'import tkinter' >/dev/null 2>&1; then
        nerl_warn "existing venv is broken or lacks tkinter - re-creating it"
        remove_venv_dir "$VenvPath"
    fi
    if [ ! -x "$VenvPath/bin/python" ]; then
        nerl_run mkdir -p "$(dirname "$VenvPath")"
        nerl_run "$PLANNER_BASE_PY" -m venv "$VenvPath"
    fi
    local stamp="$VenvPath/.nerlplanner-requirements.sha256" want have=""
    want="$(nerl_sha256 "$NERLPLANNER_REQUIREMENTS")"
    if [ -f "$stamp" ]; then have="$(cat "$stamp")"; fi
    if [ "$want" != "$have" ] || [ "$Reinstall" = 1 ]; then
        nerl_info "Installing $(basename "$NERLPLANNER_REQUIREMENTS")"
        nerl_run "$VenvPath/bin/python" -m pip install --quiet --upgrade pip
        if ! nerl_run "$VenvPath/bin/python" -m pip install --quiet -r "$NERLPLANNER_REQUIREMENTS"; then
            nerl_error "installing NerlPlanner requirements failed"
            nerl_hint "PySimpleGUI 5 is no longer published on PyPI; if it fails to install, use ./NerlDesigner.sh instead."
            exit 1
        fi
        if [ "$NERLNET_DRY_RUN" != 1 ]; then echo "$want" > "$stamp"; fi
    else
        nerl_info "Requirements already installed"
    fi
    nerl_step_done ok
}

main()
{
    parse_args "$@"
    nerl_strict
    nerl_banner "NerlPlanner"
    nerl_note "NerlDesigner (./NerlDesigner.sh) is the recommended, modern designer."
    [ -f "$NERLPLANNER_MAIN_PY" ] || nerl_die "NerlPlanner not found at $NERLPLANNER_DIR" "Use ./NerlDesigner.sh instead."
    check_prerequisites
    if [ "$CheckOnly" = 1 ]; then nerl_ok "All prerequisites are present."; return 0; fi
    setup_venv
    nerl_check_link warn || true
    nerl_info "Starting NerlPlanner"
    cd "$NERLPLANNER_DIR"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run "$VenvPath/bin/python" "$NERLPLANNER_MAIN_PY"; return 0; fi
    exec "$VenvPath/bin/python" "$NERLPLANNER_MAIN_PY"
}

main "$@"
