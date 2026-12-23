#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetPlanner.sh - DEPRECATED. NerlPlanner was replaced by NerlDesigner
# (./NerlDesigner.sh, src_rs/nerl_designer): this script prints a deprecation
# note and starts NerlDesigner with the given files.
# --classic still runs the classic planner (src_py/nerlPlanner, FreeSimpleGUI on tkinter),
# which edits legacy OpenNN-format files only.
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
Classic=0
ClassicOnlyOpt=""
DesignerArgs=()
# The NerlDesigner launcher (overridable for tests).
DESIGNER_LAUNCHER="${NERLPLANNER_DESIGNER_LAUNCHER:-$NERLNET_REPO/NerlDesigner.sh}"

usage()
{
    cat <<EOF
${C_BOLD}NerlnetPlanner.sh${C_RESET} - ${C_YELLOW}deprecated${C_RESET}: NerlPlanner was replaced by NerlDesigner.

${C_BOLD}Usage:${C_RESET}
  ./NerlnetPlanner.sh [files...]          Start NerlDesigner (./NerlDesigner.sh) with the files
  ./NerlnetPlanner.sh --check             Check the NerlDesigner prerequisites
  ./NerlnetPlanner.sh --classic [options] Run the classic planner (legacy OpenNN-format files only)

Options:
      --classic          Run the classic planner (src_py/nerlPlanner; FreeSimpleGUI, needs a Python
                         built with tkinter). It reads and
                         writes legacy OpenNN-format files only; use NerlDesigner for 1.7 files
                         (torch / ONNX workers, train_params, collaborations, transport settings).
      --check            Only check the prerequisites (NerlDesigner; with --classic: graphviz,
                         tkinter, python)
      --venv-path <dir>  --classic only: virtualenv location (default: $VenvPath;
                         or NERLPLANNER_VENV_PATH)
      --reinstall        --classic only: re-create the virtualenv and re-install the requirements
$NERL_COMMON_FLAGS_HELP

Everything after '--' is passed to NerlDesigner unchanged.

${C_BOLD}Classic planner prerequisites:${C_RESET}
  Graphviz ('dot') and a Python built with tkinter (the GUI uses FreeSimpleGUI,
  falling back to PySimpleGUI):
    Debian/Ubuntu: sudo apt-get install graphviz python3-tk python3-venv
    macOS:         brew install graphviz python-tk@<your python version, e.g. 3.13>
EOF
}

parse_args()
{
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            --classic) Classic=1 ;;
            --venv-path) nerl_need_value "$1" $# "${2:-}"; VenvPath="$2"; ClassicOnlyOpt="--venv-path"; shift ;;
            --venv-path=*) VenvPath="${1#*=}"; ClassicOnlyOpt="--venv-path" ;;
            --reinstall) Reinstall=1; ClassicOnlyOpt="--reinstall" ;;
            --check) CheckOnly=1 ;;
            --) shift; while [ $# -gt 0 ]; do DesignerArgs[${#DesignerArgs[@]}]="$1"; shift; done; break ;;
            -*) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
            *) DesignerArgs[${#DesignerArgs[@]}]="$1" ;;
        esac
        shift
    done
    if [ "$Classic" = 0 ] && [ -n "$ClassicOnlyOpt" ]; then
        nerl_die "$ClassicOnlyOpt is only valid with --classic (the classic planner's virtualenv)" \
            "NerlDesigner needs no Python environment: ./NerlnetPlanner.sh [files...]"
    fi
    if [ "$Classic" = 1 ] && [ ${#DesignerArgs[@]} -gt 0 ]; then
        nerl_warn "the classic planner does not open files from the command line - ignoring: ${DesignerArgs[*]}"
        DesignerArgs=()
    fi
}

deprecation_note()
{
    nerl_warn "NerlnetPlanner.sh is deprecated: NerlPlanner was replaced by NerlDesigner (./NerlDesigner.sh)."
    nerl_hint "The classic planner is still available for legacy OpenNN-format files: ./NerlnetPlanner.sh --classic"
}

# True when the NerlDesigner launcher exists.
designer_available() { [ -f "$DESIGNER_LAUNCHER" ]; }

designer_missing()
{
    nerl_die "NerlDesigner launcher not found: $DESIGNER_LAUNCHER" \
        "Restore it from git (git checkout -- NerlDesigner.sh), or run the classic planner for legacy files: ./NerlnetPlanner.sh --classic"
}

# --check without --classic: what NerlDesigner needs to start.
check_designer()
{
    nerl_step "Check NerlDesigner prerequisites"
    designer_available || designer_missing
    local target="$NERLNET_RUST_WS/target/release/nerldesigner" installed="" cargo=""
    installed="$(nerl_installed_app_bin nerldesigner 2>/dev/null || true)"
    cargo="$(nerl_find_cargo 2>/dev/null || true)"
    if [ -n "$cargo" ]; then nerl_ok "Rust toolchain: $cargo (NerlDesigner is built on first use)"; fi
    if [ -x "$target" ]; then nerl_ok "Built binary: $target"; fi
    if [ -n "$installed" ]; then nerl_ok "Installed binary: $installed"; fi
    if [ -z "$cargo" ] && [ ! -x "$target" ] && [ -z "$installed" ]; then
        nerl_step_done failed
        nerl_die "NerlDesigner cannot start: no Rust toolchain (cargo) and no built or installed binary" \
            "Install Rust (no root): curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh" \
            "or install the apps: ./NerlnetInstall.sh --apps   (legacy files only: ./NerlnetPlanner.sh --classic)"
    fi
    nerl_check_display
    nerl_step_done ok
    nerl_ok "NerlDesigner prerequisites are present."
}

run_designer()
{
    designer_available || designer_missing
    local fwd=()
    if [ "$NERLNET_DRY_RUN" = 1 ]; then fwd[${#fwd[@]}]="--dry-run"; fi
    if [ "$NERLNET_ASSUME_YES" = 1 ]; then fwd[${#fwd[@]}]="--yes"; fi
    if [ "$NERLNET_VERBOSE" = 1 ]; then fwd[${#fwd[@]}]="--verbose"; fi
    nerl_info "Starting NerlDesigner${DesignerArgs[0]+ with ${#DesignerArgs[@]} file(s)}"
    exec /bin/bash "$DESIGNER_LAUNCHER" ${fwd[@]+"${fwd[@]}"} -- ${DesignerArgs[@]+"${DesignerArgs[@]}"}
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
    local tkerr tk_ok
    tkerr="$("$py" -c 'import tkinter; tkinter.Tcl()' 2>&1 || echo "NERL_TK_FAILED")"
    case "$tkerr" in *NERL_TK_FAILED*) tk_ok=0 ;; *) tk_ok=1 ;; esac
    if [ "$tk_ok" = 0 ]; then
        tkerr="$(printf '%s\n' "$tkerr" | grep -v NERL_TK_FAILED || true)"
        nerl_error "tkinter is missing: $py (Python $(nerl_python_version "$py")) was built without Tk support"
        nerl_note "the classic planner's GUI (FreeSimpleGUI) runs on tkinter - $(printf '%s' "$tkerr" | tail -n 1)"
        nerl_hint "$(nerl_pkg_hint python3-tk "python-tk@$("$py" -c 'import sys;print("%d.%d"%sys.version_info[:2])')")   (or pick another python: NERLNET_PYTHON=<python with tkinter>)"
        problems=$((problems + 1))
    else
        nerl_ok "tkinter available (Tk $("$py" -c 'import tkinter;print(tkinter.TkVersion)' 2>/dev/null || echo '?'))"
    fi
    if ! "$py" -m venv --help >/dev/null 2>&1; then
        nerl_error "the python venv module is missing"
        nerl_hint "$(nerl_pkg_hint python3-venv python)"
        problems=$((problems + 1))
    fi
    if nerl_is_linux && [ -z "${DISPLAY:-}" ] && [ -z "${WAYLAND_DISPLAY:-}" ]; then
        nerl_warn "no graphical display detected - NerlPlanner is a desktop GUI (try ssh -X)"
    fi
    if [ "$problems" -gt 0 ]; then
        if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_warn "$problems prerequisite(s) missing (dry-run: continuing)"
        else nerl_die "$problems prerequisite(s) missing (see above)"; fi
    fi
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
            nerl_hint "The classic planner needs FreeSimpleGUI (PyPI) and a Python with tkinter; or use ./NerlDesigner.sh instead."
            exit 1
        fi
        if [ "$NERLNET_DRY_RUN" != 1 ]; then echo "$want" > "$stamp"; fi
    else
        nerl_info "Requirements already installed"
    fi
    nerl_step_done ok
}

classic_banner()
{
    nerl_banner "NerlPlanner (classic) - legacy OpenNN-format files only"
    nerl_warn "the classic planner reads and writes legacy OpenNN-format files only."
    nerl_hint "Use NerlDesigner (./NerlDesigner.sh) for 1.7 files: torch / ONNX workers, train_params, collaborations."
}

run_classic()
{
    classic_banner
    [ -f "$NERLPLANNER_MAIN_PY" ] || nerl_die "the classic planner is not present at $NERLPLANNER_DIR" "Use ./NerlDesigner.sh instead."
    check_prerequisites
    if [ "$CheckOnly" = 1 ]; then nerl_ok "All classic planner prerequisites are present."; return 0; fi
    setup_venv
    nerl_export_runtime_env
    nerl_info "Starting the classic NerlPlanner"
    cd "$NERLPLANNER_DIR"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run "$VenvPath/bin/python" "$NERLPLANNER_MAIN_PY"; return 0; fi
    exec "$VenvPath/bin/python" "$NERLPLANNER_MAIN_PY"
}

main()
{
    parse_args "$@"
    nerl_strict
    if [ "$Classic" = 1 ]; then run_classic; return 0; fi
    deprecation_note
    if [ "$CheckOnly" = 1 ]; then check_designer; return 0; fi
    run_designer
}

main "$@"
