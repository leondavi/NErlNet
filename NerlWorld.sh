#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlWorld.sh - build (when needed) and launch NerlWorld, the Nerlnet runner:
# prepare experiments, bring the cluster up, run, monitor and explore results.
# Source: src_rs/nerl_world (Rust) + src_py/nerlWorldBridge (Python bridge).
# Run ./NerlWorld.sh --help for usage.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLWORLD"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

RUST_PACKAGE="nerl_world"
RUST_BIN="nerlworld"
Profile="release"
Rebuild=0
BuildOnly=0
JobsNum="$(nerl_default_jobs)"
PythonArg=""
AppArgs=()

usage()
{
    cat <<EOF
${C_BOLD}NerlWorld.sh${C_RESET} - build (if needed) and launch NerlWorld, the Nerlnet runner.

${C_BOLD}Usage:${C_RESET} ./NerlWorld.sh [options] [--] [WORKSPACE_DIR] [app options]

Options:
      --python <path>    Python interpreter for the ApiServer bridge (sets NERLNET_PYTHON)
      --rebuild          Force a rebuild before launching
      --build-only       Build (if needed) and exit without launching
      --debug            Use the debug profile (faster to compile, slower to run)
  -j, --jobs <N>         Parallel cargo jobs (default: $JobsNum)
$NERL_COMMON_FLAGS_HELP

App options (passed to NerlWorld):
  WORKSPACE_DIR          Folder with dc_*.json / conn_*.json / exp_*.json to open
  --page <name>          Start page: home|setup|variants|cluster|run|monitor|results|compare|doctor
  --run                  Start a run of the workspace immediately
  --size <WxH>           Initial window size (default 1440x900)
  --screenshot <png>     Render the start page, save a PNG and exit

${C_BOLD}Requirements:${C_RESET} Rust (cargo, https://rustup.rs) to build; for running experiments the
Nerlnet Python environment (./NerlnetJupyterLaunch.sh --env-only creates it) and a built
Nerlnet (./NerlnetBuild.sh). NerlWorld's Doctor page checks all of this and shows fix commands.

${C_BOLD}Examples:${C_RESET}
  ./NerlWorld.sh                                         # build on first use, then launch
  ./NerlWorld.sh examples/torch/s1_w4_syntetic           # open an experiment folder
  ./NerlWorld.sh -- ~/experiments/mnist --page monitor
  ./NerlWorld.sh --build-only --yes                      # CI / pre-build
EOF
}

parse_args()
{
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            --rebuild) Rebuild=1 ;;
            --build-only) BuildOnly=1 ;;
            --debug) Profile="debug" ;;
            --python) nerl_need_value "$1" $# "${2:-}"; PythonArg="$2"; shift ;;
            --python=*) PythonArg="${1#*=}" ;;
            -j|--jobs) nerl_need_value "$1" $# "${2:-}"; JobsNum="$2"; shift ;;
            --jobs=*) JobsNum="${1#*=}" ;;
            --page|--screenshot|--size) nerl_need_value "$1" $# "${2:-}"; AppArgs[${#AppArgs[@]}]="$1"; AppArgs[${#AppArgs[@]}]="$2"; shift ;;
            --run) AppArgs[${#AppArgs[@]}]="$1" ;;
            --) shift; while [ $# -gt 0 ]; do AppArgs[${#AppArgs[@]}]="$1"; shift; done; break ;;
            -*) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
            *) AppArgs[${#AppArgs[@]}]="$1" ;;
        esac
        shift
    done
    if ! nerl_is_uint "$JobsNum" || [ "$JobsNum" -lt 1 ]; then nerl_die "invalid --jobs value '$JobsNum'"; fi
    if [ -n "$PythonArg" ] && [ ! -x "$PythonArg" ]; then
        nerl_die "--python '$PythonArg' is not an executable" "Point it at a python3 inside the Nerlnet virtualenv."
    fi
}

# Tell the user which interpreter the bridge will use (informational only:
# NerlWorld lets them change it in the Doctor page).
report_python()
{
    local py="${PythonArg:-${NERLNET_PYTHON:-}}"
    if [ -z "$py" ] && [ -n "${NERLNET_VENV_PATH:-}" ] && [ -x "$NERLNET_VENV_PATH/bin/python3" ]; then py="$NERLNET_VENV_PATH/bin/python3"; fi
    if [ -z "$py" ] && [ -x "$NERLNET_REPO/.venv/bin/python3" ]; then py="$NERLNET_REPO/.venv/bin/python3"; fi
    if [ -z "$py" ] && [ -x "/tmp/nerlnet/virtualenv/bin/python3" ]; then py="/tmp/nerlnet/virtualenv/bin/python3"; fi
    if [ -n "$py" ]; then
        nerl_info "ApiServer bridge interpreter: $py"
    else
        nerl_warn "no Nerlnet virtualenv found - NerlWorld will fall back to the system python3"
        nerl_hint "Create it with: ./NerlnetJupyterLaunch.sh --env-only   (then pick it in NerlWorld → Doctor)"
    fi
}

main()
{
    parse_args "$@"
    nerl_strict
    local bin="$NERLNET_RUST_WS/target/$Profile/$RUST_BIN"

    if [ "$Rebuild" = 1 ] || nerl_rust_needs_build "$bin"; then
        [ "$Rebuild" = 1 ] || nerl_info "NerlWorld binary is missing or older than its sources"
        local t0=$SECONDS
        nerl_rust_build "$RUST_PACKAGE" "$RUST_BIN" "$Profile" "$JobsNum"
        nerl_ok "Built $bin ($(nerl_fmt_duration $((SECONDS - t0))))"
    else
        nerl_debug "up to date: $bin"
    fi

    if [ "$BuildOnly" = 1 ]; then
        nerl_ok "NerlWorld is ready: $bin"
        return 0
    fi
    nerl_check_display
    report_python
    export NERLNET_PATH="$NERLNET_REPO"
    if [ -n "$PythonArg" ]; then export NERLNET_PYTHON="$PythonArg"; fi
    nerl_info "Launching NerlWorld${AppArgs[0]+ ${AppArgs[*]}}"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run "$bin" ${AppArgs[@]+"${AppArgs[@]}"}; return 0; fi
    exec "$bin" ${AppArgs[@]+"${AppArgs[@]}"}
}

main "$@"
