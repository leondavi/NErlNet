#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlDesigner.sh - build (when needed) and launch NerlDesigner, the Nerlnet
# desktop designer for workers, clusters (distributed configuration),
# communication maps and experiment flows. Source: src_rs/nerl_designer.
# Run ./NerlDesigner.sh --help for usage.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLDESIGNER"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

RUST_PACKAGE="nerl_designer"
RUST_BIN="nerldesigner"
Profile="release"
Rebuild=0
BuildOnly=0
Clean=0
JobsNum="$(nerl_default_jobs)"
AppArgs=()

usage()
{
    cat <<EOF
${C_BOLD}NerlDesigner.sh${C_RESET} - build (if needed) and launch NerlDesigner, the Nerlnet designer for
workers, clusters, communication maps and experiments.

${C_BOLD}Usage:${C_RESET} ./NerlDesigner.sh [options] [--] [files to open...]

Options:
      --rebuild          Force a rebuild before launching
      --build-only       Build (if needed) and exit without launching
      --debug            Use the debug profile (faster to compile, slower to run)
      --clean            Remove src_rs/target (cargo clean) and exit
  -j, --jobs <N>         Parallel cargo jobs (default: $JobsNum)
$NERL_COMMON_FLAGS_HELP

Everything after '--' (and any file argument) is passed to NerlDesigner, e.g. JSON files to open.
The binary is rebuilt automatically whenever sources in src_rs/ are newer than it.

${C_BOLD}Requirements:${C_RESET} Rust (cargo) - install with rustup: https://rustup.rs

${C_BOLD}Examples:${C_RESET}
  ./NerlDesigner.sh                                  # build on first use, then launch
  ./NerlDesigner.sh inputJsonsFiles/dc_*.json        # open existing JSON files
  ./NerlDesigner.sh --rebuild
  ./NerlDesigner.sh --build-only --yes               # CI / pre-build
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
            --clean) Clean=1 ;;
            -j|--jobs) nerl_need_value "$1" $# "${2:-}"; JobsNum="$2"; shift ;;
            --jobs=*) JobsNum="${1#*=}" ;;
            --) shift; while [ $# -gt 0 ]; do AppArgs[${#AppArgs[@]}]="$1"; shift; done; break ;;
            -*) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
            *) AppArgs[${#AppArgs[@]}]="$1" ;;
        esac
        shift
    done
    if ! nerl_is_uint "$JobsNum" || [ "$JobsNum" -lt 1 ]; then nerl_die "invalid --jobs value '$JobsNum'"; fi
    # Legacy python NerlDesigner options.
    local a
    for a in ${AppArgs[@]+"${AppArgs[@]}"}; do
        case "$a" in --port*|--host*|--install|--clean-env)
            nerl_warn "'$a' belonged to the old Python/web NerlDesigner and is not used by the desktop app" ;;
        esac
    done
}

main()
{
    parse_args "$@"
    nerl_strict
    local bin

    if [ "$Clean" = 1 ]; then
        local cargo
        cargo="$(nerl_require_cargo)"
        nerl_run "$cargo" clean --manifest-path "$NERLNET_RUST_MANIFEST"
        nerl_ok "Cleaned src_rs/target"
        return 0
    fi

    bin="$(nerl_rust_app_bin "$RUST_PACKAGE" "$RUST_BIN" "$Profile" "$JobsNum" "$Rebuild")"

    if [ "$BuildOnly" = 1 ]; then
        nerl_ok "NerlDesigner is ready: $bin"
        return 0
    fi
    nerl_check_display
    nerl_info "Launching NerlDesigner${AppArgs[0]+ with ${#AppArgs[@]} file(s)}"
    # Let the app find the repository (examples, inputJsonsFiles, ...).
    nerl_export_runtime_env
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run "$bin" ${AppArgs[@]+"${AppArgs[@]}"}; return 0; fi
    exec "$bin" ${AppArgs[@]+"${AppArgs[@]}"}
}

main "$@"
