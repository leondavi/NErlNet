#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetJupyterLaunch.sh - prepare the Nerlnet Python environment (venv +
# src_py/requirements.txt) and launch JupyterLab / Jupyter Notebook with the
# Nerlnet apiServer importable from every kernel.
# Run ./NerlnetJupyterLaunch.sh --help for usage.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
NERLNET_COMPONENT="NERLNET JUPYTER LAUNCHER"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"

# ----------------------------------------------------------------------------
# Defaults
# ----------------------------------------------------------------------------
SRC_PY_DIR="$NERLNET_REPO/src_py"
API_SERVER_DIR="$SRC_PY_DIR/apiServer"
# apiServer imports nerlPlanner modules both as a package and top-level.
NERL_PYTHONPATH="$API_SERVER_DIR:$SRC_PY_DIR:$SRC_PY_DIR/nerlPlanner"
REQUIREMENTS_FILE="$SRC_PY_DIR/requirements.txt"
MIN_PYTHON="3.8"
TORCH_CPU_INDEX="https://download.pytorch.org/whl/cpu"

VenvPath="${NERLNET_VENV_PATH:-$NERLNET_REPO/.venv}"
UseVenv=1
RecreateVenv=0
ForceInstall=0
PythonArg="${NERLNET_PYTHON:-}"
WithTorch=1
TorchIndex="${NERLNET_TORCH_INDEX_URL:-}"
WithGraph=0
InstallKernel=0
EnvOnly=0
JupDir="$NERLNET_REPO/JupyterLabDir"
Port=""
Ip="127.0.0.1"
OpenBrowser=1
Frontend="lab"
Token="${NERLNET_JUPYTER_TOKEN:-}"
ForceNew=0
Action="launch"          # launch | list | stop
JUPYTER_PID=""
VenvStampDir=""
PY=""                    # python used for everything after setup

usage()
{
    cat <<EOF
${C_BOLD}NerlnetJupyterLaunch.sh${C_RESET} - set up the Nerlnet Python environment and start Jupyter
with the apiServer ready to import.

${C_BOLD}Usage:${C_RESET} ./NerlnetJupyterLaunch.sh [options]

Jupyter:
  -d, --dir <path>       Notebook directory (default: $JupDir)
  -p, --port <N>         Port (default: first free port from 8888; a busy explicit port is an error)
      --ip <addr>        Address to listen on (default: 127.0.0.1; 0.0.0.0 for remote access)
      --no-browser       Do not open a browser
      --lab              Start JupyterLab (default)
      --notebook         Start the classic Notebook interface
      --token <value>    Access token (default: random; or set NERLNET_JUPYTER_TOKEN)
      --new              Start a new server even if one already serves --dir
      --list             List running Jupyter servers and exit
      --stop             Stop the Jupyter server serving --dir (or --port) and exit

Environment:
  -e, --env-only         Prepare the environment only, do not start Jupyter (alias: --env)
      --venv             Use the Nerlnet virtualenv (default)
      --no-venv          Use the current python environment instead of a virtualenv
      --venv-path <dir>  Virtualenv location (default: $VenvPath; or NERLNET_VENV_PATH)
      --python <exe>     Python used to create the venv (default: python3; needs >= $MIN_PYTHON)
      --recreate-venv    Delete and re-create the virtualenv
      --upgrade          Re-install the requirements even if unchanged
      --no-torch         Do not install torch/onnx into the notebook environment (faster, smaller)
      --torch-index <url>  Extra pip index for torch (Linux default: CPU wheels, $TORCH_CPU_INDEX)
      --with-graph       Also install networkx + pygraphviz (graph visualisation)
      --install-kernel   Register a "Python (Nerlnet)" kernel usable from other Jupyter installs
$NERL_COMMON_FLAGS_HELP

${C_BOLD}Examples:${C_RESET}
  ./NerlnetJupyterLaunch.sh                          # venv + JupyterLab in ./JupyterLabDir
  ./NerlnetJupyterLaunch.sh -d examples --no-browser # serve the examples folder
  ./NerlnetJupyterLaunch.sh --port 9000 --ip 0.0.0.0 # remote access (prefer an SSH tunnel)
  ./NerlnetJupyterLaunch.sh --env-only --no-torch    # only prepare the environment
  ./NerlnetJupyterLaunch.sh --list                   # show running servers

Inside a notebook the apiServer is importable directly (PYTHONPATH is set for every kernel):
  from apiServer import *;  api = ApiServer()
Older notebooks starting with 'import set_jupyter_env' keep working.
EOF
}

parse_args()
{
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help) usage; exit 0 ;;
            -d|--dir) nerl_need_value "$1" $# "${2:-}"; JupDir="$2"; shift ;;
            --dir=*) JupDir="${1#*=}" ;;
            -p|--port) nerl_need_value "$1" $# "${2:-}"; Port="$2"; shift ;;
            --port=*) Port="${1#*=}" ;;
            --ip) nerl_need_value "$1" $# "${2:-}"; Ip="$2"; shift ;;
            --ip=*) Ip="${1#*=}" ;;
            --no-browser) OpenBrowser=0 ;;
            --lab) Frontend="lab" ;;
            --notebook) Frontend="notebook" ;;
            --token) nerl_need_value "$1" $# "${2:-}"; Token="$2"; shift ;;
            --token=*) Token="${1#*=}" ;;
            --new) ForceNew=1 ;;
            --list) Action="list" ;;
            --stop) Action="stop" ;;
            -e|--env|--env-only) EnvOnly=1 ;;
            --venv) UseVenv=1 ;;
            --no-venv) UseVenv=0 ;;
            --venv-path) nerl_need_value "$1" $# "${2:-}"; VenvPath="$2"; shift ;;
            --venv-path=*) VenvPath="${1#*=}" ;;
            --python) nerl_need_value "$1" $# "${2:-}"; PythonArg="$2"; shift ;;
            --python=*) PythonArg="${1#*=}" ;;
            --recreate-venv) RecreateVenv=1 ;;
            --upgrade) ForceInstall=1 ;;
            --no-torch) WithTorch=0 ;;
            --torch-index) nerl_need_value "$1" $# "${2:-}"; TorchIndex="$2"; shift ;;
            --torch-index=*) TorchIndex="${1#*=}" ;;
            --with-graph) WithGraph=1 ;;
            --install-kernel) InstallKernel=1 ;;
            *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
        esac
        shift
    done
    if [ -n "$Port" ]; then
        if ! nerl_is_uint "$Port" || [ "$Port" -lt 1 ] || [ "$Port" -gt 65535 ]; then
            nerl_die "invalid --port '$Port' (expected 1-65535)"
        fi
    fi
    # Relative paths are relative to where the user runs the script.
    case "$JupDir" in /*) ;; *) JupDir="$PWD/$JupDir" ;; esac
    case "$VenvPath" in /*) ;; *) VenvPath="$PWD/$VenvPath" ;; esac
}

# ----------------------------------------------------------------------------
# Python environment
# ----------------------------------------------------------------------------
# Interpreter used to create the venv (validated against MIN_PYTHON).
base_python()
{
    local py
    if [ -n "$PythonArg" ]; then
        py="$(command -v "$PythonArg" 2>/dev/null || true)"
        [ -n "$py" ] || nerl_die "--python '$PythonArg' not found"
    else
        py="$(nerl_find_python)" || nerl_die "python3 not found" "$(nerl_pkg_hint "python3 python3-venv python3-pip" python)"
    fi
    nerl_python_at_least "$py" "$MIN_PYTHON" || \
        nerl_die "$py is Python $(nerl_python_version "$py"); Nerlnet needs >= $MIN_PYTHON" \
            "Install a newer python and pass it with --python <exe>"
    echo "$py"
}

setup_venv()
{
    nerl_step "Python virtualenv"
    local base
    base="$(base_python)"
    # Never delete a directory that is not a virtualenv (e.g. a mistyped
    # --venv-path pointing at a project or the home directory): a venv always
    # has pyvenv.cfg; an empty directory is fine to create the venv in.
    if [ -d "$VenvPath" ] && [ ! -f "$VenvPath/pyvenv.cfg" ] && [ -n "$(ls -A "$VenvPath" 2>/dev/null)" ]; then
        nerl_die "$VenvPath exists and is not a Python virtualenv (no pyvenv.cfg) - refusing to delete or reuse it" \
            "Pass a new or empty directory with --venv-path, or remove it yourself if it is disposable."
    fi
    if [ "$RecreateVenv" = 1 ] && [ -d "$VenvPath" ]; then
        nerl_info "Removing $VenvPath (--recreate-venv)"
        nerl_run rm -rf "$VenvPath"
    fi
    # Reuse only a healthy venv whose interpreter still runs (e.g. after a python upgrade).
    if [ -d "$VenvPath" ] && ! "$VenvPath/bin/python" -c 'import sys' >/dev/null 2>&1; then
        nerl_warn "virtualenv at $VenvPath is broken (its python no longer runs) - re-creating it"
        nerl_run rm -rf "$VenvPath"
    fi
    if [ -x "$VenvPath/bin/python" ]; then
        nerl_info "Reusing virtualenv $VenvPath (Python $(nerl_python_version "$VenvPath/bin/python"))"
        local vmm bmm
        vmm="$("$VenvPath/bin/python" -c 'import sys;print("%d.%d"%sys.version_info[:2])')"
        bmm="$("$base" -c 'import sys;print("%d.%d"%sys.version_info[:2])')"
        if [ "$vmm" != "$bmm" ]; then
            nerl_note "the venv uses Python $vmm while $base is $bmm (use --recreate-venv to switch)"
        fi
    else
        nerl_info "Creating virtualenv at $VenvPath with $base (Python $(nerl_python_version "$base"))"
        nerl_run "$base" -m venv "$VenvPath" || nerl_die "could not create the virtualenv" \
            "$(nerl_pkg_hint python3-venv python)" "Or use an existing environment with --no-venv"
    fi
    PY="$VenvPath/bin/python"
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        # shellcheck disable=SC1091
        . "$VenvPath/bin/activate"
    fi
    nerl_step_done ok
}

# Requirements file to install (optionally without torch/torchvision/torchaudio).
effective_requirements()
{
    if [ "$WithTorch" = 1 ]; then echo "$REQUIREMENTS_FILE"; return; fi
    local f="$VenvStampDir/requirements.notorch.txt"
    grep -viE '^[[:space:]]*torch(vision|audio)?[[:space:]]*([<>=!~;].*)?$' "$REQUIREMENTS_FILE" > "$f" || true
    echo "$f"
}

install_requirements()
{
    nerl_step "Python packages"
    [ -f "$REQUIREMENTS_FILE" ] || nerl_die "requirements file missing: $REQUIREMENTS_FILE"
    if [ "$UseVenv" = 1 ]; then VenvStampDir="$VenvPath"; else VenvStampDir="$NERLNET_REPO/build/jupyter"; fi
    nerl_run mkdir -p "$VenvStampDir"

    local extras="jupyterlab ipykernel ipywidgets"
    if [ "$Frontend" = notebook ]; then extras="$extras notebook"; fi
    # torch is not part of src_py/requirements.txt (the apiServer does not need it);
    # notebooks use it to build/export TorchScript and ONNX models, so add it here.
    if [ "$WithTorch" = 1 ]; then extras="$extras torch onnx"; fi
    if [ "$WithGraph" = 1 ]; then extras="$extras networkx pygraphviz"; fi
    local index_url=""
    if [ "$WithTorch" = 1 ]; then
        if [ -n "$TorchIndex" ]; then index_url="$TorchIndex"
        elif nerl_is_linux; then index_url="$TORCH_CPU_INDEX"; fi   # macOS: default wheels (MPS)
    fi

    # Hash of everything that influences the install: re-install only on change.
    local stamp_file="$VenvStampDir/.nerlnet-requirements.sha256" want have=""
    want="$( { cat "$REQUIREMENTS_FILE"; echo "extras=$extras torch=$WithTorch index=$index_url";
               "$PY" -c 'import sys;print(sys.version)' 2>/dev/null || true; } | \
             "$(nerl_find_python)" -c 'import hashlib,sys;print(hashlib.sha256(sys.stdin.buffer.read()).hexdigest())')"
    if [ -f "$stamp_file" ]; then have="$(cat "$stamp_file")"; fi
    if [ "$ForceInstall" = 0 ] && [ "$want" = "$have" ]; then
        nerl_info "Requirements unchanged since the last install - skipping (use --upgrade to force)"
        nerl_step_done ok
        return 0
    fi

    local req pip_args=()
    req="$(effective_requirements)"
    if [ -n "$index_url" ]; then pip_args=(--extra-index-url "$index_url"); fi
    nerl_info "Installing $(basename "$REQUIREMENTS_FILE")$( [ "$WithTorch" = 0 ] && printf ' (without torch)') + $extras"
    if [ -n "$index_url" ]; then nerl_note "torch wheels from $index_url"; fi
    nerl_run "$PY" -m pip install --quiet --upgrade pip
    # shellcheck disable=SC2086
    if ! nerl_run "$PY" -m pip install --quiet ${pip_args[@]+"${pip_args[@]}"} -r "$req" $extras; then
        nerl_error "pip install failed"
        if [ "$WithTorch" = 1 ]; then
            nerl_hint "torch may have no wheel for Python $(nerl_python_version "$PY") on $NERL_OS/$NERL_ARCH - retry with --no-torch"
        fi
        if [ "$WithGraph" = 1 ]; then
            nerl_hint "pygraphviz needs the Graphviz headers: $(nerl_pkg_hint "graphviz libgraphviz-dev" graphviz)"
        fi
        nerl_die "could not install the Python requirements" "Re-run with --verbose to see the exact pip command."
    fi
    if [ "$NERLNET_DRY_RUN" != 1 ]; then echo "$want" > "$stamp_file"; fi
    nerl_step_done ok
}

install_kernel()
{
    nerl_step "Register Jupyter kernel 'Python (Nerlnet)'"
    nerl_run "$PY" -m ipykernel install --user --name nerlnet --display-name "Python (Nerlnet)"
    if [ "$NERLNET_DRY_RUN" != 1 ]; then
        # Add PYTHONPATH to the kernelspec so the apiServer is importable from any Jupyter.
        "$PY" - "$NERL_PYTHONPATH" <<'PY'
import json, os, sys
from jupyter_client.kernelspec import KernelSpecManager
spec_dir = KernelSpecManager().get_kernel_spec("nerlnet").resource_dir
path = os.path.join(spec_dir, "kernel.json")
with open(path) as f:
    spec = json.load(f)
spec.setdefault("env", {})["PYTHONPATH"] = sys.argv[1]
with open(path, "w") as f:
    json.dump(spec, f, indent=1)
print("      kernelspec: " + path)
PY
    fi
    nerl_step_done ok
}

# ----------------------------------------------------------------------------
# Notebook directory
# ----------------------------------------------------------------------------
prepare_notebook_dir()
{
    nerl_run mkdir -p "$JupDir"
    [ "$NERLNET_DRY_RUN" = 1 ] && return 0
    cat > "$JupDir/set_jupyter_env.py" <<EOF
"""Generated by NerlnetJupyterLaunch.sh - makes the Nerlnet apiServer importable.

Kernels started by NerlnetJupyterLaunch.sh already have PYTHONPATH set, so this
import is only needed by older notebooks or kernels started elsewhere.
"""
import sys

for _p in ("$API_SERVER_DIR", "$SRC_PY_DIR", "$SRC_PY_DIR/nerlPlanner"):
    if _p not in sys.path:
        sys.path.insert(0, _p)
EOF
    # Regenerate the README only if it is ours (never overwrite user notes).
    local readme="$JupDir/README.md"
    if [ ! -f "$readme" ] || grep -q "Generated by NerlnetJupyterLaunch.sh" "$readme"; then
        cat > "$readme" <<EOF
<!-- Generated by NerlnetJupyterLaunch.sh -->
# Nerlnet Jupyter workspace

This directory is a workspace for Nerlnet experiments.

Kernels started by \`NerlnetJupyterLaunch.sh\` can import the API server directly:

\`\`\`python
from apiServer import *
api = ApiServer()
api.help()
\`\`\`

Older notebooks may start with \`import set_jupyter_env\` - that still works.
Examples: \`$NERLNET_REPO/examples\`
EOF
    fi
}

# ----------------------------------------------------------------------------
# Jupyter servers
# ----------------------------------------------------------------------------
# Lines "port|url|root_dir|pid" of running servers.
running_servers()
{
    "$PY" - <<'PY' 2>/dev/null || true
try:
    from jupyter_server import serverapp
    servers = list(serverapp.list_running_servers())
except Exception:
    servers = []
for s in servers:
    url = s.get("url", "")
    tok = s.get("token", "")
    if tok:
        url = url.rstrip("/") + "/?token=" + tok
    print("%s|%s|%s|%s" % (s.get("port", ""), url, s.get("root_dir", s.get("notebook_dir", "")), s.get("pid", "")))
PY
}

# The running server that serves JupDir (or listens on --port), if any.
server_for_dir()
{
    local real port url dir pid
    real="$(nerl_realpath "$JupDir")"
    while IFS='|' read -r port url dir pid; do
        [ -n "$port" ] || continue
        if [ "$(nerl_realpath "$dir" 2>/dev/null)" = "$real" ] || { [ -n "$Port" ] && [ "$port" = "$Port" ]; }; then
            echo "$port|$url|$dir|$pid"
            return 0
        fi
    done <<EOF
$(running_servers)
EOF
    return 0
}

list_servers()
{
    local found=0 port url dir pid
    while IFS='|' read -r port url dir pid; do
        [ -n "$port" ] || continue
        found=1
        nerl_kv "port $port" "$url"
        nerl_note "dir $dir (pid $pid)"
    done <<EOF
$(running_servers)
EOF
    if [ "$found" = 0 ]; then nerl_info "No running Jupyter servers found."; fi
}

stop_server()
{
    local info port
    info="$(server_for_dir)"
    if [ -z "$info" ]; then
        nerl_info "No Jupyter server is serving $JupDir${Port:+ or port $Port}."
        return 0
    fi
    port="${info%%|*}"
    nerl_info "Stopping the Jupyter server on port $port"
    nerl_run "$PY" -m jupyter server stop "$port"
}

pick_port()
{
    if [ -n "$Port" ]; then
        if nerl_port_in_use "$Port"; then
            nerl_die "port $Port is already in use by $(nerl_port_owner "$Port" || echo 'another process')" \
                "Choose another port, or omit --port to pick a free one automatically."
        fi
        return 0
    fi
    local p=8888
    while [ "$p" -lt 8988 ]; do
        if ! nerl_port_in_use "$p"; then
            Port="$p"
            if [ "$p" != 8888 ]; then nerl_info "Port 8888 is busy - using $p"; fi
            return 0
        fi
        p=$((p + 1))
    done
    nerl_die "no free port found between 8888 and 8987" "Pass one explicitly with --port"
}

# Graceful shutdown of the Jupyter child (registered as an exit handler).
stop_jupyter()
{
    [ -n "$JUPYTER_PID" ] || return 0
    kill -0 "$JUPYTER_PID" 2>/dev/null || return 0
    nerl_info "Shutting down Jupyter (PID $JUPYTER_PID)..."
    kill -TERM "$JUPYTER_PID" 2>/dev/null || true
    local i=0
    while kill -0 "$JUPYTER_PID" 2>/dev/null && [ "$i" -lt 15 ]; do sleep 1; i=$((i + 1)); done
    if kill -0 "$JUPYTER_PID" 2>/dev/null; then
        nerl_warn "Jupyter did not stop within 15s - killing it"
        kill -KILL "$JUPYTER_PID" 2>/dev/null || true
    fi
    nerl_ok "Jupyter stopped. Bye!"
}

launch_jupyter()
{
    nerl_step "Start Jupyter $Frontend"
    pick_port
    if [ -z "$Token" ]; then
        Token="$("$(nerl_find_python)" -c 'import secrets;print(secrets.token_hex(24))')"
    fi
    # jupyter_server >= 2 moved the token to the IdentityProvider.
    local token_opt="--IdentityProvider.token=$Token"
    if [ "$NERLNET_DRY_RUN" != 1 ] && ! "$PY" -c 'import jupyter_server,sys;sys.exit(0 if int(jupyter_server.__version__.split(".")[0])>=2 else 1)' 2>/dev/null; then
        token_opt="--ServerApp.token=$Token"
    fi
    local cmd=("$PY" -m jupyter "$Frontend"
        "--ServerApp.root_dir=$JupDir" "--ServerApp.port=$Port" --ServerApp.port_retries=0
        "--ServerApp.ip=$Ip" "$token_opt")
    if [ "$OpenBrowser" = 0 ]; then cmd[${#cmd[@]}]="--no-browser"; fi
    case "$Ip" in
        127.0.0.1|localhost|::1) ;;
        *) nerl_warn "Jupyter will listen on $Ip - anyone who can reach this host with the token gets a shell."
           nerl_hint "Prefer an SSH tunnel: ssh -L $Port:localhost:$Port <user>@<this-host>" ;;
    esac
    export PYTHONPATH="$NERL_PYTHONPATH${PYTHONPATH:+:$PYTHONPATH}"
    if [ "$NERLNET_DRY_RUN" = 1 ]; then nerl_run "${cmd[@]}"; nerl_step_done ok; return 0; fi

    # Run Jupyter in its own process group: Ctrl+C reaches only this script,
    # which then stops Jupyter gracefully (SIGTERM) instead of Jupyter's
    # interactive "Shutdown this server?" prompt.
    nerl_debug "+ $(nerl_quote_cmd "${cmd[@]}")"
    "$PY" -c 'import os, sys; os.setpgrp(); os.execvp(sys.argv[1], sys.argv[1:])' "${cmd[@]}" < /dev/null &
    JUPYTER_PID=$!
    nerl_on_exit "stop_jupyter"

    local i=0 url
    while [ "$i" -lt 60 ]; do
        kill -0 "$JUPYTER_PID" 2>/dev/null || { JUPYTER_PID=""; nerl_die "Jupyter exited during startup - see its messages above."; }
        if "$PY" -c "import urllib.request; urllib.request.urlopen('http://127.0.0.1:$Port/api/status?token=$Token', timeout=1)" >/dev/null 2>&1; then
            break
        fi
        sleep 1; i=$((i + 1))
    done
    case "$Ip" in
        127.0.0.1|localhost|0.0.0.0|::|::1) url="http://localhost:$Port/$Frontend?token=$Token" ;;
        *) url="http://$Ip:$Port/$Frontend?token=$Token" ;;
    esac
    nerl_step_done ok
    printf '\n'
    nerl_banner "Nerlnet Jupyter is ready"
    nerl_kv "URL" "${C_GREEN}$url${C_RESET}"
    nerl_kv "Directory" "$JupDir"
    nerl_kv "Python" "$PY"
    nerl_kv "apiServer" "from apiServer import *   (PYTHONPATH is set)"
    nerl_kv "Stop" "Ctrl+C here, or ./NerlnetJupyterLaunch.sh --stop -d \"$JupDir\""
    printf '\n'
    local rc=0
    wait "$JUPYTER_PID" || rc=$?
    JUPYTER_PID=""
    nerl_info "Jupyter exited (status $rc)."
}

# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------
main()
{
    parse_args "$@"
    nerl_strict

    if [ "$Action" != launch ]; then
        if [ "$UseVenv" = 1 ] && [ -x "$VenvPath/bin/python" ]; then PY="$VenvPath/bin/python"; else PY="$(base_python)"; fi
        case "$Action" in
            list) list_servers ;;
            stop) stop_server ;;
        esac
        return 0
    fi

    nerl_banner "Nerlnet Jupyter Launcher"
    nerl_env_summary
    nerl_kv "Notebook dir" "$JupDir"
    nerl_kv "Venv" "$( [ "$UseVenv" = 1 ] && echo "$VenvPath" || echo "disabled (--no-venv)")"
    nerl_check_link warn || nerl_hint "The apiServer reads its configuration from $NERLNET_LINK/config."

    if [ "$UseVenv" = 1 ]; then
        setup_venv
    else
        nerl_step "Python environment"
        PY="$(base_python)"
        nerl_info "Using $PY (--no-venv: packages from $REQUIREMENTS_FILE are installed into it)"
        nerl_step_done ok
    fi
    install_requirements
    if [ "$InstallKernel" = 1 ]; then install_kernel; fi
    prepare_notebook_dir

    if [ "$EnvOnly" = 1 ]; then
        nerl_print_summary "Environment ready"
        nerl_ok "Environment prepared (--env-only)."
        if [ "$UseVenv" = 1 ]; then nerl_hint "Activate it with: source \"$VenvPath/bin/activate\""; fi
        return 0
    fi

    if [ "$ForceNew" = 0 ] && [ "$NERLNET_DRY_RUN" != 1 ]; then
        local existing
        existing="$(server_for_dir)"
        if [ -n "$existing" ]; then
            nerl_ok "A Jupyter server already serves this directory (port $(echo "$existing" | cut -d'|' -f1)):"
            nerl_kv "URL" "${C_GREEN}$(echo "$existing" | cut -d'|' -f2)${C_RESET}"
            nerl_hint "Use --new to start another one, or --stop to stop it."
            return 0
        fi
    fi
    launch_jupyter
}

main "$@"
