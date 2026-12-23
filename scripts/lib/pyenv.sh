# shellcheck shell=bash
# -----------------------------------------------------------------------------
# pyenv.sh - the Nerlnet Python environment (virtualenv + requirements), shared
# by NerlnetInstall.sh, NerlnetJupyterLaunch.sh and the tests.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash). Never needs root.
#
# Contract:
#   nerl_pyenv_ensure VENV EXTRAS [PYTHON]
#       Create VENV when missing (uv when it is on PATH, else python3 -m venv)
#       and install the requirements of EXTRAS (comma separated) into it.
#       The install is skipped when nothing changed since the last run (a hash
#       stamp of requirement files, extras, index and python version).
#       VENV "-" installs into PYTHON itself (no virtualenv).
#       Sets NERL_PYENV_PY to the environment's python.
#   Extras: base (always) src_py/requirements.txt | jupyter jupyterlab, ipykernel,
#       ipywidgets | notebook classic Notebook | torch torch matching the
#       configured libtorch (CPU wheels on Linux) | onnx onnx, onnxruntime |
#       dev src_py/requirements-dev.txt | graph networkx, pygraphviz
#   Knobs: NERL_PYENV_FORCE=1 re-install, NERL_PYENV_RECREATE=1 re-create the venv,
#       NERLNET_PYENV_NO_UV=1 never use uv, NERLNET_TORCH_INDEX_URL torch wheel index,
#       NERLNET_TORCH_PIP_SPEC exact torch requirement (e.g. "torch==2.5.1").
#   nerl_pyenv_default_venv     where a new venv goes (precedence below)
#   nerl_pyenv_find_venv        first existing venv in the precedence list
#   nerl_pyenv_kernel_install PY NAME DISPLAY PYTHONPATH   register a Jupyter kernel
#
# venv precedence: NERLNET_VENV_PATH -> U/install.conf NERLNET_VENV_PATH ->
#   P/lib/nerlnet/venv -> <checkout>/.venv (legacy) -> /tmp/nerlnet/virtualenv (legacy tests)
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_PYENV_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_PYENV_SH_LOADED=1

NERL_PYENV_MIN_PYTHON="3.8"
NERL_PYENV_TORCH_CPU_INDEX="https://download.pytorch.org/whl/cpu"
NERL_PYENV_PY=""

# Where a new Nerlnet venv is created.
nerl_pyenv_default_venv()
{
    local v="${NERLNET_VENV_PATH:-}"
    if [ -z "$v" ]; then v="$(nerl_install_conf_get NERLNET_VENV_PATH 2>/dev/null || true)"; fi
    if [ -z "$v" ]; then v="$(nerl_libdir)/venv"; fi
    printf '%s\n' "$v"
}

# First existing venv along the precedence list (returns 1 when none exists).
nerl_pyenv_find_venv()
{
    local c
    for c in "${NERLNET_VENV_PATH:-}" "$(nerl_install_conf_get NERLNET_VENV_PATH 2>/dev/null || true)" \
             "$(nerl_libdir)/venv" "${NERLNET_REPO:-}/.venv" "/tmp/nerlnet/virtualenv"; do
        [ -n "$c" ] || continue
        if [ -x "$c/bin/python" ]; then printf '%s\n' "$c"; return 0; fi
    done
    return 1
}

# The pip requirement for torch: the libtorch version of build/torch_env.sh when
# it was downloaded (so TorchScript files match the NIF), else plain "torch".
nerl_pyenv_torch_spec()
{
    if [ -n "${NERLNET_TORCH_PIP_SPEC:-}" ]; then printf '%s\n' "$NERLNET_TORCH_PIP_SPEC"; return 0; fi
    local ver="" src=""
    if type nerl_torch_env_get >/dev/null 2>&1; then
        ver="$(nerl_torch_env_get TORCH_VERSION 2>/dev/null || true)"
        src="$(nerl_torch_env_get TORCH_SOURCE 2>/dev/null || true)"
    fi
    if [ -n "$ver" ] && [ "$src" != pip ]; then printf 'torch==%s\n' "${ver%%+*}"; else printf 'torch\n'; fi
}

# nerl_pyenv_torch_max_python SPEC - newest CPython (major.minor) with wheels for a
# pinned "torch==X.Y.Z" (nothing for unpinned specs / unknown versions).
nerl_pyenv_torch_max_python()
{
    case "$1" in
        torch==1.*|torch==2.0.*) echo 3.11 ;;
        torch==2.1.*|torch==2.2.*|torch==2.3.*|torch==2.4.*) echo 3.12 ;;
        torch==2.5.*|torch==2.6.*|torch==2.7.*|torch==2.8.*) echo 3.13 ;;
        *) return 1 ;;
    esac
}

# nerl__pyenv_python_for_torch BASE SPEC - an interpreter able to install SPEC:
# BASE unless it is newer than the newest Python with wheels for SPEC; else the
# newest python3.<minor> on PATH that fits; else "uv:<max>" (uv fetches a CPython
# build per user, no root). Returns 1 (printing BASE) when nothing fits.
nerl__pyenv_python_for_torch()
{
    local base="$1" spec="$2" max mm c minor
    max="$(nerl_pyenv_torch_max_python "$spec")" || { printf '%s\n' "$base"; return 0; }
    mm="$("$base" -c 'import sys;print("%d.%d"%sys.version_info[:2])' 2>/dev/null || echo 0.0)"
    if nerl_version_ge "$max" "$mm"; then printf '%s\n' "$base"; return 0; fi
    minor="${max#3.}"
    while [ "$minor" -ge 9 ]; do
        c="$(command -v "python3.$minor" 2>/dev/null || true)"
        if [ -n "$c" ]; then printf '%s\n' "$c"; return 0; fi
        minor=$((minor - 1))
    done
    if nerl__pyenv_use_uv; then printf 'uv:%s\n' "$max"; return 0; fi
    printf '%s\n' "$base"
    return 1
}

# Index URL for torch wheels (Linux: CPU wheels unless overridden).
nerl_pyenv_torch_index()
{
    if [ -n "${NERLNET_TORCH_INDEX_URL:-}" ]; then printf '%s\n' "$NERLNET_TORCH_INDEX_URL"; return 0; fi
    if nerl_is_linux; then printf '%s\n' "$NERL_PYENV_TORCH_CPU_INDEX"; fi
}

# nerl_pyenv_extras_valid LIST - die on an unknown extra.
nerl__pyenv_norm_extras()
{
    local list="$1" e out="base"
    for e in $(printf '%s' "$list" | tr ',' ' '); do
        case "$e" in
            base|"") continue ;;
            jupyter|notebook|torch|onnx|dev|graph) ;;
            all) out="$out jupyter torch onnx dev"; continue ;;
            *) nerl_error "unknown Python extra '$e' (use base, jupyter, notebook, torch, onnx, dev, graph)"; return 1 ;;
        esac
        case " $out " in *" $e "*) ;; *) out="$out $e" ;; esac
    done
    printf '%s\n' "$out"
}

# The base interpreter: PYTHON argument, NERLNET_PYTHON, python3.
nerl__pyenv_base_python()
{
    local py="${1:-${NERLNET_PYTHON:-}}"
    if [ -n "$py" ]; then
        py="$(command -v "$py" 2>/dev/null || true)"
        [ -n "$py" ] || { nerl_error "python '${1:-$NERLNET_PYTHON}' not found"; return 1; }
    else
        py="$(nerl_find_python)" || {
            nerl_error "python3 not found"
            nerl_hint "$(nerl_pkg_hint "python3 python3-venv python3-pip" python)"
            return 1
        }
    fi
    if ! nerl_python_at_least "$py" "$NERL_PYENV_MIN_PYTHON"; then
        nerl_error "$py is Python $(nerl_python_version "$py"); Nerlnet needs >= $NERL_PYENV_MIN_PYTHON"
        nerl_hint "Install a newer python and pass it explicitly (--python <exe> or NERLNET_PYTHON)"
        return 1
    fi
    printf '%s\n' "$py"
}

nerl__pyenv_use_uv()
{
    [ "${NERLNET_PYENV_NO_UV:-0}" != 1 ] && nerl_have uv
}

# Only ever delete a directory that really is a venv (pyvenv.cfg) or is empty.
nerl__pyenv_remove()
{
    local v="$1"
    [ -e "$v" ] || return 0
    if [ ! -f "$v/pyvenv.cfg" ] && [ -n "$(ls -A "$v" 2>/dev/null)" ]; then
        nerl_error "refusing to delete $v: it is not a Python virtualenv (no pyvenv.cfg)"
        return 1
    fi
    nerl_run rm -rf "$v"
}

# nerl_pyenv_ensure VENV EXTRAS [PYTHON]
nerl_pyenv_ensure()
{
    local venv="$1" extras_in="${2:-base}" base_arg="${3:-}" base py extras e
    extras="$(nerl__pyenv_norm_extras "$extras_in")" || return 1
    base="$(nerl__pyenv_base_python "$base_arg")" || return 1

    # A pinned torch has wheels only up to some Python version: pick a matching
    # interpreter for a new venv unless one was given explicitly.
    local uvpy="" torch_pin="" picked
    case " $extras " in *" torch "*) torch_pin="$(nerl_pyenv_torch_spec)" ;; esac
    if [ -n "$torch_pin" ] && [ -z "$base_arg" ] && [ -z "${NERLNET_PYTHON:-}" ] && \
       [ "$venv" != "-" ] && [ ! -x "$venv/bin/python" ]; then
        if picked="$(nerl__pyenv_python_for_torch "$base" "$torch_pin")"; then
            case "$picked" in
                uv:*) uvpy="${picked#uv:}"
                      nerl_info "$torch_pin has no wheels for Python $(nerl_python_version "$base") - the venv uses Python $uvpy (provided by uv)" ;;
                "$base") ;;
                *) nerl_info "$torch_pin has no wheels for Python $(nerl_python_version "$base") - using $picked"
                   base="$picked" ;;
            esac
        else
            nerl_warn "$torch_pin has no wheels for Python $(nerl_python_version "$base") and no older python3.x was found"
            nerl_hint "Install one (or uv: https://docs.astral.sh/uv/) and pass it with --python, or set NERLNET_TORCH_PIP_SPEC=torch"
        fi
    fi

    if [ "$venv" = "-" ]; then
        py="$base"
        nerl_info "Using $py directly (no virtualenv)"
    else
        venv="$(nerl_abspath "$venv")"
        if [ -d "$venv" ] && [ ! -f "$venv/pyvenv.cfg" ] && [ -n "$(ls -A "$venv" 2>/dev/null)" ]; then
            nerl_error "$venv exists and is not a Python virtualenv (no pyvenv.cfg) - refusing to reuse or delete it"
            nerl_hint "Choose a new or empty directory (NERLNET_VENV_PATH / --venv-path)."
            return 1
        fi
        if [ "${NERL_PYENV_RECREATE:-0}" = 1 ] && [ -d "$venv" ]; then
            nerl_info "Re-creating $venv"
            nerl__pyenv_remove "$venv" || return 1
        fi
        if [ -d "$venv" ] && ! "$venv/bin/python" -c 'import sys' >/dev/null 2>&1; then
            nerl_warn "virtualenv $venv is broken (its python no longer runs) - re-creating it"
            nerl__pyenv_remove "$venv" || return 1
        fi
        if [ -x "$venv/bin/python" ]; then
            nerl_info "Reusing virtualenv $venv (Python $(nerl_python_version "$venv/bin/python"))"
        else
            nerl_run mkdir -p "$(dirname "$venv")"
            if nerl__pyenv_use_uv; then
                nerl_info "Creating virtualenv $venv with uv (Python ${uvpy:-$(nerl_python_version "$base")})"
                nerl_run uv venv --quiet --seed --python "${uvpy:-$base}" "$venv" || {
                    nerl_error "uv venv failed"; return 1; }
            else
                nerl_info "Creating virtualenv $venv (Python $(nerl_python_version "$base"))"
                nerl_run "$base" -m venv "$venv" || {
                    nerl_error "could not create the virtualenv"
                    nerl_hint "$(nerl_pkg_hint python3-venv python)"
                    return 1; }
            fi
        fi
        py="$venv/bin/python"
    fi
    # shellcheck disable=SC2034  # result for the caller
    NERL_PYENV_PY="$py"

    # Requirement set.
    local repo="${NERLNET_REPO:-}" reqfiles="" pkgs="" index="" torch_spec=""
    reqfiles="$repo/src_py/requirements.txt"
    for e in $extras; do
        case "$e" in
            jupyter) pkgs="$pkgs jupyterlab ipykernel ipywidgets" ;;
            notebook) pkgs="$pkgs notebook ipykernel" ;;
            torch) torch_spec="$(nerl_pyenv_torch_spec)"; pkgs="$pkgs $torch_spec"; index="$(nerl_pyenv_torch_index)" ;;
            onnx) pkgs="$pkgs onnx onnxruntime" ;;
            dev) if [ -f "$repo/src_py/requirements-dev.txt" ]; then reqfiles="$reqfiles $repo/src_py/requirements-dev.txt"; fi ;;
            graph) pkgs="$pkgs networkx pygraphviz" ;;
        esac
    done
    local f
    for f in $reqfiles; do
        [ -f "$f" ] || { nerl_error "requirements file missing: $f"; return 1; }
    done

    # Hash stamp: re-install only when something that influences it changed.
    local stamp_dir stamp want have="" kind="pip"
    if nerl__pyenv_use_uv; then kind="uv"; fi
    if [ "$venv" = "-" ]; then stamp_dir="$repo/build/pyenv"; else stamp_dir="$venv"; fi
    stamp="$stamp_dir/.nerlnet-pyenv.sha256"
    # shellcheck disable=SC2086
    want="$( { cat $reqfiles; printf 'extras=%s\npkgs=%s\nindex=%s\nkind=%s\npy=%s\n' "$extras" "$pkgs" "$index" "$kind" "$py";
               "$py" -c 'import sys;print(sys.version)' 2>/dev/null || true; } | nerl__pyenv_sha256 "$base")"
    if [ -f "$stamp" ]; then have="$(cat "$stamp" 2>/dev/null || true)"; fi
    if [ "${NERL_PYENV_FORCE:-0}" != 1 ] && [ -n "$have" ] && [ "$want" = "$have" ]; then
        nerl_info "Python packages unchanged since the last install ($(printf '%s' "$extras" | tr ' ' ','))"
        return 0
    fi

    local req_args=() idx_args=()
    for f in $reqfiles; do req_args=(${req_args[@]+"${req_args[@]}"} -r "$f"); done
    if [ -n "$index" ]; then idx_args=(--extra-index-url "$index"); fi
    nerl_info "Installing Python packages: $(printf '%s' "$extras" | tr ' ' ',')${index:+ (torch from $index)}"
    local rc=0
    if [ "$kind" = uv ]; then
        # shellcheck disable=SC2086
        nerl_run uv pip install --quiet --python "$py" ${idx_args[@]+"${idx_args[@]}"} "${req_args[@]}" $pkgs || rc=$?
    else
        nerl_run "$py" -m pip install --quiet --upgrade pip || rc=$?
        # shellcheck disable=SC2086
        [ "$rc" -ne 0 ] || nerl_run "$py" -m pip install --quiet ${idx_args[@]+"${idx_args[@]}"} "${req_args[@]}" $pkgs || rc=$?
    fi
    if [ "$rc" -ne 0 ]; then
        nerl_error "installing the Python packages failed"
        if [ -n "$torch_spec" ]; then
            nerl_hint "$torch_spec may have no wheel for Python $(nerl_python_version "$py") on $NERL_OS/$NERL_ARCH - drop the torch extra or set NERLNET_TORCH_PIP_SPEC"
        fi
        case " $extras " in *" graph "*) nerl_hint "pygraphviz needs the Graphviz headers: $(nerl_pkg_hint "graphviz libgraphviz-dev" graphviz)" ;; esac
        nerl_hint "Re-run with --verbose to see the exact command."
        return 1
    fi
    if [ "${NERLNET_DRY_RUN:-0}" != 1 ]; then
        mkdir -p "$stamp_dir" && printf '%s\n' "$want" > "$stamp"
    fi
    return 0
}

nerl__pyenv_sha256()
{
    "$1" -c 'import hashlib,sys;print(hashlib.sha256(sys.stdin.buffer.read()).hexdigest())'
}

# nerl_pyenv_kernel_install PY NAME DISPLAY PYTHONPATH - register a user Jupyter
# kernel for PY whose kernelspec sets PYTHONPATH (apiServer importable anywhere).
nerl_pyenv_kernel_install()
{
    local py="$1" name="$2" display="$3" pypath="$4"
    nerl_run "$py" -m ipykernel install --user --name "$name" --display-name "$display" || return 1
    [ "${NERLNET_DRY_RUN:-0}" = 1 ] && return 0
    "$py" - "$name" "$pypath" <<'PY'
import json, os, sys
from jupyter_client.kernelspec import KernelSpecManager
spec_dir = KernelSpecManager().get_kernel_spec(sys.argv[1]).resource_dir
path = os.path.join(spec_dir, "kernel.json")
with open(path) as f:
    spec = json.load(f)
spec.setdefault("env", {})["PYTHONPATH"] = sys.argv[2]
with open(path, "w") as f:
    json.dump(spec, f, indent=1)
print("      kernelspec: " + path)
PY
}
