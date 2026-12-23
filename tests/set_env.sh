#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# set_env.sh - prepare and activate the Python environment used by the Nerlnet
# tests (src_py/requirements.txt, optionally torch).
#
# Meant to be SOURCED:  source tests/set_env.sh [--torch] ...
# It never exits the calling shell: failures return a non-zero status.
# Inside docker (RUNNING_IN_DOCKER set) packages go to the system python.
# Virtualenv: NERLNET_TEST_VENV_PATH, default <repo>/build/test/venv (per checkout,
# removed by ./NerlnetBuild.sh --clean). Torch defaults to the libtorch version
# of build/torch_env.sh so TorchScript files match the workers.
# -----------------------------------------------------------------------------

# Everything lives in a function so that sourcing leaves few variables behind
# and `return` works for both sourcing and execution.
nerl_test_set_env_main()
{
    local script_dir repo_root
    script_dir="$(cd -P "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
    repo_root="$(cd -P "$script_dir/.." && pwd)"

    local venv="${NERLNET_TEST_VENV_PATH:-$repo_root/build/test/venv}"
    local install_torch=false
    local torch_version="${NERLNET_TEST_TORCH_VERSION:-}"
    if [ -z "$torch_version" ] && [ -f "$repo_root/build/torch_env.sh" ]; then
        torch_version="$(sed -n 's/^export TORCH_VERSION="\{0,1\}\([^"]*\)"\{0,1\}$/\1/p' "$repo_root/build/torch_env.sh" | head -n 1)"
    fi
    torch_version="${torch_version:-2.5.1}"
    local torch_spec="" torch_index=""
    local prefix="[NERLNET-TEST][SET-ENV]"

    # Platform defaults: Linux uses CPU wheels; macOS uses the default wheels (MPS).
    case "$(uname -s)" in
        Darwin) torch_spec="torch==${torch_version}"; torch_index="" ;;
        *) torch_spec="torch==${torch_version}+cpu"; torch_index="https://download.pytorch.org/whl/cpu" ;;
    esac

    _p() { echo "$prefix $*"; }
    _e() { echo "$prefix error: $*" >&2; }

    while [ $# -gt 0 ]; do
        case "$1" in
            --torch) install_torch=true ;;
            --torch-version)
                [ -n "${2:-}" ] || { _e "missing value for --torch-version"; return 1; }
                case "$(uname -s)" in Darwin) torch_spec="torch==$2" ;; *) torch_spec="torch==$2+cpu" ;; esac
                install_torch=true; shift ;;
            --torch-spec)
                [ -n "${2:-}" ] || { _e "missing value for --torch-spec"; return 1; }
                torch_spec="$2"; install_torch=true; shift ;;
            --torch-index-url)
                [ -n "${2:-}" ] || { _e "missing value for --torch-index-url"; return 1; }
                torch_index="$2"; shift ;;
            --venv)
                [ -n "${2:-}" ] || { _e "missing value for --venv"; return 1; }
                venv="$2"; shift ;;
            -h|--help)
                cat <<EOF
Usage: source tests/set_env.sh [OPTIONS]

Creates (once) and activates the tests virtualenv, installs src_py/requirements.txt
when it changed, and optionally torch.

Options:
  --torch                Install PyTorch inside the virtualenv
  --torch-version VER    Torch version (Linux: VER+cpu wheels; implies --torch)
  --torch-spec SPEC      Full pip spec, e.g. "torch==2.5.1" (implies --torch)
  --torch-index-url URL  pip index for torch (Linux default: CPU wheels; macOS: PyPI)
  --venv DIR             Virtualenv location (default: $venv; or NERLNET_TEST_VENV_PATH)
  -h, --help             Show this help
EOF
                return 0 ;;
            *) _e "unknown argument: $1 (see --help)"; return 1 ;;
        esac
        shift
    done

    local py
    py="$(command -v python3 2>/dev/null)" || {
        _e "python3 not found"
        case "$(uname -s)" in Darwin) _e "install it with: brew install python" ;; *) _e "install it with: sudo apt-get install python3 python3-venv python3-pip" ;; esac
        return 1
    }
    command -v unzip >/dev/null 2>&1 || _p "warning: 'unzip' not found (some dataset downloads need it)"

    if [ -z "${RUNNING_IN_DOCKER:-}" ]; then
        if [ -x "$venv/bin/python" ] && "$venv/bin/python" -c 'import sys' >/dev/null 2>&1; then
            _p "reusing virtualenv $venv"
        else
            # Only ever delete a (broken) virtualenv - never a mistyped --venv
            # directory with other content (a venv always has pyvenv.cfg).
            if [ -d "$venv" ] && [ ! -f "$venv/pyvenv.cfg" ] && [ -n "$(ls -A "$venv" 2>/dev/null)" ]; then
                _e "$venv exists and is not a Python virtualenv (no pyvenv.cfg) - refusing to delete it"
                _e "pass a new or empty directory with --venv (or NERLNET_TEST_VENV_PATH)"
                return 1
            fi
            _p "creating virtualenv $venv"
            rm -rf "$venv"
            mkdir -p "$(dirname "$venv")"
            if ! "$py" -m venv "$venv" 2>/dev/null; then
                if command -v virtualenv >/dev/null 2>&1; then
                    virtualenv -p "$py" "$venv" || { _e "virtualenv failed"; return 1; }
                else
                    _e "could not create a virtualenv (install python3-venv: sudo apt-get install python3-venv)"
                    return 1
                fi
            fi
        fi
        # shellcheck disable=SC1091
        if [ -f "$venv/bin/activate" ]; then
            . "$venv/bin/activate" || { _e "cannot activate $venv"; return 1; }
        else
            # venvs created without activation scripts: the equivalent of activate
            VIRTUAL_ENV="$(cd -P "$venv" && pwd)"; export VIRTUAL_ENV
            case ":$PATH:" in *":$VIRTUAL_ENV/bin:"*) ;; *) PATH="$VIRTUAL_ENV/bin:$PATH"; export PATH ;; esac
            hash -r 2>/dev/null || true
        fi
        _p "virtualenv active: $VIRTUAL_ENV"
    else
        _p "running in docker: using the system python ($py)"
    fi

    # Install requirements only when they changed (hash stamp).
    local req="$repo_root/src_py/requirements.txt" stamp want have=""
    local extra_index=""
    case "$(uname -s)" in Darwin) ;; *) extra_index="--extra-index-url https://download.pytorch.org/whl/cpu" ;; esac
    stamp="${VIRTUAL_ENV:-$repo_root/build}/.nerlnet-test-requirements.sha256"
    want="$( { cat "$req"; python3 -c 'import sys;print(sys.version)'; } | python3 -c 'import hashlib,sys;print(hashlib.sha256(sys.stdin.buffer.read()).hexdigest())')"
    [ -f "$stamp" ] && have="$(cat "$stamp")"
    if [ "$want" = "$have" ]; then
        _p "requirements unchanged - skipping pip install"
    else
        _p "installing $req (quiet)"
        # shellcheck disable=SC2086
        if ! python3 -m pip install -q $extra_index -r "$req"; then
            _e "pip install -r $req failed"
            return 1
        fi
        mkdir -p "$(dirname "$stamp")" && echo "$want" > "$stamp"
    fi

    if [ "$install_torch" = true ]; then
        _p "installing PyTorch ($torch_spec${torch_index:+ from $torch_index})"
        if [ -n "$torch_index" ]; then
            python3 -m pip install -q "$torch_spec" --index-url "$torch_index" || { _e "torch installation failed"; return 1; }
        else
            python3 -m pip install -q "$torch_spec" || { _e "torch installation failed"; return 1; }
        fi
    fi
    return 0
}

nerl_test_set_env_main "$@"
_nerl_set_env_rc=$?
unset -f nerl_test_set_env_main _p _e 2>/dev/null
# `return` when sourced, `exit` when executed directly.
# shellcheck disable=SC2317
return "$_nerl_set_env_rc" 2>/dev/null || exit "$_nerl_set_env_rc"
