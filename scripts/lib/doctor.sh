# shellcheck shell=bash
# -----------------------------------------------------------------------------
# doctor.sh - check a Nerlnet installation and this checkout: every finding is
# PASS, INFO, WARN or FAIL and comes with the command that fixes it.
# Part of the Nerlnet script helpers; sourced by scripts/lib/nerlnet_common.sh.
# bash 3.2 compatible (macOS /bin/bash). Never needs root, never changes anything.
#
# Contract:
#   nerl_doctor [--deep] [--json]
#     --deep  also compile/run the libtorch and ONNX Runtime self-tests and load
#             a NIF in a real Erlang VM
#     --json  machine readable output (NerlWorld):
#             {"schema":1,"tool":"nerlnet-doctor","version":"..","home":"..",
#              "deep":false,"summary":{"pass":N,"info":N,"warn":N,"fail":N},
#              "checks":[{"id":"..","category":"..","title":"..","status":"pass|info|warn|fail",
#                         "detail":"..","fix":".."}]}
#   Returns 0 without FAIL findings, 3 when at least one check failed.
# -----------------------------------------------------------------------------

# Guard against double sourcing.
# shellcheck disable=SC2317
if [ -n "${NERLNET_DOCTOR_SH_LOADED:-}" ]; then
    return 0 2>/dev/null || true
fi
NERLNET_DOCTOR_SH_LOADED=1

NERL_DOC_IDS=(); NERL_DOC_CATS=(); NERL_DOC_TITLES=(); NERL_DOC_STATUS=(); NERL_DOC_DETAILS=(); NERL_DOC_FIXES=()
NERL_DOC_JSON=0
NERL_DOC_DEEP=0

# nerl__doc_add ID CATEGORY TITLE STATUS DETAIL [FIX]
nerl__doc_add()
{
    local i=${#NERL_DOC_IDS[@]}
    NERL_DOC_IDS[$i]="$1"; NERL_DOC_CATS[$i]="$2"; NERL_DOC_TITLES[$i]="$3"
    NERL_DOC_STATUS[$i]="$4"; NERL_DOC_DETAILS[$i]="$5"; NERL_DOC_FIXES[$i]="${6:-}"
    [ "$NERL_DOC_JSON" = 1 ] || nerl__doc_print "$i"
}

nerl__doc_print()
{
    local i="$1" tag
    case "${NERL_DOC_STATUS[$i]}" in
        pass) tag="${C_GREEN}PASS$C_RESET" ;;
        info) tag="${C_DIM}INFO$C_RESET" ;;
        warn) tag="${C_YELLOW}WARN$C_RESET" ;;
        *) tag="$C_RED${C_BOLD}FAIL$C_RESET" ;;
    esac
    printf '  %s  %s%-9s%s %s\n' "$tag" "$C_DIM" "${NERL_DOC_CATS[$i]}" "$C_RESET" "${NERL_DOC_TITLES[$i]}"
    [ -z "${NERL_DOC_DETAILS[$i]}" ] || printf '        %s\n' "${NERL_DOC_DETAILS[$i]}"
    [ -z "${NERL_DOC_FIXES[$i]}" ] || [ "${NERL_DOC_STATUS[$i]}" = pass ] || \
        printf '        %sfix:%s %s\n' "$C_CYAN" "$C_RESET" "${NERL_DOC_FIXES[$i]}"
}

# JSON string (quotes included).
nerl__json_str()
{
    local s="$1" nl tab cr
    nl='
'
    tab="$(printf '\t')"; cr="$(printf '\r')"
    s="${s//\\/\\\\}"
    s="${s//\"/\\\"}"
    s="${s//$tab/\\t}"
    s="${s//$cr/\\r}"
    s="${s//$nl/\\n}"
    s="$(printf '%s' "$s" | tr -d '\000-\010\013\014\016-\037')"
    printf '"%s"' "$s"
}

nerl__doc_json()
{
    local i=0 n=${#NERL_DOC_IDS[@]} pass=0 info=0 warn=0 fail=0 sep=""
    while [ "$i" -lt "$n" ]; do
        case "${NERL_DOC_STATUS[$i]}" in pass) pass=$((pass+1)) ;; info) info=$((info+1)) ;; warn) warn=$((warn+1)) ;; *) fail=$((fail+1)) ;; esac
        i=$((i + 1))
    done
    printf '{"schema":1,"tool":"nerlnet-doctor","version":%s,"home":%s,"deep":%s,' \
        "$(nerl__json_str "$(nerl_checkout_version 2>/dev/null || true)")" "$(nerl__json_str "$NERLNET_REPO")" \
        "$( [ "$NERL_DOC_DEEP" = 1 ] && echo true || echo false)"
    printf '"summary":{"pass":%d,"info":%d,"warn":%d,"fail":%d},"checks":[' "$pass" "$info" "$warn" "$fail"
    i=0
    while [ "$i" -lt "$n" ]; do
        printf '%s{"id":%s,"category":%s,"title":%s,"status":%s,"detail":%s,"fix":%s}' "$sep" \
            "$(nerl__json_str "${NERL_DOC_IDS[$i]}")" "$(nerl__json_str "${NERL_DOC_CATS[$i]}")" \
            "$(nerl__json_str "${NERL_DOC_TITLES[$i]}")" "$(nerl__json_str "${NERL_DOC_STATUS[$i]}")" \
            "$(nerl__json_str "${NERL_DOC_DETAILS[$i]}")" "$(nerl__json_str "${NERL_DOC_FIXES[$i]}")"
        sep=","
        i=$((i + 1))
    done
    printf ']}\n'
}

# Human readable size of a path (du -sh), or "?".
nerl__doc_size() { du -sh "$1" 2>/dev/null | awk '{print $1}'; }

# The installer command: the dispatcher when it is on PATH, else the script.
nerl__doc_cmd()
{
    if nerl_have nerlnet; then printf 'nerlnet %s' "$1"
    else
        case "$1" in
            install) printf './NerlnetInstall.sh' ;;
            install\ *) printf './NerlnetInstall.sh %s' "${1#install }" ;;
            *) printf './NerlnetInstall.sh %s' "$1" ;;
        esac
    fi
}

# Backends this checkout is configured for (build/nerlnet_build.conf, else the built NIFs).
nerl__doc_infra()
{
    local infra
    infra="$(nerl_read_build_conf NERLNET_INFRA 2>/dev/null || true)"
    if [ -z "$infra" ]; then
        case "$(nerl_built_backends)" in
            "torch onnx") infra=all ;;
            onnx) infra=onnx ;;
            *) infra=torch ;;
        esac
    fi
    printf '%s\n' "$infra"
}

nerl__doc_onnx_get()
{
    local envf="${NERLNET_ONNX_ENV_FILE:-$NERLNET_REPO/build/onnx_env.sh}"
    [ -f "$envf" ] || return 1
    ( unset ONNXRUNTIME_ROOT ONNXRUNTIME_VERSION ONNXRUNTIME_VARIANT ONNXRUNTIME_SOURCE
      # shellcheck disable=SC1090
      . "$envf" >/dev/null 2>&1
      eval "printf '%s' \"\${$1:-}\"" )
}

# ----------------------------------------------------------------------------
# Checks
# ----------------------------------------------------------------------------
nerl__doc_platform()
{
    local d
    d="$(nerl_os_pretty) ($NERL_ARCH)"
    case "$NERL_OS/$NERL_ARCH" in
        macos/arm64|macos/x86_64|linux/x86_64|linux/aarch64|linux/arm64)
            nerl__doc_add os System "Operating system" pass "$d" ;;
        linux/armv7l|linux/armv6l)
            nerl__doc_add os System "Operating system" warn "$d - 32-bit ARM: no prebuilt libtorch / ONNX Runtime" \
                "Use a 64-bit OS (e.g. Raspberry Pi OS 64-bit) or build the dependencies yourself" ;;
        *) nerl__doc_add os System "Operating system" warn "$d is not a tested platform" "" ;;
    esac
    if [ "$(id -u)" -eq 0 ] && ! nerl_in_docker; then
        nerl__doc_add root System "User" warn "running as root: Nerlnet installs and runs per user" "Run Nerlnet as a regular user"
    fi
}

nerl__doc_legacy()
{
    local found cmd
    found="$(nerl_detect_legacy_link 2>/dev/null || true)"
    if [ -z "$found" ]; then
        nerl__doc_add legacy_link Install "Legacy system link" pass "none (Nerlnet does not use a system-wide link)"
        return
    fi
    cmd="$(nerl_legacy_cleanup_cmd 2>/dev/null || true)"
    nerl__doc_add legacy_link Install "Legacy system link" warn \
        "leftovers of the old sudo install (no longer used): $(printf '%s\n' "$found" | cut -f 2 | tr '\n' ' ' | sed 's/ $//')" \
        "$(nerl__doc_cmd migrate)   (or by hand: $cmd)"
}

nerl__doc_install()
{
    local conf home ver cur prefix bindir w baked
    conf="$(nerl_install_conf_path)"
    prefix="$(nerl_prefix)"
    if [ ! -f "$conf" ]; then
        nerl__doc_add install_conf Install "Install registry" warn "$conf not found - running from the checkout only" "./NerlnetInstall.sh"
    else
        nerl__doc_add install_conf Install "Install registry" pass "$conf (prefix $prefix)"
        home="$(nerl_install_conf_get NERLNET_HOME 2>/dev/null || true)"
        if [ -z "$home" ] || [ ! -f "$home/NerlnetRun.sh" ]; then
            nerl__doc_add install_home Install "Registered checkout" fail "NERLNET_HOME=${home:-<unset>} is not a Nerlnet checkout (moved or deleted?)" \
                "Re-run ./NerlnetInstall.sh from the checkout you use"
        elif [ "$(nerl_realpath "$home")" != "$(nerl_realpath "$NERLNET_REPO")" ]; then
            nerl__doc_add install_home Install "Registered checkout" warn "the install points at $home, not at this checkout ($NERLNET_REPO)" \
                "Run ./NerlnetInstall.sh here to switch, or use $home"
        else
            nerl__doc_add install_home Install "Registered checkout" pass "$home"
        fi
        ver="$(nerl_install_conf_get NERLNET_VERSION 2>/dev/null || true)"
        cur="$(nerl_checkout_version 2>/dev/null || true)"
        if [ -n "$ver" ] && [ -n "$cur" ] && [ "$ver" != "$cur" ]; then
            nerl__doc_add install_version Install "Installed version" warn "install.conf says $ver, the checkout is $cur" "./NerlnetInstall.sh"
        elif [ -n "$cur" ]; then
            nerl__doc_add install_version Install "Installed version" pass "$cur"
        fi
    fi
    bindir="$prefix/bin"
    case ":$PATH:" in
        *":$bindir:"*) nerl__doc_add path Install "Commands on PATH" pass "$bindir" ;;
        *) if [ -e "$bindir/nerlnet" ]; then
               nerl__doc_add path Install "Commands on PATH" warn "$bindir is not on PATH (nerlnet, nerldesigner, nerlworld live there)" \
                   "$(nerl__doc_cmd "install --modify-path yes")   or: export PATH=\"$bindir:\$PATH\""
           else
               nerl__doc_add path Install "Commands on PATH" info "no wrappers in $bindir (scripts run from the checkout)" "./NerlnetInstall.sh"
           fi ;;
    esac
    for w in nerlnet nerldesigner nerlworld; do
        [ -f "$bindir/$w" ] || continue
        baked="$(sed -n "s/^[[:space:]]*\\(export[[:space:]]\\{1,\\}\\)\\{0,1\\}NERLNET_HOME=[\"']\\{0,1\\}\\([^\"']*\\)[\"']\\{0,1\\}.*\$/\\2/p" "$bindir/$w" | head -n 1)"
        case "$baked" in *'$'*) baked="" ;; esac
        if [ -n "$baked" ] && [ ! -f "$baked/NerlnetRun.sh" ]; then
            nerl__doc_add "wrapper_$w" Install "Wrapper $w" fail "$bindir/$w points at $baked, which is not a Nerlnet checkout" \
                "Re-run ./NerlnetInstall.sh from your checkout"
        elif [ ! -x "$bindir/$w" ]; then
            nerl__doc_add "wrapper_$w" Install "Wrapper $w" warn "$bindir/$w is not executable" "chmod +x $bindir/$w"
        else
            nerl__doc_add "wrapper_$w" Install "Wrapper $w" pass "$bindir/$w${baked:+ -> $baked}"
        fi
    done
}

nerl__doc_erlang()
{
    local otp root fix
    fix="$(nerl_pkg_hint erlang erlang)"
    if nerl_is_linux; then fix="$fix   (distro too old / no root: ./NerlnetInstall.sh --erlang-from-source)"; fi
    otp="$(nerl_erlang_otp 2>/dev/null || true)"
    if [ -z "$otp" ]; then
        nerl__doc_add otp Erlang "Erlang/OTP" fail "erl not found" "$fix"
    elif ! nerl_is_uint "$otp"; then
        nerl__doc_add otp Erlang "Erlang/OTP" warn "unrecognised OTP release '$otp'" "$fix"
    elif [ "$otp" -lt 25 ]; then
        nerl__doc_add otp Erlang "Erlang/OTP" fail "OTP $otp is too old (need >= 25, 28 recommended)" "$fix"
    elif [ "$otp" -lt 28 ]; then
        nerl__doc_add otp Erlang "Erlang/OTP" warn "OTP $otp works; 28 is recommended" "$fix"
    else
        nerl__doc_add otp Erlang "Erlang/OTP" pass "OTP $otp ($(command -v erl))"
    fi
    if [ -n "$otp" ]; then
        root="$(nerl_erlang_root 2>/dev/null || true)"
        if [ -n "$root" ] && ls "$root"/usr/include/erl_nif.h "$root"/erts-*/include/erl_nif.h >/dev/null 2>&1; then
            nerl__doc_add erl_nif Erlang "NIF headers" pass "erl_nif.h under $root"
        else
            nerl__doc_add erl_nif Erlang "NIF headers" fail "erl_nif.h not found under ${root:-<erlang root>}" "$(nerl_pkg_hint "erlang-dev" erlang)"
        fi
    fi
    if nerl_have rebar3; then
        nerl__doc_add rebar3 Erlang "rebar3" pass "$(command -v rebar3)"
    elif [ -x "$(nerl_prefix)/bin/rebar3" ]; then
        nerl__doc_add rebar3 Erlang "rebar3" warn "$(nerl_prefix)/bin/rebar3 exists but is not on PATH" "export PATH=\"$(nerl_prefix)/bin:\$PATH\""
    else
        nerl__doc_add rebar3 Erlang "rebar3" fail "rebar3 not found" "./NerlnetInstall.sh (bootstraps it into $(nerl_prefix)/bin)   or: $(nerl_pkg_hint rebar3 rebar3)"
    fi
}

nerl__doc_cxx_fix()
{
    if nerl_is_macos; then echo 'xcode-select --install'; else nerl_pkg_hint build-essential llvm "gcc-c++ make"; fi
}

nerl__doc_toolchain()
{
    local v cxx tmp
    v="$(nerl_cmake_version 2>/dev/null || true)"
    if [ -z "$v" ]; then
        nerl__doc_add cmake Build "CMake" fail "cmake not found" "$(nerl_pkg_hint cmake cmake)   (no root: ./NerlnetInstall.sh --cmake-binary)"
    elif ! nerl_version_ge "$v" 3.16.3; then
        nerl__doc_add cmake Build "CMake" fail "cmake $v is too old (need >= 3.16.3)" "./NerlnetInstall.sh --cmake-binary"
    else
        nerl__doc_add cmake Build "CMake" pass "$v"
    fi
    if ! cxx="$(nerl_cxx 2>/dev/null)"; then
        nerl__doc_add cxx Build "C++17 compiler" fail "no C++ compiler (c++, g++, clang++)" "$(nerl__doc_cxx_fix)"
        return
    fi
    tmp="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-doctor-cxx.XXXXXX")"
    printf '#include <optional>\n#include <string_view>\nint main(){std::optional<int> o{1}; std::string_view s{"x"}; return (*o == 1 && s.size() == 1) ? 0 : 1;}\n' > "$tmp/t.cpp"
    if "$cxx" -std=c++17 -o "$tmp/t" "$tmp/t.cpp" >/dev/null 2>&1; then
        nerl__doc_add cxx Build "C++17 compiler" pass "$(nerl_cxx_version 2>/dev/null || echo "$cxx")"
    else
        nerl__doc_add cxx Build "C++17 compiler" fail "$cxx cannot compile C++17" "$(nerl__doc_cxx_fix)"
    fi
    rm -rf "$tmp"
}

nerl__doc_torch()
{
    local infra="$1" root ver var src lib archs abi
    case "$infra" in torch|all) ;; *) nerl__doc_add libtorch Workers "libtorch" info "not configured (--infra $infra)" ""; return ;; esac
    if [ ! -f "$NERLNET_TORCH_ENV_FILE" ]; then
        nerl__doc_add libtorch Workers "libtorch" fail "build/torch_env.sh missing" "$(nerl__doc_cmd "install --infra $infra")"
        return
    fi
    root="$(nerl_torch_env_get TORCH_ROOT)"; ver="$(nerl_torch_env_get TORCH_VERSION)"
    var="$(nerl_torch_env_get TORCH_VARIANT)"; src="$(nerl_torch_env_get TORCH_SOURCE)"
    if [ -z "$root" ] || [ ! -f "$root/share/cmake/Torch/TorchConfig.cmake" ]; then
        nerl__doc_add libtorch Workers "libtorch" fail "TORCH_ROOT=${root:-<unset>} has no share/cmake/Torch/TorchConfig.cmake" \
            "$(nerl__doc_cmd "install --infra $infra")"
        return
    fi
    nerl__doc_add libtorch Workers "libtorch" pass "${ver:-?}${var:+ ($var)}${src:+, $src} at $root"
    if nerl_is_macos; then
        lib="$root/lib/libtorch_cpu.dylib"
        if [ -f "$lib" ] && nerl_have lipo; then
            archs="$(lipo -archs "$lib" 2>/dev/null || true)"
            case " $archs " in
                *" $NERL_ARCH "*) nerl__doc_add libtorch_arch Workers "libtorch architecture" pass "$archs" ;;
                *) nerl__doc_add libtorch_arch Workers "libtorch architecture" fail "libtorch is built for '$archs', this Mac is $NERL_ARCH" \
                       "$(nerl__doc_cmd "install --infra $infra --torch auto --force")" ;;
            esac
        fi
    elif nerl_is_linux; then
        abi="$(grep -ho '_GLIBCXX_USE_CXX11_ABI=[01]' "$root/share/cmake/Torch/TorchConfig.cmake" "$root/share/cmake/Caffe2/Caffe2Targets.cmake" 2>/dev/null | head -n 1 || true)"
        case "$abi" in
            *=0) nerl__doc_add libtorch_abi Workers "libtorch C++ ABI" warn "pre-cxx11 ABI build ($abi): the NIFs must be compiled with the same ABI" \
                     "$(nerl__doc_cmd "install --infra $infra --torch auto --force")" ;;
            *=1) nerl__doc_add libtorch_abi Workers "libtorch C++ ABI" pass "cxx11 ABI" ;;
        esac
    fi
}

nerl__doc_onnx()
{
    local infra="$1" root ver var prov
    case "$infra" in onnx|all) ;; *) nerl__doc_add onnxruntime Workers "ONNX Runtime" info "not configured (--infra $infra)" ""; return ;; esac
    if ! root="$(nerl__doc_onnx_get ONNXRUNTIME_ROOT)"; then
        nerl__doc_add onnxruntime Workers "ONNX Runtime" fail "build/onnx_env.sh missing" "$(nerl__doc_cmd "install --infra $infra")"
        return
    fi
    ver="$(nerl__doc_onnx_get ONNXRUNTIME_VERSION || true)"; var="$(nerl__doc_onnx_get ONNXRUNTIME_VARIANT || true)"
    if [ -z "$root" ] || [ ! -d "$root" ]; then
        nerl__doc_add onnxruntime Workers "ONNX Runtime" fail "ONNXRUNTIME_ROOT=${root:-<unset>} does not exist" "$(nerl__doc_cmd "install --infra $infra")"
        return
    fi
    case "$var" in coreml) prov="CPU, CoreML" ;; cuda*) prov="CPU, CUDA" ;; "") prov="" ;; *) prov="CPU" ;; esac
    nerl__doc_add onnxruntime Workers "ONNX Runtime" pass "${ver:-?}${var:+ ($var)} at $root${prov:+; providers: $prov}"
}

# Dependencies of a shared library that cannot be resolved (one per line).
nerl__doc_missing_deps()
{
    local lib="$1" dir dep rp rpaths found
    dir="$(cd -P "$(dirname "$lib")" && pwd)"
    if nerl_is_macos; then
        nerl_have otool || return 0
        rpaths="$(otool -l "$lib" 2>/dev/null | awk '/LC_RPATH/ { getline; getline; print $2 }' | sed "s|@loader_path|$dir|g")"
        rpaths="$rpaths $(printf '%s' "${DYLD_FALLBACK_LIBRARY_PATH:-}:${DYLD_LIBRARY_PATH:-}" | tr ':' ' ')"
        otool -L "$lib" 2>/dev/null | tail -n +2 | awk '{print $1}' | while IFS= read -r dep; do
            case "$dep" in
                /usr/lib/*|/System/*) ;;   # dyld shared cache: not on disk
                @rpath/*)
                    found=0
                    for rp in $rpaths; do
                        if [ -e "$rp/${dep#@rpath/}" ]; then found=1; break; fi
                    done
                    [ "$found" = 1 ] || printf '%s\n' "$dep" ;;
                @loader_path/*) [ -e "$dir/${dep#@loader_path/}" ] || printf '%s\n' "$dep" ;;
                /*) [ -e "$dep" ] || printf '%s\n' "$dep" ;;
            esac
        done
    else
        nerl_have ldd || return 0
        ldd "$lib" 2>/dev/null | awk '/not found/ { print $1 }'
    fi
}

nerl__doc_nifs()
{
    local infra="$1" bd="$NERLNET_RELEASE_DIR" lib name missing need bdarg=""
    if [ "$bd" != "$NERLNET_REPO/build/release" ]; then bdarg=" --build-dir $bd"; fi
    if [ ! -d "$bd" ]; then
        nerl__doc_add nifs Build "Native libraries (NIFs)" fail "$bd does not exist" "./NerlnetBuild.sh --infra $infra$bdarg"
        return
    fi
    need="source_nif nerltensor_nif"
    case "$infra" in torch) need="$need nerlnet_torch" ;; onnx) need="$need nerlnet_onnx" ;; all) need="$need nerlnet_torch nerlnet_onnx" ;; esac
    missing=""
    for name in $need; do [ -f "$bd/lib$name.so" ] || missing="$missing lib$name.so"; done
    if [ -n "$missing" ]; then
        nerl__doc_add nifs Build "Native libraries (NIFs)" fail "missing in $bd:$missing" "./NerlnetBuild.sh --infra $infra$bdarg"
        return
    fi
    nerl__doc_add nifs Build "Native libraries (NIFs)" pass "$bd ($need)"
    for name in $need; do
        lib="$bd/lib$name.so"
        missing="$( (
            # shellcheck disable=SC1090
            [ ! -f "$NERLNET_TORCH_ENV_FILE" ] || . "$NERLNET_TORCH_ENV_FILE" >/dev/null 2>&1
            # shellcheck disable=SC1090
            [ ! -f "$NERLNET_REPO/build/onnx_env.sh" ] || . "$NERLNET_REPO/build/onnx_env.sh" >/dev/null 2>&1
            nerl__doc_missing_deps "$lib" ) | tr '\n' ' ' | sed 's/ $//')"
        if [ -n "$missing" ]; then
            nerl__doc_add "nif_deps_$name" Build "lib$name.so dependencies" fail "unresolved: $missing" \
                "Re-run ./NerlnetInstall.sh (dependency moved?), then ./NerlnetBuild.sh --rebuild$bdarg"
        fi
    done
}

nerl__doc_python()
{
    local venv py out ver tv lt
    if ! venv="$(nerl_pyenv_find_venv 2>/dev/null)"; then
        nerl__doc_add venv Python "Nerlnet virtualenv" warn "no virtualenv found (NERLNET_VENV_PATH, install.conf, $(nerl_libdir)/venv)" \
            "./NerlnetInstall.sh   (or ./NerlnetJupyterLaunch.sh --env-only)"
        return
    fi
    py="$venv/bin/python"
    if ! ver="$("$py" -c 'import platform;print(platform.python_version())' 2>/dev/null)"; then
        nerl__doc_add venv Python "Nerlnet virtualenv" fail "$venv is broken (its python does not run)" "./NerlnetInstall.sh --force"
        return
    fi
    out="$("$py" -c '
import importlib.util
print(" ".join(m for m in ("flask", "pandas", "requests") if importlib.util.find_spec(m) is None))' 2>/dev/null || echo "flask pandas requests")"
    if [ -n "$out" ]; then
        nerl__doc_add venv Python "Nerlnet virtualenv" fail "$venv (Python $ver) cannot import: $out" "./NerlnetInstall.sh   (installs src_py/requirements.txt)"
    else
        nerl__doc_add venv Python "Nerlnet virtualenv" pass "$venv (Python $ver)"
    fi
    tv="$("$py" -c 'import importlib.metadata as m;print(m.version("torch"))' 2>/dev/null || true)"
    lt="$(nerl_torch_env_get TORCH_VERSION 2>/dev/null || true)"
    if [ -n "$tv" ] && [ -n "$lt" ]; then
        if [ "${tv%%+*}" = "${lt%%+*}" ]; then
            nerl__doc_add venv_torch Python "torch in the venv" pass "$tv (matches libtorch $lt)"
        else
            nerl__doc_add venv_torch Python "torch in the venv" warn "torch $tv in the venv, libtorch $lt for the workers (TorchScript files may not load)" \
                "./NerlnetInstall.sh --extras torch --force"
        fi
    fi
}

nerl__doc_apps()
{
    local cargo b inst tgt title
    if cargo="$(nerl_find_cargo 2>/dev/null)"; then
        nerl__doc_add cargo Apps "Rust toolchain" pass "$cargo"
    else
        nerl__doc_add cargo Apps "Rust toolchain" info "cargo not found (only needed to build NerlDesigner / NerlWorld)" \
            "curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh"
    fi
    for b in nerldesigner nerlworld; do
        case "$b" in nerldesigner) title=NerlDesigner ;; *) title=NerlWorld ;; esac
        inst="$(nerl_libdir)/apps/$b"; tgt="$NERLNET_RUST_WS/target/release/$b"
        if [ -x "$inst" ]; then nerl__doc_add "app_$b" Apps "$title" pass "$inst"
        elif [ -x "$tgt" ]; then nerl__doc_add "app_$b" Apps "$title" info "built at $tgt (not installed)" "./NerlnetInstall.sh --apps"
        else nerl__doc_add "app_$b" Apps "$title" info "not built (./$title.sh builds it on first use)" "./NerlnetInstall.sh --apps"
        fi
    done
}

nerl__doc_runtime()
{
    local port="${NERLNET_INIT_PORT:-8484}" owner root mode
    if nerl_port_in_use "$port"; then
        owner="$(nerl_port_owner "$port" 2>/dev/null || true)"
        case "$owner" in
            beam*) nerl__doc_add port Runtime "Port $port" info "in use by $owner (Nerlnet is running?)" "./NerlnetRun.sh daemon status" ;;
            *) nerl__doc_add port Runtime "Port $port" warn "in use by ${owner:-another process} - the Nerlnet initiator cannot start" \
                   "Stop the process holding port $port (lsof -nP -iTCP:$port -sTCP:LISTEN)" ;;
        esac
    else
        nerl__doc_add port Runtime "Port $port" pass "free"
    fi
    root="$(nerl_runtime_dir)"
    if [ -L "$root" ]; then
        nerl__doc_add runtime_dir Runtime "Runtime directory" fail "$root is a symlink" "rm \"$root\"   (or set NERLNET_RUNTIME_DIR to a private directory)"
    elif [ ! -e "$root" ]; then
        nerl__doc_add runtime_dir Runtime "Runtime directory" pass "$root (created with mode 0700 on first run)"
    elif [ "$(nerl__stat_owner "$root")" != "$(id -u)" ]; then
        nerl__doc_add runtime_dir Runtime "Runtime directory" fail "$root is owned by uid $(nerl__stat_owner "$root"), not you" \
            "export NERLNET_RUNTIME_DIR=<a directory you own>"
    else
        mode="$(nerl__stat_mode "$root")"
        case "$mode" in
            700|0700) nerl__doc_add runtime_dir Runtime "Runtime directory" pass "$root (mode 0700)" ;;
            *) if nerl__mode_group_other_writable "$mode"; then
                   nerl__doc_add runtime_dir Runtime "Runtime directory" fail "$root has mode $mode (writable by others)" "chmod 700 \"$root\""
               else
                   nerl__doc_add runtime_dir Runtime "Runtime directory" warn "$root has mode $mode (expected 0700)" "chmod 700 \"$root\""
               fi ;;
        esac
    fi
}

# Same directory? (both must exist)
nerl__doc_same_dir() { [ -d "$1" ] && [ -d "$2" ] && [ "$(nerl_realpath "$1")" = "$(nerl_realpath "$2")" ]; }

nerl__doc_disk()
{
    local libdir cur d kind stale="" f rm_cmd=""
    libdir="$(nerl_libdir)"
    for kind in libtorch onnxruntime; do
        [ -d "$libdir/$kind" ] || continue
        if [ "$kind" = libtorch ]; then cur="$(nerl_torch_env_get TORCH_ROOT 2>/dev/null || true)"
        else cur="$(nerl__doc_onnx_get ONNXRUNTIME_ROOT 2>/dev/null || true)"; fi
        for d in "$libdir/$kind"/*/; do
            [ -d "$d" ] || continue
            d="${d%/}"
            if [ -n "$cur" ] && nerl__doc_same_dir "$d" "$cur"; then continue; fi
            nerl__doc_add "unused_${kind}_$(basename "$d")" Disk "Unused $kind $(basename "$d")" info "$d ($(nerl__doc_size "$d"))" \
                "$(nerl__doc_cmd "prune --unused-deps")"
        done
    done
    for d in "$(nerl_cache_dir)/downloads" "$libdir/.downloads"; do
        if [ -d "$d" ] && [ -n "$(ls -A "$d" 2>/dev/null)" ]; then
            nerl__doc_add "downloads_$(basename "$(dirname "$d")")" Disk "Downloaded archives" info "$d ($(nerl__doc_size "$d"))" \
                "$(nerl__doc_cmd "prune --unused-deps")   (or delete the directory)"
        fi
    done
    if [ -d "$NERLNET_RUST_WS/target" ]; then
        nerl__doc_add rust_target Disk "Rust build cache" info "$NERLNET_RUST_WS/target ($(nerl__doc_size "$NERLNET_RUST_WS/target"))" \
            "$(nerl__doc_cmd "prune --rust-target")"
    fi
    for d in "$NERLNET_RELEASE_DIR" "$NERLNET_REPO/build/release"; do
        for f in libnerlnet_onn.so libnerlnet_opennn.so libopennn.so; do
            if [ -f "$d/$f" ]; then
                case " $stale " in *" $d/$f "*) ;; *) stale="$stale $d/$f" ;; esac
            fi
        done
    done
    if [ -n "$stale" ]; then
        for f in $stale; do rm_cmd="$rm_cmd $f"; done
        nerl__doc_add stale_libs Disk "Stale libraries" info "left over from removed backends:$stale" "rm -f$rm_cmd"
    fi
}

# --deep: self-tests and a real NIF load.
nerl__doc_deep()
{
    local infra="$1" out rc tmp bridge
    case "$infra" in
        torch|all)
            if [ -f "$NERLNET_TORCH_ENV_FILE" ]; then
                rc=0
                out="$( (
                    # shellcheck disable=SC1090
                    . "$NERLNET_TORCH_ENV_FILE" >/dev/null 2>&1
                    NERLNET_DRY_RUN=0 nerl_torch_selftest "$TORCH_ROOT" "$TORCH_CMAKE_PREFIX" "${TORCH_CXX_FLAGS:-}" ) 2>&1)" || rc=$?
                if [ "$rc" -eq 0 ] && printf '%s' "$out" | grep -q 'matmul_check=ok'; then
                    nerl__doc_add torch_selftest Deep "libtorch self-test" pass "$(printf '%s' "$out" | grep -oE '(libtorch_version|cuda_available|mps_available)=[^ ]*' | tr '\n' ' ' | sed 's/ $//')"
                else
                    nerl__doc_add torch_selftest Deep "libtorch self-test" fail "$(printf '%s' "$out" | tail -n 3 | tr '\n' ' ')" "$(nerl__doc_cmd "install --infra $infra --force")"
                fi
            fi ;;
    esac
    case "$infra" in
        onnx|all)
            if [ -f "$NERLNET_REPO/build/onnx_env.sh" ]; then
                # shellcheck source=scripts/lib/onnx.sh
                type nerl_onnx_selftest >/dev/null 2>&1 || . "$NERLNET_SCRIPTS_LIB_DIR/onnx.sh"
                rc=0
                out="$( (
                    # shellcheck disable=SC1091
                    . "$NERLNET_REPO/build/onnx_env.sh" >/dev/null 2>&1
                    NERLNET_DRY_RUN=0 nerl_onnx_selftest "$ONNXRUNTIME_ROOT" ) 2>&1)" || rc=$?
                if [ "$rc" -eq 0 ] && printf '%s' "$out" | grep -q 'onnxruntime_version='; then
                    nerl__doc_add onnx_selftest Deep "ONNX Runtime self-test" pass "$(printf '%s' "$out" | grep -oE '(onnxruntime_version|providers|training_api)=.*' | tr '\n' ' ' | tr -s ' ' | sed 's/ $//')"
                else
                    nerl__doc_add onnx_selftest Deep "ONNX Runtime self-test" fail "$(printf '%s' "$out" | tail -n 3 | tr '\n' ' ')" "$(nerl__doc_cmd "install --infra $infra --force")"
                fi
            fi ;;
    esac
    # Load nerlTensorNIF (needs no worker backend) in a real VM.
    if ! nerl_have erlc || [ ! -f "$NERLNET_RELEASE_DIR/libnerltensor_nif.so" ]; then
        nerl__doc_add nif_load Deep "NIF load in Erlang" info "skipped (erlc or libnerltensor_nif.so missing)" ""
        return
    fi
    bridge="$NERLNET_REPO/src_erl/NerlnetApp/src/Bridge"
    tmp="$(mktemp -d "${TMPDIR:-/tmp}/nerlnet-doctor-nif.XXXXXX")"
    rc=0
    out="$(erlc -I "$bridge" -I "$NERLNET_REPO/src_erl/NerlnetApp/src" -o "$tmp" "$bridge/nerlTensorNIF.erl" 2>&1)" || rc=$?
    if [ "$rc" -eq 0 ]; then
        out="$(NERLNET_HOME="$NERLNET_REPO" NERLNET_PATH="$NERLNET_REPO" NERLNET_BUILD_DIR="$NERLNET_RELEASE_DIR" \
            erl -noshell -pa "$tmp" -eval 'case code:ensure_loaded(nerlTensorNIF) of {module, _} -> io:format("loaded ~p~n", [nerlTensorNIF:is_loaded()]), halt(0); E -> io:format("~p~n", [E]), halt(1) end.' 2>&1)" || rc=$?
    fi
    rm -rf "$tmp"
    if [ "$rc" -eq 0 ] && printf '%s' "$out" | grep -q 'loaded true'; then
        nerl__doc_add nif_load Deep "NIF load in Erlang" pass "nerlTensorNIF loaded from $NERLNET_RELEASE_DIR"
    else
        nerl__doc_add nif_load Deep "NIF load in Erlang" fail "$(printf '%s' "$out" | tail -n 3 | tr '\n' ' ')" "./NerlnetBuild.sh --rebuild"
    fi
}

# nerl_doctor [--deep] [--json]
nerl_doctor()
{
    local a infra i fails=0 warns=0
    NERL_DOC_IDS=(); NERL_DOC_CATS=(); NERL_DOC_TITLES=(); NERL_DOC_STATUS=(); NERL_DOC_DETAILS=(); NERL_DOC_FIXES=()
    NERL_DOC_JSON=0; NERL_DOC_DEEP=0
    for a in "$@"; do
        case "$a" in
            --deep) NERL_DOC_DEEP=1 ;;
            --json) NERL_DOC_JSON=1 ;;
            *) nerl_error "doctor: unknown option '$a' (use --deep, --json)"; return 2 ;;
        esac
    done
    infra="$(nerl__doc_infra)"
    if [ "$NERL_DOC_JSON" != 1 ]; then
        nerl_banner "Nerlnet doctor"
        nerl_kv "Checkout" "$NERLNET_REPO ($(nerl_checkout_version 2>/dev/null || echo '?'))"
        nerl_kv "Backends" "$infra"
        nerl_kv "Build dir" "$NERLNET_RELEASE_DIR"
        printf '\n'
    fi
    nerl__doc_platform
    nerl__doc_legacy
    nerl__doc_install
    nerl__doc_erlang
    nerl__doc_toolchain
    nerl__doc_torch "$infra"
    nerl__doc_onnx "$infra"
    nerl__doc_nifs "$infra"
    nerl__doc_python
    nerl__doc_apps
    nerl__doc_runtime
    nerl__doc_disk
    if [ "$NERL_DOC_DEEP" = 1 ]; then nerl__doc_deep "$infra"; fi

    i=0
    while [ "$i" -lt ${#NERL_DOC_IDS[@]} ]; do
        case "${NERL_DOC_STATUS[$i]}" in fail) fails=$((fails + 1)) ;; warn) warns=$((warns + 1)) ;; esac
        i=$((i + 1))
    done
    if [ "$NERL_DOC_JSON" = 1 ]; then
        nerl__doc_json
    else
        printf '\n'
        if [ "$fails" -gt 0 ]; then nerl_error "$fails problem(s), $warns warning(s) - run the fix commands above"
        elif [ "$warns" -gt 0 ]; then nerl_ok "no problems ($warns warning(s))"
        else nerl_ok "everything looks good"; fi
    fi
    [ "$fails" -eq 0 ] || return 3
    return 0
}
