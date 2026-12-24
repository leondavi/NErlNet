#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetInstallTest.sh - offline tests of the installer: the build subcommand
# (NerlnetBuild.sh is gone), hardware detection and the backend recommendation
# table (fake uname / os-release / nvidia-smi / ldconfig / board files), the
# Debian/Ubuntu sudo consent (fake sudo: never called without a terminal and a
# "yes"), the guided menu through a pseudo-terminal, dry-run writes nothing, and
# the one-line bootstrapper install.sh against a local stub repository (clone,
# update without clobbering local changes, piped stdin + /dev/tty, refusals).
# No network, no root; everything runs with a temporary HOME.
# -----------------------------------------------------------------------------

_nerl_src="${BASH_SOURCE[0]}"
while [ -L "$_nerl_src" ]; do
    _nerl_dir="$(cd -P "$(dirname "$_nerl_src")" && pwd)"
    _nerl_src="$(readlink "$_nerl_src")"
    case "$_nerl_src" in /*) ;; *) _nerl_src="$_nerl_dir/$_nerl_src" ;; esac
done
NERLNET_REPO="$(cd -P "$(dirname "$_nerl_src")/.." && pwd)"
# shellcheck disable=SC2034  # read by the logging helpers
NERLNET_COMPONENT="NERLNET-INSTALL-TEST"
# shellcheck source=scripts/lib/nerlnet_common.sh
. "$NERLNET_REPO/scripts/lib/nerlnet_common.sh"
# shellcheck source=scripts/lib/testing.sh
. "$NERLNET_REPO/scripts/lib/testing.sh"

NoPty=0
while [ $# -gt 0 ]; do
    case "$1" in
        -h|--help)
            echo "Usage: ./tests/NerlnetInstallTest.sh [--no-pty] [-v] [--no-color]"
            echo "Offline tests of NerlnetInstall.sh (build, detection, recommendations, sudo consent) and install.sh."
            echo "  --no-pty   skip the cases that need a pseudo-terminal (script(1))"
            exit 0 ;;
        --no-pty) NoPty=1 ;;
        --build-dir|--build-dir=*) [ "$1" = --build-dir ] && shift ;;   # accepted for NerlnetAllTests.sh
        *) nerl_parse_common_flag "$1" || nerl_unknown_arg "$1" ;;
    esac
    shift
done

nerl_strict
nerl_banner "Installer tests"

nerl_test_work_dir
WORK="$NERL_TEST_WORK"
INST="$NERLNET_REPO/NerlnetInstall.sh"
BOOT="$NERLNET_REPO/install.sh"
mkdir -p "$WORK/home" "$WORK/bin" "$WORK/cwd" "$WORK/fake" "$WORK/prefix"
: > "$WORK/sudo.log"

# Fake sudo: records every call and succeeds (the tests check when it is called).
cat > "$WORK/bin/sudo" <<EOF
#!/bin/sh
echo "\$*" >> "$WORK/sudo.log"
exit 0
EOF
# Fake nvidia-smi driven by FAKE_GPU / FAKE_CUDA.
cat > "$WORK/fake/nvidia-smi" <<'EOF'
#!/bin/sh
case "$1" in
    --query-gpu=*) echo "${FAKE_GPU:-NVIDIA GeForce RTX 4090}, ${FAKE_DRIVER:-550.54.14}" ;;
    *) echo "| NVIDIA-SMI ${FAKE_DRIVER:-550.54.14}   Driver Version: ${FAKE_DRIVER:-550.54.14}   CUDA Version: ${FAKE_CUDA:-12.4}     |" ;;
esac
EOF
# Fake ldconfig -p listing the CUDA libraries in FAKE_LIBS.
cat > "$WORK/fake/ldconfig" <<'EOF'
#!/bin/sh
echo "42 libs found in cache"
for l in ${FAKE_LIBS:-}; do printf '\t%s (libc6,x86-64) => /usr/lib/x86_64-linux-gnu/%s\n' "$l" "$l"; done
EOF
chmod +x "$WORK/bin/sudo" "$WORK/fake/nvidia-smi" "$WORK/fake/ldconfig"
mkdir -p "$WORK/nogpu"     # PATH entry without nvidia-smi / ldconfig

osrel() # osrel FILE ID VERSION_ID [ID_LIKE] [PRETTY]
{
    printf 'ID=%s\nVERSION_ID="%s"\nID_LIKE="%s"\nPRETTY_NAME="%s"\n' "$2" "$3" "${4:-}" "${5:-$2 $3}" > "$1"
}
osrel "$WORK/os-ubuntu2404" ubuntu 24.04 debian "Ubuntu 24.04.1 LTS"
osrel "$WORK/os-ubuntu2204" ubuntu 22.04 debian "Ubuntu 22.04.4 LTS"
osrel "$WORK/os-debian11" debian 11 "" "Debian GNU/Linux 11 (bullseye)"
osrel "$WORK/os-debian12" debian 12 "" "Debian GNU/Linux 12 (bookworm)"
osrel "$WORK/os-fedora" fedora 41 "" "Fedora Linux 41"
mkdir -p "$WORK/sysfs-rpi/proc/device-tree" "$WORK/sysfs-jetson/etc"
printf 'Raspberry Pi 5 Model B Rev 1.0\000' > "$WORK/sysfs-rpi/proc/device-tree/model"
echo "# R36 (release), REVISION: 4.0, GCID: 37537400, BOARD: generic, EABI: aarch64" > "$WORK/sysfs-jetson/etc/nv_tegra_release"

PASSED=0; FAILED=0; OUT=""
BASE_PATH="$WORK/bin:$PATH"

# isolated ENV... -- command: runs with the temporary HOME, prefix and the fake sudo.
iso()
{
    env -u NERLNET_TORCH_VERSION -u NERLNET_ONNX_VERSION -u NERLNET_ASSUME_YES -u NERLNET_BUILD_DIR \
        -u TORCH_ROOT -u Torch_DIR -u ONNXRUNTIME_ROOT -u VIRTUAL_ENV -u NERLNET_DRY_RUN -u SUDO_USER \
        HOME="$WORK/home" XDG_CONFIG_HOME="$WORK/home/.config" XDG_STATE_HOME="$WORK/home/.local/state" \
        XDG_CACHE_HOME="$WORK/home/.cache" XDG_DATA_HOME="$WORK/home/.local/share" \
        NERLNET_PREFIX="$WORK/prefix" NERLNET_USER_DIR="$WORK/home/.nerlnet" NERLNET_RUNTIME_DIR="$WORK/run" \
        NERLNET_HW_IGNORE_CONFIGURED=1 NERLNET_HW_NO_BREW=1 NO_COLOR=1 PATH="$BASE_PATH" "$@"
}

# check NAME EXPECT(ok|fail|N) PATTERN -- command...   (EXPECT N: that exit code)
check()
{
    local name="$1" expect="$2" pattern="$3" rc=0 ok=1
    shift 4
    OUT="$( trap - ERR; cd "$WORK/cwd" && "$@" 2>&1 )" || rc=$?
    case "$expect" in
        ok) [ "$rc" -eq 0 ] || ok=0 ;;
        fail) [ "$rc" -ne 0 ] || ok=0 ;;
        *) [ "$rc" -eq "$expect" ] || ok=0 ;;
    esac
    if [ "$ok" = 1 ] && [ -n "$pattern" ] && ! grep -qE -- "$pattern" <<<"$OUT"; then ok=0; fi
    if [ "$ok" = 1 ]; then nerl_ok "$name"; PASSED=$((PASSED + 1))
    else
        nerl_error "$name (exit $rc, expected $expect${pattern:+, output matching /$pattern/})"
        printf '%s\n' "$OUT" | tail -n 20 | sed 's/^/      | /' >&2
        FAILED=$((FAILED + 1))
    fi
}

# expect_out NAME PATTERN - another assertion on the last OUT.
expect_out()
{
    if grep -qE -- "$2" <<<"$OUT"; then nerl_ok "$1"; PASSED=$((PASSED + 1))
    else nerl_error "$1 (output does not match /$2/)"; printf '%s\n' "$OUT" | tail -n 15 | sed 's/^/      | /' >&2; FAILED=$((FAILED + 1)); fi
}
expect_true() # expect_true NAME CMD...
{
    local name="$1"; shift
    if ( trap - ERR; "$@" ) >/dev/null 2>&1; then nerl_ok "$name"; PASSED=$((PASSED + 1))
    else nerl_error "$name"; FAILED=$((FAILED + 1)); fi
}

# Run a command string in a pseudo-terminal, typing LINES (one per second).
PTY_OK=0
if [ "$NoPty" = 0 ] && nerl_have script; then PTY_OK=1; fi
pty_run() # pty_run "line1\nline2" COMMAND_STRING
{
    local input="$1" pcmd="$2"
    feed() { local l; sleep 2; printf '%b' "$input" | while IFS= read -r l; do printf '%s\n' "$l"; sleep 1; done; sleep 4; }
    if grep -qi util-linux <<<"$(script --version 2>&1 || true)"; then
        feed | script -qec "$pcmd" /dev/null
    else
        feed | script -q /dev/null /bin/bash -c "$pcmd"
    fi
}

# ----------------------------------------------------------------------------
nerl_step "Scripts: syntax, unified build command"
expect_true "NerlnetBuild.sh is gone (unified into NerlnetInstall.sh build)" test ! -e "$NERLNET_REPO/NerlnetBuild.sh"
for f in "$INST" "$BOOT" "$NERLNET_REPO/bin/nerlnet" "$NERLNET_REPO"/scripts/lib/*.sh; do
    expect_true "bash -n $(basename "$f")" /bin/bash -n "$f"
done
if nerl_have shellcheck; then
    check "shellcheck: installer, bootstrapper, build and detection libraries, this test" ok "" -- \
        /bin/bash -c "cd '$NERLNET_REPO' && shellcheck -x NerlnetInstall.sh install.sh bin/nerlnet scripts/lib/build.sh \
            scripts/lib/hwdetect.sh scripts/lib/sysdeps.sh scripts/lib/platform.sh tests/NerlnetInstallTest.sh"
fi
check "install --help lists the build command and the one-liner" ok "build \[OPTIONS\].*Build the native libraries" -- iso /bin/bash "$INST" --help
expect_out "help shows the one-line installer" "curl -fsSL https://leondavi.github.io/NErlNet/install.sh \| bash"
check "NerlnetInstall.sh build --help" ok "Usage: nerlnet build" -- iso /bin/bash "$INST" build --help
check "nerlnet build --help (dispatcher)" ok "Usage: nerlnet build" -- iso "$NERLNET_REPO/bin/nerlnet" build --help
check "build keeps its own flags (-c is clean, not the old installer flag)" ok "Clean build artefacts" -- \
    iso /bin/bash "$INST" build -c --dry-run --yes --build-dir "$WORK/bd"
check "unknown build option is an error" 1 "unknown build option" -- iso /bin/bash "$INST" build --bogus
check "invalid build --infra" 1 "invalid worker backend" -- iso /bin/bash "$INST" build --infra nope --dry-run
nerl_step_done ok

# ----------------------------------------------------------------------------
nerl_step "Hardware detection and recommendations"
det() { iso env PATH="$1:$BASE_PATH" "${@:2}" /bin/bash "$INST" --print-detection; }
check "macOS arm64: libtorch MPS + ONNX Runtime CoreML" ok "REC_INFRA=all" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Darwin NERLNET_UNAME_M=arm64 NERLNET_MACOS_VERSION=14.5
expect_out "  libtorch 2.5.1 mps" "REC_TORCH_VARIANT=mps"
expect_out "  ONNX Runtime 1.32.0 coreml" "REC_ONNX_VARIANT=coreml"
expect_out "  versions" "REC_TORCH_VERSION=2\.5\.1"
expect_out "  summary screen" "Apple Silicon"
check "macOS x86_64: libtorch 2.2.2 CPU + ONNX Runtime 1.23.2" ok "REC_TORCH_VERSION=2\.2\.2" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Darwin NERLNET_UNAME_M=x86_64 NERLNET_MACOS_VERSION=13.6
expect_out "  ONNX Runtime 1.23.2" "REC_ONNX_VERSION=1\.23\.2"
expect_out "  CPU builds" "REC_ONNX_VARIANT=cpu"
check "Linux x86_64 without GPU: CPU builds" ok "REC_TORCH_VARIANT=cpu" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404"
expect_out "  both backends" "REC_INFRA=all"
expect_out "  Ubuntu detected" "HW_OS_ID=ubuntu"
check "NVIDIA driver CUDA 12.4 + cudart 12 + cuDNN 9: cu124 + ONNX Runtime cuda12" ok "REC_TORCH_VARIANT=cu124" -- \
    det "$WORK/fake" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" \
        FAKE_CUDA=12.4 FAKE_LIBS="libcudart.so.12 libcudnn.so.9"
expect_out "  ONNX Runtime CUDA 12" "REC_ONNX_VARIANT=cuda12"
expect_out "  GPU name and driver" "HW_GPU_NAME=NVIDIA GeForce RTX 4090"
expect_out "  driver version" "HW_GPU_DRIVER=550\.54\.14"
check "driver CUDA 12.2 without the CUDA runtime: cu121 + ONNX Runtime CPU (with a note)" ok "REC_TORCH_VARIANT=cu121" -- \
    det "$WORK/fake" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" FAKE_CUDA=12.2 FAKE_LIBS=""
expect_out "  ONNX Runtime CPU" "REC_ONNX_VARIANT=cpu"
expect_out "  explains the CUDA runtime requirement" "needs the CUDA 12 runtime and cuDNN 9"
check "driver CUDA 11.8: cu118" ok "REC_TORCH_VARIANT=cu118" -- \
    det "$WORK/fake" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" FAKE_CUDA=11.8
check "driver CUDA 11.4 (too old): CPU" ok "REC_TORCH_VARIANT=cpu" -- \
    det "$WORK/fake" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" FAKE_CUDA=11.4
expect_out "  suggests a driver update" "update the NVIDIA driver"
check "low disk (4 GB) with a GPU: the CUDA builds are replaced by CPU builds" ok "REC_TORCH_VARIANT=cpu" -- \
    det "$WORK/fake" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" FAKE_CUDA=12.4 \
        FAKE_LIBS="libcudart.so.12 libcudnn.so.9" NERLNET_HW_DISK_FREE_MB=4000
expect_out "  ONNX Runtime CPU too" "REC_ONNX_VARIANT=cpu"
check "very low disk (2 GB): ONNX Runtime only" ok "REC_INFRA=onnx" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" NERLNET_HW_DISK_FREE_MB=2000
check "1.5 GB RAM: ONNX Runtime only, one build job" ok "REC_INFRA=onnx" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" NERLNET_HW_MEM_MB=1500
expect_out "  one job" "REC_JOBS=1"
check "Raspberry Pi (aarch64): ONNX Runtime" ok "REC_INFRA=onnx" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=aarch64 NERLNET_OS_RELEASE="$WORK/os-debian12" NERLNET_SYSFS_ROOT="$WORK/sysfs-rpi"
expect_out "  board detected" "HW_RPI=Raspberry Pi 5"
expect_out "  explains libtorch on aarch64" "no official libtorch download"
check "Jetson (aarch64): ONNX Runtime + JetPack note" ok "REC_INFRA=onnx" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=aarch64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2204" NERLNET_SYSFS_ROOT="$WORK/sysfs-jetson"
expect_out "  Jetson detected" "HW_JETSON=R36"
expect_out "  JetPack PyTorch note" "JetPack"
check "armv7l: nothing prebuilt" ok "REC_INFRA=$" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=armv7l NERLNET_OS_RELEASE="$WORK/os-debian12"
check "Fedora: best effort" ok "HW_OS_SUPPORT=best-effort" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-fedora"
check "Debian 11: best effort" ok "HW_OS_SUPPORT=best-effort" -- \
    det "$WORK/nogpu" NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-debian11"
too_old() { iso env NERLNET_UNAME_S=Linux NERLNET_OS_RELEASE="$1" /bin/bash -c ". '$NERLNET_REPO/scripts/lib/nerlnet_common.sh'; nerl_distro_erlang_too_old"; }
check "the Erlang of Ubuntu 22.04 is too old" ok "" -- too_old "$WORK/os-ubuntu2204"
check "the Erlang of Debian 11 is too old" ok "" -- too_old "$WORK/os-debian11"
check "the Erlang of Ubuntu 24.04 is recent enough" fail "" -- too_old "$WORK/os-ubuntu2404"
check "the Erlang of Debian 12 is recent enough" fail "" -- too_old "$WORK/os-debian12"
nerl_step_done ok

# ----------------------------------------------------------------------------
nerl_step "System packages: sudo only with a terminal and a yes"
: > "$WORK/sudo.log"
check "Ubuntu, packages missing, no terminal: prints the command, exit 2" 2 "sudo apt-get update && sudo env DEBIAN_FRONTEND=noninteractive apt-get install" -- \
    iso env NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" NERLNET_SYSDEPS_ALL=1 \
        /bin/bash "$INST" install --infra onnx --no-apps --no-python --modify-path no --yes </dev/null
expect_true "  sudo was not called" test ! -s "$WORK/sudo.log"
check "--system-deps install without a terminal still never runs sudo (fails before writing)" 2 "the only step that needs root" -- \
    iso env NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" NERLNET_SYSDEPS_ALL=1 \
        /bin/bash "$INST" install --infra onnx --no-apps --no-python --modify-path no --system-deps install --yes </dev/null
expect_true "  sudo was not called" test ! -s "$WORK/sudo.log"
expect_true "  nothing was written into the prefix" test ! -e "$WORK/prefix/share/nerlnet"
check "--system-deps print: only the command on stdout" ok "^sudo apt-get update" -- \
    iso env NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" NERLNET_SYSDEPS_ALL=1 \
        /bin/bash -c "'$INST' install --system-deps print 2>/dev/null"
if [ "$PTY_OK" = 1 ]; then
    SYSDEPS_CMD="env HOME='$WORK/home' XDG_CACHE_HOME='$WORK/home/.cache' XDG_STATE_HOME='$WORK/home/.local/state' NERLNET_PREFIX='$WORK/prefix' NERLNET_USER_DIR='$WORK/home/.nerlnet' NERLNET_RUNTIME_DIR='$WORK/run' NERLNET_HW_IGNORE_CONFIGURED=1 NERLNET_HW_NO_BREW=1 NO_COLOR=1 PATH='$BASE_PATH' NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE='$WORK/os-ubuntu2404' NERLNET_SYSDEPS_ALL=1 /bin/bash '$INST' install --infra onnx --no-apps --no-python --modify-path no"
    : > "$WORK/sudo.log"
    check "terminal, answer n: shows the command, does not run sudo" 2 "Install the missing packages with sudo apt-get\?" -- \
        pty_run 'n\n' "$SYSDEPS_CMD"
    expect_true "  sudo was not called" test ! -s "$WORK/sudo.log"
    : > "$WORK/sudo.log"
    check "terminal, answer y: runs sudo apt-get update + install, then re-checks" 2 "still missing" -- \
        pty_run 'y\n' "$SYSDEPS_CMD"
    expect_true "  sudo apt-get update was run" grep -q "^apt-get update$" "$WORK/sudo.log"
    expect_true "  sudo apt-get install was run" grep -q "apt-get install -y --no-install-recommends .*build-essential" "$WORK/sudo.log"
    expect_true "  nothing else went through sudo" test "$(wc -l < "$WORK/sudo.log" | tr -d ' ')" -eq 2
else
    nerl_note "no script(1) / --no-pty: terminal consent cases skipped"
fi
: > "$WORK/sudo.log"
nerl_step_done ok

# ----------------------------------------------------------------------------
nerl_step "Guided setup and dry-run"
FAKE_ORT="$WORK/ort"
mkdir -p "$FAKE_ORT/include" "$FAKE_ORT/lib"
: > "$FAKE_ORT/include/onnxruntime_cxx_api.h"; : > "$FAKE_ORT/lib/libonnxruntime.so"; echo 1.32.0 > "$FAKE_ORT/VERSION_NUMBER"
touch "$WORK/marker"; sleep 1
check "dry-run install (adopted ONNX Runtime) succeeds" ok "Dry run finished - nothing was changed" -- \
    iso /bin/bash "$INST" install --infra onnx --onnx-root "$FAKE_ORT" --onnx-no-selftest --no-apps --no-python \
        --system-deps skip --modify-path no --dry-run --yes --build-dir "$WORK/bd-dry"
expect_out "  the plan shows the build through the unified command" "Build +nerlnet build --infra onnx"
expect_out "  build step runs NerlnetInstall.sh build" "NerlnetInstall.sh build --infra onnx"
expect_true "  dry-run wrote nothing under HOME / the prefix" test -z "$(find "$WORK/home" "$WORK/prefix" -newer "$WORK/marker" 2>/dev/null)"
expect_true "  dry-run wrote nothing into the checkout's build/" test -z "$( { find "$NERLNET_REPO/build" -newer "$WORK/marker" 2>/dev/null || true; } | head -n 1)"
expect_true "  no manifest" test ! -e "$WORK/prefix/share/nerlnet/manifest.tsv"
expect_true "  no install.conf" test ! -e "$WORK/home/.nerlnet/install.conf"
# (a checkout that was built before keeps its last backend choice: build/nerlnet_build.conf)
YES_ORIGIN="recommended for this machine \(--yes\)"
[ -f "$NERLNET_REPO/build/nerlnet_build.conf" ] && YES_ORIGIN="previous installation"
check "--yes without backend flags takes the recommendation (or the checkout's last choice)" ok "Backends +all +\(from $YES_ORIGIN\)" -- \
    iso env NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE="$WORK/os-ubuntu2404" PATH="$WORK/nogpu:$BASE_PATH" \
        /bin/bash -c "'$INST' install --no-apps --no-python --system-deps skip --modify-path no --dry-run --yes --offline 2>&1 | sed -n '/Installation plan/,/^\$/p'"
if [ "$PTY_OK" = 1 ]; then
    GUIDED_CMD="env HOME='$WORK/home' XDG_CACHE_HOME='$WORK/home/.cache' XDG_STATE_HOME='$WORK/home/.local/state' NERLNET_PREFIX='$WORK/prefix' NERLNET_USER_DIR='$WORK/home/.nerlnet' NERLNET_RUNTIME_DIR='$WORK/run' NERLNET_HW_IGNORE_CONFIGURED=1 NERLNET_HW_NO_BREW=1 NO_COLOR=1 PATH='$WORK/nogpu:$BASE_PATH' NERLNET_UNAME_S=Linux NERLNET_UNAME_M=x86_64 NERLNET_OS_RELEASE='$WORK/os-ubuntu2404' /bin/bash '$INST' install --no-apps --no-python --modify-path no --system-deps skip"
    check "guided: menu, choice 1 = recommended, plan, decline = nothing changed" ok "Nothing was changed" -- \
        pty_run '1\nn\n' "$GUIDED_CMD"
    expect_out "  Detected screen" "Detected"
    expect_out "  Recommended screen" "Recommended for this machine"
    expect_out "  the menu" "\[5\] Customize"
    expect_out "  plan uses the recommendation" "Backends +all +\(from recommended \(guided setup\)\)"
    expect_out "  plan shows libtorch CPU with sizes" "libtorch 2\.5\.1 \(CPU\) - 165 MB download"
    check "guided: choice 3 = ONNX Runtime only" ok "Backends +onnx +\(from guided setup\)" -- \
        pty_run '3\nn\n' "$GUIDED_CMD"
    check "guided: an invalid choice is asked again" ok "please type a number between 1 and 5" -- \
        pty_run '9\n3\nn\n' "$GUIDED_CMD"
    expect_true "  the guided runs wrote no install.conf" test ! -e "$WORK/home/.nerlnet/install.conf"
fi
nerl_step_done ok

# ----------------------------------------------------------------------------
nerl_step "One-line bootstrapper (install.sh) against a local repository"
STUB="$WORK/stubrepo"
mkdir -p "$STUB/bin"
cat > "$STUB/NerlnetInstall.sh" <<EOF
#!/bin/sh
{ echo "installer: \$*"; if [ -t 0 ]; then echo "stdin: tty"; else echo "stdin: no tty"; fi; } >> "$WORK/boot.log"
exit \${STUB_RC:-0}
EOF
cat > "$STUB/bin/nerlnet" <<EOF
#!/bin/sh
echo "nerlnet: \$*" >> "$WORK/boot.log"
EOF
echo "one" > "$STUB/README.md"
chmod +x "$STUB/NerlnetInstall.sh" "$STUB/bin/nerlnet"
git -C "$STUB" init -q -b master
git -C "$STUB" -c user.name=t -c user.email=t@example.invalid add -A
git -C "$STUB" -c user.name=t -c user.email=t@example.invalid commit -qm one
git -C "$STUB" tag v9.9.9
printf '{\n  "url": "x",\n  "tag_name": "v9.9.9",\n  "name": "Nerlnet 9.9.9"\n}\n' > "$WORK/latest.json"
# NERLNET_BOOTSTRAP_NO_TTY=1: behave as without a controlling terminal (CI), even when
# this test runs in one.
bootenv() { iso env NERLNET_REPO_URL="$STUB" NERLNET_RELEASES_API="file://$WORK/latest.json" NERLNET_BOOTSTRAP_NO_TTY=1 "$@"; }

check "install.sh --help" ok "--version TAG" -- bootenv /bin/bash "$BOOT" --help
check "refuses an unsupported OS politely" 1 "supports macOS, Debian and Ubuntu" -- bootenv env NERLNET_UNAME_S=FreeBSD /bin/bash "$BOOT"
check "refuses other Linux distributions with manual instructions" 1 "git clone --recurse-submodules" -- \
    bootenv env NERLNET_UNAME_S=Linux NERLNET_OS_RELEASE="$WORK/os-fedora" /bin/bash "$BOOT"
check "dry-run prints the plan and clones nothing" ok "This will:" -- bootenv /bin/bash "$BOOT" --dir "$WORK/c-dry" --dry-run
expect_true "  nothing cloned" test ! -e "$WORK/c-dry"
head -c 3000 "$BOOT" > "$WORK/truncated.sh"
check "a truncated download runs nothing" fail "" -- bootenv /bin/bash -c "cat '$WORK/truncated.sh' | bash -s -- --dir '$WORK/c-trunc'"
expect_true "  nothing cloned" test ! -e "$WORK/c-trunc"
: > "$WORK/boot.log"
check "piped one-liner: clones the latest release and runs the installer + doctor" ok "Nerlnet is ready" -- \
    bootenv /bin/bash -c "cat '$BOOT' | bash -s -- --dir '$WORK/c1' --yes --infra onnx"
expect_true "  cloned at the latest release tag v9.9.9" test "$(git -C "$WORK/c1" describe --tags 2>/dev/null)" = v9.9.9
expect_true "  installer got 'install --yes --infra onnx'" grep -q "^installer: install --yes --infra onnx$" "$WORK/boot.log"
expect_true "  nerlnet doctor ran" grep -q "^nerlnet: doctor$" "$WORK/boot.log"
check "an installer exit code (2: system packages) is passed on" 2 "run the same one-line command again" -- \
    bootenv env STUB_RC=2 /bin/bash "$BOOT" --dir "$WORK/c1" --no-doctor </dev/null
check "--branch master clones the branch" ok "clone Nerlnet branch master" -- \
    bootenv /bin/bash "$BOOT" --dir "$WORK/c2" --branch master --no-doctor </dev/null
echo "two" > "$STUB/README.md"
git -C "$STUB" -c user.name=t -c user.email=t@example.invalid commit -qam two
check "an existing clean clone is updated (fast-forward)" ok "updated $WORK/c2" -- \
    bootenv /bin/bash "$BOOT" --dir "$WORK/c2" --branch master --no-doctor </dev/null
expect_true "  README is at the new commit" grep -q two "$WORK/c2/README.md"
echo "my local change" > "$WORK/c2/README.md"
echo "three" > "$STUB/README.md"
git -C "$STUB" -c user.name=t -c user.email=t@example.invalid commit -qam three
check "local changes are never overwritten" ok "has local changes - not updating it" -- \
    bootenv /bin/bash "$BOOT" --dir "$WORK/c2" --branch master --no-doctor </dev/null
expect_true "  the local change is still there" grep -q "my local change" "$WORK/c2/README.md"
mkdir -p "$WORK/notaclone"; echo x > "$WORK/notaclone/file"
check "a non-empty directory that is not a clone is refused" 1 "is not a git clone of Nerlnet" -- \
    bootenv /bin/bash "$BOOT" --dir "$WORK/notaclone" </dev/null
check "--version 9.9.9 is the tag v9.9.9" ok "clone Nerlnet tag v9.9.9" -- \
    bootenv /bin/bash "$BOOT" --dir "$WORK/c3" --version 9.9.9 --no-doctor </dev/null
if [ "$PTY_OK" = 1 ]; then
    : > "$WORK/boot.log"
    check "piped through curl|bash in a terminal: the installer reads the terminal (/dev/tty)" ok "Nerlnet is ready" -- \
        pty_run '' "env HOME='$WORK/home' PATH='$BASE_PATH' NERLNET_REPO_URL='$STUB' NERLNET_RELEASES_API='file://$WORK/latest.json' /bin/bash -c \"cat '$BOOT' | bash -s -- --dir '$WORK/c4' --no-doctor\""
    expect_true "  the installer's stdin was a terminal" grep -q "^stdin: tty$" "$WORK/boot.log"
fi
: > "$WORK/boot.log"
check "without a terminal the installer's stdin is not a terminal" ok "" -- \
    bootenv /bin/bash "$BOOT" --dir "$WORK/c1" --no-doctor </dev/null
expect_true "  (stdin: no tty)" grep -q "^stdin: no tty$" "$WORK/boot.log"
expect_true "sudo was never called by any case above" test ! -s "$WORK/sudo.log"
nerl_step_done ok

# shellcheck disable=SC2034  # read by the exit trap
NERL_SUMMARY_ON_EXIT=1
printf '\n'
if [ "$FAILED" -gt 0 ]; then
    nerl_die "$FAILED installer test(s) failed, $PASSED passed"
fi
nerl_ok "all $PASSED installer tests passed"
