# Installing Nerlnet

Nerlnet 1.7 installs **per user, without sudo**, on Linux and macOS. The installer keeps
everything it creates under your home directory, records every file in a manifest, and can
remove it all again. The only step that may need administrator rights is installing *system
packages* (compiler, CMake, Erlang, Python) — and Nerlnet never runs `sudo` for you: it prints
the exact command and lets you decide.

- [Requirements](#requirements)
- [Quick install](#quick-install)
- [What goes where](#what-goes-where)
- [The `nerlnet` command and installer options](#the-nerlnet-command-and-installer-options)
- [Path resolution](#path-resolution)
- [Runtime directory](#runtime-directory)
- [Device IP](#device-ip)
- [Upgrading](#upgrading)
- [Uninstalling](#uninstalling)
- [Migrating from Nerlnet 1.6 and older](#migrating-from-nerlnet-16-and-older)
- [Docker](#docker)
- [Troubleshooting](#troubleshooting)

## Requirements

| | Linux | macOS |
|---|---|---|
| OS / CPU | Ubuntu 22.04+, Debian 12+, Fedora/RHEL 9+, Arch, openSUSE (hints); x86_64 or aarch64 | macOS 13+ on Apple Silicon (Intel: libtorch 2.2.2 / ONNX Runtime 1.23.2) |
| Compiler | g++ 10.3+ or clang with C++17 | Apple clang (Xcode Command Line Tools: `xcode-select --install`) |
| Build tools | make, CMake ≥ 3.16.3 (3.26+ recommended, 4.x supported), git, curl, unzip, tar, pkg-config | same, via Homebrew |
| Erlang/OTP | ≥ 25 with development headers (`erl_nif.h`); **28 recommended** | `brew install erlang` |
| Python | 3.8+ with `venv` (for the apiServer, Jupyter and tests) | `brew install python` |
| Optional | Rust (rustup) for NerlDesigner / NerlWorld; graphviz | same |

The installer checks these by capability, not by package name, so a toolchain you built
yourself is fine.

## Quick install

```bash
git clone --recurse-submodules https://github.com/leondavi/NErlNet.git
cd NErlNet
./NerlnetInstall.sh          # interactive: shows a plan, asks once, installs into ~/.local
nerlnet doctor               # checks everything (add --deep for a real NIF load)
```

`./NerlnetInstall.sh` with no options asks which worker backends to install (libtorch by
default; CPU, CUDA or Apple MPS is detected), then installs them, a Python virtual
environment, the `nerlnet` command and — when a Rust toolchain is available — the desktop
apps, and builds Nerlnet. Common variations:

```bash
./NerlnetInstall.sh --infra all                 # libtorch + ONNX Runtime workers
./NerlnetInstall.sh --infra onnx --onnx coreml  # ONNX Runtime only, CoreML provider (macOS)
./NerlnetInstall.sh --torch cu124               # a specific CUDA build of libtorch
./NerlnetInstall.sh --dry-run                   # print the plan, change nothing
./NerlnetInstall.sh --yes --modify-path yes     # non-interactive, also add ~/.local/bin to PATH
```

If system packages are missing the installer stops with exit code 2 and prints the one command
that installs them, for example on Ubuntu:

```bash
sudo apt-get update && sudo env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends build-essential cmake pkg-config erlang-nox erlang-dev python3-venv
```

Run it yourself (or ask your administrator), then run `./NerlnetInstall.sh` again. On macOS,
`--system-deps install` installs the missing packages with Homebrew (no sudo).

### PATH

The commands are installed in `~/.local/bin` (`<prefix>/bin`). Many Linux distributions already
have it on `PATH`. If not, either let the installer add one marked block to your shell startup
file (`--modify-path yes`; `~/.zshrc`, `~/.bashrc` on Linux, `~/.bash_profile` on macOS, or
`~/.config/fish/conf.d/nerlnet.fish`):

```sh
# >>> nerlnet >>>
# Added by NerlnetInstall.sh (removed by: nerlnet uninstall). Puts /home/me/.local/bin on PATH.
if [ -f '/home/me/.local/share/nerlnet/nerlnet-env.sh' ]; then . '/home/me/.local/share/nerlnet/nerlnet-env.sh'; fi
# <<< nerlnet <<<
```

or add it yourself: `eval "$(~/.local/bin/nerlnet env)"` (`nerlnet env --shell fish | source`
for fish). The block only extends `PATH` and sets `NERLNET_PREFIX`; it never sets
`NERLNET_HOME`, so several checkouts can coexist.

## What goes where

`P` is the install prefix (`--prefix`, `$NERLNET_PREFIX`, default `~/.local`); `U` is the user
directory (`$NERLNET_USER_DIR`, default `~/.nerlnet`).

| What | Where | Removed by `uninstall` |
|---|---|---|
| Commands | `P/bin/nerlnet`, `P/bin/nerldesigner`, `P/bin/nerlworld` (+ `P/bin/rebar3` only if the installer bootstrapped it) | yes |
| libtorch | `P/lib/nerlnet/libtorch/<version>-<variant>/` | yes (unless adopted with `--torch-root`) |
| ONNX Runtime | `P/lib/nerlnet/onnxruntime/<version>-<variant>/` | yes (unless adopted with `--onnx-root` / `--onnx-from-brew`) |
| Toolchain built into the prefix | `P/lib/nerlnet/tools/` (OTP / CMake / rebar3 when requested) | yes |
| Python virtual environment | `P/lib/nerlnet/venv/` | yes (`--keep-venv` keeps it) |
| Desktop apps | `P/lib/nerlnet/apps/{nerldesigner,nerlworld}` | yes |
| Install metadata | `P/share/nerlnet/` — `manifest.tsv`, `nerlnet-env.sh`, `nerlnet-env.fish`, `install.log` | yes |
| Linux desktop entries | `~/.local/share/applications/org.nerlnet.{NerlDesigner,NerlWorld}.desktop` + icon | yes |
| macOS apps | `~/Applications/{NerlDesigner,NerlWorld}.app` (ad-hoc signed) | yes |
| Install registry | `U/install.conf` (key=value: checkout, prefix, backends, venv) | yes |
| Your settings and JSON files | `U/settings.json`, `U/json/` | only with `--purge` |
| State and logs | `${XDG_STATE_HOME:-~/.local/state}/nerlnet/` (daemon PID and log, ETS dumps) | only with `--purge` |
| Cache | `${XDG_CACHE_HOME:-~/.cache}/nerlnet/` (downloads, datasets in `data/`) | only with `--purge` |
| Runtime directory | see [Runtime directory](#runtime-directory) | only with `--purge` |
| Build outputs | `<checkout>/build/` (`release/`, `rebar/`, `torch_env.sh`, `onnx_env.sh`) | only with `--purge-build` |

Nothing is written to `/usr/local`, `/opt` or any other system directory. Downloads are
verified against pinned SHA-256 checksums (`scripts/lib/checksums.txt`); `--require-checksums`
refuses any archive that is not pinned.

## The `nerlnet` command and installer options

`nerlnet` is a thin wrapper that knows which checkout it belongs to. `./NerlnetInstall.sh
<command>` and `nerlnet <command>` are the same thing.

```text
nerlnet install     [options]   install or repair (idempotent; the default of ./NerlnetInstall.sh)
nerlnet doctor      [--deep] [--json]   check the installation (exit 3 when something is wrong)
nerlnet status                  short summary: version, checkout, backends, PATH
nerlnet upgrade     [--to <tag|branch>]   update the checkout and re-run install + build
nerlnet uninstall   [options]   remove what install created (see below)
nerlnet prune       [--unused-deps] [--rust-target] [--downloads]   reclaim disk space
nerlnet env         [--shell bash|zsh|fish]   print the PATH setup
nerlnet migrate                 clean up the Nerlnet <= 1.6 system link (never uses sudo)

nerlnet run ...                 ./NerlnetRun.sh       (e.g. nerlnet run daemon start)
nerlnet build ...               ./NerlnetBuild.sh
nerlnet test ...                ./tests/NerlnetAllTests.sh
nerlnet designer | world | jupyter    NerlDesigner, NerlWorld, Jupyter (NerlnetJupyterLaunch.sh)
nerlnet planner                 legacy NerlPlanner (deprecated: opens NerlDesigner)
```

Main install options (`./NerlnetInstall.sh --help` lists all of them):

| Option | Meaning |
|---|---|
| `--prefix DIR` | install prefix (default `~/.local`, or `$NERLNET_PREFIX`) |
| `-i/--infra torch\|onnx\|all` | worker backends (default: the previous choice; a menu on a terminal; else `torch`) |
| `-t/--torch auto\|cpu\|cuXXX\|mps`, `--torch-version V` | libtorch variant / version (default 2.5.1) |
| `--torch-root DIR`, `--torch-from-pip` | use an existing libtorch, or the one inside the Python `torch` package (recorded as external, never deleted) |
| `-o/--onnx auto\|cpu\|coreml\|cuda\|cuda12\|cuda13`, `--onnx-version V`, `--onnx-training` | ONNX Runtime variant / version (default 1.32.0) / training build (Linux) |
| `--onnx-root DIR`, `--onnx-from-brew` | use an existing ONNX Runtime |
| `--python` / `--no-python`, `--venv DIR`, `--extras jupyter,torch,onnx,dev` | Python environment |
| `--apps` / `--no-apps`, `--desktop` / `--no-desktop` | NerlDesigner / NerlWorld and their menu entries |
| `--build` / `--no-build` | run `./NerlnetBuild.sh` at the end (default on) |
| `--system-deps check\|print\|install\|skip` | system packages: check (default), print the command, install (Homebrew on macOS; package manager only as root inside a container), skip (`--no-system-deps`) |
| `--erlang-from-source[=VER]`, `--cmake-binary[=VER]` | build OTP (default 28.0, Linux) / fetch the official CMake (default 3.31.6) into `P/lib/nerlnet/tools` (no root) |
| `--modify-path ask\|yes\|no` | edit your shell startup file (default: ask on a terminal, else no) |
| `--require-checksums`, `--offline`, `--keep-downloads`, `--force`, `-j/--jobs N` | download policy, overwrite policy, parallelism |
| `-y/--yes`, `-n/--dry-run`, `-v/--verbose`, `--no-color` | common options |

Exit codes: `0` success · `1` error · `2` required system packages missing (command printed) ·
`3` `doctor` found problems.

The installer refuses to run as root or under `sudo` (it would put files owned by root into
your home) unless it runs inside a container or you pass `--allow-root`.

<details>
<summary>Deprecated options (still accepted in 1.7, with a warning)</summary>

| Old | New |
|---|---|
| `--deps` | `--system-deps install` |
| `-e/--erlang`, `-c/--cmake` | `--erlang-from-source`, `--cmake-binary` |
| `-a/--all` | `--infra all` |
| `--torch-dir`, `--onnx-dir` | `--torch-root`, `--onnx-root` |
| `--torch-uninstall`, `--onnx-uninstall` | `nerlnet uninstall --component torch\|onnx` |
| `--no-link` | no effect (there is no link any more) |

</details>

## Path resolution

Every component finds the checkout (`NERLNET_HOME`) the same way; there is no system-wide
link and no hard-coded path.

| Consumer | Order (first match wins) |
|---|---|
| Scripts in the checkout (`Nerlnet*.sh`) | their own location; they export `NERLNET_HOME` and `NERLNET_PATH` (same value), `NERLNET_BUILD_DIR`, `REBAR_BASE_DIR`, `NERLNET_STATE_DIR` and `NERLNET_RUNTIME_DIR` to everything they start |
| `P/bin` wrappers | the checkout recorded at install time; a clear error if it moved ("re-run NerlnetInstall.sh") |
| Erlang (NIF loaders, config files) | `$NERLNET_BUILD_DIR` (NIF libraries only) → `$NERLNET_HOME` → `$NERLNET_PATH` → the nearest ancestor of the loaded beam files that contains `NerlnetRun.sh` → `U/install.conf` |
| Python (apiServer, NerlWorld bridge) | `$NERLNET_HOME` → `$NERLNET_PATH` (each only if it is a checkout) → the module's own checkout → `U/install.conf` |
| NerlDesigner / NerlWorld | `$NERLNET_HOME` → `$NERLNET_PATH` → ancestors of the executable → ancestors of the working directory → `U/install.conf` |
| Prefix | `$NERLNET_PREFIX` → `U/install.conf` → `~/.local` |
| Python venv | `$NERLNET_VENV_PATH` → `U/install.conf` → `P/lib/nerlnet/venv` → `<checkout>/.venv` |

`NERLNET_HOME` and `NERLNET_PATH` are synonyms; if both are set they must agree. NIF
libraries are loaded from `$NERLNET_BUILD_DIR` (default `<checkout>/build/release`) and rebar3
builds into `$REBAR_BASE_DIR` (default `<checkout>/build/rebar`).

Useful environment variables:

| Variable | Default | Purpose |
|---|---|---|
| `NERLNET_PREFIX` | `~/.local` | install prefix |
| `NERLNET_USER_DIR` | `~/.nerlnet` | settings, JSON directory list, `install.conf` |
| `NERLNET_STATE_DIR` | `${XDG_STATE_HOME:-~/.local/state}/nerlnet` | daemon PID file and log |
| `NERLNET_CACHE_DIR` | `${XDG_CACHE_HOME:-~/.cache}/nerlnet` | downloads |
| `NERLNET_DATA_DIR` | `<cache>/data` | datasets (`api_server.download_dataset()`); `csvFilePath` values may use `~` and `$NERLNET_DATA_DIR` |
| `NERLNET_RUNTIME_DIR` | see below | transient runtime files |
| `NERLNET_DEVICE_IP` | — | this device's IP in the distributed config (see [Device IP](#device-ip)) |
| `NERLNET_BUILD_DIR`, `REBAR_BASE_DIR` | `<checkout>/build/release`, `<checkout>/build/rebar` | build outputs |

## Runtime directory

While a cluster runs, Nerlnet stores transient files — the received `dc`/`conn` JSON files,
uploaded TorchScript / ONNX models, results, temporary data and logs — in a private
**runtime directory** (it replaces the shared `/tmp/nerlnet` of earlier versions):

1. `$NERLNET_RUNTIME_DIR`, when set;
2. Linux: `${XDG_CACHE_HOME:-~/.cache}/nerlnet/run` · macOS: `~/Library/Caches/nerlnet/run`;
3. if `HOME` is not usable (e.g. a service account without a home): `${TMPDIR:-/tmp}/nerlnet-<uid>`.

It is created with mode `0700`. Every directory below it must be a real directory owned by
you with no group/other write permission, and files are written with exclusive create +
rename, so another local user cannot plant or swap files or symlinks. Its layout:
`jsons/`, `torch/models/pt/<sha>/`, `onnx/models/<sha>/`, `run/`, `logs/`, `results/`,
`temp_data/`. The ONNX Runtime workers write their temporary model exports into a private
`mkdtemp` directory inside it (or inside `$TMPDIR` when it is not set).

### Wire paths are logical

File paths exchanged between the apiServer and the devices are **relative to the receiving
device's runtime directory**: `jsons/dc.json`, `jsons/conn.json`,
`torch/models/pt/<sha>/<file>`, `onnx/models/<sha>/<file>`. Each device maps them to its own
runtime directory. For compatibility a received path that starts with `/tmp/nerlnet/` is
treated the same way (the prefix is a name, never a real location); paths containing `..` or
other absolute paths are rejected.

> **All devices of a cluster must run Nerlnet 1.7.** Mixed 1.6 / 1.7 clusters are not
> supported.

## Device IP

Each device finds "which device am I" in the distributed config by its IPv4 address. The
order is:

1. `NERLNET_DEVICE_IP` (or `./NerlnetRun.sh ... --device-ip IP`, which sets it);
2. the `device_ip` application environment value;
3. the first local IPv4 address matching a prefix in `config/subnets.nerlconfig`
   (non-loopback addresses first).

The override must be a valid IPv4 address of this machine, or `127.0.0.1`. For single-machine
experiments use the loopback address — no config file needs editing:

```bash
./NerlnetRun.sh daemon start --device-ip 127.0.0.1
```

`./NerlnetRun.sh daemon enable --device-ip IP` writes the value into the launchd agent /
systemd unit, so the service keeps it across restarts.

## Upgrading

```bash
nerlnet upgrade                 # git pull --ff-only + submodules, re-install, rebuild, doctor
nerlnet upgrade --to v1.7.1     # a specific tag or branch
```

`upgrade` refuses to run on a checkout with local changes. New libtorch / ONNX Runtime
versions are installed side by side; the build switches to them and the old ones are flagged by
`doctor` — remove them with `nerlnet prune --unused-deps`. `nerlnet prune --rust-target`
removes the Rust build cache (`src_rs/target`, several GB) and `--downloads` the cached
archives; `nerlnet prune` alone shows what can be freed.

### Mixed versions in one cluster

Every device of a cluster should run the same release. When that is not
possible: devices older than 1.7.2 ignore the router-policy keys added in
1.7.2 — the conn `routing` section (`linkCosts`, `staticRoutes`,
`nextHopWeights`), the router `failover` / `qos` keys and
`nerlnetSettings.routing` — and run policy `"1"` (ECMP) as shortest path, but
they **reject** a conn file whose `linksProperties` uses `outages` (unknown
property). See [Routing.md](Routing.md#mixed-versions).

## Uninstalling

```bash
nerlnet uninstall               # everything install created; keeps ~/.nerlnet settings/JSON, state, cache
nerlnet uninstall --keep-deps   # keep libtorch / ONNX Runtime (faster reinstall)
nerlnet uninstall --component onnx    # only some parts: torch,onnx,python,apps,desktop,tools,path,core
nerlnet uninstall --purge       # also ~/.nerlnet, state, cache and the runtime directory (asks first)
nerlnet uninstall --purge-build # also <checkout>/build
```

Uninstall reads `P/share/nerlnet/manifest.tsv` and removes entries in reverse order. A file you
edited after the install is kept (with a warning) unless you add `--force`; libtorch / ONNX
Runtime directories you adopted with `--torch-root` / `--onnx-root` are never deleted. The
`# >>> nerlnet >>>` block is removed from your shell startup file. The checkout itself is left
alone — delete it yourself if you no longer need it.

## Migrating from Nerlnet 1.6 and older

Earlier versions linked the checkout to `/usr/local/lib/nerlnet-lib/NErlNet` with `sudo` (and
often `/usr/local/bin/rebar3`). Nerlnet 1.7 does not use that link at all.
`./NerlnetInstall.sh` (or `nerlnet migrate`) detects it:

- if the link directory is writable by you (old installs `chown`ed it), it offers to remove it;
- otherwise it prints the commands below — run them yourself if you want to clean up:

```bash
sudo rm -f /usr/local/lib/nerlnet-lib/NErlNet && sudo rm -rf /usr/local/lib/nerlnet-lib/log && sudo rmdir /usr/local/lib/nerlnet-lib
sudo rm /usr/local/bin/rebar3     # only if it is a symlink into your Nerlnet checkout
```

Check with `ls -l /usr/local/bin/rebar3` first: remove it only when it points into a Nerlnet
checkout. Leaving the old link in place is harmless — `nerlnet doctor` only warns about it.

Other changes to be aware of:

- **Runtime files** moved from `/tmp/nerlnet` to the private [runtime directory](#runtime-directory).
  Datasets downloaded by `api_server.download_dataset()` now go to `~/.cache/nerlnet/data`
  (`$NERLNET_DATA_DIR`); experiment files that still say
  `/tmp/nerlnet/data/...` in `csvFilePath` are mapped there automatically. Prefer
  `$NERLNET_DATA_DIR/...` or a path relative to the experiment file in new files.
- **Python venv** moved from `/tmp/nerlnet/virtualenv` and `<checkout>/.venv` to
  `~/.local/lib/nerlnet/venv` (`$NERLNET_VENV_PATH` overrides).
- **SSH devices in NerlWorld**: leave *remote path* empty to use the remote checkout found by
  `nerlnet` on that machine, or enter the path of the checkout there.
- **Single-machine runs** no longer need `127.0.0.1` in `config/subnets.nerlconfig`: use
  `--device-ip 127.0.0.1` (remove the old line from the file if you added it).

## Docker

The repository's `Dockerfile` builds a development image (Ubuntu 24.04, build tools, Erlang/OTP
28, rebar3) with the checkout copied in and an unprivileged `nerlnet` user. It does not install
Nerlnet itself; inside the container run:

```bash
./NerlnetInstall.sh --infra all --torch cpu --onnx cpu --system-deps skip --yes
nerlnet doctor
```

## Troubleshooting

Start with `nerlnet doctor` (or `nerlnet doctor --deep`, which also loads the NIFs in a real
Erlang VM). Every failed check prints the command that fixes it.

<details>
<summary><b>Erlang/OTP is too old</b> (Ubuntu 22.04 ships OTP 24)</summary>

Nerlnet needs OTP 25 or newer (28 recommended; some tests use the OTP 27+ `json` module).
Options without touching system directories:

- `./NerlnetInstall.sh --erlang-from-source` builds OTP into `~/.local/lib/nerlnet/tools`
  (needs the OTP build packages the installer lists: `libncurses-dev libssl-dev` on Debian/Ubuntu);
- or install a newer Erlang from your distribution's backports or a third-party repository
  (e.g. RabbitMQ's Erlang packages for Debian/Ubuntu), then re-run the installer.

</details>

<details>
<summary><b><code>erl_nif.h</code> not found</b> when building the NIFs</summary>

The Erlang development headers are missing. Debian/Ubuntu: `erlang-dev`; Fedora/RHEL:
`erlang` (from EPEL/CRB on RHEL); Arch: `erlang`; macOS: `brew install erlang`. CMake looks for
the header under `code:root_dir()` of the `erl` on your `PATH` — make sure that is the Erlang
you intend to use (`which erl`).

</details>

<details>
<summary><b>libtorch architecture or ABI mismatch</b></summary>

- macOS: the libtorch architecture must match the machine (`lipo -archs` on
  `libtorch/lib/libtorch_cpu.dylib` vs `uname -m`). On Apple Silicon, a Terminal running under
  Rosetta reports `x86_64` — open a native terminal and reinstall.
- Linux: Nerlnet uses the `cxx11-abi` libtorch builds. A libtorch adopted with `--torch-root`
  must be a cxx11-ABI build of the same major version as the Python `torch` used to export
  models.
- `nerlnet doctor` prints the detected version / variant and shows libraries that `ldd` /
  `otool -L` cannot resolve. CUDA builds also need a matching NVIDIA driver.

</details>

<details>
<summary><b>macOS blocks NerlDesigner / NerlWorld</b> ("cannot be opened", Gatekeeper)</summary>

The apps are built on your machine and signed ad hoc (`codesign -s -`), which macOS accepts for
locally built apps. If an app was copied from another machine or downloaded, macOS quarantines
it: remove the quarantine flag (`xattr -dr com.apple.quarantine ~/Applications/NerlWorld.app`)
or re-run `./NerlnetInstall.sh --apps` to rebuild and re-sign it.

</details>

<details>
<summary><b><code>nerlnet: command not found</code></b></summary>

`~/.local/bin` is not on your `PATH`. Open a new terminal if you let the installer edit your
startup file, or run `eval "$(~/.local/bin/nerlnet env)"`, or re-run with
`--modify-path yes`. The scripts in the checkout (`./NerlnetRun.sh`, …) work without it.

</details>

<details>
<summary><b>The checkout moved or was deleted</b></summary>

The wrappers in `~/.local/bin` point at the checkout they were installed from. Run
`./NerlnetInstall.sh` from the new location; it updates `~/.nerlnet/install.conf` and the
wrappers.

</details>

<details>
<summary><b>"unsafe runtime directory"</b></summary>

The runtime directory (or a directory below it) is group/other writable, a symlink, or owned by
another user. Fix the permissions (`chmod 700 <dir>`) or point `NERLNET_RUNTIME_DIR` to a fresh
directory you own.

</details>

<details>
<summary><b>"Could not find this device in the distributed config"</b></summary>

None of this machine's IPv4 addresses matched a device: start it with
`--device-ip <its IPv4>` (or `127.0.0.1` for single-machine experiments), or add your network
prefix to `config/subnets.nerlconfig`. The error lists the local addresses that were tried.

</details>

<!-- Phase 2 (not in 1.7): release mode - versioned installs under P/lib/nerlnet/releases/<ver>
     with a `current` symlink and rollback. -->
