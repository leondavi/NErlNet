# Nerlnet website

The project website for [Nerlnet](https://github.com/leondavi/NErlNet): a static,
dependency-free site (HTML + CSS + vanilla ES modules). There is no build step,
no CDN and no analytics — the folder can be served as-is.

## Pages

| Page | What it shows |
|---|---|
| `index.html` | Overview: hero (what Nerlnet is for and who it is for, "Start in 10 minutes") with the interactive cluster model drawn as bubble spheres, a band of facts about the project (research origin, GPL-3.0, real runs, cloud grants), "Your first experiment" in four steps with app screenshots and what you will see, a plain-language introduction, a batch's journey, why Nerlnet, the architecture explorer (bubbles and tubes; a "press Run" walk-through; the 1.7.3 remote main server over SSH with a dropped connection and a reattach; a stacked layout on phones) with the routing_ring example, workflow, capabilities (with the remote controller, the 1.7.4 federated additions: buffered aggregation, downlink int8 deltas, global accuracy, gossip consensus, robust aggregation in constant memory, and the 1.7.5 memory and shutdown review: the same memory after every experiment, a clean stop in seconds), desktop apps, examples teaser, get started, questions, citation and community |
| `get-started.html` | From zero to a first result: the one-line installer (OS detected in the browser pre-selects the macOS / Ubuntu / Debian notes; what the guided installer asks; non-interactive and manual variants), starting Nerlnet, the first experiment in NerlWorld, what's next, uninstall and troubleshooting |
| `examples.html` | Gallery of the repository's examples — what each shows, its files, how to run it (NerlWorld, Python/Jupyter, NerlDesigner) and documented results only |
| `nerldesigner.html` | Step-by-step NerlDesigner guide with annotated screenshots, including the New cluster wizard and read-only bundled examples (1.7.4) |
| `nerlworld.html` | Step-by-step NerlWorld guide with annotated screenshots, including the main server on another computer over SSH (1.7.3) and the actions on a busy host (1.7.4) |
| `state-machines.html` | Interactive state machines: one training phase played on a shared timeline (main server, source, client, worker, in step), the four detailed machines, and walk-throughs of sessions, the federated server (synchronous rounds and buffered aggregation) and client, and link health and failover; real message names from `src_erl` |

## Navigation model

Navigation is **vertical everywhere** — there are no horizontal tab strips:

- A sticky **left rail** lists the pages; the current page expands into its table of
  contents (generated from `main [data-toc]` sections) with a moving thumb, and a
  section **stepper** (↑ / ↓) moves between sections. Below 1080 px the rail becomes a
  drawer that drops down from the top bar.
- Moving between pages uses **vertical cross-document view transitions** — content slides
  up when you go to a page lower in the list and down when you go back (`js/boot.js`
  sets the direction; browsers without support get a vertical entrance animation).
- Alternatives (configuration files, run methods, citation formats, workflow steps) use a
  **vertical switcher** (`[data-vswitch]`, ARIA tabs with `aria-orientation="vertical"`)
  whose panels slide in vertically; longer optional content uses `<details class="acc">`.
- The landing page snaps sections gently (`scroll-snap-type: y proximity`, desktop only).

All motion is disabled when the visitor prefers reduced motion (the cluster model then
starts paused).

## Structure

```
website/
├── index.html · get-started.html · examples.html · nerldesigner.html · nerlworld.html · state-machines.html
├── css/styles.css        # design system: tokens (dark + light), rail, components, pages
├── js/
│   ├── version.js        # THE version shown on the site (see below)
│   ├── boot.js           # blocking: theme before first paint, view-transition direction
│   ├── site.js           # every page: rail/TOC/stepper, drawer, theme, vertical switchers,
│   │                     #   copy buttons, screenshot lightbox, reveal, highlighting
│   ├── main.js           # landing page: citation, policy matrix, architecture, cluster model
│   ├── get-started.js    # Get started page: pre-selects the OS panel (loaded before site.js)
│   ├── hero-sim.js       # interactive canvas model of a Nerlnet cluster (loaded when idle)
│   ├── architecture.js   # architecture explorer: bubbles and tubes, run walk-through, remote (SSH) view (lazy-loaded)
│   ├── bubbles.js        # the figures' visual language in SVG: bubble spheres, glassy tubes, state pills, pulses
│   ├── sm-data.js        # the state machines as data (states, transitions, message names, the shared timeline)
│   ├── state-machines.js # the State machines page: lanes, timeline player, clickable machines, walk-throughs
│   ├── highlight.js      # tiny syntax highlighter (python, bash, json, yaml, bibtex)
│   └── citation.js       # BibTeX / APA / CFF generated from CITATION.cff data
├── assets/
│   ├── fonts/            # Inter + JetBrains Mono (Latin subset woff2, SIL OFL; from src_rs/assets/fonts)
│   ├── shots/            # app screenshots (WebP; NerlDesigner 1440×872, NerlWorld 1440×854; status bar / footer cropped)
│   │                     #   nd-*: NerlDesigner pages · nw-*: NerlWorld steps · ex-*: each example opened in NerlDesigner
│   │                     #   nw-remote-controller(-light): Doctor › Main server connection in SSH mode (1440×1100 capture, card cropped)
│   ├── nerlnet-mark.svg          # the mark, original colours, white gaps, thin black outer ring, transparent outside
│   ├── nerlnet-mark-on-dark.svg  # the same ringed mark (kept for links; identical to nerlnet-mark.svg)
│   ├── nerlnet-logo.svg          # mark + wordmark (NERL black, NET crimson), stacked like the raster logo
│   ├── nerlnet-logo-on-dark.svg  # the whole logo on a white card, for dark backgrounds
│   ├── nerlnet-lockup.svg        # mark + wordmark side by side (site header and footer, always on white)
│   ├── nerlnet-mark-glow.svg · nerlnet-mark-glow-light.svg   # the mark with its halo and depth (website and apps only)
│   ├── nerlnet-logo-glow.svg · nerlnet-logo-glow-light.svg   # the stacked logo with halo, dark and light grounds
│   ├── favicon.svg · favicon-16.png · favicon-32.png · apple-touch-icon.png · icon-512.png
│   └── og-image.png              # 1200×630 social preview
└── .nojekyll
```

## Version

`js/version.js` is the single place to edit:

```js
export const NERLNET_VERSION = '1.7.1';   // mirrors VERSION / CITATION.cff
export const NERLNET_RELEASED = '2026-12-23';
export const NERLNET_LATEST = '1.7.0';    // latest published release
```

When `NERLNET_VERSION` differs from `NERLNET_LATEST` the site labels the version
“in development” and shows the latest release next to it. HTML never hard-codes the
version: elements with `data-version`, `data-latest`, `data-released` and
`data-version-status` are filled at load time, and the citation formats are generated
from the same values.

## Shared rail and footer

The rail and footer markup is identical on every page (between the
`<!-- RAIL:start -->` / `<!-- RAIL:end -->` and `<!-- FOOTER:start -->` /
`<!-- FOOTER:end -->` markers). When you change it, change all six pages the same way (and keep the page order in
`js/boot.js` in step with the rail).
The current page and its table of contents are set by `site.js` from
`<body data-page="…">` and the page's `data-toc` sections.

## Screenshots

`assets/shots/` holds WebP captures of the release builds of the desktop apps, taken on
scratch copies of the examples (`local_single_machine`, its `fedavg` variant, `routing_ring`,
`torch/*`, `onnx/*`, `tiles_fusion_synthetic`, `tiles3_mnist_example`) with a scratch `HOME`:

- NerlDesigner: `NERLDESIGNER_SIZE=1440x900 NERLDESIGNER_SNAPSHOT=<dir> nerldesigner <project>`
  (`NERLDESIGNER_SNAPSHOT_ONLY=02,27,…` picks steps, `NERLDESIGNER_SNAPSHOT_THEME=light` forces a
  theme; see `src_rs/nerl_designer/src/snapshot.rs` and `src_rs/tools/ui_snapshots.sh`).
- NerlWorld: `nerlworld --size 1440x900 [--theme light] --page <step> [--tab <tab>] [--card prepare]
  --screenshot <file.png> <workspace>`. The Network map, Monitor and Run shots are taken during real
  runs of `routing_ring` (`--run --page <step> --screenshot-after <s>`); Runs, Results and Compare
  come from real runs of the precision and federated variants of `local_single_machine`.

Then crop the NerlDesigner status bar (to 1440×872) or the NerlWorld footer (to 1440×854): they show
local paths, addresses and the app version. Open projects from a neutral copy (for example
`/tmp/nerlnet-demo/<name>`), never from a path with a user name. The `nd-example-copy` shot is the
one taken on the bundled example itself (`examples/local_single_machine`, so it opens read-only);
snapshot mode never writes project files. Blur any host name, LAN address or path that remains, and encode with
`cwebp -q 80 -m 6 -sharp_yuv`. Keep each image well under 300 KB. The Discover hosts window of
NerlDesigner shows the demonstration hosts of its snapshot mode.

Annotated screenshots place numbered `.pin` elements with `--x` / `--y` percentages over
the image and explain them in a matching `.legend-list`.

## Bubbles, tubes and state machines

`js/bubbles.js` draws entities as the apps' half-transparent bubble spheres (geometry and opacities of
`docs/tools/nerl_figure_style.py`, colours of `src_rs/nerl_theme/src/palette.rs`) and links as glassy
tubes. One shared `<defs>` block is injected per page; theme-dependent opacities are the `--bb-*`
custom properties in `css/styles.css`. The architecture explorer and the State machines page use it;
the hero model draws the same spheres on its canvas.

The facts of `js/sm-data.js` come from `src_erl/NerlnetApp` (clientStatem, sourceStatem,
workerGeneric, mainGenserver, nerlnetInitiator / nerlnetDeploy, nerlFedServer, workerFederatedClient,
nerlLinkSender), as on the wiki's State-Machines page; re-check them when those modules change. Label
positions are hand-placed (`at: [x, y, anchor]`); below 640 px each machine is shown as a list of
states instead of a diagram. Everything is operable with the keyboard, and with reduced motion
nothing autoplays and no pulse travels (the current state and transition are still highlighted).

## The hero simulation

`js/hero-sim.js` is an illustrative model of the real control flow in
`src_erl/NerlnetApp`: the main server sets the phase and starts the sources; sources send
batches by policy (casting / round-robin / random) through routers to workers; a worker
that receives a batch while busy (or while waiting for federated weights) drops it; in
federated mode client workers send weights to the server worker and wait for the
average; entities then report statistics. Counters are simulated and labelled as such.
It is `devicePixelRatio`-aware, pauses when off-screen or hidden, and starts paused when
the visitor prefers reduced motion.

## Preview locally

ES modules need HTTP (not `file://`):

```bash
cd website
python3 -m http.server 8000
# open http://localhost:8000
```

## Deploy to GitHub Pages

Either publish a branch whose root (or `/docs`) contains these files
(**Settings → Pages → Deploy from a branch**), or use a workflow that uploads the
`website/` folder with `actions/upload-pages-artifact` and deploys it with
`actions/deploy-pages`. All paths are relative, so the site works at a domain root or
under a project sub-path.

## Keeping content in sync

- **Version / citation** — `js/version.js` and `js/citation.js` (mirrors `CITATION.cff`).
- **Install commands** — from `README.md`, `docs/Install.md`, `install.sh` and `NerlnetInstall.sh --help`
  (the one-liner is `curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash`).
- **Guides** — every statement is based on `src_rs/nerl_designer`, `src_rs/nerl_world`,
  `src_rs/nerl_model` and `src_rs/README.md`; re-check labels and shortcuts when the apps change.
- **Examples** — from `examples/**` and their READMEs; show results only where a README
  documents measured numbers.
- **Brand colours** — Nerlnet crimson `#A90533` (hover `#C4123F`, pressed `#8A0429`) and
  the role colours of `src_rs/nerl_theme/src/palette.rs`; tokens at the top of `css/styles.css`.

## The logo

The SVG mark is a vector re-drawing of `src_rs/assets/nerlnet_logo.png` in its original
colours only: crimson `#A90533` N strokes, black triangles, white gaps. It was traced from
the raster and checked against it (rendered at the PNG's size, per-colour intersection over
union of at least 0.98 for the crimson and the black regions). Never recolour it. Every
rendering of the mark carries the same thin black outer ring, 8% of the circle's radius (r 100
to 108 in the SVG; at least one device pixel in the rasters), so it keeps its outline on light
and dark backgrounds alike. The full logo with its black "NERL" still goes on a white card on
dark backgrounds (the site header does that with `nerlnet-lockup.svg`). The faint mark behind
every page is the same `nerlnet-mark.svg` at a few percent opacity (`html::before` in
`css/styles.css`).
