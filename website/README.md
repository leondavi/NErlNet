# Nerlnet website

The project website for [Nerlnet](https://github.com/leondavi/NErlNet): a static,
dependency-free site (HTML + CSS + vanilla ES modules). There is no build step,
no CDN and no analytics — the folder can be served as-is.

## Structure

```
website/
├── index.html            # the whole page (semantic sections, inline SVG diagrams)
├── css/
│   └── styles.css        # design system: tokens, layout, components, responsive, reduced motion
├── js/
│   ├── main.js           # page wiring: nav, tabs, copy buttons, reveal-on-scroll, boot
│   ├── hero-sim.js       # interactive canvas model of a Nerlnet cluster (hero)
│   ├── architecture.js   # interactive architecture explorer (SVG + details panel)
│   ├── highlight.js      # tiny syntax highlighter (python, bash, json, yaml, bibtex)
│   └── citation.js       # BibTeX / APA / CFF generated from CITATION.cff data
├── assets/
│   ├── nerlnet-mark.svg  # vector mark redrawn from NerlnetLogo.png for dark backgrounds
│   ├── favicon.svg
│   ├── NerlnetLogo.png   # copied from the repository root
│   └── nerlnet-splash.png# copied from src_py/nerlPlanner/Nerlnet_splash_logo.png (social preview)
└── .nojekyll             # serve files as-is on GitHub Pages
```

### Page sections

| Section | What it shows |
|---|---|
| Hero | Value proposition, CTAs, and the interactive cluster model |
| 01 Why Nerlnet | Research-oriented reasons to use the platform |
| 02 Architecture | Clickable entity diagram + the three JSON files of the LibTorch example |
| 03 Workflow | Design → Deploy → Run → Analyse with snippets from the repository |
| 04 Capabilities | Source policies, distributed system types, infrastructures, model/layer types, datasets, statistics, tooling |
| 05 New in the platform | NerlDesigner, NerlWorld (Rust desktop apps) and live sensor sources |
| 06 Get started | Linux / macOS commands and requirements |
| 07 Research & citation | Authors (ORCID) and copy-ready BibTeX / APA / CFF |
| 08 Community | GitHub, issues, contributing, wiki, Discord, Hugging Face, YouTube, LinkedIn |

### The hero simulation

`js/hero-sim.js` is an illustrative model of the real control flow in
`src_erl/NerlnetApp`: the main server sets the phase and starts the sources;
sources send batches by policy (casting / round-robin / random) through routers
to workers; a worker that receives a batch while busy (or while waiting for
federated weights) drops it; in federated mode `fedClientAvg` workers send
weights to the `fedServerAvg` worker every `SyncMaxCount` batches and wait for
the average; entities then report statistics to the main server and API server.
Counters are simulated and labelled as such on the page.

It uses `requestAnimationFrame`, is `devicePixelRatio`-aware, pauses when the
canvas is off-screen or the tab is hidden, and starts paused when the visitor
prefers reduced motion.

## Preview locally

ES modules need to be served over HTTP (not `file://`):

```bash
cd website
python3 -m http.server 8000
# open http://localhost:8000
```

## Deploy to GitHub Pages

Either:

- **Settings → Pages → Build and deployment → Deploy from a branch**, and
  publish a branch whose root (or `/docs`) contains these files; or
- use a GitHub Actions workflow that uploads the `website/` folder with
  `actions/upload-pages-artifact` and deploys it with `actions/deploy-pages`.

All paths are relative, so the site works at a domain root or under a
project sub-path (e.g. `https://<user>.github.io/NErlNet/`).

## Keeping content in sync

- **Citation** — `js/citation.js` mirrors `CITATION.cff`. When a new release
  changes the version or date, update the `CFF` object; BibTeX, APA, the CFF
  tab and the version/date in the hero are all generated from it.
- **Code snippets** — taken from `examples/`, `inputJsonsFiles/`,
  `src_py/apiServer/` and the `Nerlnet*.sh` scripts. Re-check them when those
  APIs or flags change.
- **Brand colours** — Nerlnet crimson `#A90533` (hover `#C4123F`, pressed
  `#8A0429`) on near-black surfaces; see the tokens at the top of
  `css/styles.css`.
