#!/usr/bin/env python3
"""Generate the Nerlnet glow logo assets for the website.

Author: David Leon

The halo is described by the SPEC table below (all sizes relative to the mark radius); the
mark itself is copied untouched from website/assets/nerlnet-mark.svg and
nerlnet-logo.svg, so it is never recoloured, blurred or distorted.

Outputs (website only; the README and the wiki keep the plain logo):
  website/assets/nerlnet-mark-glow.svg        halo tuned for dark grounds
  website/assets/nerlnet-mark-glow-light.svg  halo tuned for light grounds
  website/assets/nerlnet-logo-glow.svg        mark + wordmark, dark grounds
  website/assets/nerlnet-logo-glow-light.svg  mark + wordmark, light grounds

With --png it also renders the website's raster icons from them:
  website/assets/apple-touch-icon.png  180 px, dark tile, glowing mark
  website/assets/icon-512.png          512 px, the same tile
  website/assets/og-image.png          1200x630 social preview (headless Chrome)
favicon-16/32 and favicon.svg stay the plain mark: a halo does not survive 16 px.

Needs rsvg-convert, Google Chrome (for og-image) and, if present, pngquant and oxipng.
Usage: python3 docs/tools/gen_logo_glow.py [--out DIR] [--png]
"""
import argparse
import os
import re
import shutil
import subprocess
import tempfile

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
ASSETS = os.path.join(ROOT, "website", "assets")

# --------------------------------------------------------------------------
# SPEC values. All distances are relative to R, the radius of the mark's
# outer black ring (108 units in nerlnet-mark.svg).
# --------------------------------------------------------------------------
SPEC = {
    "dark": {
        # Halo layers, bottom to top. Each is a circular radial gradient:
        # (centre dx, centre dy, radius, colour, peak opacity); the opacity
        # falls off as peak * (1 - t^2)^1.5, t = distance / radius (see FALLOFF)
        "layers": [
            (0.00, 0.00, 1.85, "#a90533", 0.62),
            (-0.22, -0.20, 1.60, "#ff3366", 0.80),
            (0.30, -0.04, 1.50, "#a78bfa", 0.70),
            (0.06, 0.40, 1.45, "#22d3ee", 0.70),
        ],
        # edge glow hugging the ring, like CSS drop-shadow(0 0 blur colour):
        # (blur sigma, colour, opacity)
        "edge": (0.10, "#ff3366", 0.55),
        # drop shadows: (dy, blur sigma, colour, opacity)
        "shadows": [(0.05, 0.07, "#000000", 0.45)],
        # rim highlight just outside the black ring: (width, top opacity)
        "rim": (0.018, 0.30),
    },
    "light": {
        "layers": [
            (0.00, 0.00, 1.80, "#a90533", 0.22),
            (-0.22, -0.20, 1.55, "#d6224f", 0.44),
            (0.30, -0.04, 1.45, "#8b5cf6", 0.40),
            (0.06, 0.40, 1.40, "#0891b2", 0.40),
        ],
        "edge": (0.10, "#a90533", 0.26),
        "shadows": [(0.04, 0.035, "#141828", 0.30), (0.12, 0.16, "#a90533", 0.22)],
        "rim": None,
    },
}
# stops of the falloff (1 - t^2)^1.5: zero slope at the rim, so no visible edge
FALLOFF = [(t, round((1 - t * t) ** 1.5, 4)) for t in (0.0, 0.2, 0.4, 0.6, 0.75, 0.9, 1.0)]
EXTENT = 1.95  # halo canvas half-size, in R: clear space of 0.95R around the mark
# Compact halo for small placements (mark under ~64 px): every layer's dx, dy and
# radius times COMPACT_SCALE; it then fits a clear space of 0.55R.
COMPACT_SCALE, COMPACT_EXTENT = 0.8, 1.55


def mark_inner(path):
    """The <svg> body of a master file, without the root element and <title>."""
    with open(path, encoding="utf-8") as fh:
        return mark_inner_text(fh.read())


def halo_defs_and_layers(p, theme, cx, cy, R):
    """SVG <defs> and the layers drawn under the mark, centred at (cx, cy)."""
    s = SPEC[theme]
    ext = EXTENT * R
    defs, under = [], []

    # 1. halo: offset radial gradients in the brand colours
    for k, (dx, dy, rad, col, peak) in enumerate(s["layers"]):
        gx, gy, gr = cx + dx * R, cy + dy * R, rad * R
        st = "".join(f'<stop offset="{o:g}" stop-color="{col}" stop-opacity="{peak * f:.3f}"/>' for o, f in FALLOFF)
        defs.append(f'<radialGradient id="{p}h{k}" gradientUnits="userSpaceOnUse" cx="{gx:.2f}" cy="{gy:.2f}" r="{gr:.2f}">{st}</radialGradient>')
        under.append(f'<circle cx="{gx:.2f}" cy="{gy:.2f}" r="{gr:.2f}" fill="url(#{p}h{k})"/>')

    # 2. edge glow and drop shadows, each a blurred disc the size of the mark
    eb, ec, eo = s["edge"]
    for k, (dy, blur, col, op) in enumerate([(0.0, eb, ec, eo)] + s["shadows"]):
        pad = 4 * blur * R + dy * R
        defs.append(f'<filter id="{p}sh{k}" filterUnits="userSpaceOnUse" x="{cx - R - pad:.2f}" y="{cy - R - pad:.2f}" width="{2 * (R + pad):.2f}" height="{2 * (R + pad):.2f}">'
                    f'<feGaussianBlur stdDeviation="{blur * R:.2f}"/></filter>')
        under.append(f'<circle cx="{cx:.2f}" cy="{cy + dy * R:.2f}" r="{R:.2f}" fill="{col}" fill-opacity="{op}" filter="url(#{p}sh{k})"/>')

    over = []
    # 3. rim highlight: a hairline just outside the black ring, lit from the top
    if s["rim"]:
        w, op = s["rim"]
        defs.append(f'<linearGradient id="{p}rim" gradientUnits="userSpaceOnUse" x1="0" y1="{cy - R:.2f}" x2="0" y2="{cy + R:.2f}">'
                    f'<stop offset="0" stop-color="#fff" stop-opacity="{op}"/><stop offset="0.5" stop-color="#fff" stop-opacity="0"/></linearGradient>')
        over.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{R + w * R / 2:.2f}" fill="none" stroke="url(#{p}rim)" stroke-width="{w * R:.2f}"/>')
    return defs, under, over


def svg_doc(view, title, defs, body):
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{view}" role="img" aria-label="{title}">'
            f'<title>{title}</title><defs>{"".join(defs)}</defs>{body}</svg>\n')


def mark_glow(theme, mark):
    R, cx, cy = 108.0, 100.0, 100.0
    defs, under, over = halo_defs_and_layers("g", theme, cx, cy, R)
    ext = EXTENT * R
    view = f"{cx - ext:g} {cy - ext:g} {2 * ext:g} {2 * ext:g}"
    return svg_doc(view, "Nerlnet", defs, "".join(under) + f"<g>{mark}</g>" + "".join(over))


def logo_glow(theme, logo_body):
    # geometry of nerlnet-logo.svg: mark group translate(89.693 13.513) scale(1.70037)
    k = 1.70037
    cx, cy, R = 89.693 + 100 * k, 13.513 + 100 * k, 108 * k
    defs, under, over = halo_defs_and_layers("g", theme, cx, cy, R)
    mark_g = re.search(r"<g transform=.*?</g>", logo_body, flags=re.S).group(0)
    words = logo_body.replace(mark_g, "")
    plate = ""
    if theme == "dark":
        # NERL is black: on dark grounds the wordmark sits on a white plate
        defs.append('<filter id="gplate" filterUnits="userSpaceOnUse" x="-80" y="330" width="680" height="220">'
                    '<feDropShadow dx="0" dy="8" stdDeviation="14" flood-color="#000" flood-opacity="0.5"/></filter>')
        # the plate starts below the ring (mark bottom at y 367.2) and pads the wordmark by ~16 units
        plate = ('<rect x="-24" y="377" width="568" height="109" rx="22" fill="#ffffff" fill-opacity="0.96" filter="url(#gplate)"/>'
                 '<rect x="-23.5" y="377.5" width="567" height="108" rx="21.5" fill="none" stroke="#a90533" stroke-opacity="0.22"/>')
    ext = EXTENT * R
    top = cy - ext
    x0, x1 = min(cx - ext, -60), max(cx + ext, 580)
    y1 = 540  # room for the plate's shadow
    view = f"{x0:.2f} {top:.2f} {x1 - x0:.2f} {y1 - top:.2f}"
    return svg_doc(view, "Nerlnet", defs, "".join(under) + mark_g + "".join(over) + plate + words)


ICON_MARK = 0.68  # mark diameter as a fraction of the icon tile


def icon_tile(size, glow_svg):
    """Opaque dark tile with the glowing mark centred (iOS rounds the corners)."""
    body = mark_inner_text(glow_svg)
    R = ICON_MARK * size / 2
    k = R / 108
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {size} {size}">'
            '<defs><radialGradient id="tile" cx="0.5" cy="0.38" r="0.75">'
            '<stop offset="0" stop-color="#16141f"/><stop offset="1" stop-color="#07070a"/></radialGradient></defs>'
            f'<rect width="{size}" height="{size}" fill="url(#tile)"/>'
            f'<g transform="translate({size / 2} {size / 2}) scale({k:.5f}) translate(-100 -100)">{body}</g></svg>\n')


def mark_inner_text(svg):
    body = re.sub(r"^.*?<svg[^>]*>", "", svg, flags=re.S)
    body = re.sub(r"</svg>\s*$", "", body)
    return re.sub(r"<title>.*?</title>", "", body).strip()


OG_HTML = """<!DOCTYPE html><html><head><meta charset="utf-8"><style>
@font-face{{font-family:Inter;font-weight:400;src:url("{a}/fonts/Inter-Regular.woff2") format("woff2")}}
@font-face{{font-family:Inter;font-weight:600;src:url("{a}/fonts/Inter-SemiBold.woff2") format("woff2")}}
@font-face{{font-family:JBM;src:url("{a}/fonts/JetBrainsMono-Regular.woff2") format("woff2")}}
html,body{{margin:0;width:1200px;height:630px;overflow:hidden}}
body{{background:radial-gradient(900px 600px at 18% 40%,rgba(169,5,51,.20),transparent 60%),
  radial-gradient(700px 500px at 100% 110%,rgba(34,211,238,.08),transparent 60%),#07070a;
  font-family:Inter,sans-serif;color:#eeeff4;position:relative}}
.bar{{position:absolute;left:0;top:0;bottom:0;width:10px;background:linear-gradient(#ff3366,#a90533)}}
.wm{{position:absolute;width:820px;height:820px;right:-250px;bottom:-330px;
  background:url("{a}/nerlnet-mark.svg") center/contain no-repeat;opacity:.05}}
.logo{{position:absolute;left:28px;top:50%;transform:translateY(-50%);height:560px}}
.txt{{position:absolute;left:600px;top:150px;width:540px}}
h1{{margin:0;font-weight:600;font-size:52px;line-height:1.08;letter-spacing:-.035em}}
h1 em{{font-style:normal;background:linear-gradient(100deg,#ff3366 0%,#ff7b9a 45%,#22d3ee 100%);
  -webkit-box-decoration-break:clone;box-decoration-break:clone;
  -webkit-background-clip:text;background-clip:text;color:transparent}}
p{{margin:26px 0 0;font-size:23px;line-height:1.5;color:#c7c9d4}}
.foot{{position:absolute;left:600px;bottom:72px;font-family:JBM,monospace;font-size:16.5px;color:#8a8d9e}}
</style></head><body><div class="wm"></div><div class="bar"></div>
<img class="logo" src="{a}/nerlnet-logo-glow.svg" alt="">
<div class="txt"><h1>Distributed machine learning, <em>on real devices.</em></h1>
<p>Design, deploy and measure distributed and federated learning on one machine or across edge devices.</p></div>
<div class="foot">open source &#183; GPL-3.0 &#183; github.com/leondavi/NErlNet</div></body></html>
"""

CHROME_CANDIDATES = [
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "google-chrome", "google-chrome-stable", "chromium", "chromium-browser",
]


def find_chrome():
    for c in CHROME_CANDIDATES:
        path = c if os.path.isabs(c) else shutil.which(c)
        if path and os.path.exists(path):
            return path
    return None


def optimise(png):
    # pngquant's dithered palette keeps the halo free of banding (PSNR ~46 dB on og-image)
    if shutil.which("pngquant"):
        subprocess.run(["pngquant", "--quality", "90-100", "--speed", "1", "--force",
                        "--output", png, png], check=True)
    if shutil.which("oxipng"):
        subprocess.run(["oxipng", "-q", "-o", "4", "--strip", "safe", png], check=True)


def render_pngs(out):
    glow = open(os.path.join(out, "nerlnet-mark-glow.svg"), encoding="utf-8").read()
    with tempfile.TemporaryDirectory() as tmp:
        tile = os.path.join(tmp, "tile.svg")
        with open(tile, "w", encoding="utf-8") as fh:
            fh.write(icon_tile(512, glow))
        for name, px in (("apple-touch-icon.png", 180), ("icon-512.png", 512)):
            dst = os.path.join(out, name)
            subprocess.run(["rsvg-convert", "-w", str(px), "-h", str(px), "-b", "#07070a", tile, "-o", dst], check=True)
            optimise(dst)
            print("wrote", dst)
        chrome = find_chrome()
        if not chrome:
            print("skipped og-image.png: Google Chrome not found")
            return
        page = os.path.join(tmp, "og.html")
        with open(page, "w", encoding="utf-8") as fh:
            fh.write(OG_HTML.format(a="file://" + out))
        dst = os.path.join(out, "og-image.png")
        subprocess.run([chrome, "--headless=new", "--disable-gpu", "--hide-scrollbars",
                        "--allow-file-access-from-files", "--force-device-scale-factor=1",
                        "--window-size=1200,630", "--virtual-time-budget=3000",
                        "--screenshot=" + dst, "file://" + page],
                       check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        optimise(dst)
        print("wrote", dst)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default=ASSETS)
    ap.add_argument("--png", action="store_true", help="also render the raster icons and og-image")
    a = ap.parse_args()
    mark = mark_inner(os.path.join(ASSETS, "nerlnet-mark.svg"))
    logo = mark_inner(os.path.join(ASSETS, "nerlnet-logo.svg"))
    outs = {
        "nerlnet-mark-glow.svg": mark_glow("dark", mark),
        "nerlnet-mark-glow-light.svg": mark_glow("light", mark),
        "nerlnet-logo-glow.svg": logo_glow("dark", logo),
        "nerlnet-logo-glow-light.svg": logo_glow("light", logo),
    }
    for name, text in outs.items():
        with open(os.path.join(a.out, name), "w", encoding="utf-8") as fh:
            fh.write(text)
        print("wrote", os.path.join(a.out, name))
    if a.png:
        render_pngs(os.path.abspath(a.out))


if __name__ == "__main__":
    main()
