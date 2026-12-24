"""Shared visual language of the Nerlnet documentation figures.

One geometry, two themes: a figure is drawn once with theme-neutral CSS
classes and colour tokens (``@name@``) and rendered to a light and a dark SVG.
The palette follows docs/assets/nerlnet-architecture-*.svg (official crimson
#A90533 as the only red, calm neutrals, teal for data) and the entity bubbles
follow the half-transparent bubble spheres of NerlDesigner and NerlWorld
(src_rs/nerl_theme/src/sphere.rs).

Author: David Leon
"""
import colorsys
import math
import os
import re
from xml.sax.saxutils import escape

SANS = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Inter, Roboto, 'Helvetica Neue', Arial, sans-serif"
MONO = "ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, 'Liberation Mono', monospace"
CRIMSON = "#A90533"

THEMES = {
    "light": dict(
        dark=False,
        bg="#FFFFFF", bg_stroke="#E4E4E9", panel="#F6F6F8", panel_stroke="#E7E7EC",
        card="#FFFFFF", card_stroke="#DCDCE2", chip="#F3F3F6", chip_stroke="#E1E1E7",
        ink="#111114", ink2="#55585F", ink3="#80838B",
        crimson=CRIMSON, crimson_text=CRIMSON, crimson_tint="#FBEBEF", crimson_tint_stroke="#EFC3CF",
        teal="#0D7C86", teal_tint="#E4F3F4", teal_tint_stroke="#B9DFE2",
        violet="#6D28D9", violet_tint="#F1ECFD", violet_tint_stroke="#D8CCF7",
        result="#3A3D45", tube="#DDE0E6", tube_sheen="#FFFFFF",
        muted="#9DA0A8", plate="#FFFFFF",
        shadow="#141828", shadow_op="0.10", bub_shadow_op="0.16",
        body_c="0.18", body_m="0.26", body_e="0.55", fres_a="0", irid_a="0.30",
        window_a="0.95", glint_a="0.70", core_a="0.92", outline_a="0.62",
        bg_top="#FFFFFF", bg_bot="#F5F6F9", vig="#8A97AB", vig_a="0.10", grid_dot="#C9CED8", grid_a="0.55",
        bloom_a="0.22", glow_a="0.28", card_hi="#FFFFFF", card_hi_a="0.9", dev="#9AA7B8",
    ),
    "dark": dict(
        dark=True,
        bg="#0E1015", bg_stroke="#232733", panel="#141720", panel_stroke="#232835",
        card="#1A1E28", card_stroke="#2D3342", chip="#222735", chip_stroke="#323949",
        ink="#F2F3F5", ink2="#A9AEBA", ink3="#7E8494",
        crimson=CRIMSON, crimson_text="#F06A8C", crimson_tint="#2A0E16", crimson_tint_stroke="#6E1230",
        teal="#45C3C9", teal_tint="#122B30", teal_tint_stroke="#1F4D54",
        violet="#A78BFA", violet_tint="#211A36", violet_tint_stroke="#3E3266",
        result="#C9CDD6", tube="#2A303D", tube_sheen="#3B4354",
        muted="#5F6577", plate="#0E1015",
        shadow="#000000", shadow_op="0.35", bub_shadow_op="0.50",
        body_c="0.24", body_m="0.32", body_e="0.62", fres_a="0.55", irid_a="0.34",
        window_a="0.85", glint_a="0.55", core_a="0.90", outline_a="0.70",
        bg_top="#121722", bg_bot="#0B0E14", vig="#000000", vig_a="0.45", grid_dot="#2A3142", grid_a="0.6",
        bloom_a="0.38", glow_a="0.45", card_hi="#FFFFFF", card_hi_a="0.07", dev="#56637A",
    ),
}

# Entity kinds: the sphere colours of the apps (nerl_theme palette::role).
# The glyph is ink on light hues and white on deep hues (4.5:1 on the core disc).
KINDS = {
    "main":   dict(col=CRIMSON,   glyph="#FFFFFF", icon="server"),
    "api":    dict(col=CRIMSON,   glyph="#FFFFFF", icon="api"),
    "router": dict(col="#94A3B8", glyph="#0A0B10", icon="router"),
    "source": dict(col="#22D3EE", glyph="#0A0B10", icon="wave"),
    "client": dict(col="#1F5BE0", glyph="#FFFFFF", icon="client"),
    "worker": dict(col="#F59E0B", glyph="#0A0B10", icon="nn"),
    "fed":    dict(col="#8B5CF6", glyph="#FFFFFF", icon="nn"),
    "device": dict(col="#64748B", glyph="#FFFFFF", icon="server"),
}

# ---------------------------------------------------------------- text metrics
_FONT_PATHS = {
    "regular": ["/System/Library/Fonts/Supplemental/Arial.ttf",
                "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf",
                "/usr/share/fonts/liberation/LiberationSans-Regular.ttf",
                "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"],
    "bold": ["/System/Library/Fonts/Supplemental/Arial Bold.ttf",
             "/usr/share/fonts/truetype/liberation/LiberationSans-Bold.ttf",
             "/usr/share/fonts/liberation/LiberationSans-Bold.ttf",
             "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"],
    "mono": ["/System/Library/Fonts/Menlo.ttc", "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"],
}
_font_cache = {}


def _font(kind, size):
    key = (kind, size)
    if key not in _font_cache:
        f = None
        try:
            from PIL import ImageFont
            for p in _FONT_PATHS[kind]:
                if os.path.exists(p):
                    f = ImageFont.truetype(p, size)
                    break
        except Exception:  # Pillow missing: fall back to an estimate
            f = None
        _font_cache[key] = f
    return _font_cache[key]


def text_width(s, size, bold=False, mono=False, spacing=0.0):
    """Conservative label width (Arial metrics are wider than SF and Segoe UI)."""
    kind = "mono" if mono else ("bold" if bold else "regular")
    f = _font(kind, 64)
    if f is not None:
        w = f.getlength(s) * size / 64
    else:
        w = len(s) * size * (0.61 if mono else (0.6 if bold else 0.55))
    return w + spacing * len(s)


# ---------------------------------------------------------------- icons (24x24 line icons)
ICONS = {
    "designer": '<circle cx="5" cy="6" r="2.6"/><circle cx="19" cy="6" r="2.6"/><circle cx="12" cy="18" r="2.6"/>'
                '<path d="M7.4 7.3L10.4 15.8M16.6 7.3L13.6 15.8M7.6 6H16.4"/>',
    "file": '<path d="M6 2.8h8l4.5 4.5v13.9H6z"/><path d="M14 2.8v4.5h4.5"/>'
            '<path d="M10.2 11.3q-1.4 0-1.4 1.4v.6q0 .9-.9 .9q.9 0 .9.9v.6q0 1.4 1.4 1.4M13.8 11.3q1.4 0 1.4 1.4v.6q0 .9.9.9q-.9 0-.9.9v.6q0 1.4-1.4 1.4"/>',
    "doc": '<path d="M6 2.8h8l4.5 4.5v13.9H6z"/><path d="M14 2.8v4.5h4.5M9 12h6M9 15.5h6"/>',
    "folder": '<path d="M3 6.5q0-1.5 1.5-1.5h4.6l2 2.2h8.4q1.5 0 1.5 1.5v9.8q0 1.5-1.5 1.5h-15Q3 20 3 18.5z"/><path d="M3 10h18"/>',
    "globe": '<circle cx="12" cy="12" r="9"/><path d="M3 12h18M12 3q4.2 4.2 4.2 9T12 21q-4.2-4.2-4.2-9T12 3z"/>',
    "api": '<rect x="2.8" y="4" width="18.4" height="16" rx="3"/><path d="M7 10l2.6 2.2L7 14.4M12 15h5"/>',
    "chart": '<path d="M3.5 3.5v17h17"/><path d="M7 15.5l3.6-4.4 3 2.6 5.4-6.7"/>',
    "server": '<rect x="3.5" y="3.5" width="17" height="6" rx="2"/><rect x="3.5" y="14.5" width="17" height="6" rx="2"/>'
              '<path d="M7 6.5h.01M7 17.5h.01M11 6.5h5M11 17.5h5"/>',
    "table": '<rect x="3.5" y="4.5" width="17" height="15" rx="2.5"/><path d="M3.5 9.5h17M3.5 14.5h17M9.5 9.5v10"/>',
    "wave": '<path d="M2.5 12q2.4-7 4.75 0t4.75 0 4.75 0 4.75 0"/>',
    "sensor": '<rect x="3" y="8" width="13" height="10" rx="2.2"/><path d="M16 11.5l5-2.8v8.6l-5-2.8"/>'
              '<path d="M6.5 4.8q3-2 6 0"/><circle cx="9.5" cy="13" r="2.2"/>',
    "router": '<path d="M12 3v18M3 12h18"/><path d="M9 5.6L12 3l3 2.6M9 18.4L12 21l3-2.6M5.6 9L3 12l2.6 3M18.4 9L21 12l-2.6 3"/>',
    "client": '<rect x="5" y="5" width="14" height="14" rx="3"/><rect x="9" y="9" width="6" height="6" rx="1.2"/>'
              '<path d="M9 2.5v2.5M15 2.5v2.5M9 19v2.5M15 19v2.5M2.5 9h2.5M2.5 15h2.5M19 9h2.5M19 15h2.5"/>',
    "nn": '<circle cx="4.5" cy="7" r="2"/><circle cx="4.5" cy="17" r="2"/><circle cx="12" cy="4.8" r="2"/>'
          '<circle cx="12" cy="12" r="2"/><circle cx="12" cy="19.2" r="2"/><circle cx="19.5" cy="12" r="2"/>'
          '<path d="M6.4 7.6l3.7 4M6.4 16.4l3.7-4M6.3 6.2l3.8-1M6.3 17.8l3.8 1M14 5.6l3.8 5.4M14 12h3.5M14 18.4l3.8-5.4"/>',
    "merge": '<circle cx="15" cy="12" r="3.2"/><path d="M3 4.5l8.6 6M3 19.5l8.6-6M3 12h8.6M18.2 12H21"/>',
    "image": '<rect x="3" y="4" width="18" height="16" rx="2.5"/><circle cx="8.5" cy="9.5" r="1.8"/><path d="M3.5 17.5l5-5 4 4 2.5-2.5 5.5 5"/>',
    "lock": '<rect x="4.5" y="10.5" width="15" height="10" rx="2.4"/><path d="M8 10.5V7.8a4 4 0 0 1 8 0v2.7"/>',
    "clock": '<circle cx="12" cy="12" r="8.8"/><path d="M12 7v5.2l3.4 2"/>',
    "camera": '<path d="M3 8.2q0-1.6 1.6-1.6h2.6L8.8 4.4h6.4l1.6 2.2h2.6Q21 6.6 21 8.2v9.4q0 1.6-1.6 1.6H4.6Q3 19.2 3 17.6z"/><circle cx="12" cy="12.6" r="3.6"/>',
    "check": '<circle cx="12" cy="12" r="8.8"/><path d="M8 12.3l2.7 2.7L16.2 9.4"/>',
    "stack": '<path d="M12 3.2l8.8 4.4L12 12 3.2 7.6z"/><path d="M3.2 12L12 16.4 20.8 12M3.2 16.4L12 20.8l8.8-4.4"/>',
    "cpu": '<rect x="6" y="6" width="12" height="12" rx="2"/><path d="M9.5 9.5h5v5h-5z"/>'
           '<path d="M9 3v3M15 3v3M9 18v3M15 18v3M3 9h3M3 15h3M18 9h3M18 15h3"/>',
    "log": '<rect x="4" y="3.5" width="16" height="17" rx="2.5"/><path d="M8 8h8M8 11.5h8M8 15h5"/>',
    "gear": '<circle cx="12" cy="12" r="3"/><path d="M12 2.8v3M12 18.2v3M2.8 12h3M18.2 12h3M5.5 5.5l2.1 2.1M16.4 16.4l2.1 2.1M5.5 18.5l2.1-2.1M16.4 7.6l2.1-2.1"/>',
    "plug": '<path d="M9 3v5M15 3v5M6.5 8h11v3.5a5.5 5.5 0 0 1-11 0z"/><path d="M12 17v4"/>',
    "bars": '<path d="M5 20V11M10 20V5M15 20v-7M20 20V8"/>',
    "tool": '<path d="M14.5 6.5a4 4 0 0 0-5.3 5.2L3.8 17.1a1.6 1.6 0 0 0 2.3 2.3l5.4-5.4a4 4 0 0 0 5.2-5.3l-2.4 2.4-2.2-.6-.6-2.2z"/>',
    "box": '<path d="M12 3l8 4.2v9.6L12 21l-8-4.2V7.2z"/><path d="M4 7.2l8 4.2 8-4.2M12 11.4V21"/>',
    "play": '<circle cx="12" cy="12" r="8.8"/><path d="M10 8.5l5.5 3.5-5.5 3.5z"/>',
    "stop": '<circle cx="12" cy="12" r="8.8"/><rect x="9" y="9" width="6" height="6" rx="1"/>',
}

MARKERS = {"ctl": "aR", "ctlS": "aR", "err": "aR", "dat": "aT", "datD": "aT", "res": "aG", "resD": "aG",
           "fed": "aV", "fedD": "aV", "neu": "aN", "tmo": "aM", "lnkA": "aN"}


def fmt(v):
    """Compact number formatting for SVG attributes."""
    if isinstance(v, float):
        s = f"{v:.2f}".rstrip("0").rstrip(".")
        return "0" if s in ("-0", "") else s
    return str(v)


class Figure:
    """A theme-neutral drawing. Elements are SVG strings that use CSS classes
    and ``@token@`` colour placeholders resolved per theme in :meth:`render`."""

    LAYERS = ("bg", "under", "links", "main", "over", "labels", "top")

    def __init__(self, slug, title, desc, width=960, height=600):
        self.slug, self.title, self.desc = slug, title, desc
        self.w, self.h = width, height
        self.layers = {k: [] for k in self.LAYERS}
        self.uid = "f" + re.sub(r"[^a-z0-9]", "", slug.lower())[-14:]
        self.plate = "plate"  # label plate class: match the surface the labels sit on

    # ------------------------------------------------------------ low level
    def add(self, s, layer="main"):
        self.layers[layer].append(s)

    def text(self, x, y, s, cls="body", anchor=None, layer="labels", extra=""):
        a = f' text-anchor="{anchor}"' if anchor and anchor != "start" else ""
        sp = ' xml:space="preserve"' if "  " in s or s.startswith(" ") else ""
        self.add(f'<text x="{fmt(x)}" y="{fmt(y)}" class="{cls}"{a}{sp}{extra}>{escape(s)}</text>', layer)

    def rich(self, x, y, parts, cls="body", anchor=None, layer="labels"):
        """parts: list of (text, css class or None)."""
        a = f' text-anchor="{anchor}"' if anchor and anchor != "start" else ""
        inner = "".join(f'<tspan class="{c}">{escape(t)}</tspan>' if c else escape(t) for t, c in parts)
        self.add(f'<text x="{fmt(x)}" y="{fmt(y)}" class="{cls}"{a} xml:space="preserve">{inner}</text>', layer)

    def rect(self, x, y, w, h, cls, rx=12, layer="main", extra=""):
        self.add(f'<rect x="{fmt(x)}" y="{fmt(y)}" width="{fmt(w)}" height="{fmt(h)}" rx="{fmt(rx)}" class="{cls}"{extra}/>', layer)

    def circle(self, x, y, r, cls, layer="main"):
        self.add(f'<circle cx="{fmt(x)}" cy="{fmt(y)}" r="{fmt(r)}" class="{cls}"/>', layer)

    def path(self, d, cls, layer="links", marker=None, extra=""):
        m = f' marker-end="url(#{self.uid}-{marker})"' if marker else ""
        self.add(f'<path d="{d}" class="{cls}"{m}{extra}/>', layer)

    def icon(self, name, x, y, size=20, cls="ic", layer="main"):
        s = size / 24
        self.add(f'<g class="{cls}" transform="translate({fmt(x)} {fmt(y)}) scale({s:.3f})">{ICONS[name]}</g>', layer)

    def icon_chip(self, name, x, y, size=40, tone="R", layer="main"):
        """A rounded tinted square holding a line icon (tone: R crimson, T teal, V violet, N neutral)."""
        cls = {"R": "chipR", "T": "chipT", "V": "chipV", "N": "chip"}[tone]
        icls = {"R": "icR", "T": "icT", "V": "icV", "N": "ic"}[tone]
        self.rect(x, y, size, size, cls, rx=size * 0.28, layer=layer)
        isz = size * 0.52
        self.icon(name, x + (size - isz) / 2, y + (size - isz) / 2, isz, icls, layer)

    # ------------------------------------------------------------ frame & header
    def frame(self, eyebrow=None, title=None, legend=None, legend_y=None):
        u = self.uid
        self.add(f'<rect x="0.5" y="0.5" width="{self.w - 1}" height="__H1__" rx="18" fill="url(#{u}-bgg)"/>'
                 f'<rect x="0.5" y="0.5" width="{self.w - 1}" height="__H1__" rx="18" fill="url(#{u}-dots)"/>'
                 f'<rect x="0.5" y="0.5" width="{self.w - 1}" height="__H1__" rx="18" fill="url(#{u}-vig)"/>'
                 f'<rect x="0.5" y="0.5" width="{self.w - 1}" height="__H1__" rx="18" class="bgline"/>', "bg")
        if eyebrow:
            self.text(28, 36, eyebrow.upper(), "eyebrow")
        if title:
            self.text(28, 60, title, "h1")
        if legend:
            self.legend(legend, self.w - 28, legend_y or (36 if not title else 56))

    def legend(self, items, right, y, anchor="end"):
        """items: (kind, label); kinds are the arrow classes, 'lnk', 'state', 'tstate', 'init', 'final'."""
        ws = [36 + text_width(s, 13.5) + 18 for _, s in items]
        x = right - sum(ws) + 18 if anchor == "end" else right
        g = []
        for (k, s), wd in zip(items, ws):
            if k in MARKERS and k != "lnkA":
                g.append(f'<path d="M{fmt(x)} {fmt(y)}h24" class="{k}" marker-end="url(#{self.uid}-{MARKERS[k]})"/>')
            elif k == "lnk":
                g.append(f'<path d="M{fmt(x)} {fmt(y)}h26" class="tube"/><path d="M{fmt(x)} {fmt(y)}h26" class="tubeS"/>')
            elif k == "state":
                g.append(f'<rect x="{fmt(x)}" y="{fmt(y - 8)}" width="26" height="16" rx="8" class="legS"/>')
            elif k == "tstate":
                g.append(f'<rect x="{fmt(x)}" y="{fmt(y - 8)}" width="26" height="16" rx="8" class="tstate"/>')
            elif k == "init":
                g.append(f'<circle cx="{fmt(x + 12)}" cy="{fmt(y)}" r="6" class="init"/>')
            elif k == "note":
                g.append(f'<rect x="{fmt(x)}" y="{fmt(y - 8)}" width="26" height="16" rx="5" class="note"/>')
            g.append(f'<text x="{fmt(x + 32)}" y="{fmt(y + 4)}" class="small">{escape(s)}</text>')
            x += wd
        self.add('<g aria-hidden="true">' + "".join(g) + "</g>", "top")

    # ------------------------------------------------------------ building blocks
    def card(self, x, y, w, h, cls="card", rx=14, shadow=True, layer="main"):
        self.rect(x, y, w, h, cls, rx, layer, extra=f' filter="url(#{self.uid}-sh)"' if shadow else "")
        if cls == "card":  # a glass edge along the top
            self.add(f'<path d="M{fmt(x + rx)} {fmt(y + .8)}H{fmt(x + w - rx)}" stroke="@card_hi@" stroke-opacity="@card_hi_a@" '
                     f'stroke-width="1.2"/>', layer)

    def pill(self, x, y, s, cls="chip", tcls="tag", h=22, pad=10, anchor="start", layer="main", mono=False):
        """A chip with text, (x, y) its top-left (or top-centre / top-right). Returns its width."""
        w = text_width(s, 13, bold=not mono, mono=mono) + 2 * pad
        x0 = x - w / 2 if anchor == "middle" else (x - w if anchor == "end" else x)
        self.rect(x0, y, w, h, cls, rx=h / 2, layer=layer)
        self.text(x0 + w / 2, y + h / 2 + 4.5, s, tcls, "middle", layer=layer)
        return w

    def plate_text(self, x, y, s, cls="lbl", anchor="middle", size=14, bold=False, mono=False, pad=4,
                   layer="labels", plate=None):
        """Text on a background plate (keeps labels readable where lines pass)."""
        w = text_width(s, size, bold=bold, mono=mono)
        x0 = x - w / 2 if anchor == "middle" else (x - w if anchor == "end" else x)
        self.add(f'<rect x="{fmt(x0 - pad)}" y="{fmt(y - size + 0.5)}" width="{fmt(w + 2 * pad)}" height="{fmt(size + 5)}" '
                 f'rx="5" class="{plate or self.plate}"/>', layer)
        self.text(x, y, s, cls, anchor, layer=layer)
        return w

    def plate_lines(self, x, y, lines, anchor="middle", lh=16, pad=5, layer="labels", plate=None):
        """Several lines (text, cls, size, bold, mono) on one plate."""
        ws = [text_width(t, sz, bold=b, mono=m) for t, _, sz, b, m in lines]
        w = max(ws)
        x0 = x - w / 2 if anchor == "middle" else (x - w if anchor == "end" else x)
        h = lh * len(lines)
        self.add(f'<rect x="{fmt(x0 - pad)}" y="{fmt(y - lines[0][2] - 1)}" width="{fmt(w + 2 * pad)}" '
                 f'height="{fmt(h + 4)}" rx="6" class="{plate or self.plate}"/>', layer)
        for i, (t, c, *_) in enumerate(lines):
            self.text(x, y + i * lh, t, c, anchor, layer=layer)

    def badge(self, x, y, n, r=11, cls="badge", layer="main"):
        self.circle(x, y, r, cls, layer)
        self.text(x, y + 4, str(n), "num", "middle", layer=layer)

    def bubble(self, cx, cy, r, kind, name=None, tag=None, label="below", icon=None, layer="main",
               name_cls="h3", tag_cls="tag", mono_name=False):
        """Half-transparent bubble sphere (an entity) with an optional label."""
        k = KINDS[kind]
        u = self.uid
        g = ['<g>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r * 2.2)}" fill="url(#{u}-bloom-{kind})" opacity="@bloom_a@"/>',
             f'<ellipse cx="{fmt(cx)}" cy="{fmt(cy + r * 0.98)}" rx="{fmt(r * 0.8)}" ry="{fmt(r * 0.18)}" fill="@shadow@" '
             f'opacity="@bub_shadow_op@" filter="url(#{u}-blur)"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r)}" class="bubBase"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r)}" fill="url(#{u}-body-{kind})"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r)}" fill="url(#{u}-inner-{kind})"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r)}" fill="url(#{u}-fres)"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r * 0.92)}" fill="none" stroke="url(#{u}-irid-{kind})" '
             f'stroke-width="{fmt(max(1.2, r * 0.07))}" opacity="@irid_a@"/>',
             f'<ellipse cx="{fmt(cx - r * 0.36)}" cy="{fmt(cy - r * 0.5)}" rx="{fmt(r * 0.38)}" ry="{fmt(r * 0.16)}" '
             f'transform="rotate(-32 {fmt(cx - r * 0.36)} {fmt(cy - r * 0.5)})" fill="url(#{u}-win)" opacity="@window_a@"/>',
             f'<ellipse cx="{fmt(cx + r * 0.55)}" cy="{fmt(cy + r * 0.52)}" rx="{fmt(r * 0.11)}" ry="{fmt(r * 0.055)}" '
             f'transform="rotate(-42 {fmt(cx + r * 0.55)} {fmt(cy + r * 0.52)})" fill="#FFFFFF" opacity="@glint_a@"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r * 0.56)}" fill="{k["col"]}" opacity="@core_a@"/>',
             f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r - 0.5)}" fill="none" stroke="url(#{u}-rim-{kind})" stroke-width="1.1"/>']
        s = r * 0.6
        g.append(f'<g class="glyph" style="stroke:{k["glyph"]}" transform="translate({fmt(cx - s / 2)} {fmt(cy - s / 2)}) '
                 f'scale({s / 24:.3f})">{ICONS[icon or k["icon"]]}</g>')
        g.append("</g>")
        self.add("".join(g), layer)
        if not name:
            return
        ncls = name_cls + (" mn" if mono_name else "")
        if label == "below":
            self.plate_text(cx, cy + r + 21, name, ncls, "middle", size=15, bold=True, mono=mono_name, pad=3)
            if tag:
                self.plate_text(cx, cy + r + 38, tag, tag_cls, "middle", size=13, pad=3)
        elif label == "above":
            self.plate_text(cx, cy - r - (28 if tag else 11), name, ncls, "middle", size=15, bold=True, mono=mono_name, pad=3)
            if tag:
                self.plate_text(cx, cy - r - 11, tag, tag_cls, "middle", size=13, pad=3)
        elif label in ("right", "left"):
            sx = cx + r + 10 if label == "right" else cx - r - 10
            an = "start" if label == "right" else "end"
            self.text(sx, cy + (-2 if tag else 5), name, ncls, an)
            if tag:
                self.text(sx, cy + 15, tag, tag_cls, an)

    def tube(self, x1, y1, x2, y2, r1=0, r2=0, layer="links"):
        """Neutral connection (a conn_*.json link) between two bubbles, ending at the core discs."""
        d = math.hypot(x2 - x1, y2 - y1) or 1
        ux, uy = (x2 - x1) / d, (y2 - y1) / d
        a = (x1 + ux * r1 * 0.56, y1 + uy * r1 * 0.56)
        b = (x2 - ux * r2 * 0.56, y2 - uy * r2 * 0.56)
        self.tube_path(f"M{fmt(a[0])} {fmt(a[1])}L{fmt(b[0])} {fmt(b[1])}", layer)

    def tube_path(self, d, layer="links"):
        self.path(d, "tube", layer)
        self.path(d, "tubeS", layer)

    def arrow(self, pts, cls="dat", radius=10, both=False, layer="links", marker=True):
        """Polyline with rounded corners and an arrowhead in the class colour."""
        self.curve(rounded_path(pts, radius), cls, both, layer, marker)

    def curve(self, d, cls="dat", both=False, layer="links", marker=True):
        if cls in ("dat", "datD", "fed", "fedD"):
            g = "glowT" if cls.startswith("dat") else "glowV"
            self.add(f'<path d="{d}" class="{g}" filter="url(#{self.uid}-glow)"/>', layer)
        mk = MARKERS.get(cls, "aN")
        m = f' marker-end="url(#{self.uid}-{mk})"' if marker else ""
        s = f' marker-start="url(#{self.uid}-{mk})"' if both else ""
        self.add(f'<path d="{d}" class="{cls}"{m}{s}/>', layer)

    def packet(self, x, y, cls="pkt", layer="over"):
        """A small batch glyph centred on (x, y)."""
        self.add(f'<g transform="translate({fmt(x - 11)} {fmt(y - 8)})"><rect width="22" height="16" rx="4" class="{cls}"/>'
                 f'<rect x="5" y="4" width="2.4" height="8" rx="1" class="pktbar"/><rect x="9.8" y="4" width="2.4" height="8" rx="1" class="pktbar"/>'
                 f'<rect x="14.6" y="4" width="2.4" height="8" rx="1" class="pktbar"/></g>', layer)

    # ------------------------------------------------------------ illustration helpers
    def spark(self, x, y, tone="T", r=3.2, layer="over"):
        """A data pulse: a bright core with a soft bloom (tone T teal, V violet, R crimson)."""
        kind = {"T": "source", "V": "fed", "R": "main"}[tone]
        col = {"T": "@teal@", "V": "@violet@", "R": "@crimson@"}[tone]
        self.add(f'<circle cx="{fmt(x)}" cy="{fmt(y)}" r="{fmt(r * 4.2)}" fill="url(#{self.uid}-bloom-{kind})" opacity=".55"/>'
                 f'<circle cx="{fmt(x)}" cy="{fmt(y)}" r="{fmt(r)}" fill="{col}"/>'
                 f'<circle cx="{fmt(x - r * .25)}" cy="{fmt(y - r * .25)}" r="{fmt(r * .42)}" fill="#FFFFFF" opacity=".9"/>', layer)

    def model_chip(self, x, y, tone="V", w=34, h=22, layer="over"):
        """What travels between models: a small card with a neural-net glyph (weights)."""
        cls = {"V": "chipV", "T": "chipT", "N": "chip", "R": "chipR"}[tone]
        stroke = {"V": "@violet@", "T": "@teal@", "N": "@ink2@", "R": "@crimson_text@"}[tone]
        x0, y0 = x - w / 2, y - h / 2
        self.rect(x0, y0, w, h, cls, rx=6, layer=layer, extra=f' filter="url(#{self.uid}-sh)"')
        L = [(x0 + 8, y0 + 6), (x0 + 8, y0 + h / 2), (x0 + 8, y0 + h - 6)]
        M = [(x0 + w / 2, y0 + 8.5), (x0 + w / 2, y0 + h - 8.5)]
        R = [(x0 + w - 8, y0 + h / 2)]
        d = "".join(f"M{fmt(a[0])} {fmt(a[1])}L{fmt(b[0])} {fmt(b[1])}" for A, B in ((L, M), (M, R)) for a in A for b in B)
        dots = "".join(f'<circle cx="{fmt(p[0])}" cy="{fmt(p[1])}" r="1.7" fill="{stroke}"/>' for p in L + M + R)
        self.add(f'<path d="{d}" stroke="{stroke}" stroke-width=".8" opacity=".75"/>{dots}', layer)

    def device(self, kind, cx, top, w, layer="under", opacity=1.0):
        """Refined line-art device silhouette (laptop, board, phone, camera, edge, sensor, server, gateway), top-centred."""
        s = w / 100
        art = {
            "laptop": '<rect x="14" y="4" width="72" height="46" rx="5"/><rect x="20" y="10" width="60" height="34" rx="2"/>'
                      '<path d="M4 56h92l-6 8H10z"/>',
            "board": '<rect x="4" y="4" width="92" height="58" rx="6"/><rect x="38" y="20" width="24" height="24" rx="2"/>'
                     '<path d="M10 10h40M10 15h40" stroke-dasharray="2 2.6"/><rect x="72" y="14" width="18" height="12" rx="1.5"/>'
                     '<rect x="72" y="36" width="18" height="16" rx="1.5"/><circle cx="11" cy="56" r="2.2"/><circle cx="89" cy="56" r="2.2"/>',
            "edge": '<rect x="10" y="10" width="80" height="50" rx="7"/><path d="M18 10v-6M30 10v-6M42 10v-6M54 10v-6M66 10v-6M78 10v-6"/>'
                    '<rect x="30" y="22" width="40" height="26" rx="3"/><path d="M36 28h28M36 34h28M36 40h18"/>',
            "phone": '<rect x="31" y="2" width="38" height="70" rx="8"/><path d="M44 8h12"/><rect x="35" y="13" width="30" height="48" rx="2"/>',
            "camera": '<rect x="16" y="6" width="56" height="34" rx="6"/><path d="M72 16l18-9v32l-18-9"/><circle cx="44" cy="23" r="10"/>'
                      '<circle cx="44" cy="23" r="4"/><path d="M38 40l-8 22M50 40l8 22M26 62h36"/>',
            "sensor": '<rect x="26" y="28" width="48" height="40" rx="6"/><path d="M50 28V4M42 10q8-8 16 0M36 4q14-13 28 0"/>'
                      '<circle cx="40" cy="50" r="4"/><path d="M52 46h14M52 54h14"/>',
            "server": '<rect x="18" y="2" width="64" height="20" rx="4"/><rect x="18" y="26" width="64" height="20" rx="4"/>'
                      '<rect x="18" y="50" width="64" height="20" rx="4"/><path d="M26 12h.01M26 36h.01M26 60h.01M40 12h30M40 36h30M40 60h30"/>',
            "gateway": '<rect x="10" y="30" width="80" height="26" rx="6"/><path d="M26 30V8M74 30V8M20 43h.01M30 43h.01M44 43h36"/>',
        }[kind]
        self.add(f'<g class="dev" transform="translate({fmt(cx - 50 * s)} {fmt(top)}) scale({s:.4f})" stroke-width="{fmt(1.5 / s)}" '
                 f'opacity="{fmt(opacity)}">{art}</g>', layer)

    def ring_progress(self, cx, cy, r, frac, tone="V", layer="over"):
        """A thin progress ring (a round in progress), with tick marks."""
        col = {"V": "@violet@", "T": "@teal@", "R": "@crimson_text@"}[tone]
        a0 = -math.pi / 2
        a1 = a0 + 2 * math.pi * frac
        large = 1 if frac > .5 else 0
        ticks = "".join(f"M{fmt(cx + math.cos(a) * (r + 3))} {fmt(cy + math.sin(a) * (r + 3))}L{fmt(cx + math.cos(a) * (r + 5.5))} "
                        f"{fmt(cy + math.sin(a) * (r + 5.5))}" for a in [i * math.pi / 6 for i in range(12)])
        self.add(f'<circle cx="{fmt(cx)}" cy="{fmt(cy)}" r="{fmt(r)}" class="hair"/><path d="{ticks}" class="hair"/>'
                 f'<path d="M{fmt(cx)} {fmt(cy - r)}A{fmt(r)} {fmt(r)} 0 {large} 1 {fmt(cx + math.cos(a1) * r)} {fmt(cy + math.sin(a1) * r)}" '
                 f'fill="none" stroke="{col}" stroke-width="2.2" stroke-linecap="round"/>', layer)

    # ------------------------------------------------------------ state machine nodes
    def state(self, cx, cy, name, w=None, h=42, main=True, sub=None, kind="client", mono=True, layer="main", dot=True, size=14):
        """A state: a glassy bubble pill for main states, a dashed outline pill for transient ones.
        Returns the box (x0, y0, w, h)."""
        tw = text_width(name, 15.5, bold=True, mono=mono)
        if sub:
            tw = max(tw, text_width(sub, 13, bold=True))
        w = w or tw + (46 if main else 32)
        x0, y0 = cx - w / 2, cy - h / 2
        rr = h / 2
        u = self.uid
        if main:
            col = KINDS[kind]["col"]
            g = ['<g>',
                 f'<rect x="{fmt(x0 + 4)}" y="{fmt(y0 + 7)}" width="{fmt(w - 8)}" height="{fmt(h)}" rx="{fmt(rr)}" fill="@shadow@" '
                 f'opacity="@bub_shadow_op@" filter="url(#{u}-blur)"/>',
                 f'<rect x="{fmt(x0)}" y="{fmt(y0)}" width="{fmt(w)}" height="{fmt(h)}" rx="{fmt(rr)}" class="bubBase"/>',
                 f'<rect x="{fmt(x0)}" y="{fmt(y0)}" width="{fmt(w)}" height="{fmt(h)}" rx="{fmt(rr)}" fill="url(#{u}-pbody-{kind})"/>',
                 f'<rect x="{fmt(x0 + rr * 0.55)}" y="{fmt(y0 + 2.4)}" width="{fmt(w - rr * 1.1)}" height="{fmt(h * 0.4)}" '
                 f'rx="{fmt(h * 0.2)}" fill="url(#{u}-pwin)" opacity="@window_a@"/>',
                 f'<rect x="{fmt(x0 + 0.5)}" y="{fmt(y0 + 0.5)}" width="{fmt(w - 1)}" height="{fmt(h - 1)}" rx="{fmt(rr - 0.5)}" fill="none" '
                 f'stroke="url(#{u}-rim-{kind})" stroke-width="1.2"/>',
                 (f'<circle cx="{fmt(x0 + 17)}" cy="{fmt(cy)}" r="4.5" fill="{col}"/>' if dot else ""),
                 "</g>"]
            self.add("".join(g), layer)
            tx = cx + (7 if dot else 0)
        else:
            self.rect(x0, y0, w, h, "tstate", rx=rr, layer=layer)
            tx = cx
        ncls = ("stateN" if mono else "stateS") + (" st12" if size < 14 else "")
        if sub:
            self.text(tx, cy - 2, name, ncls, "middle", layer=layer)
            self.text(tx, cy + 14, sub, "tag", "middle", layer=layer)
        else:
            self.text(tx, cy + 5, name, ncls, "middle", layer=layer)
        return (x0, y0, w, h)

    def initial(self, x, y, layer="main"):
        self.circle(x, y, 7, "init", layer)

    def final(self, x, y, layer="main"):
        self.circle(x, y, 9.5, "finO", layer)
        self.circle(x, y, 5.5, "init", layer)

    def note(self, x, y, w, lines, layer="main", tone="note", title=None, title_cls="cap"):
        """A soft note card with lines of small text."""
        h = 16 + (20 if title else 0) + 18 * len(lines)
        need = max([text_width("".join(p[0] for p in ln) if isinstance(ln, tuple) else ln, 13.5) for ln in lines] +
                   [text_width(title, 12, bold=True, spacing=1.3) if title else 0]) + 30
        if need > w:  # grow to fit the text, staying inside the canvas
            w = need
            x = min(x, self.w - 20 - w)
        self.rect(x, y, w, h, tone, rx=12, layer=layer)
        yy = y + 22
        if title:
            self.text(x + 14, yy, title, title_cls, layer=layer)
            yy += 20
        for ln in lines:
            if isinstance(ln, tuple):
                self.rich(x + 14, yy, list(ln), "small", layer=layer)
            else:
                self.text(x + 14, yy, ln, "small", layer=layer)
            yy += 18
        return h

    # ------------------------------------------------------------ sequence diagrams
    def lifeline(self, x, y0, y1, layer="under"):
        self.path(f"M{fmt(x)} {fmt(y0)}V{fmt(y1)}", "life", layer)

    def message(self, x1, x2, y, label, cls="ctl", sub=None, mono=False, layer="links"):
        dirn = 1 if x2 > x1 else -1
        self.arrow([(x1 + dirn * 5, y), (x2 - dirn * 5, y)], cls, layer=layer)
        mx = (x1 + x2) / 2
        tcls = {"ctl": "lblR", "ctlS": "lblR", "dat": "lblT", "res": "lblG", "resD": "lblG", "fed": "lblV",
                "fedD": "lblV", "neu": "lbl"}.get(cls, "lbl")
        if mono:
            tcls += " m"
        self.plate_text(mx, y - 9, label, tcls, "middle", size=14, mono=mono, bold=not mono, pad=4)
        if sub:
            self.plate_text(mx, y + 20, sub, "small", "middle", size=13.5, pad=3)

    def activation(self, x, y0, y1, layer="main"):
        self.rect(x - 5, y0, 10, y1 - y0, "act", rx=3, layer=layer)

    def selfnote(self, x, y, s, side="right", layer="over", cls="small"):
        """A short action on one lifeline (a rounded tag beside it)."""
        w = text_width(s, 13.5) + 20
        x0 = x + 12 if side == "right" else x - 12 - w
        self.rect(x0, y - 14, w, 24, "chip", rx=12, layer=layer)
        self.text(x0 + w / 2, y + 3, s, cls, "middle", layer=layer)

    # ------------------------------------------------------------ render
    def defs(self, c, used=""):
        u = self.uid
        o = ["<defs>"]
        for mid, col in (("aR", c["crimson"]), ("aT", c["teal"]), ("aG", c["result"]), ("aN", c["ink3"]),
                         ("aV", c["violet"]), ("aM", c["muted"])):
            o.append(f'<marker id="{u}-{mid}" viewBox="0 0 10 10" refX="8.6" refY="5" markerWidth="8.5" markerHeight="8.5" '
                     f'orient="auto-start-reverse" markerUnits="userSpaceOnUse"><path d="M1 1.3L9.2 5 1 8.7 3 5z" fill="{col}"/></marker>')
        o.append(f'<filter id="{u}-sh" x="-15%" y="-20%" width="130%" height="160%"><feDropShadow dx="0" dy="3" stdDeviation="6" '
                 f'flood-color="#0A0F1E" flood-opacity="{c["shadow_op"]}"/></filter>')
        o.append(f'<filter id="{u}-glow" filterUnits="userSpaceOnUse" x="-50" y="-50" width="{self.w + 100}" height="{self.h + 100}">'
                 f'<feGaussianBlur stdDeviation="3"/></filter>')
        o.append(f'<linearGradient id="{u}-bgg" x1="0" y1="0" x2=".35" y2="1"><stop offset="0" stop-color="{c["bg_top"]}"/>'
                 f'<stop offset="1" stop-color="{c["bg_bot"]}"/></linearGradient>')
        o.append(f'<radialGradient id="{u}-vig" cx=".5" cy=".45" r=".75"><stop offset=".6" stop-color="{c["vig"]}" stop-opacity="0"/>'
                 f'<stop offset="1" stop-color="{c["vig"]}" stop-opacity="{c["vig_a"]}"/></radialGradient>')
        o.append(f'<pattern id="{u}-dots" width="18" height="18" patternUnits="userSpaceOnUse"><circle cx="9" cy="9" r=".75" '
                 f'fill="{c["grid_dot"]}" opacity="{c["grid_a"]}"/></pattern>')
        o.append(f'<filter id="{u}-blur" x="-50%" y="-100%" width="200%" height="300%"><feGaussianBlur stdDeviation="3.2"/></filter>')
        o.append(f'<radialGradient id="{u}-fres" cx=".5" cy=".5" r=".5"><stop offset=".72" stop-color="#FFFFFF" stop-opacity="0"/>'
                 f'<stop offset=".95" stop-color="#FFFFFF" stop-opacity="{c["fres_a"]}"/>'
                 f'<stop offset="1" stop-color="#FFFFFF" stop-opacity="0"/></radialGradient>')
        o.append(f'<linearGradient id="{u}-win" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#FFFFFF" stop-opacity=".95"/>'
                 f'<stop offset="1" stop-color="#FFFFFF" stop-opacity=".04"/></linearGradient>')
        o.append(f'<linearGradient id="{u}-pwin" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#FFFFFF" '
                 f'stop-opacity="{".30" if c["dark"] else ".75"}"/><stop offset="1" stop-color="#FFFFFF" stop-opacity="0"/></linearGradient>')
        for kind, k in KINDS.items():
            if f"-{kind})" not in used:  # only the kinds this figure draws
                continue
            col = k["col"]
            rim = mix(col, "#FFFFFF", 0.38) if c["dark"] else mix(col, "#0A0B10", 0.3)
            oa = float(c["outline_a"])
            o.append(f'<radialGradient id="{u}-bloom-{kind}" cx=".5" cy=".5" r=".5"><stop offset="0" stop-color="{col}" stop-opacity=".9"/>'
                     f'<stop offset=".35" stop-color="{col}" stop-opacity=".35"/><stop offset="1" stop-color="{col}" stop-opacity="0"/></radialGradient>')
            o.append(f'<radialGradient id="{u}-body-{kind}" cx=".5" cy=".5" r=".5">'
                     f'<stop offset="0" stop-color="{col}" stop-opacity="{c["body_c"]}"/>'
                     f'<stop offset=".7" stop-color="{col}" stop-opacity="{c["body_m"]}"/>'
                     f'<stop offset="1" stop-color="{mix(col, "#FFFFFF", 0.12)}" stop-opacity="{c["body_e"]}"/></radialGradient>')
            o.append(f'<radialGradient id="{u}-inner-{kind}" cx=".5" cy=".88" r=".42">'
                     f'<stop offset="0" stop-color="{mix(col, "#FFFFFF", 0.55)}" stop-opacity="{".22" if c["dark"] else ".40"}"/>'
                     f'<stop offset="1" stop-color="{mix(col, "#FFFFFF", 0.55)}" stop-opacity="0"/></radialGradient>')
            o.append(f'<linearGradient id="{u}-irid-{kind}" x1="0" y1="0" x2="1" y2="1">'
                     f'<stop offset="0" stop-color="{hue_shift(col, -28)}"/><stop offset=".5" stop-color="#FFFFFF" stop-opacity=".35"/>'
                     f'<stop offset="1" stop-color="{hue_shift(col, 28)}"/></linearGradient>')
            o.append(f'<linearGradient id="{u}-rim-{kind}" x1="0" y1="0" x2="0" y2="1">'
                     f'<stop offset="0" stop-color="{rim}" stop-opacity="{oa:.2f}"/>'
                     f'<stop offset="1" stop-color="{rim}" stop-opacity="{oa * 0.8:.2f}"/></linearGradient>')
            o.append(f'<linearGradient id="{u}-pbody-{kind}" x1="0" y1="0" x2="0" y2="1">'
                     f'<stop offset="0" stop-color="{col}" stop-opacity="{float(c["body_c"]) * 0.6:.2f}"/>'
                     f'<stop offset=".6" stop-color="{col}" stop-opacity="{float(c["body_c"]):.2f}"/>'
                     f'<stop offset="1" stop-color="{mix(col, "#FFFFFF", 0.1)}" stop-opacity="{float(c["body_e"]) * 0.75:.2f}"/></linearGradient>')
        o.append("</defs>")
        return "".join(o)

    def style(self, c):
        ct = c["crimson_text"]
        stroke = "stroke-linecap:round;stroke-linejoin:round"
        css = {
            ".bg": f"fill:{c['bg']};stroke:{c['bg_stroke']};stroke-width:1",
            ".bgline": f"fill:none;stroke:{c['bg_stroke']};stroke-width:1",
            ".glowT": f"fill:none;stroke:{c['teal']};stroke-width:6;opacity:{c['glow_a']};stroke-linecap:round",
            ".glowV": f"fill:none;stroke:{c['violet']};stroke-width:6;opacity:{c['glow_a']};stroke-linecap:round",
            ".dev": f"fill:none;stroke:{c['dev']};stroke-linecap:round;stroke-linejoin:round",
            ".panel": f"fill:{c['panel']};stroke:{c['panel_stroke']};stroke-width:1",
            ".panelD": f"fill:none;stroke:{c['card_stroke']};stroke-width:1.2;stroke-dasharray:5 5",
            ".card": f"fill:{c['card']};stroke:{c['card_stroke']};stroke-width:1",
            ".chip": f"fill:{c['chip']};stroke:{c['chip_stroke']};stroke-width:1",
            ".chipR": f"fill:{c['crimson_tint']};stroke:{c['crimson_tint_stroke']};stroke-width:1",
            ".chipT": f"fill:{c['teal_tint']};stroke:{c['teal_tint_stroke']};stroke-width:1",
            ".chipV": f"fill:{c['violet_tint']};stroke:{c['violet_tint_stroke']};stroke-width:1",
            ".note": f"fill:{c['panel']};stroke:{c['panel_stroke']};stroke-width:1",
            ".noteR": f"fill:{c['crimson_tint']};stroke:{c['crimson_tint_stroke']};stroke-width:1",
            ".noteT": f"fill:{c['teal_tint']};stroke:{c['teal_tint_stroke']};stroke-width:1",
            ".noteV": f"fill:{c['violet_tint']};stroke:{c['violet_tint_stroke']};stroke-width:1",
            ".band": f"fill:{c['panel']}",
            ".bandR": f"fill:{c['crimson_tint']}",
            ".bandT": f"fill:{c['teal_tint']}",
            ".bandV": f"fill:{c['violet_tint']}",
            ".zoomC": f"fill:none;stroke:{c['ink3']};stroke-width:1.2",
            ".pix": f"fill:{c['teal']}",
            ".barT": f"fill:{c['teal']}",
            ".barN": f"fill:{c['ink3']};fill-opacity:.55",
            ".fedRing": f"fill:none;stroke:{c['violet']};stroke-width:2.2",
            ".destRing": f"fill:none;stroke:{c['teal']};stroke-width:1.6;stroke-dasharray:3 3",
            ".warnB": "fill:#F59E0B;stroke:#FFFFFF;stroke-width:1.5",
            ".warnT": "font-size:11px;font-weight:800;fill:#0A0B10",
            ".tier": f"fill:{c['panel']};stroke:{c['panel_stroke']};stroke-width:1",
            ".siteBand": f"fill:{c['violet_tint']};fill-opacity:.35;stroke:{c['violet_tint_stroke']};stroke-width:1;stroke-dasharray:4 4",
            ".ringPath": f"fill:none;stroke:{c['violet_tint_stroke']};stroke-width:14;opacity:.35",
            ".act": f"fill:{c['chip']};stroke:{c['card_stroke']};stroke-width:1",
            ".plate": f"fill:{c['plate']};fill-opacity:.94",
            ".plateC": f"fill:{c['card']};fill-opacity:.96",
            ".plateP": f"fill:{c['panel']};fill-opacity:.96",
            ".bubBase": f"fill:{c['bg']};fill-opacity:.55",
            ".legS": f"fill:{c['chip']};stroke:{c['ink3']};stroke-width:1.2",
            ".ic": f"fill:none;stroke:{c['ink']};stroke-width:1.7;{stroke}",
            ".icM": f"fill:none;stroke:{c['ink2']};stroke-width:1.7;{stroke}",
            ".icR": f"fill:none;stroke:{ct};stroke-width:1.7;{stroke}",
            ".icT": f"fill:none;stroke:{c['teal']};stroke-width:1.7;{stroke}",
            ".icV": f"fill:none;stroke:{c['violet']};stroke-width:1.7;{stroke}",
            ".glyph": f"fill:none;stroke-width:2;{stroke}",
            ".eyebrow": f"font-size:12.5px;font-weight:700;letter-spacing:1.6px;fill:{ct}",
            ".h1": f"font-size:22px;font-weight:700;fill:{c['ink']};letter-spacing:-.2px",
            ".h2": f"font-size:17px;font-weight:650;fill:{c['ink']}",
            ".h3": f"font-size:15px;font-weight:650;fill:{c['ink']}",
            ".body": f"font-size:14.5px;fill:{c['ink2']}",
            ".bodyI": f"font-size:14.5px;fill:{c['ink']}",
            ".small": f"font-size:13.5px;fill:{c['ink2']}",
            ".faint": f"font-size:13px;fill:{c['ink3']}",
            ".cap": f"font-size:12px;font-weight:700;letter-spacing:1.3px;fill:{c['ink3']}",
            ".capR": f"font-size:12px;font-weight:700;letter-spacing:1.3px;fill:{ct}",
            ".capT": f"font-size:12px;font-weight:700;letter-spacing:1.3px;fill:{c['teal']}",
            ".capV": f"font-size:12px;font-weight:700;letter-spacing:1.3px;fill:{c['violet']}",
            ".mono": f"font-family:{MONO};font-size:14px;font-weight:600;fill:{c['ink']}",
            ".monoS": f"font-family:{MONO};font-size:13px;fill:{c['ink2']}",
            ".monoR": f"font-family:{MONO};font-size:13.5px;font-weight:600;fill:{ct}",
            ".monoT": f"font-family:{MONO};font-size:13.5px;font-weight:600;fill:{c['teal']}",
            ".monoV": f"font-family:{MONO};font-size:13.5px;font-weight:600;fill:{c['violet']}",
            ".mn": f"font-family:{MONO}",
            ".tag": f"font-size:13px;font-weight:600;fill:{c['ink2']}",
            ".tagR": f"font-size:13px;font-weight:600;fill:{ct}",
            ".tagT": f"font-size:13px;font-weight:600;fill:{c['teal']}",
            ".tagV": f"font-size:13px;font-weight:600;fill:{c['violet']}",
            ".lbl": f"font-size:14px;fill:{c['ink2']}",
            ".lblR": f"font-size:14px;font-weight:600;fill:{ct}",
            ".lblT": f"font-size:14px;font-weight:600;fill:{c['teal']}",
            ".lblG": f"font-size:14px;font-weight:600;fill:{c['result']}",
            ".lblV": f"font-size:14px;font-weight:600;fill:{c['violet']}",
            ".lblM": f"font-size:13px;fill:{c['ink3']}",
            ".m": f"font-family:{MONO};font-size:13.5px;font-weight:600",
            ".num": "font-size:13px;font-weight:700;fill:#FFFFFF",
            ".badge": f"fill:{c['crimson']}",
            ".badgeN": f"fill:{c['ink3']}",
            ".stateN": f"font-family:{MONO};font-size:15.5px;font-weight:700;fill:{c['ink']}",
            ".stateS": f"font-size:15.5px;font-weight:650;fill:{c['ink']}",
            ".st12": "font-size:13px",
            ".tstate": f"fill:{c['card']};stroke:{c['ink3']};stroke-width:1.2;stroke-dasharray:4 3",
            ".init": f"fill:{c['ink']}",
            ".finO": f"fill:none;stroke:{c['ink']};stroke-width:1.5",
            ".life": f"fill:none;stroke:{c['card_stroke']};stroke-width:1.3;stroke-dasharray:3 4",
            ".ctl": f"fill:none;stroke:{c['crimson']};stroke-width:1.6;stroke-dasharray:6 4;{stroke}",
            ".ctlS": f"fill:none;stroke:{c['crimson']};stroke-width:1.6;{stroke}",
            ".dat": f"fill:none;stroke:{c['teal']};stroke-width:2;{stroke}",
            ".datD": f"fill:none;stroke:{c['teal']};stroke-width:1.6;stroke-dasharray:5 4;{stroke}",
            ".res": f"fill:none;stroke:{c['result']};stroke-width:1.6;{stroke}",
            ".resD": f"fill:none;stroke:{c['result']};stroke-width:1.5;stroke-dasharray:5 4;{stroke}",
            ".fed": f"fill:none;stroke:{c['violet']};stroke-width:1.8;{stroke}",
            ".fedD": f"fill:none;stroke:{c['violet']};stroke-width:1.7;stroke-dasharray:2 4;{stroke}",
            ".neu": f"fill:none;stroke:{c['ink3']};stroke-width:1.5;{stroke}",
            ".err": f"fill:none;stroke:{c['crimson']};stroke-width:1.5;stroke-dasharray:4 4;{stroke}",
            ".tmo": f"fill:none;stroke:{c['muted']};stroke-width:1.5;stroke-dasharray:4 4;{stroke}",
            ".tube": f"fill:none;stroke:{c['tube']};stroke-width:6;{stroke}",
            ".tubeS": f"fill:none;stroke:{c['tube_sheen']};stroke-width:1;{stroke};opacity:.6",
            ".hair": f"fill:none;stroke:{c['card_stroke']};stroke-width:1",
            ".hairD": f"fill:none;stroke:{c['card_stroke']};stroke-width:1;stroke-dasharray:3 3",
            ".pkt": f"fill:{c['teal']}",
            ".pktV": f"fill:{c['violet']}",
            ".pktG": f"fill:{c['result']}",
            ".pktbar": f"fill:{c['card']}",
            ".dot": f"fill:{c['ink3']}",
            ".dotR": f"fill:{c['crimson']}",
            ".dotT": f"fill:{c['teal']}",
            ".dotV": f"fill:{c['violet']}",
            ".tileA": f"fill:{c['teal']};fill-opacity:.16;stroke:{c['teal']};stroke-width:1.2",
            ".tileB": f"fill:{c['teal']};fill-opacity:.45;stroke:{c['teal']};stroke-width:1.2",
        }
        return "<style>" + "".join(f"{k}{{{v}}}" for k, v in css.items()) + "</style>"

    def render(self, theme):
        c = THEMES[theme]
        out = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {self.w} {self.h}" width="{self.w}" height="{self.h}" '
               f'role="img" aria-labelledby="{self.uid}-t {self.uid}-d" font-family="{SANS}">',
               f'<title id="{self.uid}-t">{escape(self.title)}</title>',
               f'<desc id="{self.uid}-d">{escape(self.desc)}</desc>',
               self.style(c)]
        body = [x for k in self.LAYERS for x in self.layers[k]]
        out.append(self.defs(c, "".join(body)))
        out.extend(body)
        out.append("</svg>")
        s = "\n".join(out).replace("__H1__", str(self.h - 1))
        return re.sub(r"@([a-z_]+)@", lambda m: str(c[m.group(1)]), s) + "\n"


# ---------------------------------------------------------------- geometry & colour helpers
def rounded_path(pts, r=10):
    """Polyline through pts with rounded corners."""
    if len(pts) == 2:
        return f"M{fmt(pts[0][0])} {fmt(pts[0][1])}L{fmt(pts[1][0])} {fmt(pts[1][1])}"
    d = [f"M{fmt(pts[0][0])} {fmt(pts[0][1])}"]
    for i in range(1, len(pts) - 1):
        (x0, y0), (x1, y1), (x2, y2) = pts[i - 1], pts[i], pts[i + 1]
        l1 = math.hypot(x1 - x0, y1 - y0) or 1
        l2 = math.hypot(x2 - x1, y2 - y1) or 1
        rr = min(r, l1 / 2, l2 / 2)
        a = (x1 - (x1 - x0) / l1 * rr, y1 - (y1 - y0) / l1 * rr)
        b = (x1 + (x2 - x1) / l2 * rr, y1 + (y2 - y1) / l2 * rr)
        d.append(f"L{fmt(a[0])} {fmt(a[1])}Q{fmt(x1)} {fmt(y1)} {fmt(b[0])} {fmt(b[1])}")
    d.append(f"L{fmt(pts[-1][0])} {fmt(pts[-1][1])}")
    return "".join(d)


def _rgb(h):
    h = h.lstrip("#")
    return tuple(int(h[i:i + 2], 16) for i in (0, 2, 4))


def _hex(rgb):
    return "#" + "".join(f"{max(0, min(255, round(v))):02X}" for v in rgb)


def mix(a, b, t):
    return _hex(tuple(x + (y - x) * t for x, y in zip(_rgb(a), _rgb(b))))


def hue_shift(col, deg):
    r, g, b = (v / 255 for v in _rgb(col))
    h, l, s = colorsys.rgb_to_hls(r, g, b)
    r2, g2, b2 = colorsys.hls_to_rgb((h + deg / 360) % 1, min(0.85, l + 0.12), s)
    return _hex((r2 * 255, g2 * 255, b2 * 255))
