#!/usr/bin/env python3
"""Generate the Nerlnet architecture figure (light + dark SVG) from one layout.

Usage: python3 docs/tools/gen_architecture_figure.py docs/assets
Writes nerlnet-architecture-light.svg and nerlnet-architecture-dark.svg.
"""
import sys
from xml.sax.saxutils import escape

W, H = 1600, 1000

THEMES = {
    "light": dict(
        bg="#FFFFFF", bg_stroke="#E4E4E9", panel="#F5F5F7", panel_stroke="#E6E6EB",
        card="#FFFFFF", card_stroke="#DCDCE2", chip="#F3F3F6", chip_stroke="#E1E1E7",
        ink="#111114", ink2="#55585F", ink3="#868991",
        crimson_fill="#A90533", crimson="#A90533", crimson_line="#A90533", crimson_tint="#FBEBEF", crimson_tint_stroke="#EFC3CF",
        teal="#0D7C86", teal_tint="#E4F3F4", teal_tint_stroke="#B9DFE2",
        result="#3A3D45", link="#B4B6BE", mark_dark="#000000", halo="#FFFFFF",
        shadow_op="0.07",
    ),
    "dark": dict(
        bg="#0E1015", bg_stroke="#232733", panel="#151821", panel_stroke="#232835",
        card="#1B1F2A", card_stroke="#2D3342", chip="#222735", chip_stroke="#323949",
        ink="#F2F3F5", ink2="#A9AEBA", ink3="#7A8090",
        crimson_fill="#A90533", crimson="#A90533", crimson_line="#A90533", crimson_tint="#2A0E16", crimson_tint_stroke="#A90533",
        teal="#45C3C9", teal_tint="#122B30", teal_tint_stroke="#1F4D54",
        result="#C9CDD6", link="#4A5164", mark_dark="#000000", halo="#151821",
        shadow_op="0.35",
    ),
}

SANS = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Inter, Roboto, 'Helvetica Neue', Arial, sans-serif"
MONO = "ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, 'Liberation Mono', monospace"


def t(x, y, s, cls, anchor=None, extra=""):
    a = f' text-anchor="{anchor}"' if anchor else ""
    return f'<text x="{x}" y="{y}" class="{cls}"{a}{extra}>{escape(s)}</text>'


def rect(x, y, w, h, cls, rx=14, extra=""):
    return f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{rx}" class="{cls}"{extra}/>'


# ---------------------------------------------------------------- icons (24x24, stroke based)
ICONS = {
    "designer": '<circle cx="5" cy="6" r="2.6"/><circle cx="19" cy="6" r="2.6"/><circle cx="12" cy="18" r="2.6"/>'
                '<path d="M7.4 7.3L10.4 15.8M16.6 7.3L13.6 15.8M7.6 6H16.4"/>',
    "file": '<path d="M6 2.8h8l4.5 4.5v13.9H6z"/><path d="M14 2.8v4.5h4.5"/>'
            '<path d="M10.2 11.3q-1.4 0-1.4 1.4v.6q0 .9-.9 .9q.9 0 .9.9v.6q0 1.4 1.4 1.4M13.8 11.3q1.4 0 1.4 1.4v.6q0 .9.9.9q-.9 0-.9.9v.6q0 1.4-1.4 1.4"/>',
    "globe": '<circle cx="12" cy="12" r="9"/><path d="M3 12h18M12 3q4.2 4.2 4.2 9T12 21q-4.2-4.2-4.2-9T12 3z"/>',
    "api": '<rect x="2.8" y="4" width="18.4" height="16" rx="3"/><path d="M7 10l2.6 2.2L7 14.4M12 15h5"/>',
    "chart": '<path d="M3.5 3.5v17h17"/><path d="M7 15.5l3.6-4.4 3 2.6 5.4-6.7"/>',
    "server": '<rect x="3.5" y="3.5" width="17" height="6" rx="2"/><rect x="3.5" y="14.5" width="17" height="6" rx="2"/>'
              '<path d="M7 6.5h.01M7 17.5h.01M11 6.5h5M11 17.5h5"/>',
    "table": '<rect x="3.5" y="4.5" width="17" height="15" rx="2.5"/><path d="M3.5 9.5h17M3.5 14.5h17M9.5 9.5v10"/>',
    "wave": '<path d="M2.5 12q2.4-7 4.75 0t4.75 0 4.75 0 4.75 0"/><path d="M2.5 19.5h19" opacity=".5"/>',
    "sensor": '<rect x="3" y="8" width="13" height="10" rx="2.2"/><path d="M16 11.5l5-2.8v8.6l-5-2.8"/>'
              '<path d="M6.5 4.8q3-2 6 0" /><circle cx="9.5" cy="13" r="2.2"/>',
    "router": '<rect x="3" y="12.5" width="18" height="7" rx="2.2"/><path d="M7 16h.01M10.5 16h.01M12 12.5V8"/>'
              '<path d="M8.6 6.6q3.4-3 6.8 0M6.4 4.3q5.6-4.6 11.2 0"/>',
    "client": '<rect x="5" y="5" width="14" height="14" rx="3"/><rect x="9" y="9" width="6" height="6" rx="1.2"/>'
              '<path d="M9 2.5v2.5M15 2.5v2.5M9 19v2.5M15 19v2.5M2.5 9h2.5M2.5 15h2.5M19 9h2.5M19 15h2.5"/>',
    "nn": '<circle cx="4.5" cy="7" r="2"/><circle cx="4.5" cy="17" r="2"/><circle cx="12" cy="4.8" r="2"/>'
          '<circle cx="12" cy="12" r="2"/><circle cx="12" cy="19.2" r="2"/><circle cx="19.5" cy="12" r="2"/>'
          '<path d="M6.4 7.6l3.7 4M6.4 16.4l3.7-4M6.3 6.2l3.8-1M6.3 17.8l3.8 1M14 5.6l3.8 5.4M14 12h3.5M14 18.4l3.8-5.4"/>',
}


def icon(name, x, y, size=24, cls="ic"):
    s = size / 24
    return f'<g class="{cls}" transform="translate({x} {y}) scale({s:.3f})">{ICONS[name]}</g>'


def arrow(d, cls, marker, extra=""):
    return f'<path d="{d}" class="{cls}" marker-end="url(#{marker})"{extra}/>'


def build(theme_name):
    c = THEMES[theme_name]
    o = []
    add = o.append

    add('<?xml version="1.0" encoding="UTF-8"?>')
    add(f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="{W}" height="{H}" '
        f'role="img" aria-labelledby="title desc" font-family="{SANS}">')
    add('<title id="title">Nerlnet architecture</title>')
    add('<desc id="desc">NerlDesigner produces three JSON files (dc: devices, entities, workers and models; '
        'conn: router connection map; exp: experiment phases and source pieces). The experiment controller '
        '(NerlWorld, or Jupyter notebooks) talks to the mainServer through its API endpoint, the apiServer: a Python '
        'process on its own port that is part of the main server and runs on its device. Through it the controller '
        'sends the JSONs and phase, data and casting requests over HTTP to the mainServer, which controls every '
        'entity of the cluster. Devices (machines identified by IPv4) host '
        'entities. Sources (CSV, synthetic, live sensors) stream NerlTensor batches through routers to clients, which '
        'relay them to workers running libtorch or ONNX Runtime models; federated clients exchange weights with a federated '
        'server. Loss values, predictions and statistics travel back through the routers to the mainServer and out '
        'through its API endpoint.</desc>')

    # ------------------------------------------------------------ styles & markers
    add('<defs>')
    add('<style>'
        f'.bg{{fill:{c["bg"]};stroke:{c["bg_stroke"]};stroke-width:1}}'
        f'.panel{{fill:{c["panel"]};stroke:{c["panel_stroke"]};stroke-width:1}}'
        f'.card{{fill:{c["card"]};stroke:{c["card_stroke"]};stroke-width:1}}'
        f'.chip{{fill:{c["chip"]};stroke:{c["chip_stroke"]};stroke-width:1}}'
        f'.chipE{{fill:{c["crimson_tint"]};stroke:{c["crimson_tint_stroke"]};stroke-width:1}}'
        f'.chipT{{fill:{c["teal_tint"]};stroke:{c["teal_tint_stroke"]};stroke-width:1}}'
        f'.ic{{fill:none;stroke:{c["ink"]};stroke-width:1.7;stroke-linecap:round;stroke-linejoin:round}}'
        f'.icR{{fill:none;stroke:{c["crimson"]};stroke-width:1.7;stroke-linecap:round;stroke-linejoin:round}}'
        f'.icT{{fill:none;stroke:{c["teal"]};stroke-width:1.7;stroke-linecap:round;stroke-linejoin:round}}'
        f'.h1{{font-size:28px;font-weight:700;fill:{c["ink"]};letter-spacing:-.4px}}'
        f'.sub{{font-size:14px;fill:{c["ink2"]}}}'
        f'.lane{{font-size:12px;font-weight:700;fill:{c["crimson"]};letter-spacing:1.6px}}'
        f'.laneR{{font-size:12px;fill:{c["ink3"]}}}'
        f'.h2{{font-size:16px;font-weight:650;fill:{c["ink"]}}}'
        f'.h3{{font-size:14px;font-weight:650;fill:{c["ink"]}}}'
        f'.body{{font-size:12.5px;fill:{c["ink2"]}}}'
        f'.small{{font-size:11.5px;fill:{c["ink2"]}}}'
        f'.cap{{font-size:10.5px;font-weight:700;letter-spacing:1.3px;fill:{c["ink3"]}}}'
        f'.capR{{font-size:10.5px;font-weight:700;letter-spacing:1.3px;fill:{c["crimson"]}}}'
        f'.capG{{font-size:10.5px;font-weight:700;letter-spacing:1.3px;fill:{c["result"]}}}'
        f'.mono{{font-family:{MONO};font-size:12.5px;font-weight:600;fill:{c["ink"]}}}'
        f'.dev{{font-family:{MONO};font-size:10.5px;fill:{c["ink3"]}}}'
        f'.tag{{font-size:10.5px;font-weight:650;fill:{c["ink2"]}}}'
        f'.tagR{{font-size:10.5px;font-weight:650;fill:{c["crimson"]}}}'
        f'.tagT{{font-size:10.5px;font-weight:650;fill:{c["teal"]}}}'
        f'.lblR{{font-size:12px;fill:{c["crimson"]}}}'
        f'.lblT{{font-size:12px;font-weight:600;fill:{c["teal"]}}}'
        f'.lblG{{font-size:12px;fill:{c["result"]}}}'
        f'.num{{font-size:12px;font-weight:700;fill:#FFFFFF}}'
        f'.ctl{{fill:none;stroke:{c["crimson_line"]};stroke-width:1.8;stroke-dasharray:6 5;stroke-linecap:round}}'
        f'.dat{{fill:none;stroke:{c["teal"]};stroke-width:2.2;stroke-linecap:round}}'
        f'.res{{fill:none;stroke:{c["result"]};stroke-width:1.8;stroke-linecap:round}}'
        f'.fed{{fill:none;stroke:{c["teal"]};stroke-width:2;stroke-dasharray:1.5 4.5;stroke-linecap:round}}'
        f'.lnk{{fill:none;stroke:{c["link"]};stroke-width:2;stroke-linecap:round}}'
        f'.neu{{fill:none;stroke:{c["ink3"]};stroke-width:1.6;stroke-linecap:round}}'
        f'.halo{{fill:none;stroke:{c["halo"]};stroke-width:7}}'
        f'.dot{{fill:{c["ink3"]}}}'
        f'.dotR{{fill:{c["crimson"]}}}'
        f'.pkt{{fill:{c["teal"]}}}'
        f'.pktbar{{fill:{c["card"]}}}'
        # flowing highlight on data-plane paths; hidden unless motion is welcome
        f'.flow{{fill:none;stroke:{c["card"]};stroke-width:1;stroke-dasharray:2 16;stroke-linecap:round;opacity:0}}'
        '@media (prefers-reduced-motion:no-preference){'
        '.flow{opacity:.85;animation:nerl-flow 1.1s linear infinite}}'
        '@keyframes nerl-flow{to{stroke-dashoffset:-18}}'
        '</style>')
    for mid, col in (("aR", c["crimson_line"]), ("aT", c["teal"]), ("aG", c["result"]), ("aN", c["ink3"])):
        add(f'<marker id="{mid}" viewBox="0 0 10 10" refX="8.6" refY="5" markerWidth="7.5" markerHeight="7.5" '
            f'orient="auto-start-reverse" markerUnits="userSpaceOnUse"><path d="M1 1.2L9 5 1 8.8z" fill="{col}"/></marker>')
    add(f'<filter id="sh" x="-10%" y="-10%" width="120%" height="130%"><feDropShadow dx="0" dy="2" stdDeviation="3" '
        f'flood-color="#000" flood-opacity="{c["shadow_op"]}"/></filter>')
    add('<clipPath id="mk"><circle cx="50" cy="50" r="50"/></clipPath>')
    add('</defs>')

    # ------------------------------------------------------------ canvas & header
    add(rect(0.5, 0.5, W - 1, H - 1, "bg", rx=24))
    # Nerlnet mark (vector re-drawing of src_rs/assets/nerlnet_logo.png) in its original
    # colours: crimson N, black triangles, white gaps, on a white disk so the black
    # triangles keep their outline on dark backgrounds.
    add('<circle cx="67" cy="57" r="28.4" fill="#FFFFFF"/>')
    add(f'<g transform="translate(40 30) scale(0.54)" clip-path="url(#mk)">'
        f'<rect x="-5" y="-5" width="110" height="110" fill="#FFFFFF"/>'
        f'<path fill="#A90533" d="M-5-5H6.8L82.1 100H74.3L18.6 21.6Q17.3 20.4 15.8 21.4Q14.4 22.6 14.4 24V105H-5Z"/>'
        f'<path fill="#A90533" d="M85.5-5H105V105H85.5Z"/>'
        f'<path fill="{c["mark_dark"]}" d="M13.7-5H79.7V86.7Z"/>'
        f'<path fill="{c["mark_dark"]}" d="M20.2 33.3L71 104.6H20.2Z"/></g>')
    add(f'<text x="110" y="58" class="h1"><tspan fill="{c["crimson"]}">Nerlnet</tspan> architecture</text>')
    add(t(110, 83, "Distributed machine learning on clusters of devices: Erlang/OTP entities over HTTP, "
                   "ML workers as libtorch / ONNX Runtime NIFs", "sub"))

    # legend (right aligned)
    legend = [("ctl", "aR", "Control"), ("dat", "aT", "Data batches"), ("res", "aG", "Results"),
              ("fed", None, "Federated weights"), ("lnk", None, "conn_*.json link")]
    widths = [len(s) * 6.9 + 44 + 22 for _, _, s in legend]
    x = W - 44 - sum(widths)
    add(f'<g aria-label="Legend">')
    for (cls, mk, s), wdt in zip(legend, widths):
        m = f' marker-end="url(#{mk})"' if mk else ""
        add(f'<path d="M{x:.0f} 50h32" class="{cls}"{m}/>')
        add(t(round(x + 42), 54, s, "small"))
        x += wdt
    add('</g>')

    # ------------------------------------------------------------ lane panels
    add(rect(32, 116, 380, 792, "panel", rx=20))
    add(rect(620, 116, 948, 792, "panel", rx=20))
    add(t(56, 146, "DESIGN & CONTROL", "lane"))
    add(t(644, 146, "NERLNET CLUSTER", "lane"))
    add(t(1544, 146, "devices (machines by IPv4) host entities · every entity is an HTTP server", "laneR", "end"))

    # ============================================================ left lane
    LX, LW = 52, 340
    # NerlDesigner
    add(rect(LX, 164, LW, 80, "card", extra=' filter="url(#sh)"'))
    add(rect(LX + 16, 180, 44, 44, "chipE", rx=12))
    add(icon("designer", LX + 26, 190, cls="icR"))
    add(t(LX + 74, 196, "NerlDesigner", "h2"))
    add(rect(LX + 184, 183, 64, 18, "chip", rx=9))
    add(t(LX + 216, 196, "Rust app", "tag", "middle"))
    add(t(LX + 74, 218, "Design devices, entities, models", "body"))
    add(t(LX + 74, 234, "and connections visually", "body"))

    add(arrow("M222 246V272", "neu", "aN"))
    add(t(234, 263, "exports", "small"))

    # JSON experiment definition
    add(rect(LX, 276, LW, 196, "card", extra=' filter="url(#sh)"'))
    add(t(LX + 16, 300, "EXPERIMENT DEFINITION · JSON", "cap"))
    rows = [("dc_*.json", "devices (IPv4) · entities · workers · model_sha"),
            ("conn_*.json", "connectionsMap: each router → its neighbours"),
            ("exp_*.json", "phases (training / prediction) · source pieces")]
    for i, (fn, desc) in enumerate(rows):
        ry = 312 + i * 52
        add(rect(LX + 12, ry, LW - 24, 46, "chip", rx=10))
        add(icon("file", LX + 22, ry + 11))
        add(t(LX + 56, ry + 19, fn, "mono"))
        add(t(LX + 56, ry + 36, desc, "small"))

    add(arrow("M222 474V500", "neu", "aN"))
    add(t(234, 491, "loads", "small"))

    # Experiment controller
    add(rect(LX, 504, LW, 196, "card", extra=' filter="url(#sh)"'))
    add(t(LX + 16, 528, "EXPERIMENT CONTROLLER", "cap"))
    add(rect(LX + 12, 540, LW - 24, 60, "chip", rx=12))
    add(icon("globe", LX + 26, 558))
    add(t(LX + 62, 565, "NerlWorld", "h3"))
    add(rect(LX + 140, 553, 64, 18, "card", rx=9))
    add(t(LX + 172, 566, "Rust app", "tag", "middle"))
    add(t(LX + 62, 585, "pick sources, models & machines · run · collect", "small"))
    add(t(222, 614, "or", "small", "middle"))
    add(rect(LX + 12, 620, LW - 24, 66, "chip", rx=12))
    add(icon("api", LX + 26, 641))
    add(t(LX + 62, 645, "Jupyter notebooks", "h3"))
    add(rect(LX + 200, 633, 56, 18, "card", rx=9))
    add(t(LX + 228, 646, "Python", "tag", "middle"))
    add(t(LX + 62, 666, "scripted experiments through the", "small"))
    add(t(LX + 62, 680, "same main server API endpoint", "small"))

    add(arrow("M222 702V724", "res", "aG"))
    add(t(234, 717, "collects", "small"))

    # Results
    add(rect(LX, 728, LW, 160, "card", extra=' filter="url(#sh)"'))
    add(icon("chart", LX + 16, 742, size=20, cls="icR"))
    add(t(LX + 44, 757, "Results", "h3"))
    items = ["Loss per worker & batch", "Predicted labels", "Entity statistics", "Communication stats"]
    for i, s in enumerate(items):
        ix = LX + 18 + (i % 2) * 174
        iy = 784 + (i // 2) * 22
        add(f'<circle cx="{ix + 3}" cy="{iy - 4}" r="3" class="dotR"/>')
        add(t(ix + 13, iy, s, "body"))
    # tiny loss curve
    add(f'<path d="M{LX+18} 870h{LW-36}" class="neu" opacity=".45"/>')
    add(f'<path d="M{LX+18} 830C{LX+60} 842 {LX+80} 856 {LX+130} 860S{LX+240} 866 {LX+LW-18} 866" '
        f'fill="none" stroke="{c["crimson"]}" stroke-width="2" stroke-linecap="round"/>')
    add(f'<path d="M{LX+18} 838C{LX+70} 848 {LX+95} 860 {LX+150} 862S{LX+250} 864 {LX+LW-18} 863" '
        f'fill="none" stroke="{c["teal"]}" stroke-width="2" stroke-linecap="round" opacity=".9"/>')

    # ============================================================ controller <-> main server API endpoint
    MX, MY, MW, MH = 644, 380, 220, 460
    AX, AY, AW, AH = MX + 12, MY + 102, MW - 24, 100  # the API endpoint, part of the main server
    add(arrow(f"M396 520H{AX-3}", "ctl", "aR"))
    add(arrow(f"M{AX-1} 556H398", "res", "aG"))
    add(t(424, 432, "REQUESTS · HTTP", "capR"))
    for i, s in enumerate(["sendJsons (dc + conn)", "clientsPhaseUpdate", "updateCSV · startCasting", "statistics"]):
        add(t(424, 450 + i * 16, s, "lblR"))
    add(t(424, 584, "REPLIES", "capG"))
    for i, s in enumerate(["loss values · predictions", "statistics · comm. stats", "acks · status"]):
        add(t(424, 602 + i * 16, s, "lblG"))

    # ============================================================ mainServer (with its API endpoint)
    add(rect(MX, MY, MW, MH, "card", rx=16, extra=' filter="url(#sh)"'))
    add(f'<path d="M{MX} {MY+16}a16 16 0 0 1 16-16h{MW-32}a16 16 0 0 1 16 16v4H{MX}z" fill="{c["crimson_fill"]}"/>')
    add(rect(MX + 16, MY + 30, 44, 44, "chipE", rx=12))
    add(icon("server", MX + 26, MY + 40, cls="icR"))
    add(t(MX + 72, MY + 50, "mainServer", "h2"))
    add(t(MX + 72, MY + 68, "cluster control · one", "small"))
    add(f'<path d="M{MX+16} {MY+90}H{MX+MW-16}" class="neu" opacity=".35"/>')
    # the API endpoint: how the controller talks to the main server
    add(rect(AX, AY, AW, AH, "chipE", rx=12))
    add(f'<circle cx="{AX}" cy="520" r="3.4" class="dotR"/><circle cx="{AX}" cy="556" r="3.4" class="dotR"/>')
    add(icon("api", AX + 12, AY + 12, cls="icR"))
    add(t(AX + 44, AY + 24, "API endpoint", "h3"))
    add(t(AX + 44, AY + 40, "apiServer · own port", "tagR"))
    add(t(AX + 12, AY + 66, "Python ApiServer process", "small"))
    add(t(AX + 12, AY + 82, "requests in · results out", "small"))
    add(t(MX + 16, AY + AH + 26, "ORCHESTRATES", "cap"))
    jobs = ["Distributes JSONs to devices", "Sets the phase on clients", "Sends data pieces to sources",
            "Starts / stops casting", "Collects acks & statistics", "Buffers loss & predictions",
            "Returns results via its API"]
    for i, s in enumerate(jobs):
        jy = AY + AH + 50 + i * 24
        add(f'<circle cx="{MX+20}" cy="{jy-4}" r="2.6" class="dotR"/>')
        add(t(MX + 30, jy, s, "body"))
    add(rect(MX + 16, MY + MH - 40, 136, 22, "chip", rx=11))
    add(t(MX + 84, MY + MH - 25, "device · 10.0.0.1", "dev", "middle"))

    # ============================================================ every device: bootstrap
    add(rect(644, 178, 220, 140, "card", extra=' filter="url(#sh)"'))
    add(t(658, 200, "EVERY DEVICE", "cap"))
    add(rect(656, 212, 40, 40, "chip", rx=11))
    add(icon("server", 664, 220))
    add(t(706, 230, "Nerlnet app", "h3"))
    add(t(706, 246, "Erlang/OTP node", "small"))
    for j, ln in enumerate(["initiator :8484 receives dc + conn", "spawns its entities, then acks", "mainServer (jsonReceived)"]):
        add(t(658, 276 + j * 16, ln, "small"))

    # ============================================================ cluster: sources band
    SY, SH = 178, 140
    src_cards = [(900, "s1", "table", "CSV", ["dataset pieces sent", "per exp_*.json phase"]),
                 (1123, "s2", "wave", "Synthetic", ["generated sample", "streams (camDummy)"]),
                 (1346, "s3", "sensor", "Live sensor", ["camera · robot telemetry", "TCP · UDP · HTTP · plugin"])]
    SW = 202
    for i, (sx, name, ic, kind, lines) in enumerate(src_cards):
        add(rect(sx, SY, SW, SH, "card", extra=' filter="url(#sh)"'))
        add(t(sx + 14, SY + 22, f"device · 10.0.0.{21 + i}", "dev"))
        add(rect(sx + 12, SY + 34, 40, 40, "chipT", rx=11))
        add(icon(ic, sx + 20, SY + 42, cls="icT"))
        add(t(sx + 62, SY + 52, name, "h3"))
        add(t(sx + 62 + len(name) * 9 + 4, SY + 52, "source", "small"))
        add(t(sx + 62, SY + 68, kind, "tagT"))
        for j, ln in enumerate(lines):
            add(t(sx + 14, SY + 100 + j * 17, ln, "small"))

    # ============================================================ cluster: router fabric
    RX, RY, RW, RH = 900, 396, 648, 144
    add(rect(RX, RY, RW, RH, "card", rx=16, extra=' filter="url(#sh)"'))
    add(icon("router", RX + 16, RY + 12, size=22))
    add(t(RX + 46, RY + 28, "Routers", "h3"))
    add(t(RX + 112, RY + 28, "route every message along conn_*.json · routing table, shortest path",
          "small"))
    chips = [(940, "r1"), (1164, "r2"), (1388, "r3")]
    cy0, ch, cw = RY + 50, 46, 120
    add(f'<path d="M{940+cw} {cy0+ch/2}H1164M{1164+cw} {cy0+ch/2}H1388" class="lnk"/>')
    add(f'<path d="M1000 {cy0+ch}C1010 {RY+RH-4} 1438 {RY+RH-4} 1448 {cy0+ch}" class="lnk"/>')
    for x0, name in chips:
        add(rect(x0, cy0, cw, ch, "chip", rx=12))
        add(icon("router", x0 + 14, cy0 + 11))
        add(t(x0 + 48, cy0 + 28, name, "h3"))
        add(t(x0 + 70, cy0 + 28, "router", "small"))

    # ============================================================ cluster: clients band
    CY, CH = 604, 232
    clients = [
        (900, 196, "c1", [("w1", "ONNX", "tag"), ("w2", "libtorch", "tag")], "NIF backends per worker"),
        (1116, 180, "c2", [("w3", "fedClient", "tagT"), ("w4", "fedClient", "tagT")], "federated clients"),
        (1356, 192, "c3", [("w5", "fedServer", "tagT")], "averages weights, sends back"),
    ]
    worker_boxes = {}
    for i, (cx, cw2, name, workers, foot) in enumerate(clients):
        add(rect(cx, CY, cw2, CH, "card", extra=' filter="url(#sh)"'))
        add(t(cx + 14, CY + 22, f"device · 10.0.0.{31 + i}", "dev"))
        add(icon("client", cx + 14, CY + 34, size=22))
        add(t(cx + 44, CY + 51, name, "h3"))
        add(t(cx + 66, CY + 51, "client", "small"))
        for j, (wn, tag, tcls) in enumerate(workers):
            wy = CY + 66 + j * 52
            if len(workers) == 1:
                wy = CY + 92
            add(rect(cx + 12, wy, cw2 - 24, 44, "chip", rx=11))
            add(icon("nn", cx + 22, wy + 10))
            add(t(cx + 54, wy + 27, wn, "h3"))
            tw = len(tag) * 6.4 + 16
            add(rect(cx + cw2 - 22 - tw, wy + 13, tw, 18, "card", rx=9))
            add(t(cx + cw2 - 22 - tw / 2, wy + 26, tag, tcls, "middle"))
            worker_boxes[wn] = (cx + 12, wy, cw2 - 24, 44)
        add(t(cx + 14, CY + CH - 34, "workers train & predict", "small") if i == 0 else "")
        add(t(cx + 14, CY + CH - 16, foot, "small"))

    # federated weight exchange (worker-to-worker, relayed by clients and routers)
    w5 = worker_boxes["w5"]
    for wn in ("w3", "w4"):
        bx, by, bw, bh = worker_boxes[wn]
        y1 = by + bh / 2
        y2 = w5[1] + (14 if wn == "w3" else 30)
        add(f'<path d="M{bx+bw+4} {y1}C1330 {y1} 1330 {y2} {w5[0]-4} {y2}" class="fed"/>')
    add(t(1326, 682, "weights", "lblT", "middle", ' font-size="11"'))

    # ============================================================ data plane: sources -> routers -> clients
    flows = []
    for sx, *_ in src_cards:
        xm = sx + SW / 2
        flows.append(f"M{xm} {SY+SH+2}V{RY-6}")
    for cx, cw2, *_ in clients:
        xm = cx + cw2 / 2 - 14
        flows.append(f"M{xm} {RY+RH+2}V{CY-6}")
    for d in flows:
        add(arrow(d, "dat", "aT"))
    for d in flows:
        add(f'<path d="{d}" class="flow"/>')
    # batch packets (static glyphs)
    for sx, *_ in src_cards:
        xm = sx + SW / 2
        add(f'<g transform="translate({xm-11} {(SY+SH+RY)/2-8})">'
            f'<rect width="22" height="16" rx="4" class="pkt"/>'
            f'<rect x="5" y="4" width="2.4" height="8" rx="1" class="pktbar"/>'
            f'<rect x="9.8" y="4" width="2.4" height="8" rx="1" class="pktbar"/>'
            f'<rect x="14.6" y="4" width="2.4" height="8" rx="1" class="pktbar"/></g>')
    add(t(1016, 353, "batches", "lblT"))
    add(t(1016, 369, "NerlTensor · epochs · frequency", "small"))
    add(t(1239, 353, "sending policy", "lblT"))
    add(t(1239, 369, "casting · round-robin · random", "small"))
    # results back up from clients
    for cx, cw2, *_ in clients:
        xm = cx + cw2 / 2 + 14
        add(arrow(f"M{xm} {CY-2}V{RY+RH+6}", "res", "aG"))
    add(t(1022, 576, "loss · predictions", "lblG"))

    # results from router fabric to mainServer (with halo across control spine)
    add(f'<path d="M896 520H868" class="halo"/>')
    add(arrow("M898 520H870", "res", "aG"))

    # ============================================================ control plane: mainServer -> every entity
    SPX = 882
    add(f'<path d="M{MX+MW+2} 470H{SPX}" class="ctl"/>')
    add(arrow(f"M{SPX} 470H{RX-4}", "ctl", "aR"))
    add(f'<path d="M{SPX} 470V166H{src_cards[-1][0]+SW/2}" class="ctl"/>')
    for sx, *_ in src_cards:
        add(arrow(f"M{sx+SW/2} 166V{SY-4}", "ctl", "aR"))
    add(f'<path d="M{SPX} 470V856H{clients[-1][0]+clients[-1][1]/2}" class="ctl"/>')
    for cx, cw2, *_ in clients:
        add(arrow(f"M{cx+cw2/2} 856V{CY+CH+4}", "ctl", "aR"))
    # re-draw the results crossing on top of the spine
    add(f'<path d="M{SPX} 512V528" class="halo"/>')
    add(arrow("M898 520H870", "res", "aG"))

    add(t(644, 886, "Entities talk HTTP through routers along conn_*.json. Requests through the main server's API endpoint "
                    "go direct; replies to it are routed like any message.", "small"))

    # ============================================================ lifecycle strip
    steps = [("Design", "dc · conn · exp JSON in NerlDesigner"),
             ("Deploy", "JSONs sent; each device spawns entities"),
             ("Phase", "clients set to training or prediction"),
             ("Data", "source pieces sent, then startCasting"),
             ("Stream", "batches → routers → clients → workers"),
             ("Collect", "loss, predictions & stats → main server API")]
    sw = (W - 64) / len(steps)
    for i, (h, d) in enumerate(steps):
        x0 = 32 + i * sw
        add(f'<circle cx="{x0+14:.0f}" cy="948" r="11" fill="{c["crimson_fill"]}"/>')
        add(t(round(x0 + 14), 952, str(i + 1), "num", "middle"))
        add(t(round(x0 + 32), 953, h, "h3"))
        add(t(round(x0 + 32), 972, d, "small"))
        if i < len(steps) - 1:
            add(f'<path d="M{x0+sw-18:.0f} 943l5 5-5 5" class="neu"/>')

    add('</svg>')
    return "\n".join(x for x in o if x)


if __name__ == "__main__":
    out = sys.argv[1]
    for name in THEMES:
        with open(f"{out}/nerlnet-architecture-{name}.svg", "w") as f:
            f.write(build(name) + "\n")
