#!/usr/bin/env python3
"""Generate the Nerlnet architecture figure (light + dark SVG) from one layout.

Usage: python3 docs/tools/gen_architecture_figure.py docs/assets
Writes nerlnet-architecture-light.svg and nerlnet-architecture-dark.svg.
"""
import sys
from xml.sax.saxutils import escape

W, H = 1600, 1060

THEMES = {
    "light": dict(
        bg="#FFFFFF", bg_stroke="#E4E4E9", panel="#F5F5F7", panel_stroke="#E6E6EB",
        card="#FFFFFF", card_stroke="#DCDCE2", chip="#F3F3F6", chip_stroke="#E1E1E7",
        ink="#111114", ink2="#55585F", ink3="#868991",
        crimson_fill="#A90533", crimson="#A90533", crimson_line="#A90533", crimson_tint="#FBEBEF", crimson_tint_stroke="#EFC3CF",
        teal="#0D7C86", teal_tint="#E4F3F4", teal_tint_stroke="#B9DFE2",
        eng="#EDEEF2", eng_stroke="#D5D7DE", accent_text="#A90533",
        result="#3A3D45", link="#B4B6BE", mark_dark="#000000", halo="#FFFFFF",
        shadow_op="0.07",
    ),
    "dark": dict(
        bg="#0E1015", bg_stroke="#232733", panel="#151821", panel_stroke="#232835",
        card="#1B1F2A", card_stroke="#2D3342", chip="#222735", chip_stroke="#323949",
        ink="#F2F3F5", ink2="#A9AEBA", ink3="#7A8090",
        crimson_fill="#A90533", crimson="#A90533", crimson_line="#A90533", crimson_tint="#2A0E16", crimson_tint_stroke="#A90533",
        teal="#45C3C9", teal_tint="#122B30", teal_tint_stroke="#1F4D54",
        eng="#262B38", eng_stroke="#3A4152", accent_text="#E6E8EC",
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
        'conn: the router connection map; exp: experiment phases and source pieces). NerlWorld, the experiment runner '
        '(a Rust desktop app), opens them as a workspace: it prepares runs (setup, variants and sweeps, doctor), starts '
        'the devices locally or over SSH and discovers Nerlnet hosts on the LAN, monitors the cluster live, and compares '
        'and exports results. It drives the mainServer through its API endpoint, the Python ApiServer run by its bridge; '
        'Jupyter notebooks can use the same endpoint instead. The mainServer controls every entity. Devices (machines '
        'identified by IPv4) host entities. Four routers, router_1 to router_4, each on its own device, are linked in a ring by '
        'conn_*.json; the mainServer is attached to router_1, sources source_1 to source_3 and clients client_1 to client_3 '
        'to router_2, router_3 and router_4. Every '
        'message travels router to router, each hop chosen by the router policy (shortest path or equal-cost multipath, '
        'link costs, failover detours); for example data from source_1 reaches client_2 through router_2 and router_3. Sources (CSV, synthetic, '
        'live sensors) use C++ drivers through the source NIF and stream NerlTensor batches. Inside a client, each worker '
        'is an Erlang process (gen_statem) that calls, through the NIF bridge (nerlTorchNIF or nerlOnnxNIF, native '
        'libraries loaded into the same Erlang VM), into the C++ engine built on libtorch (CPU, CUDA, MPS) or ONNX Runtime '
        '(CPU, CoreML, CUDA). Federated clients worker_3 and worker_4 exchange weights with fed_server, a FedAvg server worker. Loss values, predictions and '
        'statistics travel back through the routers to the mainServer and out through its API endpoint to NerlWorld.</desc>')

    # ------------------------------------------------------------ styles & markers
    add('<defs>')
    add('<style>'
        f'.bg{{fill:{c["bg"]};stroke:{c["bg_stroke"]};stroke-width:1}}'
        f'.panel{{fill:{c["panel"]};stroke:{c["panel_stroke"]};stroke-width:1}}'
        f'.card{{fill:{c["card"]};stroke:{c["card_stroke"]};stroke-width:1}}'
        f'.chip{{fill:{c["chip"]};stroke:{c["chip_stroke"]};stroke-width:1}}'
        f'.chipE{{fill:{c["crimson_tint"]};stroke:{c["crimson_tint_stroke"]};stroke-width:1}}'
        f'.chipT{{fill:{c["teal_tint"]};stroke:{c["teal_tint_stroke"]};stroke-width:1}}'
        f'.eng{{fill:{c["eng"]};stroke:{c["eng_stroke"]};stroke-width:1}}'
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
        f'.monoS{{font-family:{MONO};font-size:11.5px;font-weight:600;fill:{c["accent_text"]}}}'
        f'.so{{font-family:{MONO};font-size:10px;fill:{c["ink2"]}}}'
        f'.capA{{font-size:10.5px;font-weight:700;letter-spacing:1.3px;fill:{c["accent_text"]}}}'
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
        f'.haloC{{fill:none;stroke:{c["card"]};stroke-width:7}}'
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
    # colours: crimson N, black triangles, white gaps, inside the thin black outer ring
    # every rendering of the mark carries (ring = 8% of the mark's radius: 27 -> 29.16).
    add('<circle cx="67" cy="57" r="29.16" fill="#000000"/>')
    add(f'<g transform="translate(40 30) scale(0.54)" clip-path="url(#mk)">'
        f'<rect x="-5" y="-5" width="110" height="110" fill="#FFFFFF"/>'
        f'<path fill="#A90533" d="M-5-5H6.8L82.1 100H74.3L18.6 21.6Q17.3 20.4 15.8 21.4Q14.4 22.6 14.4 24V105H-5Z"/>'
        f'<path fill="#A90533" d="M85.5-5H105V105H85.5Z"/>'
        f'<path fill="{c["mark_dark"]}" d="M13.7-5H79.7V86.7Z"/>'
        f'<path fill="{c["mark_dark"]}" d="M20.2 33.3L71 104.6H20.2Z"/></g>')
    add(f'<text x="110" y="58" class="h1"><tspan fill="{c["crimson"]}">Nerlnet</tspan> architecture</text>')
    add(t(110, 83, "Distributed machine learning on clusters of devices: Erlang/OTP entities over HTTP, "
                   "workers driving C++ libtorch / ONNX Runtime engines through NIFs", "sub"))

    # legend (right aligned)
    legend = [("ctl", "aR", "Control"), ("dat", "aT", "Data batches"), ("res", "aG", "Results"),
              ("fed", None, "Federated weights"), ("lnk", None, "conn_*.json link")]
    widths = [len(s) * 6.9 + 44 + 22 for _, _, s in legend]
    x = W - 44 - sum(widths)
    add('<g aria-label="Legend">')
    for (cls, mk, s), wdt in zip(legend, widths):
        m = f' marker-end="url(#{mk})"' if mk else ""
        add(f'<path d="M{x:.0f} 50h32" class="{cls}"{m}/>')
        add(t(round(x + 42), 54, s, "small"))
        x += wdt
    add('</g>')

    # ------------------------------------------------------------ lane panels
    PB = 976  # bottom of both panels
    add(rect(32, 116, 372, PB - 116, "panel", rx=20))
    add(rect(592, 116, 976, PB - 116, "panel", rx=20))
    add(t(56, 146, "DESIGN & CONTROL", "lane"))
    add(t(616, 146, "NERLNET CLUSTER", "lane"))
    add(t(1544, 146, "devices (machines by IPv4) host entities · every entity is an HTTP server", "laneR", "end"))

    # ============================================================ left lane
    LX, LW = 52, 332
    CXL = LX + LW // 2
    # NerlDesigner
    add(rect(LX, 164, LW, 80, "card", extra=' filter="url(#sh)"'))
    add(rect(LX + 16, 180, 44, 44, "chipE", rx=12))
    add(icon("designer", LX + 26, 190, cls="icR"))
    add(t(LX + 74, 196, "NerlDesigner", "h2"))
    add(rect(LX + 184, 183, 64, 18, "chip", rx=9))
    add(t(LX + 216, 196, "Rust app", "tag", "middle"))
    add(t(LX + 74, 218, "Design devices, entities, models", "body"))
    add(t(LX + 74, 234, "and router connections visually", "body"))

    add(arrow(f"M{CXL} 246V272", "neu", "aN"))
    add(t(CXL + 12, 263, "exports", "small"))

    # JSON experiment definition
    add(rect(LX, 276, LW, 176, "card", extra=' filter="url(#sh)"'))
    add(t(LX + 16, 300, "EXPERIMENT DEFINITION · JSON", "cap"))
    rows = [("dc_*.json", "devices (IPv4) · entities · workers · models"),
            ("conn_*.json", "connectionsMap: each router → neighbours"),
            ("exp_*.json", "phases (training / prediction) · pieces")]
    for i, (fn, desc) in enumerate(rows):
        ry = 310 + i * 46
        add(rect(LX + 12, ry, LW - 24, 40, "chip", rx=10))
        add(icon("file", LX + 20, ry + 8))
        add(t(LX + 52, ry + 17, fn, "mono"))
        add(t(LX + 52, ry + 33, desc, "small"))

    add(arrow(f"M{CXL} 454V480", "neu", "aN"))
    add(t(CXL + 12, 471, "opens as a workspace", "small"))

    # NerlWorld: the experiment runner (a first-class component)
    NWY, NWH = 484, 352
    add(rect(LX, NWY, LW, NWH, "card", extra=' filter="url(#sh)"'))
    add(f'<path d="M{LX} {NWY+14}a14 14 0 0 1 14-14h{LW-28}a14 14 0 0 1 14 14v2H{LX}z" fill="{c["crimson_fill"]}"/>')
    add(rect(LX + 16, NWY + 20, 44, 44, "chipE", rx=12))
    add(icon("globe", LX + 26, NWY + 30, cls="icR"))
    add(t(LX + 74, NWY + 38, "NerlWorld", "h2"))
    add(rect(LX + 166, NWY + 25, 64, 18, "chip", rx=9))
    add(t(LX + 198, NWY + 38, "Rust app", "tag", "middle"))
    add(t(LX + 74, NWY + 58, "the experiment runner", "body"))
    stages = [("PREPARE", ["workspace · setup · variants & sweeps", "doctor: ready-to-run checklist"]),
              ("RUN", ["starts devices locally or over SSH", "discovers Nerlnet hosts on the LAN"]),
              ("MONITOR", ["live cluster map · machine health", "metrics · events · daemon logs"]),
              ("RESULTS", ["loss, metrics, communication per run", "compare runs · export CSV & figures"])]
    for i, (cap, lines) in enumerate(stages):
        ry = NWY + 78 + i * 54
        add(rect(LX + 12, ry, LW - 24, 48, "chip", rx=11))
        add(t(LX + 24, ry + 20, cap, "capA"))
        for j, ln in enumerate(lines):
            add(t(LX + 100, ry + 20 + j * 16, ln, "small"))
    add(t(LX + 16, NWY + NWH - 28, "drives the mainServer through its API endpoint:", "small"))
    add(t(LX + 16, NWY + NWH - 12, "bridge.py runs the Python ApiServer", "small"))

    add(t(CXL, NWY + NWH + 17, "or", "small", "middle"))
    # Jupyter: the alternative, scripted controller
    JY = NWY + NWH + 26
    add(rect(LX, JY, LW, 64, "card", extra=' filter="url(#sh)"'))
    add(icon("api", LX + 16, JY + 13, size=22))
    add(t(LX + 48, JY + 28, "Jupyter notebooks", "h3"))
    add(rect(LX + 186, JY + 15, 56, 18, "chip", rx=9))
    add(t(LX + 214, JY + 28, "Python", "tag", "middle"))
    add(t(LX + 48, JY + 48, "scripted runs, same API endpoint", "small"))

    # ============================================================ mainServer (with its API endpoint)
    MX, MY, MW, MH = 608, 360, 216, 540
    AX, AY, AW, AH = MX + 12, MY + 100, MW - 24, 100  # the API endpoint, part of the main server
    CTL_Y, RES_Y = 500, 532
    add(arrow(f"M{LX+LW+2} {CTL_Y}H{AX-3}", "ctl", "aR"))
    add(arrow(f"M{AX-1} {RES_Y}H{LX+LW+4}", "res", "aG"))
    # Jupyter joins the same request path
    add(f'<path d="M{LX+LW+2} {JY+32}H{LX+LW+12}V{CTL_Y+4}" class="ctl" opacity=".75"/>')
    add(f'<circle cx="{LX+LW+12}" cy="{CTL_Y}" r="3" class="dotR"/>')
    add(t(416, 420, "REQUESTS · HTTP", "capR"))
    for i, s in enumerate(["sendJsons (dc + conn)", "clientsPhaseUpdate", "updateCSV · startCasting", "statistics"]):
        add(t(416, 438 + i * 15, s, "lblR"))
    add(t(416, 562, "REPLIES", "capG"))
    for i, s in enumerate(["loss values · predictions", "statistics · comm. stats", "acks · status"]):
        add(t(416, 580 + i * 15, s, "lblG"))

    add(rect(MX, MY, MW, MH, "card", rx=16, extra=' filter="url(#sh)"'))
    add(f'<path d="M{MX} {MY+16}a16 16 0 0 1 16-16h{MW-32}a16 16 0 0 1 16 16v4H{MX}z" fill="{c["crimson_fill"]}"/>')
    add(rect(MX + 16, MY + 30, 44, 44, "chipE", rx=12))
    add(icon("server", MX + 26, MY + 40, cls="icR"))
    add(t(MX + 72, MY + 50, "mainServer", "h2"))
    add(t(MX + 72, MY + 68, "cluster control · one", "small"))
    add(f'<path d="M{MX+16} {MY+88}H{MX+MW-16}" class="neu" opacity=".35"/>')
    add(rect(AX, AY, AW, AH, "chipE", rx=12))
    add(f'<circle cx="{AX}" cy="{CTL_Y}" r="3.4" class="dotR"/><circle cx="{AX}" cy="{RES_Y}" r="3.4" class="dotR"/>')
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
    add(t(MX + 16, MY + MH - 58, "attached to router_1", "small"))
    add(rect(MX + 16, MY + MH - 40, 136, 22, "chip", rx=11))
    add(t(MX + 84, MY + MH - 25, "device · 10.0.0.1", "dev", "middle"))

    # ============================================================ every device: bootstrap
    add(rect(MX, 178, MW, 150, "card", extra=' filter="url(#sh)"'))
    add(t(MX + 14, 200, "EVERY DEVICE", "cap"))
    add(rect(MX + 12, 212, 40, 40, "chip", rx=11))
    add(icon("server", MX + 20, 220))
    add(t(MX + 62, 230, "Nerlnet app", "h3"))
    add(t(MX + 62, 246, "one Erlang/OTP VM", "small"))
    for j, ln in enumerate(["initiator :8484 receives dc + conn", "spawns entities, acks mainServer",
                            "loads the NIF libraries (.so)"]):
        add(t(MX + 14, 276 + j * 16, ln, "small"))

    # ============================================================ cluster geometry
    SPX = 836                     # control spine
    SY, SH, SW = 178, 124, 172    # sources
    RX, RY, RW, RH = 848, 404, 700, 140   # router band
    CY, CH = 580, 320             # clients
    RCY, RCH = RY + 44, 52        # router chips
    src_cards = [(1006, "source_1", "table", "CSV", "dataset pieces per phase"),
                 (1190, "source_2", "wave", "Synthetic", "generated sample streams"),
                 (1374, "source_3", "sensor", "Live sensor", "camera · TCP / UDP · plugin")]
    clients = [(848, 292, "client_1"), (1152, 224, "client_2"), (1388, 160, "client_3")]
    routers = {"router_1": (852, 82, "10.0.0.11"), "router_2": (964, 148, "10.0.0.12"),
               "router_3": (1232, 90, "10.0.0.13"), "router_4": (1434, 100, "10.0.0.14")}

    def rmid(name):
        x0, w0, _ = routers[name]
        return x0 + w0 / 2

    # ============================================================ cluster: sources band
    for i, (sx, name, ic, kind, line) in enumerate(src_cards):
        add(rect(sx, SY, SW, SH, "card", extra=' filter="url(#sh)"'))
        add(t(sx + 12, SY + 20, f"device · 10.0.0.{21 + i}", "dev"))
        add(rect(sx + 10, SY + 30, 38, 38, "chipT", rx=10))
        add(icon(ic, sx + 17, SY + 37, cls="icT"))
        add(t(sx + 58, SY + 46, name, "h3"))
        add(t(sx + 58, SY + 62, kind, "tagT"))
        add(t(sx + 12, SY + 88, line, "small"))
        add(rect(sx + 10, SY + 98, SW - 20, 18, "chip", rx=9))
        add(t(sx + SW / 2, SY + 111, "sourceNIF · C++ driver", "tag", "middle"))

    # ============================================================ cluster: router band (separate routers)
    add(rect(RX, RY, RW, RH, "card", rx=16, extra=' filter="url(#sh)"'))
    add(icon("router", RX + 14, RY + 10, size=22))
    add(t(RX + 44, RY + 27, "Routers", "h3"))
    add(t(RX + 104, RY + 27, "ring from conn_*.json", "small"))
    LINK_Y = RCY + RCH / 2
    # ring links from conn_*.json: router_1 to router_4, and router_4 back to router_1
    for a, b in (("router_1", "router_2"), ("router_2", "router_3"), ("router_3", "router_4")):
        xa = routers[a][0] + routers[a][1]
        xb = routers[b][0]
        add(f'<path d="M{xa} {LINK_Y}H{xb}" class="lnk"/>')
    ARC_Y = RCY + RCH + 26
    R4E = routers["router_4"][0] + routers["router_4"][1] - 16  # arc end, clear of router_4's drops
    add(f'<path d="M{rmid("router_1")} {RCY+RCH}C{rmid("router_1")} {ARC_Y+8} {rmid("router_1")+40} {ARC_Y} {rmid("router_1")+90} {ARC_Y}'
        f'H{R4E-50}C{R4E-14} {ARC_Y} {R4E} {ARC_Y+8} {R4E} {RCY+RCH}" class="lnk"/>')
    for name, (x0, w0, ip) in routers.items():
        add(rect(x0, RCY, w0, RCH, "chip", rx=12))
        add(t(x0 + 10, RCY + 22, name, "h3"))
        add(t(x0 + 10, RCY + 42, ip, "dev"))
    # example multi-hop route: source_1 (at router_2) -> router_3 -> client_2
    xa = routers["router_2"][0] + routers["router_2"][1]
    xb = routers["router_3"][0]
    add(arrow(f"M{xa+2} {LINK_Y}H{xb-3}", "dat", "aT"))
    # its label sits in the header row, between the source drops, right above the highlighted link
    lx = (src_cards[0][0] + src_cards[1][0] + SW) / 2
    add(t(lx, RY + 20, "source_1 → client_2", "lblT", "middle"))
    add(t(lx, RY + 36, "via router_2 → router_3", "small", "middle"))

    # ============================================================ cluster: clients (workers over the NIF bridge)
    # (name, role, NIF module, .so, engine, execution providers) per worker
    T_NIF, O_NIF = ("nerlTorchNIF", "libnerlnet_torch"), ("nerlOnnxNIF", "libnerlnet_onnx")
    T_ENG, O_ENG = ("libtorch", "CPU · CUDA · MPS"), ("ONNX Runtime", "CPU · CoreML · CUDA")
    client_spec = {
        "client_1": dict(workers=[("worker_1", "gen_statem", "tag"), ("worker_2", "gen_statem", "tag")],
                   nif=[O_NIF, T_NIF], eng=[O_ENG, T_ENG], foot=["each worker: an Erlang process"]),
        "client_2": dict(workers=[("worker_3", "FedAvg client", "tagT"), ("worker_4", "FedAvg client", "tagT")],
                   nif=[T_NIF], eng=[T_ENG], foot=["worker_3, worker_4 send", "weights to fed_server"]),
        "client_3": dict(workers=[("fed_server", "FedAvg server", "tagT")],
                   nif=[T_NIF], eng=[T_ENG], foot=["fed_server averages,", "sends back"]),
    }
    worker_boxes = {}
    for i, (cx, cw2, name) in enumerate(clients):
        sp = client_spec[name]
        add(rect(cx, CY, cw2, CH, "card", extra=' filter="url(#sh)"'))
        add(t(cx + 12, CY + 20, f"device · 10.0.0.{31 + i}", "dev"))
        add(icon("client", cx + 12, CY + 30, size=20))
        add(t(cx + 40, CY + 46, name, "h3"))
        inner = cw2 - 24

        def cols(n):
            gap = 6
            w0 = (inner - gap * (n - 1)) / n
            return [(cx + 12 + k * (w0 + gap), w0) for k in range(n)]

        # layer 1: workers, Erlang processes in the client's VM
        add(t(cx + 12, CY + 68, "ERLANG WORKERS", "cap"))
        wcols = cols(len(sp["workers"]))
        for (x0, w0), (wn, role, rcls) in zip(wcols, sp["workers"]):
            wy = CY + 76
            add(rect(x0, wy, w0, 42, "chip", rx=10))
            add(t(x0 + 8, wy + 18, wn, "h3"))
            add(t(x0 + 8, wy + 34, role, rcls))
            worker_boxes[wn] = (x0, wy, w0, 42)
        # layer 2: the NIF bridge, native libraries loaded into the same VM
        add(t(cx + 12, CY + 146, "NIF BRIDGE", "capA"))
        ncols = cols(len(sp["nif"]))
        for (x0, w0), (mod, lib) in zip(ncols, sp["nif"]):
            add(rect(x0, CY + 154, w0, 40, "chipE", rx=10))
            add(t(x0 + 7, CY + 171, mod, "monoS"))
            add(t(x0 + 7, CY + 186, lib + ".so", "so"))
        # layer 3: the C++ engine
        add(t(cx + 12, CY + 222, "C++ ENGINE", "cap"))
        ecols = cols(len(sp["eng"]))
        for (x0, w0), (eng, prov) in zip(ecols, sp["eng"]):
            add(rect(x0, CY + 230, w0, 42, "eng", rx=10))
            add(t(x0 + 8, CY + 248, eng, "h3"))
            add(t(x0 + 8, CY + 264, prov, "tag"))
        # calls flow down the stack: worker -> NIF -> engine
        for (x0, w0) in wcols:
            xm = x0 + w0 / 2
            if len(ncols) == 1:
                xm = min(max(xm, ncols[0][0] + 20), ncols[0][0] + ncols[0][1] - 20)
            add(arrow(f"M{xm} {CY+120}V{CY+132}", "neu", "aN"))
        for (x0, w0) in ncols:
            add(arrow(f"M{x0+w0/2} {CY+196}V{CY+208}", "neu", "aN"))
        for j, ln in enumerate(sp["foot"]):
            add(t(cx + 12, CY + 292 + j * 15, ln, "small"))

    # federated weight exchange (worker to worker, relayed by clients and routers)
    w4, w5 = worker_boxes["worker_4"], worker_boxes["fed_server"]
    add(f'<path d="M{w4[0]+w4[2]+3} {w4[1]+14}H{w5[0]-3}M{w5[0]-3} {w5[1]+28}H{w4[0]+w4[2]+3}" class="fed"/>')

    # ============================================================ data plane: sources -> routers, routers -> clients
    halo_cls = "haloC"
    flows, ups = [], []
    for sx, name, *_ in src_cards:
        xm = sx + SW / 2
        flows.append(f"M{xm} {SY+SH+2}V{RCY-6}")
    for cx, cw2, name in clients:
        xm = cx + cw2 / 2 - 12
        flows.append(f"M{xm} {RCY+RCH+2}V{CY-6}")
        ups.append(f"M{xm+24} {CY-2}V{RCY+RCH+6}")
    # halos where client drops cross the router_4 to router_1 ring link
    for cx, cw2, name in clients:
        xm = cx + cw2 / 2
        add(f'<path d="M{xm-12} {ARC_Y-6}V{ARC_Y+6}M{xm+12} {ARC_Y-6}V{ARC_Y+6}" class="{halo_cls}"/>')
    for d in flows:
        add(arrow(d, "dat", "aT"))
    for d in ups:
        add(arrow(d, "res", "aG"))
    for d in flows:
        add(f'<path d="{d}" class="flow"/>')
    # batch packets (static glyphs)
    for sx, *_ in src_cards:
        xm = sx + SW / 2
        add(f'<g transform="translate({xm-11} {(SY+SH+RCY)/2-8})">'
            f'<rect width="22" height="16" rx="4" class="pkt"/>'
            f'<rect x="5" y="4" width="2.4" height="8" rx="1" class="pktbar"/>'
            f'<rect x="9.8" y="4" width="2.4" height="8" rx="1" class="pktbar"/>'
            f'<rect x="14.6" y="4" width="2.4" height="8" rx="1" class="pktbar"/></g>')
    # data labels beside the source drops
    d1, d2 = src_cards[0][0] + SW / 2, src_cards[1][0] + SW / 2
    add(t(d1 + 16, 340, "NerlTensor batches", "lblT"))
    add(t(d1 + 16, 356, "epochs · frequency", "small"))
    add(t(d2 + 16, 340, "sending policy", "lblT"))
    add(t(d2 + 16, 356, "casting · round-robin", "small"))
    add(t(d2 + 16, 372, "or random", "small"))
    # how routes are chosen (annotates the router band below it)
    add(t(856, 328, "ROUTER POLICY", "cap"))
    for j, ln in enumerate(["each hop: shortest path", "or equal-cost multipath,", "link costs, failover detours"]):
        add(t(856, 346 + j * 16, ln, "small"))
    add(t(1020, 566, "loss · predictions", "lblG"))

    # results from router_1 to the mainServer, and the conn link between them
    add(f'<path d="M{SPX} {RCY+8}V{RCY+44}" class="halo"/>')
    add(arrow(f"M{routers['router_1'][0]-2} {RCY+14}H{MX+MW+4}", "res", "aG"))
    add(f'<path d="M{MX+MW} {RCY+38}H{routers["router_1"][0]}" class="lnk"/>')

    # ============================================================ control plane: mainServer -> every entity
    CB = CY + CH + 18
    add(f'<path d="M{MX+MW+2} 600H{SPX}" class="ctl"/>')
    add(f'<path d="M{SPX} 600V{RY+116}" class="ctl"/>')
    add(arrow(f"M{SPX} {RY+116}H{RX-4}", "ctl", "aR"))
    add(f'<path d="M{SPX} {RCY+48}V166H{src_cards[-1][0]+SW/2}" class="ctl"/>')
    for sx, *_ in src_cards:
        add(arrow(f"M{sx+SW/2} 166V{SY-4}", "ctl", "aR"))
    add(f'<path d="M{SPX} 600V{CB}H{clients[-1][0]+clients[-1][1]/2}" class="ctl"/>')
    for cx, cw2, *_ in clients:
        add(arrow(f"M{cx+cw2/2} {CB}V{CY+CH+4}", "ctl", "aR"))
    # re-draw the router_1 crossings on top of the spine
    add(f'<path d="M{SPX} {RCY+8}V{RCY+44}" class="halo"/>')
    add(arrow(f"M{routers['router_1'][0]-2} {RCY+14}H{MX+MW+4}", "res", "aG"))
    add(f'<path d="M{MX+MW} {RCY+38}H{routers["router_1"][0]}" class="lnk"/>')

    add(t(616, CY + CH + 46, "Every message travels router to router along conn_*.json (here router_1 to router_4 in a ring); requests through "
                    "the main server's API endpoint go direct.", "small"))
    add(t(616, CY + CH + 64, "NIFs are C++ libraries loaded into each device's Erlang VM: libnerlnet_torch, libnerlnet_onnx, "
                    "libnerltensor_nif (NerlTensor codec), libsource_nif.", "small"))

    # ============================================================ lifecycle strip
    steps = [("Design", "dc · conn · exp JSON in NerlDesigner"),
             ("Deploy", "NerlWorld starts devices, sends JSONs"),
             ("Phase", "clients set to training or prediction"),
             ("Data", "source pieces sent, then startCasting"),
             ("Stream", "batches hop router to router to workers"),
             ("Collect", "results → API endpoint → NerlWorld")]
    sw = (W - 64) / len(steps)
    LY = 1010
    for i, (h, d) in enumerate(steps):
        x0 = 32 + i * sw
        add(f'<circle cx="{x0+14:.0f}" cy="{LY}" r="11" fill="{c["crimson_fill"]}"/>')
        add(t(round(x0 + 14), LY + 4, str(i + 1), "num", "middle"))
        add(t(round(x0 + 32), LY + 5, h, "h3"))
        add(t(round(x0 + 32), LY + 24, d, "small"))
        if i < len(steps) - 1:
            add(f'<path d="M{x0+sw-18:.0f} {LY-5}l5 5-5 5" class="neu"/>')

    add('</svg>')
    return "\n".join(x for x in o if x)


if __name__ == "__main__":
    out = sys.argv[1]
    for name in THEMES:
        with open(f"{out}/nerlnet-architecture-{name}.svg", "w") as f:
            f.write(build(name) + "\n")
