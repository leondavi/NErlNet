#!/usr/bin/env python3
"""Generate the figures of the Nerlnet GitHub wiki (light + dark).

Usage:
    python3 docs/tools/gen_wiki_figures.py <wiki>/images/figures [--svg-dir DIR] [--svg-only] [name-filter ...]

Every figure is drawn once (theme-neutral) as SVG and rendered to a 2x PNG
(1920 px wide, sRGB) for the wiki: <slug>-light.png and <slug>-dark.png.
PNG rendering uses rsvg-convert; pngquant and oxipng shrink the files when
they are installed. The SVG sources go to --svg-dir (default: a temporary
directory). The visual language lives in nerl_figure_style.py; facts (entity
names, messages, states) follow the code of release 1.7.2.

Author: David Leon
"""
import os
import shutil
import subprocess
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from nerl_figure_style import Figure, text_width, rounded_path, fmt  # noqa: E402

FIGURES = []


def figure(fn):
    FIGURES.append(fn)
    return fn


# ====================================================================== shared pieces
def api_card(f, x, y, w=150, h=74, sub="NerlWorld · Jupyter", title="API endpoint"):
    w = max(w, 56 + 16 + max(text_width(title, 15, bold=True), *(text_width(t, 13.5) for t in sub.split("\n"))))
    f.card(x, y, w, h)
    f.icon_chip("api", x + 12, y + 14, 34, "R")
    f.text(x + 56, y + 31, title, "h3")
    f.text(x + 56, y + 49, sub.split("\n")[0], "small")
    if "\n" in sub:
        f.text(x + 56, y + 64, sub.split("\n")[1], "small")
    return w


def mid_arrow(f, x1, y1, x2, y2, r1, r2, cls="dat", gap=6):
    """A flow arrow drawn over a tube, between two bubbles."""
    import math
    d = math.hypot(x2 - x1, y2 - y1)
    ux, uy = (x2 - x1) / d, (y2 - y1) / d
    a = (x1 + ux * (r1 + gap), y1 + uy * (r1 + gap))
    b = (x2 - ux * (r2 + gap + 2), y2 - uy * (r2 + gap + 2))
    f.arrow([a, b], cls, layer="over")


def local_cluster(f, top, variant):
    """The cluster of examples/local_single_machine (one device, one router, two sources, two clients)."""
    X0, X1 = 224, 932
    Y0, Y1 = top, top + 384
    f.rect(X0, Y0, X1 - X0, Y1 - Y0, "panel", rx=18, layer="bg")
    f.icon("server", X0 + 16, Y0 + 14, 18, "icM", "bg")
    f.rich(X0 + 42, Y0 + 28, [("device ", "cap"), ("local", "mono"), ("  ·  127.0.0.1", "monoS")], "small", layer="bg")
    if variant == "examples":
        f.text(X1 - 16, Y0 + 28, "1 device · 1 router · 2 sources · 2 clients · 4 workers", "faint", "end", layer="bg")
    f.plate = "plateP"
    MS = (336, Y0 + 96)
    S1, S2 = (336, Y0 + 200), (336, Y0 + 308)
    R = (486, Y0 + 210)
    C1, C2 = (676, Y0 + 140), (676, Y0 + 280)
    W = {"worker_1": (836, Y0 + 104), "worker_2": (836, Y0 + 170), "worker_3": (836, Y0 + 246), "worker_4": (836, Y0 + 312)}
    rb, rr, rw = 28, 32, 19
    # links
    f.tube(*MS, *R, rb, rr)
    for s in (S1, S2):
        f.tube(*s, *R, rb, rr)
    for c in (C1, C2):
        f.tube(*R, *c, rr, rb)
    for wn, wp in W.items():
        c = C1 if wn in ("worker_1", "worker_2") else C2
        f.path(f"M{c[0] + rb * 0.56} {c[1]}C{c[0] + 70} {c[1]} {wp[0] - 60} {wp[1]} {wp[0] - rw * 0.56} {wp[1]}", "hair")
    # flows
    mid_arrow(f, *S1, *R, rb, rr)
    mid_arrow(f, *S2, *R, rb, rr)
    mid_arrow(f, *R, *C1, rr, rb)
    mid_arrow(f, *R, *C2, rr, rb)
    # API endpoint (outside the device in the drawing: it is how you drive the cluster)
    aw = api_card(f, 18, MS[1] - 37, 150, 74, "NerlWorld, Jupyter\nor a script" if variant != "roles" else "NerlWorld, Jupyter\nPython ApiServer")
    f.arrow([(20 + aw, MS[1] - 7), (MS[0] - rb - 6, MS[1] - 7)], "ctl", layer="over")
    f.arrow([(MS[0] - rb - 6, MS[1] + 7), (20 + aw, MS[1] + 7)], "res", layer="over")
    # bubbles
    f.bubble(*MS, rb, "main", "mainServer", "conductor" if variant == "roles" else "orchestrates", label="right")
    f.bubble(*R, rr, "router", "router_1", "post office" if variant == "roles" else "forwards every message", label="below")
    if variant == "roles":
        f.bubble(*S1, rb, "source", "source_1", "data feeder", label="below")
        f.bubble(*S2, rb, "source", "source_2", "data feeder", label="below")
    else:
        f.bubble(*S1, rb, "source", "source_1", "round robin", label="below", tag_cls="tagT")
        f.bubble(*S2, rb, "source", "source_2", "broadcast", label="below", tag_cls="tagT")
    f.bubble(*C1, rb, "client", "client_1", "hosts workers" if variant == "roles" else None, label="below")
    f.bubble(*C2, rb, "client", "client_2", "hosts workers" if variant == "roles" else None, label="below")
    for wn, wp in W.items():
        f.bubble(*wp, rw, "worker", wn, label="right")
    f.packet((S1[0] + R[0]) / 2 - 10, S1[1])
    f.packet((S2[0] + R[0]) / 2 - 10, (S2[1] + R[1]) / 2 + 2)
    f.plate = "plate"
    return MS, S1, S2, R, C1, C2, W, Y1


# ====================================================================== Quick Start / Examples / DML
@figure
def quick_start_1():
    f = Figure("quick-start-1", "The example cluster of the quick start",
               "One device, local at 127.0.0.1, hosts every entity of examples/local_single_machine. The API endpoint "
               "(NerlWorld, Jupyter or a script) drives mainServer. mainServer, the sources source_1 and source_2 and the "
               "clients client_1 and client_2 are all connected through router_1. source_1 deals its batches round robin "
               "to worker_1 and worker_2 on client_1, so they train on different batches; source_2 broadcasts to worker_3 "
               "and worker_4 on client_2, so both receive identical batches.", 960, 584)
    f.frame("Quick start", "The example cluster: one machine, every entity",
            legend=[("ctl", "Control"), ("res", "Results"), ("dat", "Data batches"), ("lnk", "Link")])
    *_, yb = local_cluster(f, 92, "policies")
    # what each worker receives
    y = yb + 26
    f.rect(28, y, 440, 64, "noteT", rx=12)
    f.rich(44, y + 26, [("source_1 · round robin  ", "lblT"), ("batches alternate", "small")], "small")
    f.text(44, y + 46, "worker_1 and worker_2 train on different batches", "small")
    f.rect(492, y, 440, 64, "noteT", rx=12)
    f.rich(508, y + 26, [("source_2 · broadcast  ", "lblT"), ("every batch to every target", "small")], "small")
    f.text(508, y + 46, "worker_3 and worker_4 receive identical batches", "small")
    return f


@figure
def examples_1():
    f = Figure("examples-1", "Single-machine baseline topology",
               "Everything runs on this computer, device local at 127.0.0.1: mainServer, router_1, two CSV sources and two "
               "clients hosting four libtorch workers that share one model. The ApiServer, in a notebook or behind NerlWorld, "
               "talks to mainServer. source_1 deals round robin to worker_1 and worker_2 on client_1; source_2 broadcasts to "
               "worker_3 and worker_4 on client_2.", 960, 500)
    f.frame("examples/local_single_machine", "Single-machine baseline",
            legend=[("ctl", "Control"), ("res", "Results"), ("dat", "Data batches"), ("lnk", "Link")])
    local_cluster(f, 92, "examples")
    return f


@figure
def distributed_machine_learning_explained_2():
    f = Figure("distributed-machine-learning-explained-2", "How Nerlnet models a distributed system",
               "The entities of the single-machine example: the API endpoint (NerlWorld or Jupyter) talks to mainServer, the "
               "conductor. router_1, the post office, connects mainServer, the data feeders source_1 and source_2 and the clients "
               "client_1 and client_2, which host the learners worker_1 to worker_4. All entities run on one device.", 960, 500)
    f.frame("Entities", "Five building blocks, one device",
            legend=[("ctl", "Control"), ("res", "Results"), ("dat", "Data batches"), ("lnk", "Link")])
    local_cluster(f, 92, "roles")
    return f



# ====================================================================== collaboration patterns
def link_fed(f, a, b, ra, rb, both=True, cls="fed"):
    """Violet model-exchange line between two bubbles (arrowheads at both ends by default)."""
    import math
    (x1, y1), (x2, y2) = a, b
    d = math.hypot(x2 - x1, y2 - y1)
    ux, uy = (x2 - x1) / d, (y2 - y1) / d
    p = (x1 + ux * (ra + 5), y1 + uy * (ra + 5))
    q = (x2 - ux * (rb + 5), y2 - uy * (rb + 5))
    f.arrow([p, q], cls, both=both, layer="links")


def device_node(f, cx, cy, dev, kind, name, tag=None, r=22, dw=72, tag_cls="tag", icon=None, label=True):
    """A model on a device: the bubble floats just above a device silhouette, the label sits below it."""
    f.device(dev, cx, cy + r + 4, dw)
    f.bubble(cx, cy, r, kind, icon=icon)
    if label:
        dh = {"laptop": .64, "board": .62, "edge": .6, "phone": .72, "camera": .62, "sensor": .68, "server": .7, "gateway": .56}[dev]
        y = cy + r + 4 + dw * dh + 20
        f.plate_text(cx, y, name, "h3", "middle", size=15, bold=True, pad=3)
        if tag:
            f.plate_text(cx, y + 18, tag, tag_cls, "middle", size=13, pad=3)


def exchange(f, a, b, ra, rb, bow=0.0, chips=True, t_up=.3, t_down=.62, spread=7):
    """A model exchange between a client a and a server b: the update rises (dashed), the global model returns (solid)."""
    import math
    (x1, y1), (x2, y2) = a, b
    d = math.hypot(x2 - x1, y2 - y1)
    ux, uy = (x2 - x1) / d, (y2 - y1) / d
    nx, ny = -uy * spread, ux * spread
    pa = (x1 + ux * (ra + 7), y1 + uy * (ra + 7))
    pb = (x2 - ux * (rb + 7), y2 - uy * (rb + 7))
    mid = ((pa[0] + pb[0]) / 2 - uy * bow, (pa[1] + pb[1]) / 2 + ux * bow)
    up = f"M{pa[0] + nx:.1f} {pa[1] + ny:.1f}Q{mid[0] + nx:.1f} {mid[1] + ny:.1f} {pb[0] + nx:.1f} {pb[1] + ny:.1f}"
    dn = f"M{pb[0] - nx:.1f} {pb[1] - ny:.1f}Q{mid[0] - nx:.1f} {mid[1] - ny:.1f} {pa[0] - nx:.1f} {pa[1] - ny:.1f}"
    f.curve(up, "fedD")
    f.curve(dn, "fed")

    def q(p0, c, p1, t):
        return ((1 - t) ** 2 * p0[0] + 2 * (1 - t) * t * c[0] + t * t * p1[0], (1 - t) ** 2 * p0[1] + 2 * (1 - t) * t * c[1] + t * t * p1[1])
    pu = q((pa[0] + nx, pa[1] + ny), (mid[0] + nx, mid[1] + ny), (pb[0] + nx, pb[1] + ny), t_up)
    pd = q((pb[0] - nx, pb[1] - ny), (mid[0] - nx, mid[1] - ny), (pa[0] - nx, pa[1] - ny), t_down)
    if chips:
        f.model_chip(pu[0] + nx * 1.8, pu[1] + ny * 1.8, "V", w=38, h=24)
    f.spark(pd[0], pd[1], "V", 2.6)


@figure
def distributed_machine_learning_explained_1():
    f = Figure("distributed-machine-learning-explained-1", "The main ways to split the work",
               "Five patterns side by side. Independent workers: each worker learns from its own part of the data stream and "
               "nothing is exchanged between workers. Federated: clients send weights or updates to a server, which returns a "
               "global model. Hierarchical: updates go to local aggregators, then to a global server. Gossip: peers exchange "
               "models with their neighbours, without a server. Fusion: members send predictions to a fuser, which combines "
               "them. Model-parallel or split learning is not implemented.", 960, 450)
    f.frame("Distributed learning", "Five ways to split the work, all available in Nerlnet",
            legend=[("dat", "Data"), ("fed", "Models"), ("res", "Predictions")])
    pw, gap, top, ph = 171.2, 12, 92, 316
    specs = [("Independent", "plain workers", "the data stream", "nothing"),
             ("Federated", "federated", "the data", "weights, via a server"),
             ("Hierarchical", "hierarchical", "the data, by site", "updates, per site"),
             ("Gossip", "gossip", "the data", "models, peer to peer"),
             ("Fusion", "fusion", "the data", "predictions")]
    for i, (name, para, splits, exch) in enumerate(specs):
        x = 28 + i * (pw + gap)
        cx = x + pw / 2
        f.card(x, top, pw, ph, layer="bg")
        f.text(x + 16, top + 30, name, "h2", layer="bg")
        f.pill(x + 16, top + 40, para, "chipV" if i else "chip", "tagV" if i else "tag", mono=bool(i), layer="bg")
        cy = top + 150
        if i == 0:
            for dx in (-36, 36):
                f.arrow([(cx + dx, cy - 70), (cx + dx, cy - 26)], "dat")
                f.packet(cx + dx, cy - 56)
                f.bubble(cx + dx, cy, 18, "worker")
            f.path(f"M{cx} {cy - 30}V{cy + 30}", "hairD")
        elif i == 1:
            S = (cx, cy - 48)
            for c_ in [(cx - 52, cy + 36), (cx, cy + 42), (cx + 52, cy + 36)]:
                link_fed(f, S, c_, 19, 15)
                f.bubble(*c_, 15, "worker")
            f.bubble(*S, 19, "fed")
            f.spark(cx - 26, cy - 6, "V", 2.2)
        elif i == 2:
            G = (cx, cy - 58)
            A = [(cx - 40, cy), (cx + 40, cy)]
            Wk = [(cx - 62, cy + 54), (cx - 20, cy + 56), (cx + 20, cy + 56), (cx + 62, cy + 54)]
            for j, a in enumerate(A):
                link_fed(f, G, a, 17, 14)
                for w in Wk[2 * j:2 * j + 2]:
                    link_fed(f, a, w, 14, 12)
            for w in Wk:
                f.bubble(*w, 12, "worker")
            for a in A:
                f.bubble(*a, 14, "fed")
            f.bubble(*G, 17, "fed")
        elif i == 3:
            P = [(cx, cy - 52), (cx + 52, cy), (cx, cy + 52), (cx - 52, cy)]
            for j in range(4):
                link_fed(f, P[j], P[(j + 1) % 4], 16, 16)
            for p_ in P:
                f.bubble(*p_, 16, "worker")
            f.spark(cx + 26, cy - 26, "V", 2.2)
        else:
            M = [(cx - 50, cy - 50), (cx - 50, cy), (cx - 50, cy + 50)]
            F = (cx + 24, cy)
            for m in M:
                link_fed(f, m, F, 14, 19, both=False, cls="res")
                f.bubble(*m, 14, "worker")
            f.bubble(*F, 19, "fed", icon="merge")
            f.arrow([(F[0] + 25, cy), (x + pw - 12, cy)], "res")
        fy = top + ph - 70
        f.path(f"M{x + 16} {fy - 22}H{x + pw - 16}", "hair", "bg")
        f.text(x + 16, fy, "SPLITS", "cap")
        f.text(x + 16, fy + 18, splits, "small")
        f.text(x + 16, fy + 42, "EXCHANGES", "cap")
        f.text(x + 16, fy + 60, exch, "small")
    f.text(28, top + ph + 32, "Model parallel / split learning (one model's layers split across devices) is not implemented yet; it is on the roadmap.",
           "faint")
    return f


@figure
def federated_learning_explained_1():
    f = Figure("federated-learning-explained-1", "One federated round",
               "The server worker sends global model version 1 to the client workers worker_1 and worker_2. Each client trains on "
               "its own batches for local_steps batches, then sends its update to the server. The server aggregates the updates, "
               "for example with a weighted average (FedAvg), and sends global model version 2 to every client, which starts the "
               "next round.", 960, 600)
    f.frame("Federated learning", "One round: broadcast, train locally, aggregate",
            legend=[("fed", "Global model"), ("fedD", "Client update"), ("dat", "Local batches")])
    xs = {"S": 250, "A": 560, "B": 820}
    top, bot = 116, 584
    for x in xs.values():
        f.lifeline(x, top + 30, bot - 10)
    f.bubble(xs["S"], top, 24, "fed", "Server worker", "aggregates", label="right", tag_cls="tagV")
    f.bubble(xs["A"], top, 24, "worker", "worker_1", "client", label="right")
    f.bubble(xs["B"], top, 24, "worker", "worker_2", "client", label="right")
    f.path("M60 196V462M60 196h8M60 462h8", "neu", "under")
    f.text(48, 330, "round 1", "capV", "middle", extra=' transform="rotate(-90 48 330)"')
    f.message(xs["S"], xs["A"], 204, "global model · version 1", "fed")
    f.message(xs["S"], xs["B"], 240, "global model · version 1", "fed")
    f.model_chip(xs["A"] - 46, 204, "V")
    f.rect(xs["A"] - 76, 266, xs["B"] - xs["A"] + 152, 76, "noteT", rx=14, layer="under")
    for x in (xs["A"], xs["B"]):
        for j in range(3):
            f.packet(x - 30 + j * 30, 290, layer="over")
    f.text((xs["A"] + xs["B"]) / 2, 328, "each client trains on its own batches for local_steps batches", "small", "middle")
    f.message(xs["A"], xs["S"], 378, "update from worker_1", "fedD")
    f.message(xs["B"], xs["S"], 414, "update from worker_2", "fedD")
    f.model_chip(xs["S"] + 50, 378, "V")
    f.rect(xs["S"] - 124, 434, 248, 56, "noteV", rx=14, layer="over")
    f.text(xs["S"], 456, "aggregate", "lblV", "middle", layer="top")
    f.text(xs["S"], 476, "e.g. FedAvg: a weighted average", "small", "middle", layer="top")
    f.message(xs["S"], xs["A"], 520, "global model · version 2", "fed")
    f.message(xs["S"], xs["B"], 556, "global model · version 2", "fed")
    f.text(48, 540, "round 2", "capV", "middle", extra=' transform="rotate(-90 48 540)"')
    f.path("M60 506V580M60 506h8", "neu", "under")
    return f


@figure
def models_collaborating_on_the_edge_1():
    f = Figure("models-collaborating-on-the-edge-1", "Pattern 1: the federated star",
               "The server worker ws runs on a server and holds the global model. Four client workers, w1 on a single-board "
               "computer, w2 on a phone, w3 on a laptop and w4 on an edge board, train on their own data. Every round each client "
               "sends its update (model weights) up to ws, ws aggregates them and sends the new global model back down to every "
               "client. Names as in the JSON of this pattern.", 960, 500)
    f.frame("Pattern 1 · federated", "The federated star",
            legend=[("fedD", "Update, up"), ("fed", "Global model, down")])
    S = (480, 146)
    cl = [(170, 336, "board", "w1"), (370, 352, "phone", "w2"), (590, 352, "laptop", "w3"), (790, 336, "edge", "w4")]
    for x, y, dev, n in cl:
        exchange(f, (x, y), S, 22, 32, bow=0, t_up=.28, t_down=.55)
    f.bubble(*S, 34, "fed")
    f.ring_progress(*S, 48, .7)
    f.text(S[0] + 64, S[1] - 18, "ws", "h2 mn")
    f.text(S[0] + 64, S[1] + 2, "server worker", "tagV")
    f.text(S[0] + 64, S[1] + 20, "holds the global model", "small")
    f.text(S[0] - 64, S[1] - 34, "round r", "capV", "end")
    for x, y, dev, n in cl:
        device_node(f, x, y, dev, "worker", n, "client", r=22, dw=64)
    f.note(28, 96, 236, ["Each client trains on its own data", "and sends its update every round;", "ws averages them (fedavg) and",
                          "sends the new model to all."], title="EVERY ROUND", title_cls="capV", tone="noteV")
    return f


@figure
def models_collaborating_on_the_edge_2():
    f = Figure("models-collaborating-on-the-edge-2", "Pattern 2: the hierarchy",
               "Three tiers. In the core, the global server wg. At the edge, two aggregators: aggA on a gateway of site A and aggB "
               "on a gateway of site B. On the devices, w1 and w2 at site A and w3 and w4 at site B. Updates rise tier by tier, "
               "each aggregator sending one sample-weighted update for its site, and the global model comes back down the same "
               "way. In the example file, client c1 hosts w1, w2 and aggA, and client c2 hosts w3, w4 and aggB, so traffic "
               "inside a site never touches the network. Names as in the JSON of this pattern.", 960, 600)
    f.frame("Pattern 2 · hierarchical", "The hierarchy: edge aggregators",
            legend=[("fedD", "Update, up"), ("fed", "Global model, down")])
    tiers = [(150, "CORE"), (318, "EDGE"), (486, "DEVICES")]
    for y, lab in tiers:
        f.add(f'<path d="M150 {y - 26}H870L830 {y + 30}H110Z" class="tier"/>', "bg")
        f.text(40, y + 6, lab, "cap", layer="bg")
    for x0, lab in ((150, "site A · client c1"), (510, "site B · client c2")):
        f.rect(x0, 264, 300, 300, "siteBand", rx=22, layer="bg")
        f.text(x0 + 300 - 16, 556, lab, "capV", "end", layer="bg")
    G = (480, 130)
    A, B = (300, 296), (660, 296)
    W = [(220, 462, "board"), (380, 462, "phone"), (580, 462, "laptop"), (740, 462, "edge")]
    exchange(f, A, G, 24, 30, t_up=.35, t_down=.55)
    exchange(f, B, G, 24, 30, t_up=.35, t_down=.55)
    for i, (x, y, dev) in enumerate(W):
        exchange(f, (x, y), A if i < 2 else B, 20, 24, chips=False, t_down=.5, spread=6)
    f.device("server", G[0], G[1] + 34, 52)
    f.bubble(*G, 30, "fed")
    f.text(G[0] + 46, G[1] - 4, "wg", "h2 mn")
    f.text(G[0] + 46, G[1] + 16, "global server", "tagV")
    for (x, y), n in ((A, "aggA"), (B, "aggB")):
        f.device("gateway", x, y + 28, 58)
        f.bubble(x, y, 24, "fed")
        f.text(x + 40, y - 2, n, "h3 mn")
        f.text(x + 40, y + 16, "aggregator", "tagV")
    for i, (x, y, dev) in enumerate(W):
        f.device(dev, x, y + 24, 54)
        f.bubble(x, y, 20, "worker")
        f.text(x + 34, y + 5, f"w{i + 1}", "h3 mn")
    f.note(640, 92, 292, ["One aggregated update per site crosses", "the core; messages inside a client", "never touch the network."],
           title="WHY IT SAVES BANDWIDTH", title_cls="capV", tone="noteV")
    return f


@figure
def models_collaborating_on_the_edge_3():
    f = Figure("models-collaborating-on-the-edge-3", "Pattern 3: gossip",
               "Four peers in a ring, with no server: p1 on a single-board computer, p2 on a phone, p3 on a laptop and p4 on an "
               "edge board. Every mix_every_steps local batches, each peer sends its model to its neighbours and blends its own "
               "model with the latest models it heard from them (Metropolis weights, asynchronous), so knowledge spreads one hop "
               "per exchange. Names as in the JSON of this pattern.", 960, 520)
    f.frame("Pattern 3 · gossip", "Gossip: no server at all", legend=[("fed", "Model to a neighbour")])
    import math
    C = (320, 282)
    rx, ry = 222, 128
    f.add(f'<ellipse cx="{C[0]}" cy="{C[1]}" rx="{rx}" ry="{ry}" class="ringPath"/>', "under")
    ang = [-90, 0, 90, 180]
    P = [(C[0] + rx * math.cos(math.radians(a)), C[1] + ry * math.sin(math.radians(a))) for a in ang]
    devs = ["board", "phone", "laptop", "edge"]
    for j in range(4):
        a0, a1 = ang[j], ang[(j + 1) % 4] + (360 if j == 3 else 0)
        for k, off in enumerate((-9, 9)):
            pts = []
            for t in [i / 24 for i in range(25)]:
                a = math.radians(a0 + (a1 - a0) * (.2 + .6 * t))
                pts.append((C[0] + (rx + off) * math.cos(a), C[1] + (ry + off * .6) * math.sin(a)))
            if k == 1:
                pts = pts[::-1]
            d = "M" + "L".join(f"{x:.1f} {y:.1f}" for x, y in pts)
            f.curve(d, "fed")
            mx, my = pts[12]
            if k == 0:
                f.model_chip(mx + (mx - C[0]) * .12, my + (my - C[1]) * .2, "V", w=38, h=24)
            else:
                f.spark(*pts[17], "V", 2.4)
    f.add(f'<circle cx="{C[0]}" cy="{C[1]}" r="38" class="hairD"/>', "under")
    f.text(C[0], C[1] - 2, "no server", "faint", "middle")
    f.text(C[0], C[1] + 15, "mix with neighbours", "faint", "middle")
    for i, (p_, dev) in enumerate(zip(P, devs)):
        f.device(dev, p_[0], p_[1] + 26, 52)
        f.bubble(p_[0], p_[1], 22, "worker")
        lx = p_[0] + (34 if i != 3 else -34)
        an = "start" if i != 3 else "end"
        f.text(lx, p_[1] - 2, f"p{i + 1}", "h3 mn", an)
        f.text(lx, p_[1] + 16, "peer", "tag", an)
    x = 656
    f.card(x, 110, 276, 260)
    f.text(x + 20, 140, "EVERY mix_every_steps BATCHES", "capV")
    rows = [("1", "send my model to my neighbours"), ("2", "blend it with the latest models"), ("", "heard from them (Metropolis)"),
            ("3", "keep training: a slow peer"), ("", "never blocks a fast one")]
    y = 176
    for n, t in rows:
        if n:
            f.badge(x + 30, y - 5, n, r=11, cls="badgeN")
        f.text(x + 52, y, t, "body")
        y += 26 if n else 34
    f.text(x + 20, 352, "ring · full · k_regular · connection_map", "faint")
    return f


def pred_chip(f, x, y, vals, tone="T", w=46, h=30, layer="over"):
    """A prediction travelling: a small card with class-probability bars."""
    f.rect(x - w / 2, y - h / 2, w, h, "card", rx=6, layer=layer, extra=f' filter="url(#{f.uid}-sh)"')
    bw = (w - 10) / len(vals)
    for i, v in enumerate(vals):
        bh = (h - 9) * v
        f.rect(x - w / 2 + 5 + i * bw + bw * .18, y + h / 2 - 4.5 - bh, bw * .64, bh, "barT" if v == max(vals) else "barN", rx=1, layer=layer)


@figure
def models_collaborating_on_the_edge_4():
    f = Figure("models-collaborating-on-the-edge-4", "Pattern 4: prediction fusion",
               "Three members m1 to m3, each on its own camera, train independently. At prediction time every member sends its "
               "prediction of each batch to the fuser f, which combines the predictions of the same batch (sum_prob averages them, "
               "majority takes a per-sample vote) and reports one fused prediction per batch. With image tiles, the source cuts "
               "every image into a grid and sends each member only its tile. Names as in the JSON of this pattern.", 960, 500)
    f.frame("Pattern 4 · fusion", "Prediction fusion: a panel of experts",
            legend=[("dat", "Tile"), ("res", "Prediction")])
    tx, ty, tw, th = 40, 150, 150, 150
    f.text(tx, ty - 18, "ONE IMAGE · 1 × 3 TILES", "capT")
    f.card(tx, ty, tw, th)
    f.icon("image", tx + 40, ty + 40, 70, "icT")
    for k in range(3):
        f.rect(tx + 8 + k * 45, ty + 8, 43, th - 16, "tileB" if k == 1 else "tileA", rx=7)
        f.text(tx + 29.5 + k * 45, ty + th - 16, str(k), "tag", "middle")
    ys = [140, 258, 376]
    MX = 400
    for k, y in enumerate(ys):
        f.arrow([(tx + tw + 4, ty + 34 + k * 41), (MX - 74, y + 6)], "dat")
    F = (690, 258)
    vals = [[.2, .7, .1], [.3, .5, .2], [.15, .75, .1]]
    for k, y in enumerate(ys):
        f.device("camera", MX - 40, y - 14, 46)
        f.bubble(MX + 18, y, 22, "worker")
        f.text(MX + 18, y + 40, f"m{k + 1}", "h3 mn", "middle")
        f.arrow([(MX + 44, y), (F[0] - 40, F[1] + (k - 1) * 16)], "res")
        pred_chip(f, MX + 44 + (F[0] - 40 - MX - 44) * .5, y + (F[1] + (k - 1) * 16 - y) * .5 - 2, vals[k])
    f.device("edge", F[0], F[1] + 38, 60)
    f.bubble(*F, 34, "fed", icon="merge")
    f.text(F[0], F[1] + 100, "f · fuser", "h3", "middle")
    f.text(F[0], F[1] + 118, "sum_prob · majority", "tagV", "middle")
    f.arrow([(F[0] + 40, F[1]), (790, F[1])], "res")
    f.card(796, 196, 136, 124)
    f.text(864, 222, "fused prediction", "tag", "middle")
    for k, v in enumerate([.22, .66, .12]):
        hgt = 60 * v
        f.rect(830 + k * 24, 290 - hgt, 16, hgt, "barT" if k == 1 else "barN", rx=2)
    f.text(864, 310, "one per batch", "faint", "middle")
    f.text(480, 478, "members never exchange weights: only predictions travel, and only at prediction time", "faint", "middle")
    return f


@figure
def quantization_and_wire_precision_1():
    f = Figure("quantization-and-wire-precision-1", "Where Nerlnet lets you choose precision",
               "Three independent choices. 1: the source sends data batches in a wire type (nerltensorType: float 4 bytes per "
               "value, float16 or bfloat16 2 bytes, uint8 or int8 1 byte). 2: the worker trains and predicts in its compute "
               "precision (model_dtype). 3: collaborating workers encode federated updates (uplink) and global models "
               "(downlink) with the collaboration's compression setting.", 960, 404)
    f.frame("Precision", "Three precision choices, set independently",
            legend=[("dat", "Data batches"), ("fed", "Model exchange")])
    S, W, V = (170, 150), (480, 150), (790, 150)
    f.arrow([(S[0] + 36, S[1]), (W[0] - 38, W[1])], "dat")
    f.arrow([(W[0] + 38, W[1] - 8), (V[0] - 36, V[1] - 8)], "fedD")
    f.arrow([(V[0] - 36, V[1] + 8), (W[0] + 38, W[1] + 8)], "fed")
    f.bubble(*S, 30, "source", "source", label="below")
    f.bubble(*W, 32, "worker", "worker", label="below")
    f.bubble(*V, 30, "fed", "server worker", label="below")
    f.plate_text((S[0] + W[0]) / 2 + 12, S[1] - 12, "data batches", "lblT")
    f.badge((S[0] + W[0]) / 2 - 50, S[1] - 16, 1)
    f.badge(W[0] + 26, W[1] - 26, 2)
    f.plate_text((W[0] + V[0]) / 2 + 12, W[1] - 20, "update · uplink", "lblV")
    f.badge((W[0] + V[0]) / 2 - 62, W[1] - 24, 3)
    f.plate_text((W[0] + V[0]) / 2, W[1] + 30, "global model · downlink", "lblV")
    cards = [(35, "1", "Data on the wire", "nerltensorType", "per source piece, exp file",
              ["float · 4 bytes per value", "float16 · bfloat16 · 2 bytes", "uint8 · int8 · 1 byte"]),
             (345, "2", "Model compute", "model_dtype", "worker train parameters",
              ["auto (default)", "match_input", "float32 · float16 · bfloat16"]),
             (655, "3", "Federated updates", "compression", "per collaboration",
              ["uplink and downlink codecs", "none · float16 · bfloat16 · int8", "delta_int8 · topk · randk"])]
    for x, n, t, key, where, lines in cards:
        y = 228
        f.card(x, y, 270, 154)
        f.badge(x + 22, y + 24, n)
        f.text(x + 42, y + 29, t, "h3")
        f.text(x + 16, y + 54, key, "monoR")
        f.text(x + 16, y + 72, where, "faint")
        for j, ln in enumerate(lines):
            f.circle(x + 20, y + 96 + j * 19 - 4.5, 2.4, "dot")
            f.text(x + 30, y + 96 + j * 19, ln, "small")
    return f



# ====================================================================== app flow, sequences
def head_card(f, cx, y, title, sub, icon="server", tone="N", w=None):
    """A lifeline head for a non-entity participant (a device, a process)."""
    w = w or max(text_width(title, 13.5, bold=True), text_width(sub, 12)) + 66
    x = cx - w / 2
    f.card(x, y, w, 50)
    f.icon_chip(icon, x + 10, y + 10, 30, tone)
    f.text(x + 50, y + 22, title, "h3")
    f.text(x + 50, y + 39, sub, "small")
    return y + 50


@figure
def nerlnet_app_flow_1():
    f = Figure("nerlnet-app-flow-1", "Nerlnet app flow overview",
               "Seven steps. Once per device: 1 install and build (nerlnet doctor checks it), 2 start Nerlnet on every device "
               "(nerlnet run daemon start; the initiator listens on port 8484). For every experiment: 3 prepare the experiment "
               "(ApiServer.initialization), 4 deploy the cluster (send_jsons_to_devices), 5 run the phases, training and "
               "prediction (run_all_experiment_phases), 6 results and statistics (Stats objects), 7 end the session or stop. "
               "New in 1.7.2: after ending a session the next experiment starts again at step 3 on the same running devices.", 960, 440)
    f.frame("App flow", "From install to results, one experiment after another",
            legend=[("neu", "Next step"), ("ctl", "Next experiment (1.7.2)")])
    f.text(28, 106, "ONCE PER DEVICE", "cap")
    f.text(122, 256, "EVERY EXPERIMENT", "cap")
    steps_a = [("1", ["Install and build"], "nerlnet doctor"),
               ("2", ["Start Nerlnet on every device"], "nerlnet run daemon start")]
    steps_b = [("3", ["Prepare the", "experiment"], "initialization"),
               ("4", ["Deploy the", "cluster"], "send_jsons_to_devices"),
               ("5", ["Run the phases:", "training, prediction"], "run_all_experiment_phases"),
               ("6", ["Results and", "statistics"], "generate_stats"),
               ("7", ["End the session", "or stop"], "end_session")]

    def wid(st):
        _, tl, c = st
        return max(max(text_width(t, 15, bold=True) for t in tl), text_width(c, 13, mono=True) + 14) + 20

    def draw(x, y, w, st, h=112):
        n, tl, c = st
        f.card(x, y, w, h)
        f.badge(x + 24, y + 24, n)
        for j, t in enumerate(tl):
            f.text(x + 14, y + 58 + j * 17, t, "h3")
        cw = text_width(c, 13, mono=True) + 14
        f.rect(x + 12, y + h - 32, cw, 22, "chip", rx=6)
        f.text(x + 19, y + h - 16.5, c, "monoS")
    xa = 28
    boxes_a = []
    for st in steps_a:
        w = wid(st)
        draw(xa, 118, w, st, h=96)
        boxes_a.append((xa, w))
        xa += w + 28
    f.arrow([(boxes_a[0][0] + boxes_a[0][1] + 4, 166), (boxes_a[1][0] - 4, 166)], "neu")
    ws = [wid(st) for st in steps_b]
    gap = (904 - sum(ws)) / 4
    assert gap >= 8, gap
    x = 28
    boxes = []
    for st, w in zip(steps_b, ws):
        draw(x, 264, w, st)
        boxes.append((x, w))
        x += w + gap
    for (x0, w0), (x1, _) in zip(boxes, boxes[1:]):
        f.arrow([(x0 + w0 + 3, 320), (x1 - 3, 320)], "neu")
    # step 2 -> step 3
    b2x = boxes_a[1][0] + boxes_a[1][1] / 2
    f.arrow([(b2x, 218), (b2x, 240), (boxes[0][0] + boxes[0][1] / 2, 240), (boxes[0][0] + boxes[0][1] / 2, 260)], "neu")
    # loop 7 -> 3
    x7 = boxes[4][0] + boxes[4][1] / 2
    x3 = boxes[0][0] + boxes[0][1] / 2
    f.arrow([(x7, 378), (x7, 408), (x3, 408), (x3, 380)], "ctl", radius=14)
    f.plate_text((x3 + x7) / 2, 412, "next experiment on the same running devices · New in 1.7.2", "lblR", size=12.5, bold=True)
    # side note
    nx = boxes_a[1][0] + boxes_a[1][1] + 40
    f.note(nx, 118, 932 - nx, ["NerlWorld runs steps 3 to 7 when you press Run experiment.",
                               "Jupyter notebooks and scripts call the same steps", "through the Python API (ApiServer)."],
           title="WHO RUNS THE STEPS")
    return f


@figure
def nerlnet_app_flow_2():
    f = Figure("nerlnet-app-flow-2", "Deploying the cluster",
               "The API endpoint posts /sendJsons with the dc and conn files and the model files to the initiator of the main "
               "server's device on port 8484. That device parses them, configures the transport and starts its local entities, "
               "and forwards the files to the other devices in parallel. Each other device does the same and reports "
               "/jsonReceived (ready) to the main server, as does the main server's own device. When every device is ready "
               "the main server tells the API endpoint.", 960, 548)
    f.frame("Deployment", "send_jsons_to_devices(): one request, every device ready",
            legend=[("ctl", "Request"), ("res", "Acknowledgement")])
    xs = [130, 380, 630, 860]
    top = 96
    head_card(f, xs[0], top, "API endpoint", "ApiServer", "api", "R")
    head_card(f, xs[1], top, "Main server device", "initiator · :8484", "server")
    head_card(f, xs[2], top, "Other devices", "initiator · :8484", "server")
    f.bubble(xs[3], top + 24, 22, "main", "mainServer", label="left")
    for x in xs:
        f.lifeline(x, top + 54, 512)
    y = 196
    f.message(xs[0], xs[1], y, "POST /sendJsons", "ctlS", sub="dc · conn · model files")
    y += 58
    f.activation(xs[1], y - 14, y + 120)
    f.selfnote(xs[1], y, "parse · configure transport · start local entities")
    y += 46
    f.message(xs[1], xs[2], y, "forward dc, conn, model files", "ctlS", sub="to every other device, in parallel")
    y += 58
    f.activation(xs[2], y - 14, y + 64)
    f.selfnote(xs[2], y, "parse · configure · start entities", side="right")
    y += 46
    f.message(xs[2], xs[3], y, "/jsonReceived · ready", "res")
    y += 40
    f.message(xs[1], xs[3], y, "/jsonReceived · ready", "res")
    y += 46
    f.message(xs[3], xs[0], y, "all devices ready", "res")
    f.text(28, 532, "Each device reports /jsonReceived up to 3 times (backoff 500 ms × attempt). Errors are logged and returned by "
                    "GET /status as lastError.", "faint")
    return f


@figure
def nerlnet_app_flow_3():
    f = Figure("nerlnet-app-flow-3", "The messages of one phase",
               "Stage 1, data to sources: the API endpoint sends updateCSV with one data piece per source to the main server, "
               "which forwards each piece; sources answer dataReady. Stage 2, phase change: clientsPhaseUpdate (training or "
               "prediction); the main server sets the phase on the clients, which answer clientReady once all their workers are "
               "ready. Stage 3, casting: startCasting; the main server starts the sources, which stream batches through the "
               "routers at the source frequency; clients report loss values (training) or predictions (prediction). Stage 4, "
               "end of phase: every source reports sourceDone; the main server sets the clients idle (clientIdle, clientReady) "
               "and sends the results as NRES chunks, then phase done. Stage 5: the API endpoint requests statistics and the "
               "main server returns the statistics of every entity.", 960, 1000)
    f.frame("Phase", "One phase, message by message",
            legend=[("ctl", "Command"), ("res", "Acknowledgement, results"), ("dat", "Data batches")])
    xs = [240, 450, 660, 860]
    top = 92
    head_card(f, xs[0], top, "API endpoint", "ApiServer", "api", "R")
    f.bubble(xs[1], top + 24, 22, "main", "mainServer", label="right")
    f.bubble(xs[2], top + 24, 22, "source", "Sources", label="right")
    f.bubble(xs[3] - 40, top + 24, 22, "client", "Clients", "and workers", label="right")
    xs[3] -= 40
    stages = [("1", "Data to", "sources", [(0, 1, "updateCSV", "ctlS", "one data piece per source"), (1, 2, "forward each piece", "ctlS", None),
                                          (2, 1, "dataReady", "res", None)]),
              ("2", "Phase", "change", [(0, 1, "clientsPhaseUpdate", "ctlS", "training or prediction"), (1, 3, "set phase", "ctlS", None),
                                       (3, 1, "clientReady", "res", "all workers ready")]),
              ("3", "Casting", "", [(0, 1, "startCasting", "ctlS", None), (1, 2, "start casting", "ctlS", None),
                                    (2, 3, "batches via routers", "dat", "at the source frequency"),
                                    (3, 1, "loss values or predictions", "res", None)]),
              ("4", "End of", "phase", [(2, 1, "sourceDone", "res", None), (1, 3, "clientIdle", "ctlS", None), (3, 1, "clientReady", "res", None),
                                       (1, 0, "NRES chunks, then phase done", "res", None)]),
              ("5", "Statistics", "", [(0, 1, "statistics", "ctlS", None), (1, 0, "statistics of every entity", "res", None)])]
    y = 172
    total = sum(sum(56 if m[4] else 40 for m in st[3]) + 26 for st in stages)
    f.h = y + total + 14
    for x in xs:
        f.lifeline(x, top + 54, f.h - 20)
    f.plate = "plateP"
    for n, l1, l2, msgs in stages:
        hgt = sum(56 if m[4] else 40 for m in msgs) + 16
        f.rect(20, y, 920, hgt, "band", rx=12, layer="bg")
        f.badge(46, y + 24, n)
        f.text(66, y + 29, l1, "h3")
        if l2:
            f.text(66, y + 46, l2, "h3")
        yy = y + 34
        for a, b, lab, cls, sub in msgs:
            xa, xb = xs[a], xs[b]
            mono = lab[0].islower() and " " not in lab
            f.message(xa, xb, yy, lab, cls, sub=sub, mono=mono)
            yy += 56 if sub else 40
        y += hgt + 10
    return f


@figure
def statistics_and_results_1():
    f = Figure("statistics-and-results-1", "How results travel",
               "During the phase, workers report loss values and predictions to their clients, which send batched reports "
               "through the routers to the main server. The main server streams them to the API endpoint as NRES chunks; the "
               "last chunk comes right before the phase-done acknowledgement. After the phase, the API endpoint requests "
               "statistics; every entity reports its counters to the main server, which returns the statistics of every "
               "entity. The ApiServer turns each phase into a Stats object.", 960, 486)
    f.frame("Results", "How results and statistics reach you",
            legend=[("res", "Results"), ("ctl", "Request")])
    f.text(28, 108, "DURING THE PHASE", "cap")
    f.text(28, 286, "AFTER THE PHASE", "cap")
    y1 = 176
    W, C, M = (62, y1), (226, y1), (384, y1)
    f.bubble(*W, 26, "worker", "Workers", label="below")
    f.bubble(*C, 26, "client", "Clients", label="below")
    f.bubble(*M, 30, "main", "mainServer", label="below")

    def api_stats(y, sub):
        aw = api_card(f, 566, y - 37, 150, 74, "ApiServer")
        f.card(772, y - 37, 160, 74)
        f.icon_chip("chart", 784, y - 17, 34, "N")
        f.text(828, y - 2, "Stats", "h3")
        f.text(828, y + 16, sub, "small")
        f.arrow([(566 + aw + 3, y), (768, y)], "res")
    api_stats(y1, "one per phase")
    f.message(W[0] + 26, C[0] - 26, y1, "loss · predictions", "res")
    f.message(C[0] + 26, M[0] - 30, y1, "batched reports", "res", sub="via the routers")
    f.message(M[0] + 30, 566, y1, "NRES chunks", "res", sub="until phase done")
    y2 = 360
    M2 = (M[0], y2)
    f.bubble(*M2, 30, "main", "mainServer", label="below")
    f.message(566, M2[0] + 30, y2 - 12, "statistics request", "ctlS")
    f.message(M2[0] + 30, 566, y2 + 18, "statistics of every entity", "res")
    f.rect(20, y2 - 50, 270, 100, "note", rx=12)
    f.text(36, y2 - 25, "every entity and link reports", "small")
    f.text(36, y2 - 6, "its counters to the main server:", "small")
    f.text(36, y2 + 15, "messages · bytes · drops", "bodyI")
    f.text(36, y2 + 35, "plus CPU, memory, compute time", "small")
    f.arrow([(294, y2), (M2[0] - 36, y2)], "res")
    api_stats(y2, "communication")
    f.text(28, 448, "NRES v1: a chunk every results.chunkBytes (4 MiB) or results.flushIntervalMs (2 s).", "faint")
    f.text(28, 466, "A lost chunk marks the phase partial (stats.results_partial).", "faint")
    return f


@figure
def nerlnet_nif_implementation_1():
    f = Figure("nerlnet-nif-implementation-1", "Erlang processes, NIF modules and native libraries",
               "Inside the Erlang VM, workerGeneric calls the train and predict negotiators, which call nerlTorchNIF or "
               "nerlOnnxNIF; sourceStatem calls sourceNIF; the federated controllers call nerlTensorNIF. Across the NIF boundary "
               "(dirty schedulers, every call inside the nif_guard exception barrier) these modules load libnerlnet_torch.so and "
               "libnerlnet_onnx.so (the libtorch and ONNX Runtime engines), libsource_nif.so (CSV parsing and sensor drivers) "
               "and libnerltensor_nif.so (quantization, aggregation and compression kernels). All of them share the NerlTensor "
               "codec of src_cpp/nerltensor.", 960, 600)
    f.frame("Native layer", "From an Erlang process to C++ and back",
            legend=[("neu", "Calls")])
    f.rect(20, 82, 920, 262, "panel", rx=18, layer="bg")
    f.text(40, 106, "ERLANG VM (BEAM)", "cap", layer="bg")
    f.rect(20, 372, 920, 210, "panel", rx=18, layer="bg")
    f.text(920, 396, "NATIVE C++ (.so, loaded into the same VM)", "cap", "end", layer="bg")
    # boundary
    f.path("M20 358H940", "ctl", "over")
    f.plate_text(480, 362, "NIF boundary · dirty schedulers · nif_guard: errors become {error, Msg}, never a crash", "lblR",
                 size=12.5, bold=True)
    cols = [(40, 380), (440, 210), (670, 250)]

    def proc(x, y, w, name, sub, tone="N", icon="cpu", mono=True):
        f.card(x, y, w, 52)
        f.icon_chip(icon, x + 10, y + 10, 32, tone)
        f.text(x + 52, y + 23, name, "mono" if mono else "h3")
        f.text(x + 52, y + 40, sub, "small")

    def mod(x, y, w, name, sub=None, cls="chipR", tcls="monoR"):
        f.rect(x, y, w, 40 if sub else 32, cls, rx=10)
        f.text(x + 12, y + (17 if sub else 21), name, tcls)
        if sub:
            f.text(x + 12, y + 32, sub, "small")
    (x1, w1), (x2, w2), (x3, w3) = cols
    proc(x1, 118, w1, "workerGeneric", "gen_statem · one per worker", "N", "nn")
    proc(x1, 196, w1, "Train and predict negotiators", "small processes, so the worker never blocks", "N", "cpu", mono=False)
    proc(x2, 118, w2, "sourceStatem", "gen_statem", "T", "wave")
    proc(x3, 118, w3, "Federated controllers", "nerlFedServer · nerlFedClient", "V", "nn", mono=False)
    hw = (w1 - 12) / 2
    mod(x1, 288, hw, "nerlTorchNIF")
    mod(x1 + hw + 12, 288, hw, "nerlOnnxNIF")
    mod(x2, 288, w2, "sourceNIF")
    mod(x3, 288, w3, "nerlTensorNIF")
    # native
    mod(x1, 412, hw, "libnerlnet_torch.so", cls="chip", tcls="mono")
    mod(x1 + hw + 12, 412, hw, "libnerlnet_onnx.so", cls="chip", tcls="mono")
    mod(x2, 412, w2, "libsource_nif.so", cls="chip", tcls="mono")
    mod(x3, 412, w3, "libnerltensor_nif.so", cls="chip", tcls="mono")

    def eng(x, y, w, name, sub):
        f.rect(x, y, w, 46, "card", rx=10)
        f.text(x + 12, y + 20, name, "h3")
        f.text(x + 12, y + 37, sub, "small")
    eng(x1, 466, hw, "libtorch", "CPU · CUDA · Apple MPS")
    eng(x1 + hw + 12, 466, hw, "ONNX Runtime", "CPU · CoreML · CUDA")
    eng(x2, 466, w2, "CSV parser · drivers", "TCP · UDP · HTTP · camera")
    eng(x3, 466, w3, "tensor kernels", "quantize · aggregate · compress")
    # codec bar
    f.rect(40, 536, 880, 32, "chipT", rx=10)
    f.rich(480, 557, [("NerlTensor codec  ", "lblT"), ("src_cpp/nerltensor · shared by every library", "small")], anchor="middle")
    # call arrows
    cxs = [x1 + w1 / 2, x2 + w2 / 2, x3 + w3 / 2]
    f.arrow([(cxs[0], 172), (cxs[0], 192)], "neu")
    f.arrow([(x1 + hw / 2, 250), (x1 + hw / 2, 284)], "neu")
    f.arrow([(x1 + hw * 1.5 + 12, 250), (x1 + hw * 1.5 + 12, 284)], "neu")
    for cx in cxs[1:]:
        f.arrow([(cx, 172), (cx, 284)], "neu")
    for cx in (x1 + hw / 2, x1 + hw * 1.5 + 12, cxs[1], cxs[2]):
        f.arrow([(cx, 322), (cx, 408)], "neu")
        f.arrow([(cx, 446), (cx, 462)], "neu")
        f.arrow([(cx, 514), (cx, 532)], "neu")
    return f


@figure
def nerlnet_nif_implementation_2():
    f = Figure("nerlnet-nif-implementation-2", "From a batch to a loss value",
               "workerGeneric, in its train state, calls call_to_train on its train negotiator process and enters the wait state "
               "with the batch timer armed. The negotiator calls nerlTorchNIF:train_nif/3 on a dirty CPU scheduler, which runs "
               "NerlWorkerTorch in libtorch: decode the NerlTensor, split inputs and labels, forward, loss, backward, optimizer "
               "step. The loss tensor and the time come back as {nerlnif, LossBinary, float, TimeUs}; the negotiator casts "
               "{loss, ...} to the worker, which runs its post_train hook and moves to its next state.", 960, 624)
    f.frame("Train call", "From a batch to a loss value",
            legend=[("ctlS", "Call"), ("res", "Return, cast")])
    xs = [140, 380, 620, 845]
    top = 92
    f.bubble(xs[0], top + 24, 22, "worker", "workerGeneric", "train state", label="right")
    head_card(f, xs[1], top, "train negotiator", "Erlang process", "cpu")
    head_card(f, xs[2], top, "nerlTorchNIF", "train_nif/3 · dirty CPU", "plug", "R")
    head_card(f, xs[3], top, "NerlWorkerTorch", "C++ · libtorch", "nn", w=180)
    for x in xs:
        f.lifeline(x, top + 54, 590)
    y = 200
    f.message(xs[0], xs[1], y, "call_to_train(…)", "ctlS", sub="ModelId, {Binary, Type}, BatchId, Source", mono=True)
    y += 56
    f.selfnote(xs[0], y, "enter wait · batch timer armed")
    y += 44
    f.activation(xs[1], y - 12, y + 214)
    f.message(xs[1], xs[2], y, "train_nif(ModelId, Binary, Type)", "ctlS", mono=True)
    y += 50
    f.activation(xs[2], y - 12, y + 116)
    f.message(xs[2], xs[3], y, "run one step", "ctlS")
    f.activation(xs[3], y - 6, y + 64)
    f.note(xs[3] - 100, y + 14, 200, ["decode NerlTensor", "inputs and labels · forward", "loss · backward · step"], tone="note")
    y += 112
    f.message(xs[3], xs[2], y, "loss tensor, time", "res")
    y += 48
    f.message(xs[2], xs[1], y, "{nerlnif, LossBinary, float, TimeUs}", "res", mono=True)
    y += 48
    f.message(xs[1], xs[0], y, "cast {loss, …}", "res", mono=True)
    y += 44
    f.selfnote(xs[0], y, "post_train hook → next state")
    return f



# ====================================================================== design, configuration, routing, transport
@figure
def nerlnet_design_1():
    f = Figure("nerlnet-design-1", "Nerlnet entities and how they connect",
               "The control side is the API endpoint, the Python ApiServer, which talks to the main server. In the cluster, "
               "the main server and source_1 connect to router_1, router_1 connects to router_2, and router_2 connects to "
               "client_1, which hosts worker_1 and worker_2. Every link works in both directions.", 960, 420)
    f.frame("Entities", "Control and cluster", legend=[("ctl", "Control"), ("res", "Results"), ("lnk", "Link (both directions)")])
    f.rect(20, 86, 216, 314, "panel", rx=18, layer="bg")
    f.text(38, 112, "CONTROL", "cap", layer="bg")
    f.rect(248, 86, 692, 314, "panel", rx=18, layer="bg")
    f.text(266, 112, "CLUSTER", "cap", layer="bg")
    aw = api_card(f, 30, 160, 150, 74, "Python ApiServer")
    f.plate = "plateP"
    MS, S1 = (346, 197), (346, 320)
    R1, R2 = (500, 258), (668, 258)
    C1 = (836, 190)
    W1, W2 = (790, 318), (882, 318)
    f.tube(*MS, *R1, 28, 30)
    f.tube(*S1, *R1, 28, 30)
    f.tube(*R1, *R2, 30, 30)
    f.tube(*R2, *C1, 30, 28)
    for w in (W1, W2):
        f.path(f"M{C1[0]} {C1[1] + 16}C{C1[0]} {C1[1] + 60} {w[0]} {w[1] - 60} {w[0]} {w[1] - 12}", "hair")
    f.arrow([(32 + aw, MS[1] - 7), (MS[0] - 34, MS[1] - 7)], "ctl", layer="over")
    f.arrow([(MS[0] - 34, MS[1] + 7), (32 + aw, MS[1] + 7)], "res", layer="over")
    f.bubble(*MS, 28, "main", "mainServer", "deploys · phases · results", label="above")
    f.bubble(*S1, 28, "source", "source_1", "streams batches", label="below")
    f.bubble(*R1, 30, "router", "router_1", "forwards", label="below")
    f.bubble(*R2, 30, "router", "router_2", "forwards", label="below")
    f.bubble(*C1, 28, "client", "client_1", "hosts workers", label="left")
    f.bubble(*W1, 19, "worker", "worker_1", label="below")
    f.bubble(*W2, 19, "worker", "worker_2", label="below")
    f.plate = "plate"
    return f


@figure
def nerlnet_design_2():
    f = Figure("nerlnet-design-2", "Supervision tree of a device",
               "nerlnetApp_sup (rest_for_one) supervises, in start order: nerlTransportSup (rest_for_one: nerlLinkRegistry, "
               "nerlFrameReassembler, and nerl_link_sender_sup with one nerlLinkSender per directed link), nerlnetEntitiesSup "
               "(one_for_one: the entities of the deployment on this device: mainGenserver, routerGenserver, sourceStatem, "
               "clientStatem; each clientStatem starts and links one workerGeneric per worker), nerlnetInitiator (HTTP port "
               "8484, deployment lifecycle and sessions) and nerlDiscovery (UDP 8484 discovery responder).", 960, 560)
    f.frame("Process model", "One Erlang VM per device: its supervision tree",
            legend=[("neu", "Supervises"), ("fedD", "Starts and links")])

    def node(x, y, w, name, kind, sub=None, tone="tag"):
        f.card(x, y, w, 50)
        f.text(x + 14, y + 22, name, "mono")
        f.rich(x + 14, y + 40, [(kind, tone)] + ([("  ·  " + sub, "small")] if sub else []), "small")

    def branch(x0, ytop, items, indent=0):
        """Children listed under a parent: a trunk with one tick per child."""
        tx = x0 + 18 + indent
        y = ytop
        mids = []
        for name, kind, sub, tone in items:
            node(x0 + 36 + indent, y, cw - 36 - indent, name, kind, sub, tone)
            mids.append(y + 25)
            y += 60
        return tx, mids, y
    RW = 320
    node(480 - RW / 2, 88, RW, "nerlnetApp_sup", "supervisor · rest_for_one", "top of the application", "tagR")
    cols = [(20, 228), (256, 236), (502, 208), (722, 210)]
    kids = [("nerlTransportSup", "rest_for_one", "transport", "tagR"), ("nerlnetEntitiesSup", "one_for_one", "entities", "tagR"),
            ("nerlnetInitiator", "gen_server", "HTTP :8484", "tag"), ("nerlDiscovery", "gen_server", "UDP :8484", "tag")]
    f.path(f"M480 138V162", "neu")
    f.path(f"M{cols[0][0] + 18} 162H{cols[3][0] + 18}", "neu")
    for i, ((x, w), (n, k, sub, tone)) in enumerate(zip(cols, kids)):
        f.arrow([(x + 18, 162), (x + 18, 184)], "neu")
        node(x, 188, w, n, k, sub, tone)
        f.text(x + w - 8, 180, f"started {i + 1}", "faint", "end")
    cw = cols[0][1]
    tx, mids, y_end = branch(cols[0][0], 258, [("nerlLinkRegistry", "gen_server", "links", "tag"),
                                               ("nerlFrameReassembler", "gen_server", None, "tag"),
                                               ("nerl_link_sender_sup", "simple_one_for_one", None, "tagR")])
    f.path(f"M{tx} 238V{mids[-1]}" + "".join(f"M{tx} {m}H{cols[0][0] + 33}" for m in mids), "neu")
    tx2, mids2, _ = branch(cols[0][0], y_end, [("nerlLinkSender", "gen_server", "per link", "tag")], indent=30)
    f.path(f"M{tx2} {mids[-1] + 25}V{mids2[0]}H{cols[0][0] + 63}", "neu")
    cw = cols[1][1]
    tx, mids, y_end = branch(cols[1][0], 258, [("mainGenserver", "gen_server", None, "tag"), ("routerGenserver", "gen_server", None, "tag"),
                                               ("sourceStatem", "gen_statem", None, "tag"), ("clientStatem", "gen_statem", None, "tag")])
    f.path(f"M{cols[1][0] + 18} 238V{mids[-1]}" + "".join(f"M{cols[1][0] + 18} {m}H{cols[1][0] + 33}" for m in mids), "neu")
    tx2, mids2, yy = branch(cols[1][0], y_end, [("workerGeneric", "gen_statem", "per worker", "tagV")], indent=30)
    f.arrow([(tx2, mids[-1] + 25), (tx2, mids2[0]), (cols[1][0] + 62, mids2[0])], "fedD", radius=8)
    f.note(502, 258, 430, ["rest_for_one: when a child dies, the children started after it",
                           "restart too (if the entities supervisor dies, the initiator",
                           "restarts as well: its deployment is gone).",
                           "Only the entities hosted on this device are started; a client",
                           "starts and links its workers itself."], title="RESTART RULES")
    f.h = yy + 14
    return f


@figure
def network_and_experiment_configuration_json_files_1():
    f = Figure("network-and-experiment-configuration-json-files-1", "The three configuration files and who reads them",
               "dc_*.json describes devices, entities, models and collaborations; conn_*.json the wiring, link emulation and "
               "routing. Both are read by the ApiServer (or NerlWorld) and sent to every device of the Nerlnet cluster. "
               "exp_*.json describes the dataset and the phases; only the ApiServer and NerlWorld read it, and devices never see "
               "it: the ApiServer turns it into data pieces and phase commands.", 960, 404)
    f.frame("Configuration", "Three files: two for the devices, one for the run",
            legend=[("ctl", "Sent at deployment"), ("dat", "Data and phase commands")])
    files = [("dc_*.json", "devices · entities · models", "every device"),
             ("conn_*.json", "wiring · link emulation · routing", "every device"),
             ("exp_*.json", "dataset · phases · source pieces", "ApiServer and NerlWorld only")]
    for i, (n, d, who) in enumerate(files):
        y = 100 + i * 88
        f.card(28, y, 300, 72)
        f.icon_chip("file", 42, y + 18, 36, "R" if i < 2 else "T")
        f.text(90, y + 30, n, "mono")
        f.text(90, y + 50, d, "small")
        f.pill(318, y - 8, who, "chipR" if i < 2 else "chipT", "tagR" if i < 2 else "tagT", h=18, anchor="end")
        f.arrow([(330, y + 36), (360, y + 36), (360, 236), (384, 236)] if i != 1 else [(330, y + 36), (384, y + 36)], "neu", radius=12)
    f.card(388, 196, 170, 80)
    f.icon_chip("api", 402, 216, 38, "R")
    f.text(452, 230, "ApiServer", "h3")
    f.text(452, 249, "or NerlWorld", "small")
    # cluster
    f.rect(686, 96, 246, 270, "panel", rx=18, layer="bg")
    f.text(704, 122, "NERLNET CLUSTER", "cap", layer="bg")
    f.plate = "plateP"
    pts = {"main": (738, 176), "router": (810, 236), "source": (738, 296), "client": (882, 176), "worker": (882, 296)}
    for k in ("main", "source", "client", "worker"):
        f.tube(*pts[k], *pts["router"], 20, 22)
    for k, p_ in pts.items():
        f.bubble(*p_, 22 if k == "router" else 20, k)
    f.text(810, 352, "dc + conn on every device", "faint", "middle")
    f.plate = "plate"
    f.arrow([(562, 224), (680, 224)], "ctl")
    f.plate_text(620, 212, "dc + conn", "lblR", size=12.5, bold=True)
    f.arrow([(562, 252), (680, 252)], "dat")
    f.plate_text(620, 276, "data, phases", "lblT", size=12.5, bold=True)
    f.text(28, 384, "exp_*.json stays on your side: the ApiServer cuts the dataset into pieces and drives the phases.", "faint")
    return f


def ring(f, ox, oy, s=1.0, plate="plateP"):
    """The four-router ring of examples/routing_ring, with source_1 and mainServer at router_1, clients at router_3."""
    f.plate = plate
    P = {"router_1": (ox + 120 * s, oy + 90 * s), "router_2": (ox + 290 * s, oy + 90 * s),
         "router_3": (ox + 290 * s, oy + 240 * s), "router_4": (ox + 120 * s, oy + 240 * s),
         "mainServer": (ox + 10 * s, oy + 20 * s), "source_1": (ox + 10 * s, oy + 170 * s),
         "client_1": (ox + 380 * s, oy + 200 * s), "client_2": (ox + 380 * s, oy + 290 * s)}
    R = {k: (26 if k.startswith("router") else 22) for k in P}
    for a, b in (("router_1", "router_2"), ("router_2", "router_3"), ("router_3", "router_4"), ("router_4", "router_1"),
                 ("mainServer", "router_1"), ("source_1", "router_1"), ("router_3", "client_1"), ("router_3", "client_2")):
        f.tube(*P[a], *P[b], R[a], R[b])
    return P, R


RING_LABELS = {"mainServer": "above", "client_1": "right", "client_2": "right", "router_2": "above"}


def draw_ring_bubbles(f, P, R, labels=None):
    kinds = {"mainServer": "main", "source_1": "source", "client_1": "client", "client_2": "client"}
    lab = labels or {}
    for k, p_ in P.items():
        f.bubble(*p_, R[k], kinds.get(k, "router"), k, label=lab.get(k, "below"))
    f.plate = "plate"


@figure
def network_and_experiment_configuration_json_files_2():
    f = Figure("network-and-experiment-configuration-json-files-2", "A ring of four routers from a connection map",
               "The connection map of examples/routing_ring lists mainServer, source_1 and router_2 under router_1, router_3 "
               "under router_2, client_1, client_2 and router_4 under router_3, and router_1 under router_4. The result is a "
               "ring router_1, router_2, router_3, router_4 with mainServer and source_1 attached to router_1 and the two clients "
               "attached to router_3. Every listed link works in both directions.", 960, 476)
    f.frame("conn_*.json", "From connectionsMap to the communication graph", legend=[("lnk", "Link (both directions)")])
    f.card(28, 92, 330, 364)
    f.text(46, 118, "CONNECTIONSMAP", "cap")
    lines = ['"connectionsMap": {', '  "router_1": ["mainServer",', '               "source_1", "router_2"],',
             '  "router_2": ["router_3"],', '  "router_3": ["client_1", "client_2",', '               "router_4"],',
             '  "router_4": ["router_1"]', '}']
    for i, ln in enumerate(lines):
        f.text(46, 148 + i * 22, ln, "monoS")
    f.text(46, 336, "each listed entity: one link, both ways;", "small")
    f.text(46, 354, "mainServer also connects the router", "small")
    f.text(46, 372, "to apiServer", "small")
    f.rect(384, 92, 548, 364, "panel", rx=18, layer="bg")
    P, R = ring(f, 450, 138, 1.0)
    draw_ring_bubbles(f, P, R, RING_LABELS)
    return f


@figure
def router_policies_1():
    f = Figure("router-policies-1", "Policy 0 and policy 1 on the routing_ring example",
               "Two copies of the ring of examples/routing_ring: four routers in a ring, source_1 and mainServer on router_1, "
               "client_1 and client_2 on router_3, two hops away from router_1 in both directions. With policy 0 (shortest "
               "path) router_1 sends the batches for both clients through router_2 and the router_1 to router_4 link carries "
               "no data. With policy 1 (ECMP) router_1 sends client_1's batches through router_2 and client_2's through "
               "router_4, so both halves of the ring carry data. Each destination keeps one fixed next hop.", 960, 516)
    f.frame("Router policies", "Same ring, two policies at router_1",
            legend=[("dat", "to client_1"), ("datD", "to client_2"), ("lnk", "Link")])
    for i, (title, sub) in enumerate((("Policy 0 · shortest path", "one next hop per destination"),
                                      ("Policy 1 · ECMP", "destinations spread over equal-cost paths"))):
        x0 = 20 + i * 464
        f.rect(x0, 84, 456, 412, "panel", rx=18, layer="bg")
        f.text(x0 + 18, 110, title, "h2", layer="bg")
        f.text(x0 + 18, 128, sub, "small", layer="bg")
        ox, oy = x0 + 50, 184
        s = 0.8
        P, R = ring(f, ox, oy, s)
        r1, r2, r3, r4 = P["router_1"], P["router_2"], P["router_3"], P["router_4"]
        o = 9
        # client_1 path: via router_2 in both
        f.arrow([(r1[0] + 30, r1[1] - o), (r2[0] - o, r2[1] - o), (r2[0] - o, r3[1] - 30)], "dat", layer="over")
        if i == 0:
            f.arrow([(r1[0] + 30, r1[1] + o), (r2[0] - 2 * o - 2, r2[1] + o), (r2[0] - 2 * o - 2, r3[1] - 30)], "datD", layer="over")
            f.plate_text(r1[0] + 12, (r1[1] + r4[1]) / 2 + 4, "no data", "lblM", "start", size=12)
        else:
            f.arrow([(r1[0] + o, r1[1] + 30), (r4[0] + o, r4[1] - o), (r3[0] - 30, r3[1] - o)], "datD", layer="over")
        draw_ring_bubbles(f, P, R, RING_LABELS)
        nh = ("router_2", "router_2") if i == 0 else ("router_2", "router_4")
        y = 452
        f.text(x0 + 18, y, "NEXT HOP AT router_1", "cap")
        f.rich(x0 + 18, y + 22, [("client_1 → ", "small"), (nh[0], "mono"), ("     client_2 → ", "small"), (nh[1], "mono")])
    return f


@figure
def transport_layer_explained_1():
    f = Figure("transport-layer-explained-1", "The postal-service picture of the transport layer",
               "source_1 sends a batch to a worker on client_1: the message goes to its post office router_1, then to router_2, "
               "then to client_1, which hands it to the worker; client_2 is also connected to router_2, and the main server to "
               "router_1. Every hop is an HTTP POST to the neighbour. For every road from one entity to its neighbour there is "
               "one delivery van, a link sender, with one keep-alive connection and four lanes: control, fl, data and bulk, "
               "served by weighted round robin.", 960, 496)
    f.frame("Transport", "Houses, post offices and one van per road",
            legend=[("dat", "A batch, hop by hop"), ("lnk", "Road (link)")])
    S1, R1, R2 = (100, 210), (290, 210), (480, 210)
    C1, C2 = (660, 150), (660, 290)
    MS = (290, 360)
    f.tube(*S1, *R1, 28, 30)
    f.tube(*R1, *R2, 30, 30)
    f.tube(*R2, *C1, 30, 28)
    f.tube(*R2, *C2, 30, 28)
    f.tube(*R1, *MS, 30, 28)
    mid_arrow(f, *S1, *R1, 28, 30)
    mid_arrow(f, *R1, *R2, 30, 30)
    mid_arrow(f, *R2, *C1, 30, 28)
    f.bubble(*S1, 28, "source", "source_1", "house", label="below")
    f.bubble(*R1, 30, "router", "router_1", "post office", label="above")
    f.bubble(*R2, 30, "router", "router_2", "post office", label="above")
    f.bubble(*C1, 28, "client", "client_1", "house · hands it to the worker", label="right")
    f.bubble(*C2, 28, "client", "client_2", "house", label="right")
    f.bubble(*MS, 28, "main", "mainServer", "house", label="right")
    for k, (a, b) in enumerate(((S1, R1), (R1, R2), (R2, C1))):
        f.badge((a[0] + b[0]) / 2, (a[1] + b[1]) / 2 + 22 + (6 if k == 2 else 0), k + 1, r=10, cls="badgeN")
    # zoom on the router_1 -> router_2 van
    zx = (R1[0] + R2[0]) / 2
    f.circle(zx, R1[1], 15, "zoomC", "over")
    f.path(f"M{zx + 10} {R1[1] + 11}L{zx + 70} 330", "hairD", "under")
    x0, y0, w0 = 452, 330, 480
    f.card(x0, y0, w0, 146)
    f.text(x0 + 16, y0 + 24, "ONE LINK SENDER (THE VAN): router_1 → router_2", "cap")
    lanes = [("control", "chipR", 2), ("fl", "chipV", 1), ("data", "chipT", 5), ("bulk", "chip", 1)]
    mx, my = x0 + 330, y0 + 76
    for i, (n, cls, k) in enumerate(lanes):
        ly = y0 + 46 + i * 20
        f.text(x0 + 16, ly + 4, n, "mono")
        f.rect(x0 + 82, ly - 6, 176, 12, cls, rx=6)
        for j in range(k):
            f.rect(x0 + 238 - j * 16, ly - 4, 12, 8, "pkt" if n == "data" else ("pktV" if n == "fl" else "pktG"), rx=2)
        f.path(f"M{x0 + 262} {ly}C{x0 + 296} {ly} {mx - 34} {my} {mx - 14} {my}", "neu", "over")
    f.circle(mx, my, 14, "chip", "over")
    f.text(mx, my + 4, "WRR", "tag", "middle")
    f.arrow([(mx + 15, my), (x0 + w0 - 16, my)], "dat", layer="over")
    f.text(mx + 20, my - 10, "keep-alive HTTP", "small")
    f.text(x0 + 16, y0 + 136, "control and fl never dropped · data applies back-pressure", "faint")
    return f


@figure
def sensors_and_data_sources_1():
    f = Figure("sensors-and-data-sources-1", "Sources at a glance",
               "A source takes data from a CSV piece sent by the ApiServer, or from a live device: a camera, robot or script "
               "sends NRLS frames over TCP, UDP, HTTP or a plugin to a sensor driver running on a native thread, which fills a "
               "bounded buffer. The source turns the data into batches in the wire type and sends them, by its policy "
               "(casting, round robin or random), through the routers to the clients and their workers.", 960, 400)
    f.frame("Sources", "Where data enters the cluster", legend=[("dat", "Data"), ("neu", "Inside the source's device")])
    f.card(28, 108, 210, 66)
    f.icon_chip("table", 40, 122, 38, "T")
    f.text(90, 136, "CSV piece", "h3")
    f.text(90, 155, "from the ApiServer", "small")
    f.card(28, 254, 210, 66)
    f.icon_chip("camera", 40, 268, 38, "T")
    f.text(90, 282, "Camera, robot", "h3")
    f.text(90, 301, "or any program", "small")
    f.rect(270, 92, 432, 290, "panel", rx=18, layer="bg")
    f.text(288, 116, "SOURCE DEVICE", "cap", layer="bg")
    f.card(296, 254, 160, 66)
    f.icon_chip("cpu", 308, 268, 34, "N")
    f.text(350, 282, "Sensor driver", "h3")
    f.text(350, 301, "native thread", "small")
    f.card(478, 262, 100, 50)
    for k in range(5):
        f.rect(490 + k * 16, 276, 12, 22, "chipT" if k < 3 else "chip", rx=3)
    f.text(528, 330, "bounded buffer", "small", "middle")
    SRC = (640, 214)
    f.plate = "plateP"
    f.arrow([(240, 141), (SRC[0], 141), (SRC[0], SRC[1] - 36)], "dat")
    f.arrow([(240, 287), (296, 287)], "dat")
    f.plate_text(268, 276, "NRLS", "lblT", size=12, bold=True)
    f.text(140, 342, "frames over tcp · udp · http · plugin", "faint", "middle")
    f.arrow([(458, 287), (474, 287)], "neu")
    f.arrow([(580, 287), (SRC[0], 287), (SRC[0], SRC[1] + 36)], "neu")
    f.bubble(*SRC, 30, "source", "Source", "batches in the wire type", label="left", tag_cls="tagT")
    f.plate = "plate"
    R = (770, 214)
    f.tube(*SRC, *R, 30, 28)
    mid_arrow(f, *SRC, *R, 30, 28)
    f.plate_text((SRC[0] + R[0]) / 2 - 4, SRC[1] - 22, "policy", "lblT", size=12.5, bold=True)
    f.text((SRC[0] + R[0]) / 2 + 2, SRC[1] + 50, "casting ·", "faint", "middle")
    f.text((SRC[0] + R[0]) / 2 + 2, SRC[1] + 66, "round robin · random", "faint", "middle")
    f.bubble(*R, 28, "router", "Routers", label="above")
    C1, C2 = (880, 140), (880, 290)
    for c in (C1, C2):
        f.tube(*R, *c, 28, 26)
        mid_arrow(f, *R, *c, 28, 26)
        f.bubble(*c, 26, "client", "Client", "and workers", label="below")
    return f


@figure
def nerlworld_1():
    f = Figure("nerlworld-1", "A NerlWorld run folder",
               "Each run is stored in results/<date-time>_<name>[_variant], for example results/20261223-101000_mnist_fp16/. "
               "It holds configs/ (dc, conn and exp exactly as sent, with the variant and host map applied), manifest.json "
               "(versions, git commit, host, python, config hashes, precision, federated overrides, collaborations, status, "
               "errors), results.json (every phase: loss, confusion, performance, communication, fl_rounds, warnings), "
               "phase*_*.csv tables, fl_rounds_tidy.csv, figures/*.svg, monitor/ recordings and nerlworld_console.log.", 960, 470)
    f.frame("NerlWorld", "What a run folder holds")
    f.card(28, 84, 904, 368)
    f.rect(28, 84, 904, 44, "chip", rx=14)
    f.rect(28, 112, 904, 16, "chip", rx=0)
    f.icon("folder", 44, 95, 22, "icR")
    f.text(76, 112, "results/20261223-101000_mnist_fp16/", "mono")
    f.text(916, 112, "results/<date-time>_<name>[_variant]", "faint", "end")
    rows = [("folder", "configs/", "dc, conn and exp exactly as sent", "variant and host map applied"),
            ("doc", "manifest.json", "versions · git commit · host · python · config hashes", "precision · federated overrides · collaborations · status · errors"),
            ("doc", "results.json", "every phase: loss · confusion · performance", "communication · fl_rounds · warnings"),
            ("table", "phase*_*.csv", "loss · performance · batches · communication", "frequencies · fl rounds"),
            ("table", "fl_rounds_tidy.csv", "run, collaboration, round, client, metric, value", None),
            ("chart", "figures/*.svg", "loss curves · confusion matrices", "FL accuracy when reported"),
            ("folder", "monitor/", "monitoring recordings made during the run", None),
            ("log", "nerlworld_console.log", "the console of the run", None)]
    y = 140
    for i, (ic, name, d1, d2) in enumerate(rows):
        h = 40
        if i:
            f.path(f"M44 {y - 2}H916", "hair")
        last = i == len(rows) - 1
        f.path(f"M54 {y - 6}V{y + 14 if last else y + h - 2}M54 {y + 14}H66", "neu", "over")
        f.icon(ic, 72, y + 4, 20, "icR" if ic == "folder" else "icM")
        f.text(102, y + 19, name, "mono")
        f.text(320, y + (13 if d2 else 19), d1, "small" if d2 else "small")
        if d2:
            f.text(320, y + 29, d2, "faint")
        y += h
    return f



# ====================================================================== state machines (from the code of release 1.7.2)
SM_LEGEND = [("state", "Main state"), ("tstate", "Transient state"), ("ctlS", "Event (cast)"), ("tmo", "Timeout"), ("err", "Error path")]


def elabel(f, x, y, ev, cond=None, cls="lblR", anchor="middle", cond2=None):
    """A transition label: the event in mono on a plate, an optional condition below."""
    f.plate_text(x, y, ev, cls + " m", anchor, size=12.5, mono=True, pad=4)
    if cond:
        f.plate_text(x, y + 16, cond, "small", anchor, size=12, pad=3)
    if cond2:
        f.plate_text(x, y + 31, cond2, "small", anchor, size=12, pad=3)


def loop(f, cx, y, side="top", cls="ctlS", spread=20, reach=44):
    """A self-loop on the top / bottom / right edge of a state."""
    if side == "top":
        d = f"M{cx - spread} {y}C{cx - spread - 10} {y - reach} {cx + spread + 10} {y - reach} {cx + spread} {y - 2}"
    elif side == "bottom":
        d = f"M{cx - spread} {y}C{cx - spread - 10} {y + reach} {cx + spread + 10} {y + reach} {cx + spread} {y + 2}"
    else:  # right: cx is the edge x, y the centre
        d = f"M{cx} {y - spread / 2}C{cx + reach} {y - spread - 6} {cx + reach} {y + spread + 6} {cx + 2} {y + spread / 2}"
    f.curve(d, cls)


@figure
def state_clientstatem():
    f = Figure("state-clientstatem", "clientStatem state machine",
               "clientStatem starts in idle. A phase command from the main server, {training} or {predict}, makes the client "
               "cast the phase to every worker and wait in waitforWorkers. Each worker answers {stateChange, Worker}; when the "
               "last one has answered the client sends clientReady to the main server and enters training or predict (or idle "
               "when the command was {idle}). In training and predict the client relays samples, stream starts and ends, loss "
               "values and predictions. {idle} after the sources are done takes it back through waitforWorkers to idle once "
               "every worker stream has ended. Going from training to predict directly is refused.", 960, 584)
    f.frame("State machine · clientStatem", "Client: keeps every worker in step with the phase", legend=SM_LEGEND, legend_y=34)
    f.initial(46, 300)
    I = f.state(140, 300, "idle", kind="client")
    W = f.state(440, 300, "waitforWorkers", main=False, sub="barrier")
    T = f.state(780, 172, "training", kind="client")
    P = f.state(780, 430, "predict", kind="client")
    f.arrow([(54, 300), (I[0] - 4, 300)], "neu")
    # idle -> waitforWorkers
    f.arrow([(I[0] + I[2] + 2, 292), (W[0] - 3, 292)], "ctlS")
    elabel(f, 268, 272, "{training} · {predict}", "from mainServer")
    # waitforWorkers -> idle (next = idle)
    f.curve(f"M{W[0] + 30} {W[1] + W[3] + 1}C{W[0] + 10} 400 {I[0] + 60} 400 {I[0] + 40} {I[1] + I[3] + 3}", "ctlS")
    elabel(f, 290, 398, "{stateChange, W}", "last worker · next state idle")
    # waitforWorkers -> training / predict
    tx = T[0]
    f.curve(f"M{W[0] + W[2] - 30} {W[1] - 1}C{W[0] + W[2]} 200 {tx - 90} 166 {tx - 3} 166", "ctlS")
    elabel(f, 560, 186, "{stateChange, W}", "last worker: clientReady")
    f.curve(f"M{W[0] + W[2] - 30} {W[1] + W[3] + 1}C{W[0] + W[2]} 400 {tx - 90} 436 {tx - 3} 436", "ctlS")
    elabel(f, 560, 412, "{stateChange, W}", "last worker: clientReady")
    # training / predict -> waitforWorkers on {idle}
    f.curve(f"M{T[0] + 40} {T[1] + T[3] + 1}C{T[0] + 30} 262 {W[0] + W[2] + 60} 294 {W[0] + W[2] + 3} 294", "ctlS")
    elabel(f, 712, 258, "{idle}", "every worker stream ended")
    f.curve(f"M{P[0] + 40} {P[1] - 1}C{P[0] + 30} 340 {W[0] + W[2] + 60} 306 {W[0] + W[2] + 3} 306", "ctlS")
    elabel(f, 712, 346, "{idle}", "every worker stream ended")
    # self loops
    loop(f, 780, T[1], "top", reach=48)
    elabel(f, 760, 100, "{sample} · {loss} · stream events", "relays batches · losses go to mainServer", cls="lbl")
    loop(f, 780, P[1] + P[3], "bottom", reach=48)
    elabel(f, 780, 500, "{sample} · {predictRes}", "predictions forwarded to mainServer", cls="lbl")
    loop(f, 440, W[1], "top", reach=40)
    elabel(f, 440, 236, "{stateChange, W}", "others still pending", cls="lbl")
    f.note(28, 452, 330, ["{idle} while streams are still active: stays, and", "re-checks every 10 ms until they have ended.",
                          "{predict} in training (or {training} in predict): refused.",
                          "{statistics} is answered in every state."], title="GOOD TO KNOW")
    return f


@figure
def state_sourcestatem():
    f = Figure("state-sourcestatem", "sourceStatem state machine",
               "sourceStatem starts in idle. {batchList, ...} delivers a CSV piece; the source parses it and answers dataReady. "
               "{startCasting, Body} spawns the transmitter process and moves to castingData. The transmitter sends start_stream "
               "to every target worker, sends the batches by the sending policy (casting, round robin or random) at the source "
               "frequency, waiting for credits when flow control is on, then sends end_stream and casts {finishedCasting, N}; the "
               "source answers sourceDone and returns to idle. {stopCasting} makes the transmitter stop early, with the same "
               "ending.", 960, 400)
    f.frame("State machine · sourceStatem", "Source: idle until it casts", legend=SM_LEGEND[:3], legend_y=34)
    f.initial(46, 220)
    I = f.state(150, 220, "idle", kind="source", w=120)
    C = f.state(470, 220, "castingData", kind="source")
    f.arrow([(54, 220), (I[0] - 4, 220)], "neu")
    f.arrow([(I[0] + I[2] + 2, 210), (C[0] - 3, 210)], "ctlS")
    elabel(f, 312, 190, "{startCasting, Body}", "spawns the transmitter")
    f.arrow([(C[0] - 3, 232), (I[0] + I[2] + 2, 232)], "res")
    elabel(f, 312, 258, "{finishedCasting, N}", "replies sourceDone", cls="lblG")
    loop(f, 150, I[1], "top", reach=46)
    elabel(f, 150, 140, "{batchList, …}", "CSV piece parsed: dataReady", cls="lbl")
    loop(f, 470, C[1], "top", reach=46)
    elabel(f, 470, 140, "{stopCasting}", "transmitter stops early", cls="lbl")
    f.text(310, 340, "{statistics} and {credit, Body} are handled in both states.", "faint", "middle")
    # transmitter
    x0, y0 = 636, 96
    f.card(x0, y0, 296, 284)
    f.text(x0 + 16, y0 + 26, "THE TRANSMITTER (A PROCESS)", "capT")
    steps = [("start_stream", "to every target worker"), ("batches", "casting · round robin · random,"),
             (None, "at the source frequency"), ("credits", "with flow control: wait up to"),
             (None, "creditWaitMs (5000 ms)"), ("end_stream", "to every target worker"), ("{finishedCasting, N}", "cast back to the source")]
    y = y0 + 58
    n = 0
    for k, d in steps:
        if k:
            n += 1
            f.badge(x0 + 26, y - 4, n, r=10, cls="badgeN")
            f.text(x0 + 44, y, k, "monoT" if n < 5 else "monoR")
            y += 17
        f.text(x0 + 44, y, d, "small")
        y += 21 if k is None or steps.index((k, d)) == len(steps) - 1 else 17
        if k is None:
            pass
    f.path(f"M{C[0] + C[2] + 3} 220H{x0 - 4}", "hairD", "under")
    return f


@figure
def state_workergeneric():
    f = Figure("state-workergeneric", "workerGeneric state machine",
               "workerGeneric starts in idle. {training} moves it to train and {predict} to predict; every exit from idle tells "
               "the client {stateChange}. In train or predict, a batch ({sample, ...}) is handed to the backend through a "
               "negotiator and the worker waits in wait with the batch timer armed. The result, {loss, ...} or {predictRes, ...}, "
               "brings it back to train or predict; when the controller's post_train hook asks to synchronise it goes to fl_sync "
               "instead. Stream starts and ends and federated messages can also send train to fl_sync (joining a federation, the "
               "final sync). In fl_sync the worker waits for a global model or the join acknowledgement ({fl, ...}) or for its "
               "sync timeout, then resumes training. If the batch timer fires, the worker continues in degraded mode and drops new "
               "batches until the late result arrives. {idle} returns train or predict to idle.", 960, 644)
    f.frame("State machine · workerGeneric", "Worker: one batch at a time, in step with its controller", legend=SM_LEGEND[:4], legend_y=34)
    f.initial(40, 340)
    I = f.state(122, 340, "idle", kind="worker", w=104)
    T = f.state(400, 220, "train", kind="worker", w=116)
    P = f.state(400, 470, "predict", kind="worker", w=126)
    Wt = f.state(680, 345, "wait", main=False, sub="backend busy", w=136)
    F = f.state(690, 132, "fl_sync", main=False, sub="waiting for the model", w=180)
    f.arrow([(47, 340), (I[0] - 4, 340)], "neu")
    # idle <-> train / predict
    f.curve(f"M122 {I[1] - 1}C122 260 250 214 {T[0] - 3} 214", "ctlS")
    elabel(f, 210, 236, "{training}")
    f.curve(f"M{T[0] + 20} {T[1] + T[3] + 1}C{T[0] + 4} 296 230 330 {I[0] + I[2] + 3} 330", "ctlS")
    elabel(f, 282, 300, "{idle}", "pre_idle hook")
    f.curve(f"M122 {I[1] + I[3] + 1}C122 420 250 476 {P[0] - 3} 476", "ctlS")
    elabel(f, 210, 452, "{predict}")
    f.curve(f"M{P[0] + 20} {P[1] - 1}C{P[0] + 4} 386 230 350 {I[0] + I[2] + 3} 350", "ctlS")
    elabel(f, 282, 388, "{idle}")
    # train / predict -> wait (batch handed over)
    f.arrow([(T[0] + T[2] + 2, 214), (Wt[0] + 30, 214), (Wt[0] + 30, Wt[1] - 3)], "ctlS", radius=14)
    elabel(f, 562, 204, "{sample, …}", "call_to_train · timer armed")
    f.arrow([(P[0] + P[2] + 2, 476), (Wt[0] + 30, 476), (Wt[0] + 30, Wt[1] + Wt[3] + 3)], "ctlS", radius=14)
    elabel(f, 562, 466, "{sample, …}", "call_to_predict · timer armed")
    # wait -> train / predict (result)
    f.curve(f"M{Wt[0] - 2} {Wt[1] + 12}C580 {Wt[1] + 12} 470 300 {T[0] + T[2] - 26} {T[1] + T[3] + 3}", "res")
    elabel(f, 560, 300, "{loss, …}", "post_train: continue", cls="lblG")
    f.curve(f"M{Wt[0] - 2} {Wt[1] + Wt[3] - 12}C580 {Wt[1] + Wt[3] - 12} 470 392 {P[0] + P[2] - 26} {P[1] - 3}", "res")
    elabel(f, 560, 404, "{predictRes, …}", "post_predict hook", cls="lblG")
    # wait -> fl_sync
    f.arrow([(Wt[0] + Wt[2] - 34, Wt[1] - 3), (Wt[0] + Wt[2] - 34, F[1] + F[3] + 3)], "res")
    elabel(f, Wt[0] + Wt[2] - 22, 262, "{loss, …}", "post_train: sync", cls="lblG", anchor="start")
    # train -> fl_sync, fl_sync -> train
    f.curve(f"M{T[0] + T[2] - 20} {T[1] - 1}C{T[0] + T[2] + 20} 160 {F[0] - 70} 150 {F[0] - 3} 146", "ctlS")
    elabel(f, 404, 154, "{start_stream} · {end_stream} · {fl, …}", "controller returns fl_sync", cls="lblR")
    f.curve(f"M{F[0] - 3} 118C{F[0] - 120} 104 {T[0] + 10} 104 {T[0] + 30} {T[1] - 3}", "res")
    elabel(f, 470, 100, "{fl, fl_global | fl_join_ack}", "resume · or {fl_timer, sync_timeout}", cls="lblG")
    # wait self-loop and timeout
    loop(f, Wt[0] + Wt[2] + 1, Wt[1] + Wt[3] / 2, "right", reach=46)
    elabel(f, Wt[0] + Wt[2] + 54, 334, "{sample}: on_wait", "dropped or buffered", cls="lbl", anchor="start",
           cond2="{fl, …}: postponed")
    f.arrow([(Wt[0] + Wt[2] - 20, Wt[1] + Wt[3] + 2), (Wt[0] + Wt[2] - 20, 520)], "tmo")
    f.note(Wt[0] - 4, 524, 932 - Wt[0] + 4, [(("state_timeout {batch_timeout, …}", "monoS"),),
                                           "back to train / predict with degraded = true:",
                                           "new batches are dropped until the late result"], tone="note")
    f.text(Wt[0] + Wt[2] + 10, 160, "{idle} · {predict}: postponed", "faint")
    f.text(Wt[0] + Wt[2] + 10, 176, "{training}: dropped", "faint")
    f.text(28, 624, "Every exit from idle tells the client {stateChange}. workerBatchTimeoutMs: 120000 by default, 0 disables it.",
           "faint")
    return f


@figure
def state_nerlfedserver():
    f = Figure("state-nerlfedserver", "nerlFedServer state machine",
               "The federated server (and each aggregator) starts in registering. The first allowed {fl, fl_join} opens a round "
               "and moves it to collecting: the cohort is sampled, the deadline armed and fl_join_ack sent. In collecting, each "
               "fl_update or fl_leave is recorded; when every cohort member has reported or left, the round closes: the updates "
               "are aggregated, fl_global is broadcast and the next round opens. At the deadline the round closes if at least "
               "min_clients updates arrived, otherwise it is skipped and the current model is sent again. With no active clients "
               "or at phase_end the server returns to registering. Aggregators also have joining_parent, which retries the join "
               "to their parent until fl_join_ack arrives, and awaiting_parent, which waits for the parent's fl_global (or its "
               "timeout) before the next round.", 960, 560)
    f.frame("State machine · nerlFedServer", "Federated server: rounds of collect, aggregate, broadcast", legend=SM_LEGEND[:4], legend_y=34)
    f.initial(40, 210)
    R = f.state(170, 210, "registering", kind="fed", sub="no round open")
    C = f.state(560, 210, "collecting", kind="fed", sub="round R open")
    f.rect(28, 330, 664, 206, "panelD", rx=18, layer="bg")
    f.text(250, 356, "AGGREGATORS ONLY (HIERARCHICAL)", "capV", layer="bg")
    J = f.state(170, 440, "joining_parent", main=False)
    A = f.state(560, 440, "awaiting_parent", main=False)
    f.arrow([(47, 210), (R[0] - 4, 210)], "neu")
    f.arrow([(R[0] + R[2] + 2, 202), (C[0] - 3, 202)], "ctlS")
    elabel(f, 362, 182, "{fl, fl_join}", "opens round: cohort, deadline")
    f.curve(f"M{C[0] + 40} {C[1] - 1}C{C[0] + 10} 112 {R[0] + R[2] - 10} 112 {R[0] + R[2] - 40} {R[1] - 3}", "ctlS")
    elabel(f, 362, 118, "phase_end", "or no active clients left")
    loop(f, 600, C[1], "top", reach=52, spread=22)
    elabel(f, 640, 128, "{fl, fl_update} · {fl, fl_leave}", "all reported → aggregate, fl_global, next round", cls="lbl", anchor="start")
    loop(f, C[0] + C[2] + 1, 210, "right", cls="tmo", reach=56)
    elabel(f, C[0] + C[2] + 64, 206, "state_timeout deadline", "≥ min_clients: close the round", cls="lblM", anchor="start",
           cond2="fewer: skip, resend the model")
    # aggregator states
    f.arrow([(150, R[1] + R[3] + 2), (150, J[1] - 3)], "ctlS")
    elabel(f, 140, 296, "{fl, fl_join}", "parent not joined yet", anchor="end")
    f.arrow([(196, J[1] - 3), (196, R[1] + R[3] + 2)], "res")
    elabel(f, 208, 300, "{fl, fl_join_ack}", "from the parent", cls="lblG", anchor="start")
    loop(f, 170, J[1] + J[3], "bottom", cls="tmo", reach=34)
    elabel(f, 170, 512, "state_timeout retry_join", cls="lblM")
    f.arrow([(536, C[1] + C[3] + 2), (536, A[1] - 3)], "ctlS")
    elabel(f, 524, 296, "round closed", "update sent to the parent", anchor="end")
    f.arrow([(584, A[1] - 3), (584, C[1] + C[3] + 2)], "res")
    elabel(f, 596, 300, "{fl, fl_global}", "from the parent: next round", cls="lblG", anchor="start")
    loop(f, 560, A[1] + A[3], "bottom", cls="tmo", reach=34)
    elabel(f, 560, 512, "state_timeout parent_timeout", "skip the commit, next round", cls="lblM")
    f.note(718, 330, 214, ["fraction 1.0 · min_clients 1", "deadline_ms 30000 (0: none)", "a member missing 3 rounds", "is dropped · duplicates are",
                           "ignored · stale updates get", "the current model back"], title="ROUND RULES", title_cls="capV", tone="noteV")
    return f


@figure
def state_federated_client():
    f = Figure("state-federated-client", "Federated client protocol",
               "A federated client worker (workerFederatedClient with nerlFedClient) is not a separate state machine: its "
               "protocol state rides on the worker. When its first stream starts it sends fl_join and waits, in the worker's "
               "fl_sync state, for fl_join_ack (retrying every 2 s). It then trains; every local_steps batches, when selected for "
               "the round, it sends fl_update and waits in fl_sync for fl_global. After the last stream ends it sends a final "
               "update. A sync timeout always resumes local training. When the phase ends before a final update, it sends "
               "fl_leave.", 960, 330)
    f.frame("Protocol · federated client", "Federated client: join, train, sync, repeat", legend=SM_LEGEND[:4], legend_y=34)
    y = 196
    N = f.state(110, y, "not joined", main=False, mono=False)
    J = f.state(330, y, "awaiting join", main=False, mono=False, sub="worker in fl_sync")
    T = f.state(580, y, "training", kind="worker", mono=False, sub="worker in train")
    G = f.state(830, y, "awaiting global", main=False, mono=False, sub="worker in fl_sync")
    f.arrow([(N[0] + N[2] + 2, y), (J[0] - 3, y)], "ctlS")
    elabel(f, (N[0] + N[2] + J[0]) / 2, y - 20, "start_stream", "fl_join")
    f.arrow([(J[0] + J[2] + 2, y), (T[0] - 3, y)], "res")
    elabel(f, (J[0] + J[2] + T[0]) / 2, y - 20, "fl_join_ack", cls="lblG")
    f.curve(f"M{T[0] + T[2] - 20} {y - 22}C{T[0] + T[2] + 10} 128 {G[0] - 10} 128 {G[0] + 10} {y - 25}", "ctlS")
    elabel(f, (T[0] + G[0] + G[2]) / 2 - 6, 124, "local_steps batches", "fl_update (or final update)")
    f.curve(f"M{G[0] + 10} {y + 25}C{G[0] - 10} 268 {T[0] + T[2] + 10} 268 {T[0] + T[2] - 20} {y + 22}", "res")
    elabel(f, (T[0] + G[0] + G[2]) / 2 - 6, 276, "fl_global", "or sync_timeout", cls="lblG")
    loop(f, J[0] + J[2] / 2, J[1] + J[3], "bottom", cls="tmo", reach=36)
    elabel(f, J[0] + J[2] / 2, 276, "join_retry · 2 s", cls="lblM")
    f.text(28, 316, "sync_timeout = max(60 s, 3 × deadline_ms) · on_wait: buffer (64 batches) · phase end before the final update: fl_leave",
           "faint")
    return f


@figure
def state_maingenserver():
    f = Figure("state-maingenserver", "mainGenserver phase flow",
               "The main server is a gen_server whose state field is idle or casting, plus waiting lists. After deployment it "
               "waits until every device reported /jsonReceived. From idle: updateCSV forwards one piece per source and waits "
               "for dataReady from each (update_csv_done); clientsPhaseUpdate sets the phase on every client and waits for "
               "clientReady from each (update_phase_done); startCasting, accepted only when both waiting lists are empty, starts "
               "the sources and moves to casting, where losses and predictions are stored and flushed to the API endpoint as NRES "
               "chunks. The last sourceDone sends clientIdle to every client and returns to idle; when every client is ready the "
               "last chunk and start_casting_done are sent. getStatistics collects the statistics of every entity.", 960, 600)
    f.frame("State machine · mainGenserver", "Main server: one phase, step by step", legend=SM_LEGEND[:4], legend_y=34)
    I = f.state(470, 330, "idle", kind="main", sub="state = idle", w=150)
    D = f.state(150, 140, "devices", main=False, mono=False, sub="every /jsonReceived")
    L = f.state(150, 330, "loading data", main=False, mono=False, sub="sourcesWaitingList")
    S = f.state(150, 506, "statistics", main=False, mono=False, sub="stats_pending_entities")
    U = f.state(470, 140, "phase update", main=False, mono=False, sub="clientsWaitingList")
    C = f.state(800, 240, "casting", kind="main", sub="state = casting", w=170)
    K = f.state(800, 460, "closing phase", main=False, mono=False, sub="clientsWaitingList")
    f.initial(150, 74)
    f.arrow([(150, 82), (150, D[1] - 3)], "neu")
    f.curve(f"M{D[0] + D[2] + 2} 140C{I[0] - 40} 140 {I[0] + 10} 250 {I[0] + 30} {I[1] - 3}", "res")
    elabel(f, 304, 172, "received_jsons_done", cls="lblG")

    def pair(a, b, out_ev, back_ev, out_sub=None, back_sub=None, vertical=False, lab_off=0):
        if vertical:  # a above b
            x = b[0] + b[2] / 2
            f.arrow([(x - 9, b[1] - 3), (x - 9, a[1] + a[3] + 2)], "ctlS")
            f.arrow([(x + 9, a[1] + a[3] + 2), (x + 9, b[1] - 3)], "res")
            my = (a[1] + a[3] + b[1]) / 2
            elabel(f, x - 20, my - 4, out_ev, out_sub, anchor="end")
            elabel(f, x + 20, my - 4, back_ev, back_sub, cls="lblG", anchor="start")
        else:  # a left of b
            y = a[1] + a[3] / 2
            f.arrow([(b[0] - 3, y - 8), (a[0] + a[2] + 2, y - 8)], "ctlS")
            f.arrow([(a[0] + a[2] + 2, y + 8), (b[0] - 3, y + 8)], "res")
            mx = (a[0] + a[2] + b[0]) / 2
            elabel(f, mx, y - 18, out_ev, out_sub)
            elabel(f, mx, y + 34, back_ev, back_sub, cls="lblG")
    pair(L, I, "updateCSV", "update_csv_done", "a piece per source", "last dataReady")
    pair(U, I, "clientsPhaseUpdate", "update_phase_done", "clientTraining / clientPredict", "last clientReady", vertical=True)
    # statistics (below-left)
    f.curve(f"M{I[0] + 10} {I[1] + I[3] + 2}C{I[0]} 500 {S[0] + S[2] + 60} 500 {S[0] + S[2] + 3} 498", "ctlS")
    elabel(f, 370, 450, "getStatistics", "to every entity")
    f.curve(f"M{S[0] + S[2] + 3} 516C{S[0] + S[2] + 80} 540 {I[0] + 60} 520 {I[0] + 40} {I[1] + I[3] + 3}", "res")
    elabel(f, 452, 548, "every entity replied", "one report to the API", cls="lblG")
    # casting
    f.curve(f"M{I[0] + I[2] + 2} {I[1] + 10}C{I[0] + I[2] + 70} {I[1] + 10} {C[0] - 60} 246 {C[0] - 3} 246", "ctlS")
    elabel(f, 640, 268, "startCasting", "waiting lists empty")
    loop(f, 800, C[1], "top", cls="res", reach=50)
    elabel(f, 800, 160, "{lossFunctionBatch} · {predictRes}", "NRES chunk at 4 MiB or every 2 s", cls="lblG")
    f.arrow([(800, C[1] + C[3] + 2), (800, K[1] - 3)], "res")
    elabel(f, 812, 346, "last sourceDone", "clientIdle to every client", cls="lblG", anchor="start")
    f.curve(f"M{K[0] - 3} 466C{K[0] - 80} 466 {I[0] + I[2] + 40} 400 {I[0] + I[2] - 30} {I[1] + I[3] + 3}", "res")
    elabel(f, 612, 446, "last clientReady", "last chunk · start_casting_done", cls="lblG")
    return f


@figure
def state_nerllinksender():
    f = Figure("state-nerllinksender", "Link health and failover",
               "Every link sender tracks its link. Up: hard failures (connect failed, connection lost, send failed) are counted; "
               "any answer resets the count. When failThreshold (3) consecutive hard failures are reached the link goes down. "
               "Without failover it is down until any HTTP answer brings it back up. With failover on a frame-wire router link it "
               "drains the requests in flight, then the shim forwards every held, queued and new frame to an alternate path "
               "(detour). With revert set to auto, a probe is sent every holdDownMs; once a probe succeeds and the alternate "
               "queues have been quiet for revertQuietMs the link is up again. With revert never (the default) the detour stays "
               "until the next deployment.", 960, 520)
    f.frame("State machine · nerlLinkSender", "Link health: up, down, detour, revert", legend=SM_LEGEND, legend_y=34)
    f.initial(40, 290)
    U = f.state(130, 290, "up", kind="router", w=96)
    Dn = f.state(470, 170, "down", main=False, sub="no detour")
    Dr = f.state(450, 410, "draining", main=False, sub="in-flight requests")
    Sh = f.state(800, 410, "shim", kind="router", sub="frames detoured", w=170)
    Pr = f.state(800, 236, "probe", main=False, sub="revert = auto")
    f.arrow([(47, 290), (U[0] - 4, 290)], "neu")
    f.curve(f"M{U[0] + U[2] - 10} {U[1] - 1}C{U[0] + U[2] + 30} 176 {Dn[0] - 90} 164 {Dn[0] - 3} 164", "err")
    elabel(f, 300, 168, "failThreshold hard failures", "failover off", cls="lblR")
    f.curve(f"M{Dn[0] - 3} 182C{Dn[0] - 80} 190 {U[0] + U[2] + 40} 270 {U[0] + U[2] + 3} 286", "res")
    elabel(f, 330, 240, "any HTTP answer", cls="lblG")
    f.curve(f"M{U[0] + U[2] - 10} {U[1] + U[3] + 1}C{U[0] + U[2] + 30} 404 {Dr[0] - 90} 416 {Dr[0] - 3} 416", "err")
    elabel(f, 300, 414, "failThreshold hard failures", "failover on · frame wire", cls="lblR")
    f.arrow([(Dr[0] + Dr[2] + 2, 410), (Sh[0] - 3, 410)], "ctlS")
    elabel(f, 612, 388, "no requests in flight", "queued items detoured")
    f.arrow([(786, Sh[1] - 3), (786, Pr[1] + Pr[3] + 2)], "tmo")
    elabel(f, 774, 340, "info probe", "every holdDownMs", cls="lblM", anchor="end")
    f.arrow([(814, Pr[1] + Pr[3] + 2), (814, Sh[1] - 3)], "err")
    elabel(f, 826, 340, "probe failed", "re-armed", cls="lblR", anchor="start")
    f.curve(f"M{Pr[0] + Pr[2] / 2} {Pr[1] - 3}C800 120 600 92 470 92S{U[0] + 40} 120 {U[0] + 40} {U[1] - 3}", "res")
    elabel(f, 620, 92, "probe ok · queues quiet for revertQuietMs", "leaving failover", cls="lblG")
    loop(f, 130, U[1] + U[3], "bottom", cls="err", reach=40)
    elabel(f, 130, 374, "hard failure", "count < failThreshold", cls="lblR")
    f.text(932, 482, "revert = never (default): the detour stays until the next deployment", "faint", "end")
    f.text(28, 506, "failThreshold 3 · holdDownMs 5000 · revertQuietMs 1000 · detours only on links of routers with \"failover\": true",
           "faint")
    return f


@figure
def state_session():
    f = Figure("state-session", "Session lifecycle of a device",
               "Every deployment is a session. In no_session the device waits (initiator phase waiting_init). POST /sendJsons "
               "starts a session and deploys (phase deploying). When every local entity is up the session is deployed (phase "
               "running). A failed deployment tears down and returns to no_session with lastError. POST /session/end, POST /reset "
               "or a new /sendJsons tears the experiment down (phase resetting) and returns to no_session; a new /sendJsons then "
               "deploys the next session at once. The Erlang VM and the initiator on port 8484 keep running throughout.", 960, 450)
    f.frame("State machine · sessions", "Sessions: one deployment after another, without a restart", legend=SM_LEGEND, legend_y=34)
    f.initial(40, 230)
    N = f.state(160, 230, "no_session", kind="main", w=170)
    D = f.state(480, 230, "deploying", main=False, w=160)
    Y = f.state(800, 230, "deployed", kind="main", w=170)
    for st, ph in ((N, "waiting_init"), (D, "deploying"), (Y, "running")):
        f.pill(st[0] + st[2] / 2, st[1] + st[3] + 10, "device phase: " + ph, "chip", "tag", h=20, anchor="middle")
    f.arrow([(47, 230), (N[0] - 4, 230)], "neu")
    f.arrow([(N[0] + N[2] + 2, 230), (D[0] - 3, 230)], "ctlS")
    elabel(f, 320, 210, "POST /sendJsons", "new session id")
    f.arrow([(D[0] + D[2] + 2, 230), (Y[0] - 3, 230)], "res")
    elabel(f, 640, 210, "deploy ok", "every entity up", cls="lblG")
    f.curve(f"M{D[0] + 40} {D[1] + D[3] + 34}C{D[0] + 10} 330 {N[0] + N[2] + 10} 330 {N[0] + N[2] - 40} {N[1] + N[3] + 34}", "err")
    elabel(f, 320, 336, "deploy failed", "teardown · lastError", cls="lblR")
    f.curve(f"M{Y[0] + 60} {Y[1] + Y[3] + 34}C{Y[0] + 60} 420 {N[0] + 30} 420 {N[0] + 30} {N[1] + N[3] + 34}", "ctlS")
    elabel(f, 480, 404, "POST /session/end · POST /reset · new /sendJsons", "tears down (device phase resetting), the VM keeps running")
    f.curve(f"M{Y[0] + 30} {Y[1] - 3}C{Y[0] + 10} 130 {D[0] + D[2]} 130 {D[0] + D[2] - 30} {D[1] - 3}", "ctlS")
    elabel(f, 640, 128, "new /sendJsons: redeploy", "ends the old session first")
    loop(f, 160, N[1], "top", reach=46)
    elabel(f, 160, 150, "/session/end", "replies no_session", cls="lbl")
    return f


@figure
def state_overview():
    f = Figure("state-overview", "How the state machines move together during a phase",
               "One training phase as a timeline. The main server stays idle while it loads data and sets the phase. The client "
               "goes from idle to waitforWorkers when it receives {training}, and to training when every worker has answered; "
               "the workers go from idle to train. startCasting moves the main server to casting and the sources to castingData; "
               "every batch takes a worker from train to wait and back. When a source has sent everything it returns to idle and "
               "reports sourceDone; after the last one the main server sends clientIdle, the client waits for its workers again "
               "and returns to idle, the workers go idle, and the main server reports the phase done.", 960, 470)
    f.frame("State machines together", "One training phase, entity by entity",
            legend=[("state", "State"), ("tstate", "Transient state")])
    lanes = [("mainServer", "main"), ("Source", "source"), ("Client", "client"), ("Worker", "worker")]
    X0, X1 = 178, 932
    ys = [150, 230, 310, 390]
    events = [(250, "clientsPhaseUpdate", 104), (400, "clientReady", 88), (500, "startCasting", 104),
              (720, "last sourceDone", 88), (840, "phase done", 104)]
    for x, ev, ly in events:
        f.path(f"M{x} {ly + 6}V420", "hairD", "under")
        f.plate_text(x, ly, ev, "tag m", size=11.5, mono=True)
    for (name, kind), y in zip(lanes, ys):
        f.bubble(56, y, 16, kind)
        f.text(80, y + 5, name, "h3")

    def seg(y, x0, x1, label, main=True, kind="client", small=False):
        f.state((x0 + x1) / 2, y, label, w=x1 - x0 - 4, h=30, main=main, kind=kind, dot=not small, size=12 if small else 14)
    seg(ys[0], X0, 500, "idle", kind="main")
    seg(ys[0], 500, 720, "casting", kind="main")
    seg(ys[0], 720, 840, "idle", kind="main")
    seg(ys[1], X0, 500, "idle", kind="source")
    seg(ys[1], 500, 720, "castingData", kind="source")
    seg(ys[1], 720, X1, "idle", kind="source")
    seg(ys[2], X0, 250, "idle")
    seg(ys[2], 250, 400, "waitforWorkers", main=False)
    seg(ys[2], 400, 724, "training")
    seg(ys[2], 724, 840, "waitfor…", main=False)
    seg(ys[2], 840, X1, "idle")
    seg(ys[3], X0, 262, "idle", kind="worker")
    seg(ys[3], 262, 500, "train", kind="worker")
    cyc = [500, 556, 612, 668, 724]
    for i, (a_, b_) in enumerate(zip(cyc, cyc[1:])):
        seg(ys[3], a_, b_, "wait" if i % 2 == 0 else "train", main=i % 2 == 1, kind="worker", small=True)
    seg(ys[3], 724, X1, "idle", kind="worker")
    f.text(612, 440, "every batch: train → wait → train", "faint", "middle")
    return f



# ====================================================================== 1.7.2 pages: what's new, tiles, apps
def mini_ring(f, cx, cy, s=1.0, paths=True):
    pts = [(cx - 40 * s, cy - 26 * s), (cx + 40 * s, cy - 26 * s), (cx + 40 * s, cy + 26 * s), (cx - 40 * s, cy + 26 * s)]
    for i in range(4):
        f.tube(*pts[i], *pts[(i + 1) % 4], 12 * s, 12 * s)
    if paths:
        o = 7 * s
        f.arrow([(pts[0][0] + 16 * s, pts[0][1] - o), (pts[1][0] - o, pts[1][1] - o), (pts[1][0] - o, pts[2][1] - 16 * s)], "dat", radius=8)
        f.arrow([(pts[0][0] + o, pts[0][1] + 16 * s), (pts[3][0] + o, pts[3][1] - o), (pts[2][0] - 16 * s, pts[2][1] - o)], "datD", radius=8)
    for p_ in pts:
        f.bubble(*p_, 12 * s, "router")


@figure
def whats_new_1():
    f = Figure("whats-new-1", "Nerlnet 1.7.2 at a glance",
               "Six highlights of Nerlnet 1.7.2: one-line install with a guided setup; sessions, so one running cluster takes "
               "experiment after experiment, and LAN discovery of Nerlnet devices; router policies (shortest path or ECMP) on a "
               "ring of routers; image tiles with prediction fusion; correct results that match the textbook definitions; "
               "redesigned NerlDesigner and NerlWorld with bubble spheres.", 960, 540)
    f.frame("Nerlnet 1.7.2 · Serotonin", "Six highlights at a glance")
    tw, th, gx, gy = 289, 210, 18, 18
    tiles = [("One-line install", "guided setup detects your machine", "curl"),
             ("Sessions and discovery", "experiment after experiment · find devices", "sessions"),
             ("Router policies", "shortest path or ECMP, costs, failover", "ring"),
             ("Image tiles with fusion", "each member sees one tile", "tiles"),
             ("Correct results", "metrics match the textbook definitions", "results"),
             ("Redesigned apps", "bubble spheres in both apps", "apps")]
    for i, (t, d, kind) in enumerate(tiles):
        x = 28 + (i % 3) * (tw + gx)
        y = 84 + (i // 3) * (th + gy)
        f.card(x, y, tw, th, layer="bg")
        f.rect(x + 12, y + 12, tw - 24, 120, "panel", rx=12, layer="bg")
        f.text(x + 18, y + 162, t, "h2")
        f.text(x + 18, y + 184, d, "small")
        cx, cy = x + tw / 2, y + 72
        if kind == "curl":
            f.rect(x + 18, cy - 34, tw - 36, 68, "card", rx=10)
            for k, col in enumerate(("dotR", "dot", "dot")):
                f.circle(x + 42 + k * 12, cy - 22, 3.5, col)
            f.text(x + 32, cy + 2, "curl …/install.sh | bash", "monoS")
            f.text(x + 32, cy + 22, "detects CPU, GPU, boards", "faint")
        elif kind == "sessions":
            for k, lab in enumerate(("no_session", "deployed")):
                f.state(cx - 62 + k * 124, cy - 14, lab, w=112, h=30, kind="main", size=12, dot=False)
            f.curve(f"M{cx - 18} {cy - 26}C{cx - 6} {cy - 44} {cx + 6} {cy - 44} {cx + 18} {cy - 26}", "ctlS")
            f.curve(f"M{cx + 18} {cy - 2}C{cx + 6} {cy + 16} {cx - 6} {cy + 16} {cx - 18} {cy - 2}", "ctlS")
            for r_ in (10, 18, 26):
                f.path(f"M{cx - r_} {cy + 44}A{r_} {r_} 0 0 1 {cx + r_} {cy + 44}", "fedD" if r_ > 10 else "fed")
            f.circle(cx, cy + 44, 3.5, "dotV")
        elif kind == "ring":
            mini_ring(f, cx, cy, 1.15)
        elif kind == "tiles":
            for a in range(2):
                for b in range(2):
                    f.rect(cx - 96 + b * 28, cy - 28 + a * 28, 26, 26, "tileB" if (a, b) == (0, 1) else "tileA", rx=4)
            f.arrow([(cx - 36, cy), (cx + 14, cy)], "res")
            f.bubble(cx + 40, cy, 22, "fed", icon="merge")
            f.arrow([(cx + 66, cy), (cx + 100, cy)], "res")
        elif kind == "results":
            vals = [[9, 1, 0], [1, 8, 1], [0, 1, 9]]
            for a in range(3):
                for b in range(3):
                    v = vals[a][b]
                    f.rect(cx - 66 + b * 30, cy - 44 + a * 30, 28, 28, "tileB" if v > 5 else ("tileA" if v else "chip"), rx=4)
                    f.text(cx - 52 + b * 30, cy - 25 + a * 30, str(v), "tag", "middle")
            f.icon("check", cx + 40, cy - 18, 36, "icT")
        else:
            pts = [(cx - 70, cy + 10), (cx - 10, cy - 22), (cx + 50, cy + 10), (cx + 100, cy - 18)]
            for a, b in zip(pts, pts[1:]):
                f.tube(*a, *b, 20, 18)
            for p_, k in zip(pts, ("main", "router", "client", "worker")):
                f.bubble(*p_, 20 if k != "worker" else 15, k)
    return f


@figure
def image_tiles_and_fusion_2():
    f = Figure("image-tiles-and-fusion-2", "Image tiles with prediction fusion",
               "One 16 by 16 synthetic image whose bright blob sits in the top-right quadrant is cut into a 2 by 2 grid of 8 by 8 "
               "tiles. tile_0 gets the top-left tile, tile_1 the top-right, tile_2 the bottom-left and tile_3 the bottom-right. "
               "tile_1 sees the blob and is confident that the class is 1; the other three see only noise and spread their "
               "probability over the other classes. The fuser averages the four predictions (sum_prob) and picks class 1, "
               "the correct quadrant.", 960, 470)
    f.frame("Image tiles · fusion", "Four partial views, one confident answer",
            legend=[("dat", "Tile"), ("res", "Prediction")])
    import random
    rnd = random.Random(7)
    ox, oy, px = 40, 140, 12
    f.text(ox, oy - 16, "INPUT · 1 × 16 × 16", "cap")
    for r in range(16):
        for c in range(16):
            v = 0.10 + 0.22 * rnd.random()
            if 2 <= r <= 5 and 10 <= c <= 13:
                v = 0.95
            gap = 4 if c >= 8 else 0
            gy = 4 if r >= 8 else 0
            f.add(f'<rect x="{ox + c * px + gap}" y="{oy + r * px + gy}" width="{px - 1}" height="{px - 1}" rx="1.5" '
                  f'class="pix" fill-opacity="{v:.2f}"/>')
    for k, (tx_, ty_) in enumerate(((0, 0), (1, 0), (0, 1), (1, 1))):
        f.plate_text(ox + 10 + tx_ * 100, oy + 14 + ty_ * 100, str(k), "tag", "start", size=11.5, pad=3)
    f.text(ox + 98, oy + 220, "the class is the quadrant", "small", "middle")
    f.text(ox + 98, oy + 236, "that holds the bright blob", "small", "middle")
    # members
    names = ["tile_0", "tile_1", "tile_2", "tile_3"]
    probs = [[0.0, 0.34, 0.33, 0.33], [0.02, 0.94, 0.02, 0.02], [0.33, 0.34, 0.0, 0.33], [0.33, 0.34, 0.33, 0.0]]
    mx = 420
    ys = [118, 204, 290, 376]
    for i, (n, p_, y) in enumerate(zip(names, probs, ys)):
        f.arrow([(ox + 206, oy + (24 if i < 2 else 124) + (i % 2) * 40), (mx - 30, y)], "dat")
        f.bubble(mx, y, 22, "worker")
        f.text(mx + 32, y - 6, n, "h3 mn")
        f.text(mx + 32, y + 12, "confident" if i == 1 else "unsure", "tagT" if i == 1 else "faint")
        bx = mx + 120
        for k, v in enumerate(p_):
            hgt = max(2, 56 * v)
            f.rect(bx + k * 18, y + 22 - hgt, 13, hgt, "barT" if (i == 1 and k == 1) else "barN", rx=2)
        f.arrow([(bx + 80, y), (700, 246 + (i - 1.5) * 14)], "res")
    f.text(mx + 120, 418, "class 0 1 2 3", "faint")
    F = (740, 246)
    f.bubble(*F, 32, "fed", "fuser", "sum_prob: the mean", label="below", icon="merge", tag_cls="tagV")
    f.arrow([(F[0] + 38, F[1]), (808, F[1])], "res")
    f.card(812, 196, 120, 100)
    f.text(872, 222, "fused", "tag", "middle")
    for k, v in enumerate([0.17, 0.49, 0.17, 0.17]):
        hgt = 56 * v * 1.2
        f.rect(836 + k * 18, 280 - hgt, 13, hgt, "barT" if k == 1 else "barN", rx=2)
    f.text(872, 314, "class 1 · correct", "lblT", "middle")
    f.text(28, 456, "Members alone: about half right (0.48–0.51). Fused: every sample right (1.00), on examples/tiles_fusion_synthetic.",
           "faint")
    return f


@figure
def nerldesigner_1():
    f = Figure("nerldesigner-1", "Anatomy of the NerlDesigner cluster canvas",
               "A device frame holds the cluster. The crimson main server is the largest sphere, with its API endpoint docked as "
               "a small API satellite. A router, a source and a client are connected by tubes that pass behind the bubbles and "
               "stop at the glyph. The client's three workers hang on a comb under it. Names sit on label plates. A violet ring "
               "marks a federated role, and a warning badge marks a validation warning.", 960, 480)
    f.frame("NerlDesigner", "Reading the cluster canvas")
    f.rect(28, 84, 600, 372, "panel", rx=18, layer="bg")
    f.rect(28, 84, 600, 34, "chip", rx=18, layer="bg")
    f.rect(28, 104, 600, 14, "chip", rx=0, layer="bg")
    f.text(46, 106, "device_1", "h3", layer="bg")
    f.text(610, 106, "127.0.0.1", "monoS", "end", layer="bg")
    f.plate = "plateP"
    MS, API = (140, 210), (176, 168)
    R = (330, 270)
    S = (140, 370)
    C = (500, 210)
    Wk = [(450, 360), (500, 360), (550, 360)]
    f.tube(*MS, *R, 34, 30)
    f.tube(*S, *R, 24, 30)
    f.tube(*R, *C, 30, 26)
    f.path(f"M{C[0]} {C[1] + 15}V310M{Wk[0][0]} 310H{Wk[-1][0]}" + "".join(f"M{w[0]} 310V{w[1] - 8}" for w in Wk), "hair")
    f.bubble(*MS, 34, "main", "mainServer", label="below")
    f.bubble(*API, 13, "api", icon="api")
    f.bubble(*R, 30, "router", "router_1", label="below")
    f.bubble(*S, 24, "source", "source_1", label="right")
    f.bubble(*C, 26, "client", "client_1", label="right")
    for i, w in enumerate(Wk):
        f.bubble(*w, 15, "worker")
    f.circle(Wk[2][0], Wk[2][1], 21, "fedRing")
    f.plate_text(500, 404, "worker_1 · worker_2 · worker_3", "tag", size=11.5)
    f.circle(S[0] + 19, S[1] - 19, 8, "warnB")
    f.text(S[0] + 19, S[1] - 15, "!", "warnT", "middle")
    f.plate = "plate"
    # callouts
    calls = [(MS[0] - 40, MS[1] - 22, "Main server", "the largest sphere, in crimson"),
             (API[0] + 24, API[1] - 10, "API satellite", "the API endpoint, docked to it"),
             (R[0] + 22, R[1] - 22, "Router", "a large sphere"),
             ((MS[0] + R[0]) / 2, (MS[1] + R[1]) / 2, "Tube", "a router link, behind the bubbles"),
             (C[0] + 20, C[1] - 18, "Client", "a deeper blue, medium sphere"),
             (500, 310, "Comb", "the workers a client hosts"),
             (Wk[2][0] + 18, Wk[2][1] - 12, "Violet ring", "a federated role"),
             (S[0] + 40, S[1] - 32, "Warning badge", "a validation warning"),
             (MS[0] + 56, MS[1] + 54, "Label plate", "names stay readable")]
    ys = [100 + i * 40 for i in range(len(calls))]
    for i, ((x, y), (_, _, t, d)) in enumerate(zip([(c[0], c[1]) for c in calls], calls)):
        cy = ys[i] + 12
        f.badge(x, y, i + 1, r=9, cls="badgeN", layer="top")
        f.badge(668, cy, i + 1, r=10, cls="badgeN")
        f.text(688, cy - 2, t, "h3")
        f.text(688, cy + 14, d, "small")
    return f


@figure
def nerldesigner_2():
    f = Figure("nerldesigner-2", "The Routes overlay on the ring example",
               "The Routes overlay with destination client_2 on examples/routing_ring with ECMP routers. Solid arrows are the next "
               "hops in use: source_1 and mainServer to router_1, router_1 to router_4, router_4 and router_2 to router_3, "
               "router_3 to client_2, and client_1 to router_3. The dashed arrow is router_1's other equal-cost candidate, "
               "router_2. The dotted arrow is router_1's failover alternate, router_2.", 960, 470)
    f.frame("NerlDesigner · Routes overlay", "Routes to client_2",
            legend=[("res", "Next hop in use"), ("resD", "Equal-cost candidate"), ("fedD", "Failover alternate")])
    f.rect(28, 84, 904, 366, "panel", rx=18, layer="bg")
    P, Rr = ring(f, 250, 116, 1.0)
    p = P

    def hop(a, b, cls, off=0):
        import math
        (x1, y1), (x2, y2) = p[a], p[b]
        d = math.hypot(x2 - x1, y2 - y1); ux, uy = (x2 - x1) / d, (y2 - y1) / d
        nx, ny = -uy * off, ux * off
        f.arrow([(x1 + ux * (Rr[a] + 6) + nx, y1 + uy * (Rr[a] + 6) + ny), (x2 - ux * (Rr[b] + 8) + nx, y2 - uy * (Rr[b] + 8) + ny)],
                cls, layer="over")
    hop("source_1", "router_1", "res")
    hop("mainServer", "router_1", "res")
    hop("router_1", "router_4", "res")
    hop("router_1", "router_2", "resD", off=-8)
    hop("router_1", "router_2", "fedD", off=8)
    hop("router_2", "router_3", "res")
    hop("router_4", "router_3", "res")
    hop("router_3", "client_2", "res")
    hop("client_1", "router_3", "res")
    draw_ring_bubbles(f, P, Rr, RING_LABELS)
    f.circle(*P["client_2"], 30, "destRing")
    f.note(712, 120, 204, ["Routes menu › client_2", "", "router_1 (ECMP): next hop", "router_4; router_2 is the", "other equal-cost candidate",
                           "and the failover alternate"], title="DESTINATION")
    return f


@figure
def nerlworld_2():
    f = Figure("nerlworld-2", "Discover & map in NerlWorld",
               "Three steps. Discover: NerlWorld sends a UDP broadcast on port 8484 (and sweeps the local network over TCP when "
               "nothing answers). Hosts answer: every machine running Nerlnet replies with its host name, address, Nerlnet "
               "version and state. Map: each device of the DC file is mapped to a discovered host; the address for runs is "
               "written into the run's copy of the DC, saved as host_map in nerlworld.json, and the DC file itself is not "
               "changed.", 960, 420)
    f.frame("NerlWorld · Discover & map", "Find the machines, then map the DC devices to them",
            legend=[("fed", "UDP 8484 broadcast"), ("res", "Answer")])
    pw, gap = 290, 17
    titles = [("1", "Discover", "UDP broadcast on port 8484"), ("2", "Hosts answer", "name · version · state"),
              ("3", "Map for runs", "the DC file stays unchanged")]
    for i, (n, t, d) in enumerate(titles):
        x = 28 + i * (pw + gap)
        f.rect(x, 84, pw, 316, "panel", rx=18, layer="bg")
        f.badge(x + 24, 110, n)
        f.text(x + 42, 115, t, "h2", layer="bg")
        f.text(x + 18, 138, d, "small", layer="bg")
    # 1: laptop with ripples
    cx, cy = 28 + pw / 2, 270
    for r_ in (34, 58, 82):
        f.path(f"M{cx - r_ * 0.8} {cy - r_ * 0.6}A{r_} {r_} 0 0 1 {cx + r_ * 0.8} {cy - r_ * 0.6}", "fed" if r_ == 34 else "fedD")
    f.device("laptop", cx, cy - 22, 110, layer="main")
    f.icon("globe", cx - 13, cy - 10, 26, "icV")
    f.text(cx, cy + 62, "your laptop · NerlWorld", "small", "middle")
    # 2: hosts
    hosts = [("lab-pc-1", "192.168.1.21", "1.7.2 · running"), ("lab-pc-2", "192.168.1.22", "1.7.2 · waiting_init"),
             ("jetson-1", "192.168.1.30", "1.7.2 · waiting_init")]
    x2 = 28 + pw + gap
    for i, (n, ip, st) in enumerate(hosts):
        y = 160 + i * 78
        f.card(x2 + 16, y, pw - 32, 64)
        f.icon_chip("server", x2 + 28, y + 14, 36, "N")
        f.text(x2 + 76, y + 24, n, "h3 mn")
        f.text(x2 + 76, y + 42, ip, "monoS")
        f.text(x2 + 76, y + 57, st, "tagT" if "running" in st else "tag")
        f.arrow([(x2 + 6, y + 32), (x2 - gap + 2, y + 32)], "res", layer="over")
    # 3: mapping table
    x3 = 28 + 2 * (pw + gap)
    f.card(x3 + 14, 156, pw - 28, 178)
    f.text(x3 + 26, 178, "DC DEVICE", "cap")
    f.text(x3 + 134, 178, "RUN ADDRESS", "cap")
    rows = [("device_1", "192.168.1.21"), ("device_2", "192.168.1.22"), ("device_3", "192.168.1.30")]
    for i, (dv, ip) in enumerate(rows):
        y = 206 + i * 36
        f.path(f"M{x3 + 26} {y - 16}H{x3 + pw - 26}", "hair")
        f.text(x3 + 26, y + 4, dv, "mono")
        f.text(x3 + 134, y + 4, ip, "monoT")
    f.text(x3 + 26, 304, "in the run's copy of the DC;", "faint")
    f.text(x3 + 26, 320, "saved as host_map", "faint")
    f.icon("lock", x3 + 24, 350, 18, "icM")
    f.text(x3 + 48, 364, "dc_*.json is not changed", "small")
    return f




@figure
def image_tiles_and_fusion_1():
    f = Figure("image-tiles-and-fusion-1", "A tiled fusion collaboration",
               "The source cuts every image into a grid of tiles, here 2 by 2, and sends each member worker only its tile: "
               "tile 0 to tile_0, tile 1 to tile_1, tile 2 to tile_2 and tile 3 to tile_3. At prediction time the members send "
               "their predictions of the same batch b to the fuser, which combines them into one fused prediction that in "
               "effect sees the whole image.", 960, 420)
    f.frame("Image tiles · fusion", "One image, four members, one fused prediction",
            legend=[("dat", "Image or tile"), ("res", "Prediction of batch b")])
    f.card(28, 168, 120, 120)
    f.icon("image", 52, 192, 72, "icT")
    f.text(88, 306, "image", "h3", "middle")
    S = (240, 228)
    f.arrow([(150, 228), (S[0] - 34, 228)], "dat")
    f.bubble(*S, 30, "source", "source", "cuts the tiles", label="below", tag_cls="tagT")
    ys = [118, 194, 270, 346]
    mx = 520
    for k, y in enumerate(ys):
        f.arrow([(S[0] + 32, S[1] + (k - 1.5) * 12), (mx - 30, y)], "dat")
        f.bubble(mx, y, 22, "worker")
        f.text(mx + 32, y + 5, f"tile_{k}", "h3 mn")
        # tile glyph on the arrow
        gx, gy = 410, (S[1] + y) / 2 + (y - S[1]) * 0.25
        for a in range(2):
            for b in range(2):
                f.rect(gx - 13 + b * 13, gy - 13 + a * 13, 12, 12, "tileB" if a * 2 + b == k else "tileA", rx=2, layer="over")
        F = (790, 232)
        f.arrow([(mx + 92, y), (F[0] - 38, F[1] + (k - 1.5) * 12)], "res")
    f.plate_text(700, 120, "predictions of batch b", "lblG", size=12.5, bold=True)
    f.bubble(790, 232, 32, "fed", "fuser", "sum_prob or majority", label="below", icon="merge", tag_cls="tagV")
    f.arrow([(828, 232), (904, 232)], "res")
    f.text(866, 222, "fused", "lblG", "middle")
    f.text(866, 252, "prediction", "lblG", "middle")
    f.text(28, 400, "Tiles are cut for every sending policy and for CSV, camera and sensor sources; workers outside the collaboration "
                    "still receive whole images.", "faint")
    return f


@figure
def examples_2():
    f = Figure("examples-2", "The routing_ring example topology",
               "Four routers in a ring on one machine: router_1, router_2, router_3 and router_4. mainServer with its API "
               "endpoint and source_1 are attached to router_1; client_1 (worker_1, worker_2) and client_2 (worker_3, worker_4) "
               "are attached to router_3, two router hops away from router_1 in both directions.", 960, 470)
    f.frame("examples/routing_ring", "Four routers in a ring, two equal-cost paths", legend=[("lnk", "Link")])
    f.rect(28, 84, 904, 366, "panel", rx=18, layer="bg")
    P, R = ring(f, 240, 116, 1.0)
    draw_ring_bubbles(f, P, R, RING_LABELS)
    f.text(P["client_1"][0] + 32, P["client_1"][1] + 22, "worker_1, worker_2", "small")
    f.text(P["client_2"][0] + 32, P["client_2"][1] + 22, "worker_3, worker_4", "small")
    f.text(P["mainServer"][0] + 30, P["mainServer"][1] + 4, "with its API endpoint", "small")
    f.note(690, 120, 226, ["source_1 to the clients:", "router_1 → router_2 → router_3", "or router_1 → router_4 → router_3,",
                           "both two hops. Policy 0 picks", "one; policy 1 (ECMP) spreads", "the clients over both."], title="TWO EQUAL PATHS")
    return f


# ====================================================================== main
@figure
def remote_controller_1():
    f = Figure("remote-controller-1", "NerlWorld with the main server on another host",
               "NerlWorld runs on your computer and talks over SSH to nerlnet bridge on the main server's host. On the host a "
               "run host, started detached from the SSH login, owns the run and keeps every event in events.ndjson; the "
               "ApiServer drives the main server, which talks to the devices on the cluster network. Inputs are uploaded once, "
               "cached by sha256, and results are fetched back into the local run folder. When the connection drops, the run "
               "goes on on the host, NerlWorld reconnects with backoff (2 s up to 60 s, for 30 minutes) and replays the events "
               "it missed.", 960, 560)
    f.frame("NerlWorld · Remote controller", "NerlWorld here, the main server on another host",
            legend=[("ctlS", "SSH channel"), ("dat", "Inputs, once"), ("res", "Results")])
    # this computer
    f.rect(28, 88, 250, 290, "panel", rx=18, layer="bg")
    f.text(46, 116, "THIS COMPUTER", "cap", layer="bg")
    f.device("laptop", 153, 140, 150, layer="main")
    f.icon("chart", 141, 158, 24, "icR")
    f.text(153, 262, "NerlWorld", "h2", "middle")
    f.text(153, 284, "prepare · stage · run view", "small", "middle")
    f.pill(153, 302, "Detach · Reattach · Stop on host", anchor="middle")
    f.pill(153, 336, "run folder: results/<run>", "chipT", "tagT", anchor="middle", mono=True)
    # host
    hx = 372
    f.rect(hx, 88, 560, 290, "panel", rx=18, layer="bg")
    f.text(hx + 18, 116, "MAIN SERVER HOST", "cap", layer="bg")
    cards = [("api", "nerlnet bridge", "protocol 2 · stdin / stdout", "N"),
             ("log", "run host", "detached · events.ndjson", "V"),
             ("server", "ApiServer", "the API endpoint", "R")]
    for i, (ic, t, d, tone) in enumerate(cards):
        y = 134 + i * 76
        f.card(hx + 18, y, 232, 62)
        f.icon_chip(ic, hx + 30, y + 11, 40, tone)
        f.text(hx + 82, y + 27, t, "h3")
        f.text(hx + 82, y + 46, d, "small")
        if i:
            f.arrow([(hx + 134, y - 13), (hx + 134, y - 1)], "neu", layer="links")
    # main server and devices
    mx, my = hx + 330, 222
    f.bubble(mx, my, 30, "main", "mainServer", label="below")
    f.bubble(mx + 38, my - 30, 11, "api")
    f.arrow([(hx + 252, 317), (hx + 282, 317), (hx + 282, my), (mx - 34, my)], "ctl", layer="links")
    f.bubble(hx + 468, 168, 20, "router", "router_1", label="right")
    f.bubble(hx + 452, 262, 18, "client", "client_1", label="right")
    f.bubble(hx + 452, 330, 14, "worker", "worker_1", label="right")
    f.tube(mx, my, hx + 468, 168, 30, 20)
    f.tube(hx + 468, 168, hx + 452, 262, 20, 18)
    f.tube(hx + 452, 262, hx + 452, 330, 18, 14)
    f.text(hx + 400, 370, "devices on the cluster network", "faint", "middle")
    # ssh channel
    f.arrow([(282, 196), (hx - 6, 196)], "ctlS", both=True, layer="links")
    f.plate_text(325, 188, "ssh -T", "monoR", size=13.5, mono=True)
    f.icon("lock", 316, 204, 18, "icM")
    f.arrow([(282, 160), (hx - 6, 160)], "dat", layer="links")
    f.arrow([(hx - 6, 236), (282, 236)], "res", layer="links")
    # dropped connection inset
    f.rect(28, 398, 904, 140, "panelD", rx=18, layer="bg")
    f.text(46, 426, "WHEN THE CONNECTION DROPS", "capR", layer="bg")
    f.path("M56 476H112", "err")
    f.path("M148 476H204", "err")
    f.icon("plug", 118, 464, 24, "icR")
    steps = [("1", "The run goes on", "the run host never cancels it"),
             ("2", "NerlWorld reconnects", "after 2, 4, 8 … 60 s, for 30 minutes"),
             ("3", "Missed events are replayed", "then the live stream continues")]
    for i, (n, t, d) in enumerate(steps):
        x = 236 + i * 232
        f.badge(x + 11, 468, n)
        f.text(x + 30, 473, t, "h3")
        f.text(x + 30, 494, d, "small")
    f.text(46, 524, "Or detach on purpose, close NerlWorld, and reattach later from Runs › Remote runs.", "faint")
    return f


def to_png(svg_path, png_path, width=1920):
    """Render an SVG to an optimised PNG of the given width."""
    subprocess.run(["rsvg-convert", "-w", str(width), svg_path, "-o", png_path], check=True)
    if shutil.which("pngquant"):
        subprocess.run(["pngquant", "--force", "--skip-if-larger", "--quality", "80-98", "--speed", "1",
                        "--output", png_path, png_path], check=False)
    if shutil.which("oxipng"):
        subprocess.run(["oxipng", "-q", "-o", "3", "--strip", "safe", png_path], check=False)


def main(argv):
    args = argv[1:]
    if not args:
        print(__doc__)
        return 2
    out = args.pop(0)
    svg_dir, svg_only = None, False
    if "--svg-dir" in args:
        i = args.index("--svg-dir")
        svg_dir = args[i + 1]
        del args[i:i + 2]
    if "--svg-only" in args:
        args.remove("--svg-only")
        svg_only = True
    filt = args
    os.makedirs(out, exist_ok=True)
    tmp = None
    if svg_dir is None:
        tmp = svg_dir = tempfile.mkdtemp(prefix="nerl-figures-")
    os.makedirs(svg_dir, exist_ok=True)
    n = 0
    for fn in FIGURES:
        fig = fn()
        if filt and not any(s in fig.slug for s in filt):
            continue
        for theme in ("light", "dark"):
            svg = os.path.join(svg_dir, f"{fig.slug}-{theme}.svg")
            with open(svg, "w") as fh:
                fh.write(fig.render(theme))
            if not svg_only:
                to_png(svg, os.path.join(out, f"{fig.slug}-{theme}.png"))
        n += 1
    if tmp:
        shutil.rmtree(tmp)
    print(f"wrote {n} figures (x2 themes) to {out}" + ("" if svg_only else " as PNG"))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
