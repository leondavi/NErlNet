/* Nerlnet 60-second demo — frame renderer.
 *
 * Every frame is a pure function of the time t (seconds): window.renderFrame(t)
 * draws the whole frame on the canvas, so frames can be rendered in any order
 * and by several browser instances in parallel (see render.mjs).
 *
 * Query parameters: ss=<supersampling factor, default 2>, shots=<file:// dir with
 * nerldesigner.png / nerlworld.png UI screenshots (optional)>, mb=0 disables
 * sub-frame motion blur, t=<seconds> renders one frame on load (preview).
 *
 * Author: David Leon. License: GPL-3.0 (same as Nerlnet).
 */
'use strict';

// ------------------------------------------------------------------ setup
const W = 1920, H = 1080;
const Q = new URLSearchParams(location.search);
const SS = parseFloat(Q.get('ss') || '2');
const SHOTS = Q.get('shots') || '';
const MB = Q.get('mb') !== '0';

const cv = document.getElementById('c');
cv.width = W * SS; cv.height = H * SS;
cv.style.width = (W * SS) + 'px'; cv.style.height = (H * SS) + 'px';
const ctx = cv.getContext('2d');

function mkCanvas(w, h) { const c = document.createElement('canvas'); c.width = w; c.height = h; return c; }
const LAYER = mkCanvas(W * SS, H * SS), LX = LAYER.getContext('2d');
const ACC = mkCanvas(W * SS, H * SS), AX = ACC.getContext('2d');
const SUB = mkCanvas(W * SS, H * SS), SX = SUB.getContext('2d');
const B1 = mkCanvas(Math.round(W * SS / 4), Math.round(H * SS / 4)), B1X = B1.getContext('2d');
const B2 = mkCanvas(Math.round(W * SS / 10), Math.round(H * SS / 10)), B2X = B2.getContext('2d');

// ------------------------------------------------------------------ music grid
// Soundtrack: 112.5 BPM, first beat at 0.29 s (measured with analyze_audio.py).
const BPM = 112.5, BEAT = 60 / BPM, B0 = 0.29;
const beat = k => B0 + k * BEAT;
const T = {
  logo: 0,
  hero: beat(8),     //  4.557  build-up starts
  graph: beat(32),   // 17.357  drop
  fed: beat(48),     // 25.890
  edge: beat(64),    // 34.423  phrase
  res: beat(80),     // 42.957
  ind: beat(88),     // 47.223
  close: beat(96),   // 51.490  lift
  end: 60,
};
function beatPulse(t, sharp = 6) { if (t < B0) return 0; const ph = ((t - B0) / BEAT) % 1; return Math.exp(-ph * sharp); }

// ------------------------------------------------------------------ palette
const C = {
  cr: '#A90533', crL: '#F0346A', cy: '#22D3EE', vi: '#8B5CF6', viL: '#A78BFA', am: '#F59E0B',
  cream: '#F3EFE9', mut: '#A3A3B5', dim: '#6B6B7E', slate: '#94A3B8', blue: '#3B82F6', green: '#34D399',
  bg0: '#07070A', bg1: '#0E0E14',
};
const _rc = {};
function rgb(h) { if (_rc[h]) return _rc[h]; const s = h.replace('#', ''); return (_rc[h] = [parseInt(s.slice(0, 2), 16), parseInt(s.slice(2, 4), 16), parseInt(s.slice(4, 6), 16)]); }
function rgba(h, a) { const c = rgb(h); return `rgba(${c[0]},${c[1]},${c[2]},${a < 0 ? 0 : a > 1 ? 1 : a})`; }
function mixHex(h1, h2, k) { const a = rgb(h1), b = rgb(h2); return [0, 1, 2].map(i => Math.round(a[i] + (b[i] - a[i]) * k)); }

// ------------------------------------------------------------------ math
const PI = Math.PI, TAU = PI * 2;
const clamp = (x, a, b) => x < a ? a : x > b ? b : x;
const sat = x => clamp(x, 0, 1);
const lerp = (a, b, t) => a + (b - a) * t;
const ramp = (t, a, b) => sat((t - a) / (b - a));
const sstep = x => { x = sat(x); return x * x * (3 - 2 * x); };
const eio = x => { x = sat(x); return x < .5 ? 4 * x * x * x : 1 - Math.pow(-2 * x + 2, 3) / 2; };
const eoc = x => { x = sat(x); return 1 - Math.pow(1 - x, 3); };
const eoq = x => { x = sat(x); return 1 - Math.pow(1 - x, 5); };
const eoe = x => { x = sat(x); return x >= 1 ? 1 : 1 - Math.pow(2, -10 * x); };
const eob = x => { x = sat(x); const c1 = 1.5, c3 = c1 + 1; return 1 + c3 * Math.pow(x - 1, 3) + c1 * Math.pow(x - 1, 2); };
const env = (t, a, b, fi, fo) => Math.min(fi > 0 ? sat((t - a) / fi) : (t >= a ? 1 : 0), fo > 0 ? sat((b - t) / fo) : (t <= b ? 1 : 0));
function rnd(i) { const x = Math.sin(i * 127.1 + 311.7) * 43758.5453123; return x - Math.floor(x); }
function noise1(x) { const i = Math.floor(x), f = x - i, u = f * f * (3 - 2 * f); return lerp(rnd(i), rnd(i + 1), u) * 2 - 1; }
function mulberry(a) { return function () { a |= 0; a = a + 0x6D2B79F5 | 0; let t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
const frac = x => x - Math.floor(x);

// vectors
const vadd = (a, b) => [a[0] + b[0], a[1] + b[1], a[2] + b[2]];
const vsub = (a, b) => [a[0] - b[0], a[1] - b[1], a[2] - b[2]];
const vmul = (a, s) => [a[0] * s, a[1] * s, a[2] * s];
const vdot = (a, b) => a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
const vcross = (a, b) => [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]];
const vlen = a => Math.hypot(a[0], a[1], a[2]);
const vnorm = a => { const l = Math.hypot(a[0], a[1], a[2]) || 1; return [a[0] / l, a[1] / l, a[2] / l]; };
const vlerp = (a, b, t) => [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t, a[2] + (b[2] - a[2]) * t];
function vrot(v, k, ang) { // Rodrigues
  const c = Math.cos(ang), s = Math.sin(ang), d = vdot(k, v), x = vcross(k, v);
  return [v[0] * c + x[0] * s + k[0] * d * (1 - c), v[1] * c + x[1] * s + k[1] * d * (1 - c), v[2] * c + x[2] * s + k[2] * d * (1 - c)];
}

// ------------------------------------------------------------------ 2D helpers
function begin(g) {
  g.setTransform(1, 0, 0, 1, 0, 0); g.globalAlpha = 1; g.globalCompositeOperation = 'source-over';
  g.filter = 'none'; g.shadowBlur = 0; g.setLineDash([]); g.clearRect(0, 0, W * SS, H * SS);
  g.setTransform(SS, 0, 0, SS, 0, 0); g.lineCap = 'round'; g.lineJoin = 'round';
}
function font(sz, w = 600, fam = 'Inter') { return `${w} ${sz}px ${fam === 'mono' ? 'JBM' : fam}`; }
function txt(g, s, x, y, o = {}) {
  g.save();
  g.font = font(o.size || 40, o.w || 600, o.fam || 'Inter');
  g.fillStyle = o.color || C.cream; g.textAlign = o.align || 'left'; g.textBaseline = o.base || 'alphabetic';
  g.letterSpacing = (o.ls || 0) + 'px';
  if (o.alpha != null) g.globalAlpha *= sat(o.alpha);
  if (o.glow) { g.shadowColor = o.glow; g.shadowBlur = (o.glowR || 16) * SS; }
  g.fillText(s, x, y);
  g.restore();
}
function measure(g, s, size, w = 600, fam = 'Inter', ls = 0) { g.save(); g.font = font(size, w, fam); g.letterSpacing = ls + 'px'; const m = g.measureText(s).width; g.restore(); return m; }
function gdot(g, x, y, r, col, a = 1) {
  if (r <= 0.2 || a <= 0.003) return;
  const gr = g.createRadialGradient(x, y, 0, x, y, r);
  gr.addColorStop(0, rgba(col, a)); gr.addColorStop(0.22, rgba(col, a * 0.5)); gr.addColorStop(1, rgba(col, 0));
  g.fillStyle = gr; g.beginPath(); g.arc(x, y, r, 0, TAU); g.fill();
}
function core(g, x, y, r, col, a = 1) { g.fillStyle = rgba(col, a); g.beginPath(); g.arc(x, y, r, 0, TAU); g.fill(); }

function glass(g, x, y, w, h, r, col, a = 1, o = {}) {
  if (a <= 0.003) return;
  g.save(); g.globalAlpha *= a;
  if (o.glow) { g.shadowColor = rgba(col, 0.55); g.shadowBlur = o.glow * SS; }
  g.beginPath(); g.roundRect(x, y, w, h, r); g.fillStyle = o.fill || 'rgba(16,16,25,0.78)'; g.fill();
  g.shadowBlur = 0;
  const gr = g.createLinearGradient(x, y, x, y + h);
  gr.addColorStop(0, `rgba(255,255,255,${o.sheen ?? 0.07})`); gr.addColorStop(0.5, 'rgba(255,255,255,0.015)'); gr.addColorStop(1, 'rgba(255,255,255,0.03)');
  g.fillStyle = gr; g.fill();
  g.lineWidth = o.lw || 1.5; g.strokeStyle = rgba(col, o.edge ?? 0.55); g.stroke();
  g.beginPath(); g.roundRect(x + 1.5, y + 1.5, w - 3, h - 3, Math.max(0, r - 1.5)); g.strokeStyle = 'rgba(255,255,255,0.05)'; g.lineWidth = 1; g.stroke();
  g.restore();
}
function pill(g, x, y, label, col, o = {}) { // x,y = left, vertical center; returns width
  const size = o.size || 30, padX = o.pad || 22, h = o.h || size * 1.75;
  const tw = measure(g, label, size, o.w || 600, o.fam || 'Inter', o.ls || 0);
  const w = tw + padX * 2 + (o.dot ? 22 : 0);
  if ((o.a ?? 1) > 0.003) {
    g.save(); g.globalAlpha *= (o.a ?? 1);
    g.beginPath(); g.roundRect(x, y - h / 2, w, h, h / 2);
    g.fillStyle = rgba(col, o.fillA ?? 0.13); g.fill();
    g.lineWidth = 1.6; g.strokeStyle = rgba(col, o.edgeA ?? 0.75); g.stroke();
    let tx = x + padX;
    if (o.dot) { core(g, x + padX + 5, y, 5, col, 1); tx += 22; }
    txt(g, label, tx, y + size * 0.36, { size, w: o.w || 600, fam: o.fam || 'Inter', color: o.color || C.cream, ls: o.ls || 0 });
    g.restore();
  }
  return w;
}

// ------------------------------------------------------------------ icons
function icon(g, type, x, y, r, col, a = 1) {
  g.save(); g.globalAlpha *= a; g.translate(x, y);
  g.strokeStyle = col; g.fillStyle = col; g.lineWidth = Math.max(1.6, r * 0.12);
  const s = r;
  switch (type) {
    case 'server': for (let i = -1; i <= 1; i++) { g.beginPath(); g.roundRect(-s * .55, i * s * .38 - s * .15, s * 1.1, s * .3, s * .08); g.stroke(); core(g, s * .32, i * s * .38, s * .06, col); } break;
    case 'api': g.beginPath(); g.moveTo(-s * .2, -s * .45); g.lineTo(-s * .6, 0); g.lineTo(-s * .2, s * .45); g.moveTo(s * .2, -s * .45); g.lineTo(s * .6, 0); g.lineTo(s * .2, s * .45); g.stroke(); break;
    case 'router': { const p = [[-s * .45, 0], [s * .4, -s * .42], [s * .4, s * .42]]; g.beginPath(); g.moveTo(...p[1]); g.lineTo(...p[0]); g.lineTo(...p[2]); g.stroke(); p.forEach(q => core(g, q[0], q[1], s * .16, col)); } break;
    case 'source': core(g, 0, 0, s * .14, col); for (let i = 1; i <= 2; i++) { g.beginPath(); g.arc(0, 0, s * .28 * i, -0.75, 0.75); g.stroke(); g.beginPath(); g.arc(0, 0, s * .28 * i, PI - 0.75, PI + 0.75); g.stroke(); } break;
    case 'client': g.beginPath(); g.roundRect(-s * .42, -s * .42, s * .84, s * .84, s * .12); g.stroke(); g.beginPath(); g.roundRect(-s * .18, -s * .18, s * .36, s * .36, s * .05); g.fill();
      for (let i = -1; i <= 1; i += 2) for (let j = -1; j <= 1; j++) { g.beginPath(); g.moveTo(i * s * .42, j * s * .22); g.lineTo(i * s * .62, j * s * .22); g.moveTo(j * s * .22, i * s * .42); g.lineTo(j * s * .22, i * s * .62); g.stroke(); } break;
    case 'worker': { const L = [[-s * .5, [-.35, .35]], [0, [-.5, 0, .5]], [s * .5, [-.25, .25]]]; g.globalAlpha *= 0.85; for (let l = 0; l < 2; l++) for (const a1 of L[l][1]) for (const b1 of L[l + 1][1]) { g.beginPath(); g.moveTo(L[l][0], a1 * s); g.lineTo(L[l + 1][0], b1 * s); g.lineWidth = Math.max(1, s * .06); g.stroke(); } for (const [lx, ys] of L) for (const yy of ys) core(g, lx, yy * s, s * .13, col); } break;
    case 'sigma': txt(g, 'Σ', 0, s * .42, { size: s * 1.2, w: 600, color: col, align: 'center' }); break;
    case 'cpu': g.beginPath(); g.roundRect(-s * .5, -s * .5, s, s, s * .1); g.stroke(); txt(g, 'CPU', 0, s * .14, { size: s * .36, w: 600, color: col, align: 'center', fam: 'mono' });
      for (let k = -2; k <= 2; k++) { g.beginPath(); g.moveTo(k * s * .18, -s * .5); g.lineTo(k * s * .18, -s * .7); g.moveTo(k * s * .18, s * .5); g.lineTo(k * s * .18, s * .7); g.moveTo(-s * .5, k * s * .18); g.lineTo(-s * .7, k * s * .18); g.moveTo(s * .5, k * s * .18); g.lineTo(s * .7, k * s * .18); g.stroke(); } break;
    case 'gpu': g.beginPath(); g.roundRect(-s * .75, -s * .42, s * 1.5, s * .84, s * .1); g.stroke(); for (let k = 0; k < 2; k++) { g.beginPath(); g.arc(-s * .3 + k * s * .6, 0, s * .26, 0, TAU); g.stroke(); g.beginPath(); g.moveTo(-s * .3 + k * s * .6 - s * .18, 0); g.lineTo(-s * .3 + k * s * .6 + s * .18, 0); g.stroke(); } break;
    case 'soc': g.beginPath(); g.roundRect(-s * .55, -s * .55, s * 1.1, s * 1.1, s * .25); g.stroke(); g.beginPath(); g.roundRect(-s * .32, -s * .32, s * .64, s * .64, s * .12); g.globalAlpha *= .9; g.stroke(); txt(g, 'MPS', 0, s * .12, { size: s * .3, w: 600, color: col, align: 'center', fam: 'mono' }); break;
    case 'onnx': for (let k = 0; k < 3; k++) { g.beginPath(); for (let i = 0; i <= 6; i++) { const an = i / 6 * TAU + PI / 6; const rr = s * (0.62 - k * 0.2); i ? g.lineTo(Math.cos(an) * rr, Math.sin(an) * rr) : g.moveTo(Math.cos(an) * rr, Math.sin(an) * rr); } g.stroke(); } break;
  }
  g.restore();
}

function capsule(g, x, y, w, h, col, label, sub, type, a = 1, sc = 1, o = {}) {
  if (a <= 0.003 || sc <= 0.01) return;
  g.save(); g.translate(x, y); g.scale(sc, sc); g.globalAlpha *= a;
  const hot = o.hot || 0;
  g.shadowColor = rgba(col, 0.55 + 0.35 * hot); g.shadowBlur = (18 + 22 * hot) * SS;
  g.beginPath(); g.roundRect(-w / 2, -h / 2, w, h, h / 2); g.fillStyle = 'rgba(12,12,19,0.92)'; g.fill();
  g.shadowBlur = 0;
  const gr = g.createLinearGradient(0, -h / 2, 0, h / 2); gr.addColorStop(0, rgba(col, 0.30 + 0.2 * hot)); gr.addColorStop(1, rgba(col, 0.06));
  g.fillStyle = gr; g.fill();
  g.lineWidth = 2; g.strokeStyle = rgba(col, 0.95); g.stroke();
  const ir = h * 0.34, ix = -w / 2 + h * 0.5;
  g.beginPath(); g.arc(ix, 0, ir, 0, TAU); g.fillStyle = rgba(col, 0.16); g.fill(); g.lineWidth = 1.5; g.strokeStyle = rgba(col, 0.8); g.stroke();
  icon(g, type, ix, 0, ir * 0.62, col);
  const lx = ix + ir + h * 0.2;
  if (sub) {
    txt(g, label, lx, -h * 0.02, { size: h * 0.34, w: 600 });
    txt(g, sub, lx, h * 0.31, { size: h * 0.23, w: 400, color: C.mut, fam: o.subMono ? 'mono' : 'Inter' });
  } else txt(g, label, lx, h * 0.125, { size: h * 0.36, w: 600 });
  if (!o.noLed) { core(g, w / 2 - h * 0.36, 0, h * 0.075, C.green, 0.95); gdot(g, w / 2 - h * 0.36, 0, h * 0.2, C.green, 0.35 + 0.3 * hot); }
  g.restore();
}

// Nerlnet mark (vector re-drawing of NerlnetLogo.png, website/assets/nerlnet-mark.svg)
const MARK_RED = [new Path2D('M-5-5H6.8L82.1 100H74.3L18.6 21.6Q17.3 20.4 15.8 21.4Q14.4 22.6 14.4 24V105H-5Z'), new Path2D('M85.5-5H105V105H85.5Z')];
const MARK_CREAM = [new Path2D('M13.7-5H79.7V86.7Z'), new Path2D('M20.2 33.3L71 104.6H20.2Z')];
function drawMark(g, x, y, d, a = 1, glow = 0) {
  g.save(); g.globalAlpha *= a; g.translate(x - d / 2, y - d / 2); g.scale(d / 100, d / 100);
  if (glow > 0) { g.save(); g.shadowColor = rgba(C.crL, 0.9); g.shadowBlur = glow * SS; g.beginPath(); g.arc(50, 50, 50, 0, TAU); g.fillStyle = rgba(C.cr, 0.9); g.fill(); g.restore(); }
  g.beginPath(); g.arc(50, 50, 50, 0, TAU); g.fillStyle = '#000000'; g.fill(); // thin black outer ring
  g.translate(50, 50); g.scale(1 / 1.08, 1 / 1.08); g.translate(-50, -50); // ring = 8% of the mark's radius
  g.beginPath(); g.arc(50, 50, 50, 0, TAU); g.clip();
  g.fillStyle = C.cream; g.fillRect(-5, -5, 110, 110); // light separator strips, as in nerlnet_logo.png
  g.fillStyle = C.cr; MARK_RED.forEach(p => g.fill(p));
  g.fillStyle = '#000000'; MARK_CREAM.forEach(p => g.fill(p)); // black triangles
  g.restore();
}
function wordmark(g, x, y, size, a = 1, reveal = 1) { // centered
  const ls = size * 0.26;
  const w1 = measure(g, 'NERL', size, 400, 'Inter', ls), w2 = measure(g, 'NET', size, 600, 'Inter', ls);
  const x0 = x - (w1 + w2 - ls) / 2;
  const letters = [['N', 400], ['E', 400], ['R', 400], ['L', 400], ['N', 600], ['E', 600], ['T', 600]];
  let cx = x0;
  letters.forEach(([ch, w], i) => {
    const k = sat(reveal * 7 - i * 0.75);
    const col = i < 4 ? C.cream : C.crL;
    txt(g, ch, cx, y + (1 - eoc(k)) * size * 0.35, { size, w, color: col, alpha: a * k, ls });
    cx += measure(g, ch, size, w, 'Inter', ls);
  });
}

// ------------------------------------------------------------------ 3D engine
function mkCam(pos, tgt, fov = 45) {
  const f = vnorm(vsub(tgt, pos)); const r = vnorm(vcross(f, [0, 1, 0])); const u = vcross(r, f);
  return { pos, f, r, u, foc: (H / 2) / Math.tan(fov * PI / 360) };
}
function P(cam, p) {
  const d = vsub(p, cam.pos); const z = vdot(d, cam.f);
  if (z < 0.08) return null;
  const s = cam.foc / z;
  return { x: W / 2 + vdot(d, cam.r) * s, y: H / 2 - vdot(d, cam.u) * s, z, s };
}
const LIGHT = vnorm([-0.35, 0.9, 0.5]);
function box(c, s, col, o = {}) {
  const hx = s[0] / 2, hy = s[1] / 2, hz = s[2] / 2;
  const V = [[-1, -1, -1], [1, -1, -1], [1, 1, -1], [-1, 1, -1], [-1, -1, 1], [1, -1, 1], [1, 1, 1], [-1, 1, 1]].map(([a, b, d]) => [c[0] + a * hx, c[1] + b * hy, c[2] + d * hz]);
  const F = [[0, 1, 2, 3], [5, 4, 7, 6], [4, 0, 3, 7], [1, 5, 6, 2], [3, 2, 6, 7], [4, 5, 1, 0]];
  return F.map((f, fi) => {
    const pts = f.map(i => V[i]);
    const ctr = vmul(pts.reduce((a, b) => vadd(a, b), [0, 0, 0]), 0.25);
    let n = vnorm(vcross(vsub(pts[1], pts[0]), vsub(pts[2], pts[0])));
    if (vdot(n, vsub(ctr, c)) < 0) n = vmul(n, -1);
    return { pts, n, ctr, col, top: fi === 4, ...o };
  });
}
function cylX(x0, x1, cy, cz, r, seg, col) {
  const faces = [];
  for (let i = 0; i < seg; i++) {
    const a0 = i / seg * TAU, a1 = (i + 1) / seg * TAU;
    const p = (x, a) => [x, cy + Math.cos(a) * r, cz + Math.sin(a) * r];
    const pts = [p(x0, a0), p(x1, a0), p(x1, a1), p(x0, a1)];
    const am = (a0 + a1) / 2; const n = [0, Math.cos(am), Math.sin(am)];
    faces.push({ pts, n, ctr: [(x0 + x1) / 2, cy + Math.cos(am) * r, cz + Math.sin(am) * r], col });
  }
  return faces;
}
function shade(col, n, ctr, cam, o = {}) {
  const c = rgb(col);
  const diff = Math.max(0, vdot(n, LIGHT));
  const vd = vnorm(vsub(cam.pos, ctr));
  const hv = vnorm(vadd(LIGHT, vd));
  const spec = Math.pow(Math.max(0, vdot(n, hv)), o.shin || 30) * (o.spec ?? 0.5);
  const rim = Math.pow(1 - Math.max(0, vdot(n, vd)), 3) * (o.rim ?? 0.28);
  const k = 0.20 + 0.8 * diff;
  const rc = rgb(o.rimCol || C.cy);
  return [c[0] * k + 255 * spec + rc[0] * rim, c[1] * k + 255 * spec + rc[1] * rim, c[2] * k + 255 * spec + rc[2] * rim];
}
const rgbStr = (c, m = 1) => `rgb(${Math.min(255, c[0] * m) | 0},${Math.min(255, c[1] * m) | 0},${Math.min(255, c[2] * m) | 0})`;
function polyPath(g, pr) { g.beginPath(); pr.forEach((p, i) => i ? g.lineTo(p.x, p.y) : g.moveTo(p.x, p.y)); g.closePath(); }
// painter queue
function queueFaces(Qu, cam, faces, alpha = 1) {
  for (const f of faces) {
    const vd = vsub(cam.pos, f.ctr);
    if (vdot(f.n, vd) <= 0) continue;
    const pr = f.pts.map(p => P(cam, p)); if (pr.some(p => !p)) continue;
    const z = vdot(vsub(f.ctr, cam.pos), cam.f) + (f.zBias || 0);
    Qu.push({ z, fn: g => {
      g.save(); g.globalAlpha *= alpha;
      polyPath(g, pr);
      if (f.emis) { g.fillStyle = f.col; g.fill(); }
      else {
        const sc = shade(f.col, f.n, f.ctr, cam, f);
        const gr = g.createLinearGradient(pr[0].x, pr[0].y, pr[2].x, pr[2].y);
        gr.addColorStop(0, rgbStr(sc, 1.22)); gr.addColorStop(1, rgbStr(sc, 0.78));
        g.fillStyle = gr; g.fill();
      }
      if (f.emis) { g.save(); g.globalCompositeOperation = 'lighter'; g.shadowColor = f.col; g.shadowBlur = 14 * SS; g.fillStyle = rgba(f.col, 0.6); g.fill(); g.restore(); }
      else { g.lineWidth = 1; g.strokeStyle = `rgba(255,255,255,${0.05 + 0.1 * Math.max(0, vdot(f.n, LIGHT))})`; g.stroke(); }
      if (f.after) f.after(g, pr, cam);
      g.restore();
    } });
  }
}
function flushQueue(g, Qu) { Qu.sort((a, b) => b.z - a.z); for (const q of Qu) q.fn(g); }

// ------------------------------------------------------------------ assets
const IMG = {};
function loadImg(key, url) { return new Promise(res => { const im = new Image(); im.onload = () => { IMG[key] = im; res(); }; im.onerror = () => res(); im.src = url; }); }

// ------------------------------------------------------------------ background
const VIGN = mkCanvas(W, H);
(function () { const g = VIGN.getContext('2d'); const gr = g.createRadialGradient(W / 2, H * 0.48, H * 0.35, W / 2, H / 2, H * 1.05); gr.addColorStop(0, 'rgba(0,0,0,0)'); gr.addColorStop(1, 'rgba(0,0,0,0.62)'); g.fillStyle = gr; g.fillRect(0, 0, W, H); })();
const STARS = Array.from({ length: 240 }, (_, i) => ({ x: rnd(i * 3.1) * W, y: rnd(i * 7.7 + 1) * H, d: 0.15 + 0.85 * Math.pow(rnd(i * 1.9 + 2), 2), ph: rnd(i + 9) * TAU }));
function drawBg(g, t, gridA) {
  const gr = g.createLinearGradient(0, 0, 0, H); gr.addColorStop(0, '#0C0C13'); gr.addColorStop(1, C.bg0);
  g.fillStyle = gr; g.fillRect(0, 0, W, H);
  // slow nebula glows
  g.globalCompositeOperation = 'lighter';
  gdot(g, W * (0.22 + 0.04 * Math.sin(t * 0.07)), H * 0.25, 760, C.cr, 0.045);
  gdot(g, W * (0.82 + 0.03 * Math.cos(t * 0.05)), H * 0.8, 820, C.vi, 0.035);
  gdot(g, W * 0.6, H * 0.1, 600, C.cy, 0.025);
  for (const s of STARS) {
    const x = ((s.x - t * 9 * s.d) % W + W) % W, y = s.y;
    const tw = 0.55 + 0.45 * Math.sin(t * (0.8 + s.d) + s.ph);
    core(g, x, y, 0.5 + 1.1 * s.d, C.cream, (0.08 + 0.4 * s.d) * tw);
  }
  g.globalCompositeOperation = 'source-over';
  if (gridA > 0.003) { // perspective floor grid
    const hy = H * 0.64, vx = W / 2;
    g.save(); g.globalAlpha = gridA; g.lineWidth = 1;
    for (let i = -24; i <= 24; i++) { const xb = vx + i * 150; const gg = g.createLinearGradient(0, hy, 0, H); gg.addColorStop(0, 'rgba(148,163,184,0)'); gg.addColorStop(1, 'rgba(148,163,184,0.10)'); g.strokeStyle = gg; g.beginPath(); g.moveTo(vx + i * 6, hy); g.lineTo(xb, H); g.stroke(); }
    const off = frac(t * 0.25);
    for (let k = 0; k < 14; k++) { const z = 1 + k + (1 - off); const y = hy + (H - hy) * 1.6 / z; if (y > H) continue; g.strokeStyle = `rgba(148,163,184,${0.10 * sat((y - hy) / (H - hy) * 1.6)})`; g.beginPath(); g.moveTo(0, y); g.lineTo(W, y); g.stroke(); }
    g.restore();
  }
}

// ------------------------------------------------------------------ edges (2D)
function mkEdge(p0, p1, o = {}) {
  const dx = p1[0] - p0[0], dy = p1[1] - p0[1];
  let c1, c2;
  if (o.c) { c1 = [p0[0] + dx * 0.55, p0[1]]; c2 = [p1[0], p1[1] - dy * 0.6]; }
  else if (o.vertical || (Math.abs(dy) > Math.abs(dx) && !o.horizontal)) { c1 = [p0[0], p0[1] + dy * 0.5]; c2 = [p1[0], p1[1] - dy * 0.5]; }
  else { c1 = [p0[0] + dx * 0.5, p0[1]]; c2 = [p1[0] - dx * 0.5, p1[1]]; }
  if (o.bend && !o.c) { c1 = [c1[0], c1[1] + o.bend]; c2 = [c2[0], c2[1] + o.bend]; }
  const pts = []; const N = 56;
  for (let i = 0; i <= N; i++) { const t = i / N, u = 1 - t; pts.push([u * u * u * p0[0] + 3 * u * u * t * c1[0] + 3 * u * t * t * c2[0] + t * t * t * p1[0], u * u * u * p0[1] + 3 * u * u * t * c1[1] + 3 * u * t * t * c2[1] + t * t * t * p1[1]]); }
  const L = [0]; for (let i = 1; i < pts.length; i++) L.push(L[i - 1] + Math.hypot(pts[i][0] - pts[i - 1][0], pts[i][1] - pts[i - 1][1]));
  return { pts, L, len: L[L.length - 1], ...o };
}
function edgeAt(E, s) {
  s = sat(s) * E.len; let i = 1; while (i < E.L.length - 1 && E.L[i] < s) i++;
  const k = (s - E.L[i - 1]) / ((E.L[i] - E.L[i - 1]) || 1);
  return [lerp(E.pts[i - 1][0], E.pts[i][0], k), lerp(E.pts[i - 1][1], E.pts[i][1], k)];
}
function edgePath(g, E, s0, s1) {
  const a = sat(s0) * E.len, b = sat(s1) * E.len; if (b <= a) return false;
  g.beginPath(); const p0 = edgeAt(E, s0); g.moveTo(p0[0], p0[1]);
  for (let i = 1; i < E.pts.length; i++) if (E.L[i] > a && E.L[i] < b) g.lineTo(E.pts[i][0], E.pts[i][1]);
  const p1 = edgeAt(E, s1); g.lineTo(p1[0], p1[1]); return true;
}
function drawEdge(g, E, prog, style, a = 1, t = 0) {
  if (prog <= 0 || a <= 0.003) return;
  g.save(); g.globalAlpha *= a;
  const st = {
    data: { col: C.cy, lw: 2.4, glow: 0.22 },
    ctrl: { col: C.crL, lw: 2, glow: 0.18, dash: [10, 9] },
    conn: { col: C.slate, lw: 2, glow: 0.06 },
    res: { col: C.cream, lw: 1.6, glow: 0.08 },
    fed: { col: C.viL, lw: 2.4, glow: 0.2, dash: [2, 9] },
    api: { col: C.viL, lw: 2.2, glow: 0.15 },
  }[style];
  if (st.dash) { g.setLineDash(st.dash); g.lineDashOffset = -t * 40; }
  if (edgePath(g, E, 0, prog)) {
    g.strokeStyle = rgba(st.col, st.glow); g.lineWidth = st.lw * 4; g.stroke();
    g.strokeStyle = rgba(st.col, 0.9); g.lineWidth = st.lw; g.stroke();
  }
  // drawing head
  if (prog < 1) { const p = edgeAt(E, prog); g.globalCompositeOperation = 'lighter'; gdot(g, p[0], p[1], 16, st.col, 0.9); }
  g.restore();
}
function flowDots(g, E, t, n, speed, col, a = 1, o = {}) {
  if (a <= 0.003) return;
  g.save(); g.globalCompositeOperation = 'lighter';
  for (let i = 0; i < n; i++) {
    let s = frac(t * speed / (E.len / 300) + i / n + (o.ph || 0)); if (o.reverse) s = 1 - s;
    const fade = sstep(s / 0.08) * sstep((1 - s) / 0.08);
    for (let k = 0; k < 5; k++) { const sk = o.reverse ? s + k * 0.012 : s - k * 0.012; if (sk < 0 || sk > 1) continue; const p = edgeAt(E, sk); core(g, p[0], p[1], (o.r || 4) * (1 - k * 0.16), col, a * fade * (1 - k * 0.2) * 0.9); }
    const p = edgeAt(E, s); gdot(g, p[0], p[1], (o.r || 4) * 5, col, a * fade * 0.55);
  }
  g.restore();
}

// ------------------------------------------------------------------ lower third
function lowerThird(g, num, label, lt, a, b) {
  const k = env(lt, a, b, 0.45, 0.35); if (k <= 0) return;
  const slide = (1 - eoc(ramp(lt, a, a + 0.6))) * -40;
  g.save(); g.globalAlpha *= k; g.translate(slide, 0);
  const x = 110, y = 968;
  { const gb = g.createRadialGradient(x + 300, y - 20, 20, x + 300, y - 20, 620); gb.addColorStop(0, 'rgba(5,5,8,0.72)'); gb.addColorStop(1, 'rgba(5,5,8,0)'); g.fillStyle = gb; g.fillRect(x + 300 - 620, y - 20 - 620, 1240, 1240); }
  g.fillStyle = rgba(C.crL, 0.95); g.fillRect(x, y - 78, 54 * eoc(ramp(lt, a, a + 0.5)), 3);
  txt(g, num, x, y - 2, { size: 28, w: 400, fam: 'mono', color: C.crL, ls: 2 });
  txt(g, label, x + 66, y, { size: 46, w: 600 });
  g.restore();
}

// ================================================================== SCENE: LOGO
function drawLogo(g, lt) {
  const cx = W / 2, cy = 420, R = 150;
  const out = ramp(lt, 3.85, 4.85), outE = eio(out);
  g.save(); g.translate(cx, cy); g.scale(1 + 0.35 * outE, 1 + 0.35 * outE); g.translate(-cx, -cy);
  g.globalAlpha *= 1 - out;
  // converging dust
  g.globalCompositeOperation = 'lighter';
  for (let i = 0; i < 140; i++) {
    const t0 = rnd(i * 2.3) * 0.7, k = eio(ramp(lt, t0, t0 + 1.3));
    const ang = rnd(i * 5.1) * TAU + (1 - k) * 1.4, r0 = 500 + rnd(i * 3.3) * 700, r1 = R + 6 + rnd(i) * 10;
    const r = lerp(r0, r1, k); const x = cx + Math.cos(ang) * r, y = cy + Math.sin(ang) * r * 0.98;
    const col = i % 3 === 0 ? C.cy : C.crL;
    core(g, x, y, 1.6, col, (1 - ramp(lt, 1.4, 2.2)) * sat(lt * 2) * 0.9);
    gdot(g, x, y, 12, col, (1 - ramp(lt, 1.4, 2.2)) * 0.3 * sat(lt * 2));
  }
  // ring
  const rk = eoc(ramp(lt, 0.5, 1.7));
  g.lineWidth = 2.5; g.strokeStyle = rgba(C.crL, 0.9);
  g.beginPath(); g.arc(cx, cy, R + 14, -PI / 2, -PI / 2 + TAU * rk); g.stroke();
  g.lineWidth = 1.2; g.strokeStyle = rgba(C.cy, 0.55);
  g.beginPath(); g.arc(cx, cy, R + 30, PI / 2 + lt * 0.4, PI / 2 + lt * 0.4 + TAU * 0.7 * rk); g.stroke();
  g.beginPath(); g.arc(cx, cy, R + 44, lt * -0.3, lt * -0.3 + TAU * 0.25 * rk); g.strokeStyle = rgba(C.vi, 0.6); g.stroke();
  gdot(g, cx, cy, R * 3.0, C.cr, 0.15 * rk + 0.07 * beatPulse(lt));
  g.globalCompositeOperation = 'source-over';
  // mark
  const mk = ramp(lt, 0.9, 2.0);
  if (mk > 0) {
    g.save(); g.filter = mk < 1 ? `blur(${(1 - eoc(mk)) * 14 * SS}px)` : 'none';
    const d = R * 2 * (0.88 + 0.12 * eoc(mk));
    drawMark(g, cx, cy, d, eoc(mk), 40 + 30 * beatPulse(lt));
    g.restore();
  }
  // wordmark + tagline
  wordmark(g, cx, cy + R + 150, 96, 1, ramp(lt, 1.7, 2.7));
  const tk = eoc(ramp(lt, 2.5, 3.3));
  txt(g, 'Distributed machine learning on the edge', cx, cy + R + 236 + (1 - tk) * 16, { size: 46, w: 400, color: C.mut, align: 'center', alpha: tk, ls: 0.5 });
  g.restore();
}

// ================================================================== SCENE: HERO (3D)
// world layout
const SENSOR = [-7, 0, 0];
const LENS_X = SENSOR[0] + 1.42;
const CHIP = [9.2, -0.25, 0];
const DIE_Y = CHIP[1] + 0.18 + 0.12;
const PORT_X = CHIP[0] - 2.1 - 0.42;
const TUBE_R = 0.3;
const TUBE_CTRL = [[LENS_X + 0.05, 0, 0], [LENS_X + 1.2, 0.05, 0.1], [-3.6, 0.9, 1.6], [-1.2, 1.9, -0.6], [1.3, 0.5, -2.6], [3.7, -0.7, -1.2], [5.4, -0.25, 0.5], [PORT_X - 0.6, -0.1, 0], [PORT_X - 0.01, -0.1, 0]];
const TUBE = (function () {
  const c = TUBE_CTRL, pts = [];
  const cr = (p0, p1, p2, p3, t) => { const t2 = t * t, t3 = t2 * t; return [0, 1, 2].map(i => 0.5 * ((2 * p1[i]) + (-p0[i] + p2[i]) * t + (2 * p0[i] - 5 * p1[i] + 4 * p2[i] - p3[i]) * t2 + (-p0[i] + 3 * p1[i] - 3 * p2[i] + p3[i]) * t3)); };
  for (let i = 0; i < c.length - 1; i++) {
    const p0 = c[Math.max(0, i - 1)], p1 = c[i], p2 = c[i + 1], p3 = c[Math.min(c.length - 1, i + 2)];
    for (let k = 0; k < 40; k++) pts.push(cr(p0, p1, p2, p3, k / 40));
  }
  pts.push(c[c.length - 1]);
  const L = [0]; for (let i = 1; i < pts.length; i++) L.push(L[i - 1] + vlen(vsub(pts[i], pts[i - 1])));
  // resample uniformly by arc length
  const N = 360, len = L[L.length - 1], out = [];
  let j = 1;
  for (let i = 0; i <= N; i++) { const s = i / N * len; while (j < L.length - 1 && L[j] < s) j++; const k = (s - L[j - 1]) / (L[j] - L[j - 1] || 1); out.push(vlerp(pts[j - 1], pts[j], k)); }
  const tan = out.map((p, i) => vnorm(vsub(out[Math.min(N, i + 1)], out[Math.max(0, i - 1)])));
  return { pts: out, tan, N, len };
})();
function tubeAt(s) { s = sat(s) * TUBE.N; const i = Math.min(TUBE.N - 1, Math.floor(s)); const k = s - i; return { p: vlerp(TUBE.pts[i], TUBE.pts[i + 1], k), t: vnorm(vlerp(TUBE.tan[i], TUBE.tan[i + 1], k)) }; }

// brain-chip pattern (die coordinates a,b in [-1,1])
const BRAIN = (function () {
  const rng = mulberry(20261223);
  const MID = 0.03, RY = 0.9;
  const rxAt = b => 0.84 * (1 + 0.06 * b + 0.07 * Math.exp(-Math.pow((b - 0.25) / 0.3, 2)));
  const wobAt = (th, s) => 1 + 0.03 * Math.sin(th * 5 + s * 0.8) + 0.018 * Math.sin(th * 9 + 1.3) + 0.01 * Math.sin(th * 17);
  function inside(a, b, shrink = 0.93) {
    const s = a < 0 ? -1 : 1, x = Math.abs(a); if (x < MID + 0.02) return false;
    const dx = (x - MID) / rxAt(b), dy = (b + 0.02) / RY, th = Math.atan2(dy, dx), w = wobAt(th, s) * shrink;
    return dx * dx + dy * dy < w * w;
  }
  const outline = [];
  for (const s of [-1, 1]) {
    const pts = [];
    for (let i = 0; i <= 120; i++) { const th = -PI / 2 + i / 120 * PI; const by = RY * wobAt(th, s) * Math.sin(th) * 0.985 - 0.02; pts.push([s * (MID + rxAt(by) * wobAt(th, s) * Math.cos(th) * 0.985), by]); }
    // midline with rounded corners
    const top = pts[pts.length - 1], bot = pts[0];
    pts.push([s * MID, top[1] - 0.04]); pts.push([s * MID, bot[1] + 0.04]); pts.push(bot);
    outline.push(pts);
  }
  const sulci = [];
  const pushRun = r => { if (r.length > 5) sulci.push(r); };
  for (const s of [-1, 1]) for (let j = 0; j < 13; j++) { // lateral meandering sulci
    const b0 = -0.8 + j * 0.13 + (s > 0 ? 0.03 : 0); let run = [];
    for (let a = MID + 0.03; a <= 1.0; a += 0.007) {
      const b = b0 + 0.045 * Math.sin(a * 30 + j * 1.9 + s) + 0.012 * Math.sin(a * 53 + j) + 0.18 * (a - 0.06) * (b0 + 0.1);
      if (inside(s * a, b, 0.9)) run.push([s * a, b]); else { pushRun(run); run = []; }
    }
    pushRun(run);
  }
  for (let n = 0; n < 46; n++) { // short squiggles (gyri)
    const s = n % 2 ? 1 : -1; let a = MID + 0.08 + rng() * 0.75, b = -0.8 + rng() * 1.6; if (!inside(s * a, b, 0.88)) continue;
    let h = rng() * TAU; const r = [];
    for (let k = 0; k < 26; k++) { h += (rng() - 0.5) * 0.9; a += Math.cos(h) * 0.013; b += Math.sin(h) * 0.013; if (!inside(s * a, b, 0.9)) break; r.push([s * a, b]); }
    pushRun(r);
  }
  const G = 0.046, occ = new Set(), dirs = [[1, 0], [1, 1], [0, 1], [-1, 1], [-1, 0], [-1, -1], [0, -1], [1, -1]];
  const traces = [];
  for (let n = 0; n < 500 && traces.length < 46; n++) {
    let i = Math.round((rng() * 2 - 1) * 20), j = Math.round((rng() * 2 - 1) * 19);
    if (!inside(i * G, j * G, 0.88) || occ.has(i + ',' + j)) continue;
    let d = Math.floor(rng() * 4) * 2; const pts = [[i * G, j * G]]; const cells = [i + ',' + j];
    const len = 5 + Math.floor(rng() * 12);
    for (let k = 0; k < len; k++) {
      if (k > 1 && rng() < 0.28) d = (d + (rng() < 0.5 ? 1 : 7)) % 8;
      const ni = i + dirs[d][0], nj = j + dirs[d][1], key = ni + ',' + nj;
      if (!inside(ni * G, nj * G, 0.88) || occ.has(key) || cells.includes(key)) break;
      i = ni; j = nj; cells.push(key); pts.push([i * G, j * G]);
    }
    if (pts.length < 4) continue;
    cells.forEach(c => occ.add(c));
    const L = [0]; for (let k = 1; k < pts.length; k++) L.push(L[k - 1] + Math.hypot(pts[k][0] - pts[k - 1][0], pts[k][1] - pts[k - 1][1]));
    traces.push({ pts, L, len: L[L.length - 1], seed: traces.length });
  }
  return { outline, sulci, traces };
})();
const DIE_SC = 1.42;
const die3 = (a, b) => [CHIP[0] + a * DIE_SC, DIE_Y + 0.004, CHIP[2] + b * DIE_SC];
function traceAt(tr, d) { d = clamp(d, 0, tr.len); let i = 1; while (i < tr.L.length - 1 && tr.L[i] < d) i++; const k = (d - tr.L[i - 1]) / ((tr.L[i] - tr.L[i - 1]) || 1); return [lerp(tr.pts[i - 1][0], tr.pts[i][0], k), lerp(tr.pts[i - 1][1], tr.pts[i][1], k)]; }

// static meshes
const SENSOR_FACES = [
  ...box(SENSOR, [1.6, 1.1, 1.2], '#2A2C3A', { spec: 0.3 }),
  ...box([SENSOR[0] + 0.86, 0, 0], [0.12, 1.0, 1.1], '#2A2B38', { spec: 0.6 }),
  ...box([SENSOR[0] - 0.1, 0.62, 0], [0.9, 0.14, 0.7], '#262734'),
  ...box([SENSOR[0], -0.78, 0], [0.42, 0.46, 0.42], '#22232E'),
  ...box([SENSOR[0], -1.05, 0], [1.5, 0.1, 1.1], '#1A1B24'),
  ...box([SENSOR[0] - 0.05, -0.36, 0.605], [1.3, 0.045, 0.012], C.crL, { emis: true, zBias: -0.01 }),
  ...box([SENSOR[0] + 0.86, -0.36, 0.555], [0.122, 0.045, 0.012], C.crL, { emis: true, zBias: -0.01 }),
  ...cylX(SENSOR[0] + 0.92, LENS_X, 0, 0, 0.4, 32, '#262834').map(f => ({ ...f, spec: 0.22, shin: 14 })),
];
SENSOR_FACES.slice(0, 6).forEach(f => { if (f.n[2] > 0.9) f.after = (g, pr, cam) => {
  g.save(); g.lineWidth = 1.4;
  for (let i = 0; i < 6; i++) { const y = 0.3 - i * 0.075; const a = P(cam, [SENSOR[0] - 0.62, y, 0.602]), b = P(cam, [SENSOR[0] + 0.1, y, 0.602]); if (!a || !b) continue; g.strokeStyle = 'rgba(0,0,0,0.55)'; g.beginPath(); g.moveTo(a.x, a.y); g.lineTo(b.x, b.y); g.stroke(); g.strokeStyle = 'rgba(255,255,255,0.07)'; g.beginPath(); g.moveTo(a.x, a.y + 1.5); g.lineTo(b.x, b.y + 1.5); g.stroke(); }
  g.restore(); }; });
const CHIP_FACES = (function () {
  const f = [];
  f.push(...box(CHIP, [4.2, 0.36, 4.2], '#16171F', { spec: 0.25 }));
  const die = box([CHIP[0], CHIP[1] + 0.18 + 0.06, CHIP[2]], [3.1, 0.12, 3.1], '#0C0D13', { spec: 0.9, shin: 60 });
  die.forEach(d => { if (d.top) d.isDieTop = true; });
  f.push(...die);
  // pins (gull wing)
  const n = 13, pitch = 4.2 / (n + 1);
  for (let i = 1; i <= n; i++) {
    const o = -2.1 + i * pitch;
    for (const side of ['+z', '-z', '+x', '-x']) {
      if (side === '-x' && Math.abs(o) < 0.75) continue;
      const out = side[0] === '+' ? 1 : -1;
      if (side[1] === 'z') { f.push(...box([CHIP[0] + o, CHIP[1] - 0.06, CHIP[2] + out * 2.27], [0.12, 0.05, 0.34], '#5E6372', { spec: 0.55, shin: 24, rim: 0.1 })); f.push(...box([CHIP[0] + o, CHIP[1] - 0.2, CHIP[2] + out * 2.42], [0.12, 0.3, 0.05], '#5E6372', { spec: 0.55, shin: 24, rim: 0.1 })); }
      else { f.push(...box([CHIP[0] + out * 2.27, CHIP[1] - 0.06, CHIP[2] + o], [0.34, 0.05, 0.12], '#5E6372', { spec: 0.55, shin: 24, rim: 0.1 })); f.push(...box([CHIP[0] + out * 2.42, CHIP[1] - 0.2, CHIP[2] + o], [0.05, 0.3, 0.12], '#5E6372', { spec: 0.55, shin: 24, rim: 0.1 })); }
    }
  }
  f.push(...box([PORT_X + 0.21, -0.1, 0], [0.42, 0.62, 0.9], '#252633', { spec: 0.6 }));
  return f;
})();
// network nodes revealed on pull-back
const NET = (function () {
  const rng = mulberry(777), nodes = [];
  for (let i = 0; i < 15; i++) {
    const ang = i / 15 * TAU + rng() * 0.3 + 0.2, r = 7.5 + rng() * 9;
    const p = [CHIP[0] + Math.cos(ang) * r * 1.25, -0.25, CHIP[2] + Math.sin(ang) * r];
    if (Math.abs(p[2]) < 2.5 && p[0] < CHIP[0]) continue; // keep the tube corridor free
    nodes.push({ p, type: rng() < 0.62 ? 'chip' : 'sensor', ph: rng() });
  }
  const edges = [];
  nodes.forEach((n, i) => {
    const d = nodes.map((m, j) => [j, vlen(vsub(m.p, n.p))]).filter(x => x[0] !== i).sort((a, b) => a[1] - b[1]);
    for (let k = 0; k < 2; k++) { const j = d[k][0]; if (!edges.some(e => (e[0] === i && e[1] === j) || (e[0] === j && e[1] === i))) edges.push([i, j]); }
  });
  const toChip = nodes.map((n, i) => [i, vlen(vsub(n.p, CHIP))]).sort((a, b) => a[1] - b[1]).slice(0, 5).map(x => x[0]);
  const faces = nodes.map(n => n.type === 'chip' ? box(n.p, [1.7, 0.26, 1.7], '#17181F', { spec: 0.4 }) : box(vadd(n.p, [0, 0.12, 0]), [0.8, 0.6, 0.6], '#1C1D27', { spec: 0.4 }));
  return { nodes, edges, toChip, faces };
})();
const DUST = Array.from({ length: 90 }, (_, i) => [lerp(-14, 22, rnd(i * 1.3)), lerp(-1, 5, rnd(i * 2.9)), lerp(-9, 8, rnd(i * 4.1))]);

// hero timing (local u = t - T.hero)
const HU = { formA: 0.25, formB: 2.0, travA: 2.13, travB: 6.4, outA: 8.53, pullA: 10.67, end: 12.8 };
function packetSn(u) { // arc fraction along the tube: gentle launch and arrival, faster mid-flight
  const k = ramp(u, HU.travA, HU.travB);
  return k - 0.7 * Math.sin(TAU * k) / TAU;
}
const FORM_PT = [LENS_X + 0.62, 0, 0];
function heroCam(u) {
  const cams = [];
  // A: sensor portrait
  const ua = clamp(u, -1, 3);
  const camA = { pos: [SENSOR[0] + 2.4 + 0.35 * ua, 1.05 + 0.08 * ua, 4.7 - 0.25 * ua], tgt: [SENSOR[0] + 1.1 + 0.25 * ua, 0.0, 0] };
  // B: follow the packet
  const s = packetSn(clamp(u, HU.travA - 0.6, HU.travB + 0.4));
  const pk = tubeAt(clamp(s, 0, 1)).p, pkb = tubeAt(clamp(s - 0.05, 0, 1)).p;
  const orb = 0.28 * Math.sin((u - HU.travA) * 0.55);
  const off = vrot([0, 1.7, 4.4], [0, 1, 0], orb);
  const camB = { pos: vadd(vlerp(pkb, pk, 0.4), off), tgt: vadd(pk, [0.9, -0.1, 0]) };
  // C: chip close-up
  const uc = clamp(u, 5.5, 9) - 6.0;
  const camC = { pos: [CHIP[0] - 3.4 + 0.25 * uc, 3.7 + 0.15 * uc, 4.6], tgt: [CHIP[0] - 0.3, -0.1, 0.1] };
  // D: orbit for outputs
  const ud = clamp(u, 8, HU.pullA) - 8.53;
  const th = -0.42 + 0.11 * ud;
  const camD = { pos: [CHIP[0] + Math.sin(th) * 7.4, 6.4, CHIP[2] + Math.cos(th) * 7.4], tgt: [CHIP[0], -0.35, CHIP[2]] };
  let cam = camA;
  const mix = (A, B, k) => ({ pos: vlerp(A.pos, B.pos, k), tgt: vlerp(A.tgt, B.tgt, k) });
  cam = mix(camA, camB, eio(ramp(u, 1.75, 2.7)));
  cam = mix(cam, camC, eio(ramp(u, 5.55, 6.7)));
  cam = mix(cam, camD, eio(ramp(u, 8.1, 9.0)));
  // E: pull back
  const ke = eio(ramp(u, HU.pullA - 0.1, HU.end));
  if (ke > 0) cam = { pos: vlerp(cam.pos, [CHIP[0] - 1.5, 27, 19], ke), tgt: vlerp(cam.tgt, [CHIP[0] - 1.2, -0.5, 0], ke) };
  // subtle handheld drift
  cam.pos = vadd(cam.pos, [noise1(u * 0.6) * 0.06, noise1(u * 0.5 + 9) * 0.05, 0]);
  return mkCam(cam.pos, cam.tgt, 42);
}
function drawPacket(g, cam, c, h, ang, a, glow = 1) {
  const pc = P(cam, c); if (!pc || a <= 0.003) return;
  const ax = vnorm([1, 1, 0.3]);
  const V = [[-1, -1, -1], [1, -1, -1], [1, 1, -1], [-1, 1, -1], [-1, -1, 1], [1, -1, 1], [1, 1, 1], [-1, 1, 1]].map(v => vadd(c, vrot(vmul(v, h), ax, ang)));
  const F = [[0, 1, 2, 3], [5, 4, 7, 6], [4, 0, 3, 7], [1, 5, 6, 2], [3, 2, 6, 7], [4, 5, 1, 0]];
  g.save(); g.globalCompositeOperation = 'lighter'; g.globalAlpha *= a;
  gdot(g, pc.x, pc.y, h * 5.5 * pc.s * glow, C.cy, 0.42);
  gdot(g, pc.x, pc.y, h * 9 * pc.s * glow, C.vi, 0.12);
  const faces = F.map(f => { const pts = f.map(i => V[i]); const ctr = vmul(pts.reduce((x, y) => vadd(x, y), [0, 0, 0]), 0.25); const n = vnorm(vsub(ctr, c)); return { pts, ctr, n, z: vdot(vsub(ctr, cam.pos), cam.f) }; }).sort((x, y) => y.z - x.z);
  const vdir = f => vdot(f.n, vnorm(vsub(cam.pos, f.ctr)));
  for (const f of faces) if (vdir(f) < 0) { const pr = f.pts.map(p => P(cam, p)); if (pr.some(p => !p)) continue; polyPath(g, pr); g.fillStyle = rgba(C.cy, 0.07); g.fill(); g.lineWidth = 1.2; g.strokeStyle = rgba(C.cy, 0.35); g.stroke(); }
  // inner tensor lattice
  for (let i = -1; i <= 1; i++) for (let j = -1; j <= 1; j++) for (let k = -1; k <= 1; k++) {
    const p = P(cam, vadd(c, vrot([i * h * 0.55, j * h * 0.55, k * h * 0.55], ax, ang))); if (!p) continue;
    const col = (i + j + k) % 2 === 0 ? C.cream : C.cy;
    core(g, p.x, p.y, Math.max(1.2, h * 0.07 * p.s), col, 0.9); gdot(g, p.x, p.y, h * 0.3 * p.s, C.cy, 0.35);
  }
  for (const f of faces) if (vdir(f) >= 0) {
    const pr = f.pts.map(p => P(cam, p)); if (pr.some(p => !p)) continue;
    const lit = Math.max(0, vdot(f.n, LIGHT));
    polyPath(g, pr); g.fillStyle = rgba(C.cy, 0.06 + 0.12 * lit); g.fill();
    g.lineWidth = 1.8; g.strokeStyle = rgba(C.cream, 0.75 + 0.25 * lit); g.stroke();
  }
  const gl = P(cam, V[3]); if (gl) gdot(g, gl.x, gl.y, h * 1.4 * pc.s, '#FFFFFF', 0.6);
  g.restore();
}
function drawTube(g, cam, u, focusZ, alpha) {
  const N = TUBE.N, pr = TUBE.pts.map(p => P(cam, p));
  const CH = 12, per = N / CH;
  const items = [];
  for (let c = 0; c < CH; c++) {
    const i0 = Math.round(c * per), i1 = Math.round((c + 1) * per);
    const mid = pr[Math.round((i0 + i1) / 2)]; if (!mid) continue;
    items.push({ z: mid.z, i0, i1 });
  }
  const out = [];
  for (const it of items) out.push({ z: it.z, fn: gg => {
    const { i0, i1 } = it;
    const blur = clamp(Math.abs(it.z - focusZ) * 0.55 - 0.6, 0, 7);
    gg.save(); gg.globalAlpha *= alpha;
    if (blur > 0.4) gg.filter = `blur(${blur * SS}px)`;
    const L = [], R = [], S = [];
    for (let i = i0; i <= i1; i++) {
      const p = pr[i]; if (!p) continue;
      const a = pr[Math.max(0, i - 1)] || p, b = pr[Math.min(N, i + 1)] || p;
      let tx = b.x - a.x, ty = b.y - a.y; const tl = Math.hypot(tx, ty) || 1; tx /= tl; ty /= tl;
      const r = TUBE_R * p.s; L.push([p.x - ty * r, p.y + tx * r]); R.push([p.x + ty * r, p.y - tx * r]); S.push([p.x - ty * r * 0.5 + tx * 0, p.y + tx * r * 0.5 - r * 0.25]);
    }
    if (L.length > 1) {
      gg.beginPath(); L.forEach((q, i) => i ? gg.lineTo(q[0], q[1]) : gg.moveTo(q[0], q[1])); for (let i = R.length - 1; i >= 0; i--) gg.lineTo(R[i][0], R[i][1]); gg.closePath();
      gg.fillStyle = 'rgba(34,211,238,0.055)'; gg.fill();
      gg.globalCompositeOperation = 'lighter';
      for (const [arr, w, al] of [[L, 7, 0.10], [R, 7, 0.10], [L, 1.8, 0.75], [R, 1.8, 0.55]]) { gg.beginPath(); arr.forEach((q, i) => i ? gg.lineTo(q[0], q[1]) : gg.moveTo(q[0], q[1])); gg.lineWidth = w; gg.strokeStyle = rgba(C.cy, al); gg.stroke(); }
      gg.beginPath(); S.forEach((q, i) => i ? gg.lineTo(q[0], q[1]) : gg.moveTo(q[0], q[1])); gg.lineWidth = 2.2; gg.strokeStyle = 'rgba(255,255,255,0.22)'; gg.stroke();
      gg.globalCompositeOperation = 'source-over';
    }
    // ribs
    gg.globalCompositeOperation = 'lighter';
    for (let i = i0; i < i1; i += 6) {
      const c = TUBE.pts[i], tn = TUBE.tan[i]; const ax1 = vnorm(vcross(tn, [0, 1, 0.001])), ax2 = vcross(tn, ax1);
      const ring = []; let ok = true;
      for (let k = 0; k <= 20; k++) { const an = k / 20 * TAU; const p = P(cam, vadd(c, vadd(vmul(ax1, Math.cos(an) * TUBE_R), vmul(ax2, Math.sin(an) * TUBE_R)))); if (!p) { ok = false; break; } ring.push(p); }
      if (!ok) continue;
      // energy band travelling along the tube
      const sNorm = i / N, band = Math.exp(-Math.pow(frac(sNorm * 3 - u * 0.9) - 0.5, 2) * 60);
      const rs = sat(TUBE_R * (ring[0].s) / 14); polyPath(gg, ring); gg.lineWidth = 1 + band * 1.5; gg.strokeStyle = rgba(C.cy, (0.12 + 0.45 * band) * (0.25 + 0.75 * rs)); gg.stroke();
    }
    // inner data stream
    for (let k = 0; k < 6; k++) {
      const sn = frac(k / 6 + u * 0.18 + (it.i0 * 0.013)); const idx = Math.floor(i0 + sn * (i1 - i0)); const p = pr[idx]; if (!p) continue;
      core(gg, p.x, p.y, clamp(0.012 * p.s, 0.8, 2.2), C.cream, 0.55); gdot(gg, p.x, p.y, clamp(0.06 * p.s, 3, 9), C.cy, 0.28);
    }
    gg.restore();
  } });
  return out;
}
function drawFloor3D(g, cam, a) {
  if (a <= 0.003) return;
  g.save(); g.lineWidth = 1;
  const Y = -1.15, step = 1.5;
  for (let dir = 0; dir < 2; dir++) for (let i = -16; i <= 22; i++) {
    const fixed = i * step;
    let prev = null;
    for (let j = -16; j <= 22; j++) {
      const v = j * step; const p3 = dir ? [fixed, Y, v] : [v, Y, fixed];
      const p = P(cam, p3);
      if (p && prev) { const fog = Math.exp(-p.z / 22) * a; if (fog > 0.004) { g.strokeStyle = `rgba(148,163,184,${0.13 * fog})`; g.beginPath(); g.moveTo(prev.x, prev.y); g.lineTo(p.x, p.y); g.stroke(); } }
      prev = p;
    }
  }
  g.restore();
}
function drawSensorExtras(g, cam, u, Qu) {
  // lens glass + emitter rings
  const lp = P(cam, [LENS_X + 0.001, 0, 0]); if (!lp) return;
  const ring = []; for (let k = 0; k <= 32; k++) { const an = k / 32 * TAU; const p = P(cam, [LENS_X + 0.002, Math.cos(an) * 0.4, Math.sin(an) * 0.4]); if (p) ring.push(p); }
  const vis = vdot([1, 0, 0], vsub(cam.pos, [LENS_X, 0, 0])) > 0;
  Qu.push({ z: lp.z - 0.05, fn: gg => {
    if (vis && ring.length > 30) {
      polyPath(gg, ring);
      const rr = 0.4 * lp.s; const gr = gg.createRadialGradient(lp.x - rr * 0.2, lp.y - rr * 0.25, rr * 0.05, lp.x, lp.y, rr * 1.1);
      gr.addColorStop(0, '#BFF6FF'); gr.addColorStop(0.18, '#22D3EE'); gr.addColorStop(0.5, '#0B3B4A'); gr.addColorStop(1, '#05080C');
      gg.fillStyle = gr; gg.fill(); gg.lineWidth = 2; gg.strokeStyle = 'rgba(200,220,235,0.45)'; gg.stroke();
      gg.save(); gg.globalCompositeOperation = 'lighter'; gg.lineWidth = 3; gg.strokeStyle = rgba(C.crL, 0.55); gg.stroke(); gg.restore();
      // inner iris ring
      const iris = []; for (let k = 0; k <= 32; k++) { const an = k / 32 * TAU; const p = P(cam, [LENS_X + 0.003, Math.cos(an) * 0.2, Math.sin(an) * 0.2]); if (p) iris.push(p); }
      if (iris.length > 30) { polyPath(gg, iris); gg.lineWidth = 1.4; gg.strokeStyle = 'rgba(255,255,255,0.35)'; gg.stroke(); }
    }
    gg.save(); gg.globalCompositeOperation = 'lighter';
    const pulse = 0.5 + 0.5 * beatPulse(u + T.hero, 4);
    gdot(gg, lp.x, lp.y, 0.9 * lp.s, C.cy, 0.35 + 0.35 * pulse);
    // emitter rings every half beat
    for (let k = 0; k < 4; k++) {
      const ph = frac((u + T.hero - B0) / (BEAT) - k / 4 * 0 + k * 0.25);
      const rad = 0.42 + ph * 1.1, xo = LENS_X + 0.05 + ph * 0.5;
      const rp = []; for (let m = 0; m <= 36; m++) { const an = m / 36 * TAU; const p = P(cam, [xo, Math.cos(an) * rad, Math.sin(an) * rad]); if (p) rp.push(p); }
      if (rp.length > 34) { polyPath(gg, rp); gg.lineWidth = 2; gg.strokeStyle = rgba(C.cy, 0.45 * (1 - ph) * (1 - ramp(u, HU.travB, HU.travB + 1)) * 0.9); gg.stroke(); }
    }
    // status LED
    const led = P(cam, [SENSOR[0] + 0.5, 0.36, 0.61]); if (led) { core(gg, led.x, led.y, Math.max(1.5, 0.03 * led.s), C.crL, 1); gdot(gg, led.x, led.y, 0.18 * led.s, C.crL, 0.5 + 0.4 * beatPulse(u + T.hero)); }
    gg.restore();
  } });
}
function chipPattern(g, cam, u, act) {
  const proj = pts => pts.map(([a, b]) => P(cam, die3(a, b)));
  const line = (pp, w, col, al) => { if (pp.some(p => !p)) return; g.beginPath(); pp.forEach((p, i) => i ? g.lineTo(p.x, p.y) : g.moveTo(p.x, p.y)); g.lineWidth = w; g.strokeStyle = rgba(col, al); g.stroke(); };
  const bp = beatPulse(u + T.hero, 5);
  g.save(); g.globalCompositeOperation = 'lighter';
  // traces
  BRAIN.traces.forEach(tr => { const pp = proj(tr.pts); line(pp, 1.1, C.cy, 0.14 + 0.2 * act); const e = pp[pp.length - 1], s0 = pp[0]; if (e) { g.lineWidth = 1.2; g.strokeStyle = rgba(C.cy, 0.4 + 0.3 * act); g.beginPath(); g.arc(e.x, e.y, Math.max(1.5, 0.016 * e.s), 0, TAU); g.stroke(); } if (s0) core(g, s0.x, s0.y, Math.max(1.2, 0.011 * s0.s), C.cy, 0.5 + 0.4 * act); });
  // sulci
  BRAIN.sulci.forEach(r => { const pp = proj(r); line(pp, 4, C.cr, 0.10 + 0.12 * act); line(pp, 1.7, C.crL, 0.32 + 0.45 * act + 0.15 * bp * act); });
  // outline + fissure
  BRAIN.outline.forEach(o => { const pp = proj(o); line(pp, 6, C.crL, 0.10 + 0.2 * act); line(pp, 2.2, C.crL, 0.6 + 0.4 * act); });
  
  // die frame
  const fr = proj([[-1.03, -1.03], [1.03, -1.03], [1.03, 1.03], [-1.03, 1.03], [-1.03, -1.03]]); line(fr, 1.2, C.cream, 0.18);
  g.restore();
}
function chipActivity(g, cam, u, act, fadeAll) {
  if (act <= 0.003) return;
  g.save(); g.globalCompositeOperation = 'lighter';
  const ua = u - HU.travB;
  BRAIN.traces.forEach((tr, i) => {
    const ta = 0.25 + rnd(i * 3.7) * 1.1;
    if (ua < ta) return;
    const local = ua - ta;
    // binary digits flowing along the trace
    const nd = Math.min(8, Math.floor(tr.len / 0.07));
    g.font = font(10, 400, 'mono'); g.textAlign = 'center'; g.textBaseline = 'middle';
    for (let k = 0; k < nd; k++) {
      const d = (local * 0.42 + k * 0.07) % (tr.len + 0.25) - 0.1;
      if (d < 0 || d > tr.len) continue;
      const [a, b] = traceAt(tr, d); const p = P(cam, die3(a, b)); if (!p) continue;
      const bit = rnd(i * 91 + k * 7 + Math.floor((u + k * 0.13) * 6)) > 0.5 ? '1' : '0';
      const sz = clamp(0.11 * p.s, 6, 40);
      const al = sstep(d / 0.08) * sstep((tr.len - d) / 0.08) * act * fadeAll;
      g.font = font(sz, 400, 'mono');
      g.fillStyle = rgba(i % 3 === 0 ? C.crL : C.cy, 0.95 * al); g.fillText(bit, p.x, p.y - sz * 0.25);
    }
    // neural pulses
    const spd = 0.6 + rnd(i * 5.3) * 0.7;
    const pd = frac(local * spd / Math.max(tr.len, 0.3) + rnd(i)) * tr.len;
    const [a, b] = traceAt(tr, pd); const p = P(cam, die3(a, b));
    if (p) { const col = i % 4 === 0 ? C.viL : i % 2 ? C.cy : C.crL; gdot(g, p.x, p.y, 0.09 * p.s, col, 0.85 * act * fadeAll); core(g, p.x, p.y, Math.max(1.2, 0.012 * p.s), '#FFFFFF', 0.9 * act * fadeAll); }
  });
  g.restore();
}
function drawShards(g, cam, u) {
  const ua = u - HU.travB; if (ua < -0.05 || ua > 1.6) return;
  const start = vadd(tubeAt(1).p, [0.12, 0, 0]);
  g.save(); g.globalCompositeOperation = 'lighter';
  // impact flash
  const ps = P(cam, start); if (ps) gdot(g, ps.x, ps.y, 1.8 * ps.s * (1 - sat(ua / 0.5)), C.cream, 0.8 * (1 - sat(ua / 0.45)) * sat(ua / 0.04 + 1));
  for (let i = 0; i < 44; i++) {
    const tr = BRAIN.traces[(i * 7) % BRAIN.traces.length];
    const tgt = die3(tr.pts[0][0], tr.pts[0][1]);
    const t0 = rnd(i * 2.1) * 0.18, dur = 0.5 + rnd(i * 3.9) * 0.35;
    const k = ramp(ua, t0, t0 + dur); if (k <= 0) continue;
    const ke = eio(k);
    if (k < 1) {
      const ctrl = vadd(vlerp(start, tgt, 0.45), [0, 0.7 + rnd(i * 5.5) * 1.0, (rnd(i * 8.8) - 0.5) * 1.2]);
      const q = (t) => vadd(vadd(vmul(start, (1 - t) * (1 - t)), vmul(ctrl, 2 * t * (1 - t))), vmul(tgt, t * t));
      const pos = q(ke); const p = P(cam, pos); if (!p) continue;
      const rot = ua * 8 + i; const sz = 0.07 * p.s * (1 - 0.4 * ke);
      if (i % 2 === 0) { const fs = clamp(0.2 * p.s * (1 - 0.35 * ke), 8, 64); g.font = font(fs, 400, 'mono'); g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillStyle = rgba(i % 4 === 0 ? C.cream : C.cy, 0.95); g.fillText(rnd(i * 13 + Math.floor(ua * 10)) > 0.5 ? '1' : '0', p.x, p.y); gdot(g, p.x, p.y, fs * 0.9, C.cy, 0.35); continue; }
      g.beginPath(); for (let v = 0; v < 3; v++) { const an = rot + v * TAU / 3 + (v === 1 ? 0.4 : 0); const x = p.x + Math.cos(an) * sz, y = p.y + Math.sin(an) * sz * 0.8; v ? g.lineTo(x, y) : g.moveTo(x, y); } g.closePath();
      g.fillStyle = rgba(C.cy, 0.5); g.fill(); g.lineWidth = 1.2; g.strokeStyle = rgba(C.cream, 0.9); g.stroke();
      gdot(g, p.x, p.y, sz * 3, C.cy, 0.5);
      // trail
      for (let s = 1; s <= 5; s++) { const pp = P(cam, q(Math.max(0, ke - s * 0.035))); if (pp) core(g, pp.x, pp.y, Math.max(0.8, sz * 0.3 * (1 - s / 6)), C.cy, 0.5 * (1 - s / 6)); }
    } else {
      // landing ring on the die
      const lk = ramp(ua, t0 + dur, t0 + dur + 0.25); if (lk >= 1) continue;
      const rp = []; for (let m = 0; m <= 20; m++) { const an = m / 20 * TAU; const p = P(cam, die3(tr.pts[0][0] + Math.cos(an) * 0.03 * (1 + lk * 1.5), tr.pts[0][1] + Math.sin(an) * 0.03 * (1 + lk * 1.5))); if (p) rp.push(p); }
      if (rp.length > 18) { polyPath(g, rp); g.lineWidth = 1.2; g.strokeStyle = rgba(C.cy, 0.45 * (1 - lk)); g.stroke(); }
    }
  }
  g.restore();
}
function drawNet(g, cam, u, a, Qu) {
  if (a <= 0.003) return;
  NET.faces.forEach((f, i) => queueFaces(Qu, cam, f.map(x => ({ ...x, after: x.top ? (gg, pr) => { gg.save(); gg.globalCompositeOperation = 'lighter'; polyPath(gg, pr); const col = NET.nodes[i].type === 'chip' ? C.crL : C.cy; gg.lineWidth = 1.6; gg.strokeStyle = rgba(col, 0.75); gg.stroke(); const c = pr.reduce((s, p) => [s[0] + p.x / 4, s[1] + p.y / 4], [0, 0]); gdot(gg, c[0], c[1], 0.9 * pr[0].s, col, 0.35 + 0.25 * beatPulse(u + T.hero + NET.nodes[i].ph * 0.5)); gg.restore(); } : null })), a));
  const arc = (A, B, n = 18) => { const out = []; for (let k = 0; k <= n; k++) { const t = k / n; const p = vlerp(A, B, t); p[1] += Math.sin(t * PI) * vlen(vsub(B, A)) * 0.12; out.push(p); } return out; };
  const draw = (A, B, col, ph) => {
    const pts = arc(vadd(A, [0, 0.2, 0]), vadd(B, [0, 0.2, 0])).map(p => P(cam, p)); if (pts.some(p => !p)) return;
    Qu.push({ z: 1e3, fn: gg => {
      gg.save(); gg.globalAlpha *= a; gg.globalCompositeOperation = 'lighter';
      gg.beginPath(); pts.forEach((p, i) => i ? gg.lineTo(p.x, p.y) : gg.moveTo(p.x, p.y)); gg.lineWidth = 4; gg.strokeStyle = rgba(col, 0.1); gg.stroke(); gg.lineWidth = 1.5; gg.strokeStyle = rgba(col, 0.6); gg.stroke();
      const s = frac(u * 0.45 + ph) * (pts.length - 1); const i0 = Math.floor(s), p = pts[i0], q = pts[Math.min(pts.length - 1, i0 + 1)], k = s - i0;
      const x = lerp(p.x, q.x, k), y = lerp(p.y, q.y, k); gdot(gg, x, y, 14, col, 0.8); core(gg, x, y, 2.2, '#FFFFFF', 0.9);
      gg.restore();
    } });
  };
  NET.edges.forEach(([i, j], k) => draw(NET.nodes[i].p, NET.nodes[j].p, k % 3 === 0 ? C.viL : C.cy, rnd(k)));
  NET.toChip.forEach((i, k) => draw(NET.nodes[i].p, CHIP, C.cy, rnd(k + 50)));
}
function heroHud(g, cam, u) {
  const k = env(u, HU.outA, HU.pullA + 0.35, 0.3, 0.55); if (k <= 0) return;
  const pc = P(cam, [CHIP[0], DIE_Y + 0.1, CHIP[2]]); if (!pc) return;
  const cards = [
    { x: 150, y: 150, w: 470, h: 280, col: C.crL, title: 'CLASS PROBABILITIES', kind: 'probs', at: 0.0 },
    { x: 150, y: 500, w: 470, h: 230, col: C.cy, title: 'TEXT TOKENS', kind: 'tokens', at: 0.27 },
    { x: 1300, y: 150, w: 470, h: 280, col: C.am, title: 'FEATURE MAPS', kind: 'maps', at: 0.53 },
    { x: 1300, y: 500, w: 470, h: 230, col: C.viL, title: 'SIGNAL · CLUSTERS', kind: 'signal', at: 0.8 },
  ];
  const lu = u - HU.outA;
  for (const cd of cards) {
    const ck = eoc(ramp(lu, cd.at, cd.at + 0.5)) * k; if (ck <= 0.003) continue;
    const ax = cd.x < W / 2 ? cd.x + cd.w : cd.x, ay = cd.y + cd.h / 2;
    // beam from chip
    g.save(); g.globalCompositeOperation = 'lighter';
    const bk = eoc(ramp(lu, cd.at - 0.1, cd.at + 0.35));
    const mx = lerp(pc.x, ax, 0.5);
    g.beginPath(); g.moveTo(pc.x, pc.y); g.bezierCurveTo(mx, pc.y, mx, ay, lerp(pc.x, ax, bk), lerp(pc.y, ay, bk));
    g.lineWidth = 1.6; g.strokeStyle = rgba(cd.col, 0.55 * k); g.stroke(); g.lineWidth = 6; g.strokeStyle = rgba(cd.col, 0.08 * k); g.stroke();
    const dp = frac(lu * 0.9 + cd.at); const bx = (1 - dp) ** 3 * pc.x + 3 * (1 - dp) ** 2 * dp * mx + 3 * (1 - dp) * dp * dp * mx + dp ** 3 * ax, by = (1 - dp) ** 3 * pc.y + 3 * (1 - dp) ** 2 * dp * pc.y + 3 * (1 - dp) * dp * dp * ay + dp ** 3 * ay;
    gdot(g, bx, by, 14, cd.col, 0.8 * k * bk);
    core(g, ax, ay, 4, cd.col, k);
    g.restore();
    g.save(); g.globalAlpha *= ck; g.translate(cd.x + cd.w / 2, cd.y + cd.h / 2); g.scale(0.92 + 0.08 * ck, 0.92 + 0.08 * ck); g.translate(-cd.w / 2, -cd.h / 2);
    glass(g, 0, 0, cd.w, cd.h, 18, cd.col, 1, { glow: 14, fill: 'rgba(12,12,19,0.93)' });
    // corner brackets
    g.strokeStyle = rgba(cd.col, 0.95); g.lineWidth = 2.5;
    [[0, 0, 1, 1], [cd.w, 0, -1, 1], [0, cd.h, 1, -1], [cd.w, cd.h, -1, -1]].forEach(([x, y, sx, sy]) => { g.beginPath(); g.moveTo(x + sx * 4, y + sy * 26); g.lineTo(x + sx * 4, y + sy * 4); g.lineTo(x + sx * 26, y + sy * 4); g.stroke(); });
    txt(g, cd.title, 26, 46, { size: 22, w: 400, fam: 'mono', color: cd.col, ls: 3 });
    const ik = ramp(lu, cd.at + 0.2, cd.at + 1.4);
    if (cd.kind === 'probs') {
      const labels = ['person', 'vehicle', 'animal', 'other'], vals = [0.81, 0.11, 0.05, 0.03];
      labels.forEach((l, i) => {
        const y = 92 + i * 46, v = vals[i] * eoc(ramp(ik, i * 0.08, 0.7 + i * 0.08));
        txt(g, l, 26, y + 10, { size: 26, w: 400, color: C.cream });
        g.fillStyle = 'rgba(255,255,255,0.07)'; g.beginPath(); g.roundRect(150, y - 8, 220, 16, 8); g.fill();
        g.fillStyle = i === 0 ? C.crL : rgba(C.cream, 0.55); g.beginPath(); g.roundRect(150, y - 8, Math.max(16, 220 * v), 16, 8); g.fill();
        txt(g, v.toFixed(2), 444, y + 10, { size: 26, w: 400, fam: 'mono', color: i === 0 ? C.cream : C.mut, align: 'right' });
      });
    } else if (cd.kind === 'tokens') {
      const toks = ['person', 'walking', 'zone-B', 'normal'];
      let x = 26, y = 110;
      toks.forEach((tk, i) => { const a1 = eoc(ramp(ik, i * 0.18, i * 0.18 + 0.3)); if (x > 330) { x = 26; y += 64; } const w = pill(g, x, y + (1 - a1) * 10, tk, C.cy, { size: 26, a: a1, fam: 'mono', w: 400, pad: 16 }); x += w + 12; });
      const cur = Math.floor(lu * 3) % 2 === 0; if (cur) { g.fillStyle = rgba(C.cy, 0.9); g.fillRect(26, 196, 14, 3); }
    } else if (cd.kind === 'maps') {
      for (let ti = 0; ti < 3; ti++) for (let tj = 0; tj < 2; tj++) {
        const tx = 26 + ti * 145, ty = 70 + tj * 102, n = 8, cs = 128 / n;
        const tk = eoc(ramp(ik, (ti + tj * 3) * 0.07, (ti + tj * 3) * 0.07 + 0.35));
        for (let i = 0; i < n; i++) for (let j = 0; j < n; j++) {
          const v = sat(0.5 + 0.5 * Math.sin(i * (0.6 + ti * 0.3) + lu * 1.6 + tj) * Math.cos(j * (0.5 + tj * 0.4) - lu * 1.1 + ti) + 0.25 * noise1(i * 3.1 + j * 7.7 + ti * 13 + tj * 29));
          const c = v < 0.5 ? mixHex('#14060B', C.cr, v * 2) : mixHex(C.cr, '#FFD27A', (v - 0.5) * 2);
          g.fillStyle = `rgba(${c[0]},${c[1]},${c[2]},${tk})`; g.fillRect(tx + i * cs, ty + j * (92 / n), cs - 1.2, 92 / n - 1.2);
        }
      }
    } else if (cd.kind === 'signal') {
      g.save(); g.beginPath(); g.rect(20, 60, 230, 150); g.clip();
      g.beginPath(); for (let i = 0; i <= 120; i++) { const x = 24 + i * 1.9, y = 135 + 38 * Math.sin(i * 0.19 + lu * 5) * Math.exp(-Math.pow((i - 60 - 20 * Math.sin(lu)) / 38, 2)) + 6 * noise1(i * 0.7 + lu * 9); i ? g.lineTo(x, y) : g.moveTo(x, y); }
      g.lineWidth = 2.2; g.strokeStyle = C.viL; g.globalAlpha *= sat(ik * 2); g.stroke(); g.restore();
      const cl = [[330, 105, C.crL], [405, 160, C.cy], [350, 180, C.viL]];
      for (let i = 0; i < 36; i++) { const c = cl[i % 3]; const a1 = eoc(ramp(ik, i * 0.015, i * 0.015 + 0.3)); const x = c[0] + (rnd(i * 4.4) - 0.5) * 70 + Math.sin(lu + i) * 2, y = c[1] + (rnd(i * 6.6) - 0.5) * 45; core(g, x, y, 4, c[2], 0.9 * a1); }
    }
    g.restore();
  }
  txt(g, 'ILLUSTRATIVE OUTPUT', 150, 778, { size: 20, w: 400, fam: 'mono', color: C.mut, ls: 3, alpha: k });
}
function heroWorld(g, u, cam, opts = {}) {
  const Qu = [];
  const fadeChip = 1;
  drawFloor3D(g, cam, 1);
  // dust
  g.save(); g.globalCompositeOperation = 'lighter';
  for (let i = 0; i < DUST.length; i++) { const d = DUST[i]; const p = P(cam, [d[0] + Math.sin(u * 0.3 + i) * 0.2, d[1] + Math.sin(u * 0.4 + i * 1.7) * 0.15, d[2]]); if (!p) continue; const r = clamp(0.035 * p.s, 0.6, 5); core(g, p.x, p.y, r, C.cream, 0.25 * Math.exp(-p.z / 30)); }
  g.restore();
  // meshes
  queueFaces(Qu, cam, SENSOR_FACES);
  const act = sat(0.2 + 0.8 * ramp(u, HU.travB - 0.2, HU.travB + 0.9)) * (0.85 + 0.15 * beatPulse(u + T.hero));
  queueFaces(Qu, cam, CHIP_FACES.map(f => f.isDieTop ? { ...f, after: (gg) => chipPattern(gg, cam, u, act) } : f));
  drawSensorExtras(g, cam, u, Qu);
  const pk = tubeAt(sat(packetSn(u))).p; const pkp = P(cam, pk);
  const focusZ = pkp && u < HU.travB ? pkp.z : (P(cam, CHIP) || { z: 10 }).z;
  drawTube(g, cam, u, focusZ, 1).forEach(it => Qu.push(it));
  drawNet(g, cam, u, ramp(u, HU.pullA - 0.1, HU.pullA + 1.3), Qu);
  // port glow
  const pp = P(cam, [PORT_X - 0.02, -0.1, 0]);
  if (pp) Qu.push({ z: pp.z - 0.4, fn: gg => { gg.save(); gg.globalCompositeOperation = 'lighter';
    { const rg = []; for (let k = 0; k <= 24; k++) { const an = k / 24 * TAU; const q = P(cam, [PORT_X - 0.005, -0.1 + Math.cos(an) * (TUBE_R + 0.04), Math.sin(an) * (TUBE_R + 0.04)]); if (q) rg.push(q); } if (rg.length > 22) { polyPath(gg, rg); gg.lineWidth = 2.2; gg.strokeStyle = rgba(C.cy, 0.75); gg.stroke(); } } gdot(gg, pp.x, pp.y, 0.9 * pp.s, C.cy, 0.35 + 0.4 * sat(1 - Math.abs(u - HU.travB) * 2)); gg.restore(); } });
  // packet (+ formation)
  if (u < HU.travB + 0.02) {
    const formK = ramp(u, HU.formA + 0.9, HU.formB);
    const inTube = u >= HU.travA;
    const c = inTube ? pk : FORM_PT;
    const pz = (P(cam, c) || { z: 0 }).z;
    Qu.push({ z: pz - 0.3, fn: gg => {
      const ang = u * 1.4;
      // trail
      if (inTube) {
        gg.save(); gg.globalCompositeOperation = 'lighter';
        for (let k = 1; k <= 16; k++) { const tp = P(cam, tubeAt(sat(packetSn(u - k * 0.022))).p); if (!tp) continue; gdot(gg, tp.x, tp.y, 0.22 * tp.s * (1 - k / 18), C.cy, 0.35 * (1 - k / 17)); }
        gg.restore();
      }
      drawPacket(gg, cam, c, 0.24, ang, eoc(formK), 1 + 0.25 * beatPulse(u + T.hero));
    } });
    // converging particles
    if (u < HU.formB + 0.3) Qu.push({ z: pz - 0.2, fn: gg => {
      gg.save(); gg.globalCompositeOperation = 'lighter';
      for (let i = 0; i < 64; i++) {
        const t0 = HU.formA + rnd(i * 1.7) * 0.8, k = ramp(u, t0, t0 + 0.95); if (k <= 0) continue;
        const dir = vnorm([rnd(i * 2.2) * 2 - 1, rnd(i * 3.3) * 2 - 1, rnd(i * 4.4) * 2 - 1]);
        const start = vadd(FORM_PT, vmul(vrot(dir, [0, 1, 0], 0), 1.4 + rnd(i * 5.5) * 1.6));
        const tgt = vadd(FORM_PT, [(rnd(i * 6.1) - 0.5) * 0.4, (rnd(i * 7.1) - 0.5) * 0.4, (rnd(i * 8.1) - 0.5) * 0.4]);
        const pos = k2 => vrot(vsub(vlerp(start, tgt, eio(k2)), FORM_PT), [0, 1, 0], (1 - eio(k2)) * 1.8);
        const al = sat(k * 4) * (1 - ramp(u, HU.formB - 0.2, HU.formB + 0.3));
        for (let s = 0; s < 6; s++) { const p = P(cam, vadd(FORM_PT, pos(Math.max(0, k - s * 0.03)))); if (!p) continue; core(gg, p.x, p.y, Math.max(0.8, 0.02 * p.s * (1 - s / 7)), i % 4 ? C.cy : C.cream, al * (1 - s / 7)); }
        const p = P(cam, vadd(FORM_PT, pos(k))); if (p) gdot(gg, p.x, p.y, 0.12 * p.s, C.cy, al * 0.5);
      }
      gg.restore();
    } });
  }
  flushQueue(g, Qu);
  // chip activity on top (lighter)
  const fadeAll = 1 - ramp(u, HU.pullA + 0.6, HU.end);
  chipActivity(g, cam, u, ramp(u, HU.travB, HU.travB + 0.5), fadeAll);
  drawShards(g, cam, u);
}
function drawHero(g, lt) {
  const u = lt;
  const subs = !MB ? 1 : (u > HU.travB - 0.1 && u < HU.travB + 1.3) ? 3 : (u > HU.pullA && u < HU.end) ? 3 : (u > HU.travA && u < HU.travB) ? 2 : 1;
  if (subs === 1) heroWorld(g, u, heroCam(u));
  else {
    // sub-frame accumulation (180° shutter): exact premultiplied average via additive compositing
    AX.setTransform(1, 0, 0, 1, 0, 0); AX.clearRect(0, 0, W * SS, H * SS);
    for (let i = 0; i < subs; i++) {
      const us = u + ((i + 0.5) / subs - 0.5) * (0.5 / 60);
      begin(SX); heroWorld(SX, us, heroCam(us));
      AX.globalCompositeOperation = 'lighter'; AX.globalAlpha = 1 / subs; AX.drawImage(SUB, 0, 0);
    }
    AX.globalAlpha = 1; AX.globalCompositeOperation = 'source-over';
    g.save(); g.setTransform(1, 0, 0, 1, 0, 0); g.drawImage(ACC, 0, 0); g.restore();
  }
  const cam = heroCam(u);
  heroHud(g, cam, u);
  lowerThird(g, '01', 'Sensor → Source', u, 0.35, 2.3);
  lowerThird(g, '02', 'NerlTensor batch · FP16 on the wire', u, 2.55, 5.8);
  lowerThird(g, '03', 'Worker · libtorch / ONNX Runtime', u, 6.2, 8.45);
  lowerThird(g, '04', 'Numbers · text · patterns', u, 8.7, 10.55);
  lowerThird(g, '05', 'One worker among many', u, 10.85, 12.75);
}

// ================================================================== SCENE: GRAPH
const GR = (function () {
  const dev = [
    { x: 1150, y: 190, w: 690, h: 136, label: 'DEVICE 1' },
    { x: 80, y: 410, w: 400, h: 500, label: 'DEVICE 2' },
    { x: 600, y: 520, w: 380, h: 290, label: 'DEVICE 3' },
    { x: 1100, y: 395, w: 740, h: 160, label: 'DEVICE 4' },
    { x: 1100, y: 575, w: 740, h: 160, label: 'DEVICE 5' },
    { x: 1100, y: 755, w: 740, h: 160, label: 'DEVICE 6' },
  ];
  const N = {
    main: { x: 1340, y: 262, w: 300, h: 70, col: C.crL, label: 'mainServer', sub: 'orchestrates', type: 'server', dev: 0 },
    api: { x: 1665, y: 262, w: 300, h: 70, col: C.viL, label: 'apiServer', sub: 'Python API', type: 'api', dev: 0 },
    s1: { x: 280, y: 520, w: 300, h: 68, col: C.cy, label: 'source s1', sub: 'camera', type: 'source', dev: 1 },
    s2: { x: 280, y: 660, w: 300, h: 68, col: C.cy, label: 'source s2', sub: 'robot', type: 'source', dev: 1 },
    s3: { x: 280, y: 800, w: 300, h: 68, col: C.cy, label: 'source s3', sub: 'dataset', type: 'source', dev: 1 },
    r1: { x: 790, y: 600, w: 280, h: 68, col: C.slate, label: 'router r1', type: 'router', dev: 2 },
    r2: { x: 790, y: 730, w: 280, h: 68, col: C.slate, label: 'router r2', type: 'router', dev: 2 },
    c1: { x: 1290, y: 475, w: 270, h: 68, col: C.blue, label: 'client c1', type: 'client', dev: 3 },
    c2: { x: 1290, y: 655, w: 270, h: 68, col: C.blue, label: 'client c2', type: 'client', dev: 4 },
    c3: { x: 1290, y: 835, w: 270, h: 68, col: C.blue, label: 'client c3', type: 'client', dev: 5 },
  };
  const wk = [['w1', 'c1', 441], ['w2', 'c1', 509], ['w3', 'c2', 621], ['w4', 'c2', 689], ['w5', 'c3', 801], ['w6', 'c3', 869]];
  wk.forEach(([id, c, y], i) => { N[id] = { x: 1680, y, w: 230, h: 54, col: C.am, label: 'worker ' + id, type: 'worker', dev: N[c].dev, sub: null }; });
  const R = n => [N[n].x + N[n].w / 2, N[n].y], Lp = n => [N[n].x - N[n].w / 2, N[n].y];
  const E = [];
  const add = (a, b, style, o = {}) => E.push({ a, b, style, e: mkEdge(o.p0 || R(a), o.p1 || Lp(b), o), ...o });
  add('s1', 'r1', 'data'); add('s2', 'r1', 'data'); add('s3', 'r2', 'data');
  add('r1', 'c1', 'data'); add('r1', 'c2', 'data'); add('r2', 'c2', 'data', { bend: 10 }); add('r2', 'c3', 'data');
  wk.forEach(([id, c]) => add(c, id, 'data', { short: true }));
  add('main', 'dev3', 'ctrl', { p0: [N.main.x - 150, N.main.y + 12], p1: [dev[2].x + dev[2].w / 2 + 60, dev[2].y], horizontal: true, vertical: false, c: 1 });
  add('main', 'dev2', 'ctrl', { p0: [N.main.x - 150, N.main.y - 12], p1: [dev[1].x + dev[1].w / 2 + 40, dev[1].y], horizontal: true, vertical: false, c: 2 });
  add('main', 'api', 'api', { p0: R('main'), p1: Lp('api') });
  add('r1', 'r2', 'conn', { p0: [N.r1.x - 100, N.r1.y + 34], p1: [N.r2.x - 100, N.r2.y - 34], vertical: true });
  return { dev, N, E };
})();
function drawGraph(g, lt, t) {
  const zk = eio(ramp(lt, 0.05, 1.7));
  const AN = [GR.N.w3.x, GR.N.w3.y];
  const rip = (x, y) => 0.02 + Math.hypot(x - AN[0], y - AN[1]) / 1500 * 1.25; // reveal ripples outward from the worker
  const anchor = [GR.N.w3.x, GR.N.w3.y];
  const z = lerp(3.2, 1, zk); const c = [lerp(W / 2, anchor[0], zk), lerp(H / 2, anchor[1], zk)];
  // title
  const tk = eoc(ramp(lt, 1.15, 1.8));
  txt(g, 'One cluster. Real devices.', 110, 128 + (1 - tk) * 20, { size: 68, w: 600, alpha: tk });
  txt(g, 'Every entity is an HTTP server · data streams source → router → client → worker', 112, 182 + (1 - tk) * 20, { size: 30, w: 400, color: C.mut, alpha: ramp(lt, 1.4, 2.0) });
  g.save(); g.translate(c[0], c[1]); g.scale(z, z); g.translate(-anchor[0], -anchor[1]);
  // device containers
  GR.dev.forEach((d, i) => {
    const st = rip(d.x + d.w / 2, d.y + d.h / 2) * 0.8; const k = eoc(ramp(lt, st, st + 0.5)); if (k <= 0) return;
    g.save(); g.globalAlpha *= k; g.translate(d.x + d.w / 2, d.y + d.h / 2); g.scale(0.96 + 0.04 * k, 0.96 + 0.04 * k); g.translate(-d.w / 2, -d.h / 2);
    glass(g, 0, 0, d.w, d.h, 22, C.slate, 1, { edge: 0.35, fill: 'rgba(18,18,28,0.55)', sheen: 0.05 });
    txt(g, d.label, 22, 32, { size: 18, w: 400, fam: 'mono', color: C.slate, ls: 3, alpha: 0.9 });
    core(g, d.w - 24, 25, 4, C.green, 0.9);
    g.restore();
  });
  // edges
  GR.E.forEach((E, i) => {
    const m = E.e.pts[Math.floor(E.e.pts.length / 2)];
    const st = rip(m[0], m[1]) + 0.25;
    const prog = eio(ramp(lt, st, st + 0.55));
    drawEdge(g, E.e, prog, E.style, 1, lt);
  });
  // flows
  const fk = ramp(lt, 1.6, 2.3);
  GR.E.forEach((E, i) => {
    if (E.style === 'data') flowDots(g, E.e, lt, E.short ? 2 : 3, 0.55, C.cy, fk, { ph: rnd(i) });
    if (E.style === 'data' && !E.short && E.b[0] === 'c') flowDots(g, E.e, lt, 1, 0.4, C.cream, fk * 0.8, { reverse: true, ph: rnd(i + 3), r: 3 });
    if (E.style === 'ctrl') { const ph = frac((t - B0) / BEAT); const p = edgeAt(E.e, eoc(ph)); g.save(); g.globalCompositeOperation = 'lighter'; gdot(g, p[0], p[1], 22, C.crL, fk * (1 - ph)); core(g, p[0], p[1], 3.5, '#FFFFFF', fk * (1 - ph)); g.restore(); }
    if (E.style === 'ctrl') flowDots(g, E.e, lt, 1, 0.35, C.cream, fk * 0.7, { reverse: true, ph: 0.5 + rnd(i), r: 3 });
  });
  // nodes
  Object.entries(GR.N).forEach(([id, n], i) => {
    const st = id === 'w3' ? -1 : rip(n.x, n.y) + 0.05; const k = ramp(lt, st, st + 0.45); if (k <= 0) return;
    const hot = id[0] === 'w' ? 0.5 * beatPulse(t + rnd(i) * 0.1, 4) * fk : 0;
    capsule(g, n.x, n.y, n.w, n.h, n.col, n.label, n.sub, n.type, sat(k * 1.6), eob(k), { hot });
  });
  g.restore();
  // legend
  const lk = ramp(lt, 2.4, 3.0);
  const items = [['control', C.crL, [10, 9]], ['data batches', C.cy, null], ['results', C.cream, null], ['router links', C.slate, null]];
  let x = 112;
  items.forEach(([l, col, dash]) => { g.save(); g.globalAlpha *= lk; g.strokeStyle = col; g.lineWidth = 3; if (dash) g.setLineDash(dash); g.beginPath(); g.moveTo(x, 1000); g.lineTo(x + 46, 1000); g.stroke(); g.restore(); txt(g, l, x + 60, 1010, { size: 28, w: 400, color: C.mut, alpha: lk }); x += 60 + measure(g, l, 28, 400) + 50; });
}

// ================================================================== SCENE: FEDERATED
const FED = (function () {
  const server = { x: 600, y: 330 };
  const clients = [0, 1, 2, 3].map(i => ({ x: 120 + i * 265, y: 610, w: 235, h: 270 }));
  const edges = clients.map(c => mkEdge([c.x + c.w / 2, c.y], [server.x + (c.x + c.w / 2 - server.x) * 0.25, server.y + 44], { vertical: true }));
  const hist = [[0.9, 0.3, 0.1, 0.05, 0.1], [0.1, 0.85, 0.5, 0.05, 0.05], [0.05, 0.1, 0.3, 0.95, 0.2], [0.2, 0.05, 0.1, 0.3, 0.9]];
  const chips = [['FedAvg', C.viL], ['FedAvgM', C.viL], ['FedProx', C.viL], ['FedAdam · Yogi · Adagrad', C.viL], ['Median', C.am], ['Trimmed mean', C.am], ['Krum', C.am], ['Differential privacy', C.crL], ['INT8 · top-k compression', C.cy], ['Hierarchical', C.cream], ['Gossip', C.cream], ['Fusion', C.cream], ['Non-IID partitioning', C.cy]];
  return { server, clients, edges, hist, chips };
})();
const CLASS_COLS = [C.crL, C.cy, C.am, C.viL, C.green];
function drawFed(g, lt, t) {
  const tk = eoc(ramp(lt, 0.1, 0.8));
  txt(g, 'Federated learning, built in', 110, 128 + (1 - tk) * 20, { size: 68, w: 600, alpha: tk });
  txt(g, 'Clients train on their own data · the server aggregates · the global model returns', 112, 182 + (1 - tk) * 20, { size: 30, w: 400, color: C.mut, alpha: ramp(lt, 0.3, 1.0) });
  const R0 = 2 * BEAT, RP = 4 * BEAT; // rounds start on beat 50, one bar each
  const rIdx = Math.floor((lt - R0) / RP), ph = lt - R0 - rIdx * RP;
  const active = lt >= R0;
  const train = active ? ramp(ph, 0, 0.95) : 0, up = active ? ramp(ph, 0.95, 1.45) : 0, agg = active ? ramp(ph, 1.45, 1.75) : 0, down = active ? ramp(ph, 1.75, 2.1) : 0;
  const strategies = ['fedavg', 'fedadam', 'krum', 'fedprox'];
  // edges
  FED.edges.forEach((E, i) => {
    const k = eio(ramp(lt, 0.45 + i * 0.08, 1.0 + i * 0.08));
    drawEdge(g, E, k, 'fed', 0.75, lt * 0.3);
    if (active && up > 0 && up < 1) { g.save(); g.globalCompositeOperation = 'lighter'; for (let d = 0; d < 4; d++) { const s = sat(eio(up) - d * 0.06); const p = edgeAt(E, s); gdot(g, p[0], p[1], 20, C.viL, 0.8 * (1 - d * 0.2)); core(g, p[0], p[1], 3.5, '#FFFFFF', 0.9 - d * 0.2); } g.restore(); }
    if (active && down > 0 && down < 1) { g.save(); g.globalCompositeOperation = 'lighter'; const s = 1 - eio(down); const p = edgeAt(E, s); gdot(g, p[0], p[1], 26, C.crL, 0.9); core(g, p[0], p[1], 5, C.cream, 1); g.restore(); }
  });
  // server
  const sk = eob(ramp(lt, 0.25, 0.8));
  const S = FED.server;
  g.save(); g.globalCompositeOperation = 'lighter';
  const pulse = active ? Math.sin(agg * PI) : 0;
  gdot(g, S.x, S.y, 220 + 80 * pulse, C.vi, 0.22 + 0.3 * pulse);
  g.strokeStyle = rgba(C.viL, 0.5 * sk); g.lineWidth = 1.5;
  g.beginPath(); g.arc(S.x, S.y, 120 + 30 * pulse, lt * 0.8, lt * 0.8 + TAU * 0.6); g.stroke();
  g.beginPath(); g.arc(S.x, S.y, 140 + 30 * pulse, -lt * 0.6, -lt * 0.6 + TAU * 0.3); g.strokeStyle = rgba(C.crL, 0.45 * sk); g.stroke();
  g.restore();
  capsule(g, S.x, S.y, 390, 88, C.viL, 'Aggregator', 'server worker', 'sigma', sat(sk * 1.5), sk, { hot: pulse });
  if (active) {
    const st = strategies[rIdx % strategies.length];
    pill(g, S.x + 240, S.y - 22, 'strategy: ' + st, C.viL, { size: 26, fam: 'mono', w: 400, pad: 18, a: sat(lt - R0 + 0.5) });
    txt(g, `round ${rIdx + 1}`, S.x + 262, S.y + 48, { size: 28, w: 400, fam: 'mono', color: C.mut, alpha: sat(ph * 3) });
  }
  // clients
  FED.clients.forEach((c, i) => {
    const k = eoc(ramp(lt, 0.3 + i * 0.1, 0.9 + i * 0.1)); if (k <= 0) return;
    g.save(); g.globalAlpha *= k; g.translate(0, (1 - k) * 30);
    const flash = active ? Math.sin(sat(down * 1.4 - 0.3) * PI) * (down > 0 ? 1 : 0) : 0;
    glass(g, c.x, c.y, c.w, c.h, 20, flash > 0.05 ? C.crL : C.blue, 1, { glow: 12 + 20 * flash, edge: 0.55 + 0.4 * flash });
    txt(g, `client ${i + 1}`, c.x + 22, c.y + 44, { size: 30, w: 600 });
    // training ring
    const rx = c.x + c.w - 36, ry = c.y + 34;
    g.strokeStyle = 'rgba(255,255,255,0.1)'; g.lineWidth = 4; g.beginPath(); g.arc(rx, ry, 15, 0, TAU); g.stroke();
    g.strokeStyle = C.blue; g.beginPath(); g.arc(rx, ry, 15, -PI / 2, -PI / 2 + TAU * (active ? (up > 0 ? 1 : train) : 0)); g.stroke();
    // model glyph
    icon(g, 'worker', c.x + c.w / 2, c.y + 112, 34, flash > 0.05 ? C.crL : C.am, 0.9);
    // local (non-IID) label histogram
    const hx = c.x + 30, hy = c.y + 236, bw = 30;
    FED.hist[i].forEach((v, j) => { const hh = 64 * v * (0.85 + 0.15 * Math.sin(lt * 3 + i + j) * train); g.fillStyle = rgba(CLASS_COLS[j], 0.85); g.beginPath(); g.roundRect(hx + j * (bw + 6), hy - hh, bw, hh, 4); g.fill(); });
    txt(g, 'local data', c.x + 22, c.y + 262, { size: 20, w: 400, color: C.mut, fam: 'mono' });
    g.restore();
  });
  // chips (right column)
  txt(g, 'STRATEGIES · PRIVACY · TOPOLOGIES', 1230, 268, { size: 22, w: 400, fam: 'mono', color: C.mut, ls: 3, alpha: ramp(lt, 0.4, 0.9) });
  let x = 1230, y = 322; const maxX = 1850;
  FED.chips.forEach(([l, col], i) => {
    const w = measure(g, l, 30, 600) + 44;
    if (x + w > maxX) { x = 1230; y += 70; }
    const k = eoc(ramp(lt, 0.6 + i * BEAT / 2, 0.6 + i * BEAT / 2 + 0.4));
    pill(g, x + (1 - k) * 30, y, l, col, { size: 30, a: k, pad: 22, fillA: 0.12 });
    x += w + 14;
  });
  // illustrative accuracy curve
  const px = 1230, py = y + 70, pw = 620, ph2 = 1010 - py;
  const ck = ramp(lt, 1.0, 1.5);
  if (ck > 0 && ph2 > 120) {
    glass(g, px, py, pw, ph2, 18, C.viL, ck, { edge: 0.4 });
    txt(g, 'accuracy per round', px + 24, py + 42, { size: 24, w: 400, fam: 'mono', color: C.cream, alpha: ck });
    pill(g, px + pw - 24 - (measure(g, 'ILLUSTRATIVE', 18, 400, 'mono', 2) + 24), py + 34, 'ILLUSTRATIVE', C.am, { size: 18, fam: 'mono', w: 400, pad: 12, h: 30, a: ck, ls: 2 });
    const gx = px + 30, gy = py + ph2 - 30, gw = pw - 60, gh = ph2 - 100;
    g.save(); g.globalAlpha *= ck; g.strokeStyle = 'rgba(255,255,255,0.15)'; g.lineWidth = 1.2; g.beginPath(); g.moveTo(gx, gy - gh); g.lineTo(gx, gy); g.lineTo(gx + gw, gy); g.stroke(); g.restore();
    const rounds = 10, prog = active ? Math.min(rounds, rIdx + agg) * 2.6 + 0.6 : 0.6;
    const f = r => 1 - Math.exp(-r / 2.6) * 0.85 + 0.015 * Math.sin(r * 2.3);
    g.save(); g.globalAlpha *= ck; g.beginPath();
    for (let i = 0; i <= 100; i++) { const r = i / 100 * prog; const X = gx + r / 12 * gw, Y = gy - f(r) * gh * 0.92; i ? g.lineTo(X, Y) : g.moveTo(X, Y); }
    g.lineWidth = 3; g.strokeStyle = C.viL; g.stroke();
    const er = prog, EX = gx + er / 12 * gw, EY = gy - f(er) * gh * 0.92; g.globalCompositeOperation = 'lighter'; gdot(g, EX, EY, 22, C.viL, 0.9); core(g, EX, EY, 4, '#FFFFFF', 1);
    g.restore();
  }
}

// ================================================================== SCENE: EDGE / DISTRIBUTED
const EDG = (function () {
  const sensors = [{ y: 345, label: 'camera', kind: 'camera' }, { y: 560, label: 'robot', kind: 'robot' }, { y: 775, label: 'TCP · UDP · HTTP', kind: 'stream' }].map(s => ({ ...s, x: 110, w: 250, h: 170 }));
  const src = { x: 560, y: 560 }, rtr = { x: 1080, y: 560 };
  const workers = [{ t: 'CPU', s: 'libtorch', ic: 'cpu' }, { t: 'CUDA GPU', s: 'libtorch', ic: 'gpu' }, { t: 'Apple MPS', s: 'libtorch', ic: 'soc' }, { t: 'ONNX Runtime', s: '.onnx models', ic: 'onnx' }].map((w, i) => ({ ...w, x: 1300, y: 290 + i * 150, w: 540, h: 128 }));
  const eS = sensors.map(s => mkEdge([s.x + s.w, s.y], [src.x - 115, src.y], { horizontal: true }));
  const eW = workers.map(w => mkEdge([rtr.x + 110, rtr.y], [w.x, w.y + w.h / 2], { horizontal: true }));
  return { sensors, src, rtr, workers, eS, eW };
})();
function drawEdge3(g, lt, t) {
  const tk = eoc(ramp(lt, 0.1, 0.8));
  txt(g, 'Distributed ML on real devices', 110, 128 + (1 - tk) * 20, { size: 68, w: 600, alpha: tk });
  txt(g, 'Live sensors in · quantized tensors on the wire · workers on any hardware', 112, 182 + (1 - tk) * 20, { size: 30, w: 400, color: C.mut, alpha: ramp(lt, 0.3, 1.0) });
  const fk = ramp(lt, 1.2, 1.8);
  // sensor tiles
  EDG.sensors.forEach((s, i) => {
    const k = eoc(ramp(lt, 0.3 + i * 0.12, 0.9 + i * 0.12)); if (k <= 0) return;
    g.save(); g.globalAlpha *= k; g.translate((1 - k) * -40, 0);
    glass(g, s.x, s.y - s.h / 2, s.w, s.h, 20, C.cy, 1, { glow: 10 });
    const cx = s.x + s.w / 2, cy = s.y - 18;
    g.strokeStyle = C.cy; g.fillStyle = C.cy; g.lineWidth = 3;
    if (s.kind === 'camera') {
      g.beginPath(); g.roundRect(cx - 52, cy - 32, 104, 64, 12); g.stroke(); g.beginPath(); g.arc(cx + 4, cy, 22, 0, TAU); g.stroke(); g.beginPath(); g.arc(cx + 4, cy, 10, 0, TAU); g.fill();
      g.beginPath(); g.moveTo(cx + 52, cy - 12); g.lineTo(cx + 74, cy - 24); g.lineTo(cx + 74, cy + 24); g.lineTo(cx + 52, cy + 12); g.stroke();
      if (Math.floor(lt * 2) % 2 === 0) { core(g, cx - 38, cy - 20, 5, C.crL, 1); }
    } else if (s.kind === 'robot') {
      const a1 = -1.15 + 0.3 * Math.sin(lt * 2.2), a2 = 1.2 + 0.4 * Math.sin(lt * 2.2 + 1.2);
      const bx = cx - 30, by = cy + 36; g.beginPath(); g.roundRect(bx - 30, by - 4, 60, 12, 4); g.fill();
      const j1 = [bx + Math.cos(a1) * 52, by + Math.sin(a1) * 52], j2 = [j1[0] + Math.cos(a1 + a2) * 46, j1[1] + Math.sin(a1 + a2) * 46];
      g.lineWidth = 9; g.beginPath(); g.moveTo(bx, by); g.lineTo(...j1); g.lineTo(...j2); g.stroke(); g.lineWidth = 3;
      [[bx, by], j1].forEach(p => { g.beginPath(); g.arc(p[0], p[1], 8, 0, TAU); g.fillStyle = '#0F1118'; g.fill(); g.stroke(); });
      g.beginPath(); g.moveTo(j2[0] - 8, j2[1] - 10); g.lineTo(j2[0] + 6, j2[1]); g.lineTo(j2[0] - 8, j2[1] + 10); g.stroke();
    } else {
      for (let w = 0; w < 3; w++) { g.beginPath(); for (let i = 0; i <= 60; i++) { const x = cx - 70 + i * 140 / 60, y = cy - 22 + w * 22 + 8 * Math.sin(i * 0.25 - lt * 6 + w * 1.4); i ? g.lineTo(x, y) : g.moveTo(x, y); } g.globalAlpha *= 1; g.strokeStyle = rgba(C.cy, 0.9 - w * 0.25); g.stroke(); }
    }
    txt(g, s.label, cx, s.y + s.h / 2 - 22, { size: 26, w: 600, align: 'center', color: C.cream });
    g.restore();
  });
  EDG.eS.forEach((E, i) => { drawEdge(g, E, eio(ramp(lt, 0.7 + i * 0.1, 1.3 + i * 0.1)), 'data', 1, lt); flowDots(g, E, lt, 3, 0.6, C.cy, fk, { ph: rnd(i + 20) }); });
  // source + router
  const sk = eob(ramp(lt, 0.6, 1.1)), rk = eob(ramp(lt, 1.0, 1.5));
  capsule(g, EDG.src.x, EDG.src.y, 230, 76, C.cy, 'source', 'sensor driver', 'source', sat(sk * 1.5), sk);
  capsule(g, EDG.rtr.x, EDG.rtr.y, 220, 76, C.slate, 'router', null, 'router', sat(rk * 1.5), rk);
  // wire with quantizer gate
  const x0 = EDG.src.x + 115, x1 = EDG.rtr.x - 110, gx = (x0 + x1) / 2, wy = EDG.src.y;
  const wk = eio(ramp(lt, 1.1, 1.6));
  g.save(); g.strokeStyle = rgba(C.cy, 0.2); g.lineWidth = 10; g.beginPath(); g.moveTo(x0, wy); g.lineTo(lerp(x0, x1, wk), wy); g.stroke(); g.strokeStyle = rgba(C.cy, 0.8); g.lineWidth = 2; g.stroke(); g.restore();
  const qk = ramp(lt, 1.4, 1.9);
  g.save(); g.globalAlpha *= qk;
  g.strokeStyle = C.am; g.lineWidth = 2.5; g.beginPath(); g.moveTo(gx - 12, wy - 52); g.lineTo(gx + 12, wy - 52); g.moveTo(gx, wy - 52); g.lineTo(gx, wy + 52); g.moveTo(gx - 12, wy + 52); g.lineTo(gx + 12, wy + 52); g.stroke();
  g.globalCompositeOperation = 'lighter'; gdot(g, gx, wy, 60, C.am, 0.25 + 0.2 * beatPulse(t)); g.globalCompositeOperation = 'source-over';
  txt(g, 'FP32 → FP16', gx, wy - 76, { size: 30, w: 400, fam: 'mono', color: C.am, align: 'center' });
  g.restore();
  // packets on wire
  for (let i = 0; i < 4; i++) {
    const s = frac(lt * 0.42 + i / 4); const x = lerp(x0 + 20, x1 - 20, s); const before = x < gx;
    const cells = before ? 8 : 4, cw = 7, w = cells * cw;
    const a = fk * sstep(s / 0.08) * sstep((1 - s) / 0.08);
    for (let c = 0; c < cells; c++) { g.fillStyle = rgba(before ? C.cream : C.cy, a * 0.9); g.fillRect(x - w / 2 + c * cw, wy - 9, cw - 2, 18); }
    g.save(); g.globalCompositeOperation = 'lighter'; gdot(g, x, wy, 30, before ? C.cream : C.cy, a * 0.4); g.restore();
  }
  let px = gx - 160; const pk = ramp(lt, 1.7, 2.2);
  ['FP16', 'BF16', 'INT8'].forEach((l, i) => { px += pill(g, px, wy + 100, l, C.am, { size: 26, fam: 'mono', w: 400, pad: 18, a: eoc(ramp(pk, i * 0.2, i * 0.2 + 0.5)) }) + 14; });
  txt(g, 'quantized NerlTensors', gx, wy + 168, { size: 24, w: 400, color: C.mut, align: 'center', alpha: pk });
  // worker cards
  EDG.eW.forEach((E, i) => { drawEdge(g, E, eio(ramp(lt, 1.5 + i * 0.1, 2.0 + i * 0.1)), 'data', 1, lt); flowDots(g, E, lt, 2, 0.6, C.cy, ramp(lt, 2.0, 2.5), { ph: rnd(i + 40) }); });
  EDG.workers.forEach((w, i) => {
    const k = eoc(ramp(lt, 1.6 + i * 0.13, 2.2 + i * 0.13)); if (k <= 0) return;
    g.save(); g.globalAlpha *= k; g.translate((1 - k) * 40, 0);
    const hot = beatPulse(t + i * BEAT * 0.25 * 0, 5) * (i === Math.floor((t - B0) / BEAT) % 4 ? 1 : 0.15);
    glass(g, w.x, w.y, w.w, w.h, 20, C.am, 1, { glow: 10 + 16 * hot, edge: 0.45 + 0.4 * hot });
    icon(g, w.ic, w.x + 70, w.y + w.h / 2, 30, C.am, 0.95);
    txt(g, w.t, w.x + 132, w.y + 60, { size: 36, w: 600 });
    txt(g, w.s, w.x + 132, w.y + 98, { size: 24, w: 400, fam: 'mono', color: C.mut });
    for (let b = 0; b < 6; b++) { const hh = 14 + 46 * sat(0.5 + 0.5 * Math.sin(lt * (3 + b * 0.4) + i * 1.7 + b)); g.fillStyle = rgba(C.am, 0.55 + 0.4 * hot); g.beginPath(); g.roundRect(w.x + w.w - 132 + b * 18, w.y + w.h / 2 + 32 - hh, 10, hh, 3); g.fill(); }
    g.restore();
  });
  const bk = eoc(ramp(lt, 2.6, 3.3));
  txt(g, 'Linux · macOS — from one machine to many devices', 110, 1010 + (1 - bk) * 14, { size: 36, w: 400, color: C.cream, alpha: bk });
}

// ================================================================== SCENE: RESEARCH / INDUSTRY
const CODE = [
  ['{', 'p'],
  ['  "collaborations": [{', 'k'],
  ['    "name": "fedA",', 'kv'],
  ['    "paradigm": "federated",', 'kv'],
  ['    "roles": { "server": ["ws"],', 'kv'],
  ['               "clients": ["w1","w2","w3","w4"] },', 'kv'],
  ['    "strategy": { "name": "fedadam" },', 'kv'],
  ['    "privacy": { "mode": "central", "clip_norm": 1.0 },', 'kv'],
  ['    "compression": { "uplink": "topk" }', 'kv'],
  ['  }]', 'p'],
  ['}', 'p'],
];
function codeLine(g, s, x, y, size) {
  // tiny JSON highlighter: keys cream, strings cyan, numbers amber, punctuation muted
  const re = /("(?:[^"\\]|\\.)*")(\s*:)?|(-?\d+\.?\d*)|([{}\[\],:])|(\s+)|([^\s"{}\[\],:]+)/g;
  let m, cx = x; g.save(); g.font = font(size, 400, 'mono');
  while ((m = re.exec(s))) {
    let col = C.mut, str = m[0];
    if (m[1]) { col = m[2] ? C.cream : C.cy; str = m[1]; }
    else if (m[3]) col = C.am;
    else if (m[4]) col = C.dim;
    g.fillStyle = col; g.fillText(str, cx, y); cx += g.measureText(str).width;
    if (m[1] && m[2]) { g.fillStyle = C.dim; g.fillText(m[2], cx, y); cx += g.measureText(m[2]).width; }
  }
  g.restore();
}
function bullets(g, list, x, y0, lt, start, col, gap = 112) {
  list.forEach(([h, s], i) => {
    const k = eoc(ramp(lt, start + i * 0.32, start + i * 0.32 + 0.45)); if (k <= 0) return;
    const y = y0 + i * gap;
    g.save(); g.globalAlpha *= k; g.translate((1 - k) * 30, 0);
    g.fillStyle = col; g.save(); g.translate(x + 8, y - 13); g.rotate(PI / 4); g.fillRect(-7, -7, 14, 14); g.restore();
    g.save(); g.globalCompositeOperation = 'lighter'; gdot(g, x + 8, y - 13, 26, col, 0.4); g.restore();
    txt(g, h, x + 40, y, { size: 42, w: 600 });
    txt(g, s, x + 40, y + 40, { size: 26, w: 400, color: C.mut });
    g.restore();
  });
}
function drawTabs(g, lt, t) {
  const k = eio(ramp(t, T.ind - 0.25, T.ind + 0.25));
  const x0 = 112, y = 92;
  const w1 = measure(g, 'RESEARCH', 26, 400, 'mono', 4), w2 = measure(g, 'INDUSTRY', 26, 400, 'mono', 4);
  txt(g, 'RESEARCH', x0, y, { size: 26, w: 400, fam: 'mono', ls: 4, color: k < 0.5 ? C.crL : C.dim });
  txt(g, 'INDUSTRY', x0 + w1 + 60, y, { size: 26, w: 400, fam: 'mono', ls: 4, color: k >= 0.5 ? C.cy : C.dim });
  const ux = lerp(x0, x0 + w1 + 60, k), uw = lerp(w1 - 4, w2 - 4, k);
  g.fillStyle = k < 0.5 ? C.crL : C.cy; g.fillRect(ux, y + 16, uw, 3);
  g.fillStyle = 'rgba(255,255,255,0.08)'; g.fillRect(x0, y + 16, w1 + w2 + 60, 1);
}
function drawRes(g, lt) {
  const tk = eoc(ramp(lt, 0.05, 0.6));
  txt(g, 'Built for research', 110, 200 + (1 - tk) * 20, { size: 72, w: 600, alpha: tk });
  // code card
  const ck = eoc(ramp(lt, 0.2, 0.7));
  g.save(); g.globalAlpha *= ck; g.translate(0, (1 - ck) * 30);
  const cx = 110, cy = 262, cw = 860, ch = 640;
  glass(g, cx, cy, cw, ch, 20, C.crL, 1, { glow: 8, edge: 0.4, fill: 'rgba(11,11,17,0.92)' });
  g.fillStyle = 'rgba(255,255,255,0.04)'; g.beginPath(); g.roundRect(cx + 1, cy + 1, cw - 2, 60, [20, 20, 0, 0]); g.fill();
  [C.crL, C.am, C.green].forEach((c, i) => core(g, cx + 30 + i * 24, cy + 31, 7, c, 0.85));
  txt(g, 'dc_fedA.json', cx + 112, cy + 40, { size: 24, w: 400, fam: 'mono', color: C.mut });
  pill(g, cx + cw - 300, cy + 31, 'exp: dirichlet α = 0.1', C.cy, { size: 20, fam: 'mono', w: 400, pad: 14, h: 34 });
  const typed = (lt - 0.45) * 22;
  CODE.forEach(([s], i) => { const k = sat(typed - i); if (k <= 0) return; const n = Math.floor(s.length * Math.min(1, k * 1.0)); codeLine(g, s.slice(0, Math.max(1, n)), cx + 36, cy + 116 + i * 46, 26); });
  // reproducibility footer
  txt(g, '# same json → same experiment, on 1 or N devices', cx + 36, cy + ch - 34, { size: 22, w: 400, fam: 'mono', color: C.dim, alpha: ramp(lt, 1.2, 1.6) });
  g.restore();
  bullets(g, [
    ['Reproducible JSON experiments', 'dc · conn · exp files define every run'],
    ['Non-IID data partitioning', 'Dirichlet · shards · IID'],
    ['Compare FL strategies', 'FedAvg vs FedAdam vs Krum on one cluster'],
    ['Communication statistics', 'bytes, messages and rounds per entity'],
    ['Free for academic research', 'cite-ready · CITATION.cff'],
  ], 1040, 350, lt, 0.45, C.crL);
}
function windowFrame(g, x, y, w, h, title, img, lt, kb, col) {
  g.save();
  g.shadowColor = 'rgba(0,0,0,0.6)'; g.shadowBlur = 40 * SS; g.shadowOffsetY = 18 * SS;
  g.beginPath(); g.roundRect(x, y, w, h, 16); g.fillStyle = '#0B0B10'; g.fill();
  g.shadowBlur = 0; g.shadowOffsetY = 0;
  g.save(); g.beginPath(); g.roundRect(x, y, w, h, 16); g.clip();
  g.fillStyle = '#15151D'; g.fillRect(x, y, w, 40);
  [C.crL, C.am, C.green].forEach((c, i) => core(g, x + 24 + i * 22, y + 20, 6.5, c, 0.85));
  txt(g, title, x + w / 2, y + 27, { size: 20, w: 600, color: C.mut, align: 'center' });
  const iy = y + 40, ih = h - 40;
  if (img) {
    const s = 1.0 + 0.07 * kb, iw = w * s, ihh = iw * img.height / img.width;
    const ox = x - (iw - w) * (0.3 + 0.4 * kb), oy = iy - Math.max(0, ihh - ih) * (0.15 + 0.3 * kb);
    g.drawImage(img, ox, oy, iw, ihh);
  } else {
    g.fillStyle = '#101018'; g.fillRect(x, iy, w, ih);
    for (let i = 0; i < 6; i++) { g.fillStyle = rgba(col, 0.15); g.beginPath(); g.roundRect(x + 30 + (i % 3) * (w - 60) / 3, iy + 40 + Math.floor(i / 3) * (ih / 2 - 20), (w - 60) / 3 - 20, ih / 2 - 60, 12); g.fill(); }
  }
  g.restore();
  g.beginPath(); g.roundRect(x, y, w, h, 16); g.lineWidth = 1.5; g.strokeStyle = rgba(col, 0.6); g.stroke();
  g.restore();
}
function drawInd(g, lt) {
  const tk = eoc(ramp(lt, 0.05, 0.6));
  txt(g, 'Built for industry', 110, 200 + (1 - tk) * 20, { size: 72, w: 600, alpha: tk });
  const k1 = eoc(ramp(lt, 0.15, 0.7)), k2 = eoc(ramp(lt, 0.45, 1.0));
  const kb = ramp(lt, 0, 4.6);
  g.save(); g.globalAlpha *= k1; g.translate(0, (1 - k1) * 40);
  windowFrame(g, 110, 262, 800, 528, 'NerlDesigner — design', IMG.designer, lt, kb, C.crL);
  g.restore();
  g.save(); g.globalAlpha *= k2; g.translate((1 - k2) * 40, (1 - k2) * 30);
  windowFrame(g, 380, 520, 600, 396, 'NerlWorld — run & monitor', IMG.world, lt, 1 - kb, C.cy);
  g.restore();
  bullets(g, [
    ['Real devices & live sensors', 'cameras, robots, TCP · UDP · HTTP streams'],
    ['Edge deployment', 'Linux · macOS · run as a daemon service'],
    ['Design clusters visually', 'NerlDesigner: devices, workers, federated setups'],
    ['Run & monitor live', 'NerlWorld: prepare, execute, analyse results'],
    ['Python API & Jupyter', 'automate experiments and statistics'],
  ], 1060, 350, lt, 0.4, C.cy);
}

// ================================================================== SCENE: CLOSE
const CONST = (function () { const rng = mulberry(42), p = []; for (let i = 0; i < 70; i++) { const th = rng() * TAU, ph = Math.acos(2 * rng() - 1), r = 6 + rng() * 2.5; p.push([r * Math.sin(ph) * Math.cos(th), r * Math.cos(ph) * 0.6, r * Math.sin(ph) * Math.sin(th)]); } const e = []; p.forEach((a, i) => { p.map((b, j) => [j, vlen(vsub(a, b))]).filter(x => x[0] > i).sort((x, y) => x[1] - y[1]).slice(0, 2).forEach(([j]) => e.push([i, j])); }); return { p, e }; })();
function drawClose(g, lt, t) {
  // constellation
  const ang = lt * 0.12; const cam = mkCam([Math.sin(ang) * 15, 2.5, Math.cos(ang) * 15], [0, 0, 0], 50);
  const pr = CONST.p.map(p => P(cam, p)); const ck = ramp(lt, 0, 1.5) * 0.55;
  g.save(); g.globalCompositeOperation = 'lighter';
  CONST.e.forEach(([i, j], k) => { const a = pr[i], b = pr[j]; if (!a || !b) return; g.strokeStyle = rgba(k % 4 === 0 ? C.viL : C.cy, 0.22 * ck); g.lineWidth = 1.2; g.beginPath(); g.moveTo(a.x, a.y); g.lineTo(b.x, b.y); g.stroke(); const s = frac(lt * 0.4 + rnd(k)); gdot(g, lerp(a.x, b.x, s), lerp(a.y, b.y, s), 8, C.cy, 0.5 * ck); });
  pr.forEach((p, i) => { if (!p) return; const col = i % 5 === 0 ? C.crL : i % 3 === 0 ? C.am : C.cy; core(g, p.x, p.y, 2.5, col, ck * 1.4); gdot(g, p.x, p.y, 16, col, 0.4 * ck); });
  g.restore();
  // dark center to keep text legible
  const gr = g.createRadialGradient(W / 2, 520, 50, W / 2, 520, 780); gr.addColorStop(0, 'rgba(7,7,10,0.85)'); gr.addColorStop(1, 'rgba(7,7,10,0)'); g.fillStyle = gr; g.fillRect(0, 0, W, H);
  const cx = W / 2, cy = 300, R = 118;
  const mk = eoc(ramp(lt, 0.0, 0.8));
  g.save(); g.globalCompositeOperation = 'lighter';
  gdot(g, cx, cy, R * 3.0, C.cr, 0.16 * mk + 0.06 * beatPulse(t));
  g.lineWidth = 2; g.strokeStyle = rgba(C.crL, 0.8 * mk); g.beginPath(); g.arc(cx, cy, R + 16, -PI / 2 + lt * 0.5, -PI / 2 + lt * 0.5 + TAU * 0.78 * mk); g.stroke();
  g.lineWidth = 1.2; g.strokeStyle = rgba(C.cy, 0.55 * mk); g.beginPath(); g.arc(cx, cy, R + 32, PI / 2 - lt * 0.35, PI / 2 - lt * 0.35 + TAU * 0.5 * mk); g.stroke();
  g.restore();
  drawMark(g, cx, cy, R * 2 * (0.92 + 0.08 * mk), mk, 36);
  wordmark(g, cx, 560, 104, 1, ramp(lt, 0.3, 1.2));
  const tk = eoc(ramp(lt, 0.9, 1.6));
  txt(g, 'Distributed machine learning on the edge', cx, 640 + (1 - tk) * 14, { size: 46, w: 400, color: C.mut, align: 'center', alpha: tk });
  // pills
  const pk = ramp(lt, 1.5, 2.3);
  const items = [['Open source · GPL-3.0', C.crL], ['Federated & distributed ML', C.viL], ['Linux · macOS', C.cy], ['v1.7.0', C.am]];
  const ws = items.map(([l]) => measure(g, l, 28, 600) + 44); const tot = ws.reduce((a, b) => a + b, 0) + 16 * (items.length - 1);
  let x = cx - tot / 2; items.forEach(([l, col], i) => { const k = eoc(ramp(pk, i * 0.15, i * 0.15 + 0.5)); pill(g, x, 750 + (1 - k) * 12, l, col, { size: 28, a: k, pad: 22 }); x += ws[i] + 16; });
  const uk = eoc(ramp(lt, 2.2, 2.9));
  txt(g, 'github.com/leondavi/NErlNet', cx, 868 + (1 - uk) * 12, { size: 48, w: 400, fam: 'mono', color: C.cy, align: 'center', alpha: uk, glow: rgba(C.cy, 0.5), glowR: 14 });
  txt(g, 'Free for academic research — please cite Nerlnet', cx, 940, { size: 28, w: 400, color: C.dim, align: 'center', alpha: ramp(lt, 2.8, 3.4) });
}

// ================================================================== compositor
const SCENES = [
  { a: -1, b: 4.85, fi: 0, fo: 0.5, t0: T.logo, draw: drawLogo, zoom: false },
  { a: 4.35, b: T.graph + 0.08, fi: 0.5, fo: 0.12, t0: T.hero, draw: drawHero, zoom: false, bloom: 1 },
  { a: T.graph - 0.04, b: T.fed + 0.18, fi: 0.08, fo: 0.36, t0: T.graph, draw: drawGraph },
  { a: T.fed - 0.18, b: T.edge + 0.18, fi: 0.36, fo: 0.36, t0: T.fed, draw: drawFed },
  { a: T.edge - 0.18, b: T.res + 0.15, fi: 0.36, fo: 0.3, t0: T.edge, draw: drawEdge3 },
  { a: T.res - 0.15, b: T.ind + 0.15, fi: 0.3, fo: 0.3, t0: T.res, draw: drawRes },
  { a: T.ind - 0.15, b: T.close + 0.15, fi: 0.3, fo: 0.3, t0: T.ind, draw: drawInd },
  { a: T.res - 0.15, b: T.close + 0.1, fi: 0.3, fo: 0.25, t0: T.res, draw: drawTabs, zoom: false },
  { a: T.close - 0.12, b: 61, fi: 0.4, fo: 0, t0: T.close, draw: drawClose },
];
function gridAlpha(t) { return 0.85 * (1 - env(t, 4.2, T.graph + 0.1, 0.5, 0.2)) * (0.4 + 0.6 * ramp(t, 0, 3)); }
function renderFrame(t) {
  begin(ctx);
  drawBg(ctx, t, gridAlpha(t));
  let bloomK = 0.4;
  for (const sc of SCENES) {
    const a = env(t, sc.a, sc.b, sc.fi, sc.fo); if (a <= 0.002) continue;
    begin(LX); sc.draw(LX, t - sc.t0, t);
    ctx.save(); ctx.setTransform(1, 0, 0, 1, 0, 0);
    let s = 1;
    if (sc.zoom !== false) { const fi = sc.fi > 0 ? sat((t - sc.a) / sc.fi) : 1, fo = sc.fo > 0 ? sat((sc.b - t) / sc.fo) : 1; s = (0.97 + 0.03 * eoc(fi)) * (1 + 0.04 * (1 - fo)); }
    if (s !== 1) ctx.setTransform(s, 0, 0, s, (1 - s) * W * SS / 2, (1 - s) * H * SS / 2);
    ctx.globalAlpha = a; ctx.drawImage(LAYER, 0, 0);
    ctx.restore();
    if (sc.bloom) bloomK = lerp(bloomK, sc.bloom, a);
  }
  // bloom
  if (Q.get('bloom') !== '0') {
  ctx.save(); ctx.setTransform(1, 0, 0, 1, 0, 0);
  B1X.globalCompositeOperation = 'copy'; B1X.filter = `brightness(0.92) contrast(3.0) blur(${3}px)`; B1X.drawImage(cv, 0, 0, B1.width, B1.height); B1X.filter = 'none';
  B2X.globalCompositeOperation = 'copy'; B2X.filter = `brightness(0.95) contrast(2.8) blur(${4}px)`; B2X.drawImage(cv, 0, 0, B2.width, B2.height); B2X.filter = 'none';
  ctx.globalCompositeOperation = 'lighter';
  ctx.imageSmoothingQuality = 'high';
  ctx.globalAlpha = 0.30 * bloomK; ctx.drawImage(B1, 0, 0, W * SS, H * SS);
  ctx.globalAlpha = 0.42 * bloomK; ctx.drawImage(B2, 0, 0, W * SS, H * SS);
  ctx.restore();
  }
  // flashes on the drop and on the closing lift
  ctx.save(); ctx.globalCompositeOperation = 'lighter';
  const fl = (tc, amp) => { const pre = t < tc ? ramp(t, tc - 0.3, tc) ** 3 * 0.5 : 0, post = t >= tc ? 0.5 + 0.5 * Math.exp(-(t - tc) * 9) : 0; return amp * (t < tc ? pre : post * Math.exp(-(t - tc) * 5)); };
  const f1 = fl(T.graph, 0.65) + fl(T.close, 0.3);
  if (f1 > 0.003) { const gr = ctx.createRadialGradient(W / 2, H / 2, 0, W / 2, H / 2, W * 0.7); gr.addColorStop(0, `rgba(255,235,240,${f1})`); gr.addColorStop(0.4, rgba(C.crL, f1 * 0.5)); gr.addColorStop(1, 'rgba(0,0,0,0)'); ctx.fillStyle = gr; ctx.fillRect(0, 0, W, H); }
  ctx.restore();
  ctx.drawImage(VIGN, 0, 0, W, H);
  // global fades
  const fade = Math.min(sat(t / 0.6), sat((60 - t) / 2.0));
  if (fade < 1) { ctx.fillStyle = `rgba(0,0,0,${1 - fade})`; ctx.fillRect(0, 0, W, H); }
}
window.renderFrame = renderFrame;
window.DEMO = { T, BEAT, B0 };

Promise.all([
  document.fonts.load('600 40px Inter'), document.fonts.load('400 40px Inter'), document.fonts.load('400 40px JBM'),
  SHOTS ? loadImg('designer', SHOTS.replace(/\/$/, '') + '/nerldesigner.png') : null,
  SHOTS ? loadImg('world', SHOTS.replace(/\/$/, '') + '/nerlworld.png') : null,
]).then(() => { window.__ready = true; if (Q.get('t')) renderFrame(parseFloat(Q.get('t'))); });
