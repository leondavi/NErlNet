/* ==========================================================================
   bubbles.js — the visual language of the Nerlnet figures, for the website.

   Entities are the half-transparent bubble spheres of NerlDesigner and
   NerlWorld (src_rs/nerl_theme/src/sphere.rs), joined by glassy tubes; states
   are glassy pills. Geometry and opacities follow the documentation figures
   (docs/tools/nerl_figure_style.py); the colours are the apps' role colours
   (src_rs/nerl_theme/src/palette.rs), #A90533 being the only red.

   One shared <defs> block (gradients, markers) is injected once per page and
   referenced by every diagram, so diagrams hidden with display:none never
   break the gradients of the visible ones. Theme-dependent opacities are CSS
   custom properties (--bb-*) set in css/styles.css for each theme.
   Author: David Leon
   ========================================================================== */

export const KINDS = {
  main:   { col: '#A90533', glyph: '#FFFFFF', icon: 'server' },
  api:    { col: '#A90533', glyph: '#FFFFFF', icon: 'api' },
  router: { col: '#94A3B8', glyph: '#0A0B10', icon: 'router' },
  source: { col: '#22D3EE', glyph: '#0A0B10', icon: 'wave' },
  sensor: { col: '#22D3EE', glyph: '#0A0B10', icon: 'sensor' },
  client: { col: '#1F5BE0', glyph: '#FFFFFF', icon: 'client' },
  worker: { col: '#F59E0B', glyph: '#0A0B10', icon: 'nn' },
  fed:    { col: '#8B5CF6', glyph: '#FFFFFF', icon: 'merge' },
  device: { col: '#64748B', glyph: '#FFFFFF', icon: 'server' },
  app:    { col: '#34D399', glyph: '#0A0B10', icon: 'globe' },
  host:   { col: '#60A5FA', glyph: '#0A0B10', icon: 'api' },
  nif:    { col: '#818CF8', glyph: '#0A0B10', icon: 'plug' },
  engine: { col: '#64748B', glyph: '#FFFFFF', icon: 'cpu' },
  link:   { col: '#94A3B8', glyph: '#0A0B10', icon: 'router' },
};

/* Line icons on a 24 × 24 grid (the figures' icon set) */
export const ICONS = {
  designer: '<circle cx="5" cy="6" r="2.6"/><circle cx="19" cy="6" r="2.6"/><circle cx="12" cy="18" r="2.6"/><path d="M7.4 7.3L10.4 15.8M16.6 7.3L13.6 15.8M7.6 6H16.4"/>',
  file: '<path d="M6 2.8h8l4.5 4.5v13.9H6z"/><path d="M14 2.8v4.5h4.5"/><path d="M10.2 11.3q-1.4 0-1.4 1.4v.6q0 .9-.9 .9q.9 0 .9.9v.6q0 1.4 1.4 1.4M13.8 11.3q1.4 0 1.4 1.4v.6q0 .9.9.9q-.9 0-.9.9v.6q0 1.4-1.4 1.4"/>',
  globe: '<circle cx="12" cy="12" r="9"/><path d="M3 12h18M12 3q4.2 4.2 4.2 9T12 21q-4.2-4.2-4.2-9T12 3z"/>',
  api: '<rect x="2.8" y="4" width="18.4" height="16" rx="3"/><path d="M7 10l2.6 2.2L7 14.4M12 15h5"/>',
  server: '<rect x="3.5" y="3.5" width="17" height="6" rx="2"/><rect x="3.5" y="14.5" width="17" height="6" rx="2"/><path d="M7 6.5h.01M7 17.5h.01M11 6.5h5M11 17.5h5"/>',
  wave: '<path d="M2.5 12q2.4-7 4.75 0t4.75 0 4.75 0 4.75 0"/>',
  sensor: '<rect x="3" y="8" width="13" height="10" rx="2.2"/><path d="M16 11.5l5-2.8v8.6l-5-2.8"/><path d="M6.5 4.8q3-2 6 0"/><circle cx="9.5" cy="13" r="2.2"/>',
  router: '<path d="M12 3v18M3 12h18"/><path d="M9 5.6L12 3l3 2.6M9 18.4L12 21l3-2.6M5.6 9L3 12l2.6 3M18.4 9L21 12l-2.6 3"/>',
  client: '<rect x="5" y="5" width="14" height="14" rx="3"/><rect x="9" y="9" width="6" height="6" rx="1.2"/><path d="M9 2.5v2.5M15 2.5v2.5M9 19v2.5M15 19v2.5M2.5 9h2.5M2.5 15h2.5M19 9h2.5M19 15h2.5"/>',
  nn: '<circle cx="4.5" cy="7" r="2"/><circle cx="4.5" cy="17" r="2"/><circle cx="12" cy="4.8" r="2"/><circle cx="12" cy="12" r="2"/><circle cx="12" cy="19.2" r="2"/><circle cx="19.5" cy="12" r="2"/><path d="M6.4 7.6l3.7 4M6.4 16.4l3.7-4M6.3 6.2l3.8-1M6.3 17.8l3.8 1M14 5.6l3.8 5.4M14 12h3.5M14 18.4l3.8-5.4"/>',
  merge: '<circle cx="15" cy="12" r="3.2"/><path d="M3 4.5l8.6 6M3 19.5l8.6-6M3 12h8.6M18.2 12H21"/>',
  cpu: '<rect x="6" y="6" width="12" height="12" rx="2"/><path d="M9.5 9.5h5v5h-5z"/><path d="M9 3v3M15 3v3M9 18v3M15 18v3M3 9h3M3 15h3M18 9h3M18 15h3"/>',
  plug: '<path d="M9 3v5M15 3v5M6.5 8h11v3.5a5.5 5.5 0 0 1-11 0z"/><path d="M12 17v4"/>',
  lock: '<rect x="4.5" y="10.5" width="15" height="10" rx="2.4"/><path d="M8 10.5V7.8a4 4 0 0 1 8 0v2.7"/>',
  folder: '<path d="M3 6.5q0-1.5 1.5-1.5h4.6l2 2.2h8.4q1.5 0 1.5 1.5v9.8q0 1.5-1.5 1.5h-15Q3 20 3 18.5z"/><path d="M3 10h18"/>',
  chart: '<path d="M3.5 3.5v17h17"/><path d="M7 15.5l3.6-4.4 3 2.6 5.4-6.7"/>',
  laptop: '<rect x="4.5" y="5" width="15" height="10.5" rx="1.8"/><path d="M2.5 19h19"/>',
  terminal: '<rect x="2.8" y="4" width="18.4" height="16" rx="3"/><path d="M7 10l2.6 2.2L7 14.4M12 15h5"/>',
  py: '<path d="M12 3c-4 0-4 1.8-4 3v2h4.5v1H6c-2 0-3 1.4-3 4s1 4 3 4h1.6v-2.4c0-1.6 1.2-2.6 2.8-2.6h4.4c1.4 0 2.2-.9 2.2-2.2V6c0-1.6-1.6-3-5-3z"/><path d="M12 21c4 0 4-1.8 4-3v-2h-4.5v-1H18c2 0 3-1.4 3-4"/>',
};

const NS = 'http://www.w3.org/2000/svg';
const f = (v) => (Math.round(v * 100) / 100).toString();
export const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));

/* ------------------------------------------------------------ shared defs */
export function ensureDefs() {
  if (document.getElementById('bb-defs')) return;
  const kinds = Object.entries(KINDS);
  const stop = (o, col, op) => `<stop offset="${o}" style="stop-color:${col};stop-opacity:${op}"/>`;
  let d = '';
  for (const [k, { col }] of kinds) {
    d += `<radialGradient id="bb-bloom-${k}" cx=".5" cy=".5" r=".5">${stop(0, col, '.9')}${stop('.35', col, '.35')}${stop(1, col, '0')}</radialGradient>`;
    d += `<radialGradient id="bb-body-${k}" cx=".5" cy=".5" r=".5">${stop(0, col, 'var(--bb-body-c)')}${stop('.7', col, 'var(--bb-body-m)')}${stop(1, `color-mix(in srgb, ${col} 88%, #fff)`, 'var(--bb-body-e)')}</radialGradient>`;
    d += `<radialGradient id="bb-inner-${k}" cx=".5" cy=".88" r=".42">${stop(0, `color-mix(in srgb, ${col} 45%, #fff)`, 'var(--bb-inner)')}${stop(1, `color-mix(in srgb, ${col} 45%, #fff)`, '0')}</radialGradient>`;
    d += `<linearGradient id="bb-irid-${k}" x1="0" y1="0" x2="1" y2="1">${stop(0, `color-mix(in oklch, ${col} 80%, #22d3ee)`, '1')}${stop('.5', '#fff', '.35')}${stop(1, `color-mix(in oklch, ${col} 80%, #a78bfa)`, '1')}</linearGradient>`;
    d += `<linearGradient id="bb-rim-${k}" x1="0" y1="0" x2="0" y2="1">${stop(0, `color-mix(in srgb, ${col}, var(--bb-rim-to) var(--bb-rim-p))`, 'var(--bb-outline)')}${stop(1, `color-mix(in srgb, ${col}, var(--bb-rim-to) var(--bb-rim-p))`, 'calc(var(--bb-outline) * .8)')}</linearGradient>`;
    d += `<linearGradient id="bb-pbody-${k}" x1="0" y1="0" x2="0" y2="1">${stop(0, col, 'calc(var(--bb-body-c) * .6)')}${stop('.6', col, 'var(--bb-body-c)')}${stop(1, `color-mix(in srgb, ${col} 90%, #fff)`, 'calc(var(--bb-body-e) * .75)')}</linearGradient>`;
  }
  d += `<radialGradient id="bb-fres" cx=".5" cy=".5" r=".5">${stop('.72', '#fff', '0')}${stop('.95', '#fff', 'var(--bb-fres)')}${stop(1, '#fff', '0')}</radialGradient>`;
  d += `<linearGradient id="bb-win" x1="0" y1="0" x2="0" y2="1">${stop(0, '#fff', '.95')}${stop(1, '#fff', '.04')}</linearGradient>`;
  d += `<linearGradient id="bb-pwin" x1="0" y1="0" x2="0" y2="1">${stop(0, '#fff', 'var(--bb-pwin)')}${stop(1, '#fff', '0')}</linearGradient>`;
  d += `<radialGradient id="bb-shadow" cx=".5" cy=".5" r=".5">${stop(0, 'var(--bb-shadow)', 'var(--bb-shadow-a)')}${stop(1, 'var(--bb-shadow)', '0')}</radialGradient>`;
  for (const [id, cls] of [['ctl', 'mk-ctl'], ['res', 'mk-res'], ['dat', 'mk-dat'], ['tmo', 'mk-tmo'], ['fed', 'mk-fed']]) {
    d += `<marker id="bb-arrow-${id}" viewBox="0 0 10 10" refX="8.6" refY="5" markerWidth="8.5" markerHeight="8.5" orient="auto-start-reverse" markerUnits="userSpaceOnUse"><path class="${cls}" d="M1 1.3L9.2 5 1 8.7 3 5z"/></marker>`;
  }
  const holder = document.createElementNS(NS, 'svg');
  holder.setAttribute('id', 'bb-defs');
  holder.setAttribute('aria-hidden', 'true');
  holder.setAttribute('focusable', 'false');
  holder.setAttribute('width', '0');
  holder.setAttribute('height', '0');
  holder.style.cssText = 'position:absolute;width:0;height:0;overflow:hidden';
  holder.innerHTML = `<defs>${d}</defs>`;
  document.body.prepend(holder);
}

/* ------------------------------------------------------------ building blocks (SVG strings) */

/** A half-transparent bubble sphere (an entity). */
export function bubble(cx, cy, r, kind, { icon, glyph = true } = {}) {
  const k = KINDS[kind] || KINDS.device;
  const s = r * 0.6;
  const wx = cx - r * 0.36; const wy = cy - r * 0.5;
  const gx = cx + r * 0.55; const gy = cy + r * 0.52;
  return `<g class="bb">`
    + `<circle class="bb-bloom" cx="${f(cx)}" cy="${f(cy)}" r="${f(r * 2.2)}" fill="url(#bb-bloom-${kind})"/>`
    + `<ellipse cx="${f(cx)}" cy="${f(cy + r * 0.98)}" rx="${f(r * 0.85)}" ry="${f(r * 0.22)}" fill="url(#bb-shadow)"/>`
    + `<circle class="bb-base" cx="${f(cx)}" cy="${f(cy)}" r="${f(r)}"/>`
    + `<circle cx="${f(cx)}" cy="${f(cy)}" r="${f(r)}" fill="url(#bb-body-${kind})"/>`
    + `<circle cx="${f(cx)}" cy="${f(cy)}" r="${f(r)}" fill="url(#bb-inner-${kind})"/>`
    + `<circle cx="${f(cx)}" cy="${f(cy)}" r="${f(r)}" fill="url(#bb-fres)"/>`
    + `<circle class="bb-irid" cx="${f(cx)}" cy="${f(cy)}" r="${f(r * 0.92)}" fill="none" stroke="url(#bb-irid-${kind})" stroke-width="${f(Math.max(1.2, r * 0.07))}"/>`
    + `<ellipse class="bb-win" cx="${f(wx)}" cy="${f(wy)}" rx="${f(r * 0.38)}" ry="${f(r * 0.16)}" transform="rotate(-32 ${f(wx)} ${f(wy)})" fill="url(#bb-win)"/>`
    + `<ellipse class="bb-glint" cx="${f(gx)}" cy="${f(gy)}" rx="${f(r * 0.11)}" ry="${f(r * 0.055)}" transform="rotate(-42 ${f(gx)} ${f(gy)})"/>`
    + `<circle class="bb-core" cx="${f(cx)}" cy="${f(cy)}" r="${f(r * 0.56)}" fill="${k.col}"/>`
    + `<circle cx="${f(cx)}" cy="${f(cy)}" r="${f(r - 0.5)}" fill="none" stroke="url(#bb-rim-${kind})" stroke-width="1.1"/>`
    + (glyph ? `<g class="bb-glyph" style="stroke:${k.glyph}" transform="translate(${f(cx - s / 2)} ${f(cy - s / 2)}) scale(${(s / 24).toFixed(3)})">${ICONS[icon || k.icon] || ''}</g>` : '')
    + `</g>`;
}

/** A state: a glassy pill for main states, a dashed outline pill for short in-between states. */
export function pill(cx, cy, w, h, kind, { transient = false, dot = true } = {}) {
  const x0 = cx - w / 2; const y0 = cy - h / 2; const rr = h / 2;
  if (transient) return `<rect class="st-trans" x="${f(x0)}" y="${f(y0)}" width="${f(w)}" height="${f(h)}" rx="${f(rr)}"/>`;
  const col = (KINDS[kind] || KINDS.device).col;
  return `<g class="st-main">`
    + `<rect x="${f(x0 + 4)}" y="${f(y0 + 6)}" width="${f(w - 8)}" height="${f(h)}" rx="${f(rr)}" fill="url(#bb-shadow)"/>`
    + `<rect class="bb-base" x="${f(x0)}" y="${f(y0)}" width="${f(w)}" height="${f(h)}" rx="${f(rr)}"/>`
    + `<rect x="${f(x0)}" y="${f(y0)}" width="${f(w)}" height="${f(h)}" rx="${f(rr)}" fill="url(#bb-pbody-${kind})"/>`
    + `<rect x="${f(x0 + rr * 0.55)}" y="${f(y0 + 2.4)}" width="${f(w - rr * 1.1)}" height="${f(h * 0.4)}" rx="${f(h * 0.2)}" fill="url(#bb-pwin)"/>`
    + `<rect x="${f(x0 + 0.5)}" y="${f(y0 + 0.5)}" width="${f(w - 1)}" height="${f(h - 1)}" rx="${f(rr - 0.5)}" fill="none" stroke="url(#bb-rim-${kind})" stroke-width="1.2"/>`
    + (dot ? `<circle cx="${f(x0 + 16)}" cy="${f(cy)}" r="4.5" fill="${col}"/>` : '')
    + `</g>`;
}

/** A glassy tube (a link) along a path; `cls` adds a state class (e.g. is-lit, is-broken). */
export function tube(d, cls = '', id = '') {
  return `<g class="tube ${cls}"${id ? ` data-link="${id}"` : ''}><path class="tube__glow" d="${d}"/><path class="tube__body" d="${d}"/><path class="tube__sheen" d="${d}"/></g>`;
}

/** A label on a small plate, so it stays readable over tubes. */
export function label(x, y, text, cls = 'lbl', anchor = 'middle') {
  return `<text class="${cls}" x="${f(x)}" y="${f(y)}" text-anchor="${anchor}">${esc(text)}</text>`;
}

/* ------------------------------------------------------------ pulses: dots that travel along SVG paths */

/**
 * Moves a dot along `pathEl` (an SVGPathElement) over `ms` milliseconds.
 * Returns a promise that resolves when it arrives. `layer` receives the dot.
 */
export function pulseAlong(layer, pathEl, { cls = 'pulse pulse--dat', ms = 900, reverse = false, r = 4.2 } = {}) {
  return new Promise((resolve) => {
    if (!pathEl || !layer) { resolve(); return; }
    const len = pathEl.getTotalLength();
    const dot = document.createElementNS(NS, 'circle');
    dot.setAttribute('r', String(r));
    dot.setAttribute('class', cls);
    layer.appendChild(dot);
    const t0 = performance.now();
    const ease = (t) => (t < 0.5 ? 2 * t * t : 1 - (-2 * t + 2) ** 2 / 2);
    const tick = (now) => {
      if (!dot.isConnected) { resolve(); return; }
      const t = Math.min(1, (now - t0) / ms);
      const k = ease(t);
      const p = pathEl.getPointAtLength((reverse ? 1 - k : k) * len);
      dot.setAttribute('cx', f(p.x));
      dot.setAttribute('cy', f(p.y));
      if (t < 1) requestAnimationFrame(tick);
      else { dot.remove(); resolve(); }
    };
    requestAnimationFrame(tick);
  });
}

/** Path from box a to box b (centres, half sizes), bent by `bend` (pixels, perpendicular). */
export function edgePath(a, b, bend = 0) {
  const clip = (c, toward) => {
    // intersect the ray centre → toward with the rounded box (approximated as a rectangle with pill ends)
    const dx = toward.x - c.x; const dy = toward.y - c.y;
    const sx = c.hw / Math.abs(dx || 1e-6); const sy = c.hh / Math.abs(dy || 1e-6);
    const s = Math.min(sx, sy, 1);
    return { x: c.x + dx * s, y: c.y + dy * s };
  };
  const mx = (a.x + b.x) / 2; const my = (a.y + b.y) / 2;
  const dx = b.x - a.x; const dy = b.y - a.y; const len = Math.hypot(dx, dy) || 1;
  const nx = -dy / len; const ny = dx / len;
  const cx = mx + nx * bend; const cy = my + ny * bend;
  const p0 = clip(a, bend ? { x: cx, y: cy } : b);
  const p1 = clip(b, bend ? { x: cx, y: cy } : a);
  if (!bend) return { d: `M${f(p0.x)} ${f(p0.y)}L${f(p1.x)} ${f(p1.y)}`, mid: { x: mx, y: my } };
  // quadratic through the control point; the curve's midpoint is halfway between the chord midpoint and the control point
  return { d: `M${f(p0.x)} ${f(p0.y)}Q${f(cx)} ${f(cy)} ${f(p1.x)} ${f(p1.y)}`, mid: { x: (mx + cx) / 2 + (p0.x + p1.x - a.x - b.x) / 4, y: (my + cy) / 2 + (p0.y + p1.y - a.y - b.y) / 4 } };
}

/** A self-loop above (side -1) or below (side 1) or to the right (side 'r') of a box. */
export function loopPath(a, side = -1) {
  if (side === 'r') {
    const x = a.x + a.hw; const y = a.y;
    return { d: `M${f(x)} ${f(y - 8)}C${f(x + 46)} ${f(y - 34)} ${f(x + 46)} ${f(y + 34)} ${f(x)} ${f(y + 8)}`, mid: { x: x + 40, y } };
  }
  if (side === 'l') {
    const x = a.x - a.hw; const y = a.y;
    return { d: `M${f(x)} ${f(y - 8)}C${f(x - 46)} ${f(y - 34)} ${f(x - 46)} ${f(y + 34)} ${f(x)} ${f(y + 8)}`, mid: { x: x - 40, y } };
  }
  const y = a.y + side * a.hh;
  const x0 = a.x - Math.min(26, a.hw * 0.45); const x1 = a.x + Math.min(26, a.hw * 0.45);
  const yc = y + side * 44;
  return { d: `M${f(x0)} ${f(y)}C${f(x0 - 10)} ${f(yc)} ${f(x1 + 10)} ${f(yc)} ${f(x1)} ${f(y)}`, mid: { x: a.x, y: y + side * 34 } };
}

export function svgEl(tag, attrs = {}) {
  const el = document.createElementNS(NS, tag);
  Object.entries(attrs).forEach(([k, v]) => el.setAttribute(k, v));
  return el;
}
