/* ==========================================================================
   state-machines.js — the State machines page.

   1. A shared timeline (main server, source, client, worker) that plays one
      training phase: lanes of states, the messages between them, and the
      four detailed machines below, all in step.
   2. Detailed, clickable machines (SVG) with a plain-language panel; on
      phones each machine is shown as a list of states instead.
   3. Self-contained walk-throughs for sessions, federated learning and link
      failover.
   Facts: js/sm-data.js (from src_erl/NerlnetApp). Author: David Leon
   ========================================================================== */

import { reduceMotion } from './site.js';
import { ensureDefs, pill, esc, edgePath, loopPath, pulseAlong, svgEl, KINDS } from './bubbles.js';
import { MACHINES, ACTORS, ACTS, TIMELINE } from './sm-data.js';

const $ = (sel, root = document) => root.querySelector(sel);
const $$ = (sel, root = document) => [...root.querySelectorAll(sel)];
const CH = 8.9;  // mono character width at 15 px
const NAMES = { main: 'main server', source: 'source_1', client: 'client_1', worker: 'worker_1' };

/* ------------------------------------------------------------ geometry of one machine */
function geometry(def) {
  const boxes = {};
  Object.entries(def.states).forEach(([id, s]) => {
    const w = s.w || Math.max(96, Math.max(s.label.length * CH, s.sub ? s.sub.length * 7.2 : 0) + (s.t ? 34 : 50));
    const h = s.sub ? 52 : 44;
    boxes[id] = { x: s.x, y: s.y, hw: w / 2, hh: h / 2, w, h };
  });
  const edges = def.edges.map((e) => {
    const a = boxes[e.from]; const b = boxes[e.to];
    let g; let lp;
    if (e.loop !== undefined) {
      g = loopPath(a, e.loop);
      if (e.loop === 'r') lp = { x: a.x + a.hw + 46, y: a.y - 3, anchor: 'start' };
      else if (e.loop === 'l') lp = { x: a.x - a.hw - 46, y: a.y - 3, anchor: 'end' };
      else if (e.loop === -1) lp = { x: a.x, y: a.y - a.hh - (e.note ? 62 : 48), anchor: 'middle' };
      else lp = { x: a.x, y: a.y + a.hh + 54, anchor: 'middle' };
    } else {
      g = edgePath(a, b, e.bend || 0);
      const dx = b.x - a.x; const dy = b.y - a.y; const len = Math.hypot(dx, dy) || 1;
      let nx = -dy / len; let ny = dx / len;
      const side = e.bend ? Math.sign(e.bend) : -1;
      // keep straight labels above the line
      if (!e.bend && ny > 0) { nx = -nx; ny = -ny; }
      const off = e.bend ? 14 : 12;
      lp = { x: g.mid.x + nx * off * (e.bend ? side : 1), y: g.mid.y + ny * off * (e.bend ? side : 1), anchor: 'middle' };
      if (ny * (e.bend ? side : 1) > 0.3) lp.y += 10; // label below the line: drop it under the stroke
      else if (e.note) lp.y -= 12;                     // label above with a note: lift both lines
    }
    lp.x += e.lx || 0; lp.y += e.ly || 0;
    if (e.at) { lp.x = e.at[0]; lp.y = e.at[1]; if (e.at[2]) lp.anchor = e.at[2]; }
    return { ...e, d: g.d, lp };
  });
  return { boxes, edges };
}

function machineSVG(key, def) {
  const { boxes, edges } = geometry(def);
  const ib = boxes[def.init];
  let s = `<svg class="sm-svg" viewBox="0 0 ${def.w} ${def.h}" role="group" aria-label="State machine of the ${esc(def.title.toLowerCase())}">`;
  s += `<rect class="sm-bg" x="0.5" y="0.5" width="${def.w - 1}" height="${def.h - 1}" rx="18"/>`;
  s += '<g class="sm-edges" aria-hidden="true">';
  if (ib) {
    const x0 = ib.x - ib.hw - 34;
    s += `<circle class="sm-init" cx="${x0}" cy="${ib.y}" r="6"/><path class="sm-e sm-e--res" d="M${x0 + 7} ${ib.y}H${ib.x - ib.hw - 3}" marker-end="url(#bb-arrow-res)"/>`;
  }
  edges.forEach((e) => {
    s += `<g class="sm-edge sm-edge--${e.kind}" data-edge="${e.id}"><path class="sm-e__glow" d="${e.d}"/><path class="sm-e sm-e--${e.kind}" d="${e.d}" marker-end="url(#bb-arrow-${e.kind === 'err' ? 'ctl' : e.kind})"/></g>`;
  });
  s += '</g><g class="sm-labels" aria-hidden="true">';
  edges.forEach((e) => {
    const { x, y, anchor } = e.lp;
    s += `<g class="sm-lbl-g" data-edge="${e.id}"><text class="sm-lbl sm-lbl--${e.kind}" x="${x}" y="${y}" text-anchor="${anchor}">${esc(e.label)}</text>`;
    if (e.note) s += `<text class="sm-note" x="${x}" y="${y + 14}" text-anchor="${anchor}">${esc(e.note)}</text>`;
    s += '</g>';
  });
  s += '</g><g class="sm-states">';
  Object.entries(def.states).forEach(([id, st]) => {
    const b = boxes[id];
    const aria = `${st.label}${st.sub ? ` ${st.sub}` : ''}: ${st.doing}`;
    s += `<g class="sm-state${st.t ? ' is-trans' : ''}" data-state="${id}" tabindex="0" role="button" aria-pressed="false" aria-label="${esc(aria)}">`;
    s += `<rect class="sm-halo" x="${b.x - b.hw - 5}" y="${b.y - b.hh - 5}" width="${b.w + 10}" height="${b.h + 10}" rx="${b.hh + 5}"/>`;
    s += pill(b.x, b.y, b.w, b.h, def.kind, { transient: !!st.t, dot: !st.t });
    const tx = b.x + (st.t ? 0 : 7);
    if (st.sub) {
      s += `<text class="sm-sname" x="${tx}" y="${b.y - 3}" text-anchor="middle">${esc(st.label)}<tspan class="sm-ssub" x="${tx}" dy="17"> ${esc(st.sub)}</tspan></text>`;
    } else {
      s += `<text class="sm-sname" x="${tx}" y="${b.y + 5}" text-anchor="middle">${esc(st.label)}</text>`;
    }
    s += '</g>';
  });
  s += '</g><g class="sm-fx" aria-hidden="true"></g></svg>';
  return s;
}

/* the phone layout: every state with the transitions that leave it */
function machineList(def) {
  let s = '<ol class="sm-list">';
  Object.entries(def.states).forEach(([id, st]) => {
    const out = def.edges.filter((e) => e.from === id);
    s += `<li class="sm-li" data-state="${id}"><button type="button" class="sp${st.t ? ' sp--t' : ''}" style="--k:${KINDS[def.kind].col}" data-state="${id}" aria-pressed="false"><span>${esc(st.label)}</span>${st.sub ? `<small>${esc(st.sub)}</small>` : ''}</button>`;
    if (out.length) {
      s += '<ul class="sm-li__out">';
      out.forEach((e) => {
        const to = e.to === id ? 'stays' : `→ ${esc(def.states[e.to].label)}`;
        s += `<li data-edge="${e.id}"><code class="sm-k sm-k--${e.kind}">${esc(e.label)}</code> <span>${to}${e.note ? ` · ${esc(e.note)}` : ''}</span></li>`;
      });
      s += '</ul>';
    }
    s += '</li>';
  });
  return `${s}</ol>`;
}

/* ------------------------------------------------------------ one machine on the page */
class MachineView {
  constructor(root, key) {
    this.root = root;
    this.key = key;
    this.def = MACHINES[key];
    this.active = null;
    this.selected = null;
    const fig = $('.sm-fig', root);
    fig.innerHTML = machineSVG(key, this.def) + machineList(this.def);
    this.svg = $('svg', fig);
    this.fx = $('.sm-fx', this.svg);
    this.panel = $('.sm-panel__state', root);
    const pick = (id, focus) => this.select(id, focus);
    $$('.sm-state', this.svg).forEach((g) => {
      g.addEventListener('click', () => pick(g.dataset.state));
      g.addEventListener('keydown', (ev) => {
        if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); pick(g.dataset.state); }
        const ids = Object.keys(this.def.states);
        const i = ids.indexOf(g.dataset.state);
        let j = null;
        if (ev.key === 'ArrowRight' || ev.key === 'ArrowDown') j = (i + 1) % ids.length;
        if (ev.key === 'ArrowLeft' || ev.key === 'ArrowUp') j = (i - 1 + ids.length) % ids.length;
        if (j !== null) { ev.preventDefault(); $(`.sm-state[data-state="${ids[j]}"]`, this.svg).focus(); }
      });
    });
    $$('.sm-list .sp', fig).forEach((b) => b.addEventListener('click', () => pick(b.dataset.state)));
    this.select(this.def.init, false, true);
  }

  select(id, _focus, quiet = false) {
    this.selected = id;
    $$('[data-state]', this.root).forEach((el) => {
      const on = el.dataset.state === id;
      el.classList.toggle('is-sel', on);
      if (el.hasAttribute('aria-pressed')) el.setAttribute('aria-pressed', String(on));
    });
    const st = this.def.states[id];
    if (!this.panel || !st) return;
    const out = this.def.edges.filter((e) => e.from === id && e.to !== id).map((e) => `<li><code class="sm-k sm-k--${e.kind}">${esc(e.label)}</code> → ${esc(this.def.states[e.to].label)}</li>`).join('');
    this.panel.innerHTML = `
      <p class="sm-panel__kicker">${quiet ? 'Start here' : 'Selected state'}</p>
      <h3 class="sm-panel__h"><code>${esc(st.label)}</code>${st.sub ? ` <span class="faint">${esc(st.sub)}</span>` : ''}</h3>
      <dl>
        <div><dt>What it is doing</dt><dd>${esc(st.doing)}</dd></div>
        <div><dt>What it waits for</dt><dd>${esc(st.waiting)}</dd></div>
        <div><dt>What happens next</dt><dd>${esc(st.next)}</dd></div>
      </dl>
      ${out ? `<ul class="sm-panel__out" aria-label="Ways out of ${esc(st.label)}">${out}</ul>` : ''}`;
  }

  /** Mark the current state and the transition that led there (animated when allowed). */
  setActive(id, edgeId, animate) {
    if (id === undefined) return;
    this.active = id;
    $$('[data-state]', this.root).forEach((el) => el.classList.toggle('is-on', el.dataset.state === id));
    $$('[data-edge]', this.root).forEach((el) => el.classList.toggle('is-on', !!edgeId && el.dataset.edge === edgeId));
    if (edgeId && animate && this.fx) {
      const path = $(`.sm-edge[data-edge="${edgeId}"] .sm-e`, this.svg);
      if (path && this.svg.getBoundingClientRect().height > 0) {
        const kind = path.classList.contains('sm-e--fed') ? 'fed' : path.classList.contains('sm-e--ctl') || path.classList.contains('sm-e--err') ? 'ctl' : 'dat';
        pulseAlong(this.fx, path, { cls: `pulse pulse--${kind}`, ms: 850 });
      }
    }
  }
}

/* ------------------------------------------------------------ a step player (play / pause / step / scrub) */
class Player {
  /** bars: one or more control bars (play / pause / step / scrub) that stay in step. */
  constructor(bars, steps, onStep, { interval = 2800 } = {}) {
    this.bars = (Array.isArray(bars) ? bars : [bars]).filter(Boolean);
    this.steps = steps;
    this.onStep = onStep;
    this.interval = interval;
    this.i = 0;
    this.timer = 0;
    this.playing = false;
    this.userTouched = false;
    const touch = () => { this.userTouched = true; };
    this.bars.forEach((bar) => {
      const range = $('input[type="range"]', bar);
      if (range) { range.max = String(steps.length - 1); range.value = '0'; }
      $('[data-act="prev"]', bar)?.addEventListener('click', () => { touch(); this.pause(); this.go(this.i - 1); });
      $('[data-act="next"]', bar)?.addEventListener('click', () => { touch(); this.pause(); this.go(this.i + 1); });
      $('[data-act="reset"]', bar)?.addEventListener('click', () => { touch(); this.pause(); this.go(0); });
      $('[data-act="play"]', bar)?.addEventListener('click', () => { touch(); if (this.playing) this.pause(); else this.play(); });
      range?.addEventListener('input', () => { touch(); this.pause(); this.go(Number(range.value)); });
    });
    document.addEventListener('visibilitychange', () => { if (document.hidden) this.pause(); });
    this.go(0, false);
  }

  go(i, animate = !reduceMotion.matches) {
    const n = this.steps.length;
    const j = Math.max(0, Math.min(n - 1, i));
    const prev = this.i;
    this.i = j;
    this.bars.forEach((bar) => {
      const range = $('input[type="range"]', bar);
      if (range) range.value = String(j);
      const count = $('[data-count]', bar);
      if (count) count.textContent = `${j + 1} / ${n}`;
      const title = $('[data-title]', bar);
      if (title && this.steps[j].title) title.textContent = this.steps[j].title;
      $('[data-act="prev"]', bar)?.toggleAttribute('disabled', j === 0);
      $('[data-act="next"]', bar)?.toggleAttribute('disabled', j === n - 1);
    });
    this.onStep(j, prev, animate && j === prev + 1);
  }

  play() {
    if (this.i >= this.steps.length - 1) this.go(0);
    this.playing = true;
    this.setUi();
    clearInterval(this.timer);
    this.timer = setInterval(() => {
      if (this.i >= this.steps.length - 1) {
        if (this.userTouched) { this.pause(); return; }
        this.go(0);
        return;
      }
      this.go(this.i + 1);
    }, this.interval);
  }

  pause() { this.playing = false; clearInterval(this.timer); this.setUi(); }

  setUi() {
    this.bars.forEach((bar) => {
      const b = $('[data-act="play"]', bar);
      if (!b) return;
      b.setAttribute('aria-label', this.playing ? 'Pause' : 'Play');
      b.setAttribute('aria-pressed', String(this.playing));
      $('[data-icon="pause"]', b).hidden = !this.playing;
      $('[data-icon="play"]', b).hidden = this.playing;
    });
  }
}

/* ------------------------------------------------------------ the lanes of the shared timeline */
function buildLanes(root) {
  root.innerHTML = ACTORS.map((a) => {
    const def = MACHINES[a.id];
    const col = KINDS[a.kind].col;
    const pills = a.states.map((s) => {
      const st = def.states[s];
      return `<button type="button" class="sp${st.t ? ' sp--t' : ''}" style="--k:${col}" data-actor="${a.id}" data-state="${s}" aria-pressed="false" title="${esc(st.doing)}"><span>${esc(st.label)}</span></button>`;
    }).join('');
    return `<div class="lane" data-actor="${a.id}">
      <div class="lane__who"><span class="lane__dot" style="--k:${col}" aria-hidden="true"></span><b>${esc(a.name)}</b><code>${esc(a.code)}</code></div>
      <div class="lane__states">${pills}</div>
    </div>`;
  }).join('') + '<svg class="lanes__fx" aria-hidden="true"></svg><div class="lanes__chips" aria-hidden="true"></div>';
}

function drawMessages(root, msgs, animate) {
  const fx = $('.lanes__fx', root);
  const chips = $('.lanes__chips', root);
  fx.innerHTML = '';
  chips.innerHTML = '';
  if (!msgs || !msgs.length) return;
  const box = root.getBoundingClientRect();
  fx.setAttribute('viewBox', `0 0 ${box.width} ${box.height}`);
  const at = (actor) => {
    const el = $(`.lane[data-actor="${actor}"] .sp.is-on`, root) || $(`.lane[data-actor="${actor}"] .lane__who`, root);
    const r = el.getBoundingClientRect();
    return { x: r.left - box.left + r.width / 2, top: r.top - box.top, bottom: r.bottom - box.top };
  };
  let chain = Promise.resolve();
  msgs.forEach(([from, to, text], k) => {
    const a = at(from); const b = at(to);
    const down = b.top > a.top;
    const y0 = down ? a.bottom + 2 : a.top - 2;
    const y1 = down ? b.top - 6 : b.bottom + 6;
    const xo = msgs.length > 1 ? (k % 2 ? 9 : -9) : 0;
    const x0 = a.x + xo; const x1 = b.x + xo;
    const dy = (y1 - y0) * 0.5;
    const d = `M${x0} ${y0}C${x0} ${y0 + dy} ${x1} ${y1 - dy} ${x1} ${y1}`;
    const kind = from === 'main' ? 'ctl' : (to === 'main' ? 'res' : (from === 'source' ? 'dat' : 'res'));
    const path = svgEl('path', { d, class: `lanes__msg lanes__msg--${kind}`, 'marker-end': `url(#bb-arrow-${kind})` });
    fx.appendChild(path);
    const chip = document.createElement('span');
    chip.className = `msgchip msgchip--${kind}${msgs.length > 1 ? (k % 2 ? ' msgchip--r' : ' msgchip--l') : ''}`;
    chip.textContent = text;
    const mx = (x0 + x1) / 2; const my = (y0 + y1) / 2;
    chip.style.left = `${Math.max(8, Math.min(box.width - 8, mx))}px`;
    chip.style.top = `${my}px`;
    chips.appendChild(chip);
    if (animate) {
      path.classList.add('is-drawing');
      chain = chain.then(() => pulseAlong(fx, path, { cls: `pulse pulse--${kind}`, ms: 700, r: 5 }));
    }
  });
}

function initSync() {
  const wrap = $('#sm-sync');
  if (!wrap) return;
  const lanes = $('#sm-lanes', wrap);
  const narr = $('#sm-narration', wrap);
  const bar = $('#sm-bar', wrap);
  buildLanes(lanes);
  const views = {};
  ['main', 'source', 'client', 'worker'].forEach((k) => {
    const root = $(`[data-machine="${k}"]`);
    if (root) views[k] = new MachineView(root, k);
  });

  // the state of every actor after each step
  const states = [];
  let cur = {};
  TIMELINE.forEach((step) => { cur = { ...cur, ...step.st }; states.push({ ...cur }); });

  // clicking a lane pill explains it, in the matching detailed machine and here
  const explain = $('#sm-explain', wrap);
  $$('.sp', lanes).forEach((b) => b.addEventListener('click', () => {
    const { actor, state } = b.dataset;
    const st = MACHINES[actor].states[state];
    views[actor]?.select(state);
    $$('.sp', lanes).forEach((x) => x.setAttribute('aria-pressed', String(x === b)));
    explain.innerHTML = `<p class="sm-panel__kicker">${esc(NAMES[actor])} in</p><h3 class="sm-panel__h"><code>${esc(st.label)}</code></h3><p>${esc(st.doing)}</p><p class="muted"><b>Waits for:</b> ${esc(st.waiting)}</p><p class="muted"><b>Next:</b> ${esc(st.next)}</p>`;
  }));

  let lastMsgs = null;
  const onStep = (i, _prev, animate) => {
    const step = TIMELINE[i];
    const now = states[i];
    ACTORS.forEach((a) => {
      $$(`.lane[data-actor="${a.id}"] .sp`, lanes).forEach((el) => el.classList.toggle('is-on', el.dataset.state === now[a.id]));
      const edge = step.edges?.[a.id];
      views[a.id]?.setActive(now[a.id], edge, animate);
    });
    lastMsgs = step.msgs;
    drawMessages(lanes, step.msgs, animate);
    const msgs = (step.msgs || []).map(([f, t, m]) => `<li><span>${esc(NAMES[f])}</span> <span aria-hidden="true">→</span><span class="visually-hidden">to</span> <span>${esc(NAMES[t])}</span> <code>${esc(m)}</code></li>`).join('');
    narr.innerHTML = `<p class="sm-narr__act">${esc(ACTS[step.act])} · step ${i + 1} of ${TIMELINE.length}</p><h3>${esc(step.title)}</h3><p>${esc(step.text)}</p>${msgs ? `<ul class="sm-narr__msgs" aria-label="Messages in this step">${msgs}</ul>` : ''}`;
  };
  const bars = [bar, ...$$('[data-sync] .sm-walk__bar')];
  const player = new Player(bars, TIMELINE, (i, prev, animate) => {
    onStep(i, prev, animate);
    $$('[data-sync] .sm-walk__text').forEach((el) => {
      el.innerHTML = `<span class="sm-narr__act">${esc(ACTS[TIMELINE[i].act])} · step ${i + 1} of ${TIMELINE.length}</span> <b>${esc(TIMELINE[i].title)}.</b> ${esc(TIMELINE[i].text)}`;
    });
  }, { interval: 3200 });
  new ResizeObserver(() => drawMessages(lanes, lastMsgs, false)).observe(lanes);

  // start playing once the lanes are in view (never when reduced motion is preferred)
  if (!reduceMotion.matches && 'IntersectionObserver' in window) {
    let started = false;
    const io = new IntersectionObserver((en) => {
      en.forEach((e) => {
        if (e.isIntersecting && !started && !player.userTouched) { started = true; player.play(); }
        if (!e.isIntersecting && player.playing && !player.userTouched) { player.pause(); started = false; }
      });
    }, { threshold: 0.35 });
    io.observe(lanes);
  }
  window.__nerlSM = { player, views };
}

/* ------------------------------------------------------------ the self-contained walk-throughs */
function initWalkthroughs() {
  $$('[data-machine][data-walk]').forEach((root) => {
    const key = root.dataset.machine;
    const view = new MachineView(root, key);
    const def = MACHINES[key];
    const narr = $('.sm-walk__text', root);
    const bar = $('.sm-walk__bar', root);
    new Player(bar, def.scenario, (i, _p, animate) => {
      const step = def.scenario[i];
      view.setActive(step.st, step.edge, animate);
      narr.innerHTML = `<span class="sm-narr__act">Step ${i + 1} of ${def.scenario.length}</span> ${esc(step.text)}`;
    }, { interval: 3400 });
  });
}

function boot() {
  ensureDefs();
  initSync();
  initWalkthroughs();
}
if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot);
else boot();
