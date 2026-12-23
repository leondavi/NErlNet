/* ==========================================================================
   main.js — page wiring: nav, tabs, copy buttons, reveal-on-scroll,
   syntax highlighting, citation, architecture explorer, hero simulation.
   ========================================================================== */

import { highlightAll, highlightElement } from './highlight.js';
import { CFF, toBibTeX, toAPA, toCFF } from './citation.js';
import { initArchitecture } from './architecture.js';
import { NerlnetSim } from './hero-sim.js';

const reduceMotion = window.matchMedia('(prefers-reduced-motion: reduce)');
const $ = (sel, root = document) => root.querySelector(sel);
const $$ = (sel, root = document) => [...root.querySelectorAll(sel)];

/* ------------------------------------------------------------ toast */
let toastTimer = 0;
function toast(msg) {
  const el = $('#toast');
  if (!el) return;
  el.textContent = msg;
  el.classList.add('is-on');
  clearTimeout(toastTimer);
  toastTimer = setTimeout(() => el.classList.remove('is-on'), 1800);
}

/* ------------------------------------------------------------ header / nav */
function initNav() {
  const header = $('.site-header');
  const toggle = $('.nav__toggle');
  const onScroll = () => header.classList.toggle('is-scrolled', window.scrollY > 8);
  onScroll();
  window.addEventListener('scroll', onScroll, { passive: true });

  const close = () => {
    header.classList.remove('menu-open');
    toggle.setAttribute('aria-expanded', 'false');
    toggle.setAttribute('aria-label', 'Open menu');
  };
  toggle.addEventListener('click', () => {
    const open = !header.classList.contains('menu-open');
    header.classList.toggle('menu-open', open);
    toggle.setAttribute('aria-expanded', String(open));
    toggle.setAttribute('aria-label', open ? 'Close menu' : 'Open menu');
  });
  $$('.nav__links a').forEach((a) => a.addEventListener('click', close));
  document.addEventListener('keydown', (e) => { if (e.key === 'Escape') close(); });

  // highlight the section in view
  const links = new Map($$('.nav__links a').map((a) => [a.getAttribute('href').slice(1), a]));
  const io = new IntersectionObserver((entries) => {
    entries.forEach((en) => {
      if (en.isIntersecting) {
        links.forEach((a) => a.removeAttribute('aria-current'));
        links.get(en.target.id)?.setAttribute('aria-current', 'true');
      }
    });
  }, { rootMargin: '-45% 0px -50% 0px' });
  links.forEach((_, id) => { const s = document.getElementById(id); if (s) io.observe(s); });
}

/* ------------------------------------------------------------ tabs (ARIA tabs pattern) */
function initTabs(container) {
  const tabs = $$('[role="tab"]', container).filter((t) => t.closest('[data-tabs], .flow') === container);
  const label = $('[data-tab-label]', container);
  const activate = (tab, focus = false) => {
    tabs.forEach((t) => {
      const on = t === tab;
      t.setAttribute('aria-selected', String(on));
      t.tabIndex = on ? 0 : -1;
      const panel = document.getElementById(t.getAttribute('aria-controls'));
      if (panel) panel.hidden = !on;
      if (on && label && panel?.dataset.label) label.textContent = panel.dataset.label;
    });
    if (focus) tab.focus();
  };
  tabs.forEach((tab, i) => {
    tab.addEventListener('click', () => activate(tab));
    tab.addEventListener('keydown', (e) => {
      const vertical = tab.closest('[aria-orientation="vertical"]');
      const next = vertical ? 'ArrowDown' : 'ArrowRight';
      const prev = vertical ? 'ArrowUp' : 'ArrowLeft';
      let j = null;
      if (e.key === next) j = (i + 1) % tabs.length;
      else if (e.key === prev) j = (i - 1 + tabs.length) % tabs.length;
      else if (e.key === 'Home') j = 0;
      else if (e.key === 'End') j = tabs.length - 1;
      if (j !== null) { e.preventDefault(); activate(tabs[j], true); }
    });
  });
}

/* ------------------------------------------------------------ copy buttons */
async function copyText(text) {
  try {
    await navigator.clipboard.writeText(text);
    return true;
  } catch {
    // Fallback for non-secure contexts (e.g. file://)
    const ta = document.createElement('textarea');
    ta.value = text;
    ta.setAttribute('readonly', '');
    ta.style.position = 'fixed';
    ta.style.opacity = '0';
    document.body.appendChild(ta);
    ta.select();
    let ok = false;
    try { ok = document.execCommand('copy'); } catch { ok = false; }
    ta.remove();
    return ok;
  }
}

function initCopy() {
  $$('.copy-btn').forEach((btn) => {
    btn.addEventListener('click', async () => {
      const box = btn.closest('.code');
      let pre;
      if (btn.dataset.copyTarget === 'active-tab') {
        pre = $$('[role="tabpanel"]', box).find((p) => !p.hidden)?.querySelector('pre');
      } else {
        pre = box.querySelector('pre');
      }
      if (!pre) return;
      const text = pre.dataset.raw ?? pre.textContent;
      const ok = await copyText(text);
      const original = btn.dataset.original || btn.innerHTML;
      btn.dataset.original = original;
      btn.classList.toggle('is-done', ok);
      btn.lastChild.textContent = ok ? 'Copied' : 'Press ⌘/Ctrl+C';
      toast(ok ? 'Copied to clipboard' : 'Copy failed — select the text manually');
      setTimeout(() => { btn.innerHTML = original; btn.classList.remove('is-done'); }, 1600);
    });
  });
}

/* ------------------------------------------------------------ reveal on scroll */
function initReveal() {
  if (reduceMotion.matches || !('IntersectionObserver' in window)) return;
  document.documentElement.classList.add('js-reveal');
  const io = new IntersectionObserver((entries) => {
    entries.forEach((en) => {
      if (en.isIntersecting) { en.target.classList.add('is-in'); io.unobserve(en.target); }
    });
  }, { rootMargin: '0px 0px -8% 0px', threshold: 0.05 });
  $$('[data-reveal]').forEach((el) => io.observe(el));
}

/* ------------------------------------------------------------ citation */
function initCitation() {
  const bib = $('#cite-bibtex');
  const apa = $('#cite-apa');
  const cff = $('#cite-cff');
  if (bib) bib.textContent = toBibTeX(CFF);
  if (apa) apa.textContent = toAPA(CFF);
  if (cff) cff.textContent = toCFF(CFF);
  $$('[data-cff="version"]').forEach((el) => { el.textContent = CFF.version; });
  $$('[data-cff="date"]').forEach((el) => { el.textContent = CFF.dateReleased; });

  const list = $('#authors');
  if (list) {
    list.innerHTML = '';
    CFF.authors.forEach((a) => {
      const li = document.createElement('li');
      li.className = 'author';
      const orcidId = a.orcid.replace('https://orcid.org/', '');
      li.innerHTML = `
        <span class="author__init" aria-hidden="true">${a.givenNames[0]}${a.familyNames[0]}</span>
        <span style="display:grid;gap:2px">
          <span class="author__name"></span>
          <a href="${a.orcid}" rel="noopener">ORCID ${orcidId}</a>
        </span>`;
      li.querySelector('.author__name').textContent = `${a.givenNames} ${a.familyNames}`;
      list.appendChild(li);
    });
  }
}

/* ------------------------------------------------------------ policy distribution matrix */
function initPolicyDemo() {
  const root = $('#policy-demo');
  if (!root) return;
  const BATCHES = 9;
  const WORKERS = 3;
  // deterministic pseudo-random sequence for the "random" row
  let seed = 7;
  const rnd = () => { seed = (seed * 16807) % 2147483647; return seed / 2147483647; };
  const randomPicks = Array.from({ length: BATCHES }, () => Math.floor(rnd() * WORKERS));
  const rows = [
    ['casting', () => true],
    ['round-robin', (b, w) => b % WORKERS === w],
    ['random', (b, w) => randomPicks[b] === w],
  ];
  const cell = 26;
  const width = 30 + BATCHES * cell;
  rows.forEach(([name, recv]) => {
    let dots = '';
    for (let b = 0; b < BATCHES; b++) {
      for (let w = 0; w < WORKERS; w++) {
        const on = recv(b, w);
        const cx = 30 + b * cell + cell / 2;
        const cy = 6 + w * 11;
        dots += `<circle cx="${cx}" cy="${cy}" r="${on ? 3.4 : 2}" fill="${on ? '#f4b24a' : 'rgba(255,255,255,.12)'}"><title>batch ${b + 1} → w${w + 1}: ${on ? 'received' : '—'}</title></circle>`;
      }
    }
    const labels = Array.from({ length: WORKERS }, (_, w) => `<text x="0" y="${9 + w * 11}" fill="#6f6d77" font-size="8.5" font-family="ui-monospace,monospace">w${w + 1}</text>`).join('');
    const row = document.createElement('div');
    row.className = 'policy-row';
    row.innerHTML = `<span>${name}</span><svg viewBox="0 0 ${width} 34" preserveAspectRatio="xMinYMid meet">${labels}${dots}</svg>`;
    root.appendChild(row);
  });
  const caption = document.createElement('div');
  caption.className = 'policy-row';
  caption.innerHTML = '<span></span><span style="font-size:11px;color:var(--faint)">nine consecutive batches (columns) × three workers (rows)</span>';
  root.appendChild(caption);
}

/* ------------------------------------------------------------ hero simulation */
function initHero() {
  const canvas = $('#lab-canvas');
  const stage = $('#lab-stage');
  if (!canvas || !canvas.getContext) return;

  const narration = $('#lab-narration');
  const phaseText = $('#lab-phase-text');
  const phaseEl = $('#lab-phase');
  const inspector = $('#lab-inspector');
  const chips = $('#lab-chips');
  const playBtn = $('#lab-play');
  const addBtn = $('#lab-add');
  const removeBtn = $('#lab-remove');
  const freq = $('#lab-freq');
  const freqOut = $('#lab-freq-out');
  const cnt = { sent: $('#cnt-sent'), done: $('#cnt-done'), drop: $('#cnt-drop'), sync: $('#cnt-sync') };
  const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));

  const defaultInspector = inspector.innerHTML;
  let sim;

  const syncButtons = () => {
    addBtn.disabled = !sim.canAdd();
    removeBtn.disabled = !sim.canRemove();
  };

  const renderChips = (list) => {
    $$('button', chips).forEach((b) => b.remove());
    list.forEach(({ id, label }) => {
      const b = document.createElement('button');
      b.type = 'button';
      b.textContent = label;
      b.dataset.id = id;
      b.setAttribute('aria-pressed', String(sim && sim.selected === id));
      b.addEventListener('click', () => sim.select(id));
      chips.appendChild(b);
    });
  };

  sim = new NerlnetSim(canvas, {
    onNarrate: (html) => { narration.innerHTML = html; },
    onPhase: (text) => { phaseText.textContent = text; },
    onCounters: (c) => { Object.keys(cnt).forEach((k) => { cnt[k].textContent = c[k]; }); },
    onNodesChanged: (list) => { renderChips(list); if (sim) syncButtons(); },
    onRunningChanged: (running) => { phaseEl.dataset.paused = String(!running); },
    onSelect: (info, liveOnly) => {
      $$('button', chips).forEach((b) => b.setAttribute('aria-pressed', String(!!info && b.dataset.id === info.id)));
      if (!info) { if (!liveOnly) inspector.innerHTML = defaultInspector; return; }
      if (liveOnly) {
        const st = $('.inspector__state', inspector);
        if (st && inspector.dataset.id === info.id) { st.textContent = info.state; return; }
      }
      inspector.dataset.id = info.id;
      inspector.innerHTML = `
        <div class="inspector__head"><span class="inspector__name">${esc(info.label)}</span><span class="tag">${esc(info.type)}</span><span class="tag">${esc(info.tag)}</span></div>
        <p class="inspector__role">${esc(info.role)}</p>
        <span class="inspector__state">${esc(info.state)}</span>
        <span class="inspector__file">${esc(info.file)}</span>`;
    },
  });
  renderChips(sim.listNodes());
  syncButtons();

  // sizing
  const ro = new ResizeObserver(() => sim.resize());
  ro.observe(stage);
  sim.resize();

  // segmented controls
  $$('[data-mode]').forEach((b) => b.addEventListener('click', () => {
    $$('[data-mode]').forEach((x) => x.setAttribute('aria-pressed', String(x === b)));
    sim.setMode(b.dataset.mode);
    syncButtons();
  }));
  $$('[data-policy]').forEach((b) => b.addEventListener('click', () => {
    $$('[data-policy]').forEach((x) => x.setAttribute('aria-pressed', String(x === b)));
    sim.setPolicy(b.dataset.policy);
  }));
  const onFreq = () => { const v = parseFloat(freq.value); freqOut.textContent = `${v.toFixed(1)}/s`; sim.setFrequency(v); };
  freq.addEventListener('input', onFreq);
  addBtn.addEventListener('click', () => { sim.addWorker(); syncButtons(); });
  removeBtn.addEventListener('click', () => { sim.removeWorker(); syncButtons(); });
  $('#lab-reset').addEventListener('click', () => { sim.reset(); sim.resize(); syncButtons(); });

  const setPlayUi = (playing) => {
    playBtn.setAttribute('aria-label', playing ? 'Pause simulation' : 'Play simulation');
    playBtn.setAttribute('aria-pressed', String(!playing));
    $('[data-icon="pause"]', playBtn).hidden = !playing;
    $('[data-icon="play"]', playBtn).hidden = playing;
  };
  playBtn.addEventListener('click', () => { const on = !sim.playing; sim.setPlaying(on); setPlayUi(on); });

  // pause when off-screen or tab hidden
  const io = new IntersectionObserver((entries) => entries.forEach((en) => sim.setInView(en.isIntersecting)), { threshold: 0.02 });
  io.observe(stage);
  document.addEventListener('visibilitychange', () => sim.setPageVisible(document.visibilityState === 'visible'));

  // reduced motion: start paused at a gentler speed; user can press play
  const applyMotionPref = () => {
    if (reduceMotion.matches) {
      sim.speed = 0.6;
      sim.setPlaying(false);
      setPlayUi(false);
      narration.innerHTML = 'Animation paused because your system prefers reduced motion. Press <b>play</b> to run it, or click any entity to inspect it.';
    } else {
      sim.speed = 1;
    }
  };
  applyMotionPref();
  reduceMotion.addEventListener?.('change', applyMotionPref);
  if (!reduceMotion.matches) { sim.setPlaying(true); setPlayUi(true); }
  sim.start();
  window.__nerlSim = sim; // handy for debugging in the console
}

/* ------------------------------------------------------------ boot */
function boot() {
  initNav();
  initCitation();
  highlightAll();
  $$('[data-tabs]').forEach(initTabs);
  const flow = $('.flow');
  if (flow) initTabs(flow);
  initCopy();
  initReveal();
  initPolicyDemo();
  initArchitecture($('#arch-svg'), $('#arch-panel'));
  try { initHero(); } catch (err) { console.error('Hero simulation failed to start', err); }
}

if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot);
else boot();

export { highlightElement };
